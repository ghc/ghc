#!/usr/bin/env bash
# shellcheck disable=SC2230
# shellcheck disable=SC1090

# This is the primary driver of the GitLab CI infrastructure.
# Run `ci.sh usage` for usage information.
set -Eeuo pipefail

# Unset some of GitLab's pre-defined CI variables to avoid running into issues
# with Windows environment length restrictions when the commit message is too large.
unset CI_COMMIT_MESSAGE CI_COMMIT_DESCRIPTION CI_MERGE_REQUEST_DESCRIPTION

# Configuration:
# N.B. You may want to also update the index-state in hadrian/cabal.project.
HACKAGE_INDEX_STATE="2026-03-10T17:36:36Z"
MIN_HAPPY_VERSION="1.20"
MIN_ALEX_VERSION="3.2.6"

TOP="$(pwd)"
if [ ! -d "$TOP/.gitlab" ]; then
  echo "This script expects to be run from the root of a ghc checkout"
fi

CABAL_CACHE="$TOP/${CABAL_CACHE:-cabal-cache}"

source "$TOP/.gitlab/common.sh"

function time_it() {
  local name="$1"
  shift
  local start=$(date +%s)
  local res=0
  set +e
  ( set -e ; $@ )
  res=$?
  set -e
  local end=$(date +%s)
  local delta=$(expr $end - $start)

  echo "$name took $delta seconds"
  if [[ ! -e ci_timings.txt ]]; then
    echo "=== TIMINGS ===" > ci_timings.txt
  fi

  printf "%15s | $delta\n" $name >> ci_timings.txt
  return $res
}

function usage() {
  cat <<EOF
$0 - GHC continuous integration driver

Common Modes:

  usage             Show this usage message.
  setup             Prepare environment for a build.
  configure         Run ./configure.
  clean             Clean the tree
  shell             Run an interactive shell with a configured build environment.
  save_test_output  Generate unexpected-test-output.tar.gz
  save_cache        Preserve the cabal cache
  build_hadrian     Build GHC via the Hadrian build system
  test_hadrian      Test GHC via the Hadrian build system
  test_native       Install a native (target) bindist and run the testsuite
                    via the make-based testsuite driver
  lint_changelog    Check that an MR adds a valid changelog entry

Environment variables affecting the build:

  CROSS_TARGET      Triple of cross-compilation target.
  FINAL_CROSS_STAGE The final stage of the cross-compiler to build either
                      * 2: Build a cross-compiler bindist
                      * 3: Also build the target executable bindist
                          (builds stages 2 and 3; implies the bindist of 2)
  VERBOSE           Set to non-empty for verbose build output
  RUNTEST_ARGS      Arguments passed to runtest.py
  TEST_WAYS         Testsuite ways to run
  MSYSTEM           (Windows-only) Which platform to build from (CLANG64).
  IGNORE_PERF_FAILURES
                    Whether to ignore perf failures (one of "increases",
                    "decreases", or "all")
  HERMETIC          Take measures to avoid looking at anything in \$HOME
  CONFIGURE_ARGS    Arguments passed to configure script.
  CONFIGURE_WRAPPER Wrapper for the configure script (e.g. Emscripten's emconfigure).
  ENABLE_NUMA       Whether to enable numa support for the build (disabled by default)
  INSTALL_CONFIGURE_ARGS
                    Arguments passed to the binary distribution configure script
                    during installation of test toolchain.
  NIX_SYSTEM        On Darwin, the target platform of the desired toolchain
                    (either "x86-64-darwin" or "aarch-darwin")
  NO_BOOT           Whether to run ./boot or not, used when testing the source dist
  BUILD_FLAVOUR     Which flavour to build.
  REINSTALL_GHC     Build and test a reinstalled "stage3" ghc built using cabal-install
                    This tests the "reinstall" configuration
  CROSS_EMULATOR    The emulator to use for testing of cross-compilers.

Environment variables determining bootstrap toolchain (Linux):

  GHC           Path of GHC executable to use for bootstrapping.
  CABAL         Path of cabal-install executable to use for bootstrapping.
  ALEX          Path of alex executable to use for bootstrapping.
  HAPPY         Path of alex executable to use for bootstrapping.

Environment variables determining bootstrap toolchain (non-Linux):

  FETCH_GHC_VERSION   Which GHC version to fetch for bootstrapping.
                      This should not be set if GHC is already provisioned, i.e. in the
                      docker image for linux platforms and via nix for darwin platforms
  CABAL_INSTALL_VERSION
                Cabal-install version to fetch for bootstrapping.
EOF
}

function setup_locale() {
  # Musl doesn't provide locale support at all...
  if ! which locale > /dev/null; then
    info "No locale executable. Skipping locale setup..."
    return
  fi

  # BSD grep terminates early with -q, consequently locale -a will get a
  # SIGPIPE and the pipeline will fail with pipefail.
  shopt -o -u pipefail
  if locale -a | grep -q C.UTF-8; then
    # Debian
    export LANG=C.UTF-8
  elif locale -a | grep -q C.utf8; then
    # Fedora calls it this
    export LANG=C.utf8
  elif locale -a | grep -q en_US.UTF-8; then
    # Centos doesn't have C.UTF-8
    export LANG=en_US.UTF-8
  elif locale -a | grep -q en_US.utf8; then
    # Centos doesn't have C.UTF-8
    export LANG=en_US.utf8
  else
    error "Failed to find usable locale"
    info "Available locales:"
    locale -a
    fail "No usable locale, aborting..."
  fi
  info "Using locale $LANG..."
  export LC_ALL=$LANG
  shopt -o -s pipefail
}

function mingw_init() {
  case "$MSYSTEM" in
    CLANG64)
      target_triple="x86_64-unknown-mingw32"
      boot_triple="x86_64-unknown-mingw32" # triple of bootstrap GHC
      ;;
    *)
      fail "win32-init: Unknown MSYSTEM $MSYSTEM"
      ;;
  esac

  # Bring mingw toolchain into PATH.
  # This is extracted from /etc/profile since this script inexplicably fails to
  # run under gitlab-runner.
  # shellcheck disable=SC1091
  source /etc/msystem
  MINGW_MOUNT_POINT="${MINGW_PREFIX}"
  PATH="$MINGW_MOUNT_POINT/bin:$PATH"

  # We always use mingw64 Python to avoid path length issues like #17483.
  export PYTHON="/mingw64/bin/python3"
  # And need to use sphinx-build from the environment
  export SPHINXBUILD="/mingw64/bin/sphinx-build.exe"
}

# This will contain GHC's local native toolchain
toolchain="$TOP/toolchain"
mkdir -p "$toolchain/bin"
PATH="$toolchain/bin:$PATH"

export METRICS_FILE="$TOP/performance-metrics.tsv"

TEST_WAYS=( ${TEST_WAYS:-} )

cores="$(mk/detect-cpu-count.sh)"

# Use a local temporary directory to ensure that concurrent builds don't
# interfere with one another
mkdir -p "$TOP/tmp"
export TMP="$TOP/tmp"
export TEMP="$TOP/tmp"

function show_tool() {
  local tool="$1"
  info "$tool = ${!tool}"
  ${!tool} --version
}

function set_toolchain_paths() {
  case "$(uname -m)-$(uname)" in
    # Linux toolchains are included in the Docker image
    *-Linux) toolchain_source="env" ;;
    # Darwin toolchains are provided via .gitlab/darwin/toolchain.nix
    *-Darwin) toolchain_source="nix" ;;
    *) toolchain_source="extracted" ;;
  esac

  case "$toolchain_source" in
    extracted)
      # These are populated by setup_toolchain
      GHC="$toolchain/bin/ghc$exe"
      CABAL="$toolchain/bin/cabal$exe"
      HAPPY="$toolchain/bin/happy$exe"
      ALEX="$toolchain/bin/alex$exe"
      ;;
    nix)
      if [[ ! -f toolchain.sh ]]; then
        case "$NIX_SYSTEM" in
          x86_64-darwin|aarch64-darwin) ;;
          *) fail "unknown NIX_SYSTEM" ;;
        esac
        info "Building toolchain for $NIX_SYSTEM"
        nix-build --quiet .gitlab/darwin/toolchain.nix --argstr system "$NIX_SYSTEM" -o toolchain.sh
      fi
      source toolchain.sh
      ;;
    env)
      # These are generally set by the Docker image but
      # we provide these handy fallbacks in case the
      # script isn't run from within a GHC CI docker image.
      : ${GHC:=$(which ghc)}
      : ${CABAL:=$(which cabal)}
      : ${HAPPY:=$(which happy)}
      : ${ALEX:=$(which alex)}
      ;;
    *) fail "bad toolchain_source"
  esac

  export GHC
  export CABAL
  export HAPPY
  export ALEX

  if [[ "${CROSS_TARGET:-}" == *"wasm"* ]]; then
    source "/home/ghc/.ghc-wasm/env"
  fi
}

function cabal_update_once() {
  # In principle -w shouldn't be necessary here but with
  # cabal-install 3.8.1.0 it is, due to cabal#8447.
  run "$CABAL" update -w "$GHC" "hackage.haskell.org,${HACKAGE_INDEX_STATE}"
}

# Dead mirrors in Hackage's mirrors.json
# (https://github.com/haskell/hackage-server/issues/1530) resulted in
# frequent `cabal update` failures.
# TODO: Consider removing the retry logic once that is fixed.
function cabal_update() {
  local delay
  for delay in 60 120; do
    cabal_update_once && return
    info "Retrying cabal update in $delay seconds"
    sleep "$delay"
  done
  cabal_update_once && return

  [ -f "$CABAL_DIR/packages/hackage.haskell.org/01-index.tar" ] || return 1
  warn "cabal update failed, continuing with the existing package index"
}


# Extract GHC toolchain
function setup() {
  if [ -d "$CABAL_CACHE" ]; then
      info "Extracting cabal cache from $CABAL_CACHE to $CABAL_DIR..."
      mkdir -p "$CABAL_DIR"
      cp -Rf "$CABAL_CACHE"/* "$CABAL_DIR"
  fi

  case $toolchain_source in
    extracted) time_it "setup" setup_toolchain ;;
    *) ;;
  esac

  cabal_update || fail "cabal update failed"

  # Make sure that git works
  git config user.email "ghc-ci@gitlab-haskell.org"
  git config user.name "GHC GitLab CI"

  # Disable auto gc. Useless in a temporary checkout, and
  # non-deterministic "Auto packing the repository in background for
  # optimum performance." message could pop up that confuses the
  # testsuite driver!
  git config gc.auto 0

  # Some runners still choke at the perf note fetch step, which has to
  # do with slow internet connection, see
  # https://docs.gitlab.com/topics/git/troubleshooting_git/#error-stream-0-was-not-closed-cleanly
  # for the http.postBuffer mitigation. It might seem
  # counter-intuitive that "post buffer" helps with fetching, but git
  # indeed issues post requests when fetching over https, it's a
  # bidirectional negotiation with the remote.
  git config http.postBuffer 52428800

  info "====================================================="
  info "Toolchain versions"
  info "====================================================="
  show_tool GHC
  show_tool CABAL
  show_tool HAPPY
  show_tool ALEX

  info "====================================================="
  info "ghc --info"
  info "====================================================="
  $GHC --info
}

function fetch_ghc() {
  local should_fetch=false

  if [ ! -e "$GHC" ]; then
    if [ -z "${FETCH_GHC_VERSION:-}" ]; then
      fail "GHC not found at '$GHC' and FETCH_GHC_VERSION is not set"
    fi
    should_fetch=true
  fi

  if  [ -e "$GHC" ] && [ -n "${FETCH_GHC_VERSION:-}" ]; then
    local current_version
    if current_version=$($GHC --numeric-version 2>/dev/null); then
      if [ "$current_version" != "$FETCH_GHC_VERSION" ]; then
        info "GHC version mismatch: found $current_version, expected $FETCH_GHC_VERSION"
        should_fetch=true
      fi
    fi
  fi

  if [ "$should_fetch" = true ]; then
      local v="$FETCH_GHC_VERSION"

      start_section fetch-ghc "Fetch GHC"
      case "$(uname)" in
        FreeBSD)
          url="https://downloads.haskell.org/ghcup/unofficial-bindists/ghc/${FETCH_GHC_VERSION}/ghc-${FETCH_GHC_VERSION}-${boot_triple}.tar.xz"
          ;;
        *)
          url="https://downloads.haskell.org/~ghc/${FETCH_GHC_VERSION}/ghc-${FETCH_GHC_VERSION}-${boot_triple}.tar.xz"
          ;;
      esac
      info "Fetching GHC binary distribution from $url..."
      curl "$url" > ghc.tar.xz || fail "failed to fetch GHC binary distribution"
      $TAR -xJf ghc.tar.xz || fail "failed to extract GHC binary distribution"
      case "$(uname)" in
        MSYS_*|MINGW*)
          cp -r ghc-${FETCH_GHC_VERSION}*/* "$toolchain"
          ;;
        *)
          pushd ghc-${FETCH_GHC_VERSION}*
          ./configure --prefix="$toolchain"
          "$MAKE" install
          popd
          ;;
      esac
      rm -Rf "ghc-${FETCH_GHC_VERSION}" ghc.tar.xz
      end_section fetch-ghc
  fi

}

function fetch_cabal() {
  local should_fetch=false

  if [ ! -e "$CABAL" ]; then
    if [ -z "${CABAL_INSTALL_VERSION:-}" ]; then
      fail "cabal not found at '$CABAL' and CABAL_INSTALL_VERSION is not set"
    fi
    should_fetch=true
  fi

  if  [ -e "$CABAL" ] && [ -n "${CABAL_INSTALL_VERSION:-}" ]; then
    local current_version
    if current_version=$($CABAL --numeric-version 2>/dev/null); then
      if [ "$current_version" != "$CABAL_INSTALL_VERSION" ]; then
        info "cabal version mismatch: found $current_version, expected $CABAL_INSTALL_VERSION"
        should_fetch=true
      fi
    fi
  fi

  if [ "$should_fetch" = true ]; then
      local v="$CABAL_INSTALL_VERSION"

      start_section fetch-cabal "Fetch Cabal"
      case "$(uname)" in
        # N.B. Windows uses zip whereas all others use .tar.xz
        MSYS_*|MINGW*)
          case "$MSYSTEM" in
            CLANG64) cabal_arch="x86_64" ;;
            *) fail "unknown MSYSTEM $MSYSTEM" ;;
          esac
          local url="https://downloads.haskell.org/~cabal/cabal-install-$v/cabal-install-$v-$cabal_arch-windows.zip"
          info "Fetching cabal binary distribution from $url..."
          curl "$url" > "$TMP/cabal.zip"
          unzip "$TMP/cabal.zip"
          mv cabal.exe "$CABAL"
          ;;
        *)
          local base_url="https://downloads.haskell.org/~cabal/cabal-install-$v/"
          case "$(uname)" in
            Darwin) cabal_url="$base_url/cabal-install-$v-x86_64-apple-darwin17.7.0.tar.xz" ;;
            FreeBSD) cabal_url="https://downloads.haskell.org/ghcup/unofficial-bindists/cabal/$v/cabal-install-$v-x86_64-portbld-freebsd.tar.xz" ;;
            *) fail "don't know where to fetch cabal-install for $(uname)"
          esac
          echo "Fetching cabal-install from $cabal_url"
          curl "$cabal_url" > cabal.tar.xz
          local path="$(tar -tJf cabal.tar.xz | head -n1)"
          local tmp_dir=$(mktemp -d XXXX-cabal)
          $TAR -xJf cabal.tar.xz -C "${tmp_dir}"
          # Check if the bindist has directory structure
          if [[ "$path" = "cabal" ]]; then
              mv "${tmp_dir}"/cabal "$toolchain/bin"
          else
              mv "${tmp_dir}/$path/cabal" "$toolchain/bin"
          fi
          rmdir "${tmp_dir}"
          ;;
      esac
      end_section fetch-cabal
  fi
}

# For non-Docker platforms we prepare the bootstrap toolchain
# here. For Docker platforms this is done in the Docker image
# build.
function setup_toolchain() {
  start_section setup-toolchain "Setup toolchain"
  fetch_ghc
  fetch_cabal
  cabal_update

  local cabal_install="$CABAL v2-install \
    --with-compiler=$GHC \
    --index-state=$HACKAGE_INDEX_STATE \
    --installdir=$toolchain/bin \
    --ignore-project \
    --overwrite-policy=always"

  # Avoid symlinks on Windows
  case "$(uname)" in
    MSYS_*|MINGW*) cabal_install="$cabal_install --install-method=copy" ;;
    *) ;;
  esac

  info "Building happy..."
  $cabal_install happy --constraint="happy>=$MIN_HAPPY_VERSION"

  info "Building alex..."
  $cabal_install alex --constraint="alex>=$MIN_ALEX_VERSION"
  end_section setup-toolchain
}

function cleanup_submodules() {
  start_section clean-submodules "Clean submodules"
  if [ -d .git ]; then
    info "Cleaning submodules..."
    # On Windows submodules can inexplicably get into funky states where git
    # believes that the submodule is initialized yet its associated repository
    # is not valid. Avoid failing in this case with the following insanity.
    git submodule sync || git submodule deinit --force --all
    git submodule update --init
    git submodule --quiet foreach git clean -xdfq
  else
    info "Not cleaning submodules, not in a git repo"
  fi;
  end_section clean-submodules
}

function configure() {
  case "${CONFIGURE_WRAPPER:-}" in
    emconfigure) source "$EMSDK/emsdk_env.sh" ;;
    *) ;;
  esac

  if [[ -z "${NO_BOOT:-}" ]]; then
    start_section "booting"
    run python3 boot
    end_section "booting"
  fi

  read -r -a args <<< "${CONFIGURE_ARGS:-}"
  if [[ -n "${target_triple:-}" ]]; then
    args+=("--target=$target_triple")
  fi
  if [[ -n "${ENABLE_NUMA:-}" ]]; then
    args+=("--enable-numa")
    else
    args+=("--disable-numa")
  fi
  if [[ -n ${HAPPY:-} ]]; then
    args+=("HAPPY=$HAPPY")
  fi
  if [[ -n ${ALEX:-} ]]; then
    args+=("ALEX=$ALEX")
  fi

  start_section "configuring"
  # See https://stackoverflow.com/questions/7577052 for a rationale for the
  # args[@] symbol-soup below.
  run ${CONFIGURE_WRAPPER:-} ./configure \
    --enable-tarballs-autodownload \
    "${args[@]+"${args[@]}"}" \
    GHC="$GHC" \
    || ( cat config.log; fail "configure failed" )
  end_section "configuring"
}

function fetch_perf_notes() {
  info "Fetching perf notes..."
  "$TOP/.gitlab/test-metrics.sh" pull
}

function push_perf_notes() {
  if [[ "${CI_COMMIT_BRANCH:-}" != "master" ]] && [[ ! "${CI_COMMIT_BRANCH:-}" =~ ^ghc-[0-9]+\.[0-9]+$ ]]; then
    info "Perf notes are only pushed on master/release branches"
    return
  fi

  if [[ -z "${TEST_ENV:-}" ]]; then
    return
  fi

  # TODO: Remove this check, see #25299
  # It is easy to forget to update this when testing a new cross platform
  if [[ -n "${CROSS_TARGET:-}" ]] && [[ "${CROSS_TARGET:-}" != *"javascript"* ]] && [[ "${CROSS_TARGET:-}" != *"wasm"* ]]; then
    info "Can't test cross-compiled build."
    return
  fi

  info "Pushing perf notes..."
  "$TOP/.gitlab/test-metrics.sh" push
}

# Figure out which commit should be used by the testsuite driver as a
# performance baseline. See Note [The CI Story].
function determine_metric_baseline() {
  if [ -n "${CI_MERGE_REQUEST_DIFF_BASE_SHA:-}" ]; then
    PERF_BASELINE_COMMIT="$CI_MERGE_REQUEST_DIFF_BASE_SHA"
    export PERF_BASELINE_COMMIT
    info "Using $PERF_BASELINE_COMMIT for performance metric baseline..."
  fi
}

function check_msys2_deps() {
  # Ensure that GHC on Windows doesn't have any dynamic dependencies on msys2
  case "$(uname)" in
    MSYS_*|MINGW*)
      sysroot="$(cygpath "$SYSTEMROOT")"
      PATH="$sysroot/System32:$sysroot;$sysroot/Wbem" $@ \
          || fail "'$@' failed; there may be unwanted dynamic dependencies."
      ;;
  esac
}

# If RELEASE_JOB = yes then we skip builds with a validate flavour.
# This has the effect of
#  (1) Skipping validate jobs when trying to do release builds
#  (2) Ensured we don't accidentally build release builds with validate flavour.
#
# We should never try to build a validate build in a release pipeline so this is
# very defensive in case we have made a mistake somewhere.
function check_release_build() {
  if [ "${RELEASE_JOB:-}" == "yes" ] && [[ "${BUILD_FLAVOUR:-}" == *"validate"* ]]
  then
    info "Exiting build because this is a validate build in a release job"
    exit 0;
  fi
}

function build_hadrian() {
  start_section build-hadrian "Build via Hadrian"

  if [ -z "${BIN_DIST_NAME:-}" ]; then
    fail "BIN_DIST_NAME not set"
  fi
  if [ -n "${BIN_DIST_PREP_TAR_COMP:-}" ]; then
    fail "BIN_DIST_PREP_TAR_COMP must not be set for hadrian (you mean BIN_DIST_NAME)"
  fi

  check_release_build

  # Just to be sure, use the same hackage index state when building Hadrian.
  echo "index-state: $HACKAGE_INDEX_STATE" > hadrian/cabal.project.local

  # We can safely enable parallel compression for x64. By the time
  # hadrian calls tar/xz to produce bindist, there's no other build
  # work taking place.
  if [[ "${CI_JOB_NAME:-}" != *"i386"* ]]; then
    export XZ_OPT="${XZ_OPT:-} -T$cores"
  fi

  case "${FINAL_CROSS_STAGE:-2}" in
    2) BINDIST_TARGET="binary-dist";;
    # Stage2 bindists are (almost) a byproduct of Stage3 bindists. So, we
    # bundle both of them when the Stage3 bindist is built.
    3)
      BINDIST_TARGET="binary-dist binary-dist-stage3"
      if [[ -z "${BIN_DIST_NAME_STAGE3:-}" ]]; then
        fail "FINAL_CROSS_STAGE=3 requires BIN_DIST_NAME_STAGE3 to be set"
      fi
      ;;
    *) fail "Unknown FINAL_CROSS_STAGE, must be 2 or 3";;
  esac

  if [[ -n "${REINSTALL_GHC:-}" ]]; then
    run_hadrian build-cabal -V
  else
    case "$(uname)" in
        MSYS_*|MINGW*)
          run_hadrian test:all_deps reloc-binary-dist -V
          mv _build/reloc-bindist/ghc*.tar.xz "$BIN_DIST_NAME.tar.xz"
          ;;
        *)
          run_hadrian test:all_deps $BINDIST_TARGET
          mv _build/bindist/ghc*.tar.xz "$BIN_DIST_NAME.tar.xz"
          if [[ "${FINAL_CROSS_STAGE:-2}" == "3" ]]; then
            mv _build/bindist-stage3/ghc*.tar.xz "$BIN_DIST_NAME_STAGE3.tar.xz"
          fi
          ;;
    esac
  fi
  end_section build-hadrian
}

# run's `make DESTDIR=$1 install` and then
# merges the file tree to the actual destination $2,
# ensuring that `DESTDIR` is properly honoured by the
# build system
function make_install_destdir() {
  local destdir=$1
  local instdir=$2

  mkdir -p "$destdir"
  mkdir -p "$instdir"
  run "$MAKE" DESTDIR="$destdir" install -j"$cores" || fail "make install failed"
  # check for empty dir portably
  # https://superuser.com/a/667100
  if find "$instdir" -mindepth 1 -maxdepth 1 | read; then
    fail "$instdir is not empty!"
  fi
  info "merging file tree from $destdir to $instdir"
  cp -a "$destdir/$instdir"/* "$instdir"/
  "$instdir/bin/${cross_prefix}ghc-pkg" recache
}

# install the binary distribution in directory $1 to $2.
function install_bindist() {
  start_section install-bindist "Install bindist ($1 -> $2)"
  case "${CONFIGURE_WRAPPER:-}" in
    emconfigure) source "$EMSDK/emsdk_env.sh" ;;
    *) ;;
  esac

  local bindist="$1"
  local instdir="$2"
  pushd "$bindist"
  case "$(uname)" in
    MSYS_*|MINGW*)
      mkdir -p "$instdir"
      cp -a ./* "$instdir"
      ;;
    *)
      read -r -a args <<< "${INSTALL_CONFIGURE_ARGS:-}"

      run ${CONFIGURE_WRAPPER:-} ./configure \
          --prefix="$instdir" \
          "${args[@]+"${args[@]}"}" || fail "bindist configure failed"
      make_install_destdir "$TOP"/destdir "$instdir"
      # And check the `--info` of the installed compiler, sometimes useful in CI log.
      "$instdir/bin/${cross_prefix}ghc$exe" --info
      ;;
  esac
  popd
  end_section install-bindist
}

# stage 1 tests -- these do not run as part
# of the test stage but already as part of the
# build stage as they don't require a bindist
function test_hadrian_stage1() {
    # Ensure that statically-linked builds are actually static
    if [[ "${BUILD_FLAVOUR}" = *static* ]]; then
      bad_execs=""
      for binary in _build/stage1/bin/*; do
        if ldd "${binary}" &> /dev/null; then
          warn "${binary} is not static!"
          ldd "${binary}"
          echo
          bad_execs="$bad_execs $binary"
        fi
      done
      if [ -n "$bad_execs" ]; then
        fail "the following executables contain dynamic-object references: $bad_execs"
      fi
    fi

    if [[ "${CI_JOB_NAME}" != *"windows"* ]] && [ -z "${CROSS_TARGET:-}" ] && [ -z "${REINSTALL_GHC:-}" ]

    then
      run_hadrian \
        test \
        --test-root-dirs=testsuite/tests/stage1 \
        --test-compiler=stage1 \
        ${TEST_WAYS[@]/#/--test-way=} \
        "runtest.opts+=${RUNTEST_ARGS:-}" || fail "hadrian stage1 test"
      info "STAGE1_TEST=$?"
    fi
}

# Smoke-test the cross-compiled Stage2 and Stage2 bindists using the emulator.
# For cross jobs with a working emulator this runs instead of `test_hadrian`
# as a separate validation step after the build.
function smoke_test() {
  check_msys2_deps _build/stage1/bin/ghc --version
  check_release_build

  if [[ "${CROSS_EMULATOR:-}" == "NOT_SET" ]]; then
    info "Cannot test cross-compiled build without CROSS_EMULATOR being set."
    return
  fi

  local instdir="$TOP/_build/install"
  local test_compiler="$instdir/bin/${cross_prefix}ghc$exe"
  install_bindist _build/bindist/ghc-*/ "$instdir"
  echo 'main = putStrLn "hello world"' > expected
  run "$test_compiler" -package ghc "$TOP/.gitlab/hello.hs" -o hello

  if [[ "${CROSS_TARGET:-no_cross_target}" =~ "mingw" ]]; then
    ${CROSS_EMULATOR:-} ./hello.exe > actual
  else
    ${CROSS_EMULATOR:-} ./hello > actual
  fi

  # We have to use `-w` to make the test more stable across supported
  # platforms, i.e. Windows:
  # $ cmp expected actual
  # differ: byte 30, line 1
  # $ diff expected actual
  # 1c1
  # < main = putStrLn "hello world"
  # ---
  # > main = putStrLn "hello world"
  run diff -w expected actual

  if [[ "${FINAL_CROSS_STAGE:-2}" == "3" ]]; then
    local stage3_dir
    stage3_dir="$(echo _build/bindist-stage3/ghc-*/)"
    local stage3_ghc="$stage3_dir/bin/ghc$exe"

    info "Smoke-testing stage3 compiler..."
    run ${CROSS_EMULATOR} "$stage3_ghc" --info > stage3-info
    cat stage3-info

    # The stage3 compiler is a native target compiler: it must not consider
    # itself a cross-compiler, and GHCi support must be compiled in when the
    # target supports it.
    grep -q '"cross compiling","NO"' stage3-info \
      || fail "stage3 compiler reports itself as cross-compiling"

    if grep -q '"Use interpreter","YES"' stage3-info; then
      echo 'ghci works' > ghci-expected
      ${CROSS_EMULATOR:-} "$stage3_ghc" -e 'putStrLn "ghci works"' > ghci-actual
      run diff -w ghci-expected ghci-actual
    fi

    run ${CROSS_EMULATOR} "$stage3_ghc" -package ghc "$TOP/.gitlab/hello.hs" -o hello-stage3

    if [[ "${CROSS_TARGET:-no_cross_target}" =~ "mingw" ]]; then
      ${CROSS_EMULATOR:-} ./hello-stage3.exe > actual-stage3
    else
      ${CROSS_EMULATOR:-} ./hello-stage3 > actual-stage3
    fi

    run diff -w expected actual-stage3
  fi
}

function test_hadrian() {
  # Extract the bindist tar built by the build job, if there is one
  # (bindists are always named $BIN_DIST_NAME.tar.xz). If there is no
  # bindist, we're testing an in-tree build (e.g. REINSTALL_GHC).
  local dist_dir="_build/bindist"
  local bindist_tar="${BIN_DIST_NAME:-}.tar.xz"
  if [[ -n "${BIN_DIST_NAME:-}" && -e "$bindist_tar" ]]; then
    mkdir -p "$dist_dir"
    tar -xf "$bindist_tar" -C "$dist_dir"
  fi

  check_release_build

  # GitLab's log viewer renders ANSI colors, but stdout here is not a tty,
  # so the driver must be told to emit them.
  RUNTEST_ARGS="${RUNTEST_ARGS:-} --force-colors"

  if [[ -n "${REINSTALL_GHC:-}" ]]; then
    info "Running with reinstall GHC $REINSTALL_GHC"
    run_hadrian \
      test \
      --test-root-dirs=testsuite/tests/stage1 \
      --test-compiler=stage-cabal \
      --test-root-dirs=testsuite/tests/perf \
      --test-root-dirs=testsuite/tests/typecheck \
      ${TEST_WAYS[@]/#/--test-way=} \
      "runtest.opts+=${RUNTEST_ARGS:-}" \
      "runtest.opts+=--unexpected-output-dir=$TOP/unexpected-test-output" \
      || fail "hadrian cabal-install test"
  else
    local instdir="$TOP/_build/install"
    local test_compiler="$instdir/bin/${cross_prefix}ghc$exe"
    install_bindist $dist_dir/ghc-*/ "$instdir"

    check_msys2_deps "$test_compiler" --version

    # Ensure the resulting compiler has the correct bignum-flavour,
    # except for cross-compilers as they may not support the interpreter
    if [ -z "${CROSS_TARGET:-}" ]
    then
      test_compiler_backend=$(${test_compiler} -e "GHC.Num.Backend.backendName")
      if [ $test_compiler_backend != "\"$BIGNUM_BACKEND\"" ]; then
        fail "Test compiler has a different BIGNUM_BACKEND ($test_compiler_backend) than requested ($BIGNUM_BACKEND)"
      fi
    else 
      info "CROSS_TARGET=$CROSS_TARGET"
    fi

    # If we are doing a release job, check the compiler can build a profiled executable
    if [ "${RELEASE_JOB:-}" == "yes" ]; then
      echo "main = print ()" > proftest.hs
      run ${test_compiler} -prof proftest.hs || fail "hadrian profiled libs test"
      rm proftest.hs
    fi

    run_hadrian \
      test \
      --summary-junit=./junit.xml \
      --test-have-intree-files \
      --test-compiler="${test_compiler}" \
      ${TEST_WAYS[@]/#/--test-way=} \
      "runtest.opts+=${RUNTEST_ARGS:-}" \
      "runtest.opts+=--unexpected-output-dir=$TOP/unexpected-test-output" \
      || fail "hadrian main testsuite"

    info "STAGE2_TEST=$?"
  fi
}

# Test a native binary distribution of a *target* platform (e.g. the stage3
# bindist produced by a cross build) on a runner of that target platform.
#
# Unlike `test_hadrian` this does not use Hadrian: a suitable cabal-install is
# not yet available for every target, so we bootstrap the toolchain from the
# provided bindist and drive the testsuite via the (make-based) testsuite
# driver in `testsuite/Makefile`.
function test_native() {
  if [ -z "${BIN_DIST_NAME:-}" ]; then
    fail "BIN_DIST_NAME not set"
  fi

  local dist_dir="_build/bindist"
  local instdir="$TOP/_build/install"
  local bindist_tar="${BIN_DIST_NAME}.tar.xz"
  if [ ! -e "$bindist_tar" ]; then
    fail "bindist $bindist_tar not found"
  fi

  # Install the bindist and use it as the bootstrap toolchain.
  start_section install-bindist-toolchain "Install bindist toolchain"
  mkdir -p "$dist_dir"
  tar -xf "$bindist_tar" -C "$dist_dir"
  install_bindist "$dist_dir"/ghc-*/ "$instdir"
  end_section install-bindist-toolchain

  # Minimal git configuration relied upon by the testsuite driver.
  git config user.email "ghc-ci@gitlab-haskell.org"
  git config user.name "GHC GitLab CI"
  git config gc.auto 0

  local test_compiler="$instdir/bin/ghc$exe"
  "$test_compiler" --info

  # The make-based testsuite takes one `--broken-test` per broken test.
  local broken_args=()
  for t in ${BROKEN_TESTS:-}; do
    broken_args+=("--broken-test=$t")
  done
  local extra_runtest_opts="--unexpected-output-dir=$TOP/unexpected-test-output"
  if [ ${#broken_args[@]} -gt 0 ]; then
    extra_runtest_opts="$extra_runtest_opts ${broken_args[*]}"
  fi

  # Slow native runners get a quadrupled timeout (default 300s), overridable
  # via TEST_TIMEOUT.
  local timeout="${TEST_TIMEOUT:-1200}"

  start_section test "Run testsuite (make)"
  run "${MAKE}" -C testsuite test \
    TEST_HC="$test_compiler" \
    THREADS="$cores" \
    JUNIT_FILE="$TOP/junit.xml" \
    TIMEOUT="$timeout" \
    EXTRA_RUNTEST_OPTS="$extra_runtest_opts"
  end_section test
}

function summarise_hi_files() {
  hi_files=$(find . -type f -name "*.hi" | sort)
  for iface in $hi_files; do echo "$iface  $($HC --show-iface "$iface" | grep "  ABI hash:")"; done | tee $OUT/abis
  for iface in $hi_files; do echo "$iface  $($HC --show-iface "$iface" | grep "  interface hash:")"; done | tee $OUT/interfaces
  for iface in $hi_files; do
      fname="$OUT/$(dirname "$iface")"
      mkdir -p "$fname"
      $HC --show-iface "$iface" > "$OUT/$iface"
  done
}

function summarise_o_files() {
  OBJDUMP=$(if test "$(uname)" == "Darwin"; then echo "objdump -m"; else echo "objdump"; fi)
  o_files=$(find . -type f -name "*.o" | sort)
  for o in $o_files; do
      fname="$OUT/objs/$(dirname "$o")"
      mkdir -p "$fname"
      # To later compare object dumps except for the first line which prints the file path
      $OBJDUMP --all-headers "$o" | tail -n+2 > "$OUT/objs/$o.all-headers"
      $OBJDUMP --disassemble-all "$o" | tail -n+2 > "$OUT/objs/$o.disassemble-all"
  done
}

function cabal_abi_test() {
  if [ -z "$OUT" ]; then
    fail "OUT not set"
  fi

  cp -r libraries/Cabal $DIR
  pushd $DIR
  echo $PWD

  start_section cabal-abi-test "Cabal ABI test: $OUT"
  mkdir -p "$OUT"
  "$HC" \
    -hidir tmp -odir tmp -fforce-recomp -haddock \
    -iCabal/Cabal/src -XHaskell2010 -XNoPolyKinds Distribution.Simple -j"$cores" \
    -fobject-determinism \
    "$@" 2>&1 | sed '1d' | tee $OUT/log
  summarise_hi_files
  summarise_o_files
  popd
  end_section cabal-abi-test
}

function cabal_test() {
  if [ -z "$OUT" ]; then
    fail "OUT not set"
  fi

  start_section cabal-test "Cabal test: $OUT"
  mkdir -p "$OUT"
  run "$HC" \
    -hidir tmp -odir tmp -fforce-recomp \
    -dumpdir "$OUT/dumps" -ddump-timings \
    -j"$cores" \
    +RTS --machine-readable "-t$OUT/rts.log" -RTS \
    -ilibraries/Cabal/Cabal/src -XHaskell2010 -XNoPolyKinds Distribution.Simple \
    "$@" 2>&1 | tee $OUT/log
  rm -Rf tmp
  end_section cabal-test
}

function run_perf_test() {
  if [ -z "$HC" ]; then
    fail "HC not set"
  fi

  mkdir -p out
  git -C libraries/Cabal/ rev-parse HEAD > out/cabal_commit
  $HC --print-project-git-commit-id > out/ghc_commit
  OUT=out/Cabal-O0 cabal_test -O0
  OUT=out/Cabal-O1 cabal_test -O1
  OUT=out/Cabal-O2 cabal_test -O2
}

function check_interfaces(){
  difference=$(diff "$1/$3" "$2/$3") || warn "diff failed"
  if [ -z "$difference" ]
   then
      info "$1 and $2 $3 match"
   else
     echo $difference
     for line in $(echo "$difference" | tr ' ' '\n' | grep ".hi" | sort | uniq); do
       diff "$1/$line" "$2/$line"
     done
     fail "$4"
  fi
}

function check_objects(){

  # Big fast check
  if diff -r "$1" "$2"
  then
    echo "Objects are the same"
  else
    echo "--------------------------------------------------------------------------------"
    echo "Comparing all objects (1. headers, 2. disassembly). Stopping at first failure..."
    echo "--------------------------------------------------------------------------------"

    pushd "$1" >/dev/null
    OBJ_DUMPS=$(find . -type f -name "*.all-headers" -or -name "*.disassemble-all")
    popd >/dev/null

    for dump in $OBJ_DUMPS
    do
      if diff "$1/$dump" "$2/$dump"
      then
        fail "Mismatched object: $dump"
      fi
    done

    fail "Some objects are mismatched, but theres no diff with --all-headers or --disassemble-all. Perhaps try objdump -s"
  fi

}

function abi_test() {
  for i in {1..10}; do info "iteration $i"; run_abi_test; done
}

function run_abi_test() {
  if [ -z "$HC" ]; then
    fail "HC not set"
  fi
  mkdir -p out
  OUT="$PWD/out/run1" DIR=$(mktemp -d XXXX-looooooooong) cabal_abi_test -O1 -haddock
  # Count uniques in reverse one of the runs to get more non-determinism exposed
  OUT="$PWD/out/run2" DIR=$(mktemp -d XXXX-short) cabal_abi_test -O1 -haddock -dunique-increment=-1 -dinitial-unique=16777215
  check_interfaces out/run1 out/run2 abis "Mismatched ABI hash"
  check_interfaces out/run1 out/run2 interfaces "Mismatched interface hashes"
  check_objects out/run1 out/run2
}

function save_test_output() {
    if [[ -d unexpected-test-output ]]; then
        tar -czf unexpected-test-output.tar.gz unexpected-test-output
    fi
}

function save_cache () {
  info "Storing cabal cache from $CABAL_DIR to $CABAL_CACHE..."
  rm -Rf "$CABAL_CACHE"
  if [[ "${CI_JOB_NAME}" == *"darwin"* ]]; then
    # -a makes APFS behave like a COW file system
    # From man CP(1)
    # copy files using clonefile(2).
    # Note that if clonefile(2) is not supported for the target filesystem,
    # then cp will fallback to using copyfile(2) instead to ensure the copy still succeeds.
    cp -Rcf "$CABAL_DIR" "$CABAL_CACHE"
  else
    cp -Rf "$CABAL_DIR" "$CABAL_CACHE"
  fi
}

function clean() {
  # When CI_DISPOSABLE_ENVIRONMENT is not true (e.g. using shell
  # executor on windows/macos), the project directory is not removed
  # by gitlab runner automatically after each job. To mitigate the
  # space leak, other than periodic cleaning on the runner host, we
  # also must aggressively cleanup build products, otherwise we run
  # into out of space errors too frequently.
  #
  # When CI_DISPOSABLE_ENVIRONMENT is true (using docker executor on
  # linux), the runner will do proper cleanup, so no need to do
  # anything here.
  #
  # The exclude list are the artifacts that we do expect to be
  # uploaded. Keep in sync with `jobArtifacts` in
  # `.gitlab/generate-ci/gen_ci.hs`!
  if [[ "${CI_DISPOSABLE_ENVIRONMENT:-}" != true ]]; then
    git submodule --quiet foreach --recursive git clean -xdfq
    git clean -xdfq \
      --exclude=ci_timings.txt \
      --exclude=ghc-*.tar.xz \
      --exclude=junit.xml \
      --exclude=_build/stage1/haddock-timing-files \
      --exclude=unexpected-test-output.tar.gz
  fi
}

function run_hadrian() {
  if [ -z "${BUILD_FLAVOUR:-}" ]; then
    fail "BUILD_FLAVOUR not set"
  fi
  read -r -a args <<< "${HADRIAN_ARGS:-}"
  if [ -n "${VERBOSE:-}" ]; then args+=("-V"); fi
  # Before running the compiler, unset variables gitlab env vars as these
  # can destabilise the performance test (see #20341)
  (unset $(compgen -v | grep -E '^(CI_|FF_|GITLAB_)');
    run "${HADRIAN_PATH:-hadrian/build-cabal}" \
      --flavour="$BUILD_FLAVOUR" \
      -j"$cores" \
      --broken-test="${BROKEN_TESTS:-}" \
      --bignum=$BIGNUM_BACKEND \
      "${args[@]+"${args[@]}"}" \
      "$@")
}

# A convenience function to allow debugging in the CI environment.
function shell() {
  local cmd="${@: 1}"
  if [ -z "$cmd" ]; then
    cmd="bash -i"
  fi
  run $cmd
}

function lint_author(){
  base=$1
  head=$2
  for email in $(git log --format='%ae' $base..$head); do
    if [ $email == "ghc-ci@gitlab-haskell.org" ];
    then
      fail "Commit has GHC CI author, please amend the author information."
    fi
  done
}

function lint_changelog() {
  # Cancel the job if there is a no-changelog label.
  if [[ ",${CI_MERGE_REQUEST_LABELS:-}," == *",no-changelog,"* ]]; then
    exit 0
  fi

  # Check that the MR adds or modifies at least one changelog entry.
  git fetch --depth=1 \
    "$CI_MERGE_REQUEST_PROJECT_URL" \
    "$CI_MERGE_REQUEST_DIFF_BASE_SHA"

  local entries
  entries=$(git diff --name-only --diff-filter=AM \
    "$CI_MERGE_REQUEST_DIFF_BASE_SHA..$CI_COMMIT_SHA" -- \
    'changelog.d/' | grep -v '^changelog.d/config$' || true)

  if [ -z "$entries" ]; then
    error "No changelog entry found in changelog.d/"
    echo "Please add a changelog entry file describing your user-facing changes,"
    echo "or add this MR to the 'mrs' field of an existing entry."
    echo "If this MR does not need a changelog entry, apply the 'no-changelog' label."
    exit 1
  fi
  echo "Found changelog entries: $entries"

  # Build changelog-d with the bootstrap compiler and validate all entries
  # (checks required fields, section names, and the MR number).
  local changelog_build_dir
  changelog_build_dir="$(mktemp -d)"
  "$GHC" -Werror \
    -package base \
    -package bytestring \
    -package Cabal-syntax \
    -package containers \
    -package directory \
    -package filepath \
    -package pretty \
    -outputdir "$changelog_build_dir" \
    -o "$changelog_build_dir/changelog-d" \
    utils/changelog-d/ChangelogD.hs
  "$changelog_build_dir/changelog-d" \
    changelog.d/ --validate --expect-mr "$CHANGELOG_EXPECT_MR"
}

function abi_of(){
  DIR=$(realpath $1)
  mkdir -p "$OUT"
  pushd $DIR
  summarise_hi_files
  popd
}

# Checks that the interfaces in folder $1 match the interfaces in folder $2
function compare_interfaces_of(){
  OUT=$PWD/out/run1 abi_of $1
  OUT=$PWD/out/run2 abi_of $2
  check_interfaces out/run1 out/run2 abis "Mismatched ABI hash"
  check_interfaces out/run1 out/run2 interfaces "Mismatched interface hashes"
}


setup_locale

# Platform-specific environment initialization
if [ -n "${HERMETIC:-}" ]; then
  export CABAL_DIR="$TOP/cabal"
  # We previously set HOME=/nonexistent but apparently nix wants $HOME to exist
  # so sadly we must settle for someplace writable.
  export HOME="$TOP/tmp-home"
else
  BIN_DIST_NAME="${BIN_DIST_NAME:-}"
  case "$(uname)" in
    MSYS_*|MINGW*) CABAL_DIR="$APPDATA/cabal" ;;
    *) CABAL_DIR="$HOME/.cabal" ;;
  esac
fi

case "$(uname)" in
  MSYS_*|MINGW*)
    exe=".exe"
    # N.B. cabal-install expects CABAL_DIR to be a Windows path
    CABAL_DIR="$(cygpath -w "$CABAL_DIR")"
    ;;
  Darwin*)
    exe=""
    ;;
  *)
    exe=""
    ;;
esac

MAKE="make"
TAR="tar"
case "$(uname)" in
  MSYS_*|MINGW*) mingw_init ;;
  Darwin) boot_triple="x86_64-apple-darwin" ;;
  FreeBSD)
    boot_triple="x86_64-portbld-freebsd"
    MAKE="gmake"
    TAR="gtar"
    ;;
  Linux) ;;
  *) fail "uname $(uname) is not supported" ;;
esac

if [ -n "${CROSS_TARGET:-}" ]; then
  info "Cross-compiling for $CROSS_TARGET..."
  target_triple="$CROSS_TARGET"
  cross_prefix="$target_triple-"
else
  cross_prefix=""
fi

echo "Branch name ${CI_MERGE_REQUEST_SOURCE_BRANCH_NAME:-}"
# Ignore performance improvements in @marge-bot batches.
# See #19562.
if [ "${CI_MERGE_REQUEST_SOURCE_BRANCH_NAME:-}" == "wip/marge_bot_batch_merge_job" ]; then
  if [ -z "${IGNORE_PERF_FAILURES:-}" ]; then
    IGNORE_PERF_FAILURES="decreases"
    echo "Ignoring perf failures"
  fi
fi
echo "CI_COMMIT_BRANCH: ${CI_COMMIT_BRANCH:-}"
echo "CI_PROJECT_PATH: ${CI_PROJECT_PATH:-}"
if [ "${CI_COMMIT_BRANCH:-}" == "master" ] &&  [ "${CI_PROJECT_PATH:-}" == "ghc/ghc" ]; then
  if [ -z "${IGNORE_PERF_FAILURES:-}" ]; then
    IGNORE_PERF_FAILURES="decreases"
    echo "Ignoring perf failures"
  fi
fi
if [ -n "${IGNORE_PERF_FAILURES:-}" ]; then
  RUNTEST_ARGS="${RUNTEST_ARGS:-} --ignore-perf-failures=$IGNORE_PERF_FAILURES"
fi

if [[ -z ${BIGNUM_BACKEND:-} ]]; then BIGNUM_BACKEND=gmp; fi

determine_metric_baseline

set_toolchain_paths

case ${1:-help} in
  help|usage) usage ;;
  setup) setup && cleanup_submodules ;;
  configure) time_it "configure" configure ;;
  build_hadrian) time_it "build" build_hadrian ;;
  # N.B. Always push notes, even if the build fails. Metrics from runs failing
  # a perf stat check are deliberately recorded too — discarding them would
  # bias the baseline towards whichever sample came first. Only correctness
  # failures record nothing.
  test_hadrian)
    fetch_perf_notes
    res=0
    time_it "test" test_hadrian || res=$?
    push_perf_notes
    exit $res ;;
  test_hadrian_stage1)
    res=0
    time_it "stage1 tests" test_hadrian_stage1 || res=$?
    exit $res ;;
  test_native) time_it "test-native" test_native ;;
  smoke_test) time_it "smoke-test" smoke_test ;;
  run_hadrian) shift; run_hadrian "$@" ;;
  perf_test) run_perf_test ;;
  abi_test) abi_test ;;
  cabal_test) cabal_test ;;
  lint_changelog) lint_changelog ;;
  lint_author) shift; lint_author "$@" ;;
  compare_interfaces_of) shift; compare_interfaces_of "$@" ;;
  clean) clean ;;
  save_test_output) save_test_output ;;
  save_cache) save_cache ;;
  shell) shift; shell "$@" ;;
  *) fail "unknown mode $1" ;;
esac
