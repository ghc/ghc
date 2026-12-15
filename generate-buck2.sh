#!/bin/sh
# Generate the buck2 build of GHC with `cabal buck2`, after ./configure: stage0
# (cabal.project) is built by the GHC that configure was given (--with-ghc),
# and stage1 (cabal.project.stage1) by the GHC that the build makes.
#
# Further arguments are passed to `cabal buck2` (--keep-going, say).
#
# cabal-buck2 is built from the utils/cabal-buck2 submodule, by the same GHC,
# because the build needs the release of cabal-buck2 that matches the
# haskell-buck2 in buck2/. To use another cabal-buck2 (a development build,
# say), set CABAL_BUCK2 to its executable.

set -eu

cd "$(dirname "$0")"

config=hadrian/cfg/system.config
if [ ! -f "$config" ] || [ ! -f VERSION ]; then
    echo "$0: run ./configure first" >&2
    exit 1
fi

# The value of a setting in the configuration that ./configure wrote.
config_value() {
    value=$(sed -n "s/^$1 *= *//p" "$config")
    if [ -z "$value" ]; then
        echo "$0: $config has no $1: re-run ./configure" >&2
        exit 1
    fi
    echo "$value"
}

# The stage1 packages are built for the target, so their flags come from
# the target's configuration. These are the files that Hadrian reads for
# them, and ./configure writes them too.
target_config=hadrian/cfg/system.config.target
target_description=hadrian/cfg/default.target

# A Cabal flag for a setting of the target's configuration: +FLAG if the
# setting is YES, and -FLAG otherwise. As in Hadrian, an empty setting means
# NO, but a missing one is an error.
config_flag() {
    if ! grep -q "^$2 *=" "$target_config"; then
        echo "$0: $target_config has no $2: re-run ./configure" >&2
        exit 1
    fi
    if [ "$(sed -n "s/^$2 *= *//p" "$target_config")" = YES ]; then
        echo "+$1"
    else
        echo "-$1"
    fi
}

# A Cabal flag for a field of the target description (the Target record of
# ghc-toolchain): +FLAG if the field is True, or if it is a Maybe that is
# Just something, and -FLAG if the field is False or Nothing.
target_flag() {
    value=$(sed -n "s/^, $2 = //p" "$target_description")
    case "$value" in
        True|Just*) echo "+$1" ;;
        False|Nothing) echo "-$1" ;;
        *)
            echo "$0: $target_description has no $2: re-run ./configure" >&2
            exit 1
            ;;
    esac
}

ghc=$(config_value system-ghc)
project_version=$(config_value project-version)
project_version_munged=$(config_value project-version-munged)
project_version_for_lib=$(config_value project-version-for-lib)
project_version_int=$(config_value project-version-int)
project_patch_level1=$(config_value project-patch-level1)
project_patch_level2=$(config_value project-patch-level2)

# Generate a file from its template, with the substitutions that Hadrian
# makes (see templateRules in hadrian/src/Rules/Generate.hs), so that the file
# is the same whichever of the two generated it. Further arguments are more
# sed expressions. The file is only written if its contents change, so that
# cabal and buck2 don't see a change when there isn't one.
generate_file() {
    output=$1
    template=$2
    shift 2
    sed -e "s|@ProjectVersion@|$project_version|g" \
        -e "s|@ProjectVersionMunged@|$project_version_munged|g" \
        -e "s|@ProjectVersionForLib@|$project_version_for_lib|g" \
        "$@" "$template" > "$output.tmp"
    if cmp -s "$output.tmp" "$output"; then
        rm -f "$output.tmp"
    else
        mv "$output.tmp" "$output"
    fi
}

# The .cabal files of the packages whose version is GHC's own. These are
# generated here rather than by ./configure, so that a change to a template
# doesn't need ./configure to be run again.
for cabal_file in \
    compiler/ghc.cabal \
    driver/ghci/ghci-wrapper.cabal \
    ghc/ghc-bin.cabal \
    libraries/base/base.cabal \
    libraries/ghc-boot/ghc-boot.cabal \
    libraries/ghc-experimental/ghc-experimental.cabal \
    libraries/ghc-heap/ghc-heap.cabal \
    libraries/ghc-internal/ghc-internal.cabal \
    libraries/ghci/ghci.cabal \
    libraries/template-haskell/template-haskell.cabal \
    utils/ghc-pkg/ghc-pkg.cabal \
    utils/remote-iserv/remote-iserv.cabal \
    utils/runghc/runghc.cabal
do
    generate_file "$cabal_file" "$cabal_file.in"
done

# ghc-boot-th and ghc-boot-th-next come from one template. Each has its own
# package name suffix and source directory: see Note [Bootstrapping Template
# Haskell].
generate_file libraries/ghc-boot-th/ghc-boot-th.cabal \
    libraries/ghc-boot-th/ghc-boot-th.cabal.in \
    -e 's|@Suffix@||g' -e 's|@SourceRoot@|.|g'
generate_file libraries/ghc-boot-th-next/ghc-boot-th-next.cabal \
    libraries/ghc-boot-th/ghc-boot-th.cabal.in \
    -e 's|@Suffix@|-next|g' -e 's|@SourceRoot@|ghc-boot-th|g'

# The version of GHC, for the buck2 build. The names of GHC's libraries
# include it, for example.
generate_file toolchains/version.bzl toolchains/version.bzl.in

# The project file of the stage1 packages, which `cabal buck2 --later-stage`
# reads. The flags of rts and ghc-internal that depend on the target are
# those that Hadrian gives them (see rtsPackageArgs and ghcInternalArgs in
# hadrian/src/Settings/Packages.hs).
rts_flags="$(config_flag librt use-lib-rt) \
$(config_flag use-system-libffi use-system-ffi) \
$(target_flag libffi-adjustors tgtUseLibffiForAdjustors) \
$(config_flag libbfd use-lib-bfd) \
$(config_flag need-atomic need-libatomic) \
$(target_flag libdw tgtRTSWithLibdw) \
$(config_flag libnuma use-lib-numa) \
$(config_flag libzstd use-lib-zstd) \
$(config_flag static-libzstd static-lib-zstd) \
$(target_flag leading-underscore tgtSymbolsHaveLeadingUnderscore) \
$(target_flag unregisterised tgtUnregisterised) \
$(target_flag tables-next-to-code tgtTablesNextToCode)"
ghc_internal_flags=$(config_flag need-atomic need-libatomic)
generate_file cabal.project.stage1 cabal.project.stage1.in \
    -e "s|@RtsCabalFlags@|$rts_flags|g" \
    -e "s|@GhcInternalCabalFlags@|$ghc_internal_flags|g"

# The header that gives C code the version of GHC (__GLASGOW_HASKELL__ and
# MIN_VERSION_GLASGOW_HASKELL, for example). The RTS's C files include it, and
# so does C code that includes the RTS's headers. GHC passes it to the C
# preprocessor when it preprocesses Haskell code.
generate_file rts/include/ghcversion.h rts/include/ghcversion.h.in \
    -e "s|@ProjectVersionInt@|$project_version_int|g" \
    -e "s|@ProjectPatchLevel1@|$project_patch_level1|g" \
    -e "s|@ProjectPatchLevel2@|$project_patch_level2|g"

if [ -z "${CABAL_BUCK2:-}" ]; then
    cabal_buck2_dir=utils/cabal-buck2
    if [ ! -f "$cabal_buck2_dir/cabal-buck2.cabal" ]; then
        echo "$0: $cabal_buck2_dir is empty: run git submodule update --init" >&2
        exit 1
    fi
    # cabal-buck2 has its own cabal.project, so this doesn't use GHC's. The
    # first build takes a while, because it builds cabal-install too.
    (cd "$cabal_buck2_dir" && cabal build --with-compiler="$ghc" exe:cabal-buck2)
    CABAL_BUCK2=$(cd "$cabal_buck2_dir" &&
        cabal list-bin --with-compiler="$ghc" exe:cabal-buck2)
fi

# cabal-buck2 is a Cabal external command, which cabal runs with the name of
# the command as its first argument.
set -- "$CABAL_BUCK2" buck2 "$@"

exec "$@" \
    --with-compiler="$ghc" \
    --enable-custom-setup \
    --later-stage "stage1:$(cat VERSION):cabal.project.stage1"
