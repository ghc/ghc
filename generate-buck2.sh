#!/bin/sh
# Generate the buck2 build of GHC with `cabal buck2`, after ./configure: stage0
# (cabal.project) is built by the GHC that configure was given (--with-ghc),
# and stage1 (cabal.project.stage1) by the GHC that the build makes.
#
# Further arguments are passed to `cabal buck2` (--keep-going, say). To use a
# cabal-buck2 that isn't `cabal buck2` (a development build), set CABAL_BUCK2
# to its executable.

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

# The header that gives C code the version of GHC (__GLASGOW_HASKELL__ and
# MIN_VERSION_GLASGOW_HASKELL, for example). The RTS's C files include it, and
# so does C code that includes the RTS's headers. GHC passes it to the C
# preprocessor when it preprocesses Haskell code.
generate_file rts/include/ghcversion.h rts/include/ghcversion.h.in \
    -e "s|@ProjectVersionInt@|$project_version_int|g" \
    -e "s|@ProjectPatchLevel1@|$project_patch_level1|g" \
    -e "s|@ProjectPatchLevel2@|$project_patch_level2|g"

if [ -n "${CABAL_BUCK2:-}" ]; then
    set -- "$CABAL_BUCK2" buck2 "$@"
else
    set -- cabal buck2 "$@"
fi

exec "$@" \
    --with-compiler="$ghc" \
    --enable-custom-setup \
    --later-stage "stage1:$(cat VERSION):cabal.project.stage1"
