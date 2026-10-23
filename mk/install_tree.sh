#!/bin/sh

# Batches installs to prevent a great many process spawns, slowing down installs.
#
# $1 = kind of tree: "lib" or "data"
# $2 = source directory
# $3 = destination directory
#
# In a "data" tree every file is installed with INSTALL_DATA. In a "lib" tree
# the command depends on the file's extension. E.g., installed .a files are passed
# to RANLIB_CMD and installed .dll files to STRIP_CMD.

set -e

# The commands to use, as set by the bindist Makefile.
: "${FIND:?}" "${INSTALL_DIR:?}" "${INSTALL_DATA:?}" "${INSTALL_PROGRAM:?}" \
  "${INSTALL_SHLIB:?}" "${INSTALL_SCRIPT:?}" "${RANLIB_CMD:?}" "${STRIP_CMD:?}"

tree_kind=$1
src=$2
dest=$3

# The maximum number of files per `install` call. This keeps command lines well
# below the length limits of every host, including the 32K characters of a
# Windows command line.
batch_max=200

# install_batch KIND DIR FILE...: install FILEs of the given kind, which all
# live in source directory DIR.
install_batch () {
    b_kind=$1
    b_dir=$2
    shift 2
    $INSTALL_DIR "$dest/$b_dir"
    case $b_kind in
      data)
        $INSTALL_DATA "$@" "$dest/$b_dir" ;;
      archive)
        $INSTALL_DATA "$@" "$dest/$b_dir"
        for b_file in "$@"; do $RANLIB_CMD "$dest/$b_file"; done ;;
      program)
        $INSTALL_PROGRAM "$@" "$dest/$b_dir"
        for b_file in "$@"; do $STRIP_CMD "$dest/$b_file"; done ;;
      shlib)
        $INSTALL_SHLIB "$@" "$dest/$b_dir" ;;
      script)
        $INSTALL_SCRIPT "$@" "$dest/$b_dir" ;;
    esac
}

tab=$(printf '\t')

# List the files as "DIR<tab>NAME", sorted so that the files of a directory
# are adjacent: `find` lists the files of a directory's subdirectories in
# between its own files, and so does plain sorting, because "/" sorts after
# characters like "." and "-".
cd "$src"
$FIND . -type f | sed "s|\(.*\)/|\1$tab|" | LC_ALL=C sort | {
    # The current batch is in "$@", the only list in POSIX sh that keeps
    # file names with spaces intact.
    set --
    while IFS=$tab read -r dir name; do
        case $tree_kind:$name in
          lib:*.a)               kind=archive ;;
          lib:*.dll)             kind=program ;;
          lib:*.so|lib:*.dylib)  kind=shlib ;;
          lib:*.mjs)             kind=script ;;
          *)                     kind=data ;;
        esac
        if [ "$kind" != "$batch_kind" ] || [ "$dir" != "$batch_dir" ] \
                || [ $# -ge $batch_max ]; then
            if [ $# -gt 0 ]; then
                install_batch "$batch_kind" "$batch_dir" "$@"
            fi
            set --
            batch_kind=$kind
            batch_dir=$dir
        fi
        set -- "$@" "$dir/$name"
    done
    if [ $# -gt 0 ]; then
        install_batch "$batch_kind" "$batch_dir" "$@"
    fi
}
