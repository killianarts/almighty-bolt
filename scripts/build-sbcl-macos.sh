#!/bin/sh
# Build the SBCL that a macOS app ships with: one that runs on a Mac older than this one and without
# Homebrew. Homebrew's is built for the macOS it was installed on and links Homebrew's zstd.
#
#   scripts/build-sbcl-macos.sh SOURCE PREFIX
#
# SOURCE is SBCL's source, a directory or a .tar.gz or .tar.bz2 of it (https://www.sbcl.org/platform-table.html
# or a tag of github.com/sbcl/sbcl). PREFIX is where it is installed; give the bundler the runtime
# with BOLT_SBCL=PREFIX/bin/sbcl.
#
#   DEPLOYMENT_TARGET=13.0   the oldest macOS it is to run on
#   ZSTD_PREFIX=dir          a zstd built as a static library for that target (dir/lib/libzstd.a,
#                            dir/include/zstd.h), to compress the core. Without it the core is
#                            saved uncompressed, and the .dmg compresses it all the same.
#   XC_HOST=...              the Lisp that builds it (sbcl --no-sysinit --no-userinit)
set -eu

[ $# -eq 2 ] || { echo "usage: $0 SOURCE PREFIX" >&2; exit 2; }
source=$1
mkdir -p "$2"
prefix=$(cd "$2" && pwd)
target=${DEPLOYMENT_TARGET:-13.0}
host=${XC_HOST:-sbcl --no-sysinit --no-userinit}
work=$(mktemp -d "${TMPDIR:-/tmp}/sbcl-release.XXXXXX")
trap 'rm -rf "$work"' EXIT

if [ -d "$source" ]; then
  cp -R "$source" "$work/sbcl"
else
  mkdir "$work/sbcl"
  tar -xf "$source" -C "$work/sbcl" --strip-components 1
fi
cd "$work/sbcl"

# Both names: clang reads the first, and SBCL's own makefiles the second.
export MACOSX_DEPLOYMENT_TARGET="$target"
export SBCL_MACOSX_VERSION_MIN="$target"

options=--without-sb-core-compression
if [ -n "${ZSTD_PREFIX:-}" ]; then
  [ -f "$ZSTD_PREFIX/lib/libzstd.a" ] || { echo "there is no $ZSTD_PREFIX/lib/libzstd.a" >&2; exit 1; }
  options=--with-sb-core-compression
  # A directory with only the static library in it, so that the linker cannot take a dynamic one.
  mkdir "$work/zstd"
  cp "$ZSTD_PREFIX/lib/libzstd.a" "$work/zstd/"
  export LIBRARY_PATH="$work/zstd"
  export CPATH="$ZSTD_PREFIX/include"
  # The makefile adds Homebrew's lib directory, where the dynamic library is, if there is one.
  sed -i.bak '/opt\/homebrew/,/^endif/d' src/runtime/Config.arm64-darwin
fi

log="$prefix/build.log"
echo "building SBCL for macOS $target (log: $log)"
if ! sh make.sh --prefix="$prefix" --xc-host="$host" $options >"$log" 2>&1; then
  tail -40 "$log" >&2
  exit 1
fi
INSTALL_ROOT="$prefix" sh install.sh >>"$log" 2>&1 || { tail -20 "$log" >&2; exit 1; }

echo "installed $prefix/bin/sbcl"
otool -l "$prefix/bin/sbcl" | awk '/LC_BUILD_VERSION/{f=1} f && /minos/{print "  runs on macOS " $2 " and later"; exit}'
otool -L "$prefix/bin/sbcl" | tail -n +2 | awk '{print "  links " $1}'
