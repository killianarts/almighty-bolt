#!/bin/sh
# Build ECL, which the mobile libraries need: for this Mac, and from that one for iOS and Android.
# Run on a Mac, host first (a cross build runs the host's ecl, of the same version):
#
#   native/build-ecl.sh DIR host       # DIR/ecl-host
#   native/build-ecl.sh DIR ios-sim    # DIR/ecl-ios-sim
#   native/build-ecl.sh DIR ios        # DIR/ecl-ios
#   native/build-ecl.sh DIR android    # DIR/ecl-android, with the NDK that ANDROID_NDK_HOME names
#
# The source, ecl-26.5.5.tgz from https://ecl.common-lisp.dev/, is to be in DIR/downloads/ecl/.
set -eu

T=$1
target=$2
version=26.5.5
work=$T/build/$target
prefix=$T/ecl-$target
log=$T/logs/ecl-$target.log

mkdir -p "$T/logs" "$T/build"
[ ! -e "$work" ] || { echo "$work is there already: move it away to build again" >&2; exit 1; }
mkdir "$work"
tar -xzf "$T/downloads/ecl/ecl-$version.tgz" -C "$work"
cd "$work/ecl-$version"

export DEVELOPER_DIR="${DEVELOPER_DIR:-/Applications/Xcode.app/Contents/Developer}"
# A shell's own flags would be written into what a cross build tells the compiler.
unset CPPFLAGS CFLAGS CXXFLAGS LDFLAGS

case $target in
host)
    set -- --prefix="$prefix"
    ;;
ios | ios-sim)
    if [ "$target" = ios ]; then
        sdk=iphoneos
        minimum=-miphoneos-version-min=15.0
    else
        sdk=iphonesimulator
        minimum=-mios-simulator-version-min=15.0
    fi
    sysroot=$(xcrun --sdk $sdk --show-sdk-path)
    CC=$(xcrun --sdk $sdk -f clang)
    CXX=$(xcrun --sdk $sdk -f clang++)
    export CC CXX
    flags="-arch arm64 $minimum -isysroot $sysroot"
    export CFLAGS="$flags -pipe -O2 -DNO_ASM -DGC_DISABLE_INCREMENTAL -DECL_RWLOCK -Wno-trigraphs -fvisibility=hidden"
    export CXXFLAGS="$CFLAGS"
    export LDFLAGS="$flags"
    export LIBS="-framework Foundation"
    export ECL_TO_RUN="$T/ecl-host/bin/ecl"
    set -- --host=aarch64-apple-darwin --prefix="$prefix" --disable-c99complex --disable-shared \
        --with-cross-config="$PWD/src/util/iOS-arm64.cross_config"
    ;;
android)
    ndk=${ANDROID_NDK_HOME:?set ANDROID_NDK_HOME to the Android NDK}
    # The one the NDK has for this machine: darwin-x86_64 or linux-x86_64.
    toolchain=$(echo "$ndk"/toolchains/llvm/prebuilt/*)
    export CC="$toolchain/bin/clang --target=aarch64-linux-android29"
    export CXX="$toolchain/bin/clang++ --target=aarch64-linux-android29"
    export LD="$toolchain/bin/ld"
    export AR="$toolchain/bin/llvm-ar"
    export RANLIB="$toolchain/bin/llvm-ranlib"
    # Android 15 devices may have 16 KB pages.
    export LDFLAGS="-Wl,-z,max-page-size=16384"
    export ECL_TO_RUN="$T/ecl-host/bin/ecl"
    set -- --host=aarch64-linux-android --prefix="$prefix" --disable-c99complex \
        --with-cross-config="$PWD/src/util/android-arm64.cross_config"
    ;;
*)
    echo "unknown target $target" >&2
    exit 1
    ;;
esac

echo "configuring ($log)"
nice -n 10 ./configure "$@" >"$log" 2>&1 || { tail -30 "$log"; exit 1; }
echo "building"
nice -n 10 make -j4 >>"$log" 2>&1 || { grep -nE 'error:|Error [0-9]' "$log" | head -20; tail -30 "$log"; exit 1; }
nice -n 10 make install >>"$log" 2>&1 || { tail -30 "$log"; exit 1; }
echo "installed $prefix"
ls "$prefix/lib" | head
