#!/bin/bash
# Build BoltKit and its sample app for Android, for arm64.
#
#   native/android/build.sh            # the sample's APK, and libboltkit.so
#   native/android/build.sh aar        # build/android/gradle/boltkit/outputs/aar/
#   native/android/build.sh test       # the sample's tests, on the device or emulator adb has
#   native/android/build.sh lib        # the two libraries alone, under the directory BOLT_OUT names,
#                                      # with their symbols: what an app is packaged with
#
# It needs an ECL built for Android (native/build-ecl.sh), of the same version as the host's ecl,
# the NDK, the SDK, Gradle, and the sources of HarfBuzz and FreeType:
#
#   ECL=path/to/host/ecl  ECL_ANDROID=path/to/ecl-android  ANDROID_HOME=path/to/sdk
#   ANDROID_NDK_HOME=path/to/ndk  HARFBUZZ_SRC=path/to/harfbuzz  FREETYPE_SRC=path/to/freetype
#
# BOLT_SYSTEM names the Lisp system whose apps go in the library, in place of the sample's.
# BOLT_RESOURCES names a directory of files to go into the sample's APK under its own name, where
# bolt:resource finds them ("assets/logo.png" for the directory assets). The sample's by default.
set -euo pipefail
cd "$(dirname "$0")/../.."
root=$PWD

ECL=${ECL:-ecl}
GRADLE=${GRADLE:-gradle}
SYSTEM=${BOLT_SYSTEM:-almighty-bolt/mobile-sample}
: "${ECL_ANDROID:?set ECL_ANDROID to an ECL built for Android}"
: "${ANDROID_HOME:?set ANDROID_HOME to the Android SDK}"
: "${ANDROID_NDK_HOME:?set ANDROID_NDK_HOME to the Android NDK}"
: "${HARFBUZZ_SRC:?set HARFBUZZ_SRC to the sources of HarfBuzz}"
: "${FREETYPE_SRC:?set FREETYPE_SRC to the sources of FreeType}"
export ANDROID_HOME

tools=("$ANDROID_NDK_HOME"/toolchains/llvm/prebuilt/*/bin)
bin=${tools[0]}
# 31 (Android 12) is the first whose NDK has ICU, for which way text runs and where lines break.
cc=("$bin/clang" --target=aarch64-linux-android31 -O2 -fPIC)
cxx=("$bin/clang++" --target=aarch64-linux-android31 -O2 -fPIC -fno-exceptions -fno-rtti)

out=build/android/arm64
libs=build/android/jniLibs/arm64-v8a
debug_info=()
if [[ ${1:-} == lib ]]; then
  : "${BOLT_OUT:?set BOLT_OUT to where the libraries go}"
  out=$BOLT_OUT/arm64
  libs=$BOLT_OUT/jniLibs/arm64-v8a
  # Gradle strips them, and keeps what it took off for the store's crash reports.
  debug_info=(-g)
fi
jni=native/android/boltkit/jni
mkdir -p "$out/deps" "$out/objects" "$libs"

cc+=(${debug_info[@]+"${debug_info[@]}"})
cxx+=(${debug_info[@]+"${debug_info[@]}"})

# HarfBuzz and FreeType, only what text.c asks of them. Built once.
if [[ ! -f $out/deps/libharfbuzz.a ]]; then
  for source in harfbuzz hb-raster-draw hb-raster-image hb-raster-paint; do
    "${cxx[@]}" -w -I"$HARFBUZZ_SRC/src" -c "$HARFBUZZ_SRC/src/$source.cc" -o "$out/deps/$source.o"
  done
  "$bin/llvm-ar" rcs "$out/deps/libharfbuzz.a" "$out"/deps/harfbuzz.o "$out"/deps/hb-raster-*.o
fi
if [[ ! -f $out/deps/libfreetype.a ]]; then
  mkdir -p "$out/deps/freetype"
  for source in base/ftbase base/ftinit base/ftsystem base/ftdebug base/ftmm base/ftbitmap \
                base/ftbbox base/ftglyph truetype/truetype cff/cff sfnt/sfnt psaux/psaux \
                psnames/psnames pshinter/pshinter smooth/smooth gzip/ftgzip; do
    "${cc[@]}" -w -DFT2_BUILD_LIBRARY '-DFT_CONFIG_MODULES_H=<bolt_ftmodule.h>' -I"$jni" \
      -I"$FREETYPE_SRC/include" -c "$FREETYPE_SRC/src/$source.c" \
      -o "$out/deps/freetype/$(basename "$source").o"
  done
  "$bin/llvm-ar" rcs "$out/deps/libfreetype.a" "$out"/deps/freetype/*.o
fi

BOLT_TARGET=$ECL_ANDROID BOLT_OUT=$out/lisp/ BOLT_SYSTEM=$SYSTEM "$ECL" -norc -shell native/build.lisp

include=(-Inative/include -Inative/src -I"$jni")
"${cc[@]}" -w "${include[@]}" $("$ECL_ANDROID/bin/ecl-config" --cflags) \
  -c native/src/bolt_mobile.c -o "$out/objects/bolt_mobile.o"
for source in shell text render; do
  "${cc[@]}" -Wall -Wno-unused-parameter "${include[@]}" -I"$HARFBUZZ_SRC/src" \
    -I"$FREETYPE_SRC/include" -c "$jni/$source.c" -o "$out/objects/$source.o"
done

# The shell, the C side and the Lisp as one library; ECL stays the shared one it was built as.
"${cxx[@]}" -shared -static-libstdc++ -o "$libs/libboltkit.so" "$out"/objects/*.o \
  "$out/lisp/libbolt_app.a" "$out/deps/libharfbuzz.a" "$out/deps/libfreetype.a" \
  -L"$ECL_ANDROID/lib" -lecl -landroid -ljnigraphics -lEGL -lGLESv3 -llog -licu -lm \
  -Wl,-soname,libboltkit.so -Wl,--no-undefined -Wl,-z,max-page-size=16384
cp "$ECL_ANDROID/lib/libecl.so" "$libs/libecl.so"
if [[ ${1:-} == lib ]]; then
  echo "Built $libs/libboltkit.so"
  exit 0
fi
"$bin/llvm-strip" --strip-unneeded "$libs/libboltkit.so" "$libs/libecl.so"
echo "Built $libs/libboltkit.so"

# What the app carries, under assets/bolt-resources/, which BoltKit unpacks when the app starts.
resources=${BOLT_RESOURCES-}
if [[ -z $resources && -z ${BOLT_SYSTEM:-} ]]; then
  resources=examples/bundle/assets
fi
if [[ -n $resources ]]; then
  mkdir -p build/android/assets/bolt-resources
  cp -R "$resources" build/android/assets/bolt-resources/
fi

gradle=("$GRADLE" -p native/android --project-cache-dir "$root/build/android/gradle-cache")
case ${1:-apk} in
  apk) "${gradle[@]}" :sample:assembleDebug
       echo "Built build/android/gradle/sample/outputs/apk/debug/sample-debug.apk" ;;
  aar) "${gradle[@]}" :boltkit:assembleRelease ;;
  test) "${gradle[@]}" :sample:connectedDebugAndroidTest ;;
  *) echo "usage: $0 [apk|aar|test|lib]" >&2; exit 2 ;;
esac
