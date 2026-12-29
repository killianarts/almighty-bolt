#!/bin/bash
# Build BoltKit and its sample app for iOS.
#
#   native/ios/build.sh simulator     # build/ios/simulator/BoltSample.app, for an arm64 Mac
#   native/ios/build.sh device        # build/ios/device/BoltSample.app, not signed
#   native/ios/build.sh xcframework   # build/ios/BoltKit.xcframework, from both
#   native/ios/build.sh test          # the sample's UI tests, in the simulator BOLT_SIMULATOR names
#   native/ios/build.sh lib simulator|device
#                                     # libBoltKit.a alone, in the directory BOLT_OUT names, with
#                                     # debug information: what an app is linked with
#
# It needs an ECL built for each target, of the same version as the host's ecl:
#
#   ECL=path/to/host/ecl  ECL_IOS_SIM=path/to/ecl-ios-sim  ECL_IOS=path/to/ecl-ios
#
# BOLT_SYSTEM names the Lisp system whose apps go in the library, in place of the sample's.
# BOLT_RESOURCES names a directory of files to go into the app under its own name, where
# bolt:resource finds them ("assets/logo.png" for the directory assets). The sample's by default.
set -euo pipefail
cd "$(dirname "$0")/../.."

# The Command Line Tools alone have no iOS SDK.
if [[ -z ${DEVELOPER_DIR:-} && -d /Applications/Xcode.app ]]; then
  export DEVELOPER_DIR=/Applications/Xcode.app/Contents/Developer
fi
ECL=${ECL:-ecl}
SYSTEM=${BOLT_SYSTEM:-almighty-bolt/mobile-sample}
RESOURCES=${BOLT_RESOURCES-}
if [[ -z $RESOURCES && -z ${BOLT_SYSTEM:-} ]]; then
  RESOURCES=examples/bundle/assets
fi

library() {
  local which=$1 out=$2 sdk target prefix
  case $which in
    simulator) sdk=iphonesimulator; target=arm64-apple-ios15.0-simulator
               prefix=${ECL_IOS_SIM:?set ECL_IOS_SIM to an ECL built for the iOS Simulator} ;;
    device)    sdk=iphoneos; target=arm64-apple-ios15.0
               prefix=${ECL_IOS:?set ECL_IOS to an ECL built for iOS} ;;
  esac
  local objects=$out/objects-native
  mkdir -p "$out" "$objects"

  BOLT_TARGET=$prefix BOLT_OUT=$out/lisp/ BOLT_SYSTEM=$SYSTEM "$ECL" -norc -shell native/build.lisp

  local cc=(xcrun --sdk "$sdk" clang -target "$target" -O2 ${DEBUG_INFO-} -Inative/include -Inative/src
            -Inative/ios/BoltKit)
  local objc=("${cc[@]}" -fobjc-arc -fmodules -Wall -Wno-unused-function)
  "${cc[@]}" -w $("$prefix/bin/ecl-config" --cflags) -c native/src/bolt_mobile.c \
    -o "$objects/bolt_mobile.o"
  local source
  for source in native/ios/BoltKit/*.m; do
    "${objc[@]}" -c "$source" -o "$objects/$(basename "$source" .m).o"
  done

  # The shell and the C side as one object: the linker would leave a category that is alone in a
  # member of a static library out of an app that is not linked with -ObjC.
  "${cc[@]}" -nostdlib -r "$objects"/*.o -o "$out/BoltKit.o"

  # BoltKit as one library: the shell, the C side, the Lisp and ECL itself.
  xcrun --sdk "$sdk" libtool -static -no_warning_for_no_symbols -o "$out/libBoltKit.a" \
    "$out/BoltKit.o" "$out/lisp/libbolt_app.a" "$prefix"/lib/libecl.a "$prefix"/lib/libeclatomic.a \
    "$prefix"/lib/libeclgc.a "$prefix"/lib/libeclgmp.a
}

build() {
  local which=$1 sdk target
  case $which in
    simulator) sdk=iphonesimulator; target=arm64-apple-ios15.0-simulator ;;
    device)    sdk=iphoneos; target=arm64-apple-ios15.0 ;;
  esac
  local out=build/ios/$which
  local app=$out/BoltSample.app
  library "$which" "$out"
  mkdir -p "$app"
  local objc=(xcrun --sdk "$sdk" clang -target "$target" -O2 -Inative/include -Inative/src
              -Inative/ios/BoltKit -fobjc-arc -fmodules -Wall -Wno-unused-function)

  # The sample takes pushed code (-BoltReload) only in a build for the Simulator.
  local debug=0
  [[ $which == simulator ]] && debug=1
  "${objc[@]}" -DDEBUG=$debug native/ios/Sample/main.m "$out/libBoltKit.a" -lm \
    -framework Foundation -framework UIKit -framework Metal -framework QuartzCore \
    -framework CoreText -framework CoreGraphics -framework UniformTypeIdentifiers \
    -framework PhotosUI -framework AuthenticationServices \
    -o "$app/BoltSample"
  cp native/ios/Sample/Info.plist "$app/Info.plist"
  [[ -z $RESOURCES ]] || cp -R "$RESOURCES" "$app/"
  if [[ $which == simulator ]]; then
    codesign --force --sign - "$app" >/dev/null 2>&1
  fi
  echo "Built $app"
}

case ${1:-simulator} in
  simulator|device) build "${1:-simulator}" ;;
  lib) DEBUG_INFO=-g
       library "${2:?lib simulator|device}" "${BOLT_OUT:?set BOLT_OUT to where the library goes}" ;;
  xcframework)
    build simulator
    build device
    rm -rf build/ios/BoltKit.xcframework
    mkdir -p build/ios/include
    cp native/include/bolt_mobile.h native/ios/BoltKit/BoltView.h build/ios/include/
    xcodebuild -create-xcframework \
      -library build/ios/simulator/libBoltKit.a -headers build/ios/include \
      -library build/ios/device/libBoltKit.a -headers build/ios/include \
      -output build/ios/BoltKit.xcframework ;;
  test)
    build simulator
    xcodebuild test -project native/ios/Sample/BoltSample.xcodeproj -scheme BoltSample \
      -destination "platform=iOS Simulator,${BOLT_SIMULATOR:-name=iPhone 16}" \
      -parallel-testing-enabled NO -derivedDataPath build/ios/derived ;;
  *) echo "usage: $0 simulator|device|xcframework|test|lib" >&2; exit 2 ;;
esac
