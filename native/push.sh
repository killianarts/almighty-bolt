#!/bin/bash
# Send source to a sample app that is running, which loads it and is made again with its state kept.
#
#   native/push.sh ios FILE...       # into the Simulator: BOLT_SIMULATOR names which (booted)
#   native/push.sh android FILE...   # into the emulator or device adb has (ANDROID_SERIAL names which)
#
# The app is to have been launched to take it: -BoltReload YES on iOS, the extra BoltReload on
# Android. BOLT_BUNDLE names the app, if not the sample. Files are loaded in the order given.
set -euo pipefail

usage() { echo "usage: $0 ios|android FILE.lisp..." >&2; exit 2; }
[[ $# -ge 2 ]] || usage
platform=$1
shift
bundle=${BOLT_BUNDLE:-com.almightylisp.bolt.sample}
# The app loads in the names' order, and takes each away when it has.
stamp=$(date +%s)
number=0

if [[ $platform == ios ]]; then
  if [[ -z ${DEVELOPER_DIR:-} && -d /Applications/Xcode.app ]]; then
    export DEVELOPER_DIR=/Applications/Xcode.app/Contents/Developer
  fi
  data=$(xcrun simctl get_app_container "${BOLT_SIMULATOR:-booted}" "$bundle" data)
  mkdir -p "$data/Documents/reload"
elif [[ $platform != android ]]; then
  usage
fi

for file in "$@"; do
  [[ -f $file ]] || { echo "$0: no file $file" >&2; exit 1; }
  name=$(printf '%s-%03d-%s' "$stamp" $number "$(basename "$file")" | tr -c 'A-Za-z0-9._-' '_')
  number=$((number + 1))
  # Written under another name and then renamed, so the app never loads half of it.
  if [[ $platform == ios ]]; then
    cp "$file" "$data/Documents/reload/$name.tmp"
    mv "$data/Documents/reload/$name.tmp" "$data/Documents/reload/$name"
  else
    # -T: no terminal, which would change the line endings of what goes in.
    adb shell -T "run-as $bundle sh -c 'mkdir -p files/reload && cat > files/reload/$name.tmp && mv files/reload/$name.tmp files/reload/$name'" < "$file"
  fi
  echo "Sent $file"
done
