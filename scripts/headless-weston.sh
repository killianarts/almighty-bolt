#!/usr/bin/env bash
# Run a command under a headless Weston of its own, with its own session and accessibility buses. For
# examples/linux-smoke.lisp's checks that need no person, under a second compositor, which leaves a
# window's frame to the app (libdecor), where sway draws it.
#   scripts/headless-weston.sh sbcl --non-interactive --load examples/linux-smoke.lisp
# TIMEOUT is the seconds the command may take (600). The command's status is this script's.
set -u

if [ -z "${BOLT_OWN_BUS:-}" ]; then
  export BOLT_OWN_BUS=1
  exec dbus-run-session -- "$0" "$@"
fi

XDG_RUNTIME_DIR=$(mktemp -d "${TMPDIR:-/tmp}/bolt-weston.XXXXXX")
export XDG_RUNTIME_DIR
chmod 700 "$XDG_RUNTIME_DIR"
export XDG_CONFIG_HOME="$XDG_RUNTIME_DIR/config" XDG_DATA_HOME="$XDG_RUNTIME_DIR/data"
mkdir -p "$XDG_CONFIG_HOME" "$XDG_DATA_HOME"
# The run has an accessibility bus of its own too, though the machine may say to use none.
unset NO_AT_BRIDGE DISPLAY SWAYSOCK

weston_pid=
cleanup() {
  [ -n "$weston_pid" ] && kill "$weston_pid" 2>/dev/null && wait "$weston_pid" 2>/dev/null
  fusermount3 -uz "$XDG_RUNTIME_DIR/doc" 2>/dev/null
  rm -rf "$XDG_RUNTIME_DIR" 2>/dev/null
}
trap cleanup EXIT

export WAYLAND_DISPLAY=wayland-bolt
env -u WAYLAND_DISPLAY weston --backend=headless --renderer=pixman --socket="$WAYLAND_DISPLAY" \
  --width=1200 --height=900 > "$XDG_RUNTIME_DIR/weston.log" 2>&1 &
weston_pid=$!
for _ in $(seq 100); do
  [ -S "$XDG_RUNTIME_DIR/$WAYLAND_DISPLAY" ] && break
  sleep 0.1
done
if [ ! -S "$XDG_RUNTIME_DIR/$WAYLAND_DISPLAY" ]; then
  echo "weston did not start:" >&2
  cat "$XDG_RUNTIME_DIR/weston.log" >&2
  exit 1
fi
export XDG_SESSION_TYPE=wayland
dbus-update-activation-environment WAYLAND_DISPLAY XDG_RUNTIME_DIR XDG_SESSION_TYPE XDG_CONFIG_HOME \
  XDG_DATA_HOME >/dev/null 2>&1

timeout -s KILL "${TIMEOUT:-600}" "$@"
