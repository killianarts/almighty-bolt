#!/usr/bin/env bash
# Run a command under a compositor of its own: a headless sway with one 1200 by 900 output
# (HEADLESS-1, a size that is a whole number of points at the scales 1, 1.25, 1.5 and 2) and a session bus of its own, so that nothing of the person's session is touched.
# For examples/linux-smoke.lisp, and for anything else that opens a window on a machine with no screen.
#   scripts/headless-sway.sh sbcl --non-interactive --load examples/linux-smoke.lisp
# SCALE sets the output's scale (1), TIMEOUT the seconds the command may take (600). The command's
# status is this script's.
set -u

if [ -z "${BOLT_OWN_BUS:-}" ]; then
  export BOLT_OWN_BUS=1
  exec dbus-run-session -- "$0" "$@"
fi

XDG_RUNTIME_DIR=$(mktemp -d "${TMPDIR:-/tmp}/bolt-sway.XXXXXX")
export XDG_RUNTIME_DIR
chmod 700 "$XDG_RUNTIME_DIR"
# Settings changed in the run (the desktop's dark or light) stay in it, and so does the history a file
# dialog keeps.
export XDG_CONFIG_HOME="$XDG_RUNTIME_DIR/config" XDG_DATA_HOME="$XDG_RUNTIME_DIR/data"
mkdir -p "$XDG_CONFIG_HOME" "$XDG_DATA_HOME"
# The run has an accessibility bus of its own too, though the machine may say to use none.
unset NO_AT_BRIDGE
cat > "$XDG_RUNTIME_DIR/sway.conf" <<CONF
output HEADLESS-1 resolution 1200x900 scale ${SCALE:-1}
for_window [app_id=".*"] floating enable
default_border none
default_floating_border none
xwayland disable
CONF

sway_pid=
cleanup() {
  swaymsg exit >/dev/null 2>&1
  [ -n "$sway_pid" ] && wait "$sway_pid" 2>/dev/null
  # A portal's mount, if one was made, goes first.
  fusermount3 -uz "$XDG_RUNTIME_DIR/doc" 2>/dev/null
  rm -rf "$XDG_RUNTIME_DIR" 2>/dev/null
}
trap cleanup EXIT

env -u WAYLAND_DISPLAY -u DISPLAY WLR_BACKENDS=headless WLR_LIBINPUT_NO_DEVICES=1 WLR_RENDERER=pixman \
  sway -c "$XDG_RUNTIME_DIR/sway.conf" > "$XDG_RUNTIME_DIR/sway.log" 2>&1 &
sway_pid=$!
WAYLAND_DISPLAY=
SWAYSOCK=
for _ in $(seq 100); do
  WAYLAND_DISPLAY=$(ls "$XDG_RUNTIME_DIR" | grep -E '^wayland-[0-9]+$' | head -1)
  SWAYSOCK=$(ls "$XDG_RUNTIME_DIR"/sway-ipc.*.sock 2>/dev/null | head -1)
  [ -n "$WAYLAND_DISPLAY" ] && [ -n "$SWAYSOCK" ] && break
  sleep 0.1
done
if [ -z "$WAYLAND_DISPLAY" ] || [ -z "$SWAYSOCK" ]; then
  echo "sway did not start:" >&2
  cat "$XDG_RUNTIME_DIR/sway.log" >&2
  exit 1
fi
export WAYLAND_DISPLAY SWAYSOCK XDG_CURRENT_DESKTOP=sway XDG_SESSION_TYPE=wayland
# What the bus starts for this session (the portals) is told where the compositor is.
dbus-update-activation-environment WAYLAND_DISPLAY SWAYSOCK XDG_RUNTIME_DIR XDG_CURRENT_DESKTOP \
  XDG_SESSION_TYPE XDG_CONFIG_HOME XDG_DATA_HOME >/dev/null 2>&1

timeout -s KILL "${TIMEOUT:-600}" "$@"
