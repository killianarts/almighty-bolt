#!/usr/bin/env bash
# Run a command under KDE's compositor, KWin, with no screen (one virtual 1200 by 900 output) and a
# session bus and settings of its own, so that nothing of the person's session is touched. Portals are
# KDE's (xdg-desktop-portal-kde). Like scripts/headless-sway.sh, for checking what differs under KDE.
# Nothing can work the pointer or the keys here, so examples/linux-smoke.lisp runs the checks that
# need neither.
#   scripts/headless-kwin.sh sbcl --non-interactive --load examples/linux-smoke.lisp
# SCALE sets the output's scale (1), TIMEOUT the seconds the command may take (600). The command's
# status is this script's.
set -u

# All of it is set before the bus starts: KWin has the portals started as it comes up, and they see
# only what the bus was started with.
if [ -z "${BOLT_OWN_BUS:-}" ]; then
  export BOLT_OWN_BUS=1
  XDG_RUNTIME_DIR=$(mktemp -d "${TMPDIR:-/tmp}/bolt-kwin.XXXXXX")
  export XDG_RUNTIME_DIR
  chmod 700 "$XDG_RUNTIME_DIR"
  export XDG_CONFIG_HOME="$XDG_RUNTIME_DIR/config" XDG_DATA_HOME="$XDG_RUNTIME_DIR/data"
  mkdir -p "$XDG_CONFIG_HOME" "$XDG_DATA_HOME"
  unset NO_AT_BRIDGE DISPLAY
  export WAYLAND_DISPLAY=wayland-bolt XDG_CURRENT_DESKTOP=KDE XDG_SESSION_TYPE=wayland \
    KDE_SESSION_VERSION=6 KDE_FULL_SESSION=true
  # Qt's programs, the file dialog among them, are on the accessibility bus too.
  export QT_LINUX_ACCESSIBILITY_ALWAYS_ON=1
  exec dbus-run-session -- "$0" "$@"
fi

kwin_pid=
cleanup() {
  [ -n "$kwin_pid" ] && kill "$kwin_pid" 2>/dev/null && wait "$kwin_pid" 2>/dev/null
  fusermount3 -uz "$XDG_RUNTIME_DIR/doc" 2>/dev/null
  fusermount3 -uz "$XDG_RUNTIME_DIR/gvfs" 2>/dev/null
  rm -rf "$XDG_RUNTIME_DIR" 2>/dev/null
}
trap cleanup EXIT

# The permission check off: a screenshot of the run may then be asked for over D-Bus
# (org.kde.KWin.ScreenShot2).
env -u WAYLAND_DISPLAY KWIN_SCREENSHOT_NO_PERMISSION_CHECKS=1 kwin_wayland --virtual --width 1200 --height 900 \
  --scale "${SCALE:-1}" --socket "$WAYLAND_DISPLAY" --no-lockscreen --no-global-shortcuts \
  > "$XDG_RUNTIME_DIR/kwin.log" 2>&1 &
kwin_pid=$!
for _ in $(seq 100); do
  [ -S "$XDG_RUNTIME_DIR/$WAYLAND_DISPLAY" ] && break
  sleep 0.1
done
if [ ! -S "$XDG_RUNTIME_DIR/$WAYLAND_DISPLAY" ]; then
  echo "kwin did not start:" >&2
  cat "$XDG_RUNTIME_DIR/kwin.log" >&2
  exit 1
fi
timeout -s KILL "${TIMEOUT:-600}" "$@"
