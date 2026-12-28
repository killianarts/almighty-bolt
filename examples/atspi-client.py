#!/usr/bin/env python3
"""A screen reader's part, for examples/linux-smoke.lisp: read a window of a running app over the
accessibility bus, as Orca reads it, press its button and type into its field.

    atspi-client.py APPLICATION WINDOW

It prints a line for each thing it found or did, which the check reads. It needs pyatspi
(python3-pyatspi)."""

import sys
import time

import pyatspi
from gi.repository import GLib


def wait_for(find, what):
    for _ in range(100):
        found = find()
        if found is not None:
            return found
        time.sleep(0.1)
    sys.exit("error no " + what)


def under(node, role, name=None):
    """The first thing under NODE with ROLE, and NAME if one is given."""
    for child in node:
        if child is None:
            continue
        if child.getRole() == role and (name is None or child.name == name):
            return child
        found = under(child, role, name)
        if found is not None:
            return found
    return None


def say(*words):
    print(*words, flush=True)


application = wait_for(
    lambda: next((a for a in pyatspi.Registry.getDesktop(0)
                  if a is not None and a.name == sys.argv[1]), None),
    "application")
window = wait_for(
    lambda: next((w for w in application if w is not None and w.name == sys.argv[2]), None),
    "window")

say("window", window.getRole() == pyatspi.ROLE_FRAME,
    window.getState().contains(pyatspi.STATE_ACTIVE))

label = under(window, pyatspi.ROLE_LABEL)
button = under(window, pyatspi.ROLE_PUSH_BUTTON, "Press")
field = under(window, pyatspi.ROLE_ENTRY)
say("label", label.name)

box = button.queryComponent().getExtents(pyatspi.WINDOW_COORDS)
say("button", box.x, box.y, box.width, box.height)


# The press, and what the window says of it, heard as events.
def press():
    action = button.queryAction()
    say("action", action.getName(0), action.doAction(0))
    return False


def heard(event):
    if event.source == label:
        say("heard", event.any_data)
        pyatspi.Registry.stop()


pyatspi.Registry.registerEventListener(heard, "object:property-change:accessible-name")
GLib.idle_add(press)
GLib.timeout_add_seconds(10, pyatspi.Registry.stop)
pyatspi.Registry.start()

say("typed", field.queryEditableText().setTextContents("Ada Lovelace"))
time.sleep(0.5)
field.clear_cache_single()
say("field", field.queryText().getText(0, -1))
