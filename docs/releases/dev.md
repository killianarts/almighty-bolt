# almighty-bolt X.Y release notes

*Month D, YYYY* (or *Under development*)

Welcome to almighty-bolt X.Y! One paragraph on the theme of the release, then
links to the major sections: [what's new](#whats-new-in-xy),
[backwards incompatible changes](#backwards-incompatible-changes-in-xy),
[deprecations](#features-deprecated-in-xy).

See [Upgrading to X.Y](../upgrading.md) if you are moving from X.(Y-1).

<!-- highlights:start -->
## Highlights

- Linux: windows under Wayland, with the desktop's dark and light, file dialogs and input methods,
  a menu bar, and screen readers.
<!-- highlights:end -->

## Platform and compatibility

- Supported OSes and GPU APIs.
- Linux is new: Wayland and OpenGL 3.3, tested only on Ubuntu 26.04 in virtual machines, on ARM64 and
  on emulated x86-64, under sway, GNOME and KWin, and not with a GPU's driver.
- Supported SBCL (and Coalton) versions.

## What's new in X.Y

### Windows on Linux

`open-app`, `run-app` and `open-window` open windows under a Wayland compositor. They take the
pointer and the keyboard (its layout, dead keys and Compose sequences, and repeating keys), copy and
paste with other programs, set the pointer's shape, follow the output's scale, fractional ones too,
draw no frame while nothing changes, and are made again when code is compiled. X11 is not supported.

A Wayland compositor places windows itself, so `:top`, `:left`, `:beside` and `:cascade` have no
effect there. On GNOME a window opened from an editor's REPL, or by `run-app`, has GNOME's own title
bar; for one opened from a terminal `sbcl`'s REPL, install `libdecor-0-plugin-1-cairo`. See [On Linux](../reference.md#on-linux) for what it needs and what is not there yet.

### The desktop on Linux

A window on Linux is now dark or light as the desktop is, `open-file-dialog` and `save-file-dialog`
show the desktop's own dialogs through `xdg-desktop-portal`, and Japanese, Chinese and Korean can be
typed through the compositor's input method, composed at the caret with the candidates under it.

Wayland gives an app no menu bar, so a window whose app uses `app-menu` draws one along its top, in
the app's theme: the menus by the pointer, their shortcuts with Control, and F10 or a tap of Alt and
the arrows for the keyboard. The app is laid out under it.

Loading the library on Linux now also needs `libdbus-1.so.3` (`libdbus-1-3` on Debian and Ubuntu),
which desktops have.

### Screen readers on Linux

A window on Linux is on the accessibility bus (AT-SPI), where Orca reads every widget and works it,
as VoiceOver and Narrator do on the other platforms, and is told of changes and of `:live` labels and
toasts. It has been tried with Orca under GNOME: the widgets, their changes, announcements and the
menu bar. A menu item's shortcut is not said. See
[Orca](../reference.md#orca).

### Text keys as each platform has them

A text field and a text area take what the platform's own do. On a Mac that adds Cocoa's Control
keys (A and E, B, F, N and P, D and H, K and Y, T and O), Command-Backspace back to the start of the
line, Up and Down to the ends of a one-line field, and Option-Up and Option-Down by paragraph. On
Windows and Linux it adds Control-Insert, Shift-Insert and Shift-Delete, Control-Up and Control-Down
by paragraph, and Page Up and Page Down; on Windows a move or delete by a word goes to the start of
the next one. `edit-text` does the same, so a canvas that edits text with it follows.
`+key-insert+` and `+key-menu+` name two more keys.

Where a long line of a text area goes on in the next, Command-Right (End elsewhere), a click past the
end and Up or Down now leave the caret at the end of the line, as native text does. It was drawn at
the start of the next one, so Command-Right seemed to go down a line.

On a Mac, `(shortcut #\a :control)` and its like are now heard.

A text widget described before your `shortcut` takes these keys first. To bind one of them yourself,
call `shortcut` before the widget.

### Lists, menus and dialogs as each platform has them

Typing the start of a row's words finds it in a list or a tree. A list takes Home, End, Page Up and
Page Down (scrolling on a Mac, selecting elsewhere), a slider Page Up and Page Down, and a menu Home
and End. Command-period cancels a dialog, a popover or a menu on a Mac. The menu key or Shift-F10
opens a context menu on Windows and Linux, and an open context menu now keeps the keys to itself. On
a Mac, `(shortcut #\. :command)` and `(shortcut #\Tab :control)` can now be heard, though
Command-period goes first to a dialog, a popover or a menu that is open.

A list or a tree with the keyboard takes letters now: to bind a letter on its own, call `shortcut`
before the widget.

### Minor features

#### Windowing

- [`symbol`](../reference/page.md#symbol) now does X.

#### Rendering

#### Text

- On Linux, a click in the space that wide tracking leaves between letters now goes to the nearer
  caret. It could go several characters on.
- On Linux, a line with a return or a line or paragraph separator in it keeps the text after it, which
  was dropped. A line break in a line has no width, as on macOS; a newline was as wide as a space.
- On Linux, text can be measured and fonts loaded on any thread while another is using the text engine.
  Doing so could corrupt memory.

#### Layout

#### Input

- Only Tab and Shift-Tab move the keyboard. Tab with Option (Alt), Control or Command held did too,
  so Option-Tab, which window switchers such as AltTab use, moved the focus of the app under it. Those
  chords now go to the app as any key does, and `(shortcut #\Tab :control)` hears them.
- On macOS, Option-Shift-Tab in a text field typed an invisible control character (U+0019) into it.
  It types nothing now.
- A click is no longer lost, or given to another widget, when the pointer moves or leaves the window,
  or the wheel turns, before the next frame is drawn. The same goes for a secondary press, so its menu
  opens where the press was.
- Each press is likewise judged where it was when presses of two buttons arrive in one frame.
- Moving to another field while Japanese or Chinese is half typed now leaves the half-typed text in
  the field it was typed into, as native fields do. That field dropped it, and the input method
  carried on with it in the new one. A press elsewhere in the same field also commits it where it
  was, instead of carrying it to the caret.
- On macOS and Windows, the input method's list of suggestions now stays under the start of what is
  being typed, or of the clause being converted, as in native fields. It moved right with each
  letter. On Linux it follows the caret, as it does in GTK's own fields.

#### Machine interface

## Backwards incompatible changes in X.Y

### Keys held with Command, Control or Option

A widget with the keyboard now takes a key only as it is, or with Shift. It took it whatever was held:
a button was pressed by Command-Return, a slider moved by Control-Right, a field submitted on
Command-Return, and the app's `shortcut` for the chord was never heard. It is now:

```lisp
(setf message (bolt:text-field message :id :message))
(when (bolt:shortcut #\Return :shortcut)
  (send-message message))
```

This covers buttons, pressables, checkboxes, switches, sliders, choices, tabs, lists, trees, split
dividers, dropdowns, menus, combo boxes, Escape in dialogs and popovers, and the menu bar drawn on
Linux, whose F10 takes no Shift either.

Text, `edit-text` too, takes its editing keys with just their own modifiers (they are listed
[above](#text-keys-as-each-platform-has-them)). Command-Option-C and Command-Shift-A no longer copy
or select all.

On a Mac, Home and End in text now show the start and the end and leave the caret where it is, as
in the system's own fields. Command with Left or Right moves it to an end.

Two are kept as the platforms have them: Alt-Down opens a dropdown or a combo box on Windows and
Linux, and Option-Return adds a line to a text area on a Mac.

An app that counted on a widget taking a chord binds the chord with `shortcut`.

### Tab to a field selects its text

Tab or Shift-Tab to a text field or a combo box selects what is in it, as the platforms' own fields
do, so what is typed next takes its place. A replay or a test that tabbed to a field and typed more
onto its end presses Right first.

### Area

Before:

```lisp
(old-code)
```

After:

```lisp
(new-code)
```

What to do, and why the change was made.

## Features deprecated in X.Y

- `old-symbol` is deprecated. Use [`new-symbol`](../reference/page.md#new-symbol)
  instead. It will be removed in X.(Y+2).

## Features removed in X.Y

These features have reached the end of their deprecation cycle. See the
[X.(Y-2) release notes](X.(Y-2).md) for how to migrate.
