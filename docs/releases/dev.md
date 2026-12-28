# almighty-bolt X.Y release notes

*Month D, YYYY* (or *Under development*)

Welcome to almighty-bolt X.Y! One paragraph on the theme of the release, then
links to the major sections: [what's new](#whats-new-in-xy),
[backwards incompatible changes](#backwards-incompatible-changes-in-xy),
[deprecations](#features-deprecated-in-xy).

See [Upgrading to X.Y](../upgrading.md) if you are moving from X.(Y-1).

<!-- highlights:start -->
## Highlights

- Area: one line a user would care about.
- Area: one line a user would care about.
<!-- highlights:end -->

## Platform and compatibility

- Supported OSes and GPU APIs.
- Supported SBCL (and Coalton) versions.
- **ECL (new, core only):** ECL 26.5.5 on macOS on Apple silicon. No windows, text engine or
  renderer. SBCL remains the Lisp for desktop apps.

## What's new in X.Y

### Major feature name

What it lets you do, in a sentence or two, and the problem it replaces.

```lisp
(example)
```

What the example does or returns. List the new options if there are several.
Links to reference documentation: [`symbol`](../reference/page.md#symbol).

### The core on ECL

iOS and Android apps will embed ECL, which compiles ahead of time. As a first step, everything that
needs no system (apps, widgets, layout, painting, replay and the machine interface) now loads and
passes its tests on ECL. Run them with `make test-ecl`, and compare frame times with
`make bench-portable` and `make bench-portable LISP=ecl`. On the Mac measured, a frame of the stress
apps takes 0.5 to 1.5 ms to build on ECL, 12 to 20 times as long as on SBCL. Hot reload is SBCL
only. The phone shells are below.

A replay script with typed text could be written so that only SBCL could read it; scripts are now
written in standard syntax.

### The C interface for phones

[`native/include/bolt_mobile.h`](../../native/include/bolt_mobile.h) is what an iOS or Android app's
native code will call: it opens an app, passes it touches, keys, the software keyboard's edits, the
safe area and the person's settings, asks it for frames and reads its screen for VoiceOver or
TalkBack. The native code draws: it shapes and rasterizes text and draws the frame's instances, which
the library asks for through callbacks. `make test-mobile` builds the library and the example apps
into a static library with ECL, on macOS, and checks that driven from C they do what they do on SBCL.
The iOS and Android shells that call it are below. A shell that draws with OpenGL gets the shaders
from `bolt_glsl_source`, the same ones the library draws with on Linux, and
`bolt_host_takes_back` says whether the frame last made would take the system's back.

### An iOS shell

[`native/ios/`](../../native/ios/) runs an app on iOS 15 and later, on an iPhone or iPad. `BoltView`
(or `BoltViewController`) draws it with Metal and Core Text, and passes it fingers, the software
keyboard with its input methods, a hardware keyboard, the pasteboard, the document picker, haptics,
the safe area, the person's settings and VoiceOver. An app registers itself by name from Lisp:

```lisp
(almighty-bolt/mobile/c-api:register-app "counter" 'make-counter)
```

`native/ios/build.sh` cross-compiles that Lisp with ECL into `BoltKit`, an xcframework or a static
library, and builds a sample app with the examples and the seven 7GUIs tasks; `native/build-ecl.sh`
builds the ECL it needs. The examples keep their desktop layouts, so some run off a phone's screen.
It has run in the iOS Simulator only: it has been built for a device and not run on one.

### An Android shell

[`native/android/`](../../native/android/) runs an app on Android 12 and later, on arm64. `BoltView`
(or `BoltActivity`) draws it with OpenGL ES 3.0, shapes and rasterizes text with HarfBuzz and
FreeType over the system's fonts, and passes it fingers, the software keyboard with its input
methods, a hardware keyboard, the clipboard, the document picker, haptics, the safe area, the
person's settings, back and TalkBack.

`native/android/build.sh` cross-compiles the same Lisp as for iOS into `libboltkit.so` and builds
the sample app; `native/android/build.sh aar` builds the library module alone, and
`native/android/build.sh test` runs the sample's tests on the device or emulator that `adb` has.

It has run on an emulator only. Color emoji are drawn as one-color shapes, image files are not
read, a file to be saved goes to the app's own files directory, and x86_64 is not built.

### Touch and phones

Widgets now work with fingers, for the two shells above. A tap
clicks; a drag up or down a list scrolls it and presses nothing; a flick carries on, and the ends of
a list behave as the system's do. New for a phone's screen:

```lisp
(bolt:safe-area ()
  (bolt:column ()
    (setf password (bolt:text-field password :id :password :secure t :return-key :go))
    (when (bolt:back-pressed) (go-back))))
```

`back-pressed` and `back-gesture` take the system's back in any frame that calls them, so call them
only where there is somewhere to go back to: Android leaves the app as usual from a screen that does
not.

A button tapped while the keyboard is composing a word now finds the word in its field.

A finger selects text as it does elsewhere on a phone. Two taps or a long press on a field or a text
area select a word, a knob under each end moves it, and a bar over it has Cut, Copy, Paste and Select
All; on selectable text a long press gives Copy and Select All. A style draws the knobs with
`paint-text-handle`.

`safe-area` keeps its child clear of the status bar, the home indicator and the software keyboard.
The themes' fonts follow the text size the person has set. A canvas given `:multi-touch t` is told of
every finger. A style can override `paint-overscroll`, and `style-metric` has `:min-touch-target`
(44 points). See [Phones and touch](../reference.md#phones-and-touch).

### Frosted glass

A style or a canvas can draw what is under a rounded rectangle blurred, with a tint over it, as
translucent bars and sheets do:

```lisp
(bolt:push-backdrop-blur list x y width height 16 24 (bolt:pack-color 255 255 255 90))
```

It is drawn on macOS, Windows, Linux, iOS and Android. Each one costs a copy of the frame, so it is
for a few panes, not for every row. The library's own widgets do not use it.

### Screens, tabs and sheets

```lisp
(bolt:column (:gap 0 :fill t)
  (bolt:nav-stack (screen path :id :stack :title (title-of screen) :back (pop path))
    (show screen))
  (multiple-value-bind (new changed) (bolt:tab-bar '("Places" "More") tab :id :tabs)
    (when changed (setf tab new))))
```

`nav-stack` shows the first screen of a list: push onto the list and the new one slides in; go back,
with the button in its bar, the iPhone's swipe from the left edge or Android's back, and it slides
away, leaving the one below scrolled where it was. `tab-bar` is the bar of tabs along the bottom, with
badges. `(bolt:bottom-sheet (:id :sheet :open open) ...)` comes up from the bottom, rests half way or
at the top, and is dragged or pressed away. A list is pulled to refresh it with `scroll`'s
`:on-refresh`, and a finger held still opens a `context-menu`. A style says how these look, and can
bring every menu up as a sheet. All of them work with a mouse too. See
[Screens, tabs and sheets](../reference.md#screens-tabs-and-sheets).

On iOS, `BoltView` in a navigation controller leaves the swipe back to the app while the app has
somewhere to go back to.

### The system's pickers and sheets

```lisp
(let ((picture (bolt:open-photo-dialog :id :photo :show (bolt:button "Add a photo" :id :add))))
  (when picture (attach picture)))
```

`open-photo-dialog`, `share-dialog`, `alert-dialog`, `date-dialog` and `web-sign-in-dialog` show the
phone's photo library, share sheet, alert, date picker and sign-in sheet, and are called as
`open-file-dialog` is. On a desktop, the photo one is the Open panel for images and the rest return
NIL. See [the reference](../reference.md#widgets).

### Changing a phone app while it runs

```bash
native/push.sh ios examples/counter.lisp
```

A development build in the iOS Simulator or an Android emulator takes new source and keeps its
`session-let` state. See [the reference](../reference.md#phones-and-touch).

### Numbers that move

`(bolt:spring :sheet (if open 300 0))` and `(bolt:tween :fade (if shown 1 0))` give a number on its
way to where you want it, and ask for frames until it is there. See
[Numbers that move](../reference.md#numbers-that-move).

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

#### Machine interface

## Backwards incompatible changes in X.Y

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
