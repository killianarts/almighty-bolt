# Change log

All notable user-facing changes. Format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and versions follow
[Semantic Versioning](https://semver.org/) once 1.0 is released. Before 1.0,
minor releases may break the API; every break is listed under "Changed" and
explained in the release notes.

Each entry is one line and links to its section in the
[release notes](docs/releases/index.md) when there is one. Internal changes
are not listed.

## [Unreleased]

### Added

- Bundling: `make bundle` builds an app described by a `bundle.sexp` into a signed macOS `.app` in a `.dmg` ([docs](docs/bundling.md)).
- Bundling for Windows: a windowed `.exe` with its core and files, in a `.zip`, with an Inno Setup script and an MSIX layout ([docs](docs/bundling.md#windows)).
- Bundling for Linux: a Flatpak's manifest and sources, with the desktop entry, AppStream data and icons ([docs](docs/bundling.md#linux-flatpak)).
- Bundling for iOS and Android: an Xcode project archived to a stripped app with its symbols, and a Gradle project built as a minified `.aab` and `.apk` ([docs](docs/bundling.md#ios-and-android)).
- `bundle.lisp doctor` says what would go wrong before a build: missing assets or permission texts, an entry that does not load, missing tools and signing settings.
- `bundle.lisp ci` writes a GitHub Actions workflow that bundles an app for every system from a version tag ([docs](docs/bundling.md#from-a-tag-on-github)).
- The Bundle Assistant (`scripts/assistant.lisp`): a window that edits `bundle.sexp`, shows the icon as each system cuts it, runs the checks and the builds, and opens what was built, installing the Flatpak first on Linux ([docs](docs/bundling.md#the-bundle-assistant)).
- `bolt:resource` and `bolt:resources-from` name the files an app carries, developed or bundled ([notes](docs/releases/dev.md#the-apps-own-files)).
- On iOS and Android, `load-image` and `load-font-file` read files, and `bolt:resource` finds the app's own ([notes](docs/releases/dev.md#files-on-phones)).
- `bolt:app-name` and `bolt:app-id` say who an app is, to the menu bar and the window list ([notes](docs/releases/dev.md#the-apps-name-and-identifier)).

### Changed

- A native phone shell of your own provides two new callbacks, `image_read` and `font_register`, and calls `bolt_set_resource_directory` ([notes](docs/releases/dev.md#files-on-phones)).

### Deprecated

### Removed

### Fixed

- `vend get` fetches `cffi` again on a fresh checkout: `almighty-bolt.asd` writes the dependency as `(:feature (:not :ecl) "cffi")` instead of `#-ecl`, which `vend` skipped because `vend` itself runs on ECL.
- On Linux, Orca can read an app running as a Flatpak. The library asked `org.a11y.Bus` for the accessibility bus, which the sandbox does not allow; it now takes `AT_SPI_BUS_ADDRESS` first, as GTK does.

### Security

## [0.6.0] - 2026-12-29

### Added

- Windows on Linux, under Wayland: `open-app` and `run-app` work, with the pointer, the keyboard (layouts, dead keys and Compose), the clipboard, cursor shapes, fractional scaling and hot reload ([notes](docs/releases/0.6.md#windows-on-linux)).
- On Linux, the desktop's dark and light, its file dialogs (through `xdg-desktop-portal`), input methods, and a menu bar drawn in the window for `app-menu` ([notes](docs/releases/0.6.md#the-desktop-on-linux)). The library now needs `libdbus-1.so.3` on Linux.
- On Linux, Orca and other AT-SPI clients read and work the window ([notes](docs/releases/0.6.md#screen-readers-on-linux)).
- A C interface for a phone app's native code to run the library through, `native/include/bolt_mobile.h`, checked on macOS with no screen ([notes](docs/releases/0.6.md#the-c-interface-for-phones)).
- An iOS shell, `native/ios/`: `BoltView`, a build script for an xcframework, and a sample app; run in the Simulator, not yet on a device ([notes](docs/releases/0.6.md#an-ios-shell)).
- An Android shell, `native/android/`: a library module with `BoltView`, a build script and a sample app, for Android 12 on arm64; run on an emulator, not yet on a device ([notes](docs/releases/0.6.md#an-android-shell)).
- The C interface has `bolt_glsl_source`, the shaders for a shell that draws with OpenGL, and `bolt_host_takes_back`, whether the frame would take the back gesture ([notes](docs/releases/0.6.md#the-c-interface-for-phones)).
- Widgets work with fingers: taps, drags that scroll, flicks and the ends of lists as iOS and Android do them ([notes](docs/releases/0.6.md#touch-and-phones)).
- `safe-area`, `safe-area-insets`, `keyboard-inset`, `font-scale`, `reduced-motion-p`, `high-contrast-p`, `haptic`, `back-pressed` and `back-gesture`, for a phone's screen and its person's settings ([notes](docs/releases/0.6.md#touch-and-phones)).
- `nav-stack`, `tab-bar` and `bottom-sheet`: screens that slide over one another, tabs along the bottom, and a sheet a finger drags ([notes](docs/releases/0.6.md#screens-tabs-and-sheets)).
- `scroll` and `lazy-list` take `:on-refresh` and `:refreshing`, to pull a list to refresh it ([notes](docs/releases/0.6.md#screens-tabs-and-sheets)).
- A finger selects text: knobs under the ends of a selection, and a bar with Cut, Copy, Paste and Select All, in fields, text areas and selectable text ([notes](docs/releases/0.6.md#touch-and-phones)).
- A finger held still on a `context-menu` opens its menu ([notes](docs/releases/0.6.md#screens-tabs-and-sheets)).
- `open-photo-dialog`, `share-dialog`, `alert-dialog`, `date-dialog` and `web-sign-in-dialog`: a phone's photo library, share sheet, alert, date picker and sign-in sheet ([notes](docs/releases/0.6.md#the-systems-pickers-and-sheets)).
- A development build of a phone app takes new code while it runs: `bolt_dev_reload` and `native/push.sh` ([notes](docs/releases/0.6.md#changing-a-phone-app-while-it-runs)).
- `spring` and `tween` for numbers that move over time ([notes](docs/releases/0.6.md#numbers-that-move)).
- `text-field` takes `:secure`, `:keyboard`, `:return-key` and `:autocorrect`, and `canvas` takes `:multi-touch` ([notes](docs/releases/0.6.md#touch-and-phones)).
- The part of the library that needs no system (apps, widgets, layout, painting, replay) loads and passes its tests on ECL, which iOS uses ([notes](docs/releases/0.6.md#the-core-on-ecl)).

### Changed

- A style can draw what an Android list shows past its end (`paint-overscroll`), and `style-metric` has `:min-touch-target` ([notes](docs/releases/0.6.md#touch-and-phones)).
- `push-backdrop-blur`: what is under a rounded rectangle, blurred and tinted, in a canvas or a style ([notes](docs/releases/0.6.md#frosted-glass)).
- A style can draw the knobs under a selection (`paint-text-handle`) ([notes](docs/releases/0.6.md#touch-and-phones)).
- A style can draw the screens, bars and sheets (`paint-page`, `paint-bar`, `paint-tab-item`, `style-tab-text`, `paint-sheet`, `paint-refresh`), bring menus up as sheets (`style-overlay-presentation`), and set `:tab-bar-height` and `:transition-ms` ([notes](docs/releases/0.6.md#screens-tabs-and-sheets)).
- **Breaking:** Tab to a text field selects what is in it, as in the platforms' own fields ([notes](docs/releases/0.6.md#tab-to-a-field-selects-its-text)).
- **Breaking:** on a Mac, a text field takes Up and Down where they move its caret, so a `shortcut` for them has to be called before the field ([notes](docs/releases/0.6.md#up-and-down-in-a-field)).
- **Breaking:** a widget with the keyboard leaves a key held with Command, Control or Option (Alt) to the app, so `shortcut` hears it, and text takes its editing keys with just their own modifiers ([notes](docs/releases/0.6.md#keys-held-with-command-control-or-option)).

### Deprecated

### Removed

### Fixed

- A press that arrives in the same frame as typed text, as when a phone's keyboard puts in the word it is composing as a button is tapped, no longer takes the keyboard from the field before the field has the text ([notes](docs/releases/0.6.md#touch-and-phones)).
- A replay script with typed text could be written as `#A((7) base-char . "…")`, which only SBCL reads. Strings are now written as `"…"` ([notes](docs/releases/0.6.md#the-core-on-ecl)).
- In a text area, the end of a wrapped line is on that line: Command-Right (End on Windows and Linux), a click past it and Up or Down into it drew the caret at the start of the next.
- Lists and trees find a row by typing; lists take Home, End and the page keys, sliders the page keys, menus Home and End; Command-period cancels on a Mac; the menu key and Shift-F10 open a context menu on Windows and Linux.
- An open context menu takes the keys, though a widget in its area has the keyboard (Return pressed that widget instead).
- On a Mac, Command-period and Control-Tab never reached the app: AppKit kept them.
- Text takes the keys each platform's own text fields do ([notes](docs/releases/0.6.md#text-keys-as-each-platform-has-them)).
- On a Mac, a shortcut on Control and a letter is heard: the key arrived as a control character, so `(shortcut #\a :control)` was never true. A Control chord typed while the input method is composing goes to it.
- Tab with Option (Alt), Control or Command held no longer moves the keyboard, so a window switcher's Option-Tab leaves the app alone; `shortcut` now hears these chords ([notes](docs/releases/0.6.md#input)).
- On macOS, Option-Shift-Tab in a text field no longer types an invisible control character into it ([notes](docs/releases/0.6.md#input)).
- On Linux, a click in the space that wide tracking leaves between letters goes to the nearer caret, where it could go several characters on ([notes](docs/releases/0.6.md#text)).
- On Linux, a line with a return or a line or paragraph separator in it keeps the text after it, and a line break in a line has no width, as on macOS ([notes](docs/releases/0.6.md#text)).
- On Linux, text can be measured and fonts loaded on any thread while another is using the text engine, which could corrupt memory ([notes](docs/releases/0.6.md#text)).
- A click is no longer lost, or given to another widget, when the pointer moves on before the next
  frame is drawn ([notes](docs/releases/0.6.md#input)).
- A press of one mouse button is no longer judged where another went down when both arrive in one
  frame ([notes](docs/releases/0.6.md#input)).
- A composition from the input method no longer follows the keyboard from one text widget into
  another. The text widget it was typed into keeps it, as native fields do ([notes](docs/releases/0.6.md#input)).
- On macOS and Windows, the input method's suggestions no longer move right as more is typed: they
  stay under the start of what is composed ([notes](docs/releases/0.6.md#input)).

### Security

## [0.5.0] - 2026-12-28

### Added

- The first part of Linux support, on ARM64 and x86-64: the library loads there, measures and draws text with Pango and FreeType, reads images with gdk-pixbuf, and draws off screen with OpenGL 3.3, so that apps can be tested on Linux. There are no windows yet ([0.5](docs/releases/0.5.md#linux-without-windows-yet)).

### Changed

### Deprecated

### Removed

- **Breaking:** the GUI designer (`apps/gui-designer`, `almighty-bolt-gui-designer`), the theme designer (`apps/theme-designer`, `almighty-bolt-theme-designer`), the Emacs bridge (`src/emacs`, `emacs/`, `almighty-bolt/emacs`), and the live inspector (`src/ui/inspector.lisp`, `inspector-pane`, and the standalone Command-Option-I / Control-Shift-I inspector window), with `make emacs-test` and `make emacs-smoke`: all moved into the `almighty-bolt-studio` system and repository (the standalone inspector window is dropped). The runtime picking and outline primitives (`src/ui/inspection.lisp`) remain here ([0.5](docs/releases/0.5.md#studio-tooling-moved-to-almighty-bolt-studio)).

### Fixed

### Security

## [0.4.0] - 2026-12-28

### Added

- `*ok-color*` in `almighty-bolt-gui-designer`: the color of the dot that says the code fits the view, for a tool that shows the designer's parts in a theme of its own ([0.4](docs/releases/0.4.md#gui-designer)).
- A styling protocol: a style is a CLOS object that draws the widgets. `define-style` (class and registration in one line), `register-style`, `unregister-style`, `find-style`, `style-names`, `invalidate-styles`, `style-metric`, the class `widget-style`, about 30 `paint-*` functions to give methods to, and a new `:style` theme setting (`+widget-styles+`, read with `theme-style`), which the theme designer has a picker for. A plain `defmethod` shows in open windows at once ([0.4](docs/releases/0.4.md#styles-of-your-own)).
- `set-window-themes` and `window-theme`: which themes windows are drawn in, light and dark. `no-window-theme` is the error of opening a window with none ([0.4](docs/releases/0.4.md#design-systems)).
- `almighty-bolt/test-support/style-checks`: what every style and theme has to do, checked, for a design system's tests; and `almighty-bolt/test-support/screen`, an app worked and read with no window ([0.4](docs/releases/0.4.md#styles-of-your-own)).
- `app-pane` takes `:theme`, what the app in it is drawn in ([0.4](docs/releases/0.4.md#widgets)).
- `push-rounded-gradient`: a rounded rectangle that goes from one color to another, top to bottom, on Metal and Direct3D 11 ([0.4](docs/releases/0.4.md#gradients-patterns-and-9-slice-images)).
- Unified procedural fill pattern primitive `push-pattern` (`+fill-patterns+`: `:pinstripe`, `:diagonal-stripe`, `:checkerboard`, `:dots`, `:crosshatch`) in both Metal and Direct3D 11 shaders, plus pre-cropped 9-slice image helpers (`make-nine-slice`, `nine-slice-p`, `push-nine-slice`, `context-push-nine-slice`) ([0.4](docs/releases/0.4.md#gradients-patterns-and-9-slice-images)).
- The scrollbar of a `scroll`, a `lazy-list` and a `list-box` can be dragged by its thumb, and a press on its track moves by a windowful, in every style ([0.4](docs/releases/0.4.md#scrollbars)).
- Style hooks for what scrolls: `paint-scroll-edges` (what is drawn where the content goes on past an edge), `style-scrollbar-track` and `scrollbar-thumb` (where the thumb is, for drawing it and for dragging it), the `:scrollbar-room` metric (the width kept for the bar), `style-button-text` (the color of the words in a pressable that looks like a button or is a toggle that is on), and `:state` for `paint-scrollbar` ([0.4](docs/releases/0.4.md#styles-of-your-own)).
- Theme settings that a style may draw by (editable in the theme designer and the inspector): `:border-width`, `:shadow-style` (`:none`, `:soft`, `:hard`, `:stipple`), `:focus-style` (`:ring`, `:glow`, `:marquee`, `:brackets`), `:caret-style` (`:bar`, `:thick`, `:block`), and `:surface-pattern` (`:solid`, `:pinstripe`, `:checkerboard`, `:dots`, `:crosshatch`) ([0.4](docs/releases/0.4.md#styles-of-your-own)).
- Style hooks `style-pressable-text` (the color of the words in a plain pressable, or one of the app's own color) and `style-divider-color` (that of a dashed or thick divider given none) ([0.4](docs/releases/0.4.md#styles-of-your-own)).
- `image` takes `:tint :foreground`, the color that a label beside it would have ([0.4](docs/releases/0.4.md#widgets)).
- The caret of a text field, a combo box, a text area and a code view blinks, in every style: it shows from when it comes, moves or its text changes, for 530 ms, and then goes and comes back. A window asks for about two frames a second for it (`request-frame-at` in `almighty-bolt/internals`) and is idle between them ([0.4](docs/releases/0.4.md#widgets)).
- Style hooks for where words go and how tall things are: `style-text-shift` (how far the words or the icon of a button, the words of a dropdown, a menu button, a segment, a tab, a check box, a radio or a switch, or what is in a pressable, are drawn from where they would be), the `:tab-padding-y` and `:plain-dropdown-room` metrics, and `:context` for `paint-field-chrome` (which of `:text-field`, `:combo-box`, `:text-area`, `:code-view` and `:list-box` it is drawing) ([0.4](docs/releases/0.4.md#styles-of-your-own)).
- `with-alpha`: a packed color with its alpha channel replaced (`0..255`) ([0.4](docs/releases/0.4.md#gradients-patterns-and-9-slice-images)).
- `divider` takes `:dash`, a number or `(dash gap)` as a panel's `:border-dash`, for a dashed or dotted rule: to quarter points, as a dashed stroke's; a gap that comes to nothing, or more than 4096 dashes, is drawn solid ([0.4](docs/releases/0.4.md#widgets)).
- `text-field` takes `:align :center`, which puts text shorter than the field, and its placeholder, in its middle ([0.4](docs/releases/0.4.md#widgets)).
- `checkbox` takes `:style :tick`: checked, the box is filled with the theme's accent and has a checkmark in it, dim when it is disabled, with the theme's corners ([0.4](docs/releases/0.4.md#widgets)).

### Changed

- **Breaking:** the library has no theme and no look of its own. A design system is loaded with it: `almighty-bolt-almighty`, `-aqua`, `-system-6`, `-genera` or `-prototype`, each a project of its own. With none, opening a window is an error that says so ([0.4](docs/releases/0.4.md#moving-an-app-from-03)).
- **Breaking:** `define-theme` and `make-theme` have no base unless they are given one (it was `:dark`). A theme with none has to give `:background`, `:text`, `:accent` and `:style` ([0.4](docs/releases/0.4.md#moving-an-app-from-03)).
- **Breaking:** `app-pane`'s `:appearance` is `:light` or `:dark` only (use `:theme` for a theme name), and the canvas of the GUI designer's parts takes `:theme` instead of `:appearance` ([0.4](docs/releases/0.4.md#app-pane-appearance-and-the-gui-designer-canvas)).
- The widget gallery's dropdown has every theme that is loaded, and the theme designer starts from any of them ([0.4](docs/releases/0.4.md#design-systems)).
- `make deps` also puts `almighty-bolt-almighty` in `vendored/`, for the examples, the designers and the tests, and needs `vend` 0.4 or later. The README says how to fetch the library and a design system into an app with `vend get` ([0.4](docs/releases/0.4.md#fetching-the-library-with-vend)).

### Removed

- **Breaking:** the themes `:dark` and `:light`, and the flat look they were drawn in. The nearest are `:almighty-dark` and `:almighty`, or `:prototype` and `:prototype-paper` for a flat one ([0.4](docs/releases/0.4.md#moving-an-app-from-03)).
- **Breaking:** the studio (`apps/studio`, the system `almighty-bolt-studio`), with `make studio-shots` and `make studio-smoke`: it is a tool of its own now, in the repository `almighty-bolt-studio`. The GUI designer, the theme designer and the bridge to Emacs stay ([0.4](docs/releases/0.4.md#the-studio-is-a-tool-of-its-own)).

### Fixed

- The words of a `tree`'s selected row are in the theme's button text color, as a `list-box`'s are, and so are words given no `:color` in a `pressable` that is `:selected` and has no `:selected-color`. A tree with `:row` still draws its own ([0.4](docs/releases/0.4.md#bug-fixes)).
- What is stretched across a `scroll` or a `lazy-list` (or as wide as it) no longer goes under its bar while not all of it shows: it is laid out narrower by the room the bar needs, and the bar is beside it. A `scroll` that nothing limits the width of has the bar's room beside what is inside. A scroll that is turned lays out once, at the width it had, and the text in it is not broken into lines again ([0.4](docs/releases/0.4.md#bug-fixes)).

## [0.3.0] - 2026-12-15

### Added

- `sized` container (`:width`, `:height`, `:min-width`, `:min-height`, `:max-width`, `:max-height`, `:flex`) and `divider` widget (`:id`, `:direction`, `:thickness`, `:color`, `:flex`) for Flutter-style compositional layouts ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- `on-change` and `sync` macros to bind/update a place when a widget reports a change without `multiple-value-bind` boilerplate, and `press-modifiers` for the modifier bitmask of the most recent pointer press ([0.3](docs/releases/0.3.md#compositional-api-session-state-menus-and-shortcuts)).
- `session-let*` for sequential kept bindings, `(setf state)` to update kept state from the REPL and redraw, `reset-state`, and `:window` / `:occurrence` keyword arguments on `state` ([0.3](docs/releases/0.3.md#compositional-api-session-state-menus-and-shortcuts)).
- `current-theme`, `unpack-color`, `spaced`, `change-theme-setting`, and `:extra` custom colour tokens (`theme-extra`) on `make-theme` and `define-theme`, inherited by derived themes and resolved by `theme-color` ([0.3](docs/releases/0.3.md#themes-spacing-appearance-and-custom-tokens)).
- `:style` (`:primary`, `:secondary`, `:plain`) and `:icon` (an `image`, tinted with foreground colour) on `button` ([0.3](docs/releases/0.3.md#widgets)).
- `:step` on `slider` (snaps drags and arrow keys, returning an integer when `minimum`, `maximum` and `step` are integers) ([0.3](docs/releases/0.3.md#widgets)).
- `:key`, `:label` and `:test` on `choice`, `tabs`, `dropdown` and `list-box` for selecting by domain keys while preserving `(strings index)` defaults ([0.3](docs/releases/0.3.md#widgets)).
- `:invalid`, `:plain`, `:placeholder`, `:focus` and `:max-rows` on `combo-box`, which also returns whether Return was pressed as its fourth value ([0.3](docs/releases/0.3.md#widgets)).
- `:read-only`, `:placeholder` and `:focus` on `text-area` and `code-view`, `:labelled-by` on `switch`, and `:alt` / `:super` modifier aliases on `shortcut` ([0.3](docs/releases/0.3.md#widgets)).
- `canvas` accepts `nil` for `width` or `height` (defaulting preferred size to `0`); `scroll` adds sizing limits, `:gap` and `:cross-align`; `lazy-list` adds `:min-*`, `:max-*` and `:follow`; `stage` adds `:flex` and positive-dimension checks; size limits are accepted on `context-menu`, `popover`, `dialog`, `split`, `drag-source`, `drop-target` and `design-surface`; `design-surface` also accepts `:mark-color` and `:tag-font`; and the catalogue's `:text-field` adds an `:on-submit` wire ([0.3](docs/releases/0.3.md#widgets)).
- Public exports on `almighty-bolt` for condition readers (`missing-id-widget`, `missing-anchor`, `missing-anchor-anchor`, `duplicate-id-kinds`, `duplicate-id-container`, `image-too-large-*`), semantic tree readers/traversal (`node-*`, `find-nodes`, `walk-nodes`), text editing helpers (`text-state`, `text-*`, `+modifier-word+`, `shortcut-modifiers-p`, `command-modifiers-p`, `key-event-physical-key`, `key-event-repeat-p`), context/image helpers (`+cursors+`, `context-width`/`height`/`scale`, `context-break-lines`, `context-caret-rect`, `context-clipboard-text`, `context-set-clipboard-text`, `image-p`, `image-pixel-*`, `image-scale`), and dock helpers (`dock-panes`, `remove-pane`) ([0.3](docs/releases/0.3.md#machine-interface-mcp-and-public-exports)).
- The studio's Debug is laid out as the prototype's, from what the app on the canvas was given and keeps: its events and the changes to its state, each with its frame, the last first at the foot; its frames' times over the canvas, one picked by a press on an event or along the line under them; its state as it last changed, what its screen means, and whether every control has a name and its text is easy to read; and below, the frame picked, its build, layout and paint, and what came in it, with the REPL behind it ([0.3](docs/releases/0.3.md#debug-mode)).
- `semantic-tree`: what an app in an app pane's screen means, as a screen reader is told it ([0.3](docs/releases/0.3.md#embedded-apps-app-pane-stage-and-inspector-pane)).
- `app-pane-events`, `app-pane-changes` and `app-pane-frame-number`: the events given to an app in an app pane, as a replay script writes them, each with the frame it came in, and the changes to what it keeps with `session-let`, each with the frame it was seen after ([0.3](docs/releases/0.3.md#embedded-apps-app-pane-stage-and-inspector-pane)).
- The studio's Theme is laid out as the prototype's: the seeds and the type and size on the left, the preview in the middle, and what is worked out, how readable it is and the definition on the right, with the themes there are along the bottom in place of the bottom panel, to start from one ([0.3](docs/releases/0.3.md#theme-mode-and-the-theme-designer)).
- `slider` takes `:style :line`: a hairline drawn over to an upright bar ([0.3](docs/releases/0.3.md#widgets)).
- The sign-in example has the prototype's theme, `:flight-manual` ([0.3](docs/releases/0.3.md#theme-mode-and-the-theme-designer)).
- The studio's Wire is laid out as the prototype's: the views and the app's state, the view's code, its wires on a darker strip, the code that wires it, and the selected wire, side by side. The codes are plain, each with a footer under a rule; the wires list what the code wires (a text field's with its place, `:value name`) and then the controls it does not; the state is rows with what keeps each (STATE-LET, which pins it); the selected wire's buttons are outlined. Files are said by their folder and name (`views/login.lisp`), and the rail in Wire counts wires ([0.3](docs/releases/0.3.md#wire-mode)).
- `examples/sign-in/` (the system `almighty-bolt-examples/sign-in`): a sign-in form made as the studio makes an app, three views drawn in the GUI designer and the code that wires them, which the studio's snapshots open ([0.3](docs/releases/0.3.md#wire-mode)).
- `bolt:code-view` takes `:plain`, as `text-area` does: the numbers and the lines alone until it has the keyboard ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- The studio's canvas has the prototype's tools at the start of its bar: pick a widget (Design), find one to add (the catalogue's search takes the keyboard), the backdrop's grid, the app's own data or the view's sample, and run (Run). The bar's settings and then the tools are cut off in a narrow pane; Design and Run always show ([0.3](docs/releases/0.3.md#design-mode)).
- `bolt:pressable` takes `:selected-color`, what a toggle is drawn on while it is on, where before it was always the theme's selected row ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- The studio's title bar says whether a view is live in the image, the Lisp, and the app running there: IMAGE LIVE ■ SBCL 2.6.10 ■ MY-APP, as the prototype's ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- The studio's REPL is a transcript, as the prototype's: the prompt and what is being typed on the line after the last answer, not in a field under it; the rail stops above the bottom panel, which is as wide as the window ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- `bolt:*mark-color*` and `bolt:*tag-font*`: the colour a design surface or an app pane marks the selected widget with, and its tag's font; the studio marks it in the window's text colour, its tag in small capitals, as the prototype does ([0.3](docs/releases/0.3.md#design-mode)).
- The studio's canvas is a stage, as the prototype's: the studio's grey with a cross every 48 points, the app's window in the middle of it, edged and casting a shadow, and under it what the canvas is ([0.3](docs/releases/0.3.md#design-mode)).
- The studio's canvas says how the app is shown in its header, as the prototype does: WINDOW 480 × 360 ■ 100% ■ THEME :SYSTEM ■ LIVE DATA, each word a setting, and DESIGN | RUN; the app to run is typed in the window bar over the canvas, beside the view's name ([0.3](docs/releases/0.3.md#design-mode)).
- `dropdown` `:style :plain`, its option's words alone; a widget with no label is named by its `:tooltip` ([0.3](docs/releases/0.3.md#widgets)).

- The studio has no tool bar row, as the prototype has none: the GUI designer's commands are the File menu (New, Open View…, Open…, Save…), Undo and Redo by their keys and the Edit menu, Delete for the selected widget, and the package a word of the title bar's breadcrumb, pressed to type another ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- Edit > Delete on a Mac, which gives the app the Delete key as the menu's other commands give theirs; `:focus` on `text-field`, to give it the keyboard ([0.3](docs/releases/0.3.md#windowing)).
- The studio's catalogue and outline are drawn as the prototype draws them: tiles three to a row with an icon and the kind in capitals, groups headed "INPUT ■ 11", the person's own views under YOURS, a search that says what to type; the outline's rows the kind dim, the id, and a container's count at the right ([0.3](docs/releases/0.3.md#design-mode)).
- `:row` on `tree` (the app draws each row, which keeps its label as its name) and `:placeholder` on `text-field` ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- The studio's inspector is drawn as the prototype draws it: the kind of what is selected large, its id, and whether the code wires it; its options a table of name, value and where the value comes from; the container it is in and where in it, over its gap and alignments; the wiring's code without a box, and whether it was checked against the view ([0.3](docs/releases/0.3.md#design-mode)).
- `:plain` on `text-field` and `text-area` (the text alone until it has the keyboard), `:style :field` on `dropdown`, and `:labelled-by` on `checkbox` ([0.3](docs/releases/0.3.md#widgets)).
- The studio's panes are headed as the prototype draws them: each group's tabs are its header, the pane shown in bold capitals with its kana and the others as dim words beside it, then the header's line and the count; the bottom panel's tabs are underlined capitals; `make studio-shots` draws each mode, dark and light, off-screen ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- `:tab` and `:bar` on `dock`: the face of each tab drawn by the app, and controls of the pane shown in its group's bar after the tabs ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- `build-again`: the frame is built once more before it is shown, for what was learned after something that says it was drawn ([0.3](docs/releases/0.3.md#compositional-api-session-state-menus-and-shortcuts)).
- `:rule nil` on `tabs` and `choice` (a tab bar without its hairline), `:flex` on `context-menu` and `:stretch` on `drag-source` ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- Windows 11, on ARM64 and x64: Direct3D 11 and DirectWrite, Control as the key of shortcuts, each window's own menu bar, the system's clipboard, dialogs, images, dark and light, Narrator through UI Automation, input methods, and the example apps saved as `build/apps.exe` ([0.3](docs/releases/0.3.md#windows-11-support)).
- On Windows, the studio's window check, read and worked as Narrator does (`apps/studio/smoke.lisp`), and the benchmarks of a frame, of the instrumentation and of compiling (`bench/run.lisp` with `WHICH=`); `WHICH=app` is the Mac's ([0.3](docs/releases/0.3.md#windows-11-support)).
- `scripts/mcp-pipe.lisp`: the pipe to an app's MCP server for a client that starts its server as a program, where there is no `nc`, as on Windows ([0.3](docs/releases/0.3.md#windows-11-support)).
- The studio's Problems, file by file: what saving the view would drop, each file of code that wires it and whether it fits (with the line of its `view` form), and what the image knows; a save that would leave a wire with nothing to wire asks first ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- Light editing of the code in the studio's Wire mode: a clause written for the selected widget, with the code's names to complete what is typed, goes into the code's `view` form and is compiled; Write the Stub for Every Id; Rename an id in the view and in the code that wires it ([0.3](docs/releases/0.3.md#wire-mode)).
- The studio's Wire mode lists each id of the view and what the code's `view` form wires of it, or that nothing does; the selected wire's clauses as written, the options the view gives it, when it was last pressed in the app, and Go to the Code ([0.3](docs/releases/0.3.md#wire-mode)).
- `app-pane-last-press`: the frame and the time the widget of a view was last pressed in an app in an app pane ([0.3](docs/releases/0.3.md#wire-mode)).
- The studio's Wire mode shows the view as its file is written and the form of the code that wires it, read from its file as it is now, each with the selected widget's line marked; the caret put on a widget's line selects it ([0.3](docs/releases/0.3.md#wire-mode)).
- The studio's Wire mode has the views, each with how many of its widgets the code wires, to open one; and the state of the app on the canvas, each `session-let` variable live, its value typed and entered with Return, and pinned to keep it when its first value is edited ([0.3](docs/releases/0.3.md#wire-mode)).
- `app-pane-variables`, `set-app-pane-variable` and `pin-app-pane-variable`: what an app in an app pane keeps with `session-let`, given a value, and pinned to be kept when its initial form is edited ([0.3](docs/releases/0.3.md#wire-mode)).
- The studio's canvas is the app's window: the app running with its own data under a window's bar, where in Design a press picks the widget of its view, a widget let go of goes into its view's container, and Command-press or Run gives the press to the app; its bar has the zoom, light or dark, and live or sample data; the selection is marked with corner brackets and a tag that says whether it is wired, and a widget dragged from the catalogue says the id it will have; the catalogue is in groups with counts and searched, and the outline abbreviates each kind and counts each container; the options say where each value comes from, the container's gap and alignments are changed from what is in it, and the wiring says the file and line of the code that wires the view; a Frames chart of the app's build, layout and paint; Command-G wraps the selection in a column ([0.3](docs/releases/0.3.md#design-mode)).
- `app-pane-frames`: the build, layout and paint times of the last frames of an app in an app pane ([0.3](docs/releases/0.3.md#embedded-apps-app-pane-stage-and-inspector-pane)).
- `:mode :design` and `:selected` on `app-pane`: the inner app shown and given nothing, a press returning the view and the widget it picked, outlined, and a drop the container and the place; `:appearance` on `app-pane`; `:tag` on `app-pane` and `design-surface`, the selection marked with corner brackets ([0.3](docs/releases/0.3.md#embedded-apps-app-pane-stage-and-inspector-pane)).
- `scroll` takes `:follow`: the window stays at the end while it is there, as more is put at the end ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- The studio's REPL, in the app's package, with what was printed and returned, errors, and the forms typed before on Up and Down ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- The studio's rail, section headers, bottom panel (REPL, problems, events, agent) and status bar ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- The studio's title bar: its modes, each a dock of its own, kept; where the person is; the image; Save from any mode, and Run Window ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- `appearance`: whether the window is dark or light, for an app that has a theme of each ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- The font families `"System"` and `"System Mono"`: the Mac's San Francisco and its monospaced design, at any weight ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- The studio is drawn in a light and a dark theme of its own, from the prototype's design system; its canvas in the window's ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- `code-view`: code in the theme's code font, its lines numbered, some marked with a colour and a note that VoiceOver reads ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- `image`, `load-image` and `make-image`: an image from a file or from bytes, at its own size or another, or tinted as an icon; `context-push-image` in a canvas ([0.3](docs/releases/0.3.md#typography-shadows-borders-and-images)).
- `:border-dash` on `panel` and `pressable`, and a dash and a gap on `push-rounded-stroke`: a dashed edge ([0.3](docs/releases/0.3.md#typography-shadows-borders-and-images)).
- `:shadow` on `panel` and `pressable`, one soft shadow or several, with a design tool's offset, blur, spread and colour; `push-shadow` in a canvas, and `push-rounded-stroke` exported ([0.3](docs/releases/0.3.md#typography-shadows-borders-and-images)).
- `:turn :up` and `:turn :down` on `label`: text turned a quarter, reading upwards or downwards, as sharp as upright; `context-push-text` takes the turn too ([0.3](docs/releases/0.3.md#typography-shadows-borders-and-images)).
- `load-font-file`: the fonts in a file, asked for by name while the app runs ([0.3](docs/releases/0.3.md#typography-shadows-borders-and-images)).
- `:font` on every widget that draws text, and `typeface`: a family or a role of the theme, with any weight, a size, a tracking and a line height; a theme's `:body-font`, `:label-font`, `:heading-font`, `:code-font` and `:button-font` ([0.3](docs/releases/0.3.md#typography-shadows-borders-and-images)).
- The inspector: while an app is developed, Command-Option-I opens a window beside it that says what a picked widget is and changes its value and its theme ([0.3](docs/releases/0.3.md#live-in-app-inspector)).
- `open-window` and `close-window`: more than one window, each with an app of its own, from a button or the REPL ([0.3](docs/releases/0.3.md#multi-window-support)).
- Where a window opens: `:top`, `:left`, `:bottom` and `:right` from the screen's edges, or `:beside` another window, on `open-app`, `open-window` and `run-app`; with neither, windows cascade ([0.3](docs/releases/0.3.md#multi-window-support)).
- `design-surface`: a container whose contents are drawn but do not work, and a press on which returns the id of what it was on, for a designer ([0.3](docs/releases/0.3.md#views-and-the-gui-designer)).
- The start of a GUI designer, in `apps/gui-designer`: a view drawn with the real widgets and listed as an outline, to which widgets are added, whose ids and options are changed, and which is saved as a `define-view` file and opened again ([0.3](docs/releases/0.3.md#views-and-the-gui-designer)).
- `define-view` and `view`: a view made in the GUI designer, drawn by an app with its own code wired to it by the designer's ids, checked when the code is compiled ([0.3](docs/releases/0.3.md#views-and-the-gui-designer)).
- `drag-source`, `drop-target` and `dragging`: dragging within an app; widgets dragged into the GUI designer's view and within it ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- `emacs/almighty-bolt.el` and the system `almighty-bolt/emacs`: the studio and an Emacs buffer in step through the image, over Sly: Edit Source and Edit Wiring in the inspector, point on a view's clause selecting its widget, and a view edited on either side shown on the other ([0.3](docs/releases/0.3.md#emacs-and-sly-integration)).
- The running app edited in the studio: a widget picked in it opens the view that drew it in the designer, live, and an edit there changes the running app as it is made ([0.3](docs/releases/0.3.md#embedded-apps-app-pane-stage-and-inspector-pane)).
- Open View in the GUI designer: a view the running Lisp has, opened by name and edited live, and saved to the file it came from ([0.3](docs/releases/0.3.md#views-and-the-gui-designer)).
- `show-pane`, `place-pane` and `pane-group`: an app moves a dock's panes ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- `app-pane`: another app, working, in an area of this one, at a zoom, made again when its code is compiled, which VoiceOver and the machine interface see into; and `inspector-pane`, the inspector of it in the same window ([0.3](docs/releases/0.3.md#embedded-apps-app-pane-stage-and-inspector-pane)).
- `stage`: what is in it laid out at a size of its own, whatever the room, and cut off where the room ends; the GUI designer's canvas and the studio's App pane are on stages, sized by the person ([0.3](docs/releases/0.3.md#embedded-apps-app-pane-stage-and-inspector-pane)).
- `split` takes `:keep :second`, and a dock's layout keeps a split's second group with `:second`, for a sidebar on the right; `dock` takes `:min` ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- `dock`: panes in groups of tabs, moved by dragging their tabs, by a tab's menu or with Control-Shift-Right and -Left, each keeping what it holds ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- A `shortcut` in a dock's pane is heard only in the active pane ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- A `split` given a new `:size` takes it up ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- The studio, `apps/studio`: the parts of the GUI designer and of the theme designer as panes of one window ([0.3](docs/releases/0.3.md#the-studio-and-emacs-integration)).
- `tree`: a tree of items that open and close; the GUI designer's outline is one ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- VoiceOver opens a `context-menu` with Show Menu (VO-Shift-M), and the semantic tree marks what has one `:menu t` ([0.3](docs/releases/0.3.md#accessibility)).
- `tabs`, and `choice` with `:style :tabs`: a tab bar ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- `split`: two panes with a divider that is dragged, and in a view ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- `app-menu`: an app's own menus in the menu bar, with shortcuts ([0.3](docs/releases/0.3.md#compositional-api-session-state-menus-and-shortcuts)).
- Every widget and container in the catalogue of views and of the GUI designer, and `define-widget-entry` for an app's own ([0.3](docs/releases/0.3.md#views-and-the-gui-designer)).
- A view inside another, `(:view id (:name other))`, and in the GUI designer the views defined, to put in the one designed ([0.3](docs/releases/0.3.md#views-and-the-gui-designer)).
- Undo and Redo in the theme designer ([0.3](docs/releases/0.3.md#theme-mode-and-the-theme-designer)).
- Undo and Redo in the GUI designer ([0.3](docs/releases/0.3.md#views-and-the-gui-designer)).
- `this-window`: in an app's function, the window it is in, to close it or open another beside it ([0.3](docs/releases/0.3.md#multi-window-support)).
- `:cursor` on `canvas`: the shape the pointer has over it ([0.3](docs/releases/0.3.md#widgets)).
- `shortcut`, true in the frame a keyboard shortcut is pressed ([0.3](docs/releases/0.3.md#compositional-api-session-state-menus-and-shortcuts)).
- `:shortcut` in `shortcut` and in the machine interface's `press_key`, and `+modifier-shortcut+`: the platform's key of shortcuts, Command on a Mac and Control on Windows and Linux ([0.3](docs/releases/0.3.md#compositional-api-session-state-menus-and-shortcuts)).
- Option-Backspace and Option-Delete delete by a word in a field and a text area; `:word` on `text-delete-backward` and `text-delete-forward` ([0.3](docs/releases/0.3.md#input-methods-and-text-editing)).
- `:width`, `:height`, `:min-width`, `:min-height`, `:max-width` and `:max-height` on `column`, `row`, `stack`, `padding`, `panel` and `center` ([0.3](docs/releases/0.3.md#layout)).
- `:border-color` and `:border-width` on `panel` and `pressable`, and `push-rounded-stroke` for a canvas ([0.3](docs/releases/0.3.md#typography-shadows-borders-and-images)).
- `:weight :bold` and `:font` on `label` and `paragraph` ([0.3](docs/releases/0.3.md#typography-shadows-borders-and-images)).
- `:style :segmented` on `choice`: joined segments, for switching between views ([0.3](docs/releases/0.3.md#new-widgets-and-layout-containers)).
- A `:color` can be a colour of the theme: `:accent`, `(:accent :alpha 0.2)`, `(:mix :accent :background 0.8)`; and `theme-color` ([0.3](docs/releases/0.3.md#themes-spacing-appearance-and-custom-tokens)).
- `pressable`, a container that is pressed as a button is, with the look of a button or a plain one, and a toggle's selected state ([0.3](docs/releases/0.3.md#layout)).
- `grid`, children in columns and rows, with equal or shared column widths and rows of their own height, all the tallest's, or a given one ([0.3](docs/releases/0.3.md#layout)).
- `spacer`, empty room that takes the free space of its row or column ([0.3](docs/releases/0.3.md#layout)).
- `:within` on the machine interface's calls and the MCP server's tools: the container a thing is in, for an id used in more than one container ([0.3](docs/releases/0.3.md#machine-interface-mcp-and-public-exports)).
- The gallery shows how each widget and container is called, with its options and their defaults, and has a `grid`, a `pressable`, a `spacer` and a segmented `choice` ([0.3](docs/releases/0.3.md#examples-and-benchmarks)).
- Spacing in a theme: `:spacing`, a scale that the paddings, gaps and heights of the controls are worked out from, and each of those sizes on its own; and a Spacing slider in the theme designer ([0.3](docs/releases/0.3.md#themes-spacing-appearance-and-custom-tokens)).

### Changed

- Single-child containers (`padding`, `sized`, `panel`, `center`, `pressable`, `tree-row`) now signal an error when given more than one child ([0.3](docs/releases/0.3.md#single-child-containers-enforce-one-child)).
- In the view catalogue (`define-widget-entry :split`), the `:least` option is renamed to `:min` ([0.3](docs/releases/0.3.md#split-least-option-renamed-to-min-in-view-catalogue)).
- Positional unnamed box keys no longer collide with explicit integer `:id`s, a `dialog`'s built-in title uses an internal id instead of `:title`, and `scroll` offsets/content-heights are stored as `double-float` ([0.3](docs/releases/0.3.md#positional-keys-dialog-title-ids-and-scroll-offset-precision)).
- Optimized rendering and build hot paths: 3-slot triple-buffered Metal command/instance ring, plain-rectangle and vertex-stage `uv_box` shader fast paths, viewport-clearing background lift, bounds/clip-aware instance culling and coalescing, bottom-up overflow-only container clipping, viewport child culling in `scroll`, typed `own-hashes` with fast paths for compositional wrappers, per-line glyph atlas index caching, cached `CTFont` attribute dictionaries and direct font metrics, reusable Core Graphics scratch bitmap context for zero-copy Metal glyph uploads, build-1 hash/canvas elision, unchanged-frame skip for screen-reader bridges, and batched stress-editor line rendering ([0.3](docs/releases/0.3.md#performance-improvements)).
- The theme designer starts from any theme there is, picked from a bar of themes, in place of Start from Dark or Light; its font, size, corners, spacing and the height of a row are typed in rows that say whether each is given or the base's (pressed, given is taken back); every colour worked out from the seeds is a row of its own, to give one, in place of a menu of them; and `designer-parts` returns a property list of its parts (`:seeds`, `:type`, `:worked-out`, `:readability`, `:definition`, `:settings`, `:preview`, `:themes`, `:keys`, `:theme`), whose headings, rows and small words a tool showing them gives (`*heading*`, `*row*`, `*small-font*`, `*code-font*`, `*verdict-color*`). Its definition puts the base on a line of its own ([0.3](docs/releases/0.3.md#theme-mode-and-the-theme-designer)).
- The studio opens at the prototype's 1728 by 1117 points (was 1240 by 820), where the canvas's bar shows its tools and every setting; a smaller screen has the window made to fit ([0.3](docs/releases/0.3.md#design-mode)).
- A column (or row) with `:cross-align :stretch` that nothing bounds across makes each child as wide (or tall) as its widest, where before it stretched nothing ([0.3](docs/releases/0.3.md#layout)).
- A `canvas` is painted at the size it was laid out at, not the size it asks for: a canvas given `:flex`, or held smaller by its container, gets its real width and height from the frame after it is laid out, which it asks for ([0.3](docs/releases/0.3.md#widgets)).
- What a container given a greatest size cuts off is out of sight to a screen reader and the machine interface too, as it is on the screen; the machine refuses to press it ([0.3](docs/releases/0.3.md#layout)).
- The studio's canvas settings are named in capitals, as they are drawn: `"RUN"`, `":DARK"`, `"SAMPLE DATA"` for `set-value` ([0.3](docs/releases/0.3.md#design-mode)).
- `state-let` is renamed `session-let`, for the kind of state it keeps: the app's working data, kept across reloads until the app quits ([0.3](docs/releases/0.3.md#state-let-renamed-to-session-let)).
- An app in an `app-pane` whose frame fails shows its last good frame with the error over it, as a window's does, and the window it is in goes on ([0.3](docs/releases/0.3.md#windowing)).
- The GUI designer writes a view's file with each widget on a line of its own, one column in from its container, and so does a view sent to an Emacs buffer ([0.3](docs/releases/0.3.md#views-and-the-gui-designer)).
- An `app-pane` is kept by its id wherever in the window it is described, so two app panes of one window need two ids ([0.3](docs/releases/0.3.md#embedded-apps-app-pane-stage-and-inspector-pane)).
- `context-push-text` takes an optional turn, so a method of it for a context of your own must take it too ([0.3](docs/releases/0.3.md#context-push-text-accepts-optional-turn)).
- A window whose frame fails shows the last frame that did not, with the error over it, and goes on, instead of failing again on every event ([0.3](docs/releases/0.3.md#windowing)).
- `make-session` takes `:app` where it took `:variant`, and `session-variant` is `session-app` ([0.3](docs/releases/0.3.md#machine-interface-variant-renamed-to-app)).
- The examples' make targets take `TASK=` alone, not `VARIANT=immediate` (`make 7guis TASK=counter`, `make image` writes `build/apps`), each task's app is in `app.lisp`, and their systems are `almighty-bolt-7guis/apps` and `almighty-bolt-stress/apps` ([0.3](docs/releases/0.3.md#examples-and-benchmarks)).
- The canvas examples (the cells, the circles and the stress apps) use only the public `almighty-bolt` package, not `almighty-bolt/internals` ([0.3](docs/releases/0.3.md#examples-and-benchmarks)).
- Quit (Command-Q) in a Lisp you work in closes every window, not only the one in front ([0.3](docs/releases/0.3.md#multi-window-support)).
- `context-font` takes an optional weight, any from 1 to 1000 or by name, and an optional tracking, so a method of it for a context of your own needs `&optional weight tracking` ([0.3](docs/releases/0.3.md#context-font-accepts-optional-weight-and-tracking)).
- The pointer highlights a row of a menu only when it moves onto it, so a pointer at rest no longer takes the highlight from the arrow keys ([0.3](docs/releases/0.3.md#widgets)).
- A menu longer than the window shows the rows that fit and scrolls; `:max-rows` on `dropdown` and `menu-button`; letters typed in an open menu go to the row they begin ([0.3](docs/releases/0.3.md#widgets)).
- A `list-box` scrolls to show the selected row on its first frame and when the app selects another ([0.3](docs/releases/0.3.md#widgets)).

### Deprecated

### Removed

### Fixed

- Fixed macOS Accessibility bridging internal `objc::` symbol lookups by exporting CG rect accessors from `objc`, updated `set-text-input-caret` to accept any `real`, coerced `:lazy-list` double-float offsets, replaced hardcoded button paddings in `paint` with theme padding tokens, added `:left` float placement support, eliminated macro double-evaluation and added `unwind-protect` box cleanup on container macros, enforced `:id` checks on closed `popover`/`dialog` and `:placement` checks on `popover`, removed stale `:tool t` flags on `:selection-tag`/`:drag-ghost`, and wrapped multi-child `events-list` widgets in a column in `apps/studio/debug.lisp` ([0.3](docs/releases/0.3.md#bug-fixes)).
- A text field that flexes wider than the width it asks for showed its text from as far along as that narrower width needed (the end of a long value), not from the start; it keeps the caret in view at the width it is laid out at ([0.3](docs/releases/0.3.md#widgets)).
- After a press in one window that changed what another shows, a click of the machine interface or an MCP tool could find the other window idle with what it showed before; it is asked for its frame before the first's ends now ([0.3](docs/releases/0.3.md#bug-fixes)).
- A dock's chosen tab has its title in the theme's `:button-text`, the colour of words on what is chosen; in the text's colour, it could not be read in a theme whose chosen fill is its text colour ([0.3](docs/releases/0.3.md#widgets)).
- An app in an `app-pane` was not drawn again when the system went dark or light ([0.3](docs/releases/0.3.md#embedded-apps-app-pane-stage-and-inspector-pane)).
- A float whose anchor is another box, and nothing else in the frame changed, is laid out again: the designer's outline follows the selection ([0.3](docs/releases/0.3.md#bug-fixes)).
- Text fields, combo boxes and text areas take what is typed through the system's input method: Japanese, Chinese and Korean, accents made with dead keys, and the Character Viewer ([0.3](docs/releases/0.3.md#input-methods-and-text-editing)).
- Two things at the top of an app, with ids of their own, are an error instead of the last alone being shown ([0.3](docs/releases/0.3.md#bug-fixes)).
- Command-Z and Command-Shift-Z undo and redo in text fields, combo boxes and text areas ([0.3](docs/releases/0.3.md#input-methods-and-text-editing)).
- An app that is only a dialog, with nothing under it, shows the dialog instead of an empty window ([0.3](docs/releases/0.3.md#bug-fixes)).
- The pointer is a text cursor over text that can be edited or selected ([0.3](docs/releases/0.3.md#input-methods-and-text-editing)).
- The menu bar has the Edit and Window menus and the application menu's Hide, Hide Others and Show All ([0.3](docs/releases/0.3.md#windowing)).
- A keyboard shortcut with Command and Option (`(shortcut #\i :command :option)`) is the key pressed, not what Option makes of it ([0.3](docs/releases/0.3.md#bug-fixes)).
- `open-session` returns once the window has made its first frame, so a screenshot taken at once is of the window and not one pixel ([0.3](docs/releases/0.3.md#bug-fixes)).
- A field's `:labelled-by` names the label nearest it, so two containers can each have a label and a field with the same ids ([0.3](docs/releases/0.3.md#bug-fixes)).
- A panel whose `:color` is transparent draws nothing behind what is in it, instead of the theme's panel colour ([0.3](docs/releases/0.3.md#bug-fixes)).
- A slider whose value the app rounds no longer warns that a frame did not settle while it is dragged ([0.3](docs/releases/0.3.md#bug-fixes)).
- The wheel over a list, a scroll container or a text area that cannot move any further that way scrolls the container it is in ([0.3](docs/releases/0.3.md#bug-fixes)).

### Security

## [0.2.0] - 2026-11-01

### Added

- VoiceOver reads every widget, can press buttons, check boxes, options and rows, move a slider and give a field the keyboard, and is told when they change ([0.2](docs/releases/0.2.md#voiceover-reads-the-screen)).
- `:live` on `label` and `paragraph`: a screen reader reads the text out whenever it changes, wherever its cursor is ([0.2](docs/releases/0.2.md#voiceover-reads-the-screen)).
- `scroll`, a container that shows what is inside it in a window moved by the wheel ([0.2](docs/releases/0.2.md#a-scroll-container)).
- `lazy-list`, a scrolling list that describes only the rows that show, so a million rows cost what the visible ones do ([0.2](docs/releases/0.2.md#a-list-that-builds-only-the-rows-that-show)).
- `text-area`, a text field of several lines whose long lines go on in the next ([0.2](docs/releases/0.2.md#a-text-area)).
- A gallery example with every widget and container on one page ([0.2](docs/releases/0.2.md#examples)).
- `switch`, `spinner`, and `:direction :vertical` on `choice` for radio buttons ([0.2](docs/releases/0.2.md#a-switch-radio-buttons-and-a-spinner)).
- `dropdown`, whose menu floats above the screen ([0.2](docs/releases/0.2.md#a-dropdown)).
- `menu-button`, and `context-menu`, a menu on a right-click or Control-click anywhere in an area ([0.2](docs/releases/0.2.md#a-menu-button-and-context-menus)).
- A press of the primary button with Control down is a secondary press, as on a Mac ([0.2](docs/releases/0.2.md#a-menu-button-and-context-menus)).
- `secondary-click` in the machine interface and `secondary_click` in the MCP server ([0.2](docs/releases/0.2.md#a-menu-button-and-context-menus)).
- `:tooltip` on every widget ([0.2](docs/releases/0.2.md#tooltips)).
- `popover` and `dialog`, a modal one that keeps the pointer and the keyboard ([0.2](docs/releases/0.2.md#popovers-and-dialogs)).
- `toast`, words at the bottom of the window for a while, read out by VoiceOver as they come ([0.2](docs/releases/0.2.md#toasts)).
- `combo-box`, a text field with a menu of suggestions ([0.2](docs/releases/0.2.md#a-combo-box)).
- `open-file-dialog` and `save-file-dialog`, the system's Open and Save panels ([0.2](docs/releases/0.2.md#the-systems-file-panels)).
- Themes: a light theme beside the dark one, the window following the system's setting; `define-theme`, `make-theme` and `with-theme`, for a window or a part of one ([0.2](docs/releases/0.2.md#themes)).
- A theme designer, `apps/theme-designer` ([0.2](docs/releases/0.2.md#themes)).

### Changed

- The words of a disabled button are dimmed ([0.2](docs/releases/0.2.md#themes)).
- `label` and `paragraph` with no `:size` are the theme's font size (15 in the themes that come with the library) ([0.2](docs/releases/0.2.md#themes)).
- The machine interface's `type-text` and `set-value` type a line feed as Return (in a text field, that submits it); `click`, `double-click` and `set-value` refuse a thing scrolled out of sight ([0.2](docs/releases/0.2.md#machine-interface)).

### Deprecated

### Removed

### Fixed

- Copy, cut and paste in a text field with Command-C, Command-X and Command-V, through the system's clipboard ([0.2](docs/releases/0.2.md#bug-fixes)).
- Text that is not edited can be selected with the pointer and copied, with `:selectable` on `label` and `paragraph` ([0.2](docs/releases/0.2.md#bug-fixes)).
- A double-click in a text field, a text area or a combo box selects a word, and a triple-click the field or the paragraph; a drag after them goes on by whole words or lines ([0.2](docs/releases/0.2.md#bug-fixes)).
- Text in many fonts or sizes no longer stops the window with "The glyph atlas is full": the atlas starts again, and the frame is drawn again ([0.2](docs/releases/0.2.md#bug-fixes)).

### Security

## [0.1.0] - 2026-10-31

### Added

- Windowing: `open-app`, `run-app` and `close-app` open a window from the REPL or as a program ([0.1](docs/releases/0.1.md#opening-a-window-from-the-repl)).
- Reload: compiling or saving changes the open window, with `state-let` state and the widgets' state kept ([0.1](docs/releases/0.1.md#changing-an-app-while-it-is-open)).
- Widgets: eleven widgets and six containers, each widget with a required `:id` ([0.1](docs/releases/0.1.md#widgets-and-ids)).
- Canvas: an area to draw in and handle input for ([0.1](docs/releases/0.1.md#a-canvas-for-drawing)).
- `state` reads a kept variable of the open app from the REPL.
- Agents and tests: a semantic tree of the screen, a machine interface to work an app by name (`almighty-bolt/machine`), and an opt-in MCP server for the open app (`almighty-bolt/mcp`) ([0.1](docs/releases/0.1.md#the-screen-as-a-tree-and-a-machine-interface)).

[Unreleased]: https://github.com/killianarts/almighty-bolt/compare/v0.6.0...HEAD
[0.6.0]: https://github.com/killianarts/almighty-bolt/compare/v0.5.0...v0.6.0
[0.5.0]: https://github.com/killianarts/almighty-bolt/compare/v0.4.0...v0.5.0
[0.4.0]: https://github.com/killianarts/almighty-bolt/compare/v0.3.0...v0.4.0
[0.3.0]: https://github.com/killianarts/almighty-bolt/compare/v0.2.0...v0.3.0
[0.2.0]: https://github.com/killianarts/almighty-bolt/compare/v0.1.0...v0.2.0
[0.1.0]: https://github.com/killianarts/almighty-bolt/releases/tag/v0.1.0
