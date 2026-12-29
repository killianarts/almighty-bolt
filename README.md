# almighty-bolt

An immediate-mode, GPU-accelerated native GUI library for Common Lisp. Interfaces are plain functions run top-to-bottom on demand — with zero CPU usage when idle, instant `C-c C-c` hot-reloading, and swappable design systems.

**Status:** 0.6 — macOS (Apple silicon, Metal) and Windows 11 (ARM64 and x64, Direct3D 11 & DirectWrite), on SBCL 2.6+. Linux (Wayland, OpenGL) is new (tested on Ubuntu 26.04 VMs). Early iOS and Android shells run on ECL (tested in the iOS Simulator and Android emulator, not yet on physical devices).

![Widget gallery rendered in the :almighty design system](docs/images/gallery.png)
*The built-in [Widget gallery](examples/gallery.lisp) running in the `:almighty` design system.*

## At a glance

```lisp
(defpackage #:counter
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)))
(in-package #:counter)

(defun make-counter ()
  (bolt:session-let ((count 0))                          ; state that survives reloads
    (lambda ()                                           ; called per frame: describes the screen
      (bolt:padding (:all 24)
        (bolt:row (:gap 16 :cross-align :center)
          (bolt:label (princ-to-string count) :id :count :size 32)
          (when (bolt:button "Count" :id :count-button)  ; true on the frame it is clicked
            (incf count)))))))

(bolt:open-app 'make-counter :title "Counter" :width 360 :height 160)
```

`open-app` opens the window and returns your REPL prompt immediately. Edit a label, press `C-c C-c` on `make-counter`, and the open window updates in about half a second with `count` preserved.

The library draws nothing by itself: visual style comes from a [design system](#design-systems-and-themes) loaded alongside your app, such as `almighty-bolt-almighty`. Using a local nickname (`bolt`) keeps your package namespace clean.

## Features

- **Immediate mode, idle at 0% CPU.** Interfaces are ordinary Lisp functions — no retained widget trees, observers, or signal graphs. Unlike typical immediate-mode toolkits, layout and drawing are skipped whenever nothing changes; animate values smoothly with `bolt:spring` and `bolt:tween` (see [Numbers that move](docs/reference.md#numbers-that-move)), or request frames directly with `(bolt:ask-for-frame)`.
- **Live hot-reloading.** Compiling your UI constructor updates every open window in place. `bolt:session-let` preserves app state, while widget IDs preserve carets, selections, scroll positions, and keyboard focus.
- **Rich widget & container library.** Text, paragraphs, buttons, text fields, combo boxes, text areas, code views, sliders, segmented choices, tabs, trees, dropdowns, menu buttons, checkboxes, switches, spinners, list boxes, progress bars, images, dividers, spacers, scrims, and canvases — plus flexible layout containers (`row`, `column`, `grid`, `stack`, `scroll`, `lazy-list`, `split`, `dock`, `pressable`, `app-pane`), floating overlays (menus, popovers, dialogs, tooltips, toasts), and native Open/Save dialogs.
- **Native rendering, text, IME & accessibility.** Direct GPU rendering via Metal, Direct3D 11, or OpenGL; native text shaping with full CJK/dead-key IME composition; Undo/Redo in text controls; native clipboard and file panels; and real screen-reader trees for VoiceOver (macOS and iOS), Narrator (Windows), Orca (Linux), and TalkBack (Android).
- **Touch & phones.** Touch scrolling and momentum, text-selection handles, pull-to-refresh, safe-area insets, system back navigation, and mobile navigation (`nav-stack`, `tab-bar`, `bottom-sheet`) that aim to feel native (and work with a mouse too). Early [iOS and Android shells](#phones-ios-and-android) run the same Lisp.
- **Swappable design systems & live themes.** Choose from standalone design systems (Almighty, Aqua, Genera) or define your own. Recompiling `define-theme` updates open windows immediately, following system dark/light mode automatically.
- **Visual Views & Studio.** Lay out interfaces visually as `define-view` files and wire them with `bolt:view` with compile-time verification. The GUI designer, Theme designer, live inspector, and Emacs/Sly bridge live in the separate [`almighty-bolt-studio`](https://github.com/killianarts/almighty-bolt-studio) repository.
- **Custom 2D Canvas.** GPU-accelerated drawing (rects, rounded gradients, procedural fill patterns, soft shadows, frosted glass, dashed borders, text, images, 9-slice) with direct pointer/keyboard events, cached when unchanged.
- **Multi-window & resilient errors.** Open multiple coordinated windows (`open-window`), embed zoomed live apps inside panes (`app-pane`), and keep the last good frame with an error bar if a frame signals an error.
- **Automation & MCP Server.** Programmatically drive live apps by semantic role/name/id (no sleeps or fragile pixel clicking) using the built-in `almighty-bolt/machine` package, or expose an opt-in `almighty-bolt/mcp` server so AI agents can inspect, interact with, and screenshot your app.

## Getting started

### Requirements

- **macOS:** Apple silicon (or Mac with Metal support), SBCL 2.6+, and [`vend`](https://github.com/fosskers/vend) 0.4+ for fetching dependencies into `vendored/`.
- **Windows:** Windows 11 (ARM64 or x64) and SBCL from sbcl.org (tested with 2.6.4 on ARM64 and 2.6.11 on x64). `vend` has not been tested on Windows yet; fetch `vendored/` on macOS or Linux and copy it over (replacing the `vendored/almighty-bolt-almighty` symlink with a real directory if present).
- **Linux:** a Wayland session, SBCL 2.6+, `vend` 0.4+, and the system libraries listed in [On Linux](docs/reference.md#on-linux).

### Try it in 60 seconds

**From the terminal (macOS / Linux):**

```sh
git clone git@github.com:killianarts/almighty-bolt.git
cd almighty-bolt
make deps                 # fetches dependencies + almighty-bolt-almighty into vendored/
make 7guis TASK=counter   # also try: temperature, flight, timer, crud, circles, cells, rows, editor, dashboard
```

**From an editor REPL (Sly / SLIME):**

```lisp
(load "/path/to/almighty-bolt/load-examples.lisp")

;; Counter (basics + live hot reload)
(almighty-bolt:open-app 'almighty-bolt-examples/counter:make-counter
                        :title "Counter" :width 360 :height 160)

;; Widget gallery (every widget, container, signature, and theme switcher)
(almighty-bolt:open-app 'almighty-bolt-examples/gallery:make-gallery
                        :title "Gallery" :width 960 :height 760)
```

> **Note on REPL threads:** On macOS, the window event loop must run on the main thread, so `open-app` expects a threaded editor REPL like Sly (`C-u M-x sly` → `sbcl`) or SLIME; from a bare terminal `sbcl`, use `run-app` instead (the window owns the process until closed). On Windows and Linux, `open-app` works from any REPL, including a terminal `sbcl` (on GNOME, install `libdecor-0-plugin-1-cairo` for terminal-REPL title bars).

**On Windows** (no `make`), run from the repository root:

```sh
sbcl --non-interactive --no-sysinit --no-userinit --load scripts/test.lisp
sbcl --non-interactive --no-sysinit --no-userinit --load examples/win32-smoke.lisp
```

`win32-smoke.lisp` opens windows on an active desktop and tests Microsoft's Japanese IME (requires Japanese among Windows input languages). See [On Windows](docs/reference.md#on-windows) for platform differences.

For a step-by-step walkthrough (opening a window, hot-reloading, building the to-do app, widget IDs, and MCP), read **[docs/getting-started.md](docs/getting-started.md)**.

### Add it to your app

`vend` doesn't list this library in the default registry, so create a `.vend-registry` at the root of your project (or `~/.config/vend/registry` as a global fallback — `vend` reads one or the other):

```
almighty-bolt https://github.com/killianarts/almighty-bolt.git
almighty-bolt-almighty https://github.com/killianarts/almighty-bolt-almighty.git
```

Depend on both `almighty-bolt` and at least one design system in your `.asd`:

```lisp
(defsystem "my-app"
  :depends-on ("almighty-bolt" "almighty-bolt-almighty")
  ...)
```

Run `vend get`, then point ASDF at your project:

```lisp
(require :asdf)
(asdf:initialize-source-registry
 '(:source-registry (:tree "/path/to/my-app/") :ignore-inherited-configuration))
(asdf:load-system "my-app")
```

## Core concepts

### Starting and managing windows

An app is a zero-argument **constructor** function returning the per-frame UI function. Pass the constructor **by symbol** (e.g., `'make-counter`) so recompiling it updates the live window.

| Call | What it does |
|---|---|
| `(bolt:open-app 'make-x :title "X" :width 360 :height 160)` | Opens a window and returns the REPL. Closing the window leaves Lisp running. |
| `(bolt:run-app 'make-x ...)` | Runs on the main thread until closed (for standalone programs via `sbcl --load`). Accepts `:hot t` and `:watch-systems '("my-system")`. |
| `(bolt:close-app)` | Closes the window opened by `open-app`. |
| `(bolt:open-window 'make-y :title "Y" ...)` | Opens an independent sibling window and returns its handle. Supports `:top`, `:left`, `:bottom`, `:right`, and `:beside`. |
| `(bolt:close-window window)` | Closes a window returned by `open-window`. |
| `(bolt:this-window)` | Inside a frame, returns the current window handle. |

See [Windows](docs/reference.md#windows), [Menus](docs/reference.md#menus) (`app-menu`, `shortcut`), and [Dragging](docs/reference.md#dragging) (`drag-source`, `drop-target`) in the reference for details.

### State

Widgets do not own app state — your app does. `bolt:session-let` (and sequential `bolt:session-let*`) binds session state that persists across frames and hot reloads until the window closes. Edit a variable's initial form and recompile to reset that variable.

From the REPL, inspect or update session state directly:

- `(bolt:state 'counter::count)` — reads a kept variable from the open app.
- `(setf (bolt:state 'counter::count) 10)` — updates it and schedules a redraw.
- `(bolt:reset-state)` — clears all kept session state.

### Widgets & containers

Every widget requires a unique `:id` within its container (used to track focus, carets, scroll state, and semantic identity across frames and reloads; missing or duplicate IDs raise a clear error). Pass `:tooltip` to show hover text.

Stateful widgets take your current value and return the updated value plus whether it changed. Use `bolt:sync` (or `bolt:on-change`, or `multiple-value-bind`) to wire them cleanly:

```lisp
(bolt:sync name (bolt:text-field name :id :name :width 160))

;; Or react explicitly when a value changes:
(multiple-value-bind (text changed submitted) (bolt:text-field name :id :name :width 160)
  (when changed (setf name text))
  (when submitted (submit)))
```

| Category | Primitives |
|---|---|
| **Text & display** | `label`, `paragraph`, `code-view`, `image`, `progress`, `spinner`, `divider`, `spacer` |
| **Input & selection** | `button`, `text-field`, `combo-box`, `text-area`, `slider`, `choice`, `tabs`, `tree`, `menu-button`, `dropdown`, `checkbox`, `switch`, `list-box` |
| **Layout** | `column`, `row`, `grid`, `stack`, `padding`, `sized`, `panel`, `center`, `stage`, `pressable` |
| **Scrolling & workspaces** | `scroll`, `lazy-list`, `split`, `dock`, `app-pane`, `design-surface` |
| **Screens & sheets** | `nav-stack`, `tab-bar`, `bottom-sheet`, `safe-area` |
| **Overlays & system** | `context-menu`, `popover`, `dialog`, `scrim`, `toast`, `open-file-dialog`, `save-file-dialog`, `open-photo-dialog`, `share-dialog`, `alert-dialog`, `date-dialog`, `web-sign-in-dialog` |
| **Custom drawing** | `canvas` |

For full signatures and options, either run the interactive [Widget gallery](examples/gallery.lisp) (which prints every callable lambda list right under each widget) or consult [Widgets](docs/reference.md#widgets) and [Containers](docs/reference.md#containers) in the reference.

`share-dialog`, `alert-dialog`, `date-dialog`, and `web-sign-in-dialog` are mobile-only (returning `NIL` on desktop); `open-photo-dialog` falls back to the desktop Open panel filtered to images. See [Screens, tabs and sheets](docs/reference.md#screens-tabs-and-sheets) for mobile navigation.

### Design systems and themes

A design system supplies a widget **style** and one or more themes. Add any of them to your `.vend-registry` and `:depends-on`:

![Four themes side by side: Almighty, Almighty Dark, Aqua, and Genera](docs/images/design-systems.png)
*The same Preferences view rendered across Almighty, Almighty Dark, Aqua, and Genera without changing a line of UI code.*

- [`almighty-bolt-almighty`](https://github.com/killianarts/almighty-bolt-almighty) — glossy, square controls in light, dark, and Almighty Lisp blue/yellow themes (default for examples and tools).
- [`almighty-bolt-aqua`](https://github.com/killianarts/almighty-bolt-aqua) — classic Mac OS X pinstripes and gel.
- [`almighty-bolt-genera`](https://github.com/killianarts/almighty-bolt-genera) — Symbolics Lisp Machine windows.

The first design system loaded sets the default look; override it with `(bolt:set-window-themes :light :aqua :dark :almighty-dark)`. Create custom themes (with live hot reload) from any base theme:

```lisp
(bolt:define-theme :sea (:base :almighty)
  :accent "#20a090")

(bolt:with-theme (:sea)
  (bolt:button "Dive" :id :dive))
```

Explore colours, typography, spacing, and WCAG contrast live in the Theme designer inside [`almighty-bolt-studio`](https://github.com/killianarts/almighty-bolt-studio) (`(almighty-bolt-studio/theme-designer:open-designer)`), or see [Themes](docs/reference.md#themes) and [Styles](docs/reference.md#styles).

### Views & the GUI designer

A **view** is a visual layout saved as a Lisp file (`(bolt:define-view login (:column :form (:gap 12) ...))`). Load it before your app code and wire behaviour to widgets by ID:

```lisp
(bolt:session-let ((name "") (password ""))
  (lambda ()
    (bolt:view login
      (text-field :name :value name)
      (button :sign-in
              :enabled (plusp (length name))
              :on-press (sign-in name password)))))
```

Mismatched IDs, widget kinds, or options are caught at compile time, and saving a view in the GUI designer (in [`almighty-bolt-studio`](https://github.com/killianarts/almighty-bolt-studio)) updates open windows immediately without recompiling your app code. See [Views](docs/reference.md#views) and [`examples/sign-in/`](examples/sign-in/).

### Canvas

`bolt:canvas` provides a GPU-accelerated 2D drawing surface and returns pointer/keyboard events oldest first. Drawing calls are cached when unchanged. See the 7GUIs [Cells](examples/7guis/cells/app.lisp) and [Circles](examples/7guis/circles/app.lisp) apps, the IME text [editor](bench/stress/editor/app.lisp), and [Canvas](docs/reference.md#canvas).

### Phones (iOS and Android)

The same Lisp runs on iOS 15+ and Android 12+ (arm64) via ECL 26.5.5 (early: tested in the iOS Simulator and Android emulator, not yet on physical devices). Register an app by name:

```lisp
(almighty-bolt/mobile/c-api:register-app "counter" 'make-counter)
```

Build on an Apple silicon Mac with `ecl-26.5.5.tgz` in `DIR/downloads/ecl/`. iOS requires Xcode; Android requires the Android SDK, NDK, Gradle, and HarfBuzz/FreeType sources.

```sh
native/build-ecl.sh DIR host        # then: ios-sim, or android (with ANDROID_NDK_HOME set)
ECL=DIR/ecl-host/bin/ecl ECL_IOS_SIM=DIR/ecl-ios-sim native/ios/build.sh simulator
native/android/build.sh             # reads ECL, ECL_ANDROID, ANDROID_HOME, ANDROID_NDK_HOME, HARFBUZZ_SRC, FREETYPE_SRC
native/push.sh ios examples/counter.lisp   # pushes new source into a running development build
```

Set `BOLT_SYSTEM` to package your own system instead of the sample app. See [Phones and touch](docs/reference.md#phones-and-touch) for script environment variables and live-reload launch flags.

### Shipping an app

A `bundle.sexp` describes an app once. The bundler makes it into a macOS `.app` in a `.dmg`, a Windows program with an installer, a Linux Flatpak, an iOS archive, or an Android `.aab` and `.apk`, each built on the system that can build it:

```sh
sbcl --script scripts/bundle.lisp macos path/to/bundle.sexp   # or windows, linux, ios, android
sbcl --script scripts/assistant.lisp path/to/bundle.sexp      # the same, in a window
```

See [Bundling](docs/bundling.md) for what each needs, signing, and the GitHub Actions workflow it can write.

### Automation & MCP server

Every widget emits a **semantic tree** (role, label, value, bounds, state) used by VoiceOver, Narrator, Orca, TalkBack, tests, and agents:

- **`almighty-bolt/machine`** (built into the `almighty-bolt` system) drives an open window deterministically from Lisp with no sleeps:

```lisp
(let ((session (almighty-bolt/machine/host-session:open-session)))
  ;; assuming local nickname m for almighty-bolt/machine
  (m:see session)
  (m:set-value session "Ada" :role :text-field :name "Name:")
  (m:click session :role :button :name "Create")
  (m:screenshot session))  ; PNG byte vector
```

- **`almighty-bolt/mcp`** (separate opt-in system; requires `com.inuoe.jzon` via `vend get com.inuoe.jzon`) exposes an [MCP](https://modelcontextprotocol.io) server on `127.0.0.1` only:

```lisp
(asdf:load-system "almighty-bolt/mcp")
(almighty-bolt/mcp:start-mcp-server :port 7071)
```

Anything on your machine that can reach that port can operate the app, so leave it disabled in production apps where you don't want local automation. See [The machine interface](docs/reference.md#the-machine-interface) and [The MCP server](docs/reference.md#the-mcp-server).

## Examples & tools

| What to explore | Where to look | How to run it |
|---|---|---|
| Basics & `session-let` | [`examples/counter.lisp`](examples/counter.lisp) | `(bolt:open-app 'almighty-bolt-examples/counter:make-counter)` after loading [`load-examples.lisp`](load-examples.lisp) |
| Dynamic lists & stable `:id`s | [`examples/todo.lisp`](examples/todo.lisp) | `(bolt:open-app 'almighty-bolt-examples/todo:make-todo :width 360 :height 320)` |
| Every widget, signature & live theme switcher | [`examples/gallery.lisp`](examples/gallery.lisp) | `(bolt:open-app 'almighty-bolt-examples/gallery:make-gallery :width 960 :height 760)` |
| Visual views (`define-view`) & custom theme (`:flight-manual`) | [`examples/sign-in/`](examples/sign-in/) | `(asdf:load-system "almighty-bolt-examples/sign-in")` then `(bolt:open-app 'almighty-bolt-examples/sign-in:make-login)` |
| Classic 7GUIs tasks (incl. `canvas` Cells & Circles) | [`examples/7guis/`](examples/7guis/) | `make 7guis TASK=cells` (or `counter`, `temperature`, `flight`, `timer`, `crud`, `circles`) |
| Stress apps (dashboard, 1M-row list, IME editor) | [`bench/stress/`](bench/stress/) | `make 7guis TASK=rows` (or `dashboard`, `editor`) |
| Studio workspace (Designers, Inspector, Emacs bridge) | [`almighty-bolt-studio`](https://github.com/killianarts/almighty-bolt-studio) | Separate repository; see its README |

## Documentation, testing & roadmap

| Document | Contents |
|---|---|
| [docs/getting-started.md](docs/getting-started.md) | Step-by-step tutorial with Emacs/Sly, hot reload, `:id`s, `run-app`, and MCP |
| [docs/reference.md](docs/reference.md) | Complete API reference for widgets, containers, themes, styles, views, canvas, windows, and MCP |
| [docs/roadmap.md](docs/roadmap.md) | Planned features (additional widgets, effects, caching, web view, X11, Coalton) |
| [docs/releases/](docs/releases/) | Release notes for each version |
| [CLAUDE.md](CLAUDE.md) | Repository conventions and development workflow |

```sh
make test    # compiles cleanly with no warnings and runs headless integration/E2E tests
make smoke   # opens live windows: REPL, hot reload, run-app, multi-window, accessibility
```

almighty-bolt is released under the [MIT license](LICENSE).
