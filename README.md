# almighty-bolt

An Immediate Mode GUI library for Common Lisp. The library aims to make building
cross-platform GUIs as simple as possible without sacrificing performance or
memory efficiency. Building and understanding interfaces is far easier than in
other frameworks like McClim, Flutter, GPUI, React, etc.

**Status:** 0.4. macOS (Apple silicon is what it is tested on) and Windows 11
on ARM64 and x64; SBCL only. Design systems to choose from, dark and light
as the system is, and themes of your own. Has an MCP interface.
Linux support is planned.

```lisp
(defpackage #:counter
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)))
(in-package #:counter)

(defun make-counter ()
  (bolt:session-let ((count 0))            ; state that survives a reload
    (lambda ()                           ; called every frame: describes the whole screen
      (bolt:padding (:all 24)
        (bolt:row (:gap 16 :cross-align :center)
          (bolt:label (princ-to-string count) :id :count :size 32)
          (when (bolt:button "Count" :id :count-button)   ; true on the frame it is clicked
            (incf count)))))))

(bolt:open-app 'make-counter :title "Counter" :width 360 :height 160)
```

`open-app` opens the window and gives you the REPL back. Change a label, press
C-c C-c on `make-counter`, and the window changes in about half a second with
the count where it was.

The library draws nothing by itself: what the window looks like is a
[design system](#design-systems) that is loaded with it, such as
`almighty-bolt-almighty`.

`bolt` is a local nickname, so none of the library's names are imported into
your package. In code they take the prefix (`bolt:row`); the table of widgets
below lists them bare.

## Features

- **Immediate mode.** Unlike retained mode (McClim, many non-Lisp UI frameworks)
  or reactive-hybrid mode (Flutter, GPUI, React) UIs, interfaces are simple
  function calls that rerender the UI wholesale. No complex state/signal
  management necessary.

  Unlike a normal immediate mode UI, layout and drawing are skipped when nothing
  affects sizes. Nothing happening in the window? No drawing. We love your CPU
  and respect your battery.
  
- **Hot-reloading.** Just because UI elements aren't individual objects with their
  own state doesn't mean you lose Lisp's typical hot-reloading. Compiling your
  app's UI function updates live, open apps.

- **Twenty-two widgets and fourteen containers.** Label, paragraph, button, menu
  button, text field, combo box, text area, code view, slider, choice, tabs,
  dropdown, check box, switch, spinner, list box, progress bar, divider, image,
  canvas, scrim and spacer; row, column, stack, padding, sized, panel, center,
  grid, pressable, scroll, lazy list, context menu, popover and dialog.
  Menus, popovers, dialogs, tooltips and toasts float above the screen, and the
  system's Open and Save panels choose files.

- **Design systems.** What the widgets look like is a project of its own, loaded
  with your app: Almighty, Aqua, System 6, Genera, Prototype, or yours.

- **Canvas.** For drawing non-widget elements.

- **Inspector.** While you develop an app, Command-Option-I (Control-Shift-I on Windows) in its window opens
  the inspector in a window beside it: pick a widget to see what it is (its
  kind, id, value, place, size and theme), change its value, and change its
  theme while you look.

- **MCP Server.** For our LLM friends.
  
## Getting it

You need a Mac with a GPU that runs Metal, SBCL (2.6 is what this is developed
on) and [`vend`](https://github.com/fosskers/vend) (0.4 or later), the tool that
fetches Lisp dependencies into a project's `vendored/`.

### For your app

`vend` does not know this library, so say where it is, and where the
[design system](#design-systems) is that your app is drawn in, in a file called
`.vend-registry` at the root of your project:

```
almighty-bolt https://github.com/killianarts/almighty-bolt.git
almighty-bolt-almighty https://github.com/killianarts/almighty-bolt-almighty.git
```

Name both in your system, and fetch them, with what they need, into `vendored/`
with `vend get`:

```lisp
(defsystem "my-app"
  :depends-on ("almighty-bolt" "almighty-bolt-almighty")
  ...)
```

The same lines in `~/.config/vend/registry` are for every project that has no
`.vend-registry` of its own; `vend` reads one file or the other, never both. It
fetches the newest version of each, and leaves alone what is in `vendored/`
already.

Then point ASDF at your project and load it:

```lisp
(require :asdf)
(asdf:initialize-source-registry
 '(:source-registry (:tree "/path/to/my-app/") :ignore-inherited-configuration))
(asdf:load-system "my-app")
```

### To try it, or work on it

```sh
git clone git@github.com:killianarts/almighty-bolt.git
cd almighty-bolt
make deps       # vend get, with the checkout of Almighty beside this one if there is one
make test       # compile without warnings, then the integration and end-to-end tests
make smoke      # opens windows: the REPL check, the hot reload check, run-app, more than one window
```

On Windows you need Windows 11 (ARM64 or x64), SBCL from sbcl.org (2.6.4 for
ARM64 and 2.6.11 for x64 are what it is tested with) and the same `vendored/`:
`vend` has not been tried on Windows, so fetch it with `make deps` on a Mac or
Linux and copy the tree over; `vendored/almighty-bolt-almighty` can be a link to
the checkout beside this one, and then put a copy of that in its place. There is no `make`; from the repository:

```sh
sbcl --non-interactive --no-sysinit --no-userinit --load scripts/test.lisp
sbcl --non-interactive --no-sysinit --no-userinit --load examples/win32-smoke.lisp
```

The second opens windows, on the desktop of a person who is signed in, and types
through Microsoft's Japanese IME, so it wants Japanese among their input
languages. [On Windows](docs/reference.md#on-windows) says what differs there.

To use it from a Lisp, point ASDF at the repository (so that it finds
`vendored/` too) and load it:

```lisp
(require :asdf)
(asdf:initialize-source-registry
 '(:source-registry (:tree "/path/to/almighty-bolt/") :ignore-inherited-configuration))
(asdf:load-system "almighty-bolt-examples")
```

[docs/getting-started.md](docs/getting-started.md) takes you from here to a
to-do list, with Emacs and Sly.

## Starting an app

An app is a function of no arguments, its **constructor**, that makes the
function that describes the screen. Give it by name, so that compiling it again
is what the window runs.

|                                                             |                                                                                                                                                                                                                                                      |
|-------------------------------------------------------------|------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `(bolt:open-app 'make-x :title "X" :width 360 :height 160)` | Opens a window and gives the REPL back. Closing the window leaves Lisp running, and `open-app` can be called again.                                                                                                                                  |
| `(bolt:run-app 'make-x ...)`                                | For a program that is only a window (`sbcl --load app.lisp`): it runs on the main thread, and closing the window ends the process. `:hot t` remakes the app when code is compiled, `:watch-systems '("my-system")` also when a source file is saved. |
| `(bolt:close-app)`                                          | Closes the window that `open-app` opened.                                                                                                                                                                                                            |
| `(bolt:open-window 'make-y :title "Y")`                     | Opens another window with an app of its own, from a button or the REPL, and returns it; a press in one window draws the others. `:top`, `:left`, `:bottom`, `:right` (from the screen's edges) or `:beside window` say where it opens. See [Windows](docs/reference.md#windows). |
| `(bolt:close-window window)`                                | Closes a window that `open-window` returned.                                                                                                                                                                                                         |
| `(bolt:this-window)`                                        | In an app's function, the window it is in: for `close-window`, or for `open-window`'s `:beside`.                                                                                                                                                     |
| `(bolt:define-view login form)`                             | Defines a view made in the GUI designer, which saves a file of this form. See [Views](#views).                                                                                                                                                       |
| `(bolt:view login clause ...)`                              | Draws a view, with the code wired to its widgets by their ids: options, `:on-press`, `:value`, `:contents`.                                                                                                                                          |
| `(bolt:define-widget-entry :kind (...) ...)`                | Puts a widget of your own in the catalogue: its options, what can be wired to it, how it is drawn.                                                                                                                                                   |
| `(bolt:app-menu "File" items)`                              | A menu of the app's own in the menu bar, with shortcuts; returns the item chosen. See [Menus](docs/reference.md#menus).                                                                                                                              |
| `(bolt:drag-source (:id :x :payload p) ...)`                | Drags what is in it, carrying P; `drop-target` takes it where it is let go. See [Dragging](docs/reference.md#dragging).                                                                                                                              |

## State

In almighty-bolt, widgets don't hold state--apps do. `bolt:session-let` is `let`
for an app's session state: the data the app is working with while it is open,
as against what it saves to a file or a database. What it binds stays between
frames and across reloads, and is gone when the app quits. The caret and selection of text fields, the scroll of
lists and which widget has the keyboard are kept too, by widget id. 
Edit a variable's initial form and it starts over; close the window and open it
again to start the whole app over.

`(bolt:state 'name)` reads a kept variable of the open app from the REPL (`(bolt:state 'counter::count)`), `(setf (bolt:state 'name) val)` updates it and redraws, and `(bolt:reset-state)` clears kept session variables. `bolt:session-let*` binds session variables sequentially like `let*`.

## Widgets

Widgets are simple functions that can be composed into a GUI. Each takes a
required `:id`, a name that stays with the widget from frame to frame: it keeps
a text field's caret across frames and across a hot-reload/function compile, and
it is what tests and agents find the widget by. Leave it out, or use one twice
in a container, and the error names the widget. Each also takes `:tooltip`,
words shown when the pointer rests on it. Pass a widget the value your app
holds, and it gives you the new one:

```lisp
(multiple-value-bind (text changed) (bolt:text-field name :id :name :width 160)
  (when changed (setf name text)))
```

| Call                                                                         | Returns                                                                     |
|------------------------------------------------------------------------------|-----------------------------------------------------------------------------|
| `(label text &key id size weight font color flex live selectable)`           |                                                                             |
| `(paragraph text &key id size weight font color flex live selectable)`       | text broken into lines to the width it is given                             |
| `(progress fraction &key id labelled-by width flex)`                         |                                                                             |
| `(button text &key id enabled flex font style icon)`                         | true when clicked (`:style` `:primary`, `:secondary`, `:plain`; `:icon` an image) |
| `(text-field string &key id labelled-by width invalid enabled flex plain placeholder focus align)` | the text now, whether it was changed this frame, whether Return was pressed |
| `(combo-box string suggestions &key id labelled-by width invalid enabled flex plain placeholder focus max-rows)` | the text now, whether it changed, whether a suggestion was taken, whether Return was pressed |
| `(text-area string &key id labelled-by width rows enabled flex font plain read-only placeholder focus)` | the text now (lines end in a line feed), whether it was changed this frame  |
| `(slider value minimum maximum &key id labelled-by width enabled flex style step)` | the value now, whether it was changed                                       |
| `(choice options selected &key id labelled-by direction style enabled flex rule key label test)` | the index (or key) now, whether it was changed (`:direction :vertical`: radio buttons) |
| `(tabs titles selected &key id labelled-by enabled flex font rule key label test)` | the index (or key) now, whether it was changed (a tab bar; the app draws the page) |
| `(tree roots &key id children label key selected labelled-by flex)`          | the key selected now, whether it was changed (items open and close)         |
| `(menu-button text items &key id enabled flex max-rows)`                     | the item chosen from its menu, on the frame it is chosen                    |
| `(dropdown options selected &key id labelled-by width enabled flex max-rows style key label test)` | the index (or key) now, whether it was changed (its menu floats above the screen) |
| `(checkbox label checked &key id labelled-by enabled flex style)`            | the state now, whether it was changed                                       |
| `(switch label on &key id labelled-by enabled flex)`                         | the state now, whether it was changed                                       |
| `(spinner &key id labelled-by size flex)`                                    | (it goes round while it shows, and asks for the frames it needs)           |
| `(list-box items selected &key id labelled-by rows width enabled flex key label test)` | the index (or key) now, whether it was changed                     |
| `(canvas width height painter &key id labelled-by focusable autofocus cursor flex)` | the events for the canvas, oldest first (`width`/`height` may be `nil`)     |
| `(divider &key id direction thickness color dash flex)`                      | (a thin line between items; needs no id)                                    |
| `(scrim &key id)`                                                            | true when pressed: a translucent layer over what is before it in a `stack`  |
| `(spacer &key flex)`                                                         | (empty room that takes the free space of its row or column; it needs no id) |

Containers take their options in a list and their children after it:
`(bolt:column (:gap 10 :cross-align :center) ...)`. They are `column`, `row`,
`stack`, `padding`, `sized` (constrains a single child to explicit `:width`, `:height`,
`:min-*`, `:max-*`, clipping only on overflow), `panel`, `center`, `grid` (children in columns and rows:
`(bolt:grid (:id :month :columns 7 :row-heights :uniform) ...)`), `pressable`
(a container pressed as a button is, which returns true when clicked), `scroll` (a window onto what is inside
it, moved by the wheel or its bar: `(bolt:scroll (:id :log :height 300) ...)`) and
`lazy-list` (a scrolling list that describes only the rows that show:
`(bolt:lazy-list (task tasks :id :tasks :key #'task-id) ...)`), `split` (two
panes with a divider between them that is dragged: `(bolt:split (:id :sides
:size 240) left right)`), `dock` (panes in groups of tabs that are dragged to
other groups or split them: `(bolt:dock (:id :studio) (:outline "Outline" ...)
(:canvas "Canvas" ...))`), `app-pane` (another app, working, in an area of this
one, at a zoom: `(bolt:app-pane 'my-app:make-app :id :running :zoom 2)`) and
`inspector-pane` (the inspector of it, beside it), and
`context-menu` (a menu on a right-click anywhere in it, which returns the item
chosen: `(bolt:context-menu (:id :menu :items '("Cut" "Copy")) ...)`), and
`design-surface` (what is in it is drawn but does not work, and a press on it
returns the id of what it was on: for a designer). Containers
take `:width`, `:height` and `:min-`/`:max-` of each, and a `spacer` takes the free room of its
row or column. A still app draws nothing and costs no
CPU; an animation asks for its next frame with `(bolt:ask-for-frame)`, and
`(when (bolt:shortcut #\s :shortcut) (save))` is a keyboard shortcut (Command-S on a Mac, Control-S elsewhere). The
options of each, `:flex` and `:labelled-by` are in
[docs/reference.md](docs/reference.md#widgets).

## Design systems

A design system has a style, which draws every widget, and themes in it. Each is
a project of its own; add it to your app's [`.vend-registry`](#for-your-app) and
to what your system depends on:

- [`almighty-bolt-almighty`](https://github.com/killianarts/almighty-bolt-almighty): glossy, square faces
  on whatever can be pressed, in a light theme, a dark one, and Almighty Lisp's
  blue and yellow. It is the one the library's own examples and tools use, and
  its `make deps` fetches it.
- [`almighty-bolt-aqua`](https://github.com/killianarts/almighty-bolt-aqua): Mac OS X's first look,
  pinstripes and gel.
- [`almighty-bolt-system-6`](https://github.com/killianarts/almighty-bolt-system-6): the Macintosh in
  one bit to a pixel.
- [`almighty-bolt-genera`](https://github.com/killianarts/almighty-bolt-genera): the windows of a
  Symbolics Lisp Machine.
- [`almighty-bolt-prototype`](https://github.com/killianarts/almighty-bolt-prototype): flat black and
  white, dark or light, with hairline edges.

The first one loaded is what windows are drawn in, and
`(bolt:set-window-themes :light :aqua :dark :almighty-dark)` says otherwise. To
make one, see [Styles](docs/reference.md#styles).

## Themes

A theme of your own is a design system's with some of it changed: a few
colours, the rest worked out from them. It can be the whole window's or one
part's:

```lisp
(bolt:define-theme :sea (:base :almighty) :accent "#20a090")

(bolt:with-theme (:sea)
  (bolt:button "Dive" :id :dive))
```

Compile a `define-theme` again and the open window shows it at once.
[The reference](docs/reference.md#themes) has what a theme sets.

## Views

A view is a piece of a window made in the GUI designer and saved as a file that
defines it, `(bolt:define-view login (:column :form (:gap 12) ...))`, in the
app's package. The app
loads that file before its own code and wires its code to the view by the ids
the designer gave, naming each widget as a call to it would:

```lisp
(bolt:session-let ((name "") (password ""))
  (lambda ()
    (bolt:view login
      (text-field :name :value name)                 ; shows NAME, and typing sets it
      (button :sign-in :enabled (plusp (length name))
                       :on-press (sign-in name password)))))
```

What is not wired is as the designer left it. Wiring that does not fit the
view (an id it does not have, a widget of another kind, an option the widget
does not take) is an error when the code is compiled, and the designer says so
when a view is saved that no longer fits its code. Saving a view in the
designer shows it in an open window at once, without the code being compiled
again. [The reference](docs/reference.md#views) has the rest.

## Canvas

`bolt:canvas` is an area that you draw in and handle the pointer and keyboard
for. Give it a painter, which is called with the display list, the context and
the size, and it returns the events for the area; what the painter draws is
drawn once if it is the same as last frame. The 7GUIs Cells and Circles and the
editor in [`bench/stress/`](bench/stress) are canvases.
[The reference](docs/reference.md#canvas) has the drawing calls and the events.

## Working an app from a program or an agent

The screen is also a **semantic tree**: every widget says what it is, what it is
called, what it holds, its state and where it is. VoiceOver reads it (Narrator
on Windows), and can press and adjust what it reads. Two systems let a program use it.

**`almighty-bolt/machine`** is the Lisp side: a session on the open window that
does what a person's hands do, and returns when the app has answered. There are
no sleeps.

```lisp
(let ((session (almighty-bolt/machine/host-session:open-session)))   ; the window that open-app opened
  ;; m is a nickname for almighty-bolt/machine
  (m:see session)                                                    ; the tree
  (m:set-value session "Ada" :role :text-field :name "Name:")
  (m:click session :role :button :name "Create")
  (m:screenshot session))                                            ; a PNG, in a vector of bytes
```

**`almighty-bolt/mcp`** is an [MCP](https://modelcontextprotocol.io) server for
the open app, so that an agent can see it and use it. It does nothing until you
start it, and it listens on `127.0.0.1` only.

```lisp
(asdf:load-system "almighty-bolt/mcp")
(almighty-bolt/mcp:start-mcp-server :port 7071)
```

Anything on your machine that can connect to the port can work the app, so leave
it off in an app whose buttons you would not let any program press. The
[reference](docs/reference.md#the-machine-interface) has the calls, and the nine
tools and how to point an MCP client at the server
([MCP server](docs/reference.md#the-mcp-server)). In an app
of your own, `vend get com.inuoe.jzon` fetches what it needs.

## Roadmap

Linux support, additional widgets, and tooling polish are tracked in
[docs/roadmap.md](docs/roadmap.md). (Images/icons, custom themes, multiple
windows, the theme designer and the GUI designer are already implemented.)

## Examples

- [`examples/`](examples): a counter, a to-do list, and a gallery of every
  widget and container with what each returns and how it is called (its
  arguments and options), written with the public package
  only: `(bolt:open-app 'almighty-bolt-examples/gallery:make-gallery :width 960
  :height 760)` after loading [`load-examples.lisp`](load-examples.lisp).
- [`apps/theme-designer/`](apps/theme-designer): a theme designer. Start
  from a theme, pick its colours, type its font, size and corners, give any
  colour worked out from them, see every kind of widget in it as you do,
  check that its text is readable, undo and redo, and save it as a
  `define-theme` form:
  `(almighty-bolt-theme-designer:open-designer)` after loading the systems
  `almighty-bolt-theme-designer` and `almighty-bolt-almighty` (or another design
  system).
- [`apps/gui-designer/`](apps/gui-designer): the start of a GUI designer. A
  view made of labels, buttons, text fields, columns and rows is drawn as it
  will look; add widgets to it, select one in it or in its outline to change
  its id and options, undo and redo, and save it as a `define-view` file for an
  app to load and wire, which an open window shows at once:
  `(almighty-bolt-gui-designer:open-designer)` after loading the systems
  `almighty-bolt-gui-designer` and `almighty-bolt-almighty` (or another).
- `almighty-bolt-studio`, a repository of its own: the studio, the parts of the
  GUI designer and of the theme designer as panes of one window, with the app
  being made running in it.
- [`examples/7guis/`](examples/7guis): the seven 7GUIs tasks.
  [`bench/stress/`](bench/stress) has a dashboard, a million-row list and a text
  editor with input-method support.

`make test` compiles the project and runs the integration and end-to-end tests,
with no window; `make smoke` opens windows. [`CLAUDE.md`](CLAUDE.md) says how
the project is worked on, and [`docs/releases/`](docs/releases) has the release
notes.

almighty-bolt is released under the [MIT license](LICENSE).
