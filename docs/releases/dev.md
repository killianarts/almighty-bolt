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

## What's new in X.Y

### Major feature name

What it lets you do, in a sentence or two, and the problem it replaces.

```lisp
(example)
```

What the example does or returns. List the new options if there are several.
Links to reference documentation: [`symbol`](../reference/page.md#symbol).

### Minor features

#### Windowing

- [`symbol`](../reference/page.md#symbol) now does X.

#### Rendering

- What the widgets look like is now a **style**, a CLOS object with a method for each thing there is to
  draw, and a theme says which with `:style`. `(define-style my-look-style (some-style))` makes one from
  another, and a plain `defmethod` of a `paint-` function shows in the open windows at once. The library
  has the functions and no style; [design systems](#design-systems-are-projects-of-their-own) have the
  styles. See [Styles](../reference.md#styles).
- [`push-rounded-gradient`](../reference.md#canvas) draws vertical rounded-rectangle gradients on
  both Metal and Direct3D 11.
- [`app-pane`](../reference.md#containers) takes `:theme`, what the app in it is drawn in.
- The scrollbar of a [`scroll`, a `lazy-list`](../reference.md#containers) and a `list-box` can be
  dragged by its thumb, in every style, and a press on its track moves by a windowful. The bar of a
  long menu is still only a mark of the place. A style that draws its own bar says where the thumb can
  be with `style-scrollbar-track`, and draws it where `scrollbar-thumb` says; one whose bar is wide
  gives the `:scrollbar-room` it needs from `style-metric`; and `paint-scroll-edges` draws what says
  that there is more past an edge.
- The caret blinks, in every style, wherever text is typed. It stays while you type or move it. A window
  with a caret in it draws about two frames a second for that, and rests between them.
- A style can move the words of what is pressed: `style-text-shift` says how far the words of a button,
  its icon, the words of a dropdown, a menu button, a segment, a tab, a check box, a radio or a switch,
  or what is in a pressable, are drawn from where they would be. The layout, what a press finds and what a screen reader reads stay where
  they were. `style-metric` also has the heights of a tab (`:tab-padding-y`) and of a plain dropdown
  (`:plain-dropdown-room`), and `paint-field-chrome` is told what it is drawing (`:context`), so that a
  list box or a code view can look different from a text field. A style that says nothing about these is drawn as
  it was.
- A style whose buttons are not the theme's `:button` colour gives the colour of the words on them, in
  a [`pressable`](../reference.md#containers) that looks like a button or is a toggle that is on, with
  `style-button-text`, and in any other pressable with `style-pressable-text`, for a style whose faces
  are light on a dark page. `style-divider-color` is the color of a dashed or a thick divider that is given
  none.
- [`image`](../reference.md#widgets) takes `:tint :foreground`, the color that a label beside it would have:
  an icon in a `pressable` can then be read wherever the words can.
- Unified procedural fill pattern primitive `push-pattern` (`+fill-patterns+`: `:pinstripe`,
  `:diagonal-stripe`, `:checkerboard`, `:dots`, and `:crosshatch`) on both Metal and Direct3D 11,
  9-slice scalable image chrome (`make-nine-slice`, `nine-slice-p`, `push-nine-slice`,
  `context-push-nine-slice`), and theme settings that a style may draw by (`:border-width`,
  `:shadow-style`, `:focus-style`, `:caret-style`, `:surface-pattern`), editable in the theme designer.
- The words of a [`tree`](../reference.md#widgets)'s selected row are in the theme's button text
  colour, as a list box's are, so they can be read where the row is as dark (or as light) as the
  text. A tree with `:row` still draws its own. So are the words given no `:color` in a
  [`pressable`](../reference.md#containers) that is `:selected` and has no `:selected-color`.
- [`divider`](../reference.md#containers) takes `:dash`: `(bolt:divider :dash '(1 2))` is a
  dotted rule, as a receipt's lines are.

#### Text

- [`text-field`](../reference.md#widgets) takes `:align :center`, which puts text shorter than the
  field in its middle: a number between a stepper's buttons.

#### Layout

- What is stretched across a [`scroll`](../reference.md#containers) or a `lazy-list` no longer
  goes under its bar: while not all of it shows, it is laid out narrower by the room the bar
  needs, and the bar is beside it. Turning a scroll lays it out once, and does not break its text into lines again.

#### Input

- [`checkbox`](../reference.md#widgets) takes `:style :tick`: a checked box is filled with the
  theme's accent and has a tick in it in the button's text colour, as a web page's or a Mac's
  check box is. `:box`, the square inside the box, is still the default.

#### Machine interface

## Backwards incompatible changes in X.Y

### Design systems are projects of their own

The themes `:dark` and `:light` are gone, and the flat look with them: the library now has the
machinery of themes and styles and no look of its own. Load a design system with it, or a window has
nothing to be drawn in, and opening one is an error that says so.

| System | Themes |
|---|---|
| [`almighty-bolt-almighty`](https://github.com/killianarts/almighty-bolt-almighty) | `:almighty`, `:almighty-lisp`, `:almighty-dark` |
| [`almighty-bolt-aqua`](https://github.com/killianarts/almighty-bolt-aqua) | `:aqua` |
| [`almighty-bolt-system-6`](https://github.com/killianarts/almighty-bolt-system-6) | `:system-6` |
| [`almighty-bolt-genera`](https://github.com/killianarts/almighty-bolt-genera) | `:genera` |
| [`almighty-bolt-prototype`](https://github.com/killianarts/almighty-bolt-prototype) | `:prototype`, `:prototype-paper` |

Before:

```lisp
(asdf:defsystem "my-app" :depends-on ("almighty-bolt") ...)

(bolt:define-theme :sea () :accent "#20a090")
(bolt:with-theme (:dark) ...)
```

After:

```lisp
(asdf:defsystem "my-app" :depends-on ("almighty-bolt" "almighty-bolt-almighty") ...)

(bolt:define-theme :sea (:base :almighty) :accent "#20a090")
(bolt:with-theme (:almighty-dark) ...)
```

- To fetch the library and a design system with `vend get`, say where they are in a `.vend-registry`:
  see [For your app](../../README.md#for-your-app).
- The first design system loaded gives windows their themes, light and dark as the system is.
  [`set-window-themes`](../reference.md#themes) says otherwise, and `window-theme` says which they are.
- `define-theme` and `make-theme` start from nothing unless they are given a `:base`. Such a theme has
  to give `:background`, `:text`, `:accent` and `:style`.
- `app-pane`'s `:appearance` is `:light` or `:dark` only. To draw the app in it in a theme, give
  `:theme`.
- Widgets have the sizes of the design system's theme: a list box's rows are 21 points tall in
  `:almighty`, where they were 24.

### The studio is a tool of its own

The studio is no longer in `apps/studio`: it has a repository of its own, `almighty-bolt-studio`, with
its tests, its screenshots and its plan. The system is still `almighty-bolt-studio`, opened with
`(almighty-bolt-studio:open-studio)`; load that repository's `load.lisp`. `make studio-shots` and
`make studio-smoke` are `make shots` and `make smoke` there. The GUI designer, the theme designer and
the [bridge to Emacs](../reference.md#the-studio-and-emacs) are still here. The studio is now drawn in
the `:almighty` theme; its look up to 0.3 is the design system `almighty-bolt-prototype`.

A tool that shows the GUI designer's parts can give the color of the dot that says the code fits the
view: `almighty-bolt-gui-designer:*ok-color*`.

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
