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

- Themes support a new `:style` setting (`+widget-styles+`: `:default`, `:aqua`, `:system-6`,
  `:genera`, or `:studio`, read with `theme-style`), including built-in `:aqua`, `:system-6`,
  `:genera`, `:studio`, and `:studio-paper` themes. `:aqua` renders every built-in widget in a
  classic Mac OS X Aqua look (pinstripes, glossy gel capsules, pearl buttons, blue-capped pop-up buttons, sunken wells with blue focus
  halos, diagonal-band progress bars, zebra-striped list boxes, and Aqua scrollbars). `:system-6`
  renders them in classic Macintosh System 6 1-bit QuickDraw style (checkerboard stipples, hard
  offset shadows, double-ringed default buttons, X checkboxes, inverted selections, folder tabs,
  double-bordered modal dialogs, arrow-capped scrollbars, and Geneva/Monaco typography).
  `:genera` renders them in Symbolics Genera Dynamic Windows style (square corners
  on everything, light and shaded faces on whatever can be pressed or dragged, which stand over a
  shadow and sink when pressed, double-hairline frames round menus and dialogs, corner L-bracket focus indicators, diamond radio buttons,
  inset-square checkboxes, hollow block cursors, wide scrollbars with a gripped thumb, shade at an
  edge that what scrolls goes on past, and Times/Courier typography). `:studio` draws them as the studio draws its own
  (hairline edges, small corners, inverted selections, line sliders, underlined tabs, and
  red-edged invalid fields), dark in the `:studio` theme and light in `:studio-paper`.
  [`push-rounded-gradient`](../reference.md#canvas) draws vertical rounded-rectangle gradients on
  both Metal and Direct3D 11.
- A pure-CLOS Look-and-Feel Styling Protocol (`define-style`, `register-style`, `find-style`,
  `style-names`, `invalidate-styles`, `style-metric`, `with-alpha`, built-in classes
  `default-style` / `aqua-style` / `system-6-style` / `genera-style` / `studio-style`, and the
  `paint-*` chrome generic functions taking `canvas`) separates invariant widget mechanics in
  `paint.lisp` from visual chrome methods. `:default`, `:aqua`, `:system-6`, `:genera`, and
  `:studio` all run on it, and every hook uses `style-generic-function`, so plain `defmethod`
  edits invalidate cached frames and repaint open windows automatically.
- The scrollbar of a [`scroll`, a `lazy-list`](../reference.md#containers) and a `list-box` can be
  dragged by its thumb, in every style, and a press on its track moves by a windowful. The bar of a
  long menu is still only a mark of the place. A style that draws its own bar says where the thumb can
  be with `style-scrollbar-track`, and draws it where `scrollbar-thumb` says; one whose bar is wide
  gives the `:scrollbar-room` it needs from `style-metric`; and `paint-scroll-edges` draws what says
  that there is more past an edge.
- A style whose buttons are not the theme's `:button` colour gives the colour of the words on them, in
  a [`pressable`](../reference.md#containers) that looks like a button or is a toggle that is on, with
  `style-button-text`.
- Unified procedural fill pattern primitive `push-pattern` (`+fill-patterns+`: `:pinstripe`,
  `:diagonal-stripe`, `:checkerboard`, `:dots`, and `:crosshatch`) on both Metal and Direct3D 11,
  9-slice scalable image chrome (`make-nine-slice`, `nine-slice-p`, `push-nine-slice`,
  `context-push-nine-slice`), and declarative chrome tokens in `define-theme` (`:border-width`,
  `:shadow-style`, `:focus-style`, `:caret-style`, `:surface-pattern`) editable in Theme Designer.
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
  goes under its bar: while not all of it shows, it is laid out 12 points narrower, and the bar is
  beside it. Turning a scroll lays it out once, and does not break its text into lines again.

#### Input

- [`checkbox`](../reference.md#widgets) takes `:style :tick`: a checked box is filled with the
  theme's accent and has a tick in it in the button's text colour, as a web page's or a Mac's
  check box is. `:box`, the square inside the box, is still the default.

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
