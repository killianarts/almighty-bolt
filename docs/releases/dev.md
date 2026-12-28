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
  `:genera`, `:almighty`, or `:studio`, read with `theme-style`), including built-in `:aqua`, `:system-6`,
  `:genera`, `:almighty`, `:studio`, and `:studio-paper` themes. `:aqua` renders every built-in widget in a
  classic Mac OS X Aqua look (pinstripes, glossy gel capsules, pearl buttons, blue-capped pop-up buttons, sunken wells with blue focus
  halos, diagonal-band progress bars, zebra-striped list boxes, and Aqua scrollbars). `:system-6`
  renders them in classic Macintosh System 6 1-bit QuickDraw style (checkerboard stipples, hard
  offset shadows, double-ringed default buttons, X checkboxes, inverted selections, folder tabs,
  double-bordered modal dialogs, arrow-capped scrollbars, and Geneva/Monaco typography).
  `:genera` renders them in Symbolics Genera Dynamic Windows style (square corners
  on everything, light and shaded faces on whatever can be pressed or dragged, which stand over a
  shadow and sink when pressed, double-hairline frames round menus and dialogs, corner L-bracket focus indicators, diamond radio buttons,
  inset-square checkboxes, hollow block cursors, wide scrollbars with a gripped thumb, shade at an
  edge that what scrolls goes on past, and Times/Courier typography).
  `:almighty` is `:genera` with light, glossy, square faces on whatever can be pressed or dragged: a button looks raised or pressed by its light and shade alone, with no shadow
  on the page, and its words go down with it; menus and the chosen row of a menu are glossy too, and
  text fields are flat, with a shade inside their top and left edges, and a plain bar for a caret;
  what has the keyboard has one thin line round it. It takes a color:
  `(define-theme :my-almighty (:base :almighty) :accent "#1f6fd0")` has blue primary buttons, chosen
  rows, ticks and switches. `:almighty-lisp` is the same style in the colors of almighty-lisp: a blue page,
  navy fields, pale blue faces with navy words, yellow for what is primary or chosen, and cyan for what is
  under the pointer, held or has the keyboard. It has colors that cannot be worked out from a theme's
  `:text` and `:panel`, and names them in its `:extra`; your own themes in this style
  [can too](../reference.md#the-extra-colors-of-almighty). They are not worked out from the seeds, so a theme
  based on `:almighty-lisp` that changes `:accent` must also change the face colors. `:almighty-dark` is the
  style in the dark: a page that is nearly black, glossy gray faces with light words, and pale faces with dark
  words for what is primary or chosen. It is a theme to choose, not what the system's dark appearance
  gives, which is still `:dark`. A theme of your own can do the same with a light `:face-text`: its faces then
  have less light on them, and the words on primary and chosen faces are its `:button-text`. New `:face-small`
  colors are for handles a few points wide. `:studio` draws them as the studio drew its own up to 0.3
  (hairline edges, small corners, inverted selections, line sliders, underlined tabs, and
  red-edged invalid fields), dark in the `:studio` theme and light in `:studio-paper`.
  [`push-rounded-gradient`](../reference.md#canvas) draws vertical rounded-rectangle gradients on
  both Metal and Direct3D 11.
- A pure-CLOS Look-and-Feel Styling Protocol (`define-style`, `register-style`, `find-style`,
  `style-names`, `invalidate-styles`, `style-metric`, `with-alpha`, built-in classes
  `default-style` / `aqua-style` / `system-6-style` / `genera-style` / `almighty-style` /
  `studio-style`, and the
  `paint-*` chrome generic functions taking `canvas`) separates invariant widget mechanics in
  `paint.lisp` from visual chrome methods. `:default`, `:aqua`, `:system-6`, `:genera`,
  `:almighty`, and `:studio` all run on it, and every hook uses `style-generic-function`, so plain `defmethod`
  edits invalidate cached frames and repaint open windows automatically.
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

### The studio is a tool of its own

The studio is no longer in `apps/studio`: it has a repository of its own, `almighty-bolt-studio`, with
its tests, its screenshots and its plan. The system is still `almighty-bolt-studio`, opened with
`(almighty-bolt-studio:open-studio)`; load that repository's `load.lisp`. `make studio-shots` and
`make studio-smoke` are `make shots` and `make smoke` there. The GUI designer, the theme designer and
the [bridge to Emacs](../reference.md#the-studio-and-emacs) are still here. The studio is now drawn in
the `:almighty` theme; its look up to 0.3 is the `:studio` and `:studio-paper` themes.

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
