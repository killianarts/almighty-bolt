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
