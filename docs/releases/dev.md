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
