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

- **Linux (new, no windows yet):** OpenGL 3.3 Core through EGL, Pango and gdk-pixbuf. Tested on
  Ubuntu 26.04 on ARM64, in a virtual machine, with SBCL 2.6.0 and Mesa's software renderer. x86-64
  and a GPU have not been tried.

## What's new in X.Y

### Linux, without windows yet

The library now loads on Linux, and everything that needs no window works: text is measured, broken
into lines and drawn (Pango, FreeType, Fontconfig), images and font files are loaded, and frames are
drawn off screen (OpenGL). An app can be tested there with no display, and its frames are drawn by the
same commands as on macOS and Windows. `open-app` and `run-app` signal an error that says there are
no windows yet. See [On Linux](../reference.md#on-linux) for the packages it needs.

### Minor features

#### Windowing

- [`symbol`](../reference/page.md#symbol) now does X.

#### Rendering

#### Text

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

### Studio tooling moved to almighty-bolt-studio

The GUI designer (`apps/gui-designer`), the theme designer (`apps/theme-designer`), the Emacs bridge
(`src/emacs`, `emacs/`, renamed to `almighty-bolt-studio`), and the live inspector (`inspector-pane`
and its UI) have moved into the `almighty-bolt-studio` repository and are folded directly into the
`almighty-bolt-studio` ASDF system. Open either designer from the studio with
`(almighty-bolt-studio/gui-designer/designer:open-designer)` or
`(almighty-bolt-studio/theme-designer:open-designer)`. `make emacs-test` and `make emacs-smoke` are
targets there. The standalone Command-Option-I / Control-Shift-I inspector window has been dropped,
while the core picking and outline hooks (`src/ui/inspection.lisp`) stay in the library.
