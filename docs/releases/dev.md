# almighty-bolt 0.7 release notes

*Under development*

Welcome to almighty-bolt 0.7! An app can now be bundled into something a person installs.

<!-- highlights:start -->
## Highlights

- Bundling: describe an app once, in a `bundle.sexp`, and build a signed macOS `.app` in a `.dmg`.
<!-- highlights:end -->

## Platform and compatibility

- As in [0.6](0.6.md). Bundling is for macOS only so far.

## What's new in 0.7

### Bundling an app

`make bundle` turns an app's ASDF system into a macOS app: SBCL's runtime, a core with the app
loaded, its icon and its files, signed with the hardened runtime, in a disk image. With a Developer
ID certificate and notary credentials named, it is notarized too.

```bash
make bundle APP=path/to/bundle.sexp TARGET=macos
```

A bundled app has no REPL, debugger or hot reload, and writes what goes wrong to
`~/Library/Logs/<name>/app.log`. See [Bundling](../bundling.md).

### The app's own files

`bolt:resource` names a file the app carries, the same while it is developed and once it is bundled:

```lisp
(bolt:resources-from)

(bolt:load-image (bolt:resource "assets/logo@2x.png"))
```

A file that is not there signals `bolt:missing-resource`.

### The app's name and identifier

`bolt:app-name` and `bolt:app-id` say who the app is. On macOS the application menu has About, Hide
and Quit items that name it, on Linux its windows carry the identifier as their `app_id`, and on
Windows it is the window's AppUserModelID and the program's own icon is the window's.
