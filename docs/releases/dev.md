# almighty-bolt 0.7 release notes

*Under development*

Welcome to almighty-bolt 0.7! An app can now be bundled into something a person installs.

<!-- highlights:start -->
## Highlights

- Bundling: describe an app once, in a `bundle.sexp`, and build a signed macOS `.app` in a `.dmg`,
  a Windows program in a `.zip` with an installer, a Linux Flatpak, an iOS archive, or an Android
  `.aab` and `.apk`.
- The Bundle Assistant, a window that edits the `bundle.sexp`, checks it, builds and launches.
<!-- highlights:end -->

## Platform and compatibility

- As in [0.6](0.6.md). A bundled phone app is for iOS 15 or later and Android 12 or later, on
  arm64. Neither has been run on a physical phone yet.

## What's new in 0.7

### Bundling an app

`make bundle` turns an app's ASDF system into a macOS app: SBCL's runtime, a core with the app
loaded, its icon and its files, signed with the hardened runtime, in a disk image. With a Developer
ID certificate and notary credentials named, it is notarized too.

```bash
make bundle APP=path/to/bundle.sexp TARGET=macos
```

On Windows it makes SBCL's runtime into the app's own `.exe` (no console, its icon, version and
manifest) beside the core, zips the two with the app's files, and writes an Inno Setup script and an
MSIX layout. For Linux it writes a Flatpak's manifest and sources, with SBCL built inside the SDK.

A bundled app has no REPL, debugger or hot reload, and writes what goes wrong to a log in
`~/Library/Logs/<name>/`, `%LOCALAPPDATA%\<name>\Logs\` or `~/.local/state/<id>/`. See [Bundling](../bundling.md).

### Bundling for iOS and Android

```bash
sbcl --script scripts/bundle.lisp ios path/to/bundle.sexp
```

```bash
sbcl --script scripts/bundle.lisp android path/to/bundle.sexp
```

The same `bundle.sexp` makes an Xcode project, archived and (with a team to sign for) exported as an
`.ipa`, and a Gradle project built as an `.aab` and an `.apk`, minified and with the native symbols a
store needs for crash reports. ECL, which is in a phone app, is under the LGPL: see
[iOS and Android](../bundling.md#ios-and-android) before distributing an app whose source you do not
give out.

### Checking before a build

```bash
sbcl --script scripts/bundle.lisp doctor path/to/bundle.sexp
```

says what is wrong with the app (an asset or a permission text that is missing, an entry that does
not load) and what this machine lacks to build it for each system.

### Releasing an app from a tag

```bash
sbcl --script scripts/bundle.lisp ci path/to/bundle.sexp
```

writes a GitHub Actions workflow into your app's repository that bundles it for all five systems
when you push a version tag, and attaches the results to the release. It has not been run on GitHub
yet. See [From a tag, on GitHub](../bundling.md#from-a-tag-on-github).

### The Bundle Assistant

```bash
sbcl --script scripts/assistant.lisp path/to/bundle.sexp
```

The `bundle.sexp` as a form, with what is wrong said under each field; the icon as each system cuts
it; the doctor's checks; and the builds, their output and *Build and launch* (which on Linux
installs the Flatpak for you and runs it). See
[The Bundle Assistant](../bundling.md#the-bundle-assistant).

### The app's own files

`bolt:resource` names a file the app carries, the same while it is developed and once it is bundled:

```lisp
(bolt:resources-from)

(bolt:load-image (bolt:resource "assets/logo@2x.png"))
```

A file that is not there signals `bolt:missing-resource`.

### Files on phones

On iOS and Android `bolt:load-image` and `bolt:load-font-file` now read files, where before they
signaled an error, and `bolt:resource` names the files the app carries. A photo is shown the way up it
says it was held. (The desktop readers do not turn a photo.)

A native shell of your own, not BoltKit, provides two more callbacks, `image_read` and
`font_register`, and calls `bolt_set_resource_directory` before it opens the app.

### The app's name and identifier

`bolt:app-name` and `bolt:app-id` say who the app is. On macOS the application menu has About, Hide
and Quit items that name it, on Linux its windows carry the identifier as their `app_id`, and on
Windows it is the window's AppUserModelID and the program's own icon is the window's.

### Orca and Flatpak

An app running as a Flatpak was missing from the accessibility tree, so Orca could not read it. The
library now takes the bus the sandbox hands it (`AT_SPI_BUS_ADDRESS`).
