# Bundling: from a system to an app a person installs

An app is developed at the REPL and delivered as the file each system installs from. What the app
is (its name, its identifier, its icon, its files) is written once, in a `bundle.sexp` beside its
`.asd`, and each bundler reads it.

The sample in [`examples/bundle/`](../examples/bundle/) is a whole one:

```bash
make bundle APP=examples/bundle/bundle.sexp TARGET=macos
```

which is the same as

```bash
sbcl --script scripts/bundle.lisp macos examples/bundle/bundle.sexp
```

What is built goes to `build/bundle/<system>/` beside the `bundle.sexp`, or to the directory
`BOLT_BUNDLE_OUT` names.

## Commands

| Command  | What it does |
|----------|--------------|
| `check`  | Reads `bundle.sexp` and says all that is wrong with it. |
| `format` | Writes `bundle.sexp` again in its one canonical form. Comments are not kept. |
| `macos`  | Builds `Name.app`, signed, in a `.dmg`. Runs on a Mac. |
| `build`  | The desktop bundle of the system it runs on. |

## The app's files

Name a file relative to the app's directory, with slashes, and open what `bolt:resource` returns:

```lisp
(bolt:resources-from)          ; in a source file at the top of the app

(defun make-app ()
  (let ((logo (bolt:load-image (bolt:resource "assets/logo@2x.png")))
        (family (first (bolt:load-font-file (bolt:resource "assets/fonts/Inter.ttf")))))
    ...))
```

While the app is developed, the files are read from beside its sources
(`bolt:resources-from`, which takes a relative directory such as `"../"` if the file it is in is
not at the top). In a bundled app they are read from where the bundle put them. List them under
`:assets` in `bundle.sexp`.

Call `bolt:resource` when the app runs, in its constructor, and not at top level: a top-level form
runs on the machine that builds the app. A file that is not there signals `bolt:missing-resource`.

## bundle.sexp

It is data: it is read and never evaluated (`#.`, `'` and the backquote are errors).

```lisp
(:bolt-bundle 1
 :name "Notes"
 :id "org.example.notes"
 :version "1.2.0"
 :build 7
 :system "notes"
 :entry "notes/app:make-notes"
 :window (:width 900
          :height 640)
 :icon "icon.png"
 :assets ("assets/")
 :macos (:category "public.app-category.productivity"))
```

| Key | Value |
|-----|-------|
| `:bolt-bundle` | Required. `1`, the version of this format. |
| `:name` | Required. The app's name, as people read it. |
| `:id` | Required. A reverse-DNS identifier. It names the app to each system, so do not change it once released. |
| `:version` | Required. One to three numbers with dots between. |
| `:build` | A positive integer that goes up with each build a store receives. |
| `:description`, `:publisher`, `:copyright` | Strings. |
| `:system` | Required. The ASDF system to load. |
| `:entry` | Required. `"package:function"`, the constructor that `bolt:open-app` would be given. |
| `:window` | `(:width 800 :height 600)`, the first window's size. |
| `:heap` | Lisp's dynamic space, in megabytes. |
| `:source-directories` | Where systems the app depends on are, relative to `bundle.sexp`. The directory of `bundle.sexp` and almighty-bolt's own are searched without being listed. |
| `:icon` | A square PNG, 1024 pixels a side. Each system's sizes are made from it. |
| `:icon-background` | `"#rrggbb"`, for systems that put an icon on a shape of their own. |
| `:assets` | Files and directories (ending in `/`) to deliver. |
| `:url-schemes` | Schemes the app is registered for. |
| `:file-types` | A list of `(:extension "note" :name "Note" :mime "text/x-note")`. |
| `:macos` | `:minimum-system-version`, `:category`, `:entitlements` (a list of keys, each set to true), `:usage-descriptions` and `:info` (lists of `("Key" "value")` for Info.plist). |

A bundled app is not yet told which URL or file it was opened with: registering `:url-schemes` or
`:file-types` makes the system start the app for them, and no more.

## A bundled desktop app

- It is SBCL's runtime and a core saved with the app loaded. The core is a file of its own, so that
  the program can be signed.
- It has no REPL, no debugger and no hot reload, and does not read the command line.
- What it prints, and the backtrace of an unhandled error, go to a log:
  `~/Library/Logs/<name>/app.log` on macOS. An app with nothing to say makes no file.
- What was open when the core was saved is not open when it starts: open files, fonts and foreign
  libraries of your own when the app is made.

## macOS

You need a Mac with Xcode's command line tools.

### The SBCL that ships

The runtime in the bundle decides which Macs the app runs on. Homebrew's SBCL runs only on the
macOS it was installed on, or a newer one, and needs Homebrew's zstd. Build one that does not:

```bash
scripts/build-sbcl-macos.sh sbcl-2.6.3-source.tar.bz2 ~/sbcl-release
```

and name it when you bundle:

```bash
BOLT_SBCL=~/sbcl-release/bin/sbcl make bundle APP=path/to/bundle.sexp
```

It runs on macOS 13 and later (`DEPLOYMENT_TARGET`). Without `BOLT_SBCL` the bundle holds the SBCL
you are running, and the bundler says which Macs that leaves out.

### Signing and notarizing

With nothing set, the app is signed ad hoc: it runs on your Mac, and others are stopped by
Gatekeeper. To give it to others you need an Apple Developer account.

1. Make a *Developer ID Application* certificate and have it in your keychain.
2. Keep credentials for the notary service:
   `xcrun notarytool store-credentials my-profile`
3. Bundle with both named:

```bash
BOLT_SIGNING_IDENTITY="Developer ID Application: Your Name (TEAMID)" BOLT_NOTARY_PROFILE=my-profile make bundle APP=path/to/bundle.sexp
```

The app is signed with the hardened runtime. SBCL runs code it has written to memory, so it is
allowed to (`com.apple.security.cs.allow-unsigned-executable-memory`).
