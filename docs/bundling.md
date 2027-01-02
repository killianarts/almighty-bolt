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
| `windows`| Builds `Name.exe` with its files, in a `.zip`, and an installer. Runs on Windows. |
| `linux`  | Writes a Flatpak's manifest and sources, and builds it where `flatpak-builder` is. |
| `ios`    | Writes an Xcode project, archives it, and with a team to sign for exports the `.ipa`. |
| `ios-simulator` | Builds the same app for the iOS Simulator. |
| `android`| Writes a Gradle project and builds an `.aab` and an `.apk`. |
| `build`  | The desktop bundle of the system it runs on. |
| `ci`     | Writes a GitHub Actions workflow that does all of these from a version tag. |
| `doctor` | Says what would go wrong: with the app, and with building it on this machine. |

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
`:assets` in `bundle.sexp`. The same names work on an iPhone and on Android
([the native side](reference.md#phones-and-touch)).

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
| `:windows` | `:publisher`, if it is not `:publisher` above. |
| `:linux` | `:summary`, `:categories`, `:developer-name`, `:metadata-license`, `:project-license` and `:homepage` (for the desktop entry and the software center), `:runtime-version` (of `org.freedesktop.Platform`) and `:finish-args` (permissions beyond the window and the GPU). |
| `:ios` | `:bundle-id` (if `:id` will not do), `:minimum-version` (15.0 or later), `:devices` (`("iphone" "ipad")`), `:team-id`, `:usage-descriptions`, `:encryption` (`t` if the app's own encryption has to be declared), `:privacy-manifest` (your own `PrivacyInfo.xcprivacy`) and `:edge-to-edge`. |
| `:android` | `:application-id` (if `:id` will not do), `:min-sdk` (31 or later), `:target-sdk`, `:permissions` (`"CAMERA"` or a whole name) and `:edge-to-edge`. |

A bundled app is not yet told which URL or file it was opened with: registering `:url-schemes` or
`:file-types` makes the system start the app for them, and no more.

## A bundled desktop app

- It is SBCL's runtime and a core saved with the app loaded. The core is a file of its own, so that
  the program can be signed.
- It has no REPL, no debugger and no hot reload, and does not read the command line.
- What it prints, and the backtrace of an unhandled error, go to a log:
  `~/Library/Logs/<name>/app.log` on macOS, `%LOCALAPPDATA%\<name>\Logs\app.log` on Windows and
  `~/.local/state/<id>/app.log` on Linux.
  An app with nothing to say makes no file.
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
you are running, and the bundler says which Macs that leaves out. Such an app is let load the
libraries its runtime needs, so that it runs on the Mac that built it, and it cannot be signed with
your identity.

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

## Windows

Bundle on Windows, with the SBCL you have installed or the one `BOLT_SBCL` names:

```bash
sbcl --script scripts/bundle.lisp windows path/to/bundle.sexp
```

It makes a directory that runs and a portable `.zip` of it:

```
Name/Name.exe      SBCL's runtime, made into the app's program
Name/bolt.core     the app
Name/resources/    its files
```

`Name.exe` is a copy of `sbcl.exe` with a few strings changed so that it loads the `bolt.core`
beside it and no other, the console taken away, and the app's icon, version and manifest (each
screen's own scale, UTF-8) written into it. No resource compiler is needed.

- Its log is `%LOCALAPPDATA%\<name>\Logs\app.log`.
- `:heap` is not applied: the app has the runtime's default dynamic space.
- **Installer.** `name.iss` is written beside the zip, and compiled into `name-version-setup.exe`
  if [Inno Setup](https://jrsoftware.org/isinfo.php) 6 is installed. It installs for one user,
  without an administrator, and registers `:url-schemes` and `:file-types`.
- **MSIX.** `msix/` holds the package's layout (when the app has an icon), and is packed into a
  `.msix` if the Windows SDK's `makeappx` is there. `BOLT_PACKAGE_PUBLISHER` is the subject of the
  certificate that signs it (`CN=...`), which the two have to agree on.

### Signing

Unsigned, Windows warns whoever downloads the app. With a code signing certificate in your store:

- `BOLT_SIGNING_IDENTITY` — its thumbprint; `signtool` signs the program, installer and package
  (`BOLT_TIMESTAMP_URL` names the timestamp server).
- `BOLT_SIGN_COMMAND` — instead, a program that is given each file to sign, for a signing service
  such as Azure Trusted Signing.

## Linux (Flatpak)

```bash
sbcl --script scripts/bundle.lisp linux path/to/bundle.sexp
```

It writes, on any system, `build/bundle/linux/flatpak/`: the manifest `<id>.json` and `source/`,
which holds the app's systems and all they depend on, the desktop entry, the AppStream data, the
icons, the app's files and `build.sh`. The `.asd` files there are named `.asd.staged`, so that your
own ASDF does not find a second copy of a system; `build.sh` gives them their names back.

SBCL is built inside the SDK, so that it and the libraries it loads are the runtime's. It needs a
Lisp to start from:

- `BOLT_SBCL_BOOTSTRAP` — SBCL's binary distribution for the machine that builds
  (`sbcl-X.Y.Z-<machine>-linux-binary.tar.bz2`, from [sbcl.org](https://www.sbcl.org/platform-table.html)).
- `BOLT_SBCL_SOURCE` — optionally, SBCL's source archive. Without it the build fetches from SBCL's
  repository the version you are bundling with, or the bootstrap's if that is newer. The bootstrap
  may be much older: the newest there is for ARM64 is 1.4.2.

The machine that builds needs `flatpak`, `flatpak-builder` and `bzip2`, and the Flathub remote, from
which the SDK is taken (some 2 GB the first time):

```bash
flatpak remote-add --user --if-not-exists flathub https://dl.flathub.org/repo/flathub.flatpakrepo
```

Every build compiles SBCL again, which takes a few minutes. This has been run on Ubuntu 26.04 on
ARM64, and not yet on x86-64.

With both `flatpak-builder` and a bootstrap, the command builds `<id>-<version>.flatpak`;
otherwise, on a Linux machine, run in that directory:

```bash
flatpak-builder --user --install-deps-from=flathub --install --force-clean build-dir <id>.json
```

The app is installed as `/app/lib/<id>/sbcl` with `/app/share/<id>/app.core` and its files, and
`/app/bin/<id>` starts it. It may use Wayland and the GPU; it reaches the person's files through the
portals' dialogs. To publish on Flathub, give the sources in the manifest as URLs with checksums.

## iOS and Android

On a phone the app is compiled ahead of time by ECL into a library, which almighty-bolt's native
shell links: there is no SBCL, so the app and all it depends on have to compile on ECL. The bundler
writes an ordinary Xcode or Gradle project under `build/bundle/<system>/` and builds it. The
project is written again on each run, so change `bundle.sexp` and not the project.

The whole app is kept clear of the status bar, the home indicator and the keyboard. To draw under
them, set `:edge-to-edge t` and use
[`bolt:safe-area`](reference.md#phones-and-touch) where it is needed.

Both builds compile the app with `ECL`, the `ecl` of the machine you are on, for an ECL built for
the phone. `native/build-ecl.sh` builds them.

A bundled phone app is portrait and landscape on an iPhone, any way up on an iPad, and as the
person turns it on Android. `:file-types` are not declared, since an opened file does not yet reach
the app.

**ECL's license.** ECL is under the LGPL (2.1 or later) and is part of what you ship. If you do not
give out your app's source, read what the license asks of an app that links ECL before you
distribute it: on iOS it is linked into the program itself.

### iOS

You need a Mac with Xcode, and `ECL_IOS` (for devices) or `ECL_IOS_SIM` (for the Simulator).

```bash
ECL=~/ecl-host/bin/ecl ECL_IOS_SIM=~/ecl-ios-sim sbcl --script scripts/bundle.lisp ios-simulator path/to/bundle.sexp
```

It prints the two `xcrun simctl` commands that install and start the app.

```bash
ECL=~/ecl-host/bin/ecl ECL_IOS=~/ecl-ios sbcl --script scripts/bundle.lisp ios path/to/bundle.sexp
```

This makes `Name.xcarchive`, stripped, with its debug symbols in `dSYMs/`. Without a team it is
not signed and there is no `.ipa`. With `:team-id` (or `BOLT_IOS_TEAM_ID`), and an Apple Developer
account signed into Xcode, it is signed and exported to `export/`:

- `BOLT_IOS_EXPORT_METHOD`: `app-store-connect` (the default), `release-testing` or `debugging`.
- `BOLT_IOS_UPDATE_PROVISIONING=1` lets Xcode register the identifier and make the profile in your
  account. Without it they have to be there already.
- On a machine with nobody signed in, `BOLT_IOS_KEY` (an App Store Connect API key, the `.p8`
  file), `BOLT_IOS_KEY_ID` and `BOLT_IOS_ISSUER_ID` sign in for it, and let it do the same.

The app carries a privacy manifest that declares what ECL does (it reads the dates and sizes of
files) and no tracking or collected data. If your app collects data, give your own with
`:privacy-manifest`.

The icon is put on `:icon-background` (white without one), with the clear margin of your design
taken off, since iOS rounds it itself. The launch screen is the system's background.

### Android

You need a Mac with the Android SDK and NDK, Gradle, a JDK, and the sources of HarfBuzz and
FreeType (Linux has not been tried). Name them as `native/android/build.sh` does:

```bash
ECL=~/ecl-host/bin/ecl ECL_ANDROID=~/ecl-android ANDROID_HOME=~/android-sdk ANDROID_NDK_HOME=~/android-sdk/ndk/30.0.16248370 HARFBUZZ_SRC=~/harfbuzz FREETYPE_SRC=~/freetype sbcl --script scripts/bundle.lisp android path/to/bundle.sexp
```

`GRADLE` names a Gradle other than the one on your `PATH`. It makes `Name-version.aab` for Google
Play, `Name-version.apk` to install, and the mapping file of the minified classes. The native
symbols are inside the `.aab`. The app is for arm64.

To sign with your upload key, set `BOLT_ANDROID_KEYSTORE`, `BOLT_ANDROID_KEYSTORE_PASSWORD`,
`BOLT_ANDROID_KEY_ALIAS` and, if it differs from the store's, `BOLT_ANDROID_KEY_PASSWORD`. Without
them the release is signed with the debug key and its name ends in `-debugsigned`: it installs,
and no store takes it.

The launcher cuts the icon to its own shape: a design that fills its square is shown whole, one
with clear around it is kept inside the part that is never cut, on `:icon-background`, which is
also the splash screen's color.

## From a tag, on GitHub

```bash
sbcl --script path/to/almighty-bolt/scripts/bundle.lisp ci path/to/bundle.sexp
```

writes `.github/workflows/bundle.yml` at the top of your app's repository. A tag such as `v1.2.0`
then builds every system on GitHub's runners and attaches what it made to that tag's release:

| Job | Runner | Makes |
|-----|--------|-------|
| `macos` | macOS | the `.dmg`, with a release SBCL built from source |
| `ios` | macOS | the archive with its symbols, and the `.ipa` |
| `windows` | Windows | the `.zip`, the installer and the MSIX |
| `linux` | Linux | the `.flatpak` |
| `android` | Linux | the `.aab`, the `.apk` and the mapping file |

The workflow is yours once written, and is never written over. Before the first run:

- Delete the jobs for systems you do not ship, and their names under `release: needs`.
- Set `ALMIGHTY_BOLT_REF` to the almighty-bolt release you develop against.
- Add the secrets you want to sign with. Each job names its own, above it. Without them a system's
  build is made and not signed for others.
- If your app depends on more than almighty-bolt does, keep those systems in its repository, or
  fetch them in each job before it bundles.

**It has not been run on GitHub.** Expect to fix something on the first tag. `workflow_dispatch`
runs it by hand without releasing. The runners that cost most on a private repository are macOS
(about ten times Linux's minutes) and Windows (about twice).

## The Bundle Assistant

A window over everything above:

```bash
sbcl --script path/to/almighty-bolt/scripts/assistant.lisp path/to/bundle.sexp
```

With no `bundle.sexp` there, it starts one; Save writes it.

- **App** and **Systems** are the `bundle.sexp` as a form. A wrong value is said under its field, and
  Save waits until there is none. Saving writes the standard layout, which the window says when that
  would change more than you typed (comments are not kept). It does not write over a file that has
  changed on disk since it was opened.
- **Pictures** shows the icon as each system cuts it, and what is in the disk image.
- **Check** is `doctor`.
- **Build** runs the commands above and shows their output and what they made. *Build and launch*
  builds the desktop app and opens it. On Linux that installs the `.flatpak` for you alone
  (`flatpak install --user`, over the one installed before) and runs it. Choose a signing identity
  of your keychain, and name your Android upload keystore or have `keytool` make one; both last
  until the window is closed, and the password is given to the build in its environment.

Closing the window does not ask about what has not been saved. It needs the design system
`almighty-bolt-almighty`, which `make deps` fetches. It has been used on macOS and on Linux (Ubuntu
26.04 on ARM64), not on Windows.

