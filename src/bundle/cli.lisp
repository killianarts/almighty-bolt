(defpackage #:almighty-bolt/bundle/cli
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files)
                    (#:core #:almighty-bolt/bundle/core)
                    (#:macos #:almighty-bolt/bundle/macos)
                    (#:windows #:almighty-bolt/bundle/windows)
                    (#:linux #:almighty-bolt/bundle/linux)
                    (#:ios #:almighty-bolt/bundle/ios)
                    (#:android #:almighty-bolt/bundle/android)
                    (#:ci #:almighty-bolt/bundle/ci)
                    (#:doctor #:almighty-bolt/bundle/doctor))
  (:export #:main
           #:run-command
           #:load-manifest))

(in-package #:almighty-bolt/bundle/cli)

;;; The command line, which scripts/bundle.lisp gives its arguments to:
;;;
;;;   sbcl --script scripts/bundle.lisp COMMAND [path/to/bundle.sexp]
;;;
;;; make bundle APP=path/to/bundle.sexp TARGET=macos says the same.

(defparameter *usage*
  "usage: sbcl --script scripts/bundle.lisp COMMAND [bundle.sexp]

  check     read bundle.sexp and say what is wrong with it
  doctor    say what would go wrong: with the app, and with building it on this machine
  format    write bundle.sexp again, the way every writer of it does
  macos     Name.app, signed, in a .dmg
  windows   Name.exe with its core and files, in a .zip, and an installer
  linux     a Flatpak of it
  ios       an Xcode project of it, archived, and with a team to sign for an .ipa
  ios-simulator
            the same app built for the iOS Simulator
  android   a Gradle project of it, built as an .aab and an .apk
  build     the desktop app of this system
  ci        write a GitHub Actions workflow that does all of these from a version tag

The bundle.sexp is the one in the current directory unless another is named. docs/bundling.md says
what goes in it and what each command needs.")

(defun load-manifest (path)
  "The manifest at PATH, with ASDF looking where its app's systems are."
  (let ((manifest (manifest:read-manifest path)))
    (asdf:initialize-source-registry (core:source-registry manifest))
    manifest))

(defun examine (path)
  "Print what the doctor finds, by system, and fail if the app itself is wrong."
  (let ((findings (doctor:examine path))
        (area nil))
    (dolist (finding findings)
      (unless (equal area (doctor:finding-area finding))
        (setf area (doctor:finding-area finding))
        (files:say "~a" area))
      (files:say "  ~(~7a~)  ~a" (doctor:finding-level finding) (doctor:finding-text finding)))
    (let ((errors (count :error findings :key #'doctor:finding-level)))
      (when (plusp errors)
        (files:fail "~d error~:p to put right." errors)))))

(defun run-command (command path)
  (cond ((string= command "check")
         (let ((manifest (load-manifest path)))
           (files:say "~a: ~a ~a (~a) is well formed."
                      (files:native (manifest:manifest-file manifest))
                      (manifest:value manifest :name) (manifest:value manifest :version)
                      (manifest:value manifest :id))))
        ((string= command "doctor")
         (examine path))
        ((string= command "format")
         (let ((manifest (manifest:read-manifest path)))
           (manifest:write-manifest manifest (manifest:manifest-file manifest))
           (files:say "Wrote ~a" (files:native (manifest:manifest-file manifest)))))
        ((string= command "macos")
         (macos:build (load-manifest path)))
        ((string= command "windows")
         (windows:build (load-manifest path)))
        ((string= command "linux")
         (linux:build (load-manifest path)))
        ((string= command "ios")
         (ios:build (load-manifest path)))
        ((string= command "ios-simulator")
         (ios:build-for-simulator (load-manifest path)))
        ((string= command "android")
         (android:build (load-manifest path)))
        ((string= command "ci")
         (ci:build (manifest:read-manifest path)))
        ((string= command "build")
         (run-command (cond ((uiop:os-macosx-p) "macos")
                            ((uiop:os-windows-p) "windows")
                            (t "linux"))
                      path))
        (t (files:fail "There is no command ~s.~%~a" command *usage*))))

(defun main (arguments)
  "Run the command ARGUMENTS name, and return the status to exit with."
  (if (or (null arguments) (member (first arguments) '("help" "--help" "-h") :test #'string=))
      (progn (files:say "~a" *usage*)
             (if arguments 0 2))
      (handler-case
          (progn
            (run-command (first arguments) (or (second arguments) "bundle.sexp"))
            0)
        ((or files:bundle-error manifest:manifest-error) (condition)
          (format *error-output* "~&~a~%" condition)
          1))))
