(defpackage #:almighty-bolt/bundle/mobile
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files)
                    (#:core #:almighty-bolt/bundle/core))
  (:export #:write-lisp-system
           #:build-library
           #:toolchain))

(in-package #:almighty-bolt/bundle/mobile)

;;; What iOS and Android have in common. Their apps are compiled ahead of time by ECL into a library
;;; that a shell links: the app's system, and one file written here that says which of its functions
;;; the shell opens. native/ios/build.sh and native/android/build.sh make that library.

(defun toolchain (variable what)
  "The value of the environment variable VARIABLE, which names WHAT."
  (or (files:env variable)
      (files:fail "Set ~a to ~a. docs/bundling.md says what the phones need." variable what)))

(defun printed (object)
  "OBJECT as ECL reads it. Not readably in SBCL's sense, which writes some strings as arrays."
  (with-standard-io-syntax
    (let ((*print-readably* nil))
      (prin1-to-string object))))

(defun app-source (manifest platform)
  "The file that gives the app of MANIFEST to the shell, as the app named \"\"."
  (let* ((entry (manifest:value manifest :entry))
         (colon (position #\: entry))
         (package (string-upcase (subseq entry 0 colon)))
         (name (string-upcase (string-left-trim ":" (subseq entry colon)))))
    (format nil ";;;; Written by almighty-bolt's bundler; written again on each build.
(defpackage #:bolt-bundle-app
  (:use #:cl))

(in-package #:bolt-bundle-app)

(defparameter *entry*
  (let ((symbol (find-symbol ~a ~a)))
    (unless (and symbol (fboundp symbol))
      (error ~a))
    symbol))

(almighty-bolt/mobile/c-api:register-app
 \"\"
 (lambda ()
   (setf (almighty-bolt:app-name) ~a
         (almighty-bolt:app-id) ~a)
~:[   (let ((view (funcall *entry*)))
     (lambda ()
       (almighty-bolt:safe-area ()
         (funcall view))))~;   (funcall *entry*)~]))
"
            (printed name) (printed package)
            (printed (format nil "The entry ~a names no function: it is written ~
                                      \"package:function\", and the system has to define it."
                                 entry))
            (printed (manifest:value manifest :name))
            (printed (manifest:value manifest :id))
            (manifest:platform-value manifest platform :edge-to-edge))))

(defun write-lisp-system (manifest platform directory)
  "Write into DIRECTORY the system the shell's library is built from, and the source registry that
finds it and the app's. Returns the registry's file."
  (let ((system (files:file-in directory "bolt-bundle-app.asd"))
        (source (files:file-in directory "app.lisp"))
        (registry (files:file-in directory "registry.sexp")))
    (files:write-text system (format nil "(defsystem \"bolt-bundle-app\"
  :depends-on (\"almighty-bolt/mobile-c\" ~a)
  :components ((:file \"app\")))
"
                                     (printed (manifest:value manifest :system))))
    (files:write-text source (app-source manifest platform))
    (files:write-text registry
                      (printed (append (core:source-registry manifest)
                                       `((:directory ,(files:native
                                                       (files:directory-pathname directory)))))))
    registry))

(defun build-library (platform arguments out registry &key environment)
  "Run native/PLATFORM/build.sh with ARGUMENTS, to put the app's library under OUT."
  (when (uiop:os-windows-p)
    (files:fail "A phone's app is built on a Mac~:[~; or on Linux~], not on Windows."
                (string= platform "android")))
  (files:run (list* "bash"
                    (files:file-in (files:bolt-directory)
                                   (format nil "native/~a/build.sh" platform))
                    arguments)
             :environment (append (list (cons "BOLT_SYSTEM" "bolt-bundle-app")
                                        (cons "BOLT_SOURCE_REGISTRY" (files:native registry))
                                        (cons "BOLT_OUT" (files:native out)))
                                  environment)))
