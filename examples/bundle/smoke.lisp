;;;; The sample app bundled for macOS and started as a person's Mac would start it (make
;;;; bundle-smoke): its signature verifies, it opens a window on this Mac, it opens one with no file
;;;; of this checkout or of Homebrew within its reach (sandbox-exec), and with one of its files taken
;;;; away it ends and says which in its log. It needs a logged-in Mac. BOLT_SBCL says which SBCL goes
;;;; in: with Homebrew's, the checks that hide Homebrew fail, as that app runs only where it was built.

(asdf:load-system "almighty-bolt/bundle")

(defpackage #:almighty-bolt-bundle-sample/smoke
  (:use #:cl)
  (:local-nicknames (#:files #:almighty-bolt/bundle/files)
                    (#:cli #:almighty-bolt/bundle/cli)
                    (#:macos #:almighty-bolt/bundle/macos)
                    (#:cf #:almighty-bolt/text/core-foundation)
                    (#:objc #:almighty-bolt/platform/macos/objc)))

(in-package #:almighty-bolt-bundle-sample/smoke)

(defvar *failed* nil)

(defun check (what ok)
  (format t "~&~:[FAIL~;ok  ~] ~a~%" ok what)
  (unless ok (setf *failed* t))
  ok)

(defun window-owners ()
  "The process ids that own a normal window on the screen, as the window server lists them."
  (let ((windows (cf:ccall "CGWindowListCopyWindowInfo" :ulong (:uint 0) (:uint 0)))
        (pid-key (cf:cf-string "kCGWindowOwnerPID"))
        (layer-key (cf:cf-string "kCGWindowLayer")))
    (unwind-protect
         (loop :for i :below (cf:cf-array-count windows)
               :for window := (cf:cf-array-ref windows i)
               :when (zerop (number-of (cf:ccall "CFDictionaryGetValue" :ulong
                                                 (:ulong window) (:ulong layer-key))))
                 :collect (number-of (cf:ccall "CFDictionaryGetValue" :ulong
                                               (:ulong window) (:ulong pid-key))))
      (cf:cf-release windows)
      (cf:cf-release pid-key)
      (cf:cf-release layer-key))))

(defun number-of (cf-number)
  (sb-alien:with-alien ((value sb-alien:long 0))
    (cf:ccall "CFNumberGetValue" :bool (:ulong cf-number) (:long 10) ; kCFNumberLongType
              (:pointer (sb-sys:sap-int (sb-alien:alien-sap (sb-alien:addr value)))))
    value))

(defun wait-until (seconds test)
  (loop :repeat (* 10 seconds)
        :thereis (funcall test)
        :do (sleep 0.1)))

(defun launch (app home &optional profile)
  "Start the app's executable with nothing of this Mac's environment but a HOME of its own, and in
the sandbox PROFILE if one is given."
  (let ((command (append (and profile (list "/usr/bin/sandbox-exec" "-f" (files:native profile)))
                         (list (files:native (files:file-in (files:under app "Contents" "MacOS")
                                                            "Bolt-Sample"))
                               ;; The launcher ends the runtime's options before these.
                               "-psn_0_1" "--core" "/nonexistent"))))
    (sb-ext:run-program (first command) (rest command)
                        :environment (list (format nil "HOME=~a" (files:native home)))
                        :wait nil :output nil :error nil :directory "/")))

(defun run ()
  ;; A new directory each run, left behind: nothing here is ever removed.
  (let* ((work (files:under (uiop:temporary-directory)
                            (format nil "bolt-bundle-smoke-~36r"
                                    (random (expt 36 8) (make-random-state t)))))
         (home (files:under work "home"))
         (manifest (asdf:system-relative-pathname "almighty-bolt" "examples/bundle/bundle.sexp"))
         (app (files:under work "out" "macos" "Bolt Sample.app"))
         (log (files:file-in (files:under home "Library" "Logs" "Bolt Sample") "app.log"))
         (profile (files:file-in work "clean.sb")))
    (ensure-directories-exist home)
    (setf (uiop:getenv "BOLT_BUNDLE_OUT") (files:native (files:under work "out")))
    (check "bundle.sexp is built into a .dmg"
           (zerop (cli:main (list "macos" (files:native manifest)))))
    (check "the disk image is there"
           (probe-file (files:file-in (files:under work "out" "macos") "Bolt-Sample-1.0.0.dmg")))
    (check "the signature verifies"
           (files:capture (list "codesign" "--verify" "--deep" "--strict" app)))
    (let ((runtime (files:file-in (files:under app "Contents" "MacOS") "sbcl")))
      (check "the runtime may run code it writes"
             (search "allow-unsigned-executable-memory"
                     (files:capture (list "codesign" "-d" "--entitlements" "-" "--xml" runtime))))
      (format t "~&     it runs on macOS ~a and later and links ~{~a~^ ~}~%"
              (macos:minimum-version runtime) (macos:libraries runtime)))
    (check "Info.plist is well formed and names the app"
           (equal "Bolt Sample"
                  (string-trim '(#\Newline)
                               (or (files:capture
                                    (list "plutil" "-extract" "CFBundleName" "raw"
                                          (files:file-in (files:under app "Contents") "Info.plist")))
                                   ""))))
    (files:write-text profile
                      (format nil "(version 1)~%(allow default)~%~
                                   (deny file-read* (subpath \"/opt/homebrew\") (subpath ~s) ~
                                   (subpath ~s))~%"
                              (string-right-trim "/" (files:native (asdf:system-source-directory
                                                                    "almighty-bolt")))
                              (files:native (files:under (user-homedir-pathname) ".cache"))))
    (let ((process (launch app home)))
      (unwind-protect
           (check "it opens a window on this Mac"
                  (wait-until 20 (lambda ()
                                   (member (sb-ext:process-pid process) (window-owners)))))
        (when (sb-ext:process-alive-p process)
          (sb-ext:process-kill process 9))
        (sb-ext:process-wait process)))
    (let ((process (launch app home profile)))
      (unwind-protect
           (progn
             (check "it opens a window, with no file of this checkout or of Homebrew"
                    (wait-until 20 (lambda ()
                                     (member (sb-ext:process-pid process) (window-owners)))))
             (sleep 1)
             (check "and goes on running" (sb-ext:process-alive-p process))
             (check "and has nothing to log" (not (probe-file log))))
        (when (sb-ext:process-alive-p process)
          (sb-ext:process-kill process 9))
        (sb-ext:process-wait process)))
    (rename-file (files:file-in (files:under app "Contents" "Resources" "assets") "logo@2x.png")
                 "logo@2x.png.away")
    (let ((process (launch app home profile)))
      (check "without its picture it ends"
             (wait-until 20 (lambda () (not (sb-ext:process-alive-p process)))))
      (when (sb-ext:process-alive-p process)
        (sb-ext:process-kill process 9))
      (check "with status 1" (eql 1 (sb-ext:process-exit-code process)))
      (check "and its log says which file is missing"
             (and (probe-file log)
                  (search "There is no resource \"assets/logo@2x.png\"" (files:read-text log)))))
    (format t "~&~:[The bundle check passed.~;The bundle check did not pass.~]~%" *failed*)
    (finish-output)
    (uiop:quit (if *failed* 1 0))))

(objc:with-masked-float-traps
  (run))
