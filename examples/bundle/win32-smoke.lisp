;;;; The sample app bundled for Windows and started as a person would start it: its .exe is a
;;;; windowed program with the app's icon and version, it opens a window with nothing of this
;;;; checkout or of an installed SBCL named to it, and with one of its files taken away it ends and
;;;; says which in its log. Loaded like examples/win32-smoke.lisp, on a signed-in desktop:
;;;;
;;;;   sbcl --non-interactive --no-sysinit --no-userinit --load examples/bundle/win32-smoke.lisp

(require :asdf)

(asdf:initialize-source-registry
 `(:source-registry
   (:tree ,(uiop:pathname-parent-directory-pathname
            (uiop:pathname-parent-directory-pathname
             (uiop:pathname-directory-pathname *load-truename*))))
   :ignore-inherited-configuration))

(asdf:load-system "almighty-bolt/bundle")

(defpackage #:almighty-bolt-bundle-sample/win32-smoke
  (:use #:cl)
  (:local-nicknames (#:files #:almighty-bolt/bundle/files)
                    (#:cli #:almighty-bolt/bundle/cli)
                    (#:pe #:almighty-bolt/bundle/pe)))

(in-package #:almighty-bolt-bundle-sample/win32-smoke)

(defvar *failed* nil)

(defun check (what ok)
  (format t "~&~:[FAIL~;ok  ~] ~a~%" ok what)
  (finish-output)
  (unless ok (setf *failed* t))
  ok)

(cffi:load-foreign-library "user32.dll")

(defun window-of (pid title)
  "The window titled TITLE that the process PID owns, or NIL."
  (cffi:with-foreign-string (name title :encoding :utf-16le)
    (let ((window (cffi:foreign-funcall "FindWindowW" :pointer (cffi:null-pointer)
                                                      :pointer name :pointer)))
      (unless (cffi:null-pointer-p window)
        (cffi:with-foreign-object (owner :uint32)
          (cffi:foreign-funcall "GetWindowThreadProcessId" :pointer window :pointer owner :uint32)
          (and (= (cffi:mem-ref owner :uint32) pid) window))))))

(defun above-the-others (window)
  "Keep WINDOW over the other windows: HWND_TOPMOST, neither moved nor sized."
  (cffi:foreign-funcall "SetWindowPos" :pointer window
                                       :pointer (cffi:make-pointer (1- (ash 1 64)))
                                       :int 0 :int 0 :int 0 :int 0 :uint 3 :int))

(defun wait-until (seconds test)
  (loop :repeat (* 10 seconds)
        :thereis (funcall test)
        :do (sleep 0.1)))

(defun launch (program local)
  "Start the app with LOCAL for its LOCALAPPDATA, from a directory that is not its own."
  (sb-ext:run-program (files:native program) '()
                      :environment (cons (format nil "LOCALAPPDATA=~a" (files:native local))
                                         (remove-if (lambda (entry)
                                                      (or (uiop:string-prefix-p "LOCALAPPDATA=" entry)
                                                          (uiop:string-prefix-p "SBCL_HOME=" entry)))
                                                    (sb-ext:posix-environ)))
                      :directory (files:native (uiop:temporary-directory))
                      :wait nil :output nil :error nil :input nil))

(defun stop (process)
  (when (sb-ext:process-alive-p process)
    (sb-ext:process-kill process 9))
  (sb-ext:process-wait process))

(defun run ()
  ;; A new directory each run, left behind: nothing here is ever removed.
  (let* ((work (files:under (uiop:temporary-directory)
                            (format nil "bolt-bundle-smoke-~36r"
                                    (random (expt 36 8) (make-random-state t)))))
         (local (files:under work "local"))
         (manifest (asdf:system-relative-pathname "almighty-bolt" "examples/bundle/bundle.sexp"))
         (app (files:under work "out" "windows" "Bolt Sample"))
         (program (files:file-in app "Bolt-Sample.exe"))
         (log (files:file-in (files:under local "Bolt Sample" "Logs") "app.log")))
    (ensure-directories-exist local)
    (setf (uiop:getenv "BOLT_BUNDLE_OUT") (files:native (files:under work "out")))
    (check "bundle.sexp is built into a .zip"
           (and (zerop (cli:main (list "windows" (files:native manifest))))
                (probe-file (files:file-in (files:under work "out" "windows")
                                           "Bolt-Sample-1.0.0-windows-x64.zip"))))
    (let* ((bytes (with-open-file (stream program :element-type '(unsigned-byte 8))
                    (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
                      (read-sequence bytes stream)
                      bytes)))
           (said (pe:describe-program bytes)))
      (check "the program opens no console" (eq (getf said :subsystem) :gui))
      (format t "~&     it links ~{~a~^ ~}~%" (getf said :imports)))
    (check "Windows reads its name and version"
           (equal "Bolt Sample|1.0.0.1"
                  (string-trim
                   '(#\Space #\Newline #\Return)
                   (or (files:capture
                        (list "powershell" "-NoProfile" "-Command"
                              (format nil "$v = (Get-Item '~a').VersionInfo; ~
                                           \"$($v.ProductName)|$($v.FileVersion)\""
                                      (files:native program))))
                       ""))))
    (check "and finds an icon in it"
           (search "32"
                   (or (files:capture
                        (list "powershell" "-NoProfile" "-Command"
                              (format nil "Add-Type -AssemblyName System.Drawing; ~
                                           [System.Drawing.Icon]::ExtractAssociatedIcon('~a').Width"
                                      (files:native program))))
                       "")))
    (let ((process (launch program local)))
      (unwind-protect
           (progn
             (check "it opens a window titled by its name"
                    (wait-until 30 (lambda ()
                                     (window-of (sb-ext:process-pid process) "Bolt Sample"))))
             (sleep 2)
             (check "and goes on running" (sb-ext:process-alive-p process))
             (check "and has nothing to log" (not (probe-file log)))
             ;; For a person, or a script, that wants to look at the window.
             (let ((look (files:env "BOLT_SMOKE_LOOK")))
               (when look
                 (above-the-others (window-of (sb-ext:process-pid process) "Bolt Sample"))
                 (sleep 1)
                 (files:run (list "powershell" "-NoProfile" "-ExecutionPolicy" "Bypass"
                                  "-File" look)))))
        (stop process)))
    (rename-file (files:file-in (files:under app "resources" "assets") "logo@2x.png")
                 "logo@2x.png.away")
    (let ((process (launch program local)))
      (check "without its picture it ends"
             (wait-until 30 (lambda () (not (sb-ext:process-alive-p process)))))
      (stop process)
      (check "with status 1" (eql 1 (sb-ext:process-exit-code process)))
      (check "and its log says which file is missing"
             (and (probe-file log)
                  (search "There is no resource \"assets/logo@2x.png\"" (files:read-text log)))))
    (format t "~&~:[The bundle check passed.~;The bundle check did not pass.~]~%" *failed*)
    (finish-output)
    (uiop:quit (if *failed* 1 0))))

(run)
