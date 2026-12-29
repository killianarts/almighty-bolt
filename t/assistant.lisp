(defpackage #:almighty-bolt/t/assistant
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:m #:almighty-bolt/machine)
                    (#:screen #:almighty-bolt/test-support/screen)
                    (#:files #:almighty-bolt/bundle/files)
                    (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:assistant #:almighty-bolt-bundle-assistant/app)))

(in-package #:almighty-bolt/t/assistant)

;;; The Bundle Assistant's window, worked as a person works it (with no window on the screen), and
;;; what it writes and runs seen from outside.

(defmacro with-directory ((name) &body body)
  `(let ((,name (uiop:ensure-directory-pathname
                 (merge-pathnames (format nil "bolt-assistant-~36r/"
                                          (random (expt 2 40) (make-random-state t)))
                                  (uiop:temporary-directory)))))
     (ensure-directories-exist ,name)
     (unwind-protect (progn ,@body)
       ;; The directory is the one made above, in the system's temporary directory.
       (ignore-errors
        (uiop:delete-directory-tree ,name :validate t :if-does-not-exist :ignore)))))

(defun open-on (file)
  "The assistant on FILE, in a window tall enough that nothing is scrolled out of it."
  (screen:show-sized (lambda () (assistant:make-assistant (files:native file))) 820f0 2600f0))

(defun session (screen)
  (screen:screen-session screen))

(defun fill-in (screen path value)
  (m:set-value (session screen) value :id path))

(defun press (screen id)
  (m:click (session screen) :id id))

(defun turn-to (screen tab)
  (m:set-value (session screen) tab :id :tabs))

(defun words (screen)
  "Everything a screen reader is told is in the window, a line each."
  (with-output-to-string (out)
    (bolt:walk-nodes (lambda (node)
                       (dolist (text (list (bolt:node-name node) (bolt:node-value node)))
                         (when (stringp text)
                           (write-line text out))))
                     (bolt:semantic-tree (screen::screen-app screen)))))

(defun says (screen part)
  (assert-true (search part (words screen)) part (words screen)))

(defparameter *notes*
  "(:bolt-bundle 1
 :name \"Notes\"
 :id \"org.example.notes\"
 :version \"1.0.0\"
 :system \"notes\"
 :entry \"notes:make-app\"
 :linux (:summary \"Notes\"))
")

(define-test saving-changes-only-what-was-typed ()
  (with-directory (directory)
    (let ((file (files:file-in directory "bundle.sexp")))
      (files:write-text file *notes*)
      (let ((screen (open-on file)))
        (fill-in screen '(:version) "1.1.0")
        (fill-in screen '(:build) "7")
        (press screen :save)
        (says screen "Saved.")
        (assert-equal (format nil "(:bolt-bundle 1
 :name \"Notes\"
 :id \"org.example.notes\"
 :version \"1.1.0\"
 :build 7
 :system \"notes\"
 :entry \"notes:make-app\"
 :linux (:summary \"Notes\"))~%")
                      (files:read-text file))
        ;; Emptied, a field's key goes.
        (fill-in screen '(:build) "")
        (turn-to screen "Systems")
        (fill-in screen '(:linux :summary) "")
        (press screen :save)
        (let ((text (files:read-text file)))
          (assert-false (search ":build" text) text)
          (assert-false (search ":linux" text) text))))))

(define-test every-kind-of-field-is-written-as-the-manifest-has-it ()
  (with-directory (directory)
    (let ((file (files:file-in directory "bundle.sexp")))
      (files:write-text file *notes*)
      (let ((screen (open-on file)))
        (fill-in screen '(:assets) (format nil "data/~%readme.txt"))
        (press screen :add-file-type)
        (fill-in screen '((:file-types) 0 0) "note")
        (fill-in screen '((:file-types) 0 1) "Note")
        (turn-to screen "Systems")
        (fill-in screen '(:macos :usage-descriptions) "NSCameraUsageDescription = Scans codes")
        (fill-in screen '(:ios :encryption) "No")
        (fill-in screen '(:android :min-sdk) "33")
        (press screen :save)
        (says screen "Saved.")
        (let ((manifest (manifest:read-manifest file)))
          (assert-equal '("data/" "readme.txt") (manifest:value manifest :assets))
          (assert-equal '((:extension "note" :name "Note")) (manifest:value manifest :file-types))
          (assert-equal '(("NSCameraUsageDescription" "Scans codes"))
                        (manifest:platform-value manifest :macos :usage-descriptions))
          (assert-equal '(:encryption nil) (manifest:value manifest :ios))
          (assert-eql 33 (manifest:platform-value manifest :android :min-sdk)))))))

(define-test what-is-wrong-is-said-and-not-saved ()
  (with-directory (directory)
    (let ((file (files:file-in directory "bundle.sexp")))
      (files:write-text file *notes*)
      (let ((screen (open-on file)))
        (fill-in screen '(:id) "notes")
        (says screen ":id has to be a reverse-DNS identifier")
        (assert-true (getf (bolt:node-state (m:find-node (session screen) :id :save)) :disabled))
        (assert-equal *notes* (files:read-text file))))))

(define-test a-file-changed-underneath-is-not-written-over ()
  (with-directory (directory)
    (let ((file (files:file-in directory "bundle.sexp")))
      (files:write-text file *notes*)
      (let ((screen (open-on file)))
        (fill-in screen '(:version) "2.0")
        (files:write-text file (format nil ";; mine~%~a" *notes*))
        (press screen :save)
        (says screen "has changed on disk")
        (assert-true (uiop:string-prefix-p ";; mine" (files:read-text file)))
        ;; Opening it again discards what was typed, and asks first.
        (press screen :open)
        (says screen "Discard what you have typed?")
        (press screen :discard-changes)
        (says screen "its comments are not kept")))))

(define-test the-checks-are-the-doctors ()
  (let* ((file (asdf:system-relative-pathname "almighty-bolt" "examples/bundle/bundle.sexp"))
         (screen (open-on file)))
    (turn-to screen "Check")
    (press screen :check)
    (loop :repeat 600
          :until (let ((said (words screen)))
                   (or (search "Checked." said) (search "The check failed" said)))
          :do (sleep 0.5)
              (screen:draw screen))
    (says screen "The system loads and has its entry.")
    (says screen "warning")))

;; A keytool that writes down what it was given in place of making a key.
#-win32
(define-test a-keystore-is-asked-of-keytool-with-the-password-kept-off-its-command-line ()
  (with-directory (directory)
    (let ((file (files:file-in directory "bundle.sexp"))
          (keytool (files:file-in directory "keytool"))
          (before (uiop:getenv "KEYTOOL")))
      (files:write-text file *notes*)
      (files:write-text keytool (format nil "#!/bin/sh
echo \"$*\" > '~aasked'
echo \"$BOLT_NEW_KEYSTORE_PASSWORD\" >> '~:*~aasked'
while [ $# -gt 0 ]; do [ \"$1\" = -keystore ] && echo key > \"$2\"; shift; done
" (files:native directory)))
      (uiop:run-program (list "chmod" "+x" (files:native keytool)))
      (unwind-protect
           (let ((screen (open-on file)))
             (setf (uiop:getenv "KEYTOOL") (files:native keytool))
             (turn-to screen "Build")
             (fill-in screen :password "not-a-secret")
             (press screen :make-keystore)
             (says screen "Keystore made.")
             (let ((asked (uiop:read-file-lines (files:file-in directory "asked"))))
               (assert-true (search "-genkeypair" (first asked)))
               (assert-true (search "upload.keystore" (first asked)))
               (assert-false (search "not-a-secret" (first asked)))
               (assert-equal "not-a-secret" (second asked)))
             (press screen :make-keystore)
             (says screen "is there already"))
        (setf (uiop:getenv "KEYTOOL") (or before ""))))))
