(defpackage #:almighty-bolt/test-support/mobile-driver
  (:use #:cl)
  (:local-nicknames (#:api #:almighty-bolt/mobile/c-api)
                    (#:utf16 #:almighty-bolt/text/utf16)
                    (#:fake #:almighty-bolt/test-support/fake-native))
  (:export #:start
           #:command
           #:finish
           #:run-script
           #:driver-native
           #:driver-output
           #:driver-handle))

(in-package #:almighty-bolt/test-support/mobile-driver)

;;; A phone's shell that does what a script says, through the functions bolt_mobile.h calls, and
;;; writes down what it saw. native/test/harness.c is the same in C: the two must write the same
;;; lines for the same script. A script is a line a command:
;;;
;;;   create NAME WIDTH HEIGHT SCALE     frame              dump
;;;   tap LABEL or role:ROLE             press LABEL        text STRING
;;;   edit START END STRING              key return         key backspace
;;;   insets TOP RIGHT BOTTOM LEFT KB    traits dark SCALE  back
;;;   lifecycle background|foreground|memory-warning|terminate
;;;   compose STRING                     commit STRING        chord LETTER
;;;   compose-at CARET STRING
;;;   set LABEL VALUE (one word each)    cancel LABEL         chosen ANSWER       cancelled
;;;   resize WIDTH HEIGHT SCALE          destroy
;;;   try NAME (open another)            stale START END STRING
;;;   resources DIRECTORY (where the files of the app to be opened are)

(defstruct (driver (:constructor %make-driver (native output)))
  native
  output
  (handle 0)
  ;; Where PUSH copies what RELOAD is to load.
  (pushed (let ((folder (merge-pathnames (format nil "bolt-push-~36r/" (random (expt 36 8)
                                                                               (make-random-state t)))
                                         (uiop:temporary-directory))))
            (ensure-directories-exist folder)
            folder))
  ;; The revision of the field's text that the shell was last told.
  (revision 0)
  ;; The token of the last file that was asked for.
  (token 0))

(defun start (output)
  (let ((native (fake:make-fake-native)))
    (api:runtime-init native)
    (%make-driver native output)))

(defun finish (driver)
  (declare (ignore driver))
  (api:runtime-shutdown))

(defun say (driver control &rest arguments)
  (apply #'format (driver-output driver) control arguments)
  (terpri (driver-output driver)))

(defun report (driver)
  "Write what the shell was asked since the last report."
  (dolist (line (fake:take-log (driver-native driver)))
    (let ((at (search "rev=" line)))
      (when at
        (setf (driver-revision driver) (parse-integer line :start (+ at 4) :junk-allowed t))))
    (dolist (asked '("choose-file " "photo " "alert " "pick-date " "web-sign-in "))
      (when (eql 0 (search asked line))
        (setf (driver-token driver)
              (parse-integer line :start (length asked) :junk-allowed t))))
    (say driver "~a" line)))

(defun frames (driver)
  "Frames, as a display link makes them, until none is wanted."
  (let ((native (driver-native driver))
        (count 0))
    (loop (incf (fake:fake-native-time native) 16666667)
          (incf count)
          (unless (and (= 1 (api:host-frame (driver-handle driver) (fake:fake-native-time native)))
                       (< count 120))
            (return)))
    (say driver "frame n=~d hash=~d instances=~d runs=~d checksum=~d" count
         (api:frame-hash (driver-handle driver))
         (fake:fake-native-instance-count native) (fake:fake-native-run-count native)
         (fake:fake-native-checksum native))))

(defun items (driver)
  (let ((handle (driver-handle driver)))
    (loop :for i :below (api:a11y-sync handle)
          :collect (api:a11y-item handle i))))

(defun item (driver label)
  (or (find-if (lambda (item)
                 (if (eql 0 (search "role:" label))
                     (string= (subseq label 5) (svref item 2))
                     (or (string= label (svref item 3)) (string= label (svref item 4)))))
               (items driver))
      (error "Nothing on the screen is called ~s." label)))

(defun dump (driver)
  (dolist (item (items driver))
    (destructuring-bind (id parent role label value flags x y width height identifier)
        (coerce item 'list)
      (say driver "item ~d in ~d ~a label=~a value=~a flags=~d at ~d,~d ~dx~d id=~a" id parent role
           label value flags (round x) (round y) (round width) (round height) identifier))))

(defun words (line)
  (let ((words '())
        (start 0))
    (loop (let ((space (position #\Space line :start start)))
            (push (subseq line start space) words)
            (unless space
              (return (nreverse words)))
            (setf start (1+ space))))))

(defun rest-after (line count)
  "What follows the first COUNT words of LINE."
  (let ((at 0))
    (dotimes (i count (subseq line at))
      (setf at (1+ (or (position #\Space line :start at) (1- (length line))))))))

(defun command (driver line)
  "Do what LINE of a script says."
  (let* ((words (words line))
         (handle (driver-handle driver))
         (name (first words)))
    (flet ((number-at (i)
             (parse-integer (nth i words))))
      (say driver "> ~a" line)
      (cond ((string= name "create")
             (setf (driver-handle driver) (api:host-create (second words) (number-at 4)))
             (say driver "host ~d" (driver-handle driver))
             (api:host-resize (driver-handle driver) (number-at 2) (number-at 3) (number-at 4)))
            ((string= name "resources") (api:set-resource-directory (rest-after line 1)))
            ((string= name "try")
             (say driver "host ~d" (api:host-create (second words) 2)))
            ((string= name "stale")
             (api:host-text-edit handle (1- (driver-revision driver)) (number-at 1) (number-at 2)
                                 (rest-after line 3) 0 0))
            ((string= name "frame") (frames driver))
            ((string= name "dump") (dump driver))
            ((string= name "takes-back")
             (say driver "takes-back ~d" (api:takes-back handle)))
            ((string= name "tap")
             (let* ((item (item driver (rest-after line 1)))
                    (x (+ (svref item 6) (/ (svref item 8) 2)))
                    (y (+ (svref item 7) (/ (svref item 9) 2))))
               (api:host-touch handle 0 1 x y 0 1)
               (api:host-touch handle 2 1 x y 0 0)))
            ((string= name "press")
             (say driver "pressed ~d"
                  (api:a11y-perform handle (svref (item driver (rest-after line 1)) 0) 0 "")))
            ((string= name "text") (api:host-text handle (rest-after line 1)))
            ((string= name "edit")
             (let* ((text (rest-after line 3))
                    (end (+ (number-at 1) (utf16:utf16-length text))))
               (api:host-text-edit handle (driver-revision driver) (number-at 1) (number-at 2) text
                                   end end)))
            ((string= name "key")
             (let ((code (if (string= (second words) "return") 13 8)))
               (api:host-key handle 0 code 0)
               (api:host-key handle 1 code 0)))
            ((string= name "insets")
             (api:host-insets handle (number-at 1) (number-at 2) (number-at 3) (number-at 4)
                              (number-at 5)))
            ((string= name "traits")
             (api:host-traits handle (if (string= (second words) "dark") 1 0)
                              (/ (number-at 2) 100) 0 0))
            ((string= name "back") (api:host-back handle 2 1 0))
            ((string= name "compose")
             (let ((text (rest-after line 1)))
               (api:host-composition handle 0 text (utf16:utf16-length text) 0)))
            ((string= name "compose-at")
             (api:host-composition handle 0 (rest-after line 2) (number-at 1) 0))
            ((string= name "commit")
             (let ((text (rest-after line 1)))
               (api:host-composition handle 1 text (utf16:utf16-length text) 0)))
            ((string= name "chord")
             (let ((code (char-code (char (second words) 0)))
                   (shortcut #+darwin 8 #-darwin 2))
               (api:host-key handle 1 code shortcut)
               (api:host-key handle 0 code shortcut)))
            ((string= name "set")
             (say driver "set ~d"
                  (api:a11y-perform handle (svref (item driver (second words)) 0) 6 (third words))))
            ((string= name "cancel")
             (let* ((item (item driver (rest-after line 1)))
                    (x (+ (svref item 6) (/ (svref item 8) 2)))
                    (y (+ (svref item 7) (/ (svref item 9) 2))))
               (api:host-touch handle 0 1 x y 0 1)
               (api:host-touch handle 3 1 x y 0 0)))
            ((string= name "chosen")
             (api:host-answer handle (driver-token driver) (rest-after line 1)))
            ((string= name "cancelled") (api:host-answer handle (driver-token driver) ""))
            ((string= name "resize")
             (api:host-resize handle (number-at 1) (number-at 2) (number-at 3)))
            ((string= name "push")
             (uiop:copy-file (second words)
                             (merge-pathnames (file-namestring (second words))
                                              (driver-pushed driver))))
            ((string= name "reload")
             (format (driver-output driver) "reload ~d~%"
                     (api:dev-reload (string-right-trim "/" (namestring (driver-pushed driver))))))
            ((string= name "destroy") (api:host-destroy handle))
            ((string= name "lifecycle")
             (api:host-lifecycle handle (position (second words)
                                                  '("foreground" "background" "inactive"
                                                    "memory-warning" "terminate")
                                                  :test #'string=)))
            (t (error "A script has no command ~s." name)))
      (report driver))))

(defun run-script (path output)
  "Run the script at PATH, writing to OUTPUT."
  (let ((driver (start output)))
    (unwind-protect
         (with-open-file (in path :external-format :utf-8)
           (loop :for line = (read-line in nil)
                 :while line
                 :unless (zerop (length line))
                   :do (command driver line)))
      (finish driver))))
