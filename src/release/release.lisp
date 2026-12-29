(defpackage #:almighty-bolt/release/release
  (:use #:cl)
  (:local-nicknames (#:app #:almighty-bolt/app)
                    (#:identity #:almighty-bolt/identity)
                    (#:resources #:almighty-bolt/resources))
  (:export #:save-release
           #:log-directory))

(in-package #:almighty-bolt/release/release)

;;; How a delivered desktop app is saved and how it starts. The core is saved on its own, with no
;;; runtime in front of it (:executable nil): a file with a core appended to it cannot be signed by
;;; macOS's codesign or Windows' signtool, and Linux's packagers strip it off. The bundle puts the
;;; core beside an unchanged SBCL runtime, which is told (or, on Windows, patched) to load it.
;;;
;;; A delivered app has no REPL, no debugger and no hot reload, reads nothing from the directory it
;;; happens to be started in, and writes what goes wrong to a log where the system keeps logs.

(defconstant +log-limit+ (* 1024 1024)
  "A log longer than this is put aside (as app.log.old) before more is written to it.")

(defun safe-name (string)
  "STRING as the name of one directory."
  (let ((name (string-trim " ." (substitute-if #\- (lambda (char) (find char "/\\:*?\"<>|"))
                                               string))))
    (if (plusp (length name)) name "app")))

(defun environment-directory (variable)
  (let ((value (sb-ext:posix-getenv variable)))
    (and value (plusp (length value))
         (sb-ext:parse-native-namestring value nil *default-pathname-defaults* :as-directory t))))

(defun under (directory &rest names)
  (make-pathname :directory (append (pathname-directory directory) names)
                 :name nil :type nil :version nil :defaults directory))

(defun log-directory (name id)
  "Where the logs of the app called NAME with the identifier ID go on this system."
  (declare (ignorable name id))
  #+darwin (under (user-homedir-pathname) "Library" "Logs" (safe-name name))
  #+win32 (under (or (environment-directory "LOCALAPPDATA") (user-homedir-pathname))
                 (safe-name name) "Logs")
  #-(or darwin win32)
  (under (or (environment-directory "XDG_STATE_HOME")
             (under (user-homedir-pathname) ".local" "state"))
         (safe-name id)))

;;; A log that is opened when something is first written to it, so that an app with nothing to say
;;; leaves no file.

(defclass log-stream (sb-gray:fundamental-character-output-stream)
  ((path :initarg :path :reader log-path)
   (file :initform nil)
   (failed :initform nil)
   (column :initform 0)))

(defun open-log (path)
  (ensure-directories-exist path)
  (with-open-file (old path :direction :input :if-does-not-exist nil
                            :element-type '(unsigned-byte 8))
    (when (and old (> (file-length old) +log-limit+))
      (rename-file path (make-pathname :type "old" :name (file-namestring path) :defaults path))))
  (open path :direction :output :if-exists :append :if-does-not-exist :create
             :external-format :utf-8))

(defun log-file (stream)
  "The open file behind STREAM, or NIL if it cannot be opened: a log that cannot be written is no
reason for the app to stop."
  (with-slots (path file failed) stream
    (or file
        (and (not failed)
             (handler-case (setf file (open-log path))
               (error () (setf failed t) nil))))))

(defmethod sb-gray:stream-write-char ((stream log-stream) char)
  (let ((file (log-file stream)))
    (with-slots (column) stream
      (setf column (if (char= char #\Newline) 0 (1+ column))))
    (when file (write-char char file)))
  char)

(defmethod sb-gray:stream-line-column ((stream log-stream))
  (slot-value stream 'column))

(defmethod sb-gray:stream-force-output ((stream log-stream))
  (let ((file (slot-value stream 'file)))
    (when file (force-output file)))
  nil)

(defmethod sb-gray:stream-finish-output ((stream log-stream))
  (let ((file (slot-value stream 'file)))
    (when file (finish-output file)))
  nil)

(defun timestamp ()
  (multiple-value-bind (second minute hour day month year) (decode-universal-time (get-universal-time) 0)
    (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d UTC" year month day hour minute second)))

(defun report-crash (condition stream version)
  (handler-case
      (progn
        (format stream "~&~%~a, version ~a: the app stopped on an unhandled ~(~a~).~%~a~%"
                (timestamp) version (type-of condition) condition)
        (sb-debug:print-backtrace :stream stream :count 100)
        (finish-output stream))
    (serious-condition () nil)))

(defun direct-output (stream)
  "Send everything the app prints to STREAM, in every thread. On Windows a program with no console
has no standard streams to write to; elsewhere what is printed goes to them as well, for a person who
started the app from a terminal."
  (let ((output #+win32 stream
                #-win32 (make-broadcast-stream stream sb-sys:*stderr*)))
    (setf *standard-output* output
          *error-output* output
          *trace-output* output
          *terminal-io* (make-two-way-stream (make-string-input-stream "") output)
          *debug-io* *terminal-io*
          *query-io* *terminal-io*)))

(defun core-directory ()
  "The directory the running core is in, which the bundle lays the rest of the app out from."
  (let ((core (sb-ext:parse-native-namestring sb-ext:*core-pathname*)))
    (make-pathname :name nil :type nil :version nil :defaults (truename core))))

(defun start (&key entry name id version resources title width height)
  "What a delivered app does when it starts. It does not return: the process ends when the app's last
window closes, or when something goes unhandled."
  (let ((log (make-instance 'log-stream
                            :path (make-pathname :name "app" :type "log"
                                                 :defaults (log-directory name id)))))
    (flet ((stop (condition hook)
             (declare (ignore hook))
             (report-crash condition log version)
             #-win32 (report-crash condition sb-sys:*stderr* version)
             (sb-ext:exit :code 1 :abort t)))
      (sb-ext:disable-debugger)
      ;; Both hooks: errors reach the first, and BREAK only the second.
      (setf sb-ext:*invoke-debugger-hook* #'stop
            *debugger-hook* #'stop))
    (direct-output log)
    ;; Never the directory the app was started in, which the system picked: / on a Mac.
    (setf *default-pathname-defaults* (user-homedir-pathname))
    (resources:set-release-resource-directory
     (if (plusp (length resources))
         (under (core-directory) resources)
         (core-directory)))
    (setf (identity:app-name) name
          (identity:app-id) id
          app:*development* nil)
    ;; What the system says on the command line (macOS's -psn_, for one) is not the app's business,
    ;; and nothing here reads it.
    (app:run-app entry :title title :width width :height height)
    (finish-output log)
    (sb-ext:exit :code 0)))

(defun parse-entry (string)
  "The function STRING names, written \"package:name\"."
  (let* ((colon (position #\: string))
         (package (and colon (find-package (string-upcase (subseq string 0 colon)))))
         (symbol (and package (find-symbol (string-upcase (string-left-trim ":" (subseq string colon)))
                                           package))))
    (unless (and symbol (fboundp symbol))
      (error "The entry ~s names no function: it is written \"package:function\", and the ~
              system has to define it." string))
    symbol))

(defun save-release (core &key entry name id version (resources "") title
                              (width 800) (height 600))
  "Save this Lisp as the core of a delivered app at CORE, and end it. ENTRY names the app's
constructor (\"package:name\"), NAME, ID and VERSION say who it is, TITLE, WIDTH and HEIGHT are
its first window's, and RESOURCES is the directory its files are in, relative to the directory the
core is in (\"\" for that directory itself)."
  (let ((settings (list :entry (parse-entry entry)
                        :name name :id id :version version :resources resources
                        :title (or title name) :width width :height height)))
    (setf app:*development* nil)
    ;; Where ASDF found the sources on this machine means nothing on another.
    (let ((clear (find-symbol "CLEAR-CONFIGURATION" "ASDF")))
      (when clear (funcall clear)))
    (ensure-directories-exist core)
    (sb-ext:save-lisp-and-die core
                              :executable nil
                              :compression (and (member :sb-core-compression *features*) t)
                              :toplevel (lambda () (apply #'start settings)))))
