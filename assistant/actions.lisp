(defpackage #:almighty-bolt-bundle-assistant/actions
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files)
                    (#:linux #:almighty-bolt/bundle/linux))
  (:export #:start-job
           #:start-install
           #:job
           #:job-command
           #:job-started
           #:job-running-p
           #:job-succeeded-p
           #:job-log
           #:stop-job
           #:parse-identities
           #:signing-identities
           #:create-keystore
           #:artifacts
           #:launch))

(in-package #:almighty-bolt-bundle-assistant/actions)

;;; What the assistant does on this machine. A build is the command line's, run in a process of its
;;; own, so that what it builds is what a person or CI would build, and so that loading the app's
;;; system cannot change the assistant. Nothing here is portable beyond SBCL: the processes are.

;;; --- jobs ---

(defstruct (job (:constructor make-job (command process log-path started)) (:copier nil))
  (command "" :read-only t)
  (process nil :read-only t)
  (log-path nil :read-only t)
  ;; The universal time it was started at: what it made is no older.
  (started 0 :read-only t))

(defun lisp-command ()
  "The program and its first arguments that start an SBCL to run a script with."
  (let ((core sb-ext:*core-pathname*))
    (if (and core (string= (pathname-name (uiop:ensure-pathname core)) "sbcl"))
        (list (files:native sb-ext:*runtime-pathname*) "--core" (files:native core))
        ;; The assistant is itself a bundled app: its core is not one to start from.
        (list (files:native (or (files:find-program "sbcl")
                                (files:fail "There is no sbcl on the PATH.")))))))

(defun start-program (command program arguments &optional environment)
  "Start PROGRAM with ARGUMENTS as the job called COMMAND, with what it prints going to a file, and
return at once. ENVIRONMENT is a list of (name value) lists to add to this process's."
  (let* ((started (get-universal-time))
         (log (merge-pathnames (format nil "bolt-bundle-~36r-~36r.log" (get-universal-time)
                                       (random (expt 2 32) (make-random-state t)))
                               (uiop:temporary-directory)))
         (names (mapcar #'first environment))
         (process (sb-ext:run-program
                   program arguments
                   :environment (append (loop :for (name value) :in environment
                                              :collect (format nil "~a=~a" name value))
                                        (remove-if (lambda (entry)
                                                     (member (subseq entry 0 (position #\= entry))
                                                             names :test #'string=))
                                                   (sb-ext:posix-environ)))
                   :input nil :output log :error :output :if-output-exists :supersede
                   :wait nil :external-format :utf-8)))
    (make-job command process log started)))

(defun start-job (command manifest-file &key environment)
  "Start the bundler's COMMAND on MANIFEST-FILE as a job."
  (let ((lisp (lisp-command)))
    (start-program command (first lisp)
                   (append (rest lisp)
                           (list "--script"
                                 (files:native (files:file-in
                                                (files:under (files:bolt-directory) "scripts")
                                                "bundle.lisp"))
                                 command (files:native manifest-file)))
                   environment)))

(defun job-running-p (job)
  (sb-ext:process-alive-p (job-process job)))

(defun job-succeeded-p (job)
  (and (not (job-running-p job))
       (eql (sb-ext:process-exit-code (job-process job)) 0)))

(defun job-log (job &optional (most 40000))
  "The end of what JOB has printed, MOST bytes of it."
  (with-open-file (stream (job-log-path job) :element-type '(unsigned-byte 8)
                                             :if-does-not-exist nil)
    (if (not stream)
        ""
        (let* ((length (file-length stream))
               (start (max 0 (- length most)))
               (bytes (make-array (- length start) :element-type '(unsigned-byte 8))))
          (file-position stream start)
          (let ((read (read-sequence bytes stream)))
            (sb-ext:octets-to-string bytes :end read
                                           :external-format '(:utf-8 :replacement #\?)))))))

(defun stop-job (job)
  (when (job-running-p job)
    (sb-ext:process-kill (job-process job) 15)))

;;; --- signing ---

(defun parse-identities (text)
  "The names of the identities in TEXT, what security find-identity prints."
  (remove-duplicates
   (loop :for line :in (uiop:split-string text :separator '(#\Newline))
         :for open := (position #\" line)
         :for close := (position #\" line :from-end t)
         :when (and open close (< open close))
           :collect (subseq line (1+ open) close))
   :test #'string= :from-end t))

(defun signing-identities ()
  "The code signing identities of this Mac's keychain."
  (if (uiop:os-macosx-p)
      (parse-identities
       (or (files:capture '("security" "find-identity" "-v" "-p" "codesigning")) ""))
      '()))

(defun dname-value (string)
  (with-output-to-string (out)
    (loop :for char :across string
          :do (when (find char ",\\+\"<>;=")
                (write-char #\\ out))
              (write-char char out))))

(defun create-keystore (file &key alias password name)
  "Make an Android upload keystore at FILE, with a key called ALIAS for NAME, under PASSWORD. The
password goes to keytool in its environment, not among its arguments, which others can see."
  (when (probe-file file)
    (files:fail "~a is there already. It is what the store knows you by: it is not written over."
                (files:native file)))
  (unless (>= (length password) 6)
    (files:fail "A keystore's password has six characters or more."))
  (when (zerop (length alias))
    (files:fail "The key needs a name."))
  (let ((keytool (or (files:env "KEYTOOL") (files:find-program "keytool")
                     (files:fail "keytool is not on the PATH: it comes with a JDK."))))
    (ensure-directories-exist file)
    (let* ((out (make-string-output-stream))
           (process (sb-ext:run-program
                     (files:native keytool)
                     (list "-genkeypair" "-keystore" (files:native file) "-storetype" "PKCS12"
                           "-alias" alias "-keyalg" "RSA" "-keysize" "2048" "-validity" "10000"
                           "-storepass:env" "BOLT_NEW_KEYSTORE_PASSWORD"
                           "-dname" (format nil "CN=~a" (dname-value name)))
                     :environment (cons (format nil "BOLT_NEW_KEYSTORE_PASSWORD=~a" password)
                                        (sb-ext:posix-environ))
                     :input nil :output out :error :output :wait t)))
      (unless (eql (sb-ext:process-exit-code process) 0)
        (files:fail "keytool failed: ~a" (get-output-stream-string out)))
      file)))

;;; --- what was built ---

(defun flatpak ()
  (files:native (or (files:find-program "flatpak")
                    (files:fail "flatpak is not on the PATH."))))

(defun start-install (manifest since)
  "On Linux what is built is a .flatpak, which runs once it is installed: start installing the one
of MANIFEST's app built since the universal time SINCE, for this person alone, and return the job.
A build can end well with no .flatpak (there is no flatpak-builder, say), and an older one is not
taken for its result. NIL on the systems where what is built runs as it is."
  (unless (or (uiop:os-macosx-p) (uiop:os-windows-p))
    (let ((bundle (probe-file (linux:bundle-file manifest))))
      (unless (and bundle (>= (file-write-date bundle) since))
        (files:fail "No .flatpak was built, so there is nothing to open: the output says why."))
      (start-program "install" (flatpak)
                     (list "install" "--user" "--noninteractive" "--reinstall" "--bundle"
                           (files:native bundle))))))

(defun file-size (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (file-length stream)))

(defun tree-size (directory)
  (+ (loop :for file :in (uiop:directory-files directory) :sum (file-size file))
     (loop :for under :in (uiop:subdirectories directory) :sum (tree-size under))))

(defun artifacts (manifest)
  "What has been built of MANIFEST's app, as a list of (path size)."
  (loop :for (platform . places) :in '(("macos" "") ("windows" "") ("linux" "flatpak")
                                       ("ios" "" "export") ("android" ""))
        :for output := (files:output-directory manifest platform)
        :append (loop :for place :in places
                      :for directory := (if (string= place "") output (files:under output place))
                      :when (uiop:directory-exists-p directory)
                        :append (append
                                 (loop :for under :in (uiop:subdirectories directory)
                                       :for leaf := (car (last (pathname-directory under)))
                                       :when (or (uiop:string-suffix-p leaf ".app")
                                                 (uiop:string-suffix-p leaf ".xcarchive"))
                                         :collect (list under (tree-size under)))
                                 (loop :for file :in (uiop:directory-files directory)
                                       :when (member (pathname-type file)
                                                     '("dmg" "zip" "exe" "msix" "flatpak" "ipa"
                                                       "aab" "apk")
                                                     :test #'equalp)
                                         :collect (list file (file-size file)))))))

(defun launch (manifest)
  "Ask the system to open the desktop app that has been built of MANIFEST."
  (let ((name (manifest:value manifest :name)))
    (flet ((built (path)
             (or (probe-file path)
                 (files:fail "~a is not there: build it first." (files:native path))))
           (start (program &rest arguments)
             (sb-ext:run-program program arguments :search t :input nil :output nil :error nil
                                                   :wait nil)))
      (cond ((uiop:os-macosx-p)
             (start "open" (files:native
                            (built (files:under (files:output-directory manifest "macos")
                                                (format nil "~a.app" name))))))
            ((uiop:os-windows-p)
             (start (files:native
                     (built (files:file-in (files:under (files:output-directory manifest "windows")
                                                        name)
                                           (format nil "~a.exe" (files:slug name)))))))
            (t (start (flatpak) "run" (manifest:value manifest :id)))))))
