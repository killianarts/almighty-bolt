(defpackage #:almighty-bolt/bundle/files
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest))
  (:export #:bundle-error
           #:fail
           #:say
           #:run
           #:capture
           #:find-program
           #:require-program
           #:env
           #:directory-pathname
           #:under
           #:file-in
           #:native
           #:copy-file
           #:copy-directory
           #:copy-assets
           #:delete-tree
           #:write-text
           #:write-octets
           #:read-text
           #:xml-escape
           #:plist-xml
           #:slug
           #:bolt-directory
           #:output-directory))

(in-package #:almighty-bolt/bundle/files)

;;; What every platform's bundling does: run the system's tools, copy files, write the small text
;;; formats that describe an app.

(define-condition bundle-error (error)
  ((message :initarg :message :reader bundle-error-message))
  (:report (lambda (condition stream)
             (write-string (bundle-error-message condition) stream))))

(defun fail (control &rest arguments)
  (error 'bundle-error :message (apply #'format nil control arguments)))

(defun say (control &rest arguments)
  (apply #'format *standard-output* (concatenate 'string "~&" control "~%") arguments)
  (finish-output *standard-output*))

;;; --- paths ---

(defun env (name)
  "The environment variable NAME, or NIL if it is unset or empty."
  (let ((value (uiop:getenv name)))
    (and value (plusp (length value)) value)))

(defun directory-pathname (path)
  (uiop:ensure-directory-pathname path))

(defun under (directory &rest names)
  "The directory reached from DIRECTORY by NAMES."
  (let ((directory (directory-pathname directory)))
    (make-pathname :directory (append (pathname-directory directory) names)
                   :name nil :type nil :defaults directory)))

(defun file-in (directory name)
  "The file called NAME (with its type, if it has one) in DIRECTORY."
  (merge-pathnames (uiop:parse-native-namestring name) (directory-pathname directory)))

(defun native (path)
  "PATH as the system's programs write it."
  (uiop:native-namestring path))

(defun slug (name)
  "NAME as a file name without spaces: what an executable is called."
  (let ((slug (string-trim "-" (substitute-if #\- (lambda (char)
                                                    (not (or (alphanumericp char)
                                                             (find char "-_."))))
                                              name))))
    (if (plusp (length slug)) slug "app")))

(defun bolt-directory ()
  "The directory almighty-bolt is in: the one that holds its native/ shells and scripts."
  (asdf:system-source-directory "almighty-bolt"))

(defun output-directory (manifest platform)
  "Where what is built for PLATFORM goes: build/bundle/<platform>/ beside the bundle.sexp, or under
BOLT_BUNDLE_OUT."
  (under (if (env "BOLT_BUNDLE_OUT")
             (merge-pathnames (directory-pathname (uiop:parse-native-namestring (env "BOLT_BUNDLE_OUT")))
                              (uiop:getcwd))
             (under (manifest:manifest-directory manifest) "build" "bundle"))
         platform))

;;; --- programs ---

(defun find-program (name &rest directories)
  "The program NAME in one of DIRECTORIES or else on the PATH, or NIL."
  (let ((names (if (uiop:os-windows-p)
                   (list (concatenate 'string name ".exe") (concatenate 'string name ".bat")
                         (concatenate 'string name ".cmd"))
                   (list name))))
    (loop :for directory :in (append (remove nil directories)
                                     (uiop:split-string
                                      (or (uiop:getenv "PATH") "")
                                      :separator (string (uiop:inter-directory-separator))))
          :thereis (and (plusp (length (namestring directory)))
                        (loop :for file :in names
                              :thereis (let ((path (file-in (if (pathnamep directory)
                                                                directory
                                                                (uiop:parse-native-namestring
                                                                 directory :ensure-directory t))
                                                            file)))
                                         (and (probe-file path) path)))))))

(defun require-program (name why &rest directories)
  (or (apply #'find-program name directories)
      (fail "~a is needed ~a, and it is not on the PATH." name why)))

(defun command-strings (command)
  (mapcar (lambda (part) (if (pathnamep part) (native part) (princ-to-string part)))
          (remove nil (uiop:ensure-list command))))

(defun run (command &key directory environment (quiet nil))
  "Run COMMAND, a list of the program and its arguments (NILs are left out), with ENVIRONMENT, a
list of (\"NAME\" . \"value\"), added to this process's. Its output is shown as it comes. It is an
error if it does not end with 0."
  (let ((strings (command-strings command))
        (saved (loop :for (name) :in environment :collect (cons name (uiop:getenv name)))))
    (unless quiet
      (say "  $ ~{~a~^ ~}" strings))
    (finish-output)
    (unwind-protect
         (progn
           (loop :for (name . value) :in environment
                 :do (setf (uiop:getenv name) value))
           (let ((code (nth-value 2 (uiop:run-program strings :output :interactive
                                                              :error-output :interactive
                                                              :directory directory
                                                              :ignore-error-status t))))
             (unless (eql code 0)
               (fail "~a ended with code ~a." (first strings) code))))
      (loop :for (name . value) :in saved
            :do (setf (uiop:getenv name) (or value ""))))))

(defun capture (command &key directory)
  "What COMMAND prints, standard error included, or NIL if it cannot run or does not end with 0."
  (handler-case
      (multiple-value-bind (output error code)
          (uiop:run-program (command-strings command) :output :string :error-output :output
                                                      :directory directory :ignore-error-status t)
        (declare (ignore error))
        (and (eql code 0) output))
    (error () nil)))

;;; --- files ---

(defun copy-file (from to)
  (ensure-directories-exist to)
  (uiop:copy-file from to)
  to)

(defun name-of (path)
  "The last name of PATH, a file's or a directory's."
  (if (or (pathname-name path) (pathname-type path))
      (file-namestring path)
      (car (last (pathname-directory path)))))

(defun copy-directory (from to &key (exclude '()))
  "Copy the files of the directory FROM into the directory TO, leaving out directories and files
named in EXCLUDE, and compiled Lisp."
  (let ((from (directory-pathname from))
        (to (directory-pathname to)))
    (ensure-directories-exist to)
    (dolist (file (uiop:directory-files from))
      (unless (or (member (file-namestring file) exclude :test #'string=)
                  (equalp (pathname-type file) "fasl")
                  (string= (file-namestring file) ".DS_Store"))
        (copy-file file (make-pathname :directory (pathname-directory to) :defaults file))))
    (dolist (directory (uiop:subdirectories from))
      (unless (member (name-of directory) exclude :test #'string=)
        (copy-directory directory (under to (name-of directory)) :exclude exclude)))
    to))

(defun copy-assets (manifest to)
  "Copy what the manifest says the app carries into the directory TO, each at the same place
relative to TO as to the manifest, which is where ALMIGHTY-BOLT:RESOURCE looks. Returns the paths
of the files, relative to TO, with slashes."
  (let ((copied '()))
    (labels ((one (path relative)
               (copy-file path (file-in to relative))
               (push relative copied))
             (tree (directory relative)
               (dolist (file (uiop:directory-files directory))
                 (unless (string= (file-namestring file) ".DS_Store")
                   (one file (format nil "~a~a" relative (file-namestring file)))))
               (dolist (child (uiop:subdirectories directory))
                 (tree child (format nil "~a~a/" relative (name-of child))))))
      (dolist (asset (manifest:value manifest :assets))
        (let* ((path (manifest:manifest-path manifest asset))
               (found (probe-file path)))
          (cond ((not found) (fail "The asset ~a is not there." asset))
                ((pathname-name found) (one found asset))
                (t (tree found (format nil "~a/" (string-right-trim "/" asset)))))))
      (sort copied #'string<))))

(defun delete-tree (directory)
  "Delete DIRECTORY, which has to be inside a build directory, and all in it."
  (let ((directory (directory-pathname directory)))
    (when (probe-file directory)
      (uiop:delete-directory-tree
       directory
       :validate (lambda (path)
                   (declare (ignore path))
                   (or (member "bundle" (pathname-directory directory) :test #'equal)
                       (env "BOLT_BUNDLE_OUT")))))))

(defun write-text (path string)
  (ensure-directories-exist path)
  (with-open-file (stream path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string string stream))
  path)

(defun write-octets (path octets)
  (ensure-directories-exist path)
  (with-open-file (stream path :direction :output :if-exists :supersede
                               :element-type '(unsigned-byte 8))
    (write-sequence octets stream))
  path)

(defun read-text (path)
  (uiop:read-file-string path :external-format :utf-8))

;;; --- XML ---

(defun xml-escape (string)
  (with-output-to-string (out)
    (loop :for char :across string
          :do (case char
                (#\& (write-string "&amp;" out))
                (#\< (write-string "&lt;" out))
                (#\> (write-string "&gt;" out))
                (#\" (write-string "&quot;" out))
                (t (write-char char out))))))

(defun plist-value (value stream indent)
  (let ((pad (make-string indent :initial-element #\Tab)))
    (cond ((stringp value) (format stream "~a<string>~a</string>~%" pad (xml-escape value)))
          ((integerp value) (format stream "~a<integer>~d</integer>~%" pad value))
          ((eq value t) (format stream "~a<true/>~%" pad))
          ((eq value :false) (format stream "~a<false/>~%" pad))
          ((and (consp value) (eq (first value) :dict))
           (format stream "~a<dict>~%" pad)
           (loop :for (key item) :in (rest value)
                 :do (format stream "~a~c<key>~a</key>~%" pad #\Tab (xml-escape key))
                     (plist-value item stream (1+ indent)))
           (format stream "~a</dict>~%" pad))
          ((and (consp value) (eq (first value) :array))
           (format stream "~a<array>~%" pad)
           (dolist (item (rest value))
             (plist-value item stream (1+ indent)))
           (format stream "~a</array>~%" pad))
          (t (error "~s has no place in a property list." value)))))

(defun plist-xml (value)
  "VALUE as an Apple property list: strings, integers, T, :FALSE, (:dict (key value) ...) and
(:array value ...)."
  (with-output-to-string (stream)
    (format stream "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
    (format stream "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" ~
                    \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">~%")
    (format stream "<plist version=\"1.0\">~%")
    (plist-value value stream 0)
    (format stream "</plist>~%")))
