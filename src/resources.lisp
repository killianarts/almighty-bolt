(defpackage #:almighty-bolt/resources
  (:use #:cl)
  (:export #:resource
           #:resource-directory
           #:resources-from
           #:missing-resource
           #:missing-resource-path
           #:missing-resource-directory
           #:release-resource-directory
           #:set-release-resource-directory
           #:set-development-resource-directory))

(in-package #:almighty-bolt/resources)

;;; The files an app carries: pictures, fonts, sounds. An app names them relative to its own
;;; directory ("assets/logo.png"), and RESOURCE makes of that a pathname that can be opened. While the
;;; app is developed the directory is the one its sources are in (RESOURCES-FROM); in a delivered app
;;; it is the one the bundle put them in, which is set when the app starts and wins over the other.
;;; The files keep their places relative to it, so the same name finds them both times.
;;;
;;; A phone is no different: iOS keeps the files in the app's own directory, and on Android, where
;;; they are inside the package's zip, the shell unpacks them before the Lisp is asked for them
;;; (bolt_set_resource_directory in native/include/bolt_mobile.h).

(defvar *release-directory* nil "Where a delivered app's files are, or NIL while it is developed.")

(defvar *development-directory* nil "Where the files are while the app is developed.")

(define-condition missing-resource (error)
  ((path :initarg :path :reader missing-resource-path)
   (directory :initarg :directory :reader missing-resource-directory))
  (:report (lambda (condition stream)
             (if (missing-resource-directory condition)
                 (format stream "There is no resource ~s in ~a."
                         (missing-resource-path condition)
                         (namestring (missing-resource-directory condition)))
                 (format stream "~s cannot be looked for: nothing says where the app's resources ~
                                 are. Put (almighty-bolt:resources-from) in a source file of the ~
                                 app, or set (almighty-bolt:resource-directory)."
                         (missing-resource-path condition))))))

(defun as-directory (path)
  "PATH (a string or a pathname) as the pathname of a directory, whether or not it ends in a slash."
  (let ((path (pathname path)))
    (if (or (pathname-name path) (pathname-type path))
        (make-pathname :directory (append (or (pathname-directory path) '(:relative))
                                          (list (file-namestring path)))
                       :name nil :type nil :version nil :defaults path)
        path)))

(defun resource-directory ()
  "The directory RESOURCE looks in, or NIL if nothing has said."
  (or *release-directory* *development-directory*))

(defun (setf resource-directory) (directory)
  "Say where the app's resources are while it is developed. A delivered app's are where its bundle
put them, whatever is set here."
  (setf *development-directory* (and directory (as-directory directory)))
  directory)

(defun release-resource-directory ()
  *release-directory*)

(defun set-release-resource-directory (directory)
  "For what starts a delivered app: the DIRECTORY the bundle put the resources in."
  (setf *release-directory* (and directory (as-directory directory))))

(defun set-development-resource-directory (source relative)
  "What RESOURCES-FROM expands into: SOURCE is the namestring of the file the form is in, and
RELATIVE leads from that file's directory to the one the resources are named from."
  (when source
    (let ((directory (make-pathname :name nil :type nil :version nil :defaults (pathname source))))
      (setf *development-directory*
            (if (zerop (length relative))
                directory
                (merge-pathnames (as-directory relative) directory))))))

(defmacro resources-from (&optional (relative ""))
  "Say, in a source file of an app, that its resources are named from the directory that file is
in, or from RELATIVE to it (\"../\" for the directory above). It has its effect while the app is
developed; a delivered app has its resources where the bundle put them."
  `(set-development-resource-directory
    ,(let ((source (or *compile-file-truename* *load-truename*)))
       (and source (namestring source)))
    ,relative))

(defun split (string char)
  (loop :for start := 0 :then (1+ end)
        :for end := (position char string :start start)
        :collect (subseq string start end)
        :while end))

(defun relative-pathname (path directory)
  "PATH, names with slashes between them, under DIRECTORY. The names are taken as they are: a * or
a ? in one is no wildcard."
  (check-type path string)
  (let ((parts (split path #\/)))
    (when (or (zerop (length path))
              (char= (char path 0) #\/)
              (find #\\ path)
              (member ".." parts :test #'string=))
      (error "~s is not the name of a resource: it has to be a relative path, with slashes, that ~
              stays inside the app's resources." path))
    (let* ((parts (remove "." (remove "" parts :test #'string=) :test #'string=))
           (name (car (last parts)))
           (dot (and name (position #\. name :from-end t))))
      (make-pathname :directory (append (pathname-directory directory) (butlast parts))
                     :name (if (and dot (plusp dot)) (subseq name 0 dot) name)
                     :type (and dot (plusp dot) (subseq name (1+ dot)))
                     :version nil
                     :defaults directory))))

(defun resource (path)
  "The pathname of the app's file PATH, such as \"assets/logo.png\": relative to the app's
directory, with slashes. It is an error (MISSING-RESOURCE) if there is no such file.

It is a file that can be opened, so it is what LOAD-IMAGE and LOAD-FONT-FILE are given. Call it
when the app runs (in its constructor), not at top level: what a top-level form finds is where
the file was on the machine that built the app."
  (let ((directory (resource-directory)))
    (unless directory
      (error 'missing-resource :path path :directory nil))
    (let ((pathname (relative-pathname path directory)))
      (unless (probe-file pathname)
        (error 'missing-resource :path path :directory directory))
      pathname)))
