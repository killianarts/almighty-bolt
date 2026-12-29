(defpackage #:almighty-bolt/bundle/core
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files))
  (:export #:sbcl
           #:sbcl-runtime
           #:sbcl-core
           #:sbcl-home
           #:sbcl-version
           #:find-sbcl
           #:source-registry
           #:dependency-directories
           #:save-core))

(in-package #:almighty-bolt/bundle/core)

;;; The core of a desktop app: a new SBCL, the one that ships, loads the app and saves itself. A core
;;; runs only in the runtime it was saved by, so the two are taken from one place: the SBCL that
;;; BOLT_SBCL names (the release build, scripts/build-sbcl-macos.sh), or else the one running this.

(defstruct (sbcl (:constructor make-sbcl (runtime core home)) (:copier nil))
  (runtime nil :read-only t)
  (core nil :read-only t)
  (home nil :read-only t))

(defun running-file (name)
  "NAME, which SBCL gives as a namestring in some versions and as a pathname in others."
  (if (pathnamep name) name (uiop:parse-native-namestring name)))

(defun find-sbcl ()
  (let ((given (files:env "BOLT_SBCL")))
    (if given
        (let* ((runtime (or (probe-file (uiop:parse-native-namestring given))
                            (files:fail "BOLT_SBCL names ~a, which is not there." given)))
               (beside (make-pathname :name "sbcl" :type "core" :defaults runtime))
               (installed (make-pathname
                           :directory (append (butlast (pathname-directory runtime)) '("lib" "sbcl"))
                           :name "sbcl" :type "core" :defaults runtime))
               (core (or (probe-file installed) (probe-file beside)
                         (files:fail "No sbcl.core for ~a: looked at ~a and ~a." given
                                     installed beside))))
          (make-sbcl runtime core
                     (make-pathname :name nil :type nil :version nil :defaults core)))
        (make-sbcl (running-file sb-ext:*runtime-pathname*)
                   (running-file sb-ext:*core-pathname*)
                   (uiop:pathname-directory-pathname (running-file sb-ext:*core-pathname*))))))

(defun sbcl-version (sbcl)
  (let ((output (files:capture (list (sbcl-runtime sbcl) "--core" (sbcl-core sbcl) "--version"))))
    (and output (string-trim '(#\Space #\Newline #\Return) output))))

(defun source-registry (manifest)
  "Where the systems of MANIFEST's app are looked for: beside the manifest first, then in the
directories it names, then in almighty-bolt's own."
  `(:source-registry
    (:exclude ".claude" ".git" "build" "node_modules")
    (:tree ,(files:native (manifest:manifest-directory manifest)))
    ,@(loop :for directory :in (manifest:value manifest :source-directories)
            :collect `(:tree ,(files:native (files:directory-pathname
                                             (manifest:manifest-path manifest directory)))))
    (:tree ,(files:native (files:bolt-directory)))
    :ignore-inherited-configuration))

(defun dependency-name (spec)
  "The system a DEPENDS-ON entry names, or NIL for one that names none of ours."
  (cond ((and (consp spec) (eq (first spec) :feature)) (dependency-name (third spec)))
        ((and (consp spec) (eq (first spec) :version)) (dependency-name (second spec)))
        ((consp spec) nil)
        (t (let ((name (string-downcase (string spec))))
             (unless (or (member name '("asdf" "uiop") :test #'string=)
                         (and (> (length name) 3) (string= "sb-" name :end2 3)))
               name)))))

(defun dependency-directories (systems)
  "The source directories of SYSTEMS and of all they depend on, on any platform: what has to be
copied for another machine to build the app. Each is (directory . names-of-the-systems-in-it)."
  (let ((seen (make-hash-table :test 'equal))
        (directories '()))
    (labels ((visit (name)
               (unless (gethash name seen)
                 (setf (gethash name seen) t)
                 (let ((system (asdf:find-system name nil)))
                   (when system
                     (let* ((directory (asdf:system-source-directory system))
                            (entry (and directory (assoc directory directories :test #'equal))))
                       (when directory
                         (if entry
                             (pushnew name (cdr entry) :test #'string=)
                             (push (list directory name) directories))))
                     (dolist (spec (append (asdf:system-defsystem-depends-on system)
                                           (asdf:system-depends-on system)))
                       (let ((dependency (dependency-name spec)))
                         (when dependency (visit dependency))))
                     ;; A system named a/b is defined in a's file.
                     (visit (asdf:primary-system-name name)))))))
      (mapc #'visit systems))
    (nreverse directories)))

(defun save-script (manifest core resources)
  "The program the shipping SBCL runs to save the app's core at CORE."
  (with-standard-io-syntax
    (let ((*print-readably* nil)
          (*print-pretty* t)
          (*package* (find-package :cl-user)))
      (format nil "(require :asdf)~%~
                   (asdf:initialize-source-registry (quote ~s))~%~
                   (asdf:load-system \"almighty-bolt/release\")~%~
                   (asdf:load-system ~s)~%~
                   (funcall (intern \"SAVE-RELEASE\" \"ALMIGHTY-BOLT/RELEASE/RELEASE\")~%~
                   ~{ ~s~})~%"
              (source-registry manifest)
              (manifest:value manifest :system)
              (list (files:native core)
                    :entry (manifest:value manifest :entry)
                    :name (manifest:value manifest :name)
                    :id (manifest:value manifest :id)
                    :version (manifest:value manifest :version)
                    :resources resources
                    :width (getf (manifest:value manifest :window) :width 800)
                    :height (getf (manifest:value manifest :window) :height 600))))))

(defun save-core (manifest core &key (resources "") (sbcl (find-sbcl)))
  "Save the core of MANIFEST's app at CORE, with the SBCL that will run it. RESOURCES is where the
app's files are put, relative to the directory of the core."
  (let ((script (make-pathname :name "save-core" :type "lisp" :defaults core))
        (heap (manifest:value manifest :heap)))
    (files:write-text script (save-script manifest core resources))
    (when (probe-file core)
      (delete-file core))
    (files:run (list (sbcl-runtime sbcl) "--core" (sbcl-core sbcl)
                     (and heap "--dynamic-space-size") (and heap (format nil "~dMB" heap))
                     "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit"
                     "--load" script)
               :environment (list (cons "SBCL_HOME" (files:native (sbcl-home sbcl)))))
    (unless (probe-file core)
      (files:fail "~a was not saved." (files:native core)))
    (delete-file script)
    core))
