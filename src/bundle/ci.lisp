(defpackage #:almighty-bolt/bundle/ci
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files))
  (:export #:build))

(in-package #:almighty-bolt/bundle/ci)

;;; A GitHub Actions workflow that bundles the app for every system from a version tag. It is
;;; written once, into the app's repository (ci-template.yml is what it is written from), and is the
;;; app's from then on: it has secrets to name and jobs to drop, so it is never written over.

(defun repository (directory)
  "The top of the Git checkout that DIRECTORY is in, or NIL."
  (loop :for here := directory :then parent
        :for parent := (uiop:pathname-parent-directory-pathname here)
        :when (or (uiop:directory-exists-p (files:under here ".git"))
                  (uiop:file-exists-p (files:file-in here ".git")))
          :return here
        :until (equal parent here)))

(defun yaml-text (string)
  "STRING as the inside of a double-quoted YAML string."
  (with-output-to-string (out)
    (loop :for char :across string
          :do (when (member char '(#\\ #\"))
                (write-char #\\ out))
              (write-char char out))))

(defun replace-all (text old new)
  (with-output-to-string (out)
    (loop :for start := 0 :then (+ found (length old))
          :for found := (search old text :start2 start)
          :do (write-string text out :start start :end found)
          :while found
          :do (write-string new out))))

(defun build (manifest)
  "Write .github/workflows/bundle.yml for MANIFEST's app at the top of its repository, or beside
the bundle.sexp if it is in none."
  (let* ((file (truename (manifest:manifest-file manifest)))
         (beside (uiop:pathname-directory-pathname file))
         (root (or (repository beside) beside))
         (workflow (files:file-in (files:under root ".github" "workflows") "bundle.yml"))
         (relative (substitute #\/ #\\ (files:native (uiop:enough-pathname file root))))
         (template (files:read-text
                    (files:file-in (files:under (files:bolt-directory) "src" "bundle")
                                   "ci-template.yml"))))
    (when (probe-file workflow)
      (files:fail "~a is there already, and is yours: move it away to have it written again."
                  (files:native workflow)))
    (files:write-text workflow
                      (replace-all (replace-all template "@NAME@" (manifest:value manifest :name))
                                   "app/@MANIFEST@"
                                   (yaml-text (format nil "app/~a" relative))))
    (files:say "Wrote ~a~%It runs on a tag such as v~a. The secrets it can use are named in it."
               (files:native workflow) (manifest:value manifest :version))
    workflow))
