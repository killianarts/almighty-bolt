(defpackage #:almighty-bolt-bench/compile-time
  (:use #:cl)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:results #:almighty-bolt-bench/results))
  (:export #:main))

(in-package #:almighty-bolt-bench/compile-time)

;;; How long the library takes to compile from nothing, and to compile again after a change to
;;; one file. Each measurement is a new sbcl process with an empty fasl cache
;;; (scripts/compile-time.lisp), so the library is timed apart from the apps. The files that the
;;; incremental steps touch are touched back to what they were:
;;; only their modification times change.

(defun run-once ()
  "The steps of one compile, as a list of (name . seconds)."
  (let* ((cache (namestring (merge-pathnames (format nil "almighty-bolt-compile-cache-~d/"
                                                     (get-universal-time))
                                             (uiop:temporary-directory))))
         (output (unwind-protect
                      ;; The new process has CACHE in its environment, which it inherits.
                      (progn (setf (uiop:getenv "CACHE") cache)
                             (uiop:run-program
                              (list (uiop:native-namestring sb-ext:*runtime-pathname*)
                                    "--core" (uiop:native-namestring sb-ext:*core-pathname*)
                                    "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit"
                                    "--load" "scripts/compile-time.lisp")
                              :output :string :error-output nil))
                   (uiop:delete-directory-tree (uiop:ensure-directory-pathname cache)
                                               :validate t :if-does-not-exist :ignore))))
    (loop :for line :in (uiop:split-string output :separator '(#\Newline))
          :when (eql 0 (search "step " line))
            :collect (let* ((words (uiop:split-string line :separator '(#\Space))))
                       (cons (second words) (let ((*read-default-float-format* 'double-float))
                                              (read-from-string (third words))))))))

(defun main ()
  (let* ((repetitions (results:environment-number "REPS" 3))
         (directory (uiop:ensure-directory-pathname (or (uiop:getenv "OUT") "results/")))
         (date (results:timestamp)) (source (results:source-state))
         (machine (results:machine-profile)))
    (progn
      (let ((runs (loop :repeat repetitions :collect (run-once))))
        (let* ((names (mapcar #'car (first runs)))
               (medians (loop :for name :in names
                              :collect (cons name (core:median
                                                   (mapcar (lambda (run) (cdr (assoc name run :test #'string=)))
                                                           runs))))))
          (format t "~&~{~a~^   ~}~%"
                  (mapcar (lambda (entry) (format nil "~a ~,2f s" (car entry) (cdr entry))) medians))
          (results:write-record
           directory
           (append (list :date date) source
                   (list :mode :compile :app :compile :script-name "compile-time" :machine machine
                         :repetitions repetitions :runs runs :medians medians))))))
    (format t "~&Records written to ~a~%" directory)))
