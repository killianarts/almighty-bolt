;;;; The headless tests, as make test runs them, on any system SBCL runs on (macOS, and Windows,
;;;; which has no make): the project compiled from nothing without a warning
;;;; (scripts/compile-clean.lisp), the library with no design system (scripts/alone.lisp), each test
;;;; system in a Lisp of its own, and the Emacs side of the bridge if there is an emacs. Run it from the project's directory:
;;;;
;;;;   sbcl --noinform --non-interactive --no-sysinit --no-userinit --load scripts/test.lisp
;;;;
;;;; Each step's output is shown as it comes, and a summary at the end says which passed, failed or
;;;; were skipped. The Lisp exits with code 1 if any failed, and 0 if none did.

(require :asdf)

(defpackage #:almighty-bolt/scripts/test
  (:use #:cl))

(in-package #:almighty-bolt/scripts/test)

(defparameter *systems*
  '("almighty-bolt"
    "almighty-bolt-7guis/acceptance"
    "almighty-bolt-stress/acceptance"
    "almighty-bolt-theme-designer"
    "almighty-bolt-gui-designer")
  "The systems whose tests are run, in order, each in a Lisp of its own.")

(defun lisp (&rest arguments)
  "The command for an SBCL like this one (the same runtime and core, so that which sbcl is on the
PATH does not matter) with no init files, that runs ARGUMENTS and exits, and enters no debugger."
  (list* (namestring sb-ext:*runtime-pathname*)
         "--core" (namestring sb-ext:*core-pathname*)
         "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit"
         arguments))

(defun test-system-command (system)
  "The command that tests SYSTEM, with ASDF looking only in this tree (as the Makefile's REGISTRY)."
  (lisp "--eval" "(require :asdf)"
        "--eval" "(asdf:initialize-source-registry (list :source-registry (list :tree (uiop:getcwd)) :ignore-inherited-configuration))"
        "--eval" (format nil "(asdf:test-system ~s)" system)))

(defun on-path (name)
  "The program NAME (with .exe on Windows) in a directory on the PATH, or NIL."
  (let ((file (if (uiop:os-windows-p) (concatenate 'string name ".exe") name)))
    (loop :for directory :in (uiop:split-string (or (uiop:getenv "PATH") "")
                                                :separator (string (uiop:inter-directory-separator)))
          :for found := (and (plusp (length directory))
                             (probe-file (merge-pathnames file (uiop:ensure-directory-pathname directory))))
          :when found :return found)))

(defun run (command)
  "Run COMMAND, a list of the program and its arguments, with its output shown as it comes, and
return its exit code."
  (finish-output)
  (nth-value 2 (uiop:run-program command :output :interactive :error-output :interactive
                                         :ignore-error-status t)))

(defun steps ()
  "The steps, each a list of its name and either the command it runs or a string saying why it is
skipped."
  (append (list (list "compile-clean" (lisp "--load" "scripts/compile-clean.lisp"))
                (list "the library alone" (lisp "--load" "scripts/alone.lisp")))
          (loop :for system :in *systems*
                :collect (list system (test-system-command system)))
          (list (list "emacs"
                      (let ((emacs (on-path "emacs")))
                        (if emacs
                            (list (namestring emacs) "--batch" "-Q" "-L" "emacs"
                                  "-l" "emacs/almighty-bolt-tests.el" "-f" "ert-run-tests-batch-and-exit")
                            "there is no emacs on the PATH"))))))

(defun main ()
  (let ((results
          (loop :for (name command) :in (steps)
                :collect (if (stringp command)
                             (progn (format t "~&~%=== ~a: skipped, ~a~%" name command)
                                    (list name :skipped command))
                             (progn (format t "~&~%=== ~a~%" name)
                                    (let* ((start (get-internal-real-time))
                                           (code (run command))
                                           (seconds (/ (- (get-internal-real-time) start)
                                                       internal-time-units-per-second)))
                                      (list name (if (eql code 0) :passed :failed)
                                            (format nil "~,1f s~:[, exit code ~a~;~*~]"
                                                    seconds (eql code 0) code))))))))
    (format t "~&~%The tests:~%")
    (loop :for (name result detail) :in results
          :do (format t "  ~8a ~a (~a)~%" result name detail))
    (let ((failed (count :failed results :key #'second)))
      (format t "~&~:[All passed~;~:*~d failed~].~%" (and (plusp failed) failed))
      (finish-output)
      (uiop:quit (if (plusp failed) 1 0)))))

(main)
