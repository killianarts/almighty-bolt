;;;; The core's tests under ECL, which the mobile ports embed: make test-ecl, or, with an ecl that
;;;; is not on the PATH, make test-ecl ECL=/path/to/ecl. Run it from the project's directory:
;;;;
;;;;   ecl -norc -shell scripts/test-ecl.lisp
;;;;
;;;; These are the tests of almighty-bolt that need no text engine, renderer or window: the apps
;;;; and widgets with the tests' fake text context. The Lisp exits with code 1 if any failed.

(require :asdf)
(asdf:initialize-source-registry
 (list :source-registry (list :tree (uiop:getcwd)) :ignore-inherited-configuration))

(handler-case
    (progn ;; From nothing: ECL's ASDF can keep a file compiled against an older one, such as a
           ;; caller of an inline function that changed.
           (asdf:load-system "almighty-bolt/tests"
                             :force '("almighty-bolt" "almighty-bolt-almighty"
                                      "almighty-bolt/test-support" "almighty-bolt/tests"))
           (asdf:test-system "almighty-bolt")
           (format t "~&ECL tests passed.~%")
           (ext:quit 0))
  (error (condition)
    (format t "~&ECL tests failed: ~a~%" condition)
    (ext:quit 1)))
