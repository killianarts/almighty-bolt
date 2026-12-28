;;;; What the C harness is held against: the scripts run through the library's C entry points on this
;;;; Lisp, with the shell written in Lisp (t/support/), and what it saw written to a file.
;;;;
;;;;   sbcl --load native/test/reference.lisp --end-toplevel-options OUTPUT SCRIPT...

(require :asdf)
(asdf:initialize-source-registry
 (list :source-registry (list :tree (uiop:getcwd)) :ignore-inherited-configuration))
(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "almighty-bolt/test-support")
  (asdf:load-system "almighty-bolt/mobile-test-apps"))

(with-open-file (out (second sb-ext:*posix-argv*) :direction :output :if-exists :supersede
                                                  :external-format :utf-8)
  (dolist (script (cddr sb-ext:*posix-argv*))
    (uiop:symbol-call :almighty-bolt/test-support/mobile-driver :run-script script out)))
(uiop:quit 0)
