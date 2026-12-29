;;;; The Bundle Assistant's window. From anywhere:
;;;;
;;;;   sbcl --script path/to/almighty-bolt/scripts/assistant.lisp [bundle.sexp]

(require :asdf)
(asdf:initialize-source-registry
 (list :source-registry
       (list :exclude ".claude" ".git" "build" "node_modules")
       (list :tree (uiop:pathname-parent-directory-pathname
                    (uiop:pathname-directory-pathname *load-truename*)))
       :ignore-inherited-configuration))

(let ((*load-verbose* nil)
      (*compile-verbose* nil))
  (handler-bind ((warning #'muffle-warning))
    (asdf:load-system "almighty-bolt-bundle-assistant")))

(uiop:symbol-call :almighty-bolt-bundle-assistant/app :run
                  (or (second sb-ext:*posix-argv*) "bundle.sexp"))
