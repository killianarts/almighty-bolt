;;;; The bundler's command line. From anywhere:
;;;;
;;;;   sbcl --script path/to/almighty-bolt/scripts/bundle.lisp COMMAND [bundle.sexp]
;;;;
;;;; almighty-bolt is the one this script is in; the app is found beside its bundle.sexp.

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
    (asdf:load-system "almighty-bolt/bundle")))

(uiop:quit (uiop:symbol-call :almighty-bolt/bundle/cli :main (rest sb-ext:*posix-argv*)))
