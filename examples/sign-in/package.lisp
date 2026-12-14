(defpackage #:almighty-bolt-examples/sign-in
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt))
  (:export #:make-login))

;;;; An app made as the studio makes one: its views, drawn in the GUI designer and saved as
;;;; define-view files (views/), and the code that wires them (sign-in.lisp). The views' files are
;;;; in this package too, as the designer writes them, so this file is the package of all of them.
