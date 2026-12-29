(defsystem "almighty-bolt-examples"
  :version "0.6.0"
  :description "Small apps that use almighty-bolt through its public package and nothing else"
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@almightylisp.com>"
  :license "MIT"
  :serial t
  :depends-on ("almighty-bolt" "almighty-bolt-almighty")
  :components ((:file "counter")
               (:file "todo")
               (:file "gallery")))

(defsystem "almighty-bolt-examples/sign-in"
  :description "A sign-in form made as the studio makes an app: views drawn in the GUI designer, and the code that wires them"
  :depends-on ("almighty-bolt" "almighty-bolt-almighty")
  :pathname "sign-in"
  :serial t
  :components ((:file "package")
               (:file "views/login")
               (:file "views/message-row")
               (:file "views/settings")
               (:file "sign-in")))
