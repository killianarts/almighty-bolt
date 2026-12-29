(defsystem "almighty-bolt-bundle-assistant"
  :version "0.6.0"
  :description "A window over the bundler: edit bundle.sexp, check it, build and launch (scripts/assistant.lisp)"
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@almightylisp.com>"
  :license "MIT"
  :serial t
  :depends-on ("almighty-bolt" "almighty-bolt/bundle" "almighty-bolt-almighty")
  :components ((:file "document")
               (:file "actions")
               (:file "pictures")
               (:file "app")))
