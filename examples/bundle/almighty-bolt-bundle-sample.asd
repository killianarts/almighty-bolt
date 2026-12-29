(defsystem "almighty-bolt-bundle-sample"
  :version "1.0.0"
  :description "A small app that carries a picture and a font, for the bundler (bundle.sexp) to package"
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@almightylisp.com>"
  :license "MIT"
  :serial t
  :depends-on ("almighty-bolt" "almighty-bolt-almighty")
  :components ((:file "app")))
