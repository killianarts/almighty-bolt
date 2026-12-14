(in-package #:almighty-bolt-examples/sign-in)

(almighty-bolt:define-view settings
  (:column :settings (:gap 8)
   (:switch :dark (:label "Dark"))
   (:switch :sounds (:label "Sounds"))))
