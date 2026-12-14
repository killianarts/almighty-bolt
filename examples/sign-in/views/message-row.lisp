(in-package #:almighty-bolt-examples/sign-in)

(almighty-bolt:define-view message-row
  (:row :message (:gap 8)
   (:label :from (:text "Ann"))
   (:label :words (:text "Hello"))))
