(in-package #:almighty-bolt-examples/sign-in)

(almighty-bolt:define-view login
  (:column :form (:gap 12)
   (:label :heading (:text "Sign in" :size 22))
   (:label :name-label (:text "Name"))
   (:text-field :name nil)
   (:label :password-label (:text "Password"))
   (:text-field :password nil)
   (:checkbox :remember (:label "Remember me"))
   (:row :actions (:gap 8)
    (:button :sign-in (:text "Sign in"))
    (:button :forgot (:text "Forgot?")))
   (:column :recent nil)))
