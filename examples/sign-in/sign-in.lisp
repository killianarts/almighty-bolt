(in-package #:almighty-bolt-examples/sign-in)

;;; The code that wires the views: what each widget shows and what a press does. What a view has
;;; that is not wired here (the heading, Remember me, Forgot?) is drawn as the view has it.

;;; The app's theme, as the theme designer writes Almighty's dark theme on black, white text and a white
;;; accent, a grey panel, and smaller corners.
(bolt:define-theme :flight-manual (:base :almighty-dark)
  :background "#000000"
  :text "#ffffff"
  :accent "#ffffff"
  :panel "#1e1e1e"
  :dim-text "#8f8f8f"
  :radius 4)

(defvar *recent-users* (list "ann" "bo" "cy")
  "Who signed in last, the latest first.")

(defun recent-users () *recent-users*)

(defun sign-in (name password)
  "Sign NAME in (anyone, with any PASSWORD, in an example), and put NAME first of the recent users."
  (declare (ignore password))
  (setf *recent-users* (cons (string-downcase name)
                             (remove (string-downcase name) *recent-users* :test #'string=))))

(defun make-login ()
  (bolt:session-let ((name "") (password "") (presses 0))
    (lambda ()
      (bolt:view login
        (text-field :name :value name)
        (text-field :password :value password)
        (button :sign-in
          :enabled (plusp (length name))
          :on-press (progn (incf presses) (sign-in name password)))
        (column :recent
          :contents (dolist (u (recent-users))
                      (bolt:button u :id u)))))))

(defun make-message (from words)
  (lambda ()
    (bolt:view message-row
      (label :from :text from)
      (label :words :text words))))
