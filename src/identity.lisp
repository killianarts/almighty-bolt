(defpackage #:almighty-bolt/identity
  (:use #:cl)
  (:export #:app-name
           #:app-id))

(in-package #:almighty-bolt/identity)

;;; Who the app is, to the system: what its menu bar calls it, and the id by which a Linux desktop
;;; and the Windows taskbar match its windows to its icon. A delivered app has both from its bundle
;;; (almighty-bolt/release sets them before it opens the first window); while developing they are
;;; unset, unless the app sets them, and the platforms use what they would have used anyway.

(defvar *name* nil)

(defvar *id* nil)

(defun app-name ()
  "The app's name as people see it (in the menu bar of a Mac), or NIL if it has not been set."
  *name*)

(defun (setf app-name) (name)
  (check-type name (or null string))
  (setf *name* name))

(defun app-id ()
  "The app's reverse-DNS identifier, such as \"org.example.notes\", or NIL if it has not been set.
On Linux it is the Wayland app id of its windows, which has to match the name of its .desktop file;
on Windows it is what the taskbar groups its windows by."
  *id*)

(defun (setf app-id) (id)
  (check-type id (or null string))
  (setf *id* id))
