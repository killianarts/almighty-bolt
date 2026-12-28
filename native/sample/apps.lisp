(defpackage #:almighty-bolt-mobile-sample/apps
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:api #:almighty-bolt/mobile/c-api)
                    (#:counter #:almighty-bolt-examples/counter)
                    (#:todo #:almighty-bolt-examples/todo)
                    (#:gallery #:almighty-bolt-examples/gallery)
                    (#:registry #:almighty-bolt-7guis/common/registry)))

(in-package #:almighty-bolt-mobile-sample/apps)

;;; The apps of the phone samples: the examples and the 7GUIs tasks, as they are on a desktop, kept
;;; clear of the status bar, the home indicator and the keyboard, and one with somewhere to go back
;;; from.

(defun in-safe-area (constructor)
  (lambda ()
    (let ((view (funcall constructor)))
      (lambda ()
        (bolt:safe-area ()
          (funcall view))))))

(defun make-places ()
  "A list of places, each on a screen of its own, which back leaves. Back is asked for only there,
so that on the list it stays the system's."
  (bolt:session-let ((place nil))
    (lambda ()
      (bolt:padding (:all 24)
        (bolt:column (:gap 12)
          (cond (place
                 (bolt:label place :id :title)
                 (bolt:label "Go back for the list." :id :hint)
                 (when (bolt:back-pressed)
                   (setf place nil)))
                (t
                 (bolt:label "Places" :id :title)
                 (dolist (name '("Harbor" "Orchard"))
                   (when (bolt:button name :id name)
                     (setf place name))))))))))

(api:register-app "places" (in-safe-area 'make-places))
(api:register-app "counter" (in-safe-area 'counter:make-counter))
(api:register-app "todo" (in-safe-area 'todo:make-todo))
(api:register-app "gallery" (in-safe-area 'gallery:make-gallery))

(dolist (app (registry:all-apps))
  (api:register-app (format nil "7guis-~(~a~)" (registry:app-task app))
                    (in-safe-area (registry:app-constructor app))))
