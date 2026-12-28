(defpackage #:almighty-bolt-ios-sample/apps
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:api #:almighty-bolt/mobile/c-api)
                    (#:counter #:almighty-bolt-examples/counter)
                    (#:todo #:almighty-bolt-examples/todo)
                    (#:gallery #:almighty-bolt-examples/gallery)
                    (#:registry #:almighty-bolt-7guis/common/registry)))

(in-package #:almighty-bolt-ios-sample/apps)

;;; The apps of the iOS sample: the examples and the 7GUIs tasks, as they are on a desktop, kept
;;; clear of the status bar, the home indicator and the keyboard.

(defun in-safe-area (constructor)
  (lambda ()
    (let ((view (funcall constructor)))
      (lambda ()
        (bolt:safe-area ()
          (funcall view))))))

(api:register-app "counter" (in-safe-area 'counter:make-counter))
(api:register-app "todo" (in-safe-area 'todo:make-todo))
(api:register-app "gallery" (in-safe-area 'gallery:make-gallery))

(dolist (app (registry:all-apps))
  (api:register-app (format nil "7guis-~(~a~)" (registry:app-task app))
                    (in-safe-area (registry:app-constructor app))))
