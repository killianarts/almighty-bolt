(require :asdf)
(asdf:initialize-source-registry
 (list :source-registry (list :tree (uiop:getcwd)) :ignore-inherited-configuration))
(asdf:load-system "almighty-bolt-snapshot")
(asdf:load-system "almighty-bolt-studio")

(defpackage #:almighty-bolt-scripts/studio-shots
  (:use #:cl)
  (:local-nicknames (#:snapshot #:almighty-bolt-snapshot/snapshot)
                    (#:s #:almighty-bolt/ui/semantics)
                    (#:app #:almighty-bolt/app)
                    (#:core #:almighty-bolt/internals)
                    (#:host #:almighty-bolt/host)
                    (#:studio #:almighty-bolt-studio)))

(in-package #:almighty-bolt-scripts/studio-shots)

;;;; The studio drawn off-screen in each of its modes, with the real renderer and text engine, to
;;;; compare with the prototype's frames (apps/studio/screenshots/) side by side. From the repository
;;;; root:
;;;;   make studio-shots OUT=/tmp/shots/
;;;; The files are OUT/<mode>-<appearance>.png (design-dark.png, ...), in the dark and the light, at
;;;; the prototype's size (1728 by 1117 points) and twice its scale. OUT is tmp/studio-shots/ if it
;;;; is not given.

(defparameter +modes+ '(:design :wire :debug :theme :agent)
  "The modes, in the order of the title bar's tabs.")

(defun press-node (host id &key role name)
  "Press the thing ID (or the one of ROLE called NAME) where the window's semantic tree says it is
(inside the canvas too), and draw the frames that follow."
  (destructuring-bind (x y w h)
      (s:node-bounds (first (apply #'s:find-nodes (core:accessibility-tree (host:host-app host))
                                   (if id (list :id id) (list :role role :name name)))))
    (let ((px (float (+ x (/ w 2)) 1d0)) (py (float (+ y (/ h 2)) 1d0)))
      (dolist (step '((:move nil 0) (:down 0 1) (:up 0 0)))
        (snapshot:deliver host (core:make-pointer-event :timestamp (core:now-ns) :kind (first step)
                                                        :x px :y py :button (second step)
                                                        :buttons (third step)))
        (snapshot:draw-frame host))
      (snapshot:draw-frame host 2))))

(defun shoot ()
  (let ((out (let ((given (uiop:getenv "OUT")))
               (if (plusp (length given)) given "tmp/studio-shots/")))
        (studio (app:make-app-instance 'studio:make-studio)))
    (ensure-directories-exist out)
    (snapshot:with-snapshot-host (host target studio :width 1728 :height 1117 :capacity 262144)
      (dolist (appearance '(:dark :light))
        (setf (core:context-appearance (host:host-context host)) appearance)
        (snapshot:draw-frame host 3)
        ;; The sign-in button selected, as the prototype's frames have it (a second press keeps it).
        (snapshot:click-control host :modes :fx (/ 1/2 (length +modes+)))
        ;; The app drawn light, as the prototype's frames draw it, whatever the studio is.
        (press-node host :canvas-theme)
        (press-node host nil :role :menu-item :name ":LIGHT")
        (press-node host :sign-in)
        (loop :for mode :in +modes+
              :for i :from 0
              :do (snapshot:click-control host :modes :fx (/ (+ i 1/2) (length +modes+)))
                  (snapshot:draw-frame host 2)
                  (snapshot:write-snapshot target (format nil "~a~(~a-~a~).png" out mode appearance)))))
    (format t "~&Wrote the studio's shots to ~a.~%" out)))

(shoot)
