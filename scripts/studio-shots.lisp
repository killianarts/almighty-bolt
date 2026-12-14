(require :asdf)
(asdf:initialize-source-registry
 (list :source-registry (list :tree (uiop:getcwd)) :ignore-inherited-configuration))
(asdf:load-system "almighty-bolt-snapshot")
(asdf:load-system "almighty-bolt-studio")
(asdf:load-system "almighty-bolt-examples/sign-in")

(defpackage #:almighty-bolt-scripts/studio-shots
  (:use #:cl)
  (:local-nicknames (#:snapshot #:almighty-bolt-snapshot/snapshot)
                    (#:s #:almighty-bolt/ui/semantics)
                    (#:m #:almighty-bolt/machine)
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
;;;; is not given. The studio has the sign-in example open, as the frames have their app: its view
;;;; login, live, and the app running on the canvas, with a name typed and Sign In pressed twice.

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

(defun open-example (host)
  "Open the sign-in example in the studio, as a person would: the view login (in Wire's views), and
the app made by MAKE-LOGIN on the canvas, run, with a name typed and Sign In pressed twice; its
theme, :flight-manual, picked in Theme; then back to Design, which picks."
  (let ((session (m:make-session :app (lambda () (host:host-app host))
                                 :deliver (lambda (event)
                                            (snapshot:deliver host event)
                                            (snapshot:draw-frame host))
                                 :settle (lambda () (snapshot:draw-frame host 4))
                                 :on-main #'funcall)))
    (m:set-value session "WIRE" :id :modes)
    (m:click session :id (list :view-row (find-symbol "LOGIN" "ALMIGHTY-BOLT-EXAMPLES/SIGN-IN")))
    (m:set-value session "DESIGN" :id :modes)
    (m:set-value session "almighty-bolt-examples/sign-in:make-login" :id :app-name)
    (m:set-value session "RUN" :id :canvas-mode)
    (snapshot:draw-frame host 2)
    (m:set-value session "Ann" :id :name :role :text-field)
    (m:set-value session "password" :id :password :role :text-field)
    (dotimes (i 2) (m:click session :id :sign-in :role :button))
    (m:set-value session "DESIGN" :id :canvas-mode)
    ;; The app's theme, from Theme's bar of themes, to work on.
    (m:set-value session "THEME" :id :modes)
    (m:set-value session ":FLIGHT-MANUAL" :id :themes)
    (m:set-value session "DESIGN" :id :modes)
    (snapshot:draw-frame host 2)))

(defun shoot ()
  (let ((out (let ((given (uiop:getenv "OUT")))
               (if (plusp (length given)) given "tmp/studio-shots/")))
        (studio (app:make-app-instance 'studio:make-studio)))
    (ensure-directories-exist out)
    (snapshot:with-snapshot-host (host target studio :width 1728 :height 1117 :capacity 262144)
      (snapshot:draw-frame host 3)
      (open-example host)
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
