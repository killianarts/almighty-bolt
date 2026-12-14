(defpackage #:almighty-bolt-studio/t/studio
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:core #:almighty-bolt/internals)
                    (#:app #:almighty-bolt/app)
                    (#:m #:almighty-bolt/machine)
                    (#:s #:almighty-bolt/ui/semantics)
                    (#:fake #:almighty-bolt/test-support/fake-context)
                    (#:studio #:almighty-bolt-studio)
                    (#:emacs #:almighty-bolt/emacs)
                    (#:views #:almighty-bolt/ui/views)
                    #+darwin (#:objc #:almighty-bolt/platform/macos/objc)
                    (#:host #:almighty-bolt/host)
                    #+darwin (#:macos-host #:almighty-bolt/platform/macos/host)
                    #+darwin (#:device #:almighty-bolt/render/metal/device)
                    #+darwin (#:target #:almighty-bolt/render/metal/target)))

(in-package #:almighty-bolt-studio/t/studio)

;;; The studio worked as a person works it, through the machine interface, in a context with no
;;; window: both designers in one window, each kept while the other is shown.

(defstruct (screen (:constructor %make-screen (app context list kept)))
  app context list
  ;; What the studio's SESSION-LETs keep, so that it can be made again as a reload makes it.
  kept)

(defun draw (screen)
  (core:settle-frame (screen-app screen) (screen-context screen) (screen-list screen)))

(defun open-studio ()
  "The studio and a machine session on it."
  (let* ((kept (core:make-kept-state))
         (instance (core:with-kept-state (kept)
                     (app:make-app-instance 'studio:make-studio)))
         (screen (%make-screen instance (fake:make-fake-context :width 1728f0 :height 3000f0)
                               (core:make-display-list :capacity 65536) kept)))
    (draw screen)
    (values screen
            (m:make-session :app (lambda () (screen-app screen))
                            :deliver (lambda (event)
                                       (core:handle-event (screen-app screen) event)
                                       (draw screen))
                            :settle (lambda () (dotimes (i 4) (draw screen)))
                            :on-main #'funcall))))

(defun shown-p (session id &optional within)
  "True if the screen has the thing ID (inside WITHIN): FIND-NODE says when it has not."
  (and (ignore-errors (if within
                          (m:find-node session :id id :within within)
                          (m:find-node session :id id)))
       t))

(defun menu-titles (screen)
  (let ((menus (core:app-menus (screen-app screen))))
    (loop :for i :from 0 :below (length menus) :by 2
          :collect (aref menus i))))

(defun color-at (screen x y)
  "The colour of the last rectangle on SCREEN's display list that covers the point X, Y and is drawn
inside every clip it is in."
  (let ((list (screen-list screen)) (clips '()) (color nil))
    (flet ((over (index)
             (let ((left (core:display-list-x list index)) (top (core:display-list-y list index)))
               (and (<= left x) (< x (+ left (core:display-list-width list index)))
                    (<= top y) (< y (+ top (core:display-list-height list index)))))))
      (dotimes (index (core:display-list-count list) color)
        (let ((kind (core:display-list-kind list index)))
          (cond ((= kind core:+command-clip+) (push index clips))
                ((= kind core:+command-unclip+) (pop clips))
                ((and (or (= kind core:+command-rect+) (= kind core:+command-rounded-rect+))
                      (over index) (every #'over clips))
                 (setf color (core:display-list-color list index)))))))))

(defun middle-color (screen session id within)
  "The colour drawn at the middle of the thing ID inside WITHIN."
  (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id id :within within))
    (color-at screen (+ x (/ w 2)) (+ y (/ h 2)))))

(define-test the-studio-is-in-its-own-theme-and-what-it-designs-in-the-windows ()
  (multiple-value-bind (screen session) (open-studio)
    (m:click session :id :add-button :within :left)
    (flet ((check (appearance background panel)
             (setf (core:context-appearance (screen-context screen)) appearance)
             (draw screen)
             ;; The title bar is white, or black in the dark, and so are the panes under it.
             (assert-eql (bolt:parse-color background) (color-at screen 1 1) appearance)
             (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id :left))
               (declare (ignore w h))
               (assert-eql (bolt:parse-color background) (color-at screen (+ x 1) (+ y 1))
                           appearance))
             ;; Round the app's window, the studio's backdrop, a step off it, whatever the
             ;; window's theme; and under the window, what the canvas is.
             (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id :canvas-backdrop))
               (declare (ignore w h))
               (assert-eql (bolt:parse-color panel) (color-at screen (+ x 5) (+ y 5)) appearance))
             (assert-true (search "DRAWN BY THE LIBRARY"
                                  (s:node-name (m:find-node session :id :canvas-caption-words))))
             ;; The button on the canvas is as the app would draw it, in the window's theme, and
             ;; not in the studio's black or white.
             (assert-eql (bolt:theme-setting (bolt:find-theme appearance) :button)
                         (middle-color screen session :button-1 :canvas)
                         appearance)))
      (check :light "#ffffff" "#f2f2f2")
      (check :dark "#000000" "#1e1e1e"))))

(define-test the-app-in-the-app-pane-is-in-the-windows-theme-not-the-studios ()
  (multiple-value-bind (screen session) (open-studio)
    (m:click session :id :canvas-pane)
    (m:set-value session "almighty-bolt-studio/t/studio:make-tiny" :id :app-name)
    (dolist (appearance '(:light :dark))
      (setf (core:context-appearance (screen-context screen)) appearance)
      (dotimes (i 3) (draw screen))
      (multiple-value-bind (px py) (core:lookup-target (screen-app screen) :running)
        (multiple-value-bind (x y w h) (core:lookup-target studio:*running* :plus)
          (assert-eql (bolt:theme-setting (bolt:find-theme appearance) :button)
                      (color-at screen (+ px x (/ w 2)) (+ py y (/ h 2)))
                      appearance))))))

(define-test the-studios-theme-is-the-prototypes ()
  ;; What was imported from the prototype's design system: its greys, the line between parts, what
  ;; is well, its corners and its fonts, which are the system's own.
  (let ((light (bolt:find-theme :studio-light))
        (dark (bolt:find-theme :studio-dark)))
    (assert-eql (bolt:parse-color "#f2f2f2") (bolt:theme-setting light :panel))
    (assert-eql (bolt:parse-color "#1e1e1e") (bolt:theme-setting dark :panel))
    (assert-eql (bolt:parse-color "#000000") (bolt:theme-setting light :row-selected))
    (assert-eql 4f0 (float (bolt:theme-setting light :radius) 1f0))
    (assert-equal "System" (bolt:theme-setting light :font-name))
    (assert-equal "System Mono" (first (bolt:theme-setting dark :code-font))))
  ;; The colours of the chrome a theme has no setting for, light or dark as the window is.
  (flet ((tool (appearance name)
           (let ((app (app:make-app-instance
                       (lambda ()
                         (lambda ()
                           (bolt:label (almighty-bolt-studio/theme:tool-color name) :id :color)))))
                 (context (fake:make-fake-context :width 200f0 :height 100f0))
                 (said nil))
             (setf (core:context-appearance context) appearance)
             (core:settle-frame app context (core:make-display-list :capacity 256))
             (s:walk-nodes (lambda (node)
                             (when (eq (s:node-id node) :color)
                               (setf said (s:node-name node))))
                           (core:accessibility-tree app))
             said)))
    (assert-equal "#e4e4e4" (tool :light :line))
    (assert-equal "#2b2b2b" (tool :dark :line))
    (assert-equal "#3dd68c" (tool :light :ok))))

(define-test the-designers-parts-are-panes-each-kept-while-it-is-hidden ()
  (multiple-value-bind (screen session) (open-studio)
    ;; The GUI designer's parts, its toolbar and its File menu; the theme's settings behind a tab.
    (assert-true (shown-p session :canvas :canvas-part))
    (assert-true (shown-p session :wiring :options-part))
    (assert-false (shown-p session :theme-part))
    (assert-equal '("File") (menu-titles screen))
    (m:click session :id :add-button :within :left)
    (assert-true (shown-p session :button-1 :canvas))
    ;; The theme's settings in place of the options; the canvas is still there.
    (m:click session :id :theme-pane)
    (assert-true (shown-p session :settings :theme-part))
    (assert-false (shown-p session :options-part))
    (assert-true (shown-p session :button-1 :canvas))
    (m:set-value session "studio-test" :id :name :within :settings)
    (assert-true (search ":studio-test" (s:node-value (m:find-node session :id :source))))
    ;; The preview, behind the canvas's tab, is in the theme being made.
    (m:click session :id :preview-pane)
    (assert-true (shown-p session :preview-back :preview-part))
    ;; Back and forth: each is as it was left.
    (m:click session :id :options-pane)
    (m:click session :id :theme-pane)
    (assert-equal "studio-test" (s:node-value (m:find-node session :id :name :within :settings)))))

(defun press-keys (screen key &rest modifiers)
  "KEY pressed with MODIFIERS (:shortcut, :shift), and the frames after it."
  (core:handle-event (screen-app screen)
                     (core:make-key-event :timestamp 0 :kind :down :logical-key key
                                          :modifiers (logior (if (member :shortcut modifiers)
                                                                 core:+modifier-shortcut+ 0)
                                                             (if (member :shift modifiers)
                                                                 core:+modifier-shift+ 0))))
  (dotimes (i 3) (draw screen)))

(defun pointer (screen kind x y &optional (modifiers 0))
  (core:handle-event (screen-app screen)
                     (core:make-pointer-event :timestamp 0 :kind kind :x (float x 1d0)
                                              :y (float y 1d0) :button 0
                                              :buttons (if (eq kind :up) 0 1)
                                              :click-count (if (eq kind :move) 0 1)
                                              :modifiers modifiers))
  (draw screen))

(define-test command-z-undoes-in-the-designer-last-used ()
  (multiple-value-bind (screen session) (open-studio)
    (flet ((source () (s:node-value (m:find-node session :id :source))))
      ;; A change in each; the theme's last, by a slider (a text field would undo its own typing).
      (m:click session :id :add-button :within :left)
      (m:click session :id :theme-pane)
      (m:set-value session 140 :id :accent-hue :within :settings)
      (assert-true (search ":accent" (source)))
      (assert-true (shown-p session :button-1 :canvas))
      ;; Command-Z goes to the theme designer, used last: the view keeps its button.
      (press-keys screen #\z :shortcut)
      (assert-false (search ":accent" (source)))
      (assert-true (shown-p session :button-1 :canvas))
      ;; Pressed in the GUI designer, Command-Z is its own.
      (m:set-value session 140 :id :accent-hue :within :settings)
      (m:click session :id :canvas)
      (press-keys screen #\z :shortcut)
      (assert-false (shown-p session :button-1 :canvas))
      (assert-true (search ":accent" (source))))))

;; An app for the studio to run.
(defun make-tiny ()
  (bolt:session-let ((count 0))
    (lambda ()
      (bolt:column (:id :tiny :gap 8)
        (when (bolt:button "Add one" :id :plus) (incf count))
        (bolt:label (format nil "Count ~d" count) :id :count)))))

(define-test the-app-runs-in-a-pane-and-the-inspector-beside-it-works-it ()
  (multiple-value-bind (screen session) (open-studio)
    (flet ((count-shown ()
             (s:node-name (first (s:find-nodes (core:accessibility-tree studio:*running*) :id :count))))
           (press-plus ()
             (multiple-value-bind (px py) (core:lookup-target (screen-app screen) :running)
               (multiple-value-bind (x y w h) (core:lookup-target studio:*running* :plus)
                 (let ((x (+ px x (/ w 2))) (y (+ py y (/ h 2))))
                   (pointer screen :move x y)
                   (pointer screen :down x y)
                   (pointer screen :up x y)
                   (dotimes (i 3) (draw screen)))))))
      ;; With no app, the canvas has the view drawn alone.
      (m:click session :id :canvas-pane)
      (assert-false studio:*running*)
      (assert-true (shown-p session :canvas))
      (m:set-value session "almighty-bolt-studio/t/studio:make-tiny" :id :app-name)
      (m:set-value session "RUN" :id :canvas-mode)
      (assert-true studio:*running*)
      (press-plus)
      (assert-equal "Count 1" (count-shown))
      ;; The inspector, beside it, picks its button and presses it.
      (m:click session :id :inspect-pane)
      (m:click session :id :inspector-pick)
      (press-plus)
      (assert-equal "Count 1" (count-shown))
      (assert-equal "Kind: button" (s:node-name (m:find-node session :id (list :inspector-fact 0))))
      (m:click session :id :inspector-press)
      (dotimes (i 3) (draw screen))
      (assert-equal "Count 2" (count-shown)))))

;;; --- the running app edited in the studio ---

;; A view, and an app that draws it with its count wired in.
(bolt:define-view tiny-view
  (:column :tiny-page (:gap 8)
   (:button :plus (:text "Add one"))
   (:label :count (:text "Count"))))

(defparameter *tiny-view* (almighty-bolt/ui/views:find-view 'tiny-view)
  "The view as this file defines it, put back after a test edits it.")

(defun make-viewed ()
  (bolt:session-let ((count 0))
    (lambda ()
      (bolt:view tiny-view
        (button :plus :on-press (incf count))
        (label :count :text (format nil "Count ~d" count))))))

(defun selected-what (session)
  "What the inspector says is selected: its kind and its id, as \"BUTTON :PLUS\"."
  (format nil "~a ~a" (s:node-name (m:find-node session :id :selected-what))
          (s:node-name (m:find-node session :id :selected-id))))

(define-test a-widget-picked-in-the-running-app-is-edited-in-its-view-and-the-app-changes ()
  (multiple-value-bind (screen session) (open-studio)
    (labels ((inner (id)
               (first (s:find-nodes (core:accessibility-tree studio:*running*) :id id)))
             (press-plus ()
               (multiple-value-bind (px py) (core:lookup-target (screen-app screen) :running)
                 (multiple-value-bind (x y w h) (core:lookup-target studio:*running* :plus)
                   (let ((x (+ px x (/ w 2))) (y (+ py y (/ h 2))))
                     (pointer screen :move x y)
                     (pointer screen :down x y)
                     (pointer screen :up x y)
                     (dotimes (i 3) (draw screen))))))
             (facts ()
               (loop :for i :from 0
                     :for node = (ignore-errors (m:find-node session :id (list :inspector-fact i)))
                     :while node :collect (s:node-name node))))
      (unwind-protect
           (progn
             (m:click session :id :canvas-pane)
             (m:set-value session "almighty-bolt-studio/t/studio:make-viewed" :id :app-name)
             (m:set-value session "RUN" :id :canvas-mode)
             (press-plus)
             (assert-equal "Count 1" (s:node-name (inner :count)))
             ;; Picked in the running app: the inspector says which view drew it, and what of it the
             ;; code gives.
             (m:click session :id :inspect-pane)
             (m:click session :id :inspector-pick)
             (press-plus)
             (assert-true (member "View: almighty-bolt-studio/t/studio::tiny-view, its :plus"
                                  (facts) :test #'string=)
                          (facts))
             (assert-true (member "Given by the code: :on-press" (facts) :test #'string=) (facts))
             ;; Edit in the View: the canvas and the options, the view open in them, live, with
             ;; the button selected.
             (m:click session :id :inspector-edit-view)
             (dotimes (i 2) (draw screen))
             ;; On the canvas, the running app, where what is edited shows.
             (assert-true (shown-p session :running))
             (assert-equal "BUTTON :PLUS"
                           (selected-what session))
             ;; Its words changed there: the running app changes as they are typed, and keeps its
             ;; count.
             (m:set-value session "Add two" :id :option-text)
             (dotimes (i 2) (draw screen))
             (assert-equal "Add two" (s:node-name (inner :plus)))
             (assert-equal "Count 1" (s:node-name (inner :count)))
             ;; Undone in the designer: the running app is as it was.
             (press-keys screen #\z :shortcut)
             (assert-equal "Add one" (s:node-name (inner :plus))))
        (almighty-bolt/ui/views:set-view 'tiny-view *tiny-view*)))))

;;; --- the bridge to Emacs, as the studio uses it ---

(defun emacs-there ()
  "Be Emacs, asking for requests: then it is there to be asked. What is queued is dropped."
  (loop :while (emacs:next-request 0)))

(defun emacs-gone ()
  (setf emacs::*last-asked* nil
        emacs::*requests* '()))

(defun requests ()
  "What the studio asked Emacs to do since this was last asked, oldest first."
  (loop :for request = (emacs:next-request 0) :while request :collect request))

(defun run-in-studio (session constructor &key (mode "RUN"))
  "Run the app CONSTRUCTOR makes on the canvas, in MODE (\"RUN\": the app has the presses)."
  (m:click session :id :canvas-pane)
  (m:set-value session (format nil "almighty-bolt-studio/t/studio:~(~a~)" constructor)
               :id :app-name)
  (m:set-value session mode :id :canvas-mode))

(defun press-in-running (screen id)
  "Press the widget ID of the app running on the canvas, where the canvas shows it."
  (multiple-value-bind (px py) (core:lookup-target (screen-app screen) :running)
    (multiple-value-bind (x y w h) (core:lookup-target studio:*running* id)
      (let ((x (+ px x (/ w 2))) (y (+ py y (/ h 2))))
        (pointer screen :move x y)
        (pointer screen :down x y)
        (pointer screen :up x y)
        (dotimes (i 3) (draw screen))))))

(defun in-running (screen id fraction &optional (across 1/2))
  "The point on the canvas FRACTION of the way down the widget ID of the app running there, and
ACROSS of the way along it."
  (multiple-value-bind (px py) (core:lookup-target (screen-app screen) :running)
    (multiple-value-bind (x y w h) (core:lookup-target studio:*running* id)
      (values (+ px x (* w across)) (+ py y (* h fraction))))))

;; A view with a row inside its column, and an app that draws it.
(bolt:define-view nested-view
  (:column :nested-page (:gap 8)
   (:row :bar (:gap 8)
    (:button :first (:text "First"))
    (:button :second (:text "Second")))
   (:label :under (:text "Under"))))

(defparameter *nested-view* (almighty-bolt/ui/views:find-view 'nested-view))

(defun make-nested ()
  (lambda ()
    (bolt:view nested-view)))

(defun drag-to (screen from-x from-y to-x to-y)
  "Press at FROM, move to TO in steps, and let go."
  (pointer screen :move from-x from-y)
  (pointer screen :down from-x from-y)
  (dotimes (i 4)
    (let ((f (/ (1+ i) 4)))
      (pointer screen :move (+ from-x (* f (- to-x from-x))) (+ from-y (* f (- to-y from-y))))))
  (pointer screen :up to-x to-y)
  (dotimes (i 3) (draw screen)))

(defun view-kinds (name)
  "The kinds and ids of the widgets in the outermost container of the view NAME, in order."
  (mapcar (lambda (form) (list (first form) (second form)))
          (cdddr (views:find-view name))))

(define-test what-is-let-go-of-on-the-running-app-goes-into-its-view-where-it-was ()
  (multiple-value-bind (screen session) (open-studio)
    (unwind-protect
         (progn
           (run-in-studio session 'make-viewed :mode "DESIGN")
           (dotimes (i 3) (draw screen))
           ;; A label from the catalogue, let go of low on the button: after it, before the count;
           ;; the view, opened live, has it there, and so does the running app.
           (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id :add-label
                                                                             :within :left))
             (multiple-value-bind (to-x to-y) (in-running screen :plus 0.9)
               (drag-to screen (+ x (/ w 2)) (+ y (/ h 2)) to-x to-y)))
           (assert-equal '((:button :plus) (:label :label-1) (:label :count))
                         (view-kinds 'tiny-view))
           (assert-true (s:find-nodes (core:accessibility-tree studio:*running*) :id :label-1))
           ;; One of the view's own, dragged high on the button: before it.
           (multiple-value-bind (from-x from-y) (in-running screen :count 0.5)
             (multiple-value-bind (to-x to-y) (in-running screen :plus 0.1)
               (drag-to screen from-x from-y to-x to-y)))
           (assert-equal '((:label :count) (:button :plus) (:label :label-1))
                         (view-kinds 'tiny-view)))
      (views:set-view 'tiny-view *tiny-view*))))

(define-test what-is-let-go-of-goes-into-the-innermost-container-along-it ()
  (multiple-value-bind (screen session) (open-studio)
    (unwind-protect
         (progn
           (run-in-studio session 'make-nested :mode "DESIGN")
           (dotimes (i 3) (draw screen))
           ;; On the right of the row's first button: into the row, between its buttons, not into
           ;; the column around it.
           (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id :add-label
                                                                             :within :left))
             (multiple-value-bind (to-x to-y) (in-running screen :first 1/2 9/10)
               (drag-to screen (+ x (/ w 2)) (+ y (/ h 2)) to-x to-y)))
           (assert-equal '((:row :bar) (:label :under)) (view-kinds 'nested-view))
           (assert-equal '((:button :first) (:label :label-1) (:button :second))
                         (mapcar (lambda (form) (list (first form) (second form)))
                                 (cdddr (fourth (views:find-view 'nested-view))))))
      (views:set-view 'nested-view *nested-view*))))

(define-test the-canvas-bar-tries-a-widget-shows-sample-data-and-picks-the-apps-theme ()
  (multiple-value-bind (screen session) (open-studio)
    (flet ((inner (id)
             (s:node-name (first (s:find-nodes (core:accessibility-tree studio:*running*) :id id))))
           (button-color ()
             (multiple-value-bind (px py) (core:lookup-target (screen-app screen) :running)
               (multiple-value-bind (x y w h) (core:lookup-target studio:*running* :plus)
                 (color-at screen (+ px x (/ w 2)) (+ py y (/ h 2)))))))
      (unwind-protect
           (progn
             (setf (core:context-appearance (screen-context screen)) :light)
             (run-in-studio session 'make-viewed :mode "DESIGN")
             (dotimes (i 3) (draw screen))
             ;; A press with the shortcut key, designing: the app has it, and nothing is picked.
             (multiple-value-bind (x y) (in-running screen :plus 1/2)
               (pointer screen :move x y)
               (pointer screen :down x y core:+modifier-shortcut+)
               (pointer screen :up x y core:+modifier-shortcut+)
               (dotimes (i 3) (draw screen)))
             (assert-equal "Count 1" (inner :count))
             (assert-false (shown-p session :selected-what))
             ;; A plain press picks again.
             (press-in-running screen :plus)
             (assert-equal "Count 1" (inner :count))
             (assert-equal "BUTTON :PLUS" (selected-what session))
             ;; The app drawn dark in a light window, and as the window again.
             (assert-eql (bolt:theme-setting (bolt:find-theme :light) :button) (button-color))
             (m:set-value session ":DARK" :id :canvas-theme)
             (dotimes (i 3) (draw screen))
             (assert-eql (bolt:theme-setting (bolt:find-theme :dark) :button) (button-color))
             (m:set-value session ":SYSTEM" :id :canvas-theme)
             (dotimes (i 3) (draw screen))
             (assert-eql (bolt:theme-setting (bolt:find-theme :light) :button) (button-color))
             ;; Sample: the view drawn alone, the app not running there; Live, back as it was.
             (m:set-value session "SAMPLE DATA" :id :canvas-data)
             (assert-false studio:*running*)
             (assert-true (shown-p session :plus :canvas))
             (m:set-value session "LIVE DATA" :id :canvas-data)
             (assert-equal "Count 1" (inner :count)))
        (views:set-view 'tiny-view *tiny-view*)))))

(define-test the-options-say-where-each-value-comes-from-the-container-and-the-wiring ()
  (multiple-value-bind (screen session) (open-studio)
    (flet ((said (id &optional within)
             (s:node-name (if within
                              (m:find-node session :id id :within within)
                              (m:find-node session :id id)))))
      (unwind-protect
           (progn
             (run-in-studio session 'make-viewed :mode "DESIGN")
             (dotimes (i 3) (draw screen))
             ;; The count's words are the code's; its size the kind's default.
             (press-in-running screen :count)
             (assert-equal "WIRED" (said :option-text-source))
             (assert-equal "DEFAULT" (said :option-size-source))
             ;; The button's words are the view's.
             (press-in-running screen :plus)
             (assert-equal "GIVEN" (said :option-text-source))
             (assert-equal "DEFAULT" (said :option-enabled-source))
             ;; The code wires the button: the header says so.
             (assert-true (shown-p session :selected-wired))
             ;; The column it is in, and where in it; whose gap is changed from here: the view has
             ;; it, live.
             (assert-equal "IN COL :TINY-PAGE ■ 1ST OF 2" (said :container-what))
             (assert-equal "8" (s:node-value (m:find-node session :id :container-gap)))
             (m:set-value session "20" :id :container-gap)
             (assert-eql 20 (getf (third (views:find-view 'tiny-view)) :gap))
             ;; Where the code that wires it is: this file, at its VIEW form.
             (let ((line (with-open-file (in (asdf:system-relative-pathname
                                              "almighty-bolt-studio" "t/studio.lisp"))
                           (loop :for text = (read-line in nil)
                                 :for number :from 1
                                 :while text
                                 :when (search "(bolt:view tiny-view" text)
                                   :return number))))
               (assert-equal (format nil "CHECKED AGAINST THE VIEW ■ STUDIO.LISP:~d" line)
                             (said :wiring-where))))
        (views:set-view 'tiny-view *tiny-view*)))))

(define-test the-frames-pane-charts-the-frames-of-the-app-on-the-canvas ()
  (multiple-value-bind (screen session) (open-studio)
    (flet ((frames-said ()
             (let ((words (s:node-name (m:find-node session :id :frames-summary))))
               (values (parse-integer words :junk-allowed t) words))))
      (m:click session :id :frames-pane)
      (assert-equal "No frames yet: run an app on the canvas." (nth-value 1 (frames-said)))
      (run-in-studio session 'make-tiny)
      (m:click session :id :frames-pane)
      (dotimes (i 3) (draw screen))
      (let ((before (frames-said)))
        (assert-true (plusp before))
        (assert-true (search " · last: build " (nth-value 1 (frames-said)))
                     (nth-value 1 (frames-said)))
        ;; Each frame timed: its build, layout and paint took some time.
        (assert-true (every (lambda (frame) (plusp (reduce #'+ frame)))
                            (bolt:app-pane-frames studio:*running*)))
        (assert-true (shown-p session :frames-chart))
        ;; A press makes the app draw again: another frame.
        (press-in-running screen :plus)
        (assert-true (> (frames-said) before))))))

(define-test on-the-canvas-a-press-picks-the-widget-of-its-view-and-in-run-is-the-apps ()
  (multiple-value-bind (screen session) (open-studio)
    (flet ((inner (id)
             (s:node-name (first (s:find-nodes (core:accessibility-tree studio:*running*) :id id)))))
      (unwind-protect
           (progn
             (run-in-studio session 'make-viewed :mode "DESIGN")
             (dotimes (i 3) (draw screen))
             ;; Designing: the press picks the button, in its view, opened live; the app has none
             ;; of it.
             (press-in-running screen :plus)
             (assert-equal "Count 0" (inner :count))
             (assert-equal "BUTTON :PLUS" (selected-what session))
             ;; Marked where the app draws it: a bracket just outside its corner, and a tag that
             ;; says it and that the code wires it.
             (assert-equal "BUTTON :PLUS ■ WIRED"
                           (s:node-name (m:find-node session :id :selection-tag-text)))
             ;; In the window's text colour, as the studio draws in black and white, not the
             ;; theme's ring.
             (destructuring-bind (x y w h)
                 (s:node-bounds (m:find-node session :id :selection-tag-text))
               (declare (ignore w h))
               (assert-eql (bolt:theme-setting (bolt:find-theme (core:context-appearance
                                                                 (screen-context screen)))
                                               :text)
                           (color-at screen (- x 2) (+ y 1))))
             ;; And its brackets.
             (multiple-value-bind (px py) (core:lookup-target (screen-app screen) :running)
               (multiple-value-bind (x y) (core:lookup-target studio:*running* :plus)
                 (assert-eql (bolt:theme-setting (bolt:find-theme (core:context-appearance
                                                                   (screen-context screen)))
                                                 :text)
                             (color-at screen (+ px x -1) (+ py y -1)))))
             ;; Another widget of the view, picked as the view is live.
             (press-in-running screen :count)
             (assert-equal "LABEL :COUNT" (selected-what session))
             ;; Run: the press is the app's, and the selection stays.
             (m:set-value session "RUN" :id :canvas-mode)
             (press-in-running screen :plus)
             (assert-equal "Count 1" (inner :count))
             (assert-equal "LABEL :COUNT" (selected-what session)))
        (almighty-bolt/ui/views:set-view 'tiny-view *tiny-view*)))))

(defun pick-in-running (screen session id)
  "Pick the widget ID of the running app with the inspector."
  (m:click session :id :inspect-pane)
  (m:click session :id :inspector-pick)
  (multiple-value-bind (px py) (core:lookup-target (screen-app screen) :running)
    (multiple-value-bind (x y w h) (core:lookup-target studio:*running* id)
      (let ((x (+ px x (/ w 2))) (y (+ py y (/ h 2))))
        (pointer screen :move x y)
        (pointer screen :down x y)
        (pointer screen :up x y)
        (dotimes (i 3) (draw screen))))))

(define-test edit-source-asks-emacs-for-the-view-s-clause-the-wiring-or-the-code ()
  (multiple-value-bind (screen session) (open-studio)
    (unwind-protect
         (progn
           (emacs-there)
           ;; A widget a view drew: its clause in the view's file, and where the code wires it.
           (run-in-studio session 'make-viewed)
           (pick-in-running screen session :plus)
           (m:click session :id :inspector-edit-source)
           (let ((request (first (requests))))
             (assert-eq :show-view (getf request :op))
             (assert-true (search "studio.lisp" (getf request :file)) (getf request :file))
             (assert-equal "tiny-view" (getf request :name))
             (assert-equal "plus" (getf request :widget)))
           (m:click session :id :inspector-edit-wiring)
           (let ((request (first (requests))))
             (assert-eq :show-wiring (getf request :op))
             (assert-true (search "studio.lisp" (getf request :file)) (getf request :file)))
           ;; A widget no view drew: the app's constructor, at its id.
           (run-in-studio session 'make-tiny)
           (pick-in-running screen session :plus)
           (m:click session :id :inspector-edit-source)
           (let ((request (first (requests))))
             (assert-eq :show-code (getf request :op))
             (assert-equal ":plus" (getf request :search))
             ;; The definition is the first form at the offset (SBCL's offset is where the form
             ;; before it ended).
             (assert-equal '(defun make-tiny)
                           (subseq (let ((*package* (find-package :almighty-bolt-studio/t/studio)))
                                     (read-from-string (uiop:read-file-string (getf request :file))
                                                       t nil :start (getf request :offset)))
                                   0 2)))
           ;; Without Emacs, the inspector says so.
           (emacs-gone)
           (m:click session :id :inspector-edit-source)
           (assert-true (search "not connected"
                                (s:node-name (m:find-node session :id :inspector-message)))))
      (emacs-gone))))

(define-test point-in-emacs-selects-the-widget-in-the-studio-and-a-view-typed-there-is-taken-up ()
  (multiple-value-bind (screen session) (open-studio)
    (flet ((inner (id)
             (first (s:find-nodes (core:accessibility-tree studio:*running*) :id id))))
      (unwind-protect
           (progn
             (run-in-studio session 'make-viewed)
             ;; Point on the button's clause, in Emacs: the view in the designer, the button
             ;; selected, the running app on the canvas.
             (emacs:point-in-view "tiny-view" "almighty-bolt-studio/t/studio" "plus")
             (dotimes (i 3) (draw screen))
             (assert-equal "BUTTON :PLUS" (selected-what session))
             (assert-true (shown-p session :running))
             ;; The view typed in Emacs: the running app and the designer both take it up.
             (emacs-there)
             (assert-equal ""
                           (emacs:view-typed "(bolt:define-view tiny-view
                                                (:column :tiny-page (:gap 8)
                                                 (:button :plus (:text \"Typed\"))
                                                 (:label :count (:text \"Count\"))))"
                                             "almighty-bolt-studio/t/studio"))
             (dotimes (i 3) (draw screen))
             (assert-equal "Typed" (s:node-name (inner :plus)))
             ;; The designer too: the button's words, in its options.
             (assert-equal "Typed" (s:node-value (m:find-node session :id :option-text)))
             ;; Not sent back to Emacs, which has it.
             (assert-false (requests))
             ;; Undone in the designer (from its outline: the keyboard is in the App field, whose
             ;; Command-Z undoes its own typing): back in the running app, and in Emacs's buffer.
             (m:click session :id :row-plus)
             (m:press-key session "z" :modifiers '(:shortcut))
             (assert-equal "Add one" (s:node-name (inner :plus)))
             (let ((request (first (requests))))
               (assert-eq :replace-view (getf request :op))
               (assert-true (search "\"Add one\"" (getf request :text)) (getf request :text))))
        (emacs-gone)
        (views:set-view 'tiny-view *tiny-view*)))))

;;; --- the canvas and the app at sizes of their own; the outline as the selection moves ---

(defun outline-places (screen)
  "Where the frame's outlines are: (x y width height) each."
  (let ((ui (almighty-bolt/ui/immediate:immediate-app-ui (screen-app screen))))
    (loop :for float :across (almighty-bolt/ui/ui:ui-floats ui)
          :when (eq (almighty-bolt/ui/box:box-kind float) :outline)
            :collect (mapcar #'round (list (almighty-bolt/ui/box:box-x float)
                                           (almighty-bolt/ui/box:box-y float)
                                           (almighty-bolt/ui/box:box-w float)
                                           (almighty-bolt/ui/box:box-h float))))))

(define-test the-outline-s-rows-select-in-the-canvas-whatever-is-on-the-right ()
  ;; With the theme's settings on the right, nothing there changes when a row is chosen: the
  ;; canvas's outline must still go round what was.
  (multiple-value-bind (screen session) (open-studio)
    (m:click session :id :theme-pane)
    (dolist (row (s:find-nodes (m:find-node session :id :outline-tree) :role :row))
      (let* ((name (s:node-name row))
             (id (intern (string-upcase (subseq name (1+ (position #\: name))
                                                (position #\Space name :start (position #\: name))))
                         :keyword)))
        (destructuring-bind (x y w h) (s:node-bounds row)
          (pointer screen :move (+ x (/ w 2)) (+ y (/ h 2)))
          (pointer screen :down (+ x (/ w 2)) (+ y (/ h 2)))
          (pointer screen :up (+ x (/ w 2)) (+ y (/ h 2)))
          (dotimes (i 3) (draw screen)))
        (assert-equal (list (mapcar #'round (s:node-bounds (m:find-node session :id id
                                                                                :within :canvas))))
                      (outline-places screen)
                      name)))))

(defun resize (screen width)
  (setf (core:context-width (screen-context screen)) (float width 1f0))
  (dotimes (i 2) (draw screen)))

(define-test the-canvas-and-the-app-are-laid-out-at-their-own-sizes-which-the-person-sets ()
  (multiple-value-bind (screen session) (open-studio)
    (labels ((field-width ()
               (third (s:node-bounds (m:find-node session :id :name :within :canvas))))
             (size-set (within)
               ;; The size the person set, which the stage is where there is room for it.
               (s:node-value (m:find-node session :id :stage-width :within within)))
             (app-width ()
               ;; The window the app in the pane is laid out in, in its own points.
               (core:context-width
                (almighty-bolt/ui/app-pane::app-pane-state-context
                 (gethash studio:*running* almighty-bolt/ui/app-pane::*pane-states*)))))
      ;; The view at the canvas's 480, however wide the window is: its field does not change. (At
      ;; 940, the canvas's pane is narrower than the stage, and the field still shows whole.)
      (let ((wide (field-width)))
        (resize screen 940)
        (assert-eql wide (field-width))
        (resize screen 1240)
        (assert-equal "480" (size-set :canvas-bar))
        ;; Its width typed, and taken with Return; and dragged by the grip, 50 points.
        (m:set-value session "520" :id :stage-width :within :canvas-bar)
        (m:press-key session :return)
        (assert-equal "520" (size-set :canvas-bar))
        (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id :stage-grip))
          (let ((x (+ x (/ w 2))) (y (+ y (/ h 2))))
            (pointer screen :move x y)
            (pointer screen :down x y)
            (pointer screen :move (+ x 50) y)
            (pointer screen :up (+ x 50) y)
            (dotimes (i 3) (draw screen))))
        (assert-equal "570" (size-set :canvas-bar))
        ;; The pane has room for less: the stage is cut off at its edge, not made smaller.
        (assert-true (< (third (s:node-bounds (m:find-node session :id :stage
                                                                   :within :canvas-stage)))
                        570))
        (assert-eql wide (field-width)))
      ;; The app on the canvas, at the size the view was given there, as its window's would be,
      ;; whatever the pane: and at 200%, the same size in its own points, shown twice as large.
      (run-in-studio session 'make-tiny)
      (assert-eql 570f0 (app-width))
      ;; (In a window wide enough for the zoom to show in the canvas's bar.)
      (resize screen 1728)
      (m:set-value session "200%" :id :zoom)
      (dotimes (i 3) (draw screen))
      (assert-eql 570f0 (app-width))
      (resize screen 900)
      (assert-eql 570f0 (app-width))
      (assert-equal "570" (size-set :canvas-bar)))))

;;; --- the title bar and the modes ---

(defun words-of (session id)
  "What the row ID of the title bar says, its words joined by spaces."
  (format nil "~{~a~^ ~}" (mapcar #'s:node-name (s:node-children (m:find-node session :id id)))))

(defun lisp-help (session)
  "What the title bar's words about the Lisp say to a screen reader."
  (s:node-help (car (last (s:node-children (m:find-node session :id :lisp))))))

(defun to-mode (session title)
  (m:set-value session title :id :modes))

(define-test the-title-bar-says-the-studio-its-modes-where-the-person-is-and-the-image ()
  (multiple-value-bind (screen session) (open-studio)
    (assert-equal "ALMIGHTY-BOLT STUDIO" (s:node-name (m:find-node session :id :studio-name)))
    (assert-equal '("DESIGN" "WIRE" "DEBUG" "THEME" "AGENT")
                  (s:node-property (m:find-node session :id :modes) :options))
    (assert-eql 0 (s:node-property (m:find-node session :id :modes) :selected))
    ;; The view the designer starts with, in no file yet, and the Lisp the studio runs in.
    (assert-equal "VIEW ■ SIGN-IN ■ CL-USER ■ NOT SAVED" (words-of session :where))
    (assert-equal (format nil "IMAGE ■ ~:@(~a ~a~)" (lisp-implementation-type)
                          (lisp-implementation-version))
                  (words-of session :lisp))
    (assert-equal "No view is live in this image." (lisp-help session))
    (flet ((dot () (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id :live-dot))
                     (color-at screen (+ x (/ w 2)) (+ y (/ h 2))))))
      ;; Grey while no view is live (the window is dark).
      (assert-eql (bolt:parse-color "#565656") (dot))
      (unwind-protect
           (progn
             ;; From Theme, point in Emacs on a view's widget: Design, with that view, live.
             (to-mode session "THEME")
             (assert-false (shown-p session :canvas-part))
             (emacs:point-in-view "tiny-view" "almighty-bolt-studio/t/studio" "plus")
             (dotimes (i 3) (draw screen))
             (assert-eql 0 (s:node-property (m:find-node session :id :modes) :selected))
             (assert-true (shown-p session :canvas-part))
             (assert-equal "BUTTON :PLUS" (selected-what session))
             (assert-equal "VIEW ■ TINY-VIEW ■ STUDIO ■ T/STUDIO.LISP"
                           (words-of session :where))
             (assert-equal "The view tiny-view is live in this image: an edit changes the running app as it is made."
                           (lisp-help session))
             (assert-eql (bolt:parse-color "#3dd68c") (dot))
             ;; The app run says whose it is, and that it runs in the image, live.
             (run-in-studio session 'make-viewed)
             (assert-equal "VIEW ■ TINY-VIEW ■ STUDIO ■ T/STUDIO.LISP"
                           (words-of session :where))
             (assert-equal (format nil "IMAGE LIVE ■ ~:@(~a ~a~) ■ STUDIO"
                                   (lisp-implementation-type) (lisp-implementation-version))
                           (words-of session :lisp)))
        (emacs-gone)
        (views:set-view 'tiny-view *tiny-view*)))))

(define-test the-canvas-says-how-the-app-is-shown-in-its-header-and-its-window-bar-the-app ()
  (multiple-value-bind (screen session) (open-studio)
    (flet ((inside-p (id within)
             (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id id))
               (declare (ignore y h))
               (destructuring-bind (px py pw ph) (s:node-bounds (m:find-node session :id within))
                 (declare (ignore py ph))
                 (<= px x (+ x w) (+ px pw))))))
      ;; After the canvas's tabs: the window's size, the zoom, the theme, the data, each a word
      ;; that is a setting; and Design and Run.
      (assert-equal "100%" (s:node-value (m:find-node session :id :zoom)))
      (assert-equal ":SYSTEM" (s:node-value (m:find-node session :id :canvas-theme)))
      (assert-equal "LIVE DATA" (s:node-value (m:find-node session :id :canvas-data)))
      (assert-equal "480" (s:node-value (m:find-node session :id :stage-width :within :canvas-bar)))
      ;; Within the canvas's group, left of the inspector's.
      (let ((edge (first (s:node-bounds (m:find-node session :id :options-pane)))))
        (dolist (id '(:stage-width :zoom :canvas-theme :canvas-data :canvas-mode))
          (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id id))
            (declare (ignore y h))
            (assert-true (and (< (first (s:node-bounds (m:find-node session :id :canvas-pane))) x)
                              (<= (+ x w) edge))
                         id))))
      ;; Narrower, the settings are cut off where the room ends, and Design and Run still show.
      (resize screen 1240)
      (assert-true (s:node-property (m:find-node session :id :canvas-data) :hidden))
      (assert-false (s:node-property (m:find-node session :id :canvas-mode) :hidden))
      (assert-true (< (let ((b (s:node-bounds (m:find-node session :id :canvas-mode))))
                        (+ (first b) (third b)))
                      (first (s:node-bounds (m:find-node session :id :options-pane)))))
      (resize screen 1728)
      ;; The window bar says the app run there, a field named by its help, and the view.
      (assert-true (inside-p :app-name :window-bar))
      (assert-equal "The app to run: the function that makes it"
                    (s:node-name (m:find-node session :id :app-name)))
      (assert-equal "SIGN-IN" (s:node-name (m:find-node session :id :window-view))))))

(define-test the-canvass-tools-pick-find-a-widget-show-the-grid-and-the-data-and-run ()
  (multiple-value-bind (screen session) (open-studio)
    (flet ((on-p (id) (s:node-property (m:find-node session :id id) :selected))
           (mode () (s:node-property (m:find-node session :id :canvas-mode) :selected))
           (cross ()
             ;; Where the backdrop's first cross is, and a point off it.
             (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id :canvas-backdrop))
               (declare (ignore w h))
               (values (color-at screen (+ x 24) (+ y 24)) (color-at screen (+ x 5) (+ y 5))))))
      (assert-equal "Pick a widget" (s:node-name (m:find-node session :id :pick-tool)))
      ;; Pick is Design, and Run is Run: each is on while its mode is.
      (assert-true (on-p :pick-tool))
      (assert-false (on-p :run-tool))
      (m:click session :id :run-tool)
      (assert-eql 1 (mode))
      (assert-true (on-p :run-tool))
      (assert-false (on-p :pick-tool))
      (m:click session :id :pick-tool)
      (assert-eql 0 (mode))
      ;; The grid, on and off.
      (multiple-value-bind (mark off) (cross)
        (assert-false (eql mark off))
        (m:click session :id :grid-tool)
        (draw screen)
        (assert-false (on-p :grid-tool))
        (assert-eql off (cross)))
      ;; The eye: the app's own data, or the view's sample, as the bar's word says.
      (assert-true (on-p :data-tool))
      (m:click session :id :data-tool)
      (assert-equal "SAMPLE DATA" (s:node-value (m:find-node session :id :canvas-data)))
      (assert-false (on-p :data-tool))
      ;; + is a button, not a toggle; it gives the catalogue's search the keyboard.
      (assert-eql :none (getf (getf (m:find-node session :id :add-tool) :state) :selected :none))
      (m:click session :id :add-tool)
      (dotimes (i 2) (draw screen))
      (assert-true (s:node-property (m:find-node session :id :palette-search) :focused))
      ;; In a pane too narrow for them all (a small window's), the settings and then the tools are
      ;; cut off; Design and Run show whole.
      (resize screen 1100)
      (let ((run (ignore-errors (m:find-node session :id :run-tool))))
        (assert-true (or (null run) (s:node-property run :hidden))))
      (let ((tabs (m:find-node session :id :canvas-mode)))
        (assert-false (s:node-property tabs :hidden))
        (assert-true (<= (+ (first (s:node-bounds tabs)) (third (s:node-bounds tabs)))
                         (let ((pane (s:node-bounds (m:find-node session :id :canvas-part))))
                           (+ (first pane) (third pane)))))))))

(define-test the-designers-commands-are-its-menu-its-keys-and-the-title-bars-package ()
  (multiple-value-bind (screen session) (open-studio)
    (flet ((choose (item)
             (core:handle-event (screen-app screen)
                                (core:make-menu-event :timestamp 0 :menu "File" :item item))
             (dotimes (i 3) (draw screen))))
      ;; No bar of the designer's, in any mode; its File menu in every one.
      (dolist (mode '("WIRE" "DEBUG" "THEME" "AGENT" "DESIGN"))
        (to-mode session mode)
        (assert-false (shown-p session :toolbar) mode)
        (assert-equal '("File") (menu-titles screen) mode))
      ;; The package, a word of the title bar: pressed, a field that has the keyboard, in which
      ;; another is typed; Return, a word again.
      (assert-equal "VIEW ■ SIGN-IN ■ CL-USER ■ NOT SAVED" (words-of session :where))
      (m:click session :id :package-word)
      (assert-true (s:node-property (m:find-node session :id :package) :focused))
      (dotimes (i (length "cl-user")) (m:press-key session :backspace))
      (m:type-text session "almighty-bolt-studio/t/studio")
      (m:press-key session :return)
      (assert-false (shown-p session :package))
      (assert-equal "VIEW ■ SIGN-IN ■ STUDIO ■ NOT SAVED" (words-of session :where))
      ;; Delete takes the selected widget out of the view, but not while a field has the
      ;; keyboard: there it is the field's, even at the start of its text, where it changes
      ;; nothing.
      (m:click session :id :forgot :within :canvas)
      (m:click session :id :option-text)
      (m:press-key session :home)
      (m:press-key session :backspace)
      (assert-true (shown-p session :forgot :canvas))
      (m:click session :id :forgot :within :canvas)
      (m:press-key session :backspace)
      (assert-false (shown-p session :forgot :canvas))
      ;; File > Open View…: the image's views; one pressed is opened, live.
      (choose "Open View…")
      (m:click session :id (list :open-view-choice "almighty-bolt-studio/t/studio::tiny-view"))
      (assert-false (shown-p session :open-view-dialog))
      (assert-true (search "TINY-VIEW" (words-of session :where))))))

(define-test each-mode-has-its-panes-and-keeps-how-they-are-arranged ()
  (multiple-value-bind (screen session) (open-studio)
    (declare (ignore screen))
    ;; Design has every pane: the theme's settings behind the options' tab, with the headings that
    ;; are Theme's panes' there.
    (m:click session :id :theme-pane)
    (assert-true (shown-p session :theme-part))
    (assert-true (shown-p session :worked-out-heading :theme-part))
    (to-mode session "WIRE")
    (assert-true (shown-p session :views-part))
    (assert-true (shown-p session :view-code))
    (assert-true (shown-p session :wiring-code))
    (assert-true (shown-p session :wires-part))
    (assert-true (shown-p session :wire-part))
    (assert-false (shown-p session :widgets-part))
    (to-mode session "DEBUG")
    (assert-true (shown-p session :canvas-part))
    (assert-true (shown-p session :events-part))
    (assert-true (shown-p session :timeline-part))
    (assert-true (shown-p session :state-changes))
    (assert-true (shown-p session :semantics))
    (assert-true (shown-p session :accessibility))
    (assert-false (shown-p session :options-part))
    ;; Its own bottom panel: the frame looked at, and the REPL behind it.
    (assert-true (shown-p session :frame-times))
    (assert-false (shown-p session :problems-scroll))
    (to-mode session "THEME")
    (assert-true (shown-p session :preview-part))
    (assert-true (shown-p session :seeds-part))
    (assert-true (shown-p session :type-part))
    (assert-true (shown-p session :worked-out-part))
    (assert-true (shown-p session :readability-part))
    (assert-true (shown-p session :definition-part))
    (assert-false (shown-p session :options-part))
    ;; The themes along the bottom, in place of the REPL and the rest.
    (assert-true (shown-p session :themes))
    (assert-false (shown-p session :repl-part))
    (to-mode session "AGENT")
    (assert-true (shown-p session :agent-note))
    (assert-false (shown-p session :theme-part))
    (assert-false (shown-p session :themes))
    ;; Back in Design, as it was left: the theme's settings in front, not the options.
    (to-mode session "DESIGN")
    (assert-true (shown-p session :theme-part))
    (assert-false (shown-p session :options-part))
    ;; And in Theme, its app brought to the front, which Design does not change.
    (to-mode session "THEME")
    (m:click session :id :canvas-pane)
    (to-mode session "DESIGN")
    (to-mode session "THEME")
    (assert-true (shown-p session :canvas-part))
    (assert-false (shown-p session :preview-part))))

(defun place-of (file)
  "Where FILE is, as a header says it: its folder and its name, in capitals."
  (string-upcase (format nil "~a/~a" (car (last (pathname-directory file))) (file-namestring file))))

(define-test save-in-the-title-bar-saves-the-view-from-any-mode ()
  (multiple-value-bind (screen session) (open-studio)
    (let* ((name (format nil "studio-title-save-~d" (get-universal-time)))
           (path (merge-pathnames (format nil "~a.lisp" name) (uiop:temporary-directory)))
           (asked '()))
      (unwind-protect
           (progn
             (setf (core:context-file-chooser (screen-context screen))
                   (lambda (kind types offered)
                     (declare (ignore types offered))
                     (push kind asked)
                     (namestring path)))
             (to-mode session "THEME")
             (m:click session :id :title-save)
             (assert-equal '(:save) asked)
             (assert-true (probe-file path))
             ;; The file by its folder and its name.
             (assert-equal (format nil "VIEW ■ ~:@(~a~) ■ CL-USER ■ ~:@(~a/~a~).LISP" name
                                   (car (last (pathname-directory path))) name)
                           (words-of session :where))
             ;; Saved again, to its own file, without asking; and by the File menu, in Theme too,
             ;; where the designer's bar is not.
             (m:click session :id :title-save)
             (assert-equal '(:save) asked)
             (delete-file path)
             (core:handle-event (screen-app screen)
                                (core:make-menu-event :timestamp 0 :menu "File" :item "Save…"))
             (dotimes (i 3) (draw screen))
             (assert-true (probe-file path)))
        (when (probe-file path) (delete-file path))))))

(define-test run-window-opens-the-app-being-run-in-a-window-of-its-own ()
  (multiple-value-bind (screen session) (open-studio)
    (declare (ignore screen))
    (let* ((opened '())
           (studio:*open-window* (lambda (constructor &rest options)
                                   (push (cons constructor options) opened))))
      (assert-true (s:node-property (m:find-node session :id :run-window) :disabled))
      (run-in-studio session 'make-viewed)
      (assert-false (s:node-property (m:find-node session :id :run-window) :disabled))
      (m:click session :id :run-window)
      (assert-equal '((make-viewed :title "almighty-bolt-studio/t/studio:make-viewed"
                                   :width 480 :height 360))
                    opened))))

(define-test going-to-design-to-edit-keeps-how-the-person-arranged-it ()
  (multiple-value-bind (screen session) (open-studio)
    (unwind-protect
         (progn
           ;; The widgets moved in with the canvas, by the keyboard: they share its group.
           (m:click session :id :widgets-pane)
           (m:press-key session :right :modifiers '(:control :shift))
           (assert-true (shown-p session :widgets-part))
           (assert-false (shown-p session :canvas-part))
           (to-mode session "DEBUG")
           ;; Point in Emacs: the canvas in front of the widgets, which stay in its group.
           (emacs:point-in-view "tiny-view" "almighty-bolt-studio/t/studio" "plus")
           (dotimes (i 3) (draw screen))
           (assert-true (shown-p session :canvas-part))
           (assert-false (shown-p session :widgets-part)))
      (emacs-gone)
      (views:set-view 'tiny-view *tiny-view*))))

;; In the system's fonts, with the real text engine, which only macOS has a host for yet.
#+darwin
(defun real-layout (width height &optional (appearance :light))
  "The studio laid out, WIDTH by HEIGHT points, in the system's own fonts (a host's context, with no
window): its app, after a few frames."
  (let* ((host (macos-host:make-host (make-instance 'core:app-instance) (device:default-device)
                               target:+pixel-format-bgra8-unorm+ :capacity 65536 :scale 2))
         (context (host:host-context host))
         (app (core:with-kept-state ((core:make-kept-state))
                (app:make-app-instance 'studio:make-studio))))
    (setf (core:context-width context) (float width 1f0)
          (core:context-height context) (float height 1f0)
          (core:context-scale context) 2f0
          (core:context-appearance context) appearance)
    (dotimes (i 3)
      (core:settle-frame app context (host:host-display-list host)))
    app))

#+darwin
(define-test the-title-bar-fits-the-window-the-studio-opens-in ()
  ;; In the system's fonts, as the window draws them: its last button inside the window, in the
  ;; one it opens in and a smaller one (a laptop's), with nothing laid over anything else.
  (objc:with-masked-float-traps
    (objc:with-autorelease-pool
      (dolist (size (list studio:+window-size+ '(1240 820)))
        (destructuring-bind (width height) size
          (let ((app (real-layout width height)))
            (multiple-value-bind (x y w) (core:lookup-target app :run-window)
              (declare (ignore y))
              (assert-true (<= (+ x w) width) (+ x w) width))
            (let ((right 0))
              (dolist (id '(:brand :modes :where :image-state :title-save :run-window))
                (multiple-value-bind (x y w) (core:lookup-target app id)
                  (declare (ignore y))
                  (assert-true (<= right x) id right x)
                  (setf right (+ x w)))))
            ;; Opened, the canvas's bar shows every setting, up to the last.
            (when (eq size studio:+window-size+)
              (assert-false (s:node-property (first (s:find-nodes (core:accessibility-tree app)
                                                                  :id :canvas-data))
                                             :hidden)))))))))

;;; --- the rail, the sections, the bottom panel and the status bar ---

(defun name-of (session id &optional within)
  (s:node-name (if within
                   (m:find-node session :id id :within within)
                   (m:find-node session :id id))))

(define-test the-rail-says-the-mode-the-view-and-how-many-widgets-it-has ()
  (multiple-value-bind (screen session) (open-studio)
    (declare (ignore screen))
    (assert-equal "DESIGN ■ VIEW SIGN-IN ■ 9 WIDGETS" (name-of session :rail-words))
    (m:click session :id :add-button :within :left)
    (to-mode session "THEME")
    ;; In Theme, the theme being made.
    (assert-equal "THEME ■ :MY-THEME" (name-of session :rail-words))
    ;; In Wire, how many of them the code wires.
    (to-mode session "WIRE")
    (assert-equal "WIRE ■ VIEW SIGN-IN ■ 0 WIRES" (name-of session :rail-words))
    ;; Beside the mode's panes, and above the bottom panel, which is as wide as the window.
    (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id :rail))
      (declare (ignore x w))
      (assert-true (<= (+ y h) (second (s:node-bounds (m:find-node session :id :bottom-panes))))))
    (assert-eql 0.0 (first (s:node-bounds (m:find-node session :id :bottom-panes))))))

(define-test the-outline-shows-under-the-catalogue-which-scrolls-by-itself ()
  (multiple-value-bind (screen session) (open-studio)
    (declare (ignore screen))
    ;; The outline's first and last rows are above the bottom panel, with no scrolling: the
    ;; catalogue scrolls in the room left over it.
    (let ((bottom (second (s:node-bounds (m:find-node session :id :bottom-panes)))))
      (dolist (row '(:row-sign-in-form :row-forgot))
        (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id row))
          (declare (ignore x w))
          (assert-true (<= (+ y h) bottom) row y h bottom))))
    (assert-true (shown-p session :palette-scroll))))

(define-test the-designers-sections-have-the-studios-headers ()
  (multiple-value-bind (screen session) (open-studio)
    (declare (ignore screen))
    ;; Title, kana and count; the heading keeps its id, which the outline is labelled by. The
    ;; catalogue's header is its pane's tab, the count in the bar after it.
    (assert-equal "CATALOGUE" (name-of session :palette-heading))
    (assert-equal "カタログ" (name-of session :kana (list :palette-heading :header)))
    (assert-equal (princ-to-string (length (almighty-bolt/ui/catalogue:catalogue)))
                  (name-of session :count (list :palette-heading :bar)))
    (assert-equal "9" (name-of session :count (list :outline-heading :header)))
    (assert-equal "OUTLINE" (name-of session :outline-tree))
    (assert-equal "配線" (name-of session :kana (list :wiring-heading :header)))
    ;; The catalogue's count is of what it shows, searched.
    (m:set-value session "field" :id :palette-search)
    (assert-equal "1" (name-of session :count (list :palette-heading :bar)))))

(defun status-of (session)
  (words-of session :status-words))

(define-test the-status-bar-says-what-was-done-and-the-bottom-panel-the-problems ()
  (multiple-value-bind (screen session) (open-studio)
    (assert-equal "READY ■ NOT SAVED ■ 0 WIRES ■ 0 PROBLEMS ■ UNDO 0" (status-of session))
    (assert-equal "オールマイティーになれ" (name-of session :motto))
    (m:click session :id :add-button :within :left)
    (assert-true (search "■ UNDO 1" (status-of session)))
    (unwind-protect
         (progn
           ;; The view live; the code that draws it (MAKE-VIEWED, compiled) wires two of its
           ;; widgets.
           (emacs:point-in-view "tiny-view" "almighty-bolt-studio/t/studio" "plus")
           (dotimes (i 3) (draw screen))
           (let ((status (status-of session)))
             ;; What was last done, first: the view opened live.
             (assert-eql 0 (search "LIVE: TINY-VIEW CHANGES IN THE RUNNING APP" status) status)
             (assert-true (search "SAVED STUDIO.LISP ■ 2 WIRES ■ 0 PROBLEMS" status) status))
           (m:click session :id :problems-pane)
           (assert-equal "Compiled; every wire fits the view."
                         (second (first (problem-rows session))))
           ;; The count's label taken out of the view: its wiring no longer fits, and a save would
           ;; drop the wire.
           (m:click session :id :count :within :canvas)
           (m:press-key session :backspace)
           (dotimes (i 3) (draw screen))
           (let ((status (status-of session)))
             (assert-true (search "1 WIRE ■ 2 PROBLEMS ■" status) status))
           (assert-true (search "Saving would drop :count" (second (first (problem-rows session)))))
           (assert-true (search ":COUNT is wired" (second (second (problem-rows session)))))
           (assert-equal "PROBLEMS · 2" (name-of session :problems-pane))
           ;; The bottom panel in every mode but Debug and Theme, which have their own.
           (to-mode session "WIRE")
           (assert-true (shown-p session (list :problem 0)))
           (to-mode session "DEBUG")
           (assert-false (shown-p session (list :problem 0))))
      (emacs-gone)
      (views:set-view 'tiny-view *tiny-view*))))

;;; --- the REPL ---

(defun repl-says (session)
  "What the REPL's lines say, one string each."
  (mapcar #'s:node-name (s:node-children (m:find-node session :id :repl-lines))))

(defun enter (session text)
  (m:type-text session text :id :repl-input)
  (m:press-key session :return))

(define-test the-repl-evaluates-in-the-apps-package-and-shows-what-it-printed-and-returned ()
  (multiple-value-bind (screen session) (open-studio)
    (declare (ignore screen))
    (assert-equal "cl-user>" (name-of session :repl-prompt))
    (enter session "(+ 1 2)")
    (assert-equal '("cl-user> (+ 1 2)" "3") (repl-says session))
    (assert-equal "" (s:node-value (m:find-node session :id :repl-input)))
    ;; The prompt again on the line after what it gave, as a terminal's.
    (destructuring-bind (x y w h) (s:node-bounds (m:find-node session :id (list :returned 0)))
      (declare (ignore x w))
      (assert-true (< (- (second (s:node-bounds (m:find-node session :id :repl-prompt))) (+ y h))
                      12)))
    ;; In the app's package, once it is run.
    (run-in-studio session 'make-viewed)
    (assert-equal "studio>" (name-of session :repl-prompt))
    (enter session "(package-name *package*)")
    (assert-equal '("studio> (package-name *package*)" "\"ALMIGHTY-BOLT-STUDIO/T/STUDIO\"")
                  (last (repl-says session) 2))
    ;; What was printed, then each value; * is the last value.
    (enter session "(progn (princ \"hi\") (values 21 2))")
    (assert-equal (list "studio> (progn (princ \"hi\") (values 21 2))" "hi" (format nil "21~%2"))
                  (last (repl-says session) 3))
    (enter session "(* * 2)")
    (assert-equal "42" (car (last (repl-says session))))
    ;; An error, and a form not finished, are said, and the REPL goes on.
    (enter session "(error \"Boom ~d\" 3)")
    (assert-equal "Error: Boom 3" (car (last (repl-says session))))
    (enter session "(+ 1")
    (assert-eql 0 (search "Error: " (car (last (repl-says session)))))
    (enter session "(+ 2 2)")
    (assert-equal "4" (car (last (repl-says session))))
    ;; More than the panel shows: it keeps to the last.
    (dotimes (i 12) (enter session (format nil "(+ ~d 1)" i)))
    (let* ((node (m:find-node session :id :repl-scroll))
           (shown (fourth (s:node-bounds node))))
      (assert-true (> (s:node-property node :content-height) shown))
      (assert-eql (- (s:node-property node :content-height) shown)
                  (s:node-property node :offset)))))

(define-test up-and-down-in-the-repl-go-through-what-was-typed ()
  (multiple-value-bind (screen session) (open-studio)
    (declare (ignore screen))
    (flet ((field () (s:node-value (m:find-node session :id :repl-input))))
      (enter session "(+ 1 1)")
      (enter session "(+ 2 2)")
      (m:type-text session "(list" :id :repl-input)
      (m:press-key session :up)
      (assert-equal "(+ 2 2)" (field))
      (m:press-key session :up)
      (assert-equal "(+ 1 1)" (field))
      (m:press-key session :up)
      (assert-equal "(+ 1 1)" (field))
      (m:press-key session :down)
      (assert-equal "(+ 2 2)" (field))
      (m:press-key session :down)
      (assert-equal "" (field))
      ;; One taken back and entered again is evaluated again.
      (m:press-key session :up)
      (m:press-key session :return)
      (assert-equal "4" (car (last (repl-says session)))))))

;;; --- Wire: the views, and the state of the app on the canvas ---

(defun make-studio-again (screen)
  "Make the studio again with what it kept, as the host does when code is compiled."
  (let ((new (core:with-kept-state ((screen-kept screen))
               (app:make-app-instance 'studio:make-studio))))
    (core:inherit-state new (screen-app screen))
    (setf (screen-app screen) new)
    (dotimes (i 3) (draw screen))))

(defun state-value (session name)
  "What Wire's State shows of the variable NAME of the app on the canvas."
  (s:node-value (m:find-node session :id :state-value :within (list :state-row name 1))))

(defun enter-state (session name text)
  "Type TEXT as the value of the variable NAME in Wire's State, and press Return."
  (m:set-value session (format nil "~a~%" text) :id :state-value :within (list :state-row name 1)))

(define-test wire-lists-the-views-with-their-wires-and-opens-the-one-pressed ()
  (multiple-value-bind (screen session) (open-studio)
    (declare (ignore screen))
    (to-mode session "WIRE")
    ;; Every view the image has, each with how many of its widgets the code loaded wires: the
    ;; button and the label of MAKE-VIEWED's, none of the nested one's.
    (assert-equal "View tiny-view, 2 wires"
                  (s:node-name (m:find-node session :id (list :view-row 'tiny-view))))
    (assert-equal "View nested-view, 0 wires"
                  (s:node-name (m:find-node session :id (list :view-row 'nested-view))))
    (assert-false (s:node-property (m:find-node session :id (list :view-row 'tiny-view)) :selected))
    ;; Pressed, it is the view open in the designer, live, and chosen in the list.
    (m:click session :id (list :view-row 'tiny-view))
    (assert-true (search "TINY-VIEW" (words-of session :where)))
    (assert-true (s:node-property (m:find-node session :id (list :view-row 'tiny-view)) :selected))
    (assert-false (s:node-property (m:find-node session :id (list :view-row 'nested-view))
                                   :selected))))

(define-test wire-shows-the-state-of-the-app-live-and-a-value-entered-there-is-the-apps ()
  (multiple-value-bind (screen session) (open-studio)
    (flet ((count-shown ()
             (s:node-name (first (s:find-nodes (core:accessibility-tree studio:*running*)
                                               :id :count)))))
      (to-mode session "WIRE")
      (assert-true (search "No app is running"
                           (s:node-name (m:find-node session :id :state-note))))
      (run-in-studio session 'make-tiny)
      ;; Its one variable, live: pressed in the app, it shows the new count.
      (assert-equal "0" (state-value session 'count))
      (press-in-running screen :plus)
      (assert-equal "1" (state-value session 'count))
      ;; A value typed and entered is the app's, which shows it.
      (enter-state session 'count "41")
      (assert-equal "Count 41" (count-shown))
      (assert-equal "41" (state-value session 'count))
      ;; And the field follows the app again.
      (press-in-running screen :plus)
      (assert-equal "42" (state-value session 'count))
      ;; What does not read is said to be wrong, and the app keeps its value.
      (enter-state session 'count "(1")
      (assert-true (s:node-property (m:find-node session :id :state-value
                                                         :within (list :state-row 'count 1))
                                    :invalid))
      (assert-equal "Count 42" (count-shown))
      ;; Kept when the studio is made again, as when its code is compiled.
      (make-studio-again screen)
      (assert-equal "Count 42" (count-shown)))))

(defun define-pinnable (initial)
  "Define MAKE-PINNABLE again, as compiling an edit of it would, with INITIAL as the first value of
its two variables."
  (setf (fdefinition 'make-pinnable)
        (compile nil `(lambda ()
                        (bolt:session-let ((count ,initial) (other ,initial)
                                         (table (make-hash-table)))
                          (lambda ()
                            (bolt:label (format nil "~d ~d" count other) :id :count)))))))

(define-test a-pinned-variable-keeps-its-value-when-its-first-value-is-edited ()
  (define-pinnable 0)
  (multiple-value-bind (screen session) (open-studio)
    (flet ((shown ()
             (s:node-name (first (s:find-nodes (core:accessibility-tree studio:*running*)
                                               :id :count)))))
      (to-mode session "WIRE")
      (run-in-studio session 'make-pinnable)
      (enter-state session 'count "5")
      (enter-state session 'other "5")
      (assert-equal "5 5" (shown))
      ;; What does not print to be read back is shown, and not edited.
      (assert-false (eq :text-field
                        (s:node-role (m:find-node session :id :state-value
                                                          :within (list :state-row 'table 1)))))
      (assert-true (search "HASH-TABLE"
                           (s:node-name (m:find-node session :id :state-value
                                                             :within (list :state-row 'table 1)))))
      ;; COUNT pinned; the first values edited, and the app made again: COUNT keeps its value, and
      ;; OTHER starts again from its new one.
      (m:click session :id :state-pin :within (list :state-row 'count 1))
      (assert-true (s:node-property (m:find-node session :id :state-pin
                                                         :within (list :state-row 'count 1))
                                    :selected))
      (define-pinnable 10)
      (make-studio-again screen)
      (assert-equal "5 10" (shown))
      ;; Unpinned, it is kept while its first value is as it is now, and edited again, starts again.
      (m:click session :id :state-pin :within (list :state-row 'count 1))
      (make-studio-again screen)
      (assert-equal "5 10" (shown))
      (define-pinnable 20)
      (make-studio-again screen)
      (assert-equal "20 20" (shown)))))
;;; --- Wire: the view's file and the code's ---

(defun line-of (text start &key (from 0))
  "The number (from 1) of the first line of TEXT, from the line numbered FROM on, that begins, after
its spaces, with START."
  (loop :for line :in (uiop:split-string text :separator '(#\Newline))
        :for number :from 1
        :when (and (>= number from)
                   (eql 0 (search start (string-left-trim '(#\Space) line))))
          :return number))

(defun caret-to-line (session id line)
  "Put the caret of the code view ID on LINE, as a person does: press the view, then Up or Down."
  (m:click session :id id)
  ;; A long line goes on under no number, and Up and Down go a line as it shows.
  (flet ((now ()
           (let ((node (m:find-node session :id id)))
             (1+ (count #\Newline (s:node-value node) :end (s:node-property node :caret))))))
    (loop :repeat 200
          :until (= (now) line)
          :do (m:press-key session (if (> line (now)) :down :up)))))

(defun marks-of (session id)
  (s:node-property (m:find-node session :id id) :marks))

(define-test wire-shows-the-views-file-and-the-codes-in-step-with-the-selection ()
  (multiple-value-bind (screen session) (open-studio)
    (declare (ignore screen))
    (to-mode session "WIRE")
    (m:click session :id (list :view-row 'tiny-view))
    (run-in-studio session 'make-viewed)
    (m:click session :id :view-code-pane)
    (let* ((view-text (s:node-value (m:find-node session :id :view-code-text)))
           (code-text (s:node-value (m:find-node session :id :code-text)))
           (view-start (line-of code-text "(bolt:view tiny-view")))
      ;; The view as its file is written, and the code that wires it, this file, from where it is.
      (assert-true (search "(almighty-bolt:define-view tiny-view" view-text))
      (assert-equal "DEFINED IN THE IMAGE WRITTEN BY THE DESIGNER, READABLE BY YOU"
                    (format nil "~{~a~^ ~}"
                            (loop :for i :from 0 :below 2
                                  :collect (s:node-name (m:find-node session :id (list :words i)
                                                                             :within :view-code-foot)))))
      ;; The form of this file that wires it, numbered from its first line, which the header says.
      (assert-true (eql 0 (search "(defun make-viewed ()" code-text)))
      (assert-true (search code-text (uiop:read-file-string (views:wiring-file 'tiny-view))))
      ;; Its folder, its name and the line the form starts on.
      (assert-equal (format nil "T/STUDIO.LISP:~d"
                            (line-of (uiop:read-file-string (views:wiring-file 'tiny-view))
                                     "(defun make-viewed ()"))
                    (s:node-name (m:find-node session :id :count :within '(:code-heading :bar))))
      (assert-true view-start)
      ;; The caret put on a widget's line in the view selects it, and its line is marked there and
      ;; in the code.
      (caret-to-line session :view-code-text (line-of view-text "(:button :plus"))
      (assert-equal ":PLUS" (s:node-name (m:find-node session :id :wire-head-id)))
      (assert-equal (list (list (line-of view-text "(:button :plus") ":plus, selected"))
                    (marks-of session :view-code-text))
      (assert-equal (list (list (line-of code-text "(button :plus" :from view-start)
                                ":plus, selected"))
                    (marks-of session :code-text))
      ;; And on a clause in the code, the same.
      (caret-to-line session :code-text (line-of code-text "(label :count" :from view-start))
      (assert-equal ":COUNT" (s:node-name (m:find-node session :id :wire-head-id)))
      (assert-equal (list (list (line-of view-text "(:label :count") ":count, selected"))
                    (marks-of session :view-code-text)))))

;; A view that only the code in a file of the test's own wires.
(bolt:define-view file-view
  (:column :file-page (:gap 8)
   (:label :words (:text "Words"))))

(define-test wire-reads-the-codes-file-again-when-it-is-written ()
  (uiop:with-temporary-file (:pathname file :type "lisp" :keep nil)
    (flet ((write-code (lines-before words)
             (with-open-file (out file :direction :output :if-exists :supersede)
               (format out "(in-package #:almighty-bolt-studio/t/studio)~%")
               (dotimes (i lines-before) (terpri out))
               ;; Another view's code first, which is not the one to show.
               (format out "~%(defun make-other ()~%  (lambda () (bolt:view nested-view)))~%")
               (format out "~%(defun make-from-file ()~%  (lambda ()~%    (bolt:view file-view~%      ~
                            (label :words~%       :text ~s))))~%~%;; After it.~%(defvar *after* 1)~%"
                       words))))
      (write-code 0 "From a file")
      (load file)
      (multiple-value-bind (screen session) (open-studio)
        (declare (ignore screen))
        (to-mode session "WIRE")
        (m:click session :id (list :view-row 'file-view))
        (m:click session :id :view-code-pane)
        (flet ((code () (s:node-value (m:find-node session :id :code-text))))
          ;; The form that wires it, alone, from its first line.
          (assert-equal (format nil "(defun make-from-file ()~%  (lambda ()~%    (bolt:view file-view~%      ~
                                     (label :words~%       :text \"From a file\"))))~%")
                        (code))
          (assert-equal (format nil "~a:6" (place-of file))
                        (s:node-name (m:find-node session :id :count :within '(:code-heading :bar))))
          (caret-to-line session :view-code-text
                         (line-of (s:node-value (m:find-node session :id :view-code-text))
                                  "(:label :words"))
          (assert-equal (list (list (line-of (code) "(label :words") ":words, selected"))
                        (marks-of session :code-text))
          ;; Written again (saved in Emacs, say), a second later: shown as it is now, the clause
          ;; marked where it is now.
          (sleep 1.1)
          (write-code 3 "Written again")
          (m:press-key session :escape)
          (assert-true (search "Written again" (code)))
          (assert-equal (format nil "~a:9" (place-of file))
                        (s:node-name (m:find-node session :id :count :within '(:code-heading :bar))))
          (assert-equal (list (list (line-of (code) "(label :words") ":words, selected"))
                        (marks-of session :code-text)))))))
;;; --- Wire: the wires ---

(defun wire-option (session key)
  "What the selected wire says of KEY: its value and where it comes from."
  (list (s:node-name (m:find-node session :id :wire-value :within (list :wire-option key)))
        (s:node-name (m:find-node session :id :wire-source :within (list :wire-option key)))))

(defun last-press-frame (session)
  "The frame the selected wire's widget was last pressed in, as the wire says it, or NIL."
  (let ((said (first (wire-option session :last-press))))
    (and (eql 0 (search "frame " said))
         (parse-integer said :start 6 :junk-allowed t))))

(define-test wire-lists-each-id-and-what-wires-it-and-the-selected-wires-clauses ()
  (multiple-value-bind (screen session) (open-studio)
    (to-mode session "WIRE")
    (m:click session :id (list :view-row 'tiny-view))
    (run-in-studio session 'make-viewed)
    ;; Each id the code's VIEW form wires, and the keys it gives it; a container nothing wires is
    ;; not one (as a control nothing wires is: see the next test).
    (assert-false (shown-p session (list :wire-row :tiny-page)))
    (assert-equal ":plus, wired to :on-press"
                  (s:node-name (m:find-node session :id (list :wire-row :plus))))
    (assert-equal ":count, wired to :text"
                  (s:node-name (m:find-node session :id (list :wire-row :count))))
    ;; Pressed, it is the selected wire: its kind, its id, its clauses as the code has them, and
    ;; what the view gives it.
    (assert-true (search "Select a widget" (s:node-name (m:find-node session :id :wire-note))))
    (m:click session :id (list :wire-row :plus))
    (assert-true (s:node-property (m:find-node session :id (list :wire-row :plus)) :selected))
    (assert-equal "BUTTON" (s:node-name (m:find-node session :id :wire-kind)))
    (assert-equal ":PLUS" (s:node-name (m:find-node session :id :wire-head-id)))
    (assert-equal '("(incf count)" "WIRED") (wire-option session :on-press))
    (assert-equal '("\"Add one\"" "VIEW") (wire-option session :text))
    ;; When it was last pressed in the app: not yet; then in a frame, and later in a later one.
    (assert-equal '("not pressed" "TRACE") (wire-option session :last-press))
    (press-in-running screen :plus)
    (let ((first (last-press-frame session)))
      (assert-true first)
      (assert-true (search (format nil " ~a " "■") (first (wire-option session :last-press))))
      (press-in-running screen :plus)
      (assert-true (> (last-press-frame session) first)))
    ;; Another wire: the label, its words wired.
    (m:click session :id (list :wire-row :count))
    (assert-equal "LABEL" (s:node-name (m:find-node session :id :wire-kind)))
    (assert-equal '("(format nil \"Count ~d\" count)" "WIRED") (wire-option session :text))
    (assert-equal '("not pressed" "TRACE") (wire-option session :last-press))))

(define-test the-selected-wire-goes-to-its-clause-in-emacs ()
  (multiple-value-bind (screen session) (open-studio)
    (declare (ignore screen))
    (unwind-protect
         (progn
           (to-mode session "WIRE")
           (m:click session :id (list :view-row 'tiny-view))
           (m:click session :id (list :wire-row :plus))
           ;; Emacs not there: said so.
           (emacs-gone)
           (m:click session :id :wire-go-to-code)
           (assert-true (search "not connected" (s:node-name (m:find-node session :id :wire-go-note))))
           ;; There: asked to show the clause.
           (emacs-there)
           (m:click session :id :wire-go-to-code)
           (let ((request (first (requests))))
             (assert-eq :show-wiring (getf request :op))
             (assert-equal "tiny-view" (getf request :name))
             (assert-equal "plus" (getf request :widget))
             (assert-false (shown-p session :wire-go-note))))
      (emacs-gone))))

(defvar *evaluated* nil "Set by a #. form in a file that the studio must read without evaluating.")

;; A view whose code, in a file of the test's own, has a #. in a clause.
(bolt:define-view sharp-view
  (:column :sharp-page (:gap 8)
   (:button :sharp-words (:text "Words"))))

(define-test the-code-is-read-for-its-wires-without-evaluating-anything ()
  (uiop:with-temporary-file (:pathname file :type "lisp" :keep nil)
    (with-open-file (out file :direction :output :if-exists :supersede)
      (format out "(in-package #:almighty-bolt-studio/t/studio)~%~%(defun make-sharp ()~%  ~
                   (lambda ()~%    (bolt:view sharp-view~%      ~
                   (button :sharp-words :text #.(progn (setf *evaluated* t) \"Sharp\")))))~%"))
    (load file)
    (setf *evaluated* nil)
    (multiple-value-bind (screen session) (open-studio)
      (declare (ignore screen))
      (to-mode session "WIRE")
      (m:click session :id (list :view-row 'sharp-view))
      (m:click session :id (list :wire-row :sharp-words))
      ;; The form does not read, and nothing in it ran: no clause is shown for it (a button, which
      ;; the wires list whether the code wires it or not).
      (assert-false *evaluated*)
      (assert-equal ":sharp-words, not wired"
                    (s:node-name (m:find-node session :id (list :wire-row :sharp-words))))
      (assert-equal '("\"Words\"" "VIEW") (wire-option session :text)))))

(define-test wire-lists-what-the-code-wires-then-the-controls-it-does-not ()
  ;; The sign-in example: its view login, and the code that wires it.
  (multiple-value-bind (screen session) (open-studio)
    (to-mode session "WIRE")
    (m:click session :id (list :view-row 'almighty-bolt-examples/sign-in::login))
    (let ((rows '()))
      (s:walk-nodes (lambda (node)
                      (let ((id (s:node-id node)))
                        (when (and (consp id) (eq (first id) :wire-row))
                          (push (second id) rows))))
                    (core:accessibility-tree (screen-app screen)))
      ;; What the code wires, in the view's order; then the button and the check box it does not;
      ;; no label, row or column that nothing wires.
      (assert-equal '(:name :password :sign-in :recent :remember :forgot) (reverse rows)))
    ;; A place a widget shows and sets is said with the wire.
    (assert-equal ":name, wired to :value name"
                  (s:node-name (m:find-node session :id '(:wire-row :name))))
    (assert-equal ":sign-in, wired to :enabled :on-press"
                  (s:node-name (m:find-node session :id '(:wire-row :sign-in))))
    (assert-equal ":forgot, not wired" (s:node-name (m:find-node session :id '(:wire-row :forgot))))
    ;; And the rail says how many it wires.
    (assert-equal "WIRE ■ VIEW LOGIN ■ 4 WIRES" (name-of session :rail-words))))

;;; --- Wire: light editing of the code ---

(defvar *edit-presses* 0 "How many times the code written in by the studio was pressed.")

;; A view whose code, in a file of the test's own, the studio edits.
(bolt:define-view edit-view
  (:column :edit-page (:gap 8)
   (:button :go (:text "Go"))
   (:label :said (:text "Said"))))

(defparameter *edit-view* (views:find-view 'edit-view))

;; The same view again, for another test: each test's code wires a view of its own, since the
;; wiring of code loaded before is known until it is collected as garbage.
(bolt:define-view stub-view
  (:column :edit-page (:gap 8)
   (:button :go (:text "Go"))
   (:label :said (:text "Said"))))

(defparameter *stub-view* (views:find-view 'stub-view))

(defun write-edit-code (file &optional (view "edit-view") (maker "make-edit"))
  "Write to FILE code that wires VIEW, made by the function MAKER, and load it."
  (with-open-file (out file :direction :output :if-exists :supersede)
    (format out "(in-package #:almighty-bolt-studio/t/studio)~%~%~
                 (defun bump-said () (incf *edit-presses*))~%~%~
                 (defun ~a ()~%  (lambda ()~%    (bolt:view ~a~%        ~
                 ;; What it said, kept as written.~%        ~
                 (label :said :text (format nil \"~~d\" *edit-presses*)))))~%"
            maker view))
  (handler-bind ((warning #'muffle-warning))
    (load file)))

(defun said (session)
  (declare (ignore session))
  (s:node-name (first (s:find-nodes (core:accessibility-tree studio:*running*) :id :said))))

(define-test a-clause-written-in-wire-goes-into-the-code-which-is-compiled ()
  (uiop:with-temporary-file (:pathname file :type "lisp" :keep nil)
    (write-edit-code file)
    (setf *edit-presses* 0)
    (multiple-value-bind (screen session) (open-studio)
      (unwind-protect
           (flet ((code () (uiop:read-file-string file)))
             (to-mode session "WIRE")
             (m:click session :id (list :view-row 'edit-view))
             (run-in-studio session 'make-edit)
             (m:click session :id (list :wire-row :go))
             ;; What is typed is completed by the names of the code's package.
             (m:set-value session ":on-press (bump-sa" :id :wire-inline)
             ;; Not marked wrong while it is typed.
             (assert-false (s:node-property (m:find-node session :id :wire-inline) :invalid))
             (m:click session :id (list :completion "bump-said"))
             (assert-equal ":on-press (bump-said" (s:node-value (m:find-node session :id :wire-inline)))
             ;; What does not read is marked, and Return writes nothing.
             (m:set-value session (format nil ":on-press (bump-said~%") :id :wire-inline)
             (assert-true (s:node-property (m:find-node session :id :wire-inline) :invalid))
             (assert-false (search "(button :go" (code)))
             ;; Written and entered: a clause at the end of the VIEW form, the rest of the file as it
             ;; was, compiled; and the app made again (as compiling does in a window) has it.
             (m:set-value session (format nil ":on-press (bump-said)~%") :id :wire-inline)
             (assert-true (search (format nil "(label :said :text (format nil \"~~d\" *edit-presses*))~%        ~
                                               (button :go :on-press (bump-said)))))")
                                  (code)))
             (assert-true (search ";; What it said, kept as written." (code)))
             (assert-equal ":go, wired to :on-press"
                           (s:node-name (m:find-node session :id (list :wire-row :go))))
             (assert-true (search "compiled" (s:node-name (m:find-node session :id :wire-go-note))))
             (make-studio-again screen)
             (m:click session :id :canvas-pane)
             (press-in-running screen :go)
             (assert-equal "1" (said session))
             ;; A key the clause gives already is given the new form in its place.
             (m:click session :id (list :wire-row :said))
             (m:set-value session (format nil ":text (format nil \"Said ~~d\" *edit-presses*)~%")
                          :id :wire-inline)
             (assert-true (search "(label :said :text (format nil \"Said ~d\" *edit-presses*))" (code)))
             (assert-false (search "\"~d\" *edit-presses*" (code)))
             (make-studio-again screen)
             (assert-equal "Said 1" (said session)))
        (views:set-view 'edit-view *edit-view*)))))

(define-test wire-writes-the-stub-for-every-id-and-renames-an-id-everywhere ()
  (uiop:with-temporary-file (:pathname file :type "lisp" :keep nil)
    (write-edit-code file "stub-view" "make-stub")
    (setf *edit-presses* 0)
    (multiple-value-bind (screen session) (open-studio)
      (unwind-protect
           (flet ((code () (uiop:read-file-string file)))
             (to-mode session "WIRE")
             (m:click session :id (list :view-row 'stub-view))
             (run-in-studio session 'make-stub)
             (m:click session :id (list :wire-row :go))
             ;; A clause, of no keys, for each id that has none, after those there are.
             (m:click session :id :wire-stubs)
             (assert-true (search (format nil "*edit-presses*))~%        (column :edit-page)~%        (button :go))))")
                                  (code)))
             (assert-true (search "Wrote 2 stubs" (s:node-name (m:find-node session :id :wire-go-note))))
             ;; Again: none are missing.
             (m:click session :id :wire-stubs)
             (assert-true (search "Wrote 0 stubs" (s:node-name (m:find-node session :id :wire-go-note))))
             ;; Renamed: in the view, and in the code, which is compiled; the app made again draws it.
             (m:set-value session (format nil "launch~%") :id :wire-rename-to)
             (assert-true (search "(button :launch)" (code)))
             (assert-false (search "(button :go)" (code)))
             (assert-true (shown-p session (list :wire-row :launch)))
             (assert-false (shown-p session (list :wire-row :go)))
             (assert-equal ":LAUNCH" (s:node-name (m:find-node session :id :wire-head-id)))
             ;; The view and the code fit.
             (assert-true (search "0 PROBLEMS" (words-of session :status-words)))
             (make-studio-again screen)
             (m:click session :id :canvas-pane)
             (assert-true (core:lookup-target studio:*running* :launch)))
        ;; Put back as this file has it, which the code renamed no longer fits.
        (handler-bind ((warning #'muffle-warning))
          (views:set-view 'stub-view *stub-view*))))))
;;; --- Wire: the problems, across files and before a save ---

(bolt:define-view check-view
  (:column :edit-page (:gap 8)
   (:button :go (:text "Go"))
   (:label :said (:text "Said"))))

(defparameter *check-view* (views:find-view 'check-view))

(defun problem-rows (session)
  "What the Problems pane says, each row its place and its words."
  (loop :for i :from 0
        :for row = (ignore-errors (m:find-node session :id (list :problem i)))
        :while row
        :collect (list (s:node-name (m:find-node session :id :problem-where :within (list :problem i)))
                       (s:node-name (m:find-node session :id :problem-words :within (list :problem i))))))

(define-test the-problems-say-each-file-and-a-save-that-would-drop-a-wire-asks-first ()
  (uiop:with-temporary-file (:pathname file :type "lisp" :keep nil)
    (write-edit-code file "check-view" "make-check")
    (let ((path (merge-pathnames "check-view.lisp" (uiop:temporary-directory)))
          (code (string-upcase (format nil "~a:7" (file-namestring file))))
          (image '("IMAGE" "Wiring loaded before is noted until the image restarts; drawing checks the code that runs.")))
      (multiple-value-bind (screen session) (open-studio)
        (unwind-protect
             (progn
               (setf (core:context-file-chooser (screen-context screen))
                     (lambda (kind types offered)
                       (declare (ignore kind types offered))
                       (namestring path)))
               (to-mode session "WIRE")
               (m:click session :id (list :view-row 'check-view))
               (run-in-studio session 'make-check)
               ;; Each file of code that wires the view, where its VIEW form is, and whether it fits.
               (m:click session :id :problems-pane)
               (assert-equal (list (list code "Compiled; every wire fits the view.") image)
                             (problem-rows session))
               ;; A wired widget taken out of the view: the code no longer fits it, and a save would
               ;; drop the wire; the app on the canvas shows its frame failing, and the studio goes on.
               (m:click session :id (list :wire-row :said))
               (to-mode session "DESIGN")
               (m:click session :id :row-said)
               (m:press-key session :backspace)
               (assert-equal (list (list "STUDIO.LISP" (format nil "Saving would drop :said, which ~a ~
                                                                    wires. Keep it, or rename the wire too."
                                                               (format nil "~a:7" (file-namestring file))))
                                   (list code ":SAID is wired, and the view has no widget with that id.")
                                   image)
                             (problem-rows session))
               (assert-true (search "2 PROBLEMS" (words-of session :status-words)))
               ;; A save asks first, and Cancel saves nothing.
               (m:click session :id :title-save)
               (assert-true (shown-p session (list :save-drop :said)))
               (assert-false (probe-file path))
               (m:click session :id :save-drops-cancel)
               (assert-false (shown-p session (list :save-drop :said)))
               (assert-false (probe-file path))
               ;; Save Anyway saves.
               (m:click session :id :title-save)
               (m:click session :id :save-drops-anyway)
               (assert-true (probe-file path))
               (assert-false (shown-p session (list :save-drop :said)))
               ;; More code loaded that wires the view: said at once, as the code compiled is.
               (uiop:with-temporary-file (:pathname more :type "lisp" :keep nil)
                 (with-open-file (out more :direction :output :if-exists :supersede)
                   (format out "(in-package #:almighty-bolt-studio/t/studio)~%~%~
                                (defun make-ghost ()~%  (lambda ()~%    (bolt:view check-view~%      ~
                                (button :go :on-press (bump-said)))))~%"))
                 (handler-bind ((warning #'muffle-warning))
                   (load more))
                 (dotimes (i 2) (draw screen))
                 (assert-true (member (list (string-upcase (format nil "~a:5" (file-namestring more)))
                                            "Compiled; every wire fits the view.")
                                      (problem-rows session) :test #'equal)
                              (problem-rows session))))
          (when (probe-file path) (delete-file path))
          (handler-bind ((warning #'muffle-warning))
            (views:set-view 'check-view *check-view*)))))))

(define-test theme-has-the-seeds-the-preview-and-what-is-worked-out-and-the-themes-along-the-bottom ()
  (multiple-value-bind (screen session) (open-studio)
    (declare (ignore screen))
    (to-mode session "THEME")
    ;; The themes there are to start from, the dark and the light first, and not the studio's own.
    (let ((options (s:node-property (m:find-node session :id :themes) :options)))
      (assert-equal '(":DARK" ":LIGHT") (subseq options 0 2))
      (assert-false (member ":STUDIO-DARK" options :test #'string=)))
    ;; The settings in the studio's rows: the key in capitals, where the value comes from, a line.
    (assert-equal "FONT-SIZE" (name-of session :key (list :row :font-size)))
    (assert-equal "DEFAULT" (name-of session :font-size-source))
    (assert-true (shown-p session :pane-rule (list :row :font-size)))
    ;; Named, the theme is called so on the rail.
    (m:set-value session "sea" :id :name)
    (assert-equal "THEME ■ :SEA" (name-of session :rail-words))
    ;; Started from the light theme, its corners typed, and given.
    (m:set-value session ":LIGHT" :id :themes)
    (m:set-value session "2" :id :radius)
    (assert-true (shown-p session :radius-given))
    (assert-true (search "(:base :light)" (s:node-value (m:find-node session :id :source))))
    (assert-true (search ":radius 2" (s:node-value (m:find-node session :id :source))))))

(define-test debug-lists-what-the-app-was-given-its-frames-its-state-and-what-it-means ()
  (multiple-value-bind (screen session) (open-studio)
    (to-mode session "DEBUG")
    (m:set-value session "almighty-bolt-studio/t/studio:make-tiny" :id :app-name)
    (m:set-value session "RUN" :id :canvas-mode)
    (multiple-value-bind (px py) (core:lookup-target (screen-app screen) :running)
      (multiple-value-bind (x y w h) (core:lookup-target studio:*running* :plus)
        (let ((x (+ px x (/ w 2))) (y (+ py y (/ h 2))))
          (pointer screen :move x y)
          (pointer screen :down x y)
          (pointer screen :up x y)
          (dotimes (i 3) (draw screen)))))
    (let* ((rows (mapcar #'s:node-name
                         (s:node-children (m:find-node session :id :events-rows))))
           (change (find-if (lambda (row) (search "state " row)) rows)))
      ;; The press, as the app was given it, and the change to the count it keeps, each with its
      ;; frame.
      (assert-true (find-if (lambda (row) (search "down " row)) rows) rows)
      (assert-true (find-if (lambda (row) (search "up " row)) rows) rows)
      (assert-true (search "state count 0 → 1, frame " change) change)
      ;; The state as it last changed; what the screen means; and that it can be read.
      (assert-equal "0 → 1" (name-of session :watch-value (list :watch 'count 1)))
      (assert-true (find "BTN" (mapcar #'s:node-name (s:find-nodes (m:find-node session :id :semantic-tree)
                                                                  :id :node-role))
                         :test #'string=))
      (assert-equal "Every control has a name VoiceOver reads."
                    (name-of session :check-words (list :check 0)))
      ;; The change picked: its frame is the one looked at, in the timeline, the rail and below.
      (let ((frame (subseq change (+ (search "frame " change) 6))))
        (m:click session :name change)
        (assert-true (search (format nil "FRAME ~a " frame) (name-of session :frames-summary)))
        (assert-true (search (format nil "FRAME ~a" frame) (name-of session :rail-words)))
        (assert-equal (format nil "FRAME ~a" frame) (name-of session :frame-pane))
        ;; Worked on until that frame's times are no longer kept: the studio goes on, and says so.
        (multiple-value-bind (px py) (core:lookup-target (screen-app screen) :running)
          (dotimes (i 125)
            (pointer screen :move (+ px 10 (mod i 40)) (+ py 10))
            (draw screen)))
        (assert-true (search (format nil "FRAME ~a ■ ITS TIMES ARE NO LONGER KEPT" frame)
                             (name-of session :frames-summary)))
        (assert-equal (format nil "FRAME ~a" frame) (name-of session :frame-pane))))))
