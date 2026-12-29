(defpackage #:almighty-bolt/test-support/screen
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:core #:almighty-bolt/internals)
                    (#:app #:almighty-bolt/app)
                    (#:m #:almighty-bolt/machine)
                    (#:s #:almighty-bolt/ui/semantics)
                    (#:fake #:almighty-bolt/test-support/fake-context))
  (:export #:screen
           #:%make-screen
           #:screen-app
           #:screen-context
           #:screen-list
           #:screen-state
           #:screen-after-draw
           #:show
           #:draw
           #:pointer
           #:click
           #:key
           #:type-text
           #:text-in
           #:screen-session
           #:node-of
           #:offset-of
           #:rest-on
           #:with-clock
           #:tooltip-of
           #:color-at
           #:ground-at
           #:edge-at
           #:middle-ground
           #:same-theme-p
           #:show-sized
           #:show-one
           #:commands-of
           #:commands-over
           #:of-kind
           #:edge-strokes
           #:box-of
           #:hold-at
           #:has-command-kind-p
           #:command-color-in
           #:near-gray-p
           #:+square-icon+
           #:show-pressable
           #:make-showcase
           #:make-barred
           #:make-typing-in
           #:drag-in
           #:first-shown))

(in-package #:almighty-bolt/test-support/screen)

;;; An app shown with no window and worked as a person would: made as the host makes it, clicked, typed
;;; into, and read back from what it draws and from what a screen reader is told. The tests of the library
;;; and of the design systems use this package whole. (The text is read back from the display list, in which
;;; the fake context draws a character as a command whose parameter is its code.)

(defstruct (screen (:constructor %make-screen (app context list state)))
  app context list state
  ;; What the host does after it has presented a frame (tell a screen reader), if anything.
  (after-draw nil))

(defun show (constructor &key (height 320f0))
  "Make the app of CONSTRUCTOR with a store for its state, as OPEN-APP does, and draw its first
frame, in a window HEIGHT points high."
  (let* ((state (core:make-kept-state))
         (instance (core:with-kept-state (state) (app:make-app-instance constructor)))
         (screen (%make-screen instance (fake:make-fake-context :width 360f0 :height height)
                               (core:make-display-list :capacity 16384) state)))
    (draw screen)
    screen))

(defun draw (screen)
  (core:settle-frame (screen-app screen) (screen-context screen) (screen-list screen))
  (when (screen-after-draw screen)
    (funcall (screen-after-draw screen))))

(defun pointer (screen kind x y &key button (buttons 0) (clicks 1))
  "An event of the pointer at X, Y; CLICKS is which press in a row a press is (2 for the second of a
double-click)."
  (core:handle-event (screen-app screen)
                     (core:make-pointer-event :timestamp 0 :kind kind :x (float x 1d0)
                                              :y (float y 1d0) :button button :buttons buttons
                                              :click-count (if (eq kind :move) 0 clicks)))
  (draw screen))

(defun click (screen id)
  (multiple-value-bind (x y width height) (core:lookup-target (screen-app screen) id)
    (assert x () "Nothing on the screen has the id ~s." id)
    (let ((px (+ x (/ width 2))) (py (+ y (/ height 2))))
      (pointer screen :move px py)
      (pointer screen :down px py :button 0 :buttons 1)
      (pointer screen :up px py :button 0))))

(defun key (screen key &rest modifiers)
  "Press KEY (a character or a key code) with MODIFIERS (:shortcut, :shift, and :word, the key of
moving by a word: Option on a Mac, Control elsewhere)."
  (core:handle-event (screen-app screen)
                     (core:make-key-event :timestamp 0 :kind :down :logical-key key
                                          :modifiers (logior (if (member :shortcut modifiers)
                                                                 core:+modifier-shortcut+ 0)
                                                             (if (member :shift modifiers)
                                                                 core:+modifier-shift+ 0)
                                                             (if (member :word modifiers)
                                                                 core:+modifier-word+ 0))))
  (draw screen))

(defun type-text (screen string)
  (loop :for character :across string
        :do (core:handle-event (screen-app screen)
                               (core:make-key-event :timestamp 0 :kind :down
                                                    :logical-key character :modifiers 0))
            (draw screen)))

(defun text-in (screen id)
  "The characters drawn inside the rectangle of the control ID."
  (multiple-value-bind (left top width height) (core:lookup-target (screen-app screen) id)
    (let ((list (screen-list screen)))
      (coerce (loop :for index :below (core:display-list-count list)
                    :when (and (= (core:display-list-kind list index) core:+command-glyph+)
                               (<= left (core:display-list-x list index) (+ left width -1))
                               (<= top (core:display-list-y list index) (+ top height -1)))
                      :collect (code-char (round (core:display-list-parameter list index))))
              'string))))

(defun screen-session (screen)
  "The machine interface's session on SCREEN, a stand-in for a window."
  (m:make-session :app (lambda () (screen-app screen))
                  :deliver (lambda (event)
                             (core:handle-event (screen-app screen) event)
                             (draw screen))
                  :settle (lambda () (dotimes (i 4) (draw screen)))
                  :on-main #'funcall))

(defun node-of (screen id)
  (first (s:find-nodes (core:accessibility-tree (screen-app screen)) :id id)))

(defun offset-of (screen id)
  (s:node-property (node-of screen id) :offset))

(defun rest-on (screen id)
  "Move the pointer to the middle of ID."
  (destructuring-bind (x y w h) (s:node-bounds (node-of screen id))
    (pointer screen :move (+ x (/ w 2)) (+ y (/ h 2)))))

(defmacro with-clock ((clock) &body body)
  `(let ((,clock (core:make-virtual-clock 1000000000)))
     (core:with-time-source ((core:virtual-clock-source ,clock))
       ,@body)))

;;; The caret's blink. It shows for 530 ms and then not for as long.

(defun tooltip-of (screen)
  (first (s:find-nodes (core:accessibility-tree (screen-app screen)) :role :tooltip)))

(defun last-over (screen x y wanted)
  "The color of the last command that covers the point X, Y, is drawn inside every clip it is in, and that
WANTED, called with its kind, its color and its place in the list, is true of; or NIL."
  (let ((list (screen-list screen)) (clips '()) (found nil))
    (flet ((over (index)
             (let ((left (core:display-list-x list index)) (top (core:display-list-y list index)))
               (and (<= left x) (< x (+ left (core:display-list-width list index)))
                    (<= top y) (< y (+ top (core:display-list-height list index)))))))
      (dotimes (index (core:display-list-count list) found)
        (let ((kind (core:display-list-kind list index)) (color (core:display-list-color list index)))
          (cond ((= kind core:+command-clip+) (push index clips))
                ((= kind core:+command-unclip+) (pop clips))
                ((and (over index) (every #'over clips) (funcall wanted kind color index))
                 (setf found color))))))))

(defun color-at (screen x y)
  "The color of the last rectangle on SCREEN's display list that covers the point X, Y and is drawn
inside every clip it is in, NIL if none does. (A point away from the corners of a rounded one.)"
  (last-over screen x y (lambda (kind color index)
                          (declare (ignore color index))
                          (or (= kind core:+command-rect+) (= kind core:+command-rounded-rect+)))))

(defun ground-at (screen x y)
  "The color of the ground at the point X, Y: of the last thing there that nothing shows through, a
rectangle or a face, which goes from one color to another and whose color is the one at its top."
  (last-over screen x y (lambda (kind color index)
                          (declare (ignore index))
                          (and (= (ldb (byte 8 0) color) 255)
                               (or (= kind core:+command-rect+) (= kind core:+command-rounded-rect+)
                                   (= kind core:+command-rounded-gradient+))))))

(defun edge-at (screen x y)
  "The color of the last line round something that the point X, Y is on, or NIL if it is on none."
  (let ((list (screen-list screen)))
    (last-over screen x y
               (lambda (kind color index)
                 (declare (ignore color))
                 (let ((width (core:stroke-width-of kind))
                       (left (core:display-list-x list index)) (top (core:display-list-y list index)))
                   (and width
                        (not (and (<= (+ left width) x)
                                  (< x (- (+ left (core:display-list-width list index)) width))
                                  (<= (+ top width) y)
                                  (< y (- (+ top (core:display-list-height list index)) width))))))))))

(defun middle-ground (screen id)
  "The color of the ground in the middle of the control ID, such as a button's, under its words."
  (multiple-value-bind (x y width height) (core:lookup-target (screen-app screen) id)
    (ground-at screen (+ x (/ width 2)) (+ y (/ height 2)))))

(defun same-theme-p (a b)
  (every (lambda (setting) (equal (bolt:theme-setting a setting) (bolt:theme-setting b setting)))
         bolt:+theme-settings+))

;;; --- what is drawn ---

(defun show-sized (constructor width height)
  (let* ((state (core:make-kept-state))
         (instance (core:with-kept-state (state) (app:make-app-instance constructor)))
         (screen (%make-screen instance (fake:make-fake-context :width width :height height)
                               (core:make-display-list :capacity 16384) state)))
    (draw screen)
    screen))

(defmacro show-one ((theme &key (width 300f0) (height 200f0)) &body body)
  "A screen that shows the widget BODY describes in THEME, 20 points from the top left."
  `(show-sized (lambda () (lambda () (bolt:with-theme (,theme) (bolt:padding (:all 20) ,@body)))) ,width ,height))

(defun commands-of (screen)
  "What SCREEN draws, each a list of its kind, x, y, width, height, corner radius and color."
  (let ((list (screen-list screen)))
    (loop :for i :below (core:display-list-count list)
          :collect (list (core:display-list-kind list i)
                         (core:display-list-x list i) (core:display-list-y list i)
                         (core:display-list-width list i) (core:display-list-height list i)
                         (core:display-list-parameter list i) (core:display-list-color list i)))))

(defun commands-over (screen id)
  "What SCREEN draws that starts in the box of ID, as COMMANDS-OF has it."
  (destructuring-bind (x y w h) (box-of screen id)
    (loop :for command :in (commands-of screen)
          :when (and (<= x (second command)) (< (second command) (+ x w))
                     (<= y (third command)) (< (third command) (+ y h)))
            :collect command)))

(defun of-kind (kind commands)
  (remove kind commands :key #'first :test #'/=))

(defun edge-strokes (commands)
  (remove-if-not (lambda (command) (> (first command) core:+command-rounded-stroke+)) commands))

(defun box-of (screen id)
  (multiple-value-list (core:lookup-target (screen-app screen) id)))

(defun hold-at (screen id state)
  "Put the pointer on ID for STATE: :normal (not on it), :hover, or :pressed."
  (destructuring-bind (x y w h) (box-of screen id)
    (declare (ignore w h))
    (ecase state
      (:normal (pointer screen :move 1 1))
      (:hover (pointer screen :move (+ x 4) (+ y 4)))
      (:pressed (pointer screen :move (+ x 4) (+ y 4))
       (pointer screen :down (+ x 4) (+ y 4) :button 0 :buttons 1)))))

(defun has-command-kind-p (list kind)
  (loop :for i :below (core:display-list-count list)
        :thereis (= (core:display-list-kind list i) kind)))

(defun command-color-in (list kind x y w h)
  (loop :for i :below (core:display-list-count list)
        :when (and (= (core:display-list-kind list i) kind)
                   (<= x (core:display-list-x list i))
                   (< (core:display-list-x list i) (+ x w))
                   (<= y (core:display-list-y list i))
                   (< (core:display-list-y list i) (+ y h)))
          :return (core:display-list-color list i)))

(defun near-gray-p (color level)
  "True if each channel of COLOR is within 2 of LEVEL."
  (multiple-value-bind (r g b) (bolt:unpack-color color)
    (every (lambda (channel) (<= (abs (- channel level)) 2)) (list r g b))))

(defparameter +square-icon+
  (bolt:make-image 16 16 (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 255) :scale 2))

(defun show-pressable (theme look)
  "A screen that shows what is pressed as LOOK, with the id :go and the words Go, in THEME."
  (show-one (theme)
    (ecase look
      ((:primary :secondary :plain) (bolt:button "Go" :id :go :style look))
      (:icon (bolt:button "Go" :id :go :icon +square-icon+))
      (:off (bolt:button "Go" :id :go :enabled nil))
      (:pressable (bolt:pressable (:id :go :all 6) (bolt:label "Go" :id :words)))
      (:look-button (bolt:pressable (:id :go :all 6 :look :button) (bolt:label "Go" :id :words)))
      (:colored (bolt:pressable (:id :go :all 6 :color "#ddeeff") (bolt:label "Go" :id :words)))
      (:glass (bolt:pressable (:id :go :all 6 :color "#00000020") (bolt:label "Go" :id :words)))
      (:toggle (bolt:pressable (:id :go :all 6 :selected t) (bolt:label "Go" :id :words)))
      (:menu (bolt:menu-button "Go" '("New" "Open") :id :go))
      (:dropdown (bolt:dropdown '("Go" "Come") 0 :id :go))
      (:field (bolt:dropdown '("Go" "Come") 0 :id :go :style :field))
      (:plain-dropdown (bolt:dropdown '("Go" "Come") 0 :id :go :style :plain))
      (:tabs (bolt:tabs '("Go" "Come") 0 :id :go))
      (:bare-tabs (bolt:tabs '("Go" "Come") 0 :id :go :rule nil))
      (:segments (bolt:choice '("Go" "Come") 0 :id :go :style :segmented))
      (:dark (bolt:pressable (:id :go :all 6 :color "#203050") (bolt:label "Go" :id :words)))
      (:dark-toggle (bolt:pressable (:id :go :all 6 :selected t :selected-color "#203050")
                      (bolt:label "Go" :id :words)))
      (:toggle-off (bolt:pressable (:id :go :all 6 :selected nil) (bolt:label "Go" :id :words)))
      (:checkbox (bolt:checkbox "Go" t :id :go))
      (:switch (bolt:switch "Go" t :id :go))
      (:radio (bolt:choice '("Go" "Come") 0 :id :go)))))

;;; --- apps that show what a theme has to draw ---

(defun make-showcase (theme)
  "An app that shows every widget of the library in THEME, and a dialog and a toast over them."
  (lambda ()
    (bolt:with-theme (theme)
      (bolt:stack (:id :root)
        (bolt:scroll (:id :page :height 1400 :width 800)
          (bolt:padding (:all 16)
            (bolt:column (:gap 10 :cross-align :stretch)
              (bolt:label "Showcase" :id :title :font :heading)
              (bolt:paragraph "Every widget of the library, drawn in one theme." :id :intro)
              (bolt:divider :id :rule)
              (bolt:row (:gap 8)
                (bolt:button "Primary" :id :btn-primary :style :primary)
                (bolt:button "Secondary" :id :btn-secondary :style :secondary)
                (bolt:button "Plain" :id :btn-plain :style :plain)
                (bolt:button "Disabled" :id :btn-disabled :enabled nil))
              (bolt:text-field "Hello" :id :field :width 200)
              (bolt:text-area (format nil "Line 1~%Line 2") :id :area :width 240 :rows 2)
              (bolt:row (:gap 12)
                (bolt:checkbox "Box" t :id :chk-box :style :box)
                (bolt:checkbox "Tick" nil :id :chk-tick :style :tick)
                (bolt:switch "On" t :id :sw))
              (bolt:choice '("One" "Two" "Three") 1 :id :radio)
              (bolt:choice '("List" "Icons" "Columns") 0 :id :seg :style :segmented)
              (bolt:tabs '("General" "Display" "Sound") 1 :id :tabs)
              (bolt:row (:gap 10)
                (bolt:dropdown '("Apple" "Banana") 0 :id :dd-btn :style :button)
                (bolt:dropdown '("One" "Two") 1 :id :dd-field :style :field)
                (bolt:dropdown '("Small" "Large") 0 :id :dd-plain :style :plain)
                (bolt:menu-button "Actions" '("New" "Open") :id :mb))
              (bolt:slider 50 0 100 :id :sl)
              (bolt:slider 40 0 100 :id :sl-line :style :line)
              (bolt:progress 0.65 :id :prog)
              (bolt:spinner :id :spin)
              (bolt:list-box '("Alpha" "Beta" "Gamma" "Delta") 1 :id :lb :rows 3)
              (bolt:tree '("Root" "Child") :id :tr :selected "Root"
                    :children (lambda (n) (if (equal n "Root") '("Sub") nil)))
              (bolt:split (:id :sp :height 40)
                (bolt:label "Left" :id :left)
                (bolt:label "Right" :id :right))
              (bolt:panel (:id :card :all 8)
                (bolt:label "Card" :id :card-text))
              (bolt:pressable (:id :tog :all 6 :selected t)
                (bolt:label "Selected" :id :tog-text))
              (bolt:dialog (:id :dlg :open t :title "Confirm")
                (bolt:label "Are you sure?" :id :dlg-body))
              (bolt:toast "Saved changes"))))))))

(defun make-barred (theme)
  "Drawn in THEME: a scroll container, a lazy list and a list box, each with more than it shows, whose
right edges are at 220 points; the list box says what is picked in it."
  (bolt:session-let ((picked 1))
    (lambda ()
      (bolt:with-theme (theme)
        (bolt:padding (:all 20)
          (bolt:column (:gap 20)
            (bolt:scroll (:id :scroll :height 140 :width 200 :cross-align :stretch)
              (dotimes (i 40)
                (bolt:panel (:id i :all 0 :color :row-hover :height 20) (bolt:label "In" :id :words))))
            (bolt:lazy-list (i (loop :for i :below 500 :collect i) :id :lazy :height 140 :width 200)
              (bolt:panel (:id :cell :all 0 :color :row-hover :height 20) (bolt:label "Row" :id :words)))
            (multiple-value-bind (index changed)
                (bolt:list-box (loop :for i :below 40 :collect (format nil "Item ~d" i)) picked
                          :id :list :rows 6 :width 200)
              (when changed (setf picked index)))
            (bolt:label (format nil "Picked ~d" picked) :id :picked)))))))

(defun drag-in (screen id x from to)
  "Press at X in the window, FROM points below the top of ID, move to TO points below it, and leave the
button down. Returns where it is, for the release."
  (let ((top (nth-value 1 (core:lookup-target (screen-app screen) id))))
    (pointer screen :move x (+ top from))
    (pointer screen :down x (+ top from) :button 0 :buttons 1)
    (unless (= from to)
      (pointer screen :move x (+ top to) :buttons 1))
    (+ top to)))

(defun first-shown (screen id)
  (s:node-property (node-of screen id) :first-visible))

(defun make-typing-in (kind theme)
  "An app with a button and what is typed in, a :FIELD, a :COMBO or an :AREA, in THEME."
  (lambda ()
    (bolt:session-let ((text "Ada"))
      (lambda ()
        (bolt:with-theme (theme)
          (bolt:column (:id :page)
            (bolt:button "Go" :id :go)
            (setf text (values (ecase kind
                                 (:field (bolt:text-field text :id :typed))
                                 (:combo (bolt:combo-box text '() :id :typed))
                                 (:area (bolt:text-area text :id :typed :width 200 :rows 3)))))))))))
