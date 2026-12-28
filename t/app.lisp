(defpackage #:almighty-bolt/t/app
  ;; This package uses the public one, whole: a symbol that the public package exports and that
  ;; Common Lisp or the test framework also has would be a conflict, and fail here.
  (:use #:cl #:lisp-unit2 #:almighty-bolt)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:app #:almighty-bolt/app)
                    (#:s #:almighty-bolt/ui/semantics)
                    (#:m #:almighty-bolt/machine)
                    (#:fake #:almighty-bolt/test-support/fake-context)
                    (#:counter #:almighty-bolt-examples/counter)
                    (#:todo #:almighty-bolt-examples/todo)
                    (#:gallery #:almighty-bolt-examples/gallery)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:style #:almighty-bolt/ui/style)
                    (#:host #:almighty-bolt/host)
                    ;; The tests that read what VoiceOver reads, press keys through AppKit or draw
                    ;; with Metal are the Mac's (#+darwin); the rest run on every platform.
                    #+darwin (#:macos-host #:almighty-bolt/platform/macos/host)
                    #+darwin (#:device #:almighty-bolt/render/metal/device)
                    #+darwin (#:target #:almighty-bolt/render/metal/target)
                    #+darwin (#:renderer #:almighty-bolt/render/metal/renderer)
                    #+darwin (#:atlas #:almighty-bolt/render/metal/glyph-atlas)
                    #+darwin (#:image-atlas #:almighty-bolt/render/metal/image-atlas)
                    #+darwin (#:objc #:almighty-bolt/platform/macos/objc)
                    #+darwin (#:window #:almighty-bolt/platform/macos/window)
                    #+darwin (#:view #:almighty-bolt/platform/macos/view)
                    #+darwin (#:a11y #:almighty-bolt/platform/macos/accessibility)
                    #+win32 (#:uia #:almighty-bolt/platform/windows/uia)
                    #+win32 (#:com #:almighty-bolt/platform/windows/com)
                    (#:screen-reader #:almighty-bolt/screen-reader)))

(in-package #:almighty-bolt/t/app)

;;; A person's first hour with the library: the example apps, which use only the public package, are
;;; made as the host makes them, shown, clicked, typed into and made again. Events in, what is shown
;;; out (the text is read back from the display list, in which the fake context draws a character as
;;; a command whose parameter is its code).

(defstruct (screen (:constructor %make-screen (app context list state)))
  app context list state
  ;; What the host does after it has presented a frame (tell a screen reader), if anything.
  (after-draw nil))

(defun show (constructor)
  "Make the app of CONSTRUCTOR with a store for its state, as OPEN-APP does, and draw its first
frame."
  (let* ((state (core:make-kept-state))
         (instance (core:with-kept-state (state) (app:make-app-instance constructor)))
         (screen (%make-screen instance (fake:make-fake-context :width 360f0 :height 320f0)
                               (core:make-display-list :capacity 8192) state)))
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
    (assert-true x id)
    (let ((px (+ x (/ width 2))) (py (+ y (/ height 2))))
      (pointer screen :move px py)
      (pointer screen :down px py :button 0 :buttons 1)
      (pointer screen :up px py :button 0))))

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

(define-test the-counter-shows-its-count-and-counts-clicks ()
  (let ((screen (show 'counter:make-counter)))
    (assert-equal "0" (text-in screen :count))
    (click screen :count-button)
    (click screen :count-button)
    (assert-equal "2" (text-in screen :count))))

(define-test the-counter-made-again-by-new-code-keeps-its-count ()
  (let ((screen (show 'counter:make-counter)))
    (click screen :count-button)
    (click screen :count-button)
    (click screen :count-button)
    (let ((new (core:with-kept-state ((screen-state screen))
                 (app:make-app-instance 'counter:make-counter))))
      (core:inherit-state new (screen-app screen))
      (setf (screen-app screen) new)
      (draw screen)
      (assert-equal "3" (text-in screen :count)))))

(define-test the-list-adds-a-thing-written-in-its-field-and-counts-what-is-left ()
  (let ((screen (show 'todo:make-todo)))
    (assert-equal "2 left" (text-in screen :left))
    (click screen :draft)
    (type-text screen "Water the plants")
    (click screen :add)
    (assert-equal "3 left" (text-in screen :left))
    (assert-equal "Water the plants" (text-in screen 4))))

(define-test return-in-the-field-adds-the-thing-too ()
  (let ((screen (show 'todo:make-todo)))
    (click screen :draft)
    (type-text screen "Feed the cat")
    (type-text screen (string #\Return))
    (assert-equal "3 left" (text-in screen :left))
    (assert-equal "Feed the cat" (text-in screen 4))
    (assert-equal "" (text-in screen :draft))))

(define-test checking-a-thing-off-leaves-one-less ()
  (let ((screen (show 'todo:make-todo)))
    (click screen 2)
    (assert-equal "1 left" (text-in screen :left))
    (click screen 1)
    (assert-equal "2 left" (text-in screen :left))))

(defun screen-session (screen)
  "The machine interface's session on SCREEN, a stand-in for a window."
  (m:make-session :app (lambda () (screen-app screen))
                  :deliver (lambda (event)
                             (core:handle-event (screen-app screen) event)
                             (draw screen))
                  :settle (lambda () (dotimes (i 4) (draw screen)))
                  :on-main #'funcall))

(define-test an-agent-checks-things-off-and-adds-one-with-the-keyboard ()
  (let* ((screen (show 'todo:make-todo))
         (session (screen-session screen)))
    (assert-equal "2 left" (text-in screen :left))
    (m:set-value session t :role :checkbox :name "Open a window from the REPL")
    (assert-equal "1 left" (text-in screen :left))
    (m:set-value session t :role :checkbox :name "Open a window from the REPL")
    (assert-equal "1 left" (text-in screen :left))     ; already as wanted: no press
    (m:set-value session nil :role :checkbox :name "Read the README")
    (assert-equal "2 left" (text-in screen :left))
    (m:type-text session "Feed the cat" :id :draft)
    (m:press-key session :return)
    (assert-equal "3 left" (text-in screen :left))
    (assert-equal "Feed the cat" (text-in screen 4))
    (assert-equal "" (s:node-value (m:find-node session :id :draft)))))

;;; --- a switch, choices one under another, a spinner ---

(defun make-settings ()
  (session-let ((wifi nil) (delivery 0) (busy t))
    (lambda ()
      (column (:gap 8)
        (multiple-value-bind (on changed) (switch "Wi-Fi" wifi :id :wifi)
          (when changed (setf wifi on)))
        (label (if wifi "On" "Off") :id :wifi-note)
        (label "Delivery" :id :delivery-label)
        (multiple-value-bind (index changed)
            (choice '("Standard" "Express" "Collect") delivery :id :delivery
                    :labelled-by :delivery-label :direction :vertical)
          (when changed (setf delivery index)))
        (when busy
          (spinner :id :working))))))

(define-test a-switch-turns-on-and-off-by-the-pointer-and-the-space-bar ()
  (let* ((screen (show 'make-settings))
         (session (screen-session screen)))
    (assert-eq :switch (s:node-role (node-of screen :wifi)))
    (assert-equal "Wi-Fi" (s:node-name (node-of screen :wifi)))
    (assert-eq nil (s:node-value (node-of screen :wifi)))
    (click screen :wifi)
    (assert-equal "On" (text-in screen :wifi-note))
    (assert-true (s:node-property (node-of screen :wifi) :checked))
    (m:press-key session :tab)
    (m:press-key session :space)
    (assert-equal "Off" (text-in screen :wifi-note))
    (m:set-value session t :id :wifi)
    (assert-equal "On" (text-in screen :wifi-note))))

(define-test a-choice-that-goes-down-has-its-options-one-under-another ()
  (let* ((screen (show 'make-settings))
         (session (screen-session screen))
         (bounds (s:node-property (node-of screen :delivery) :option-bounds)))
    (assert-eq :vertical (s:node-property (node-of screen :delivery) :direction))
    ;; One left edge, each lower than the one before.
    (assert-equal 1 (length (remove-duplicates (mapcar #'first bounds))))
    (assert-true (apply #'< (mapcar #'second bounds)))
    (m:set-value session "Collect" :id :delivery)
    (assert-equal "Collect" (s:node-value (node-of screen :delivery)))
    ;; The switch, then the choice. (A press does not give a choice the keyboard.)
    (m:press-key session :tab)
    (m:press-key session :tab)
    (m:press-key session :up)
    (assert-equal "Express" (s:node-value (node-of screen :delivery)))))

(defun spinner-colors (screen)
  "The colours of what is drawn in the spinner's place, in order."
  (multiple-value-bind (left top width height) (core:lookup-target (screen-app screen) :working)
    (let ((list (screen-list screen)))
      (loop :for index :below (core:display-list-count list)
            :when (and (<= left (core:display-list-x list index) (+ left width))
                       (<= top (core:display-list-y list index) (+ top height)))
              :collect (core:display-list-color list index)))))

(define-test a-spinner-goes-round-as-time-passes-and-asks-for-the-frames-it-needs ()
  (let ((clock (core:make-virtual-clock 0)))
    (core:with-time-source ((core:virtual-clock-source clock))
      (let* ((screen (show 'make-settings))
             (before (spinner-colors screen)))
        (assert-eq :busy-indicator (s:node-role (node-of screen :working)))
        (assert-true (core:take-frame-request (screen-context screen)))
        (assert-equal 8 (length before))
        ;; A tenth of a second is a step round.
        (core:advance-virtual-clock clock 100000000)
        (draw screen)
        (let ((after (spinner-colors screen)))
          (assert-false (equal before after))
          (assert-equal (append (last before) (butlast before)) after))))))

;;; --- a dropdown, and the layer that its menu floats on ---

(defun make-picker ()
  "A dropdown of sizes, what it says, and a button that counts its presses."
  (session-let ((size 1) (presses 0))
    (lambda ()
      (column (:gap 8)
        ;; Above the dropdown, so that its menu (below it) is not over the button.
        (when (button "Press" :id :press)
          (incf presses))
        (label (format nil "~d presses" presses) :id :presses)
        (label "Size" :id :size-label)
        (multiple-value-bind (index changed)
            (dropdown '("Small" "Medium" "Large") size :id :size :labelled-by :size-label)
          (when changed (setf size index)))))))

(defun menu-of (screen)
  (first (s:find-nodes (core:accessibility-tree (screen-app screen)) :role :menu)))

(defun menu-rows (screen)
  (let ((menu (menu-of screen)))
    (and menu (mapcar #'s:node-name (s:node-children menu)))))

(define-test a-dropdown-opens-a-menu-under-it-and-a-row-of-it-chooses ()
  (let* ((screen (show 'make-picker))
         (session (screen-session screen)))
    (assert-eq :pop-up-button (s:node-role (node-of screen :size)))
    (assert-equal "Medium" (s:node-value (node-of screen :size)))
    (assert-eq nil (menu-of screen))
    (m:click session :id :size)
    (assert-true (s:node-property (node-of screen :size) :expanded))
    (assert-equal '("Small" "Medium" "Large") (menu-rows screen))
    ;; The one it shows is marked, and the menu is below the dropdown.
    (assert-equal '("Medium")
                  (mapcar #'s:node-name
                          (remove-if-not (lambda (row) (s:node-property row :checked))
                                         (s:node-children (menu-of screen)))))
    (destructuring-bind (x y w h) (s:node-bounds (node-of screen :size))
      (declare (ignore x w))
      (assert-true (>= (second (s:node-bounds (menu-of screen))) (+ y h))))
    (m:click session :role :menu-item :name "Large")
    (assert-equal "Large" (s:node-value (node-of screen :size)))
    (assert-eq nil (menu-of screen))
    (m:set-value session "Small" :id :size)
    (assert-equal "Small" (s:node-value (node-of screen :size)))))

(define-test a-press-outside-an-open-menu-closes-it-and-goes-nowhere-else ()
  (let* ((screen (show 'make-picker))
         (session (screen-session screen)))
    (m:click session :id :size)
    (assert-true (menu-of screen))
    (click screen :press)
    (assert-eq nil (menu-of screen))
    (assert-equal "0 presses" (s:node-name (node-of screen :presses)))
    (assert-equal "Medium" (s:node-value (node-of screen :size)))
    (click screen :press)
    (assert-equal "1 presses" (s:node-name (node-of screen :presses)))))

(define-test the-keys-open-a-dropdown-move-in-its-menu-choose-and-close-it ()
  (let* ((screen (show 'make-picker))
         (session (screen-session screen)))
    ;; The button, then the dropdown.
    (m:press-key session :tab)
    (m:press-key session :tab)
    (m:press-key session :space)
    (assert-true (menu-of screen))
    (m:press-key session :escape)
    (assert-eq nil (menu-of screen))
    (assert-equal "Medium" (s:node-value (node-of screen :size)))
    (m:press-key session :down)
    (m:press-key session :down)
    (assert-equal '("Large")
                  (mapcar #'s:node-name
                          (remove-if-not (lambda (row) (s:node-property row :highlighted))
                                         (s:node-children (menu-of screen)))))
    (m:press-key session :return)
    (assert-eq nil (menu-of screen))
    (assert-equal "Large" (s:node-value (node-of screen :size)))))

(define-test what-an-open-menu-draws-changes-with-its-highlight-and-goes-when-it-closes ()
  (let* ((screen (show 'make-picker))
         (session (screen-session screen)))
    (flet ((drawn () (core:display-list-hash (screen-list screen))))
      ;; The keyboard on the dropdown, its menu closed.
      (m:press-key session :tab)
      (m:press-key session :tab)
      (let ((closed (drawn)))
        (m:press-key session :space)
        (let ((open (drawn)))
          (assert-false (eql closed open))
          ;; Only the highlight moves, a row down.
          (m:press-key session :down)
          (let ((moved (drawn)))
            (assert-false (eql open moved))
            (m:press-key session :up)
            (assert-eql open (drawn)))
          (m:press-key session :escape)
          (assert-eql closed (drawn))
          (m:press-key session :space)
          (assert-eql open (drawn)))))))

(defun make-picker-in-a-scroll ()
  (lambda ()
    (scroll (:id :page :height 200)
      (column (:gap 8)
        (dropdown '("Small" "Medium" "Large") 0 :id :size)
        (dotimes (i 30) (label (format nil "Line ~d" i) :id i))))))

(define-test the-wheel-over-an-open-menu-does-not-scroll-what-is-under-it ()
  (let* ((screen (show 'make-picker-in-a-scroll))
         (session (screen-session screen)))
    (m:click session :id :size)
    (m:scroll session :role :menu-item :name "Medium" :dy -3)
    (assert-eql 0f0 (offset-of screen :page))
    (assert-true (menu-of screen))))

(defun make-pickers-in-rows ()
  "Three rows, each with a dropdown called :size: each has a menu of its own."
  (session-let ((sizes (list 0 0 0)))
    (lambda ()
      (column (:gap 4)
        (dotimes (i 3)
          (row (:id i :gap 8)
            (multiple-value-bind (index changed) (dropdown '("Small" "Large") (nth i sizes) :id :size)
              (when changed (setf (nth i sizes) index)))))))))

(define-test dropdowns-with-one-id-in-different-rows-each-have-their-own-menu ()
  (let* ((screen (show 'make-pickers-in-rows))
         (session (screen-session screen))
         (dropdowns (s:find-nodes (core:accessibility-tree (screen-app screen)) :role :pop-up-button)))
    (multiple-value-bind (x y) (destructuring-bind (x y w h) (s:node-bounds (second dropdowns))
                                 (values (+ x (/ w 2)) (+ y (/ h 2))))
      (pointer screen :move x y)
      (pointer screen :down x y :button 0 :buttons 1)
      (pointer screen :up x y :button 0))
    (m:click session :role :menu-item :name "Large")
    (assert-equal '("Small" "Large" "Small")
                  (mapcar #'s:node-value
                          (s:find-nodes (core:accessibility-tree (screen-app screen))
                                        :role :pop-up-button)))))

;;; --- a menu button and a context menu ---

(defun make-actions ()
  "A menu button of commands, an area with a context menu holding a label and a button that counts
its presses, a label outside the area, and what was chosen last."
  (session-let ((last "Nothing") (presses 0))
    (lambda ()
      (column (:gap 8)
        (let ((chosen (menu-button "Actions" '("Rename" "Duplicate" "Delete") :id :actions)))
          (when chosen (setf last chosen)))
        (let ((chosen (context-menu (:id :area :items '("Cut" "Copy" "Paste"))
                        (label "Right-click here" :id :inside)
                        (when (button (format nil "Pressed ~d" presses) :id :press)
                          (incf presses)))))
          (when chosen (setf last chosen)))
        (label "Not in the area" :id :outside)
        (label last :id :last)))))

(define-test a-menu-button-opens-a-menu-of-commands-and-says-which-was-chosen ()
  (let* ((screen (show 'make-actions))
         (session (screen-session screen)))
    (assert-eq :menu-button (s:node-role (node-of screen :actions)))
    (m:click session :id :actions)
    (assert-true (s:node-property (node-of screen :actions) :expanded))
    (assert-equal '("Rename" "Duplicate" "Delete") (menu-rows screen))
    ;; Commands: none is marked as chosen.
    (assert-false (some (lambda (row) (s:node-property row :checked))
                        (s:node-children (menu-of screen))))
    (m:click session :role :menu-item :name "Delete")
    (assert-equal "Delete" (s:node-name (node-of screen :last)))
    (assert-eq nil (menu-of screen))))

(define-test a-secondary-press-in-the-area-opens-its-menu-where-the-pointer-is ()
  (let* ((screen (show 'make-actions))
         (session (screen-session screen)))
    (m:secondary-click session :id :outside)
    (assert-eq nil (menu-of screen))
    (m:secondary-click session :id :inside)
    (assert-equal '("Cut" "Copy" "Paste") (menu-rows screen))
    ;; Its top left is where the pointer was, the middle of the label.
    (destructuring-bind (x y w h) (s:node-bounds (node-of screen :inside))
      (assert-equal (list (+ x (/ w 2)) (+ y (/ h 2)))
                    (subseq (s:node-bounds (menu-of screen)) 0 2)))
    (m:click session :role :menu-item :name "Copy")
    (assert-equal "Copy" (s:node-name (node-of screen :last)))))

#+darwin                                ; elsewhere a press with Control down is a press
(define-test a-control-press-on-a-button-in-the-area-opens-the-menu-and-does-not-press-it ()
  (let ((screen (show 'make-actions)))
    (destructuring-bind (x y w h) (s:node-bounds (node-of screen :press))
      (let ((px (+ x (/ w 2))) (py (+ y (/ h 2))))
        (pointer screen :move px py)
        (dolist (kind '(:down :up))
          (core:handle-event (screen-app screen)
                             (core:make-pointer-event :timestamp 0 :kind kind :x (float px 1d0)
                                                      :y (float py 1d0) :button 0
                                                      :buttons (if (eq kind :down) 1 0)
                                                      :modifiers core:+modifier-control+
                                                      :click-count 1))
          (draw screen))))
    (assert-equal '("Cut" "Copy" "Paste") (menu-rows screen))
    (assert-equal "Pressed 0" (s:node-name (node-of screen :press)))))

;;; --- tooltips ---

(defun make-tips ()
  (session-let ((saves 0))
    (lambda ()
      (column (:gap 8)
        (when (button "Save" :id :save :tooltip "Save the document")
          (incf saves))
        (label "Plain words" :id :plain :tooltip "A label can have one too")
        (button "Locked" :id :locked :enabled nil :tooltip "Not now")
        (button "No tip" :id :no-tip)
        (label (format nil "~d saves" saves) :id :saves)))))

(defun tooltip-of (screen)
  (first (s:find-nodes (core:accessibility-tree (screen-app screen)) :role :tooltip)))

(defun rest-on (screen id)
  "Move the pointer to the middle of ID."
  (destructuring-bind (x y w h) (s:node-bounds (node-of screen id))
    (pointer screen :move (+ x (/ w 2)) (+ y (/ h 2)))))

(defmacro with-clock ((clock) &body body)
  `(let ((,clock (core:make-virtual-clock 1000000000)))
     (core:with-time-source ((core:virtual-clock-source ,clock))
       ,@body)))

;;; The caret's blink. It shows for 530 ms and then not for as long.

(defun make-typing-in (kind &optional (theme :light))
  (lambda ()
    (session-let ((text "Ada"))
      (lambda ()
        (with-theme (theme)
          (column (:id :page)
            (button "Go" :id :go)
            (setf text (values (ecase kind
                                 (:field (text-field text :id :typed))
                                 (:combo (combo-box text '() :id :typed))
                                 (:area (text-area text :id :typed :width 200 :rows 3)))))))))))

(define-test a-caret-blinks-and-shows-while-its-text-changes ()
  (dolist (theme '(:light :aqua :system-6 :genera :almighty :almighty-lisp :almighty-dark :studio))
    (dolist (kind '(:field :combo :area))
      (with-clock (clock)
        (let* ((screen (show (make-typing-in kind theme)))
               (context (screen-context screen))
               (hidden nil))
          (labels ((pass (ms)
                     ;; MS later, the frame a window would make then if one was asked for by then.
                     (core:advance-virtual-clock clock (* ms 1000000))
                     (let ((at (core:context-frame-at context)))
                       (when (and at (<= at (core:now-ns)))
                         (draw screen))))
                   (count-drawn () (length (commands-of screen)))
                   (shown-p () (> (count-drawn) hidden)))
            (assert-eq nil (core:context-frame-at context) theme kind)
            (key screen #\Tab)
            (key screen #\Tab)
            (let ((showing (count-drawn)))
              (core:take-frame-request context)
              (pass 500)
              (assert-eql showing (count-drawn) theme kind)
              (pass 31)
              (setf hidden (count-drawn))
              (assert-true (< hidden showing) theme kind)
              (pass 530)
              (assert-eql showing (count-drawn) theme kind))
            ;; It rests between: it asks for a frame then, not for the next one.
            (assert-false (core:take-frame-request context) theme kind)
            (pass 530)
            (assert-false (shown-p) theme kind)
            ;; It shows at once when it moves, and when something is typed, and for the whole time.
            (key screen core:+key-left+)
            (assert-true (shown-p) theme kind)
            (pass 531)
            (assert-false (shown-p) theme kind)
            (type-text screen "b")
            (incf hidden)
            (assert-true (shown-p) theme kind)
            (pass 500)
            (assert-true (shown-p) theme kind)
            (pass 31)
            (assert-false (shown-p) theme kind)
            ;; Without the keyboard, nothing is asked for.
            (key screen #\Tab core:+modifier-shift+)
            (assert-eq nil (core:context-frame-at context) theme kind)))))))

(define-test a-tooltip-comes-when-the-pointer-has-rested-on-its-widget ()
  (with-clock (clock)
    (let ((screen (show 'make-tips)))
      (assert-equal "Save the document" (s:node-help (node-of screen :save)))
      (rest-on screen :save)
      (assert-eq nil (tooltip-of screen))
      ;; It asks for the frames that bring it on time.
      (assert-true (core:take-frame-request (screen-context screen)))
      (core:advance-virtual-clock clock 300000000)
      (draw screen)
      (assert-eq nil (tooltip-of screen))
      (core:advance-virtual-clock clock 300000000)
      (draw screen)
      (assert-equal "Save the document" (s:node-name (tooltip-of screen)))
      ;; Under the button.
      (destructuring-bind (x y w h) (s:node-bounds (node-of screen :save))
        (declare (ignore x w))
        (assert-true (>= (second (s:node-bounds (tooltip-of screen))) (+ y h))))
      ;; Moved onto a widget with none, it goes.
      (rest-on screen :no-tip)
      (core:advance-virtual-clock clock 600000000)
      (draw screen)
      (assert-eq nil (tooltip-of screen)))))

(define-test a-press-puts-a-tooltip-away-until-the-pointer-comes-again ()
  (with-clock (clock)
    (let ((screen (show 'make-tips)))
      (rest-on screen :save)
      (core:advance-virtual-clock clock 600000000)
      (draw screen)
      (assert-true (tooltip-of screen))
      (click screen :save)
      (assert-eq nil (tooltip-of screen))
      (assert-equal "1 saves" (s:node-name (node-of screen :saves)))
      (core:advance-virtual-clock clock 600000000)
      (draw screen)
      (assert-eq nil (tooltip-of screen))
      (rest-on screen :no-tip)
      (rest-on screen :save)
      (core:advance-virtual-clock clock 600000000)
      (draw screen)
      (assert-true (tooltip-of screen)))))

(define-test a-label-and-a-disabled-button-have-tooltips-too ()
  (with-clock (clock)
    (let ((screen (show 'make-tips)))
      (dolist (each '((:plain "A label can have one too") (:locked "Not now")))
        (rest-on screen (first each))
        (core:advance-virtual-clock clock 600000000)
        (draw screen)
        (assert-equal (second each) (s:node-name (tooltip-of screen)))))))

;;; --- popovers and dialogs ---

(defun make-popovers ()
  "A button that opens a popover with a button in it, a label with a popover to its right, both open
at the start, and a button under where the popovers' catchers are that counts its presses."
  (session-let ((details t) (info t) (inner 0) (under 0))
    (lambda ()
      (column (:gap 8)
        ;; Above the popovers, which open below the bar, so that they are not over it.
        (label (format nil "~d under" under) :id :under-count)
        (when (button "Under" :id :under)
          (incf under))
        (row (:id :bar :gap 8)
          (when (button "Details" :id :details)
            (setf details t))
          (when (popover (:id :details-popover :open details :anchor :details)
                  (label "More about it" :id :about)
                  (when (button (format nil "Inner ~d" inner) :id :inner)
                    (incf inner)))
            (setf details nil))
          (label "Info" :id :info)
          (when (popover (:id :info-popover :open info :anchor :info :placement :right)
                  (label "Beside it" :id :beside))
            (setf info nil)))))))

(defun popover-ids (screen)
  (mapcar #'s:node-id (s:find-nodes (core:accessibility-tree (screen-app screen))
                                    :role :popover)))

(define-test two-popovers-can-be-open-at-once-and-each-is-dismissed-by-itself ()
  (let* ((screen (show 'make-popovers))
         (session (screen-session screen)))
    (assert-equal '(:details-popover :info-popover) (popover-ids screen))
    ;; Escape goes to the first; a press outside to the one on top, the last.
    (m:press-key session :escape)
    (assert-equal '(:info-popover) (popover-ids screen))
    (click screen :under)
    (assert-equal '() (popover-ids screen))
    (assert-equal "0 under" (s:node-name (node-of screen :under-count)))))

(define-test a-popover-floats-by-its-anchor-holds-widgets-and-a-press-outside-dismisses-it ()
  (let* ((screen (show 'make-popovers))
         (session (screen-session screen)))
    (m:press-key session :escape)
    (m:press-key session :escape)
    (assert-equal '() (popover-ids screen))
    (m:click session :id :details)
    (assert-equal '(:details-popover) (popover-ids screen))
    (destructuring-bind (x y w h) (s:node-bounds (node-of screen :details))
      (declare (ignore w))
      (let ((bounds (s:node-bounds (node-of screen :details-popover))))
        (assert-equal x (first bounds))
        (assert-true (>= (second bounds) (+ y h)))))
    (m:click session :id :inner)
    (assert-equal "Inner 1" (s:node-name (node-of screen :inner)))
    ;; A press outside, on a button: the popover goes, and the button is not pressed.
    (click screen :under)
    (assert-equal '() (popover-ids screen))
    (assert-equal "0 under" (s:node-name (node-of screen :under-count)))
    (click screen :under)
    (assert-equal "1 under" (s:node-name (node-of screen :under-count)))))

(define-test a-popover-put-to-the-right-is-beside-its-anchor ()
  (let ((screen (show 'make-popovers)))
    (destructuring-bind (x y w h) (s:node-bounds (node-of screen :info))
      (declare (ignore h))
      (assert-equal (list (+ x w) y)
                    (subseq (s:node-bounds (node-of screen :info-popover)) 0 2)))))

(defun make-popover-in-a-scroll ()
  (lambda ()
    (scroll (:id :page :height 200)
      (column (:gap 8)
        (label "Anchor" :id :anchor)
        (popover (:id :tip :open t :anchor :anchor)
          (label "Words" :id :words))
        (dotimes (i 30) (label (format nil "Line ~d" i) :id i))))))

(define-test the-wheel-over-a-popover-in-a-scroll-does-not-scroll-it ()
  (let* ((screen (show 'make-popover-in-a-scroll))
         (session (screen-session screen)))
    (m:scroll session :id :tip :dy -3)
    (assert-eql 0f0 (offset-of screen :page))))

(defun make-confirm ()
  "A field and a button behind a dialog that has two buttons."
  (session-let ((asking t) (answer "none") (behind 0))
    (lambda ()
      (column (:gap 8)
        (text-field "" :id :field)
        (when (button "Behind" :id :behind)
          (incf behind))
        (label (format nil "~a, ~d behind" answer behind) :id :answer)
        (when (dialog (:id :confirm :open asking :title "Delete the file?")
                (label "It cannot be brought back." :id :warning)
                (row (:gap 8)
                  (when (button "Cancel" :id :cancel)
                    (setf asking nil answer "cancel"))
                  (when (button "Delete" :id :delete)
                    (setf asking nil answer "delete"))))
          (setf asking nil answer "escape"))))))

(define-test a-dialog-keeps-the-pointer-and-the-keyboard-and-its-buttons-answer ()
  (let* ((screen (show 'make-confirm))
         (session (screen-session screen)))
    (draw screen)
    (let ((dialog (first (s:find-nodes (core:accessibility-tree (screen-app screen))
                                       :role :dialog))))
      (assert-equal "Delete the file?" (s:node-name dialog))
      ;; In the middle of the window (360 by 320).
      (destructuring-bind (x y w h) (s:node-bounds dialog)
        (assert-true (< (abs (- (+ x (/ w 2)) 180)) 1))
        (assert-true (< (abs (- (+ y (/ h 2)) 160)) 1))))
    ;; The keyboard is in it, and Tab goes round its two buttons only.
    (assert-true (s:node-property (node-of screen :cancel) :focused))
    (m:press-key session :tab)
    (assert-true (s:node-property (node-of screen :delete) :focused))
    (m:press-key session :tab)
    (assert-true (s:node-property (node-of screen :cancel) :focused))
    ;; A press on what is behind goes nowhere.
    (click screen :behind)
    (assert-equal "none, 0 behind" (s:node-name (node-of screen :answer)))
    (m:click session :id :delete)
    (assert-equal "delete, 0 behind" (s:node-name (node-of screen :answer)))
    (assert-eq nil (s:find-nodes (core:accessibility-tree (screen-app screen)) :role :dialog))))

(define-test escape-dismisses-a-dialog ()
  (let* ((screen (show 'make-confirm))
         (session (screen-session screen)))
    (draw screen)
    (m:press-key session :escape)
    (assert-equal "escape, 0 behind" (s:node-name (node-of screen :answer)))))

;;; --- a combo box ---

(defparameter +cities+ '("Amsterdam" "Berlin" "London" "Long Beach" "Lyon" "Madrid"))

(defun make-city ()
  (session-let ((city "") (picked nil))
    (lambda ()
      (column (:gap 8)
        (multiple-value-bind (text changed taken)
            (combo-box city (if (zerop (length city))
                                '()
                                (remove-if-not (lambda (c) (search city c :test #'char-equal))
                                               +cities+))
                       :id :city :width 200)
          (when changed (setf city text picked taken)))
        (label (format nil "~a~:[~;, picked~]" city picked) :id :said)))))

(define-test typing-in-a-combo-box-opens-the-suggestions-that-fit ()
  (let* ((screen (show 'make-city))
         (session (screen-session screen)))
    (assert-eq :combo-box (s:node-role (node-of screen :city)))
    (assert-eq nil (menu-of screen))
    ;; The first letter opens them (the app had none for the empty text).
    (m:type-text session "l" :id :city)
    (assert-equal '("Berlin" "London" "Long Beach" "Lyon") (menu-rows screen))
    (m:type-text session "o")
    (assert-equal '("London" "Long Beach") (menu-rows screen))
    ;; The menu is under the field.
    (destructuring-bind (x y w h) (s:node-bounds (node-of screen :city))
      (declare (ignore w))
      (assert-equal x (first (s:node-bounds (menu-of screen))))
      (assert-true (>= (second (s:node-bounds (menu-of screen))) (+ y h))))
    (m:type-text session "n")
    (assert-equal '("London" "Long Beach") (menu-rows screen))
    (m:type-text session "d")
    (assert-equal '("London") (menu-rows screen))
    (assert-equal "lond" (s:node-name (node-of screen :said)))))

(define-test the-arrows-and-return-or-a-press-take-a-suggestion ()
  (let* ((screen (show 'make-city))
         (session (screen-session screen)))
    (m:type-text session "lo" :id :city)
    (m:press-key session :down)
    (m:press-key session :down)
    (m:press-key session :return)
    (assert-equal "Long Beach, picked" (s:node-name (node-of screen :said)))
    (assert-equal "Long Beach" (s:node-value (node-of screen :city)))
    (assert-eq nil (menu-of screen))
    (m:set-value session "a" :id :city)
    (assert-equal '("Amsterdam" "Long Beach" "Madrid") (menu-rows screen))
    (m:click session :role :menu-item :name "Madrid")
    (assert-equal "Madrid, picked" (s:node-name (node-of screen :said)))))

(define-test escape-closes-the-suggestions-and-space-and-return-still-type ()
  (let* ((screen (show 'make-city))
         (session (screen-session screen)))
    (m:type-text session "l" :id :city)
    (assert-true (menu-of screen))
    (m:press-key session :escape)
    (assert-eq nil (menu-of screen))
    (assert-equal "l" (s:node-value (node-of screen :city)))
    ;; Down opens them again; Return with no row highlighted is the field's, and closes nothing.
    (m:press-key session :down)
    (assert-true (menu-of screen))
    (m:press-key session :up)
    (m:press-key session :up)
    (m:type-text session "o")
    (assert-true (menu-of screen))
    (m:type-text session "ng b")
    (assert-equal "long b" (s:node-value (node-of screen :city)))
    (assert-equal '("Long Beach") (menu-rows screen))
    (m:press-key session :return)
    (assert-equal "long b" (s:node-value (node-of screen :city)))))

;;; --- the system's file panels ---

(defun make-documents ()
  (session-let ((opened "nothing") (saved "nowhere") (opens 0))
    (lambda ()
      (column (:gap 8)
        (let ((path (open-file-dialog :id :open :types '("txt" "md")
                                      :show (button "Open..." :id :open-button))))
          (when path (setf opened path) (incf opens)))
        (label (format nil "~d opens" opens) :id :opens)
        (let ((path (save-file-dialog :id :save :types '("txt") :name "Untitled.txt"
                                      :show (button "Save as..." :id :save-button))))
          (when path (setf saved path)))
        (label (format nil "Opened ~a, saved ~a" opened saved) :id :said)))))

(define-test the-file-panels-are-asked-for-on-a-press-and-give-the-path-back ()
  (let* ((screen (show 'make-documents))
         (asked '()))
    (setf (core:context-file-chooser (screen-context screen))
          (lambda (kind types name)
            (push (list kind types name) asked)
            (ecase kind (:open "/notes/a.txt") (:save "/notes/b.txt"))))
    (assert-eq nil asked)
    (click screen :open-button)
    (assert-equal '((:open ("txt" "md") nil)) asked)
    (assert-equal "Opened /notes/a.txt, saved nowhere" (s:node-name (node-of screen :said)))
    (click screen :save-button)
    (assert-equal '(:save ("txt") "Untitled.txt") (first asked))
    (assert-equal "Opened /notes/a.txt, saved /notes/b.txt" (s:node-name (node-of screen :said)))
    ;; Asked once a press, and the path given back once, however many frames there are.
    (dotimes (i 3) (draw screen))
    (assert-equal 2 (length asked))
    (assert-equal "1 opens" (s:node-name (node-of screen :opens)))))

(define-test a-cancelled-file-panel-gives-nothing-back ()
  (let ((screen (show 'make-documents)))
    ;; With no chooser, a context with no window cancels.
    (click screen :open-button)
    (assert-equal "Opened nothing, saved nowhere" (s:node-name (node-of screen :said)))))

;;; --- toasts ---

(defun make-saver ()
  (session-let ((saves 0))
    (lambda ()
      (column (:gap 8)
        (when (button "Save" :id :save)
          (incf saves)
          (toast (format nil "Saved ~d" saves)))))))

(defun toasts-of (screen)
  (s:find-nodes (core:accessibility-tree (screen-app screen)) :role :toast))

(define-test a-toast-shows-at-the-bottom-for-a-while-and-goes ()
  (with-clock (clock)
    (let ((screen (show 'make-saver)))
      (assert-eq nil (toasts-of screen))
      (click screen :save)
      (let ((toast (first (toasts-of screen))))
        (assert-equal "Saved 1" (s:node-name toast))
        ;; In the middle, 24 points above the bottom of the 360 by 320 window.
        (destructuring-bind (x y w h) (s:node-bounds toast)
          (assert-true (< (abs (- (+ x (/ w 2)) 180)) 1))
          (assert-true (< (abs (- (+ y h) 296)) 1))))
      (assert-true (core:take-frame-request (screen-context screen)))
      (core:advance-virtual-clock clock 2900000000)
      (draw screen)
      (assert-equal 1 (length (toasts-of screen)))
      (assert-true (core:take-frame-request (screen-context screen)))
      (core:advance-virtual-clock clock 200000000)
      (draw screen)
      (assert-eq nil (toasts-of screen))
      (assert-false (core:take-frame-request (screen-context screen))))))

(define-test toasts-stack-the-newer-under-and-a-press-puts-one-away ()
  (with-clock (clock)
    (let* ((screen (show 'make-saver))
           (session (screen-session screen)))
      (click screen :save)
      (core:advance-virtual-clock clock 100000000)
      (click screen :save)
      (let ((toasts (toasts-of screen)))
        (assert-equal '("Saved 1" "Saved 2") (mapcar #'s:node-name toasts))
        (assert-true (< (second (s:node-bounds (first toasts)))
                        (second (s:node-bounds (second toasts))))))
      (m:click session :role :toast :name "Saved 1")
      (assert-equal '("Saved 2") (mapcar #'s:node-name (toasts-of screen))))))

;;; --- the gallery of every widget ---

(defparameter +every-widget+
  ;; What each widget and container that is not only layout is in the semantic tree. A widget added
  ;; to the library is added here and to the gallery (examples/gallery.lisp).
  '((label . :static-text) (paragraph . :paragraph) (button . :button) (text-field . :text-field)
    (text-area . :text-area) (slider . :slider) (choice . :radio-group) (checkbox . :checkbox)
    (list-box . :list) (progress . :progress-bar) (canvas . :canvas) (scrim . :overlay)
    (switch . :switch) (spinner . :busy-indicator) (dropdown . :pop-up-button)
    (menu-button . :menu-button) (popover . :popover) (dialog . :dialog) (toast . :toast)
    (combo-box . :combo-box) (grid . :grid) (pressable . :toggle-button)
    (scroll . :scroll-area) (lazy-list . :scroll-area) (image . :image) (code-view . :text-area)))

(defun roles-in (screen)
  (let ((roles '()))
    (s:walk-nodes (lambda (node) (pushnew (s:node-role node) roles))
                  (core:accessibility-tree (screen-app screen)))
    roles))

(defun scroll-into-sight (session screen container id)
  "Turn the wheel over CONTAINER until the thing ID is not hidden."
  (loop :repeat 100
        :while (s:node-property (node-of screen id) :hidden)
        :do (m:scroll session :id container :dy -2)))

(define-test the-gallery-has-one-of-every-widget ()
  (let* ((screen (show 'gallery:make-gallery))
         (session (screen-session screen)))
    ;; The spinner is there while Busy is on, and the scrim while the overlay shows.
    (scroll-into-sight session screen :page :busy)
    (m:set-value session t :id :busy)
    (scroll-into-sight session screen :page :show-toast)
    (let ((roles '()))
      (flet ((note-roles () (setf roles (union roles (roles-in screen)))))
        (m:click session :id :show-popover)
        (note-roles)
        (m:press-key session :escape)
        (m:click session :id :show-dialog)
        (note-roles)
        (m:click session :id :keep)
        (assert-equal "Kept." (s:node-name (node-of screen :dialog-answer)))
        (m:click session :id :show-toast)
        (note-roles)
        (m:click session :id :show-overlay)
        (note-roles))
      (loop :for (widget . role) :in +every-widget+
            :do (assert-true (member role roles) widget role)))
    (assert-eql 10000 (s:node-property (node-of screen :tasks) :row-count))
    (assert-eq :scroll-area (s:node-role (node-of screen :inner)))
    (m:click session :id :close)
    (assert-false (member :overlay (roles-in screen)))))

(defparameter +every-call+
  ;; Each widget, container and function of the library whose call the gallery shows, under it.
  '(label paragraph button menu-button text-field combo-box text-area slider choice dropdown checkbox
    switch spinner list-box progress canvas scrim spacer divider row column stack padding sized panel center grid
    pressable scroll lazy-list context-menu popover dialog toast open-file-dialog save-file-dialog
    image code-view))

(defun call-of (operator)
  "How OPERATOR is called, as the gallery writes it: its lambda list, without the defaults that only
mean nothing was given (the id that is required, and a pressable that is not a toggle)."
  (labels ((tidy (parameter)
             (if (and (consp parameter)
                      (or (eq (second parameter) :none)
                          (and (consp (second parameter))
                               (string= (first (second parameter)) "REQUIRED-ID"))))
                 (first parameter)
                 parameter)))
    (let* ((list (sb-introspect:function-lambda-list (or (macro-function operator) (fdefinition operator))))
           (list (if (consp (first list))
                     (cons (mapcar #'tidy (first list)) (rest list))
                     (mapcar #'tidy list)))
           ;; Printed in the package the lambda list was read in, which is the operator's own but
           ;; for IMAGE, whose symbol is the image type's too.
           (*package* (symbol-package (if (eq operator 'image) 'label operator)))
           (*print-pretty* nil))
      (format nil "~(bolt:~a~{ ~s~}~)" operator list))))

(define-test the-gallery-shows-how-each-widget-is-called ()
  (let ((screen (show 'gallery:make-gallery))
        (shown '()))
    (s:walk-nodes (lambda (node)
                    (let ((name (s:node-name node)))
                      (when (and (stringp name) (eql 0 (search "(bolt:" name)))
                        (push name shown))))
                  (core:accessibility-tree (screen-app screen)))
    (dolist (operator +every-call+)
      (assert-eql 1 (count (format nil "(~a)" (call-of operator)) shown :test #'string=)
                  operator))
    ;; And no call of something that is not in the list, or that is not called so any more.
    (assert-eql (length +every-call+) (length shown))))

(define-test what-the-gallerys-widgets-return-is-shown-under-them ()
  (let* ((screen (show 'gallery:make-gallery))
         (session (screen-session screen)))
    (flet ((says (id) (s:node-name (node-of screen id))))
      (scroll-into-sight session screen :page :presses)
      (m:click session :id :press)
      (m:click session :id :press)
      (assert-equal "Pressed 2 times." (says :presses))
      ;; What is out of sight is not typed into.
      (handler-case (progn (m:set-value session "" :id :notes)
                           (assert-true nil "a hidden text area was typed into"))
        (m:cannot () t))
      (scroll-into-sight session screen :page :greeting)
      (m:set-value session "" :id :name)
      (assert-true (s:node-property (node-of screen :name) :invalid))
      (m:set-value session "Grace" :id :name)
      (assert-equal "Hello, Grace." (says :greeting))
      (scroll-into-sight session screen :page :volume-note)
      (m:set-value session 75 :id :volume)
      (assert-equal "75%" (says :volume-note))
      (assert-true (< 0.7d0 (s:node-value (node-of screen :loudness)) 0.8d0))
      (scroll-into-sight session screen :page :dots)
      (m:click session :id :canvas)
      (assert-equal "1 dot." (says :dots))
      (scroll-into-sight session screen :page :done-count)
      (m:click session :role :checkbox :name "Task 1")
      (assert-equal "1 done." (says :done-count)))))

;;; --- copy, cut and paste ---

(defun clipboard (screen)
  "What the screen's context holds as the clipboard: a context made without a window keeps it, and
never touches the person's."
  (core:context-clipboard-text (screen-context screen)))

(define-test a-field-copies-cuts-and-pastes-with-the-shortcut-keys ()
  (let* ((screen (show 'todo:make-todo))
         (session (screen-session screen)))
    (m:type-text session "Water" :id :draft)
    ;; Nothing is selected, so there is nothing to copy.
    (m:press-key session :c :modifiers '(:shortcut))
    (assert-eq nil (clipboard screen))
    (m:press-key session :a :modifiers '(:shortcut))
    (m:press-key session :c :modifiers '(:shortcut))
    (assert-equal "Water" (clipboard screen))
    (assert-equal "Water" (text-in screen :draft))
    (m:press-key session :right)
    (m:press-key session :v :modifiers '(:shortcut))
    (assert-equal "WaterWater" (text-in screen :draft))
    (m:press-key session :a :modifiers '(:shortcut))
    (m:press-key session :x :modifiers '(:shortcut))
    (assert-equal "" (text-in screen :draft))
    (assert-equal "WaterWater" (clipboard screen))
    ;; What was cut is the app's to see, as typing is.
    (assert-equal "" (s:node-value (m:find-node session :id :draft)))
    (m:press-key session :v :modifiers '(:shortcut))
    (m:press-key session :return)
    (assert-equal "WaterWater" (text-in screen 4))))

(define-test a-line-break-pasted-into-a-field-is-a-space ()
  (let* ((screen (show 'todo:make-todo))
         (session (screen-session screen)))
    (core:context-set-clipboard-text (screen-context screen)
                                     (format nil "Feed~%the~c~ccat" #\Return #\Linefeed))
    (m:focus session :id :draft)
    (m:press-key session :v :modifiers '(:shortcut))
    (m:press-key session :return)
    (assert-equal "Feed the cat" (text-in screen 4))))

(define-test the-list-is-a-tree-of-check-boxes-named-by-what-is-to-be-done ()
  (let* ((screen (show 'todo:make-todo))
         (boxes (s:find-nodes (core:accessibility-tree (screen-app screen)) :role :checkbox)))
    (assert-equal '("Read the README" "Open a window from the REPL" "Change a label and compile it")
                  (mapcar #'s:node-name boxes))
    (assert-equal '(t nil nil) (mapcar #'s:node-value boxes))
    (click screen 2)
    (assert-equal '(t t nil)
                  (mapcar #'s:node-value
                          (s:find-nodes (core:accessibility-tree (screen-app screen))
                                        :role :checkbox)))
    (let ((field (first (s:find-nodes (core:accessibility-tree (screen-app screen))
                                      :role :text-field))))
      (assert-eq :draft (s:node-id field))
      (assert-equal "" (s:node-value field)))))

(define-test everything-the-public-package-exports-is-something ()
  (let ((nothing '()))
    (do-external-symbols (symbol :almighty-bolt)
      (unless (or (fboundp symbol) (boundp symbol) (find-class symbol nil))
        (push symbol nothing)))
    (assert-equal '() nothing)))

;;; --- a scroll container ---

(defun make-shelf ()
  "A button, a scroll container 100 points tall with ten buttons of 28 inside, and a button below
that leaves two of them. Each button counts its presses."
  (session-let ((presses (make-list 10 :initial-element 0)) (above 0) (count 10))
    (lambda ()
      (column ()
        (when (button (format nil "Above ~d" above) :id :above)
          (incf above))
        (scroll (:id :shelf :height 100)
          (dotimes (i count)
            (when (button (format nil "B~d ~d" i (nth i presses)) :id i)
              (incf (nth i presses)))))
        (when (button "Fewer" :id :fewer)
          (setf count 2))))))

(defun node-of (screen id)
  (first (s:find-nodes (core:accessibility-tree (screen-app screen)) :id id)))

(defun offset-of (screen id)
  (s:node-property (node-of screen id) :offset))

(define-test the-wheel-moves-a-scroll-container-and-what-is-out-of-its-window-is-hidden ()
  (let* ((screen (show 'make-shelf))
         (session (screen-session screen)))
    (assert-eq :scroll-area (s:node-role (node-of screen :shelf)))
    ;; As wide as the column lets it be (the screen), not as its buttons: its bar is beside them.
    (assert-eql 360f0 (third (s:node-bounds (node-of screen :shelf))))
    (assert-eql 0f0 (offset-of screen :shelf))
    (assert-true (s:node-property (node-of screen 5) :hidden))
    (assert-eq nil (core:lookup-target (screen-app screen) 5))
    ;; Three lines down, 24 points each: the sixth button, 140 points into the shelf, now shows.
    (m:scroll session :id :shelf :dy -3)
    (assert-eql 72f0 (offset-of screen :shelf))
    (assert-false (s:node-property (node-of screen 5) :hidden))
    (click screen 5)
    (assert-equal "B5 1" (text-in screen 5))
    ;; No further than the end: ten buttons of 28 in a window of 100.
    (m:scroll session :id :shelf :dy -100)
    (assert-eql 180f0 (offset-of screen :shelf))
    (m:scroll session :id :shelf :dy 100)
    (assert-eql 0f0 (offset-of screen :shelf))))

(define-test what-is-scrolled-out-of-the-window-takes-no-press ()
  (let* ((screen (show 'make-shelf))
         (session (screen-session screen)))
    (m:scroll session :id :shelf :dy -3)
    ;; The second button is now above the window, where the first button of the screen is; a press
    ;; there is that button's.
    (click screen :above)
    ;; (By name: the glyphs of what is out of the window are in the display list, under its clip.)
    (assert-equal "Above 1" (s:node-name (node-of screen :above)))
    (assert-true (s:node-property (node-of screen 1) :hidden))
    (assert-equal "B1 0" (s:node-name (node-of screen 1)))
    (handler-case (progn (m:click session :id 1)
                         (assert-true nil "a hidden button was clicked"))
      (m:cannot (condition)
        (assert-true (search "scrolled out of sight" (princ-to-string condition)))))))

(define-test the-keyboard-coming-to-something-out-of-the-window-scrolls-it-into-view ()
  (let* ((screen (show 'make-shelf))
         (session (screen-session screen)))
    ;; The button above, then the first six in the shelf. (A press does not give a button the keyboard.)
    (dotimes (i 7) (m:press-key session :tab))
    (assert-true (s:node-property (node-of screen 5) :focused))
    ;; As little as shows all of it and its ring: its bottom, 168 points in, 2 points above the
    ;; bottom of the window.
    (assert-eql 70f0 (offset-of screen :shelf))
    (assert-false (s:node-property (node-of screen 5) :hidden))
    ;; Back up to the second: its top, 28 points in, 2 points below the top of the window.
    (dotimes (i 4) (m:press-key session :tab :modifiers '(:shift)))
    (assert-eql 26f0 (offset-of screen :shelf))
    ;; And the first: the top of the window, as there is nothing above it.
    (m:press-key session :tab :modifiers '(:shift))
    (assert-eql 0f0 (offset-of screen :shelf))))

(define-test a-scroll-container-whose-contents-shrink-goes-back-to-the-top ()
  (let* ((screen (show 'make-shelf))
         (session (screen-session screen)))
    (m:scroll session :id :shelf :dy -100)
    (assert-eql 180f0 (offset-of screen :shelf))
    ;; In the frame of the press itself, not one after: what is left shows at once.
    (click screen :fewer)
    (assert-eql 0f0 (offset-of screen :shelf))
    (assert-false (s:node-property (node-of screen 1) :hidden))
    (assert-equal "B1 0" (text-in screen 1))))

(defun make-nested-scroll ()
  (session-let ((picked 0))
    (lambda ()
      (scroll (:id :outer :height 80)
        (multiple-value-bind (index changed)
            (list-box '("One" "Two" "Three" "Four" "Five") picked :id :inner :rows 2)
          (when changed (setf picked index)))
        (dotimes (i 4)
          (button (format nil "B~d" i) :id i))))))

(define-test the-wheel-goes-to-a-list-inside-a-scroll-container-first ()
  (let* ((screen (show 'make-nested-scroll))
         (session (screen-session screen)))
    (m:scroll session :id :inner :dy -2)
    (assert-eql 2 (s:node-property (node-of screen :inner) :first-visible))
    (assert-eql 0f0 (offset-of screen :outer))
    ;; Over a button inside, the container takes it.
    (m:scroll session :id 0 :dy -1)
    (assert-eql 24f0 (offset-of screen :outer))
    (assert-eql 2 (s:node-property (node-of screen :inner) :first-visible))))

(define-test the-wheel-over-a-list-at-an-end-moves-the-container-it-is-in ()
  (let* ((screen (show 'make-nested-scroll))
         (session (screen-session screen)))
    (m:scroll session :id 0 :dy -1)
    (assert-eql 24f0 (offset-of screen :outer))
    ;; Up over the list at its top: the container goes up.
    (m:scroll session :id :inner :dy 1)
    (assert-eql 0f0 (offset-of screen :outer))
    (assert-eql 0 (s:node-property (node-of screen :inner) :first-visible))
    ;; Down over the list at its bottom: the container goes down.
    (m:scroll session :id :inner :dy -3)
    (assert-eql 3 (s:node-property (node-of screen :inner) :first-visible))
    (assert-eql 0f0 (offset-of screen :outer))
    (m:scroll session :id :inner :dy -1)
    (assert-eql 24f0 (offset-of screen :outer))
    (assert-eql 3 (s:node-property (node-of screen :inner) :first-visible))))

(defun make-scroll-in-a-scroll ()
  (lambda ()
    (scroll (:id :page :height 100)
      (scroll (:id :box :height 50)
        (dotimes (i 3)
          (button (format nil "In ~d" i) :id (+ 100 i))))
      (dotimes (i 6)
        (button (format nil "B~d" i) :id i)))))

(define-test the-wheel-over-a-scroll-container-at-an-end-moves-the-one-it-is-in ()
  (let* ((screen (show 'make-scroll-in-a-scroll))
         (session (screen-session screen)))
    (m:scroll session :id :box :dy -100)
    (assert-true (plusp (offset-of screen :box)))
    (assert-eql 0f0 (offset-of screen :page))
    (let ((bottom (offset-of screen :box)))
      (m:scroll session :id :box :dy -1)
      (assert-eql 24f0 (offset-of screen :page))
      (assert-eql bottom (offset-of screen :box))
      ;; Back up over the inner one, which can go up: it does, and the outer one stays.
      (m:scroll session :id :box :dy 1)
      (assert-true (< (offset-of screen :box) bottom))
      (assert-eql 24f0 (offset-of screen :page)))))

(defun make-text-area-in-a-scroll ()
  (session-let ((notes "Short"))
    (lambda ()
      (scroll (:id :page :height 80)
        (multiple-value-bind (new changed) (text-area notes :id :notes :width 200 :rows 2)
          (when changed (setf notes new)))
        (dotimes (i 4)
          (button (format nil "B~d" i) :id i))))))

(defun make-following ()
  "A scroll container 60 points tall that follows its end, and a button that puts a line there."
  (session-let ((lines 2))
    (lambda ()
      (column (:gap 4)
        (scroll (:id :log :height 60 :follow t)
          (dotimes (i lines)
            (label (format nil "Line ~d" i) :id (list :line i))))
        (when (button "More" :id :more)
          (incf lines))))))

(define-test a-scroll-that-follows-stays-at-its-end-until-the-wheel-takes-it-back ()
  (let* ((screen (show 'make-following))
         (session (screen-session screen)))
    (flet ((offset () (s:node-property (node-of screen :log) :offset))
           (most () (- (s:node-property (node-of screen :log) :content-height) 60)))
      ;; Two lines fit: nothing to follow yet.
      (assert-eql 0f0 (offset))
      (dotimes (i 6) (m:click session :id :more))
      ;; Eight lines: the window at the end, from the frame the line is put there.
      (assert-true (plusp (most)))
      (assert-eql (most) (offset))
      (m:click session :id :more)
      (assert-eql (most) (offset))
      ;; Taken back by the wheel, it stays where it was as lines are put at the end.
      (m:scroll session :id :log :dy 1)
      (let ((back (offset)))
        (assert-true (< back (most)))
        (m:click session :id :more)
        (assert-eql back (offset)))
      ;; At the end again, it follows again.
      (m:scroll session :id :log :dy -100)
      (m:click session :id :more)
      (assert-eql (most) (offset)))))

(define-test the-wheel-over-a-text-area-whose-lines-all-show-moves-the-container-it-is-in ()
  (let* ((screen (show 'make-text-area-in-a-scroll))
         (session (screen-session screen)))
    (m:scroll session :id :notes :dy -1)
    (assert-eql 24f0 (offset-of screen :page))
    (assert-eql 0f0 (offset-of screen :notes))))

;;; --- a list that builds only the rows that show ---

(defstruct (entry (:constructor make-entry (id text))) id text (presses 0) (note ""))

(defun make-long-list ()
  "A hundred thousand rows of 28 points, five of which show, each a button that counts its presses
and says its entry's number, and a field for a note; Return in a note puts a new entry at the top."
  (session-let ((entries (let ((vector (make-array 100000)))
                         (dotimes (i 100000 vector)
                           (setf (aref vector i) (make-entry i (format nil "E~d" i))))))
              (next 100000))
    (lambda ()
      (lazy-list (entry entries :id :entries :key #'entry-id :row-height 28 :height 140)
        (row (:gap 4)
          (when (button (format nil "~a ~d" (entry-text entry) (entry-presses entry)) :id :press)
            (incf (entry-presses entry)))
          (multiple-value-bind (text changed submitted)
              (text-field (entry-note entry) :id :note :width 60)
            (when changed (setf (entry-note entry) text))
            (when submitted
              (setf entries (concatenate 'vector (vector (make-entry next "New")) entries))
              (incf next))))))))

(defun built-rows (screen)
  "The ids of the rows of the long list that were described, in order."
  (mapcar #'s:node-id (s:node-children (node-of screen :entries))))

(defun row-node (screen row id)
  (first (s:find-nodes (first (s:find-nodes (node-of screen :entries) :id row)) :id id)))

(define-test a-lazy-list-describes-only-the-rows-that-show ()
  (let* ((screen (show 'make-long-list))
         (session (screen-session screen)))
    (assert-equal '(0 1 2 3 4) (built-rows screen))
    (assert-eql 100000 (s:node-property (node-of screen :entries) :row-count))
    (assert-eql 2800000f0 (s:node-property (node-of screen :entries) :content-height))
    ;; A thousand lines of 24 points: 24000 points, the row at 24000 / 28 = 857 and a bit at the top.
    (m:scroll session :id :entries :dy -1000)
    (assert-eql 24000f0 (offset-of screen :entries))
    (assert-equal '(857 858 859 860 861 862) (built-rows screen))
    (assert-eql 857 (s:node-property (node-of screen :entries) :first-row))
    (m:click session :id :press :name "E859 0")
    (assert-true (s:find-nodes (node-of screen :entries) :name "E859 1"))
    ;; The end: the last five rows fill the window.
    (m:scroll session :id :entries :dy -1000000)
    (assert-eql (- 2800000f0 140f0) (offset-of screen :entries))
    (assert-equal '(99995 99996 99997 99998 99999) (built-rows screen))))

;;; --- the ring round what has the keyboard, at the edge of a scroll ---

(defun make-framed (kind)
  "Twenty points in from the window's edges, a lazy list (KIND :lazy-list) or a scroll container
(:scroll) 140 points tall of fifty buttons 28 points tall, the first called :press."
  (let ((items (loop :for i :below 50 :collect i)))
    (lambda ()
      (padding (:all 20)
        (ecase kind
          (:lazy-list
           (lazy-list (i items :id :frame :row-height 28 :height 140)
             (button (format nil "Task ~d" i) :id (if (zerop i) :press i))))
          (:scroll
           (scroll (:id :frame :height 140)
             (dolist (i items)
               (button (format nil "Task ~d" i) :id (if (zerop i) :press i))))))))))

(defun color-at (screen x y)
  "The colour of the last rectangle on SCREEN's display list that covers the point X, Y and is drawn
inside every clip it is in. (A point away from the corners of a rounded one.)"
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

(define-test the-ring-of-what-has-the-keyboard-shows-past-the-edge-of-a-scroll-or-a-lazy-list ()
  ;; The ring is drawn 2 points outside what has the keyboard, and the container clips what is in
  ;; it to its edges; the first button is at its top left, with nothing between.
  (dolist (kind '(:lazy-list :scroll))
    (let* ((screen (show (lambda () (make-framed kind))))
           (session (screen-session screen))
           (accent (theme:theme-ring (theme:find-theme :dark))))
      (m:press-key session :tab)
      (assert-true (s:node-property (node-of screen :press) :focused) kind)
      (destructuring-bind (fx fy fw fh) (s:node-bounds (node-of screen :frame))
        (declare (ignore fw fh))
        (destructuring-bind (x y w h) (s:node-bounds (node-of screen :press))
          (assert-equal (list fx fy) (list x y) kind)
          ;; Its ring, 1 point to the left of the container and 1 above it.
          (assert-eql accent (color-at screen (- fx 1) (+ y (/ h 2))) kind)
          (assert-eql accent (color-at screen (+ x (/ w 2)) (- fy 1)) kind)
          ;; Half a line (12 points) further down, it is partly out of the window: nothing of it is
          ;; above the container (what is there is the window's background, as at its corner), and
          ;; the ring is at the left of what shows.
          (m:scroll session :id :frame :dy -0.5)
          (assert-eql 12f0 (offset-of screen :frame) kind)
          (assert-true (s:node-property (node-of screen :press) :focused) kind)
          (assert-eql (color-at screen 5 5) (color-at screen (+ x (/ w 2)) (- fy 1)) kind)
          (assert-eql accent (color-at screen (- fx 1) (+ fy 8)) kind))))))

(define-test what-is-kept-for-a-row-stays-with-its-item-when-the-items-move ()
  (let* ((screen (show 'make-long-list))
         (session (screen-session screen)))
    ;; (Every row has a field called :note, so the first row's is pressed where it is.)
    (destructuring-bind (x y width height) (s:node-bounds (row-node screen 0 :note))
      (let ((px (+ x (/ width 2))) (py (+ y (/ height 2))))
        (pointer screen :move px py)
        (pointer screen :down px py :button 0 :buttons 1)
        (pointer screen :up px py :button 0)))
    (assert-true (s:node-property (row-node screen 0 :note) :focused))
    (m:type-text session "abc")
    (m:press-key session :left)
    (m:press-key session :return)
    ;; A new entry is at the top; the field that has the keyboard, and its caret, are the first
    ;; entry's still, one row down.
    (assert-equal '(100000 0 1 2 3) (built-rows screen))
    (assert-false (s:node-property (row-node screen 100000 :note) :focused))
    (assert-true (s:node-property (row-node screen 0 :note) :focused))
    (assert-equal "abc" (s:node-value (row-node screen 0 :note)))
    (assert-eql 2 (s:node-property (row-node screen 0 :note) :caret))))

(defun make-flexible-list ()
  (lambda ()
    (column (:fill t)
      (label "Top" :id :top)
      (lazy-list (n (loop :for i :below 50 :collect i) :id :numbers :row-height 20 :height 100
                      :flex 1)
        (label (princ-to-string n) :id :n)))))

(define-test a-lazy-list-taller-than-it-guessed-asks-for-the-frame-that-fills-it ()
  ;; Before its first layout the list takes itself to be its :height, 100, and describes five rows;
  ;; the column gives it the rest of the screen, 320 - 14 = 306 points, room for 16 rows of 20.
  (let ((screen (show 'make-flexible-list)))
    (assert-eql 5 (length (built-rows-of screen :numbers)))
    (assert-true (core:take-frame-request (screen-context screen)))
    (draw screen)
    (assert-eql 16 (length (built-rows-of screen :numbers)))
    (assert-false (core:take-frame-request (screen-context screen)))))

(defun built-rows-of (screen id)
  (mapcar #'s:node-id (s:node-children (node-of screen id))))

;;; --- several lines of text ---

;;; Going to the ends of the text and of a line: Command with an arrow on a Mac; Control with Home and
;;; End, and Home and End by themselves, on Windows and Linux.

(defun to-text-start (session)
  #+darwin (m:press-key session :up :modifiers '(:super))
  #-darwin (m:press-key session :home :modifiers '(:control)))

(defun to-text-end (session)
  #+darwin (m:press-key session :down :modifiers '(:super))
  #-darwin (m:press-key session :end :modifiers '(:control)))

(defun to-line-start (session)
  #+darwin (m:press-key session :left :modifiers '(:super))
  #-darwin (m:press-key session :home))

(defun to-line-end (session)
  #+darwin (m:press-key session :right :modifiers '(:super))
  #-darwin (m:press-key session :end))

(defun make-notes (&optional (text ""))
  "A text area 200 points wide (23 characters of the test context's 8 points, inside its padding)
and three lines of 14 tall, and a count of its lines."
  (session-let ((notes text))
    (lambda ()
      (column (:gap 4)
        (multiple-value-bind (new changed) (text-area notes :id :notes :width 200 :rows 3)
          (when changed (setf notes new)))
        (label (format nil "~d lines" (1+ (count #\Linefeed notes))) :id :count)))))

(defun notes (screen) (node-of screen :notes))

(defun caret-of (screen) (s:node-property (notes screen) :caret))

(define-test return-in-a-text-area-starts-a-new-line-and-the-app-has-the-text ()
  (let* ((screen (show 'make-notes))
         (session (screen-session screen)))
    (assert-eq :text-area (s:node-role (notes screen)))
    (m:type-text session (format nil "one~%two") :id :notes)
    (assert-equal (format nil "one~%two") (s:node-value (notes screen)))
    (assert-equal "2 lines" (text-in screen :count))
    (m:set-value session (format nil "a~%b~%c") :id :notes)
    (assert-equal "3 lines" (text-in screen :count))))

(define-test up-and-down-move-a-line-and-keep-to-where-they-started ()
  (let* ((screen (show 'make-notes))
         (session (screen-session screen)))
    (m:type-text session (format nil "abcdef~%ab~%abcdef") :id :notes)
    (assert-eql 16 (caret-of screen))
    ;; Up to the short line, at its end; up again to the first, where the caret was across.
    (m:press-key session :up)
    (assert-eql 9 (caret-of screen))
    (m:press-key session :up)
    (assert-eql 6 (caret-of screen))
    (m:press-key session :down)
    (m:press-key session :down)
    (assert-eql 16 (caret-of screen))
    ;; To the start of the text, and to the ends of a line (Command with the arrows on a Mac, Home, End
    ;; and Control with them elsewhere).
    (to-text-start session)
    (assert-eql 0 (caret-of screen))
    (m:press-key session :down)
    (to-line-end session)
    (assert-eql 9 (caret-of screen))
    (to-line-start session)
    (assert-eql 7 (caret-of screen))
    (m:press-key session :up :modifiers '(:shift))
    (assert-equal '(0 7) (s:node-property (notes screen) :selection))))

(define-test a-long-line-goes-on-in-the-next ()
  (let* ((screen (show 'make-notes))
         (session (screen-session screen)))
    (m:type-text session (make-string 30 :initial-element #\a) :id :notes)
    (to-text-start session)
    (m:press-key session :down)
    ;; 23 characters to a line: down from the first is the 24th, which starts the second line; down
    ;; from there is the end.
    (assert-eql 23 (caret-of screen))
    (m:press-key session :down)
    (assert-eql 30 (caret-of screen))
    (assert-equal "1 lines" (text-in screen :count))
    ;; And it is drawn so: all thirty inside the area, on two lines; from the first frame, too.
    (assert-equal (make-string 30 :initial-element #\a) (text-in screen :notes))
    (let ((screen (show (lambda () (make-notes (make-string 30 :initial-element #\b))))))
      (assert-equal (make-string 30 :initial-element #\b) (text-in screen :notes)))))

(define-test a-press-puts-the-caret-on-the-line-it-is-on ()
  (let ((screen (show (lambda () (make-notes (format nil "abcdef~%ab~%abcdef"))))))
    (multiple-value-bind (x y) (core:lookup-target (screen-app screen) :notes)
      ;; The second line is 6 + 14 points down; a character in from the padding of 8.
      (let ((px (+ x 8 8)) (py (+ y 6 14 7)))
        (pointer screen :move px py)
        (pointer screen :down px py :button 0 :buttons 1)
        (pointer screen :up px py :button 0)))
    (assert-true (s:node-property (notes screen) :focused))
    (assert-eql 8 (caret-of screen))))

(define-test a-text-area-scrolls-to-keep-the-caret-in-sight-and-the-wheel-scrolls-it ()
  (let* ((screen (show 'make-notes))
         (session (screen-session screen)))
    (m:type-text session (format nil "1~%2~%3~%4~%5") :id :notes)
    ;; Five lines of 14 in a window of three: the last at the bottom.
    (assert-eql 28f0 (s:node-property (notes screen) :offset))
    (m:scroll session :id :notes :dy 1)
    (assert-eql 4f0 (s:node-property (notes screen) :offset))
    (assert-eql 9 (caret-of screen))
    (to-text-start session)
    (assert-eql 0f0 (s:node-property (notes screen) :offset))))

(define-test pasting-into-a-text-area-keeps-the-line-breaks ()
  (let* ((screen (show 'make-notes))
         (session (screen-session screen)))
    (core:context-set-clipboard-text (screen-context screen)
                                     (format nil "a~c~cb~cc" #\Return #\Linefeed #\Return))
    (m:focus session :id :notes)
    (m:press-key session :v :modifiers '(:shortcut))
    (assert-equal (format nil "a~%b~%c") (s:node-value (notes screen)))
    (m:press-key session :a :modifiers '(:shortcut))
    (m:press-key session :x :modifiers '(:shortcut))
    (assert-equal (format nil "a~%b~%c") (clipboard screen))
    (assert-equal "" (s:node-value (notes screen)))))

;;; --- code ---

(defun make-code (&optional (text "") (marks '()))
  "A code view 200 points wide and five lines tall, whose numbers (two digits of the test context's
8 points, and a gap of 8) take 24 points of the 184 inside its padding: 20 characters to a line. It
says the line its caret is on, and Mark marks its third line as an error, which Unmark undoes."
  (session-let ((code text) (marked marks) (line 0))
    (lambda ()
      (column (:gap 4)
        (multiple-value-bind (new changed at)
            (code-view code :id :code :width 200 :rows 5 :marks marked)
          (when changed (setf code new))
          (unless (eql at line) (setf line at)))
        (label (format nil "Line ~d" line) :id :line)
        (when (button "Mark" :id :mark)
          (setf marked (list (list 3 "#ff0000" "Unbound variable X"))))
        (when (button "Unmark" :id :unmark)
          (setf marked '()))))))

(defun place-of-character (screen id character)
  "Where the first CHARACTER drawn inside the control ID is, as its x and y."
  (multiple-value-bind (left top width height) (core:lookup-target (screen-app screen) id)
    (let ((list (screen-list screen)))
      (loop :for index :below (core:display-list-count list)
            :when (and (= (core:display-list-kind list index) core:+command-glyph+)
                       (<= left (core:display-list-x list index) (+ left width -1))
                       (<= top (core:display-list-y list index) (+ top height -1))
                       (= (round (core:display-list-parameter list index)) (char-code character)))
              :do (return (values (core:display-list-x list index)
                                  (core:display-list-y list index)))))))

(defun color-of-character (screen id character)
  "The colour the first CHARACTER drawn inside the control ID is drawn in."
  (multiple-value-bind (left top width height) (core:lookup-target (screen-app screen) id)
    (let ((list (screen-list screen)))
      (loop :for index :below (core:display-list-count list)
            :when (and (= (core:display-list-kind list index) core:+command-glyph+)
                       (<= left (core:display-list-x list index) (+ left width -1))
                       (<= top (core:display-list-y list index) (+ top height -1))
                       (= (round (core:display-list-parameter list index)) (char-code character)))
              :do (return (core:display-list-color list index))))))

(defun rects-of-color (screen color)
  "The rectangles drawn in COLOR, each (X Y WIDTH HEIGHT)."
  (let ((list (screen-list screen)))
    (loop :for index :below (core:display-list-count list)
          :when (and (= (core:display-list-kind list index) core:+command-rect+)
                     (= (core:display-list-color list index) color))
            :collect (list (core:display-list-x list index) (core:display-list-y list index)
                           (core:display-list-width list index)
                           (core:display-list-height list index)))))

(define-test a-code-view-numbers-its-lines-not-the-rows-a-long-line-goes-on-in ()
  (let* ((long (make-string 30 :initial-element #\a))
         (screen (show (lambda () (make-code (format nil "bcd~%~a~%xy" long))))))
    ;; Twenty of the thirty go on the second row and ten on the third, which has no number.
    (assert-equal (format nil "1bcd2~a3xy" long) (text-in screen :code))
    (multiple-value-bind (left top) (core:lookup-target (screen-app screen) :code)
      ;; The lines start past the padding of 8, the numbers and their gap; the numbers end at the
      ;; gap, and each is on its line's first row.
      (assert-eql (+ left 32f0) (place-of-character screen :code #\b))
      (assert-eql (+ left 16f0) (place-of-character screen :code #\1))
      (assert-eql (nth-value 1 (place-of-character screen :code #\x))
                  (nth-value 1 (place-of-character screen :code #\3)))
      ;; The fourth row: its top is three rows of 14 down from the padding of 6.
      (assert-true (>= (nth-value 1 (place-of-character screen :code #\3)) (+ top 6 (* 3 14)))))))

(define-test the-numbers-of-a-code-view-take-the-room-their-widest-needs ()
  (flet ((lines (count) (format nil "~{~a~^~%~}" (make-list count :initial-element "q"))))
    (let ((screen (show (lambda () (make-code (lines 99))))))
      (assert-eql (+ (core:lookup-target (screen-app screen) :code) 32f0)
                  (place-of-character screen :code #\q)))
    ;; The hundredth line takes a third digit, and its lines are as much narrower.
    (let ((screen (show (lambda () (make-code (lines 100))))))
      (assert-eql (+ (core:lookup-target (screen-app screen) :code) 40f0)
                  (place-of-character screen :code #\q)))
    ;; Twenty characters fit on a row with two digits; with three, nineteen do, and the twentieth
    ;; goes on in the next row.
    (let* ((screen (show (lambda () (make-code (format nil "~a~%~a" (lines 98)
                                                       (make-string 20 :initial-element #\z))))))
           (session (screen-session screen)))
      (flet ((last-row-start ()
               (to-text-end session)
               (to-line-start session)
               (- (length (s:node-value (node-of screen :code)))
                  (s:node-property (node-of screen :code) :caret))))
        (m:focus session :id :code)
        (assert-eql 20 (last-row-start))
        (to-text-start session)
        (m:type-text session (format nil "q~%"))
        (assert-eql 1 (last-row-start))))))

(define-test a-press-in-a-code-view-and-the-input-methods-caret-are-past-the-numbers ()
  (let* ((screen (show (lambda () (make-code (format nil "abcdef~%ab")))))
         (session (screen-session screen)))
    (multiple-value-bind (x y) (core:lookup-target (screen-app screen) :code)
      ;; Two characters into the first line, past its numbers.
      (let ((px (+ x 32 16 1)) (py (+ y 6 7)))
        (pointer screen :move px py)
        (pointer screen :down px py :button 0 :buttons 1)
        (pointer screen :up px py :button 0)))
    (assert-eql 2 (s:node-property (node-of screen :code) :caret))
    (type-text screen "Z")
    (multiple-value-bind (left) (core:lookup-target (screen-app screen) :code)
      (multiple-value-bind (on x) (text-input-rect screen)
        (assert-true on)
        (assert-eql (+ left 32f0 24f0) x)))
    ;; It says the line its caret is on.
    (assert-equal "Line 1" (text-in screen :line))
    (m:press-key session :down)
    (assert-equal "Line 2" (text-in screen :line))))

(define-test a-marked-line-of-a-code-view-has-a-band-and-a-bar-of-its-colour ()
  (let* ((screen (show (lambda () (make-code (format nil "a~%b~%c~%d")))))
         (session (screen-session screen))
         (red (parse-color "#ff0000"))
         (band (parse-color "#ff000040")))
    (assert-false (rects-of-color screen band))
    (m:click session :id :mark)
    (multiple-value-bind (left top width) (core:lookup-target (screen-app screen) :code)
      ;; The third line is two rows of 14 down from the padding of 6; the band is across the area
      ;; inside its edge, and the bar at its left.
      (assert-equal (list (list (+ left 1) (+ top 6 28) (- width 2) 14f0))
                    (rects-of-color screen band))
      (assert-equal (list (list (+ left 1) (+ top 6 28) 3f0 14f0))
                    (rects-of-color screen red)))
    ;; The marked line's number is as bright as the code; the others are dimmer.
    (assert-eql (color-of-character screen :code #\c) (color-of-character screen :code #\3))
    (assert-false (eql (color-of-character screen :code #\c) (color-of-character screen :code #\2)))
    (assert-equal '((3 "Unbound variable X")) (s:node-property (node-of screen :code) :marks))
    (assert-true (s:node-property (node-of screen :code) :line-numbers))
    (m:click session :id :unmark)
    (assert-false (rects-of-color screen band))
    (assert-false (s:node-property (node-of screen :code) :marks))))

(define-test a-text-area-that-becomes-a-code-view-makes-room-for-its-numbers ()
  (let* ((screen (show (lambda ()
                         (session-let ((code nil))
                           (lambda ()
                             (column ()
                               (if code
                                   (code-view "bcd" :id :area :width 200 :rows 2)
                                   ;; In the same font, so that only the numbers differ.
                                   (text-area "bcd" :id :area :width 200 :rows 2 :font :code))
                               (when (button "Code" :id :as-code)
                                 (setf code t))))))))
         (left (core:lookup-target (screen-app screen) :area)))
    (assert-eql (+ left 8f0) (place-of-character screen :area #\b))
    (click screen :as-code)
    (assert-eql (+ left 32f0) (place-of-character screen :area #\b))
    (assert-equal "1bcd" (text-in screen :area))))

(define-test a-mark-of-a-code-view-must-be-a-line-and-a-colour ()
  (assert-error 'error (show (lambda () (make-code "a" '((0 :accent))))))
  (assert-error 'error (show (lambda () (make-code "a" '((1 :accent 7))))))
  (assert-error 'error (show (lambda () (make-code "a" '(1))))))

;;; --- what a screen reader reads ---
;;;
;;; The app is drawn as above, and a real NSView in a real NSWindow (not shown) is given its tree and
;;; the means to press, as the host gives them. Everything is then asked as AppKit asks it of the
;;; view: for its children, and of each child for its role, name, value, place and what it does when
;;; it is pressed. What VoiceOver does with the answers is for a person to try.

(defstruct (reader (:constructor make-reader (view window bridge screen)))
  view window bridge screen
  ;; The notifications that the bridge was asked to post, newest first: (element kind), or (element kind
  ;; elements) for a layout change that names the elements that moved.
  (told '())
  ;; The texts that it was asked to have read out, newest first.
  (spoken '()))

#+darwin
(defun call-with-reader (screen function)
  "Call FUNCTION with a reader of SCREEN, whose bridge says that a screen reader is running and
notes what it is asked to post. After each frame the reader's bridge is told, as the host does."
  (objc:with-masked-float-traps
    (objc:with-autorelease-pool
      (objc:msg-send :id (objc:objc-class "NSApplication") "sharedApplication")
      (let* ((bridge nil)
             (view (view:make-metal-view
                    :width 360 :height 320
                    :accessibility-tree (lambda () (core:accessibility-tree (screen-app screen)))
                    :accessibility-press (lambda (x y)
                                           (dolist (spec '((:move nil 0 0) (:down 0 1 1) (:up 0 0 1)))
                                             (destructuring-bind (kind button buttons clicks) spec
                                               (core:handle-event
                                                (screen-app screen)
                                                (core:make-pointer-event
                                                 :timestamp 0 :kind kind :x (float x 1d0)
                                                 :y (float y 1d0) :button button :buttons buttons
                                                 :click-count clicks))))
                                           (dotimes (i 4) (draw screen)))
                    :accessibility-secondary-press
                    (lambda (x y)
                      (dolist (spec '((:move nil 0 0) (:down 1 2 1) (:up 1 0 1)))
                        (destructuring-bind (kind button buttons clicks) spec
                          (core:handle-event
                           (screen-app screen)
                           (core:make-pointer-event
                            :timestamp 0 :kind kind :x (float x 1d0) :y (float y 1d0)
                            :button button :buttons buttons :click-count clicks))))
                      (dotimes (i 4) (draw screen)))))
             (window (window:make-window :title "reader" :width 360 :height 320))
             (reader (make-reader (view:metal-view-object view) (window:window-object window) nil screen)))
        (setf bridge (view:metal-view-bridge view)
              (reader-bridge reader) bridge
              (screen-reader:bridge-assistive bridge) (constantly t)
              (screen-reader:bridge-poster bridge) (lambda (element kind &optional elements)
                                            (push (if elements
                                                      (list element kind elements)
                                                      (list element kind))
                                                  (reader-told reader)))
              (screen-reader:bridge-announcer bridge) (lambda (view text)
                                               (declare (ignore view))
                                               (push text (reader-spoken reader)))
              (screen-after-draw screen)
              (lambda ()
                (screen-reader:frame-presented bridge (core:accessibility-stamp (screen-app screen)))))
        (window:set-content-view window (reader-view reader))
        (unwind-protect (funcall function reader)
          (setf (screen-after-draw screen) nil)
          (screen-reader:release-bridge bridge))))))

#+darwin
(defmacro with-reader ((reader screen) &body body)
  `(call-with-reader ,screen (lambda (,reader) ,@body)))

#+darwin
(defun ns-list (array)
  (if (zerop array)
      '()
      (loop :for index :below (objc:msg-send :ulong array "count")
            :collect (objc:msg-send :id array "objectAtIndex:" (:ulong index)))))

#+darwin
(defun ns-value (object)
  "What an NSString (a Lisp string) or an NSNumber (a double) holds, or NIL for nothing."
  (cond ((zerop object) nil)
        ((objc:msg-send :bool object "isKindOfClass:" (:id (objc:objc-class "NSString")))
         (objc:lisp-string object))
        ((objc:msg-send :bool object "isKindOfClass:" (:id (objc:objc-class "NSNumber")))
         (objc:msg-send :double object "doubleValue"))
        (t :something-else)))

#+darwin
(defun elements (reader)
  "What the view says its accessibility children are."
  (ns-list (objc:msg-send :id (reader-view reader) "accessibilityChildren")))

#+darwin
(defun element-named (reader id)
  "The child of the view with the accessibility identifier of ID (an id of the app)."
  (let ((name (string-downcase (princ-to-string id))))
    (find name (elements reader)
          :key (lambda (element)
                 (ns-value (objc:msg-send :id element "accessibilityIdentifier")))
          :test #'equal)))

#+darwin
(defun says (element what)
  (ns-value (objc:msg-send :id element (ecase what
                                         (:role "accessibilityRole")
                                         (:label "accessibilityLabel")
                                         (:value "accessibilityValue")
                                         (:help "accessibilityHelp")))))

#+darwin
(defun enabled-p (element)
  (objc:msg-send :bool element "isAccessibilityEnabled"))

#+darwin
(defun press (element)
  (objc:msg-send :bool element "accessibilityPerformPress"))

(defun told (reader)
  "What was posted since this was last asked, oldest first."
  (reverse (prog1 (reader-told reader) (setf (reader-told reader) '()))))

(defun spoken (reader)
  "What was asked to be read out since this was last asked, oldest first."
  (reverse (prog1 (reader-spoken reader) (setf (reader-spoken reader) '()))))

#+darwin
(define-test a-screen-reader-reads-the-counter-as-a-number-and-a-button ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (assert-equal 2 (length (elements reader)))
      (let ((count (element-named reader :count))
            (button (element-named reader :count-button)))
        (assert-equal "AXStaticText" (says count :role))
        (assert-equal "0" (says count :value))
        (assert-equal "AXButton" (says button :role))
        (assert-equal "Count" (says button :label))
        (assert-true (enabled-p button))))))

#+darwin
(define-test the-window-reaches-the-elements-through-appkit ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (let* ((children (ns-list (objc:msg-send :id (reader-window reader)
                                               "accessibilityAttributeValue:"
                                               (:id (objc:ns-string "AXChildren")))))
             (identifiers (mapcar (lambda (element)
                                    (and (objc:msg-send :bool element "respondsToSelector:"
                                                        (:id (objc:register-selector
                                                              "accessibilityIdentifier")))
                                         (ns-value (objc:msg-send :id element
                                                                  "accessibilityIdentifier"))))
                                  children)))
        (assert-true (member "count" identifiers :test #'equal))
        (assert-true (member "count-button" identifiers :test #'equal))))))

#+darwin
(define-test pressing-the-button-as-a-screen-reader-does-counts ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (let ((button (element-named reader :count-button)))
        (assert-true (press button))
        (assert-equal "1" (says (element-named reader :count) :value))
        (assert-true (press button))
        (assert-true (press button))
        (assert-equal "3" (says (element-named reader :count) :value))
        (assert-equal "3" (text-in screen :count))))))

#+darwin
(define-test the-elements-are-where-the-widgets-are-on-the-screen ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (let ((view (reader-view reader))
            (window (reader-window reader)))
        ;; Where the whole view is on the screen, from AppKit, and then where a widget in it is,
        ;; worked out here: the view is flipped (its y runs down from the top), the screen's runs up.
        (multiple-value-bind (bx by bw bh) (objc:msg-send :rect view "bounds")
          (multiple-value-bind (wx wy ww wh) (objc:msg-send :rect view "convertRect:toView:"
                                                            (:rect bx by bw bh) (:id 0))
            (multiple-value-bind (vx vy vw vh) (objc:msg-send :rect window "convertRectToScreen:"
                                                              (:rect wx wy ww wh))
              (declare (ignore vw))
              (dolist (id '(:count :count-button))
                (destructuring-bind (x y width height)
                    (s:node-bounds (first (s:find-nodes
                                           (core:accessibility-tree (screen-app screen))
                                           :id id)))
                  (multiple-value-bind (ex ey ew eh)
                      (objc:msg-send :rect (element-named reader id) "accessibilityFrame")
                    (let ((expected (list (+ vx x) (+ vy (- vh y height)) width height)))
                      (assert-true (every (lambda (want got) (< (abs (- want got)) 1d-4))
                                          expected (list ex ey ew eh))
                                   id expected (list ex ey ew eh)))))))))))))

#+darwin
(define-test a-point-on-the-screen-finds-the-element-under-it ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (let ((button (element-named reader :count-button))
            (view (reader-view reader)))
        (multiple-value-bind (x y width height) (objc:msg-send :rect button "accessibilityFrame")
          (assert-eql button (objc:msg-send :id view "accessibilityHitTest:"
                                            (:point (+ x (/ width 2)) (+ y (/ height 2)))))
          (assert-eql view (objc:msg-send :id view "accessibilityHitTest:"
                                          (:point (- x 5) (- y 5)))))))))

#+darwin
(define-test a-screen-reader-keeps-the-same-elements-from-frame-to-frame-and-reload-to-reload ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (let ((count (element-named reader :count))
            (button (element-named reader :count-button)))
        (press button)
        (assert-eql count (element-named reader :count))
        (assert-eql button (element-named reader :count-button))
        ;; The app is made again, as compiling it does.
        (let ((new (core:with-kept-state ((screen-state screen))
                     (app:make-app-instance 'counter:make-counter))))
          (core:inherit-state new (screen-app screen))
          (setf (screen-app screen) new)
          (draw screen))
        (assert-eql count (element-named reader :count))
        (assert-equal "1" (says count :value))
        (assert-eql button (element-named reader :count-button))))))

(defun make-disabled ()
  (lambda ()
    (row (:gap 8)
      (label "Nothing to do" :id :note)
      (button "Nope" :id :nope :enabled nil))))

#+darwin
(define-test a-button-that-is-not-enabled-says-so-and-refuses-to-be-pressed ()
  (let ((screen (show 'make-disabled)))
    (with-reader (reader screen)
      (let ((button (element-named reader :nope)))
        (assert-false (enabled-p button))
        (assert-false (press button))
        (assert-equal '() (told reader))))))

(defun make-vanishing ()
  "An app whose first button is replaced by another and then by a great many, so that the things a
screen reader was given are taken away and their places are used again."
  (session-let ((stage 0))
    (lambda ()
      (row (:gap 2)
        (case stage
          (0 (button "Here" :id :here))
          (1 (button "There" :id :there))
          (t (dotimes (index 80)
               (button (format nil "Another ~d" index) :id (list :another index)))))
        (when (button "Next" :id :next)
          (incf stage))))))

#+darwin
(define-test an-element-whose-widget-went-away-answers-with-nothing-and-cannot-be-pressed ()
  (let ((screen (show 'make-vanishing)))
    (with-reader (reader screen)
      (let ((here (element-named reader :here)))
        ;; A screen reader holds on to what it was given, and so does this.
        (objc:retain here)
        (unwind-protect
             (progn
               (assert-equal "Here" (says here :label))
               (assert-true (press (element-named reader :next)))
               (assert-false (element-named reader :here))
               (assert-eq nil (says here :label))
               (assert-eq nil (says here :role))
               (assert-false (press here))
               ;; Eighty things come, and take the places of the ones that went. What was taken
               ;; away does not speak for them.
               (assert-true (press (element-named reader :next)))
               (assert-true (element-named reader '(:another 0)))
               (assert-eq nil (says here :label))
               (assert-false (press here)))
          (objc:release here))))))

#+darwin
(define-test the-list-is-read-as-a-field-and-check-boxes-and-what-is-typed-is-read-back ()
  (let ((screen (show 'todo:make-todo)))
    (with-reader (reader screen)
      (let ((field (element-named reader :draft))
            (read-me (element-named reader 1))
            (open-window (element-named reader 2)))
        (assert-equal "AXTextField" (says field :role))
        (assert-equal "" (says field :value))
        (assert-equal "AXCheckBox" (says read-me :role))
        (assert-equal "Read the README" (says read-me :label))
        (assert-equal 1d0 (says read-me :value))
        (assert-equal 0d0 (says open-window :value))
        (click screen :draft)
        (type-text screen "Feed the cat")
        (assert-equal "Feed the cat" (says field :value))
        (assert-true (press open-window))
        (assert-equal 1d0 (says open-window :value))
        (assert-equal "1 left" (text-in screen :left))))))

#+darwin
(define-test a-screen-reader-is-told-what-changed-and-nothing-else ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (let ((count (element-named reader :count))
            (button (element-named reader :count-button)))
        (told reader)
        (press button)
        (let ((told (told reader)))
          (assert-true (member (list count :value-changed) told :test #'equal))
          (assert-false (member :layout-changed told :key #'second)))
        ;; With no screen reader running, and nothing having asked, nothing is told.
        (setf (screen-reader:bridge-assistive (reader-bridge reader)) (constantly nil)
              (screen-reader:bridge-watched (reader-bridge reader)) nil)
        (press button)
        (assert-equal '() (told reader))
        (assert-equal "2" (says (element-named reader :count) :value))))))

#+darwin
(define-test a-screen-reader-is-told-when-things-come-and-when-the-keyboard-moves ()
  (let ((screen (show 'todo:make-todo)))
    (with-reader (reader screen)
      (element-named reader :draft)
      (told reader)
      (click screen :draft)
      (let ((field (element-named reader :draft)))
        (assert-true (member (list field :focused-changed) (told reader) :test #'equal))
        (assert-eql field (objc:msg-send :id (reader-view reader) "accessibilityFocusedUIElement"))
        (type-text screen "Water the plants")
        (assert-true (member (list field :value-changed) (told reader) :test #'equal))
        (click screen :add)
        (assert-true (member (list (reader-view reader) :layout-changed) (told reader)
                             :test #'equal))
        (assert-equal 4 (length (remove-if-not (lambda (element)
                                                 (equal (says element :role) "AXCheckBox"))
                                               (elements reader))))))))

#+darwin
(define-test with-nothing-holding-the-keyboard-the-view-names-nothing-as-focused ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      ;; Not the view itself, which is no element: VoiceOver, put there, said "unknown" and was stuck.
      (assert-eql 0 (objc:msg-send :id (reader-view reader) "accessibilityFocusedUIElement")))))

#+darwin
(define-test a-screen-reader-that-asks-for-the-focus-of-a-field-gives-it-the-keyboard ()
  (let ((screen (show 'todo:make-todo)))
    (with-reader (reader screen)
      (let ((field (element-named reader :draft)))
        (assert-false (eql field (objc:msg-send :id (reader-view reader)
                                                "accessibilityFocusedUIElement")))
        (objc:msg-send :void field "setAccessibilityFocused:" (:bool t))
        (assert-eql field (objc:msg-send :id (reader-view reader) "accessibilityFocusedUIElement"))
        (type-text screen "Hello")
        (assert-equal "Hello" (says field :value))))))

#+darwin
(define-test a-screen-reader-reads-a-text-area-and-can-give-it-the-keyboard ()
  (let ((screen (show (lambda () (make-notes (format nil "one~%two"))))))
    (with-reader (reader screen)
      (let ((notes (element-named reader :notes)))
        (assert-equal "AXTextArea" (says notes :role))
        (assert-equal (format nil "one~%two") (says notes :value))
        (objc:msg-send :void notes "setAccessibilityFocused:" (:bool t))
        (assert-eql notes (objc:msg-send :id (reader-view reader) "accessibilityFocusedUIElement"))
        (type-text screen "!")
        (assert-equal (format nil "one~%two!") (says notes :value))))))

#+darwin
(define-test a-screen-reader-reads-a-code-view-as-a-text-area-with-what-its-marks-say ()
  (let* ((screen (show (lambda () (make-code (format nil "a~%b~%c")))))
         (session (screen-session screen)))
    (m:click session :id :mark)
    (with-reader (reader screen)
      (let ((code (element-named reader :code)))
        (assert-equal "AXTextArea" (says code :role))
        (assert-equal (format nil "a~%b~%c") (says code :value))
        (assert-equal "Line 3: Unbound variable X." (says code :help))))))

#+darwin
(define-test a-screen-reader-reads-a-switch-as-a-check-box-and-a-spinner-as-busy ()
  (let ((screen (show 'make-settings)))
    (with-reader (reader screen)
      (let ((wifi (element-named reader :wifi))
            (working (element-named reader :working)))
        (assert-equal "AXCheckBox" (says wifi :role))
        (assert-equal "Wi-Fi" (says wifi :label))
        (assert-equal 0d0 (says wifi :value))
        (press wifi)
        (assert-equal 1d0 (says wifi :value))
        (assert-equal "AXBusyIndicator" (says working :role))))))

#+darwin
(define-test a-screen-reader-reads-a-dropdown-and-the-rows-of-its-menu-and-presses-one ()
  (let ((screen (show 'make-picker)))
    (with-reader (reader screen)
      (let ((size (element-named reader :size)))
        (assert-equal "AXPopUpButton" (says size :role))
        (assert-equal "Size" (says size :label))
        (assert-equal "Medium" (says size :value))
        (press size)
        (let ((rows (remove "AXMenuItem" (elements reader)
                            :key (lambda (e) (says e :role)) :test-not #'equal)))
          (assert-equal '("Small" "Medium" "Large") (mapcar (lambda (e) (says e :label)) rows))
          (press (third rows))
          (assert-equal "Large" (says (element-named reader :size) :value)))))))

#+darwin
(define-test a-screen-reader-reads-a-menu-button-and-presses-it-open ()
  (let ((screen (show 'make-actions)))
    (with-reader (reader screen)
      (let ((actions (element-named reader :actions)))
        (assert-equal "AXMenuButton" (says actions :role))
        (assert-equal "Actions" (says actions :label))
        (press actions)
        (assert-equal '("Rename" "Duplicate" "Delete")
                      (mapcar (lambda (e) (says e :label))
                              (remove "AXMenuItem" (elements reader)
                                      :key (lambda (e) (says e :role)) :test-not #'equal)))))))

#+darwin
(define-test a-screen-reader-gives-a-tooltip-as-the-help-of-its-widget ()
  (let ((screen (show 'make-tips)))
    (with-reader (reader screen)
      (assert-equal "Save the document"
                    (ns-value (objc:msg-send :id (element-named reader :save) "accessibilityHelp"))))))

#+darwin
(define-test a-screen-reader-reads-a-toast-out-as-it-comes ()
  (let ((screen (show 'make-saver)))
    (with-reader (reader screen)
      (spoken reader)
      (press (element-named reader :save))
      (assert-true (member "Saved 1" (spoken reader) :test #'equal)))))

#+darwin
(define-test a-screen-reader-reads-a-combo-box-and-can-give-it-the-keyboard ()
  (let ((screen (show 'make-city)))
    (with-reader (reader screen)
      (let ((city (element-named reader :city)))
        (assert-equal "AXComboBox" (says city :role))
        (objc:msg-send :void city "setAccessibilityFocused:" (:bool t))
        (type-text screen "Ly")
        (assert-equal "Ly" (says (element-named reader :city) :value))))))

#+darwin
(define-test a-window-that-was-closed-has-nothing-to-read ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (let ((button (element-named reader :count-button)))
        (objc:retain button)
        (unwind-protect
             (progn
               (screen-reader:release-bridge (reader-bridge reader))
               (assert-equal '() (elements reader))
               ;; A frame that is presented after that does not bring them back.
               (draw screen)
               (assert-equal '() (elements reader))
               (assert-eq nil (says button :label))
               (assert-false (press button)))
          (objc:release button))))))

#+darwin
(define-test what-goes-wrong-in-telling-a-screen-reader-does-not-stop-the-frame ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (element-named reader :count)
      (setf (screen-reader:bridge-tree (reader-bridge reader)) (lambda () (error "the tree is broken")))
      (let ((complaint (with-output-to-string (*error-output*)
                         (click screen :count-button))))
        ;; The click was counted and drawn, and the complaint was made.
        (assert-equal "1" (text-in screen :count))
        (assert-true (search "the tree is broken" complaint)))
      (setf (screen-reader:bridge-tree (reader-bridge reader))
            (lambda () (core:accessibility-tree (screen-app screen))))
      (click screen :count-button)
      (assert-equal "2" (says (element-named reader :count) :value)))))

#+darwin
(define-test an-unchanged-frame-does-not-rebuild-the-accessibility-tree ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (let* ((bridge (reader-bridge reader))
             (builds 0))
        ;; Present one frame through the bridge so its current stamp is recorded.
        (draw screen)
        (assert-equal "0" (says (element-named reader :count) :value))
        (setf (screen-reader:bridge-tree bridge)
              (lambda ()
                (incf builds)
                (core:accessibility-tree (screen-app screen))))
        ;; Drawing an unchanged frame must not rebuild the semantic tree.
        (draw screen)
        (assert-eql 0 builds)
        ;; Interaction that changes state must rebuild the semantic tree.
        (click screen :count-button)
        (assert-true (plusp builds))
        (assert-equal "1" (says (element-named reader :count) :value))))))

;;; --- the other widgets ---

(defun make-gallery ()
  "One of each of the widgets that the counter and the list do not have."
  (session-let ((volume 30d0) (flavour 1) (picked 2))
    (lambda ()
      (column (:gap 4)
        (label "Volume" :id :volume-label)
        (multiple-value-bind (value changed)
            (slider volume 0 100 :id :volume :labelled-by :volume-label)
          (when changed (setf volume value)))
        (progress 0.25d0 :id :progress)
        (label "Flavour" :id :flavour-label)
        (multiple-value-bind (index changed)
            (choice '("Plain" "Salted" "Sweet") flavour :id :flavour :labelled-by :flavour-label)
          (when changed (setf flavour index)))
        (multiple-value-bind (index changed)
            (list-box '("One" "Two" "Three" "Four" "Five" "Six" "Seven") picked
                      :id :numbers :rows 3)
          (when changed (setf picked index)))
        (canvas 40 20 (lambda (list context width height)
                        (declare (ignore list context width height))
                        nil)
                :id :drawing)
        (stack ()
          (label "Under" :id :under)
          (scrim :id :veil))))))

(defun make-locked ()
  (lambda ()
    (column (:gap 4)
      (slider 10 0 100 :id :volume :enabled nil)
      (choice '("A" "B") 0 :id :pair :enabled nil))))

#+darwin
(defun parts-of (element)
  (ns-list (objc:msg-send :id element "accessibilityChildren")))

#+darwin
(defun chosen-p (element)
  (objc:msg-send :bool element "isAccessibilitySelected"))

#+darwin
(defun end-of (element which)
  (ns-value (objc:msg-send :id element (ecase which
                                         (:minimum "accessibilityMinValue")
                                         (:maximum "accessibilityMaxValue")))))

#+darwin
(defun chosen-parts (element)
  (ns-list (objc:msg-send :id element "accessibilitySelectedChildren")))

#+darwin
(defun increment (element)
  (objc:msg-send :bool element "accessibilityPerformIncrement"))

#+darwin
(defun decrement (element)
  (objc:msg-send :bool element "accessibilityPerformDecrement"))

#+darwin
(defun frame-of (element)
  (multiple-value-list (objc:msg-send :rect element "accessibilityFrame")))

#+darwin
(define-test a-screen-reader-reads-sliders-bars-choices-lists-and-drawings ()
  (let ((screen (show 'make-gallery)))
    (with-reader (reader screen)
      (let ((volume (element-named reader :volume))
            (progress (element-named reader :progress))
            (flavour (element-named reader :flavour))
            (numbers (element-named reader :numbers)))
        (assert-equal "AXSlider" (says volume :role))
        (assert-equal "Volume" (says volume :label))
        (assert-equal (list 30d0 0d0 100d0)
                      (list (says volume :value) (end-of volume :minimum) (end-of volume :maximum)))
        (assert-equal "AXProgressIndicator" (says progress :role))
        (assert-equal (list 0.25d0 0d0 1d0)
                      (list (says progress :value) (end-of progress :minimum)
                            (end-of progress :maximum)))
        (assert-equal "AXRadioGroup" (says flavour :role))
        (assert-equal "Flavour" (says flavour :label))
        (let ((options (parts-of flavour)))
          (assert-equal '("Plain" "Salted" "Sweet") (mapcar (lambda (e) (says e :label)) options))
          (assert-equal '("AXRadioButton" "AXRadioButton" "AXRadioButton")
                        (mapcar (lambda (e) (says e :role)) options))
          (assert-equal '(0d0 1d0 0d0) (mapcar (lambda (e) (says e :value)) options))
          (assert-equal '(nil t nil) (mapcar #'chosen-p options))
          (assert-equal (list (second options)) (chosen-parts flavour)))
        (assert-equal "AXList" (says numbers :role))
        (let ((rows (parts-of numbers)))
          (assert-equal '("One" "Two" "Three") (mapcar (lambda (e) (says e :label)) rows))
          (assert-equal '("AXRow" "AXRow" "AXRow") (mapcar (lambda (e) (says e :role)) rows))
          (assert-equal '(nil nil t) (mapcar #'chosen-p rows))
          (assert-equal (list (third rows)) (chosen-parts numbers)))
        (assert-equal "AXGroup" (says (element-named reader :drawing) :role))
        (assert-equal "AXGroup" (says (element-named reader :veil) :role))))))

(defun near (want got)
  "True if GOT is WANT, to within what a press on a slider (a point in single precision) can say."
  (< (abs (- want got)) 1d-3))

#+darwin
(define-test a-screen-reader-moves-a-slider-up-and-down-a-step-at-a-time ()
  (let ((screen (show 'make-gallery)))
    (with-reader (reader screen)
      (let ((volume (element-named reader :volume)))
        (assert-true (increment volume))
        (assert-true (near 35 (says volume :value)) (says volume :value))
        (assert-true (near 35 (s:node-value (node-of screen :volume))))
        (assert-true (decrement volume))
        (assert-true (decrement volume))
        (assert-true (near 25 (says volume :value)) (says volume :value))
        ;; A press leaves the value a hair off, which does not matter to a step.
        (dotimes (i 15) (increment volume))
        (assert-equal 100d0 (says volume :value))
        (assert-false (increment volume))
        (assert-equal 100d0 (says volume :value))
        (dotimes (i 4) (decrement volume))
        (assert-true (near 80 (says volume :value)) (says volume :value))
        (dotimes (i 25) (decrement volume))
        (assert-equal 0d0 (says volume :value))
        (assert-false (decrement volume))))))

#+darwin
(define-test a-screen-reader-picks-an-option-and-a-row-by-pressing-them ()
  (let ((screen (show 'make-gallery)))
    (with-reader (reader screen)
      (let* ((flavour (element-named reader :flavour))
             (numbers (element-named reader :numbers))
             (sweet (third (parts-of flavour)))
             (two (second (parts-of numbers))))
        (assert-true (press sweet))
        (assert-equal "Sweet" (s:node-value (node-of screen :flavour)))
        (assert-equal '(0d0 0d0 1d0) (mapcar (lambda (e) (says e :value)) (parts-of flavour)))
        (assert-equal (list sweet) (chosen-parts flavour))
        (assert-true (press two))
        (assert-equal "Two" (s:node-value (node-of screen :numbers)))
        (assert-equal (list two) (chosen-parts numbers))
        (assert-equal '(nil t nil) (mapcar #'chosen-p (parts-of numbers)))))))

#+darwin
(define-test a-list-shows-a-screen-reader-the-rows-that-show-and-keeps-them-when-it-scrolls ()
  (let ((screen (show 'make-gallery)))
    (with-reader (reader screen)
      (let* ((numbers (element-named reader :numbers))
             (rows (parts-of numbers))
             (one (first rows))
             (three (third rows)))
        (objc:retain one)
        (unwind-protect
             (progn
               (told reader)
               (m:scroll (screen-session screen) :id :numbers :dy -2)
               (let ((now (parts-of numbers)))
                 (assert-equal '("Three" "Four" "Five") (mapcar (lambda (e) (says e :label)) now))
                 (assert-eql three (first now))
                 (assert-true (chosen-p (first now)))
                 (assert-equal '("numbers.2" "numbers.3" "numbers.4")
                               (mapcar (lambda (e) (ns-value (objc:msg-send :id e
                                                                            "accessibilityIdentifier")))
                                       now)))
               (let ((told (told reader)))
                 (assert-true (member (list (reader-view reader) :layout-changed) told
                                      :test #'equal))
                 ;; A row that is kept is told that it moved, as the cursor of a screen reader that
                 ;; is on it goes where it is.
                 (assert-true (member (list three :moved) told :test #'equal)))
               ;; What scrolled out of sight is gone, and does not speak for what came in.
               (assert-eq nil (says one :label)))
          (objc:release one))))))

#+darwin
(define-test a-screen-reader-is-told-when-a-slider-moves-and-when-a-choice-is-made ()
  (let ((screen (show 'make-gallery)))
    (with-reader (reader screen)
      (let* ((volume (element-named reader :volume))
             (flavour (element-named reader :flavour))
             (numbers (element-named reader :numbers))
             (options (parts-of flavour))
             (rows (parts-of numbers)))
        (told reader)
        (increment volume)
        (assert-true (member (list volume :value-changed) (told reader) :test #'equal))
        (press (third options))
        (let ((told (told reader)))
          (assert-true (member (list (second options) :value-changed) told :test #'equal))
          (assert-true (member (list (third options) :value-changed) told :test #'equal)))
        (press (second rows))
        (let ((told (told reader)))
          (assert-true (member (list numbers :selection-changed) told :test #'equal))
          (assert-eql 1 (count-if (lambda (each) (eq (second each) :selection-changed)) told)))))))

#+darwin
(define-test the-parts-are-inside-what-they-are-parts-of-and-a-point-finds-the-part ()
  (let ((screen (show 'make-gallery)))
    (with-reader (reader screen)
      (let* ((flavour (element-named reader :flavour))
             (options (parts-of flavour))
             (view (reader-view reader)))
        (destructuring-bind (gx gy gw gh) (frame-of flavour)
          (dolist (option options)
            (destructuring-bind (x y width height) (frame-of option)
              (assert-true (and (<= (- gx 1d-6) x) (<= (- gy 1d-6) y)
                                (<= (+ x width) (+ gx gw 1d-6)) (<= (+ y height) (+ gy gh 1d-6)))
                           (frame-of option) (frame-of flavour)))))
        (destructuring-bind (x y width height) (frame-of (third options))
          (assert-eql (third options)
                      (objc:msg-send :id view "accessibilityHitTest:"
                                     (:point (+ x (/ width 2)) (+ y (/ height 2))))))
        (let ((row (first (parts-of (element-named reader :numbers)))))
          (destructuring-bind (x y width height) (frame-of row)
            (assert-eql row
                        (objc:msg-send :id view "accessibilityHitTest:"
                                       (:point (+ x (/ width 2)) (+ y (/ height 2)))))))))))

#+darwin
(define-test a-slider-and-a-choice-that-are-not-enabled-say-so-and-refuse ()
  (let ((screen (show 'make-locked)))
    (with-reader (reader screen)
      (let* ((volume (element-named reader :volume))
             (pair (element-named reader :pair))
             (options (parts-of pair)))
        (assert-false (enabled-p volume))
        (assert-false (increment volume))
        (assert-false (decrement volume))
        (assert-equal 10d0 (says volume :value))
        (assert-equal '(nil nil) (mapcar #'enabled-p options))
        (assert-false (press (second options)))
        (assert-equal '(1d0 0d0) (mapcar (lambda (e) (says e :value)) options))))))

(defvar *slides* 0 "How many times the slider in MAKE-WHOLE-SLIDER has said it was moved.")

(defun make-whole-slider ()
  "A slider whose value the app keeps as a whole number, as a font size or a count is."
  (session-let ((size 5))
    (lambda ()
      (column (:gap 8)
        (multiple-value-bind (value moved) (slider size 0 10 :id :whole)
          (when moved
            (incf *slides*)
            (setf size (round value))))
        (label (format nil "~d" size) :id :whole-value)))))

(define-test a-slider-held-still-is-not-moved-again-when-the-app-rounds-its-value ()
  (let ((*slides* 0)
        (warned nil))
    (handler-bind ((core:settle-cap-reached (lambda (warning)
                                              (setf warned t)
                                              (muffle-warning warning))))
      (let ((screen (show 'make-whole-slider)))
        (multiple-value-bind (x y width height) (core:lookup-target (screen-app screen) :whole)
          ;; The thumb's middle travels the width less the thumb, 16: a press at 7.3 of the 10.
          (let ((px (+ x 8 (* 0.73 (- width 16)))) (py (+ y (/ height 2))))
            (pointer screen :move px py)
            (pointer screen :down px py :button 0 :buttons 1)
            ;; It moved once, and the app holds 7, which is what it shows, though the pointer is
            ;; still at 7.3.
            (assert-eql 1 *slides*)
            (assert-equal "7" (text-in screen :whole-value))
            (assert-eql 7d0 (s:node-value (node-of screen :whole)))
            ;; Held there for a frame more, it is not moved again.
            (draw screen)
            (assert-eql 1 *slides*)
            ;; Dragged on, it is.
            (pointer screen :move (+ px 37) py :buttons 1)
            (assert-eql 2 *slides*)
            (assert-equal "9" (text-in screen :whole-value))
            (pointer screen :up (+ px 37) py :button 0)
            ;; A key moves it on, and a press where the pointer last was slides it back there.
            (key screen core:+key-right+)
            (assert-equal "10" (text-in screen :whole-value))
            (pointer screen :down (+ px 37) py :button 0 :buttons 1)
            (pointer screen :up (+ px 37) py :button 0)
            (assert-equal "9" (text-in screen :whole-value))))
        (assert-false warned)))))

#+darwin
(define-test the-system-is-told-once-something-has-asked-for-the-screen-and-not-before ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (let ((bridge (reader-bridge reader)))
        ;; The system does not say that a screen reader runs (it was found to say so wrongly), and
        ;; nothing has asked what the window shows: nothing is worked out or told.
        (setf (screen-reader:bridge-assistive bridge) (constantly nil))
        (click screen :count-button)
        (assert-false (screen-reader:bridge-watched bridge))
        (assert-equal '() (told reader))
        ;; Something asks, and from then on what changes is told.
        (let ((count (element-named reader :count)))
          (assert-true (screen-reader:bridge-watched bridge))
          (told reader)
          (click screen :count-button)
          (assert-true (member (list count :value-changed) (told reader) :test #'equal))
          (assert-equal "2" (says count :value)))))))

(defun make-notices ()
  "A live label and a live paragraph beside a label that is not live, all three changed by one button,
and another live label that comes with the first press."
  (session-let ((presses 0))
    (lambda ()
      (column (:gap 4)
        (label (format nil "Saved ~d" presses) :id :saved :live t)
        (paragraph (format nil "Message ~d" presses) :id :message :live t)
        (label (format nil "Quiet ~d" presses) :id :quiet)
        (when (plusp presses)
          (label "Late" :id :late :live t))
        (when (button "Press" :id :press)
          (incf presses))))))

#+darwin
(define-test a-live-text-is-read-out-when-it-changes-and-nothing-else-is ()
  (let ((screen (show 'make-notices)))
    (with-reader (reader screen)
      ;; Something asks what the window shows, and the texts it shows are not read out for that.
      (element-named reader :saved)
      (draw screen)
      (assert-equal '() (spoken reader))
      (assert-true (s:node-property (node-of screen :saved) :live))
      (assert-true (s:node-property (node-of screen :message) :live))
      (assert-false (s:node-property (node-of screen :quiet) :live))
      ;; The live ones are read out when they change, the other is not, and one that does not change
      ;; is not read again.
      (click screen :press)
      (assert-equal '("Saved 1" "Message 1") (spoken reader))
      ;; A live text that has come is there to be read, and is not read out for coming.
      (assert-true (element-named reader :late))
      (draw screen)
      (assert-equal '() (spoken reader))
      (click screen :press)
      (assert-equal '("Saved 2" "Message 2") (spoken reader)))))

#+darwin
(define-test the-count-is-read-out-when-a-screen-reader-presses-the-button ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (let ((button (element-named reader :count-button)))
        (assert-equal '() (spoken reader))
        (press button)
        (press button)
        (assert-equal '("1" "2") (spoken reader))))))

#+darwin
(define-test the-system-takes-every-kind-of-notification-for-an-element ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      ;; The way the bridge tells the system when no test stands in for it: each kind is made into the
      ;; system's own notification, which fails here if the system has no such thing.
      (let ((post (screen-reader:bridge-poster (a11y:make-bridge)))
            (count (element-named reader :count)))
        (dolist (kind '(:layout-changed :value-changed :selection-changed :focused-changed
                        :moved :resized))
          (funcall post count kind))
        (funcall post (reader-view reader) :layout-changed (list count))
        (funcall post 0 :moved)
        (press (element-named reader :count-button))
        (assert-equal "1" (says count :value))))))

#+darwin
(define-test the-system-takes-an-announcement-through-the-window ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      ;; The way the bridge has text read out when no test stands in for it. The system has no
      ;; screen reader here to hear it, so what is checked is that asking goes through, for a view
      ;; in a window, for words that are none, and for no view at all, and that the app goes on.
      (let ((speak (screen-reader:bridge-announcer (a11y:make-bridge))))
        (funcall speak (reader-view reader) "Counted")
        (funcall speak (reader-view reader) "")
        (funcall speak 0 "Nowhere")
        (press (element-named reader :count-button))
        (assert-equal "1" (says (element-named reader :count) :value))))))

#+darwin
(define-test a-screen-reader-is-told-where-things-went-when-the-layout-shifts ()
  (let ((screen (show 'counter:make-counter)))
    (with-reader (reader screen)
      (let ((count (element-named reader :count))
            (button (element-named reader :count-button)))
        (told reader)
        ;; While the count has one digit nothing moves, and nothing is told of it.
        (dotimes (index 9)
          (press button))
        (let ((told (told reader)))
          (assert-false (member :moved told :key #'second))
          (assert-false (member :resized told :key #'second))
          (assert-false (find-if #'third told)))
        ;; With the tenth press the count is wider and the button is pushed along: the cursor of a
        ;; screen reader that is on the button would stay where the button was.
        (press button)
        (assert-equal "10" (says count :value))
        (let ((told (told reader)))
          (assert-true (member (list count :resized) told :test #'equal))
          (assert-true (member (list button :moved) told :test #'equal))
          (assert-false (member (list button :resized) told :test #'equal))
          (assert-false (member (list count :moved) told :test #'equal))
          ;; And a layout change of the view that names both, which is what VoiceOver draws its cursor
          ;; again for.
          (let ((layout (find-if #'third told)))
            (assert-true layout)
            (assert-eql (reader-view reader) (first layout))
            (assert-eq :layout-changed (second layout))
            (assert-equal 2 (length (third layout)))
            (assert-true (member button (third layout)))
            (assert-true (member count (third layout)))))))))

#+darwin
(define-test a-thing-that-comes-is-not-told-to-have-moved-and-the-ones-it-pushes-are ()
  (let ((screen (show 'make-notices)))
    (with-reader (reader screen)
      (let ((button (element-named reader :press)))
        (told reader)
        (press button)
        (let ((late (element-named reader :late))
              (told (told reader)))
          (assert-true late)
          (assert-true (member (list button :moved) told :test #'equal))
          (assert-false (member (list late :moved) told :test #'equal))
          (assert-false (member (list late :resized) told :test #'equal)))))))

;;; --- themes ---

(defun middle-color (screen id)
  "The colour drawn at the middle of the control ID (the colour of a button, under its words)."
  (multiple-value-bind (x y width height) (core:lookup-target (screen-app screen) id)
    (color-at screen (+ x (/ width 2)) (+ y (/ height 2)))))

(defun same-theme-p (a b)
  (every (lambda (setting) (equal (theme-setting a setting) (theme-setting b setting)))
         +theme-settings+))

(define-test the-window-is-dark-or-light-as-the-system-is ()
  (let ((screen (show 'counter:make-counter)))
    (assert-eql (theme-setting (find-theme :dark) :background) (color-at screen 1 1))
    (assert-eql (theme-setting (find-theme :dark) :button) (middle-color screen :count-button))
    ;; The system goes light, and nothing else changes: the next frame is drawn light.
    (setf (core:context-appearance (screen-context screen)) :light)
    (draw screen)
    (assert-eql (theme-setting (find-theme :light) :background) (color-at screen 1 1))
    (assert-eql (theme-setting (find-theme :light) :button) (middle-color screen :count-button))))

(define-test an-app-is-told-whether-the-window-is-dark-or-light ()
  (let ((screen (show (lambda ()
                        (lambda ()
                          (label (string-downcase (appearance)) :id :mode))))))
    (assert-equal "dark" (text-in screen :mode))
    (setf (core:context-appearance (screen-context screen)) :light)
    (draw screen)
    (assert-equal "light" (text-in screen :mode))))

(defun make-themed ()
  "A button in the window's theme, and one in the theme :test-sea."
  (lambda ()
    (column (:gap 10)
      (button "Plain" :id :plain)
      (with-theme (:test-sea)
        (button "Sea" :id :sea)))))

(define-test a-part-of-the-screen-is-drawn-in-the-theme-it-is-described-in ()
  (define-theme :test-sea () :accent "#20a090")
  (let ((screen (show 'make-themed))
        (dark (theme-setting (find-theme :dark) :button)))
    (assert-eql dark (middle-color screen :plain))
    (assert-eql (parse-color "#20a090") (middle-color screen :sea))
    ;; Defined again (as an edit in the editor does), it is drawn in the new colour, though the app
    ;; described nothing new.
    (define-theme :test-sea () :accent "#c06030")
    (draw screen)
    (assert-eql (parse-color "#c06030") (middle-color screen :sea))
    (assert-eql dark (middle-color screen :plain))))

;;; The colours the words in the control ID are drawn in, top to bottom, each run of one colour once.
(defun word-colors (screen id)
  (multiple-value-bind (left top width height) (core:lookup-target (screen-app screen) id)
    (let* ((list (screen-list screen))
           (glyphs (loop :for index :below (core:display-list-count list)
                         :when (and (= (core:display-list-kind list index) core:+command-glyph+)
                                    (< left (core:display-list-x list index) (+ left width))
                                    (< top (core:display-list-y list index) (+ top height)))
                           :collect (cons (core:display-list-y list index)
                                          (core:display-list-color list index))))
           (colors '()))
      (dolist (glyph (stable-sort glyphs #'< :key #'car) (nreverse colors))
        (unless (eql (cdr glyph) (first colors))
          (push (cdr glyph) colors))))))

(defun make-fruit-list ()
  (session-let ((picked 1))
    (lambda ()
      (multiple-value-bind (index changed)
          (list-box '("Apple" "Banana" "Cherry" "Damson") picked :id :fruit :rows 4)
        (when changed (setf picked index))))))

(define-test the-words-of-a-chosen-row-are-readable-on-its-highlight-in-dark-and-light ()
  (let ((screen (show 'make-fruit-list)))
    (dolist (appearance '(:dark :light))
      (setf (core:context-appearance (screen-context screen)) appearance)
      (draw screen)
      (let ((theme (find-theme appearance))
            (colors (word-colors screen :fruit)))
        ;; Apple in the text's colour, Banana on the highlight in the button's words' colour, and
        ;; Cherry and Damson in the text's again.
        (assert-equal (list (theme-setting theme :text) (theme-setting theme :button-text)
                            (theme-setting theme :text))
                      colors appearance)
        (assert-true (>= (contrast-ratio (second colors) (theme-setting theme :row-selected)) 4.5)
                     appearance)))))

(define-test a-theme-given-an-accent-works-out-what-comes-from-it-and-keeps-the-rest ()
  (let ((dark (find-theme :dark))
        (sea (make-theme :accent "#20a090")))
    (assert-eql (parse-color "#20a090") (theme-setting sea :button))
    (assert-eql (parse-color "#20a090") (theme-setting sea :row-selected))
    ;; Worked out from the accent: not dark's, and not the accent itself.
    (dolist (setting '(:button-hover :button-pressed :thumb :ring))
      (assert-false (eql (theme-setting dark setting) (theme-setting sea setting)) setting)
      (assert-false (eql (parse-color "#20a090") (theme-setting sea setting)) setting))
    ;; Not from the accent: dark's, as they were.
    (dolist (setting '(:background :text :panel :field-border :field-fill :dim-text :row-hover))
      (assert-eql (theme-setting dark setting) (theme-setting sea setting) setting))
    ;; Given as well as the accent, it is what was given.
    (assert-eql (parse-color "#ff0000")
                (theme-setting (make-theme :accent "#20a090" :button-hover "#ff0000")
                               :button-hover))))

(define-test a-theme-written-down-defines-the-same-theme-again ()
  (let* ((theme (make-theme :name :test-written :base :light :accent "#20a090" :ring "#ffeedd"
                            :font-size 17 :radius 9))
         (form (theme-form theme)))
    (assert-eq 'define-theme (first form))
    (eval form)
    (assert-true (same-theme-p theme (find-theme :test-written)))
    ;; And not merely any theme: the light one is not it.
    (assert-false (same-theme-p theme (find-theme :light)))))

(defparameter *label-theme* :dark)

#+darwin
(define-test a-theme-with-another-font-lays-its-text-out-again ()
  ;; With the real text engine (the fake one measures every font alike): only the font's name
  ;; changes, so nothing but the theme says that the label is not as wide as it was.
  (define-theme :test-courier () :font-name "Courier")
  (objc:with-masked-float-traps
    (objc:with-autorelease-pool
      (let* ((host (macos-host:make-host (make-instance 'core:app-instance) (device:default-device)
                                   target:+pixel-format-bgra8-unorm+ :capacity 1024 :scale 2))
             (context (host:host-context host))
             (instance (core:with-kept-state ((core:make-kept-state))
                        (app:make-app-instance
                         (lambda ()
                           (lambda ()
                             (with-theme (*label-theme*)
                               (label "iiiiiiii" :id :word)))))))
             (list (core:make-display-list :capacity 4096)))
        (setf (core:context-width context) 360f0
              (core:context-height context) 320f0)
        (flet ((width ()
                 (core:settle-frame instance context list)
                 (nth-value 2 (core:lookup-target instance :word))))
          (let* ((*label-theme* :dark) (narrow (width))
                 (*label-theme* :test-courier) (wide (width)))
            (assert-true (> wide (* 1.5 narrow)) narrow wide)))))))

;;; --- Aqua widget style ---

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

(defun make-aqua-showcase (&optional (theme :aqua))
  (lambda ()
    (with-theme (theme)
      (stack (:id :root)
        (scroll (:id :page :height 1400 :width 800)
          (padding (:all 16)
            (column (:gap 10 :cross-align :stretch)
              (label "Aqua" :id :title :font :heading)
              (paragraph "All built-in widgets drawn in the Aqua style." :id :intro)
              (divider :id :rule)
              (row (:gap 8)
                (button "Primary" :id :btn-primary :style :primary)
                (button "Secondary" :id :btn-secondary :style :secondary)
                (button "Plain" :id :btn-plain :style :plain)
                (button "Disabled" :id :btn-disabled :enabled nil))
              (text-field "Hello" :id :field :width 200)
              (text-area (format nil "Line 1~%Line 2") :id :area :width 240 :rows 2)
              (row (:gap 12)
                (checkbox "Box" t :id :chk-box :style :box)
                (checkbox "Tick" nil :id :chk-tick :style :tick)
                (switch "On" t :id :sw))
              (choice '("One" "Two" "Three") 1 :id :radio)
              (choice '("List" "Icons" "Columns") 0 :id :seg :style :segmented)
              (tabs '("General" "Display" "Sound") 1 :id :tabs)
              (row (:gap 10)
                (dropdown '("Apple" "Banana") 0 :id :dd-btn :style :button)
                (dropdown '("One" "Two") 1 :id :dd-field :style :field)
                (dropdown '("Small" "Large") 0 :id :dd-plain :style :plain)
                (menu-button "Actions" '("New" "Open") :id :mb))
              (slider 50 0 100 :id :sl)
              (slider 40 0 100 :id :sl-line :style :line)
              (progress 0.65 :id :prog)
              (spinner :id :spin)
              (list-box '("Alpha" "Beta" "Gamma" "Delta") 1 :id :lb :rows 3)
              (tree '("Root" "Child") :id :tr :selected "Root"
                    :children (lambda (n) (if (equal n "Root") '("Sub") nil)))
              (split (:id :sp :height 40)
                (label "Left" :id :left)
                (label "Right" :id :right))
              (panel (:id :card :all 8)
                (label "Card" :id :card-text))
              (pressable (:id :tog :all 6 :selected t)
                (label "Selected" :id :tog-text))
              (dialog (:id :dlg :open t :title "Confirm")
                (label "Are you sure?" :id :dlg-body))
              (toast "Saved changes"))))))))

(defun show-sized (constructor width height)
  (let* ((state (core:make-kept-state))
         (instance (core:with-kept-state (state) (app:make-app-instance constructor)))
         (screen (%make-screen instance (fake:make-fake-context :width width :height height)
                               (core:make-display-list :capacity 8192) state)))
    (draw screen)
    screen))

(define-test aqua-theme-draws-pinstripes-gradients-and-shadows-for-built-in-widgets ()
  (let* ((aqua (find-theme :aqua))
         (light (find-theme :light))
         (aqua-light (make-theme :base :light :style :aqua))
         (graphite (make-theme :name :test-graphite-aqua :base :aqua :accent "#6c7d8e")))
    ;; Theme schema and round-trip.
    (assert-eq :aqua (theme-style aqua))
    (assert-eq :default (theme-style light))
    (let ((form (theme-form aqua)))
      (assert-eq 'define-theme (first form))
      (assert-true (same-theme-p aqua (find-theme (eval form)))))
    ;; Readability: every pair meets WCAG AA.
    (dolist (pair '((:text :background 4.5)
                    (:text :panel 4.5)
                    (:dim-text :panel 3.0)
                    (:button-text :button 4.5)
                    (:button-text :row-selected 4.5)
                    (:text :field-fill 4.5)
                    (:tooltip-text :tooltip 4.5)))
      (destructuring-bind (fg bg min-ratio) pair
        (assert-true (>= (contrast-ratio (theme-setting aqua fg) (theme-setting aqua bg)) min-ratio)
                     pair (contrast-ratio (theme-setting aqua fg) (theme-setting aqua bg)))))
    ;; Display-list commands emitted for the Aqua showcase.
    (let ((screen (show-sized (lambda () (make-aqua-showcase :aqua)) 800f0 1400f0)))
      (let ((list (screen-list screen)))
        (assert-true (has-command-kind-p list core:+command-pinstripe+))
        (assert-true (has-command-kind-p list core:+command-rounded-gradient+))
        (assert-true (has-command-kind-p list core:+command-diagonal-stripe+))
        (assert-true (has-command-kind-p list core:+command-shadow+))
        ;; Style change alters display list even with identical colours.
        (let ((plain-hash (core:display-list-hash
                           (screen-list (show-sized (lambda () (make-aqua-showcase :light))
                                                    800f0 1400f0))))
              (aqua-hash (core:display-list-hash
                          (screen-list (show-sized (lambda () (make-aqua-showcase aqua-light))
                                                   800f0 1400f0)))))
          (assert-false (eql plain-hash aqua-hash)))
        ;; Derived Graphite Aqua uses its own accent for primary buttons.
        (let ((blue-screen (show-sized (lambda () (make-aqua-showcase :aqua)) 800f0 1400f0))
              (graph-screen (show-sized (lambda () (make-aqua-showcase graphite)) 800f0 1400f0)))
          (multiple-value-bind (bx by bw bh) (core:lookup-target (screen-app blue-screen) :btn-primary)
            (let ((blue-top (command-color-in (screen-list blue-screen)
                                              core:+command-rounded-gradient+ bx by bw bh))
                  (graph-top (command-color-in (screen-list graph-screen)
                                               core:+command-rounded-gradient+ bx by bw bh)))
              (assert-true blue-top)
              (assert-true graph-top)
              (assert-false (eql blue-top graph-top)))))))
    ;; Gallery Aqua entry point builds and interacts.
    (let* ((screen (show 'gallery:make-aqua-gallery))
           (session (screen-session screen)))
      (assert-true (has-command-kind-p (screen-list screen) core:+command-pinstripe+))
      (m:click session :id :press)
      (assert-equal "Pressed 1 time." (s:node-name (node-of screen :presses))))))

(define-test system-6-theme-draws-checkerboards-hard-shadows-and-crisp-frames-for-built-in-widgets ()
  (let* ((sys6 (find-theme :system-6))
         (light (find-theme :light))
         (aqua (find-theme :aqua)))
    (assert-eq :system-6 (theme-style sys6))
    (let ((form (theme-form sys6)))
      (assert-eq 'define-theme (first form))
      (assert-true (same-theme-p sys6 (find-theme (eval form)))))
    (dolist (pair '((:text :background 4.5)
                    (:text :panel 4.5)
                    (:dim-text :panel 3.0)
                    (:button-text :button 4.5)
                    (:button-text :row-selected 4.5)
                    (:text :field-fill 4.5)
                    (:tooltip-text :tooltip 4.5)))
      (destructuring-bind (fg bg min-ratio) pair
        (assert-true (>= (contrast-ratio (theme-setting sys6 fg) (theme-setting sys6 bg)) min-ratio)
                     pair (contrast-ratio (theme-setting sys6 fg) (theme-setting sys6 bg)))))
    (let* ((screen (show-sized (lambda () (make-aqua-showcase :system-6)) 800f0 1400f0))
           (list (screen-list screen)))
      (assert-true (has-command-kind-p list core:+command-checkerboard+))
      (assert-true (loop :for i :below (core:display-list-count list)
                         :thereis (> (core:display-list-kind list i) core:+command-rounded-stroke+)))
      ;; Pure 1-bit QuickDraw style emits no blurred GPU shadows.
      (assert-false (has-command-kind-p list core:+command-shadow+))
      (let ((sys6-hash (core:display-list-hash list))
            (light-hash (core:display-list-hash
                         (screen-list (show-sized (lambda () (make-aqua-showcase light))
                                                  800f0 1400f0))))
            (aqua-hash (core:display-list-hash
                        (screen-list (show-sized (lambda () (make-aqua-showcase aqua))
                                                 800f0 1400f0)))))
        (assert-false (eql sys6-hash light-hash))
        (assert-false (eql sys6-hash aqua-hash))))
    (let* ((screen (show 'gallery:make-system-6-gallery))
           (session (screen-session screen)))
      (assert-true (has-command-kind-p (screen-list screen) core:+command-checkerboard+))
      (m:click session :id :press)
      (assert-equal "Pressed 1 time." (s:node-name (node-of screen :presses))))))

(define-test genera-theme-draws-checkerboard-shadows-crisp-frames-and-no-blur-for-built-in-widgets ()
  (let* ((genera (find-theme :genera))
         (light (find-theme :light))
         (aqua (find-theme :aqua))
         (sys6 (find-theme :system-6)))
    (assert-eq :genera (theme-style genera))
    (assert-eql 0 (theme-setting genera :radius))
    (let ((form (theme-form genera)))
      (assert-eq 'define-theme (first form))
      (assert-true (same-theme-p genera (find-theme (eval form)))))
    (dolist (pair '((:text :background 4.5)
                    (:text :panel 4.5)
                    (:dim-text :panel 3.0)
                    (:button-text :button 4.5)
                    (:button-text :row-selected 4.5)
                    (:text :field-fill 4.5)
                    (:tooltip-text :tooltip 4.5)))
      (destructuring-bind (fg bg min-ratio) pair
        (assert-true (>= (contrast-ratio (theme-setting genera fg) (theme-setting genera bg)) min-ratio)
                     pair (contrast-ratio (theme-setting genera fg) (theme-setting genera bg)))))
    (let* ((screen (show-sized (lambda () (make-aqua-showcase :genera)) 800f0 1400f0))
           (list (screen-list screen)))
      (assert-true (has-command-kind-p list core:+command-checkerboard+))
      (assert-true (loop :for i :below (core:display-list-count list)
                         :thereis (> (core:display-list-kind list i) core:+command-rounded-stroke+)))
      ;; Monochrome Lisp Machine style emits no blurred GPU shadows.
      (assert-false (has-command-kind-p list core:+command-shadow+))
      (let ((genera-hash (core:display-list-hash list))
            (light-hash (core:display-list-hash
                         (screen-list (show-sized (lambda () (make-aqua-showcase light))
                                                  800f0 1400f0))))
            (aqua-hash (core:display-list-hash
                        (screen-list (show-sized (lambda () (make-aqua-showcase aqua))
                                                 800f0 1400f0))))
            (sys6-hash (core:display-list-hash
                        (screen-list (show-sized (lambda () (make-aqua-showcase sys6))
                                                 800f0 1400f0)))))
        (assert-false (eql genera-hash light-hash))
        (assert-false (eql genera-hash aqua-hash))
        (assert-false (eql genera-hash sys6-hash))))
    (let* ((screen (show 'gallery:make-genera-gallery))
           (session (screen-session screen)))
      (assert-true (has-command-kind-p (screen-list screen) core:+command-checkerboard+))
      (m:click session :id :press)
      (assert-equal "Pressed 1 time." (s:node-name (node-of screen :presses))))))

;;; --- the bar of what scrolls, and what says that there is more ---

(defun make-barred (theme)
  "Drawn in THEME: a scroll container, a lazy list and a list box, each with more than it shows, whose
right edges are at 220 points; the list box says what is picked in it."
  (session-let ((picked 1))
    (lambda ()
      (with-theme (theme)
        (padding (:all 20)
          (column (:gap 20)
            (scroll (:id :scroll :height 140 :width 200 :cross-align :stretch)
              (dotimes (i 40)
                (panel (:id i :all 0 :color :row-hover :height 20) (label "In" :id :words))))
            (lazy-list (i (loop :for i :below 500 :collect i) :id :lazy :height 140 :width 200)
              (panel (:id :cell :all 0 :color :row-hover :height 20) (label "Row" :id :words)))
            (multiple-value-bind (index changed)
                (list-box (loop :for i :below 40 :collect (format nil "Item ~d" i)) picked
                          :id :list :rows 6 :width 200)
              (when changed (setf picked index)))
            (label (format nil "Picked ~d" picked) :id :picked)))))))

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

(define-test the-bar-of-what-scrolls-is-dragged-by-its-thumb-in-every-style ()
  (dolist (theme '(:light :aqua :system-6 :genera :almighty :almighty-lisp :almighty-dark :studio))
    (let ((screen (show-sized (lambda () (make-barred theme)) 400f0 640f0)))
      (dolist (id '(:scroll :lazy))
        ;; Taken by the thumb, at the top (under the arrow of a style that has one), to the bottom.
        (let ((y (drag-in screen id 216 14 300)))
          (assert-eql (- (s:node-property (node-of screen id) :content-height) 140f0)
                      (offset-of screen id) theme id)
          ;; The pointer out of the window (nowhere) does not move it, and back at where it took hold,
          ;; the thumb is where it was.
          (pointer screen :leave 0 0)
          (assert-true (plusp (offset-of screen id)) theme id)
          (pointer screen :move 500 (- y 286) :buttons 1)
          (assert-true (< (abs (offset-of screen id)) 0.01) theme id)
          ;; Let go, it stays.
          (pointer screen :up 500 (- y 286) :button 0)
          (pointer screen :move 216 y)
          (assert-true (< (abs (offset-of screen id)) 0.01) theme id)))
      (let ((y (drag-in screen :list 216 14 300)))
        (pointer screen :up 216 y :button 0)
        (assert-eql 34 (first-shown screen :list) theme)
        ;; A press on the bar is not one on a row.
        (assert-equal "Picked 1" (s:node-name (node-of screen :picked)) theme)))))

(define-test a-press-on-the-track-of-a-bar-moves-by-a-windowful ()
  (let ((screen (show-sized (lambda () (make-barred :genera)) 400f0 640f0)))
    (flet ((tap (id at)
             (pointer screen :up 216 (drag-in screen id 216 at at) :button 0)))
      ;; A line of what showed stays.
      (tap :scroll 135)
      (assert-eql 116f0 (offset-of screen :scroll))
      (tap :scroll 2)
      (assert-eql 0f0 (offset-of screen :scroll))
      (tap :list 120)
      (assert-eql 5 (first-shown screen :list))
      (assert-equal "Picked 1" (s:node-name (node-of screen :picked)))
      ;; Beside the bar, it is a press on a row.
      (pointer screen :up 100 (drag-in screen :list 100 5 5) :button 0)
      (assert-equal "Picked 5" (s:node-name (node-of screen :picked))))))

(defun commands-of (screen)
  "What SCREEN draws, each a list of its kind, x, y, width, height, corner radius and colour."
  (let ((list (screen-list screen)))
    (loop :for i :below (core:display-list-count list)
          :collect (list (core:display-list-kind list i)
                         (core:display-list-x list i) (core:display-list-y list i)
                         (core:display-list-width list i) (core:display-list-height list i)
                         (core:display-list-parameter list i) (core:display-list-color list i)))))

(define-test genera-is-square-has-a-wide-bar-and-shade-where-there-is-more ()
  (let* ((screen (show-sized (lambda () (make-barred :genera)) 400f0 640f0))
         (ink (theme-setting (find-theme :genera) :text)))
    (labels ((gradients (id wide)
               ;; The gradients in ID that are as wide as what shows (WIDE) or as the bar, as how far
               ;; down each begins and its colour there.
               (multiple-value-bind (x y w h) (core:lookup-target (screen-app screen) id)
                 (loop :for (kind cx cy cw nil nil color) :in (commands-of screen)
                       :when (and (= kind core:+command-rounded-gradient+)
                                  (<= x cx (+ x w)) (<= y cy (+ y h))
                                  (if wide (>= cw 180) (= cw 16)))
                         :collect (cons (- cy y) color))))
             (shaded (id)
               ;; Which edges are in shade: :above, :below.
               (loop :for (from) :in (gradients id t)
                     :collect (if (< from 20) :above :below)))
             (thumb (id) (cdr (first (gradients id nil)))))
      ;; What is inside is kept out of the wide bar.
      (assert-eql 180f0 (third (s:node-bounds (node-of screen 0))))
      (dolist (id '(:scroll :lazy :list))
        (let ((resting (thumb id)))
          (assert-true (> (contrast-ratio resting ink) 15) id)
          ;; At the top: more below only. In the middle: both. At the end: above only.
          (assert-equal '(:below) (shaded id) id)
          (let ((y (drag-in screen id 216 10 50)))
            (assert-equal '(:above :below) (shaded id) id)
            ;; Held, the thumb is darker, and not black.
            (assert-true (> (contrast-ratio resting (thumb id)) 1.2) id)
            (assert-true (> (contrast-ratio (thumb id) ink) 10) id)
            (pointer screen :move 216 (+ y 200) :buttons 1)
            (assert-equal '(:above) (shaded id) id)
            (pointer screen :up 216 (+ y 200) :button 0)
            (assert-eql resting (thumb id) id)))))
    ;; Nothing has round corners, though a panel's :radius is 8 if not given.
    (let ((square (show-sized
                   (lambda ()
                     (lambda ()
                       (with-theme (:genera)
                         (column ()
                           (panel (:id :cell :all 8 :color :row-hover :border-color :text)
                             (label "a" :id :words))
                           (pressable (:id :key :all 8 :color :row-hover :border-color :text)
                             (label "b" :id :words))
                           (pressable (:id :glass :all 8 :color "#00000020")
                             (label "c" :id :words))))))
                   200f0 200f0)))
      (loop :for (kind nil nil nil nil radius) :in (commands-of square)
            :when (or (= kind core:+command-rounded-rect+) (= kind core:+command-rounded-gradient+)
                      (> kind core:+command-rounded-stroke+))
              :do (assert-true (zerop radius) kind)))))

(define-test genera-buttons-are-light-stand-over-a-shadow-and-sink-when-pressed ()
  (let ((ink (theme-setting (find-theme :genera) :text)))
    (dolist (look '(:primary :secondary :pressable :coloured :toggle))
      (let ((screen (show-sized
                     (lambda ()
                       (lambda ()
                         (with-theme (:genera)
                           (padding (:all 20)
                             (ecase look
                               ((:primary :secondary) (button "Go" :id :go :style look))
                               (:pressable (pressable (:id :go :all 6 :look :button) (label "Go" :id :words)))
                               (:coloured (pressable (:id :go :all 6 :color :row-hover) (label "Go" :id :words)))
                               (:toggle (pressable (:id :go :all 6 :selected t) (label "Go" :id :words))))))))
                     200f0 100f0)))
        (multiple-value-bind (x y w h) (core:lookup-target (screen-app screen) :go)
          (flet ((faces ()
                   (loop :for (kind nil nil nil nil nil color) :in (commands-of screen)
                         :when (= kind core:+command-rounded-gradient+) :collect color))
                 (edges ()
                   (loop :for (kind cx cy cw ch) :in (commands-of screen)
                         :when (> kind core:+command-rounded-stroke+) :collect (list cx cy cw ch)))
                 (words ()
                   (remove-duplicates (loop :for (kind nil nil nil nil nil color) :in (commands-of screen)
                                            :when (= kind core:+command-glyph+) :collect color)))
                 (cast-shadow ()
                   ;; What reaches past the face, down and to the right.
                   (loop :for (kind cx cy cw ch nil color) :in (commands-of screen)
                         :when (and (= kind core:+command-rect+) (< x cx (+ x 10)) (< y cy (+ y 10))
                                    (> (+ cx cw) (+ x w)) (> (+ cy ch) (+ y h)))
                           :collect color)))
            (flet ((check-face ()
                     ;; One light face, its words in ink that reads on it, and one edge, its own.
                     (assert-eql 1 (length (faces)) look)
                     (assert-true (> (contrast-ratio (first (faces)) ink) 7) look (faces))
                     (assert-equal (list ink) (words) look)
                     (assert-equal (list (list x y w h)) (edges) look)))
              (check-face)
              (unless (eq look :toggle)
                (assert-true (cast-shadow) look)
                ;; You can see the page through it.
                (assert-true (every (lambda (color) (< (logand color #xFF) 128)) (cast-shadow)) look)
                (let ((raised (first (faces))))
                  (pointer screen :move (+ x 5) (+ y 5))
                  (check-face)
                  (assert-true (cast-shadow) look)
                  (pointer screen :down (+ x 5) (+ y 5) :button 0 :buttons 1)
                  (check-face)
                  (assert-false (cast-shadow) look)
                  (assert-true (> (contrast-ratio raised (first (faces))) 1.2) look))))))))))

;;; --- Almighty widget style ---

(defmacro show-one ((theme &key (width 300f0) (height 200f0)) &body body)
  "A screen that shows the widget BODY describes in THEME, 20 points from the top left."
  `(show-sized (lambda () (lambda () (with-theme (,theme) (padding (:all 20) ,@body)))) ,width ,height))

(defparameter +square-icon+
  (make-image 16 16 (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 255) :scale 2))

(defun show-pressable (theme look)
  "A screen that shows what is pressed as LOOK, with the id :go and the words Go, in THEME."
  (show-one (theme)
    (ecase look
      ((:primary :secondary :plain) (button "Go" :id :go :style look))
      (:icon (button "Go" :id :go :icon +square-icon+))
      (:off (button "Go" :id :go :enabled nil))
      (:pressable (pressable (:id :go :all 6) (label "Go" :id :words)))
      (:look-button (pressable (:id :go :all 6 :look :button) (label "Go" :id :words)))
      (:colored (pressable (:id :go :all 6 :color "#ddeeff") (label "Go" :id :words)))
      (:glass (pressable (:id :go :all 6 :color "#00000020") (label "Go" :id :words)))
      (:toggle (pressable (:id :go :all 6 :selected t) (label "Go" :id :words)))
      (:menu (menu-button "Go" '("New" "Open") :id :go))
      (:dropdown (dropdown '("Go" "Come") 0 :id :go))
      (:field (dropdown '("Go" "Come") 0 :id :go :style :field))
      (:plain-dropdown (dropdown '("Go" "Come") 0 :id :go :style :plain))
      (:tabs (tabs '("Go" "Come") 0 :id :go))
      (:bare-tabs (tabs '("Go" "Come") 0 :id :go :rule nil))
      (:segments (choice '("Go" "Come") 0 :id :go :style :segmented))
      (:dark (pressable (:id :go :all 6 :color "#203050") (label "Go" :id :words)))
      (:dark-toggle (pressable (:id :go :all 6 :selected t :selected-color "#203050") (label "Go" :id :words)))
      (:toggle-off (pressable (:id :go :all 6 :selected nil) (label "Go" :id :words)))
      (:checkbox (checkbox "Go" t :id :go))
      (:switch (switch "Go" t :id :go))
      (:radio (choice '("Go" "Come") 0 :id :go)))))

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

(defun near-gray-p (color level)
  "True if each channel of COLOR is within 2 of LEVEL."
  (multiple-value-bind (r g b) (theme:unpack-color color)
    (every (lambda (channel) (<= (abs (- channel level)) 2)) (list r g b))))

(define-test almighty-theme-is-square-with-no-blur-and-can-be-read ()
  (let ((almighty (find-theme :almighty)))
    (assert-eq :almighty (theme-style almighty))
    (assert-true (member :almighty (style-names)))
    (let ((form (theme-form almighty)))
      (assert-eq 'define-theme (first form))
      (assert-true (same-theme-p almighty (find-theme (eval form)))))
    (dolist (pair '((:text :background 4.5) (:text :panel 4.5) (:dim-text :panel 3.0)
                    (:button-text :button 4.5) (:button-text :row-selected 4.5)
                    (:text :field-fill 4.5) (:tooltip-text :tooltip 4.5)))
      (destructuring-bind (fg bg min-ratio) pair
        (assert-true (>= (contrast-ratio (theme-setting almighty fg) (theme-setting almighty bg)) min-ratio)
                     pair)))
    ;; Every widget and a dialog: no shadow with a blur, and no round corner. The toast is left out: it is
    ;; in the window's theme, which is the system's light or dark one.
    (let* ((screen (show-sized (lambda () (make-aqua-showcase :almighty)) 800f0 1400f0))
           (commands (commands-of screen))
           (toast (theme-setting (find-theme (core:context-appearance (screen-context screen))) :tooltip)))
      (assert-true (of-kind core:+command-rounded-gradient+ commands))
      (assert-false (of-kind core:+command-shadow+ commands))
      (loop :for (kind nil nil nil nil radius color) :in commands
            :when (and (or (= kind core:+command-rounded-rect+) (= kind core:+command-rounded-gradient+)
                           (= kind core:+command-checkerboard+) (> kind core:+command-rounded-stroke+))
                       (/= color toast))
              :do (assert-true (zerop radius) kind)))
    (let ((screen (show 'gallery:make-almighty-gallery)))
      (assert-true (find-if (lambda (command) (near-gray-p (seventh command) #xD8))
                            (of-kind core:+command-rounded-gradient+ (commands-of screen))))
      (m:click (screen-session screen) :id :press)
      (assert-equal "Pressed 1 time." (s:node-name (node-of screen :presses))))))

(define-test almighty-pressables-are-light-cast-nothing-and-keep-their-size-in-every-state ()
  (let ((ink (theme-setting (find-theme :almighty) :text)))
    ;; How light the top of the face is, at rest, under the pointer and pressed.
    (loop :for (look . levels) :in '((:primary #xD8 #xE4 #xC2) (:secondary #xEA #xF3 #xD2)
                                     (:plain nil #xF3 #xD2) (:pressable #xEA #xF3 #xD2)
                                     (:look-button #xD8 #xE4 #xC2) (:colored) (:toggle #xC2 #xC2 #xC2)
                                     (:menu #xEA #xF3 nil) (:dropdown #xEA #xF3 nil)
                                     (:plain-dropdown nil #xF3 nil))
          :do (let* ((screen (show-pressable :almighty look))
                     (box (box-of screen :go))
                     (faces '()))
                (destructuring-bind (x y w h) box
                  (loop :for state :in '(:normal :hover :pressed)
                        :for level := (pop levels)
                        ;; Pressed, a dropdown and a menu button show their menu, which is not theirs.
                        :unless (and (eq state :pressed) (member look '(:menu :dropdown :plain-dropdown)))
                          :do (hold-at screen :go state)
                              (assert-equal box (box-of screen :go) look state)
                              (let ((face (seventh (first (of-kind core:+command-rounded-gradient+
                                                                   (commands-of screen))))))
                                (push (list face (mapcar #'cddr (commands-over screen :go))) faces)
                                (when level
                                  (assert-true (near-gray-p face level) look state face))
                                (when face
                                  (assert-true (> (contrast-ratio face ink) 10) look state)))
                              (loop :for (kind cx cy cw ch nil color) :in (commands-of screen)
                                    :do (when (= kind core:+command-glyph+)
                                          (assert-eql ink color look state))
                                        ;; Nothing is drawn past its edge (a plain dropdown's face is
                                        ;; two points wider on each side); what is as large as the
                                        ;; window is its background.
                                        (unless (or (= kind core:+command-glyph+) (>= cw 300))
                                          (let ((past (if (eq look :plain-dropdown) 2 0)))
                                            (assert-true (and (<= (- x past) cx) (<= y cy)
                                                              (<= (+ cx cw) (+ x w past 0.01))
                                                              (<= (+ cy ch) (+ y h 0.01)))
                                                         look state cx cy cw ch))))))
                (unless (eq look :toggle)
                  (assert-eql (length faces) (length (remove-duplicates faces :test #'equal)) look))))))

(define-test almighty-words-are-balanced-in-a-face-and-go-down-with-it ()
  ;; The same theme in Genera's style has the words where they would be with no shift.
  (let ((unmoved (make-theme :name :test-unmoved :base :almighty :style :genera)))
    (labels ((words-at (screen)
               ;; Where the first letter of the words is, and the icon if there is one.
               (let* ((commands (commands-of screen))
                      (letter (find-if (lambda (command)
                                         (and (= (first command) core:+command-glyph+)
                                              (= (sixth command) (char-code #\G))))
                                       commands))
                      (icon (find core:+command-image-tinted+ commands :key #'first)))
                 (append (subseq letter 1 3) (and icon (subseq icon 1 3)))))
             (shift (look state &optional open)
               (flet ((place (theme state)
                        (let ((screen (show-pressable theme look)))
                          (if open (click screen :go) (hold-at screen :go state))
                          (list (words-at screen) (box-of screen :go)
                                (let ((words (node-of screen :words))) (and words (s:node-bounds words)))))))
                 (destructuring-bind (words box . bounds) (place :almighty state)
                   ;; (Genera's own theme has a tab as tall as this one's.)
                   (destructuring-bind (rest its-box . its-bounds)
                       (place (if (eq look :tabs) :genera unmoved) :normal)
                     ;; What a press finds and what a screen reader reads are where they were.
                     (assert-equal (subseq its-box 0 2) (subseq box 0 2) look state)
                     (assert-equal its-bounds bounds look state)
                     (mapcar #'- words rest))))))
      ;; Right and down; of the button with an icon, its words and then the icon, which goes up to the
      ;; middle of the face.
      (loop :for (look normal hover pressed)
              :in '((:primary (0f0 0.125f0) (0f0 0.125f0) (1f0 1.125f0))
                    (:plain (0f0 0.125f0) (0f0 0.125f0) (1f0 1.125f0))
                    (:icon (0f0 0.125f0 0f0 -1f0) (0f0 0.125f0 0f0 -1f0) (1f0 1.125f0 1f0 0f0))
                    (:off (0f0 0.125f0) (0f0 0.125f0) (0f0 0.125f0))
                    (:pressable (0f0 0f0) (0f0 0f0) (1f0 1f0))
                    (:colored (0f0 0f0) (0f0 0f0) (1f0 1f0))
                    (:toggle (0f0 1f0) (0f0 1f0) (1f0 1f0))
                    (:menu (0f0 0f0) (0f0 0f0) (0f0 1f0))
                    (:dropdown (0f0 0f0) (0f0 0f0) (0f0 1f0))
                    (:field (0f0 0f0) (0f0 0f0) (0f0 0f0))
                    (:plain-dropdown (0f0 1f0) (0f0 1f0) (0f0 2f0))
                    (:tabs (0f0 1f0) (0f0 1f0) (0f0 1f0))
                    (:checkbox (0f0 1.5f0) (0f0 1.5f0) (0f0 1.5f0))
                    (:switch (0f0 1.5f0) (0f0 1.5f0) (0f0 1.5f0))
                    (:radio (0f0 1.5f0) (0f0 1.5f0) (0f0 1.5f0)))
            :do (assert-equal normal (shift look :normal) look)
                (assert-equal hover (shift look :hover) look)
                (assert-equal pressed (shift look :pressed) look))
      (assert-equal '(0f0 1f0) (shift :dropdown nil t))
      (assert-equal '(0f0 2f0) (shift :plain-dropdown nil t)))
    ;; Of two segments with the same word, the chosen one's is a point lower.
    (let* ((screen (show-one (:almighty) (choice '("Go" "Go") 1 :id :go :style :segmented)))
           (tops (loop :for (kind nil y nil nil code) :in (commands-of screen)
                       :when (and (= kind core:+command-glyph+) (= code (char-code #\G))) :collect y)))
      (assert-eql 1f0 (- (second tops) (first tops))))))

(define-test almighty-tabs-and-plain-dropdowns-do-not-grow-with-the-buttons ()
  (flet ((height (theme look)
           (fourth (box-of (show-one (theme)
                             (ecase look
                               (:button (button "Go" :id :go))
                               (:segmented (choice '("Go" "Come") 0 :id :go :style :segmented))
                               (:tabs (tabs '("Go" "Come") 0 :id :go))
                               (:field (text-field "Go" :id :go))
                               (:field-dropdown (dropdown '("Go") 0 :id :go :style :field))
                               (:plain (dropdown '("Go") 0 :id :go :style :plain))))
                           :go))))
    (assert-eql (+ 2 (height :genera :button)) (height :almighty :button))
    (assert-eql (height :almighty :button) (height :almighty :segmented))
    (assert-eql (height :genera :tabs) (height :almighty :tabs))
    (assert-eql (height :genera :button) (height :genera :tabs))
    (assert-eql (+ 2 (height :genera :plain)) (height :almighty :plain))
    (assert-eql (height :almighty :field) (height :almighty :field-dropdown))))

(define-test almighty-fields-are-flat-with-a-shade-inside-and-a-list-box-has-none ()
  (flet ((chrome (look)
           (let ((screen (show-one (:almighty)
                           (ecase look
                             (:field (text-field "Go" :id :go))
                             (:off (text-field "Go" :id :go :enabled nil))
                             (:invalid (text-field "Go" :id :go :invalid t))
                             (:area (text-area "Go" :id :go :width 200 :rows 3))
                             (:combo (combo-box "Go" '() :id :go))
                             (:dropdown (dropdown '("Go") 0 :id :go :style :field))
                             (:list (list-box '("Go" "Come") 1 :id :go :rows 3))))))
             (values (commands-over screen :go) (box-of screen :go) screen)))
         (hairline-p (command) (= (first command) (+ core:+command-rounded-stroke+ 4))))
    (dolist (look '(:field :area :combo :dropdown))
      (multiple-value-bind (commands box) (chrome look)
        (destructuring-bind (x y w h) box
          ;; One color as large as the field, and nothing lighter over a part of it, however tall it is.
          ;; What is drawn over it in its left half is its shade: along the top, and down the left.
          (assert-equal (append (list core:+command-rect+) box (list 0f0 (theme-setting (find-theme :almighty) :field-fill)))
                        (first commands) look)
          (let ((shades (loop :for command :in (rest (of-kind core:+command-rect+ commands))
                              :when (< (second command) (+ x 4)) :collect command)))
            (assert-equal (list (list (1+ x) (+ y 3) 1f0 (- h 4)) (list (1+ x) (1+ y) (- w 2) 2f0))
                          (loop :for shade :in shades :collect (subseq shade 1 5)) look)
            (dolist (shade shades)
              (assert-eql #x00000033 (seventh shade) look)))
          (assert-true (hairline-p (first (edge-strokes commands))) look))))
    ;; Not enabled, its edge is solid and pale.
    (let ((edge (first (edge-strokes (chrome :off)))) (list (screen-list (nth-value 2 (chrome :off)))))
      (assert-eql (theme-setting (find-theme :almighty) :button-disabled) (seventh edge))
      (assert-false (loop :for i :below (core:display-list-count list)
                          :thereis (and (> (core:display-list-kind list i) core:+command-rounded-stroke+)
                                        (plusp (core:display-list-extra list i))))))
    (assert-true (of-kind core:+command-checkerboard+ (chrome :invalid)))
    (multiple-value-bind (commands box) (chrome :list)
      (assert-false (of-kind core:+command-rounded-gradient+ commands))
      (let ((ground (first (of-kind core:+command-rect+ commands))))
        (assert-equal box (subseq ground 1 5))
        (assert-eql (theme-setting (find-theme :almighty) :field-fill) (seventh ground)))
      (assert-false (find #x00000033 (of-kind core:+command-rect+ commands) :key #'seventh)))))

(define-test almighty-shows-the-keyboard-with-one-thin-line-and-the-caret-with-a-plain-bar ()
  (dolist (look '(:button :field :area :list :checkbox))
    (let* ((screen (show-one (:almighty)
                     (ecase look
                       (:button (button "Go" :id :go))
                       (:field (text-field "Go" :id :go))
                       (:area (text-area "Go" :id :go :width 200 :rows 3))
                       (:list (list-box '("Go" "Come") 1 :id :go :rows 3))
                       (:checkbox (checkbox "Go" nil :id :go)))))
           (before (commands-of screen)))
      (key screen #\Tab)
      ;; All that the keyboard adds to what was drawn: a line a point away from the outline, seen
      ;; through, and in what is typed in a bar. The outline is as it was.
      (let ((added (set-difference (commands-of screen) before :test #'equal))
            (typed-in (member look '(:field :area))))
        (assert-false (set-difference before (commands-of screen) :test #'equal) look)
        (assert-eql (if typed-in 2 1) (length added) look)
        (let ((ring (first (edge-strokes added))))
          (assert-eql (+ core:+command-rounded-stroke+ 4) (first ring) look)
          (destructuring-bind (x y w h) (box-of screen :go)
            (assert-equal (if (eq look :checkbox)
                              (list (- x 2) (+ y 1) 20f0 20f0)
                              (list (- x 2) (- y 2) (+ w 4) (+ h 4)))
                          (subseq ring 1 5) look))
          (assert-true (< 100 (logand (seventh ring) #xFF) 200) look))
        (when typed-in
          (let ((caret (first (of-kind core:+command-rect+ added))))
            (assert-eql 1.5f0 (fourth caret) look)
            (assert-true (> (fifth caret) 10) look)))))))

(define-test almighty-has-no-shade-where-there-is-more-to-scroll-to ()
  (let ((screen (show-sized (lambda () (make-barred :almighty)) 400f0 640f0)))
    (flet ((shades ()
             ;; Gradients as wide as what scrolls; a bar's thumb is as wide as the bar.
             (remove-if (lambda (command) (< (fourth command) 180))
                        (of-kind core:+command-rounded-gradient+ (commands-of screen)))))
      (dolist (id '(:scroll :lazy :list))
        (assert-false (shades) id)
        ;; In the middle there is more both ways.
        (let ((y (drag-in screen id 216 10 50)))
          (assert-false (shades) id)
          (pointer screen :up 216 y :button 0))))))

(define-test almighty-chosen-menu-row-is-dark-with-light-words-and-a-dialog-has-one-frame ()
  (let ((screen (show-pressable :almighty :dropdown))
        (theme (find-theme :almighty)))
    (click screen :go)
    ;; The faces drawn after the dropdown's own: the menu's, light and with no frame inside it, and the
    ;; chosen row's.
    (destructuring-bind (own menu row) (of-kind core:+command-rounded-gradient+ (commands-of screen))
      (declare (ignore own))
      (assert-true (near-gray-p (seventh menu) #xF6))
      (assert-true (near-gray-p (seventh row) #x40))
      (flet ((inside-p (command box)
               (destructuring-bind (x y w h) (subseq box 1 5)
                 (and (<= x (second command) (+ x w)) (<= y (third command) (+ y h))))))
        (assert-equal (list (subseq menu 1 5) (subseq row 1 5))
                      (loop :for stroke :in (edge-strokes (commands-of screen))
                            :when (inside-p stroke menu) :collect (subseq stroke 1 5)))
        (let ((words (of-kind core:+command-glyph+ (commands-of screen))))
          ;; Its tick and its words.
          (assert-equal (make-list 3 :initial-element (theme-setting theme :button-text))
                        (loop :for word :in words :when (inside-p word row) :collect (seventh word)))
          (assert-equal (make-list 4 :initial-element (theme-setting theme :text))
                        (loop :for word :in words
                              :when (and (inside-p word menu) (not (inside-p word row)))
                                :collect (seventh word)))))))
  (flet ((frames (theme)
           (let ((screen (show-one (theme :width 400f0)
                           (stack (:id :all :width 360 :height 160)
                             (dialog (:id :ask :open t :title "Sure?") (label "Go" :id :words))))))
             (length (edge-strokes (commands-over screen :ask))))))
    (assert-eql 1 (frames :almighty))
    (assert-eql 2 (frames :genera))))

(define-test almighty-draws-the-button-color-of-a-theme-as-it-is-if-it-is-not-a-gray ()
  (flet ((words (screen)
           (remove-duplicates (mapcar #'seventh (of-kind core:+command-glyph+ (commands-over screen :go)))))
         (face (screen)
           (seventh (first (of-kind core:+command-rounded-gradient+ (commands-over screen :go)))))
         (has-p (color screen)
           (find color (commands-over screen :go) :key #'seventh)))
    ;; The accent is the button color; on blue, the words are the theme's white. A yellow given alone
    ;; keeps the theme's white too, which cannot be read on it, so the words are its ink.
    (loop :for (theme color words)
            :in (list (list (make-theme :name :test-blue :base :almighty :accent "#1f6fd0") #x1F6FD0FF #xFFFFFFFF)
                      (list (make-theme :name :test-yellow :base :almighty :button "#f0b400") #xF0B400FF #x000000FF))
          :do (dolist (look '(:primary :icon :look-button :toggle))
                (let ((screen (show-pressable theme look)) (faces '()))
                  (dolist (state '(:normal :hover :pressed))
                    (hold-at screen :go state)
                    (push (face screen) faces)
                    (assert-equal (list words) (words screen) look state)
                    (assert-true (> (contrast-ratio (face screen) words) 3.5) look state))
                  (cond ((eq look :toggle)
                         (assert-true (< (contrast-ratio (first faces) color) 1.4)))
                        (t (assert-eql color (third faces) look)
                           (assert-eql 3 (length (remove-duplicates faces)) look)))
                  (when (eq look :icon)
                    (assert-eql words (seventh (first (of-kind core:+command-image-tinted+
                                                               (commands-over screen :go))))))))
              ;; What is not a primary button is as light as it was.
              (loop :for (look level) :in '((:secondary #xEA) (:pressable #xEA) (:dropdown #xEA) (:off #xF0))
                    :do (assert-true (near-gray-p (face (show-pressable theme look)) level) look))
              (assert-equal '(#x000000FF) (words (show-pressable theme :secondary)))
              ;; What says that something is on is in the color, unless it is not enabled.
              (dolist (look '(:box :tick :switch :radio :slider))
                (dolist (enabled '(t nil))
                  (let ((screen (show-one (theme)
                                  (ecase look
                                    (:box (checkbox "Go" t :id :go :enabled enabled))
                                    (:tick (checkbox "Go" t :id :go :enabled enabled :style :tick))
                                    (:switch (switch "Go" t :id :go :enabled enabled))
                                    (:radio (choice '("Go" "Come") 0 :id :go :enabled enabled))
                                    (:slider (slider 40 0 100 :id :go :style :line :width 200 :enabled enabled))))))
                    (if enabled
                        (assert-true (has-p color screen) look)
                        (assert-false (has-p color screen) look)))))
              (let ((screen (show-pressable theme :dropdown)))
                (click screen :go)
                (destructuring-bind (own menu row) (of-kind core:+command-rounded-gradient+ (commands-of screen))
                  (declare (ignore own))
                  (assert-true (near-gray-p (seventh menu) #xF6))
                  (assert-eql color (seventh row))
                  (assert-equal (make-list 3 :initial-element words)
                                (loop :for (kind nil y nil nil nil ink) :in (commands-of screen)
                                      :when (and (= kind core:+command-glyph+)
                                                 (< (third row) y (+ (third row) (fifth row))))
                                        :collect ink))))
              ;; On and not enabled, a toggle can still be read.
              (let ((screen (show-one (theme)
                              (pressable (:id :go :all 6 :selected t :enabled nil) (label "Go" :id :words)))))
                (assert-true (> (contrast-ratio (face screen) (first (words screen))) 3.5))))
    ;; A gray leaves the face light and its words ink.
    (let ((screen (show-pressable (make-theme :name :test-gray :base :almighty :button "#707478") :primary)))
      (assert-true (> (contrast-ratio (face screen) #x000000FF) 10))
      (assert-equal '(#x000000FF) (words screen)))))

;;; --- the Almighty style in the colors of almighty-lisp ---

(defun far-color (command)
  "The other color of COMMAND, a gradient or a checkerboard, as COMMANDS-OF has it with the extra field at
the end: six bits of each channel are kept."
  (let ((packed (round (eighth command))))
    (flet ((channel (at) (round (* (ldb (byte 6 at) packed) 255) 63)))
      (core:pack-color (channel 18) (channel 12) (channel 6) (channel 0)))))

(defun lit (color layers x y)
  "COLOR under those of LAYERS, commands that let it show through, the last drawn first, that are over X, Y."
  (dolist (layer (reverse layers) color)
    (destructuring-bind (left top w h) (subseq layer 1 5)
      (when (and (<= left x (+ left w)) (<= top y (+ top h)))
        (setf color (mix-colors color (theme:with-alpha (seventh layer) 255)
                                (/ (ldb (byte 8 0) (seventh layer)) 255)))))))

(defun words-on-grounds (screen &key lit)
  "Each letter and each icon that SCREEN draws, as its color and a list of the colors under the middle of
it: those of the last thing drawn there that is opaque, both if it goes from one to another. Light and shade
that let it show through are counted if LIT: for a face, four points in from its top and from its foot, past
its lip."
  (let* ((list (screen-list screen))
         (commands (loop :for command :in (commands-of screen) :for i :from 0
                         :collect (append command (list (core:display-list-extra list i)))))
         (drawn '()) (found '()))
    (dolist (command commands (nreverse found))
      (destructuring-bind (kind x y w h radius color extra) command
        (declare (ignore radius extra))
        (cond ((or (= kind core:+command-glyph+) (= kind core:+command-image-tinted+))
               (let* ((cx (+ x (/ w 2))) (cy (+ y (/ h 2)))
                      (at (position-if (lambda (under)
                                         (destructuring-bind (ux uy uw uh) (subseq under 1 5)
                                           (and (= (ldb (byte 8 0) (seventh under)) 255)
                                                (<= ux cx (+ ux uw)) (<= uy cy (+ uy uh)))))
                                       drawn)))
                 (when at
                   (let* ((ground (nth at drawn))
                          (face (= (first ground) core:+command-rounded-gradient+))
                          ;; Not what is on another part of the ground, as the chosen row is of a menu.
                          (layers (and lit
                                       (remove-if-not
                                        (lambda (layer)
                                          (destructuring-bind (lx ly lw lh) (subseq layer 1 5)
                                            (and (< (ldb (byte 8 0) (seventh layer)) 255)
                                                 (or (and (<= lx cx (+ lx lw)) (<= ly cy (+ ly lh)))
                                                     (and face (= lx (1+ (second ground)))
                                                          (= lw (- (fourth ground) 2)))))))
                                        (subseq drawn 0 at)))))
                     (flet ((under (color y) (lit color layers cx y)))
                       (push (list color
                                   (if (member (first ground)
                                               (list core:+command-rect+ core:+command-rounded-rect+))
                                       (list (under (seventh ground) cy))
                                       (list (under (seventh ground) (if face (+ (third ground) 4) cy))
                                             (under (far-color ground)
                                                    (if face (+ (third ground) (fifth ground) -4) cy)))))
                             found))))))
              ((and (plusp (ldb (byte 8 0) color))
                    (or (= kind core:+command-rect+)
                        (and (= (ldb (byte 8 0) color) 255)
                             (member kind (list core:+command-rounded-rect+ core:+command-rounded-gradient+
                                                core:+command-checkerboard+)))))
               (push command drawn)))))))

(defun least-contrast (word)
  "The contrast of WORD, one of WORDS-ON-GROUNDS, with what is under it, where it is least."
  (loop :for ground :in (second word) :minimize (contrast-ratio (first word) ground)))

(defun hue-of (color)
  "Whether COLOR is :yellow or :cyan, or NIL if it is neither."
  (multiple-value-bind (r g b) (theme:unpack-color color)
    (cond ((and (> r 200) (> g 170) (> (- r b) 60)) :yellow)
          ((and (> g 200) (> b 225) (> (- b r) 40)) :cyan))))

(defun face-hue (screen id)
  "The hue of the first face drawn in the box of ID, at its top."
  (let ((face (first (of-kind core:+command-rounded-gradient+ (commands-over screen id)))))
    (and face (hue-of (seventh face)))))

(define-test almighty-lisp-is-a-theme-of-the-almighty-style-with-colors-of-its-own ()
  (let ((theme (find-theme :almighty-lisp)))
    (assert-eq :almighty (theme-style theme))
    ;; Written out and read again, it has every color it had, those that let what is under them show too.
    (let ((again (find-theme (eval (theme-form theme)))))
      (assert-true (same-theme-p theme again))
      (assert-equal (theme:theme-extra theme) (theme:theme-extra again))
      (assert-eql #xFFFFFF1A (theme:theme-color :light-disabled again)))
    ;; The themes it is made from draw all of theirs from ink and paper.
    (assert-false (theme:theme-extra (find-theme :almighty)))
    (assert-false (theme:theme-extra (find-theme :genera)))
    (let ((screen (show 'gallery:make-almighty-lisp-gallery)))
      (assert-eq :yellow (face-hue screen :press))
      (m:click (screen-session screen) :id :press)
      (assert-equal "Pressed 1 time." (s:node-name (node-of screen :presses))))))

(defun call-with-worded-screens (theme function)
  "Call FUNCTION with a screen in THEME for each look and state of what has words on it, the least number of
letters it shows, and what it is."
  (dolist (look '(:primary :secondary :plain :icon :pressable :look-button :colored :dark :dark-toggle :glass
                  :toggle :toggle-off :menu :dropdown :field :plain-dropdown :tabs :bare-tabs :segments
                  :checkbox :switch :radio))
    (let ((screen (show-pressable theme look)))
      ;; Pressed, what has a menu shows it.
      (dolist (state '(:normal :hover :pressed))
        (hold-at screen :go state)
        (funcall function screen 2 look state))))
  (funcall function
           (show-one (theme :height 460f0)
             (column (:gap 10)
               (text-field "Typed" :id :a) (text-field "" :id :b :placeholder "Empty")
               (text-field "Wrong" :id :c :invalid t) (combo-box "Typed" '("Typed") :id :d)
               (text-area "Typed" :id :e :rows 2) (code-view "(go)" :id :f :rows 2)
               (checkbox "Tick" t :id :g :style :tick)
               (label "Dim" :id :h :color :dim-text)
               (panel (:id :i :all 4) (label "Dim" :id :j :color :dim-text))))
           35 :fields)
  ;; The chosen row, one with the pointer on it, and one with neither.
  (let ((screen (show-one (theme)
                  (column (:gap 10)
                    (list-box '("One" "Two" "Three") 0 :id :list :rows 3)
                    (tree '("One" "Two") :id :tree :selected "One" :children (constantly nil))))))
    (dolist (id '(:list :tree))
      (destructuring-bind (x y w h) (box-of screen id)
        (declare (ignore w))
        (dolist (down '(0.2 0.7))
          (pointer screen :move (+ x 20) (+ y (* down h)))
          (funcall function screen 17 id down)))))
  (funcall function
           (show-one (theme :width 400f0)
             (stack (:id :all :width 360 :height 160)
               (dialog (:id :ask :open t :title "Sure?") (button "Go" :id :go))))
           7 :dialog)
  ;; A tooltip and a toast are in the window's theme, the one that is called :dark, which an app can define
  ;; again.
  (let ((dark (find-theme :dark)))
    (unwind-protect
         (with-clock (clock)
           (define-theme :dark (:base theme))
           (let ((screen (show (lambda () (lambda () (button "Go" :id :go :tooltip "Tip") (toast "Done"))))))
             (rest-on screen :go)
             (core:advance-virtual-clock clock 600000000)
             (draw screen)
             (assert-true (tooltip-of screen))
             ;; Its bar is two points wide.
             (assert-true (find-if (lambda (command)
                                     (and (= (fourth command) 2)
                                          (eql (seventh command) (theme:theme-color :secondary (find-theme theme)))))
                                   (of-kind core:+command-rect+ (commands-of screen))))
             (funcall function screen 9 :tooltip)))
      (define-theme :dark (:base dark)))))

(define-test almighty-lisp-words-can-be-read-on-what-they-are-drawn-on ()
  (let ((navy (theme:theme-color :face-text (find-theme :almighty-lisp)))
        (least 21))
    (call-with-worded-screens
     :almighty-lisp
     (lambda (screen count &rest about)
       ;; At least COUNT letters, or it is not looking at what it is meant to.
       (let ((words (words-on-grounds screen)))
         (assert-true (>= (length words) count) about (length words))
         (dolist (word words)
           (setf least (min least (least-contrast word)))
           (assert-true (>= (least-contrast word) (if (eql (first word) navy) 7.3 4.5))
                        about word (least-contrast word))))))
    ;; It looked at the ones that are the hardest to read.
    (assert-true (< least 5))))

(define-test almighty-lisp-is-yellow-where-chosen-and-cyan-where-live ()
  (loop :for (look . hues) :in '((:primary :yellow :yellow :yellow) (:look-button :yellow :yellow :yellow)
                                 (:toggle :yellow :yellow :yellow) (:checkbox :yellow :yellow :yellow)
                                 (:secondary nil :cyan :cyan) (:pressable nil :cyan :cyan)
                                 (:toggle-off nil :cyan :cyan) (:plain nil :cyan :cyan)
                                 (:dropdown nil :cyan :cyan) (:menu nil :cyan :cyan) (:field nil :cyan :cyan)
                                 (:switch nil :cyan :cyan) (:bare-tabs :cyan :cyan :cyan))
        :do (let ((screen (show-pressable :almighty-lisp look)))
              (loop :for state :in '(:normal :hover :pressed) :for hue :in hues
                    :do (hold-at screen :go state)
                        (assert-eq hue (face-hue screen :go) look state))))
  (flet ((has-p (color screen id)
           (find (theme:theme-color color (find-theme :almighty-lisp)) (commands-over screen id) :key #'seventh)))
    ;; What is chosen.
    (assert-true (has-p :accent (show-pressable :almighty-lisp :switch) :go))
    (assert-true (has-p :diamond-chosen-top (show-pressable :almighty-lisp :radio) :go))
    (let ((segments (of-kind core:+command-rounded-gradient+
                             (commands-of (show-pressable :almighty-lisp :segments)))))
      (assert-equal '(nil :cyan) (mapcar (lambda (face) (hue-of (seventh face))) segments)))
    (let ((screen (show-pressable :almighty-lisp :dropdown)))
      (click screen :go)
      ;; The dropdown's own face, its menu's, and the chosen row's.
      (assert-equal '(:cyan nil :yellow)
                    (mapcar (lambda (face) (hue-of (seventh face)))
                            (of-kind core:+command-rounded-gradient+ (commands-of screen)))))
    ;; What is live: a value, what is held, what has the keyboard, and what is typed at.
    (let ((screen (show-one (:almighty-lisp :height 300f0)
                    (column (:gap 10)
                      (slider 40 0 100 :id :slider :width 200) (slider 40 0 100 :id :line :width 200 :style :line)
                      (progress 0.5 :id :progress :width 200) (spinner :id :spinner)
                      (text-field "Typed" :id :typed)
                      (list-box '("One" "Two" "Three" "Four" "Five") 0 :id :list :rows 3 :width 200)))))
      (dolist (id '(:slider :line :progress :spinner))
        (assert-true (has-p :secondary screen id) id))
      (assert-true (has-p :row-selected screen :list))
      (assert-false (has-p :caret screen :typed))
      (click screen :typed)
      (assert-true (has-p :caret screen :typed))
      (assert-true (find (dpb 153 (byte 8 0) (theme:theme-color :ring (find-theme :almighty-lisp)))
                         (edge-strokes (commands-of screen)) :key #'seventh))
      (destructuring-bind (x y w h) (box-of screen :slider)
        (pointer screen :move (+ x (* 0.4 w)) (+ y (/ h 2)))
        (pointer screen :down (+ x (* 0.4 w)) (+ y (/ h 2)) :button 0 :buttons 1)
        (assert-eq :cyan (face-hue screen :slider))
        (pointer screen :up (+ x (* 0.4 w)) (+ y (/ h 2)) :button 0))
      (destructuring-bind (x y w h) (box-of screen :list)
        (declare (ignore h))
        (assert-eq nil (face-hue screen :list))
        (pointer screen :move (+ x w -8) (+ y 8))
        (pointer screen :down (+ x w -8) (+ y 8) :button 0 :buttons 1)
        (assert-eq :cyan (face-hue screen :list))))))

(define-test almighty-lisp-draws-its-lines-in-the-colors-it-has-for-them ()
  (let ((theme (find-theme :almighty-lisp)))
    (labels ((color (name) (theme:theme-color name theme))
             (colors (screen id kind)
               (remove-duplicates (mapcar #'seventh (of-kind kind (commands-over screen id)))))
             (frame (screen id)
               (remove-duplicates (mapcar #'seventh (edge-strokes (commands-over screen id))))))
      (let ((screen (show-one (:almighty-lisp :width 400f0 :height 500f0)
                      (column (:gap 10 :width 300)
                        (divider :id :plain) (divider :id :dashed :dash 2) (divider :id :thick :thickness 3)
                        (divider :id :own :color :dim-text)
                        (panel (:id :panel :all 6 :width 100) (label "In" :id :in))
                        (split (:id :split :height 40 :width 200) (label "L" :id :l) (label "R" :id :r))
                        (text-area "Typed" :id :area :rows 2) (code-view "(go)" :id :code :rows 2)
                        (text-field "Typed" :id :wrong :invalid t)
                        (tabs '("Go" "Come") 0 :id :tabs)))))
        (dolist (id '(:plain :dashed :thick))
          (assert-equal (list (color :rule)) (colors screen id core:+command-rect+) id))
        (assert-equal (list (color :dim-text)) (colors screen :own core:+command-rect+))
        ;; The head of a panel, and its outline.
        (assert-true (member (color :rule) (colors screen :panel core:+command-rect+)))
        (assert-equal (list (color :line)) (frame screen :panel))
        (assert-true (member (color :rule) (colors screen :split core:+command-rect+)))
        ;; Code has a frame of its own, and so has a field that is refused.
        (assert-equal (list (color :field-border)) (frame screen :area))
        (assert-equal (list (color :secondary)) (frame screen :code))
        (assert-true (member (color :secondary) (colors screen :code core:+command-rect+)))
        (assert-equal (list (color :field-invalid-border)) (frame screen :wrong))
        ;; The rule under tabs, and the top of the chosen one, which stands through it.
        (assert-equal '(2.0 3.0)
                      (sort (loop :for (kind nil nil w h nil line) :in (commands-over screen :tabs)
                                  :when (and (= kind core:+command-rect+) (= line (color :secondary)) (> w 2))
                                    :collect h)
                            #'<))
        ;; A splitter is live while the pointer is on it.
        (let ((line (find (color :rule) (commands-over screen :split) :key #'seventh)))
          (assert-false (member (color :secondary) (colors screen :split core:+command-rect+)))
          (pointer screen :move (second line) (+ (third line) 4))
          (assert-true (member (color :secondary) (colors screen :split core:+command-rect+)))))
      (assert-equal (list (color :line)) (frame (show-pressable :almighty-lisp :primary) :go))
      ;; Not enabled, words are dim and can still be made out, on a color of the app's own too.
      (dolist (own '(nil "#ddeeff" "#203050"))
        (let ((screen (show-one (:almighty-lisp)
                        (pressable (:id :go :all 6 :enabled nil :color own) (label "Go" :id :words)))))
          (dolist (word (words-on-grounds screen))
            (assert-eql (color :dim-text) (first word) own)
            (assert-true (>= (least-contrast word) 2.8) own (least-contrast word)))))
      (let ((screen (show-one (:almighty-lisp)
                      (pressable (:id :go :all 6 :enabled nil :selected t) (label "Go" :id :words)))))
        (dolist (word (words-on-grounds screen))
          (assert-true (>= (least-contrast word) 7) word)))
      ;; The frame of a dialog, and the scrim under it: of this theme, and of one based on another of the style.
      (loop :for (name scrim) :in (list (list :almighty-lisp #x090F2299) (list :genera #x00000070)
                                        (list (make-theme :name :test-scrim :base :genera :scrim "#11223344")
                                              #x11223344))
            :do (let* ((screen (show-one (name :width 400f0)
                                 (stack (:id :all :width 360 :height 160)
                                   (dialog (:id :ask :open t :title "Sure?") (label "Go" :id :words))))))
                  (assert-true (member scrim (mapcar #'seventh (of-kind core:+command-checkerboard+
                                                                        (commands-of screen)))))
                  (when (eq name :almighty-lisp)
                    (assert-equal (list (color :rule)) (frame screen :ask))))))))

(defun assert-draws-every-color-of (name parts)
  "The theme called NAME draws each color of its :EXTRA somewhere. Of the light and of the shade there is a
part, which is more or less by the face: PARTS has the alphas there are of such a color."
  (let ((theme (find-theme name)) (drawn '()))
    (labels ((take (screen)
               (loop :with list := (screen-list screen)
                     :for command :in (commands-of screen) :for i :from 0
                     :do (pushnew (seventh command) drawn)
                         (when (or (= (first command) core:+command-rounded-gradient+)
                                   (= (first command) core:+command-checkerboard+))
                           (pushnew (far-color (append command (list (core:display-list-extra list i)))) drawn))))
             (near-p (a b)
               ;; The far color of a gradient has six bits of each channel.
               (every (lambda (x y) (<= (abs (- x y)) 2))
                      (multiple-value-list (theme:unpack-color a)) (multiple-value-list (theme:unpack-color b)))))
      (dolist (look '(:primary :secondary :plain :off :toggle :checkbox :switch :radio :dropdown :segments))
        (let ((screen (show-pressable name look)))
          (dolist (state '(:normal :hover :pressed))
            (hold-at screen :go state)
            (take screen))))
      (let ((screen (show-one (name :height 640f0)
                      (column (:gap 10)
                        (button "Go" :id :off :enabled nil :style :secondary)
                        (checkbox "Go" t :id :tick :style :tick) (checkbox "Go" t :id :tick-off :style :tick :enabled nil)
                        (choice '("Go" "Come") 0 :id :radio :enabled nil)
                        (switch "Go" nil :id :switch) (slider 40 0 100 :id :slider :width 200)
                        (slider 40 0 100 :id :line :width 200 :style :line)
                        (progress 0.5 :id :progress :width 200) (divider :id :rule)
                        (text-field "Go" :id :field) (text-field "Go" :id :wrong :invalid t)
                        (text-field "Go" :id :field-off :enabled nil)))))
        (take screen)
        (hold-at screen :line :hover)
        (take screen)
        (destructuring-bind (x y w h) (box-of screen :slider)
          (pointer screen :move (+ x (* 0.4 w)) (+ y (/ h 2)))
          (pointer screen :down (+ x (* 0.4 w)) (+ y (/ h 2)) :button 0 :buttons 1)
          (take screen)
          (pointer screen :up (+ x (* 0.4 w)) (+ y (/ h 2)) :button 0))
        (destructuring-bind (x y w h) (box-of screen :tick)
          (declare (ignore w))
          (pointer screen :move (+ x 5) (+ y (/ h 2)))
          (pointer screen :down (+ x 5) (+ y (/ h 2)) :button 0 :buttons 1)
          (take screen)))
      (loop :for (key color) :on (theme:theme-extra theme) :by #'cddr
            :do (dolist (alpha (getf parts key (list (ldb (byte 8 0) color))))
                  (let ((color (dpb alpha (byte 8 0) color)))
                    (assert-true (find-if (lambda (one) (near-p one color)) drawn) key alpha)))))))

(define-test almighty-lisp-draws-every-color-that-it-names ()
  (assert-draws-every-color-of :almighty-lisp
                               '(:light (128 204) :light-disabled (16) :shade (51 64) :shade-warm (89 102)
                                 :well-shade (153 15))))

;;; --- the Almighty style in the dark ---

(defun pale-p (color)
  "True if dark words read better on COLOR than light ones do."
  (> (contrast-ratio color #x000000FF) (contrast-ratio color #xFFFFFFFF)))

(defun face-of (screen id)
  "What SCREEN draws from the first face in the box of ID on: its commands."
  (member core:+command-rounded-gradient+ (commands-over screen id) :key #'first))

(define-test almighty-dark-is-a-theme-of-the-almighty-style-that-the-gallery-can-be-in ()
  (let* ((theme (find-theme :almighty-dark))
         (again (find-theme (eval (theme-form theme)))))
    (assert-eq :almighty (theme-style theme))
    (assert-true (same-theme-p theme again))
    (assert-equal (theme:theme-extra theme) (theme:theme-extra again))
    (let ((screen (show 'gallery:make-almighty-dark-gallery)))
      (assert-eql (theme:theme-color :face-primary-top theme) (seventh (first (face-of screen :press))))
      (m:click (screen-session screen) :id :press)
      (assert-equal "Pressed 1 time." (s:node-name (node-of screen :presses)))
      ;; The last of the themes in the dropdown at its top, whose first is the system's: light or dark, and
      ;; never this one.
      (assert-equal "Almighty Dark" (s:node-value (node-of screen :gallery-theme)))
      (m:click (screen-session screen) :id :gallery-theme)
      (assert-equal "Almighty Dark" (first (last (menu-rows screen))))
      (m:click (screen-session screen) :role :menu-item :name "System")
      (assert-equal "System" (s:node-value (node-of screen :gallery-theme)))
      (assert-false (find (theme:theme-color :face-primary-top theme) (commands-of screen) :key #'seventh)))))

(define-test almighty-dark-words-can-be-read-in-the-light-on-what-they-are-drawn-on ()
  (let* ((theme (find-theme :almighty-dark))
         (light (theme:theme-color :face-text theme))
         (dark (theme-setting theme :button-text)))
    (call-with-worded-screens
     :almighty-dark
     (lambda (screen count &rest about)
       (let ((words (words-on-grounds screen :lit t)))
         (assert-true (>= (length words) count) about (length words))
         (dolist (word words)
           (assert-true (>= (least-contrast word) 4.5) about word (least-contrast word))))))
    ;; What each face comes to, at its top and at its foot.
    (flet ((check (screen words &rest contrasts)
             (let ((word (find-if (lambda (word) (and (eql words (first word)) (rest (second word))))
                                  (words-on-grounds screen :lit t))))
               (assert-true word contrasts)
               (loop :for ground :in (second word) :for contrast :in contrasts
                     :do (assert-true (< (abs (- (contrast-ratio words ground) contrast)) 0.25)
                                      contrasts (contrast-ratio words ground))))))
      (loop :for (look words . states) :in `((:secondary ,light (6.2 10.9) (5.3 8.2) (16.1 10.7))
                                             (:primary ,dark (16.2 11.9) (18.6 14.7) (9.1 13.4)))
            :do (let ((screen (show-pressable :almighty-dark look)))
                  (loop :for state :in '(:normal :hover :pressed) :for contrasts :in states
                        :do (hold-at screen :go state)
                            (apply #'check screen words contrasts))))
      (let ((screen (show-pressable :almighty-dark :menu)))
        (click screen :go)
        (key screen core:+key-down+)
        (let ((words (words-on-grounds screen :lit t)))
          (assert-true (find-if (lambda (word) (and (eql dark (first word))
                                                    (< (abs (- (least-contrast word) 13.6)) 0.25)))
                                words))
          (assert-true (find-if (lambda (word) (and (eql light (first word))
                                                    (< (abs (- (least-contrast word) 9.3)) 0.25)))
                                words)))))
    ;; Not enabled, words are dim and can still be made out, on a color of the app's own too.
    (dolist (own '(nil "#ddeeff" "#ffffff" "#203050"))
      (let ((screen (show-one (:almighty-dark)
                      (pressable (:id :go :all 6 :enabled nil :color own) (label "Go" :id :words)))))
        (assert-true (words-on-grounds screen))
        (dolist (word (words-on-grounds screen :lit t))
          (assert-eql (theme-setting theme :dim-text) (first word) own)
          (assert-true (>= (least-contrast word) 2.8) own (least-contrast word)))))))

(define-test almighty-dark-is-pale-where-chosen-and-gray-where-not ()
  (let* ((theme (find-theme :almighty-dark))
         (light (theme:theme-color :face-text theme))
         (dark (theme-setting theme :button-text)))
    (flet ((words (screen id)
             (remove-duplicates (mapcar #'seventh (of-kind core:+command-glyph+ (commands-over screen id)))))
           (has-p (color screen id)
             (find color (commands-over screen id) :key #'seventh)))
      (loop :for (look pale . words) :in `((:primary t ,dark) (:look-button t ,dark) (:toggle t ,dark)
                                           (:secondary nil ,light) (:pressable nil ,light) (:toggle-off nil ,light)
                                           (:segments nil ,light) (:dropdown nil ,light) (:menu nil ,light)
                                           (:checkbox t) (:field nil))
            :do (let ((screen (show-pressable :almighty-dark look)))
                  (dolist (state '(:normal :hover :pressed))
                    (hold-at screen :go state)
                    (assert-eq pale (pale-p (seventh (first (face-of screen :go)))) look state)
                    (when words
                      (assert-equal words (words screen :go) look state)))))
      ;; The marks of what is chosen, and the track of a switch that is on.
      (assert-true (has-p dark (show-pressable :almighty-dark :checkbox) :go))
      (assert-true (has-p dark (show-pressable :almighty-dark :radio) :go))
      (assert-true (has-p (theme:theme-color :diamond-chosen-top theme) (show-pressable :almighty-dark :radio) :go))
      (assert-true (has-p (theme-setting theme :accent) (show-pressable :almighty-dark :switch) :go))
      ;; A tick is dark when its box is not enabled too, for that is pale, and a toggle that is on keeps its
      ;; face and its words.
      (let ((screen (show-one (:almighty-dark)
                      (column (:gap 10)
                        (checkbox "Go" t :id :tick :style :tick :enabled nil)
                        (pressable (:id :on :all 6 :selected t :enabled nil) (label "Go" :id :words))))))
        (assert-true (has-p dark screen :tick))
        (assert-equal (list dark) (words screen :on)))
      ;; In an open menu the row that is chosen is pale and the menu is not.
      (let ((screen (show-pressable :almighty-dark :dropdown)))
        (click screen :go)
        (assert-equal '(nil nil t)
                      (mapcar (lambda (face) (pale-p (seventh face)))
                              (of-kind core:+command-rounded-gradient+ (commands-of screen))))))))

(define-test almighty-dark-has-as-much-light-on-each-face-as-that-can-have ()
  (let ((theme (find-theme :almighty-dark)))
    (labels ((color (key) (theme:theme-color key theme))
             (check-lights (commands lights about)
               ;; The light and the shade are what is drawn first inside the outline, each a part of white or
               ;; of black.
               (let ((drawn (subseq (remove 255 commands :key (lambda (command) (ldb (byte 8 0) (seventh command))))
                                    0 (length lights))))
                 (loop :for (kind nil nil nil nil nil color) :in drawn :for (tint part) :in lights
                       :do (assert-eql core:+command-rect+ kind about)
                           (assert-eql (if (eq tint :light) #xFFFFFF #x000000) (ash color -8) about tint part)
                           (assert-true (<= (abs (- (ldb (byte 8 0) color) (* 255 part))) 1) about tint part))))
             (raised (gloss lip glint far-glint foot)
               `((:light ,gloss) (:light ,lip) (:light ,glint)
                 ,@(and (plusp far-glint) `((:light ,far-glint))) (:shade ,foot)))
             (sunken (gloss lip head)
               `((:light ,gloss) (:light ,lip) (:shade ,head) (:shade ,head)))
             (check (screen id top lights)
               (let ((commands (face-of screen id)))
                 (when top
                   (assert-eql (color top) (seventh (first commands)) id top))
                 (check-lights commands lights (list id top)))))
      (loop :for (look . states)
              :in `((:secondary (:face-light-top ,(raised 0.10 0.24 0.15 0.06 0.35))
                                (:face-light-hover-top ,(raised 0.08 0.32 0.15 0.06 0.35))
                                (:face-light-pressed-top ,(sunken 0.08 0.16 0.45)))
                    (:primary (:face-primary-top ,(raised 0.30 0.30 0.50 0.20 0.20))
                              (:face-primary-hover-top ,(raised 0.50 0.60 0.50 0.20 0.20))
                              (:face-primary-pressed-top ,(sunken 0.30 0.30 0.25)))
                    ;; A color of the app's own that takes dark words has less gloss, and a dark one is lit
                    ;; as a gray face is.
                    (:colored (nil ,(raised 0.12 0.30 0.50 0.20 0.20)) (nil ,(raised 0.20 0.60 0.50 0.20 0.20))
                              (nil ,(sunken 0.12 0.30 0.25)))
                    (:dark (nil ,(raised 0.10 0.24 0.15 0.06 0.35)) (nil ,(raised 0.08 0.32 0.15 0.06 0.35))
                           (nil ,(sunken 0.08 0.16 0.45))))
            :do (let ((screen (show-pressable :almighty-dark look)))
                  (loop :for state :in '(:normal :hover :pressed) :for (top lights) :in states
                        :do (hold-at screen :go state)
                            (check screen :go top lights))))
      ;; Whatever is of the app's own color is darker at its foot, and darker still while it is pressed.
      (dolist (look '(:colored :dark))
        (let* ((screen (show-pressable :almighty-dark look))
               (color (seventh (first (face-of screen :go)))))
          (flet ((darkness (color) (contrast-ratio color #xFFFFFFFF))
                 (foot () (first (last (second (first (words-on-grounds screen)))))))
            (assert-true (> (darkness (foot)) (darkness color)) look)
            (hold-at screen :go :pressed)
            (assert-true (> (darkness (seventh (first (face-of screen :go)))) (darkness color)) look))))
      (let ((screen (show-one (:almighty-dark :height 400f0)
                      (column (:gap 10)
                        (button "Go" :id :off :enabled nil) (button "Go" :id :off-2 :style :secondary :enabled nil)
                        (checkbox "Go" t :id :tick :style :tick)
                        (checkbox "Go" t :id :tick-off :style :tick :enabled nil)
                        (slider 40 0 100 :id :slider :width 200)
                        (slider 40 0 100 :id :line :width 200 :style :line)
                        (slider 40 0 100 :id :line-off :width 200 :style :line :enabled nil)
                        (split (:id :split :height 40 :width 200) (label "L" :id :l) (label "R" :id :r))))))
        (check screen :off :face-primary-disabled-top (raised 0.03 0.06 0.03 0.03 0.15))
        (check screen :off-2 :face-light-disabled-top (raised 0.03 0.06 0.03 0.03 0.15))
        (check screen :tick :face-ink-top (raised 0.20 0.20 0.50 0 0.20))
        (check screen :tick-off :face-ink-disabled-top (raised 0.03 0.06 0.03 0 0.15))
        (check screen :line :face-small-top (raised 0.10 0.24 0.15 0 0.35))
        (check screen :split :face-small-top (raised 0.10 0.24 0.15 0 0.35))
        (check screen :line-off :face-light-disabled-top (raised 0.03 0.06 0.03 0 0.15))
        (hold-at screen :line :hover)
        (check screen :line :face-small-hover-top (raised 0.14 0.32 0.15 0 0.35))
        (hold-at screen :tick :pressed)
        (check screen :tick :face-ink-pressed-top (sunken 0.14 0.14 0.25))
        (pointer screen :up 1 1 :button 0)
        (destructuring-bind (x y w h) (box-of screen :slider)
          (pointer screen :move (+ x (* 0.4 w)) (+ y (/ h 2)))
          (pointer screen :down (+ x (* 0.4 w)) (+ y (/ h 2)) :button 0 :buttons 1)
          (check screen :slider :face-held-top (raised 0.07 0.16 0.15 0.06 0.35))))
      (let ((screen (show-pressable :almighty-dark :menu)))
        (click screen :go)
        (check-lights (member (color :menu-top) (commands-of screen) :key #'seventh)
                      `((:light 0.32) (:light 0.15) (:light 0.06) (:shade 0.35)) :menu))
      ;; A theme with no color for small handles draws them as it does buttons.
      (let ((screen (show-one (:almighty-lisp) (slider 40 0 100 :id :line :width 200 :style :line))))
        (assert-eql (theme:theme-color :face-light-top (find-theme :almighty-lisp))
                    (seventh (first (face-of screen :line))))
        (hold-at screen :line :hover)
        (assert-eql (theme:theme-color :face-light-hover-top (find-theme :almighty-lisp))
                    (seventh (first (face-of screen :line))))))))

(define-test almighty-dark-draws-every-color-that-it-names ()
  (assert-draws-every-color-of :almighty-dark
                               '(:light (26 20 15 77 128 51 36 8) :shade (89 115 38 51 64) :well-shade (153 15))))

(define-test an-icon-can-have-the-color-of-the-words-beside-it-in-every-style ()
  (dolist (name '(:light :dark :aqua :system-6 :genera :almighty :almighty-lisp :almighty-dark :studio :studio-paper))
    (let ((screen (show-one (name :height 400f0)
                    (column (:gap 10)
                      (row (:id :page) (image +square-icon+ :id :icon :tint :foreground) (label "Go" :id :words))
                      (pressable (:id :plain :all 6)
                        (image +square-icon+ :id :icon :tint :foreground) (label "Go" :id :words))
                      (pressable (:id :button :all 6 :look :button)
                        (image +square-icon+ :id :icon :tint :foreground) (label "Go" :id :words))
                      (pressable (:id :on :all 6 :selected t)
                        (image +square-icon+ :id :icon :tint :foreground) (label "Go" :id :words))
                      (pressable (:id :own :all 6 :color "#ddeeff")
                        (image +square-icon+ :id :icon :tint :foreground) (label "Go" :id :words)))))
          (theme (find-theme name)))
      (flet ((tint (id) (seventh (first (of-kind core:+command-image-tinted+ (commands-over screen id)))))
             (words (id) (seventh (first (of-kind core:+command-glyph+ (commands-over screen id))))))
        (dolist (id '(:page :plain :button :on :own))
          (assert-true (tint id) name id)
          (assert-eql (words id) (tint id) name id))
        (assert-eql (theme-setting theme :text) (tint :page) name)
        ;; Only a theme whose faces are not for the words of its page has others on what can be pressed.
        (dolist (id '(:plain :own))
          (assert-eql (case name
                        (:almighty-lisp (theme:theme-color :face-text theme))
                        ;; The app's own color is a pale one, and the other faces of this theme are dark.
                        (:almighty-dark (if (eq id :own)
                                            (theme-setting theme :button-text)
                                            (theme:theme-color :face-text theme)))
                        (t (theme-setting theme :text)))
                      (tint id) name id))))))

(defun kinds-and-colors-in (list x y w h)
  "The kind and colour of each command that starts in the rectangle, in the order drawn."
  (loop :for i :below (core:display-list-count list)
        :when (and (<= x (core:display-list-x list i)) (< (core:display-list-x list i) (+ x w))
                   (<= y (core:display-list-y list i)) (< (core:display-list-y list i) (+ y h)))
          :collect (cons (core:display-list-kind list i) (core:display-list-color list i))))

(define-test studio-theme-shows-what-is-chosen-wrong-or-focused-though-its-colours-are-one ()
  (dolist (name '(:studio :studio-paper))
    (let ((theme (find-theme name))
          (hairline (+ core:+command-rounded-stroke+ 4)))
      (assert-eq :studio (theme-style theme))
      (assert-true (same-theme-p theme (find-theme (eval (theme-form theme)))))
      (dolist (pair '((:text :background 4.5) (:text :panel 4.5) (:dim-text :panel 4.5)
                      (:button-text :button 4.5) (:button-text :row-selected 4.5)
                      (:text :field-fill 4.5) (:tooltip-text :tooltip 4.5)
                      (:field-invalid :field-fill 3.0)))
        (destructuring-bind (fg bg min-ratio) pair
          (assert-true (>= (contrast-ratio (theme-setting theme fg) (theme-setting theme bg)) min-ratio)
                       name pair)))
      (let* ((screen (show-sized
                      (lambda ()
                        (lambda ()
                          (with-theme (name)
                            (padding (:all 20)
                              (column (:gap 20)
                                (button "Run" :id :run)
                                (switch "On" t :id :on)
                                (text-field "too short" :id :wrong :width 200 :invalid t)
                                (tree '("chosen") :id :tree :selected "chosen" :width 200)
                                (pressable (:id :toggle :all 8 :selected t)
                                  (label "on" :id :words))
                                (pressable (:id :own :all 8 :selected t :selected-color :background)
                                  (label "own" :id :words)))))))
                      400f0 400f0))
             (list (screen-list screen)))
        (flet ((drawn (id &optional (around 0))
                 (multiple-value-bind (x y w h) (core:lookup-target (screen-app screen) id)
                   (kinds-and-colors-in list (- x around) (- y around) (+ w around around)
                                        (+ h around around)))))
          ;; The knob of a switch that is on is not the colour of its track.
          (destructuring-bind (track knob &rest words) (drawn :on)
            (declare (ignore words))
            (assert-eql (theme-setting theme :button) (cdr track))
            (assert-eql (theme-setting theme :button-text) (cdr knob)))
          ;; What is wrong is said by a field's edge, and its words are on the usual ground.
          (let ((field (drawn :wrong)))
            (assert-eql (theme-setting theme :field-fill) (cdr (first field)))
            (assert-eql (theme-setting theme :field-invalid) (cdr (assoc hairline field))))
          ;; The words of a tree's selected row are not the colour of the row, nor are those of a
          ;; toggle that is on; on a colour of the app's own, they are the text's.
          (loop :for (id ground words) :in '((:tree :row-selected :button-text)
                                             (:toggle :row-selected :button-text)
                                             (:own :background :text))
                :do (let ((drawn (drawn id)))
                      (assert-true (find (theme-setting theme ground) drawn :key #'cdr) id)
                      (assert-eql (theme-setting theme words)
                                  (cdr (assoc core:+command-glyph+ drawn)) id)))
          ;; The keyboard's ring is a hairline round a button, off its edge.
          (assert-false (assoc hairline (drawn :run 2)))
          (m:press-key (screen-session screen) :tab)
          (setf list (screen-list screen))
          (assert-eql (theme-setting theme :ring) (cdr (assoc hairline (drawn :run 2))))
          (assert-false (assoc hairline (drawn :run)))))))
  ;; A theme whose colour for what is wrong is a faint one has it behind the words.
  (let* ((theme (make-theme :base :light :style :studio))
         (screen (show-sized (lambda ()
                               (lambda ()
                                 (with-theme (theme)
                                   (padding (:all 20)
                                     (text-field "too short" :id :wrong :width 200 :invalid t)))))
                             300f0 100f0)))
    (multiple-value-bind (x y w h) (core:lookup-target (screen-app screen) :wrong)
      (assert-eql (theme-setting theme :field-invalid)
                  (cdr (first (kinds-and-colors-in (screen-list screen) x y w h))))))
  (let ((screen (show 'gallery:make-studio-gallery)))
    (m:click (screen-session screen) :id :press)
    (assert-equal "Pressed 1 time." (s:node-name (node-of screen :presses)))))

(define-test custom-style-inherits-overrides-and-hot-reloads-live ()
  (unwind-protect
       (handler-bind ((warning #'muffle-warning))
         (eval '(define-style test-proto-style (genera-style)))
         (eval '(defmethod paint-button-chrome ((style test-proto-style) canvas x y w h &key &allow-other-keys)
                  (push-rect canvas x y w h #x112233FF)
                  #xFFFFFFFF))
         (assert-true (member :test-proto (style-names)))
         (assert-true (member :test-proto +widget-styles+))
         (let ((proto (make-theme :name :test-proto-theme :base :genera :style :test-proto)))
           (assert-eq :test-proto (theme-style proto))
           (let ((form (theme-form proto)))
             (assert-eq 'define-theme (first form))
             (assert-true (same-theme-p proto (find-theme (eval form)))))
           (let ((screen (show-sized (lambda () (make-aqua-showcase proto)) 800f0 1400f0)))
             ;; Inherited Genera behavior: checkerboard present, zero blurred GPU shadows.
             (assert-true (has-command-kind-p (screen-list screen) core:+command-checkerboard+))
             (assert-false (has-command-kind-p (screen-list screen) core:+command-shadow+))
             ;; Overridden button chrome draws our custom colour.
             (multiple-value-bind (bx by bw bh) (core:lookup-target (screen-app screen) :btn-primary)
               (assert-eql #x112233FF
                           (command-color-in (screen-list screen) core:+command-rect+ bx by bw bh))
               ;; Live hot-reload: plain DEFMETHOD on a style-generic-function invalidates cached
               ;; frames and repaints open windows automatically.
               (let ((before-hash (core:display-list-hash (screen-list screen))))
                 (eval '(defmethod paint-button-chrome ((style test-proto-style) canvas x y w h &key &allow-other-keys)
                          (push-rect canvas x y w h #x445566FF)
                          #xFFFFFFFF))
                 (draw screen)
                 (assert-false (eql before-hash (core:display-list-hash (screen-list screen))))
                 (assert-eql #x445566FF
                             (command-color-in (screen-list screen) core:+command-rect+ bx by bw bh)))))))
    (style:unregister-style :test-proto)))

(define-test declarative-chrome-tokens-customize-default-style-without-code ()
  (let* ((brutalist (make-theme :name :test-brutalist :base :light
                                :radius 0
                                :border-width 2
                                :shadow-style :hard
                                :focus-style :brackets
                                :caret-style :block
                                :surface-pattern :dots))
         (soft (make-theme :name :test-soft :base :light :shadow-style :soft))
         (stipple (make-theme :name :test-stipple :base :light :shadow-style :stipple))
         (light (find-theme :light)))
    (assert-eql 2 (theme-setting brutalist :border-width))
    (assert-eq :hard (theme-setting brutalist :shadow-style))
    (assert-eq :brackets (theme-setting brutalist :focus-style))
    (assert-eq :block (theme-setting brutalist :caret-style))
    (assert-eq :dots (theme-setting brutalist :surface-pattern))
    (assert-true (same-theme-p brutalist (find-theme (eval (theme-form brutalist)))))
    (let* ((brut-list (screen-list (show-sized (lambda () (make-aqua-showcase brutalist)) 800f0 1400f0)))
           (light-list (screen-list (show-sized (lambda () (make-aqua-showcase light)) 800f0 1400f0)))
           (soft-list (screen-list (show-sized (lambda () (make-aqua-showcase soft)) 800f0 1400f0)))
           (stipple-list (screen-list (show-sized (lambda () (make-aqua-showcase stipple)) 800f0 1400f0))))
      (assert-true (has-command-kind-p brut-list core:+command-dots+))
      (assert-false (has-command-kind-p brut-list core:+command-shadow+))
      (assert-false (eql (core:display-list-hash brut-list) (core:display-list-hash light-list)))
      (assert-true (has-command-kind-p soft-list core:+command-shadow+))
      (assert-true (has-command-kind-p stipple-list core:+command-checkerboard+)))))

(define-test nine-slice-draws-corners-edges-and-center-and-scales-down-for-small-boxes ()
  (let* ((pixels (make-array (* 4 16 16) :element-type '(unsigned-byte 8) :initial-element 255))
         (img (make-image 16 16 pixels))
         (slice (make-nine-slice img :left 4 :right 4 :top 4 :bottom 4))
         (dl (core:make-display-list :capacity 32))
         (ctx (fake:make-fake-context :width 200f0 :height 200f0)))
    (assert-true (nine-slice-p slice))
    ;; Full-size 40x20 box emits all 9 slice image commands with unscaled 4x4 corners.
    (context-push-nine-slice ctx dl slice 10 20 40 20)
    (assert-eql 9 (core:display-list-count dl))
    (assert-eql 4f0 (core:display-list-width dl 0))
    (assert-eql 4f0 (core:display-list-height dl 0))
    (assert-eql 32f0 (core:display-list-width dl 4))
    (assert-eql 12f0 (core:display-list-height dl 4))
    ;; Tiny 6x4 box scales corners down proportionally (no overlap, center skipped).
    (core:clear-display-list dl)
    (context-push-nine-slice ctx dl slice 0 0 6 4)
    (assert-eql 4 (core:display-list-count dl))
    (assert-eql 3f0 (core:display-list-width dl 0))
    (assert-eql 2f0 (core:display-list-height dl 0))
    (assert-eql 3f0 (core:display-list-x dl 1))))

;;; --- spacing in a theme ---

(define-test a-spacing-works-out-the-sizes-and-a-size-given-is-what-was-given ()
  (let ((dark (find-theme :dark))
        (roomy (make-theme :spacing 1.5))
        (rows (make-theme :spacing 1.5 :row-height 30)))
    ;; At 1, the sizes the widgets have always had.
    (assert-eql 14f0 (theme-setting dark :button-padding-x))
    (assert-eql 24f0 (theme-setting dark :row-height))
    ;; Half as much again, to the nearest point: 7 is 10.5, which goes up.
    (assert-eql 21f0 (theme-setting roomy :button-padding-x))
    (assert-eql 11f0 (theme-setting roomy :button-padding-y))
    (assert-eql 36f0 (theme-setting roomy :row-height))
    ;; Given as well as the spacing, it is what was given; the others are still worked out.
    (assert-eql 30f0 (theme-setting rows :row-height))
    (assert-eql 21f0 (theme-setting rows :button-padding-x))
    ;; A theme that does not give the spacing keeps its base's sizes, and its colours are no
    ;; reason to work them out again.
    (let ((sea (make-theme :base rows :accent "#20a090")))
      (assert-eql 30f0 (theme-setting sea :row-height))
      (assert-eql 21f0 (theme-setting sea :button-padding-x)))
    ;; A size is a number of points, and the spacing more than nothing.
    (assert-error 'error (make-theme :row-height "#ffffff"))
    (assert-error 'error (make-theme :row-height -1))
    (assert-error 'error (make-theme :spacing 0))))

(define-test a-theme-with-spacing-written-down-defines-the-same-theme-again ()
  (let* ((theme (make-theme :name :test-roomy-written :spacing 1.25 :row-height 28))
         (form (theme-form theme)))
    ;; (DEFINE-THEME name (:base base) settings...): the spacing and the size, as they were given.
    (assert-eql 1.25 (getf (cdddr form) :spacing) form)
    (assert-eql 28 (getf (cdddr form) :row-height) form)
    (eval form)
    (assert-true (same-theme-p theme (find-theme :test-roomy-written)))
    (assert-false (same-theme-p theme (find-theme :dark)))))

(defun make-two-buttons ()
  "The same button, dropdown and menu button in the window's theme and in :test-roomy."
  (lambda ()
    (column (:gap 10)
      (button "Same" :id :plain)
      (dropdown '("Same") 0 :id :plain-drop)
      (menu-button "Same" '("One") :id :plain-menu)
      (with-theme (:test-roomy)
        (column (:gap 10)
          (button "Same" :id :roomy)
          (dropdown '("Same") 0 :id :roomy-drop)
          (menu-button "Same" '("One") :id :roomy-menu))))))

(defun size-of (screen id)
  (multiple-value-bind (x y width height) (core:lookup-target (screen-app screen) id)
    (declare (ignore x y))
    (values width height)))

(define-test a-button-in-a-roomier-theme-is-bigger-by-its-padding-and-the-one-beside-it-is-not ()
  (define-theme :test-roomy () :spacing 1.5)
  (let ((screen (show 'make-two-buttons)))
    (loop :for (plain roomy) :in '((:plain :roomy) (:plain-drop :roomy-drop)
                                   (:plain-menu :roomy-menu))
          :do (multiple-value-bind (plain-w plain-h) (size-of screen plain)
                (multiple-value-bind (roomy-w roomy-h) (size-of screen roomy)
                  ;; The words are the same; the padding is 21 and 11 at the sides and top for 14
                  ;; and 7.
                  (assert-eql 14f0 (- roomy-w plain-w) roomy)
                  (assert-eql 8f0 (- roomy-h plain-h) roomy))))
    ;; Defined again with more room, it is laid out again, though the app described nothing new.
    (define-theme :test-roomy () :spacing 2)
    (draw screen)
    (multiple-value-bind (plain-w) (size-of screen :plain)
      (multiple-value-bind (roomy-w) (size-of screen :roomy)
        (assert-eql 28f0 (- roomy-w plain-w))))))

(defun make-two-fruit-lists ()
  "The same list in the window's theme and, beside it, in :test-tall."
  (session-let ((picked 0) (tall-picked 0))
    (lambda ()
      (row (:gap 10)
        (multiple-value-bind (index changed)
            (list-box '("Apple" "Banana" "Cherry" "Damson") picked :id :plain-fruit :rows 4
                                                                   :width 120)
          (when changed (setf picked index)))
        (with-theme (:test-tall)
          (multiple-value-bind (index changed)
              (list-box '("Apple" "Banana" "Cherry" "Damson") tall-picked :id :tall-fruit
                                                                          :rows 4 :width 120)
            (when changed (setf tall-picked index))))))))

(define-test a-list-with-taller-rows-picks-the-row-it-draws-where-it-draws-it ()
  (define-theme :test-tall () :row-height 40)
  (let ((screen (show 'make-two-fruit-lists)))
    (multiple-value-bind (x y width height) (core:lookup-target (screen-app screen) :tall-fruit)
      ;; Four rows of 40, inside its edge; the list beside it has rows of 24.
      (assert-eql (+ 2f0 (* 4 40f0)) height)
      (assert-eql (+ 2f0 (* 4 24f0)) (nth-value 1 (size-of screen :plain-fruit)))
      ;; A screen reader is told where the rows are.
      (assert-equal (list x (+ y 1 40) width 40f0)
                    (second (s:node-property (node-of screen :tall-fruit) :item-bounds)))
      ;; A press in the middle of the third row picks Cherry, and draws its highlight there.
      (let ((px (+ x (/ width 2))) (py (+ y 1 (* 2 40) 20)))
        (pointer screen :move px py)
        (pointer screen :down px py :button 0 :buttons 1)
        (pointer screen :up px py :button 0)
        (assert-equal "Cherry" (s:node-value (node-of screen :tall-fruit)))
        (assert-eql (theme-setting (find-theme :test-tall) :row-selected)
                    (color-at screen (+ x 20) (- py 15)))))))

(defun make-roomy-fields ()
  "A field and an area in the window's theme, and the same in :test-roomy-field."
  (session-let ((text "abc") (notes "abcdefghijklmnopqrstuvwxyz"))
    (lambda ()
      (row (:gap 10)
        (column (:gap 10)
          (text-field "abc" :id :plain-field :width 120)
          (text-area "abc" :id :plain-area :width 120 :rows 2))
        (with-theme (:test-roomy-field)
          (column (:gap 10)
            (setf text (text-field text :id :roomy-field :width 120))
            (setf notes (text-area notes :id :roomy-area :width 120 :rows 2))))))))

(defun glyph-place (screen id)
  "Where the first character drawn in the control ID is, from the top left of the control."
  (multiple-value-bind (x y) (core:lookup-target (screen-app screen) id)
    (multiple-value-bind (gx gy) (glyph-point screen id 0 0)
      (values (- gx x) (- gy y)))))

(defun press-into (screen id n)
  "A press a quarter of the way into the Nth character drawn in ID."
  (multiple-value-bind (px py) (glyph-point screen id n 0.25)
    (pointer screen :move px py)
    (pointer screen :down px py :button 0 :buttons 1)
    (pointer screen :up px py :button 0)))

(define-test a-field-in-a-roomier-theme-has-its-words-further-in-and-a-press-finds-them ()
  (define-theme :test-roomy-field () :spacing 2)
  (let ((screen (show 'make-roomy-fields)))
    (dolist (pair '((:plain-field :roomy-field) (:plain-area :roomy-area)))
      (destructuring-bind (plain roomy) pair
        (multiple-value-bind (plain-x plain-y) (glyph-place screen plain)
          (multiple-value-bind (roomy-x roomy-y) (glyph-place screen roomy)
            ;; 16 points in for 8 at the sides, and 12 for 6 at the top.
            (assert-eql 8f0 (- roomy-x plain-x) roomy)
            (assert-eql 6f0 (- roomy-y plain-y) roomy)))
        ;; As tall as its lines and 12 above and below them, for 6.
        (assert-eql 12f0 (- (nth-value 1 (size-of screen roomy)) (nth-value 1 (size-of screen plain)))
                    roomy)))
    ;; A press a quarter of the way into the b puts the caret before it.
    (press-into screen :roomy-field 1)
    (type-text screen "X")
    (assert-equal "aXbc" (text-in screen :roomy-field))
    ;; Typed on past its end (120 wide with 16 at each side: eleven characters of 8), the field
    ;; shows the end, where the caret is.
    (key screen core:+key-end+)
    (type-text screen "defghijklmnopqrstu")
    (let ((shown (text-in screen :roomy-field)))
      (assert-eql 11 (length shown) shown)
      (assert-equal "klmnopqrstu" shown))
    ;; In the area, 120 wide with 16 at each side, eleven characters of 8 make a line, so the l
    ;; begins the second line, as far in as the a.
    (assert-eql (values (glyph-point screen :roomy-area 0 0))
                (values (glyph-point screen :roomy-area 11 0)))
    ;; A press a quarter of the way into the b, 2 points above the bottom of its line (14 points
    ;; tall, 12 under the top of the area), puts the caret before it.
    (let ((y (nth-value 1 (core:lookup-target (screen-app screen) :roomy-area))))
      (let ((px (glyph-point screen :roomy-area 1 0.25)) (py (+ y 12 14 -2)))
        (pointer screen :move px py)
        (pointer screen :down px py :button 0 :buttons 1)
        (pointer screen :up px py :button 0)))
    (type-text screen "Y")
    (assert-true (search "aYbcdefghij" (text-in screen :roomy-area)) (text-in screen :roomy-area))
    ;; Down to the third line: the two lines the area shows (28 points inside its padding) are the
    ;; second and the third, scrolled one line of 14.
    (key screen core:+key-down+)
    (key screen core:+key-down+)
    (assert-eql 14f0 (s:node-property (node-of screen :roomy-area) :offset))))

(defun first-glyph-in (screen bounds words)
  "Where the first character of WORDS is, from the top left of BOUNDS (x y width height): of the
characters drawn inside them, the last as many as WORDS has (a tooltip is drawn over what is under
it, after it)."
  (destructuring-bind (left top width height) bounds
    (let* ((list (screen-list screen))
           (inside (loop :for index :below (core:display-list-count list)
                         :for x = (core:display-list-x list index)
                         :for y = (core:display-list-y list index)
                         :when (and (= (core:display-list-kind list index) core:+command-glyph+)
                                    (<= left x (+ left width -1)) (<= top y (+ top height -1)))
                           :collect (cons x y)))
           (first (nth (- (length inside) (length words)) inside)))
      (values (- (car first) left) (- (cdr first) top)))))

(defun toast-and-tooltip (spacing)
  "The bounds of a toast and of a tooltip, where their words begin in them, the gap between two
toasts and the bottom of the lower, with the dark theme at SPACING."
  (let ((dark (find-theme :dark)))
    (unwind-protect
         (progn
           (define-theme :dark (:base dark) :spacing spacing)
           (with-clock (clock)
             (let ((screen (show 'make-tips)))
               (rest-on screen :save)
               (core:advance-virtual-clock clock 600000000)
               (draw screen)
               (let* ((tip (s:node-bounds (tooltip-of screen)))
                      (tip-words (multiple-value-list (first-glyph-in screen tip "Save the document"))))
                 (let ((screen (show 'make-saver)))
                   (click screen :save)
                   (let ((toast (s:node-bounds (first (toasts-of screen)))))
                     (core:advance-virtual-clock clock 100000000)
                     (click screen :save)
                     ;; Between the first toast and the second, under it.
                     (destructuring-bind (first second) (mapcar #'s:node-bounds (toasts-of screen))
                       (list toast (multiple-value-list (first-glyph-in screen toast "Saved 1"))
                             tip tip-words
                             (- (second second) (+ (second first) (fourth first)))
                             ;; The bottom of the lower one.
                             (+ (second second) (fourth second))))))))))
      (setf (gethash :dark theme::*themes*) dark))))

(define-test a-toast-and-a-tooltip-are-roomier-in-a-roomier-window ()
  (destructuring-bind (toast toast-words tip tip-words gap bottom) (toast-and-tooltip 1)
    (destructuring-bind (roomy-toast roomy-words roomy-tip roomy-tip-words roomy-gap roomy-bottom)
        (toast-and-tooltip 2)
      ;; 16 points between toasts for 8, and the lower one where it was, 24 above the bottom of the
      ;; window.
      (assert-eql 8f0 (- roomy-gap gap))
      (assert-eql 296f0 bottom)
      (assert-eql 296f0 roomy-bottom)
      ;; 32 points at the sides of a toast's words for 16, and 20 above and below for 10.
      (assert-eql 32f0 (- (third roomy-toast) (third toast)))
      (assert-eql 20f0 (- (fourth roomy-toast) (fourth toast)))
      (assert-eql 16f0 (- (first roomy-words) (first toast-words)))
      (assert-eql 10f0 (- (second roomy-words) (second toast-words)))
      ;; A tooltip's: 16 for 8, and 8 for 4.
      (assert-eql 16f0 (- (third roomy-tip) (third tip)))
      (assert-eql 8f0 (- (fourth roomy-tip) (fourth tip)))
      (assert-eql 8f0 (- (first roomy-tip-words) (first tip-words)))
      (assert-eql 4f0 (- (second roomy-tip-words) (second tip-words))))))

(defparameter +odd-sizes+
  '(:control-height 30 :slider-height 31 :progress-height 17 :field-padding-y 9 :option-gap 33
    :option-row-gap 11 :popover-padding 13 :popover-gap 5 :dialog-padding 27 :dialog-gap 15
    :menu-padding 7 :row-height 26)
  "A size for each that is none of the sizes the widgets have otherwise, so that each one seen is
the theme's.")

(defun make-odd-controls ()
  (lambda ()
    (row (:gap 10)
      (text-field "" :id :plain-field :width 60)
      (with-theme (:test-odd)
        (column (:gap 4)
          (checkbox "C" nil :id :odd-check)
          (switch "S" nil :id :odd-switch)
          (slider 1 0 2 :id :odd-slider :width 60)
          (progress 0.5 :id :odd-progress :width 60)
          (text-field "" :id :odd-field :width 60)
          (choice '("A" "B") 0 :id :odd-across)
          (choice '("A" "B") 0 :id :odd-down :direction :vertical))))))

(define-test the-controls-are-as-tall-and-as-far-apart-as-their-theme-says ()
  (eval `(define-theme :test-odd () ,@+odd-sizes+))
  (let ((screen (show 'make-odd-controls)))
    (flet ((height (id) (nth-value 1 (size-of screen id)))
           (options (id) (s:node-property (node-of screen id) :option-bounds)))
      (assert-eql 30f0 (height :odd-check))
      (assert-eql 30f0 (height :odd-switch))
      (assert-eql 31f0 (height :odd-slider))
      (assert-eql 17f0 (height :odd-progress))
      ;; 9 above and below the line, for 6.
      (assert-eql 6f0 (- (height :odd-field) (height :plain-field)))
      ;; Each option as tall as a checkbox, 33 between them side by side and 11 one under another.
      (destructuring-bind ((x1 y1 w1 h1) (x2 y2 w2 h2)) (options :odd-across)
        (declare (ignore y1 y2))
        (assert-eql 30f0 h1)
        (assert-eql 30f0 h2)
        (assert-eql 33f0 (- x2 (+ x1 w1)))
        (assert-eql (- (+ x2 w2) x1) (size-of screen :odd-across)))
      (destructuring-bind ((x1 y1 w1 h1) (x2 y2 w2 h2)) (options :odd-down)
        (declare (ignore x1 x2 w1 w2))
        (assert-eql 11f0 (- y2 (+ y1 h1)))
        (assert-eql (- (+ y2 h2) y1) (nth-value 1 (size-of screen :odd-down)))))))

(defun make-odd-popover ()
  (lambda ()
    (with-theme (:test-odd)
      (column (:gap 8)
        (label "Anchor" :id :odd-anchor)
        (popover (:id :odd-popover :open t :anchor :odd-anchor)
          (label "One" :id :pop-one)
          (label "Two" :id :pop-two))))))

(defun make-odd-menu ()
  (session-let ((size 0))
    (lambda ()
      (with-theme (:test-odd)
        (multiple-value-bind (index changed) (dropdown '("Small" "Large") size :id :odd-size)
          (when changed (setf size index)))))))

(defun make-odd-dialog ()
  (lambda ()
    (with-theme (:test-odd)
      (dialog (:id :odd-dialog :open t :title "Sure?")
        (label "One" :id :dialog-one)
        (label "Two" :id :dialog-two)))))

(defun bounds-of (screen id)
  (multiple-value-list (core:lookup-target (screen-app screen) id)))

(define-test popovers-dialogs-and-menus-have-the-room-their-theme-says ()
  (eval `(define-theme :test-odd () ,@+odd-sizes+))
  (let ((screen (show 'make-odd-popover)))
    (destructuring-bind (px py pw ph) (bounds-of screen :odd-popover)
      (declare (ignore pw ph))
      (destructuring-bind (x1 y1 w1 h1) (bounds-of screen :pop-one)
        (declare (ignore w1))
        (assert-eql 13f0 (- x1 px))
        (assert-eql 13f0 (- y1 py))
        (assert-eql 5f0 (- (second (bounds-of screen :pop-two)) (+ y1 h1))))))
  (let* ((screen (show 'make-odd-menu))
         (session (screen-session screen)))
    ;; The menu of the dropdown: rows 26 tall, 7 inside its edge.
    (m:click session :id :odd-size)
    (destructuring-bind (mx my mw mh) (s:node-bounds (menu-of screen))
      (declare (ignore mw))
      (let ((rows (mapcar #'s:node-bounds (s:node-children (menu-of screen)))))
        (assert-eql 7f0 (- (second (first rows)) my))
        (assert-eql 7f0 (- (first (first rows)) mx))
        (assert-eql 26f0 (fourth (first rows)))
        (assert-eql 26f0 (- (second (second rows)) (second (first rows))))
        (assert-eql (+ 7f0 26f0 26f0 7f0) mh))))
  (let ((screen (show 'make-odd-dialog)))
    (destructuring-bind (dx dy dw dh) (bounds-of screen :odd-dialog)
      (declare (ignore dy dw dh))
      (destructuring-bind (x1 y1 w1 h1) (bounds-of screen :dialog-one)
        (declare (ignore w1 y1))
        (assert-eql 27f0 (- x1 dx))
        (assert-eql 15f0 (- (second (bounds-of screen :dialog-two))
                            (+ (second (bounds-of screen :dialog-one)) h1)))))))

;;; --- the glyph atlas fills up ---

(defparameter *typed-size* 15
  "The size of the words that change in MAKE-MANY-SIZES, as a font size typed in a designer would.")

(defun make-many-sizes ()
  "Words that stay as they are, in the window's theme, and words in a theme whose font size changes."
  (lambda ()
    (column (:gap 4)
      (label "These words stay as they are, the same in every frame." :id :steady)
      (with-theme ((make-theme :font-size *typed-size*))
        (paragraph "The quick brown fox jumps over the lazy dog, 0123456789." :id :typed)))))

#+darwin
(defun draw-on-host (host instance)
  "Build a frame of INSTANCE on HOST and draw it into a texture of its own; its pixels."
  (let ((context (host:host-context host))
        (list (host:host-display-list host)))
    (setf (core:context-width context) 360f0
          (core:context-height context) 240f0
          (core:context-scale context) 2f0)
    (core:settle-frame instance context list)
    (let ((target (target:make-offscreen-target (device:default-device) 720 480)))
      (renderer:render-display-list (host:host-renderer host) list
                                    (target:offscreen-target-descriptor target) 0 360f0 240f0 2f0)
      (renderer:wait-for-last-frame (host:host-renderer host))
      (target:read-pixels target))))

#+darwin
(define-test an-atlas-that-fills-up-starts-again-and-draws-the-same ()
  ;; A small atlas, so that a few sizes fill it, as each letter of a long font name typed into the
  ;; theme designer did: every one is a new font, whose glyphs are rasterized again.
  (objc:with-masked-float-traps
    (objc:with-autorelease-pool
      (flet ((app ()
               (core:with-kept-state ((core:make-kept-state))
                 (app:make-app-instance 'make-many-sizes)))
             (host (atlas-size)
               (macos-host:make-host (make-instance 'core:app-instance) (device:default-device)
                               target:+pixel-format-bgra8-unorm+ :capacity 8192 :scale 2
                                                                 :atlas-size atlas-size)))
        (let* ((small (host 384))
               (glyphs (renderer:renderer-atlas (host:host-renderer small)))
               (instance (app))
               (emptied 0))
          (loop :for size :from 8 :to 26
                :do (let ((before (atlas:glyph-atlas-count glyphs))
                          (*typed-size* size))
                      (draw-on-host small instance)
                      (when (< (atlas:glyph-atlas-count glyphs) before)
                        (incf emptied))))
          ;; It filled up and started again, more than once; the steady words, painted in the first
          ;; frame and kept, were painted again each time, with the glyphs as they are now.
          (assert-true (>= emptied 2) emptied)
          (let ((*typed-size* 18))
            (let ((after (draw-on-host small instance))
                  (fresh (draw-on-host (host 1024) (app))))
              (assert-true (some #'plusp after))
              (assert-true (equalp fresh after)))))))))

;;; --- selecting text with the pointer ---

(defun make-selecting ()
  (session-let ((line "hello brave world")
              (notes (format nil "one two~%three four~%five")))
    (lambda ()
      (column (:gap 10)
        (setf line (text-field line :id :line :width 300))
        (setf notes (text-area notes :id :notes))
        (when (button "Reset" :id :reset)
          (setf line "reset"))))))

(defun glyph-point (screen id n &optional (across 0.5))
  "A point over the Nth character drawn in the control ID, ACROSS of the way from its left edge."
  (multiple-value-bind (left top width height) (core:lookup-target (screen-app screen) id)
    (let ((list (screen-list screen)) (seen 0))
      (dotimes (index (core:display-list-count list) (error "No glyph ~d in ~s." n id))
        (when (and (= (core:display-list-kind list index) core:+command-glyph+)
                   (<= left (core:display-list-x list index) (+ left width -1))
                   (<= top (core:display-list-y list index) (+ top height -1)))
          (when (= seen n)
            (return (values (+ (core:display-list-x list index)
                               (* across (core:display-list-width list index)))
                            (+ (core:display-list-y list index)
                               (/ (core:display-list-height list index) 2)))))
          (incf seen))))))

(defun presses (screen x y count &key (release t))
  "COUNT presses in a row at X, Y, as a double-click (2) or a triple-click (3) is; the last is not
released unless RELEASE."
  (pointer screen :move x y)
  (loop :for clicks :from 1 :to count
        :do (pointer screen :down x y :button 0 :buttons 1 :clicks clicks)
            (when (or release (< clicks count))
              (pointer screen :up x y :button 0))))

(defun copied (screen)
  "Command-C, and what is on the clipboard then."
  (core:handle-event (screen-app screen)
                     (core:make-key-event :timestamp 0 :kind :down :logical-key #\c
                                          :modifiers core:+modifier-shortcut+))
  (draw screen)
  (core:context-clipboard-text (screen-context screen)))

(define-test a-double-click-selects-the-word-and-a-triple-click-all-of-a-field ()
  (let ((screen (show 'make-selecting)))
    ;; On the right half of the last letter of "brave", which is nearer the place after it.
    (multiple-value-bind (x y) (glyph-point screen :line 10 0.8)
      (presses screen x y 2)
      (assert-equal "brave" (copied screen)))
    (multiple-value-bind (x y) (glyph-point screen :line 7)
      (presses screen x y 3)
      (assert-equal "hello brave world" (copied screen)))
    ;; One press puts the caret back, with nothing selected.
    (multiple-value-bind (x y) (glyph-point screen :line 7)
      (presses screen x y 1)
      (core:context-set-clipboard-text (screen-context screen) "before")
      (assert-equal "before" (copied screen)))))

(define-test a-drag-after-a-double-click-selects-whole-words-either-way ()
  (let ((screen (show 'make-selecting)))
    (multiple-value-bind (x y) (glyph-point screen :line 7)
      (presses screen x y 2 :release nil)
      ;; Into "world", and back past the start into "hello".
      (multiple-value-bind (x y) (glyph-point screen :line 13)
        (pointer screen :move x y :buttons 1))
      (assert-equal "brave world" (copied screen))
      (multiple-value-bind (x y) (glyph-point screen :line 1)
        (pointer screen :move x y :buttons 1)
        (pointer screen :up x y :button 0))
      (assert-equal "hello brave" (copied screen)))))

(define-test in-a-text-area-a-double-click-selects-a-word-and-a-triple-click-its-paragraph ()
  (let ((screen (show 'make-selecting)))
    ;; The glyphs drawn are "one two", "three four" and "five": the 14th is the "o" of "four".
    (multiple-value-bind (x y) (glyph-point screen :notes 14)
      (presses screen x y 2)
      (assert-equal "four" (copied screen))
      (presses screen x y 3)
      (assert-equal (format nil "three four~%") (copied screen)))))

;;; --- text that is not edited, selected and copied ---

(defun make-readable ()
  (session-let ((typed ""))
    (lambda ()
      (column (:gap 10)
        (label "Order 4417 shipped" :id :order :selectable t)
        (label "Not for copying" :id :plain)
        (paragraph (format nil "first line~%second line") :id :notes :selectable t)
        (setf typed (text-field typed :id :field))))))

(defun drag-over (screen id from to)
  "Press on the left of the FROM-th character drawn in ID and drag to the right of the TO-th."
  (multiple-value-bind (x y) (glyph-point screen id from 0.1)
    (presses screen x y 1 :release nil))
  (multiple-value-bind (x y) (glyph-point screen id to 0.9)
    (pointer screen :move x y :buttons 1)
    (pointer screen :up x y :button 0)))

(defun selection-shown-p (screen id)
  "True if the colour of a selection is drawn in the control ID."
  (multiple-value-bind (left top width height) (core:lookup-target (screen-app screen) id)
    (let ((list (screen-list screen))
          (color (theme-setting (find-theme :dark) :selection)))
      (loop :for index :below (core:display-list-count list)
              :thereis (and (= (core:display-list-color list index) color)
                            (<= left (core:display-list-x list index) (+ left width))
                            (<= top (core:display-list-y list index) (+ top height)))))))

(defun selection-left (screen id)
  "The left of the colour of a selection drawn highest in the control ID (on its first line)."
  (multiple-value-bind (left top width height) (core:lookup-target (screen-app screen) id)
    (let ((list (screen-list screen))
          (color (theme-setting (find-theme :dark) :selection))
          (best nil))
      (dotimes (index (core:display-list-count list) (and best (car best)))
        (let ((x (core:display-list-x list index)) (y (core:display-list-y list index)))
          (when (and (= (core:display-list-color list index) color)
                     (<= left x (+ left width)) (<= top y (+ top height))
                     (or (null best) (< y (cdr best))))
            (setf best (cons x y))))))))

(define-test a-selectable-label-is-selected-with-the-pointer-and-copied ()
  (let ((screen (show 'make-readable)))
    (drag-over screen :order 6 9)
    (assert-equal "4417" (copied screen))
    (multiple-value-bind (x y) (glyph-point screen :order 1)
      (presses screen x y 2)
      (assert-equal "Order" (copied screen)))
    (assert-true (selection-shown-p screen :order))
    ;; Somewhere else has the keyboard: the selection is not shown, and Command-C is the field's.
    (click screen :field)
    (assert-false (selection-shown-p screen :order))
    (core:context-set-clipboard-text (screen-context screen) "before")
    (assert-equal "before" (copied screen))
    ;; A label that is not selectable is not selected by a drag.
    (drag-over screen :plain 0 6)
    (assert-false (selection-shown-p screen :plain))
    (assert-equal "before" (copied screen))))

(define-test a-selectable-paragraph-is-selected-across-its-lines-and-all-with-command-a ()
  (let ((screen (show 'make-readable)))
    ;; The glyphs drawn are "first line" with its line feed and "second line": from the "l" of the
    ;; first to the "d".
    (drag-over screen :notes 6 16)
    (assert-equal (format nil "line~%second") (copied screen))
    (assert-eql (values (glyph-point screen :notes 6 0)) (selection-left screen :notes))
    ;; Command-A selects all, and it is shown so, from the first character.
    (core:handle-event (screen-app screen)
                       (core:make-key-event :timestamp 0 :kind :down :logical-key #\a
                                            :modifiers core:+modifier-shortcut+))
    (draw screen)
    (assert-equal (format nil "first line~%second line") (copied screen))
    (assert-eql (values (glyph-point screen :notes 0 0)) (selection-left screen :notes))
    ;; A drag to the right of the end of the first line stops at its end, before the line feed.
    (multiple-value-bind (x y) (glyph-point screen :notes 0 0.1)
      (presses screen x y 1 :release nil)
      (multiple-value-bind (left top width) (core:lookup-target (screen-app screen) :notes)
        (declare (ignore left top))
        (pointer screen :move (+ x width -2) y :buttons 1)
        (pointer screen :up (+ x width -2) y :button 0)))
    (assert-equal "first line" (copied screen))
    ;; Text that is selected only takes the keyboard from a press: Tab goes past it.
    (core:handle-event (screen-app screen)
                       (core:make-key-event :timestamp 0 :kind :down :logical-key #\Tab
                                            :modifiers 0))
    (draw screen)
    (assert-true (s:node-property (node-of screen :field) :focused))))

(defun make-dialog-with-a-number ()
  (lambda ()
    (column ()
      (label "Signing in" :id :behind)
      (dialog (:id :code :open t :title "Your code")
        (label "Use 735-921 to sign in." :id :code-text :selectable t)
        (button "Done" :id :done)))))

(define-test a-selectable-label-in-a-dialog-keeps-the-keyboard-to-be-copied ()
  (let ((screen (show 'make-dialog-with-a-number)))
    (drag-over screen :code-text 4 10)
    (assert-true (selection-shown-p screen :code-text))
    (assert-equal "735-921" (copied screen))))

;;; --- undo ---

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

(defun value-of (screen id)
  (s:node-value (node-of screen id)))

(define-test backspace-and-delete-with-the-word-key-delete-a-word ()
  ;; Option on a Mac, Control on Windows, where the Win32 check presses it on a keyboard.
  (let ((screen (show 'make-selecting)))
    (click screen :line)
    (key screen core:+key-end+)
    (key screen #\Backspace :word)
    (assert-equal "hello brave " (value-of screen :line))
    (key screen core:+key-home+)
    (key screen core:+key-delete-forward+ :word)
    (assert-equal " brave " (value-of screen :line))
    (key screen #\Backspace :word)
    (assert-equal " brave " (value-of screen :line))))

(define-test command-z-undoes-a-run-of-typing-a-run-of-deleting-and-a-paste-each-as-one ()
  (let ((screen (show 'make-selecting)))
    (click screen :line)
    (key screen core:+key-end+)
    (type-text screen " now")
    (key screen #\Backspace)
    (key screen #\Backspace)
    (core:context-set-clipboard-text (screen-context screen) "!")
    (key screen #\v :shortcut)
    (assert-equal "hello brave world n!" (value-of screen :line))
    (key screen #\z :shortcut)
    (assert-equal "hello brave world n" (value-of screen :line))
    (key screen #\z :shortcut)
    (assert-equal "hello brave world now" (value-of screen :line))
    (key screen #\z :shortcut)
    (assert-equal "hello brave world" (value-of screen :line))
    ;; Nothing more to undo.
    (key screen #\z :shortcut)
    (assert-equal "hello brave world" (value-of screen :line))
    ;; Redone, one at a time, in order.
    (key screen #\z :shortcut :shift)
    (assert-equal "hello brave world now" (value-of screen :line))
    (key screen #\z :shortcut :shift)
    (assert-equal "hello brave world n" (value-of screen :line))
    ;; A new edit forgets what was undone.
    (type-text screen "o")
    (key screen #\z :shortcut :shift)
    (assert-equal "hello brave world no" (value-of screen :line))))

(define-test moving-the-caret-ends-a-run-of-typing ()
  (let ((screen (show 'make-selecting)))
    (click screen :line)
    (key screen core:+key-end+)
    (type-text screen "ab")
    (key screen core:+key-left+)
    (type-text screen "c")
    (assert-equal "hello brave worldacb" (value-of screen :line))
    (key screen #\z :shortcut)
    (assert-equal "hello brave worldab" (value-of screen :line))
    (key screen #\z :shortcut)
    (assert-equal "hello brave world" (value-of screen :line))
    ;; And so does a press in the field.
    (type-text screen "d")
    (multiple-value-bind (x y) (glyph-point screen :line 0 0.1)
      (presses screen x y 1))
    (type-text screen "e")
    (assert-equal "ehello brave worldd" (value-of screen :line))
    (key screen #\z :shortcut)
    (assert-equal "hello brave worldd" (value-of screen :line))))

(define-test in-a-text-area-return-is-an-edit-of-its-own-and-text-the-app-gives-starts-again ()
  (let ((screen (show 'make-selecting)))
    (click screen :notes)
    (key screen core:+key-end+ :shortcut)
    (type-text screen "six")
    (key screen #\Return)
    (type-text screen "seven")
    (key screen #\z :shortcut)
    (assert-equal (format nil "one two~%three four~%fivesix~%") (value-of screen :notes))
    (key screen #\z :shortcut)
    (assert-equal (format nil "one two~%three four~%fivesix") (value-of screen :notes))
    ;; The app puts text of its own in the field: what was typed before it is not undone into it.
    (click screen :line)
    (type-text screen "x")
    (click screen :reset)
    (click screen :line)
    (key screen #\z :shortcut)
    (assert-equal "reset" (value-of screen :line))))

;;; --- text from the input method ---
;;;
;;; In a window, what is typed into a field goes through the system's input method, which gives it
;;; back as text and, for Japanese or Chinese, as a composition shown in the field before it is
;;; committed. Here those events are sent as the window sends them.

(defun make-composing ()
  (session-let ((first "") (second "") (notes ""))
    (lambda ()
      (column (:gap 6)
        (setf first (text-field first :id :first :width 200))
        (setf second (text-field second :id :second :width 200))
        (setf notes (text-area notes :id :notes :width 200 :rows 3))
        (button "Done" :id :done)
        (label (format nil "[~a]" first) :id :got)))))

(defun send (screen event)
  (core:handle-event (screen-app screen) event)
  (draw screen))

(defun typed (screen text)
  "Text from the input method, as it comes for a key that types (or a dead key and the next)."
  (send screen (core:make-text-input-event :timestamp 0 :text text)))

(defun compose (screen kind text &optional (start (length text)) (length 0))
  "A step of what the input method composes: KIND :started, :changed or :committed."
  (send screen (core:make-composition-event :timestamp 0 :kind kind :text text
                                            :selection-start start :selection-length length)))

(defun underlines-in (screen id)
  "The lines no more than 2 points tall drawn inside the control ID, as (x width height) from its
left, left to right."
  (multiple-value-bind (left top width height) (core:lookup-target (screen-app screen) id)
    (let ((list (screen-list screen)))
      (stable-sort (loop :for index :below (core:display-list-count list)
                  :when (and (= (core:display-list-kind list index) core:+command-rect+)
                             (<= (core:display-list-height list index) 2f0)
                             (<= left (core:display-list-x list index) (+ left width -1))
                             (<= top (core:display-list-y list index) (+ top height -1)))
                    :collect (list (- (core:display-list-x list index) left)
                                   (core:display-list-width list index)
                                   (core:display-list-height list index)))
            #'< :key #'first))))

(define-test text-from-the-input-method-goes-into-a-field-and-a-text-area-and-is-undone-as-typing ()
  (let ((screen (show 'make-composing)))
    (click screen :first)
    (typed screen "é")
    (typed screen "t")
    (assert-equal "ét" (value-of screen :first))
    (assert-equal "[ét]" (text-in screen :got))
    ;; Typing that came as text is one run, as typing that came as keys is.
    (key screen #\z :shortcut)
    (assert-equal "" (value-of screen :first))
    (click screen :notes)
    (typed screen (format nil "a~%b"))
    (assert-equal (format nil "a~%b") (value-of screen :notes))))

(define-test what-is-composed-is-shown-in-the-field-and-the-app-has-it-once-it-is-committed ()
  (let ((screen (show 'make-composing)))
    (click screen :first)
    (typed screen "a")
    (compose screen :started "にほ")
    (assert-equal "aにほ" (text-in screen :first))
    (assert-equal "[a]" (text-in screen :got))
    ;; The input method selects the first two characters, to convert them: they are underlined more.
    (compose screen :changed "にほん" 0 2)
    (assert-equal "aにほん" (text-in screen :first))
    (assert-equal "[a]" (text-in screen :got))
    (assert-equal '((8f0 24f0 1f0) (8f0 16f0 2f0))
                  (mapcar (lambda (line) (list (- (first line) 8f0) (second line) (third line)))
                          (underlines-in screen :first))
                  (underlines-in screen :first))
    ;; It moves on to the last character, and only that changes.
    (compose screen :changed "にほん" 2 1)
    (assert-equal '((8f0 24f0 1f0) (24f0 8f0 2f0))
                  (mapcar (lambda (line) (list (- (first line) 8f0) (second line) (third line)))
                          (underlines-in screen :first))
                  (underlines-in screen :first))
    (compose screen :committed "日本")
    (assert-equal "[a日本]" (text-in screen :got))
    (assert-equal "a日本" (text-in screen :first))
    (assert-false (underlines-in screen :first))
    ;; What was committed is one edit, undone whole, and what is typed after it another.
    (typed screen "x")
    (key screen #\z :shortcut)
    (assert-equal "[a日本]" (text-in screen :got))
    (key screen #\z :shortcut)
    (assert-equal "[a]" (text-in screen :got))))

(define-test a-composition-committed-empty-leaves-the-field-as-it-was ()
  (let ((screen (show 'make-composing)))
    (click screen :first)
    (typed screen "ab")
    (compose screen :started "に")
    (assert-equal "abに" (text-in screen :first))
    (compose screen :committed "")
    (assert-equal "ab" (text-in screen :first))
    (assert-equal "[ab]" (text-in screen :got))))

(define-test a-field-that-loses-the-keyboard-drops-what-was-being-composed-in-it ()
  (let ((screen (show 'make-composing)))
    (click screen :first)
    (compose screen :started "に")
    (key screen #\Tab)
    (assert-equal "" (text-in screen :first))
    ;; What the input method commits now is the field's that has the keyboard.
    (compose screen :committed "日")
    (assert-equal "" (value-of screen :first))
    (assert-equal "日" (value-of screen :second))))

(define-test what-is-composed-in-a-text-area-is-shown-and-the-app-has-it-once-committed ()
  (let ((screen (show 'make-composing)))
    (click screen :notes)
    (typed screen (format nil "one~%"))
    (compose screen :started "かな")
    (assert-equal "oneかな" (text-in screen :notes))
    (assert-equal (format nil "one~%") (value-of screen :notes))
    (assert-equal 1 (length (underlines-in screen :notes)))
    (compose screen :committed "仮名")
    (assert-equal (format nil "one~%仮名") (value-of screen :notes))
    ;; Dropped when the area loses the keyboard.
    (compose screen :started "か")
    (key screen #\Tab)
    (assert-equal "one仮名" (text-in screen :notes))))

(defun text-input-rect (screen)
  "Whether the app takes text now, and where its caret is in the window, as x and y."
  (let ((context (screen-context screen)))
    (values (core:context-text-input-p context)
            (aref (core:context-text-input-rect context) 0)
            (aref (core:context-text-input-rect context) 1))))

(define-test what-has-the-keyboard-and-takes-text-tells-the-window-where-its-caret-is ()
  (let ((screen (show 'make-composing)))
    (assert-false (text-input-rect screen))
    (click screen :first)
    (type-text screen "ab")
    (multiple-value-bind (left top) (core:lookup-target (screen-app screen) :first)
      (multiple-value-bind (on x y) (text-input-rect screen)
        (assert-true on)
        ;; Inside its padding of 8, after two characters of 8.
        (assert-eql (+ left 8f0 16f0) x)
        (assert-eql (+ top 6f0 -1f0) y)))
    ;; What is being composed moves it, to where the input method has its caret.
    (compose screen :started "にほ" 1)
    (multiple-value-bind (left) (core:lookup-target (screen-app screen) :first)
      (assert-eql (+ left 8f0 24f0) (nth-value 1 (text-input-rect screen))))
    (compose screen :committed "")
    (click screen :notes)
    (type-text screen "xyz")
    (key screen #\Return)
    (type-text screen "q")
    (multiple-value-bind (left top) (core:lookup-target (screen-app screen) :notes)
      (multiple-value-bind (on x y) (text-input-rect screen)
        (assert-true on)
        ;; One character into the second line, of 14.
        (assert-eql (+ left 8f0 8f0) x)
        (assert-eql (+ top 6f0 14f0 1f0) y)))
    ;; A button has the keyboard now, which takes no text.
    (key screen #\Tab)
    (assert-false (text-input-rect screen))))

#+darwin
(defun ns-key-down (characters key-code)
  "An NSEvent of a key going down that typed CHARACTERS, with no modifier."
  (objc:msg-send :id (objc:objc-class "NSEvent")
                 "keyEventWithType:location:modifierFlags:timestamp:windowNumber:context:characters:charactersIgnoringModifiers:isARepeat:keyCode:"
                 (:ulong 10) (:point 0 0) (:ulong 0) (:double 0d0) (:long 0) (:id 0)
                 (:id (objc:ns-string characters)) (:id (objc:ns-string characters)) (:bool nil)
                 (:ushort key-code)))

#+darwin
(define-test a-key-pressed-in-a-window-reaches-a-field-through-the-input-method ()
  ;; The view of a window that is not shown, asking the app's context whether it takes text, as a
  ;; window's does; a key goes to its keyDown: as AppKit sends it.
  (objc:with-masked-float-traps
    (objc:with-autorelease-pool
      (objc:msg-send :id (objc:objc-class "NSApplication") "sharedApplication")
      (let* ((screen (show 'make-composing))
             (context (screen-context screen))
             (seen '())
             (view (view:make-metal-view
                    :width 200 :height 100
                    :event-handler (lambda (event)
                                     (push event seen)
                                     (core:handle-event (screen-app screen) event)
                                     (draw screen))
                    :text-input (lambda ()
                                  (let ((rect (core:context-text-input-rect context)))
                                    (values (core:context-text-input-p context)
                                            (float (aref rect 0) 1d0) (float (aref rect 1) 1d0)
                                            (float (aref rect 2) 1d0) (float (aref rect 3) 1d0))))))
             (object (view:metal-view-object view))
             (window (window:make-window :title "test" :width 200 :height 100)))
        (window:set-content-view window object)
        (click screen :first)
        (objc:msg-send :void object "keyDown:" (:id (ns-key-down "a" 0)))
        (assert-equal "a" (value-of screen :first))
        ;; It came as text from the input method, not as a key.
        (assert-true (typep (first seen) 'core:text-input-event) (first seen))
        ;; Delete is a command, which comes as the key.
        (objc:msg-send :void object "keyDown:" (:id (ns-key-down (string (code-char #x7F)) 51)))
        (assert-equal "" (value-of screen :first))
        ;; With a button that has the keyboard, a key is a key.
        (click screen :done)
        (setf seen '())
        (objc:msg-send :void object "keyDown:" (:id (ns-key-down "b" 11)))
        (assert-true (typep (first seen) 'core:key-event) (first seen))))))

(defun make-only-a-dialog ()
  (lambda ()
    (dialog (:id :code :open t :title "Your code")
      (label "Use 735-921 to sign in." :id :code-text :selectable t)
      (button "Done" :id :done))))

(define-test an-app-that-is-only-a-dialog-shows-it ()
  (let ((screen (show 'make-only-a-dialog)))
    (assert-equal "Use 735-921 to sign in." (text-in screen :code-text))
    (assert-eq :dialog (s:node-role (node-of screen :code)))
    (drag-over screen :code-text 4 10)
    (assert-equal "735-921" (copied screen))))

;;; --- the shape of the pointer ---

(defun make-pointing ()
  (session-let ((typed "") (notes ""))
    (lambda ()
      (column (:gap 10)
        (setf typed (text-field typed :id :field))
        (text-field "off" :id :off :enabled nil)
        (setf notes (text-area notes :id :notes :rows 2))
        (label "Copy me" :id :copyable :selectable t)
        (label "Not me" :id :plain)
        (button "Press" :id :press)
        (canvas 100 40 (lambda (list context width height)
                         (declare (ignore list context width height)))
                :id :sketch :cursor :crosshair)))))

(defun cursor-over (screen id)
  "The shape of the pointer with it over the middle of the control ID."
  (multiple-value-bind (x y width height) (core:lookup-target (screen-app screen) id)
    (pointer screen :move (+ x (/ width 2)) (+ y (/ height 2)))
    (core:context-cursor (screen-context screen))))

(define-test the-pointer-is-a-text-cursor-over-text-and-what-a-canvas-asks-for ()
  (let ((screen (show 'make-pointing)))
    (assert-eq :text (cursor-over screen :field))
    (assert-eq :arrow (cursor-over screen :off))
    (assert-eq :text (cursor-over screen :notes))
    (assert-eq :text (cursor-over screen :copyable))
    (assert-eq :arrow (cursor-over screen :plain))
    (assert-eq :arrow (cursor-over screen :press))
    (assert-eq :crosshair (cursor-over screen :sketch))
    ;; A selection dragged out of a field keeps the text cursor until the button comes up.
    (cursor-over screen :field)
    (multiple-value-bind (x y) (core:lookup-target (screen-app screen) :field)
      (pointer screen :down (+ x 4) (+ y 4) :button 0 :buttons 1))
    (multiple-value-bind (x y width height) (core:lookup-target (screen-app screen) :press)
      (pointer screen :move (+ x (/ width 2)) (+ y (/ height 2)) :buttons 1)
      (assert-eq :text (core:context-cursor (screen-context screen)))
      (pointer screen :up (+ x (/ width 2)) (+ y (/ height 2)) :button 0))
    (assert-eq :arrow (core:context-cursor (screen-context screen)))))

(define-test a-canvas-given-a-shape-that-is-not-a-cursor-says-so ()
  (assert-error 'error
                (show (lambda ()
                        (lambda ()
                          (canvas 10 10 (lambda (&rest arguments) (declare (ignore arguments)))
                                  :id :bad :cursor :hourglass))))))

#+darwin
(define-test the-view-shows-each-cursor-the-system-has ()
  (objc:with-masked-float-traps
    (objc:with-autorelease-pool
      (objc:msg-send :id (objc:objc-class "NSApplication") "sharedApplication")
      (let ((view (view:make-metal-view :width 100 :height 100)))
        (dolist (shape core:+cursors+)
          (assert-true (plusp (view:cursor-object shape)) shape))
        (assert-eql (objc:msg-send :id (objc:objc-class "NSCursor") "IBeamCursor")
                    (view:cursor-object :text))
        ;; The pointer comes in (AppKit asks the view for its cursor), and the frame says :text.
        (objc:msg-send :void (view:metal-view-object view) "cursorUpdate:" (:id 0))
        (view:set-view-cursor view :text)
        (assert-eq :text (view:metal-view-cursor view))
        (assert-eql (objc:msg-send :id (objc:objc-class "NSCursor") "IBeamCursor")
                    (objc:msg-send :id (objc:objc-class "NSCursor") "currentCursor"))
        (view:set-view-cursor view :arrow)
        (assert-eql (objc:msg-send :id (objc:objc-class "NSCursor") "arrowCursor")
                    (objc:msg-send :id (objc:objc-class "NSCursor") "currentCursor"))))))

;;; --- shortcuts and the menu bar ---

(defun make-saving ()
  (session-let ((typed "") (saves 0))
    (lambda ()
      (column (:gap 10)
        (setf typed (text-field typed :id :field))
        (when (shortcut #\s :shortcut)
          (incf saves))
        ;; Taken by the one above: never true.
        (when (shortcut #\s :shortcut)
          (setf saves 100))
        (when (shortcut #\z :shortcut)
          (setf typed "the app's undo"))
        (label (format nil "~d saves" saves) :id :saves)))))

(define-test a-shortcut-is-true-when-its-keys-are-pressed-and-a-field-keeps-its-own ()
  (let ((screen (show 'make-saving)))
    (key screen #\s :shortcut)
    (assert-equal "1 saves" (text-in screen :saves))
    ;; Not with another modifier, nor without Command: typed in the field, an s is a letter.
    (key screen #\s :shortcut :shift)
    (assert-equal "1 saves" (text-in screen :saves))
    (click screen :field)
    (type-text screen "as")
    (assert-equal "1 saves" (text-in screen :saves))
    (assert-equal "as" (value-of screen :field))
    (key screen #\s :shortcut)
    (assert-equal "2 saves" (text-in screen :saves))
    ;; Command-Z is the field's, which has the keyboard and is described first.
    (key screen #\z :shortcut)
    (assert-equal "" (value-of screen :field))))

#+darwin
(define-test the-edit-menu-gives-the-app-the-keys-of-its-commands ()
  (objc:with-masked-float-traps
    (objc:with-autorelease-pool
      (let* ((app (objc:msg-send :id (objc:objc-class "NSApplication") "sharedApplication"))
             (keys '())
             (view (view:make-metal-view
                    :width 100 :height 100
                    :event-handler (lambda (event)
                                     (when (typep event 'core:key-event)
                                       (push (list (core:key-event-logical-key event)
                                                   (core:key-event-modifiers event))
                                             keys))))))
        (let ((almighty-bolt/platform/macos/app::*ends-process* nil))
          (almighty-bolt/platform/macos/app::install-menu app))
        (flet ((item (menu title)
                 (let ((menu (objc:msg-send :id (objc:msg-send :id (objc:msg-send :id app "mainMenu")
                                                               "itemWithTitle:"
                                                               (:id (objc:ns-string menu)))
                                            "submenu")))
                   (objc:msg-send :id menu "itemWithTitle:" (:id (objc:ns-string title))))))
          ;; Each command of the Edit menu, sent to the view as the menu sends it, is its key.
          (loop :for (title action character modifiers)
                  :in `(("Undo" "undo:" #\z ,core:+modifier-super+)
                        ("Redo" "redo:" #\z ,(logior core:+modifier-super+ core:+modifier-shift+))
                        ("Cut" "cut:" #\x ,core:+modifier-super+)
                        ("Copy" "copy:" #\c ,core:+modifier-super+)
                        ("Paste" "paste:" #\v ,core:+modifier-super+)
                        ("Delete" "delete:" #\Backspace 0)
                        ("Select All" "selectAll:" #\a ,core:+modifier-super+))
                :do (let ((item (item "Edit" title)))
                      (assert-true (plusp item) title)
                      (assert-eql (objc:register-selector action) (objc:msg-send :ulong item "action")
                                  title)
                      (objc:msg-send :void (view:metal-view-object view) action (:id 0))
                      (assert-equal (list character modifiers) (first keys) title)))
          ;; Redo is Command-Shift-Z, not Undo's key again.
          (assert-eql (logior (ash 1 20) (ash 1 17))
                      (objc:msg-send :ulong (item "Edit" "Redo") "keyEquivalentModifierMask"))
          ;; Quit asks the application to end, which in a Lisp that a person works in it does not:
          ;; it closes the windows instead (the smoke check sees them close), and the Lisp stays.
          (assert-eql (objc:register-selector "terminate:")
                      (objc:msg-send :ulong (item "Application" "Quit") "action"))
          (let ((delegate (objc:msg-send :id (objc:msg-send
                                              :id almighty-bolt/platform/macos/app::*app-delegate-class*
                                              "alloc")
                                         "init")))
            (let ((almighty-bolt/platform/macos/app::*ends-process* nil))
              (assert-eql 0 (objc:msg-send :ulong delegate "applicationShouldTerminate:" (:id app))))
            (let ((almighty-bolt/platform/macos/app::*ends-process* t))
              (assert-eql 1 (objc:msg-send :ulong delegate "applicationShouldTerminate:" (:id app)))))
          (assert-true (plusp (item "Window" "Minimize"))))))))

;;; --- an id used in two containers ---
;;;
;;; Ids need be unique only within a container, so two panels can each have a label :title and a
;;; field labelled by it. Each field is named by the label in its own panel, and the machine
;;; interface tells the two apart by the container they are in.

(defun make-two-searches ()
  (session-let ((texts (list :hebrew "" :gregorian "")))
    (lambda ()
      (row (:id :searches :gap 8)
        (dolist (calendar '(:hebrew :gregorian))
          (panel (:id calendar :all 4)
            (column (:gap 4)
              (label (if (eq calendar :hebrew) "Hebrew date" "Gregorian date") :id :title)
              (multiple-value-bind (text changed)
                  (text-field (getf texts calendar) :id :field :labelled-by :title :width 80)
                (when changed (setf (getf texts calendar) text)))
              (button "Show" :id :show))))))))

(define-test each-field-is-named-by-the-label-in-its-own-container ()
  (let* ((screen (show 'make-two-searches))
         (fields (s:find-nodes (m:see (screen-session screen)) :role :text-field)))
    (assert-equal '("Hebrew date" "Gregorian date") (mapcar #'s:node-name fields))))

(define-test within-says-which-container-a-thing-with-a-shared-id-is-in ()
  (let* ((screen (show 'make-two-searches))
         (session (screen-session screen)))
    (let ((message (handler-case (progn (m:find-node session :id :show) nil)
                     (m:ambiguous-node (condition) (princ-to-string condition)))))
      (assert-true (search ":within" message) message))
    (let ((gregorian (m:find-node session :id :show :within :gregorian))
          (hebrew (m:find-node session :id :show :within :hebrew)))
      (assert-true (> (first (s:node-bounds gregorian)) (first (s:node-bounds hebrew)))))
    (m:set-value session "7 Nov" :id :field :within :gregorian)
    (assert-equal "7 Nov" (s:node-value (m:find-node session :id :field :within :gregorian)))
    (assert-equal "" (s:node-value (m:find-node session :id :field :within :hebrew)))))

;;; --- a panel with a colour of its own ---

(defun make-clear-panel ()
  (session-let ((clear nil))
    (lambda ()
      (column (:gap 8)
        ;; A shortcut and not a button, so that the panel's colour is all that changes.
        (when (shortcut #\k :shortcut) (setf clear t))
        (label "Command-K clears it" :id :how)
        (panel (:id :pane :all 20 :color (and clear (pack-color 0 0 0 0)))
          (label "x" :id :inside))))))

(define-test a-panel-whose-colour-is-transparent-draws-no-background ()
  (let ((screen (show 'make-clear-panel)))
    (multiple-value-bind (x y) (core:lookup-target (screen-app screen) :pane)
      ;; Without a colour, the theme's panel colour.
      (assert-eql (theme:theme-panel (theme:find-theme :dark)) (color-at screen (+ x 4) (+ y 4)))
      ;; Black with nothing of it showing, and not the theme's colour again, from the frame it is
      ;; given.
      (core:handle-event (screen-app screen)
                         (core:make-key-event :timestamp 0 :kind :down :logical-key #\k
                                              :modifiers core:+modifier-shortcut+))
      (draw screen)
      (assert-eql 0 (color-at screen (+ x 4) (+ y 4))))))

;;; --- a spacer ---

(defun make-toolbar ()
  (lambda ()
    (column (:gap 8)
      (row (:id :bar :fill t)
        (button "Left" :id :left)
        (spacer)
        (button "Right" :id :right))
      (row (:id :shares :fill t)
        (label "a" :id :a)
        (spacer)
        (label "b" :id :b)
        (spacer :flex 2)
        (label "c" :id :c)))))

(define-test a-spacer-takes-the-free-room-and-is-not-in-the-tree ()
  (let* ((screen (show 'make-toolbar))
         (tree (m:see (screen-session screen))))
    (destructuring-bind (x y width height) (s:node-bounds (first (s:find-nodes tree :id :right)))
      (declare (ignore y height))
      ;; The button after the spacer is at the right edge of the window.
      (assert-true (< (abs (- 360 (+ x width))) 0.5) (list x width)))
    ;; The spacers say nothing: the rows hold only what was put in them besides.
    (assert-equal '(:left :right)
                  (mapcar #'s:node-id (s:node-children (first (s:find-nodes tree :id :bar)))))
    ;; A spacer of flex 2 takes twice what one of flex 1 takes.
    (flet ((left-of (id) (first (s:node-bounds (first (s:find-nodes tree :id id)))))
           (right-of (id) (destructuring-bind (x y w h) (s:node-bounds (first (s:find-nodes tree :id id)))
                            (declare (ignore y h))
                            (+ x w))))
      (let ((one (- (left-of :b) (right-of :a)))
            (two (- (left-of :c) (right-of :b))))
        (assert-true (< (abs (- two (* 2 one))) 1) (list one two))))))

;;; --- a list that shows what is chosen ---

(defun make-long-pick ()
  (session-let ((chosen 40))
    (lambda ()
      (column (:gap 8)
        (when (button "Five" :id :five) (setf chosen 5))
        (multiple-value-bind (index changed)
            (list-box (loop :for i :below 60 :collect (format nil "Item ~d" i)) chosen
                      :id :items :rows 8)
          (when changed (setf chosen index)))))))

(define-test a-list-shows-the-row-the-app-chose-and-leaves-the-wheel-alone ()
  (let* ((screen (show 'make-long-pick))
         (session (screen-session screen)))
    (flet ((first-visible () (s:node-property (node-of screen :items) :first-visible)))
      ;; On its first frame, the chosen row shows.
      (assert-true (<= (first-visible) 40 (+ (first-visible) 7)) (first-visible))
      ;; The wheel moves it away, and while the choice is the same it stays where it was moved.
      (m:scroll session :id :items :dy 20)
      (let ((moved (first-visible)))
        (assert-true (< moved 33) moved)
        (draw screen)
        (assert-eql moved (first-visible)))
      ;; A row the app chooses is brought into view.
      (m:scroll session :id :items :dy -100)
      (click screen :five)
      (assert-true (<= (first-visible) 5 (+ (first-visible) 7)) (first-visible)))))

;;; --- containers given a size ---

(defun make-sized ()
  (session-let ((taller nil))
    (lambda ()
      (column (:gap 8)
        ;; A shortcut, so that the panel's height is all that changes.
        (when (shortcut #\t :shortcut) (setf taller t))
        (column (:id :least :min-height 60)
          (label "x" :id :x))
        (column (:id :narrow :max-width 120)
          (paragraph "A paragraph of words that goes on well past a hundred and twenty points"
                     :id :words))
        (panel (:id :fixed :height (if taller 90 40) :all 4)
          (column ()
            (dotimes (i 6)
              (label (format nil "Line ~d" i) :id i))))))))

(defun clip-of (screen x y)
  "The clip rectangle on SCREEN's display list that starts at X, Y, as a list, or NIL."
  (let ((list (screen-list screen)))
    (dotimes (index (core:display-list-count list))
      (when (and (= (core:display-list-kind list index) core:+command-clip+)
                 (= x (core:display-list-x list index)) (= y (core:display-list-y list index)))
        (return (list (core:display-list-width list index) (core:display-list-height list index)))))))

(define-test a-container-takes-the-size-it-is-given ()
  (let ((screen (show 'make-sized)))
    ;; At least 60 tall, though a label is less.
    (assert-eql 60f0 (fourth (bounds-of screen :least)))
    ;; No wider than 120, and the paragraph in it is broken to that width.
    (assert-true (<= (third (bounds-of screen :narrow)) 120) (bounds-of screen :narrow))
    (assert-true (<= (third (bounds-of screen :words)) 120) (bounds-of screen :words))
    (assert-true (> (fourth (bounds-of screen :words)) (* 2 (fourth (bounds-of screen :x)))))
    ;; Exactly 40 tall, with six lines in it that are taller than that: they are cut off at its
    ;; edges.
    (destructuring-bind (x y width height) (bounds-of screen :fixed)
      (assert-eql 40f0 height)
      (assert-equal (list width height) (clip-of screen x y)))
    ;; Given another height, it is that height from the next frame.
    (core:handle-event (screen-app screen)
                       (core:make-key-event :timestamp 0 :kind :down :logical-key #\t
                                            :modifiers core:+modifier-shortcut+))
    (draw screen)
    (assert-eql 90f0 (fourth (bounds-of screen :fixed)))))

;;; --- a grid ---

(defun make-month ()
  (session-let ((uniform t))
    (lambda ()
      (column (:gap 8)
        (when (shortcut #\u :shortcut) (setf uniform nil))
        (grid (:id :month :columns 3 :gap 4 :row-heights (if uniform :uniform :auto) :width 300)
          (dotimes (i 6)
            (panel (:id i :all 2)
              (column ()
                (label "x" :id :a)
                ;; The fifth cell, in the second row, is taller than the others.
                (when (= i 4)
                  (label "y" :id :b)
                  (label "z" :id :c))))))
        (grid (:id :shares :columns 2 :column-widths '(1 2) :gap 4 :width 304)
          (label "a" :id :one)
          (label "b" :id :two))))))

(define-test a-grid-lines-its-cells-up-in-columns-and-rows ()
  (let* ((screen (show 'make-month))
         (session (screen-session screen)))
    (flet ((cell (i) (m:find-node session :id i :within :month)))
      ;; Equal columns, each a third of what is left of 300 after the gaps.
      (dotimes (i 6)
        (assert-true (< (abs (- (third (s:node-bounds (cell i))) (/ 292 3))) 0.5) i))
      ;; Uniform rows: every cell is as tall as the tallest.
      (let ((tallest (fourth (s:node-bounds (cell 4)))))
        (dotimes (i 6)
          (assert-eql tallest (fourth (s:node-bounds (cell i))) i)))
      ;; Each cell says where it is.
      (assert-eq :grid (s:node-role (m:find-node session :id :month)))
      (assert-eql 1 (s:node-property (cell 4) :row))
      (assert-eql 1 (s:node-property (cell 4) :column))
      (assert-eql 0 (s:node-property (cell 2) :row))
      (assert-eql 2 (s:node-property (cell 2) :column))
      ;; Rows of their own heights, from the next frame: the first row is shorter than the second,
      ;; and the cells of a row are still one height.
      (core:handle-event (screen-app screen)
                         (core:make-key-event :timestamp 0 :kind :down :logical-key #\u
                                              :modifiers core:+modifier-shortcut+))
      (draw screen)
      (assert-true (< (fourth (s:node-bounds (cell 0))) (fourth (s:node-bounds (cell 4)))))
      (assert-eql (fourth (s:node-bounds (cell 3))) (fourth (s:node-bounds (cell 4))))
      ;; Shares of the width: one column twice the other.
      (let ((one (third (s:node-bounds (m:find-node session :id :one))))
            (two (third (s:node-bounds (m:find-node session :id :two)))))
        (assert-true (< (abs (- two (* 2 one))) 0.5) (list one two))))))

;;; --- a container that is pressed ---

(defun make-days ()
  (session-let ((opened nil) (on nil) (inner 0))
    (lambda ()
      (column (:gap 8)
        (when (pressable (:id :day :all 6)
                (label "27" :id :number)
                (label "7 Nov" :id :date)
                (paragraph "Seder 30" :id :reading))
          (setf opened t))
        (label (if opened "Opened" "Closed") :id :opened)
        (when (pressable (:id :toggle :selected on :look :button :name "Candles" :all 6)
                (label "Show the times" :id :words)
                (when (button "Inner" :id :inner) (incf inner)))
          (setf on (not on)))
        (label (princ-to-string inner) :id :inner-count)))))

(defun glyph-colors-in (screen id)
  "The colours of the characters drawn inside the control ID."
  (multiple-value-bind (left top width height) (core:lookup-target (screen-app screen) id)
    (let ((list (screen-list screen)))
      (remove-duplicates
       (loop :for index :below (core:display-list-count list)
             :when (and (= (core:display-list-kind list index) core:+command-glyph+)
                        (<= left (core:display-list-x list index) (+ left width -1))
                        (<= top (core:display-list-y list index) (+ top height -1)))
               :collect (core:display-list-color list index))))))

(define-test a-press-on-what-is-in-a-pressable-presses-it ()
  (let ((screen (show 'make-days)))
    ;; Over the date, a label inside it, and not over the pressable's own padding.
    (click screen :date)
    (assert-equal "Opened" (text-in screen :opened))))

(define-test a-pressable-is-one-button-named-by-its-words ()
  (let* ((screen (show 'make-days))
         (session (screen-session screen))
         (day (m:find-node session :id :day))
         (toggle (m:find-node session :id :toggle)))
    (assert-eq :button (s:node-role day))
    (assert-equal "27, 7 Nov, Seder 30" (s:node-name day))
    ;; Its labels are its name, and not things of their own.
    (assert-eq nil (s:node-children day))
    ;; A toggle, named as it was told, holding the button inside it.
    (assert-eq :toggle-button (s:node-role toggle))
    (assert-equal "Candles" (s:node-name toggle))
    (assert-eq nil (s:node-property toggle :selected))
    (assert-equal '(:inner) (mapcar #'s:node-id (s:node-children toggle)))
    ;; Pressed on its words: at its middle is the button inside it, which takes that press.
    (click screen :words)
    (assert-true (s:node-property (m:find-node session :id :toggle) :selected))
    ;; On, it is drawn in the selected row's colour, though it looks like a button.
    (multiple-value-bind (x y) (core:lookup-target (screen-app screen) :toggle)
      (assert-eql (theme:theme-row-selected (theme:find-theme :dark))
                  (color-at screen (+ x 2) (+ y 2))))))

(define-test a-button-inside-a-pressable-takes-its-own-press ()
  (let ((screen (show 'make-days)))
    (click screen :inner)
    (assert-equal "1" (text-in screen :inner-count))
    (assert-eq nil (s:node-property (node-of screen :toggle) :selected))))

(define-test the-keyboard-presses-a-pressable ()
  (let* ((screen (show 'make-days))
         (session (screen-session screen)))
    (m:press-key session :tab)
    (assert-true (s:node-property (node-of screen :day) :focused))
    (m:press-key session :space)
    (assert-equal "Opened" (text-in screen :opened))))

(define-test a-pressable-answers-the-pointer-and-looks-like-a-button-when-asked ()
  (let* ((screen (show 'make-days))
         (theme (theme:find-theme :dark)))
    (multiple-value-bind (x y) (core:lookup-target (screen-app screen) :day)
      (assert-eql (theme:theme-panel theme) (color-at screen (+ x 2) (+ y 2)))
      (pointer screen :move (+ x 2) (+ y 2))
      (assert-false (eql (theme:theme-panel theme) (color-at screen (+ x 2) (+ y 2)))))
    ;; The look of a button: its colour, and the words in it in the button's text colour.
    (multiple-value-bind (x y) (core:lookup-target (screen-app screen) :toggle)
      (assert-eql (theme:theme-button theme) (color-at screen (+ x 2) (+ y 2))))
    (assert-equal (list (theme:theme-button-text theme)) (glyph-colors-in screen :words))
    (assert-equal (list (theme:theme-text theme)) (glyph-colors-in screen :date))))

;;; --- colours that follow the theme ---

(defun make-tinted ()
  (lambda ()
    (column (:gap 8)
      (panel (:id :dark-tint :all 10 :color '(:accent :alpha 0.25))
        (label "a" :id :a))
      (with-theme (:light)
        (panel (:id :light-tint :all 10 :color '(:accent :alpha 0.25))
          (label "b" :id :b :color :dim-text)))
      (panel (:id :mixed :all 10 :color '(:mix :accent :background 0.5))
        (label "c" :id :c :color "#ff0000")))))

(define-test a-colour-named-by-the-theme-is-the-theme-it-is-drawn-in ()
  (let ((screen (show 'make-tinted))
        (dark (theme:find-theme :dark))
        (light (theme:find-theme :light)))
    (flet ((corner (id)
             (multiple-value-bind (x y) (core:lookup-target (screen-app screen) id)
               (color-at screen (+ x 3) (+ y 3)))))
      (assert-eql (dpb 64 (byte 8 0) (theme:theme-accent dark)) (corner :dark-tint))
      (assert-eql (dpb 64 (byte 8 0) (theme:theme-accent light)) (corner :light-tint))
      (assert-false (eql (corner :dark-tint) (corner :light-tint)))
      (assert-eql (theme:mix-colors (theme:theme-accent dark) (theme:theme-background dark) 0.5)
                  (corner :mixed)))
    (assert-equal (list (theme:theme-dim-text light)) (glyph-colors-in screen :b))
    (assert-equal (list (theme:parse-color "#ff0000")) (glyph-colors-in screen :c))))

;;; --- a menu longer than the window ---

(defparameter +trees+
  (loop :for i :below 60
        :collect (format nil "~a ~2,'0d" (aref #("Ash" "Birch" "Cedar" "Elm" "Fir" "Oak") (floor i 10)) i)))

(defun make-trees ()
  (session-let ((chosen 0) (few 0))
    (lambda ()
      (column (:gap 4)
        (multiple-value-bind (index changed) (dropdown +trees+ chosen :id :tree)
          (when changed (setf chosen index)))
        (label (nth chosen +trees+) :id :tree-chosen)
        (multiple-value-bind (index changed) (dropdown +trees+ few :id :few :max-rows 5)
          (when changed (setf few index)))))))

(defun menu-rows-of (session)
  (mapcar #'s:node-name (s:find-nodes (m:see session) :role :menu-item)))

(define-test a-long-menu-shows-what-fits-and-the-keys-and-wheel-move-it ()
  (let* ((screen (show 'make-trees))
         (session (screen-session screen)))
    (m:click session :id :tree)
    (let ((rows (menu-rows-of session))
          (menu (first (s:find-nodes (m:see session) :role :menu))))
      ;; Some of the sixty, the first among them, in a menu inside the window.
      (assert-true (< 3 (length rows) 60) (length rows))
      (assert-equal "Ash 00" (first rows))
      (assert-true (<= (+ (second (s:node-bounds menu)) (fourth (s:node-bounds menu))) 320)
                   (s:node-bounds menu))
      ;; The wheel moves the rows.
      (m:scroll session :role :menu :dy -5)
      (assert-false (equal "Ash 00" (first (menu-rows-of session)))))
    ;; Down thirty times: the highlighted row is in view, and Return chooses it.
    (dotimes (i 30) (m:press-key session :down))
    (assert-true (member "Elm 30" (menu-rows-of session) :test #'equal) (menu-rows-of session))
    (m:press-key session :return)
    (assert-equal "Elm 30" (text-in screen :tree-chosen))
    ;; Letters typed go to the first row that begins with them.
    (m:click session :id :tree)
    (m:press-key session #\o)
    (m:press-key session #\a)
    (m:press-key session :return)
    (assert-equal "Oak 50" (text-in screen :tree-chosen))))

(define-test a-menu-shows-no-more-rows-than-it-is-told-and-an-agent-reaches-any ()
  (let* ((screen (show 'make-trees))
         (session (screen-session screen)))
    (m:click session :id :few)
    (assert-eql 5 (length (menu-rows-of session)))
    (m:press-key session :escape)
    (m:set-value session "Fir 45" :id :tree)
    (assert-equal "Fir 45" (text-in screen :tree-chosen))
    (m:set-value session "Birch 12" :id :tree)
    (assert-equal "Birch 12" (text-in screen :tree-chosen))))

;;; --- a segmented choice ---

(defun make-views ()
  (session-let ((view 0))
    (lambda ()
      (column (:gap 8)
        (multiple-value-bind (index changed)
            (choice '("Readings" "Calendar") view :id :view :style :segmented)
          (when changed (setf view index)))
        (label (nth view '("Readings" "Calendar")) :id :view-shown)))))

(define-test a-segmented-choice-is-joined-segments-and-chooses-as-a-choice-does ()
  (let* ((screen (show 'make-views))
         (session (screen-session screen))
         (theme (theme:find-theme :dark))
         (node (node-of screen :view)))
    (assert-eq :radio-group (s:node-role node))
    (assert-eq :segmented (s:node-property node :style))
    ;; Joined: the second segment begins where the first ends.
    (destructuring-bind (first second) (s:node-property node :option-bounds)
      (assert-true (< (abs (- (second first) (second second))) 0.5))
      (assert-true (< (abs (- (+ (first first) (third first)) (first second))) 0.5) (list first second))
      ;; A press on the second chooses it, and it is filled, its words in the button's colour.
      (pointer screen :move (+ (first second) 10) (+ (second second) 10))
      (pointer screen :down (+ (first second) 10) (+ (second second) 10) :button 0 :buttons 1)
      (pointer screen :up (+ (first second) 10) (+ (second second) 10) :button 0)
      (assert-equal "Calendar" (text-in screen :view-shown))
      (assert-eql (theme:theme-row-selected theme)
                  (color-at screen (+ (first second) 10) (+ (second second) 10))))
    (m:set-value session "Readings" :id :view)
    (assert-equal "Readings" (text-in screen :view-shown))))

;;; --- a tab bar ---

(defun make-tabbed ()
  (session-let ((page 0))
    (lambda ()
      (column (:gap 8)
        (multiple-value-bind (index changed) (tabs '("Design" "Wire" "Theme") page :id :pages)
          (when changed (setf page index)))
        (label (nth page '("Designing" "Wiring" "Theming")) :id :page-shown)))))

(define-test a-tab-bar-chooses-the-page-shown-and-marks-the-tab-chosen ()
  (let* ((screen (show 'make-tabbed))
         (session (screen-session screen))
         (theme (theme:find-theme :dark))
         (node (node-of screen :pages)))
    (assert-eq :radio-group (s:node-role node))
    (assert-eq :tabs (s:node-property node :style))
    (destructuring-bind (design wire theme-tab) (s:node-property node :option-bounds)
      (declare (ignore theme-tab))
      (flet ((under (bounds)
               ;; Under the middle of a tab's words, where the chosen one is marked.
               (color-at screen (+ (first bounds) (/ (third bounds) 2))
                         (+ (second bounds) (fourth bounds) -2))))
        (assert-eql (theme:theme-row-selected theme) (under design))
        (assert-false (eql (theme:theme-row-selected theme) (under wire)))
        ;; A press on the second chooses it, and the mark goes with it.
        (let ((x (+ (first wire) 10)) (y (+ (second wire) 6)))
          (pointer screen :move x y)
          (pointer screen :down x y :button 0 :buttons 1)
          (pointer screen :up x y :button 0))
        (draw screen)
        (assert-equal "Wiring" (text-in screen :page-shown))
        (assert-eql (theme:theme-row-selected theme) (under wire))
        (assert-false (eql (theme:theme-row-selected theme) (under design)))))
    ;; Tab gives it the keyboard (a press does not, as on a Mac), and Right goes to the next tab.
    (key screen #\Tab)
    (key screen core:+key-right+)
    (assert-equal "Theming" (text-in screen :page-shown))
    (m:set-value session "Design" :id :pages)
    (assert-equal "Designing" (text-in screen :page-shown))))

;;; --- a tree view ---

(defparameter +garden+ '(("Fruit" ("Apple") ("Pear")) ("Veg" ("Leek")))
  "Items of a tree: each its name and its children.")

(defun garden-key (item)
  (intern (string-upcase (first item)) :keyword))

(defun make-garden ()
  (session-let ((picked nil))
    (lambda ()
      (column (:id :page :gap 8 :cross-align :stretch)
        (multiple-value-bind (key changed)
            (tree +garden+ :id :garden :children #'rest :label #'first :key #'garden-key
                                :selected picked)
          (when changed (setf picked key)))
        (label (format nil "~(~a~)" picked) :id :picked)))))

(define-test a-tree-selects-opens-and-closes-by-the-pointer-and-the-arrows ()
  (let ((screen (show 'make-garden)))
    (flet ((shown-p (id) (and (core:lookup-target (screen-app screen) id) t))
           ;; Where a row's words begin: the row is as wide as the tree.
           (left-of (id) (first (s:node-bounds (first (s:node-children (node-of screen id))))))
           (press-at (x y)
             (pointer screen :move x y)
             (pointer screen :down x y :button 0 :buttons 1)
             (pointer screen :up x y :button 0)
             (draw screen))
           (picked () (text-in screen :picked)))
      ;; Everything is open until it is closed, each level further in.
      (assert-true (every #'shown-p '(:fruit :apple :pear :veg :leek)))
      (assert-eql 16 (round (- (left-of :apple) (left-of :fruit))))
      (assert-eq :outline (s:node-role (node-of screen :garden)))
      (assert-eq :row (s:node-role (node-of screen :leek)))
      (assert-eql 1 (s:node-property (node-of screen :leek) :level))
      ;; A press on a row's words selects it.
      (destructuring-bind (x y w h) (bounds-of screen :apple)
        (press-at (+ x (/ w 2)) (+ y (/ h 2))))
      (assert-equal "apple" (picked))
      (assert-true (s:node-property (node-of screen :apple) :selected))
      ;; A press on the mark before an item opens or closes it, and selects it.
      (destructuring-bind (x y w h) (bounds-of screen :fruit)
        (declare (ignore w))
        (press-at (+ x 12) (+ y (/ h 2))))
      (assert-equal "fruit" (picked))
      (assert-false (shown-p :apple))
      (assert-false (s:node-property (node-of screen :fruit) :expanded))
      ;; The press gave the tree the keyboard: Down, then Right into what is open, Left out of it,
      ;; Left again closes it, and Right opens it.
      (key screen core:+key-down+)
      (assert-equal "veg" (picked))
      (key screen core:+key-right+)
      (assert-equal "leek" (picked))
      (key screen core:+key-left+)
      (assert-equal "veg" (picked))
      (key screen core:+key-left+)
      (assert-false (shown-p :leek))
      (key screen core:+key-right+)
      (assert-true (shown-p :leek))
      (assert-equal "veg" (picked)))))

;;; --- the weight of text ---

(defun make-weighted ()
  (session-let ((bold nil))
    (lambda ()
      (column (:gap 8)
        (when (shortcut #\b :shortcut) (setf bold t))
        (label "Time" :id :time :weight :bold)
        (label "Time" :id :plain-time)
        (column (:id :narrow :max-width 90)
          ;; 22 characters: two lines of 11 at 8 points, three of 10 at 9 points in bold.
          (paragraph "Havdalah at nightfall." :id :note :weight (if bold :bold :regular)))))))

(define-test bold-text-is-drawn-in-the-bold-font-and-laid-out-again ()
  (let ((screen (show 'make-weighted)))
    ;; The fake context draws bold characters a point wider.
    (assert-eql 36f0 (third (bounds-of screen :time)))
    (assert-eql 32f0 (third (bounds-of screen :plain-time)))
    (let ((regular (fourth (bounds-of screen :note))))
      (core:handle-event (screen-app screen)
                         (core:make-key-event :timestamp 0 :kind :down :logical-key #\b
                                              :modifiers core:+modifier-shortcut+))
      (draw screen)
      ;; Broken again in the bold font: a line more.
      (assert-eql (* 1.5 regular) (fourth (bounds-of screen :note))))))

;;; --- an edge round a panel ---

(defun make-outlined ()
  (session-let ((marked nil))
    (lambda ()
      (column (:gap 8)
        (when (shortcut #\m :shortcut) (setf marked t))
        (panel (:id :today :all 6 :border-color (if marked :text :accent) :border-width 2)
          (label "Today" :id :today-label))))))

(defun strokes-at (screen x y)
  "The (width colour) of each stroke on SCREEN's display list that starts at X, Y."
  (let ((list (screen-list screen)))
    (loop :for index :below (core:display-list-count list)
          :for width = (core:stroke-width-of (core:display-list-kind list index))
          :when (and width (= x (core:display-list-x list index))
                     (= y (core:display-list-y list index)))
            :collect (list width (core:display-list-color list index)))))

(define-test a-panel-can-have-an-edge-of-its-own ()
  (let ((screen (show 'make-outlined))
        (theme (theme:find-theme :dark)))
    (multiple-value-bind (x y) (core:lookup-target (screen-app screen) :today)
      (assert-equal (list (list 2f0 (theme:theme-accent theme))) (strokes-at screen x y))
      ;; Its colour changed, and nothing else: drawn again in the new one.
      (core:handle-event (screen-app screen)
                         (core:make-key-event :timestamp 0 :kind :down :logical-key #\m
                                              :modifiers core:+modifier-shortcut+))
      (draw screen)
      (assert-equal (list (list 2f0 (theme:theme-text theme))) (strokes-at screen x y)))))

(defun make-days-in-a-scroll ()
  (lambda ()
    (padding (:all 20)
      (scroll (:id :days :height 100)
        (dotimes (i 5)
          (pressable (:id i :all 6)
            (label (format nil "Day ~d" i) :id :day)))))))

(define-test the-ring-of-a-pressable-with-the-keyboard-shows-past-the-edge-of-a-scroll ()
  (let* ((screen (show 'make-days-in-a-scroll))
         (session (screen-session screen))
         (ring (theme:theme-ring (theme:find-theme :dark))))
    (m:press-key session :tab)
    (assert-true (s:node-property (m:find-node session :id 0) :focused))
    ;; The first day is at the top of the scroll's window; its ring reaches above it.
    (multiple-value-bind (x y) (core:lookup-target (screen-app screen) :days)
      (assert-eql ring (color-at screen (+ x 20) (- y 1))))))

;;; --- a view inside a view ---

(define-view t-card
  (:row :card (:gap 4)
   (:label :who (:text "Card"))))

(define-view t-cards
  (:column :cards (:gap 4)
   (:view :first (:name t-card))
   (:view :second (:name t-card))
   (:view :loop (:name t-cards))
   (:view :missing (:name t-nowhere))))

(defun make-cards ()
  (lambda () (view t-cards)))

(define-test a-view-is-drawn-inside-another-and-one-inside-itself-says-so ()
  (let* ((screen (show 'make-cards))
         (session (screen-session screen)))
    ;; Twice, each with its own id outermost.
    (assert-equal "Card" (s:node-name (m:find-node session :id :who :within :first)))
    (assert-equal "Card" (s:node-name (m:find-node session :id :who :within :second)))
    ;; Inside itself, and not defined: said, in its place.
    (assert-true (search "inside itself" (text-in screen :loop)))
    (assert-true (search "No view is called" (text-in screen :missing)))))

;;; --- one thing at the top ---

(defun make-two-at-the-top ()
  (lambda ()
    (label "First" :id :first-words)
    (label "Second" :id :second-words)))

(define-test two-things-at-the-top-are-an-error-even-with-ids-of-their-own ()
  ;; The second took the first one's place, and the first was not seen, with nothing said.
  (let ((condition (handler-case (progn (show 'make-two-at-the-top) nil)
                     (duplicate-id (condition) condition))))
    (assert-true condition)
    (assert-true (search "Put them in a container" (princ-to-string condition)))))

;;; --- docked panes ---

(defun make-docked ()
  (session-let ((layout '(:split :horizontal 150 (:tabs :alpha :alpha :beta) (:tabs :gamma :gamma))))
    (lambda ()
      (column (:id :page :fill t :cross-align :stretch)
        (setf layout
              (dock (:id :panes :layout layout :flex 1)
                (:alpha "Alpha"
                 (tree +garden+ :id :garden :children #'rest :label #'first :key #'garden-key))
                (:beta "Beta" (label "In beta" :id :beta-words))
                (:gamma "Gamma" (label "In gamma" :id :gamma-words))))
        (label (format nil "~(~s~)" layout) :id :layout)))))

(define-test the-chosen-tab-of-a-dock-has-its-title-in-the-colour-of-words-on-its-fill ()
  ;; As a chosen row of a list has: on the fill of what is chosen, words in the button's text colour,
  ;; which a theme makes readable on it (a theme whose chosen fill is its text colour has nothing
  ;; else to read them by).
  (let ((screen (show 'make-docked))
        (theme (find-theme :dark)))
    (assert-eql (theme-setting theme :button-text) (color-of-character screen :alpha #\A))
    (assert-eql (theme-setting theme :text) (color-of-character screen :beta #\B))))

(define-test a-pane-dragged-by-its-tab-goes-in-a-group-or-splits-one-and-keeps-what-it-holds ()
  (let ((screen (show 'make-docked)))
    (labels ((shown-p (id) (and (core:lookup-target (screen-app screen) id) t))
             (middle (id)
               (destructuring-bind (x y w h) (bounds-of screen id)
                 (values (+ x (/ w 2)) (+ y (/ h 2)))))
             (press-at (x y)
               (pointer screen :move x y)
               (pointer screen :down x y :button 0 :buttons 1)
               (pointer screen :up x y :button 0)
               (draw screen))
             (drag (from x1 y1)
               (multiple-value-bind (x0 y0) (middle from)
                 (pointer screen :move x0 y0)
                 (pointer screen :down x0 y0 :button 0 :buttons 1)
                 (pointer screen :move (+ x0 10) (+ y0 10) :buttons 1)
                 (pointer screen :move x1 y1 :buttons 1)
                 (pointer screen :move x1 y1 :buttons 1)
                 (pointer screen :up x1 y1 :button 0)
                 (dotimes (i 3) (draw screen))))
             (layout () (s:node-name (node-of screen :layout))))
      ;; A tab shows its pane.
      (assert-true (shown-p :garden))
      (multiple-value-call #'press-at (middle :beta))
      (assert-true (shown-p :beta-words))
      (assert-false (shown-p :garden))
      (multiple-value-call #'press-at (middle :alpha))
      ;; Something closed in the tree, which must stay closed when its pane moves.
      (destructuring-bind (x y w h) (bounds-of screen :fruit)
        (declare (ignore w))
        (press-at (+ x 12) (+ y (/ h 2))))
      (assert-false (shown-p :apple))
      ;; Alpha let go of on Gamma's tabs: it is in Gamma's group, and shown.
      (multiple-value-bind (x y) (middle :gamma)
        (drag :alpha (+ x 30) y))
      (assert-true (search "(:tabs :alpha :gamma :alpha)" (layout)) (layout))
      (assert-true (shown-p :fruit))
      (assert-false (shown-p :apple))
      ;; Beta, alone in its group, let go of in the middle of the other: its group and the divider
      ;; go.
      (multiple-value-bind (x y) (middle :fruit)
        (drag :beta x (+ y 100)))
      (assert-equal "(:tabs :beta :gamma :alpha :beta)" (layout))
      ;; Gamma let go of near the bottom edge: the group is split, one over the other.
      (drag :gamma 180 300)
      (assert-equal "(:split :vertical 153.0 (:tabs :beta :alpha :beta) (:tabs :gamma :gamma))"
                    (layout)))))

(define-test a-pane-is-moved-by-its-tab-s-menu-and-by-the-keyboard ()
  (let* ((screen (show 'make-docked))
         (session (screen-session screen)))
    (flet ((layout () (s:node-name (node-of screen :layout)))
           (items ()
             (mapcar #'s:node-name
                     (s:find-nodes (core:accessibility-tree (screen-app screen))
                                   :role :menu-item))))
      ;; Beta shares its group, and there is another: its tab's menu has all six.
      (assert-true (s:node-property (node-of screen :beta) :menu))
      (assert-false (s:node-property (node-of screen :gamma-words) :menu))
      (m:secondary-click session :id :beta)
      (assert-equal '("Move to Next Group" "Move to Previous Group" "Split Left" "Split Right"
                      "Split Up" "Split Down")
                    (items))
      (m:click session :role :menu-item :name "Move to Next Group")
      (assert-true (search "(:tabs :alpha :alpha) (:tabs :beta :gamma :beta)" (layout)) (layout))
      ;; Alpha, alone in its group, cannot split it.
      (m:secondary-click session :id :alpha)
      (assert-equal '("Move to Next Group" "Move to Previous Group") (items))
      (m:press-key session :escape)
      ;; Gamma split off under Beta.
      (m:secondary-click session :id :gamma)
      (m:click session :role :menu-item :name "Split Down")
      (assert-true (search "(:split :vertical" (layout)) (layout))
      (assert-true (search "(:tabs :beta :beta) (:tabs :gamma :gamma))" (layout)) (layout))
      ;; Three groups now: Beta by its menu to the one before its own, Alpha's.
      (m:secondary-click session :id :beta)
      (m:click session :role :menu-item :name "Move to Previous Group")
      (assert-true (search "(:tabs :beta :alpha :beta)" (layout)) (layout))
      ;; The active pane, Alpha, moved with the keyboard: on to Gamma's group, then on round from
      ;; the last to the first, Beta's.
      (m:click session :id :alpha)
      (m:press-key session :right :modifiers '(:control :shift))
      (assert-true (search "(:tabs :alpha :gamma :alpha)" (layout)) (layout))
      (m:press-key session :right :modifiers '(:control :shift))
      (assert-true (search "(:tabs :alpha :beta :alpha)" (layout)) (layout))
      (assert-false (search ":alpha :gamma" (layout)) (layout))
      ;; And back, with Left.
      (m:press-key session :left :modifiers '(:control :shift))
      (assert-true (search "(:tabs :alpha :gamma :alpha)" (layout)) (layout)))))

#+darwin
(defun every-element (reader)
  "Every element of the reader's view, at any depth."
  (let ((all '()))
    (labels ((walk (element)
               (push element all)
               (mapc #'walk (parts-of element))))
      (mapc #'walk (elements reader)))
    (nreverse all)))

#+darwin
(defun element-anywhere (reader id)
  (let ((name (string-downcase (princ-to-string id))))
    (find name (every-element reader)
          :key (lambda (element) (ns-value (objc:msg-send :id element "accessibilityIdentifier")))
          :test #'equal)))

#+darwin
(defun show-menu (element)
  "Ask ELEMENT to show its menu, if it is of the class that has one. (NSAccessibilityElement's own
answer, for one that has none, is not to be called in a window that is not shown: it ends the
process.)"
  (and (equal "AlmightyBoltAccessibilityMenuPressable"
              (ns-value (objc:msg-send :id element "className")))
       (objc:msg-send :bool element "accessibilityPerformShowMenu")))

#+darwin
(define-test a-screen-reader-shows-a-tab-s-menu-and-moves-the-pane-with-it ()
  (let ((screen (show 'make-docked)))
    (with-reader (reader screen)
      (let ((beta (element-anywhere reader :beta)))
        (assert-false (s:find-nodes (core:accessibility-tree (screen-app screen)) :role :menu-item))
        ;; A tab shows its menu, whose items are pressed as a hand presses them.
        (assert-true (show-menu beta))
        (dotimes (i 2) (draw screen))
        (let ((next (find "Move to Next Group" (every-element reader)
                          :key (lambda (element) (says element :label)) :test #'equal)))
          (assert-true next)
          (assert-true (press next))
          (assert-true (search "(:tabs :beta :gamma :beta)" (s:node-name (node-of screen :layout)))
                       (s:node-name (node-of screen :layout))))))))

;;; --- tabs that the app draws, and a pane's controls in its group's bar ---

(defun make-faced-dock ()
  (session-let ((layout '(:split :horizontal 200 (:tabs :alpha :alpha :beta) (:tabs :gamma :gamma)))
                (acted 0))
    (lambda ()
      (column (:id :page :fill t :cross-align :stretch)
        (setf layout
              (dock (:id :panes :layout layout :flex 1
                     ;; Each tab its title in angle brackets, the one shown marked.
                     :tab (lambda (key title chosen alone)
                            (declare (ignore key alone))
                            (label (format nil "<~a>~:[~;*~]" title chosen) :id :face))
                     ;; Beta has a button in the bar while it is shown.
                     :bar (lambda (key)
                            (and (eq key :beta)
                                 (lambda ()
                                   (when (button "Act" :id :act)
                                     (incf acted))))))
                (:alpha "Alpha" (label "In alpha" :id :alpha-words))
                (:beta "Beta" (label "In beta" :id :beta-words))
                (:gamma "Gamma" (label "In gamma" :id :gamma-words))))
        (label (format nil "Acted ~d" acted) :id :acted)))))

(define-test a-dock-s-tabs-can-look-as-the-app-draws-them-and-are-tabs-still ()
  (let* ((screen (show 'make-faced-dock))
         (session (screen-session screen)))
    (flet ((face (key) (s:node-name (m:find-node session :id :face :within key)))
           (shown-p (id) (and (core:lookup-target (screen-app screen) id) t)))
      ;; What each tab shows is what the app drew, the one its group shows marked.
      (assert-equal "<Alpha>*" (face :alpha))
      (assert-equal "<Beta>" (face :beta))
      (assert-equal "<Gamma>*" (face :gamma))
      ;; Pressed, it shows its pane, as the dock's own tab does; and it has the tab's menu.
      (m:click session :id :beta)
      (assert-true (shown-p :beta-words))
      (assert-false (shown-p :alpha-words))
      (assert-equal "<Beta>*" (face :beta))
      (assert-true (s:node-property (node-of screen :beta) :menu))
      ;; Alone in its group, with no controls, a tab is as wide as the group's bar: its right edge
      ;; is the dock's.
      (destructuring-bind (x y w h) (bounds-of screen :gamma)
        (declare (ignore y h))
        (destructuring-bind (dx dy dw dh) (bounds-of screen :panes)
          (declare (ignore dy dh))
          (assert-true (< (abs (- (+ x w) (+ dx dw))) 1) (list x w dx dw)))))))

(define-test a-pane-s-controls-are-in-its-group-s-bar-while-it-is-shown ()
  (let* ((screen (show 'make-faced-dock))
         (session (screen-session screen)))
    (flet ((shown-p (id) (and (core:lookup-target (screen-app screen) id) t)))
      ;; Alpha shown: Beta's button is not there.
      (assert-false (shown-p :act))
      (m:click session :id :beta)
      ;; Beta shown: its button is, after the tabs, in the same row, and it works.
      (assert-true (shown-p :act))
      (destructuring-bind (ax ay aw ah) (bounds-of screen :act)
        (declare (ignore aw ah))
        (destructuring-bind (bx by bw bh) (bounds-of screen :beta)
          (declare (ignore bh))
          (assert-true (>= ax (+ bx bw)))
          (assert-true (< (abs (- ay by)) 12))))
      (m:click session :id :act)
      (assert-equal "Acted 1" (text-in screen :acted))
      (m:click session :id :alpha)
      (assert-false (shown-p :act)))))

;;; --- a tab bar without its rule ---

(defun make-two-tab-bars ()
  (lambda ()
    (column (:id :page :gap 16)
      (tabs '("One" "Two") 0 :id :ruled)
      (tabs '("One" "Two") 0 :id :unruled :rule nil))))

(define-test a-tab-bar-without-its-rule-marks-the-chosen-tab-alone ()
  (let ((screen (show 'make-two-tab-bars))
        (theme (theme:find-theme :dark)))
    (flet ((bottom-under-second (id)
             ;; The bar's last line of points, under the tab not chosen.
             (destructuring-bind (one two) (s:node-property (node-of screen id) :option-bounds)
               (declare (ignore one))
               (color-at screen (+ (first two) (/ (third two) 2)) (+ (second two) (fourth two) -0.5))))
           (under-first (id)
             (destructuring-bind (one two) (s:node-property (node-of screen id) :option-bounds)
               (declare (ignore two))
               (color-at screen (+ (first one) (/ (third one) 2)) (+ (second one) (fourth one) -2)))))
      ;; Both mark the chosen tab; only the one with its rule has the line under the others.
      (assert-eql (theme:theme-row-selected theme) (under-first :ruled))
      (assert-eql (theme:theme-row-selected theme) (under-first :unruled))
      (assert-eql (theme:theme-field-border theme) (bottom-under-second :ruled))
      (assert-false (eql (theme:theme-field-border theme) (bottom-under-second :unruled))))))

;;; --- plain fields, a dropdown drawn as a field, and a check box named elsewhere ---

(defun make-settings-table ()
  (session-let ((name "Ada") (notes "One") (size 0) (on nil) (search ""))
    (lambda ()
      (column (:id :page :gap 8)
        (label "Name" :id :name-label)
        (setf name (text-field name :id :name :labelled-by :name-label :plain t))
        (label "Search" :id :search-label)
        (setf search (text-field search :id :search :labelled-by :search-label
                                        :placeholder "Find a fruit"))
        (label "Notes" :id :notes-label)
        (setf notes (text-area notes :id :notes :rows 2 :labelled-by :notes-label :plain t))
        (label "Size" :id :size-label)
        (multiple-value-bind (index changed)
            (dropdown '("Small" "Large") size :id :size :width 140 :style :field
                                               :labelled-by :size-label)
          (when changed (setf size index)))
        (label "Wrapped" :id :wrapped-label)
        (multiple-value-bind (now changed) (checkbox "" on :id :wrapped :labelled-by :wrapped-label)
          (when changed (setf on now)))
        (label (format nil "~a ~a ~d ~a" name notes size on) :id :said)))))

(define-test a-plain-field-is-its-text-alone-until-it-has-the-keyboard ()
  (let* ((screen (show 'make-settings-table))
         (session (screen-session screen))
         (fill (theme:theme-field-fill (theme:find-theme :dark))))
    (flet ((inside-edge (id)
             ;; Inside the box's edge, past its text: the field's fill if it is drawn.
             (destructuring-bind (x y w h) (bounds-of screen id)
               (color-at screen (+ x w -4) (+ y (/ h 2))))))
      (assert-false (eql fill (inside-edge :name)))
      (assert-false (eql fill (inside-edge :notes)))
      ;; Given the keyboard, each has its box; and it is typed in as any field is.
      (m:set-value session "Grace" :id :name)
      (assert-eql fill (inside-edge :name))
      (assert-false (eql fill (inside-edge :notes)))
      (m:type-text session " two" :id :notes)
      (assert-eql fill (inside-edge :notes))
      (assert-false (eql fill (inside-edge :name)))
      (assert-equal "Grace One two 0 NIL" (text-in screen :said))
      ;; Empty, a field says what to type there, until something is.
      (assert-equal "Find a fruit" (text-in screen :search))
      (m:type-text session "fig" :id :search)
      (assert-equal "fig" (text-in screen :search)))))

(defun make-faced-garden ()
  (session-let ((picked nil))
    (lambda ()
      (column (:id :page :gap 8 :cross-align :stretch)
        (multiple-value-bind (key changed)
            (tree +garden+ :id :garden :children #'rest :label #'first :key #'garden-key
                           :selected picked :width 200
                           ;; Each row its name in capitals, and how many are in it, if any.
                           :row (lambda (item selected)
                                  (row (:id :faced :gap 6)
                                    (label (string-upcase (first item)) :id :upper)
                                    (when (rest item)
                                      (label (format nil "(~d)" (length (rest item))) :id :count))
                                    (when selected
                                      (label "*" :id :mark)))))
          (when changed (setf picked key)))))))

(define-test a-tree-s-rows-can-be-drawn-by-the-app-and-keep-their-names ()
  (let* ((screen (show 'make-faced-garden))
         (session (screen-session screen)))
    ;; What the app drew for each row, and its name, the label's.
    (assert-equal "FRUIT(2)" (text-in screen :fruit))
    (assert-equal "Fruit" (s:node-name (node-of screen :fruit)))
    (assert-equal "LEEK" (text-in screen :leek))
    ;; Pressed, it is selected, as any row is, and drawn so.
    (m:click session :id :pear)
    (assert-equal "PEAR*" (text-in screen :pear))
    (assert-equal "Pear" (s:node-name (node-of screen :pear)))))

(define-test a-dropdown-can-look-like-a-field-and-a-check-box-be-named-by-a-label ()
  (let* ((screen (show 'make-settings-table))
         (session (screen-session screen))
         (theme (theme:find-theme :dark)))
    ;; Drawn as a field, its fill the field's and not a button's; it opens and chooses as before.
    (destructuring-bind (x y w h) (bounds-of screen :size)
      (declare (ignore w))
      (assert-eql (theme:theme-field-fill theme) (color-at screen (+ x 4) (+ y (/ h 2)))))
    (m:set-value session "Large" :id :size)
    (assert-equal "Ada One 1 NIL" (text-in screen :said))
    ;; The box alone, called what its label says, and pressed by that name.
    (assert-equal "Wrapped" (s:node-name (node-of screen :wrapped)))
    (m:set-value session t :id :wrapped)
    (assert-equal "Ada One 1 T" (text-in screen :said))))

;;; --- what a container of a greatest size cuts off ---
;;;
;;; What is cut off where it is drawn is cut off for a screen reader and the machine too: a button
;;; past the edge of a row given a greatest width is out of sight, as it is past a pane's.

(defun make-cut-off ()
  (session-let ((pressed '()))
    (lambda ()
      (column (:id :page :fill t :cross-align :stretch)
        (column (:id :room-holder)
          (row (:id :room :max-width 120 :gap 0)
            (when (button "Near" :id :near) (push :near pressed))
            (panel (:id :spacing :width 150 :height 10))
            (when (button "Past the room" :id :past-room) (push :past-room pressed))))
        (split (:id :panes :size 200 :flex 1)
          (column (:id :left-side)
            (row (:id :wide :gap 0)
              (panel (:id :wide-room :width 250 :height 10))
              (when (button "Past the pane" :id :past-pane) (push :past-pane pressed))))
          (when (button "On the right" :id :on-right) (push :on-right pressed)))
        (label (format nil "~(~{~a~^ ~}~)" (reverse pressed)) :id :pressed)))))

(define-test what-is-cut-off-is-out-of-sight-and-of-reach ()
  (let* ((screen (show 'make-cut-off))
         (session (screen-session screen)))
    (dolist (id '(:past-room :past-pane))
      (assert-true (s:node-property (node-of screen id) :hidden) id)
      (handler-case (progn (m:click session :id id)
                           (assert-true nil "a button out of sight was pressed" id))
        (m:cannot () t)))
    ;; The pointer, where the button past the room would be, presses nothing.
    (destructuring-bind (x y w h) (s:node-bounds (node-of screen :near))
      (let ((x (+ x w 150 10)) (y (+ y (/ h 2))))
        (pointer screen :move x y)
        (pointer screen :down x y)
        (pointer screen :up x y)))
    (assert-equal "" (text-in screen :pressed))
    (m:click session :id :near)
    (m:click session :id :on-right)
    (assert-equal "near on-right" (text-in screen :pressed))))

;;; --- a plain code view ---

(defun make-code-views ()
  (lambda ()
    (column (:id :code-views :gap 8)
      (code-view "(+ 1 2)" :id :boxed-code :width 200 :rows 2)
      (code-view "(+ 1 2)" :id :plain-code :width 200 :rows 2 :plain t))))

(define-test a-plain-code-view-is-its-numbers-and-lines-alone ()
  (let ((screen (show 'make-code-views)))
    (flet ((inside (id)
             ;; Near its right edge, past its one short line.
             (destructuring-bind (x y w h) (s:node-bounds (node-of screen id))
               (color-at screen (+ x w -10) (+ y (/ h 2))))))
      (assert-eql (theme-setting (find-theme :dark) :field-fill) (inside :boxed-code))
      (assert-eql (theme-setting (find-theme :dark) :background) (inside :plain-code))
      ;; Its numbers are there, as the boxed one's.
      (assert-equal (text-in screen :boxed-code) (text-in screen :plain-code)))))

;;; --- a field flexed wider than it asks ---

(defun make-flexed-field ()
  (lambda ()
    (row (:id :flexed-row :gap 8 :fill t)
      (label "Name" :id :flexed-name)
      ;; Asking for 40 points, and given the rest of the row.
      (text-field "Supercalifragilistic" :id :flexed :width 40 :flex 1))))

(define-test a-field-that-flexes-shows-its-text-from-the-start-where-it-has-room ()
  (let ((screen (show 'make-flexed-field)))
    (draw screen)
    (assert-true (> (third (s:node-bounds (node-of screen :flexed))) 200))
    (assert-equal "Supercalifragilistic" (text-in screen :flexed))))

;;; --- a toggle on its own colour ---

(defun make-coloured-toggles ()
  (lambda ()
    (row (:id :toggles-row :gap 8)
      (pressable (:id :plain-on :selected t :all 8)
        (label "On" :id :plain-on-words))
      (pressable (:id :red-on :selected t :selected-color "#ff0000" :all 8)
        (label "On" :id :red-on-words))
      (pressable (:id :red-off :selected nil :selected-color "#ff0000" :all 8)
        (label "Off" :id :red-off-words)))))

(define-test a-toggle-that-is-on-is-drawn-on-its-selected-colour-or-the-themes-selected-row ()
  (let ((screen (show 'make-coloured-toggles)))
    (flet ((corner (id)
             ;; Inside its rounded corner, off its words.
             (destructuring-bind (x y w h) (s:node-bounds (node-of screen id))
               (declare (ignore w h))
               (color-at screen (+ x 4) (+ y 4)))))
      (assert-eql (theme-setting (find-theme :dark) :row-selected) (corner :plain-on))
      (assert-eql (parse-color "#ff0000") (corner :red-on))
      ;; Off, it is on the panel's colour, as any toggle that is off.
      (assert-eql (theme-setting (find-theme :dark) :panel) (corner :red-off)))))

;;; --- stretched where nothing bounds the width ---

(defun make-underlined-tabs ()
  (lambda ()
    (row (:id :tabs-row :gap 12)
      (dolist (word '("Short" "A good deal longer"))
        (column (:id (list :tab word) :gap 4 :cross-align :stretch)
          (label word :id (list :word word))
          ;; A mark under the words, with nothing in it: as wide as they are.
          (panel (:id (list :mark word) :height 2 :radius 0 :color :text)))))))

(define-test a-column-that-stretches-in-a-row-makes-each-child-as-wide-as-its-widest ()
  (let ((screen (show 'make-underlined-tabs)))
    (dolist (word '("Short" "A good deal longer"))
      (let ((words (third (s:node-bounds (node-of screen (list :word word)))))
            (mark (third (s:node-bounds (node-of screen (list :mark word))))))
        (assert-true (plusp words) word)
        (assert-eql words mark word)))))

;;; --- a canvas painted at the size it is laid out at ---

(defvar *painted* nil "The width and height the canvas of MAKE-SHARED-CANVAS was last painted at.")

(defun make-shared-canvas ()
  (lambda ()
    (row (:id :page :fill t)
      (label "Beside" :id :beside)
      ;; Asked for 10 by 40, and given the rest of the row's width.
      (canvas 10 40 (lambda (list context width height)
                      (declare (ignore context))
                      (setf *painted* (list width height))
                      (push-rect list 0 0 width height (parse-color "#336699")))
              :id :shared :flex 1))))

(define-test a-canvas-is-painted-at-the-size-it-is-laid-out-at ()
  (let* ((*painted* nil)
         (screen (show 'make-shared-canvas)))
    (flet ((laid-out () (subseq (s:node-bounds (node-of screen :shared)) 2))
           (frames-asked-for ()
             ;; The frames the app asks for, as a window would draw them.
             (loop :repeat 5 :while (core:take-frame-request (screen-context screen))
                   :do (draw screen))))
      ;; The first frame paints it at the size asked for, and asks for the next, which paints it at
      ;; the size it was laid out at.
      (frames-asked-for)
      (assert-equal (laid-out) *painted*)
      ;; The window made wider: painted at its new width in the frame after, which it asks for.
      (setf (core:context-width (screen-context screen)) 520f0)
      (draw screen)
      (frames-asked-for)
      (assert-true (> (first (laid-out)) 400))
      (assert-equal (laid-out) *painted*))))

;;; --- a dropdown that is its words, and a field named by its tooltip ---

(defun make-status-words ()
  (session-let ((zoom 1) (text ""))
    (lambda ()
      (column (:id :page :gap 8)
        (row (:id :status :gap 8 :cross-align :center)
          (setf zoom (dropdown '("50%" "100%" "200%") zoom :id :zoom :style :plain
                                                          :tooltip "The zoom"))
          (dropdown '("50%" "100%" "200%") zoom :id :zoom-button)
          (setf text (text-field text :id :unlabelled :tooltip "What to search for")))
        (label (format nil "zoom ~d" zoom) :id :said)))))

(define-test a-dropdown-can-be-its-words-alone-and-a-field-is-named-by-its-tooltip ()
  (let* ((screen (show 'make-status-words))
         (session (screen-session screen)))
    ;; Its words, as wide as they are: narrower than the button that shows the same option.
    (assert-true (< (third (s:node-bounds (node-of screen :zoom)))
                    (- (third (s:node-bounds (node-of screen :zoom-button))) 20)))
    ;; Still a pop-up button, which a press opens and an option chosen sets.
    (assert-eq :pop-up-button (s:node-role (node-of screen :zoom)))
    (m:set-value session "200%" :id :zoom)
    (assert-equal "zoom 2" (text-in screen :said))
    ;; With no label, a field is called what its tooltip says.
    (assert-equal "What to search for" (s:node-name (node-of screen :unlabelled)))))

;;; --- a word pressed to edit it, as a field that has the keyboard ---

(defun make-editable-word ()
  (session-let ((word "pear") (editing nil))
    (lambda ()
      (column (:id :page :gap 8)
        (if editing
            (multiple-value-bind (text edited submitted)
                (text-field word :id :word-field :tooltip "The word"
                                 :focus (eq editing :focus))
              (declare (ignore edited))
              (setf word text
                    editing (if submitted nil t)))
            (when (button word :id :word)
              (setf editing :focus)))))))

(define-test a-field-asked-to-takes-the-keyboard ()
  (let* ((screen (show 'make-editable-word))
         (session (screen-session screen)))
    ;; Pressed, the word is a field that has the keyboard: what is typed goes into it.
    (m:click session :id :word)
    (assert-true (s:node-property (node-of screen :word-field) :focused))
    (m:type-text session "s")
    (m:press-key session :return)
    (assert-equal "pears" (text-in screen :word))))

;;; --- a frame built again for what it learned late ---

(defun make-late-count ()
  ;; The header says how many things are under it, which is learned only after it is drawn, as a
  ;; pane under a header learns what it shows; the things are as many as the window has room for,
  ;; which no event says.
  (session-let ((said 0))
    (lambda ()
      (column (:id :page :gap 8)
        (label (format nil "~d shown" said) :id :header)
        (let ((count (floor (core:context-width (current-context)) 100)))
          (dotimes (i count)
            (label "Thing" :id (list :thing i)))
          (unless (= said count)
            (setf said count)
            (build-again)))))))

(define-test what-a-frame-learned-after-drawing-a-thing-is-shown-by-it-when-built-again ()
  (let ((screen (show 'make-late-count)))
    ;; The first frame, and one after the window is made wider: the header drawn before the count
    ;; was learned says it when the frame is shown.
    (assert-equal "3 shown" (text-in screen :header))
    (setf (core:context-width (screen-context screen)) 520f0)
    (draw screen)
    (assert-equal "5 shown" (text-in screen :header))))

;;; --- a sidebar that keeps its width, and a window made smaller and larger ---

(defun make-sidebar-dock ()
  (session-let ((layout '(:split :horizontal 120 (:tabs :left :left)
                        (:split :horizontal 100 (:tabs :middle :middle) (:tabs :right :right)
                         :second))))
    (lambda ()
      (column (:id :page :fill t :cross-align :stretch)
        (setf layout
              (dock (:id :panes :layout layout :flex 1 :min 60)
                (:left "Left" (label "L" :id :left-words))
                (:middle "Middle" (label "M" :id :middle-words))
                (:right "Right" (label "R" :id :right-words))))
        (label (format nil "~(~s~)" layout) :id :layout)))))

(define-test a-split-keeps-the-pane-it-keeps-the-size-of-as-the-window-is-made-smaller-and-larger ()
  (let* ((screen (show 'make-sidebar-dock))
         (context (screen-context screen)))
    (labels ((width-of (id) (third (bounds-of screen id)))
             (resize (width)
               (setf (core:context-width context) (float width 1f0))
               ;; One frame, settled in one build: nothing the layout says changes as the window
               ;; does, so nothing is built again for it.
               (assert-eql 1 (core:settle-frame (screen-app screen) context (screen-list screen))
                           width))
             (layout () (s:node-name (node-of screen :layout))))
      (resize 360)
      (let ((layout (layout)))
        ;; The right keeps its 100; the middle has the rest.
        (assert-eql 100f0 (width-of :group-1-1))
        (resize 500)
        (assert-eql 100f0 (width-of :group-1-1))
        (assert-eql (- 500 120 6 100 6) (round (width-of :group-1-0)))
        ;; Too small for all of it: the right is shown smaller, the middle keeping its least...
        (resize 280)
        (assert-eql 60 (round (width-of :group-1-0)))
        (assert-eql (- 280 120 6 6 60) (round (width-of :group-1-1)))
        ;; ...and is its own width again when there is room, the layout as it was all along.
        (resize 400)
        (assert-eql 100f0 (width-of :group-1-1))
        (assert-equal layout (layout))))))

;;; --- an outline that moves to another thing, and nothing else changes ---

(defun make-re-outlined ()
  (session-let ((picked :first))
    (lambda ()
      (column (:id :page :gap 8)
        (when (button "Pick the other" :id :other)
          (setf picked (if (eq picked :first) :second :first)))
        (design-surface (:id :surface :selected picked)
          (column (:id :things :gap 30)
            (button "First" :id :first)
            (button "Second" :id :second)))))))

(defun outline-places (screen)
  "Where the outlines of the frame are: (x y width height) each."
  (let ((ui (almighty-bolt/ui/immediate:immediate-app-ui (screen-app screen))))
    (loop :for float :across (almighty-bolt/ui/ui:ui-floats ui)
          :when (eq (almighty-bolt/ui/box:box-kind float) :outline)
            :collect (mapcar #'round (list (almighty-bolt/ui/box:box-x float)
                                           (almighty-bolt/ui/box:box-y float)
                                           (almighty-bolt/ui/box:box-w float)
                                           (almighty-bolt/ui/box:box-h float))))))

(define-test an-outline-put-by-another-thing-is-laid-out-again-though-nothing-else-changed ()
  (let* ((screen (show 'make-re-outlined))
         (session (screen-session screen)))
    (draw screen)
    (flet ((at (id) (mapcar #'round (s:node-bounds (m:find-node session :id id :within :surface)))))
      (assert-equal (list (at :first)) (outline-places screen))
      ;; The button's press is all that changes: the frame is laid out as it was, but for the
      ;; outline, which is round the other thing.
      (m:click session :id :other)
      (assert-equal (list (at :second)) (outline-places screen))
      (m:click session :id :other)
      (assert-equal (list (at :first)) (outline-places screen)))))

;;; --- a stage: laid out at its own size, whatever the room ---

(defun make-staged ()
  (session-let ((room 200) (ends 0))
    (lambda ()
      (column (:id :page :gap 8)
        (when (button "Wider" :id :wider) (setf room 600))
        (column (:id :room :width room :height 200)
          (stage (:id :stage :width 300 :height 150)
            (text-field "" :id :field)
            (row (:id :ends)
              (spacer)
              (when (button "End" :id :end) (incf ends)))))
        (label (format nil "~d" ends) :id :ends-pressed)))))

(define-test what-is-on-a-stage-is-laid-out-at-its-size-and-what-does-not-fit-is-cut-off ()
  (let* ((screen (show 'make-staged))
         (session (screen-session screen)))
    (flet ((bounds (id) (mapcar #'round (s:node-bounds (m:find-node session :id id)))))
      ;; In 200 points of room: the stage is 200 wide, what is on it is laid out at 300 (the field
      ;; stretches to it), and what is past 200 is out of sight.
      (assert-eql 200 (third (bounds :stage)))
      (assert-true (s:node-property (m:find-node session :id :end) :hidden))
      ;; Where it is laid out, past the stage's edge (its row is under the field, which is as wide
      ;; as the stage's 300, and it is at the row's end), a press reaches nothing.
      (multiple-value-bind (x y w h) (core:lookup-target (screen-app screen) :field)
        (let ((x (+ x w -10)) (y (+ y h 14)))
          (assert-true (> x 200))
          (pointer screen :move x y)
          (pointer screen :down x y :button 0 :buttons 1)
          (pointer screen :up x y :button 0)))
      (assert-equal "0" (text-in screen :ends-pressed))
      (destructuring-bind (x y w h) (multiple-value-list (core:lookup-target (screen-app screen)
                                                                             :field))
        (declare (ignore x y h))
        (assert-eql 300 (round w)))
      ;; More room: the stage is its own size, and no larger.
      (m:click session :id :wider)
      (assert-eql 300 (third (bounds :stage)))
      (assert-false (s:node-property (m:find-node session :id :end) :hidden))
      (assert-eql 150 (fourth (bounds :stage))))))

;;; --- shortcuts in panes ---

(defun make-two-editors ()
  (session-let ((left 0) (right 0))
    (lambda ()
      (column (:id :page :fill t :cross-align :stretch)
        (dock (:id :editors :layout '(:split :horizontal 170 (:tabs :left :left) (:tabs :right :right))
               :flex 1)
          (:left "Left"
           (when (shortcut #\z :shortcut) (incf left))
           (button "In the left" :id :left-button))
          (:right "Right"
           (when (shortcut #\z :shortcut) (incf right))
           (text-field "" :id :right-field)))
        (label (format nil "~d ~d" left right) :id :undone)))))

(define-test a-shortcut-in-a-pane-is-heard-only-in-the-pane-last-pressed-in-or-with-the-keyboard ()
  (let ((screen (show 'make-two-editors)))
    (flet ((press-in (id)
             (destructuring-bind (x y w h) (bounds-of screen id)
               (let ((x (+ x (/ w 2))) (y (+ y (/ h 2))))
                 (pointer screen :move x y)
                 (pointer screen :down x y :button 0 :buttons 1)
                 (pointer screen :up x y :button 0)
                 (draw screen)))))
      ;; The first pane, until another is pressed in.
      (key screen #\z :shortcut)
      (assert-equal "1 0" (text-in screen :undone))
      (press-in :right-field)
      (key screen #\z :shortcut)
      (assert-equal "1 1" (text-in screen :undone))
      (press-in :left-button)
      (key screen #\z :shortcut)
      (assert-equal "2 1" (text-in screen :undone))
      ;; The keyboard is where Tab takes it: past the field (which had it) round to the left
      ;; button, then on (by the divider, which is in neither pane) to the field on the right,
      ;; each pane with it.
      (key screen #\Tab)
      (key screen #\z :shortcut)
      (assert-equal "3 1" (text-in screen :undone))
      (loop :repeat 6
            :until (s:node-property (node-of screen :right-field) :focused)
            :do (key screen #\Tab))
      (assert-true (s:node-property (node-of screen :right-field) :focused))
      (key screen #\z :shortcut)
      (assert-equal "3 2" (text-in screen :undone)))))

;;; --- a font for every element ---
;;;
;;; In the fake context a character is 8 points wide (9 from weight 600), and the tracking after it;
;;; a line is 14 points tall (an ascent of 10 and a descent of 4).

(define-theme :t-fonts (:base :light)
  :body-font '("Courier" :tracking 1)
  :heading-font (typeface "Georgia" :size 30)
  :button-font '(:weight 700 :tracking 2))

(defun make-fonts ()
  (session-let ((heavy nil) (typed ""))
    (lambda ()
      (column (:id :page :gap 4)
        (label "abcd" :id :plain)
        (label "abcd" :id :medium :font (typeface "Helvetica Neue" :weight 500 :tracking 1))
        (label "abcd" :id :bold :weight :bold)
        (label "abcd" :id :heading :font :heading)
        (label "abcd" :id :tall :font (typeface :line-height 30))
        (paragraph (format nil "one~%two") :id :lines :font '(:line-height 20))
        (text-area "a" :id :area :rows 3 :font '(:line-height 20))
        (when (button "Heavier" :id :heavier :font '(:tracking 2))
          (setf heavy (not heavy)))
        (label "toggled" :id :toggled :weight (if heavy :bold :regular))
        (multiple-value-bind (text edited) (text-field typed :id :field :font '(:tracking 2))
          (when edited (setf typed text)))
        (with-theme (:t-fonts)
          (label "abcd" :id :themed)
          (label "abcd" :id :themed-heading :font :heading)
          (button "Go" :id :themed-button))))))

(define-test every-element-takes-a-font-and-a-theme-gives-each-role-one ()
  (let* ((screen (show 'make-fonts))
         (session (screen-session screen)))
    (flet ((size (id) (multiple-value-bind (x y w h) (core:lookup-target (screen-app screen) id)
                        (declare (ignore x y))
                        (list (round w) (round h))))
           (node-size (id) (mapcar #'round (cddr (s:node-bounds (m:find-node session :id id))))))
      ;; Four characters: 8 each; with a tracking of 1, 9; bold, 9; a heading (bold by default), 9.
      (assert-equal '(32 14) (node-size :plain))
      (assert-equal '(36 14) (node-size :medium))
      (assert-equal '(36 14) (node-size :bold))
      (assert-equal '(36 14) (node-size :heading))
      ;; A line height: the label is that tall; a paragraph's lines are that far apart; a text area
      ;; is its rows of them and its padding.
      (assert-equal '(32 30) (node-size :tall))
      (assert-eql 40 (second (node-size :lines)))
      (assert-eql (+ 60 (* 2 (round (theme:theme-field-padding-y (theme:find-theme :dark)))))
                  (second (size :area)))
      ;; A button's words, tracked: 7 characters at 10, in its padding.
      (assert-eql (+ 70 (* 2 (round (theme:theme-button-padding-x (theme:find-theme :dark)))))
                  (first (size :heavier)))
      ;; A theme's roles: its body tracked (9 a character), its heading in Georgia at 30 and still
      ;; bold, its buttons heavy and tracked.
      (assert-equal '(36 14) (node-size :themed))
      (assert-equal '(36 14) (node-size :themed-heading))
      (let ((heading (theme:resolve-face :heading :body (theme:find-theme :t-fonts))))
        (assert-equal (list "Georgia" 700 30f0)
                      (list (theme:face-family heading) (theme:face-weight heading)
                            (theme:face-size heading))))
      (assert-eql (+ 22 (* 2 (round (theme:theme-button-padding-x (theme:find-theme :t-fonts)))))
                  (first (size :themed-button))))))

(define-test a-change-of-font-alone-lays-the-element-out-again ()
  (let* ((screen (show 'make-fonts))
         (session (screen-session screen)))
    (flet ((width (id) (round (third (s:node-bounds (m:find-node session :id id))))))
      (assert-eql 56 (width :toggled))
      ;; Only its weight is another: the frame is laid out again, and it is wider.
      (m:click session :id :heavier)
      (assert-eql 63 (width :toggled))
      (m:click session :id :heavier)
      (assert-eql 56 (width :toggled)))))

(define-test a-field-measures-what-is-typed-in-its-own-font ()
  (let* ((screen (show 'make-fonts))
         (session (screen-session screen)))
    (m:type-text session "ab" :id :field)
    ;; The window's caret is after two characters of 10 (8 and the tracking of 2), inside the
    ;; field's padding of 8.
    (multiple-value-bind (on x) (text-input-rect screen)
      (assert-true on)
      (assert-eql (+ (first (s:node-bounds (m:find-node session :id :field))) 8 20) x))))

;;; --- text turned a quarter ---

(defun make-turned ()
  (session-let ((turn :up))
    (lambda ()
      (row (:id :page :gap 4 :cross-align :start)
        (label "Rail" :id :up :turn :up)
        (label "Rail" :id :down :turn :down)
        (label "Rail" :id :flat)
        (label "abc" :id :turning :turn turn)
        (when (button "Turn" :id :turn)
          (setf turn (if turn nil :up)))))))

(defun make-turned-selectable ()
  (lambda ()
    (label "Rail" :id :both :turn :up :selectable t)))

(defun glyphs-in (screen id)
  "The glyphs drawn inside the rectangle of ID: each its kind, character and rectangle relative to
ID's, in the order they were drawn."
  (destructuring-bind (left top width height) (bounds-of screen id)
    (let ((list (screen-list screen)))
      (loop :for index :below (core:display-list-count list)
            :for x = (core:display-list-x list index)
            :for y = (core:display-list-y list index)
            :when (and (core:glyph-kind-p (core:display-list-kind list index))
                       (<= left x (+ left width -1)) (<= top y (+ top height -1)))
              :collect (list (core:display-list-kind list index)
                             (code-char (round (core:display-list-parameter list index)))
                             (round (- x left)) (round (- y top))
                             (round (core:display-list-width list index))
                             (round (core:display-list-height list index)))))))

(define-test a-label-turned-a-quarter-reads-up-or-down-its-box ()
  ;; Turned, a label is a line tall across and its text long down: 14 by 32 for four characters. Up,
  ;; it is read from the bottom, each character's cell 8 above the one before it; down, from the top.
  (let ((screen (show 'make-turned)))
    (flet ((size (id) (mapcar #'round (cddr (bounds-of screen id)))))
      (assert-equal '(14 32) (size :up))
      (assert-equal '(14 32) (size :down))
      (assert-equal '(32 14) (size :flat))
      (assert-equal (list (list core:+command-glyph-up+ #\R 0 24 14 8)
                          (list core:+command-glyph-up+ #\a 0 16 14 8)
                          (list core:+command-glyph-up+ #\i 0 8 14 8)
                          (list core:+command-glyph-up+ #\l 0 0 14 8))
                    (glyphs-in screen :up))
      (assert-equal (list (list core:+command-glyph-down+ #\R 0 0 14 8)
                          (list core:+command-glyph-down+ #\a 0 8 14 8)
                          (list core:+command-glyph-down+ #\i 0 16 14 8)
                          (list core:+command-glyph-down+ #\l 0 24 14 8))
                    (glyphs-in screen :down))
      (assert-equal "Rail" (text-in screen :flat))
      ;; Turned no longer: the frame is laid out again.
      (assert-equal '(14 24) (size :turning))
      (click screen :turn)
      (assert-equal '(24 14) (size :turning))
      (click screen :turn)
      (assert-equal '(14 24) (size :turning))
      ;; Selecting in turned text is not something a label does.
      (let ((condition (handler-case (progn (show 'make-turned-selectable) nil)
                         (error (condition) condition))))
        (assert-true (search "cannot be selectable" (princ-to-string condition)))))))

(define-test a-font-is-data-that-a-theme-writes-and-reads-back-and-asking-again-makes-nothing ()
  ;; Written as the theme was given, it defines the same theme again.
  (let ((form (theme:theme-form (theme:find-theme :t-fonts))))
    (assert-true (member :heading-font form))
    (let ((before (theme:theme-id (theme:find-theme :t-fonts))))
      (eval form)
      (assert-eql before (theme:theme-id (theme:find-theme :t-fonts)))))
  ;; Only a role's font is changed: the theme is another.
  (let ((one (theme:make-theme :base :light :heading-font '("Georgia" :size 30 :tracking 1)))
        (two (theme:make-theme :base :light :heading-font '("Georgia" :size 30 :tracking 2))))
    (assert-false (= (theme:theme-id one) (theme:theme-id two))))
  ;; Asked again, the same list and the same face, made once.
  (assert-eq (typeface "Mohave" :weight 500) (typeface "Mohave" :weight 500))
  (assert-equal '(:family "Mohave" :weight 500 :size 16) (typeface "Mohave" :weight 500 :size 16))
  (let ((theme (theme:find-theme :light)))
    (assert-eq (theme:resolve-face '("Mohave" :weight 500) :body theme)
               (theme:resolve-face '("Mohave" :weight 500) :body theme)))
  ;; One designator in two roles is two faces: the rest is each role's (a button's heavy here).
  (let ((theme (theme:find-theme :t-fonts)))
    (assert-eql 400 (theme:face-weight (theme:resolve-face '(:tracking 3) :body theme)))
    (assert-eql 700 (theme:face-weight (theme:resolve-face '(:tracking 3) :button theme))))
  (typeface "Mohave" :weight 500)
  (let ((before (sb-ext:get-bytes-consed)))
    (dotimes (i 10000) (typeface "Mohave" :weight 500))
    (assert-true (< (- (sb-ext:get-bytes-consed) before) 10000)))
  ;; The inspector, given a role's font as typed, reads it as data and does not evaluate it.
  (assert-equal '("Georgia" :size 30)
                (almighty-bolt/ui/inspector::setting-value :heading-font "(\"Georgia\" :size 30)"))
  (assert-error 'error (almighty-bolt/ui/inspector::setting-value :heading-font "#.(error \"no\")"))
  (assert-error 'error (almighty-bolt/ui/inspector::setting-value :heading-font "(\"Georgia\" :size)"))
  ;; What is not a font says so.
  (assert-error 'error (typeface "Mohave" :weight :heavyish))
  (assert-error 'error (typeface "Mohave" :slant :italic))
  (assert-error 'error (theme:make-theme :base :light :heading-font :body)))

;;; --- an app in a pane ---

(defvar *inner* nil "The app in the pane of the last frame of an app with one.")

(defun show-with-pane (constructor)
  "Show the app of CONSTRUCTOR, and draw the frames it asks for after its first, as a host does: an
app pane lays out its app in the frame after the one it first appears in, when its size is known."
  (let ((screen (show constructor)))
    (assert-true (core:take-frame-request (screen-context screen)))
    (loop :repeat 4
          :do (draw screen)
          :while (core:take-frame-request (screen-context screen)))
    screen))

(defun make-inner ()
  (session-let ((count 0) (words ""))
    (lambda ()
      (column (:id :inner-page :gap 8)
        (when (button "Add one" :id :plus) (incf count))
        (label (format nil "Count ~d" count) :id :count)
        (multiple-value-bind (text edited) (text-field words :id :words :width 120)
          (when edited (setf words text)))))))

(defun make-outer ()
  (session-let ((zoom 1))
    (lambda ()
      (column (:id :page :fill t :cross-align :stretch)
        (when (button "Zoom" :id :zoom) (setf zoom (if (= zoom 1) 2 1)))
        (let ((inner (app-pane 'make-inner :id :running :zoom zoom :flex 1)))
          (setf *inner* inner))))))

(defparameter *typing-inner* (make-typing-in :field))

(defun make-typing-outer ()
  (lambda ()
    (column (:id :page :fill t :cross-align :stretch)
      (setf *inner* (app-pane *typing-inner* :id :running :flex 1)))))

(define-test a-caret-in-a-pane-blinks-in-the-window ()
  (with-clock (clock)
    (let* ((screen (show-with-pane 'make-typing-outer))
           (context (screen-context screen)))
      (destructuring-bind (px py pw ph) (bounds-of screen :running)
        (declare (ignore pw ph))
        (multiple-value-bind (x y w h) (core:lookup-target *inner* :typed)
          (let ((x (+ px x (/ w 2))) (y (+ py y (/ h 2))))
            (pointer screen :move x y)
            (pointer screen :down x y :button 0 :buttons 1)
            (pointer screen :up x y :button 0))))
      (let ((counts (loop :repeat 4
                          :collect (length (commands-of screen))
                          :do (assert-true (core:context-frame-at context))
                              (core:advance-virtual-clock clock 531000000)
                              (assert-true (<= (core:context-frame-at context) (core:now-ns)))
                              (draw screen))))
        (assert-eql 1 (- (first counts) (second counts)))
        (assert-equal (subseq counts 0 2) (subseq counts 2))))))

(define-test an-app-in-a-pane-works-through-the-pane-at-its-zoom ()
  (let ((screen (show-with-pane 'make-outer)))
    (labels ((inner-bounds (id) (multiple-value-list (core:lookup-target *inner* id)))
             (inner-name (id)
               (s:node-name (first (s:find-nodes (core:accessibility-tree *inner*) :id id))))
             (inner-value (id)
               (s:node-value (first (s:find-nodes (core:accessibility-tree *inner*) :id id))))
             (pane () (bounds-of screen :running))
             (press-inner (id zoom)
               ;; The middle of the inner app's ID, through the pane at ZOOM.
               (destructuring-bind (px py pw ph) (pane)
                 (declare (ignore pw ph))
                 (destructuring-bind (x y w h) (inner-bounds id)
                   (let ((x (+ px (* zoom (+ x (/ w 2))))) (y (+ py (* zoom (+ y (/ h 2))))))
                     (pointer screen :move x y)
                     (pointer screen :down x y :button 0 :buttons 1)
                     (pointer screen :up x y :button 0)
                     (draw screen))))))
      ;; It is laid out in the pane, as wide as it is.
      (assert-true *inner*)
      (assert-equal "Count 0" (inner-name :count))
      ;; A press on its button, through the pane, is its own.
      (press-inner :plus 1)
      (assert-equal "Count 1" (inner-name :count))
      ;; The press gave the pane the keyboard; a press on its field gives the field it, and typing
      ;; goes there.
      (press-inner :words 1)
      (dolist (character (coerce "hi" 'list))
        (core:handle-event (screen-app screen)
                           (core:make-key-event :timestamp 0 :kind :down :logical-key character
                                                :modifiers 0))
        (draw screen))
      (assert-equal "hi" (inner-value :words))
      ;; Twice as large: the pane's app is laid out in half the room, drawn twice the size, and
      ;; pressed through the zoom.
      (click screen :zoom)
      (flet ((drawn-p (x y w h)
               ;; A rectangle of the window's list, nearly at X, Y, W by H.
               (let ((list (screen-list screen)))
                 (loop :for i :below (core:display-list-count list)
                       :thereis (and (< (abs (- (core:display-list-x list i) x)) 1)
                                     (< (abs (- (core:display-list-y list i) y)) 1)
                                     (< (abs (- (core:display-list-width list i) w)) 1)
                                     (< (abs (- (core:display-list-height list i) h)) 1))))))
        (destructuring-bind (px py pw ph) (pane)
          (declare (ignore pw ph))
          (destructuring-bind (x y w h) (inner-bounds :plus)
            (assert-true (drawn-p (+ px (* 2 x)) (+ py (* 2 y)) (* 2 w) (* 2 h))
                         (list px py x y w h)))))
      (press-inner :plus 2)
      (assert-equal "Count 2" (inner-name :count))
      ;; Its text is drawn with fonts twice the size, from where the zoom puts each pen: the fake
      ;; context's characters are 8 points at every size, so the second of the count's words is 8
      ;; points after the first at the zoom (with real fonts, twice as wide, 16).
      (let* ((list (screen-list screen))
             (top (second (pane)))
             ;; The C of the count, in the pane (the window's own words are above it), and the
             ;; glyph after it.
             (c (loop :for i :below (core:display-list-count list)
                      :when (and (= (core:display-list-kind list i) core:+command-glyph+)
                                 (>= (core:display-list-y list i) top)
                                 (= (round (core:display-list-parameter list i)) (char-code #\C)))
                        :return i)))
        (assert-true c)
        (assert-eql 8 (round (- (core:display-list-x list (1+ c)) (core:display-list-x list c))))))))

;;; --- what is in an app in a pane, to a screen reader and an agent ---

(defun make-inner-gauges ()
  (session-let ((count 0) (words "") (level 3) (size 0))
    (lambda ()
      (column (:id :inner-page :gap 8)
        (when (button "Add one" :id :plus) (incf count))
        (label (format nil "Count ~d" count) :id :count)
        (multiple-value-bind (text edited) (text-field words :id :words :width 120)
          (when edited (setf words text)))
        (multiple-value-bind (value changed) (slider level 0 10 :id :level :width 120)
          (when changed (setf level value)))
        (multiple-value-bind (chosen changed) (choice '("S" "M" "L") size :id :size)
          (when changed (setf size chosen)))
        ;; Below the pane's bottom, at either zoom.
        (column (:id :room :height 400))
        (label "Far down" :id :far)))))

(defun make-gauges-outer ()
  (session-let ((zoom 1))
    (lambda ()
      (column (:id :page :fill t :cross-align :stretch)
        (when (button "Zoom" :id :zoom) (setf zoom (if (= zoom 1) 2 1)))
        (setf *inner* (app-pane 'make-inner-gauges :id :running :zoom zoom :flex 1))))))

(defun inner-node (id)
  (first (s:find-nodes (core:accessibility-tree *inner*) :id id)))

(define-test an-agent-sees-and-works-what-is-in-an-app-in-a-pane-where-the-pane-shows-it ()
  (let* ((screen (show-with-pane 'make-gauges-outer))
         (session (screen-session screen)))
    (destructuring-bind (px py pw ph) (bounds-of screen :running)
      (declare (ignore pw ph))
      ;; The window's tree has the inner app's things inside the pane, where the pane shows them.
      (destructuring-bind (x y w h) (s:node-bounds (inner-node :plus))
        (assert-equal (list (+ px x) (+ py y) w h)
                      (s:node-bounds (m:find-node session :id :plus :within :running))))
      (m:click session :id :plus)
      (assert-equal "Count 1" (s:node-name (inner-node :count)))
      ;; What the inner app has below the pane is out of sight in the window, as it is.
      (assert-false (s:node-property (inner-node :far) :hidden))
      (assert-true (s:node-property (node-of screen :far) :hidden))
      ;; Typed into through the pane; it has the keyboard in the window only while the pane does.
      (m:set-value session "hello" :id :words)
      (assert-equal "hello" (s:node-value (inner-node :words)))
      (assert-true (s:node-property (node-of screen :words) :focused))
      (m:click session :id :zoom)
      (assert-true (s:node-property (inner-node :words) :focused))
      (assert-false (s:node-property (node-of screen :words) :focused))
      ;; Twice as large: where things are, a slider's thumb, and a choice's options, at the zoom.
      (destructuring-bind (x y w h) (s:node-bounds (inner-node :plus))
        (assert-equal (list (+ px (* 2 x)) (+ py (* 2 y)) (* 2 w) (* 2 h))
                      (s:node-bounds (node-of screen :plus))))
      (m:click session :id :plus)
      (assert-equal "Count 2" (s:node-name (inner-node :count)))
      (assert-eql 32f0 (s:node-property (node-of screen :level) :thumb-width))
      (m:set-value session 7 :id :level)
      (assert-true (near 7 (s:node-value (inner-node :level))) (s:node-value (inner-node :level)))
      (m:set-value session "L" :id :size)
      (assert-equal "L" (s:node-value (inner-node :size))))))

#+darwin
(defun element-inside (element id)
  "The element inside ELEMENT, at any depth, with the accessibility identifier of ID."
  (let ((name (string-downcase (princ-to-string id))))
    (labels ((search-in (element)
               (dolist (child (parts-of element))
                 (when (equal name (ns-value (objc:msg-send :id child "accessibilityIdentifier")))
                   (return-from element-inside child))
                 (search-in child))))
      (search-in element)
      nil)))

#+darwin
(define-test a-screen-reader-reads-and-works-what-is-in-an-app-in-a-pane ()
  (let ((screen (show-with-pane 'make-gauges-outer)))
    (with-reader (reader screen)
      (let* ((pane (element-named reader :running))
             (plus (element-inside pane :plus))
             (level (element-inside pane :level)))
        (assert-equal "AXButton" (says plus :role))
        (assert-equal "Add one" (says plus :label))
        (assert-true (press plus))
        (assert-equal "Count 1" (s:node-name (inner-node :count)))
        (assert-equal "Count 1" (says (element-inside pane :count) :value))
        (assert-equal "AXSlider" (says level :role))
        ;; A step of a slider in the pane at twice the size.
        (click screen :zoom)
        (dotimes (i 2) (draw screen))
        (let ((level (element-inside (element-named reader :running) :level)))
          (assert-true (increment level))
          (assert-true (near 3.5 (s:node-value (inner-node :level)))
                       (s:node-value (inner-node :level))))))))

;;; --- an app in a pane made again when the window's is ---

(defvar *greeting* "Hello"
  "What the app in the pane says at the top, read when it is made: its code, as it stands.")

(defun make-greeting-inner ()
  (let ((greeting *greeting*))
    (when (eq greeting :fail)
      (error "This app cannot be made."))
    (session-let ((count 0) (words ""))
      (lambda ()
        (column (:id :inner-page :gap 8)
          (label greeting :id :greeting)
          (when (button "Add one" :id :plus) (incf count))
          (label (format nil "Count ~d" count) :id :count)
          (multiple-value-bind (text edited) (text-field words :id :words :width 120)
            (when edited (setf words text))))))))

(defun make-greeting-outer ()
  (lambda ()
    (column (:id :page :fill t :cross-align :stretch)
      (setf *inner* (app-pane 'make-greeting-inner :id :running :flex 1)))))

(defun make-again (screen constructor)
  "Make SCREEN's app again from CONSTRUCTOR, as the host does when code is compiled."
  (let ((new (core:with-kept-state ((screen-state screen)) (app:make-app-instance constructor))))
    (core:inherit-state new (screen-app screen))
    (setf (screen-app screen) new)
    (dotimes (i 3) (draw screen))))

(define-test an-app-in-a-pane-is-made-again-with-the-window-s-and-keeps-what-it-kept ()
  (let* ((*greeting* "Hello")
         (screen (show-with-pane 'make-greeting-outer))
         (session (screen-session screen)))
    (m:click session :id :plus)
    (m:set-value session "ab" :id :words)
    (let ((before *inner*))
      ;; Its code changed, and the window's app is made again: so is the one in the pane, from the
      ;; new code, with its count and its text, and the field still has the keyboard and its caret.
      (setf *greeting* "Bonjour")
      (make-again screen 'make-greeting-outer)
      (assert-false (eq before *inner*))
      ;; Once, and not again in the frames after.
      (let ((made *inner*))
        (dotimes (i 2) (draw screen))
        (assert-eq made *inner*))
      (assert-equal "Bonjour" (s:node-name (node-of screen :greeting)))
      (assert-equal "Count 1" (s:node-name (node-of screen :count)))
      (assert-equal "ab" (s:node-value (node-of screen :words)))
      (assert-true (s:node-property (node-of screen :words) :focused))
      (assert-eql 2 (s:node-property (node-of screen :words) :caret))
      (m:type-text session "c")
      (assert-equal "abc" (s:node-value (node-of screen :words)))
      ;; Code that cannot make the app: the one in the pane stays, and works.
      (let ((working *inner*)
            (*error-output* (make-broadcast-stream)))
        (setf *greeting* :fail)
        (make-again screen 'make-greeting-outer)
        (assert-eq working *inner*)
        (assert-equal "Bonjour" (s:node-name (node-of screen :greeting)))
        (m:click session :id :plus)
        (assert-equal "Count 2" (s:node-name (node-of screen :count)))))))

;; An app in a pane draws its text in fonts ZOOM times the size: the space after each character too.
(define-test an-app-in-a-pane-at-a-zoom-asks-for-its-fonts-tracking-zoomed-too ()
  (let ((screen (show-with-pane 'make-outer)))
    (click screen :zoom)
    (let* ((state (gethash *inner* almighty-bolt/ui/app-pane::*pane-states*))
           (inner (almighty-bolt/ui/app-pane::app-pane-state-context state))
           (font (core:context-font inner "Helvetica" 10 :medium 2)))
      ;; Measured as asked; drawn twice the size, with twice the space.
      (assert-equal '("Helvetica" 10 :medium 2) (almighty-bolt/ui/app-pane::zoomed-font-base font))
      (assert-equal '("Helvetica" 20f0 :medium 4f0)
                    (almighty-bolt/ui/app-pane::zoomed-font-zoomed font)))))

;;; --- shadows ---

(defun make-shadowed ()
  (session-let ((raised t))
    (lambda ()
      (padding (:id :page :all 40)
        (column (:id :cards :gap 40)
          (panel (:id :card :all 10 :radius 6
                  :shadow (and raised '((:x 2 :y 4 :blur 10 :spread 3 :color "#ff000080")
                                        (:y 1 :blur 2))))
            (label "Raised" :id :raised))
          (when (pressable (:id :press :all 6 :shadow '(:blur 4 :spread -1))
                  (label "Lower" :id :lower))
            (setf raised (not raised))))))))

(defun shadow-commands (screen)
  "Each shadow drawn: its rectangle, corner radius, blur and colour, and its place in the list."
  (let ((list (screen-list screen)))
    (loop :for index :below (core:display-list-count list)
          :when (= (core:display-list-kind list index) core:+command-shadow+)
            :collect (list (round (core:display-list-x list index))
                           (round (core:display-list-y list index))
                           (round (core:display-list-width list index))
                           (round (core:display-list-height list index))
                           (round (core:display-list-parameter list index))
                           (round (core:display-list-extra list index))
                           (core:display-list-color list index)
                           index))))

(defun fill-index (screen id)
  "The place in the list of the background of the panel or the pressable ID: the first rounded
rectangle that is its rectangle."
  (destructuring-bind (x y w h) (mapcar #'round (bounds-of screen id))
    (let ((list (screen-list screen)))
      (loop :for index :below (core:display-list-count list)
            :when (and (= (core:display-list-kind list index) core:+command-rounded-rect+)
                       (equal (list x y w h)
                              (list (round (core:display-list-x list index))
                                    (round (core:display-list-y list index))
                                    (round (core:display-list-width list index))
                                    (round (core:display-list-height list index)))))
              :return index))))

(define-test a-panel-and-a-pressable-cast-the-shadows-they-are-given-under-them ()
  ;; Each shadow is the panel's rounded rectangle moved, grown by its spread with its corners, and
  ;; blurred; it is drawn before the panel, the first given first; and black a quarter showing if no
  ;; colour is given. A shadow taken away is gone the next frame.
  (let ((screen (show 'make-shadowed)))
    (destructuring-bind (x y w h) (mapcar #'round (bounds-of screen :card))
      (destructuring-bind (px py pw ph) (mapcar #'round (bounds-of screen :press))
        (let ((shadows (shadow-commands screen)))
          (assert-equal (list (list (- x 1) (+ y 1) (+ w 6) (+ h 6) 9 10 #xff000080)
                              (list x (+ y 1) w h 6 2 #x00000040)
                              (list (+ px 1) (+ py 1) (- pw 2) (- ph 2) 7 4 #x00000040))
                        (mapcar #'butlast shadows))
          (assert-true (< (car (last (first shadows))) (car (last (second shadows)))
                          (fill-index screen :card)))
          (assert-true (< (car (last (third shadows))) (fill-index screen :press))))
        (click screen :press)
        (assert-equal (list (list (+ px 1) (+ py 1) (- pw 2) (- ph 2) 7 4 #x00000040))
                      (mapcar #'butlast (shadow-commands screen)))
        (click screen :press)
        (assert-eql 3 (length (shadow-commands screen)))))))

(defvar *blur* 10 "The blur of the shadow of MAKE-BLURRED's card.")

(defun make-blurred ()
  (lambda ()
    (column (:id :page :gap 40)
      (panel (:id :card :all 10 :shadow (list :blur *blur*))
        (label "Card" :id :words)))))

(define-test a-frame-whose-shadow-is-blurred-more-draws-another-frame ()
  ;; Only the blur changes, between two frames with nothing else new: the frame is drawn again, and
  ;; its hash, which replay checks frames by, counts the blur.
  (let ((*blur* 10))
    (let ((screen (show 'make-blurred)))
      (flet ((drawn () (draw screen) (core:display-list-hash (screen-list screen))))
        (let ((ten (drawn)))
          (setf *blur* 20)
          (assert-false (eql ten (drawn)))
          (assert-equal '(20) (mapcar (lambda (shadow) (sixth shadow)) (shadow-commands screen)))
          (setf *blur* 10)
          (assert-eql ten (drawn)))))))

(defvar *dash* 6 "The dash of MAKE-DASHED's card.")

(defun make-dashed ()
  (lambda ()
    (padding (:id :page :all 20)
      (column (:id :cards :gap 20)
        (panel (:id :card :all 10 :border-color "#ff0000" :border-width 2 :border-dash (list *dash* 4))
          (label "Dashed" :id :words))
        (pressable (:id :press :all 6 :border-color "#0000ff" :border-dash 3)
          (label "Even" :id :even))
        (panel (:id :solid :all 10 :border-color "#00ff00")
          (label "Solid" :id :solid-words))))))

(defun strokes (screen)
  "Each stroke drawn: its colour, width, and dash and gap (NIL for a solid one)."
  (let ((list (screen-list screen)))
    (loop :for index :below (core:display-list-count list)
          :for width = (core:stroke-width-of (core:display-list-kind list index))
          :when width
            :collect (list* (core:display-list-color list index) width
                            (multiple-value-list
                             (core:stroke-dash-of (core:display-list-extra list index)))))))

(define-test a-panels-and-a-pressables-edge-is-dashed-as-they-are-told ()
  ;; (DASH GAP), or one number for both; and a frame where only the dash changes, from outside, is
  ;; drawn again and hashes differently.
  (let ((*dash* 6))
    (let ((screen (show 'make-dashed)))
      (flet ((drawn () (draw screen) (core:display-list-hash (screen-list screen))))
        (assert-equal (list (list #xff0000ff 2f0 6f0 4f0)
                            (list #x0000ffff 1f0 3f0 3f0)
                            (list #x00ff00ff 1f0 nil))
                      (strokes screen))
        (let ((six (drawn)))
          (setf *dash* 8)
          (assert-false (eql six (drawn)))
          (assert-equal (list #xff0000ff 2f0 8f0 4f0) (first (strokes screen)))
          (setf *dash* 6)
          (assert-eql six (drawn)))))))

(defun make-inner-dashed ()
  (lambda ()
    (padding (:id :inner-page :all 20)
      (panel (:id :card :all 10 :border-color "#ff0000" :border-dash '(5 2.5))
        (label "Up" :id :words)))))

(defun make-dashed-outer ()
  (lambda ()
    (column (:id :page :fill t :cross-align :stretch)
      (setf *inner* (app-pane 'make-inner-dashed :id :running :zoom 2 :flex 1)))))

(define-test an-app-in-a-pane-at-a-zoom-dashes-its-edges-at-the-zoom ()
  (let ((screen (show-with-pane 'make-dashed-outer)))
    (assert-equal (list (list #xff0000ff 2f0 10f0 5f0)) (strokes screen))))

(defun make-bad-shadow ()
  (lambda ()
    (panel (:id :bad :shadow '(:blur 4 :offset 2))
      (label "Bad" :id :words))))

(define-test a-shadow-with-what-a-shadow-has-not-is-an-error-that-says-what-it-takes ()
  (let ((condition (handler-case (progn (show 'make-bad-shadow) nil)
                     (error (condition) condition))))
    (assert-true (search ":OFFSET" (princ-to-string condition)))
    (assert-true (search ":spread" (princ-to-string condition)))))

(defun make-inner-shadowed ()
  (lambda ()
    (padding (:id :inner-page :all 20)
      (panel (:id :card :all 10 :radius 6 :shadow '(:y 3 :blur 8))
        (label "Up" :id :words)))))

(defun make-shadowed-outer ()
  (lambda ()
    (column (:id :page :fill t :cross-align :stretch)
      (setf *inner* (app-pane 'make-inner-shadowed :id :running :zoom 2 :flex 1)))))

(define-test an-app-in-a-pane-at-a-zoom-casts-its-shadows-at-the-zoom ()
  ;; Twice the size: the rectangle, its corners and the blur.
  (let ((screen (show-with-pane 'make-shadowed-outer)))
    (destructuring-bind (px py pw ph) (bounds-of screen :running)
      (declare (ignore pw ph))
      (destructuring-bind (x y w h) (multiple-value-list (core:lookup-target *inner* :card))
        (assert-equal (list (list (round (+ px (* 2 x))) (round (+ py (* 2 (+ y 3))))
                                  (round (* 2 w)) (round (* 2 h)) 12 16 #x00000040))
                      (mapcar #'butlast (shadow-commands screen)))))))

;;; --- images ---

(defun solid-pixels (width height red green blue &optional (alpha 255))
  (let ((pixels (make-array (* 4 width height) :element-type '(unsigned-byte 8))))
    (dotimes (i (* width height) pixels)
      (replace pixels (list red green blue alpha) :start1 (* 4 i)))))

(defvar *photo* (make-image 8 4 (solid-pixels 8 4 200 120 40) :scale 2)
  "Eight by four pixels, at two pixels a point: four points by two.")
(defvar *icon* (make-image 4 4 (solid-pixels 4 4 0 0 0)))
(defvar *picture* *photo* "The image MAKE-PICTURED shows.")

(defun image-commands (screen)
  "Each image drawn: tinted or not, the id of the image, where (rounded) and the colour."
  (let ((list (screen-list screen)))
    (loop :for index :below (core:display-list-count list)
          :for kind = (core:display-list-kind list index)
          :when (core:image-kind-p kind)
            :collect (list (= kind core:+command-image-tinted+)
                           (round (core:display-list-parameter list index))
                           (round (core:display-list-x list index))
                           (round (core:display-list-y list index))
                           (round (core:display-list-width list index))
                           (round (core:display-list-height list index))
                           (core:display-list-color list index)))))

(defun make-imaged ()
  (lambda ()
    (row (:id :page :gap 0)
      (image *photo* :id :natural)
      (image *photo* :id :wide :width 20)
      (image *photo* :id :tall :height 10)
      (image *photo* :id :both :width 6 :height 6)
      (image *icon* :id :icon :tint "#ff0000")
      (image *photo* :id :faded :opacity 0.5))))

(define-test an-image-is-its-own-size-in-points-or-the-size-it-is-given-keeping-its-shape ()
  ;; Its own size is its pixels over its scale; given a width or a height, it keeps its shape; given
  ;; both, it fills them. Tinted, as an icon, it is drawn in the tint; faded, at its opacity.
  (let* ((screen (show 'make-imaged))
         (photo (core:image-id *photo*))
         (icon (core:image-id *icon*)))
    (flet ((size (id)
             (multiple-value-bind (x y w h) (core:lookup-target (screen-app screen) id)
               (declare (ignore x y))
               (list (round w) (round h)))))
      (assert-equal '((4 2) (20 10) (20 10) (6 6) (4 4) (4 2))
                    (mapcar #'size '(:natural :wide :tall :both :icon :faded))))
    (assert-equal (list (list nil photo 0 0 4 2 #xffffffff)
                        (list nil photo 4 0 20 10 #xffffffff)
                        (list nil photo 24 0 20 10 #xffffffff)
                        (list nil photo 44 0 6 6 #xffffffff)
                        (list t icon 50 0 4 4 #xff0000ff)
                        (list nil photo 54 0 4 2 #xffffff80))
                  (image-commands screen))))

(defun make-pictured ()
  (lambda ()
    (column (:id :page)
      (image *picture* :id :picture))))

(define-test a-frame-whose-image-is-another-draws-another-frame ()
  ;; Only the image changes, from outside, between two frames with nothing else new: the frame is
  ;; drawn again, with the other image, and its hash counts which image it is.
  (let ((*picture* *photo*)
        (other (make-image 8 4 (solid-pixels 8 4 0 0 255) :scale 2)))
    (let ((screen (show 'make-pictured)))
      (flet ((drawn () (draw screen) (core:display-list-hash (screen-list screen))))
        (let ((photo (drawn)))
          (setf *picture* other)
          (assert-false (eql photo (drawn)))
          (assert-equal (list (core:image-id other)) (mapcar #'second (image-commands screen)))
          (setf *picture* *photo*)
          (assert-eql photo (drawn)))))))

(defun make-inner-imaged ()
  (lambda ()
    (padding (:id :inner-page :all 10)
      (row (:id :pictures)
        (image *photo* :id :photo)
        (image *icon* :id :icon :tint "#00ff00")))))

(defun make-imaged-outer ()
  (lambda ()
    (column (:id :page :fill t :cross-align :stretch)
      (setf *inner* (app-pane 'make-inner-imaged :id :running :zoom 2 :flex 1)))))

(define-test an-app-in-a-pane-at-a-zoom-draws-its-images-at-the-zoom ()
  ;; Twice the size and twice as far in, and still the same image, and the icon still tinted.
  (let ((screen (show-with-pane 'make-imaged-outer)))
    (destructuring-bind (px py pw ph) (bounds-of screen :running)
      (declare (ignore pw ph))
      (assert-equal (list (list nil (core:image-id *photo*) (round (+ px 20)) (round (+ py 20)) 8 4
                                #xffffffff)
                          (list t (core:image-id *icon*) (round (+ px 28)) (round (+ py 20)) 8 8
                                #x00ff00ff))
                    (image-commands screen)))))

#+darwin
(define-test an-image-drawn-in-a-window-starts-on-a-whole-pixel ()
  ;; As a glyph does, so that at its own size it is its pixels one for one: at two pixels a point,
  ;; a quarter point is rounded to a half, and its size is kept. An image drawn twice is copied to
  ;; the GPU once.
  (objc:with-masked-float-traps
    (objc:with-autorelease-pool
      (let* ((host (macos-host:make-host (make-instance 'core:app-instance) (device:default-device)
                                   target:+pixel-format-bgra8-unorm+ :capacity 16 :scale 2))
             (list (core:make-display-list :capacity 4)))
        (core:context-push-image (host:host-context host) list *photo* 10.3 7.2 4 2)
        (assert-equal '(10.5 7.0 4.0 2.0)
                      (list (core:display-list-x list 0) (core:display-list-y list 0)
                            (core:display-list-width list 0) (core:display-list-height list 0)))
        (core:context-push-image (host:host-context host) list *photo* 10.3 7.2 4 2)
        (assert-equal 1 (image-atlas:image-atlas-count
                         (renderer:renderer-images (host:host-renderer host))))
        (assert-eql (core:display-list-parameter list 0) (core:display-list-parameter list 1))
        ;; Untinted, its colour is white at its opacity; tinted, the tint.
        (assert-eql #xffffffff (core:display-list-color list 0))
        (core:context-push-image (host:host-context host) list *photo* 0 0 4 2 :opacity 0.5)
        (core:context-push-image (host:host-context host) list *icon* 0 0 4 4 :tint #x00ff00ff)
        (assert-equal (list core:+command-image+ #xffffff80 core:+command-image-tinted+ #x00ff00ff)
                      (list (core:display-list-kind list 2) (core:display-list-color list 2)
                            (core:display-list-kind list 3) (core:display-list-color list 3)))))))

(defun make-read-images ()
  (lambda ()
    (row (:id :page :gap 4)
      (image *photo* :id :chart :label "Sales by month")
      (image *photo* :id :flourish)
      (pressable (:id :run)
        (image *icon* :id :run-icon :tint "#000000" :label "Run")))))

#+darwin
(define-test a-labelled-image-is-read-by-its-label-and-one-without-is-not-read ()
  ;; A screen reader reads an image by its label; one without is decoration; a pressable that is
  ;; only an icon is called what the icon's label says, as one thing, not two.
  (let* ((screen (show 'make-read-images))
         (tree (core:accessibility-tree (screen-app screen))))
    (assert-equal '((:chart "Sales by month"))
                  (mapcar (lambda (node) (list (s:node-id node) (s:node-name node)))
                          (s:find-nodes tree :role :image)))
    (assert-eq :none (s:node-role (first (s:find-nodes tree :id :flourish))))
    (assert-equal "Run" (s:node-name (first (s:find-nodes tree :id :run))))
    (with-reader (reader screen)
      (let ((chart (element-named reader :chart)))
        (assert-equal "AXImage" (says chart :role))
        (assert-equal "Sales by month" (says chart :label))
        (assert-eq nil (says chart :value)))
      (assert-eq nil (element-named reader :flourish))
      (assert-equal "Run" (says (element-named reader :run) :label)))))

(defun make-not-an-image ()
  (lambda ()
    (column (:id :page)
      (image "icon.png" :id :wrong))))

(define-test an-image-widget-given-what-is-not-an-image-says-what-it-takes ()
  (let ((condition (handler-case (progn (show 'make-not-an-image) nil)
                     (error (condition) condition))))
    (assert-true condition)
    (assert-true (search "LOAD-IMAGE" (princ-to-string condition)))))

(defvar *images* (loop :for shade :from 0 :below 12
                       :collect (make-image 16 16 (solid-pixels 16 16 (* 20 shade) 100 (- 255 (* 20 shade))))))
(defvar *first-image* 0 "Which of *IMAGES* MAKE-MANY-IMAGES starts at.")

(defun make-many-images ()
  (lambda ()
    (row (:id :page :gap 2)
      (image (first *images*) :id :steady)
      (loop :for i :from 0 :below 3
            :do (image (nth (mod (+ *first-image* i) (length *images*)) *images*) :id i)))))

#+darwin
(define-test an-image-atlas-that-fills-up-starts-again-and-draws-the-same ()
  ;; An image atlas that holds nine of the images (three rows of three), and frames that show three new ones at a time: it fills up and is emptied, and the
  ;; image painted in the first frame and kept is copied in again. The last frame is what a host
  ;; with room for all of them draws.
  (objc:with-masked-float-traps
    (objc:with-autorelease-pool
      (flet ((app ()
               (core:with-kept-state ((core:make-kept-state))
                 (app:make-app-instance 'make-many-images)))
             (host (image-atlas-size)
               (macos-host:make-host (make-instance 'core:app-instance) (device:default-device)
                               target:+pixel-format-bgra8-unorm+ :capacity 8192 :scale 2
                                                                 :image-atlas-size image-atlas-size)))
        (let* ((small (host 48))
               (images (renderer:renderer-images (host:host-renderer small)))
               (instance (app))
               (emptied 0))
          (loop :for first :from 0 :below 24 :by 3
                :do (let ((before (image-atlas:image-atlas-count images))
                          (*first-image* first))
                      (draw-on-host small instance)
                      (when (< (image-atlas:image-atlas-count images) before)
                        (incf emptied))))
          (assert-true (>= emptied 2) emptied)
          (let ((*first-image* 6))
            (let ((after (draw-on-host small instance))
                  (fresh (draw-on-host (host 2048) (app))))
              (assert-true (some #'plusp after))
              (assert-true (equalp fresh after)))))))))

(defun make-inner-turned ()
  (lambda ()
    (column (:id :inner-page)
      (label "Up" :id :rail :turn :up))))

(defun make-turned-outer ()
  (lambda ()
    (column (:id :page :fill t :cross-align :stretch)
      (setf *inner* (app-pane 'make-inner-turned :id :running :zoom 2 :flex 1)))))

(define-test an-app-in-a-pane-at-a-zoom-turns-its-text-as-at-its-own-size ()
  ;; The pane draws the inner app's glyphs about where its text starts, and then twice the size: a
  ;; turned glyph is still the character it was, and where it was in the label, twice as far.
  (let ((screen (show-with-pane 'make-turned-outer)))
    (destructuring-bind (px py pw ph) (bounds-of screen :running)
      (declare (ignore pw ph))
      (destructuring-bind (x y w h) (multiple-value-list (core:lookup-target *inner* :rail))
        (assert-equal '(14 16) (list (round w) (round h)))
        (let ((list (screen-list screen)))
          (assert-equal
           ;; The fake font is 8 wide at any size, so drawn twice the size it is half as far from
           ;; the start, at the bottom of the label's box, and the zoom makes it 8 again.
           (list (list core:+command-glyph-up+ #\U (round (+ px (* 2 x) 10))
                       (round (+ py (* 2 (+ y h)) -8)) 14 8)
                 (list core:+command-glyph-up+ #\p (round (+ px (* 2 x) 10))
                       (round (+ py (* 2 (+ y h)) -16)) 14 8))
           (loop :for index :below (core:display-list-count list)
                 :when (core:glyph-kind-p (core:display-list-kind list index))
                   :collect (list (core:display-list-kind list index)
                                  (code-char (round (core:display-list-parameter list index)))
                                  (round (core:display-list-x list index))
                                  (round (core:display-list-y list index))
                                  (round (core:display-list-width list index))
                                  (round (core:display-list-height list index))))))))))

;;; --- the inspector beside an app in a pane ---

(defun make-inspected ()
  (lambda ()
    (row (:id :page :fill t :cross-align :stretch)
      (let ((inner (app-pane 'make-inner :id :running :width 150)))
        (setf *inner* inner)
        (inspector-pane inner :id :inspecting)))))


(define-test the-input-method-reaches-a-field-of-an-app-in-a-pane-with-its-caret-where-the-pane-shows-it ()
  (let ((screen (show-with-pane 'make-outer)))
    ;; Twice as large, and the inner app's field given the keyboard through the pane.
    (click screen :zoom)
    (destructuring-bind (px py pw ph) (bounds-of screen :running)
      (declare (ignore pw ph))
      (destructuring-bind (x y w h) (multiple-value-list (core:lookup-target *inner* :words))
        (let ((mx (+ px (* 2 (+ x (/ w 2))))) (my (+ py (* 2 (+ y (/ h 2))))))
          (pointer screen :move mx my)
          (pointer screen :down mx my :button 0 :buttons 1)
          (pointer screen :up mx my :button 0))
        (flet ((inner-value ()
                 (s:node-value (first (s:find-nodes (core:accessibility-tree *inner*) :id :words)))))
          (typed screen "ab")
          (assert-equal "ab" (inner-value))
          ;; The window takes text, with its caret where the pane shows the field's: after two
          ;; characters of 8 inside the field's padding of 8, at twice the size.
          (multiple-value-bind (on cx cy) (text-input-rect screen)
            (assert-true on)
            (assert-eql (+ px (* 2 (+ x 8f0 16f0))) cx)
            (assert-eql (+ py (* 2 (+ y 6f0 -1f0))) cy))
          ;; What the input method composes is shown in the field, and the inner app has it
          ;; once it is committed.
          (compose screen :started "に")
          (assert-true (search "abに" (text-in screen :running)) (text-in screen :running))
          (assert-equal "ab" (inner-value))
          (compose screen :committed "日")
          (assert-equal "ab日" (inner-value))
          ;; The window's keyboard goes elsewhere while something is composed: it is dropped,
          ;; and nothing takes text.
          (compose screen :started "か")
          (key screen #\Tab :shift)
          (assert-false (search "か" (text-in screen :running)) (text-in screen :running))
          (assert-false (text-input-rect screen))
          (assert-equal "ab日" (inner-value)))))))

(define-test the-inspector-in-a-pane-picks-and-presses-in-the-app-in-a-pane ()
  (let ((screen (show-with-pane 'make-inspected)))
    (flet ((inner-name (id)
             (s:node-name (first (s:find-nodes (core:accessibility-tree *inner*) :id id)))))
      (click screen :inspector-pick)
      ;; The press on the app's button, through its pane, picks it, and does not press it.
      (destructuring-bind (px py pw ph) (bounds-of screen :running)
        (declare (ignore pw ph))
        (multiple-value-bind (x y w h) (core:lookup-target *inner* :plus)
          (let ((x (+ px x (/ w 2))) (y (+ py y (/ h 2))))
            (pointer screen :move x y)
            (pointer screen :down x y :button 0 :buttons 1)
            (pointer screen :up x y :button 0)
            (dotimes (i 3) (draw screen)))))
      (assert-equal "Count 0" (inner-name :count))
      (assert-equal "Kind: button" (s:node-name (node-of screen (list :inspector-fact 0))))
      ;; Press, in the inspector: done to the app in the pane, at the next frame.
      (click screen :inspector-press)
      (dotimes (i 3) (draw screen))
      (assert-equal "Count 1" (inner-name :count)))))

;;; --- a tree in a view ---

(define-view t-plants
  (:column :plants-page (:gap 4)
   (:tree :plants (:items ("Fruit" "  Apple" "    Wild apple" "Vegetables")))))

(defun make-plants ()
  (session-let ((picked 0))
    (lambda ()
      (column (:id :page :gap 8)
        (view t-plants (tree :plants :value picked))
        (label (format nil "~d" picked) :id :picked)))))

(define-test a-tree-in-a-view-is-its-lines-each-indented-a-level-deeper-and-wired-by-value ()
  (let ((screen (show 'make-plants)))
    ;; Its rows are known by their lines' places.
    (assert-equal '(0 1 2 0)
                  (mapcar (lambda (row) (s:node-property (node-of screen row) :level)) '(0 1 2 3)))
    (assert-equal "Wild apple" (s:node-name (node-of screen 2)))
    (destructuring-bind (x y w h) (bounds-of screen 3)
      (pointer screen :move (+ x (/ w 2)) (+ y (/ h 2)))
      (pointer screen :down (+ x (/ w 2)) (+ y (/ h 2)) :button 0 :buttons 1)
      (pointer screen :up (+ x (/ w 2)) (+ y (/ h 2)) :button 0))
    (draw screen)
    (assert-equal "3" (text-in screen :picked))))

;;; --- dragging ---

(defun make-drag-and-drop ()
  (session-let ((items (list "a" "b" "c")) (clicks 0))
    (lambda ()
      (column (:id :page :gap 20)
        (when (drag-source (:id :new :payload "new" :label "New")
                (label "Drag me" :id :words))
          (incf clicks))
        (multiple-value-bind (payload at)
            (drop-target (:id :list :gap 4)
              (dolist (item items)
                (label item :id (intern (string-upcase item) :keyword))))
          (when payload
            (setf items (append (subseq items 0 at) (list payload) (nthcdr at items)))))
        (label (format nil "~{~a~^ ~} ~d" items clicks) :id :state)))))

(define-test what-is-dragged-is-dropped-where-it-is-let-go-and-a-press-in-place-is-a-click ()
  (let ((screen (show 'make-drag-and-drop)))
    (click screen :new)
    (assert-equal "a b c 1" (text-in screen :state))
    ;; Pressed on the source, moved and let go between a and b.
    (multiple-value-bind (sx sy sw sh) (core:lookup-target (screen-app screen) :new)
      (multiple-value-bind (ax ay aw ah) (core:lookup-target (screen-app screen) :a)
        (declare (ignore aw))
        (let* ((x0 (+ sx (/ sw 2))) (y0 (+ sy (/ sh 2)))
               (x1 (+ ax 4)) (y1 (+ ay ah 2)))
          (pointer screen :move x0 y0)
          (pointer screen :down x0 y0 :button 0 :buttons 1)
          (pointer screen :move (+ x0 10) (+ y0 10))
          (pointer screen :move x1 y1)
          (pointer screen :up x1 y1 :button 0))))
    (draw screen)
    (assert-equal "a new b c 1" (text-in screen :state))))

;;; --- two panes and a divider ---

(defun make-split ()
  (session-let ((presses 0))
    (lambda ()
      (column (:id :page :fill t :cross-align :stretch)
        (let ((size (split (:id :sides :size 120 :min 60 :flex 1)
                      (column (:id :left)
                        (label "Left" :id :left-words)
                        (row (:id :buttons :gap 8)
                          (button "One" :id :one)
                          (button "Two" :id :two)
                          (when (button "Three" :id :three)
                            (incf presses))))
                      (label "Right" :id :right-words))))
          (label (format nil "~d ~d" (round size) presses) :id :said))))))

(define-test a-divider-dragged-or-moved-by-the-keys-sizes-the-panes-and-a-pane-cuts-what-overflows ()
  (let ((screen (show 'make-split)))
    (flet ((left-of (id) (nth-value 0 (core:lookup-target (screen-app screen) id)))
           (width-of (id) (nth-value 2 (core:lookup-target (screen-app screen) id)))
           (drag-divider (to)
             (multiple-value-bind (x y w h) (core:lookup-target (screen-app screen) :divider)
               (let ((x0 (+ x (/ w 2))) (y0 (+ y (/ h 2))))
                 (pointer screen :move x0 y0)
                 (pointer screen :down x0 y0 :button 0 :buttons 1)
                 (pointer screen :move to y0 :buttons 1)
                 (pointer screen :up to y0 :button 0)
                 (draw screen)))))
      (assert-equal "120 0" (text-in screen :said))
      (assert-equal 120 (round (width-of :first)))
      (assert-equal 126 (round (left-of :right-words)))
      ;; Dragged by its middle: the first pane is as wide as where the middle was let go, less half
      ;; the divider.
      (drag-divider 203)
      (assert-equal "200 0" (text-in screen :said))
      (assert-equal 200 (round (width-of :first)))
      (assert-equal 206 (round (left-of :right-words)))
      ;; It leaves the second pane its least, and the first its own.
      (drag-divider 500)
      (assert-equal "294 0" (text-in screen :said))
      (drag-divider 0)
      (assert-equal "60 0" (text-in screen :said))
      ;; The press gave it the keyboard: an arrow moves it.
      (key screen core:+key-right+)
      (assert-equal "76 0" (text-in screen :said))
      ;; What does not fit in the first pane is cut at its edge: not shown, so not a target, and a
      ;; press where it would be is not on it.
      (assert-false (core:lookup-target (screen-app screen) :three))
      (drag-divider 300)
      (multiple-value-bind (x y w h) (core:lookup-target (screen-app screen) :three)
        (let ((x (+ x (/ w 2))) (y (+ y (/ h 2))))
          (flet ((press ()
                   (pointer screen :move x y)
                   (pointer screen :down x y :button 0 :buttons 1)
                   (pointer screen :up x y :button 0)
                   (draw screen)))
            (press)
            (assert-equal "294 1" (text-in screen :said))
            (drag-divider 0)
            (assert-true (> x 66))
            (press)
            (assert-equal "60 1" (text-in screen :said))))))))

;;; --- the app's own menus ---

(defun make-with-menus ()
  (session-let ((said "nothing"))
    (lambda ()
      (let ((file (app-menu "File" '(("New" :key #\n) ("Open…" :key #\o) :separator
                                     ("Save" :key #\s) ("Save As…" :key #\s :shift t))))
            (view (app-menu "View" '("Bigger" "Smaller"))))
        (when file (setf said (format nil "File ~a" file)))
        (when view (setf said (format nil "View ~a" view))))
      (label said :id :said))))

(define-test the-apps-own-menus-are-described-and-an-item-chosen-is-returned-by-its-menu ()
  (let ((screen (show 'make-with-menus)))
    ;; What the menu bar is given: each menu's title, then its items.
    (let ((menus (core:app-menus (screen-app screen))))
      (assert-equal '("File" "View") (list (aref menus 0) (aref menus 2)))
      (assert-equal "Save" (first (nth 3 (aref menus 1)))))
    (flet ((choose (menu item)
             (core:handle-event (screen-app screen)
                                (core:make-menu-event :timestamp 0 :menu menu :item item))
             (draw screen)))
      (choose "File" "Save As…")
      (assert-equal "File Save As…" (text-in screen :said))
      (choose "View" "Smaller")
      (assert-equal "View Smaller" (text-in screen :said))
      ;; A menu the app does not have is nothing to it.
      (choose "Help" "About")
      (assert-equal "View Smaller" (text-in screen :said)))))

;;; --- the tree while frames fail ---

(define-test while-frames-fail-the-tree-is-that-of-the-frame-shown ()
  ;; The machine interface and VoiceOver read the tree; while frames fail, the window shows the last
  ;; good frame, and the tree must be of it, so that what they press is where it is shown.
  (let ((core:*show-frame-errors* t)
        (*error-output* (make-broadcast-stream)))
    (let* ((screen (show 'make-breakable))
           (session (screen-session screen))
           (before (s:node-bounds (m:find-node session :id :mend))))
      (click screen :break)
      (assert-equal before (s:node-bounds (m:find-node session :id :mend)))
      ;; And a press on it through the machine interface mends the app.
      (m:click session :id :mend)
      (assert-false (search "failed" (all-text screen))))
    ;; Asked for first while frames fail, there is no good tree to give: the window says what failed.
    (let* ((screen (show 'make-breakable))
           (session (screen-session screen)))
      (click screen :break)
      (assert-true (search "The app failed in this frame"
                           (s:node-name (m:find-node session :role :static-text)))))))

;;; --- a design surface takes no input ---

(defvar *surface-log* '()
  "What the widgets inside MAKE-INERT-SURFACE's surface did, which should be nothing.")

(defun make-inert-surface ()
  (session-let ((outside ""))
    (lambda ()
      (column (:id :page :gap 8)
        (setf outside (text-field outside :id :outside))
        (design-surface (:id :canvas)
          (column (:id :design :gap 8)
            (when (button "Inner" :id :inner)
              (push :inner *surface-log*))
            ;; Each of these takes input whatever is under the pointer or has the keyboard.
            (when (shortcut #\k :shortcut)
              (push :shortcut *surface-log*))
            (when (dialog (:id :dialog :open t :title "A dialog")
                    (when (button "In the dialog" :id :in-dialog)
                      (push :in-dialog *surface-log*)))
              (push :escape *surface-log*))
            (when (canvas 60 40 (lambda (list context w h) (declare (ignore list context w h)))
                          :id :area :focusable t :autofocus t)
              (push :canvas *surface-log*))))))))

(define-test nothing-in-a-design-surface-takes-input-not-even-what-floats-or-asks-for-the-keyboard ()
  (setf *surface-log* '())
  (let* ((screen (show 'make-inert-surface))
         (session (screen-session screen)))
    ;; The canvas that asks for the keyboard is not given it.
    (assert-false (s:node-property (m:find-node session :id :area) :focused))
    ;; A shortcut and the dialog's Escape: taken by nothing in it.
    (m:press-key session :k :modifiers '(:shortcut))
    (m:press-key session :escape)
    ;; A press where the dialog's button is drawn: the dialog does not take the pointer.
    (click screen :in-dialog)
    (assert-equal '() *surface-log*)
    ;; And the dialog does not keep the keyboard: Tab goes to the field outside the surface.
    (m:press-key session :tab)
    (m:type-text session "q")
    (assert-equal "q" (s:node-value (m:find-node session :id :outside)))
    (assert-equal '() *surface-log*)))

;;; --- views: a design, and the code wired to it ---

(define-view t-login
  (:column :form (:gap 8)
   (:label :heading (:text "Sign in"))
   (:text-field :name nil)
   (:row :actions (:gap 8)
    (:button :go (:text "Go"))
    (:button :later (:text "Later")))
   (:column :recent nil)))

(defun make-wired-login ()
  (session-let ((name "") (presses 0))
    (lambda ()
      (column (:id :page :gap 8)
        (view t-login
          (label :heading :text (format nil "Hello ~a" name))
          (text-field :name :value name)
          (button :go :enabled (plusp (length name)) :on-press (incf presses))
          (column :recent :contents (label (format nil "~d" presses) :id :count)))
        (when (button "Clear" :id :clear)
          (setf name ""))))))

;; The same view twice, the second with an id of the code's for its outermost.
(defun make-two-logins ()
  (lambda ()
    (row (:id :page :gap 8)
      (view t-login)
      (view (t-login :id :second)))))

(defun widget-of (screen id &optional within)
  "The view and the widget of it that drew the box ID (inside the box WITHIN), from the frame shown:
two values, or NIL."
  (multiple-value-bind (x y w h) (if within
                                     (let ((node (m:find-node (screen-session screen) :id id
                                                                                      :within within)))
                                       (values-list (s:node-bounds node)))
                                     (core:lookup-target (screen-app screen) id))
    (let ((box (almighty-bolt/ui/inspection:box-at
                (almighty-bolt/ui/immediate:immediate-app-ui (screen-app screen))
                (+ x (/ w 2)) (+ y (/ h 2)))))
      (almighty-bolt/ui/views:view-widget box))))

(define-test what-is-on-the-screen-knows-the-view-and-the-widget-of-it-that-drew-it ()
  (let ((screen (show 'make-wired-login)))
    ;; A widget of the view, and a part of one (a button's words are the button).
    (assert-equal '(t-login :heading) (multiple-value-list (widget-of screen :heading)))
    (assert-equal '(t-login :go) (multiple-value-list (widget-of screen :go)))
    ;; What the code put in it (:contents) is the code's, not the view's.
    (assert-false (widget-of screen :count))
    ;; And what is outside the view is no view's.
    (assert-false (widget-of screen :clear)))
  ;; Drawn with an id of the code's, the outermost is still the view's outermost.
  (let ((screen (show 'make-two-logins)))
    (assert-equal '(t-login :heading)
                  (multiple-value-list (widget-of screen :heading :second)))
    ;; Its own box, in the gap between the heading and the field under it.
    (destructuring-bind (x y w h)
        (s:node-bounds (m:find-node (screen-session screen) :id :heading :within :second))
      (declare (ignore w))
      (let ((box (almighty-bolt/ui/inspection:box-at
                  (almighty-bolt/ui/immediate:immediate-app-ui (screen-app screen))
                  (+ x 1) (+ y h 4))))
        (assert-eql :second (almighty-bolt/ui/box:box-id box))
        (assert-equal '(t-login :form)
                      (multiple-value-list (almighty-bolt/ui/views:view-widget box)))))))

(define-test a-view-is-drawn-as-designed-and-does-what-the-code-wired-to-it ()
  (let* ((screen (show 'make-wired-login))
         (session (screen-session screen)))
    ;; An option worked out by the code, each frame.
    (assert-equal "Hello " (text-in screen :heading))
    ;; What is not wired is as the view has it.
    (assert-equal "Later" (text-in screen :later))
    (assert-true (s:node-property (m:find-node session :id :go) :disabled))
    ;; :value: typing sets the variable (the heading shows it), and the variable is what it shows.
    (m:type-text session "Ann" :id :name)
    (assert-equal "Hello Ann" (text-in screen :heading))
    (assert-false (s:node-property (m:find-node session :id :go) :disabled))
    (m:click session :id :clear)
    (assert-equal "" (s:node-value (m:find-node session :id :name)))
    ;; :on-press runs on a press, and :contents is drawn in its container.
    (m:type-text session "Bo" :id :name)
    (m:click session :id :go)
    (m:click session :id :go)
    (assert-equal "2" (text-in screen :count))
    (assert-true (m:find-node session :id :count :within :recent))))

(define-view t-rail
  (:row :rail (:gap 4 :cross-align :start)
   (:label :up (:text "Rail" :turn :up))
   (:label :down (:text "Rail" :turn :down))
   (:label :flat (:text "Rail"))))

(defun make-rail ()
  (lambda ()
    (view t-rail)))

(define-test a-views-label-can-be-turned ()
  (let ((screen (show 'make-rail)))
    (flet ((size (id) (mapcar #'round (cddr (bounds-of screen id)))))
      (assert-equal '(14 32) (size :up))
      (assert-equal core:+command-glyph-up+ (first (first (glyphs-in screen :up))))
      (assert-equal core:+command-glyph-down+ (first (first (glyphs-in screen :down))))
      (assert-equal '(32 14) (size :flat)))))

(define-test a-view-defined-again-is-drawn-without-the-code-being-compiled-again ()
  (let ((before (almighty-bolt/ui/views:find-view 't-login))
        (screen (show 'make-wired-login)))
    (flet ((define (form)
             (handler-bind ((warning #'muffle-warning))
               (almighty-bolt/ui/views:set-view 't-login form))))
      (unwind-protect
           (progn
             (assert-equal '() (define (subst "Not now" "Later" before :test #'equal)))
             (draw screen)
             (assert-equal "Not now" (text-in screen :later))
             ;; A design without a widget the code wires: said when it is defined, and an error
             ;; when it is drawn (which a window shows over its last good frame).
             (let ((problems (define (list :column :form '(:gap 8)
                                           '(:label :heading ()) '(:text-field :name ())
                                           '(:column :recent ())))))
               (assert-true (some (lambda (p) (search ":GO is wired" p)) problems) problems))
             (assert-error 'error (draw screen)))
        (define before)))))

;; An app's own widget, in the catalogue as the library's are.
(define-widget-entry :t-stars (:title "Stars"
                               :options ((:count :number 3) (:of :number 5))
                               :value :count)
  (row (:id id :gap 4)
    (dotimes (i (round of))
      (when (button (if (< i count) "*" ".") :id i)
        (when set-value (funcall set-value (1+ i)))))))

(define-view t-settings
  (:column :settings (:gap 8)
   (:slider :volume (:value 50))
   (:checkbox :mute (:label "Mute"))
   (:list-box :device (:items ("Speakers" "Headphones" "HDMI")))
   (:t-stars :rating nil)
   (:label :summary (:text "-"))))

(defun make-wired-settings ()
  (session-let ((volume 20) (mute nil) (device 0) (rating 2))
    (lambda ()
      (view t-settings
        (slider :volume :value volume)
        (checkbox :mute :value mute)
        (list-box :device :value device)
        (t-stars :rating :value rating)
        (label :summary :text (format nil "~d ~a ~d ~d" (round volume) (if mute "muted" "on")
                                      device rating))))))

(define-test every-widget-that-holds-a-value-can-be-wired-to-a-place-and-so-can-your-own ()
  (let* ((screen (show 'make-wired-settings))
         (session (screen-session screen)))
    (assert-equal "20 on 0 2" (text-in screen :summary))
    (m:set-value session 80 :id :volume)
    (m:set-value session t :id :mute)
    (m:set-value session 2 :id :device)
    (m:click session :id 3 :within :rating)
    (assert-equal "80 muted 2 4" (text-in screen :summary))
    ;; The app's own widget is in the catalogue, where a designer lists it.
    (assert-true (find :t-stars (almighty-bolt/ui/catalogue:catalogue)
                       :key #'almighty-bolt/ui/catalogue:entry-kind))))

(define-view t-person
  (:row :person (:gap 4)
   (:label :who nil)
   (:button :remove (:text "Remove"))))

(defun make-people ()
  (session-let ((removed "nobody"))
    (lambda ()
      (column (:id :people :gap 4)
        (dolist (person '("Ann" "Bo"))
          (view (t-person :id (intern (string-upcase person) :keyword))
            (label :who :text person)
            (button :remove :on-press (setf removed person))))
        (label (format nil "Removed ~a" removed) :id :removed)))))

(define-test one-view-can-be-drawn-more-than-once-in-a-container-each-wired-to-its-own ()
  (let* ((screen (show 'make-people))
         (session (screen-session screen)))
    (assert-equal "Ann" (s:node-name (m:find-node session :id :who :within :ann)))
    (assert-equal "Bo" (s:node-name (m:find-node session :id :who :within :bo)))
    (m:click session :id :remove :within :bo)
    (assert-equal "Removed Bo" (text-in screen :removed))
    (m:click session :id :remove :within :ann)
    (assert-equal "Removed Ann" (text-in screen :removed))))

(defun compiling (form)
  "What is said when FORM is compiled, as a user's code is: the errors and warnings, as strings."
  (let ((said '()))
    ;; SBCL reports an error in a macro's expansion as a condition of its own, which is not an
    ;; ERROR, so every condition is heard but the compiler's notes on speed.
    (handler-bind ((condition (lambda (condition)
                                (unless (typep condition 'sb-ext:compiler-note)
                                  (push (princ-to-string condition) said)
                                  (when (typep condition 'warning)
                                    (muffle-warning condition))))))
      (compile nil form))
    (nreverse said)))

(define-test wiring-that-does-not-fit-is-an-error-when-it-is-compiled ()
  (loop :for (wiring why) :in '(((button :nope) ":NOPE is wired, and the view has no widget")
                                ((text-field :go) ":GO is wired as a text-field, and in the view it is a button")
                                ((button :go :colour 3) "a button takes")
                                ((label :heading :on-press (print 1)) "a label takes")
                                ((slab :go) "no widget of the kind slab"))
        :do (let ((said (compiling `(lambda () (view t-login ,wiring)))))
              (assert-true (some (lambda (s) (search why s :test #'char-equal)) said) why said)))
  ;; Wiring that fits says nothing.
  (assert-equal '() (compiling '(lambda () (view t-login (button :go :on-press (print 1)))))))

(define-test a-view-file-compiles-while-code-loaded-before-does-not-fit-it ()
  ;; A view saved in the designer, its file compiled again (by ASDF, say) while code that wired the
  ;; old design is loaded: a style warning, not a failure, which would stop the system loading.
  (let ((source (merge-pathnames (format nil "view-~d.lisp" (random 1000000000))
                                 (uiop:temporary-directory)))
        (fasl (merge-pathnames (format nil "view-~d.fasl" (random 1000000000))
                               (uiop:temporary-directory))))
    (unwind-protect
         ;; The code that wires it is held (in a special variable, which the collector sees), so
         ;; it can still run, and it does not fit.
         (let ((*held-wiring* (handler-bind ((warning #'muffle-warning))
                         (almighty-bolt/ui/views:set-view 't-recompiled
                                                          '(:column :c () (:button :gone ())))
                         (compile nil '(lambda () (view t-recompiled (button :gone :on-press (print 1))))))))
           (with-open-file (out source :direction :output)
             (write-string "(in-package #:almighty-bolt/t/app) (almighty-bolt:define-view t-recompiled (:column :c ()))" out))
           ;; Not muffled: a warning muffled is not counted by COMPILE-FILE.
           (multiple-value-bind (output warnings failure)
               (let ((*error-output* (make-broadcast-stream)))
                 (compile-file source :output-file fasl))
             (declare (ignore output))
             (assert-true warnings)
             (assert-false failure)))
      (remhash 't-recompiled almighty-bolt/ui/views::*views*)
      (dolist (file (list source fasl))
        (when (probe-file file) (delete-file file))))))

(defvar *held-wiring* nil
  "Code that wires a view, held while a test needs it to be: a special variable, which the garbage
collector sees, where a local one that is not used again may not be.")

(defun wiring-compiled-elsewhere (form)
  "FORM compiled on a thread of its own, and the function returned. Compiled on this thread, what the
compiler made can stay on its stack, where the garbage collector takes it to be held."
  (sb-thread:join-thread
   (sb-thread:make-thread (lambda ()
                            (handler-bind ((warning #'muffle-warning))
                              (compile nil form))))))

(define-test wiring-of-code-compiled-again-is-forgotten-and-of-code-still-held-is-not ()
  ;; Code that wired :gone, compiled again without it: once the old code is gone, a view without
  ;; :gone fits. While the old code is held (it could still run), it does not.
  (unwind-protect
       (flet ((define (form)
                (handler-bind ((warning #'muffle-warning))
                  (almighty-bolt/ui/views:set-view 't-again form))))
         (define '(:column :c () (:button :gone ()) (:button :kept ())))
         (wiring-compiled-elsewhere '(lambda () (view t-again (button :gone) (button :kept))))
         (let ((*held-wiring* (wiring-compiled-elsewhere '(lambda () (view t-again (button :kept))))))
           (assert-equal '() (define '(:column :c () (:button :kept ())))))
         ;; Code that fits when it is compiled, and is held while the view loses its widget.
         (define '(:column :c () (:button :kept ()) (:button :also ())))
         (let ((*held-wiring* (wiring-compiled-elsewhere '(lambda () (view t-again (button :also))))))
           (assert-true (some (lambda (p) (search ":ALSO is wired" p))
                              (define '(:column :c () (:button :kept ())))))))
    (remhash 't-again almighty-bolt/ui/views::*views*)))

(define-test wiring-to-a-view-not-yet-defined-is-a-style-warning ()
  (let ((said (compiling '(lambda () (view t-not-defined (button :go))))))
    (assert-true (some (lambda (s) (search "Load the file that defines it" s)) said) said)))

;;; --- a frame that fails ---

(defun make-breakable ()
  (session-let ((align :start))
    (lambda ()
      (column (:id :page :gap 8 :main-align align)
        (label "Still here" :id :still)
        ;; :stretch is a cross-align; as a main-align, layout fails in every frame.
        (when (button "Break" :id :break)
          (setf align :stretch))
        (when (button "Mend" :id :mend)
          (setf align :start))))))

(defun all-text (screen)
  "Every character drawn, in order."
  (let ((list (screen-list screen)))
    (coerce (loop :for index :below (core:display-list-count list)
                  :when (= (core:display-list-kind list index) core:+command-glyph+)
                    :collect (code-char (round (core:display-list-parameter list index))))
            'string)))

(define-test a-window-whose-frame-fails-shows-the-last-good-one-and-can-be-mended ()
  ;; As a window's host makes its frames: the app's state makes layout fail in every frame, which
  ;; showed the error again on each move of the pointer and nothing else. The last good frame is
  ;; shown, with the error along the bottom; it is said once; and what was there still works.
  (let ((core:*show-frame-errors* t)
        (said (make-string-output-stream)))
    (let ((screen (show 'make-breakable))
          (*error-output* said))
      (click screen :break)
      (let ((text (all-text screen)))
        (assert-true (search "Still here" text) text)
        (assert-true (search "Frame failed: " text) text)
        (assert-true (search "STRETCH" text) text))
      (draw screen)
      (draw screen)
      ;; A press taken while it fails builds again before laying out; that is not a frame mended.
      (click screen :break)
      (let ((log (get-output-stream-string said)))
        (assert-eql 1 (count #\Newline log) log)
        (assert-true (search "STRETCH" log) log))
      (click screen :mend)
      (assert-false (search "failed" (all-text screen)))
      (assert-equal "Still here" (text-in screen :still))))
  ;; In a test or at the REPL, the error is the caller's, as before.
  (let ((screen (show 'make-breakable)))
    (assert-error 'error (click screen :break))))

;;; --- the app's own window ---

(defvar *seen-window* :unset
  "What THIS-WINDOW was in the last frame of MAKE-SEES-ITS-WINDOW's app.")

(defun make-sees-its-window ()
  (lambda ()
    (setf *seen-window* (this-window))
    (label "Mine" :id :mine)))

#+darwin
(define-test an-app-names-its-own-window ()
  ;; The window a host draws in is the host, as OPEN-WINDOW returns it, so what the app sees in its
  ;; frame can be closed with CLOSE-WINDOW or put a window BESIDE it (the smoke check does both in
  ;; real windows). With no host, in a test's context, and outside a frame, there is none.
  (objc:with-masked-float-traps
    (objc:with-autorelease-pool
      (let ((host (macos-host:make-host (make-instance 'core:app-instance) (device:default-device)
                                  target:+pixel-format-bgra8-unorm+ :capacity 1024 :scale 2))
            (instance (core:with-kept-state ((core:make-kept-state))
                        (app:make-app-instance 'make-sees-its-window))))
        (setf *seen-window* :unset)
        (draw-on-host host instance)
        (assert-eq host *seen-window*)
        (let ((other (macos-host:make-host (make-instance 'core:app-instance) (device:default-device)
                                     target:+pixel-format-bgra8-unorm+ :capacity 1024 :scale 2)))
          (draw-on-host other instance)
          (assert-eq other *seen-window*))
        (setf *seen-window* :unset)
        (show 'make-sees-its-window)
        (assert-eq nil *seen-window*)
        (assert-eq nil (this-window))))))

;;; --- the inspector ---
;;;
;;; The inspector is a window of its own. Here it is a second screen whose app looks at the first's
;;; app, as the window's does; a press in one is followed by a frame of the other, as a window
;;; that took input draws the others. What it asks to be done is noted, and done by the test with a
;;; session on the app's screen, as the window's thread does with a session on the app's window.

(defvar *asked* '() "What the inspector asked to be done and has not been, with its report function.")

(defstruct (inspecting (:constructor %make-inspecting (app panel))) app panel)

(defun inspect-app (app)
  "An inspector's screen, 700 points tall, looking at the screen APP."
  (let* ((state (core:make-kept-state))
         (instance (almighty-bolt/ui/immediate:make-immediate-app
                   (almighty-bolt/ui/inspector:make-inspector
                    (lambda () (screen-app app))
                    (lambda (action report)
                      (setf *asked* (append *asked* (list (cons action report))))))))
         (panel (%make-screen instance (fake:make-fake-context :width 360f0 :height 700f0)
                              (core:make-display-list :capacity 16384) state)))
    (draw panel)
    (draw app)
    (%make-inspecting app panel)))

(defun inspecting (constructor)
  "The app of CONSTRUCTOR, shown, and an inspector looking at it."
  (inspect-app (show constructor)))

(defun app-of (inspecting) (inspecting-app inspecting))
(defun panel-of (inspecting) (inspecting-panel inspecting))

(defun in-panel (inspecting function &rest arguments)
  "Do FUNCTION to the inspector's screen, and then draw the app's, as a window that took input draws
the others."
  (apply function (panel-of inspecting) arguments)
  (draw (app-of inspecting))
  (draw (panel-of inspecting)))

(defun in-app (inspecting function &rest arguments)
  (apply function (app-of inspecting) arguments)
  (draw (panel-of inspecting))
  (draw (app-of inspecting)))

(defun inspector-says (inspecting)
  (text-in (panel-of inspecting) :inspector))

(defun pick (inspecting id)
  "Pick the widget ID, and take the pointer from the app's window to the inspector's, as a hand does."
  (in-panel inspecting #'click :inspector-pick)
  (in-app inspecting #'click id)
  (in-app inspecting #'pointer :leave 0 0))

(defun do-asked (inspecting)
  "Do what the inspector asked for, and tell it what went wrong, as the window's thread does."
  (let ((asked *asked*))
    (setf *asked* '())
    (loop :for (action . report) :in asked
          :do (let ((message (m:perform-actions (screen-session (app-of inspecting)) (list action))))
                (when message (funcall report message))))
    (draw (app-of inspecting))
    (draw (panel-of inspecting))))

(defun draft-of (inspecting)
  (s:node-value (node-of (panel-of inspecting) :inspector-draft)))

(defun command-option-i (screen)
  (core:handle-event (screen-app screen)
                     (core:make-key-event :timestamp 0 :kind :down :logical-key #\i
                                          :modifiers (logior core:+modifier-shortcut+
                                                             #+darwin core:+modifier-alt+
                                                             #-darwin core:+modifier-shift+)))
  (draw screen))

(defvar *own-i* 0)

(defun make-own-i ()
  "An app whose own shortcut is Command-Option-I."
  (lambda ()
    (when (shortcut #\i :shortcut #+darwin :option #-darwin :shift) (incf *own-i*))
    (label "I" :id :i)))

(define-test command-option-i-opens-the-inspector-only-while-the-app-is-developed ()
  (let* ((opened '())
         (almighty-bolt/ui/inspection:*inspector-opener* (lambda (instance) (push instance opened)))
         (*own-i* 0))
    ;; An app that is delivered: the keys are its own. (OPEN-APP, run from a REPL before the tests,
    ;; leaves *DEVELOPMENT* true.)
    (let ((screen (let ((app:*development* nil)) (show 'make-own-i))))
      (command-option-i screen)
      (assert-eql 1 *own-i*)
      (assert-eq '() opened))
    ;; One that is developed: they open (or close) the inspector of its window, and the app does not
    ;; see them.
    (let* ((screen (let ((app:*development* t)) (show 'make-own-i))))
      (command-option-i screen)
      (assert-eql 1 *own-i*)
      (assert-equal (list (screen-app screen)) opened))))

(define-test the-inspector-picks-a-widget-instead-of-pressing-it-and-says-what-it-is ()
  (let ((*asked* '())
        (both (inspecting 'counter:make-counter)))
    (assert-true (search "Press Pick" (inspector-says both)))
    (in-panel both #'click :inspector-pick)
    (assert-true (search "Press a widget" (inspector-says both)))
    (in-app both #'click :count-button)
    ;; Picked, and not pressed.
    (assert-equal "0" (text-in (app-of both) :count))
    (let ((says (inspector-says both)))
      (dolist (line '("Kind: button" "Role: button" "Id: :count-button" "Name: Count"
                      "Theme: :dark" "Enabled"))
        (assert-true (search line says) line says)))
    (let ((app (app-of both)))
      (multiple-value-bind (x y width height) (core:lookup-target (screen-app app) :count-button)
        (assert-true (search (format nil "At: ~d, ~d" (round x) (round y)) (inspector-says both)))
        (assert-true (search (format nil "Size: ~d by ~d" (round width) (round height))
                             (inspector-says both)))
        ;; Outlined in the app's window, in the inspector's ring colour, just inside each edge.
        (let ((ring (theme-setting (find-theme :dark) :ring)))
          (assert-eql ring (color-at app (+ x (/ width 2)) (+ y 1)))
          (assert-eql ring (color-at app (+ x (/ width 2)) (+ y height -1)))
          (assert-eql ring (color-at app (+ x 1) (+ y (/ height 2))))
          (assert-eql ring (color-at app (+ x width -1) (+ y (/ height 2)))))))
    ;; An agent or a screen reader sees the app, and nothing of the outline.
    (let ((tree (core:accessibility-tree (screen-app (app-of both)))))
      (assert-true (s:find-nodes tree :id :count-button))
      (assert-false (s:find-nodes tree :id :inspector-picked)))
    ;; The pick is done: the next press is the app's.
    (in-app both #'click :count-button)
    (assert-equal "1" (text-in (app-of both) :count))))

(define-test a-pick-is-input-its-frame-took-so-the-inspector-is-drawn-after-it ()
  ;; A window draws the others after a frame that built again because it took input; the press
  ;; that picks is taken before the app's function, and must count as that too.
  (let* ((*asked* '())
         (both (inspecting 'counter:make-counter))
         (app (app-of both)))
    (in-panel both #'click :inspector-pick)
    (multiple-value-bind (x y w h) (core:lookup-target (screen-app app) :count-button)
      (pointer app :move (+ x (/ w 2)) (+ y (/ h 2)))
      (core:handle-event (screen-app app)
                         (core:make-pointer-event :timestamp 0 :kind :down :x (float (+ x (/ w 2)) 1d0)
                                                  :y (float (+ y (/ h 2)) 1d0) :button 0 :buttons 1
                                                  :click-count 1))
      (assert-true (> (core:settle-frame (screen-app app) (screen-context app) (screen-list app))
                      1)))
    (draw (panel-of both))
    (assert-true (search "Id: :count-button" (inspector-says both)))))

(defun make-two-labels ()
  "Two labels, which take no pointer: nothing is hot over them."
  (lambda ()
    (column (:gap 20)
      (label "Upper" :id :upper)
      (label "Lower" :id :lower))))

(define-test while-the-inspector-picks-every-move-of-the-pointer-asks-for-a-frame ()
  ;; A window draws when an event asks it to. A move from one label to another changes nothing the
  ;; app sees, and asks for no frame; while the inspector picks, the outline goes with the pointer,
  ;; and the move must ask for one, as must the pointer leaving for the inspector's window.
  (let* ((*asked* '())
         (both (inspecting 'make-two-labels))
         (app (app-of both))
         (instance (screen-app app)))
    (flet ((move-to (id)
             (multiple-value-bind (x y w h) (core:lookup-target instance id)
               (core:handle-event instance (core:make-pointer-event
                                           :timestamp 0 :kind :move :x (float (+ x (/ w 2)) 1d0)
                                           :y (float (+ y (/ h 2)) 1d0) :button nil :buttons 0
                                           :click-count 0))))
           (leave ()
             (core:handle-event instance (core:make-pointer-event :timestamp 0 :kind :leave :x 0d0
                                                                 :y 0d0 :button nil :buttons 0
                                                                 :click-count 0))))
      (move-to :upper)
      (draw app)
      (assert-false (move-to :lower))
      (draw app)
      (in-panel both #'click :inspector-pick)
      (move-to :upper)
      (draw app)
      (assert-true (move-to :lower))
      (draw app)
      (multiple-value-bind (x y) (core:lookup-target instance :lower)
        (assert-eql (theme-setting (find-theme :dark) :ring) (color-at app (+ x 1) (+ y 1))))
      (assert-true (leave))
      (draw app)
      ;; Gone with the pointer.
      (multiple-value-bind (x y) (core:lookup-target instance :lower)
        (assert-false (eql (theme-setting (find-theme :dark) :ring) (color-at app (+ x 1) (+ y 1))))))))

(define-test escape-stops-the-inspector-picking-in-either-window ()
  (let ((*asked* '())
        (both (inspecting 'counter:make-counter)))
    (in-panel both #'click :inspector-pick)
    (in-app both #'key #\Escape)
    (assert-true (search "Press Pick" (inspector-says both)))
    (in-app both #'click :count-button)
    (assert-equal "1" (text-in (app-of both) :count))
    (in-panel both #'click :inspector-pick)
    (in-panel both #'key #\Escape)
    (assert-true (search "Press Pick" (inspector-says both)))
    (in-app both #'click :count-button)
    (assert-equal "2" (text-in (app-of both) :count))))

(define-test the-inspector-picks-in-a-dialog ()
  (let ((*asked* '())
        (both (inspecting 'make-confirm)))
    (draw (app-of both))
    (pick both :delete)
    (assert-equal "none, 0 behind" (text-in (app-of both) :answer))
    (assert-true (search "Name: Delete" (inspector-says both)))))

(define-test what-the-inspector-picked-is-picked-still-when-the-app-is-made-again ()
  (let ((*asked* '())
        (both (inspecting 'counter:make-counter)))
    (pick both :count-button)
    (let* ((app (app-of both))
           (new (core:with-kept-state ((screen-state app))
                  (app:make-app-instance 'counter:make-counter))))
      (core:inherit-state new (screen-app app))
      (setf (screen-app app) new)
      (draw app)
      (draw (panel-of both))
      (assert-true (search "Id: :count-button" (inspector-says both)) (inspector-says both)))))

(defun make-twins ()
  "Two buttons the same size, one under the other."
  (lambda ()
    (column (:gap 20)
      (button "One" :id :one)
      (button "Two" :id :two))))

(define-test picked-again-the-outline-goes-to-the-new-one ()
  (let* ((*asked* '())
         (both (inspecting 'make-twins))
         (app (app-of both))
         (ring (theme-setting (find-theme :dark) :ring)))
    (in-panel both #'click :inspector-pick)
    ;; While it picks, the outline is on what the pointer is over, and goes with it.
    (flet ((over (id)
             (multiple-value-bind (x y w h) (core:lookup-target (screen-app app) id)
               (pointer app :move (+ x (/ w 2)) (+ y (/ h 2)))
               (values x y)))
           (outlined-p (x y) (eql ring (color-at app (+ x 1) (+ y 1)))))
      (multiple-value-bind (x y) (over :one)
        (assert-true (outlined-p x y)))
      (multiple-value-bind (x y) (over :two)
        (assert-true (outlined-p x y)))
      (multiple-value-bind (x y) (core:lookup-target (screen-app app) :one)
        (assert-false (outlined-p x y))))
    (in-app both #'click :one)
    (pick both :two)
    (assert-true (search "Id: :two" (inspector-says both)))
    (multiple-value-bind (x y) (core:lookup-target (screen-app app) :two)
      (assert-eql ring (color-at app (+ x 1) (+ y 1))))
    (multiple-value-bind (x y) (core:lookup-target (screen-app app) :one)
      (assert-false (eql ring (color-at app (+ x 1) (+ y 1)))))))

(defun make-heading-over-lines ()
  "A heading over a scroll container of many lines."
  (lambda ()
    (column (:gap 0)
      (label "Heading" :id :heading)
      (scroll (:id :lines :height 100)
        (column (:gap 0)
          (dotimes (i 40) (label (format nil "Line ~d" i) :id i)))))))

(define-test the-inspector-picks-what-shows-not-what-is-scrolled-out-of-sight-under-it ()
  (let* ((*asked* '())
         (both (inspecting 'make-heading-over-lines)))
    ;; Scrolled down, the first lines are above the container's window, where the heading is.
    (m:scroll (screen-session (app-of both)) :id :lines :dy -5)
    (assert-true (plusp (offset-of (app-of both) :lines)))
    (pick both :heading)
    (assert-true (search "Name: Heading" (inspector-says both)) (inspector-says both))))

(define-test the-inspector-presses-a-button-as-a-hand-does-after-the-frame ()
  (let ((*asked* '())
        (both (inspecting 'counter:make-counter)))
    (pick both :count-button)
    (in-panel both #'click :inspector-press)
    ;; Asked for, by its id, once (another frame does not ask again), and not done in the frame.
    (draw (panel-of both))
    (assert-equal '((:op :click :id :count-button)) (mapcar #'car *asked*))
    (assert-equal "0" (text-in (app-of both) :count))
    (do-asked both)
    (assert-equal "1" (text-in (app-of both) :count))))

(define-test the-inspector-types-what-it-is-given-into-a-field ()
  (let ((*asked* '())
        (both (inspecting 'todo:make-todo)))
    (pick both :draft)
    (in-panel both #'click :inspector-draft)
    (in-panel both #'type-text "Milk")
    ;; Typed into the inspector's field, not the app's.
    (assert-equal "" (s:node-value (node-of (app-of both) :draft)))
    (in-panel both #'click :inspector-set)
    (do-asked both)
    (assert-equal "Milk" (s:node-value (node-of (app-of both) :draft)))))

(define-test the-inspector-sets-a-slider-and-says-when-what-it-was-given-is-not-a-number ()
  (let ((*asked* '())
        (both (inspecting 'make-whole-slider)))
    (pick both :whole)
    ;; The field has the slider's value to start with.
    (assert-equal "5.0" (draft-of both))
    (in-panel both #'click :inspector-draft)
    (in-panel both #'key #\a :shortcut)
    (in-panel both #'type-text "lots")
    (in-panel both #'click :inspector-set)
    (assert-true (search "\"lots\" is not a number." (inspector-says both)))
    (assert-eq '() *asked*)
    (in-panel both #'click :inspector-draft)
    (in-panel both #'key #\a :shortcut)
    (in-panel both #'type-text "3")
    (in-panel both #'click :inspector-set)
    (do-asked both)
    (assert-equal "3" (text-in (app-of both) :whole-value))))

(define-test the-inspector-says-why-what-it-asked-for-could-not-be-done ()
  (let ((*asked* '())
        (both (inspecting 'make-locked)))
    (pick both :volume)
    (in-panel both #'click :inspector-draft)
    (in-panel both #'key #\a :shortcut)
    (in-panel both #'type-text "50")
    (in-panel both #'click :inspector-set)
    (do-asked both)
    (assert-true (search "is disabled" (inspector-says both)) (inspector-says both))
    (assert-eql 10d0 (s:node-value (node-of (app-of both) :volume)))))

(define-test the-inspector-chooses-an-option-of-a-choice ()
  (let ((*asked* '())
        (both (inspecting 'make-settings)))
    (pick both :delivery)
    (in-panel both #'click '(:inspector-option 2))
    (do-asked both)
    (assert-equal "Collect" (s:node-value (node-of (app-of both) :delivery)))))

(define-test the-inspector-chooses-a-row-of-a-dropdown-by-its-words ()
  (let ((*asked* '())
        (both (inspecting 'make-picker)))
    (pick both :size)
    (in-panel both #'click '(:inspector-option 2))
    (assert-equal '((:op :set-value :value "Large" :id :size)) (mapcar #'car *asked*))
    (do-asked both)
    (assert-equal "Large" (s:node-value (node-of (app-of both) :size)))))

(defun make-inked ()
  "A button in the window's theme, one in the theme :test-ink, and one in a theme with no name."
  (lambda ()
    (column (:gap 10)
      (button "Plain" :id :plain-ink)
      (with-theme (:test-ink)
        (button "Inked" :id :inked))
      (with-theme ((make-theme :accent "#808020"))
        (button "Nameless" :id :nameless)))))

(defun type-into (inspecting id text)
  (in-panel inspecting #'click id)
  (in-panel inspecting #'key #\a :shortcut)
  (in-panel inspecting #'type-text text))

(defun change-theme (inspecting setting value)
  (type-into inspecting :inspector-setting setting)
  (type-into inspecting :inspector-setting-value value)
  (in-panel inspecting #'click :inspector-change-theme))

(define-test the-inspector-changes-a-setting-of-the-theme-a-widget-is-drawn-in ()
  (define-theme :test-ink (:base :light) :accent "#20a090")
  (let* ((*asked* '())
         (both (inspecting 'make-inked))
         (plain (middle-color (show 'make-inked) :plain-ink)))
    (pick both :inked)
    (type-into both :inspector-setting "accent")
    (assert-true (search ":accent is #20a090 now." (inspector-says both)) (inspector-says both))
    (type-into both :inspector-setting-value "#c06030")
    (in-panel both #'click :inspector-change-theme)
    ;; The theme is defined again, and what is drawn in it is drawn so; the rest is not.
    (assert-eql (parse-color "#c06030") (middle-color (app-of both) :inked))
    (assert-eql plain (middle-color (app-of both) :plain-ink))
    ;; On its own base, with what it was given otherwise, written down as so.
    (let ((form (theme-form (find-theme :test-ink))))
      (assert-equal '(:base :light) (third form))
      (assert-equal "#c06030" (getf (cdddr form) :accent)))
    (assert-true (search "\"#c06030\"" (text-in (panel-of both) :inspector-theme-form)))))

(define-test the-inspector-says-what-is-wrong-with-a-change-to-a-theme ()
  (define-theme :test-ink (:base :light) :accent "#20a090")
  (let ((*asked* '())
        (both (inspecting 'make-inked)))
    (pick both :inked)
    (change-theme both "acent" "#c06030")
    (assert-true (search "no setting called \"acent\"" (inspector-says both)))
    (change-theme both "accent" "nope")
    (assert-true (search "is not a colour" (inspector-says both)))
    (change-theme both "row-height" "tall")
    (assert-true (search "takes a number" (inspector-says both)))
    (assert-eql (parse-color "#20a090") (theme-setting (find-theme :test-ink) :accent))))

(define-test a-theme-with-no-name-cannot-be-changed-in-the-inspector ()
  (define-theme :test-ink (:base :light) :accent "#20a090")
  (let ((*asked* '())
        (both (inspecting 'make-inked)))
    (pick both :nameless)
    (assert-true (search "a theme with no name" (inspector-says both)))
    (assert-false (core:lookup-target (screen-app (panel-of both)) :inspector-change-theme))))

(define-test the-inspector-is-drawn-in-the-theme-it-was-opened-in-when-that-theme-changes ()
  (let ((dark (find-theme :dark)))
    (unwind-protect
         (let ((*asked* '())
               (both (inspecting 'make-inked)))
           (pick both :plain-ink)
           (change-theme both "button" "#ff0000")
           ;; The app's button, in the window's theme, changes; the inspector's does not.
           (assert-eql (parse-color "#ff0000") (middle-color (app-of both) :plain-ink))
           (assert-eql (theme-setting dark :button) (middle-color (panel-of both) :inspector-pick)))
      (setf (gethash :dark theme::*themes*) dark))))


;;; --- what Narrator reads, through UI Automation's providers ---
;;;
;;; The app is drawn as above and given a bridge as the Windows host gives one, with no window: every
;;; place is the app's in points, times the scale (2 here). Everything is then asked as UI Automation
;;; asks it, through the providers' tables of methods: the window's element and its children
;;; (Navigate), each one's properties, its control patterns, and what they do. What Narrator does
;;; with the answers is for a person to try. The numbers are uiautomationcore.h's and
;;; uiautomationclient.h's.

#+win32
(defparameter *uia-interfaces*
  ;; Each interface's id, as DEFINE_GUID writes it.
  '((:simple #xd6dd68d1 #x86fd #x4332 #x86 #x66 #x9a #xbe #xde #xa2 #xd2 #x4c)
    (:simple-2 #xa0a839a9 #x8da1 #x4a82 #x80 #x6a #x8e #x0d #x44 #xe7 #x9f #x56)
    (:fragment #xf7063da8 #x8359 #x439c #x92 #x97 #xbb #xc5 #x29 #x9a #x7d #x87)
    (:fragment-root #x620ce2a5 #xab8f #x40a9 #x86 #xcb #xde #x3c #x75 #x59 #x9b #x58)))

#+win32
(defparameter *uia-patterns*
  '(:invoke 10000 :value 10002 :range-value 10003 :expand-collapse 10005 :selection-item 10010
    :toggle 10015))

#+win32
(defparameter *uia-properties*
  '(:control-type 30003 :name 30005 :has-keyboard-focus 30008 :keyboard-focusable 30009
    :enabled 30010 :automation-id 30011 :help 30013))

#+win32
(defun uia-as (element interface)
  "ELEMENT's INTERFACE (a key of *UIA-INTERFACES*), asked for as a client asks, or NIL if it has none."
  (destructuring-bind (d1 d2 d3 &rest d4) (rest (assoc interface *uia-interfaces*))
    (cffi:with-foreign-objects ((iid :uint8 16) (out :pointer))
      (setf (cffi:mem-ref iid :uint32 0) d1 (cffi:mem-ref iid :uint16 4) d2 (cffi:mem-ref iid :uint16 6) d3)
      (loop :for byte :in d4 :for offset :from 8 :do (setf (cffi:mem-ref iid :uint8 offset) byte))
      (setf (cffi:mem-ref out :pointer) (cffi:null-pointer))
      (and (zerop (com:com-call element 0 :int32 :pointer iid :pointer out))
           (cffi:mem-ref out :pointer)))))

#+win32
(defmacro uia-out (element slot &rest types-and-arguments)
  "What the method in SLOT of ELEMENT writes to its last argument, a pointer, and the HRESULT: the
pointer is NIL if it is null or the call failed."
  (let ((out (gensym "OUT")) (result (gensym "RESULT")) (pointer (gensym "POINTER")))
    `(cffi:with-foreign-object (,out :pointer)
       (setf (cffi:mem-ref ,out :pointer) (cffi:null-pointer))
       (let ((,result (com:com-call ,element ,slot :int32 ,@types-and-arguments :pointer ,out)))
         (values (let ((,pointer (cffi:mem-ref ,out :pointer)))
                   (and (zerop ,result) (not (cffi:null-pointer-p ,pointer)) ,pointer))
                 ,result)))))

#+win32
(defun uia-root (reader)
  (uia:root-element (reader-bridge reader)))

#+win32
(defun uia-navigate (element direction)
  "The element in DIRECTION (:parent, :next, :previous, :first-child, :last-child) of ELEMENT, as its
IRawElementProviderSimple, or NIL."
  (let ((found (uia-out (uia-as element :fragment) 3
                        :int32 (position direction '(:parent :next :previous :first-child :last-child)))))
    (and found (uia-as found :simple))))

#+win32
(defun uia-children (element)
  (loop :for child = (uia-navigate element :first-child) :then (uia-navigate child :next)
        :while child
        :collect child))

#+win32
(defun variant-value (variant)
  "What the VARIANT at VARIANT holds: NIL for nothing, a string, an integer, a double, T or :FALSE."
  (case (cffi:mem-ref variant :uint16 0)
    (0 nil)
    (8 (let ((bstr (cffi:mem-ref variant :pointer 8)))
         (cffi:foreign-string-to-lisp bstr :count (cffi:mem-ref bstr :uint32 -4) :encoding :utf-16le)))
    (3 (cffi:mem-ref variant :int32 8))
    (5 (cffi:mem-ref variant :double 8))
    (11 (if (zerop (cffi:mem-ref variant :int16 8)) :false t))
    (t :something-else)))

#+win32
(defun uia-says (element property)
  "ELEMENT's PROPERTY (a key of *UIA-PROPERTIES*), and the HRESULT of asking."
  (cffi:with-foreign-object (variant :uint8 24)
    (dotimes (i 24) (setf (cffi:mem-aref variant :uint8 i) 0))
    (let ((result (com:com-call element 5 :int32 :int32 (getf *uia-properties* property) :pointer variant)))
      (multiple-value-prog1 (values (and (zerop result) (variant-value variant)) result)
        (cffi:foreign-funcall "VariantClear" :pointer variant :int32)))))

#+win32
(defun uia-named (reader id)
  "The element, anywhere under the window's, whose AutomationId is ID's."
  (let ((name (string-downcase (princ-to-string id))))
    (labels ((search-in (element)
               (dolist (child (uia-children element))
                 (when (equal name (uia-says child :automation-id))
                   (return-from uia-named child))
                 (search-in child))))
      (search-in (uia-root reader))
      nil)))

#+win32
(defun uia-pattern (element pattern)
  "ELEMENT's control PATTERN (a key of *UIA-PATTERNS*), or NIL if it does not have it."
  (uia-out element 4 :int32 (getf *uia-patterns* pattern)))

#+win32
(defun pattern-of (element pattern)
  (or (uia-pattern element pattern)
      (error "~a has no ~a pattern." (uia-says element :automation-id) pattern)))

#+win32
(defmacro uia-do (element pattern slot &rest types-and-arguments)
  "Call the method in SLOT of ELEMENT's PATTERN: its HRESULT."
  `(com:com-call (pattern-of ,element ,pattern) ,slot :int32 ,@types-and-arguments))

#+win32
(defun uia-read (element pattern slot type)
  "What the property method in SLOT of ELEMENT's PATTERN gives, of TYPE (:int32, :double, :pointer)."
  (let ((provider (pattern-of element pattern)))
    (cffi:with-foreign-object (out :uint64)
      (setf (cffi:mem-ref out :uint64) 0)
      (assert (zerop (com:com-call provider slot :int32 :pointer out)))
      (cffi:mem-ref out type))))

#+win32
(defun uia-value (element)
  "The Value pattern's Value: a field's text."
  (let ((bstr (uia-read element :value 4 :pointer)))
    (prog1 (cffi:foreign-string-to-lisp bstr :count (cffi:mem-ref bstr :uint32 -4) :encoding :utf-16le)
      (cffi:foreign-funcall "SysFreeString" :pointer bstr :void))))

#+win32
(defun uia-set-value (element text)
  "The Value pattern's SetValue with TEXT: its HRESULT."
  (let ((bstr (cffi:with-foreign-string (wide text :encoding :utf-16le)
                (cffi:foreign-funcall "SysAllocString" :pointer wide :pointer))))
    (unwind-protect (uia-do element :value 3 :pointer bstr)
      (cffi:foreign-funcall "SysFreeString" :pointer bstr :void))))

#+win32
(defun uia-rectangle (element)
  "Where ELEMENT is on the screen, in pixels: left, top, width and height."
  (cffi:with-foreign-object (rect :double 4)
    (assert (zerop (com:com-call (uia-as element :fragment) 5 :int32 :pointer rect)))
    (loop :for i :below 4 :collect (cffi:mem-aref rect :double i))))

#+win32
(defun uia-runtime-id (element)
  "ELEMENT's runtime id, as a list of numbers."
  (let ((array (uia-out (uia-as element :fragment) 4)))
    (and array
         ;; A SAFEARRAY: its data at 16, and its first bound's count at 24.
         (prog1 (loop :for i :below (cffi:mem-ref array :uint32 24)
                      :collect (cffi:mem-aref (cffi:mem-ref array :pointer 16) :int32 i))
           (cffi:foreign-funcall "SafeArrayDestroy" :pointer array :int32)))))

#+win32
(defun hand (screen x y button)
  "A press and release of BUTTON (0, or 1 the secondary) at X, Y, the pointer moved there first, and
the frames that follow: what the host's press does."
  (dolist (spec (list (list :move nil 0 0) (list :down button (if (zerop button) 1 2) 1) (list :up button 0 1)))
    (destructuring-bind (kind button buttons clicks) spec
      (core:handle-event (screen-app screen)
                         (core:make-pointer-event :timestamp 0 :kind kind :x (float x 1d0) :y (float y 1d0)
                                                  :button button :buttons buttons :click-count clicks))))
  (dotimes (i 4) (draw screen)))

#+win32
(defun call-with-uia-reader (screen function)
  "Call FUNCTION with a reader of SCREEN whose bridge is UI Automation's, as the Windows host makes it
(no window), says that a client is listening and notes what it is asked to post."
  (let* ((bridge (uia:make-bridge
                  (cffi:null-pointer)
                  :tree (lambda () (core:accessibility-tree (screen-app screen)))
                  :press (lambda (x y) (hand screen x y 0))
                  :secondary-press (lambda (x y) (hand screen x y 1))
                  :type-text (lambda (x y text)
                               (hand screen x y 0)
                               (dolist (kind '(:down :up))
                                 (core:handle-event (screen-app screen)
                                                    (core:make-key-event :timestamp 0 :kind kind :logical-key #\a
                                                                         :modifiers core:+modifier-shortcut+)))
                               (core:handle-event (screen-app screen) (core:make-text-input-event :timestamp 0 :text text))
                               (dotimes (i 4) (draw screen)))
                  :scale (constantly 2)))
         (reader (make-reader nil nil bridge screen)))
    (setf (screen-reader:bridge-assistive bridge) (constantly t)
          (screen-reader:bridge-poster bridge) (lambda (element kind &optional elements)
                                                 (push (if elements (list element kind elements) (list element kind))
                                                       (reader-told reader)))
          (screen-reader:bridge-announcer bridge) (lambda (target text)
                                                    (declare (ignore target))
                                                    (push text (reader-spoken reader)))
          (screen-after-draw screen)
          (lambda ()
            (screen-reader:frame-presented bridge (core:accessibility-stamp (screen-app screen)))))
    (unwind-protect (funcall function reader)
      (setf (screen-after-draw screen) nil)
      (uia:release-bridge bridge))))

#+win32
(defmacro with-uia-reader ((reader screen) &body body)
  `(call-with-uia-reader ,screen (lambda (,reader) ,@body)))

#+win32
(defconstant +uia-not-enabled+ (- #x80040200 #x100000000) "UIA_E_ELEMENTNOTENABLED.")
#+win32
(defconstant +uia-not-available+ (- #x80040201 #x100000000) "UIA_E_ELEMENTNOTAVAILABLE.")

#+win32
(define-test ui-automation-reads-the-counter-as-a-text-and-a-button ()
  (let ((screen (show 'counter:make-counter)))
    (with-uia-reader (reader screen)
      (assert-equal 2 (length (uia-children (uia-root reader))))
      (let ((count (uia-named reader :count))
            (button (uia-named reader :count-button)))
        (assert-equal 50020 (uia-says count :control-type))     ; Text
        (assert-equal "0" (uia-says count :name))
        (assert-equal 50000 (uia-says button :control-type))    ; Button
        (assert-equal "Count" (uia-says button :name))
        (assert-eql t (uia-says button :enabled))
        ;; Each with the patterns that work it, and not others.
        (assert-true (uia-pattern button :invoke))
        (assert-false (uia-pattern button :toggle))
        (assert-false (uia-pattern count :invoke))
        ;; The window's element is their parent, and they are siblings.
        (assert-equal "count-button" (uia-says (uia-navigate count :next) :automation-id))
        (assert-equal "count" (uia-says (uia-navigate button :previous) :automation-id))
        (assert-false (uia-navigate (uia-navigate count :parent) :parent))))))

#+win32
(define-test invoke-presses-the-button-as-a-hand-does-and-the-count-is-read-again ()
  (let ((screen (show 'counter:make-counter)))
    (with-uia-reader (reader screen)
      (let ((button (uia-named reader :count-button)))
        (assert-equal 0 (uia-do button :invoke 3))
        (assert-equal "1" (uia-says (uia-named reader :count) :name))
        (uia-do button :invoke 3)
        (uia-do button :invoke 3)
        (assert-equal "3" (uia-says (uia-named reader :count) :name))
        (assert-equal "3" (text-in screen :count))))))

#+win32
(define-test ui-automation-has-each-element-where-its-widget-is-in-pixels ()
  (let ((screen (show 'counter:make-counter)))
    (with-uia-reader (reader screen)
      (dolist (id '(:count :count-button))
        (multiple-value-bind (x y width height) (core:lookup-target (screen-app screen) id)
          (assert-equal (mapcar (lambda (v) (float (* 2 v) 1d0)) (list x y width height))
                        (uia-rectangle (uia-named reader id))
                        id)))
      ;; A point finds what is under it, and the window where nothing is.
      (multiple-value-bind (x y width height) (core:lookup-target (screen-app screen) :count-button)
        (let ((root (uia-as (uia-root reader) :fragment-root)))
          (assert-equal "count-button"
                        (uia-says (uia-as (uia-out root 3 :double (float (* 2 (+ x (/ width 2))) 1d0)
                                                   :double (float (* 2 (+ y (/ height 2))) 1d0))
                                          :simple)
                                  :automation-id))
          (assert-false (uia-says (uia-as (uia-out root 3 :double 5000d0 :double 5000d0) :simple)
                                  :automation-id)))))))

#+win32
(define-test ui-automation-keeps-the-same-elements-and-ids-from-frame-to-frame-and-reload-to-reload ()
  (let ((screen (show 'counter:make-counter)))
    (with-uia-reader (reader screen)
      (let* ((button (uia-named reader :count-button))
             (id (uia-runtime-id button)))
        (assert-equal 2 (length id))
        (uia-do button :invoke 3)
        (assert-true (cffi:pointer-eq button (uia-named reader :count-button)))
        (assert-equal id (uia-runtime-id (uia-named reader :count-button)))
        (assert-false (equal id (uia-runtime-id (uia-named reader :count))))
        (let ((new (core:with-kept-state ((screen-state screen))
                     (app:make-app-instance 'counter:make-counter))))
          (core:inherit-state new (screen-app screen))
          (setf (screen-app screen) new)
          (draw screen))
        (assert-equal id (uia-runtime-id (uia-named reader :count-button)))
        (assert-equal "1" (uia-says (uia-named reader :count) :name))))))

#+win32
(define-test a-disabled-button-says-so-to-ui-automation-and-refuses-invoke ()
  (let ((screen (show 'make-disabled)))
    (with-uia-reader (reader screen)
      (let ((button (uia-named reader :nope)))
        (assert-eq :false (uia-says button :enabled))
        (assert-equal +uia-not-enabled+ (uia-do button :invoke 3))
        (assert-equal '() (told reader))))))

#+win32
(define-test an-element-whose-widget-went-away-answers-ui-automation-that-it-is-not-there ()
  (let ((screen (show 'make-vanishing)))
    (with-uia-reader (reader screen)
      (let ((here (uia-named reader :here))
            (provider (uia-pattern (uia-named reader :here) :invoke)))
        (uia-do (uia-named reader :next) :invoke 3)
        (assert-true (uia-named reader :there))
        (assert-equal +uia-not-available+ (nth-value 1 (uia-says here :name)))
        (assert-equal +uia-not-available+ (com:com-call provider 3 :int32))
        (assert-false (uia-navigate here :next))))))

#+win32
(define-test ui-automation-reads-a-field-and-check-boxes-and-types-into-the-field ()
  (let ((screen (show 'todo:make-todo)))
    (with-uia-reader (reader screen)
      (let ((field (uia-named reader :draft))
            (read-me (uia-named reader 1))
            (open-window (uia-named reader 2)))
        (assert-equal 50004 (uia-says field :control-type))      ; Edit
        (assert-equal "" (uia-value field))
        (assert-eql t (uia-says field :keyboard-focusable))
        (assert-equal 50002 (uia-says read-me :control-type))    ; CheckBox
        (assert-equal "Read the README" (uia-says read-me :name))
        (assert-equal 1 (uia-read read-me :toggle 4 :int32))     ; ToggleState_On
        (assert-equal 0 (uia-read open-window :toggle 4 :int32))
        ;; SetValue types in place of what the field held.
        (assert-equal 0 (uia-set-value field "Feed the cat"))
        (assert-equal "Feed the cat" (uia-value field))
        (assert-equal 0 (uia-set-value field "Feed the dog"))
        (assert-equal "Feed the dog" (uia-value field))
        (assert-equal 0 (uia-do open-window :toggle 3))
        (assert-equal 1 (uia-read open-window :toggle 4 :int32))
        (assert-equal "1 left" (text-in screen :left))
        ;; Not a field: SetValue is not for it.
        (assert-false (uia-pattern read-me :value))))))

#+win32
(define-test ui-automation-gives-a-field-the-keyboard-and-says-where-the-keyboard-is ()
  (let ((screen (show 'todo:make-todo)))
    (with-uia-reader (reader screen)
      (let ((root (uia-as (uia-root reader) :fragment-root))
            (field (uia-named reader :draft)))
        (assert-false (uia-out root 4))
        (assert-eq :false (uia-says field :has-keyboard-focus))
        (assert-equal 0 (com:com-call (uia-as field :fragment) 7 :int32))   ; SetFocus
        (assert-eql t (uia-says field :has-keyboard-focus))
        (assert-equal "draft" (uia-says (uia-as (uia-out root 4) :simple) :automation-id))))))

#+win32
(define-test ui-automation-reads-a-switch-a-spinner-and-a-choice-and-picks-an-option ()
  (let ((screen (show 'make-settings)))
    (with-uia-reader (reader screen)
      (let ((wifi (uia-named reader :wifi))
            (delivery (uia-named reader :delivery)))
        (assert-equal 50002 (uia-says wifi :control-type))           ; a switch is a CheckBox
        (assert-equal 0 (uia-read wifi :toggle 4 :int32))
        (uia-do wifi :toggle 3)
        (assert-equal 1 (uia-read wifi :toggle 4 :int32))
        (assert-equal "On" (uia-says (uia-named reader :wifi-note) :name))
        (assert-equal 50012 (uia-says (uia-named reader :working) :control-type)) ; ProgressBar
        (assert-equal 50026 (uia-says delivery :control-type))       ; Group
        (let ((options (uia-children delivery)))
          (assert-equal '("Standard" "Express" "Collect") (mapcar (lambda (o) (uia-says o :name)) options))
          (assert-equal '(50013 50013 50013) (mapcar (lambda (o) (uia-says o :control-type)) options))
          (assert-equal 1 (uia-read (first options) :selection-item 6 :int32))  ; IsSelected
          (assert-equal 0 (uia-do (third options) :selection-item 3))         ; Select
          (assert-equal 1 (uia-read (third options) :selection-item 6 :int32))
          (assert-equal 0 (uia-read (first options) :selection-item 6 :int32)))))))

#+win32
(define-test ui-automation-reads-and-sets-a-slider-and-reads-a-progress-bar ()
  (let ((screen (show 'make-gallery)))
    (with-uia-reader (reader screen)
      (let ((volume (uia-named reader :volume))
            (progress (uia-named reader :progress)))
        (assert-equal 50015 (uia-says volume :control-type))          ; Slider
        (assert-equal 30d0 (uia-read volume :range-value 4 :double))
        (assert-equal 0d0 (uia-read volume :range-value 7 :double))   ; Minimum
        (assert-equal 100d0 (uia-read volume :range-value 6 :double)) ; Maximum
        (assert-equal 0 (uia-read volume :range-value 5 :int32))      ; not read-only
        (assert-equal 0 (uia-do volume :range-value 3 :double 70d0))
        (assert-true (< 68 (uia-read volume :range-value 4 :double) 72))
        (assert-equal 50012 (uia-says progress :control-type))        ; ProgressBar
        (assert-equal 0.25d0 (uia-read progress :range-value 4 :double))
        (assert-equal 1 (uia-read progress :range-value 5 :int32))))))  ; read-only

#+win32
(define-test ui-automation-opens-a-dropdown-and-chooses-a-row-of-its-menu ()
  (let ((screen (show 'make-picker)))
    (with-uia-reader (reader screen)
      (let ((size (uia-named reader :size)))
        (assert-equal 50003 (uia-says size :control-type))            ; ComboBox
        (assert-equal "Medium" (uia-value size))
        (assert-equal 0 (uia-read size :expand-collapse 5 :int32))    ; Collapsed
        (told reader)
        (assert-equal 0 (uia-do size :expand-collapse 3))             ; Expand
        (assert-equal 1 (uia-read size :expand-collapse 5 :int32))
        ;; Told once that it opened (the element told is the provider; the Win32 smoke hears what
        ;; UI Automation makes of it).
        (assert-equal 1 (count :expanded-changed (told reader) :key #'second))
        ;; Open already, it stays open.
        (uia-do size :expand-collapse 3)
        (assert-equal 1 (uia-read size :expand-collapse 5 :int32))
        (let ((large (find "Large" (uia-children (uia-root reader))
                           :key (lambda (e) (uia-says e :name)) :test #'equal)))
          (assert-equal 50011 (uia-says large :control-type))         ; MenuItem
          (assert-equal 0 (uia-do large :invoke 3)))
        (assert-equal "Large" (uia-value (uia-named reader :size)))
        (assert-equal 0 (uia-read (uia-named reader :size) :expand-collapse 5 :int32))))))

#+win32
(define-test ui-automation-opens-a-menu-button-and-shows-a-context-menu ()
  (let ((screen (show 'make-actions)))
    (with-uia-reader (reader screen)
      (let ((actions (uia-named reader :actions))
            (inside (uia-named reader :press))
            (outside (uia-named reader :outside)))
        (assert-equal 50000 (uia-says actions :control-type))
        (assert-equal 0 (uia-do actions :expand-collapse 3))
        (assert-equal 1 (uia-read actions :expand-collapse 5 :int32))
        (assert-equal 0 (uia-do actions :expand-collapse 4))          ; Collapse
        (assert-equal 0 (uia-read actions :expand-collapse 5 :int32))
        ;; What is in a context menu's area shows its menu; what is not has none to show.
        (assert-false (uia-as outside :simple-2))
        (let ((menu (uia-as inside :simple-2)))
          (assert-true menu)
          (assert-equal 0 (com:com-call menu 7 :int32)))               ; ShowContextMenu
        (let ((paste (find "Paste" (uia-children (uia-root reader))
                           :key (lambda (e) (uia-says e :name)) :test #'equal)))
          (assert-equal 50011 (uia-says paste :control-type))
          (uia-do paste :invoke 3))
        (assert-equal "Paste" (uia-says (uia-named reader :last) :name))))))

#+win32
(define-test ui-automation-gives-a-tooltip-as-the-help-of-its-widget ()
  (let ((screen (show 'make-tips)))
    (with-uia-reader (reader screen)
      (assert-equal "Save the document" (uia-says (uia-named reader :save) :help))
      (assert-equal "Not now" (uia-says (uia-named reader :locked) :help))
      (assert-false (uia-says (uia-named reader :no-tip) :help)))))

#+win32
(define-test a-closed-window-has-nothing-for-ui-automation ()
  (let ((screen (show 'counter:make-counter))
        (button nil)
        (invoke nil))
    (with-uia-reader (reader screen)
      ;; Held, as a client holds what it was given.
      (setf button (uia-named reader :count-button)
            invoke (uia-pattern button :invoke)))
    (assert-equal +uia-not-available+ (nth-value 1 (uia-says button :name)))
    (assert-equal +uia-not-available+ (com:com-call invoke 3 :int32))
    (assert-equal "0" (text-in screen :count))))

;;; --- a slider drawn as a line ---

(defun make-sliders ()
  (lambda ()
    (column (:id :sliders :gap 12)
      (slider 50 0 100 :id :round-slider :width 200)
      (slider 50 0 100 :id :line-slider :width 200 :style :line))))

(define-test a-line-slider-is-a-hairline-drawn-over-to-an-upright-bar ()
  (let ((screen (show 'make-sliders))
        (dark (find-theme :dark)))
    (flet ((at (id dx dy)
             ;; DX along from its middle, DY down from its middle.
             (destructuring-bind (x y w h) (s:node-bounds (node-of screen id))
               (color-at screen (+ x (/ w 2) dx) (+ y (/ h 2) dy)))))
      ;; The round one's track is 6 points tall; the line's, past its thumb, a hairline: two points
      ;; above its middle is the window.
      (assert-eql (theme-setting dark :track) (at :round-slider 50 2))
      (assert-eql (theme-setting dark :background) (at :line-slider 50 -2))
      (assert-eql (theme-setting dark :field-border) (at :line-slider 50 0))
      ;; Drawn over in the text's colour before the thumb, and the thumb a bar of it, 16 tall.
      (assert-eql (theme-setting dark :text) (at :line-slider -50 0))
      (assert-eql (theme-setting dark :text) (at :line-slider 0 -7))
      (assert-eql (theme-setting dark :background) (at :line-slider 4 -7)))))

;;; --- what an app in a pane was given, and what it kept ---

(define-test an-app-in-a-pane-notes-the-events-it-is-given-and-the-changes-to-what-it-keeps ()
  (let ((screen (show-with-pane 'make-outer)))
    (flet ((press-inner (id)
             (destructuring-bind (px py pw ph) (bounds-of screen :running)
               (declare (ignore pw ph))
               (multiple-value-bind (x y w h) (core:lookup-target *inner* id)
                 (let ((x (+ px x (/ w 2))) (y (+ py y (/ h 2))))
                   (pointer screen :move x y)
                   (pointer screen :down x y :button 0 :buttons 1)
                   (pointer screen :up x y :button 0)
                   (draw screen))))))
      (assert-equal '() (app-pane-changes *inner*))
      (press-inner :plus)
      (let* ((events (app-pane-events *inner*))
             (down (find-if (lambda (event) (equal '(:pointer :kind :down) (subseq (second event) 0 3)))
                            events))
             (frame (app-pane-frame-number *inner*)))
        ;; The press, as a replay script writes it, in the frame it came in.
        (assert-true down)
        (assert-equal 0 (getf (cdr (second down)) :button))
        (assert-equal '(:move :down :up)
                      (mapcar (lambda (event) (getf (cdr (second event)) :kind))
                              (last (remove :pointer events :key #'caadr :test-not #'eq) 3)))
        (assert-true (<= (first down) frame))
        (assert-equal (length events) (nth-value 1 (app-pane-events *inner*)))
        ;; The count it keeps went from 0 to 1 in the frame the release came in, which pressed the
        ;; button.
        (destructuring-bind (change) (app-pane-changes *inner*)
          (assert-equal "COUNT" (symbol-name (getf change :name)))
          (assert-equal '(0 1) (list (getf change :old) (getf change :new)))
          (assert-eql (first (car (last events))) (getf change :frame))))
      ;; Typed into its field: each letter a key given it, and a change to the words it keeps.
      (press-inner :words)
      (dolist (character (coerce "hi" 'list))
        (core:handle-event (screen-app screen)
                           (core:make-key-event :timestamp 0 :kind :down :logical-key character
                                                :modifiers 0))
        (draw screen))
      (assert-equal '(#\h #\i)
                    (mapcar (lambda (event) (getf (cdr (second event)) :logical-key))
                            (remove :key (app-pane-events *inner*) :key #'caadr :test-not #'eq)))
      (assert-equal '(("" "h") ("h" "hi"))
                    (mapcar (lambda (change) (list (getf change :old) (getf change :new)))
                            (remove "WORDS" (app-pane-changes *inner*)
                                    :key (lambda (change) (symbol-name (getf change :name)))
                                    :test-not #'string=))))))

;;; A divider given :dash is drawn as dashes along it, a gap after each; one without, as one
;;; rectangle.
(define-test a-dashed-divider-is-dashes-along-it-and-a-plain-one-a-line ()
  (let ((screen (show (lambda ()
                        (lambda ()
                          (column (:width 90 :cross-align :stretch)
                            (divider :color "#ff0000" :dash '(1 2))
                            (divider :color "#0000ff")))))))
    (let ((dashes (rects-of-color screen (parse-color "#ff0000"))))
      ;; Ninety points of one on and two off: thirty dashes, three points apart, each one long.
      (assert-eql 30 (length dashes))
      (assert-true (every (lambda (dash) (= (third dash) 1)) dashes))
      (assert-true (= 3 (- (first (second dashes)) (first (first dashes))))))
    (assert-eql 1 (length (rects-of-color screen (parse-color "#0000ff"))))))

;;; A text field given :align :center draws its text in its middle, and a press finds the text
;;; where it is drawn: a press just before the text puts the caret before it, where in a field that
;;; starts its text at its left the same press is past the end.
(define-test a-centred-field-draws-its-text-in-its-middle-and-a-press-finds-it-there ()
  (flet ((typed-after-press (align)
           (let* ((text "12")
                  (screen (show (lambda ()
                                  (lambda ()
                                    (setf text (text-field text :id :n :width 120 :align align)))))))
             (multiple-value-bind (left top width height) (core:lookup-target (screen-app screen) :n)
               (declare (ignore width))
               ;; 46 points in: before the centred text (from about 52 to 68), past the end of
               ;; text that starts at the left (from about 8 to 24).
               (let ((inset (- (place-of-character screen :n #\1) left))
                     (x (+ left 46))
                     (y (+ top (/ height 2))))
                 (pointer screen :down x y :button 0 :buttons 1)
                 (pointer screen :up x y :button 0)
                 (type-text screen "x")
                 (values text inset))))))
    (multiple-value-bind (text inset) (typed-after-press :center)
      (assert-equal "x12" text)
      ;; Two characters of eight points in a field of 120: the text starts about 52 points in.
      (assert-true (< 40 inset 70) inset))
    (multiple-value-bind (text inset) (typed-after-press :left)
      (declare (ignore inset))
      (assert-equal "12x" text))))

;;; A checked check box of the :tick style is drawn with a tick in it; one of the usual style, or
;;; one that is not checked, has none.
(define-test a-checked-tick-box-has-a-tick-and-the-others-none ()
  (let ((screen (show (lambda ()
                        (lambda ()
                          (column (:gap 4)
                            (checkbox "" t :id :tick :style :tick)
                            (checkbox "" t :id :box)
                            (checkbox "" nil :id :off :style :tick)))))))
    (assert-equal (string (code-char #x2713)) (text-in screen :tick))
    (assert-equal "" (text-in screen :box))
    (assert-equal "" (text-in screen :off))))

;;; What is stretched across a scroll container stops short of its bar while not all of it shows,
;;; so that the bar is beside it and not over it; while all of it shows, there is no bar and it goes
;;; to the edge.
(define-test what-is-stretched-across-a-scroll-stops-short-of-its-bar ()
  (flet ((width-of-first (rows)
           (let ((screen (show (lambda ()
                                 (lambda ()
                                   (scroll (:id :sc :width 200 :height 100 :cross-align :stretch)
                                     (dotimes (i rows)
                                       (sized (:id i :height 30)
                                         (spacer)))))))))
             (multiple-value-bind (x y width) (core:lookup-target (screen-app screen) 0)
               (declare (ignore x y))
               width))))
    (assert-true (= 188 (width-of-first 10)))
    (assert-true (= 200 (width-of-first 2)))))

;;; A paragraph in a scroll container whose bar shows is broken into lines once, at the width beside
;;; the bar; turning the wheel moves it and breaks it no more, and it stays clear of the bar.
(define-test a-paragraph-in-a-scroll-is-broken-once-beside-the-bar-and-the-wheel-breaks-it-no-more ()
  (let* ((screen (show (lambda ()
                         (lambda ()
                           (scroll (:id :sc :width 200 :height 100 :cross-align :stretch)
                             (paragraph (format nil "~{~a~^ ~}" (loop :repeat 40 :collect "word"))
                                        :id :words)
                             (dotimes (i 5)
                               (sized (:id i :height 30)
                                 (spacer))))))))
         (session (screen-session screen)))
    (flet ((generation ()
             ;; The paragraph's state, from its box, just inside the window's top left, which
             ;; it covers: ten lines of it, and the wheel turned only three.
             (multiple-value-bind (x y) (core:lookup-target (screen-app screen) :sc)
               (let ((box (almighty-bolt/ui/inspection:box-at
                           (almighty-bolt/ui/immediate:immediate-app-ui (screen-app screen))
                           (+ x 4) (+ y 4))))
                 (assert-eq :paragraph (almighty-bolt/ui/box:box-kind box))
                 (almighty-bolt/ui/widgets:paragraph-state-generation
                  (almighty-bolt/ui/box:box-data box))))))
      (multiple-value-bind (x y width) (core:lookup-target (screen-app screen) :words)
        (declare (ignore x y))
        (assert-true (<= width 188) width))
      (let ((before (generation)))
        (dotimes (i 3)
          (m:scroll session :id :sc :dy -1))
        (assert-true (plusp (offset-of screen :sc)))
        (assert-eql before (generation))))))

;;; A centred field's placeholder is in its middle too, where its caret is; text longer than the
;;; field starts at its left and, scrolled to its end, ends at its right, as in any field.
(define-test a-centred-fields-placeholder-is-in-its-middle-and-long-text-fills-it ()
  (let* ((screen (show (lambda ()
                         (lambda ()
                           (column (:gap 4)
                             (text-field "" :id :centred :width 120 :align :center :placeholder "ab")
                             (text-field "" :id :left :width 120 :placeholder "ab")
                             (text-field (make-string 30 :initial-element #\a) :id :long :width 120
                                                                              :align :center))))))
         (app (screen-app screen)))
    (flet ((inset (id)
             (- (place-of-character screen id #\a) (core:lookup-target app id))))
      ;; Two characters of eight points: 52 points in, in a field of 120.
      (assert-true (< 40 (inset :centred) 70) (inset :centred))
      (assert-true (< (inset :left) 15) (inset :left))
      ;; Thirty characters do not fit: the first is at the left, as in a field aligned :left.
      (assert-true (< (inset :long) 15) (inset :long)))
    ;; To the end of it: what shows reaches the right of the field, and no further.
    (click screen :long)
    (core:handle-event app (core:make-key-event :timestamp 0 :kind :down :logical-key +key-end+
                                                :modifiers 0))
    (draw screen)
    (multiple-value-bind (left top width height) (core:lookup-target app :long)
      (let* ((list (screen-list screen))
             (right (loop :for index :below (core:display-list-count list)
                          :when (and (= (core:display-list-kind list index) core:+command-glyph+)
                                     (<= left (core:display-list-x list index) (+ left width))
                                     (<= top (core:display-list-y list index) (+ top height)))
                            :maximize (core:display-list-x list index))))
        (assert-true (< (- (+ left width) 30) right (+ left width)) right)))))

(defun radii-in (screen id)
  "The radii of the rounded rectangles drawn about the control ID, its ring included."
  (multiple-value-bind (left top width height) (core:lookup-target (screen-app screen) id)
    (let ((list (screen-list screen)))
      (loop :for index :below (core:display-list-count list)
            :when (and (= (core:display-list-kind list index) core:+command-rounded-rect+)
                       (<= (- left 3) (core:display-list-x list index) (+ left width))
                       (<= (- top 3) (core:display-list-y list index) (+ top height)))
              :collect (core:display-list-parameter list index)))))

;;; A tick box that is disabled has its tick dim, as a disabled button's words are; checked or
;;; not, it has the theme's corners, and its ring goes round them.
(define-test a-tick-box-is-dim-when-disabled-and-has-the-themes-corners ()
  (let* ((on nil)
         (screen (show (lambda ()
                         (lambda ()
                           (column (:gap 4)
                             (setf on (checkbox "" on :id :tick :style :tick))
                             (checkbox "" t :id :enabled :style :tick)
                             (checkbox "" t :id :disabled :style :tick :enabled nil))))))
         (theme (theme:find-theme :dark))
         (radius (theme:theme-radius theme))
         (tick (code-char #x2713)))
    (assert-eql (theme:theme-button-text theme) (color-of-character screen :enabled tick))
    (assert-eql (theme:theme-dim-text theme) (color-of-character screen :disabled tick))
    ;; Not checked, checked, and checked with the keyboard on it (its ring two points out).
    (assert-true (member radius (radii-in screen :tick) :test #'=))
    (click screen :tick)
    (assert-true on)
    (assert-true (every (lambda (each) (= each radius)) (radii-in screen :enabled)))
    (core:handle-event (screen-app screen)
                       (core:make-key-event :timestamp 0 :kind :down :logical-key #\Tab :modifiers 0))
    (draw screen)
    (let ((radii (or (radii-in screen :tick) '())))
      (assert-true (member radius radii :test #'=) radii)
      (assert-true (member (+ radius 2) radii :test #'=) radii)))
  ;; A theme with square corners has a square tick box.
  (define-theme :test-square () :radius 0)
  (let ((screen (show (lambda ()
                        (lambda ()
                          (with-theme (:test-square)
                            (checkbox "" t :id :square :style :tick)))))))
    (assert-true (every #'zerop (radii-in screen :square)))))

;;; A dashed divider across a row is dashed downwards; one with no gap, or whose dashes come to
;;; nothing, is one line; and changing its dash draws it again.
(define-test a-divider-is-dashed-down-a-row-solid-with-no-gap-and-drawn-again-when-its-dash-changes ()
  (let* ((dash '(1 2))
         (screen (show (lambda ()
                         (lambda ()
                           (column (:gap 4)
                             (row (:height 90 :cross-align :stretch)
                               (divider :direction :vertical :color "#ff0000" :dash '(1 2)))
                             (row (:width 90 :cross-align :stretch)
                               (column (:width 90 :cross-align :stretch)
                                 (divider :color "#00ff00" :dash '(2 0))
                                 (divider :color "#0000ff" :dash '(1e-6 1e-6))
                                 ;; A gap of a tenth comes to nothing at quarter points.
                                 (divider :color "#ff00ff" :dash '(0.1 0.1))
                                 (divider :color "#ffff00" :dash dash)))
                             ;; Three thousand points of dashes half a point apart would be six
                             ;; thousand: more than are drawn, so it is drawn solid.
                             (scroll (:id :long :height 50)
                               (row (:height 3000 :cross-align :stretch)
                                 (divider :direction :vertical :color "#00ffff"
                                          :dash '(0.25 0.25))))))))))
    (let ((dashes (rects-of-color screen (parse-color "#ff0000"))))
      (assert-eql 30 (length dashes))
      (assert-true (every (lambda (each) (= (fourth each) 1)) dashes)))
    (assert-eql 1 (length (rects-of-color screen (parse-color "#00ff00"))))
    (assert-eql 1 (length (rects-of-color screen (parse-color "#0000ff"))))
    (assert-eql 1 (length (rects-of-color screen (parse-color "#ff00ff"))))
    (assert-eql 1 (length (rects-of-color screen (parse-color "#00ffff"))))
    (assert-eql 30 (length (rects-of-color screen (parse-color "#ffff00"))))
    (setf dash '(1 1))
    (draw screen)
    (assert-eql 45 (length (rects-of-color screen (parse-color "#ffff00"))))))

;;; The rows of a lazy list whose bar shows stop short of it, as what is inside a scroll container
;;; does; and a scroll container that nothing limits the width of is as wide as what is inside and
;;; the bar's room beside it, while the bar shows.
(define-test lazy-list-rows-and-an-unlimited-scroll-keep-clear-of-the-bar ()
  (flet ((row-width (count)
           (let ((screen (show (lambda ()
                                 (lambda ()
                                   (lazy-list (item (loop :for i :below count :collect i)
                                               :id :ll :row-height 30 :height 100 :width 200)
                                     ;; As wide as the row lets it be.
                                     (sized (:id item :width 1000 :height 30)
                                       (spacer))))))))
             (third (multiple-value-list (core:lookup-target (screen-app screen) 0)))))
         (scroll-width (count)
           (let ((screen (show (lambda ()
                                 (lambda ()
                                   (row ()
                                     (scroll (:id :sc :height 100)
                                       (dotimes (i count)
                                         (sized (:id i :width 100 :height 30)
                                           (spacer))))))))))
             (third (multiple-value-list (core:lookup-target (screen-app screen) :sc))))))
    (assert-true (= 188 (row-width 10)) (row-width 10))
    (assert-true (= 200 (row-width 2)) (row-width 2))
    (assert-true (= 112 (scroll-width 10)) (scroll-width 10))
    (assert-true (= 100 (scroll-width 2)) (scroll-width 2))))

;;; What is inside a scroll container and does not reach its bar is laid out once, its bar showing
;;; or not: a short paragraph in one whose bar shows is broken into lines as often as in one whose
;;; bar does not.
(define-test what-does-not-reach-the-bar-of-a-scroll-is-laid-out-once ()
  (flet ((breaks (rows)
           (let ((screen (show (lambda ()
                                 (lambda ()
                                   (scroll (:id :sc :width 200 :height 100)
                                     (paragraph "word" :id :word)
                                     (dotimes (i rows)
                                       (sized (:id i :width 100 :height 30)
                                         (spacer)))))))))
             (multiple-value-bind (x y) (core:lookup-target (screen-app screen) :word)
               (almighty-bolt/ui/widgets:paragraph-state-generation
                (almighty-bolt/ui/box:box-data
                 (almighty-bolt/ui/inspection:box-at
                  (almighty-bolt/ui/immediate:immediate-app-ui (screen-app screen))
                  (+ x 1) (+ y 1))))))))
    (assert-eql (breaks 1) (breaks 10))))
