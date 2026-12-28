;;;; Check, in real windows, what an app with more than one window gets: a second window opened by a
;;;; button of the first, which shows what the first holds and changes it; another opened from the
;;;; REPL and closed; both made again when code is compiled; a window that belongs to another closing
;;;; with it; a window whose frames fail going on, and mended by a press; a view defined again shown
;;;; in its window at once; Quit closing them all and leaving the Lisp (on Windows, which has no Quit,
;;;; every window closed); and the loop starting again. From the repository root:
;;;;   make windows-smoke
;;;; on Linux under a compositor of its own (scripts/headless-sway.sh make windows-smoke), and on
;;;; Windows, which has no make, as the Makefile's WINDOWS-SMOKE target runs it. The app's menus in
;;;; the menu bar are a Mac's here; examples/win32-smoke.lisp and linux-smoke.lisp check each window's
;;;; own. Wayland does not say where a window is and lets no app place one, so on Linux the checks of
;;;; where windows open are left out.
;;;; The main thread waits, as a REPL's waits for the editor, and another thread does what the
;;;; editor's forms do. It says "The windows check passed" when every check holds.

(asdf:load-system "almighty-bolt")
(asdf:load-system "almighty-bolt-almighty")

(defpackage #:almighty-bolt-examples/windows-smoke
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:m #:almighty-bolt/machine)
                    (#:s #:almighty-bolt/ui/semantics)
                    (#:host-session #:almighty-bolt/machine/host-session)
                    (#:core #:almighty-bolt/internals)
                    (#:host #:almighty-bolt/host)
                    #+darwin (#:objc #:almighty-bolt/platform/macos/objc)
                    #+darwin (#:macos-host #:almighty-bolt/platform/macos/host)
                    #+win32 (#:win32 #:almighty-bolt/platform/windows/win32)
                    #+win32 (#:window #:almighty-bolt/platform/windows/window)
                    #+win32 (#:windows-host #:almighty-bolt/platform/windows/host)))

(in-package #:almighty-bolt-examples/windows-smoke)

(defvar *failures* 0)

(defun check (what ok &optional detail)
  (unless ok (incf *failures*))
  ;; The details on the line, not broken at the pretty printer's margin.
  (let ((*print-pretty* nil))
    (format t "~&~:[FAIL~;ok  ~] ~a~@[ (~a)~]~%" ok what detail))
  (finish-output)
  ok)

(defun wait-for (predicate &optional (seconds 5))
  (let ((end (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop
      (when (funcall predicate) (return t))
      (when (> (get-internal-real-time) end) (return nil))
      (sleep 0.01))))

(defun frames (host)
  (core:frame-ring-total (host:host-ring host)))

;;; The app: a count that both windows show and change. The second window is opened by a button of
;;; the first, in its frame, on the main thread; what they share is a special variable.

(defvar *count* 0)
(defvar *second* nil "The window the first one opened.")
(defvar *below* nil "The window the second one opened below itself.")

(defun make-first ()
  (lambda ()
    (bolt:column (:gap 8)
      (bolt:label (format nil "~d" *count*) :id :count)
      (when (bolt:button "Add" :id :add)
        (incf *count*))
      (when (bolt:button "Another window" :id :open)
        (setf *second* (bolt:open-window 'make-second :title "Second" :width 240 :height 120))))))

(defun make-second ()
  (lambda ()
    (bolt:column (:gap 8)
      (bolt:label (format nil "~d" *count*) :id :count)
      (when (bolt:button "Add ten" :id :add-ten)
        (incf *count* 10))
      (when (bolt:button "Below" :id :below)
        (setf *below* (bolt:open-window 'make-closing :title "Below" :width 200 :height 80
                                                      :beside (bolt:this-window) :side :below))))))

(defun make-closing ()
  (lambda ()
    (when (bolt:button "Close" :id :close)
      (bolt:close-window (bolt:this-window)))))

(defun make-typing ()
  (lambda ()
    (bolt:text-field "Ada" :id :name)))

(defun alarm-threads ()
  (count "host alarm" (sb-thread:list-all-threads) :key #'sb-thread:thread-name :test #'equal))

(defun check-caret ()
  "A caret blinks: about two frames a second, between which the window is idle, from a thread that goes
with it."
  (let ((typing (bolt:open-window 'make-typing :title "Typing" :width 240 :height 80)))
    (wait-for (lambda () (plusp (frames typing))))
    ;; A desktop may give a new window the keyboard, and then say the pointer is on it, a moment after
    ;; its first frame, each of which draws another: they are waited for first.
    (wait-for (lambda () (host:host-keyboard-state typing)) 2)
    (sleep 0.5)
    (host:wait-for-idle typing)
    (check "a window with nothing typed in rests" (and (at-rest-p (list typing)) (zerop (alarm-threads))))
    (m:click (host-session:open-session typing) :id :name)
    (host:wait-for-idle typing)
    (let ((before (frames typing)) (idle 0))
      (dotimes (i 100)
        (sleep 0.022)
        (when (host:host-idle-p typing) (incf idle)))
      (let ((made (- (frames typing) before)))
        (check "a caret blinks about twice a second" (<= 3 made 6) (format nil "~d frames in 2.2 s" made))
        (check "and the window is idle between" (> idle 80) (format nil "~d times of 100" idle))))
    (bolt:close-window typing)
    (check "and what waits to blink goes with the window" (wait-for (lambda () (zerop (alarm-threads)))))))

(defun make-third ()
  (lambda ()
    (bolt:label "Third" :id :third)))

(defun count-in (window)
  (s:node-name (m:find-node (host-session:open-session window) :id :count)))

(defun at-rest-p (hosts)
  "True if HOSTS are all idle, and stay so for half a second: no window keeps waking another."
  (and (every #'host:wait-for-idle hosts)
       (let ((before (mapcar #'frames hosts)))
         (sleep 0.5)
         (and (every #'host:host-idle-p hosts)
              (equal before (mapcar #'frames hosts))))))

(defun on-the-windows-thread (function)
  (host:call-on-ui-thread host:*platform* function))

#+darwin
(defun quit ()
  "What Command-Q does."
  (on-the-windows-thread (lambda ()
                           (objc:msg-send :void (objc:msg-send :id (objc:objc-class "NSApplication") "sharedApplication")
                                          "terminate:" (:id 0)))))

#-darwin
(defun quit ()
  "Windows and Linux have no Quit: every window closed, as a person closes each."
  (dolist (window (host:open-hosts))
    (bolt:close-window window)))

#+darwin
(defun frame-of (host)
  "Where HOST's window is, in points: x, y (down from the top of the screen's usable area), width and
height."
  (on-the-windows-thread (lambda ()
                           (multiple-value-list
                            (almighty-bolt/platform/macos/window:window-frame
                             (macos-host:mac-host-window host))))))

#+win32
(defun scale-of (host)
  (window:window-scale (windows-host:win-host-window host)))

#+win32
(defun frame-of (host)
  "Where HOST's window is, in points: x, y (down from the top of the screen's usable area), width and
height."
  (on-the-windows-thread
   (lambda ()
     (let ((scale (scale-of host)))
       (multiple-value-bind (x y w h) (win32:window-rect (window:window-hwnd (windows-host:win-host-window host)))
         (multiple-value-bind (left top) (win32:work-area)
           (declare (ignore left))
           (list (/ x scale) (/ (- y top) scale) (/ w scale) (/ h scale))))))))

#+darwin
(defun usable-area (host)
  "The left, the width and the height of the main screen's usable area, in points."
  (declare (ignore host))
  (on-the-windows-thread (lambda ()
                           (multiple-value-bind (x y w h)
                               (objc:msg-send :rect (objc:msg-send :id (objc:objc-class "NSScreen") "mainScreen") "visibleFrame")
                             (declare (ignore y))
                             (list x w h)))))

#+win32
(defun usable-area (host)
  "The left, the width and the height of the main screen's usable area, in points at HOST's scale."
  (multiple-value-bind (left top width height) (win32:work-area)
    (declare (ignore top))
    (list (/ left (scale-of host)) (/ width (scale-of host)) (/ height (scale-of host)))))

(defun near (a b) (< (abs (- a b)) 0.5))

(defun make-breakable ()
  (bolt:session-let ((align :start))
    (lambda ()
      (bolt:column (:id :page :gap 8 :main-align align)
        ;; :stretch is a cross-align; as a main-align, layout fails in every frame.
        (when (bolt:button "Break" :id :break)
          (setf align :stretch))
        (when (bolt:button "Mend" :id :mend)
          (setf align :start))))))

(defun press-on (host id)
  "A press and release of the primary button in the middle of ID, where the last good frame had it."
  (destructuring-bind (x y w h) (on-the-windows-thread (lambda ()
                                                         (multiple-value-list
                                                          (core:lookup-target (host:host-app host) id))))
    (let ((px (float (+ x (/ w 2)) 1d0)) (py (float (+ y (/ h 2)) 1d0)))
      (on-the-windows-thread
       (lambda ()
         (dolist (kind '(:move :down :up))
           (host:host-deliver-event host (core:make-pointer-event :timestamp 0 :kind kind :x px :y py
                                                                  :button 0
                                                                  :buttons (if (eq kind :down) 1 0)
                                                                  :click-count (if (eq kind :move) 0 1)))))))))

(defun failing-frame-checks ()
  "A window whose app makes every frame fail goes on, showing its last good frame, and a press on
what is shown mends it."
  (let ((window (bolt:open-window 'make-breakable :title "Breakable" :width 240 :height 120)))
    (wait-for (lambda () (plusp (frames window))))
    (host:wait-for-idle window)
    (sleep 1)
    (press-on window :break)
    (check "a frame that fails leaves the window open, saying what failed"
           (wait-for (lambda () (almighty-bolt/ui/immediate:immediate-app-failure (host:host-app window))))
           (almighty-bolt/ui/immediate:immediate-app-failure (host:host-app window)))
    (let ((before (frames window)))
      (press-on window :mend)
      (check "and a press on what it shows mends it"
             (wait-for (lambda () (and (> (frames window) before)
                                       (null (almighty-bolt/ui/immediate:immediate-app-failure
                                              (host:host-app window)))))))
      (check "and the loop is still running" (host:host-open-p window)))
    (bolt:close-window window)
    (wait-for (lambda () (not (host:host-open-p window))))))

(bolt:define-view smoke-greeting
  (:column :greeting nil
   (:label :hello (:text "Hello"))))

(defun make-greeting ()
  (lambda ()
    (bolt:view smoke-greeting)))

(defun view-checks ()
  "A view defined again, as the GUI designer does when it saves, is shown in a window that draws it,
at once and without the window's code being compiled again."
  (let ((window (bolt:open-window 'make-greeting :title "Greeting" :width 200 :height 80)))
    (wait-for (lambda () (plusp (frames window))))
    (host:wait-for-idle window)
    (flet ((says ()
             (s:node-name (m:find-node (host-session:open-session window) :id :hello))))
      (check "a window draws a view" (equal "Hello" (says)) (says))
      (almighty-bolt/ui/views:set-view 'smoke-greeting
                                       '(:column :greeting nil (:label :hello (:text "Hi there"))))
      (check "and shows it defined again, without anything else happening"
             (wait-for (lambda () (equal "Hi there" (says)))) (says)))
    (bolt:close-window window)
    (wait-for (lambda () (not (host:host-open-p window))))))

(defvar *saved* 0)

(defun make-with-file-menu ()
  (lambda ()
    (when (equal (bolt:app-menu "File" '(("New" :key #\n) :separator ("Save" :key #\s))) "Save")
      (incf *saved*))
    (bolt:label (format nil "Saved ~d" *saved*) :id :saved)))

#+darwin
(defun menu-titles (menu)
  (loop :for i :below (objc:msg-send :long menu "numberOfItems")
        :collect (almighty-bolt/platform/macos/objc:lisp-string
                  (objc:msg-send :id (objc:msg-send :id menu "itemAtIndex:" (:long i)) "title"))))

#+darwin
(defun menu-checks ()
  "The app's own menus are in the menu bar while its window has the keyboard, and an item chosen
there reaches it."
  (let ((window (bolt:open-window 'make-with-file-menu :title "Menus" :width 240 :height 80)))
    (wait-for (lambda () (plusp (frames window))))
    (on-the-windows-thread (lambda () (objc:msg-send :void (almighty-bolt/platform/macos/window:window-object
                                                               (macos-host:mac-host-window window))
                                                       "makeKeyAndOrderFront:" (:id 0))))
    (host:request-host-frame window)
    (check "the menu bar has the app's File menu, between the application's and Edit"
           (wait-for (lambda ()
                       (on-the-windows-thread
                        (lambda ()
                          (let ((titles (menu-titles (objc:msg-send :id (objc:msg-send :id (objc:objc-class "NSApplication") "sharedApplication") "mainMenu"))))
                            (let ((file (position "File" titles :test #'string=))
                                  (edit (position "Edit" titles :test #'string=)))
                              (and file edit (< 0 file edit))))))))
           (on-the-windows-thread (lambda () (menu-titles (objc:msg-send :id (objc:msg-send :id (objc:objc-class "NSApplication") "sharedApplication") "mainMenu")))))
    (let ((before *saved*))
      (on-the-windows-thread
       (lambda ()
         (let* ((bar (objc:msg-send :id (objc:msg-send :id (objc:objc-class "NSApplication") "sharedApplication") "mainMenu"))
                (file (objc:msg-send :id (objc:msg-send :id bar "itemAtIndex:" (:long (position "File" (menu-titles bar) :test #'string=))) "submenu"))
                (save (position "Save" (menu-titles file) :test #'string=)))
           (objc:msg-send :void file "performActionForItemAtIndex:" (:long save)))))
      (check "and choosing Save there reaches the app" (wait-for (lambda () (> *saved* before)))))
    (check "its shortcut is Command-S"
           (on-the-windows-thread
            (lambda ()
              (let* ((bar (objc:msg-send :id (objc:msg-send :id (objc:objc-class "NSApplication") "sharedApplication") "mainMenu"))
                     (file (objc:msg-send :id (objc:msg-send :id bar "itemAtIndex:" (:long (position "File" (menu-titles bar) :test #'string=))) "submenu"))
                     (save (objc:msg-send :id file "itemAtIndex:" (:long (position "Save" (menu-titles file) :test #'string=)))))
                (string= "s" (almighty-bolt/platform/macos/objc:lisp-string (objc:msg-send :id save "keyEquivalent")))))))
    (bolt:close-window window)
    (wait-for (lambda () (not (host:host-open-p window))))))

(defun this-window-checks ()
  "A window that the second opens beside itself, and that closes itself, both by THIS-WINDOW."
  (m:click (host-session:open-session *second*) :id :below)
  (check "a window opened beside THIS-WINDOW opens"
         (wait-for (lambda () (and *below* (plusp (frames *below*))))))
  #-linux
  (destructuring-bind (sx sy sw sh) (frame-of *second*)
    (declare (ignore sw))
    (destructuring-bind (bx by bw bh) (frame-of *below*)
      (declare (ignore bw))
      (check "below the window whose button opened it (or above, with no room), left edges lined up"
             (and (near bx sx) (or (near by (+ sy sh 12)) (near (+ by bh 12) sy)))
             (list (frame-of *second*) (frame-of *below*)))))
  (host:wait-for-idle *below*)
  (sleep 1)
  (m:click (host-session:open-session *below*) :id :close)
  (check "and its own button closes it, by THIS-WINDOW"
         (wait-for (lambda () (not (host:host-open-p *below*)))))
  (check "and only it" (and (host:host-open-p *second*) (= 2 (length (host:open-hosts))))))

(defun checks ()
  (let ((first (bolt:open-app 'make-first :title "First" :width 320 :height 200)))
    (check "the app's window opens" (wait-for (lambda () (plusp (frames first)))))
    (m:click (host-session:open-session first) :id :open)
    (check "a button opens a second window, after its frame"
           (wait-for (lambda () (and *second* (plusp (frames *second*))))))
    (check "two windows are open, and the first is still the app's"
           (and (= 2 (length (host:open-hosts))) (eq first (host:running-host))))
    (check "the second shows what the first holds" (equal "0" (count-in *second*)))
    #-linux
    (destructuring-bind (fx fy fw fh) (frame-of first)
      (declare (ignore fw fh))
      (destructuring-bind (sx sy sw sh) (frame-of *second*)
        (declare (ignore sw sh))
        (check "a window given no place opens below and to the right of the one before"
               (and (near sx (+ fx 24)) (near sy (+ fy 24)))
               (list (frame-of first) (frame-of *second*)))))
    (m:click (host-session:open-session first) :id :add)
    (host:wait-for-idle *second*)
    (check "a press in the first draws the second with what it changed"
           (equal "1" (count-in *second*)) (count-in *second*))
    (m:click (host-session:open-session *second*) :id :add-ten)
    (host:wait-for-idle first)
    (check "and a press in the second draws the first"
           (equal "11" (count-in first)) (count-in first))
    (check "then both rest: neither keeps waking the other" (at-rest-p (list first *second*)))
    (this-window-checks)
    (failing-frame-checks)
    (view-checks)
    #+darwin (menu-checks)
    ;; Another, from the REPL, closed again.
    (let ((third (bolt:open-window 'make-third :title "Third" :width 200 :height 80
                                               :top 0 :right 0)))
      (check "a window opened from the REPL draws" (wait-for (lambda () (plusp (frames third)))))
      #-linux
      (destructuring-bind (tx ty tw th) (frame-of third)
        (declare (ignore th))
        (destructuring-bind (left width) (butlast (usable-area third))
          (check "one given :top 0 :right 0 is in the top right corner of the screen"
                 (and (near ty 0) (near (+ tx tw) (+ left width)))
                 (frame-of third))))
      (bolt:close-window third)
      (check "and closes" (wait-for (lambda () (not (host:host-open-p third)))))
      (check "leaving the other two" (= 2 (length (host:open-hosts))))
      (bolt:close-window third)
      (check "closing it again does nothing" (= 2 (length (host:open-hosts)))))
    ;; Compiling code makes every window's app again.
    (let ((one (host:host-app first))
          (two (host:host-app *second*)))
      (eval '(defun almighty-bolt-examples/windows-smoke::compiled-in-the-editor () 1))
      (check "compiling a definition makes both apps again"
             (wait-for (lambda () (and (not (eq one (host:host-app first)))
                                       (not (eq two (host:host-app *second*)))))))
      (check "and each window still shows the count"
             (equal (princ-to-string *count*) (count-in *second*)) (count-in *second*)))
    ;; A window that belongs to another (as a tool's belongs to the app it looks at).
    (let ((tool (host:open-host (almighty-bolt/app:make-app-instance 'make-third) :title "Tool" :width 200
                                                                    :height 80
                                                                    :main nil :owner *second*)))
      (wait-for (lambda () (plusp (frames tool))))
      (bolt:close-window *second*)
      (check "a window that belongs to another closes with it"
             (wait-for (lambda () (not (or (host:host-open-p tool) (host:host-open-p *second*))))))
      (check "and the app's window stays" (and (host:host-open-p first) (eq first (host:running-host)))))
    (m:click (host-session:open-session first) :id :open)
    (wait-for (lambda () (= 2 (length (host:open-hosts)))))
    (quit)
    (check #+darwin "Quit closes every window" #-darwin "closing every window closes them all" (wait-for (lambda () (null (host:open-hosts)))))
    (check "and the loop stops, with the Lisp still here"
           (wait-for (lambda () (null (host:event-loop-state)))))
    ;; The loop starts again, for a window that is not the app's too.
    (let ((alone (bolt:open-window 'make-third :title "Alone" :width 200 :height 80)))
      (check "open-window with nothing open starts the loop"
             (wait-for (lambda () (plusp (frames alone)))))
      (check "and it is not the app's window" (null (host:running-host)))
      (check-caret)
      (let ((again (bolt:open-app 'make-first :title "First" :width 320 :height 200)))
        (check "open-app beside it opens the app's window"
               (and (wait-for (lambda () (plusp (frames again)))) (eq again (host:running-host))))
        (host:close-host)
        (check "close-app closes the app's window only"
               (and (not (host:host-open-p again)) (host:host-open-p alone))))
      (bolt:close-window alone)
      (check "and closing the last window stops the loop"
             (wait-for (lambda () (null (host:event-loop-state))))))))

(let* ((output *standard-output*)
       (editor (sb-thread:make-thread
                (lambda ()
                  (let ((*standard-output* output))
                    (handler-case (checks)
                      (error (condition)
                        (check "the checks ran to the end" nil condition)))
                    (if (zerop *failures*)
                        (format t "~&The windows check passed.~%")
                        (format t "~&FAIL: ~d check~:p did not hold.~%" *failures*))
                    (finish-output)
                    ;; From here: a check that failed may have left the loop running on the main
                    ;; thread, which then never comes back from waiting.
                    (sb-ext:exit :code (if (zerop *failures*) 0 1) :abort t)))
                :name "repl")))
  ;; The main thread has nothing to do but wait, like a REPL for its next form. The windows' loop is
  ;; run on it from the other thread.
  (sb-thread:join-thread editor :default nil))
