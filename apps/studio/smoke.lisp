;;;; Check, in a real window, the studio as a screen reader and a person's hands use it: the counter
;;;; example run on the canvas, read through the system's accessibility API (AXUIElement, as
;;;; VoiceOver reads it, on a Mac; UI Automation's client, as Narrator reads it, on Windows), pressed
;;;; there at 100% and at 200%, made again when its code is compiled, and a pane moved by its tab's
;;;; menu, shown as VoiceOver's Show Menu (Narrator's Show Context Menu) shows it. From the repository
;;;; root:
;;;;   make studio-smoke
;;;; and on Windows, which has no make, as the Makefile's studio-smoke target runs it. It says "The
;;;; studio check passed" when every check holds. On a Mac the process has to be allowed to use the
;;;; API (System Settings, Privacy & Security, Accessibility: the terminal it was started from); if it
;;;; is not, it says that the check was skipped and why. What is left to a person: an input method's
;;;; candidates by the caret, and how sharp text is at 200%.

(asdf:load-system "almighty-bolt-studio")
(asdf:load-system "almighty-bolt-examples")
(load (merge-pathnames #+darwin "examples/ax-client.lisp" #+win32 "examples/uia-client.lisp" (uiop:getcwd)))

(defpackage #:almighty-bolt-studio/smoke
  (:use #:cl #+darwin #:almighty-bolt-examples/ax-client)
  (:local-nicknames #+win32 (#:uia #:almighty-bolt-examples/uia-client)
                    #+win32 (#:window #:almighty-bolt/platform/windows/window)
                    #+win32 (#:windows-host #:almighty-bolt/platform/windows/host)
                    (#:m #:almighty-bolt/machine)
                    (#:s #:almighty-bolt/ui/semantics)
                    (#:bolt #:almighty-bolt)
                    (#:host-session #:almighty-bolt/machine/host-session)
                    (#:core #:almighty-bolt/internals)
                    (#:host #:almighty-bolt/host)))

(in-package #:almighty-bolt-studio/smoke)

(defparameter *counter-file*
  (merge-pathnames "examples/counter.lisp" (uiop:getcwd))
  "The counter example, which is put back as it was after it is changed here.")

(defvar *failures* 0)

(defun check (what ok &optional detail)
  (unless ok (incf *failures*))
  (format t "~&~:[FAIL~;ok  ~] ~a~@[ (~a)~]~%" ok what (and (not ok) detail))
  (finish-output)
  ok)

(defun wait-for (predicate seconds)
  "True as soon as PREDICATE holds, NIL if it does not within SECONDS."
  (let ((end (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop
      (when (funcall predicate) (return t))
      (when (> (get-internal-real-time) end) (return nil))
      (sleep 0.02))))

(defun inside-p (frame outer)
  (and frame outer
       (destructuring-bind (x y width height) frame
         (destructuring-bind (ox oy ow oh) outer
           (and (<= (- ox 0.5) x) (<= (- oy 0.5) y)
                (<= (+ x width) (+ ox ow 0.5)) (<= (+ y height) (+ oy oh 0.5)))))))

;;; What the checks ask of the system's screen reader API, one way on each platform. Places are in
;;; points on a Mac, in pixels on Windows; the checks compare them with each other.

#+darwin
(progn
  (defun the-window () (application))
  (defun find-in (window identifier) (anywhere window identifier))
  (defun find-under (element identifier) (and element (named (everything-in element) identifier)))
  (defun found-named (window name)
    (find name (everything-in (window-elements window))
          :key (lambda (element) (said element "AXDescription")) :test #'equal))
  (defun button-p (element) (equal "AXButton" (said element "AXRole")))
  (defun name-of (element) (said element "AXDescription"))
  (defun value-of (element) (said element "AXValue"))
  (defun frame-of (element) (and element (ax-frame element)))
  (defun press (element) (and element (ax-perform element "AXPress")))
  (defun show-menu (element) (and element (ax-perform element "AXShowMenu")))
  (defun readable-window-p () (let ((window (window-elements (application))))
                                (and window (equal "AXWindow" (said window "AXRole"))))))

#+win32
(progn
  (defun the-window ()
    (uia:window-element (window:window-hwnd (windows-host:win-host-window (host:running-host)))))
  (defun find-in (window identifier) (uia:element-with-id window identifier))
  (defun find-under (element identifier) (uia:element-with-id element identifier))
  (defun found-named (window name) (uia:element-named window name))
  (defun button-p (element) (eql uia:+button+ (uia:control-type element)))
  (defun name-of (element) (uia:element-name element))
  (defun value-of (element) (uia:element-value element))
  (defun frame-of (element) (uia:element-frame element))
  (defun press (element) (uia:invoke element))
  (defun show-menu (element) (uia:show-context-menu element))
  (defun trusted-p () t)
  (defun readable-window-p () (and (the-window) t)))

(defun redefine-counter (label)
  "Compile the counter example's MAKE-COUNTER with its button saying LABEL, as an edit and C-c C-c do."
  (let ((*package* (find-package "ALMIGHTY-BOLT-EXAMPLES/COUNTER")))
    (eval (read-from-string
           (format nil "(defun make-counter ()
                          (bolt:session-let ((count 0))
                            (lambda ()
                              (bolt:padding (:all 24)
                                (bolt:row (:gap 16 :cross-align :center)
                                  (bolt:label (princ-to-string count) :id :count :size 32 :live t)
                                  (when (bolt:button ~s :id :count-button)
                                    (incf count)))))))"
                   label)))))

(defun checks (host)
  (let ((application (the-window))
        (session (host-session:open-session)))
    (flet ((find-it (identifier) (find-in application identifier))
           ;; The counter's count, in the pane it runs in: the studio's section headers have counts
           ;; of their own, with the same id, before it.
           (the-count () (find-under (find-in application "running") "count"))
           (settle () (host:wait-for-idle host)))
      ;; The counter, named on the canvas.
      (m:click session :id :canvas-pane)
      (m:set-value session "almighty-bolt-examples/counter:make-counter" :id :app-name)
      (m:set-value session "RUN" :id :canvas-mode)
      (settle)
      (check "the counter runs on the canvas, and the system finds its button"
             (wait-for (lambda () (find-it "count-button")) 5))
      (let ((button (find-it "count-button"))
            (pane (find-it "running")))
        (check "its button is a button called by its words, as a screen reader reads it"
               (and button (button-p button) (equal "Count" (name-of button)))
               (and button (list (button-p button) (name-of button))))
        (check "and it is inside the pane, where the pane shows it"
               (inside-p (frame-of button) (frame-of pane))
               (list (frame-of button) (frame-of pane)))
        (check "the system presses it, and the counter counts"
               (and button (press button)
                    (progn (settle) (wait-for (lambda ()
                                                (equal "1" (value-of (the-count))))
                                              3))))
        ;; Twice as large: the button is twice as wide, and still pressed where it is. Or, where
        ;; the canvas's bar is too narrow to show 200% (a window of 945 points has it cut off past
        ;; the bar's edge, where a press lands on the pane beside it), half as large at 50%.
        (let* ((before (frame-of button))
               (zoom (m:find-node session :id :zoom))
               ;; The zoom, a dropdown in the bar, whole inside it.
               (fits (<= (let ((bounds (s:node-bounds zoom)))
                           (+ (first bounds) (third bounds)))
                         (let ((bar (s:node-bounds (m:find-node session :id :canvas-bar))))
                           (+ (first bar) (third bar)))))
               (factor (if fits 2 1/2)))
          (m:set-value session (if fits "200%" "50%") :id :zoom)
          (settle)
          (let ((after (frame-of (find-it "count-button"))))
            (check (format nil "at ~:[50% the button is half as~;200% the button is twice as~] wide on the screen"
                           fits)
                   (and before after (< (abs (- (third after) (* factor (third before)))) 1.5))
                   (list before after)))
          (check "and the system presses it there"
                 (and (press (find-it "count-button"))
                      (progn (settle) (wait-for (lambda ()
                                                  (equal "2" (value-of (the-count))))
                                                3)))
                 (value-of (the-count)))))
      ;; Its code compiled: the app in the pane is made again from it, with its count.
      (unwind-protect
           (progn
             (redefine-counter "Count up")
             (check "compiling the counter makes the app in the pane again, from the new code"
                    (wait-for (lambda () (equal "Count up" (name-of (find-it "count-button"))))
                              10)
                    (name-of (find-it "count-button")))
             (check "and its count is where it was"
                    (equal "2" (value-of (the-count)))
                    (value-of (the-count))))
        (load *counter-file*))
      (check "the counter as it is in its file is back in the pane"
             (wait-for (lambda () (equal "Count" (name-of (find-it "count-button"))))
                       10))
      (let ((tab (find-it "preview-pane")))
        ;; A tab offers its menu to VoiceOver, and what has no menu does not. (A client of UI
        ;; Automation has no way to ask; Narrator tries Show Context Menu, and Shift-F10 after it.)
        #+darwin
        (check "a tab can be pressed and offers its menu"
               (and tab (member "AXPress" (ax-actions tab) :test #'equal)
                    (member "AXShowMenu" (ax-actions tab) :test #'equal))
               (and tab (ax-actions tab)))
        #+darwin
        (check "a button with no menu does not offer one"
               (not (member "AXShowMenu" (ax-actions (find-it "count-button")) :test #'equal))
               (ax-actions (find-it "count-button")))
        ;; Shown, and Move to Next Group pressed in it: the pane goes to the group on the right.
        (check "the system shows the tab's menu" (show-menu tab))
        (settle)
        (let ((item nil))
          (check "the menu's items are read"
                 (wait-for (lambda () (setf item (found-named application "Move to Next Group"))) 3))
          (check "and pressing Move to Next Group moves the pane to the next group"
                 (and item (press item)
                      (progn (settle)
                             (wait-for (lambda ()
                                         (let ((moved (frame-of (find-it "preview-pane")))
                                               (beside (frame-of (find-it "inspect-pane"))))
                                           (and moved beside (> (first moved) (first beside)))))
                                       3)))
                 (list (frame-of (find-it "preview-pane")) (frame-of (find-it "inspect-pane"))))))
      (check "the window is at rest" (settle)))))

(defvar *skipped* nil "Why the checks could not be made, or NIL.")

(defun readable-p (host)
  (wait-for (lambda () (plusp (core:frame-ring-total (host:host-ring host)))) 20)
  (sleep 1.0)
  (cond ((not (trusted-p))
         (setf *skipped* "this process may not use the system's accessibility API. Allow the terminal in System Settings, Privacy & Security, Accessibility.")
         nil)
        ((not (wait-for #'readable-window-p 5))
         (setf *skipped* "the system does not list the window (the screen is locked, or nobody is logged in at it).")
         nil)
        (t t)))

(defun drive (host)
  (unwind-protect
       (if (readable-p host)
           (handler-case (checks host)
             (error (condition)
               (check "the checks ran to the end" nil condition)))
           (format t "~&The studio check was skipped: ~a~%" *skipped*))
    (unless *skipped*
      (if (zerop *failures*)
          (format t "~&The studio check passed.~%")
          (format t "~&FAIL: ~d check~:p did not hold.~%" *failures*)))
    (finish-output)
    (host:close-host-window host)))

(bolt:run-app 'almighty-bolt-studio:make-studio :title "almighty-bolt studio"
                                            :width (first almighty-bolt-studio:+window-size+)
                                            :height (second almighty-bolt-studio:+window-size+)
                                            :hot t :driver #'drive)
