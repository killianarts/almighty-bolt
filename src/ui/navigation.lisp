(defpackage #:almighty-bolt/ui/navigation
  (:use #:cl)
  (:local-nicknames (#:box #:almighty-bolt/ui/box)
                    (#:ui #:almighty-bolt/ui/ui)
                    (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:style #:almighty-bolt/ui/style)
                    (#:physics #:almighty-bolt/ui/physics)
                    (#:animate #:almighty-bolt/ui/animate)
                    (#:widgets #:almighty-bolt/ui/widgets)
                    (#:overlays #:almighty-bolt/ui/overlays))
  (:export #:nav-stack
           #:tab-bar
           #:bottom-sheet))

(in-package #:almighty-bolt/ui/navigation)

;;; A phone's ways of getting about: screens that slide over one another, a bar of tabs along the
;;; bottom, and a sheet that comes up from it. All three are described each frame like any widget,
;;; and keep only where they have got to.

(defun style-metric (metric)
  (float (style:style-metric (style:find-style (theme:theme-style theme:*theme*)) metric) 1f0))

(defun safe-edge (context index)
  "How far in from an edge of the window (0 top, 2 bottom) the system's parts reach."
  (if context
      (aref (core:context-safe-area context) index)
      0f0))

;;; --- screens over one another ---

(defconstant +under-shift+ 0.3f0 "How far the screen underneath moves aside, as a share of its width.")
(defconstant +under-shade+ 0.15f0 "How dark it is at most.")
(defconstant +peek+ 0.35f0
  "How far the top screen moves for a system back gesture that has gone all the way but not been let go.")
(defconstant +back-speed+ 500f0 "How fast a finger from the edge must be going to go back, in points a second.")

(defstruct (nav-state (:constructor make-nav-state ()))
  ;; How deep the path was when last described, 0 before it was; and the screen then on top.
  (depth 0 :type fixnum)
  (top nil)
  ;; While a screen is pushed, the one it covers; while one is popped, the one leaving.
  (leaving nil)
  ;; :PUSH, :POP, :RETURN (a back that was not gone through with) or NIL; where the top screen set
  ;; out from (a share of the width, to the right), and when.
  (motion nil)
  (from 0f0 :type single-float)
  (start 0 :type integer)
  ;; How far a finger, or the system's back gesture, has the top screen, or NIL.
  (drag nil)
  ;; True once back was asked for and the path has not been seen to get shorter.
  (asked nil))

(defmethod ui:back-swipes-p ((state nav-state))
  (> (nav-state-depth state) 1))

(defun move-pages (state motion from)
  (setf (nav-state-motion state) motion
        (nav-state-from state) (float from 1f0)
        (nav-state-start state) (core:now-ns)
        (nav-state-drag state) nil
        (nav-state-asked state) nil))

(defun note-path (state path)
  "See how PATH differs from what was described last: deeper, a screen is pushed; less deep, popped."
  (let ((depth (length path))
        (before (nav-state-depth state)))
    (cond ((zerop before))
          ((> depth before)
           (setf (nav-state-leaving state) (nav-state-top state))
           (move-pages state :push 1f0))
          ((< depth before)
           (setf (nav-state-leaving state) (nav-state-top state))
           (move-pages state :pop (or (nav-state-drag state) 0f0)))
          ;; Back was asked for and the app kept the screen: it goes back to its place.
          ((and (nav-state-asked state) (nav-state-drag state))
           (move-pages state :return (nav-state-drag state))))
    (setf (nav-state-depth state) depth
          (nav-state-top state) (first path))))

(defun pages-share (state context)
  "How far to the right the top screen is now, as a share of the width, moving STATE on."
  (let ((motion (nav-state-motion state)))
    (if (null motion)
        (or (nav-state-drag state) 0f0)
        (let* ((target (if (eq motion :pop) 1f0 0f0))
               (duration (if (and context (core:context-reduced-motion-p context))
                             0f0
                             (* 1f6 (style-metric :transition-ms))))
               (share (if (plusp duration)
                          (max 0f0 (min 1f0 (float (/ (- (core:now-ns) (nav-state-start state)) duration) 1f0)))
                          1f0))
               (from (nav-state-from state)))
          (cond ((< share 1f0)
                 (when context
                   (core:request-frame context))
                 (+ from (* (- target from) (float (animate:ease :ease-out (float share 1d0)) 1f0))))
                (t
                 (setf (nav-state-motion state) nil
                       (nav-state-leaving state) nil)
                 0f0))))))

(defun back-input (ui state path key back)
  "What the person did to go back, in the frame: the system's gesture or button, or a finger from the
left edge. BACK is called when they went through with it; KEY is the box the screens are in."
  (let ((context (ui:ui-context ui)))
    (flet ((go-back ()
             (setf (nav-state-asked state) t
                   (ui:ui-consumed ui) t)
             (funcall back)))
      (when (and context (rest path))
        (setf (core:context-takes-back-p context) t))
      (let ((delta (ui:take-drag-delta ui key))
            (rect (ui:rect-of ui key)))
        (when (and delta rect (plusp (ui:rect-w rect)) (rest path))
          (unless (zerop delta)
            (setf (nav-state-motion state) nil
                  (nav-state-drag state) (max 0f0 (min 1f0 (+ (or (nav-state-drag state) 0f0)
                                                              (/ delta (ui:rect-w rect))))))
            (core:request-frame context))
          (let ((speed (ui:take-drag-release ui key)))
            (when (and speed (nav-state-drag state))
              (if (or (> speed +back-speed+)
                      (and (> (nav-state-drag state) 0.5f0) (> speed (- +back-speed+))))
                  (go-back)
                  (move-pages state :return (nav-state-drag state)))))))
      (when (rest path)
        ;; The system's gesture shows a little of the way, and goes through when it is let go.
        (let ((event (ui:ui-back ui)))
          (when event
            (case (core:back-gesture-event-phase event)
              ((:began :changed)
               (setf (nav-state-motion state) nil
                     (nav-state-drag state) (* +peek+ (float (core:back-gesture-event-progress event) 1f0))))
              (:cancelled
               (when (nav-state-drag state)
                 (move-pages state :return (nav-state-drag state)))))))
        (when (ui:take-back ui)
          (go-back))))))

(defun nav-bar (ui box-key title back-label back path)
  "The bar over the screens: a way back where there is one, and the title of the screen."
  (let* ((context (ui:ui-context ui))
         (rect (ui:rect-of ui box-key))
         (bar (ui:open-box ui :bar :id :nav-bar)))
    ;; Clear of the status bar, where the bar is under it.
    (setf (box:box-n1 bar) 1f0
          (box:box-pad-left bar) 8f0
          (box:box-pad-right bar) 8f0
          (box:box-pad-top bar) (+ 4f0 (max 0f0 (- (safe-edge context 0) (if rect (ui:rect-y rect) 0f0))))
          (box:box-pad-bottom bar) 4f0)
    (unwind-protect
         (widgets:row (:id :nav-bar-row :gap 8 :cross-align :center :min-height (style-metric :min-touch-target))
           (when (and back (rest path))
             (when (widgets:button back-label :id :nav-back :style :plain)
               (funcall back)
               (setf (ui:ui-consumed ui) t)))
           (when title
             (widgets:label title :id :nav-title :weight :bold)))
      (ui:close-box ui))))

(defun page (ui depth screen body offset shade)
  "One screen of a stack, OFFSET of the width to the right, SHADE dark."
  (let ((box (ui:open-box ui :page :id (list :screen depth screen))))
    (setf (box:box-n1 box) (float offset 1f0)
          (box:box-n2 box) (float shade 1f0)
          (box:box-cross-align box) :stretch
          (box:box-interactive box) t)
    (unwind-protect (funcall body screen)
      (ui:close-box ui))))

(defun call-nav-stack (id path body title back back-label flex)
  (let* ((ui ui:*ui*)
         (context (ui:ui-context ui))
         (column (ui:open-box ui :column :id (or id (widgets:required-id 'nav-stack))))
         (column-key (box:box-key column))
         (state (ui:state-of ui column-key #'make-nav-state)))
    (setf (box:box-cross-align column) :stretch
          (box:box-fill column) t
          (box:box-flex column) (float flex 1f0))
    (unwind-protect
         (progn
           (note-path state path)
           (let ((words (and path (funcall title (first path)))))
             (when (or words (and back (rest path)))
               (nav-bar ui column-key words back-label back path)))
           (let* ((pages (ui:open-box ui :pages :id :nav-pages))
                  (key (box:box-key pages)))
             (setf (box:box-flex pages) 1f0
                   (box:box-interactive pages) t)
             ;; A finger from the edge looks for what goes back by the box it is on.
             (ui:state-of ui key (lambda () state))
             (unwind-protect
                  (when path
                    (when back
                      (back-input ui state path key back))
                    (let* ((share (pages-share state context))
                           (depth (nav-state-depth state))
                           (motion (nav-state-motion state))
                           (under-shift (* (- +under-shift+) (- 1f0 share)))
                           (under-shade (* +under-shade+ (- 1f0 share))))
                      (cond ((eq motion :push)
                             (page ui (1- depth) (nav-state-leaving state) body under-shift under-shade)
                             (page ui depth (first path) body share 0f0))
                            ((eq motion :pop)
                             (page ui depth (first path) body under-shift under-shade)
                             (page ui (1+ depth) (nav-state-leaving state) body share 0f0))
                            (t
                             (when (and (plusp share) (rest path))
                               (page ui (1- depth) (second path) body under-shift under-shade))
                             (page ui depth (first path) body share 0f0)))))
               (ui:close-box ui))))
      (ui:close-box ui))
    nil))

(defmacro nav-stack ((screen path &key id title back back-label (flex 1)) &body body)
  "Screens over one another, the first of PATH (a list, the screen on top first) showing, with BODY
run to describe it, SCREEN being bound to it. A PUSH onto PATH slides the new screen in from the
right; a shorter PATH slides the top one away. BODY is run for both while they move, so it must
describe any screen it is given.

TITLE is a form that says the screen's title, in the bar over it. BACK is a form that goes back,
usually (pop path): it is run when the person taps the bar's button (BACK-LABEL, or ‹ Back), drags from the left edge
of an iPhone, or uses the system's back on Android. Screens are told apart by EQUAL, and each keeps
its own state while it is on the path. The :id is required."
  `(call-nav-stack ,id ,path
                   (lambda (,screen) (declare (ignorable ,screen)) ,@body)
                   (lambda (,screen) (declare (ignorable ,screen)) ,title)
                   ,(and back `(lambda () ,back))
                   (or ,back-label "‹ Back") ,flex))

;;; --- tabs along the bottom ---

(defun tab-bar (titles selected &key (id (widgets:required-id 'tab-bar)) badges)
  "A phone's bar of tabs: TITLES (strings) side by side across the width, the SELECTED one (an index)
marked, each with its badge from BADGES (a list as long, of strings, numbers or NIL). At the bottom of
the window it reaches under the home indicator. Returns the index now and whether the person changed
it this frame. The app draws the screen of the tab chosen."
  (let* ((ui ui:*ui*)
         (context (ui:ui-context ui))
         (box (ui:open-box ui :tab-bar :id id))
         (key (box:box-key box))
         (state (ui:state-of ui key #'widgets:make-choice-state))
         (rect (ui:rect-of ui key))
         (count (length titles))
         (new selected))
    (setf (box:box-data box) (cons titles state)
          (box:box-interactive box) t
          (box:box-focusable box) t
          (box:box-font box) (widgets:widget-face nil :button)
          (widgets:choice-state-badges state) (mapcar (lambda (badge) (and badge (princ-to-string badge)))
                                                      badges)
          ;; The room under the tabs, where the bar is the last thing in the window.
          (box:box-n2 box) (if (or (null rect)
                                   (and context (>= (+ (ui:rect-y rect) (ui:rect-h rect))
                                                    (- (core:context-height context) 0.5f0))))
                               (safe-edge context 2)
                               0f0))
    (when (and (widgets:track-click ui key) rect (plusp count))
      (setf new (max 0 (min (1- count)
                            (floor (- (ui:ui-pointer-x ui) (ui:rect-x rect))
                                   (/ (ui:rect-w rect) count))))))
    (when (= (ui:ui-focus ui) key)
      (dolist (event (copy-list (ui:ui-keys ui)))
        (let ((k (and (core:plain-modifiers-p (core:key-event-modifiers event))
                      (core:key-event-logical-key event))))
          (cond ((and (eql k core:+key-left+) (plusp new))
                 (ui:consume-key ui event)
                 (decf new))
                ((and (eql k core:+key-right+) (< new (1- count)))
                 (ui:consume-key ui event)
                 (incf new))))))
    (setf (box:box-n3 box) new
          (box:box-look box) (widgets:look-of ui key t))
    (ui:close-box ui)
    (values new (/= new selected))))

;;; --- a sheet from the bottom ---

(defconstant +grabber-room+ 28f0 "How much of the top of a sheet a mouse drags it by.")
(defconstant +throw-seconds+ 0.2f0
  "How much further a sheet let go of while moving would get: what decides where it comes to rest.")

(defstruct (sheet-state (:constructor make-sheet-state ()))
  ;; True while any of it is on the screen.
  (shown nil)
  ;; How tall it rests, how tall it shows now and how tall it is going to, in points.
  (detent 0f0 :type single-float)
  (height 0f0 :type single-float)
  (target 0f0 :type single-float)
  ;; The tallest it rests at.
  (most 0f0 :type single-float)
  ;; How it is moving: (from speed . start), or NIL.
  (motion nil)
  ;; Where on it the pointer holds it, while a mouse drags it.
  (grab nil))

;;; Dragged up, a sheet grows to its tallest before anything in it scrolls, as an iPhone's does.
(defmethod ui:drag-scrolls ((state sheet-state) dy)
  (let ((grows (< (sheet-state-height state) (sheet-state-most state))))
    (cond ((and grows (minusp dy)) :first)
          ((or grows (plusp dy)) :can)
          (t :end))))

(defun move-sheet (state target &optional (speed 0f0))
  (setf (sheet-state-target state) target
        (sheet-state-motion state) (list* (sheet-state-height state) speed (core:now-ns))))

(defun settle-sheet (state context)
  "Move STATE on to where it is going, as a spring does."
  (let ((motion (sheet-state-motion state)))
    (when motion
      (destructuring-bind (from speed . start) motion
        (if (and context (core:context-reduced-motion-p context))
            (setf (sheet-state-height state) (sheet-state-target state)
                  (sheet-state-motion state) nil)
            (multiple-value-bind (away going)
                (physics:spring (float (- from (sheet-state-target state)) 1d0) (float speed 1d0)
                                (/ (* 2 pi) 0.3d0) 1d0 (/ (- (core:now-ns) start) 1d9))
              (cond ((and (< (abs away) 0.5d0) (< (abs going) 5d0))
                     (setf (sheet-state-height state) (sheet-state-target state)
                           (sheet-state-motion state) nil))
                    (t
                     (setf (sheet-state-height state)
                           (max 0f0 (float (+ (sheet-state-target state) away) 1f0)))
                     (when context
                       (core:request-frame context))))))))))

(defun detent-height (detent room)
  (cond ((eq detent :half) (* 0.5f0 room))
        ((eq detent :full) room)
        ((realp detent) (min room (float detent 1f0)))
        (t (error "A sheet rests at :HALF, :FULL or a height in points, not ~s." detent))))

(defun release-sheet (state heights speed)
  "A finger or the pointer let go of the sheet going SPEED points a second downwards. True if that
dismisses it."
  (let* ((thrown (- (sheet-state-height state) (* speed +throw-seconds+)))
         (rest (first (sort (cons 0f0 (copy-list heights)) #'<
                            :key (lambda (height) (abs (- height thrown)))))))
    (cond ((zerop rest)
           (move-sheet state 0f0 (- speed))
           t)
          (t
           (setf (sheet-state-detent state) rest)
           (move-sheet state rest (- speed))
           nil))))

(defun begin-sheet (id open detents)
  "Start the float of a sheet if any of it shows: returns its box, the box that was open, and true if
the person dismissed it; or NIL."
  (let* ((ui ui:*ui*)
         (context (ui:ui-context ui))
         (id (or id (widgets:required-id 'bottom-sheet)))
         (owner (overlays:owner-key ui id))
         (state (ui:state-of ui owner #'make-sheet-state))
         (window (if context (core:context-height context) 0f0))
         (keyboard (if context (core:context-keyboard-inset context) 0f0))
         (room (max 0f0 (- window keyboard (safe-edge context 0) 12f0)))
         (heights (mapcar (lambda (detent) (detent-height detent room)) detents))
         (dismissed nil))
    (setf (sheet-state-most state) (reduce #'max heights :initial-value 0f0))
    (cond (open
           (cond ((not (sheet-state-shown state))
                  (setf (sheet-state-shown state) t
                        (sheet-state-height state) 0f0
                        (sheet-state-detent state) (first heights))
                  (move-sheet state (first heights)))
                 ;; It was let go of to close, and the app keeps it open: back it comes.
                 ((zerop (sheet-state-target state))
                  (move-sheet state (sheet-state-detent state)))))
          ((and (sheet-state-shown state) (plusp (sheet-state-target state)))
           (move-sheet state 0f0)))
    (settle-sheet state context)
    (when (and (not open) (not (sheet-state-motion state)) (zerop (sheet-state-height state)))
      (setf (sheet-state-shown state) nil))
    (when (sheet-state-shown state)
      (multiple-value-bind (scrim open-box)
          (ui:open-float ui :scrim owner :scrim (ui:make-float-spec :placement :fill))
        (setf (box:box-interactive scrim) t)
        (when (and open (= (ui:ui-hot ui) (box:box-key scrim)) (ui:ui-pressed ui))
          (ui:consume-press ui)
          (move-sheet state 0f0)
          (setf dismissed t))
        (ui:close-float ui open-box))
      (let ((spec (ui:make-float-spec :placement :sheet :modal t)))
        (multiple-value-bind (float open-box)
            (ui:open-float ui :sheet owner id spec)
          (let ((key (box:box-key float))
                (rect nil))
            (setf (box:box-interactive float) t)
            (ui:state-of ui key (lambda () state))
            (setf rect (ui:rect-of ui key))
            ;; A finger drags the sheet itself (or what is in it, once that is at its top).
            (let ((delta (ui:take-drag-delta ui key)))
              (when delta
                (unless (zerop delta)
                  (let ((height (- (sheet-state-height state) delta))
                        (most (sheet-state-most state)))
                    (setf (sheet-state-motion state) nil
                          (sheet-state-height state)
                          (float (max 0f0 (if (> height most) (+ most (* 0.3f0 (- height most))) height)) 1f0))
                    (core:request-frame context)))
                (let ((speed (ui:take-drag-release ui key)))
                  (when speed
                    (when (release-sheet state heights speed)
                      (setf dismissed t))
                    (core:request-frame context)))))
            ;; A mouse drags it by its top.
            (when (and (= (ui:ui-hot ui) key) (ui:ui-pressed ui))
              (ui:consume-press ui)
              (when (and rect (< (- (ui:ui-pointer-y ui) (ui:rect-y rect)) +grabber-room+))
                (setf (ui:ui-active ui) key
                      (sheet-state-grab state) (- (ui:ui-pointer-y ui) (ui:rect-y rect)))))
            (when (and (= (ui:ui-active ui) key) (sheet-state-grab state))
              (setf (sheet-state-motion state) nil
                    (sheet-state-height state)
                    (max 0f0 (min (sheet-state-most state)
                                  (- window keyboard (- (ui:ui-pointer-y ui) (sheet-state-grab state))))))
              (when (ui:ui-released ui)
                (ui:consume-release ui)
                (setf (ui:ui-active ui) 0
                      (sheet-state-grab state) nil)
                (when (release-sheet state heights 0f0)
                  (setf dismissed t))))
            ;; Laid out as tall as where it rests, and shown as tall as it has got to.
            (setf (ui:float-spec-x spec) (max (sheet-state-detent state) (sheet-state-height state))
                  (ui:float-spec-y spec) (sheet-state-height state)))
          (values float open-box dismissed))))))

(defun end-sheet (float open-box dismissed)
  (declare (ignore float))
  (let ((ui ui:*ui*))
    (ui:close-float ui open-box)
    (when (overlays:escape-pressed-p ui)
      (setf dismissed t))
    (when dismissed
      (setf (ui:ui-consumed ui) t))
    dismissed))

(defmacro bottom-sheet ((&key id open detents) &body body)
  "While OPEN, what BODY describes, one under another, in a sheet that comes up from the bottom of
the window over a scrim. DETENTS are the heights it rests at, :HALF, :FULL or points, the first the
one it opens at (:HALF and :FULL if not given); the person drags it between them. Returns true on the frame the person dismisses it
(a drag down past the shortest, a press on the scrim, Escape or the system's back), and the app then
stops saying it is open. A list in it scrolls; dragged down from its top, it moves the sheet. The
:id is required."
  (let ((float (gensym "FLOAT")) (open-box (gensym "OPEN")) (dismissed (gensym "DISMISSED"))
        (done (gensym "DONE")))
    `(multiple-value-bind (,float ,open-box ,dismissed) (begin-sheet ,id ,open (or ,detents '(:half :full)))
       (when ,float
         (let ((,done nil))
           (unwind-protect
                (progn ,@body
                       (setf ,done t)
                       (end-sheet ,float ,open-box ,dismissed))
             (unless ,done
               (ui:close-float ui:*ui* ,open-box))))))))
