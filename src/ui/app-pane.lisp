(defpackage #:almighty-bolt/ui/app-pane
  (:use #:cl)
  (:local-nicknames (#:event #:almighty-bolt/event)
                    (#:script #:almighty-bolt/replay/script)
                    (#:dl #:almighty-bolt/display-list)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:kept #:almighty-bolt/kept)
                    (#:settle #:almighty-bolt/settle)
                    (#:hash #:almighty-bolt/ui/hash)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:box #:almighty-bolt/ui/box)
                    (#:ui #:almighty-bolt/ui/ui)
                    (#:widgets #:almighty-bolt/ui/widgets)
                    (#:design-surface #:almighty-bolt/ui/design-surface)
                    (#:inspection #:almighty-bolt/ui/inspection)
                    (#:drag #:almighty-bolt/ui/drag)
                    (#:catalogue #:almighty-bolt/ui/catalogue)
                    (#:immediate #:almighty-bolt/ui/immediate)
                    (#:views #:almighty-bolt/ui/views))
  (:export #:app-pane
           #:app-pane-frames
           #:app-pane-variables
           #:app-pane-last-press
           #:app-pane-events
           #:app-pane-changes
           #:app-pane-frame-number
           #:set-app-pane-variable
           #:pin-app-pane-variable
           #:settle-app-pane
           #:app-pane-inside))

(in-package #:almighty-bolt/ui/app-pane)

;;; An app inside another, in a pane of it: a designer showing the app being made, working, at a
;;; zoom. The inner app is made once from its constructor and kept by the pane's id; it has a ui of
;;; its own and a context of its own, as large as the pane (divided by the zoom), that measures and
;;; draws text through the window's. The pointer over the pane, a press on it, the wheel and, while
;;; the pane has the keyboard, the keys are given to it as the window gives them, in its own points.
;;; It is laid out and drawn in its own points, and what it draws is made ZOOM times larger to show:
;;; its text drawn with fonts ZOOM times the size, so that it is sharp. While the pane has the
;;; keyboard and something in the inner app takes text, the window does: the input method's text
;;; and what it composes go to the inner app, and its candidates open by the inner app's caret.
;;; When the window's app is made again because its code changed, so is the inner app, from its
;;; constructor, keeping what its SESSION-LETs hold and what was done to its widgets, as a window's.
;;; The pane is kept by its id wherever in the window it is described (a pane of one dock, then of
;;; another), so the inner app is one app however the window is arranged. In design mode the inner
;;; app is shown and given nothing: a press on it picks the widget of a view it is on, and the pane
;;; outlines that widget and the one the pointer is over, as a design surface does.
;;; What the inner app's screen means (its semantic tree) is inside the pane's, where the pane
;;; shows it, for a screen reader and the machine interface (see APP-PANE-INSIDE).

;;; --- the inner app's context ---

(defstruct (pane-context (:include app-instance:context))
  "The context of an app in a pane: as large as the pane, its text measured and drawn by OUTER's,
at ZOOM."
  (outer nil)
  (zoom 1f0 :type single-float))

(defstruct (zoomed-font (:constructor zoomed-font (base zoomed)))
  "A font of a pane's context: BASE, the outer context's at the size asked for, which measures, and
ZOOMED, the same at the pane's zoom, which draws."
  base zoomed)

(defmethod app-instance:context-font ((context pane-context) name size &optional weight tracking)
  (let* ((outer (pane-context-outer context))
         (zoom (pane-context-zoom context))
         (tracking (or tracking 0))
         (base (app-instance:context-font outer name size weight tracking)))
    ;; Drawn ZOOM times larger, the space after each character too.
    (zoomed-font base (if (= zoom 1f0)
                          base
                          (app-instance:context-font outer name (* size zoom) weight (* tracking zoom))))))

(defmethod app-instance:context-font-metrics ((context pane-context) font)
  (app-instance:context-font-metrics (pane-context-outer context) (zoomed-font-base font)))

(defmethod app-instance:context-measure ((context pane-context) font string)
  (app-instance:context-measure (pane-context-outer context) (zoomed-font-base font) string))

(defmethod app-instance:context-break-lines ((context pane-context) font string width)
  (app-instance:context-break-lines (pane-context-outer context) (zoomed-font-base font) string width))

(defmethod app-instance:context-caret-x ((context pane-context) font string index)
  (app-instance:context-caret-x (pane-context-outer context) (zoomed-font-base font) string index))

(defmethod app-instance:context-index-at-x ((context pane-context) font string x)
  (app-instance:context-index-at-x (pane-context-outer context) (zoomed-font-base font) string x))

(defmethod app-instance:context-caret-rect ((context pane-context) font string index)
  (app-instance:context-caret-rect (pane-context-outer context) (zoomed-font-base font) string index))

(defmethod app-instance:context-push-text ((context pane-context) list font string x baseline color
                                           &optional turn)
  ;; Turned or not, the glyphs are drawn larger about the point the text starts at, X, BASELINE.
  (let ((start (dl:display-list-count list))
        (zoom (pane-context-zoom context)))
    (multiple-value-prog1
        (app-instance:context-push-text (pane-context-outer context) list (zoomed-font-zoomed font) string x
                                        baseline color turn)
      (unless (= zoom 1f0)
        (dl:unzoom-glyphs list start (float x 1f0) (float baseline 1f0) zoom)))))

(defmethod app-instance:context-push-image ((context pane-context) list image x y width height &key tint (opacity 1))
  ;; The image is drawn where the app says, in its points; the pane makes the whole list larger.
  (app-instance:context-push-image (pane-context-outer context) list image x y width height
                                   :tint tint :opacity opacity))

(defmethod app-instance:context-forget-glyphs ((context pane-context))
  (app-instance:context-forget-glyphs (pane-context-outer context)))

(defmethod app-instance:context-clipboard-text ((context pane-context))
  (app-instance:context-clipboard-text (pane-context-outer context)))

(defmethod app-instance:context-set-clipboard-text ((context pane-context) string)
  (app-instance:context-set-clipboard-text (pane-context-outer context) string))

(defmethod app-instance:context-choose-file ((context pane-context) kind types name callback)
  (app-instance:context-choose-file (pane-context-outer context) kind types name callback))

(defmethod app-instance:context-choose-photo ((context pane-context) callback)
  (app-instance:context-choose-photo (pane-context-outer context) callback))

(defmethod app-instance:context-share ((context pane-context) text url)
  (app-instance:context-share (pane-context-outer context) text url))

(defmethod app-instance:context-alert ((context pane-context) title message buttons destructive
                                       callback)
  (app-instance:context-alert (pane-context-outer context) title message buttons destructive
                              callback))

(defmethod app-instance:context-pick-date ((context pane-context) date callback)
  (app-instance:context-pick-date (pane-context-outer context) date callback))

(defmethod app-instance:context-web-sign-in ((context pane-context) url scheme callback)
  (app-instance:context-web-sign-in (pane-context-outer context) url scheme callback))

;;; --- the pane ---

(defconstant +frames-kept+ 120 "How many of the inner app's frames an app pane keeps the times of.")

(defconstant +events-kept+ 500
  "How many of the events given to the inner app, and of the changes to what it keeps, an app pane
keeps.")

(defstruct (app-pane-state (:constructor make-app-pane-state ()))
  (constructor nil)
  (instance nil)
  ;; What the inner app's SESSION-LETs keep, from one time it is made to the next.
  (kept (kept:make-kept-state))
  ;; How many times the window's app had been made again when the inner app was last made.
  (made-again 0 :type fixnum)
  ;; How many times views had been defined when the inner app last drew: one defined since (in a
  ;; designer, as it is edited) is drawn again.
  (views-version 0 :type fixnum)
  (context nil)
  ;; What the inner app drew, in its points, and that made ZOOM times larger, which is shown.
  (list (dl:make-display-list :capacity 4096))
  (shown (dl:make-display-list :capacity 4096))
  (zoom 0f0 :type single-float)
  (was-hot nil)
  ;; True from a press with Command down in design mode until it is let go of: the inner app has
  ;; that press, to try a widget.
  (trying nil)
  ;; What the input method is composing in the inner app, or NIL: it began and has not been
  ;; committed, by the input method or by the widget it is composed in.
  (composing nil)
  ;; The inner app's last frames, each the nanoseconds of its builds, its layout and its paint, in
  ;; a ring of +FRAMES-KEPT+ (the next to be written at FRAMES-NEXT), and how many there are.
  (frames (make-array (* 3 +frames-kept+) :element-type '(unsigned-byte 64) :initial-element 0))
  (frames-next 0 :type fixnum)
  (frames-count 0 :type fixnum)
  ;; How many frames the inner app has drawn.
  (frame-number 0 :type fixnum)
  ;; The last events given to the inner app, each (frame . form), and how many there have been;
  ;; the last changes to what its SESSION-LETs keep, each (frame name occurrence old new); and what
  ;; each kept at the last frame, by (name . occurrence). The newest of each first.
  (events '())
  (event-count 0 :type fixnum)
  (changes '())
  (last-values (make-hash-table :test 'equal))
  ;; The last press on each widget of a view the inner app draws, by (view . id): the number of
  ;; the frame it came in and the universal time it came at.
  (presses (make-hash-table :test 'equal)))

(defun note-frame (state context)
  "Keep the times of the frame of STATE's app just settled, from CONTEXT's phases."
  (let* ((slots (app-instance:context-phase-ns context))
         (builds (aref slots app-instance:+phase-all-builds+))
         (layout (aref slots app-instance:+phase-layout+))
         (paint (aref slots app-instance:+phase-paint+))
         (frames (app-pane-state-frames state))
         (at (* 3 (app-pane-state-frames-next state))))
    ;; Layout and paint are done in the last build: the build is what is left.
    (setf (aref frames at) (max 0 (- builds layout paint))
          (aref frames (+ at 1)) layout
          (aref frames (+ at 2)) paint
          (app-pane-state-frames-next state) (mod (1+ (app-pane-state-frames-next state))
                                                  +frames-kept+)
          (app-pane-state-frames-count state) (min +frames-kept+
                                                   (1+ (app-pane-state-frames-count state))))
    (incf (app-pane-state-frame-number state))
    (note-changes state)))

(defun keep-last (list)
  "LIST, newest first, with no more than +EVENTS-KEPT+ of it."
  (if (> (length list) +events-kept+)
      (subseq list 0 +events-kept+)
      list))

(defun note-changes (state)
  "Note each variable the inner app keeps whose value is not what it was at the last frame (by
EQUAL: a value changed in place, a list pushed onto destructively, is not seen to change)."
  (let ((last (app-pane-state-last-values state))
        (frame (app-pane-state-frame-number state))
        (changed nil))
    (dolist (variable (kept:kept-variables (app-pane-state-kept state)))
      (let* ((key (cons (getf variable :name) (getf variable :occurrence)))
             (new (getf variable :value)))
        (multiple-value-bind (old known) (gethash key last)
          (when (and known (not (equal old new)))
            (push (list frame (car key) (cdr key) old new) (app-pane-state-changes state))
            (setf changed t))
          (setf (gethash key last) new))))
    (when changed
      (setf (app-pane-state-changes state) (keep-last (app-pane-state-changes state))))))

(defvar *pane-states* (views:make-weak-table)
  "The state of the pane each app in a pane is in, by the app.")

(defun settle-pane (state)
  "Settle the frame of STATE's app, and make what it drew ZOOM times larger to show."
  (let ((inner (app-pane-state-context state)))
    (setf (app-instance:context-frame-requested inner) nil
          (app-instance:context-phases-p inner) t)
    (fill (app-instance:context-phase-ns inner) 0)
    (loop
      (handler-case
          ;; A frame of the inner app that fails shows the last one that did not, with the error
          ;; over it, as a window's does, and the window it is in goes on.
          (progn (let ((app-instance:*show-frame-errors* t))
                   (settle:settle-frame (app-pane-state-instance state) inner
                                        (app-pane-state-list state)))
                 (dl:zoom-display-list (app-pane-state-shown state) (app-pane-state-list state)
                                       (pane-context-zoom inner))
                 (note-frame state inner)
                 (return))
        (dl:display-list-full ()
          (let ((capacity (* 2 (dl:display-list-capacity (app-pane-state-list state)))))
            (setf (app-pane-state-list state) (dl:make-display-list :capacity capacity)
                  (app-pane-state-shown state) (dl:make-display-list :capacity capacity))))))))

(defun settle-app-pane (instance)
  "Settle the frame of INSTANCE, an app in an app pane, now: for a tool that works it between
frames (the inspector's actions) and must see what each step did. The window shows it at its next
frame."
  (let ((state (gethash instance *pane-states*)))
    (when state
      (settle-pane state)
      (app-instance:request-frame (pane-context-outer (app-pane-state-context state))))))

(defun app-pane-frames (instance)
  "The times of the last frames (as many as 120) of INSTANCE, an app in an app pane, as APP-PANE
returns it: a list, oldest first, of each frame's build, layout and paint, in nanoseconds, the build
being the builds' time but the layout's and the paint's. NIL for an app in no pane."
  (let ((state (and instance (gethash instance *pane-states*))))
    (when state
      (let ((frames (app-pane-state-frames state))
            (count (app-pane-state-frames-count state))
            (next (app-pane-state-frames-next state)))
        (loop :for i :from (- next count) :below next
              :for at = (* 3 (mod i +frames-kept+))
              :collect (list (aref frames at) (aref frames (+ at 1)) (aref frames (+ at 2))))))))

(defun pane-store (instance)
  (let ((state (and instance (gethash instance *pane-states*))))
    (unless state
      (error "~s is not an app in an app pane." instance))
    (app-pane-state-kept state)))

(defun app-pane-variables (instance)
  "The variables that INSTANCE, an app in an app pane, keeps with SESSION-LET, live: a list of one
property list for each, of :name (its symbol), :occurrence (1, or more for a name the app binds
again), :value, :form (its initial form, as written) and :pinned. NIL for an app in no pane."
  (and instance (gethash instance *pane-states*)
       (kept:kept-variables (pane-store instance))))

(defun set-app-pane-variable (instance name value &key (occurrence 1))
  "Give the variable NAME that INSTANCE, an app in an app pane, keeps with SESSION-LET (the
OCCURRENCE-th of that name) VALUE; the app is drawn again with it. Returns VALUE."
  (kept:set-kept-value (pane-store instance) name value occurrence)
  (settle-app-pane instance)
  value)

(defun pin-app-pane-variable (instance name pinned &key (occurrence 1))
  "Pin the variable NAME that INSTANCE, an app in an app pane, keeps with SESSION-LET (the
OCCURRENCE-th of that name), or with PINNED NIL unpin it: pinned, it keeps its value when the app is
made again even if its initial form was edited."
  (kept:pin-kept (pane-store instance) name pinned occurrence))

(defun app-pane-last-press (instance view id)
  "When the widget ID of the view VIEW was last pressed in INSTANCE, an app in an app pane: the
number of the frame the press came in (the app's frames counted from its first) and the universal
time it came at, as two values; NIL if it has not been pressed (or the app is in no pane)."
  (let* ((state (and instance (gethash instance *pane-states*)))
         (press (and state (gethash (cons view id) (app-pane-state-presses state)))))
    (and press (values (car press) (cdr press)))))

(defun app-pane-events (instance)
  "The last events (as many as 500) given to INSTANCE, an app in an app pane, oldest first: each a
list of the number of the frame it came in and the form a replay script writes it as, without its
time ((:key :kind :down :logical-key #\\a), see SAVE-SCRIPT); and, as a second value, how many there
have been. Only what the pane gave the app: a press that picks a widget in design mode is not one.
NIL and 0 for an app in no pane."
  (let ((state (and instance (gethash instance *pane-states*))))
    (if state
        (values (reverse (mapcar (lambda (event) (list (car event) (cdr event)))
                                 (app-pane-state-events state)))
                (app-pane-state-event-count state))
        (values nil 0))))

(defun app-pane-changes (instance)
  "The last changes (as many as 500) to what INSTANCE, an app in an app pane, keeps with SESSION-LET,
oldest first: each a property list of :frame (the number of the frame the change was seen after),
:name, :occurrence, :old and :new. A value is compared with the one before it by EQUAL, at each
frame, so a value changed in place is not seen to change. NIL for an app in no pane."
  (let ((state (and instance (gethash instance *pane-states*))))
    (and state
         (reverse (mapcar (lambda (change)
                            (destructuring-bind (frame name occurrence old new) change
                              (list :frame frame :name name :occurrence occurrence :old old :new new)))
                          (app-pane-state-changes state))))))

(defun app-pane-frame-number (instance)
  "How many frames INSTANCE, an app in an app pane, has drawn: the number of its last frame, as
APP-PANE-EVENTS, APP-PANE-CHANGES and APP-PANE-LAST-PRESS count them. NIL for an app in no pane."
  (let ((state (and instance (gethash instance *pane-states*))))
    (and state (app-pane-state-frame-number state))))

(defun note-press (state x y)
  "Note a press at X, Y (in the inner app's points) on the widget of a view there, if there is one."
  (let ((inner-ui (inner-ui state)))
    (when inner-ui
      (multiple-value-bind (name id) (view-widget-at inner-ui x y)
        (when name
          (setf (gethash (cons name id) (app-pane-state-presses state))
                (cons (1+ (app-pane-state-frame-number state)) (get-universal-time))))))))

(defun app-pane-inside (ui key)
  "If the box KEY of UI's last frame is an app pane, the app in it, its zoom, and whether the pane
has the keyboard; otherwise NIL."
  (let ((state (gethash key (ui:ui-states ui))))
    (when (and (app-pane-state-p state) (app-pane-state-instance state))
      (values (app-pane-state-instance state)
              (pane-context-zoom (app-pane-state-context state))
              (= (ui:ui-focus ui) key)))))

(defun make-inner (state)
  "The app that STATE's constructor makes, with STATE's store for what it keeps."
  (kept:with-kept-state ((app-pane-state-kept state))
    (immediate:make-immediate-app (funcall (app-pane-state-constructor state)))))

(defun make-inner-again (state id)
  "Make STATE's app again from its constructor, in place of the one it has, which hands on what it
kept (INHERIT-STATE). If that fails, the one it has stays, and what went wrong is said."
  (let ((old (app-pane-state-instance state)))
    (handler-case
        (let ((new (make-inner state)))
          (handler-case (app-instance:inherit-state new old)
            (error (condition)
              (app-instance:retire-app new)
              (error condition)))
          (remhash old *pane-states*)
          (setf (app-pane-state-instance state) new
                (gethash new *pane-states*) state)
          (app-instance:retire-app old)
          t)
      (error (condition)
        (format *error-output* "~&Hot reload: the app in the pane ~s could not be made again, so ~
                                the old one stays: ~a~%" id condition)
        (finish-output *error-output*)
        nil))))

(defun deliver (state event)
  "Give EVENT to the inner app, and note it, as a replay script has it, with the frame it comes in."
  (let ((form (ignore-errors (script:event-form event))))
    (when form
      (incf (app-pane-state-event-count state))
      (setf (app-pane-state-events state)
            (keep-last (cons (cons (1+ (app-pane-state-frame-number state)) form)
                             (app-pane-state-events state))))))
  (app-instance:handle-event (app-pane-state-instance state) event)
  t)

(defun pointer-event (kind x y &key button (buttons 0) (clicks 0))
  (event:make-pointer-event :timestamp 0 :kind kind :x (float x 1d0) :y (float y 1d0) :button button
                            :buttons buttons :click-count clicks))

;;; --- designing in it ---

(defun inner-ui (state)
  "The ui of STATE's app, if it is an immediate app whose last frame did not fail, or NIL."
  (let ((instance (app-pane-state-instance state)))
    (and (typep instance 'immediate:immediate-app)
         (null (immediate:immediate-app-failure instance))
         (immediate:immediate-app-ui instance))))

(defun widget-box (box name id)
  "The box that is the widget ID of the view NAME, as VIEW-WIDGET found it from BOX: BOX or one it
is in, the view's outermost if none has the id (the code gave it another)."
  (let ((outermost box))
    (loop :for at = box :then (box:box-parent at)
          :while (and at (eq (box:box-view at) name))
          :do (when (eq (box:box-id at) id)
                (return-from widget-box at))
              (setf outermost at))
    outermost))

(defun view-widget-at (ui x y)
  "The widget of a view under X, Y (in the inner app's points) in UI's last frame: the view's name,
the widget's id and where its box is (x, y, width and height), or NIL."
  (let ((box (inspection:box-at ui x y)))
    (when box
      (multiple-value-bind (name id) (views:view-widget box)
        (when name
          (let ((widget (widget-box box name id)))
            (multiple-value-bind (found wx wy) (inspection:box-by-key ui (box:box-key widget))
              (when found
                (values name id (list wx wy (box:box-w widget) (box:box-h widget)))))))))))

(defun view-widget-place (ui name id)
  "Where the widget ID of the view NAME is in UI's last frame (x, y, width and height), or NIL."
  (inspection:walk-frame ui (lambda (box x y left top right bottom)
                              (declare (ignore left top right bottom))
                              (when (and (eq (box:box-view box) name) (eql (box:box-id box) id))
                                (return-from view-widget-place
                                  (list x y (box:box-w box) (box:box-h box))))))
  nil)

(defun outline-widget (ui owner id place rect zoom color)
  "A frame of COLOR round PLACE (in the inner app's points), where the pane at RECT shows it: one of
OWNER's floats, called ID."
  (when place
    (destructuring-bind (x y w h) place
      (multiple-value-bind (float open)
          (ui:open-float ui :outline owner id
                         (ui:make-float-spec :placement :at :x (+ (ui:rect-x rect) (* x zoom))
                                             :y (+ (ui:rect-y rect) (* y zoom)) :tool t))
        (setf (box:box-pref-w float) (float (* w zoom) 1f0)
              (box:box-pref-h float) (float (* h zoom) 1f0)
              (box:box-color float) color)
        (ui:close-float ui open)))))

(defun container-node-p (name id)
  "True if ID is a widget of the view NAME that holds others (a column, a row ...)."
  (labels ((find-node (form)
             (destructuring-bind (kind form-id &optional options &rest children) form
               (declare (ignore options))
               (if (eq form-id id)
                   (catalogue:entry-container-p (catalogue:find-entry kind))
                   (some #'find-node children)))))
    (let ((form (views:find-view name)))
      (and form (find-node form)))))

(defun container-at (ui x y)
  "The innermost container of a view under X, Y (in the inner app's points) in UI's last frame: the
view's name, the container's id, its box and where it is (x and y), or NIL."
  (let ((found nil))
    (inspection:walk-frame ui (lambda (box bx by left top right bottom)
                                (declare (ignore left top right bottom))
                                (when (and (box:box-view box) (box:box-id box)
                                           (<= bx x) (< x (+ bx (box:box-w box)))
                                           (<= by y) (< y (+ by (box:box-h box)))
                                           (container-node-p (box:box-view box) (box:box-id box)))
                                  (setf found (list (box:box-view box) (box:box-id box) box bx by)))))
    (values-list found)))

(defun place-in (box bx by x y)
  "Where among the children of the container BOX (at BX, BY) a drop at X, Y goes, all in the inner
app's points: the index among its children with ids (the view's widgets), and where the marker of it
is (x, y, width and height)."
  (let ((horizontal (eq (box:box-kind box) :row))
        (index 0)
        (edge nil))
    (loop :for child :across (box:box-children box)
          :when (box:box-id child)
            :do (let* ((start (if horizontal (+ bx (box:box-x child)) (+ by (box:box-y child))))
                       (end (+ start (if horizontal (box:box-w child) (box:box-h child)))))
                  (if (< (if horizontal x y) (/ (+ start end) 2))
                      (progn (setf edge (or edge start))
                             (return))
                      (setf index (1+ index)
                            edge end))))
    (let ((edge (or edge (if horizontal bx by))))
      (if horizontal
          (values index (- edge 1) by 2 (box:box-h box))
          (values index bx (- edge 1) (box:box-w box) 2)))))

(defparameter +pane-root+ (hash:hash-of :app-pane)
  "What an app pane's key is made from in place of its parent's, so that it is kept by its id
wherever in the window it is described.")

(defun app-pane (constructor &key (id (widgets:required-id 'app-pane)) (zoom 1) width height (flex 0)
                               min-width min-height max-width max-height (mode :run) selected
                               appearance theme tag)
  "The app that CONSTRUCTOR (a function, or the name of one, as OPEN-APP takes) makes, working, in
an area of this window, at ZOOM (1 as it is; 2 twice as large). It is made the first time and kept
by the pane's id, wherever in the window the pane is (two app panes of a window have two ids), and
made again if CONSTRUCTOR is another. The pointer and the wheel over the area, and the keys while it
has the keyboard (a press gives it), are the inner app's, in its own points. WIDTH and HEIGHT fix
the area's size, as a container's; with neither, give it a FLEX.

With MODE :design the inner app is given nothing: it is shown as it is, and a press on it picks the
widget of a view (DEFINE-VIEW) it is on. The pane outlines that widget and the one the pointer is
over; SELECTED, a list of a view's name and a widget's id, is marked as chosen, with corner
brackets and, if TAG is given, a tag over it that says TAG. A press with
Command down is the inner app's, and what follows until it is let go of: to try a widget.

APPEARANCE, :light or :dark, is the inner app's in place of the window's. THEME, a theme or its name, is
what the inner app is drawn in, if it gives none of its own, in place of the one that windows are in.

What is dragged (DRAG-SOURCE) over it in design mode goes into the container of a view under the
pointer, among its widgets where it is, which a marker shows; a widget of a view pressed and moved
is dragged, carrying (:move id).

Returns the inner app (for a tool that looks at it, as the inspector does); on the frame of a press
in design mode on a widget of a view, the view's name and the widget's id; and on the frame of a
drop, what was dropped, as a list of the payload, the view's name, the id of the container it goes
into and the index among that container's widgets. The :id is required."
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :canvas :id id :rooted-at +pane-root+))
         (key (box:box-key box))
         (state (ui:state-of ui key #'make-app-pane-state))
         (rect (ui:rect-of ui key))
         (hot (= (ui:ui-hot ui) key))
         ;; A press with the shortcut key down (Command, or Control), designing, tries the widget:
         ;; the inner app has it, and what follows until it is let go of.
         (trying (and (eq mode :design)
                      (or (app-pane-state-trying state)
                          (and hot (ui:ui-pressed ui)
                               (event:modifier-down-p (ui:ui-press-modifiers ui)
                                                      event:+modifier-shortcut+)))))
         (design (and (eq mode :design) (not trying)))
         (zoom (float zoom 1f0))
         (outer (ui:ui-context ui))
         (moved nil)
         (picked-view nil)
         (picked-id nil)
         (hover nil)
         (drop nil))
    (widgets:set-size-limits box width height min-width min-height max-width max-height)
    (setf (box:box-interactive box) t
          (box:box-focusable box) (not design)
          (box:box-moves box) t
          (box:box-pref-w box) (float (or width 0) 1f0)
          (box:box-pref-h box) (float (or height 0) 1f0)
          (box:box-flex box) (float flex 1f0))
    ;; The inner app, made the first time and when it is another, with a store of its own; and made
    ;; again, keeping what it kept, when the window's app has been made again.
    (unless (and (app-pane-state-instance state)
                 (eq constructor (app-pane-state-constructor state)))
      (setf (app-pane-state-constructor state) constructor
            (app-pane-state-kept state) (kept:make-kept-state)
            (app-pane-state-made-again state) (ui:ui-made-again ui)
            (app-pane-state-instance state) (make-inner state)
            (gethash (app-pane-state-instance state) *pane-states*) state
            (app-pane-state-context state)
            (make-pane-context :outer outer
                               :requester (lambda (context)
                                            (setf (app-instance:context-frame-requested context) t)
                                            (app-instance:request-frame (pane-context-outer context))))
            moved t))
    (when (/= (app-pane-state-views-version state) (views:views-version))
      (setf (app-pane-state-views-version state) (views:views-version)
            moved t))
    (when (/= (app-pane-state-made-again state) (ui:ui-made-again ui))
      (setf (app-pane-state-made-again state) (ui:ui-made-again ui))
      (when (make-inner-again state id)
        (setf moved t)))
    (let ((inner (app-pane-state-context state)))
      ;; The system gone dark or light, or the appearance or the theme given another: the inner app is
      ;; drawn again, in its new theme. In a pane of an app that is in one itself, it is in that one's.
      (unless (and (eq (app-instance:context-appearance inner)
                       (or appearance (app-instance:context-appearance outer)))
                   (eq (app-instance:context-theme inner)
                       (or theme (app-instance:context-theme outer))))
        (setf moved t))
      ;; The window's, which the inner app follows, and its size, the pane's in its points.
      (when (or (not (eq outer (pane-context-outer inner)))
                (/= zoom (pane-context-zoom inner)))
        (clrhash (app-instance:context-face-cache inner))
        (setf (app-instance:context-last-face inner) nil))
      (setf (pane-context-outer inner) outer
            (pane-context-zoom inner) zoom
            (app-instance:context-scale inner) (app-instance:context-scale outer)
            (app-instance:context-appearance inner) (or appearance
                                                        (app-instance:context-appearance outer))
            (app-instance:context-theme inner) (or theme (app-instance:context-theme outer))
            (app-instance:context-window inner) (app-instance:context-window outer))
      (when rect
        (let ((w (/ (ui:rect-w rect) zoom)) (h (/ (ui:rect-h rect) zoom)))
          (unless (and (= w (app-instance:context-width inner))
                       (= h (app-instance:context-height inner))
                       (= zoom (app-pane-state-zoom state)))
            (setf (app-instance:context-width inner) w
                  (app-instance:context-height inner) h
                  (app-pane-state-zoom state) zoom
                  moved t)))
        ;; The pointer, in the inner app's points.
        (let ((x (/ (- (ui:ui-pointer-x ui) (ui:rect-x rect)) zoom))
              (y (/ (- (ui:ui-pointer-y ui) (ui:rect-y rect)) zoom)))
          ;; Designing: what is under the pointer is found in what the inner app last drew, and a
          ;; press picks it; the inner app has none of it.
          (when (and design hot)
            (let ((inner-ui (inner-ui state)))
              (when inner-ui
                (multiple-value-bind (name widget place) (view-widget-at inner-ui x y)
                  (setf hover (and name
                                   (not (and (eq name (first selected))
                                             (eql widget (second selected))))
                                   place))
                  (when (ui:ui-pressed ui)
                    (ui:consume-press ui)
                    (setf picked-view name
                          picked-id widget)
                    ;; Moved, the widget is dragged.
                    (when name
                      (drag:begin-drag key (list :move widget)
                                       (format nil "~(~s~)" widget))))
                  ;; What is dragged over it goes into the container under the pointer.
                  (when (drag:dragging)
                    (multiple-value-bind (view into container cx cy) (container-at inner-ui x y)
                      (when view
                        (multiple-value-bind (index mx my mw mh) (place-in container cx cy x y)
                          (let ((payload (drag:take-drop)))
                            (if payload
                                (setf drop (list payload view into index))
                                (drag:show-insertion key (+ (ui:rect-x rect) (* mx zoom))
                                                     (+ (ui:rect-y rect) (* my zoom))
                                                     (* mw zoom) (* mh zoom))))))))))))
          (when design
            (drag:follow-drag key)
            (drag:drag-ghost key))
          (when (and (not design) hot (ui:ui-pressed ui))
            (note-press state x y)
            (ui:consume-press ui)
            (setf (ui:ui-active ui) key)
            (ui:focus-by-click ui key)
            (setf moved (deliver state (pointer-event :down x y :button 0 :buttons 1
                                                                :clicks (ui:ui-click-count ui)))))
          (when (and (not design) hot (ui:consume-secondary-press ui))
            (deliver state (pointer-event :down x y :button 1 :buttons 2 :clicks 1))
            (setf moved (deliver state (pointer-event :up x y :button 1))))
          (when (and (not design) (ui:ui-moved ui) (or hot (= (ui:ui-active ui) key)))
            (setf (ui:ui-moved ui) nil
                  moved (deliver state (pointer-event :move x y
                                                      :buttons (if (and (= (ui:ui-active ui) key)
                                                                        (ui:ui-down ui))
                                                                   1 0)))))
          (when (and (= (ui:ui-active ui) key) (ui:ui-released ui))
            (ui:consume-release ui)
            (setf (ui:ui-active ui) 0
                  moved (deliver state (pointer-event :up x y :button 0))))
          (when (and (not design) hot)
            (multiple-value-bind (dx dy) (ui:consume-wheel ui)
              (when (or (/= dx 0f0) (/= dy 0f0))
                (setf moved (deliver state (event:make-wheel-event :timestamp 0 :x (float x 1d0)
                                                                   :y (float y 1d0) :dx (float dx 1d0)
                                                                   :dy (float dy 1d0)))))))))
      ;; The pointer gone, or the inner app no longer given it.
      (when (and (app-pane-state-was-hot state) (not (and hot (not design))))
        (setf moved (deliver state (pointer-event :leave -1 -1))))
      (setf (app-pane-state-was-hot state) (and hot (not design)))
      ;; The keys, while the pane has the keyboard: those no widget of this window took.
      (when (and (not design) (= (ui:ui-focus ui) key))
        (dolist (event (copy-list (ui:ui-inputs ui)))
          (typecase event
            (event:key-event
             (when (member event (ui:ui-keys ui) :test #'eq)
               (ui:consume-key ui event)
               (ui:consume-input ui event)
               (setf moved (deliver state event))))
            ((or event:text-input-event event:composition-event)
             (ui:consume-input ui event)
             (when (typep event 'event:composition-event)
               (setf (app-pane-state-composing state)
                     (unless (eq (event:composition-event-kind event) :committed)
                       (event:composition-event-text event))))
             (setf moved (deliver state event))))))
      ;; The keyboard went elsewhere while the inner app was composing: what was composed stays
      ;; where it was, as it does in a field of the window's own, and the window's input method
      ;; drops it.
      (let ((composed (app-pane-state-composing state)))
        (when (and composed (/= (ui:ui-focus ui) key))
          (setf (app-pane-state-composing state) nil
                moved (deliver state (event:make-composition-event :timestamp 0 :kind :committed
                                                                   :text composed)))))
      ;; Its frame, when something happened to it or it asked for one; then made ZOOM times larger.
      ;; Not before the pane has been laid out, when its size is not known (its first frame), but in
      ;; the window's next, which it asks for.
      (if rect
          (let ((due (app-instance:context-frame-at inner)))
            (when (or moved (app-instance:context-frame-requested inner)
                      (and due (<= due (app-instance:context-now-ns outer))))
              (settle-pane state)
              (setf (ui:ui-consumed ui) t)
              ;; A widget of the inner app may have committed the composition itself (a press that
              ;; moved its caret, or its keyboard going elsewhere), or nothing there takes text now.
              (when (or (not (app-instance:context-text-input-p inner))
                        (app-instance:context-text-input-moved inner))
                (setf (app-pane-state-composing state) nil)))
            ;; When it wants a frame later (a caret that blinks), the window does.
            (let ((next (app-instance:context-frame-at inner)))
              (when next
                (app-instance:request-frame-at outer next))))
          (app-instance:request-frame outer))
      (when (and hot (not design))
        (ui:want-cursor ui key (app-instance:context-cursor inner)))
      ;; What takes text in the inner app takes it in the window, with its caret where the pane
      ;; shows it.
      (when (and rect (not design) (= (ui:ui-focus ui) key)
                 (app-instance:context-text-input-p inner))
        ;; It may have gone from one thing to another inside the pane, which this window's focus,
        ;; the pane's all along, does not show. Told once.
        (when (app-instance:context-text-input-moved inner)
          (setf (app-instance:context-text-input-moved inner) nil
                (app-instance:context-text-input-moved outer) t))
        (let ((caret (app-instance:context-text-input-rect inner)))
          (app-instance:set-text-input-caret outer
                                             (+ (ui:rect-x rect) (* zoom (aref caret 0)))
                                             (+ (ui:rect-y rect) (* zoom (aref caret 1)))
                                             (* zoom (aref caret 2))
                                             (* zoom (aref caret 3))))))
    (let ((shown (app-pane-state-shown state)))
      (setf (box:box-data box) shown
            (box:box-n3 box) (dl:display-list-hash shown)
            (box:box-look box) (widgets:look-of ui key t)))
    (ui:close-box ui)
    ;; The press that tried a widget let go of.
    (setf (app-pane-state-trying state) (and trying (= (ui:ui-active ui) key)))
    ;; Designing: what the pointer is over, and what is chosen, where the inner app drew it now.
    (when (and design rect)
      (outline-widget ui key :hover hover rect zoom (theme:theme-dim-text theme:*theme*))
      (let* ((inner-ui (and selected (inner-ui state)))
             (place (and inner-ui (view-widget-place inner-ui (first selected) (second selected)))))
        (when place
          (destructuring-bind (x y w h) place
            (design-surface:mark-selection key (theme:theme-ring theme:*theme*) tag
                                           :x (+ (ui:rect-x rect) (* x zoom))
                                           :y (+ (ui:rect-y rect) (* y zoom))
                                           :w (* w zoom) :h (* h zoom))))))
    (values (app-pane-state-instance state) picked-view picked-id drop)))
