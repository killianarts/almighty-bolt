(defpackage #:almighty-bolt/ui/edit-bar
  (:use #:cl)
  (:local-nicknames (#:box #:almighty-bolt/ui/box)
                    (#:ui #:almighty-bolt/ui/ui)
                    (#:core #:almighty-bolt/internals)
                    (#:widgets #:almighty-bolt/ui/widgets))
  (:export #:edit-controls))

(in-package #:almighty-bolt/ui/edit-bar)

;;; What a finger has in place of a keyboard's shortcuts and a mouse's drag: a knob under each end
;;; of the selection, and a bar over it with Cut, Copy, Paste and Select All. They float over the
;;; interface, and show for a selection that a finger made (a double tap, a long press) until the
;;; person types, presses elsewhere or does one of the things.
;;;
;;; The widget whose text it is says how to read it, change it and find a place in it.

(defconstant +handle-size+ 32f0 "The square a finger hits a knob in.")
(defconstant +bar-height+ 52f0 "About how tall the bar is, which it goes over the selection by.")

;;; A finger held on a text selects the word and brings these up.
(defmethod ui:holds-press-p ((state widgets:text-press))
  (widgets:text-press-selects state))

(defun long-press (ui owner press text index-at replace)
  "A finger held on the widget OWNER: select the word under it, or put the caret where there is none,
unless it is on the selection there is already; and bring the knobs and the bar up."
  (when (and (ui:ui-touch-p ui) (= (ui:ui-hot ui) owner) (ui:ui-secondary-pressed ui))
    (ui:consume-secondary-press ui)
    (ui:focus-by-click ui owner)
    (let ((x (ui:ui-pointer-x ui))
          (y (ui:ui-pointer-y ui)))
      (multiple-value-bind (index character) (funcall index-at x y)
        (let ((state (funcall text)))
          (unless (and (core:text-state-selection-p state)
                       (<= (core:text-state-selection-start state) index
                           (core:text-state-selection-end state)))
            (funcall replace
                     (let ((string (core:text-state-string state)))
                       ;; On a word, the word; past the end or in a space, the caret goes there.
                       (if (and (< character (length string))
                                (not (member (char string character) '(#\Space #\Tab #\Newline))))
                           (widgets:press-text press state index character 2)
                           (core:text-place-caret state index)))))))
      (setf (widgets:text-press-controls press) (cons x y)))))

(defun handle (ui owner press which index position index-at text replace)
  "The knob under the end of the selection at INDEX, WHICH being :FROM or :TO. Returns its key."
  (multiple-value-bind (x top bottom) (funcall position index)
    (if (null x)
        0
        (multiple-value-bind (float open)
            (ui:open-float ui :text-handle owner (list :handle which)
                           ;; Outward from the end it is under, so that the two knobs of a short
                           ;; selection are not on each other.
                           (ui:make-float-spec :placement :at
                                               :x (if (eq which :from) (- x +handle-size+) x)
                                               :y (- bottom 4f0)))
          (let ((key (box:box-key float))
                (px (ui:ui-pointer-x ui))
                (py (ui:ui-pointer-y ui)))
            (setf (box:box-interactive float) t
                  (box:box-n1 float) (if (eq which :from) 1f0 2f0))
            (ui:close-float ui open)
            (when (and (= (ui:ui-hot ui) key) (ui:ui-pressed ui))
              (ui:consume-press ui)
              (let ((state (funcall text)))
                ;; How far the finger is from the middle of the line at this end, and the end that
                ;; stays.
                (setf (ui:ui-active ui) key
                      (widgets:text-press-grab press)
                      (list (- px x) (- py (/ (+ top bottom) 2f0))
                            (if (eq which :from)
                                (core:text-state-selection-end state)
                                (core:text-state-selection-start state))))))
            (when (and (= (ui:ui-active ui) key) (widgets:text-press-grab press))
              (when (ui:ui-down ui)
                (destructuring-bind (dx dy fixed) (widgets:text-press-grab press)
                  (let ((to (funcall index-at (- px dx) (- py dy)))
                        (state (funcall text)))
                    (when (and (/= to fixed)
                               (/= to (core:text-state-caret state)))
                      (funcall replace
                               (core:text-place-caret (core:text-place-caret state fixed) to :extend t))
                      (setf (ui:ui-consumed ui) t)))))
              (when (ui:ui-released ui)
                (ui:consume-release ui)
                (setf (ui:ui-active ui) 0
                      (widgets:text-press-grab press) nil)))
            key)))))

(defun bar (ui owner x y items)
  "The bar with ITEMS, (label id function) each, its top left corner at X, Y."
  (multiple-value-bind (float open)
      (ui:open-float ui :popover owner :edit-bar (ui:make-float-spec :placement :at :x x :y y))
    (setf (box:box-interactive float) t)
    (unwind-protect
         (widgets:row (:id :edit-items :gap 4)
           (loop :for (label id function) :in items
                 :do (when (widgets:button label :id id)
                       (funcall function)
                       (setf (ui:ui-consumed ui) t))))
      (ui:close-float ui open))
    ;; A press between the buttons is the bar's.
    (when (and (= (ui:ui-hot ui) (box:box-key float)) (ui:ui-pressed ui))
      (ui:consume-press ui))))

(defun edit-controls (ui owner press &key text replace index-at position secure read-only)
  "What a finger uses on the text of the widget with the key OWNER, whose state is PRESS: a long press
there, and while they are up the knobs and the bar. TEXT returns the text-state; REPLACE is called
with a new one, and true if it changes the text, so that it can be undone; INDEX-AT, called with a
point, returns the place in the text nearest it and the character it is over; POSITION, called with
a place, returns its x and the top and bottom of its line in the window, or NIL where it is not in
sight (without POSITION there are no knobs). A SECURE text is not copied, and a READ-ONLY one not
changed."
  (long-press ui owner press text index-at replace)
  (let ((at (widgets:text-press-controls press)))
    (when at
      (let* ((context (ui:ui-context ui))
             (state (funcall text))
             (selected (core:text-state-selection-p state))
             (string (core:text-state-string state))
             (first (ui:ui-count ui))
             (keys '())
             (x (car at))
             (top (- (cdr at) 12f0))
             (bottom (+ (cdr at) 12f0)))
        (when position
          (multiple-value-bind (start-x start-top start-bottom)
              (funcall position (if selected
                                    (core:text-state-selection-start state)
                                    (core:text-state-caret state)))
            (when start-x
              (setf x start-x top start-top bottom start-bottom)))
          (when selected
            (push (handle ui owner press :from (core:text-state-selection-start state)
                          position index-at text replace)
                  keys)
            (push (handle ui owner press :to (core:text-state-selection-end state)
                          position index-at text replace)
                  keys)))
        ;; While a knob is dragged the bar is out of the way of the text.
        (unless (widgets:text-press-grab press)
          (let ((items '())
                (edge (if context (aref (core:context-safe-area context) 0) 0f0)))
            (flet ((item (label id function)
                     (push (list label id function) items))
                   (copy ()
                     (core:context-set-clipboard-text context (core:text-state-selected-string (funcall text))))
                   (done ()
                     (setf (widgets:text-press-controls press) nil)))
              (when (and selected (not secure) (not read-only))
                (item "Cut" :edit-cut (lambda ()
                                        (copy)
                                        (funcall replace (core:text-insert (funcall text) "") t)
                                        (done))))
              (when (and selected (not secure))
                (item "Copy" :edit-copy (lambda () (copy) (done))))
              ;; The clipboard is not read until Paste is pressed: an iPhone asks the person each
              ;; time it is.
              (unless read-only
                (item "Paste" :edit-paste (lambda ()
                                            (let ((pasted (core:context-clipboard-text context)))
                                              (when pasted
                                                (funcall replace (core:text-insert (funcall text) pasted) t)))
                                            (done))))
              (when (and (plusp (length string))
                         (not (and selected
                                   (zerop (core:text-state-selection-start state))
                                   (= (core:text-state-selection-end state) (length string)))))
                (item "Select All" :edit-all
                      (lambda ()
                        (let ((now (funcall text)))
                          (funcall replace (core:text-place-caret
                                            (core:text-place-caret now 0)
                                            (length (core:text-state-string now)) :extend t)))))))
            (when items
              (bar ui owner (max 8f0 (- x 8f0))
                   (let ((over (- top +bar-height+ 4f0)))
                     (if (< over edge) (+ bottom +handle-size+) over))
                   (nreverse items)))))
        ;; A press on one of them leaves the text the keyboard; any other takes them away.
        (let ((on (and (plusp (ui:ui-hot ui))
                       (or (member (ui:ui-hot ui) keys)
                           (loop :for index :from first :below (ui:ui-count ui)
                                   :thereis (= (ui:ui-hot ui)
                                               (box:box-key (svref (ui:ui-boxes ui) index))))))))
          (cond ((= (ui:ui-focus ui) owner))
                (on (ui:focus-by-click ui owner)
                    (setf (ui:ui-consumed ui) t))
                (t (setf (widgets:text-press-controls press) nil
                         (widgets:text-press-grab press) nil
                         (ui:ui-consumed ui) t))))))))

(defmethod widgets:selection-controls (ui key (selection widgets:selection-state) index-at)
  (edit-controls ui key selection
                 :read-only t
                 :text (lambda () (widgets:selection-state-state selection))
                 :replace (lambda (state &optional edit)
                            (declare (ignore edit))
                            (setf (widgets:selection-state-state selection) state))
                 :index-at index-at))
