(defpackage #:almighty-bolt/ui/overlays
  (:use #:cl)
  (:local-nicknames (#:hash #:almighty-bolt/ui/hash)
                    (#:box #:almighty-bolt/ui/box)
                    (#:ui #:almighty-bolt/ui/ui)
                    (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:style #:almighty-bolt/ui/style)
                    (#:widgets #:almighty-bolt/ui/widgets)
                    (#:text-widgets #:almighty-bolt/ui/text-widgets))
  (:export #:menu
           #:menu-state
           #:make-menu-state
           #:menu-state-open
           #:open-menu
           #:dropdown
           #:menu-button
           #:context-menu
           #:begin-context-menu
           #:end-context-menu
           #:combo-box
           #:open-file-dialog
           #:save-file-dialog
           #:open-photo-dialog
           #:share-dialog
           #:alert-dialog
           #:date-dialog
           #:web-sign-in-dialog
           #:popover
           #:begin-popover
           #:end-popover
           #:dialog
           #:begin-dialog
           #:end-dialog
           #:missing-anchor
           #:missing-anchor-anchor
           #:menu-state
           #:menu-state-open
           #:+menu-check-width+
           #:+tooltip-delay-ns+
           #:describe-tooltip
           #:toast
           #:describe-toasts
           #:owner-key
           #:escape-pressed-p))

(in-package #:almighty-bolt/ui/overlays)

;;; --- menus ---
;;;
;;; An open menu is a float of rows, put by the widget it belongs to, with a float under it as large
;;; as the window that nothing can be seen of (a catcher): a press anywhere but on the menu lands on
;;; the catcher, which closes the menu and goes nowhere else, as a press outside a Mac menu does.
;;; While a menu is open its keys are its own: Up and Down move the highlight, Return or the space
;;; bar choose, Escape closes. The pointer over a row moves the highlight to it.

(defconstant +menu-check-width+ 22f0 "Before the words of a row, where the mark of the chosen one goes.")

(defstruct (menu-state (:constructor make-menu-state ()))
  (open nil)
  ;; The row the pointer or the arrows are on, or -1.
  (highlight -1 :type fixnum)
  ;; The point a menu opened at, for one that opens where the pointer is.
  (x 0f0 :type single-float)
  (y 0f0 :type single-float)
  ;; The first row shown of a menu with more rows than fit, or -1 to show the highlighted row.
  (top -1 :type fixnum)
  ;; What has been typed to find a row by its first letters.
  (typing (widgets:make-typing)))

(defun open-menu (state highlight &optional (x 0f0) (y 0f0))
  (setf (menu-state-open state) t
        (menu-state-top state) -1
        (menu-state-typing state) (widgets:make-typing)
        (menu-state-highlight state) highlight
        (menu-state-x state) (float x 1f0)
        (menu-state-y state) (float y 1f0))
  (setf (ui:ui-consumed ui:*ui*) t))

(defun alt-down-p (event)
  "True if EVENT is Alt-Down, which opens a list on Windows and Linux. A Mac has no such key."
  #+darwin (declare (ignore event))
  #+darwin nil
  #-darwin (and (eql (core:key-event-logical-key event) core:+key-down+)
                (eql (core:key-event-modifiers event) core:+modifier-alt+)))

(defun popup-menu-trigger (ui key state press-highlight key-highlight)
  "Open a closed popup menu for KEY on a hot click or keyboard Space/Return/Up/Down."
  (when (and (= (ui:ui-hot ui) key) (ui:ui-pressed ui))
    (ui:consume-press ui)
    (ui:focus-by-click ui key)
    (open-menu state press-highlight))
  (when (= (ui:ui-focus ui) key)
    (dolist (event (copy-list (ui:ui-keys ui)))
      (when (or (alt-down-p event)
                (and (core:plain-modifiers-p (core:key-event-modifiers event))
                     (member (core:key-event-logical-key event)
                             (list #\Space #\Return core:+key-down+ core:+key-up+))))
        (ui:consume-key ui event)
        (open-menu state key-highlight)))))

(defun sheet-menus-p ()
  "True if the style brings menus up from the bottom of the window."
  (eq (style:style-overlay-presentation (style:find-style (theme:theme-style theme:*theme*))) :sheet))

(defun menu-rows-shown (ui count max-rows)
  "How many of COUNT rows a menu shows: as many as fit in the window, and no more than MAX-ROWS."
  (let* ((context (ui:ui-context ui))
         (height (if context (core:context-height context) 0f0))
         (row (if (sheet-menus-p)
                  (max 48f0 (theme:theme-row-height theme:*theme*))
                  (theme:theme-row-height theme:*theme*)))
         (fit (max 3 (floor (- height (* 2 (theme:theme-menu-padding theme:*theme*)) 16f0)
                            row))))
    (max 0 (min count fit (or max-rows count)))))

(defun next-row (items from step)
  "The index of the row of ITEMS that STEP (1 or -1) from the index FROM goes to, past separators;
FROM, if there is none that way."
  (loop :for i := (+ from step) :then (+ i step)
        :while (< -1 i (length items))
        :unless (eq (nth i items) :separator)
          :do (return i)
        :finally (return (if (< -1 from (length items)) from -1))))

(defun menu (ui owner state items spec &key checked typing max-rows hints)
  "Describe the open menu of the widget with the key OWNER, whose state is STATE: ITEMS (strings) in
a float placed by SPEC, the one at CHECKED (an index) marked, over a catcher. Returns the index of the
item chosen this frame, or NIL, and true if the menu closed this frame (an item was chosen, or the
person pressed outside it or pressed Escape). With TYPING (a combo box's), the space bar and letters
are left to the field that is being typed in.

An item that is :SEPARATOR is a line between rows, which nothing chooses. HINTS, a list as long as
ITEMS, has for each row the words shown at its end (its shortcut's keys), or NIL.

A menu with more rows than fit in the window (or than MAX-ROWS) shows as many as fit, from the row
its state says, as a lazy list does: the wheel moves them, the highlighted row is kept in view, and
letters typed move the highlight to the first row they begin."
  (let* ((chosen nil)
         (closed nil)
         (sheet (sheet-menus-p))
         (count (length items))
         (shown (menu-rows-shown ui count max-rows))
         (rows '())
         (highlight-before (menu-state-highlight state)))
    (labels ((reveal (index)
               ;; Move the first row shown as little as shows the row INDEX; a menu just opened shows
               ;; it in the middle.
               (let ((top (menu-state-top state)))
                 (setf (menu-state-top state)
                       (cond ((< index 0) (max 0 top))
                             ((< top 0) (- index (floor shown 2)))
                             ((< index top) index)
                             ((>= index (+ top shown)) (1+ (- index shown)))
                             (t top)))
                 (clamp-top)))
             (clamp-top ()
               (setf (menu-state-top state)
                     (max 0 (min (menu-state-top state) (- count shown))))))
      (when (< (menu-state-top state) 0)
        (reveal highlight-before))
      (clamp-top)
      (let ((top (menu-state-top state)))
        ;; A sheet's catcher dims what it comes up over.
        (multiple-value-bind (catcher open)
            (ui:open-float ui (if sheet :scrim :catcher) owner (if sheet :scrim :catcher)
                           (ui:make-float-spec :placement :fill))
          (setf (box:box-interactive catcher) t)
          (ui:close-float ui open)
          (when (= (ui:ui-hot ui) (box:box-key catcher))
            (when (ui:ui-pressed ui)
              (ui:consume-press ui)
              (setf closed t))
            ;; Nothing under an open menu scrolls.
            (ui:consume-wheel ui)))
        (multiple-value-bind (float open)
            (ui:open-float ui :menu owner :menu
                           (if sheet (ui:make-float-spec :placement :sheet-menu) spec))
          ;; A press between the rows is the menu's, and not a press outside it.
          (setf (box:box-interactive float) t)
          (when (and (= (ui:ui-hot ui) (box:box-key float)) (ui:ui-pressed ui))
            (ui:consume-press ui))
          (loop :for item :in (nthcdr top items)
                :for i :from top :below (+ top shown)
                :do (if (eq item :separator)
                        (let ((line (ui:open-box ui :divider :id i)))
                          (setf (box:box-n1 line) 1f0
                                (box:box-n3 line) 0
                                (box:box-color line) (theme:theme-field-border theme:*theme*))
                          (ui:close-box ui))
                    (let* ((row (ui:open-box ui :menu-item :id i))
                           (key (box:box-key row)))
                      (push row rows)
                      (setf (box:box-text row) item
                            (box:box-data row) (nth i hints)
                            (box:box-interactive row) t
                            (box:box-moves row) t
                            (box:box-n2 row) (if (eql i checked) 1f0 0f0))
                      (when (= (ui:ui-hot ui) key)
                        ;; The row the pointer moves onto; rows that the wheel or the keys move
                        ;; under a pointer at rest do not take the highlight from the keys.
                        (when (and (ui:ui-moved ui) (/= (menu-state-highlight state) i))
                          (setf (menu-state-highlight state) i
                                (ui:ui-consumed ui) t))
                        (when (ui:ui-pressed ui)
                          (ui:consume-press ui)
                          (setf (ui:ui-active ui) key)))
                      (when (and (= (ui:ui-active ui) key) (ui:ui-released ui))
                        (ui:consume-release ui)
                        (setf (ui:ui-active ui) 0)
                        (when (= (ui:ui-hot ui) key)
                          (setf chosen i)))
                      (ui:close-box ui))))
          ;; The wheel over the menu moves its rows (and nothing under it).
          (when (or (= (ui:ui-hot ui) (box:box-key float))
                    (find (ui:ui-hot ui) rows :key #'box:box-key))
            (multiple-value-bind (dx dy) (ui:consume-wheel ui)
              (declare (ignore dx))
              (let ((whole (truncate (- dy))))
                (unless (zerop whole)
                  (setf (menu-state-top state) (+ top whole)
                        (ui:ui-consumed ui) t)
                  (clamp-top)))))
          ;; For the painter: where the rows shown are among them all.
          (setf (box:box-n3 float) count
                (box:box-n1 float) (float top 1f0)
                (box:box-n2 float) (float shown 1f0))
          (ui:close-float ui open)))
      (dolist (event (copy-list (ui:ui-keys ui)))
        (let* ((k (core:key-event-logical-key event))
               (modifiers (core:key-event-modifiers event))
               (plain (core:plain-modifiers-p modifiers))
               (highlight (menu-state-highlight state)))
          (cond ((and plain (eql k core:+key-down+))
                 (ui:consume-key ui event)
                 (setf (menu-state-highlight state)
                       (next-row items (if (< highlight 0) -1 highlight) 1)))
                ((and plain (eql k core:+key-up+))
                 (ui:consume-key ui event)
                 (setf (menu-state-highlight state)
                       (next-row items (if (< highlight 0) count highlight) -1)))
                ((and plain
                      (member k '(#\Return #\Space))
                      (not (and typing (eql k #\Space))))
                 (ui:consume-key ui event)
                 (when (<= 0 highlight (1- count))
                   (setf chosen highlight)))
                ((core:cancel-key-p event)
                 (ui:consume-key ui event)
                 (setf closed t))
                ;; A field's Home and End are its own; a menu's are its ends.
                ((and plain (not typing) (eql k core:+key-home+))
                 (ui:consume-key ui event)
                 (setf (menu-state-highlight state) (next-row items -1 1)))
                ((and plain (not typing) (eql k core:+key-end+))
                 (ui:consume-key ui event)
                 (setf (menu-state-highlight state) (next-row items count -1)))
                ;; Letters find a row by what it begins with.
                ((and (not typing) (widgets:typed-letter event))
                 (ui:consume-key ui event)
                 (let ((found (widgets:find-typed (menu-state-typing state) k items highlight)))
                   (when found
                     (setf (menu-state-highlight state) found)))))))
      ;; A highlight the keys moved is kept in view, from the next frame.
      (unless (= highlight-before (menu-state-highlight state))
        (reveal (menu-state-highlight state))
        (setf (ui:ui-consumed ui) t)))
    (dolist (row rows)
      (setf (box:box-n3 row) (if (= (box:box-id row) (menu-state-highlight state)) 1 0)))
    (when chosen
      (setf closed t))
    (when closed
      (setf (menu-state-open state) nil
            (ui:ui-consumed ui) t))
    (values chosen closed)))

;;; --- a dropdown ---

(defun dropdown (options selected
                 &key (id (widgets:required-id 'dropdown)) tooltip labelled-by width (enabled t) (flex 0)
                   max-rows font (style :button) key label test)
  "A button showing the SELECTED one (an index, or a key value when :KEY is given) of OPTIONS
(strings, or arbitrary items with :KEY / :LABEL), which a press opens into a menu of them all: a
pop-up button. WIDTH is how wide it is (by default, as wide as the option it shows). Its menu shows
as many options as fit in the window, or MAX-ROWS, and scrolls. Returns the index (or key when :KEY
is given) now and whether the person changed it this frame. With the keyboard on it, the space bar,
Return and the arrows open the menu. STYLE :FIELD draws it as a text field is drawn, its edge and
its fill, with an arrow down at its right: a value among others in a form, where a button would stand
out. STYLE :PLAIN draws only its option's words, underlined while the pointer is on it: a setting
among words that say how things are (a status line)."
  (check-type style (member :button :field :plain))
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :dropdown :id id :tooltip tooltip :labelled-by labelled-by))
         (widgets:*face* (setf (box:box-font box) (widgets:widget-face font :body)))
         (box-key (box:box-key box))
         (state (ui:state-of ui box-key #'make-menu-state))
         (labels (widgets:resolve-option-labels options label))
         (selected-index (if key (position selected options :key key :test (or test #'equal)) selected))
         (new selected-index))
    (setf (box:box-text box) (or (and selected-index (nth selected-index labels)) "")
          (box:box-enabled box) enabled
          (box:box-interactive box) enabled
          (box:box-focusable box) enabled
          (box:box-pref-w box) (if width (float width 1f0) 0f0)
          (box:box-data box) labels
          (box:box-flex box) (float flex 1f0)
          (box:box-n2 box) (case style (:field 1f0) (:plain 2f0) (t 0f0)))
    (cond
      ((not enabled) (setf (menu-state-open state) nil))
      ((not (menu-state-open state))
       ;; A press opens it (as a Mac pop-up button does, at once), and gives it the keyboard.
       (let ((highlight (or selected-index 0)))
         (popup-menu-trigger ui box-key state highlight highlight))))
    (ui:close-box ui)
    (when (menu-state-open state)
      (let ((chosen (menu ui box-key state labels
                          (ui:make-float-spec :anchor box :placement :below
                                              :min-width (let ((rect (ui:rect-of ui box-key)))
                                                           (if rect (ui:rect-w rect) 0f0)))
                          :checked selected-index :max-rows max-rows)))
        (when chosen
          (setf new chosen))))
    (setf (box:box-n3 box) (if (menu-state-open state) 1 0)
          (box:box-look box) (widgets:look-of ui box-key enabled))
    (let ((changed (not (eql new selected-index))))
      (values (if key
                  (if new (funcall key (nth new options)) selected)
                  new)
              changed))))

;;; --- a button with a menu of commands ---

(defun menu-button (text items &key (id (widgets:required-id 'menu-button)) tooltip (enabled t) (flex 0)
                                     max-rows font)
  "A button with TEXT that a press opens into a menu of ITEMS (strings): commands, of which none is
chosen beforehand. Returns the item chosen, on the frame it is chosen, and otherwise NIL. With the
keyboard on it, the space bar, Return and the arrows open the menu."
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :menu-button :id id :tooltip tooltip))
         (widgets:*face* (setf (box:box-font box) (widgets:widget-face font :button)))
         (key (box:box-key box))
         (state (ui:state-of ui key #'make-menu-state))
         (chosen nil))
    (setf (box:box-text box) text
          (box:box-enabled box) enabled
          (box:box-interactive box) enabled
          (box:box-focusable box) enabled
          (box:box-flex box) (float flex 1f0))
    (cond
      ((not enabled) (setf (menu-state-open state) nil))
      ((not (menu-state-open state))
       (popup-menu-trigger ui key state -1 0)))
    (ui:close-box ui)
    (when (menu-state-open state)
      (let ((index (menu ui key state items
                         (ui:make-float-spec :anchor box :placement :below
                                             :min-width (let ((rect (ui:rect-of ui key)))
                                                          (if rect (ui:rect-w rect) 0f0)))
                         :max-rows max-rows)))
        (when index
          (setf chosen (nth index items)))))
    (setf (box:box-n3 box) (if (menu-state-open state) 1 0)
          (box:box-look box) (widgets:look-of ui key enabled))
    chosen))

;;; --- a menu on a secondary press ---
;;;
;;; What CONTEXT-MENU wraps is laid out as a column; a press of the secondary button (or of the
;;; primary with Control down) on any of it, or on what is in it, opens a menu where the pointer is.
;;; A context menu inside another's area takes the press first.

(defstruct (context-state (:include menu-state) (:constructor make-context-state ()))
  ;; The index of the first box inside the area, this build.
  (first-inside 0 :type fixnum)
  ;; The frame's keys and input, held from what is in the area while its menu is open.
  (keys '() :type list)
  (inputs '() :type list))

;;; A finger held on it opens the menu.
(defmethod ui:holds-press-p ((state context-state))
  t)

(defun begin-context-menu (id &optional (flex 0) width height min-width min-height max-width max-height)
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :context-area :id (or id (widgets:required-id 'context-menu))))
         (state (ui:state-of ui (box:box-key box) #'make-context-state)))
    (when (or width height min-width min-height max-width max-height)
      (widgets:set-size-limits box width height min-width min-height max-width max-height))
    ;; It takes the pointer where nothing inside it does, so that a press there is in the area.
    (setf (box:box-interactive box) t
          (box:box-data box) state
          (context-state-first-inside state) (ui:ui-count ui))
    (widgets:flexible box flex)
    ;; While the menu is open the keys are its own, though something in the area has the keyboard.
    (when (menu-state-open state)
      (shiftf (context-state-keys state) (ui:ui-keys ui) '())
      (shiftf (context-state-inputs state) (ui:ui-inputs ui) '()))
    box))

(defun in-area-p (ui box key)
  "True if KEY is the key of BOX or of a box made inside it this build."
  (or (= key (box:box-key box))
      (let ((boxes (ui:ui-boxes ui)))
        (loop :for index :from (context-state-first-inside (box:box-data box)) :below (ui:ui-count ui)
              :for inside = (svref boxes index)
                :thereis (and (= (box:box-key inside) key)
                              (loop :for parent = (box:box-parent inside) :then (box:box-parent parent)
                                    :while parent
                                      :thereis (eq parent box)))))))

#-darwin
(defun context-menu-key-p (event)
  "True if EVENT is the key that asks for a context menu on Windows and Linux: the menu key, or
Shift-F10."
  (let ((key (core:key-event-logical-key event))
        (modifiers (core:key-event-modifiers event)))
    (or (and (eql key core:+key-menu+) (eql modifiers 0))
        (and (eql key core:+key-f10+) (eql modifiers core:+modifier-shift+)))))

(defun end-context-menu (box items)
  (let* ((ui ui:*ui*)
         (key (box:box-key box))
         (state (box:box-data box))
         (chosen nil))
    (ui:close-box ui)
    (setf (ui:ui-keys ui) (nconc (shiftf (context-state-keys state) '()) (ui:ui-keys ui))
          (ui:ui-inputs ui) (nconc (shiftf (context-state-inputs state) '()) (ui:ui-inputs ui)))
    (when (and (ui:ui-secondary-pressed ui) (in-area-p ui box (ui:ui-hot ui)))
      (ui:consume-secondary-press ui)
      (open-menu state -1 (ui:ui-pointer-x ui) (ui:ui-pointer-y ui)))
    #-darwin
    (let ((event (find-if #'context-menu-key-p (ui:ui-keys ui))))
      (when (and event (/= (ui:ui-focus ui) 0) (in-area-p ui box (ui:ui-focus ui)))
        ;; Under what has the keyboard, with its first item the one Return takes.
        (ui:consume-key ui event)
        (let ((rect (ui:rect-of ui (ui:ui-focus ui))))
          (open-menu state 0
                     (if rect (ui:rect-x rect) 0f0)
                     (if rect (+ (ui:rect-y rect) (ui:rect-h rect)) 0f0)))))
    (when (menu-state-open state)
      (let ((index (menu ui key state items
                         (ui:make-float-spec :placement :at :x (menu-state-x state)
                                             :y (menu-state-y state)))))
        (when index
          (setf chosen (nth index items)))))
    chosen))

(defmacro context-menu ((&key id items (flex 0) width height min-width min-height max-width max-height)
                        &body body)
  "What BODY describes, one under another, with a menu of ITEMS (strings) that a press of the
secondary button on any of it (or a Control-press) opens where the pointer is; on Windows and Linux
the menu key or Shift-F10 opens it under what has the keyboard in it. Returns the item
chosen, on the frame it is chosen, and otherwise NIL. FLEX is its share of the free room of the row
or column it is in, which what is in it is made as wide as. The :id is required."
  (let ((box (gensym "BOX")) (done (gensym "DONE")))
    `(let ((,box (begin-context-menu ,id ,flex ,width ,height ,min-width ,min-height ,max-width ,max-height))
           (,done nil))
       (unwind-protect
            (progn ,@body
                   (setf ,done t)
                   (end-context-menu ,box ,items))
         (unless ,done
           (ui:close-box ui:*ui*))))))

;;; --- a text field with suggestions ---

(defun combo-box (string suggestions
                  &key (id (widgets:required-id 'combo-box)) tooltip labelled-by (width 180) (enabled t)
                    (flex 0) font invalid plain placeholder focus max-rows)
  "A text field showing STRING with a menu of SUGGESTIONS (strings) under it, which typing opens: the
app gives the suggestions that fit what has been typed, each frame. Down and Up move into them, Return
or a press takes one, Escape closes them. Returns four values: the text now, whether it changed this
frame, whether it changed because a suggestion was taken, and whether Return was pressed in the field.
INVALID, PLAIN, PLACEHOLDER and FOCUS behave as for TEXT-FIELD; MAX-ROWS caps the suggestion menu."
  (let* ((ui ui:*ui*)
         (owner (owner-key ui (or id (widgets:required-id 'combo-box))))
         (state (ui:state-of ui owner #'make-menu-state))
         (spec (ui:make-float-spec :placement :below))
         (taken nil))
    (when (or (not enabled) (null suggestions))
      (setf (menu-state-open state) nil))
    ;; The menu first, so that its keys (the arrows, Return on a row, Escape) are its own; it is put
    ;; under the field, which is described after it, before layout.
    (when (menu-state-open state)
      (let ((chosen (menu ui owner state suggestions spec :typing t :max-rows max-rows)))
        (when chosen
          (setf taken (nth chosen suggestions)))))
    (let ((index (ui:ui-count ui)))
      (multiple-value-bind (text changed submitted)
          (let ((text-widgets:*leaves-up-and-down* (and suggestions t)))
            (text-widgets:text-field (or taken string) :id id :tooltip tooltip :labelled-by labelled-by
                                                       :width width :enabled enabled :flex flex :font font
                                                       :invalid invalid :plain plain
                                                       :placeholder placeholder :focus focus))
        (let ((field (svref (ui:ui-boxes ui) index)))
          (setf (box:box-kind field) :combo-box
                (ui:float-spec-anchor spec) field
                (ui:float-spec-min-width spec) (box:box-pref-w field))
          (when (= (ui:ui-focus ui) (box:box-key field))
            ;; Typing opens the suggestions (whatever the app gave for the text before: it gives those
            ;; for the new text in the next build, which closes the menu if there are none); Down
            ;; opens them too.
            (when (and changed (not taken))
              (open-menu state -1))
            (unless (menu-state-open state)
              (dolist (event (copy-list (ui:ui-keys ui)))
                (when (and (eql (core:key-event-logical-key event) core:+key-down+)
                           (or (core:plain-modifiers-p (core:key-event-modifiers event))
                               (alt-down-p event))
                           suggestions)
                  (ui:consume-key ui event)
                  (open-menu state 0))))))
        (values text (or changed (and taken (string/= taken string))) (and taken t) submitted)))))

;;; --- the system's panels ---
;;;
;;; Called every frame, as a widget is. While SHOW is false they do nothing; on a frame it is true
;;; (what a button returned), the host is asked for the system's panel, which it shows after the
;;; frame; what the person answered comes back later, and the call returns it on the frame after,
;;; once. A context with no window (a test) answers a file panel through its FILE-CHOOSER at once.

(defstruct (system-state (:constructor make-system-state ()))
  (waiting nil)
  (answer nil)
  ;; Whether SHOW was true on the last frame, for what has no answer to wait for.
  (shown nil))

(defun system-state-of (widget id)
  (let ((ui ui:*ui*))
    (ui:state-of ui (owner-key ui (or id (widgets:required-id widget))) #'make-system-state)))

(defun ask-system (widget id show ask)
  "On a frame SHOW is true, call ASK with the context and a function to give the answer to, unless an
answer is still waited for. The answer, on the frame after it is given, once; otherwise NIL."
  (declare (dynamic-extent ask))
  (let* ((ui ui:*ui*)
         (context (ui:ui-context ui))
         (state (system-state-of widget id)))
    (when (and show (not (system-state-waiting state)))
      (setf (system-state-waiting state) t)
      (funcall ask context (lambda (answer)
                             (setf (system-state-answer state) answer
                                   (system-state-waiting state) nil)
                             (core:request-frame context))))
    (let ((answer (system-state-answer state)))
      (when answer
        (setf (system-state-answer state) nil
              (ui:ui-consumed ui) t))
      answer)))

(defun open-file-dialog (&key id show types)
  "On a frame SHOW is true, ask the person for a file to open with the system's Open panel, which
allows only the extensions in TYPES (strings without the dot; all if NIL). Returns the path chosen,
on the frame it comes back, and otherwise NIL (as after Cancel). The :id is required."
  (flet ((ask (context done)
           (core:context-choose-file context :open types nil done)))
    (declare (dynamic-extent #'ask))
    (ask-system 'open-file-dialog id show #'ask)))

(defun save-file-dialog (&key id show types name)
  "On a frame SHOW is true, ask the person where to save with the system's Save panel, offering NAME,
with TYPES the extensions allowed. Returns the path chosen, on the frame it comes back, and otherwise
NIL. The :id is required."
  (flet ((ask (context done)
           (core:context-choose-file context :save types name done)))
    (declare (dynamic-extent #'ask))
    (ask-system 'save-file-dialog id show #'ask)))

(defun open-photo-dialog (&key id show)
  "On a frame SHOW is true, ask the person for a picture: a phone shows its photo library, a desktop
its Open panel for image files. Returns the path of the picture (on a phone, of a copy among the
app's files), on the frame it comes back, and otherwise NIL. The :id is required."
  (flet ((ask (context done)
           (core:context-choose-photo context done)))
    (declare (dynamic-extent #'ask))
    (ask-system 'open-photo-dialog id show #'ask)))

(defun share-dialog (&key id show text url)
  "On the first frame SHOW is true, offer TEXT and URL (strings) to the system's share sheet. Returns
true if a sheet was shown, which only a phone does. The :id is required."
  (let* ((state (system-state-of 'share-dialog id))
         (fresh (and show (not (system-state-shown state)))))
    (setf (system-state-shown state) (and show t))
    (and fresh
         (core:context-share (ui:ui-context ui:*ui*) (or text "") (or url "")))))

(defun alert-dialog (&key id show title message buttons destructive)
  "On a frame SHOW is true, show the system's alert, TITLE over MESSAGE, with BUTTONS (strings; one,
OK, if NIL);
DESTRUCTIVE, one of them, is marked as doing what cannot be undone. Returns the button pressed, on
the frame it comes back, and otherwise NIL, as when the alert is dismissed. A desktop has no such
alert here, and never returns a button: draw a DIALOG there. The :id is required."
  (flet ((ask (context done)
           (core:context-alert context (or title "") (or message "") (or buttons '("OK")) destructive
                               done)))
    (declare (dynamic-extent #'ask))
    (ask-system 'alert-dialog id show #'ask)))

(defun date-dialog (&key id show date)
  "On a frame SHOW is true, show the system's date picker on DATE, a list (year month day), or on
today. Returns the date picked, such a list, on the frame it comes back, and otherwise NIL. Only a
phone has one. The :id is required."
  (flet ((ask (context done)
           (core:context-pick-date context date done)))
    (declare (dynamic-extent #'ask))
    (ask-system 'date-dialog id show #'ask)))

(defun web-sign-in-dialog (&key id show url scheme)
  "On a frame SHOW is true, show the web page at URL in the system's sign-in sheet, until it sends
the person to an address that begins SCHEME: (a scheme of the app's own, as OAuth redirects to).
Returns that address, on the frame it comes back, and otherwise NIL, as when the person closes the
sheet. Only a phone has one. The :id is required."
  (flet ((ask (context done)
           (core:context-web-sign-in context url scheme done)))
    (declare (dynamic-extent #'ask))
    (ask-system 'web-sign-in-dialog id show #'ask)))

;;; --- a popover and a dialog ---
;;;
;;; Both float above the screen while the application says they are OPEN, and hold what their body
;;; describes, one under another. A popover is put by a widget described before it in the same
;;; container (its anchor, named by id), over a catcher as a menu is: a press outside it, or Escape,
;;; dismisses it. A dialog is modal: in the middle of the window over a scrim, which a press does not
;;; go through, with the keyboard kept inside it; Escape dismisses it. Each returns true on the frame
;;; the person dismissed it, and the application then stops saying it is open (or does not).

(define-condition missing-anchor (error)
  ((anchor :initarg :anchor :reader missing-anchor-anchor))
  (:report (lambda (condition stream)
             (format stream "A popover is put by a widget described before it in the same ~
                             container, and there is none with the id ~s."
                     (missing-anchor-anchor condition)))))

(defun owner-key (ui id)
  "The key a thing with ID would have in the open container, for a thing that has no box there."
  (let ((parent (ui:ui-parent ui)))
    (let ((key (hash:mix (if parent (box:box-key parent) hash:+seed+) (hash:mix (hash:hash-of :floating) (hash:hash-of id)))))
      (if (zerop key) 1 key))))

(defun escape-pressed-p (ui)
  "Take what cancels (see CORE:CANCEL-KEY-P) from the frame's keys, if it is there."
  (let ((event (find-if #'core:cancel-key-p (ui:ui-keys ui))))
    (when event
      (ui:consume-key ui event)
      t)))

(defun begin-popover (id open anchor placement)
  "Start the float of a popover if it is OPEN: returns its box, the box that was open, and true if a
press outside dismissed it; or NIL."
  (let ((id (or id (widgets:required-id 'popover))))
    (check-type placement (member :below :right :above :left))
    (when open
      (let* ((ui ui:*ui*)
             (owner (owner-key ui id))
             (parent (ui:ui-parent ui))
             (anchor-box (and parent
                              (find anchor (box:box-children parent) :key #'box:box-id :test #'equal
                                                                  :from-end t)))
             (dismissed nil))
        (unless anchor-box
          (error 'missing-anchor :anchor anchor))
        (multiple-value-bind (catcher open)
            (ui:open-float ui :catcher owner :catcher (ui:make-float-spec :placement :fill))
          (setf (box:box-interactive catcher) t)
          (ui:close-float ui open)
          (when (= (ui:ui-hot ui) (box:box-key catcher))
            (when (ui:ui-pressed ui)
              (ui:consume-press ui)
              (setf dismissed t))
            (ui:consume-wheel ui)))
        (multiple-value-bind (float open)
            (ui:open-float ui :popover owner id
                           (ui:make-float-spec :anchor anchor-box :placement placement))
          (setf (box:box-interactive float) t)
          (when (and (= (ui:ui-hot ui) (box:box-key float)) (ui:ui-pressed ui))
            (ui:consume-press ui))
          (values float open dismissed))))))

(defun end-popover (float open dismissed)
  (let ((ui ui:*ui*))
    (ui:close-float ui open)
    (when (escape-pressed-p ui)
      (setf dismissed t))
    (when dismissed
      (setf (ui:ui-consumed ui) t))
    (and float dismissed)))

(defmacro popover ((&key id open anchor (placement :below)
                         width height min-width min-height max-width max-height) &body body)
  "While OPEN, what BODY describes, one under another, in a float put by ANCHOR (the id of a widget
described before this in the same container) :below, :right, :above or :left of it. Returns true on the frame
the person dismissed it, by a press outside it or Escape. The :id is required."
  (let ((float (gensym "FLOAT")) (open-box (gensym "OPEN")) (dismissed (gensym "DISMISSED"))
        (done (gensym "DONE")))
    `(multiple-value-bind (,float ,open-box ,dismissed) (begin-popover ,id ,open ,anchor ,placement)
       (when ,float
         (widgets:maybe-size-limits ,float ,width ,height ,min-width ,min-height ,max-width ,max-height)
         (let ((,done nil))
           (unwind-protect
                (progn ,@body
                       (setf ,done t)
                       (end-popover ,float ,open-box ,dismissed))
             (unless ,done
               (ui:close-float ui:*ui* ,open-box))))))))

(defun begin-dialog (id open title &optional font)
  "Start the float of a dialog if it is OPEN: returns its box and the box that was open; or NIL."
  (let ((id (or id (widgets:required-id 'dialog))))
    (when open
      (let* ((ui ui:*ui*)
             (owner (owner-key ui id)))
        (multiple-value-bind (scrim open)
            (ui:open-float ui :scrim owner :scrim (ui:make-float-spec :placement :fill))
          ;; It takes the pointer from all under it (being over it), and does nothing with it.
          (setf (box:box-interactive scrim) t)
          (ui:close-float ui open))
        (multiple-value-bind (float open)
            (ui:open-float ui :dialog owner id (ui:make-float-spec :placement :center :modal t))
          (setf (box:box-interactive float) t
                (box:box-font float) (widgets:widget-face font :body)
                (box:box-text float) (or title ""))
          (when (and (= (ui:ui-hot ui) (box:box-key float)) (ui:ui-pressed ui))
            (ui:consume-press ui))
          (when title
            (widgets:label title :id '(%dialog-title) :size 18))
          (values float open))))))

(defun end-dialog (float open)
  (declare (ignore float))
  (let ((ui ui:*ui*))
    (ui:close-float ui open)
    (when (escape-pressed-p ui)
      (setf (ui:ui-consumed ui) t)
      t)))

(defmacro dialog ((&key id open title font
                        width height min-width min-height max-width max-height) &body body)
  "While OPEN, a dialog in the middle of the window, over a scrim that keeps the pointer from what is
under it, with TITLE (in FONT, see LABEL) over what BODY describes; the keyboard stays inside it. Returns true on the
frame the person dismissed it with Escape (its buttons say what they do as any button does). The
:id is required."
  (let ((float (gensym "FLOAT")) (open-box (gensym "OPEN")) (done (gensym "DONE")))
    `(multiple-value-bind (,float ,open-box) (begin-dialog ,id ,open ,title ,font)
       (when ,float
         (widgets:maybe-size-limits ,float ,width ,height ,min-width ,min-height ,max-width ,max-height)
         (let ((,done nil))
           (unwind-protect
                (progn ,@body
                       (setf ,done t)
                       (end-dialog ,float ,open-box))
             (unless ,done
               (ui:close-float ui:*ui* ,open-box))))))))

;;; --- a tooltip ---
;;;
;;; Any widget given :tooltip takes the pointer, and when the pointer has rested on it for
;;; +TOOLTIP-DELAY-NS+ (with no press or key since it came), its words float under it, until the
;;; pointer leaves or something is pressed. Until then the frames ask for the next, so that it comes
;;; on time.

(defconstant +tooltip-delay-ns+ 500000000 "How long the pointer rests on a widget before its tooltip.")

(defun describe-tooltip (ui)
  "Describe the tooltip of the widget the pointer is on, if it has one and its time has come. Called
after the app's function, with the build's boxes made."
  (let ((hot (ui:ui-hot ui)))
    (unless (or (zerop hot) (ui:ui-tooltip-dismissed ui) (ui:ui-down ui))
      (let ((box (loop :for index :below (ui:ui-count ui)
                       :for box = (svref (ui:ui-boxes ui) index)
                       :when (= (box:box-key box) hot) :return box)))
        (when (and box (box:box-tooltip box))
          (if (< (- (core:now-ns) (ui:ui-hot-since ui)) +tooltip-delay-ns+)
              (core:request-frame (ui:ui-context ui))
              (multiple-value-bind (float open)
                  (ui:open-float ui :tooltip hot :tooltip
                                 (ui:make-float-spec :anchor box :placement :below))
                (setf (box:box-text float) (box:box-tooltip box))
                (ui:close-float ui open))))))))

;;; --- toasts ---
;;;
;;; A toast is a few words the app shows for a while when something happens (Saved, Sent), at the
;;; bottom of the window in the middle, the newer under the older, and that go by themselves, or when
;;; pressed. They are the ui's, not a widget's: TOAST can be called anywhere in the app's function,
;;; and the ui describes them after it. While one shows, the frames ask for the next, so that it goes
;;; on time; a screen reader reads each out as it comes.

(defun toast (words &key (seconds 3))
  "Show WORDS at the bottom of the window for SECONDS. Returns WORDS."
  (let ((ui ui:*ui*))
    (setf (ui:ui-toasts ui)
          (append (ui:ui-toasts ui)
                  (list (cons words (+ (core:now-ns) (round (* seconds 1000000000)))))))
    words))

(defun describe-toasts (ui)
  "Describe the toasts whose time has not come, and forget the others. Called after the app's
function."
  (let ((now (core:now-ns)))
    (setf (ui:ui-toasts ui) (remove-if (lambda (toast) (<= (cdr toast) now)) (ui:ui-toasts ui))))
  (when (ui:ui-toasts ui)
    (core:request-frame (ui:ui-context ui))
    (multiple-value-bind (float open)
        (ui:open-float ui :toasts hash:+seed+ :toasts (ui:make-float-spec :placement :bottom))
      (let ((pressed nil))
        (loop :for toast :in (ui:ui-toasts ui)
              :for i :from 0
              :do (let* ((box (ui:open-box ui :toast :id i))
                         (key (box:box-key box)))
                    (setf (box:box-text box) (car toast)
                          (box:box-interactive box) t)
                    (when (and (= (ui:ui-hot ui) key) (ui:ui-pressed ui))
                      (ui:consume-press ui)
                      (setf pressed toast))
                    (ui:close-box ui)))
        (ui:close-float ui open)
        (when pressed
          (setf (ui:ui-toasts ui) (remove pressed (ui:ui-toasts ui))))
        float))))
