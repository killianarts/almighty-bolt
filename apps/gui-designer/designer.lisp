(defpackage #:almighty-bolt-gui-designer
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:designer-view #:almighty-bolt-gui-designer/view)
                    (#:catalogue #:almighty-bolt/ui/catalogue)
                    (#:views #:almighty-bolt/ui/views))
  (:export #:make-designer
           #:designer-parts
           #:sized-stage
           #:*window-lights*
           #:open-designer
           #:write-view
           #:read-view
           #:wiring-text
           #:*heading*
           #:*tile-icon*
           #:*ok-color*))

(in-package #:almighty-bolt-gui-designer)

;;; A GUI designer: the widgets it knows and an outline of the view on the left, the view being
;;; designed in the middle, drawn with the real widgets but not working (a press there selects what
;;; it was on, as a row of the outline does), and the selected widget's id and options on the right,
;;; to change, with the start of the code that wires it below. A widget from the left goes into the
;;; selected container, or after the selected widget. The view is saved as a file of Lisp that
;;; defines it (DEFINE-VIEW), which an app loads before the code that draws it (VIEW), and is defined
;;; in the image as it is saved, so that an open window shows it at once. A view the image has is
;;; opened by its name (Open View), and is then live: every edit is made in the image as it is made,
;;; so an app that draws it, running, changes with it, and Save writes it to the file it came from. It uses the public package,
;;; and the library's catalogue of widgets, which it draws the view with as an app does.
;;;
;;;   (almighty-bolt-gui-designer:open-designer)

(defparameter +sample+
  '(:column :sign-in-form (:gap 12)
    (:label :heading (:text "Sign in" :size 22 :weight :bold))
    (:label :name-label (:text "Name"))
    (:text-field :name ())
    (:label :password-label (:text "Password"))
    (:text-field :password ())
    (:row :actions (:gap 8)
     (:button :sign-in (:text "Sign in"))
     (:button :forgot (:text "Forgot your password?"))))
  "The view the designer opens with, as a form (see FORM-NODE).")

(defparameter +empty+ '(:column :view (:gap 8))
  "A new view: an empty column.")

;;; --- the file ---

(defun write-view (name view stream)
  "Write VIEW to STREAM as the file the designer saves: Lisp that defines it as the view NAME (a
symbol), in NAME's package, to be loaded before the code that draws it."
  (let ((package (symbol-package name)))
    (write-view-as (written-in package name) package view stream)))

(defun written-in (package thing)
  "THING written as the designer writes it, in PACKAGE, in small letters."
  (with-standard-io-syntax
    (let ((*package* package)
          (*print-case* :downcase)
          (*print-pretty* t)
          (*print-right-margin* 98))
      (prin1-to-string thing))))

(defun write-view-as (written-name package view stream)
  "Write VIEW to STREAM as WRITE-VIEW does, called WRITTEN-NAME (its name as written), in PACKAGE."
  (format stream ";;; A view made with the GUI designer of almighty-bolt. Load it before the code ~
                  that draws it,~%;;; (almighty-bolt:view ~a ...).~%~%(in-package #:~(~a~))~%~%"
          written-name (package-name package))
  ;; The operator is written as the public package names it (its home is another package).
  (format stream "(almighty-bolt:define-view ~a~%  ~a)~%"
          written-name (views:form-text (designer-view:node-form view) package 2)))

(defun view-source (name package view)
  "The file the designer would save VIEW as, called NAME (a string, as the designer has it) in the
package named PACKAGE (or CL-USER, if this Lisp has none of that name), as a string."
  (let ((home (or (find-package (string-upcase package)) (find-package :cl-user))))
    (with-output-to-string (out)
      (write-view-as (string-downcase name) home view out))))

(defun read-view (stream)
  "The view that STREAM, a file the designer saved, defines: its name (a symbol, of the package the
file is in) and the view, as two values. An error that says what is wrong if it defines none, or
one that cannot be drawn (CHECK-VIEW-FORM), or if it is in a package this Lisp does not have.
Nothing in the file is evaluated: IN-PACKAGE is followed, as LOAD would."
  (with-standard-io-syntax
    (let ((*read-eval* nil)
          (*package* (find-package :cl-user)))
      (loop :for form = (read stream nil stream)
            :until (eq form stream)
            :do (cond ((and (consp form) (eq (first form) 'in-package))
                       (setf *package*
                             (or (find-package (second form))
                                 (error "The file is in the package ~a, which this Lisp does not ~
                                         have: load the app's system first."
                                        (string (second form))))))
                      ((and (consp form) (eq (first form) 'bolt:define-view))
                       (destructuring-bind (name view) (rest form)
                         (unless (and name (symbolp name))
                           (error "The view's name, ~s, is not a symbol." name))
                         (catalogue:check-view-form view)
                         (return-from read-view (values name (designer-view:form-node view)))))))
      (error "The file defines no view (DEFINE-VIEW)."))))

(defun view-title (name)
  "How the view NAME is listed: package::name, in lower case, whatever package is current."
  (format nil "~(~a::~a~)" (package-name (symbol-package name)) (symbol-name name)))

(defun view-only-file-p (path name)
  "True if the file PATH holds nothing but the definition of the view NAME (and the package it is
in): a file the designer wrote, which writing again loses nothing of. A file with code in it too is
not, and is edited where the code is."
  (handler-case
      (with-open-file (in path)
        (with-standard-io-syntax
          (let ((*read-eval* nil)
                (*package* (find-package :cl-user))
                (views 0))
            (loop :for form = (read in nil in)
                  :until (eq form in)
                  :do (cond ((and (consp form) (eq (first form) 'in-package))
                             (setf *package* (or (find-package (second form))
                                                 (return-from view-only-file-p nil))))
                            ((and (consp form) (eq (first form) 'bolt:define-view)
                                  (eq (second form) name))
                             (incf views))
                            (t (return-from view-only-file-p nil))))
            (= views 1))))
    (error () nil)))

(defun wiring-where (live problems)
  "Whether the code that wires the live view LIVE (or NIL) was checked against it and fits (PROBLEMS
are what does not), and where that code is, in a few words. It reads the file."
  (if (null live)
      "Not live ■ not checked against code"
      (multiple-value-bind (file line) (views:wiring-place live)
        (format nil "~:[Checked against the view~;~:*~d problem~:p with the view~] ■ ~:[no file~;~:*~a~]~@[:~d~]"
                (and problems (length problems)) (and file (file-namestring file)) line))))

(defun wiring-text (name view)
  "The start of the code that draws the view called NAME (as written): a line for each widget, by
its kind and id, for what the app gives it."
  (with-output-to-string (out)
    (format out "(bolt:view ~a" name)
    (labels ((walk (node)
               (format out "~%  (~(~a ~s~))" (designer-view:node-kind node) (designer-view:node-id node))
               (mapc #'walk (designer-view:node-children node))))
      (walk view))
    (format out ")")))

;;; --- a stage, the size the person makes it ---

(defconstant +least-stage+ 80 "The least a stage is made wide or tall.")

(defparameter +window-lights+ '("#ff5f57" "#febc2e" "#28c840")
  "The colours of a window's three buttons, as a Mac draws them, for the bar over a stage.")

(defvar *window-lights* :lights
  "How a window's three buttons are drawn on the bar over a stage: :LIGHTS, in a Mac's colours, or
:RINGS, as rings in the dim text's colour (the studio's, which draws in black and white).")

(defun window-bar (title width)
  "A window's bar, WIDTH points wide, over a stage: its three buttons, and TITLE, a string, or a
function that draws what it says at the bar's right."
  (bolt:panel (:id :window-bar :width width :left 10 :right 10 :top 6 :bottom 6 :radius 0
               :color (if (functionp title) :background :panel))
    (bolt:row (:id :window-bar-row :gap 10 :cross-align :center :fill t)
      (bolt:canvas 40 10 (lambda (list context width height)
                           (declare (ignore context width height))
                           (loop :for color :in +window-lights+
                                 :for x :from 0 :by 15
                                 :do (if (eq *window-lights* :rings)
                                         (bolt:push-rounded-stroke list x 0 10 10 5 1
                                                                   (bolt:theme-color :dim-text))
                                         (bolt:push-rounded-rect list x 0 10 10 5
                                                                 (bolt:parse-color color)))))
                   :id :window-lights)
      (if (functionp title)
          (progn (bolt:spacer) (funcall title))
          (bolt:label title :id :window-title :size 12 :color :dim-text))))
  (when (functionp title)
    (bolt:panel (:id :window-bar-rule :width width :height 1 :radius 0 :color :field-border))))

(defun stage-size-field (field value drafts &key label tooltip font plain (width 56))
  "The field FIELD of a stage's width or height, VALUE, typed and taken with Return; DRAFTS holds what
is typed, by the field's id. Named by LABEL (an id), or else by TOOLTIP. Returns the value now."
  (let ((shown (gethash field drafts (princ-to-string (round value)))))
    (multiple-value-bind (text edited submitted)
        (bolt:text-field shown :id field :width width :labelled-by label :tooltip tooltip
                               :font font :plain plain :invalid (null (number-text shown)))
      (when edited (setf (gethash field drafts) text))
      (when submitted
        (remhash field drafts)
        (let ((number (number-text text)))
          (when number (return-from stage-size-field (max +least-stage+ number))))))
    value))

(defun sized-stage (id width height draw drafts &key (scale 1) title (sizes t) caption shadow)
  "DRAW, a function, on a stage WIDTH by HEIGHT points (BOLT:STAGE): what it draws is laid out at
that size whatever room the pane gives it, and cut off where the pane ends. Over it, its width and
height (unless SIZES is NIL: a tool that shows them elsewhere), each typed (and taken with Return)
into a field, and, with TITLE, a window's bar that says it (see WINDOW-BAR); under its corner, a
grip that drags its size. DRAFTS is a hash table of what is typed in the fields, by their ids. With
SCALE, the size is in points of what is on the stage, which is shown SCALE times larger (an app in a
pane at a zoom). With SHADOW (as a panel's :shadow takes it), the window is drawn as one, on its
background, edged, casting it; CAPTION, a function of the window's width, draws what goes under it. Returns the width and
height as the person left them."
  (let ((w width) (h height))
    (progn
      (bolt:column (:id id :gap 6)
        (when sizes
          (bolt:row (:id :stage-size :gap 6 :cross-align :center)
            (bolt:label "Width" :id :stage-width-label :color :dim-text)
            (setf w (stage-size-field :stage-width w drafts :label :stage-width-label))
            (bolt:label "Height" :id :stage-height-label :color :dim-text)
            (setf h (stage-size-field :stage-height h drafts :label :stage-height-label))))
        ;; The bar on the window, with nothing between them.
        (flet ((window ()
                 (when title
                   (window-bar title (* w scale)))
                 (bolt:stage (:id :stage :width (* w scale) :height (* h scale))
                   (funcall draw))))
          (if shadow
              (bolt:panel (:id :window :radius 0 :color :background :border-color :field-border
                           :shadow shadow)
                (bolt:column (:id :window-parts :gap 0)
                  (window)))
              (bolt:column (:id :window :gap 0)
                (window))))
        ;; The grip, under the stage's corner; dragged, the stage follows it.
        (bolt:row (:id :stage-grip-row :width (* w scale))
          (bolt:spacer)
          (let ((events (bolt:canvas 14 14
                                     (lambda (list context width height)
                                       (declare (ignore context))
                                       (bolt:push-rounded-rect list 0 0 width height 3
                                                               (bolt:theme-color :dim-text)))
                                     :id :stage-grip :cursor :crosshair)))
            (dolist (event events)
              (destructuring-bind (kind &optional x y &rest more) event
                (declare (ignore more))
                (when (eq kind :drag)
                  ;; Where it is within the grip, which has moved with the size since: the
                  ;; middle of the grip is where the size is.
                  (setf w (max +least-stage+ (+ w (/ (- x 7) scale)))
                        h (max +least-stage+ (+ h (/ (- y 7) scale)))))))))
        (when caption
          (funcall caption (* w scale)))))
    (values w h)))

;;; --- pieces of the screen ---

(defun node-option (node name)
  "The value of NODE's option NAME: what it was given, or its kind's default."
  (catalogue:form-option (list (designer-view:node-kind node) (designer-view:node-id node) (designer-view:node-options node)) name))

(defun id (&rest parts)
  "A keyword made of PARTS."
  (intern (string-upcase (format nil "~{~a~^-~}" parts)) :keyword))

(defun show-value (value)
  (let ((*print-case* :downcase))
    (if (stringp value) value (prin1-to-string value))))

(defun id-text-p (text)
  "True if TEXT can be an id: letters, digits and dashes, starting with a letter."
  (and (plusp (length text))
       (alpha-char-p (char text 0))
       (every (lambda (c) (or (alphanumericp c) (char= c #\-))) text)))

(defun number-text (text)
  "The number TEXT says, or NIL."
  (let ((value (ignore-errors (with-standard-io-syntax
                                (let ((*read-eval* nil)) (read-from-string text))))))
    (and (realp value) value)))

(defun plain-heading (id title &optional count)
  "A heading of the designer's own: TITLE, larger."
  (declare (ignore count))
  (bolt:label title :id id :size 17))

(defvar *heading* 'plain-heading
  "What draws a heading of the designer's parts, called with its id, its title and the count of what
it heads (or NIL); the label it draws has that id, which what it heads is labelled by. A tool that
shows the parts (the studio) gives one of its own.")

(defun heading (id title &optional count)
  (funcall *heading* id title count))

(defparameter +groups+
  '(("Text" :label :paragraph)
    ("Input" :button :text-field :text-area :combo-box :slider :choice :checkbox :switch :dropdown
     :list-box :pressable)
    ("Display" :progress :spinner :tree :tabs)
    ("Layout" :column :row :grid :stack :padding :panel :center :scroll :split :view))
  "The groups the catalogue's widgets are shown in, each its title and its kinds; a kind in none
(one an app defined) is in Other.")

(defun group-of (kind)
  (or (first (find-if (lambda (group) (member kind (rest group))) +groups+))
      "Other"))

(defparameter +tile-width+ 84
  "How wide a tile of the catalogue is: three to a row in the studio's catalogue, each with room for
\"TEXT FIELD\".")

(defvar *tile-icon* nil
  "A function of a kind of widget (or :VIEW, for a view of the person's) that gives the image its
catalogue tile shows, or NIL. A tool that shows the designer's parts (the studio) gives one with its
own icons; without one, or for a kind it has none for, a tile shows a small square.")

(defvar *ok-color* "#3dd68c"
  "The color of the dot that says the code fits the view. A tool that shows the designer's parts (the
studio) gives the one that suits its theme.")

(defun tile-icon (kind)
  "The icon of a catalogue tile for KIND, 16 points square, in the text's colour."
  (let ((image (and *tile-icon* (funcall *tile-icon* kind))))
    (if image
        (bolt:image image :id :icon :width 16 :height 16 :tint :text)
        (bolt:padding (:id :icon :all 2)
          (bolt:panel (:id :square :width 12 :height 12 :radius 2 :color :background
                       :border-color '(:text :alpha 0.4)))))))

(defun palette (view query &key focus)
  "The widgets that can be added to VIEW, in groups, each with how many it shows, those whose names
have QUERY in them; each is dragged with the id it will have in VIEW. Returns the kind of the one
pressed, or NIL, and what is searched for, as typed. FOCUS true gives the search the keyboard."
  (let* ((pressed nil)
         (wanted (string-trim " " query))
         (entries (remove-if-not (lambda (entry)
                                   (search wanted (catalogue:entry-title entry) :test #'char-equal))
                                 (catalogue:catalogue)))
         (names (remove-if-not (lambda (name) (search wanted (symbol-name name) :test #'char-equal))
                               (views:view-names))))
    (bolt:column (:id :palette :gap 8 :cross-align :stretch)
      (heading :palette-heading "Add" (length entries))
      (multiple-value-bind (text edited)
          (bolt:text-field query :id :palette-search :width 240 :labelled-by :palette-heading
                                 :placeholder "Search widgets and views" :focus focus)
        (when edited (setf query text)))
      (flet ((group (id title count)
               (small-caps (format nil "~a ■ ~d" title count) id))
             (tile (id payload drag title icon)
               ;; Pressed to add it, or dragged to where it goes.
               (when (bolt:drag-source (:id id :payload payload :label drag)
                       (bolt:panel (:id :tile :left 7 :right 4 :top 8 :bottom 8 :radius 3
                                    :width +tile-width+ :color :background
                                    :border-color '(:text :alpha 0.17))
                         (bolt:column (:gap 8)
                           (tile-icon icon)
                           (small-caps title :title :color :text))))
                 (setf pressed payload))))
        (dolist (group (append (mapcar #'first +groups+) '("Other")))
          (let ((shown (remove-if-not (lambda (entry)
                                        (string= group (group-of (catalogue:entry-kind entry))))
                                      entries)))
            (when shown
              (group (id "group" group) group (length shown))
              (bolt:grid (:id (id "group" group "grid") :columns 3 :gap 6)
                (dolist (entry shown)
                  (tile (id "add" (catalogue:entry-kind entry)) (catalogue:entry-kind entry)
                        (format nil "~a ~(~s~)" (catalogue:entry-title entry)
                                (designer-view:fresh-id view (catalogue:entry-kind entry)))
                        (catalogue:entry-title entry) (catalogue:entry-kind entry)))))))
        ;; The views defined, the person's own, each to put inside this one.
        (when names
          (group :group-yours "Yours" (length names))
          (bolt:grid (:id :views-grid :columns 3 :gap 6)
            (dolist (name names)
              (tile (id "add-view" (symbol-name name)) (list :view name)
                    (format nil "~(~a ~s~)" (symbol-name name) (designer-view:fresh-id view :view))
                    (string-downcase (symbol-name name)) :view))))))
    (values pressed query)))

(defparameter +abbreviations+
  '(:label "LBL" :paragraph "PAR" :button "BTN" :text-field "FLD" :text-area "TXT" :combo-box "CMB"
    :slider "SLD" :choice "CHO" :tabs "TAB" :checkbox "CHK" :switch "SWT" :dropdown "DRP"
    :list-box "LST" :progress "PRG" :spinner "SPN" :column "COL" :row "ROW" :grid "GRD"
    :stack "STK" :padding "PAD" :panel "PNL" :center "CTR" :scroll "SCR" :tree "TRE" :split "SPL"
    :pressable "PRS" :view "VEW")
  "How the outline abbreviates each kind; another is its first three letters.")

(defun abbreviation (kind)
  (or (getf +abbreviations+ kind)
      (let ((name (symbol-name kind)))
        (subseq name 0 (min 3 (length name))))))

(defun outline-label (node)
  "How the outline says NODE: its kind abbreviated, its id, and, for a container, how many widgets
are in it."
  (format nil "~a ~(~s~)~@[ · ~d~]"
          (abbreviation (designer-view:node-kind node)) (designer-view:node-id node)
          (and (catalogue:entry-container-p (catalogue:find-entry (designer-view:node-kind node)))
               (length (designer-view:node-children node)))))

(defun row-key (node-id)
  "The id of the outline's row of the widget NODE-ID: its own, but not the widget's, so that a row
and the widget in the view are not taken for each other."
  (id "row" (symbol-name node-id)))

(defun outline-row (node selected)
  "The outline's row of NODE: its kind abbreviated, dim, its id, and for a container how many widgets
are in it, at the right; on the chosen row's fill, in the colour words on it take."
  (let ((on (and selected :button-text)))
    (bolt:row (:id :outline-row :gap 8 :cross-align :center :flex 1)
      (small-caps (abbreviation (designer-view:node-kind node)) :kind
                  :color (if selected :button-text :dim-text))
      (bolt:label (format nil "~(~s~)" (designer-view:node-id node)) :id :name :color on)
      (when (catalogue:entry-container-p (catalogue:find-entry (designer-view:node-kind node)))
        (bolt:spacer)
        (small-caps (princ-to-string (length (designer-view:node-children node))) :count
                    :color (if selected :button-text :dim-text))))))

(defun outline (view selected)
  "The view's widgets as a tree, each called by its kind and id, the selected one chosen in it.
Returns the id of the one chosen there, on the frame it is, or NIL."
  (let ((ids (make-hash-table))
        (chosen nil))
    (labels ((note (node)
               (setf (gethash (row-key (designer-view:node-id node)) ids) (designer-view:node-id node))
               (mapc #'note (designer-view:node-children node))))
      (note view))
    (bolt:column (:id :outline :gap 8)
      (heading :outline-heading "Outline" (length (designer-view:all-ids view)))
      (bolt:scroll (:id :outline-scroll :height 300)
        (multiple-value-bind (key changed)
            (bolt:tree (list view) :id :outline-tree :width 260 :children #'designer-view:node-children
                                        :key (lambda (node) (row-key (designer-view:node-id node)))
                                        :label #'outline-label :row #'outline-row
                                        :selected (and selected (row-key selected))
                                        :labelled-by :outline-heading)
          (when changed
            (setf chosen (gethash key ids))))))
    chosen))

(defparameter +small+ '(:label :size 10)
  "The font of the small capitals of the selection's table: its labels, sources and the line about
the container.")

(defparameter +value-width+ 150
  "How wide the value of a row of the selection's table is: its name before it and where it comes from
after it fit beside it in the inspector's width.")

(defun small-caps (text id &key (color :dim-text))
  "TEXT in small capitals, as the selection's table says a name or where a value comes from."
  (bolt:label (string-upcase text) :id id :font +small+ :color color))

(defun table-rule (id)
  "The line under a row of the selection's table."
  (bolt:panel (:id id :radius 0 :height 1 :color '(:text :alpha 0.17))))

(defun option-editor (node option drafts &key source (prefix "option") compact)
  "An editor of NODE's OPTION, of the option's type, as a row of the selection's table: the option's
name, its value to change, and, if SOURCE is given, where the value comes from, in a word, with a
line under it. COMPACT, its name in small capitals over a narrower editor (the container's options,
side by side). Its parts' ids begin with PREFIX. Returns the new value if
it was changed, and true as a second value."
  (let* ((name (catalogue:option-name option))
         (value (node-option node name))
         (editor (id prefix name))
         (label (id prefix name "label"))
         (key (cons (designer-view:node-id node) name))
         (result nil)
         (changed nil))
    (flet ((editor ()
             (let ((type (catalogue:option-type option)))
               (cond ((eq type :string)
                      (multiple-value-bind (text edited)
                          (bolt:text-field value :id editor :width +value-width+ :plain t
                                                 :labelled-by label)
                        (when edited (setf result text changed t))))
                     ((eq type :number)
                      (let ((shown (gethash key drafts (princ-to-string value))))
                        (multiple-value-bind (text edited)
                            (bolt:text-field shown :id editor :width (if compact 44 +value-width+) :plain t
                                                   :invalid (null (number-text shown))
                                                   :labelled-by label)
                          (when edited
                            (setf (gethash key drafts) text)
                            (let ((number (number-text text)))
                              (when number (setf result number changed t)))))))
                     ((eq type :list)
                      ;; One item to a line. A draft while it is typed, so that a line just begun is
                      ;; not taken away.
                      (multiple-value-bind (text edited)
                          (bolt:text-area (gethash key drafts (format nil "~{~a~^~%~}" value))
                                          :id editor :width +value-width+ :rows 3 :plain t
                                          :labelled-by label)
                        (when edited
                          (setf (gethash key drafts) text
                                result (remove "" (uiop:split-string text :separator '(#\Newline))
                                               :test #'string=)
                                changed t))))
                     ((eq type :view)
                      ;; The views defined, by name.
                      (let* ((names (views:view-names))
                             (shown (mapcar (lambda (n) (string-downcase (symbol-name n))) names)))
                        (multiple-value-bind (index moved)
                            (bolt:dropdown (or shown '("No view yet")) (position value names)
                                           :id editor :width (if compact 120 +value-width+)
                                           :style :field :labelled-by label)
                          (when (and moved names)
                            (setf result (nth index names) changed t)))))
                     ((eq type :boolean)
                      (multiple-value-bind (on moved)
                          (bolt:checkbox "" value :id editor :labelled-by label)
                        (when moved (setf result on changed t))))
                     ((and (consp type) (eq (first type) :choice))
                      (let ((choices (rest type)))
                        (multiple-value-bind (index moved)
                            (bolt:dropdown (mapcar #'show-value choices) (position value choices)
                                           :id editor :width (if compact 120 +value-width+)
                                           :style :field :labelled-by label)
                          (when moved (setf result (nth index choices) changed t)))))))))
      (if compact
          (bolt:column (:id (id prefix name "row") :gap 4)
            (small-caps (string name) label)
            (editor))
          (bolt:column (:id (id prefix name "row") :cross-align :stretch)
            (bolt:row (:gap 8 :cross-align :center :min-height 30)
              (bolt:row (:width 96)
                (small-caps (string name) label))
              (bolt:row (:width +value-width+)
                (editor))
              (when source
                (small-caps source (id prefix name "source"))))
            (table-rule (id prefix name "rule")))))
    (values result changed)))

(defun ordinal (n)
  "N as an ordinal in figures: 1ST, 2ND, 3RD, 4TH, 11TH, 21ST."
  (format nil "~d~a" n
          (if (<= 11 (mod n 100) 13)
              "TH"
              (case (mod n 10) (1 "ST") (2 "ND") (3 "RD") (t "TH")))))

(defun given-p (node name)
  "True if NODE's options give NAME (and it is not its kind's default)."
  (loop :for (key) :on (designer-view:node-options node) :by #'cddr
          :thereis (eq key name)))

(defun option-source (node name wired)
  "Where the value of NODE's option NAME comes from, in a word: the code (WIRED, the keys it wires),
the view, or the kind's default."
  (cond ((member name wired) "wired")
        ((given-p node name) "given")
        (t "default")))

(defparameter +container-options+ '(:gap :main-align :cross-align)
  "The options of a container that say how what is in it is laid out, which are changed from what is
in it.")

(defun selection (view selected drafts &optional wired)
  "The selected node's kind, its id and its options, to change, each saying where its value comes
from (WIRED is the keys the code gives it); then the container it is in, and that container's gap
and alignments, to change. Returns the view as the changes leave it, the selection (which an id
changed changes), and, if an option was changed, which: the widget's id and the option's name, as
a cons."
  (let ((edit nil))
  (bolt:padding (:id :selection :all 14)
    (bolt:column (:gap 8 :min-width 300 :cross-align :stretch)
      (heading :selection-heading "Selected")
      (let ((node (and selected (designer-view:find-by-id view selected))))
        (if (null node)
            (bolt:paragraph "Nothing. Press a widget in the view to select it."
                            :id :selected-nothing)
            (let ((entry (catalogue:find-entry (designer-view:node-kind node))))
              ;; Its kind, large, and its id; and whether the code wires it.
              (bolt:row (:id :selected-header :gap 10 :cross-align :center)
                (bolt:label (string-upcase (catalogue:entry-title entry)) :id :selected-what
                            :size 26 :weight 800)
                (small-caps (format nil "~s" (designer-view:node-id node)) :selected-id)
                (when wired
                  (bolt:panel (:id :selected-wired :radius 2 :color :text :left 5 :right 5
                               :top 2 :bottom 2)
                    (small-caps "Wired" :wired-words :color :background))))
              ;; The id: what the app's code will know it by, so one no other widget has. It is
              ;; changed when Return is pressed, and not as it is typed, which would make an id of
              ;; every start of the one wanted (and stop at one that another widget has).
              (bolt:column (:id :option-table :cross-align :stretch)
              (bolt:column (:id :id-row :cross-align :stretch)
                (bolt:row (:gap 8 :cross-align :center :min-height 30)
                  (bolt:row (:width 96)
                    (small-caps "id" :id-label))
                  (let* ((key (cons (designer-view:node-id node) :id))
                         (shown (gethash key drafts (string-downcase (string (designer-view:node-id node)))))
                         (wanted (and (id-text-p shown) (intern (string-upcase shown) :keyword)))
                         (free (and wanted (or (eq wanted (designer-view:node-id node))
                                               (not (member wanted (designer-view:all-ids view)))))))
                    (multiple-value-bind (text edited submitted)
                        (bolt:text-field shown :id :option-id :width +value-width+ :plain t
                                               :invalid (not free) :labelled-by :id-label
                                               :tooltip "Return renames it")
                      (when edited
                        (setf (gethash key drafts) text))
                      (when (and submitted free (not (eq wanted (designer-view:node-id node))))
                        (remhash key drafts)
                        (setf view (designer-view:with-id view (designer-view:node-id node) wanted)
                              selected wanted
                              node (designer-view:find-by-id view wanted)))))
                  (small-caps "given" :id-source))
                (table-rule :id-rule))
              (dolist (option (catalogue:entry-options entry))
                (multiple-value-bind (value changed)
                    (option-editor node option drafts
                                   :source (option-source node (catalogue:option-name option)
                                                          wired))
                  (when changed
                    (setf view (designer-view:with-option view (designer-view:node-id node) (catalogue:option-name option) value
                                                          (catalogue:option-default option))
                          edit (cons (designer-view:node-id node) (catalogue:option-name option))
                          node (designer-view:find-by-id view (designer-view:node-id node)))))))
              ;; The container it is in, where among what is in it, and how that lays it out.
              (let* ((parent (designer-view:parent-of view (designer-view:node-id node)))
                     (options (and parent
                                   (remove-if-not (lambda (option)
                                                    (member (catalogue:option-name option)
                                                            +container-options+))
                                                  (catalogue:entry-options
                                                   (catalogue:find-entry
                                                    (designer-view:node-kind parent)))))))
                (when parent
                  (bolt:column (:id :container-part :gap 8 :cross-align :stretch)
                    (small-caps (format nil "In ~a ~s ■ ~a of ~d"
                                        (abbreviation (designer-view:node-kind parent))
                                        (designer-view:node-id parent)
                                        (ordinal (1+ (position (designer-view:node-id node)
                                                               (designer-view:node-children parent)
                                                               :key #'designer-view:node-id)))
                                        (length (designer-view:node-children parent)))
                                :container-what)
                    (bolt:row (:id :container-options :gap 12 :cross-align :end)
                      (dolist (option options)
                        (multiple-value-bind (value changed)
                            (option-editor parent option drafts :prefix "container" :compact t)
                          (when changed
                            (setf view (designer-view:with-option
                                        view (designer-view:node-id parent)
                                        (catalogue:option-name option) value
                                        (catalogue:option-default option))
                                  edit (cons (designer-view:node-id parent)
                                             (catalogue:option-name option)))))))))))))))
    (values view selected edit)))

(defun new-node (view what)
  "A node to add to VIEW for WHAT: a kind of widget, or (:view name) for that view inside it."
  (if (consp what)
      (designer-view:make-node :view (designer-view:fresh-id view :view) :options (list :name (second what)))
      (designer-view:make-node what (designer-view:fresh-id view what))))

(defun added (view selected kind)
  "VIEW with a new widget of KIND (or (:view name)): at the end of the selected container, after the
selected widget, or at the end of the view if nothing is selected. Returns the view and the new
widget's id."
  (let* ((new (new-node view kind))
         (node (and selected (designer-view:find-by-id view selected))))
    (values (cond ((null node)
                   (designer-view:add-node view new :into (designer-view:node-id view)))
                  ((catalogue:entry-container-p (catalogue:find-entry (designer-view:node-kind node)))
                   (designer-view:add-node view new :into selected))
                  (t (designer-view:add-node view new :after selected)))
            (designer-view:node-id new))))

(defun dropped-sentence (drop)
  "What a save would drop, DROP being a wire (id file line) the view would no longer have a widget
for, as a sentence."
  (destructuring-bind (id file line) drop
    (format nil "Saving would drop ~(~s~), which ~:[code not from a file~;~:*~a~@[:~d~]~] wires. Keep ~
                 it, or rename the wire too."
            id (and file (file-namestring file)) line)))

(defun view-wire-counts ()
  "Every view the image has, in order of name, each with how many of its widgets the code loaded
wires: a list of (name count)."
  (labels ((ids (form)
             (destructuring-bind (kind id &optional options &rest children) form
               (declare (ignore kind options))
               (cons id (mapcan #'ids children)))))
    (sort (loop :for name :in (views:view-names)
                :collect (list name (count-if (lambda (id) (views:wired-keys name id))
                                              (ids (views:find-view name)))))
          #'string< :key (lambda (entry) (symbol-name (first entry))))))

(defun designer-parts ()
  "The GUI designer's parts, each a function that draws one, all of one design and its history:
(values toolbar left canvas right keys open-view about save select rename). TOOLBAR takes :SHOWN NIL
to draw no bar but still have the File menu, the dialogs and a view typed in an editor taken up, and :SAVE-BUTTON
NIL to have no Save... of its own. LEFT is the widgets to add and the outline. CANVAS is the view
drawn, on a stage of the size it is designed at; with :APP (a constructor, as APP-PANE takes) it is
that app, running with its own data, at :ZOOM, in the :MODE and the :APPEARANCE APP-PANE takes
(:design, the default: a press picks the widget of a view it is on, and opens that view if it is
another), under a window's bar that says :TITLE; it returns the app running, or NIL. RIGHT is
the selected widget's options and the wiring, KEYS the shortcuts (Command-Z and Command-Shift-Z,
and Command-G, which wraps the selected widget in a column), described after the part that has the
keyboard so that a text field undoes its own typing first. OPEN-VIEW is not
drawn: it is called with the name of a view the image has, and the id of a widget in it, to open
that view live with the widget selected. ABOUT is not drawn: it says what is being designed, as a
property list of :name (the view's name), :package (its package's, as written), :file (the file it
is saved to, or NIL), :live (the view of the image it is, while it is live, or NIL), :selected (the
id of the widget selected, or NIL), :width and :height (the stage's), :ids (its widgets' ids),
:undo (how many steps Undo can take back), :status (what was last done, as the bar says it),
:wires (how many of its widgets the code that draws it wires, while it is live), :problems
(what does not fit between the two, as sentences), :views (every view the image has, each with
how many of its widgets the code wires, as a list of (name count), in order of name), :source (the
view as the file it is saved as, a string), :wiring-file (the file of the code that wires it,
while it is live, or NIL), :kinds (each widget's id and kind, as a list of (id kind)), :checks (the
live view checked against each file of code that wires it, as WIRING-CHECKS says), :drops (what
of that code a save would leave with nothing to wire, as sentences), and :selected-kind and :selected-options (the selected widget's kind, as
the catalogue calls it, and the options the view gives it, a property list). SAVE is what Save... does, from elsewhere: to the view's own file, or
with the dialog, which TOOLBAR draws. SELECT selects the widget whose id it is called with, if the
view has one. RENAME, called with a widget's id and a new one, gives it the new id as a step that
Undo takes back, and returns NIL, or what is wrong (no such widget, the id taken) as a sentence. MAKE-DESIGNER puts them in a window; the studio puts them in panes."
  (bolt:session-let ((view (designer-view:form-node +sample+))
                   ;; What the view is called, which an app draws it by (the file's name, once
                   ;; saved), and the package that name is in (the app's), as written.
                   (name "sign-in")
                   (package "cl-user")
                   (selected nil)
                   ;; What the catalogue is searched for.
                   (query "")
                   (drafts (make-hash-table :test 'equal))
                   (saving nil)
                   (opening nil)
                   ;; Whether the dialog of the image's views to open one (File > Open View…) is up.
                   (choosing-view nil)
                   (status "")
                   ;; The views before this one, the last first, and those undone, the next first.
                   ;; A view is never changed, so each is the whole of what it was.
                   (undo '())
                   (redo '())
                   ;; What the last change was, if it was an option's: another change of the same
                   ;; option (typing a word) is one step with it.
                   (last-edit nil)
                   ;; The view's name (a symbol) while it is live: each edit is made in the image
                   ;; as it is made. And the file it is saved to without asking, if there is one.
                   (live nil)
                   (file nil)
                   ;; How many times views had been defined when the live view was last looked at:
                   ;; one defined since, elsewhere (typed in Emacs), is taken up.
                   (seen-version 0)
                   ;; The size the view is designed at, which the person drags or types, as a
                   ;; window's: the view is laid out at it whatever the canvas's pane is.
                   (stage-w 480)
                   (stage-h 360)
                   (stage-drafts (make-hash-table))
                   ;; What does not fit between the live view and its wiring, and the view and the
                   ;; views' version it was asked for (asking may collect the garbage, so it is
                   ;; asked again only when a view changes).
                   (problems '())
                   (problems-asked nil)
                   ;; Where the code that wires it is, as a sentence, asked when the problems are.
                   (where "")
                   ;; The view as the file it is saved as, and what it was written from: the view,
                   ;; its name and its package.
                   (source nil)
                   (source-of nil)
                   ;; The live view checked against each file of code that wires it, and what of
                   ;; that code a save would leave with nothing to wire, asked when the problems are.
                   (checks '())
                   (drops '())
                   ;; A save that would drop wires, waiting for the person to say Save Anyway: the
                   ;; path and the name it would be saved as, and what it would drop.
                   (save-asked nil))
    (labels ((removable-p ()
               "True if a widget is selected that can be taken out: any but the view's own."
               (and selected (not (eq selected (designer-view:node-id view)))
                    (designer-view:find-by-id view selected) t))
             (remove-selected ()
               (change (designer-view:remove-node view selected))
               (select nil))
             (package-field (&key font (width 180) focus plain)
               "The field of the package the view is saved in, marked when this Lisp has none of
that name. Returns whether Return was pressed in it."
               (multiple-value-bind (text edited submitted)
                   (bolt:text-field package :id :package :width width :font font :focus focus
                                            :plain plain :labelled-by :package-label
                                            :tooltip "The package the view is saved in"
                                            :invalid (not (find-package (string-upcase package))))
                 (when edited (setf package text))
                 submitted))
             (make-live ()
               "Make the view, as it is now, the live view in the image, and say what of the code
that wires it no longer fits."
               (when live
                 (let ((problems (handler-bind ((warning #'muffle-warning))
                                   (views:set-view live (designer-view:node-form view)))))
                   (setf seen-version (views:views-version))
                   (setf status (if problems
                                    (format nil "~{~a~^ ~}" problems)
                                    (format nil "Live: ~(~a~) changes in the running app as it ~
                                                 is edited." live))))))
             (take-up-outside ()
               "If the live view was defined outside the designer since it last looked (typed in an
editor), make that the view, as a step that Undo takes back, without defining it again."
               (when (and live (/= seen-version (views:views-version)))
                 (setf seen-version (views:views-version))
                 (let ((form (views:find-view live)))
                   (when (and form (not (equal form (designer-view:node-form view))))
                     (push view undo)
                     (setf redo '()
                           view (designer-view:form-node form)
                           last-edit nil)
                     (clrhash drafts)
                     (unless (and selected (designer-view:find-by-id view selected))
                       (setf selected nil))))))
             (select (id)
               (unless (eq id selected)
                 (clrhash drafts)
                 (setf selected id
                       ;; Coming back to an option later is another step.
                       last-edit nil)))
             (change (new &optional edit)
               "Make NEW the view, as a step that Undo takes back."
               (unless (eq new view)
                 (unless (and edit (equal edit last-edit))
                   (push view undo))
                 (setf redo '()
                       view new
                       last-edit edit)
                 (make-live)))
             (go-to (new)
               "Show NEW, a view from the history, keeping the selection if it has the widget."
               (setf view new
                     last-edit nil)
               (make-live)
               (clrhash drafts)
               (unless (and selected (designer-view:find-by-id view selected))
                 (select nil)))
             (step-back ()
               (when undo
                 (push view redo)
                 (go-to (pop undo))))
             (step-forward ()
               (when redo
                 (push view undo)
                 (go-to (pop redo))))
             (open-view (symbol &optional widget)
               "Open the view the image has called SYMBOL, live, with WIDGET (an id in it)
selected if given."
               (let ((form (views:find-view symbol)))
                 (when form
                   (setf live nil)
                   (change (designer-view:form-node form))
                   (setf live symbol
                         seen-version (views:views-version)
                         file (views:view-file symbol)
                         name (string-downcase (symbol-name symbol))
                         package (string-downcase (package-name (symbol-package symbol)))
                         status (format nil "Live: ~(~a~) changes in the running app as it is ~
                                             edited." symbol))
                   (select (and widget (designer-view:find-by-id view widget) widget)))))
             (save-to (path symbol)
               "Write the view to PATH as the view SYMBOL, and make it the live view."
               (with-open-file (out path :direction :output :if-exists :supersede)
                 (write-view symbol view out))
               (setf name (string-downcase (symbol-name symbol))
                     live symbol
                     file (pathname path))
               (let ((problems (handler-bind ((warning #'muffle-warning))
                                 (views:set-view symbol (designer-view:node-form view) :file path))))
                 (setf status (format nil "Saved to ~a~:[.~;; ~:*~{~a~^ ~}~]" path problems))))
             (current-problems ()
               "What does not fit between the live view and its wiring, asked again only when the
view or the views have changed (asking may collect the garbage)."
               (let ((asked (list live (views:views-version) (views:wirings-version))))
                 (unless (equal asked problems-asked)
                   (setf problems-asked asked
                         problems (and live (views:wiring-problems live))
                         checks (and live (views:wiring-checks live))
                         drops (and live (views:dropped-wires live (designer-view:node-form view)))
                         where (wiring-where live problems))))
               problems)
             (selected-tag ()
               "What the tag over the selected widget says: its kind, its id, and whether the code
that draws the view wires it."
               (let ((node (and selected (designer-view:find-by-id view selected))))
                 (and node
                      (format nil "~:@(~a ~s~) ■ ~:[NOT WIRED~;WIRED~]"
                              (catalogue:entry-title (catalogue:find-entry
                                                      (designer-view:node-kind node)))
                              selected
                              (and live (views:wired-keys live selected))))))
             (dropped (payload into at)
               "A widget from the left, or one of the view's own ((:move id)), let go of in the
container INTO, at AT among its children."
               (if (and (consp payload) (eq (first payload) :move))
                   (when (designer-view:find-by-id view (second payload))
                     (change (designer-view:move-node view (second payload) into at)))
                   (let ((new (new-node view payload)))
                     (change (designer-view:add-node view new :into into :at at))
                     (select (designer-view:node-id new)))))
             (checked-save-to (path symbol)
               "Save to PATH as the view SYMBOL, unless the code loaded wires widgets the view no
longer has: then ask first (Save Anyway does it)."
               (let ((dropped (views:dropped-wires symbol (designer-view:node-form view))))
                 (if dropped
                     (setf save-asked (list path symbol dropped))
                     (save-to path symbol))))
             (save ()
               "To its own file without asking, if that file is only the view; else ask where."
               (if (and live file (view-only-file-p file live))
                   (checked-save-to file live)
                   (setf saving t))))
      (values
        (lambda (&key (shown t) (save-button t))
          (take-up-outside)
          (bolt:column (:id :toolbar-part :cross-align :stretch)
            ;; The File menu, and the dialogs below, whether the bar is shown or not (the studio
            ;; shows it in one of its modes, and has a Save of its own).
            (let ((menu (bolt:app-menu "File" '(("New" :key #\n) "Open View…" ("Open…" :key #\o)
                                                :separator ("Save…" :key #\s)))))
              (flet ((new () (setf live nil file nil)
                         (change (designer-view:form-node +empty+))
                         (setf status "" name "view")
                         (select nil)))
                (cond ((equal menu "New") (new))
                      ((equal menu "Open View…") (setf choosing-view t))
                      ((equal menu "Open…") (setf opening t))
                      ((equal menu "Save…") (save)))
                (when shown
                  (bolt:panel (:id :toolbar :all 10 :radius 0)
                    (bolt:row (:gap 8 :cross-align :center)
                      (when (bolt:button "New" :id :new)
                        (new))
                      ;; The views the image has, each opened live.
                      (let* ((names (sort (views:view-names) #'string< :key #'view-title))
                             (chosen (bolt:menu-button "Open View"
                                                       (or (mapcar #'view-title names)
                                                           '("No views yet"))
                                                       :id :open-view)))
                        (when chosen
                          (let ((symbol (find chosen names :key #'view-title :test #'string=)))
                            (when symbol (open-view symbol)))))
                      (when (bolt:button "Open…" :id :open)
                        (setf opening t))
                      (when (and save-button (bolt:button "Save…" :id :save))
                        (save))
                      (when (bolt:button "Remove" :id :remove :enabled (removable-p))
                        (remove-selected))
                      (when (bolt:button "Undo" :id :undo :enabled (and undo t))
                        (step-back))
                      (when (bolt:button "Redo" :id :redo :enabled (and redo t))
                        (step-forward))
                      (bolt:label "Package" :id :package-label)
                      (package-field)
                      (bolt:label status :id :status))))))
            ;; The dialogs, which float. The views the image has, to open one live.
            (when choosing-view
              (when (bolt:dialog (:id :open-view-dialog :open t :title "Open View")
                      (let ((names (sort (views:view-names) #'string< :key #'view-title)))
                        (if names
                            (dolist (symbol names)
                              (when (bolt:button (view-title symbol)
                                                 :id (list :open-view-choice (view-title symbol)))
                                (setf choosing-view nil)
                                (open-view symbol)))
                            (bolt:paragraph "The image has no views yet." :id :no-views)))
                      (when (bolt:button "Cancel" :id :open-view-cancel)
                        (setf choosing-view nil)))
                ;; Escape.
                (setf choosing-view nil)))
            (let ((path (bolt:save-file-dialog :id :save-panel :show saving :types '("lisp")
                                               :name (format nil "~(~a~).lisp" name))))
              (setf saving nil)
              (when path
                ;; The view is called what the file is, in the package given.
                (let ((home (find-package (string-upcase package))))
                  (if (null home)
                      (setf status (format nil "Not saved: this Lisp has no package called ~a." package))
                      ;; Defined here too, so that a window that draws it shows it now, and live
                      ;; from then on; what the code that wires it no longer fits is said.
                      (checked-save-to path (intern (string-upcase (pathname-name path)) home))))))
            ;; A save that would leave code with nothing to wire, asked about first.
            (when save-asked
              (destructuring-bind (path symbol dropped) save-asked
                ;; Escape is Cancel.
                (when (bolt:dialog (:id :save-drops-dialog :open t :title "Save, and drop wires?")
                        (dolist (drop dropped)
                          (bolt:paragraph (dropped-sentence drop) :id (list :save-drop (first drop))))
                        (bolt:row (:id :save-drops-buttons :gap 8)
                          (when (bolt:button "Cancel" :id :save-drops-cancel)
                            (setf save-asked nil))
                          (when (bolt:button "Save Anyway" :id :save-drops-anyway)
                            (setf save-asked nil)
                            (save-to path symbol))))
                  (setf save-asked nil))))
            (let ((path (bolt:open-file-dialog :id :open-panel :show opening :types '("lisp"))))
              (setf opening nil)
              (when path
                (handler-case
                    (with-open-file (in path)
                      (multiple-value-bind (opened new) (read-view in)
                        (setf live nil)
                        (change new)
                        ;; Live if the image has the view: the app that draws it changes with it.
                        (setf live (and (views:find-view opened) opened)
                              file (pathname path))
                        (make-live)
                        (setf name (string-downcase (symbol-name opened))
                              package (string-downcase (package-name (symbol-package opened)))
                              status (format nil "Opened ~a." path)))
                      (select nil))
                  (error (condition)
                    (setf status (format nil "Could not open ~a: ~a" path condition))))))))
        (lambda (&key scroll find)
          ;; SCROLL: the catalogue scrolls in what room the outline under it leaves, for a pane as
          ;; tall as the window (the studio's), rather than the two as tall as they are. FIND true
          ;; gives its search the keyboard.
          (flet ((catalogue ()
                   (multiple-value-bind (kind typed) (palette view query :focus find)
                     (setf query typed)
                     (when kind
                       (multiple-value-bind (new id) (added view selected kind)
                         (change new)
                         (select id)))))
                 (outline-part ()
                   (let ((chosen (outline view selected)))
                     (when chosen
                       (select chosen)))))
            (if scroll
                (bolt:panel (:id :left :all 14 :radius 0 :color :background :flex 1)
                  (bolt:column (:gap 20 :flex 1 :cross-align :stretch)
                    (bolt:scroll (:id :palette-scroll :flex 1)
                      (catalogue))
                    (outline-part)))
                (bolt:panel (:id :left :all 14 :radius 0 :color :background)
                  (bolt:column (:gap 20)
                    (catalogue)
                    (outline-part))))))
        (lambda (&key app (zoom 1) (mode :design) appearance title (sizes t) (back :background)
                      (margin 24) (top margin) caption shadow)
          (let ((running nil))
            ;; On BACK (NIL: on what is under it, the studio's backdrop), MARGIN in from its edges
            ;; (TOP from its top), in the middle where there is room.
            (flet ((middle ()
             ;; As wide as the room, the stage in the middle of it, given what of it there is.
             (bolt:row (:id :canvas-middle :fill t)
              (bolt:column (:id :canvas-centre :flex 1 :cross-align :center)
              (multiple-value-bind (w h)
                  (sized-stage
                   :canvas-stage stage-w stage-h
                   (lambda ()
                     (if app
                         ;; The app, with its own data; designing, a press picks the widget of
                         ;; the view it is on, as in the view drawn alone.
                         (multiple-value-bind (instance picked widget drop)
                             (bolt:app-pane app :id :running :zoom zoom :flex 1 :mode mode
                                                :appearance appearance
                                                :selected (and live selected (list live selected))
                                                :tag (selected-tag))
                           (setf running instance)
                           (when picked
                             (if (eq picked live)
                                 (select widget)
                                 (open-view picked widget)))
                           ;; Let go of on a container of a view: into it, that view opened if it
                           ;; is another (a widget of one view is not moved into another).
                           (when drop
                             (destructuring-bind (payload into-view into at) drop
                               (let ((moving (and (consp payload) (eq (first payload) :move))))
                                 (unless (eq into-view live)
                                   (unless moving
                                     (open-view into-view)))
                                 (when (eq into-view live)
                                   (dropped payload into at))))))
                         (multiple-value-bind (pressed drop)
                             (bolt:design-surface (:id :canvas :selected selected
                                                   :tag (selected-tag))
                               (catalogue:draw-form (designer-view:node-form view)))
                           (when pressed
                             (select pressed))
                           ;; A widget from the left, or one of the view's own, let go of where
                           ;; it goes.
                           (when drop
                             (destructuring-bind (payload into at) drop
                               (dropped payload into at))))))
                   stage-drafts :scale (if app zoom 1) :title title :sizes sizes
                                :caption caption :shadow shadow)
                (setf stage-w w stage-h h))))))
              (if back
                  (bolt:panel (:id :canvas-back :color back :radius 0 :flex 1 :left margin
                               :right margin :bottom margin :top top)
                    (middle))
                  (bolt:padding (:id :canvas-back :flex 1 :left margin :right margin
                                 :bottom margin :top top)
                    (middle))))
            running))
        (lambda ()
          (let ((new view) (now selected) (edit nil))
            (bolt:panel (:id :right :radius 0 :color :background)
             (bolt:column (:gap 0)
              (multiple-value-setq (new now edit)
                (selection view selected drafts
                           (and live selected (views:wired-keys live selected))))
              (bolt:padding (:id :wiring-pane :all 14)
                (bolt:column (:gap 8 :cross-align :stretch)
                  (heading :wiring-heading "Wiring")
                  ;; The start of the code that draws the view, to copy, in the code's font.
                  (let ((text (wiring-text name view)))
                    (bolt:text-area text :id :wiring :width 300 :plain t :font :code
                                         :rows (min 16 (1+ (count #\Newline text)))
                                         :tooltip "The start of the code that draws this view, to copy."
                                         :labelled-by :wiring-heading))
                  ;; Whether the code that wires the view fits it, and where it is; and what of it
                  ;; does not.
                  (let ((problems (current-problems)))
                    (bolt:row (:id :wiring-status :gap 8 :cross-align :center)
                      (bolt:panel (:id :wiring-dot :width 8 :height 8 :radius 4
                                   :color (cond ((not live) :dim-text)
                                                (problems :field-invalid)
                                                (t *ok-color*))))
                      (small-caps where :wiring-where))
                    (loop :for problem :in problems
                          :for i :from 0
                          :do (bolt:paragraph problem :id (list :wiring-problem i)
                                                      :color :field-invalid)))))))
            (change new edit)
            (unless (eq now selected)
              (select now))))
        (lambda ()
          ;; Delete (or the Edit menu's): the selected widget out of the view. A field that has the
          ;; keyboard takes the key first, so it does not reach here while someone types.
          (when (and (or (bolt:shortcut #\Backspace) (bolt:shortcut bolt:+key-delete-forward+))
                     (removable-p))
            (remove-selected))
          (when (bolt:shortcut #\z :shortcut)
            (step-back))
          (when (bolt:shortcut #\z :shortcut :shift)
            (step-forward))
          ;; Command-G: the selected widget in a column of its own, where it was.
          (when (and (bolt:shortcut #\g :shortcut) selected
                     (designer-view:find-by-id view selected))
            (let ((id (designer-view:fresh-id view :column)))
              (change (designer-view:replace-node
                       view selected
                       (lambda (node) (designer-view:make-node :column id :children (list node)))))
              (select id))))
        ;; For a tool beside it (the studio's inspector): open a view of the image, live.
        (lambda (symbol &optional widget)
          (open-view symbol widget))
        ;; What is being designed, and Save, for a tool beside it (the studio's title bar).
        (lambda ()
          (current-problems)
          (list :name name :package package :file file :live live :selected selected
                :width stage-w :height stage-h
                :ids (designer-view:all-ids view) :undo (length undo) :status status
                :wires (if live
                           (count-if (lambda (id) (views:wired-keys live id)) (designer-view:all-ids view))
                           0)
                :problems problems
:views (view-wire-counts)
                :checks checks
                :drops (mapcar #'dropped-sentence drops)
                :source (let ((of (list view name package)))
                          (unless (equal of source-of)
                            (setf source-of of
                                  source (view-source name package view)))
                          source)
                :wiring-file (and live (views:wiring-file live))
                :kinds (mapcar (lambda (id)
                                 (list id (designer-view:node-kind (designer-view:find-by-id view id))))
                               (designer-view:all-ids view))
                :selected-kind (let ((node (and selected (designer-view:find-by-id view selected))))
                                 (and node (catalogue:entry-title
                                            (catalogue:find-entry (designer-view:node-kind node)))))
                :selected-options (let ((node (and selected
                                                   (designer-view:find-by-id view selected))))
                                    (and node (designer-view:node-options node)))))
        (lambda ()
          (save))
        ;; For a tool beside it (the studio's code of the view): select a widget by its id.
        (lambda (id)
          (when (designer-view:find-by-id view id)
            (select id)))
        ;; For a tool beside it (the studio's Wire): rename a widget, as a step Undo takes back.
        (lambda (old new)
          (cond ((not (designer-view:find-by-id view old))
                 (format nil "The view has no widget ~(~s~)." old))
                ((member new (designer-view:all-ids view))
                 (format nil "Another widget is ~(~s~) already." new))
                (t (clrhash drafts)
                   (change (designer-view:with-id view old new))
                   (setf selected new)
                   nil)))
        ;; For a tool beside it (the studio's title bar): the package field.
        (lambda (&key font (width 180) focus plain)
          (package-field :font font :width width :focus focus :plain plain))
        ;; For a tool beside it (the studio's canvas bar): the canvas's width and height, each a
        ;; field, with what goes between them; the canvas then drawn without its own (:sizes nil).
        (lambda (&key font plain (between "×"))
          (setf stage-w (stage-size-field :stage-width stage-w stage-drafts
                                          :tooltip "The window's width" :font font :plain plain
                                          :width 40))
          (bolt:label between :id :stage-by :font font :color :dim-text)
          (setf stage-h (stage-size-field :stage-height stage-h stage-drafts
                                          :tooltip "The window's height" :font font :plain plain
                                          :width 40)))))))

(defun make-designer ()
  "The GUI designer in a window of its own: its toolbar over its parts side by side."
  (multiple-value-bind (toolbar left canvas right keys) (designer-parts)
    (lambda ()
      (bolt:column (:id :designer :fill t :cross-align :stretch)
        (funcall toolbar)
        (bolt:row (:id :panes :flex 1 :cross-align :stretch)
          (funcall left)
          (funcall canvas)
          (funcall right))
        ;; After everything, so that a text field with the keyboard undoes its own typing first.
        (funcall keys)))))

(defun open-designer ()
  "Open the GUI designer in a window, from the REPL."
  (bolt:open-app 'make-designer :title "GUI designer" :width 1180 :height 680))
