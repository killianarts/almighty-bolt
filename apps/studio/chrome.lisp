(defpackage #:almighty-bolt-studio/chrome
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:studio-theme #:almighty-bolt-studio/theme))
  (:export #:backdrop
           #:caps
           #:words
           #:+small+
           #:+separator+
           #:section-header
           #:header-tab
           #:underline-tab
           #:header-bar
           #:pane-rule
           #:setting-row
           #:*header-counts*
           #:*every-heading*
           #:rail
           #:status-bar
           #:icon
           #:tool
           #:outlined-button
           #:file-place
           #:tile-icon))

(in-package #:almighty-bolt-studio/chrome)

;;; What the studio's chrome is made of, as the prototype draws it: words in the label font, in
;;; capitals, with a square between them; a section's header, its title and its kana and a count
;;; over a line; the rail down the left, which says the mode, the view and how many widgets it has;
;;; and the status bar along the bottom, which says what was last done and how things stand.

(defparameter +separator+ "■"
  "What goes between the parts of the breadcrumb and of what is said about the image.")

(defun caps (text)
  (string-upcase text))

(defparameter +small+ '(:label :size 10)
  "The chrome's words: the theme's label font, at the prototype's small size.")

(defun words (id parts &key (color :dim-text) (bright 1) tooltip)
  "PARTS, a list of strings, in a row with the separator between them: the one at BRIGHT (an index,
or NIL) in the text's colour, the rest in COLOR. TOOLTIP is said by the last. A part that is a
function draws itself there (a word that can be pressed)."
  (bolt:row (:id id :gap 8 :cross-align :center)
    (loop :for (part . more) :on parts
          :for i :from 0
          :do (unless (zerop i)
                (bolt:label +separator+ :id (list :separator i) :font +small+ :color :dim-text))
              (if (functionp part)
                  (funcall part)
                  (bolt:label (caps part) :id (list :part i) :font +small+
                                          :color (if (eql i bright) :text color)
                                          :tooltip (and (null more) tooltip))))))

(defparameter +kana+
  '((:palette-heading "Catalogue" "カタログ") (:views-heading "Views" "ビュー")
    (:outline-heading "Outline" "アウトライン") (:selection-heading "Selected" "選択")
    (:wiring-heading "Wiring" "配線") (:inspector-heading "Inspector" "インスペクタ")
    (:problems-heading "Problems" "問題") (:events-heading "Events" "イベント")
    (:agent-heading "Agent" "エージェント") (:repl-heading "REPL" "リプル")
    (:state-heading "State" "状態") (:view-code-heading "View" "ビュー") (:code-heading "Code" "コード")
    (:wires-heading "Wires" "ワイヤー") (:wire-heading "Selected wire" "配線")
    (:inline-heading "Write code here" "インライン") (:frames-heading "Frames" "フレーム")
    (:preview-heading "Preview" "プレビュー") (:theme-heading "Theme" "テーマ")
    (:inspect-heading "App" "アプリ") (:agent-pane-heading "Agent" "エージェント")
    (:seeds-heading "Seeds" "種") (:type-heading "Type and size" "書体")
    (:worked-out-heading "Worked out" "派生") (:readability-heading "Readability" "可読性")
    (:definition-heading "Definition" "定義") (:changes-heading "State" "差分")
    (:semantics-heading "Semantic tree" "意味") (:access-heading "Accessibility" "アクセス")
    (:timeline-heading "Timeline" "タイムライン"))
  "The studio's sections: each heading's id, its title and its kana. A heading not here is called
what it is given.")

(defparameter +pane-headings+
  '((:widgets-pane . :palette-heading) (:options-pane . :inspector-heading)
    (:canvas-pane . :canvas-heading) (:preview-pane . :preview-heading)
    (:theme-pane . :theme-heading) (:inspect-pane . :inspect-heading)
    (:views-pane . :views-heading) (:view-code-pane . :view-code-heading)
    (:code-pane . :code-heading) (:wires-pane . :wires-heading) (:wire-pane . :wire-heading)
    (:agent-pane . :agent-pane-heading) (:repl-pane . :repl-heading)
    (:problems-pane . :problems-heading) (:frames-pane . :frames-heading)
    (:events-pane . :events-heading) (:agent-log-pane . :agent-heading)
    (:seeds-pane . :seeds-heading) (:derived-pane . :worked-out-heading)
    (:timeline-pane . :timeline-heading) (:watch-pane . :changes-heading))
  "The heading of each of the studio's panes, which its tab draws (see PANE-TAB): what is in the pane
does not draw it again.")

(defparameter +silent-headings+ '(:selection-heading)
  "The headings of the designer's sections that the studio leaves out: the inspector's header is its
pane's tab, and what is selected says its kind under it.")

(defvar *header-counts* nil
  "What each heading drawn by a pane's tab heads, by the heading's id, as the pane last said (a hash
table): the tab, drawn before the pane, says it.")

(defvar *every-heading* nil
  "True where a pane shows sections whose headings are other panes' (Design's Theme pane shows the
seeds and what is worked out, each Theme's pane of its own): they are drawn there.")

(defun header-row (id title kana count &key (rule t))
  "The words of a section's header: TITLE in capitals, with the label ID; KANA; a line; and COUNT."
  (bolt:row (:id (list id :header) :gap 8 :cross-align :center :fill t)
    (bolt:label (caps title) :id id :font '(:label :size 11 :weight :bold))
    (when kana
      (bolt:label kana :id :kana :font +small+ :color :dim-text))
    (if rule
        (bolt:panel (:id :line :color (studio-theme:tool-color :line) :radius 0 :height 1 :flex 1))
        (bolt:spacer))
    (when count
      (bolt:label (princ-to-string count) :id :count :font +small+ :color :dim-text))))

(defun section-header (id title &optional count)
  "A section's header: its title (the studio's, if +KANA+ has the heading ID, else TITLE) in
capitals, with the label ID, which what it heads is labelled by; its kana; a line; and COUNT, if
there is one. A heading a pane's tab draws (+PANE-HEADINGS+) is not drawn here: its COUNT is kept
for the tab. One of +SILENT-HEADINGS+ is not drawn at all."
  (let ((known (assoc id +kana+)))
    (cond
      ((member id +silent-headings+) nil)
      ((and (rassoc id +pane-headings+) (not *every-heading*))
        (when *header-counts*
          (unless (equal count (gethash id *header-counts*))
            (setf (gethash id *header-counts*) count)
            (bolt:build-again))))
      (t (header-row id (if known (second known) title) (third known) count)))))

(defun heading-of (key)
  "The id of the heading of the studio's pane KEY."
  (or (cdr (assoc key +pane-headings+)) :pane-heading))

(defun header-tab (key title chosen alone)
  "The face of the tab of the studio's pane KEY, called TITLE, as the dock draws it (see DOCK's :tab),
as a header's words: the pane its group shows, in bold capitals with its kana; another, in small dim
capitals beside it. The group's bar (HEADER-BAR) goes on with the line and the count."
  (declare (ignore alone))
  (let* ((id (heading-of key))
         (known (assoc id +kana+)))
    (bolt:padding (:id :pane-tab :left 14 :right 0 :top 11 :bottom 11)
      (if chosen
          (bolt:row (:id (list id :header) :gap 8 :cross-align :center)
            (bolt:label (caps (if known (second known) title)) :id id
                        :font '(:label :size 11 :weight :bold))
            (when known
              (bolt:label (third known) :id :kana :font +small+ :color :dim-text)))
          (bolt:label (caps title) :id id :font +small+ :color :dim-text)))))

(defun underline-tab (key title chosen alone)
  "The face of a tab among others, as the bottom panel's are: its title in small capitals, the chosen
one's bright and underlined. Alone in its group, a header (HEADER-TAB)."
  (if alone
      (header-tab key title chosen alone)
      (bolt:padding (:id :pane-tab :left 14 :right 6 :top 12)
        (bolt:column (:id :pane-tab-words :gap 6 :cross-align :stretch)
          (bolt:label (caps title) :id (heading-of key) :font +small+ :color (if chosen :text :dim-text))
          (bolt:panel (:id :pane-tab-mark :radius 0 :height 2 :color (if chosen :text "#00000000")))))))

(defun header-bar (key)
  "What follows the tabs of a group of the studio's panes, as the dock's :bar asks for it, the group
showing the pane KEY: a header's line, and what the pane says its heading heads (*HEADER-COUNTS*)."
  (lambda ()
    (let ((count (and *header-counts* (gethash (heading-of key) *header-counts*))))
      (bolt:padding (:id :pane-bar :left 8 :right 14 :flex 1)
        (bolt:row (:id (list (heading-of key) :bar) :gap 8 :cross-align :center :fill t)
          (bolt:panel (:id :line :color (studio-theme:tool-color :line) :radius 0 :height 1 :flex 1))
          (when count
            (bolt:label (princ-to-string count) :id :count :font +small+ :color :dim-text)))))))

(defconstant +grid-step+ 48 "How far apart the marks of the backdrop are, in points.")

(defun backdrop (id &key (grid t))
  "What the studio shows the app on, as the prototype's canvas: the panel's grey, with a small cross
every +GRID-STEP+ points (unless GRID is NIL). As large as the room it is given (a stack's)."
  (let ((fill (bolt:theme-color :panel))
        (mark (bolt:parse-color (studio-theme:tool-color :grid))))
    (bolt:canvas 3000 2000
                 (lambda (list context width height)
                   (declare (ignore context))
                   (bolt:push-rect list 0 0 width height fill)
                   (when grid
                    (loop :for x :from (/ +grid-step+ 2) :below width :by +grid-step+
                         :do (loop :for y :from (/ +grid-step+ 2) :below height :by +grid-step+
                                   :do (bolt:push-rect list (- x 2) y 5 1 mark)
                                       (bolt:push-rect list x (- y 2) 1 5 mark)))))
                 :id id)))

(defun outlined-button (words id &key (enabled t) tooltip)
  "A button of the studio's that is not the one to press first: WORDS, in the button's font, in the
middle of an edge in the field's border colour, as wide as it is given. Returns true on the frame it
is pressed."
  (bolt:pressable (:id id :enabled enabled :tooltip tooltip :radius 4 :top 12 :bottom 12 :left 12
                   :right 12 :color :background :border-color :field-border)
    (bolt:row (:id (list id :middle) :main-align :center :fill t)
      (bolt:label words :id (list id :words) :font :button :color (if enabled :text :dim-text)))))

(defun tool (id icon tooltip on &key (lit t))
  "One of the canvas's tools: ICON's image (its name), and TOOLTIP its name. A toggle, on while ON is
true, unless ON is :NONE (a button). On, it is white on black (in the dark) if LIT, as the tool in
use is; otherwise it is only brighter than it is off, when it is dim. Returns true on the frame it is pressed."
  (let* ((image (icon icon))
         (selected (if (eq on :none) :none (and on t)))
         (filled (and lit (eq on t)))
         (ink (cond (filled :background) ((and (null on) (not lit)) :dim-text) (t :text))))
    (bolt:pressable (:id id :tooltip tooltip :name tooltip :selected selected :radius 3 :all 4
                     :color :background :selected-color (if filled :text :background))
      (if image
          (bolt:image image :id (list id :icon) :width 16 :height 16 :tint ink)
          (bolt:panel (:id (list id :icon) :width 16 :height 16 :radius 0 :color ink))))))

(defun pane-rule ()
  "The line across the top of a pane, under its header."
  (bolt:panel (:id :pane-rule :color (studio-theme:tool-color :line) :radius 0 :height 1)))

(defun setting-row (id key draw &key (key-width 104))
  "A row of a list of settings, as the prototype draws them: KEY in small capitals (the label :KEY,
which a field in the row is labelled by) in a column KEY-WIDTH wide, then what DRAW (a function)
draws, the value and where it comes from, with a line under it. Returns what DRAW returns."
  (let ((result nil))
    (bolt:column (:id id :gap 0 :fill t :cross-align :stretch)
      (bolt:row (:id :setting-parts :gap 8 :cross-align :center :fill t)
        (bolt:padding (:id :setting-key-room :width key-width :top 8 :bottom 8)
          (bolt:label (caps key) :id :key :font +small+ :color :dim-text))
        (setf result (funcall draw)))
      (pane-rule))
    result))

(defun file-place (file)
  "Where FILE is, as the prototype says it: its folder and its name (views/login.lisp)."
  (let ((folder (car (last (pathname-directory file)))))
    (format nil "~@[~a/~]~a" (and (stringp folder) folder) (file-namestring file))))

(defun rail (mode about &key theme frame)
  "The rail down the left of the studio: whether a view is live, as the title bar's dot, and the
MODE, the view and how many widgets it has, or in Wire how many of them its code wires (as ABOUT,
the GUI designer's, says), or in Debug the FRAME looked at, or in Theme the name of the THEME being
made, turned to read upwards."
  (bolt:panel (:id :rail :color :background :radius 0 :width 36 :min-height 0)
    (bolt:column (:id :rail-column :fill t :cross-align :center :gap 12)
      (bolt:spacer)
      (bolt:panel (:id :rail-dot :radius 4 :width 8 :height 8
                   :color (if (getf about :live) (studio-theme:tool-color :ok) (studio-theme:tool-color :line-strong))))
      (bolt:label (caps (case mode
                          (:theme (format nil "theme ~a ~s" +separator+ theme))
                          (:debug (format nil "debug ~a view ~a~@[ ~a frame ~d~]" +separator+
                                          (getf about :name) (and frame +separator+) frame))
                          (t (format nil "~a ~a view ~a ~a ~:[~d widget~:p~;~d wire~:p~]"
                                    (symbol-name mode) +separator+
                                    (getf about :name) +separator+
                                    (eq mode :wire)
                                    (if (eq mode :wire)
                                        (or (getf about :wires) 0)
                                        (length (getf about :ids)))))))
                  :id :rail-words :font +small+ :color :dim-text :turn :up)
      (bolt:spacer))))

(defun status-bar (parts)
  "The status bar: PARTS (strings), what was last done first, with the studio's motto at the right."
  (bolt:panel (:id :status-bar :color :background :radius 0 :left 16 :right 16 :height 26)
    (bolt:row (:id :status-row :gap 12 :cross-align :center :fill t)
      (words :status-words parts :bright nil)
      (bolt:spacer)
      (bolt:label "オールマイティーになれ" :id :motto :font +small+ :color :dim-text))))

;;; The studio's icons: 16 points square, from images/icon/ or images/, NAME.png or (sharper)
;;; NAME@2x.png.

(defvar *icons* (make-hash-table :test 'equal)
  "Each icon read so far, by its name, or :NONE for one there is no file of.")

(defun icon (name)
  "The studio's icon NAME (a string, as \"cursor\"), read once from its file; NIL if there is none."
  (let ((known (gethash name *icons*)))
    (if known
        (and (not (eq known :none)) known)
        (let* ((file (find-if #'probe-file
                              (loop :for folder :in '("images/icon/" "images/")
                                    :for place := (asdf:system-relative-pathname
                                                   "almighty-bolt-studio" folder)
                                    :collect (merge-pathnames (format nil "~a@2x.png" name) place)
                                    :collect (merge-pathnames (format nil "~a.png" name) place))))
               (image (and file (ignore-errors (bolt:load-image file)))))
          (setf (gethash name *icons*) (or image :none))
          image))))

(defparameter +tile-icons+
  '(:button "cursor" :pressable "cursor" :text-field "terminal" :text-area "terminal"
    :combo-box "terminal" :checkbox "grid" :switch "grid" :choice "grid" :dropdown "chevron-down"
    :slider "clock" :progress "clock" :spinner "clock" :list-box "layers" :tree "layers"
    :column "layers" :stack "layers" :row "grid" :grid "grid" :scroll "chevron-down" :view "link")
  "The icon of each kind's catalogue tile, as the prototype gives them; a kind not here, or whose icon
has no file yet, shows the designer's square.")

(defun tile-icon (kind)
  "The image of the catalogue's tile for KIND, or NIL (see GUI-DESIGNER:*TILE-ICON*)."
  (let ((name (getf +tile-icons+ kind)))
    (and name (icon name))))
