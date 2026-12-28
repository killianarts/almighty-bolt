(defpackage #:almighty-bolt-studio
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:gui-designer #:almighty-bolt-gui-designer)
                    (#:theme-designer #:almighty-bolt-theme-designer)
                    (#:emacs #:almighty-bolt/emacs)
                    (#:studio-theme #:almighty-bolt-studio/theme)
                    (#:title-bar #:almighty-bolt-studio/title-bar)
                    (#:repl #:almighty-bolt-studio/repl)
                    (#:wire #:almighty-bolt-studio/wire)
                    (#:debug #:almighty-bolt-studio/debug)
                    (#:chrome #:almighty-bolt-studio/chrome))
  (:export #:make-studio
           #:open-studio
           #:+window-size+
           #:*running*
           #:*open-window*))

(in-package #:almighty-bolt-studio)

;;; The studio of the roadmap, begun: the parts of the GUI designer and of the theme designer in one
;;; window, as panes of a dock, which the person arranges. Each designer is made once, its parts
;;; sharing what it holds (the view, the theme being made, the undo of each), which is kept while a
;;; part is hidden, when a pane is moved, and when the code is compiled again. Each designer takes
;;; Command-Z, in each of its panes; the dock gives a shortcut to the pane last pressed in or that
;;; has the keyboard, so it undoes in the designer last used.
;;;
;;; With Emacs connected (emacs/almighty-bolt.el, over Sly), the studio and a buffer are kept in step
;;; through the image: Edit Source in the inspector takes Emacs to a picked widget's clause in its
;;; view, or to the code that drew it, and point on a clause in Emacs selects its widget here.

(defparameter +layout+
  '(:split :horizontal 300 (:tabs :widgets-pane :widgets-pane)
    (:split :horizontal 340 (:tabs :canvas-pane :canvas-pane :preview-pane)
     (:tabs :options-pane :options-pane :theme-pane :inspect-pane)
     :second))
  "How Design's panes are first arranged, as the prototype draws them: the catalogue and the outline
on the left, the canvas (and the theme's preview) in the middle, and the inspector of the selected
widget (and the theme's settings, and the inspector of the app running) on the right, which keep
their widths when the window is made larger or smaller, the middle taking what changes.")

(defparameter +bottom-layout+
  '(:split :horizontal 540 (:tabs :repl-pane :repl-pane :problems-pane :events-pane :agent-log-pane)
    (:tabs :frames-pane :frames-pane) :second)
  "How the bottom panel's panes are first arranged: the REPL, the problems, the events and the agent
as tabs, and the frames of the app on the canvas beside them, on the right.")

(defparameter +debug-bottom-layout+
  '(:tabs :frame-pane :frame-pane :repl-pane :agent-log-pane)
  "How Debug's bottom panel's panes are first arranged: the frame looked at, the REPL and the agent.")

(defparameter +zooms+ '(("50%" 1/2) ("100%" 1) ("200%" 2))
  "The zooms the app is shown at.")

(defvar *running* nil
  "The app running on the studio's canvas, as the last frame drew it, or NIL: for a tool that looks
at it, and a test.")

(defun named-constructor (name)
  "The function that NAME (\"package:function\", as typed) names, if it is one, or NIL."
  (let* ((colon (position #\: name))
         (package (and colon (find-package (string-upcase (subseq name 0 colon)))))
         (symbol (and package
                      (find-symbol (string-upcase (string-left-trim ":" (subseq name colon)))
                                   package))))
    (and symbol (fboundp symbol) symbol)))

(defparameter +mode-layouts+
  `(:design ,+layout+
    :wire (:split :horizontal 300 (:tabs :views-pane :views-pane)
           (:split :horizontal 340
            (:split :horizontal 430 (:tabs :view-code-pane :view-code-pane :canvas-pane)
             (:split :horizontal 190 (:tabs :wires-pane :wires-pane) (:tabs :code-pane :code-pane)))
            (:tabs :wire-pane :wire-pane :options-pane) :second))
    :debug (:split :horizontal 300 (:tabs :events-pane :events-pane)
            (:split :horizontal 360
             (:split :vertical 190 (:tabs :timeline-pane :timeline-pane) (:tabs :canvas-pane :canvas-pane))
             (:tabs :watch-pane :watch-pane :inspect-pane) :second))
    :theme (:split :horizontal 320 (:tabs :seeds-pane :seeds-pane)
            (:split :horizontal 360 (:tabs :preview-pane :preview-pane :canvas-pane)
             (:tabs :derived-pane :derived-pane) :second))
    :agent (:tabs :agent-pane :agent-pane))
  "How each mode's panes are first arranged. Design has every pane; Wire has the views and the
state of the app on the canvas; the view's code (the canvas behind it), its wires, and the code that
wires it, side by side; and the selected wire (the options behind it); Debug the events given to the
app on the canvas, its frames over it, and its state, what its screen means and whether it can be
read (the inspector behind them); and Theme the seeds and the type of the theme being made, its preview (the canvas
behind it), and what is worked out from it, how readable it is and its definition.")

(defvar *open-window* 'bolt:open-window
  "What Run Window calls, as OPEN-WINDOW is called: a test gives one that notes the call.")

(defun milliseconds (ns)
  (/ ns 1000000.0))

(defparameter +frame-budget-ns+ 16666667
  "A frame's time at 60 a second: the chart's height is this, or the longest frame if longer.")

(defun frames-chart (frames)
  "The times of FRAMES (APP-PANE-FRAMES's: each a build, a layout and a paint, in nanoseconds), each
a bar of three parts, the latest on the right, and the last in words."
  (if (null frames)
      (bolt:paragraph "No frames yet: run an app on the canvas." :id :frames-summary
                                                                 :color :dim-text)
      (let ((top (max +frame-budget-ns+ (reduce #'max frames :key (lambda (f) (reduce #'+ f))))))
        (bolt:canvas 360 64
                     (lambda (list context width height)
                       (declare (ignore context))
                       (let ((colors (list (bolt:theme-color :accent) (bolt:theme-color :ring)
                                           (bolt:theme-color :dim-text)))
                             (step (/ width 120)))
                         (loop :for frame :in frames
                               :for x :from (- width (* step (length frames))) :by step
                               :do (let ((y height))
                                     (loop :for ns :in frame
                                           :for color :in colors
                                           :do (let ((h (* height (/ ns top))))
                                                 (decf y h)
                                                 (bolt:push-rounded-rect list x y (max 1 (- step 1))
                                                                         h 0 color)))))))
                     :id :frames-chart)
        (destructuring-bind (build layout paint) (car (last frames))
          (bolt:label (format nil "~d frame~:p · last: build ~,2f ms, layout ~,2f ms, paint ~,2f ms"
                              (length frames) (milliseconds build) (milliseconds layout)
                              (milliseconds paint))
                      :id :frames-summary :font :code)))))

(defun make-studio ()
  (multiple-value-bind (toolbar widgets canvas options view-keys open-view about save select rename
                        package-field stage-size)
      (gui-designer:designer-parts)
    (let ((theme-parts (theme-designer:designer-parts)))
      (let ((repl (repl:make-repl)))
        (bolt:session-let ((mode :design)
                         ;; Each mode's arrangement of its panes, kept while another mode is shown.
                         (layouts (copy-list +mode-layouts+))
                         ;; The app to run on the canvas, by the name of the function that makes
                         ;; it, its zoom, and whether a press there picks a widget (:design) or is
                         ;; the app's (:run).
                         (app-name "")
                         (zoom 1)
                         (canvas-mode :design)
                         ;; Whether the app runs on the canvas (:live) or the view is drawn alone
                         ;; (:sample), and the appearance it is drawn in (NIL: the window's).
                         (data :live)
                         (look nil)
                         ;; Whether the canvas's backdrop shows its grid, and true for the frame
                         ;; after + is pressed: the catalogue's search takes the keyboard.
                         (grid t)
                         (find-widget nil)
                         ;; True for the frame after Edit in the View: the canvas and the options
                         ;; are brought to the front.
                         (to-canvas nil)
                         ;; What is typed in Wire's State for each variable, until Return enters it.
                         (state-drafts (make-hash-table :test 'equal))
                         ;; What Wire's code panes keep: where each one's caret was, and the code's
                         ;; file as last read.
                         (code-memory (make-hash-table :test 'equal))
                         ;; The bottom panel: how tall it is, and how its panes are arranged.
                         (bottom-size 200)
                         (bottom-layout +bottom-layout+)
                         (debug-bottom-layout +debug-bottom-layout+)
                         ;; The frame of the app on the canvas that Debug looks at, or NIL: its last.
                         (debug-frame nil)
                         ;; What each pane's header says, which its tab draws before the pane.
                         (header-counts (make-hash-table))
                         ;; Whether the package in the title bar is a field being typed in (:focus
                         ;; on the frame it becomes one, to give it the keyboard).
                         (editing-package nil))
          (lambda ()
            ;; Point in Emacs on a view's widget: that view, live, with it selected.
            (multiple-value-bind (name id) (emacs:take-selection)
              (when name
                (funcall open-view name id)
                (setf to-canvas t)))
            (let ((constructor (named-constructor app-name))
                  (facts (funcall about))
                  ;; The designer's headings as the studio's sections.
                  (gui-designer:*heading* 'chrome:section-header)
                  ;; And the catalogue's tiles with the studio's icons.
                  (gui-designer:*tile-icon* 'chrome:tile-icon)
                  ;; The theme designer's headings, rows, small words and dots as the studio's.
                  (theme-designer:*heading* 'chrome:section-header)
                  (theme-designer:*row* 'chrome:setting-row)
                  (theme-designer:*small-font* chrome:+small+)
                  (theme-designer:*code-font* '(:code :size 11.5))
                  (theme-designer:*verdict-color* 'studio-theme:tool-color))
              (labels ((widgets-pane ()
                         ;; The catalogue, which scrolls, over the outline.
                         (bolt:column (:id :widgets-part :flex 1 :cross-align :stretch)
                           (funcall widgets :scroll t :find (shiftf find-widget nil)))
                         (funcall view-keys))
                       ;; The app being made, running on the canvas with its own data, or the view
                       ;; drawn alone (its sample data); in the theme the bar picks, or the window's,
                       ;; not the studio's.
                       (canvas-pane ()
                         ;; On the studio's backdrop, a grid of marks; the app's window in its
                         ;; own theme, in the middle, and what the canvas is under it.
                         (bolt:stack (:id :canvas-part :flex 1)
                           (chrome:backdrop :canvas-backdrop :grid grid)
                           (setf *running*
                                 (bolt:with-theme ((or look (bolt:appearance)))
                                   ;; The selection marked in the window's text colour, its tag
                                   ;; in the studio's small capitals.
                                   (let ((gui-designer:*window-lights* :rings)
                                         (bolt:*mark-color* :text)
                                         (bolt:*tag-font* chrome:+small+))
                                     (funcall canvas :app (and (eq data :live) constructor)
                                                     :zoom zoom :mode canvas-mode :appearance look
                                                     :sizes nil :title #'window-title
                                                     :back nil :top 64
                                                     :shadow studio-theme:+popover-shadow+
                                                     :caption #'canvas-caption)))))
                         (funcall view-keys))
                       ;; Under the window, in the studio's theme again: what the canvas is.
                       (canvas-caption (width)
                         (bolt:with-theme ((studio-theme:studio-theme))
                           (bolt:padding (:id :canvas-caption :top 12 :max-width width)
                             (bolt:paragraph (chrome:caps "Drawn by the library, live: what you see is what the app draws. Drop a widget to insert it; ⌘-click to try it.")
                                             :id :canvas-caption-words :font chrome:+small+
                                             :color :dim-text))))
                       ;; What the window bar over the canvas says: the app run there, by the
                       ;; function that makes it (typed there), and the view.
                       (window-title ()
                         (bolt:row (:id :window-words :gap 8 :cross-align :center)
                           (multiple-value-bind (text edited)
                               (bolt:text-field app-name :id :app-name :width 200 :plain t
                                                         :font chrome:+small+
                                                         :placeholder "package:make-app"
                                                         :tooltip "The app to run: the function that makes it"
                                                         :invalid (and (plusp (length app-name))
                                                                       (null constructor)))
                             (when edited (setf app-name text)))
                           (bolt:label chrome:+separator+ :id :window-separator :font chrome:+small+
                                                          :color :dim-text)
                           (bolt:label (chrome:caps (getf facts :name)) :id :window-view
                                                                         :font chrome:+small+
                                                                         :color :dim-text)))
                       ;; The canvas's bar, in its header after its tabs: how the app is shown, each
                       ;; word a setting (the window's size, the zoom, the theme it is drawn in, and
                       ;; whether it runs with its own data or the view is drawn alone with its
                       ;; sample's); and whether a press picks a widget (Design, where Command-press
                       ;; tries it) or is the app's (Run).
                       (canvas-bar ()
                         (flet ((setting (id options values value &optional tooltip)
                                  (multiple-value-bind (index changed)
                                      (bolt:dropdown options (or (position value values) 0)
                                                     :id id :style :plain :font chrome:+small+
                                                     :tooltip tooltip)
                                    (if changed (nth index values) value)))
                                (separator (i)
                                  (bolt:label chrome:+separator+ :id (list :canvas-separator i)
                                                                 :font chrome:+small+ :color :dim-text))
                                (word (id text)
                                  (bolt:label text :id id :font chrome:+small+ :color :dim-text)))
                           (bolt:padding (:id :canvas-bar :left 8 :right 14 :flex 1)
                             (bolt:row (:id :canvas-bar-row :gap 8 :cross-align :center :fill t)
                               ;; The tools and the settings take the room Design and Run leave, and
                               ;; are cut off where it ends (a narrow pane): the settings first.
                               (bolt:row (:id :canvas-cut :gap 8 :cross-align :center :flex 1
                                           :max-width 4000)
                                 ;; The tools: pick a widget (Design), find one to add, the backdrop's
                                 ;; grid, the app's own data, and run it (Run).
                                 (bolt:row (:id :canvas-tools :gap 4 :cross-align :center)
                                   (when (chrome:tool :pick-tool "cursor" "Pick a widget"
                                                      (eq canvas-mode :design))
                                     (setf canvas-mode :design))
                                   (when (chrome:tool :add-tool "plus" "Find a widget to add" :none)
                                     (setf find-widget t))
                                   (when (chrome:tool :grid-tool "grid" "Show the grid" grid
                                                      :lit nil)
                                     (setf grid (not grid)))
                                   (when (chrome:tool :data-tool "eye" "Show the app's own data"
                                                      (eq data :live) :lit nil)
                                     (setf data (if (eq data :live) :sample :live)))
                                   (when (chrome:tool :run-tool "play" "Run the app"
                                                      (eq canvas-mode :run))
                                     (setf canvas-mode :run)))
                                 ;; The settings, in the middle of the room the tools leave.
                                 (bolt:row (:id :canvas-settings :gap 8 :cross-align :center :flex 1
                                            :max-width 2000 :main-align :center)
                                   (word :canvas-window "WINDOW")
                                   (funcall stage-size :font chrome:+small+ :plain t)
                                   (separator 1)
                                   (setf zoom (setting :zoom (mapcar #'first +zooms+)
                                                       (mapcar #'second +zooms+) zoom
                                                       "The zoom the app is shown at"))
                                   (separator 2)
                                   (word :canvas-theme-word "THEME")
                                   (setf look (setting :canvas-theme '(":SYSTEM" ":LIGHT" ":DARK" ":AQUA" ":SYSTEM-6" ":GENERA"
                                                                       ":ALMIGHTY" ":ALMIGHTY-LISP" ":ALMIGHTY-DARK" ":STUDIO" ":STUDIO-PAPER")
                                                       '(nil :light :dark :aqua :system-6 :genera
                                                         :almighty :almighty-lisp :almighty-dark :studio :studio-paper) look
                                                       "The theme the app is drawn in"))
                                   (separator 3)
                                   (setf data (setting :canvas-data '("LIVE DATA" "SAMPLE DATA")
                                                       '(:live :sample) data
                                                       "The app running with its own data, or the view drawn alone with its sample's"))))
                               (multiple-value-bind (index changed)
                                   (bolt:tabs '("DESIGN" "RUN") (if (eq canvas-mode :run) 1 0)
                                              :id :canvas-mode :font chrome:+small+ :rule nil)
                                 (when changed
                                   (setf canvas-mode (if (= index 1) :run :design))))))))
                       ;; What follows a group's tabs: the canvas's bar, or a header's line.
                       (pane-bar (key)
                         (if (eq key :canvas-pane)
                             #'canvas-bar
                             (chrome:header-bar key)))
                       ;; Wire's left: the views, each with how many of its widgets are wired, to
                       ;; open one; and the state of the app on the canvas, live, to edit and pin.
                       (views-pane ()
                         ;; The views' rows from edge to edge, as the prototype's; the state inset.
                         (bolt:scroll (:id :views-scroll :flex 1)
                           (bolt:padding (:id :views-part :top 4 :bottom 12)
                             (bolt:column (:id :views-column :gap 16 :fill t :cross-align :stretch)
                               (let ((name (wire:views-list (getf facts :views) (getf facts :live))))
                                 (when name
                                   (funcall open-view name)))
                               (bolt:padding (:id :state-part :left 12 :right 12)
                                 (wire:state-list *running* state-drafts))))))
                       ;; The view as its file is written, and the code that wires it from its
                       ;; file; a press on a widget's line selects it.
                       (view-code-pane ()
                         (let ((id (wire:view-code facts code-memory)))
                           (when id (funcall select id)))
                         (funcall view-keys))
                       (code-pane ()
                         (let ((id (wire:wiring-code facts code-memory)))
                           (when id (funcall select id)))
                         (funcall view-keys))
                       ;; Each id of the view and what wires it, and the selected one's wiring.
                       ;; On the panel's grey, between the two codes.
                       (wires-pane ()
                         (bolt:panel (:id :wires-back :color (studio-theme:tool-color :raised)
                                      :radius 0 :flex 1)
                           (bolt:scroll (:id :wires-scroll :flex 1)
                             (bolt:padding (:id :wires-part :top 12 :bottom 12)
                               (let ((id (multiple-value-call #'wire:wires-list facts
                                           (wire:view-clauses facts code-memory))))
                                 (when id (funcall select id))))))
                         (funcall view-keys))
                       (wire-pane ()
                         (bolt:scroll (:id :wire-scroll :flex 1)
                           (bolt:padding (:id :wire-part :all 12)
                             (multiple-value-bind (clauses package) (wire:view-clauses facts code-memory)
                               (let ((action (wire:wire-detail facts clauses package *running*
                                                               (gethash :wire-note code-memory)
                                                               code-memory)))
                                 (when action
                                   (setf (gethash :wire-note code-memory)
                                         (if (eq action :go)
                                             (nth-value 1 (emacs:show-wiring (getf facts :live)
                                                                             (getf facts :selected)))
                                             (wire:edit-code action facts code-memory rename))))))))
                         (funcall view-keys))
                       (options-pane ()
                         (bolt:stack (:id :options-part :flex 1) (funcall options))
                         (funcall view-keys))
                       (theme-part (key &rest arguments)
                         (apply (getf theme-parts key) arguments))
                       (theme-pane ()
                         (bolt:stack (:id :theme-part :flex 1)
                           (let ((chrome:*every-heading* t))
                             (theme-part :settings)))
                         (theme-part :keys))
                       (preview-pane ()
                         (bolt:column (:id :preview-part :flex 1 :fill t :cross-align :stretch)
                           (theme-part :preview))
                         (theme-part :keys))
                       ;; Theme's left: the seeds, and the type and size.
                       (seeds-pane ()
                         (bolt:scroll (:id :seeds-scroll :flex 1)
                           (bolt:padding (:id :seeds-room :left 24 :right 24 :top 20 :bottom 24)
                             (bolt:column (:id :seeds-column :gap 36 :fill t :cross-align :stretch)
                               (theme-part :seeds)
                               (theme-part :type))))
                         (theme-part :keys))
                       ;; Theme's right: what is worked out (which scrolls), how readable it is,
                       ;; and the theme written down.
                       (derived-pane ()
                         (bolt:column (:id :derived-part :flex 1 :fill t :cross-align :stretch)
                           (bolt:scroll (:id :worked-out-scroll :flex 1)
                             (bolt:padding (:id :worked-out-room :left 20 :right 20 :top 4 :bottom 12)
                               (theme-part :worked-out)))
                           (bolt:padding (:id :derived-room :left 20 :right 20 :top 12 :bottom 20)
                             (bolt:column (:id :derived-column :gap 24 :fill t :cross-align :stretch)
                               (theme-part :readability)
                               (theme-part :definition))))
                         (theme-part :keys))
                       ;; Under Theme's panes, in place of the bottom panel: the themes there are,
                       ;; to start from one, and Undo and Redo.
                       (themes-bar ()
                         (bolt:panel (:id :themes-bar :color :background :radius 0 :left 16 :right 16
                                      :height 56)
                           (theme-part :themes :hide (lambda (name)
                                                       (member name '(:studio-light :studio-dark))))))
                       ;; Debug's: the events given to the app on the canvas, its frames, the frame
                       ;; picked in either, and its state, what it means and whether it can be read.
                       (pick-frame (frame)
                         ;; FRAME looked at; picked again, the last again.
                         (when frame
                           (setf debug-frame (if (eql frame debug-frame) nil frame))))
                       (events-pane ()
                         ;; At its foot, the last, as it comes, unless scrolled back.
                         (bolt:scroll (:id :events-scroll :flex 1 :follow t)
                           (bolt:padding (:id :events-part :top 4 :bottom 12)
                             (pick-frame (debug:events-list *running* debug-frame)))))
                       (timeline-pane ()
                         ;; Along the frames, the one at the line (not a pick taken back, as a
                         ;; press on an event picked again is: a drag gives one frame many times).
                         (bolt:padding (:id :timeline-room :left 16 :right 16 :top 12 :bottom 12 :flex 1)
                           (let ((frame (debug:timeline *running* debug-frame)))
                             (when frame
                               (setf debug-frame frame)))))
                       (watch-pane ()
                         (bolt:scroll (:id :watch-scroll :flex 1)
                           (bolt:padding (:id :watch-part :left 20 :right 20 :top 4 :bottom 20)
                             (bolt:column (:id :watch-column :gap 28 :fill t :cross-align :stretch)
                               (debug:state-changes *running*)
                               (debug:semantics *running*)
                               (debug:accessibility *running*
                                                    (bolt:find-theme (or look (bolt:appearance))))))))
                       (frame-pane ()
                         (bolt:padding (:id :frame-part :all 16 :flex 1)
                           (bolt:row (:id :frame-row :gap 32 :fill t)
                             (bolt:column (:id :frame-times-side :flex 1 :fill t :cross-align :stretch)
                               (debug:frame-times *running* debug-frame))
                             (bolt:panel (:id :frame-side-line :color (studio-theme:tool-color :line)
                                          :radius 0 :width 1))
                             (bolt:column (:id :in-frame-side :width 420 :fill t :cross-align :stretch)
                               (bolt:scroll (:id :in-frame-scroll :flex 1)
                                 (debug:in-frame *running* debug-frame))))))
                       (agent-log-pane ()
                         (bolt:padding (:id :agent-log-part :all 12)
                           (bolt:column (:gap 8 :fill t :cross-align :stretch)
                             (chrome:section-header :agent-heading "Agent")
                             (bolt:paragraph "The agent is not built yet."
                                             :id :agent-log-note :color :dim-text))))
                       ;; Under Debug's panes: the frame looked at, the REPL and the agent.
                       (debug-bottom ()
                         (setf debug-bottom-layout
                               (bolt:dock (:id :debug-bottom-panes :layout debug-bottom-layout :flex 1
                                           :tab #'chrome:underline-tab)
                                 (:frame-pane (format nil "Frame ~d"
                                                      (or debug-frame
                                                          (bolt:app-pane-frame-number *running*)
                                                          0))
                                              (frame-pane))
                                 (:repl-pane "REPL" (repl-pane))
                                 (:agent-log-pane "Agent" (agent-log-pane)))))
                       ;; The inspector of the app running.
                       (inspect-pane ()
                         (bolt:inspector-pane *running* :id :inspecting
                                              ;; A widget a view drew, opened in the designer, live.
                                              :edit-view (lambda (name widget)
                                                           (funcall open-view name widget)
                                                           (setf to-canvas t))
                                              ;; In Emacs: the view's clause, the wiring, or the
                                              ;; app's code (its constructor) for a widget no view
                                              ;; drew.
                                              :edit-source
                                              (lambda (what facts)
                                                (nth-value
                                                 1 (ecase what
                                                     (:view (emacs:show-view (getf facts :view)
                                                                             (getf facts :view-widget)))
                                                     (:wiring (emacs:show-wiring
                                                               (getf facts :view)
                                                               (getf facts :view-widget)))
                                                     (:code (emacs:show-code
                                                             (named-constructor app-name)
                                                             (getf facts :id))))))))
                       (agent-pane ()
                         (bolt:padding (:id :agent-part :all 24)
                           (bolt:paragraph "The agent mode is not built yet: a change asked for in words, made through the machine interface, and proposed as a change to the view and the code."
                                           :id :agent-note :color :dim-text)))
                       ;; The mode's panes, in its own dock, whose arrangement is kept.
                       (mode-panes ()
                         (setf (getf layouts mode)
                               (ecase mode
                                 (:design
                                  (bolt:dock (:id :panes :layout (getf layouts :design) :flex 1 :min 220
                                              :tab #'chrome:header-tab :bar #'pane-bar)
                                    (:widgets-pane "Catalogue" (chrome:pane-rule) (widgets-pane))
                                    (:canvas-pane "Canvas" (chrome:pane-rule) (canvas-pane))
                                    (:preview-pane "Preview" (chrome:pane-rule) (preview-pane))
                                    (:options-pane "Inspector" (chrome:pane-rule) (options-pane))
                                    (:theme-pane "Theme" (chrome:pane-rule) (theme-pane))
                                    (:inspect-pane "App" (chrome:pane-rule) (inspect-pane))))
                                 (:wire
                                  (bolt:dock (:id :wire-panes :layout (getf layouts :wire) :flex 1
                                              :min 220 :tab #'chrome:header-tab :bar #'pane-bar)
                                    (:views-pane "Views" (chrome:pane-rule) (views-pane))
                                    (:view-code-pane "View" (chrome:pane-rule) (view-code-pane))
                                    (:code-pane "Code" (chrome:pane-rule) (code-pane))
                                    (:wires-pane "Wires" (chrome:pane-rule) (wires-pane))
                                    (:wire-pane "Wire" (chrome:pane-rule) (wire-pane))
                                    (:canvas-pane "Canvas" (chrome:pane-rule) (canvas-pane))
                                    (:options-pane "Inspector" (chrome:pane-rule) (options-pane))))
                                 (:debug
                                  (bolt:dock (:id :debug-panes :layout (getf layouts :debug) :flex 1
                                              :min 160 :tab #'chrome:header-tab :bar #'pane-bar)
                                    (:events-pane "Events" (chrome:pane-rule) (events-pane))
                                    (:timeline-pane "Timeline" (chrome:pane-rule) (timeline-pane))
                                    (:canvas-pane "Canvas" (chrome:pane-rule) (canvas-pane))
                                    (:watch-pane "State" (chrome:pane-rule) (watch-pane))
                                    (:inspect-pane "App" (chrome:pane-rule) (inspect-pane))))
                                 (:theme
                                  (bolt:dock (:id :theme-panes :layout (getf layouts :theme) :flex 1
                                              :min 220 :tab #'chrome:header-tab :bar #'pane-bar)
                                    (:seeds-pane "Seeds" (chrome:pane-rule) (seeds-pane))
                                    (:preview-pane "Preview" (chrome:pane-rule) (preview-pane))
                                    (:derived-pane "Worked out" (chrome:pane-rule) (derived-pane))
                                    (:canvas-pane "Canvas" (chrome:pane-rule) (canvas-pane))))
                                 (:agent
                                  (bolt:dock (:id :agent-panes :layout (getf layouts :agent) :flex 1
                                              :tab #'chrome:header-tab :bar #'pane-bar)
                                    (:agent-pane "Agent" (chrome:pane-rule) (agent-pane)))))))
                       ;; Under the panes: the REPL, the problems, the frames, the events and the
                       ;; agent, in a dock of their own, in every mode.
                       (bottom-panel (facts)
                         (progn
                           (setf bottom-layout
                                 (bolt:dock (:id :bottom-panes :layout bottom-layout :flex 1
                                             :tab #'chrome:underline-tab
                                             ;; The frames' header goes on with its legend.
                                             :bar (lambda (key)
                                                    (and (eq key :frames-pane)
                                                         (chrome:header-bar key))))
                                   (:repl-pane "REPL" (repl-pane))
                                   (:problems-pane (format nil "Problems · ~d" (wire:problem-count facts))
                                                   (bolt:scroll (:id :problems-scroll :flex 1)
                                                     (bolt:padding (:id :problems-part :all 12)
                                                       (wire:problems-list facts))))
                                   (:frames-pane "Frames"
                                                 (bolt:padding (:id :frames-part :all 12)
                                                   (bolt:column (:gap 8 :fill t :cross-align :stretch)
                                                     (chrome:section-header :frames-heading "Frames"
                                                                            "BUILD ■ LAYOUT ■ PAINT")
                                                     (frames-chart (bolt:app-pane-frames *running*)))))
                                   (:events-pane "Events" (events-pane))
                                   (:agent-log-pane "Agent" (agent-log-pane))))))
                       ;; In the package of the app being run, or else the view's.
                       (repl-pane ()
                         (bolt:panel (:id :repl-part :all 12 :radius 0 :color :background :flex 1)
                           (funcall repl (let ((colon (position #\: app-name)))
                                           (if (and colon constructor)
                                               (subseq app-name 0 colon)
                                               (getf facts :package))))))
                       ;; What the status bar says: what was last done, where the view is saved, how
                       ;; many of its widgets are wired, the problems, and the steps Undo can take.
                       (status-parts (facts)
                         (let ((status (getf facts :status))
                               (file (getf facts :file)))
                           (list (if (plusp (length status)) status "Ready")
                                 (if file (format nil "Saved ~a" (file-namestring file)) "Not saved")
                                 (format nil "~d wire~:p" (getf facts :wires))
                                 (format nil "~d problem~:p" (wire:problem-count facts))
                                 (format nil "Undo ~d" (getf facts :undo))))))

                ;; The studio in its own theme, light or dark as the system is; what it designs, in
                ;; the window's own (see the canvas).
                (bolt:with-theme ((studio-theme:studio-theme))
                 (let ((chrome:*header-counts* header-counts))
                  (bolt:column (:id :studio :fill t :cross-align :stretch)
                    (multiple-value-bind (now save-pressed run-pressed)
                        (title-bar:title-bar
                         mode facts app-name (and constructor t)
                         ;; The package the view is saved in, pressed to type another; Return
                         ;; or Escape, back to its word.
                         (lambda (word)
                           (cond (editing-package
                                  (let ((submitted (funcall package-field
                                                            :font chrome:+small+ :width 200
                                                            :plain t
                                                            :focus (eq editing-package :focus))))
                                    (setf editing-package
                                          (if (or submitted (bolt:shortcut #\Escape)) nil t))))
                                 ((bolt:pressable (:id :package-word :radius 2 :color :background
                                                   :tooltip "The package the view is saved in: press to change it")
                                    (bolt:label (chrome:caps word) :id :package-words
                                                                   :font chrome:+small+ :color :dim-text))
                                  (setf editing-package :focus)))))
                      (setf mode now)
                      (when save-pressed
                        (funcall save))
                      (when (and run-pressed constructor)
                        (funcall *open-window* constructor :title app-name
                                                           :width (getf facts :width)
                                                           :height (getf facts :height))))
                    ;; Not the designer's bar, whose commands are the File menu, Edit > Delete, Undo
                    ;; and Redo by their keys, and the package in the title bar; but what else it
                    ;; does, in every mode: it takes up a view typed in Emacs, has the File menu,
                    ;; and draws the dialogs Save and Open View ask with.
                    (funcall toolbar :shown nil :save-button nil)
                    ;; Each part in a container of its own, so that ids of the two designers do not
                    ;; meet; a stack, which gives what is in it the room it has (a column would give
                    ;; a child with no flex as much height as it likes, and a part's own flex would
                    ;; then have nothing to share). A designer's keys come after its part, so that a
                    ;; text field with the keyboard undoes its own typing first.
                    ;; The rail beside the mode's panes, over the bottom panel, which is as wide
                    ;; as the window, as the prototype draws them; and the status bar.
                    ;; In Theme, the bar of themes in place of the bottom panel.
                    (flet ((body ()
                             (bolt:row (:id :studio-body :flex 1 :fill t :cross-align :stretch)
                               (chrome:rail mode facts
                                            :theme (bolt:theme-name (theme-part :theme))
                                            :frame (or debug-frame
                                                       (bolt:app-pane-frame-number *running*)))
                               (bolt:panel (:id :rail-line :color (studio-theme:tool-color :line)
                                            :radius 0 :width 1))
                               (mode-panes))))
                      (if (eq mode :theme)
                          (bolt:column (:id :theme-body :flex 1 :fill t :cross-align :stretch)
                            (body)
                            (bolt:panel (:id :themes-line :color (studio-theme:tool-color :line)
                                         :radius 0 :height 1))
                            (themes-bar))
                          (setf bottom-size
                                (bolt:split (:id :bottom-split :direction :vertical :size bottom-size
                                             :keep :second :min 120 :flex 1)
                                            (body)
                                            (if (eq mode :debug)
                                                (debug-bottom)
                                                (bottom-panel facts))))))
                    (bolt:panel (:id :status-line :color (studio-theme:tool-color :line) :radius 0 :height 1))
                    (chrome:status-bar (status-parts facts))
                    ;; The view to edit in front, in Design, on the canvas with the app it is in.
                    (when to-canvas
                      (setf to-canvas nil
                            mode :design
                            (getf layouts :design) (bolt:show-pane (bolt:show-pane (getf layouts :design)
                                                                                   :canvas-pane)
                                                                   :options-pane))))))))))))))

(defparameter +window-size+ '(1728 1117)
  "The width and height, in points, of the window the studio opens in: the prototype's, which has room
for the whole of the canvas's bar. (A screen smaller than it has the window made to fit.)")

(defun open-studio ()
  "Open the studio in a window, from the REPL."
  (destructuring-bind (width height) +window-size+
    (bolt:open-app 'make-studio :title "almighty-bolt studio" :width width :height height)))
