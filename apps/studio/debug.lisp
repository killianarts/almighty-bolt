(defpackage #:almighty-bolt-studio/debug
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:theme-designer #:almighty-bolt-theme-designer)
                    (#:studio-theme #:almighty-bolt-studio/theme)
                    (#:chrome #:almighty-bolt-studio/chrome))
  (:export #:events-list
           #:timeline
           #:frame-times
           #:in-frame
           #:state-changes
           #:semantics
           #:accessibility))

(in-package #:almighty-bolt-studio/debug)

;;; Debug's parts, as the prototype draws them, from what the library keeps of the app on the
;;; canvas (APP-PANE-EVENTS, APP-PANE-CHANGES, APP-PANE-FRAMES, SEMANTIC-TREE): the events it was
;;; given and the changes to what it keeps, each with its frame; its last frames' times, one of
;;; which is picked; the state it keeps, as it last changed; what its screen means; and whether a
;;; screen reader can read it and its text is easy to read. Each takes the app (or NIL, before one
;;; runs), and what picks a frame returns the frame's number.

;;; --- the events ---

(defun printed (value)
  "VALUE as the app would write it, briefly."
  (let ((*print-length* 6) (*print-level* 2) (*print-case* :downcase))
    (prin1-to-string value)))

(defun event-words (form)
  "What a replay script's FORM (without its time) is, in a word, and what it says."
  (destructuring-bind (kind &rest options) form
    (case kind
      (:pointer (values (symbol-name (getf options :kind))
                        (format nil "~d,~d" (round (getf options :x)) (round (getf options :y)))))
      (:wheel (values "WHEEL" (format nil "~,1f,~,1f" (getf options :dx) (getf options :dy))))
      (:key (let ((key (getf options :logical-key)))
              (values (if (eq (getf options :kind) :up) "KEY UP" "KEY")
                      (if (characterp key) (prin1-to-string (string key)) (printed key)))))
      (:text (values "TEXT" (prin1-to-string (getf options :text))))
      (:composition (values "IME" (prin1-to-string (getf options :text ""))))
      (t (values (symbol-name kind) "")))))

(defun entries (app &optional frame)
  "The events given to APP and the changes to what it keeps, oldest first, each (frame kind words),
an event before a change of the same frame; only those of FRAME, if it is given."
  (let ((events (loop :for (number form) :in (bolt:app-pane-events app)
                      :collect (multiple-value-bind (kind words) (event-words form)
                                 (list number kind words))))
        (changes (loop :for change :in (bolt:app-pane-changes app)
                       :collect (list (getf change :frame) "STATE"
                                      (format nil "~(~a~) ~a → ~a" (getf change :name)
                                              (printed (getf change :old))
                                              (printed (getf change :new)))))))
    (remove-if-not (lambda (entry) (or (null frame) (eql (first entry) frame)))
                   (stable-sort (append events changes) #'< :key #'first))))

(defparameter +events-shown+ 150
  "How many of the last events and changes the list shows.")

(defun events-list (app picked)
  "The events given to APP and the changes to what it keeps, the last first at the foot, each with
the frame it came in; those of the frame PICKED marked. Returns the frame of the one pressed, or NIL."
  (let ((result nil)
        (entries (entries app)))
    (bolt:column (:cross-align :stretch)
      (chrome:section-header :events-heading "Events" (nth-value 1 (bolt:app-pane-events app)))
      (bolt:column (:id :events-rows :gap 0 :fill t :cross-align :stretch)
        (loop :for (frame kind words) :in (last entries +events-shown+)
              :for i :from 0
              :do (let ((chosen (eql frame picked)))
                    (when (bolt:pressable (:id (list :event-row i) :selected chosen :radius 0
                                           :left 12 :right 12 :top 3 :bottom 3
                                           :color :background :selected-color :text
                                           :name (format nil "~(~a~) ~a, frame ~d" kind words frame))
                            (bolt:row (:id :event-parts :gap 8 :cross-align :center :fill t)
                              (bolt:padding (:id :event-kind-room :width 44)
                                (bolt:label kind :id :event-kind :font chrome:+small+
                                                 :color (if chosen :background :dim-text)))
                              (bolt:label words :id :event-words :flex 1
                                                :color (if chosen :background :text))
                              (bolt:label (princ-to-string frame) :id :event-frame :font chrome:+small+
                                          :color (if chosen :background :dim-text))))
                      (setf result frame)))))
      (bolt:padding (:id :events-note-room :left 12 :right 12 :top 12)
        (bolt:paragraph (if (and app entries)
                            "Every event given to the app on the canvas, as a replay script has it, with the frame it came in, and every change to what it keeps. Pick one to see its frame."
                            "Run an app on the canvas: what it is given, and what it keeps changing, are listed here.")
                        :id :events-note :color :dim-text)))
    result))

;;; --- the frames ---

(defun frame-numbers (app)
  "The frames whose times APP-PANE-FRAMES keeps, oldest first: each (number build layout paint)."
  (let* ((frames (bolt:app-pane-frames app))
         (last (or (bolt:app-pane-frame-number app) 0)))
    (loop :for frame :in frames
          :for number :from (- last (length frames) -1)
          :collect (cons number frame))))

(defun ms (ns)
  (/ ns 1000000.0))

(defun frame-of (app picked)
  "The frame PICKED, or the last, as (number build layout paint); NIL if its times are not kept."
  (let ((frames (frame-numbers app)))
    (if picked (assoc picked frames) (car (last frames)))))

(defun timeline (app picked)
  "APP's last frames, each a bar of its build, layout and paint, as tall as the longest is to the
longest of them all, the PICKED (or the last) in red; a line along them to pick one; and its times,
or that they are no longer kept. Returns the frame picked along the line, or NIL."
  (let* ((frames (frame-numbers app))
         (shown (frame-of app picked))
         (result nil))
    (bolt:column (:id :timeline-part :gap 10 :fill t :cross-align :stretch)
      (if (null frames)
          (bolt:paragraph "No frames yet: run an app on the canvas." :id :timeline-note
                                                                      :color :dim-text)
          (let ((top (max 1 (reduce #'max frames :key (lambda (frame) (reduce #'+ (cdr frame))))))
                (colors (list (bolt:theme-color :text)
                              (bolt:parse-color (studio-theme:tool-color :line-strong))
                              (bolt:theme-color :dim-text)))
                (red (bolt:parse-color (studio-theme:tool-color :danger))))
            (bolt:row (:id :timeline-chart-row :fill t)
              (bolt:canvas 200 80
                           (lambda (list context width height)
                             (declare (ignore context))
                             (let ((step (/ width 120)))
                               (loop :for (number . times) :in frames
                                     :for x :from (- width (* step (length frames))) :by step
                                     :do (let ((y height))
                                           (loop :for ns :in times
                                                 :for color :in colors
                                                 :do (let ((h (* height (/ ns top))))
                                                       (decf y h)
                                                       (bolt:push-rounded-rect
                                                        list x y (max 1 (- step 2)) h 0
                                                        (if (eql number (first shown)) red color))))))))
                           :id :frames-chart :flex 1))
            ;; Along them, the frame picked.
            (multiple-value-bind (value moved)
                ;; At the last kept, when the frame picked is no longer.
                (bolt:slider (if shown (first shown) (first (car (last frames))))
                             (first (first frames)) (first (car (last frames)))
                             :id :frame-picker :width 200 :flex 1 :style :line
                             :tooltip "The frame to look at")
              (when moved
                (setf result (round value))))))
      (bolt:label (chrome:caps (if shown
                                   (destructuring-bind (number build layout paint) shown
                                     (format nil "frame ~d ~a build ~,2f ms ~a layout ~,2f ms ~a paint ~,2f ms"
                                             number chrome:+separator+ (ms build)
                                             chrome:+separator+ (ms layout)
                                             chrome:+separator+ (ms paint)))
                                   (format nil "frame ~d ~a its times are no longer kept"
                                           picked chrome:+separator+)))
                  :id :frames-summary :font chrome:+small+ :color :dim-text))
    result))

(defun measure (id fraction)
  "A line as long as there is room for, drawn over to FRACTION of it, to an upright bar."
  (bolt:canvas 200 16
               (lambda (list context width height)
                 (declare (ignore context))
                 (let ((middle (/ height 2))
                       (to (* width (max 0 (min 1 fraction))))
                       (ink (bolt:theme-color :text)))
                   (bolt:push-rounded-rect list 0 (- middle 0.5) width 1 0
                                           (bolt:parse-color (studio-theme:tool-color :line-strong)))
                   (bolt:push-rounded-rect list 0 (- middle 1) to 2 0 ink)
                   (bolt:push-rounded-rect list (max 0 (- to 1.5)) (- middle 6) 3 12 0 ink)))
               :id id :flex 1))

(defun frame-times (app picked)
  "The frame PICKED's (or the last's) build, layout and paint, each a line as long as the longest
part of any kept frame, drawn over to its time."
  (let ((shown (frame-of app picked))
        (longest (max 1 (reduce #'max (bolt:app-pane-frames app)
                                :key (lambda (frame) (reduce #'max frame)) :initial-value 0))))
    (bolt:column (:id :frame-times :gap 10 :fill t :cross-align :stretch)
      (if (null shown)
          (bolt:paragraph "No frame to show: run an app on the canvas, or pick a frame still kept."
                          :id :frame-times-note :color :dim-text)
          (loop :for part :in '("Build" "Layout" "Paint")
                :for ns :in (cdr shown)
                :do (bolt:row (:id (list :frame-part part) :gap 12 :cross-align :center :fill t)
                      (bolt:padding (:id :frame-part-room :width 70)
                        (bolt:label (chrome:caps part) :id :frame-part-name :font chrome:+small+
                                                       :color :dim-text))
                      (measure :frame-part-line (/ ns longest))
                      (bolt:padding (:id :frame-part-time-room :width 80)
                        (bolt:label (chrome:caps (format nil "~,2f ms" (ms ns)))
                                    :id :frame-part-time :font chrome:+small+))))))))

(defun in-frame (app picked)
  "What was given to APP, and what it kept changed, in the frame PICKED (or the last)."
  (let* ((number (or picked (bolt:app-pane-frame-number app)))
         (entries (and number (entries app number))))
    (bolt:column (:id :in-frame :gap 6 :fill t :cross-align :stretch)
      (chrome:section-header :in-frame-heading (format nil "In frame ~d" (or number 0)))
      (if entries
          (loop :for (nil kind words) :in entries
                :for i :from 0
                :do (bolt:row (:id (list :in-frame-row i) :gap 8 :cross-align :center)
                      (bolt:padding (:id :in-frame-kind-room :width 44)
                        (bolt:label kind :id :in-frame-kind :font chrome:+small+ :color :dim-text))
                      (bolt:label words :id :in-frame-words :font :code)))
          (bolt:paragraph "Nothing was given to the app in this frame, and nothing it keeps changed."
                          :id :in-frame-note :color :dim-text)))))

;;; --- the state, what the screen means, and whether it can be read ---

(defun state-changes (app)
  "Each variable APP keeps, as it last changed (old → new) with the frame, or its value if it has
not changed since it was first seen."
  (let ((variables (bolt:app-pane-variables app))
        (changes (bolt:app-pane-changes app)))
    (bolt:column (:id :state-changes :gap 0 :fill t :cross-align :stretch)
      (chrome:section-header :changes-heading "State" (length variables))
      (if (null variables)
          (bolt:paragraph "The app on the canvas keeps nothing with SESSION-LET."
                          :id :state-changes-note :color :dim-text)
          (dolist (variable variables)
            (let* ((name (getf variable :name))
                   (occurrence (getf variable :occurrence))
                   (change (find-if (lambda (change)
                                      (and (eq (getf change :name) name)
                                           (eql (getf change :occurrence) occurrence)))
                                    changes :from-end t)))
              (chrome:setting-row (list :watch name occurrence)
                                  (format nil "~a~@[ ~d~]" (symbol-name name)
                                          (and (> occurrence 1) occurrence))
                                  (lambda ()
                                    (bolt:label (if change
                                                    (format nil "~a → ~a" (printed (getf change :old))
                                                            (printed (getf change :new)))
                                                    (printed (getf variable :value)))
                                                :id :watch-value :flex 1)
                                    (bolt:label (if change (princ-to-string (getf change :frame)) "")
                                                :id :watch-frame :font chrome:+small+
                                                :color :dim-text)))))))))

(defparameter +role-words+
  '((:window "WIN") (:group "GRP") (:static-text "TXT") (:paragraph "TXT") (:text-field "FLD")
    (:text-area "FLD") (:combo-box "FLD") (:button "BTN") (:checkbox "CHK") (:switch "SWT")
    (:slider "SLD") (:radio-group "OPT") (:list "LST") (:row "ROW") (:tab-group "TAB")
    (:image "IMG") (:progress-bar "BAR") (:scroll-area "SCR") (:menu-button "BTN"))
  "What the semantic tree says of a node's role, in three letters.")

(defun role-word (role)
  (or (second (assoc role +role-words+))
      (string-upcase (subseq (symbol-name role) 0 (min 3 (length (symbol-name role)))))))

(defun node-words (node)
  "What NODE is called: its name, its value after it, or its id."
  (let ((name (getf node :name)) (value (getf node :value)))
    (cond ((and (plusp (length name)) (stringp value) (plusp (length value)))
           (format nil "~a ~s" name value))
          ((plusp (length name)) name)
          ((and (stringp value) (plusp (length value))) (prin1-to-string value))
          ((getf node :id) (printed (getf node :id)))
          (t ""))))

(defun count-nodes (node)
  (if node (1+ (reduce #'+ (getf node :children) :key #'count-nodes)) 0))

(defun semantics (app)
  "What APP's screen means, as a screen reader is told: a tree of its nodes, each its role in three
letters and what it is called."
  (let ((root (bolt:semantic-tree app)))
    (bolt:column (:id :semantics :gap 8 :fill t :cross-align :stretch)
      (chrome:section-header :semantics-heading "Semantic tree" (count-nodes root))
      (if (null root)
          (bolt:paragraph "Run an app on the canvas: what its screen means is shown here."
                          :id :semantics-note :color :dim-text)
          ;; Each item is a node and where it is (the indices down to it), which is its key; the
          ;; root's, with no indices, is not NIL, which is no row selected.
          (bolt:tree (list (cons '(:root) root))
                     :id :semantic-tree
                     :children (lambda (item)
                                 (loop :for child :in (getf (cdr item) :children)
                                       :for i :from 0
                                       :collect (cons (append (car item) (list i)) child)))
                     :key #'car
                     :label (lambda (item) (node-words (cdr item)))
                     :row (lambda (item selected)
                            (declare (ignore selected))
                            (bolt:row (:id :node-parts :gap 8 :cross-align :center)
                              (bolt:label (role-word (getf (cdr item) :role)) :id :node-role
                                          :font chrome:+small+ :color :dim-text)
                              (bolt:label (node-words (cdr item)) :id :node-words))))))))

(defparameter +controls+
  '(:button :text-field :text-area :combo-box :checkbox :switch :slider :radio-group :list
    :tab-group :menu-button)
  "The roles of what a person works, which must each have a name a screen reader says.")

(defun accessibility (app theme)
  "Whether a screen reader can say what each control of APP is, and whether the text of THEME (the
theme APP is drawn in) is easy to read on what it is on: a dot for each, green or amber."
  (let* ((root (bolt:semantic-tree app))
         (unnamed '()))
    (when root
      (labels ((walk (node)
                 (when (and (member (getf node :role) +controls+)
                            (zerop (length (getf node :name))))
                   (push node unnamed))
                 (mapc #'walk (getf node :children))))
        (walk root)))
    (let ((checks
            (when root
              (cons (if unnamed
                        (list :warn (format nil "~d control~:p ~:*~[~;has~:;have~] no name for VoiceOver to read: ~{~a~^, ~}."
                                            (length unnamed)
                                            (mapcar (lambda (node) (printed (getf node :id)))
                                                    (reverse unnamed))))
                        (list :ok "Every control has a name VoiceOver reads."))
                    (let ((low (loop :for (title foreground background need)
                                       :in theme-designer:+readability+
                                     :for ratio = (bolt:contrast-ratio
                                                   (bolt:theme-setting theme foreground)
                                                   (bolt:theme-setting theme background))
                                     :when (< ratio need)
                                       :collect (format nil "~a is ~,1f : 1; ~,1f wanted."
                                                        title ratio need))))
                      (if low
                          (mapcar (lambda (words) (list :warn words)) low)
                          (list (list :ok (format nil "Text is easy to read on what it is on, in ~s."
                                                  (bolt:theme-name theme))))))))))
      (bolt:column (:id :accessibility :gap 10 :fill t :cross-align :stretch)
        (chrome:section-header :access-heading "Accessibility" (length checks))
        (if (null checks)
            (bolt:paragraph "Run an app on the canvas: whether it can be read is said here."
                            :id :accessibility-note :color :dim-text)
            (loop :for (verdict words) :in checks
                  :for i :from 0
                  :do (bolt:row (:id (list :check i) :gap 10 :cross-align :center :fill t)
                        (bolt:panel (:id :verdict :radius 4 :width 8 :height 8
                                     :color (studio-theme:tool-color verdict)))
                        (bolt:paragraph words :id :check-words :flex 1))))))))
