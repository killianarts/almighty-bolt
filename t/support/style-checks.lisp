(defpackage #:almighty-bolt/test-support/style-checks
  (:use #:cl #:lisp-unit2 #:almighty-bolt/test-support/screen)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:core #:almighty-bolt/internals)
                    (#:s #:almighty-bolt/ui/semantics))
  (:export #:check-theme
           #:check-caret
           #:check-scrollbars
           #:check-icons))

(in-package #:almighty-bolt/test-support/style-checks)

;;; What every style and every theme has to do, whatever it looks like: for a design system's tests to call
;;; with each of its themes, and called by the library's own with the design system that they are drawn in.

(defun check-theme (name style)
  "The theme called NAME is drawn in STYLE, is the same when it is written down and read again, and what is
written in it can be read."
  (let ((theme (bolt:find-theme name)))
    (assert-eq style (bolt:theme-style theme) name)
    (assert-true (member style (bolt:style-names)) style)
    (let ((form (bolt:theme-form theme)))
      (assert-eq 'bolt:define-theme (first form) name)
      (let ((again (bolt:find-theme (eval form))))
        (assert-true (same-theme-p theme again) name)
        (assert-equal (bolt:theme-extra theme) (bolt:theme-extra again) name)))
    (loop :for (words ground least) :in '((:text :background 4.5) (:text :panel 4.5) (:dim-text :panel 3.0)
                                          (:button-text :button 4.5) (:button-text :row-selected 4.5)
                                          (:text :field-fill 4.5) (:tooltip-text :tooltip 4.5))
          :for contrast := (bolt:contrast-ratio (bolt:theme-setting theme words)
                                                (bolt:theme-setting theme ground))
          :do (assert-true (>= contrast least) name words ground contrast))))

;;; The caret's blink. It shows for 530 ms and then not for as long.

(defun check-caret (theme)
  "In THEME, the caret of whatever is typed in blinks, and shows while its text changes."
  (dolist (kind '(:field :combo :area))
    (with-clock (clock)
      (let* ((screen (show (make-typing-in kind theme)))
             (context (screen-context screen))
             (hidden nil))
        (labels ((pass (ms)
                   ;; MS later, the frame a window would make then if one was asked for by then.
                   (core:advance-virtual-clock clock (* ms 1000000))
                   (let ((at (core:context-frame-at context)))
                     (when (and at (<= at (core:now-ns)))
                       (draw screen))))
                 (count-drawn () (length (commands-of screen)))
                 (shown-p () (> (count-drawn) hidden)))
          (assert-eq nil (core:context-frame-at context) theme kind)
          (key screen #\Tab)
          (key screen #\Tab)
          ;; Tab to a field selects what is in it, and there is no caret while there is a selection.
          (key screen core:+key-right+)
          (let ((showing (count-drawn)))
            (core:take-frame-request context)
            (pass 500)
            (assert-eql showing (count-drawn) theme kind)
            (pass 31)
            (setf hidden (count-drawn))
            (assert-true (< hidden showing) theme kind)
            (pass 530)
            (assert-eql showing (count-drawn) theme kind))
          ;; It rests between: it asks for a frame then, not for the next one.
          (assert-false (core:take-frame-request context) theme kind)
          (pass 530)
          (assert-false (shown-p) theme kind)
          ;; It shows at once when it moves, and when something is typed, and for the whole time.
          (key screen core:+key-left+)
          (assert-true (shown-p) theme kind)
          (pass 531)
          (assert-false (shown-p) theme kind)
          (type-text screen "b")
          (incf hidden)
          (assert-true (shown-p) theme kind)
          (pass 500)
          (assert-true (shown-p) theme kind)
          (pass 31)
          (assert-false (shown-p) theme kind)
          ;; Without the keyboard, nothing is asked for.
          (key screen #\Tab core:+modifier-shift+)
          (assert-eq nil (core:context-frame-at context) theme kind))))))

(defun thumb-drawn-p (screen theme id)
  "True if the thumb of the bar of ID, a scroll container or a lazy list 140 points tall, is drawn where it
is dragged by: something in the bar has its top there, and is as tall."
  (let* ((height 140f0)
         (content (s:node-property (node-of screen id) :content-height))
         (y (second (box-of screen id))))
    (multiple-value-bind (top bar)
        (bolt:with-theme (theme)
          (bolt:scrollbar-thumb (bolt:find-style (bolt:theme-style (bolt:find-theme theme)))
                                height (/ height content) (/ (offset-of screen id) (- content height)) :scroll))
      (loop :for (nil left up nil tall) :in (commands-of screen)
              :thereis (and (> left 200) (<= (abs (- up y top)) 1) (<= (abs (- tall bar)) 1))))))

(defun check-scrollbars (theme)
  "In THEME, the bar of what scrolls is dragged by its thumb, which is drawn where the pointer takes it, and
stays where it is let go."
  (let ((screen (show-sized (lambda () (make-barred theme)) 400f0 640f0)))
    (dolist (id '(:scroll :lazy))
      (assert-true (thumb-drawn-p screen theme id) theme id)
      ;; Taken by the thumb, at the top (under the arrow of a style that has one), to the bottom.
      (let ((y (drag-in screen id 216 14 300)))
        (assert-eql (- (s:node-property (node-of screen id) :content-height) 140f0)
                    (offset-of screen id) theme id)
        (assert-true (thumb-drawn-p screen theme id) theme id)
        ;; The pointer out of the window (nowhere) does not move it, and back at where it took hold,
        ;; the thumb is where it was.
        (pointer screen :leave 0 0)
        (assert-true (plusp (offset-of screen id)) theme id)
        (pointer screen :move 500 (- y 286) :buttons 1)
        (assert-true (< (abs (offset-of screen id)) 0.01) theme id)
        ;; Let go, it stays.
        (pointer screen :up 500 (- y 286) :button 0)
        (pointer screen :move 216 y)
        (assert-true (< (abs (offset-of screen id)) 0.01) theme id)))
    (let ((y (drag-in screen :list 216 14 300)))
      (pointer screen :up 216 y :button 0)
      (assert-eql 34 (first-shown screen :list) theme)
      ;; A press on the bar is not one on a row.
      (assert-equal "Picked 1" (s:node-name (node-of screen :picked)) theme))))

(defun check-icons (theme &key (plain :text) (own :text))
  "In THEME, an icon tinted :foreground has the color of the words beside it, on the page and on what can be
pressed: PLAIN is the color of the words of a pressable, and OWN of those of one in a pale color of the
app's own, each a color setting or a key of the theme's :EXTRA."
  (let ((screen (show-one (theme :height 400f0)
                  (bolt:column (:gap 10)
                    (bolt:row (:id :page)
                      (bolt:image +square-icon+ :id :icon :tint :foreground) (bolt:label "Go" :id :words))
                    (bolt:pressable (:id :plain :all 6)
                      (bolt:image +square-icon+ :id :icon :tint :foreground) (bolt:label "Go" :id :words))
                    (bolt:pressable (:id :button :all 6 :look :button)
                      (bolt:image +square-icon+ :id :icon :tint :foreground) (bolt:label "Go" :id :words))
                    (bolt:pressable (:id :on :all 6 :selected t)
                      (bolt:image +square-icon+ :id :icon :tint :foreground) (bolt:label "Go" :id :words))
                    (bolt:pressable (:id :own :all 6 :color "#ddeeff")
                      (bolt:image +square-icon+ :id :icon :tint :foreground) (bolt:label "Go" :id :words)))))
        (found (bolt:find-theme theme)))
    (flet ((tint (id) (seventh (first (of-kind core:+command-image-tinted+ (commands-over screen id)))))
           (words (id) (seventh (first (of-kind core:+command-glyph+ (commands-over screen id))))))
      (dolist (id '(:page :plain :button :on :own))
        (assert-true (tint id) theme id)
        (assert-eql (words id) (tint id) theme id))
      (assert-eql (bolt:theme-setting found :text) (tint :page) theme)
      (assert-eql (bolt:theme-color plain found) (tint :plain) theme)
      (assert-eql (bolt:theme-color own found) (tint :own) theme))))
