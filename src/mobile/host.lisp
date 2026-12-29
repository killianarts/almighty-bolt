(defpackage #:almighty-bolt/mobile/host
  (:use #:cl)
  (:local-nicknames (#:n #:almighty-bolt/mobile/native)
                    (#:text #:almighty-bolt/mobile/text)
                    (#:context #:almighty-bolt/mobile/context)
                    (#:host #:almighty-bolt/host)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:clock #:almighty-bolt/clock)
                    (#:compat #:almighty-bolt/compat)
                    (#:event #:almighty-bolt/event)
                    (#:image #:almighty-bolt/image)
                    (#:dl #:almighty-bolt/display-list)
                    (#:instances #:almighty-bolt/render/instances)
                    (#:ring #:almighty-bolt/ring)
                    (#:kept #:almighty-bolt/kept)
                    (#:reader #:almighty-bolt/screen-reader)
                    (#:utf16 #:almighty-bolt/text/utf16))
  (:export #:mobile-platform
           #:make-mobile-platform
           #:mobile-host
           #:make-mobile-host
           #:mobile-host-native
           #:mobile-host-bridge
           #:mobile-host-items
           #:resize
           #:frame
           #:answer-done
           #:accessibility-items
           #:accessibility-perform))

(in-package #:almighty-bolt/mobile/host)

;;; The host of a phone's one window (src/host.lisp, ATTACH-MOBILE-HOST): a frame is drawn by
;;; handing the shell the instances and the stretches that share a clip, the software keyboard is
;;; told what takes text, and the screen reader what the window shows.

;;; --- the platform ---

(defclass mobile-platform ()
  ((native :initarg :native :reader platform-native)
   (thread :initform (compat:current-thread) :reader platform-thread)
   (lock :initform (compat:make-lock "mobile platform") :reader platform-lock)
   ;; Work for the main thread, to be done before the next frame, newest first.
   (later :initform '() :accessor platform-later))
  (:documentation "A phone's system: it owns the thread and the run loop. Make it on the main thread."))

(defun make-mobile-platform (native)
  "The platform whose files the shell NATIVE reads."
  (make-instance 'mobile-platform :native native))

(defmethod host:ui-thread-p ((platform mobile-platform))
  (eq (compat:current-thread) (platform-thread platform)))

(defun queue (platform thunk)
  (compat:with-lock ((platform-lock platform))
    (push thunk (platform-later platform)))
  (dolist (host (host:open-hosts))
    (host:request-host-frame host)))

(defun run-queued (platform)
  (let ((thunks (compat:with-lock ((platform-lock platform))
                  (shiftf (platform-later platform) '()))))
    (mapc #'funcall (reverse thunks))))

(defmethod host:run-on-ui-thread ((platform mobile-platform) thunk)
  (if (host:ui-thread-p platform)
      (funcall thunk)
      (queue platform thunk)))

(defmethod host:run-on-ui-thread-later ((platform mobile-platform) thunk)
  (queue platform thunk))

(defmethod host:call-on-ui-thread ((platform mobile-platform) thunk)
  (unless (host:ui-thread-p platform)
    (error "A phone's main thread cannot be waited for from another."))
  (funcall thunk))

;; The system reads the files, as it does on a desktop.

(defmethod host:platform-load-image ((platform mobile-platform) path scale)
  (let ((file (probe-file path)))
    (unless file
      (error "There is no image file ~a." path))
    (when scale
      (check-type scale (real (0))))
    (multiple-value-bind (width height pixels)
        (n:native-image-read (platform-native platform) (namestring file))
      (unless width
        (error "The file ~a is not an image that can be read." (namestring file)))
      (image:make-premultiplied-image width height pixels
                                      (float (or scale (image:scale-from-name file)) 1f0)))))

(defmethod host:platform-load-font-file ((platform mobile-platform) path)
  (let ((file (probe-file path)))
    (unless file
      (error "There is no font file ~a." path))
    (or (n:native-font-register (platform-native platform) (namestring file))
        (error "The fonts in ~a could not be loaded." (namestring file)))))

;;; --- the host ---

(defstruct (mobile-host (:include host:host) (:constructor %make-mobile-host))
  (native nil)
  (runs (instances:make-runs))
  (width 0f0 :type single-float)
  (height 0f0 :type single-float)
  (scale 2f0 :type single-float)
  (bridge nil)
  ;; The number the screen reader's next new item gets; whether one is running; the items as last
  ;; asked for, flattened.
  (next-item 0 :type fixnum)
  (assistive nil)
  ;; True once the screen reader's bridge has had something to tell since the shell was last told.
  (changed nil)
  (items #() :type simple-vector)
  ;; What the software keyboard was last told: the traits and the caret's rectangle, or nothing.
  (told-traits nil)
  (told-rect nil)
  (keyboard-shown nil))

(defmethod host:acquire-target ((host mobile-host))
  (values 1 1))

(defmethod host:wait-for-render ((host mobile-host))
  nil)

(defmethod host:last-render-ns ((host mobile-host))
  0)

(defmethod host:request-draw ((host mobile-host))
  (n:native-request-frame (mobile-host-native host))
  t)

(defmethod host:host-keyboard-state ((host mobile-host))
  (values t t t))

(defmethod host:render-frame ((host mobile-host) target drawable width height scale)
  (declare (ignore target drawable))
  (let* ((native (mobile-host-native host))
         (runs (mobile-host-runs host))
         (count (instances:copy-commands runs (host:host-display-list host)
                                         (n:native-instances native) n:+instance-capacity+
                                         width height scale :lift-background t)))
    (n:native-frame-begin native width height scale (instances:runs-clear-color-p runs)
                          (instances:runs-clear-color runs))
    (dotimes (i (instances:runs-count runs))
      (multiple-value-bind (x y w h) (instances:run-scissor runs i)
        (n:native-draw-run native (instances:run-first runs i) (instances:run-length runs i)
                           x y w h (instances:run-backdrop-p runs i))))
    (n:native-frame-end native count)))

;;; --- making one ---

(defun tap (host x y)
  "A finger put down at X, Y and lifted, for a screen reader's press."
  (flet ((finger (kind)
           (host:host-deliver-event
            host (event:make-touch-event :timestamp (clock:now-ns) :kind kind :id -1
                                         :x (float x 1d0) :y (float y 1d0)))))
    (finger :began)
    (finger :ended)))

(defun type-at (host x y text)
  "Put TEXT in place of what the field at X, Y holds: a tap, select all, and the text."
  (flet ((key (logical modifiers)
           (dolist (kind '(:down :up))
             (host:host-deliver-event
              host (event:make-key-event :timestamp (clock:now-ns) :kind kind :physical-key 0
                                         :logical-key logical :modifiers modifiers)))))
    (tap host x y)
    (key #\a event:+modifier-shortcut+)
    (if (plusp (length text))
        (host:host-deliver-event host (event:make-text-input-event :timestamp (clock:now-ns)
                                                                   :text text))
        (key #\Backspace 0))))

(defun make-bridge-for (host)
  (reader:make-bridge
   :target host
   :tree (lambda () (app-instance:accessibility-tree (host:host-app host)))
   :press (lambda (x y) (tap host x y))
   :secondary-press (lambda (x y) (host:secondary-click-at host x y))
   :type-text (lambda (x y text) (type-at host x y text))
   :make-element (lambda (item)
                   (setf (reader:item-handle item) (incf (mobile-host-next-item host))
                         (reader:item-element item) item))
   :assistive (lambda () (mobile-host-assistive host))
   :poster (lambda (&rest arguments)
             (declare (ignore arguments))
             (setf (mobile-host-changed host) t))
   :announcer (lambda (target text)
                (declare (ignore target))
                (n:native-announce (mobile-host-native host) text))))

(defun make-mobile-host (native instance &key kept-state (scale 2))
  "A host for INSTANCE, drawn and served by the shell NATIVE."
  (let* ((context (context:make-mobile-context :width 0f0 :height 0f0 :scale (float scale 1f0)
                                               :native native
                                               :atlases (text:make-atlases scale)))
         (host (%make-mobile-host :app instance
                                  :kept-state kept-state
                                  :context context
                                  :display-list (dl:make-display-list
                                                 :capacity n:+instance-capacity+)
                                  :ring (ring:make-frame-ring :capacity 256)
                                  :native native
                                  :scale (float scale 1f0))))
    ;; Each system's own way of scrolling under a finger.
    (setf (app-instance:context-scroll-physics context) #+android :android #-android :ios)
    (setf (app-instance:context-requester context) (lambda (context)
                                                     (declare (ignore context))
                                                     (host:request-host-frame host))
          (app-instance:context-window context) host
          (host:host-wake host) (lambda () (n:native-request-frame native))
          (mobile-host-bridge host) (make-bridge-for host))
    host))

(defun resize (host width height scale)
  "The window is WIDTH by HEIGHT points at SCALE pixels a point."
  (let ((scale (float scale 1f0))
        (context (host:host-context host)))
    (setf (mobile-host-width host) (float width 1f0)
          (mobile-host-height host) (float height 1f0))
    (unless (= scale (mobile-host-scale host))
      ;; Glyphs drawn for another density are no use, nor what was painted with them.
      (setf (mobile-host-scale host) scale
            (text:atlases-scale (context:mobile-context-atlases context)) scale)
      (app-instance:context-forget-glyphs context)
      (app-instance:forget-painting (host:host-app host)))
    (host:request-host-frame host)))

;;; --- a frame ---

(defun same-rect-p (a b)
  (and a b (every #'= a b)))

(defun tell-keyboard (host)
  "Show the software keyboard if the frame has something that takes text, tell it what, if that has
changed, and hide it if nothing does."
  (let ((context (host:host-context host))
        (native (mobile-host-native host)))
    (cond ((app-instance:context-text-input-p context)
           (let ((traits (or (app-instance:context-input-traits context)
                             (mobile-host-told-traits host)
                             (app-instance:make-input-traits :revision 0)))
                 (rect (app-instance:context-text-input-rect context)))
             (unless (and (mobile-host-keyboard-shown host)
                          (eq traits (mobile-host-told-traits host))
                          (same-rect-p rect (mobile-host-told-rect host)))
               (setf (mobile-host-keyboard-shown host) t
                     (mobile-host-told-traits host) traits
                     (mobile-host-told-rect host) (copy-seq rect))
               (let ((string (app-instance:input-traits-text traits)))
                 (n:native-text-input
                  native t
                  (app-instance:input-traits-keyboard-type traits)
                  (app-instance:input-traits-return-key traits)
                  (app-instance:input-traits-secure-p traits)
                  (app-instance:input-traits-autocorrect-p traits)
                  string
                  (utf16:utf16-index string (app-instance:input-traits-selection-start traits))
                  (utf16:utf16-index string (app-instance:input-traits-selection-end traits))
                  (app-instance:input-traits-revision traits)
                  (aref rect 0) (aref rect 1) (aref rect 2) (aref rect 3))))))
          ((mobile-host-keyboard-shown host)
           (setf (mobile-host-keyboard-shown host) nil
                 (mobile-host-told-traits host) nil)
           (n:native-text-input native nil :default :default nil nil "" 0 0 0 0f0 0f0 0f0 0f0)))))

(defun frame (host)
  "Make and draw a frame of HOST. Returns true if another is wanted."
  (run-queued host:*platform*)
  (let ((again (host:step-mobile-frame host (mobile-host-width host) (mobile-host-height host)
                                       (mobile-host-scale host))))
    (tell-keyboard host)
    (reader:frame-presented (mobile-host-bridge host)
                            (dl:display-list-hash (host:host-display-list host)))
    (when (shiftf (mobile-host-changed host) nil)
      (n:native-accessibility-changed (mobile-host-native host)))
    again))

(defun answer-done (host token answer)
  "The panel of the system's that TOKEN stands for is done: ANSWER, a string, or NIL if the person
cancelled."
  (let* ((answers (context:mobile-context-answers (host:host-context host)))
         (callback (gethash token answers)))
    (when callback
      (remhash token answers)
      (funcall callback answer)
      (host:request-host-frame host))))

;;; --- the screen reader ---

(defun value-string (value)
  (cond ((null value) "")
        ((stringp value) value)
        ((integerp value) (princ-to-string value))
        ((realp value) (format nil "~,2f" value))
        (t (princ-to-string value))))

(defun flags (item)
  (logior (if (reader:item-enabled item) 1 0)
          (if (reader:item-focused item) 2 0)
          (if (reader:item-selected item) 4 0)
          (if (eq (reader:item-expanded item) :expanded) 8 0)
          (if (eq (reader:item-expanded item) :collapsed) 16 0)
          (if (reader:item-live item) 32 0)))

(defun accessibility-items (host)
  "What the window shows, for the screen reader: a vector of vectors (ID PARENT ROLE LABEL VALUE
FLAGS X Y WIDTH HEIGHT IDENTIFIER), parents before what is in them, PARENT 0 for none. A screen
reader that asks is told of changes from then on."
  (let ((bridge (mobile-host-bridge host))
        (found '()))
    (setf (reader:bridge-watched bridge) t
          (mobile-host-assistive host) t)
    (reader:ensure-fresh bridge)
    (labels ((walk (items parent)
               (dolist (item items)
                 (push (vector (reader:item-handle item) parent
                               (string-downcase (reader:item-role item))
                               (value-string (reader:item-label item))
                               (value-string (reader:item-value item))
                               (flags item)
                               (float (reader:item-x item) 1f0) (float (reader:item-y item) 1f0)
                               (float (reader:item-width item) 1f0)
                               (float (reader:item-height item) 1f0)
                               (or (reader:item-identifier item) ""))
                       found)
                 (walk (reader:item-children item) (reader:item-handle item)))))
      (walk (reader:bridge-roots bridge) 0))
    (setf (mobile-host-items host) (coerce (nreverse found) 'simple-vector))))

(defun accessibility-perform (host id action string)
  "Do ACTION to the item ID, as a person's finger would: :PRESS, :EXPAND, :COLLAPSE, :MENU,
:INCREMENT, :DECREMENT or :SET-TEXT (with STRING). True if it was done."
  (let* ((bridge (mobile-host-bridge host))
         (item (progn (reader:ensure-fresh bridge)
                      (find id (reader:all-items bridge) :key #'reader:item-handle))))
    (when item
      (ecase action
        (:press (reader:press-item item))
        (:expand (reader:expand-item item t))
        (:collapse (reader:expand-item item nil))
        (:menu (reader:show-item-menu item))
        (:increment (reader:nudge-item item 1))
        (:decrement (reader:nudge-item item -1))
        (:set-text (reader:type-into-item item string))))))
