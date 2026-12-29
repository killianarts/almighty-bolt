(defpackage #:almighty-bolt/mobile/c-api
  (:use #:cl)
  (:local-nicknames (#:n #:almighty-bolt/mobile/native)
                    (#:mobile #:almighty-bolt/mobile/host)
                    (#:host #:almighty-bolt/host)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:app #:almighty-bolt/app)
                    (#:kept #:almighty-bolt/kept)
                    (#:clock #:almighty-bolt/clock)
                    (#:utf16 #:almighty-bolt/text/utf16)
                    (#:resources #:almighty-bolt/resources)
                    (#:event #:almighty-bolt/event)
                    (#:dl #:almighty-bolt/display-list)
                    (#:metal-shader #:almighty-bolt/render/metal-shader)
                    (#:glsl-shader #:almighty-bolt/render/glsl-shader))
  (:export #:register-app
           #:runtime-init
           #:runtime-shutdown
           #:set-resource-directory
           #:host-create
           #:host-destroy
           #:host-resize
           #:host-insets
           #:host-traits
           #:host-touch
           #:host-key
           #:host-text
           #:host-text-edit
           #:host-composition
           #:host-back
           #:host-lifecycle
           #:host-answer
           #:dev-reload
           #:host-frame
           #:takes-back
           #:msl-source
           #:glsl-source
           #:frame-hash
           #:a11y-sync
           #:a11y-item
           #:a11y-perform))

(in-package #:almighty-bolt/mobile/c-api)

;;; The Lisp side of native/include/bolt_mobile.h: each C function there calls one here, with numbers
;;; and strings, and gets a number back. Nothing may unwind into C, so every one of them reports its
;;; errors and returns as if nothing were so. A handle that names no window is not an error: a display
;;; link can tick once more after the app has ended.

(defvar *native* nil "The shell of the window that is open.")

(defvar *apps* (make-hash-table :test 'equal) "The apps a shell can open, by name.")

(defvar *hosts* (make-hash-table) "The open hosts by their handles.")

(defvar *next-handle* 0)

(defvar *time-source-before* nil "The library's clock before a shell's took its place, while it has.")

(defun restore-clock ()
  (when *time-source-before*
    (setf clock:*time-source* (shiftf *time-source-before* nil))))

(defun register-app (name constructor)
  "Let a shell open the app that CONSTRUCTOR, a function of no arguments, makes, as NAME."
  (setf (gethash name *apps*) constructor))

(defmacro define-entry (name (&rest arguments) failure &body body)
  "A function the C side calls: BODY's value, or FAILURE if BODY has none or signals, which is
reported."
  `(defun ,name ,arguments
     (handler-case (or (progn ,@body) ,failure)
       (serious-condition (condition)
         (format *error-output* "~&almighty-bolt: ~(~a~) failed: ~a~%" ',name condition)
         (finish-output *error-output*)
         ,failure))))

(defmacro with-host ((var handle) &body body)
  `(let ((,var (gethash ,handle *hosts*)))
     (when ,var
       ,@body)))

(define-entry runtime-init (native) 0
  (setf *native* native
        host:*platform* (mobile:make-mobile-platform native))
  (restore-clock)
  (when (n:native-now native)
    (setf *time-source-before* clock:*time-source*
          clock:*time-source* (lambda () (n:native-now native))))
  1)

(define-entry runtime-shutdown () 0
  (loop :for handle :in (loop :for handle :being :the :hash-keys :of *hosts* :collect handle)
        :do (host-destroy handle))
  ;; The shell's clock is asked with what it gave at the start, which may be gone.
  (restore-clock)
  (resources:set-release-resource-directory nil)
  (setf *native* nil
        host:*platform* nil)
  1)

(define-entry set-resource-directory (directory) 0
  (resources:set-release-resource-directory (and (plusp (length directory)) directory))
  1)

(define-entry host-create (name scale) 0
  (let ((constructor (gethash name *apps*)))
    (cond ((null constructor)
           (error "No app is registered as ~s." name))
          ((plusp (hash-table-count *hosts*))
           (error "A window is open already."))
          (t
           (let* ((kept (kept:make-kept-state))
                  (host (mobile:make-mobile-host
                         *native* (kept:with-kept-state (kept)
                                    (app:make-app-instance constructor))
                         :kept-state kept :scale scale))
                  (handle (incf *next-handle*)))
             ;; The constructor is looked up anew, so that one registered again is the one used.
             (setf (host:host-rebuild host)
                   (lambda () (app:make-app-instance (gethash name *apps*))))
             (setf (gethash handle *hosts*) host)
             (host:attach-mobile-host host)
             handle)))))

;;; --- reloading, in a build being worked on ---

(defun load-and-remove (file)
  "Load the source in FILE and delete it, whether or not it loads: it is not to be tried again. A
failure is reported. True if it loaded."
  (unwind-protect
       (handler-case (progn (load file :verbose nil) t)
         (error (condition)
           (format *error-output* "~&almighty-bolt: ~a did not load: ~a~%"
                   (file-namestring file) condition)
           (finish-output *error-output*)
           nil))
    ;; A file that cannot be taken away is no reason to stop.
    (ignore-errors (delete-file file))))

(defun sources-in (directory)
  "The .lisp files of DIRECTORY, a namestring with a slash at its end or not, in their names' order."
  ;; As UIOP:ENSURE-DIRECTORY-PATHNAME would, which a phone's library does not have.
  (let* ((path (pathname directory))
         (folder (if (or (pathname-name path) (pathname-type path))
                     (make-pathname :directory (append (or (pathname-directory path) '(:relative))
                                                       (list (file-namestring path)))
                                    :name nil :type nil :version nil :defaults path)
                     path)))
    (sort (directory (make-pathname :name :wild :type "lisp" :defaults folder))
          #'string< :key #'file-namestring)))

(define-entry dev-reload (directory) -1
  ;; The .lisp files in DIRECTORY, in their names' order, and then the open app made again by the
  ;; new code, with the state its SESSION-LET keeps.
  ;; What is said of it goes with the errors: a shell's standard output may be something else.
  (let* ((*standard-output* *error-output*)
         (loaded (count-if #'load-and-remove (sources-in directory))))
    (when (plusp loaded)
      (loop :for host :being :the :hash-values :of *hosts*
            :do (host:reload-host host (host:host-rebuild host))))
    loaded))

(define-entry host-destroy (handle) 0
  (with-host (host handle)
    (host:mobile-lifecycle-event host :terminate)
    (remhash handle *hosts*)
    1))

(define-entry host-resize (handle width height scale) 0
  (with-host (host handle)
    (mobile:resize host width height scale)
    1))

(defun deliver (host event)
  (host:host-deliver-event host event))

(define-entry host-insets (handle top right bottom left keyboard) 0
  (with-host (host handle)
    (deliver host (event:make-insets-event :timestamp (clock:now-ns) :top (float top 1d0)
                                           :right (float right 1d0) :bottom (float bottom 1d0)
                                           :left (float left 1d0)
                                           :keyboard (float keyboard 1d0)))
    1))

(define-entry host-traits (handle appearance font-scale reduced-motion high-contrast) 0
  (with-host (host handle)
    (deliver host (event:make-trait-event :timestamp (clock:now-ns)
                                          :appearance (if (zerop appearance) :light :dark)
                                          :font-scale (float font-scale 1d0)
                                          :reduced-motion-p (plusp reduced-motion)
                                          :high-contrast-p (plusp high-contrast)))
    1))

(define-entry host-touch (handle kind id x y pointer-kind pressure) 0
  (with-host (host handle)
    (deliver host (event:make-touch-event
                   :timestamp (clock:now-ns)
                   :kind (ecase kind (0 :began) (1 :moved) (2 :ended) (3 :cancelled))
                   :id id :x (float x 1d0) :y (float y 1d0)
                   :pointer-kind (ecase pointer-kind (0 :touch) (1 :mouse) (2 :stylus))
                   :pressure (float pressure 1d0)))
    1))

(define-entry host-key (handle kind key modifiers) 0
  (with-host (host handle)
    (deliver host (event:make-key-event :timestamp (clock:now-ns)
                                        :kind (if (zerop kind) :down :up) :physical-key 0
                                        :logical-key (code-char key) :modifiers modifiers))
    1))

(define-entry host-text (handle string) 0
  (with-host (host handle)
    (deliver host (event:make-text-input-event :timestamp (clock:now-ns) :text string))
    1))

(define-entry host-text-edit (handle revision start end string selection-start selection-end) 0
  (with-host (host handle)
    (deliver host (event:make-edit-event :timestamp (clock:now-ns) :revision revision
                                         :start start :end end :text string
                                         :selection-start selection-start
                                         :selection-end selection-end))
    1))

(define-entry host-composition (handle kind string selection-start selection-length) 0
  (with-host (host handle)
    (let ((from (utf16:lisp-index string selection-start)))
      (deliver host (event:make-composition-event
                     :timestamp (clock:now-ns) :kind (ecase kind (0 :changed) (1 :committed))
                     :text string :selection-start from
                     :selection-length (- (utf16:lisp-index string (+ selection-start selection-length))
                                          from))))
    1))

(define-entry host-back (handle phase progress edge) 0
  (with-host (host handle)
    (deliver host (event:make-back-gesture-event
                   :timestamp (clock:now-ns)
                   :phase (ecase phase (0 :began) (1 :changed) (2 :committed) (3 :cancelled))
                   :progress (float progress 1d0)
                   :edge (if (zerop edge) :left :right)))
    1))

(define-entry host-lifecycle (handle state) 0
  (with-host (host handle)
    (let ((state (ecase state (0 :foreground) (1 :background) (2 :inactive) (3 :memory-warning)
                   (4 :terminate))))
      (host:mobile-lifecycle-event host state)
      (when (eq state :terminate)
        (remhash handle *hosts*))
      1)))

(define-entry host-answer (handle token answer) 0
  (with-host (host handle)
    (mobile:answer-done host token (and (plusp (length answer)) answer))
    1))

(define-entry host-frame (handle timestamp) 0
  (with-host (host handle)
    ;; Within the frame the time is the display's, so that what moves is where it is when it is seen.
    (if (plusp timestamp)
        (clock:with-time-source ((lambda () timestamp))
          (if (mobile:frame host) 1 0))
        (if (mobile:frame host) 1 0))))

(define-entry takes-back (handle) 0
  (with-host (host handle)
    (if (app-instance:context-takes-back-p (host:host-context host)) 1 0)))

(define-entry msl-source () ""
  metal-shader:+shader-source+)

(define-entry glsl-source (stage) ""
  (glsl-shader:shader-source (if (zerop stage) :vertex :fragment) t))

(define-entry frame-hash (handle) 0
  (with-host (host handle)
    (dl:display-list-hash (host:host-display-list host))))

(define-entry a11y-sync (handle) 0
  (with-host (host handle)
    (length (mobile:accessibility-items host))))

(define-entry a11y-item (handle index) nil
  (with-host (host handle)
    (let ((items (mobile:mobile-host-items host)))
      (when (< -1 index (length items))
        (svref items index)))))

(define-entry a11y-perform (handle id action string) 0
  (with-host (host handle)
    (if (mobile:accessibility-perform host id
                                      (ecase action (0 :press) (1 :expand) (2 :collapse) (3 :menu)
                                        (4 :increment) (5 :decrement) (6 :set-text))
                                      string)
        1
        0)))
