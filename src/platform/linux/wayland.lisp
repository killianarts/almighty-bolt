(defpackage #:almighty-bolt/platform/linux/wayland
  (:use #:cl)
  (:export #:connection
           #:connect
           #:disconnect
           #:connection-display
           #:connection-fd
           #:connection-error
           #:connection-globals
           #:roundtrip
           #:flush
           #:dispatch-pending
           #:prepare-read
           #:read-events
           #:cancel-read
           #:define-interface
           #:interface
           #:proxy
           #:proxy-p
           #:proxy-pointer
           #:proxy-interface-name
           #:proxy-version
           #:listen-to
           #:request
           #:request-new
           #:destroy
           #:bind
           #:global-version
           #:find-proxy
           #:array-values))

(in-package #:almighty-bolt/platform/linux/wayland)

;;; The Wayland protocol, spoken through libwayland-client without wayland-scanner or any compiled C:
;;; the tables that describe an interface (a struct wl_interface of struct wl_message) are built in
;;; foreign memory from a description in Lisp, and every request is marshalled by
;;; wl_proxy_marshal_array_flags, which reads them. The interfaces of the core protocol are
;;; libwayland's own, which it exports; those of the extensions are DEFINE-INTERFACE's here, copied
;;; from the signatures the same libraries carry. Events come to one dispatcher, which reads the
;;; signature to make Lisp values of the arguments.
;;;
;;; A connection belongs to the thread that made it: nothing about one is safe to call from two
;;; threads. Two threads may each have a connection of their own (a test's beside the windows').

(cffi:define-foreign-library wayland-client (:unix "libwayland-client.so.0"))
(cffi:use-foreign-library wayland-client)

(cffi:defcfun ("wl_display_connect" %connect) :pointer (name :pointer))
(cffi:defcfun ("wl_display_disconnect" %disconnect) :void (display :pointer))
(cffi:defcfun ("wl_display_get_fd" %get-fd) :int (display :pointer))
(cffi:defcfun ("wl_display_roundtrip" %roundtrip) :int (display :pointer))
(cffi:defcfun ("wl_display_dispatch_pending" %dispatch-pending) :int (display :pointer))
(cffi:defcfun ("wl_display_flush" %flush) :int (display :pointer))
(cffi:defcfun ("wl_display_prepare_read" %prepare-read) :int (display :pointer))
(cffi:defcfun ("wl_display_read_events" %read-events) :int (display :pointer))
(cffi:defcfun ("wl_display_cancel_read" %cancel-read) :void (display :pointer))
(cffi:defcfun ("wl_display_get_error" %get-error) :int (display :pointer))
(cffi:defcfun ("wl_proxy_marshal_array_flags" %marshal) :pointer
  (proxy :pointer) (opcode :uint32) (interface :pointer) (version :uint32) (flags :uint32) (args :pointer))
(cffi:defcfun ("wl_proxy_add_dispatcher" %add-dispatcher) :int
  (proxy :pointer) (dispatcher :pointer) (implementation :pointer) (data :pointer))
(cffi:defcfun ("wl_proxy_destroy" %proxy-destroy) :void (proxy :pointer))

(defconstant +marshal-destroy+ 1)

(cffi:defcstruct wl-interface
  (name :pointer)
  (version :int)
  (method-count :int)
  (methods :pointer)
  (event-count :int)
  (events :pointer))

(cffi:defcstruct wl-message
  (name :pointer)
  (signature :pointer)
  (types :pointer))

;;; --- interfaces ---

(defvar *descriptions* '()
  "Each extension interface described here: (name version requests events).")

(defvar *interfaces* (make-hash-table :test 'equal :synchronized t)
  "The foreign wl_interface of each name that has been asked for, made or found.")

(defun forget-interfaces ()
  (clrhash *interfaces*))

(pushnew 'forget-interfaces sb-ext:*save-hooks*)

(defmacro define-interface (name version &key requests events)
  "Describe the interface NAME at VERSION: its REQUESTS and EVENTS, in the order of their opcodes,
each a list of its name, its signature and, for each argument of the signature that names an
interface (\"o\" or \"n\"), that interface's name."
  `(setf *descriptions* (cons (list ,name ,version ',requests ',events)
                              (remove ,name *descriptions* :key #'first :test #'string=))))

(defun signature-arguments (signature)
  "The argument letters of SIGNATURE, without the version digits and the ? of an argument that may be
nothing."
  (remove-if-not (lambda (c) (find c "iufsonah")) signature))

(defun message-array (messages)
  "A foreign array of struct wl_message for MESSAGES (see DEFINE-INTERFACE), and its count."
  (let ((array (cffi:foreign-alloc '(:struct wl-message) :count (max 1 (length messages)))))
    (loop :for (name signature . types) :in messages
          :for i :from 0
          :for message := (cffi:mem-aptr array '(:struct wl-message) i)
          :for arguments := (signature-arguments signature)
          :for pointers := (cffi:foreign-alloc :pointer :count (max 1 (length arguments))
                                                        :initial-element (cffi:null-pointer))
          :do (loop :with remaining := types
                    :for letter :across arguments
                    :for k :from 0
                    :when (find letter "on")
                      :do (let ((type (pop remaining)))
                            (when type
                              (setf (cffi:mem-aref pointers :pointer k) (interface type)))))
              (setf (cffi:foreign-slot-value message '(:struct wl-message) 'name)
                    (cffi:foreign-string-alloc name)
                    (cffi:foreign-slot-value message '(:struct wl-message) 'signature)
                    (cffi:foreign-string-alloc signature)
                    (cffi:foreign-slot-value message '(:struct wl-message) 'types)
                    pointers))
    (values array (length messages))))

(defun interface (name)
  "The wl_interface called NAME: one described with DEFINE-INTERFACE, made the first time, or one of
libwayland's own (wl_seat and the rest)."
  (or (gethash name *interfaces*)
      (let ((description (assoc name *descriptions* :test #'string=)))
        (if description
            (destructuring-bind (version requests events) (rest description)
              ;; Entered before its messages are made, which may name it (or each other).
              (let ((interface (cffi:foreign-alloc '(:struct wl-interface))))
                (setf (gethash name *interfaces*) interface
                      (cffi:foreign-slot-value interface '(:struct wl-interface) 'name)
                      (cffi:foreign-string-alloc name)
                      (cffi:foreign-slot-value interface '(:struct wl-interface) 'version)
                      version)
                (multiple-value-bind (array count) (message-array requests)
                  (setf (cffi:foreign-slot-value interface '(:struct wl-interface) 'methods) array
                        (cffi:foreign-slot-value interface '(:struct wl-interface) 'method-count) count))
                (multiple-value-bind (array count) (message-array events)
                  (setf (cffi:foreign-slot-value interface '(:struct wl-interface) 'events) array
                        (cffi:foreign-slot-value interface '(:struct wl-interface) 'event-count) count))
                interface))
            (let ((symbol (cffi:foreign-symbol-pointer (format nil "~a_interface" name))))
              (unless symbol
                (error "No Wayland interface is called ~a." name))
              (setf (gethash name *interfaces*) symbol))))))

(defun interface-name (interface)
  (cffi:foreign-string-to-lisp (cffi:foreign-slot-value interface '(:struct wl-interface) 'name)))

(defun interface-version (interface)
  (cffi:foreign-slot-value interface '(:struct wl-interface) 'version))

(defun request-message (interface opcode)
  (cffi:mem-aptr (cffi:foreign-slot-value interface '(:struct wl-interface) 'methods)
                 '(:struct wl-message) opcode))

;;; --- proxies ---

(defstruct (proxy (:constructor %make-proxy (display pointer interface version)))
  ;; The address of its connection's wl_display.
  (display 0 :read-only t)
  (pointer nil :read-only t)
  (interface nil :read-only t)
  (version 1 :read-only t)
  ;; Called with the proxy, the event's opcode and its arguments.
  (handler nil))

(defvar *proxies* (make-hash-table :synchronized t)
  "The proxies made here, by address.")

(defun forget-proxies ()
  (clrhash *proxies*))

(pushnew 'forget-proxies sb-ext:*save-hooks*)

(defun proxy-interface-name (proxy)
  (interface-name (proxy-interface proxy)))

(defun find-proxy (pointer)
  "The proxy at POINTER, a wl_proxy, or NIL if it is not one made here (a surface of libdecor's)."
  (gethash (cffi:pointer-address pointer) *proxies*))

(defun note-proxy (display pointer interface version)
  (setf (gethash (cffi:pointer-address pointer) *proxies*)
        (%make-proxy display pointer interface version)))

;;; --- the dispatcher ---

(defun argument (letter args index types display)
  "The Lisp value of the argument INDEX of ARGS, an array of union wl_argument, whose signature letter
is LETTER. TYPES is the message's array of interfaces, DISPLAY that of the object the event is of."
  (let ((slot (cffi:inc-pointer args (* 8 index))))
    (ecase letter
      (#\i (cffi:mem-ref slot :int32))
      (#\u (cffi:mem-ref slot :uint32))
      ;; wl_fixed_t: a signed number with 8 bits after the point.
      (#\f (/ (cffi:mem-ref slot :int32) 256d0))
      (#\s (let ((pointer (cffi:mem-ref slot :pointer)))
             (if (cffi:null-pointer-p pointer)
                 nil
                 (cffi:foreign-string-to-lisp pointer :encoding :utf-8))))
      (#\o (let ((pointer (cffi:mem-ref slot :pointer)))
             (if (cffi:null-pointer-p pointer)
                 nil
                 (or (find-proxy pointer) pointer))))
      ;; An object the server made: a proxy that libwayland has made with the interface the message
      ;; names.
      (#\n (let ((pointer (cffi:mem-ref slot :pointer))
                 (interface (cffi:mem-aref types :pointer index)))
             (note-proxy display pointer interface (interface-version interface))))
      ;; struct wl_array: size, the size allocated, the data.
      (#\a (let ((array (cffi:mem-ref slot :pointer)))
             (cons (cffi:mem-ref array :size) (cffi:mem-ref array :pointer (* 2 (cffi:foreign-type-size :size))))))
      (#\h (cffi:mem-ref slot :int32)))))

(defun array-values (array type)
  "The values of TYPE in ARRAY, an argument of the signature letter \"a\"."
  (destructuring-bind (size . data) array
    (loop :for i :below (floor size (cffi:foreign-type-size type))
          :collect (cffi:mem-aref data type i))))

(defun dispatch (target opcode message args)
  (let ((proxy (find-proxy target)))
    (when (and proxy (proxy-handler proxy))
      (let* ((signature (cffi:foreign-string-to-lisp
                         (cffi:foreign-slot-value message '(:struct wl-message) 'signature)))
             (types (cffi:foreign-slot-value message '(:struct wl-message) 'types))
             (values (loop :for letter :across (signature-arguments signature)
                           :for i :from 0
                           :collect (argument letter args i types (proxy-display proxy)))))
        (funcall (proxy-handler proxy) proxy opcode values)))))

(cffi:defcallback dispatcher :int ((data :pointer) (target :pointer) (opcode :uint32) (message :pointer)
                                   (args :pointer))
  (declare (ignore data))
  ;; An error must not unwind into libwayland's frames.
  (handler-case (dispatch target opcode message args)
    (serious-condition (condition)
      (let ((*print-pretty* nil))
        (format *error-output* "~&Error handling a Wayland event: ~a~%" condition))
      (finish-output *error-output*)))
  0)

(defun listen-to (proxy handler)
  "Call HANDLER with PROXY, the opcode of each event and the list of its arguments."
  (unless (proxy-handler proxy)
    (%add-dispatcher (proxy-pointer proxy) (cffi:callback dispatcher) (cffi:null-pointer) (cffi:null-pointer)))
  (setf (proxy-handler proxy) handler)
  proxy)

;;; --- requests ---

(defun marshal (proxy opcode arguments &key new-interface new-version destroy)
  "Send the request OPCODE of PROXY with ARGUMENTS, those of the signature in order but for a new
object's, and return the proxy of the object made, if the request makes one. NEW-INTERFACE is its
interface where the signature does not say it (wl_registry.bind)."
  (let* ((message (request-message (proxy-interface proxy) opcode))
         (signature (cffi:foreign-string-to-lisp
                     (cffi:foreign-slot-value message '(:struct wl-message) 'signature)))
         (types (cffi:foreign-slot-value message '(:struct wl-message) 'types))
         (letters (signature-arguments signature))
         (strings '())
         (made nil))
    (cffi:with-foreign-object (args :uint64 (max 1 (length letters)))
      (loop :for letter :across letters
            :for i :from 0
            :for slot := (cffi:mem-aptr args :uint64 i)
            :do (setf (cffi:mem-ref slot :uint64) 0)
                (ecase letter
                  (#\n (setf made (or new-interface (cffi:mem-aref types :pointer i))))
                  ((#\i #\h) (setf (cffi:mem-ref slot :int32) (pop arguments)))
                  (#\u (setf (cffi:mem-ref slot :uint32) (pop arguments)))
                  (#\f (setf (cffi:mem-ref slot :int32) (round (* 256 (pop arguments)))))
                  (#\s (let ((string (pop arguments)))
                         (when string
                           (let ((pointer (cffi:foreign-string-alloc string :encoding :utf-8)))
                             (push pointer strings)
                             (setf (cffi:mem-ref slot :pointer) pointer)))))
                  (#\o (let ((object (pop arguments)))
                         (when object
                           (setf (cffi:mem-ref slot :pointer)
                                 (if (proxy-p object) (proxy-pointer object) object)))))))
      (let* ((version (or new-version (proxy-version proxy)))
             (result (%marshal (proxy-pointer proxy) opcode (or made (cffi:null-pointer)) version
                               (if destroy +marshal-destroy+ 0) args)))
        (mapc #'cffi:foreign-string-free strings)
        (when destroy
          (remhash (cffi:pointer-address (proxy-pointer proxy)) *proxies*))
        (when made
          (when (cffi:null-pointer-p result)
            (error "The Wayland request ~a.~d failed." (proxy-interface-name proxy) opcode))
          (note-proxy (proxy-display proxy) result made version))))))

(defun request (proxy opcode &rest arguments)
  "Send PROXY's request OPCODE with ARGUMENTS. Returns the new proxy, for a request that makes one."
  (marshal proxy opcode arguments))

(defun request-new (proxy opcode interface version &rest arguments)
  "A request whose new object's interface and version the signature does not give (wl_registry.bind)."
  (marshal proxy opcode arguments :new-interface interface :new-version version))

(defun destroy (proxy &optional destructor)
  "Send PROXY's DESTRUCTOR request, if it has one, and let go of it. PROXY may be NIL."
  (when proxy
    (if destructor
        (marshal proxy destructor '() :destroy t)
        (progn (%proxy-destroy (proxy-pointer proxy))
               (remhash (cffi:pointer-address (proxy-pointer proxy)) *proxies*))))
  nil)

;;; --- a connection ---

(defstruct (connection (:constructor %make-connection (display)))
  (display nil :read-only t)
  (display-proxy nil)
  (registry nil)
  ;; What the compositor offers: (name interface-name version) for each global.
  (globals '()))

(defun connection-fd (connection)
  (%get-fd (connection-display connection)))

(defun connection-error (connection)
  "The error that ended the connection, or NIL while it is good."
  (let ((code (%get-error (connection-display connection))))
    (and (/= code 0) code)))

(defun roundtrip (connection)
  "Wait until the compositor has answered everything asked of it so far."
  (when (minusp (%roundtrip (connection-display connection)))
    (error "The Wayland connection failed (error ~d)." (%get-error (connection-display connection)))))

(defun flush (connection)
  (%flush (connection-display connection)))

(defun dispatch-pending (connection)
  (%dispatch-pending (connection-display connection)))

(defun prepare-read (connection)
  "True if the connection may be read: false while events are waiting to be dispatched."
  (zerop (%prepare-read (connection-display connection))))

(defun read-events (connection)
  (%read-events (connection-display connection)))

(defun cancel-read (connection)
  (%cancel-read (connection-display connection)))

(defun connect ()
  "A connection to the compositor that WAYLAND_DISPLAY names (wayland-0 if unset), with its globals."
  (let ((display (%connect (cffi:null-pointer))))
    (when (cffi:null-pointer-p display)
      (error "There is no Wayland compositor to connect to (WAYLAND_DISPLAY is ~:[unset~;~:*~a~]).~@
              Windows need a Wayland session; X11 is not supported."
             (sb-ext:posix-getenv "WAYLAND_DISPLAY")))
    (let* ((connection (%make-connection display))
           (display-proxy (%make-proxy (cffi:pointer-address display) display (interface "wl_display") 1)))
      (setf (connection-display-proxy connection) display-proxy
            ;; wl_display.get_registry, opcode 1.
            (connection-registry connection) (request display-proxy 1))
      (listen-to (connection-registry connection)
                 (lambda (registry opcode arguments)
                   (declare (ignore registry))
                   (case opcode
                     ;; global
                     (0 (destructuring-bind (name interface version) arguments
                          (setf (connection-globals connection)
                                (append (connection-globals connection) (list (list name interface version))))))
                     ;; global_remove
                     (1 (setf (connection-globals connection)
                              (remove (first arguments) (connection-globals connection) :key #'first))))))
      (roundtrip connection)
      connection)))

(defun global-version (connection interface-name)
  "The version of the global INTERFACE-NAME that the compositor offers, or NIL if it offers none."
  (let ((entry (find interface-name (connection-globals connection) :key #'second :test #'string=)))
    (and entry (third entry))))

(defun bind (connection interface-name supported &optional entry)
  "The global INTERFACE-NAME bound at the version SUPPORTED or the compositor's, whichever is lower, or
NIL if it offers none. ENTRY binds one of several (the outputs)."
  (let ((entry (or entry (find interface-name (connection-globals connection) :key #'second :test #'string=))))
    (when entry
      (destructuring-bind (name ignore version) entry
        (declare (ignore ignore))
        (let ((version (min supported version)))
          ;; wl_registry.bind, opcode 0: name, the interface's name, the version, the new object.
          (request-new (connection-registry connection) 0 (interface interface-name) version
                       name interface-name version))))))

(defun disconnect (connection)
  (let ((display (cffi:pointer-address (connection-display connection))))
    ;; Let go of its proxies before the memory is freed, and may be another's.
    (sb-ext:with-locked-hash-table (*proxies*)
      (maphash (lambda (address proxy)
                 (when (= (proxy-display proxy) display)
                   (remhash address *proxies*)))
               *proxies*)))
  (%disconnect (connection-display connection)))


;;; --- the extensions' interfaces ---
;;;
;;; The staging and unstable protocols that windows use, at the versions asked for here. An "o" or
;;; "n" argument's interface is named after the signature (NIL where it does not matter).

(define-interface "wp_fractional_scale_manager_v1" 1
  :requests (("destroy" "") ("get_fractional_scale" "no" "wp_fractional_scale_v1" "wl_surface")))

(define-interface "wp_fractional_scale_v1" 1
  :requests (("destroy" ""))
  :events (("preferred_scale" "u")))

(define-interface "wp_viewporter" 1
  :requests (("destroy" "") ("get_viewport" "no" "wp_viewport" "wl_surface")))

(define-interface "wp_viewport" 1
  :requests (("destroy" "") ("set_source" "ffff") ("set_destination" "ii")))

(define-interface "wp_cursor_shape_manager_v1" 1
  :requests (("destroy" "") ("get_pointer" "no" "wp_cursor_shape_device_v1" "wl_pointer")))

(define-interface "wp_cursor_shape_device_v1" 1
  :requests (("destroy" "") ("set_shape" "uu")))

(define-interface "zwp_text_input_manager_v3" 1
  :requests (("destroy" "") ("get_text_input" "no" "zwp_text_input_v3" "wl_seat")))

(define-interface "zwp_text_input_v3" 1
  :requests (("destroy" "") ("enable" "") ("disable" "") ("set_surrounding_text" "sii")
             ("set_text_change_cause" "u") ("set_content_type" "uu") ("set_cursor_rectangle" "iiii")
             ("commit" ""))
  :events (("enter" "o" "wl_surface") ("leave" "o" "wl_surface") ("preedit_string" "?sii")
           ("commit_string" "?s") ("delete_surrounding_text" "uu") ("done" "u")))

(define-interface "zxdg_exporter_v2" 1
  :requests (("destroy" "") ("export_toplevel" "no" "zxdg_exported_v2" "wl_surface")))

(define-interface "zxdg_exported_v2" 1
  :requests (("destroy" ""))
  :events (("handle" "s")))
