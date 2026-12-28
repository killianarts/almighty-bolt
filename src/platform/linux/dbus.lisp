(defpackage #:almighty-bolt/platform/linux/dbus
  (:use #:cl)
  (:local-nicknames (#:posix #:almighty-bolt/platform/linux/posix))
  (:export #:bus
           #:open-session-bus
           #:open-bus
           #:close-bus
           #:bus-name
           #:bus-fd
           #:bus-connected-p
           #:dispatch
           #:wait-for
           #:call
           #:call-async
           #:emit
           #:marshalled
           #:on-signal
           #:serve
           #:add-match
           #:dbus-error
           #:dbus-error-name
           #:dbus-error-message
           #:message-path
           #:message-interface
           #:message-member
           #:message-sender
           #:message-signature
           #:message-arguments))

(in-package #:almighty-bolt/platform/linux/dbus)

;;; D-Bus through libdbus-1, without its main loop: the connection's socket is one of those the
;;; windows' thread polls, and what has arrived is taken message by message (DISPATCH). A call that
;;; must have its answer at once (CALL) goes on taking messages while it waits, so that the other
;;; side may ask something of this one meanwhile, as AT-SPI's registry does.
;;;
;;; Values are Lisp ones, read and written by their signature: a string, an object path or a
;;; signature is a string; a number is a number; a boolean is T or NIL; an array is a list; a
;;; dictionary (a{..}) a list of conses; a struct a list; a variant is (:VARIANT signature value) as
;;; it is written, and its value alone as it is read.

(cffi:define-foreign-library dbus (:unix "libdbus-1.so.3"))
(cffi:use-foreign-library dbus)

;; struct DBusError is two strings, five flag bits and a pointer: 32 bytes, with room to spare.
(defconstant +error-size+ 64)
;; struct DBusMessageIter is 14 pointers and ints at most: 72 bytes on 64-bit machines.
(defconstant +iter-size+ 128)

(cffi:defcfun ("dbus_error_init" %error-init) :void (error :pointer))
(cffi:defcfun ("dbus_error_free" %error-free) :void (error :pointer))
(cffi:defcfun ("dbus_error_is_set" %error-is-set) :uint32 (error :pointer))
(cffi:defcfun ("dbus_bus_get_private" %bus-get-private) :pointer (type :int) (error :pointer))
(cffi:defcfun ("dbus_connection_open_private" %open-private) :pointer (address :string) (error :pointer))
(cffi:defcfun ("dbus_bus_register" %register) :uint32 (connection :pointer) (error :pointer))
(cffi:defcfun ("dbus_bus_get_unique_name" %unique-name) :string (connection :pointer))
(cffi:defcfun ("dbus_bus_add_match" %add-match) :void (connection :pointer) (rule :string) (error :pointer))
(cffi:defcfun ("dbus_connection_set_exit_on_disconnect" %set-exit-on-disconnect) :void
  (connection :pointer) (exit :uint32))
(cffi:defcfun ("dbus_connection_get_unix_fd" %get-unix-fd) :uint32 (connection :pointer) (fd :pointer))
(cffi:defcfun ("dbus_connection_get_is_connected" %is-connected) :uint32 (connection :pointer))
(cffi:defcfun ("dbus_connection_read_write" %read-write) :uint32 (connection :pointer) (timeout :int))
(cffi:defcfun ("dbus_connection_pop_message" %pop-message) :pointer (connection :pointer))
(cffi:defcfun ("dbus_connection_send" %send) :uint32
  (connection :pointer) (message :pointer) (serial :pointer))
(cffi:defcfun ("dbus_connection_flush" %flush) :void (connection :pointer))
(cffi:defcfun ("dbus_connection_close" %close) :void (connection :pointer))
(cffi:defcfun ("dbus_connection_unref" %unref) :void (connection :pointer))
(cffi:defcfun ("dbus_message_new_method_call" %new-method-call) :pointer
  (destination :string) (path :string) (interface :string) (method :string))
(cffi:defcfun ("dbus_message_new_signal" %new-signal) :pointer
  (path :string) (interface :string) (name :string))
(cffi:defcfun ("dbus_message_new_method_return" %new-return) :pointer (call :pointer))
(cffi:defcfun ("dbus_message_new_error" %new-error) :pointer (call :pointer) (name :string) (message :string))
(cffi:defcfun ("dbus_message_unref" %message-unref) :void (message :pointer))
(cffi:defcfun ("dbus_message_get_type" %message-type) :int (message :pointer))
(cffi:defcfun ("dbus_message_get_path" %message-path) :string (message :pointer))
(cffi:defcfun ("dbus_message_get_interface" %message-interface) :string (message :pointer))
(cffi:defcfun ("dbus_message_get_member" %message-member) :string (message :pointer))
(cffi:defcfun ("dbus_message_get_sender" %message-sender) :string (message :pointer))
(cffi:defcfun ("dbus_message_get_signature" %message-signature) :string (message :pointer))
(cffi:defcfun ("dbus_message_get_error_name" %message-error-name) :string (message :pointer))
(cffi:defcfun ("dbus_message_get_reply_serial" %reply-serial) :uint32 (message :pointer))
(cffi:defcfun ("dbus_message_get_no_reply" %no-reply-p) :uint32 (message :pointer))
(cffi:defcfun ("dbus_message_iter_init" %iter-init) :uint32 (message :pointer) (iter :pointer))
(cffi:defcfun ("dbus_message_iter_init_append" %iter-init-append) :void (message :pointer) (iter :pointer))
(cffi:defcfun ("dbus_message_iter_get_arg_type" %arg-type) :int (iter :pointer))
(cffi:defcfun ("dbus_message_iter_get_basic" %get-basic) :void (iter :pointer) (value :pointer))
(cffi:defcfun ("dbus_message_iter_recurse" %recurse) :void (iter :pointer) (sub :pointer))
(cffi:defcfun ("dbus_message_iter_next" %next) :uint32 (iter :pointer))
(cffi:defcfun ("dbus_message_iter_append_basic" %append-basic) :uint32
  (iter :pointer) (type :int) (value :pointer))
(cffi:defcfun ("dbus_message_iter_open_container" %open-container) :uint32
  (iter :pointer) (type :int) (signature :pointer) (sub :pointer))
(cffi:defcfun ("dbus_message_iter_close_container" %close-container) :uint32 (iter :pointer) (sub :pointer))

(define-condition dbus-error (error)
  ((name :initarg :name :reader dbus-error-name)
   (message :initarg :message :reader dbus-error-message))
  (:report (lambda (condition stream)
             (format stream "D-Bus: ~a: ~a" (dbus-error-name condition) (dbus-error-message condition)))))

;;; --- signatures and values ---

(defun type-end (signature start)
  "The index after the complete type that begins at START of SIGNATURE."
  (ecase (char signature start)
    ((#\y #\b #\n #\q #\i #\u #\x #\t #\d #\s #\o #\g #\h #\v) (1+ start))
    (#\a (type-end signature (1+ start)))
    ((#\( #\{)
     (let ((i (1+ start)))
       (loop :until (find (char signature i) ")}")
             :do (setf i (type-end signature i)))
       (1+ i)))))

(defun types (signature)
  "The complete types of SIGNATURE, one string each."
  (loop :with i := 0
        :while (< i (length signature))
        :collect (let ((end (type-end signature i)))
                   (prog1 (subseq signature i end)
                     (setf i end)))))

(defun type-code (type)
  "D-Bus's code for the type that the string TYPE begins with."
  (case (char type 0)
    (#\( (char-code #\r))
    (#\{ (char-code #\e))
    (t (char-code (char type 0)))))

(defun append-value (iter type value)
  "Write VALUE, of the complete type TYPE, at ITER."
  (cffi:with-foreign-object (slot :uint64)
    (setf (cffi:mem-ref slot :uint64) 0)
    (flet ((basic ()
             (when (zerop (%append-basic iter (type-code type) slot))
               (error "D-Bus is out of memory."))))
      (ecase (char type 0)
        (#\y (setf (cffi:mem-ref slot :uint8) value) (basic))
        (#\b (setf (cffi:mem-ref slot :uint32) (if value 1 0)) (basic))
        (#\n (setf (cffi:mem-ref slot :int16) value) (basic))
        (#\q (setf (cffi:mem-ref slot :uint16) value) (basic))
        (#\i (setf (cffi:mem-ref slot :int32) value) (basic))
        ((#\u #\h) (setf (cffi:mem-ref slot :uint32) value) (basic))
        (#\x (setf (cffi:mem-ref slot :int64) value) (basic))
        (#\t (setf (cffi:mem-ref slot :uint64) value) (basic))
        (#\d (setf (cffi:mem-ref slot :double) (float value 1d0)) (basic))
        ((#\s #\o #\g)
         ;; A NUL would cut the string short, and libdbus aborts on text that is not UTF-8.
         (cffi:with-foreign-string (string (remove (code-char 0) value) :encoding :utf-8)
           (setf (cffi:mem-ref slot :pointer) string)
           (basic)))
        (#\a
         (let ((element (subseq type 1)))
           (append-container iter (char-code #\a) element
                             (lambda (sub)
                               (dolist (each value)
                                 (append-value sub element
                                               (if (char= (char element 0) #\{)
                                                   (list (car each) (cdr each))
                                                   each)))))))
        ((#\( #\{)
         (append-container iter (type-code type) nil
                           (lambda (sub)
                             (loop :for member :in (types (subseq type 1 (1- (length type))))
                                   :for each :in value
                                   :do (append-value sub member each)))))
        (#\v
         (destructuring-bind (keyword signature inner) value
           (declare (ignore keyword))
           (append-container iter (char-code #\v) signature
                             (lambda (sub) (append-value sub signature inner)))))))))

(defun append-container (iter code signature body)
  (cffi:with-foreign-object (sub :uint8 +iter-size+)
    (cffi:with-foreign-string (text (or signature ""))
      (when (zerop (%open-container iter code (if signature text (cffi:null-pointer)) sub))
        (error "D-Bus is out of memory."))
      (funcall body sub)
      (%close-container iter sub))))

(defun read-value (iter)
  "The value at ITER."
  (cffi:with-foreign-object (slot :uint64)
    (setf (cffi:mem-ref slot :uint64) 0)
    (let ((code (%arg-type iter)))
      (flet ((basic (type)
               (%get-basic iter slot)
               (cffi:mem-ref slot type))
             (inside ()
               (cffi:with-foreign-object (sub :uint8 +iter-size+)
                 (%recurse iter sub)
                 (loop :while (/= (%arg-type sub) 0)
                       :collect (read-value sub)
                       :do (%next sub)))))
        (ecase (code-char code)
          (#\y (basic :uint8))
          (#\b (plusp (basic :uint32)))
          (#\n (basic :int16))
          (#\q (basic :uint16))
          (#\i (basic :int32))
          ((#\u #\h) (basic :uint32))
          (#\x (basic :int64))
          (#\t (basic :uint64))
          (#\d (basic :double))
          ((#\s #\o #\g) (%get-basic iter slot)
                         (cffi:foreign-string-to-lisp (cffi:mem-ref slot :pointer) :encoding :utf-8))
          ((#\a #\r) (inside))
          ;; A dictionary's entry is a cons of its key and value.
          (#\e (let ((pair (inside))) (cons (first pair) (second pair))))
          (#\v (first (inside))))))))

(defun read-arguments (message)
  (cffi:with-foreign-object (iter :uint8 +iter-size+)
    (when (plusp (%iter-init message iter))
      (loop :while (/= (%arg-type iter) 0)
            :collect (read-value iter)
            :do (%next iter)))))

(defun write-arguments (message signature values)
  (cffi:with-foreign-object (iter :uint8 +iter-size+)
    (%iter-init-append message iter)
    (loop :for type :in (types signature)
          :for value :in values
          :do (append-value iter type value))))

;;; --- a connection ---

(defstruct (message (:constructor %make-message (path interface member sender signature arguments)))
  path interface member sender signature arguments)

(defstruct (bus (:constructor %make-bus (connection)))
  (connection nil)
  ;; What waits for the reply to each call, by its serial.
  (waiting (make-hash-table))
  ;; (interface member handler) for signals.
  (listeners '())
  ;; Called with a method call's message; returns the reply's signature and values.
  (server nil))

(defun bus-name (bus)
  "The bus's unique name, as :1.42."
  (%unique-name (bus-connection bus)))

(defun bus-fd (bus)
  (cffi:with-foreign-object (fd :int)
    (and (plusp (%get-unix-fd (bus-connection bus) fd))
         (cffi:mem-ref fd :int))))

(defun bus-connected-p (bus)
  (and (bus-connection bus) (plusp (%is-connected (bus-connection bus)))))

(defmacro with-error ((error) &body body)
  `(cffi:with-foreign-object (,error :uint8 +error-size+)
     (%error-init ,error)
     (unwind-protect (progn ,@body)
       (%error-free ,error))))

(defun error-text (error)
  (cffi:foreign-string-to-lisp (cffi:mem-ref error :pointer (cffi:foreign-type-size :pointer))))

(defun make-bus (connection error)
  (when (or (cffi:null-pointer-p connection) (plusp (%error-is-set error)))
    (error 'dbus-error :name "org.freedesktop.DBus.Error.NoServer"
                       :message (if (plusp (%error-is-set error)) (error-text error) "no connection")))
  (%set-exit-on-disconnect connection 0)
  (%make-bus connection))

(defun open-session-bus ()
  "A connection of the library's own to the session bus; a DBUS-ERROR if there is none."
  (unless (sb-ext:posix-getenv "DBUS_SESSION_BUS_ADDRESS")
    ;; libdbus would look for one by starting it through X11.
    (unless (let ((runtime (sb-ext:posix-getenv "XDG_RUNTIME_DIR")))
              (and runtime (probe-file (concatenate 'string runtime "/bus"))))
      (error 'dbus-error :name "org.freedesktop.DBus.Error.NoServer" :message "there is no session bus")))
  (with-error (error)
    (make-bus (%bus-get-private 0 error) error)))

(defun open-bus (address)
  "A connection to the bus at ADDRESS (the accessibility bus)."
  (with-error (error)
    (let ((bus (make-bus (%open-private address error) error)))
      (when (zerop (%register (bus-connection bus) error))
        (let ((text (error-text error)))
          (close-bus bus)
          (error 'dbus-error :name "org.freedesktop.DBus.Error.Failed" :message text)))
      bus)))

(defun close-bus (bus)
  (when (and bus (bus-connection bus))
    (%close (bus-connection bus))
    (%unref (bus-connection bus))
    (setf (bus-connection bus) nil))
  nil)

(defun send (bus message)
  "Send MESSAGE and let go of it. Returns its serial."
  (cffi:with-foreign-object (serial :uint32)
    (unwind-protect
         (progn (%send (bus-connection bus) message serial)
                (%flush (bus-connection bus))
                (cffi:mem-ref serial :uint32))
      (%message-unref message))))

(defun method-call (destination path interface member signature arguments)
  (let ((message (%new-method-call destination path interface member)))
    (write-arguments message signature arguments)
    message))

(defun call-async (bus destination path interface member signature arguments &optional continue)
  "Call MEMBER of INTERFACE on the object PATH of DESTINATION with ARGUMENTS of SIGNATURE. CONTINUE,
if given, is called later (by DISPATCH) with the reply's values, or with NIL and the error's name."
  (let ((serial (send bus (method-call destination path interface member signature arguments))))
    (when continue
      (setf (gethash serial (bus-waiting bus)) continue))
    serial))

(defun wait-for (bus done seconds)
  "Take what comes over BUS until DONE (a function of no arguments) is true, or for SECONDS. Returns
true if DONE was."
  (let ((end (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop
      (when (funcall done)
        (return t))
      (when (or (> (get-internal-real-time) end) (not (bus-connected-p bus)))
        (return nil))
      (%read-write (bus-connection bus) 20)
      (handle-queued bus))))

(defun call (bus destination path interface member signature arguments &key (timeout 2))
  "As CALL-ASYNC, and wait for the reply, TIMEOUT seconds at most: its values as a list. A DBUS-ERROR
if the other side refuses, or does not answer."
  (let ((done nil)
        (values nil)
        (name nil))
    (call-async bus destination path interface member signature arguments
                (lambda (reply &optional error)
                  (setf done t values reply name error)))
    (unless (wait-for bus (lambda () done) timeout)
      (error 'dbus-error :name "org.freedesktop.DBus.Error.NoReply"
                         :message (format nil "~a.~a was not answered" interface member)))
    (when name
      (error 'dbus-error :name name :message (format nil "~a.~a failed~@[: ~a~]" interface member
                                                     (first values))))
    values))

(defun emit (bus path interface member signature arguments)
  "Send the signal MEMBER of INTERFACE from the object PATH."
  (let ((message (%new-signal path interface member)))
    (write-arguments message signature arguments)
    (send bus message)))

(defun marshalled (signature values)
  "VALUES, written into a message as SIGNATURE says and read out of it: what the other side of a bus
would be given. An error if they are not what the signature says."
  (let ((message (%new-signal "/check" "check.Interface" "Member")))
    (unwind-protect
         (progn (write-arguments message signature values)
                (unless (equal (%message-signature message) signature)
                  (error "Wrote ~s, not ~s." (%message-signature message) signature))
                (read-arguments message))
      (%message-unref message))))

(defun on-signal (bus interface member handler)
  "Call HANDLER with each signal MEMBER of INTERFACE that arrives. The bus sends those that a match
asks for (ADD-MATCH)."
  (push (list interface member handler) (bus-listeners bus)))

(defun serve (bus handler)
  "Call HANDLER with each method call made to this connection. It returns the reply's signature and its
values (a list), or NIL if it has no such method."
  (setf (bus-server bus) handler))

(defun add-match (bus rule)
  (with-error (error)
    (%add-match (bus-connection bus) rule error)
    (%flush (bus-connection bus))))

(defun report (what condition)
  (let ((*print-pretty* nil))
    (format *error-output* "~&Error ~a: ~a~%" what condition))
  (finish-output *error-output*))

(defun answer (bus raw message)
  "Reply to the method call RAW, whose contents are MESSAGE."
  (let ((reply
          (handler-case
              (multiple-value-bind (signature values)
                  (and (bus-server bus) (funcall (bus-server bus) message))
                (cond (signature
                       (let ((reply (%new-return raw)))
                         (write-arguments reply signature values)
                         reply))
                      (t (%new-error raw "org.freedesktop.DBus.Error.UnknownMethod"
                                     (format nil "No ~a.~a at ~a" (message-interface message)
                                             (message-member message) (message-path message))))))
            (error (condition)
              (report "answering over D-Bus" condition)
              (%new-error raw "org.freedesktop.DBus.Error.Failed" (princ-to-string condition))))))
    (if (zerop (%no-reply-p raw))
        (send bus reply)
        (%message-unref reply))))

(defun handle (bus raw)
  (let ((type (%message-type raw))
        (message (%make-message (%message-path raw) (%message-interface raw) (%message-member raw)
                                (%message-sender raw) (%message-signature raw) (read-arguments raw))))
    (case type
      ;; A method call, a reply, an error, a signal.
      (1 (answer bus raw message))
      ((2 3) (let* ((serial (%reply-serial raw))
                    (continue (gethash serial (bus-waiting bus))))
               (when continue
                 (remhash serial (bus-waiting bus))
                 (if (= type 2)
                     (funcall continue (message-arguments message))
                     (funcall continue (message-arguments message) (%message-error-name raw))))))
      (4 (loop :for (interface member handler) :in (bus-listeners bus)
               :when (and (equal interface (message-interface message))
                          (equal member (message-member message)))
                 :do (funcall handler message))))))

(defun handle-queued (bus)
  (loop :for raw := (and (bus-connection bus) (%pop-message (bus-connection bus)))
        :while (and raw (not (cffi:null-pointer-p raw)))
        :do (unwind-protect
                 (handler-case (handle bus raw)
                   (error (condition)
                     (report "handling a D-Bus message" condition)))
              (%message-unref raw))))

(defun dispatch (bus)
  "Read what has arrived, without waiting, and handle it."
  (when (bus-connected-p bus)
    (%read-write (bus-connection bus) 0)
    (handle-queued bus)
    ;; One read may not have taken all that the socket holds.
    (loop :repeat 16
          :while (and (bus-fd bus) (posix:wait-readable (bus-fd bus) 0) (bus-connected-p bus))
          :do (%read-write (bus-connection bus) 0)
              (handle-queued bus))))
