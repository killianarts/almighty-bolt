(defpackage #:almighty-bolt/platform/linux/clipboard
  (:use #:cl)
  (:local-nicknames (#:posix #:almighty-bolt/platform/linux/posix)
                    (#:wayland #:almighty-bolt/platform/linux/wayland))
  (:export #:clipboard
           #:make-clipboard
           #:release-clipboard
           #:clipboard-text
           #:set-clipboard-text
           #:clipboard-wait-list
           #:clipboard-handle))

(in-package #:almighty-bolt/platform/linux/clipboard)

;;; The clipboard, which on Wayland is not held anywhere: the program that copied keeps the text and
;;; writes it into a pipe whenever another asks. So what is copied here is kept, offered with a
;;; wl_data_source, and written without blocking as the compositor passes on the requests (the loop
;;; polls the pipes, CLIPBOARD-WAIT-LIST). What another program copied is read from a pipe it writes,
;;; and what this one copied is given back from memory: asking the compositor for it would wait on a
;;; pipe that only this thread can write.

(defparameter *text-mime* "text/plain;charset=utf-8")

(defparameter *mime-types* (list *text-mime* "text/plain" "UTF8_STRING" "TEXT" "STRING")
  "The kinds of text offered, the best first.")

(defconstant +read-timeout-ms+ 1000
  "How long a program that offers text has to write it.")

(defconstant +read-limit+ (* 16 1024 1024)
  "The most bytes taken from another program's clipboard.")

(defstruct (clipboard (:constructor %make-clipboard (connection manager device)))
  (connection nil :read-only t)
  (manager nil :read-only t)
  (device nil :read-only t)
  ;; The mime type that says an offer is this process's own.
  (mark (format nil "application/x-almighty-bolt-~d" (sb-unix:unix-getpid)) :read-only t)
  ;; The offers the compositor has introduced, and the mime types each has: (proxy . mimes).
  (offers '())
  ;; The offer that is the clipboard's now, or NIL.
  (selection nil)
  ;; The source this process offers and its text, while it has not been told that another copied.
  (source nil)
  (held nil :type (or null string))
  ;; The pipes being written: (fd bytes written).
  (writes '()))

(defun offer-mimes (clipboard offer)
  (cdr (assoc offer (clipboard-offers clipboard))))

(defun drop-offer (clipboard offer)
  (when offer
    (setf (clipboard-offers clipboard) (remove offer (clipboard-offers clipboard) :key #'car))
    ;; wl_data_offer.destroy
    (wayland:destroy offer 2)))

(defun take-offer (clipboard offer)
  (push (cons offer '()) (clipboard-offers clipboard))
  (wayland:listen-to offer (lambda (offer opcode arguments)
                             ;; wl_data_offer.offer: a mime type it has.
                             (when (= opcode 0)
                               (let ((entry (assoc offer (clipboard-offers clipboard))))
                                 (when entry
                                   (push (first arguments) (cdr entry))))))))

(defun make-clipboard (connection manager seat)
  "The clipboard of SEAT, from the compositor's wl_data_device_manager MANAGER."
  (let* ((device (wayland:request manager 1 seat)) ; get_data_device
         (clipboard (%make-clipboard connection manager device)))
    (wayland:listen-to
     device
     (lambda (device opcode arguments)
       (declare (ignore device))
       (case opcode
         ;; data_offer: an offer that the next selection or drag names.
         (0 (take-offer clipboard (first arguments)))
         ;; enter: something is dragged over a window, which takes no drops.
         (1 (let ((offer (fifth arguments)))
              (drop-offer clipboard offer)))
         ;; selection: the clipboard has new contents, or none.
         (5 (let ((offer (first arguments)))
              (let ((old (clipboard-selection clipboard)))
                (unless (eq old offer)
                  (drop-offer clipboard old)))
              (setf (clipboard-selection clipboard) offer))))))
    clipboard))

(defun drop-source (clipboard)
  (when (clipboard-source clipboard)
    ;; wl_data_source.destroy
    (wayland:destroy (clipboard-source clipboard) 1)
    (setf (clipboard-source clipboard) nil
          (clipboard-held clipboard) nil)))

(defun release-clipboard (clipboard)
  (dolist (write (clipboard-writes clipboard))
    (posix:close-fd (first write)))
  (setf (clipboard-writes clipboard) '())
  (drop-source clipboard)
  (loop :for (offer) :in (copy-list (clipboard-offers clipboard))
        :do (drop-offer clipboard offer))
  (setf (clipboard-selection clipboard) nil)
  nil)

;;; --- writing what was copied ---

(defun serve (clipboard fd)
  (posix:set-nonblocking fd)
  (push (list fd (sb-ext:string-to-octets (or (clipboard-held clipboard) "") :external-format :utf-8) 0)
        (clipboard-writes clipboard))
  (write-pending clipboard))

(defun write-pending (clipboard)
  "Write what the pipes waiting can take, and close those that are done or whose reader has gone."
  (setf (clipboard-writes clipboard)
        (loop :for write :in (clipboard-writes clipboard)
              :for (fd bytes written) := write
              :for n := (if (< written (length bytes)) (posix:write-some fd bytes written) 0)
              :do (when (integerp n)
                    (incf (third write) n))
              :if (or (null n) (>= (third write) (length bytes)))
                :do (posix:close-fd fd)
              :else
                :collect write)))

(defun clipboard-wait-list (clipboard)
  "The descriptors to poll for writing, as POSIX:POLL-FDS takes them."
  (loop :for (fd) :in (clipboard-writes clipboard)
        :collect (list fd posix:+pollout+)))

(defun clipboard-handle (clipboard)
  (write-pending clipboard))

(defun set-clipboard-text (clipboard string serial)
  "Put STRING on the clipboard, in place of what it held. SERIAL is the latest key's or press's, without
which the compositor does not take it; the text is kept here either way."
  (drop-source clipboard)
  (let ((source (wayland:request (clipboard-manager clipboard) 0))) ; create_data_source
    (setf (clipboard-source clipboard) source
          (clipboard-held clipboard) (copy-seq string))
    (wayland:listen-to
     source
     (lambda (source opcode arguments)
       (case opcode
         ;; send: write the text into this pipe.
         (1 (destructuring-bind (mime fd) arguments
              (declare (ignore mime))
              (serve clipboard fd)))
         ;; cancelled: another program copied.
         (2 (when (eq source (clipboard-source clipboard))
              (drop-source clipboard))))))
    (dolist (mime (cons (clipboard-mark clipboard) *mime-types*))
      (wayland:request source 0 mime))  ; offer
    (wayland:request (clipboard-device clipboard) 1 source serial) ; set_selection
    (wayland:flush (clipboard-connection clipboard)))
  string)

;;; --- reading what another copied ---

(defun read-pipe (fd)
  "Everything written to FD until it is closed, or what had come by the time the writer stalled."
  (let ((bytes (make-array 4096 :element-type '(unsigned-byte 8)))
        (length 0))
    (loop
      (unless (posix:wait-readable fd +read-timeout-ms+)
        (return))
      (when (= length (length bytes))
        (when (>= length +read-limit+)
          (return))
        (let ((larger (make-array (* 2 length) :element-type '(unsigned-byte 8))))
          (replace larger bytes)
          (setf bytes larger)))
      (let ((n (posix:read-some fd bytes length)))
        (cond ((eql n :again))
              ((or (null n) (zerop n)) (return))
              (t (incf length n)))))
    (subseq bytes 0 length)))

(defun best-mime (mimes)
  (loop :for mime :in *mime-types*
        :when (member mime mimes :test #'string=)
          :return mime))

(defun offered-text (clipboard offer mime)
  (multiple-value-bind (read write) (posix:make-pipe)
    (unwind-protect
         (progn
           (wayland:request offer 1 mime write) ; receive
           (wayland:flush (clipboard-connection clipboard))
           ;; The writer's end is the compositor's and the other program's now.
           (posix:close-fd write)
           (setf write nil)
           (let ((bytes (read-pipe read)))
             (handler-case (sb-ext:octets-to-string bytes :external-format '(:utf-8 :replacement #\?))
               (error () nil))))
      (posix:close-fd read)
      (posix:close-fd write))))

(defun clipboard-text (clipboard)
  "The text on the clipboard, or NIL if it holds none."
  (let* ((offer (clipboard-selection clipboard))
         (mimes (and offer (offer-mimes clipboard offer))))
    (cond ((and offer (member (clipboard-mark clipboard) mimes :test #'string=))
           (clipboard-held clipboard))
          (offer
           (let ((mime (best-mime mimes)))
             (and mime (offered-text clipboard offer mime))))
          ;; No window has the keyboard, so no offer: what was copied here, if nothing has replaced it.
          (t (clipboard-held clipboard)))))
