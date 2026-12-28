(defpackage #:almighty-bolt/platform/linux/ime
  (:use #:cl)
  (:local-nicknames (#:wayland #:almighty-bolt/platform/linux/wayland)
                    (#:clock #:almighty-bolt/clock)
                    (#:event #:almighty-bolt/event))
  (:export #:ime
           #:make-ime
           #:ime-surface
           #:ime-sync
           #:ime-reset
           #:release-ime))

(in-package #:almighty-bolt/platform/linux/ime)

;;; The input method, through zwp_text_input_v3: the compositor gives the keys to the input method
;;; (fcitx5, IBus) while the app takes text, and sends here what it composes (the preedit) and what it
;;; commits. A key the input method does not take comes as a key, as ever. State sent to the
;;; compositor takes effect at COMMIT; what it sends takes effect at DONE.

(defstruct (ime (:constructor %make-ime (proxy deliver entered)))
  (proxy nil)
  ;; Called with the surface that has the input method and each event for it, and with no event when
  ;; a surface gets it, for ENTERED to say whether the app there takes text.
  (deliver (constantly nil))
  (entered (constantly nil))
  (surface nil)
  ;; What the compositor was last told: whether text is taken, and where the caret is (x y w h).
  (enabled nil)
  (rect nil)
  ;; Sent by the compositor since the last DONE.
  (preedit nil)
  (preedit-begin 0)
  (preedit-end 0)
  (committed nil)
  ;; True while the app has been given a composition that has not ended, and its text.
  (composing nil)
  (shown nil)
  ;; The text of a composition that was reset. IBus commits what it composes when it is made to
  ;; stop, and by then another thing has the keyboard.
  (dropped nil))

(defun composition (ime kind text &optional (start 0) (length 0))
  (funcall (ime-deliver ime) (ime-surface ime)
           (event:make-composition-event :timestamp (clock:now-ns) :kind kind :text text
                                         :selection-start start :selection-length length)))

(defun cancel-composition (ime)
  (when (ime-composing ime)
    (setf (ime-composing ime) nil)
    (composition ime :committed "")))

(defun characters-before (string octets)
  "How many characters of STRING the first OCTETS octets of its UTF-8 hold."
  (loop :with seen := 0
        :for i :from 0 :below (length string)
        :do (when (>= seen octets)
              (return i))
            (let ((code (char-code (char string i))))
              (incf seen (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4))))
        :finally (return (length string))))

(defun done (ime)
  "Give the app what has come: the text committed, then what is being composed."
  (let ((committed (ime-committed ime))
        (preedit (ime-preedit ime))
        (begin (ime-preedit-begin ime))
        (end (ime-preedit-end ime)))
    (setf (ime-committed ime) nil
          (ime-preedit ime) nil)
    (when (and committed (plusp (length committed)))
      (cond ((equal committed (ime-dropped ime)))
            ((ime-composing ime)
             (composition ime :committed committed))
            (t
             (funcall (ime-deliver ime) (ime-surface ime)
                      (event:make-text-input-event :timestamp (clock:now-ns) :text committed))))
      (setf (ime-composing ime) nil
            (ime-dropped ime) nil))
    (cond ((and preedit (plusp (length preedit)))
           ;; A cursor of -1 is one not to be shown: it goes at the end.
           (let* ((start (if (minusp begin) (length preedit) (characters-before preedit begin)))
                  (length (if (minusp end) 0 (max 0 (- (characters-before preedit end) start)))))
             (composition ime (if (ime-composing ime) :changed :started) preedit start length)
             (setf (ime-composing ime) t
                   (ime-shown ime) preedit
                   (ime-dropped ime) nil)))
          (t (cancel-composition ime)))))

(defun handle (ime opcode arguments)
  (case opcode
    ;; enter, leave: a surface
    (0 (setf (ime-surface ime) (first arguments)
             (ime-enabled ime) nil
             (ime-rect ime) nil)
       (funcall (ime-entered ime) (ime-surface ime)))
    (1 (cancel-composition ime)
       (wayland:request (ime-proxy ime) 2) ; disable
       (wayland:request (ime-proxy ime) 7) ; commit
       (setf (ime-surface ime) nil
             (ime-enabled ime) nil
             (ime-preedit ime) nil
             (ime-committed ime) nil))
    ;; preedit_string: text, cursor begin and end, in octets
    (2 (destructuring-bind (text begin end) arguments
         (setf (ime-preedit ime) text
               (ime-preedit-begin ime) begin
               (ime-preedit-end ime) end)))
    ;; commit_string
    (3 (setf (ime-committed ime) (first arguments)))
    ;; done
    (5 (when (ime-surface ime)
         (done ime)))))

(defun make-ime (manager seat deliver entered)
  "The input method of SEAT, from MANAGER (zwp_text_input_manager_v3). See the structure for DELIVER
and ENTERED."
  (let ((ime (%make-ime (wayland:request manager 1 seat) deliver entered)))
    (wayland:listen-to (ime-proxy ime) (lambda (proxy opcode arguments)
                                         (declare (ignore proxy))
                                         (handle ime opcode arguments)))
    ime))

(defun ime-sync (ime wanted x y width height)
  "Tell the compositor whether text is taken on the surface that has the input method (WANTED), and
where the caret is, in surface coordinates, if that has changed."
  (when (ime-surface ime)
    (let ((proxy (ime-proxy ime))
          (rect (list (floor x) (floor y) (max 1 (ceiling width)) (max 1 (ceiling height)))))
      (cond ((and wanted (not (ime-enabled ime)))
             (wayland:request proxy 1)     ; enable
             (wayland:request proxy 5 0 0) ; set_content_type: no hints, normal
             (apply #'wayland:request proxy 6 rect)
             (wayland:request proxy 7)     ; commit
             (setf (ime-enabled ime) t
                   (ime-rect ime) rect))
            ((and wanted (not (equal rect (ime-rect ime))))
             (apply #'wayland:request proxy 6 rect)
             (wayland:request proxy 7)
             (setf (ime-rect ime) rect))
            ((and (not wanted) (ime-enabled ime))
             (cancel-composition ime)
             (wayland:request proxy 2)     ; disable
             (wayland:request proxy 7)
             (setf (ime-enabled ime) nil))))))

(defun ime-reset (ime)
  "Drop what is being composed: the app has nothing to give it to."
  (when (ime-composing ime)
    (setf (ime-composing ime) nil
          (ime-preedit ime) nil
          (ime-dropped ime) (ime-shown ime))
    (when (ime-enabled ime)
      (wayland:request (ime-proxy ime) 2)
      (wayland:request (ime-proxy ime) 7)
      (setf (ime-enabled ime) nil))))

(defun release-ime (ime)
  (when ime
    (wayland:destroy (ime-proxy ime) 0)))
