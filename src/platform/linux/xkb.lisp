(defpackage #:almighty-bolt/platform/linux/xkb
  (:use #:cl)
  (:local-nicknames (#:posix #:almighty-bolt/platform/linux/posix)
                    (#:event #:almighty-bolt/event))
  (:export #:keyboard
           #:make-keyboard
           #:release-keyboard
           #:keyboard-keymap-loaded-p
           #:load-keymap
           #:load-keymap-string
           #:default-keymap
           #:update-modifiers
           #:modifiers
           #:key-sym
           #:named-key
           #:logical-key
           #:key-text
           #:key-repeats-p
           #:compose-key
           #:reset-compose))

(in-package #:almighty-bolt/platform/linux/xkb)

;;; What a key means, from libxkbcommon: the compositor sends the keyboard's layout as an XKB keymap
;;; (a file descriptor), key codes and the state of the modifiers, and these turn them into what the
;;; library's key events say. Dead keys and the Compose key are composed here, from the locale's
;;; Compose file, as every Wayland client does for itself.

(cffi:define-foreign-library xkbcommon (:unix "libxkbcommon.so.0"))
(cffi:use-foreign-library xkbcommon)

(cffi:defcfun ("xkb_context_new" %context-new) :pointer (flags :int))
(cffi:defcfun ("xkb_context_unref" %context-unref) :void (context :pointer))
(cffi:defcfun ("xkb_keymap_new_from_buffer" %keymap-new) :pointer
  (context :pointer) (buffer :pointer) (length :unsigned-long) (format :int) (flags :int))
(cffi:defcfun ("xkb_keymap_new_from_names" %keymap-from-names) :pointer
  (context :pointer) (names :pointer) (flags :int))
(cffi:defcfun ("xkb_keymap_unref" %keymap-unref) :void (keymap :pointer))
(cffi:defcfun ("xkb_keymap_key_repeats" %key-repeats) :int (keymap :pointer) (key :uint32))
(cffi:defcfun ("xkb_keymap_num_layouts_for_key" %layouts-for-key) :uint32 (keymap :pointer) (key :uint32))
(cffi:defcfun ("xkb_keymap_key_get_syms_by_level" %syms-by-level) :int
  (keymap :pointer) (key :uint32) (layout :uint32) (level :uint32) (syms :pointer))
(cffi:defcfun ("xkb_state_new" %state-new) :pointer (keymap :pointer))
(cffi:defcfun ("xkb_state_unref" %state-unref) :void (state :pointer))
(cffi:defcfun ("xkb_state_update_mask" %update-mask) :int
  (state :pointer) (depressed :uint32) (latched :uint32) (locked :uint32)
  (depressed-layout :uint32) (latched-layout :uint32) (locked-layout :uint32))
(cffi:defcfun ("xkb_state_key_get_one_sym" %one-sym) :uint32 (state :pointer) (key :uint32))
(cffi:defcfun ("xkb_state_key_get_utf8" %key-utf8) :int
  (state :pointer) (key :uint32) (buffer :pointer) (size :unsigned-long))
(cffi:defcfun ("xkb_state_key_get_layout" %key-layout) :uint32 (state :pointer) (key :uint32))
(cffi:defcfun ("xkb_state_mod_name_is_active" %mod-active) :int
  (state :pointer) (name :string) (type :int))
(cffi:defcfun ("xkb_keysym_to_utf32" %sym-utf32) :uint32 (sym :uint32))

(cffi:defcfun ("xkb_compose_table_new_from_locale" %compose-table-new) :pointer
  (context :pointer) (locale :string) (flags :int))
(cffi:defcfun ("xkb_compose_table_unref" %compose-table-unref) :void (table :pointer))
(cffi:defcfun ("xkb_compose_state_new" %compose-state-new) :pointer (table :pointer) (flags :int))
(cffi:defcfun ("xkb_compose_state_unref" %compose-state-unref) :void (state :pointer))
(cffi:defcfun ("xkb_compose_state_feed" %compose-feed) :int (state :pointer) (sym :uint32))
(cffi:defcfun ("xkb_compose_state_reset" %compose-reset) :void (state :pointer))
(cffi:defcfun ("xkb_compose_state_get_status" %compose-status) :int (state :pointer))
(cffi:defcfun ("xkb_compose_state_get_utf8" %compose-utf8) :int
  (state :pointer) (buffer :pointer) (size :unsigned-long))

(defconstant +format-text-v1+ 1)
(defconstant +mods-effective+ 8)
(defconstant +compose-composing+ 1)
(defconstant +compose-composed+ 2)
(defconstant +compose-cancelled+ 3)

(defstruct (keyboard (:constructor %make-keyboard (context)))
  (context nil :read-only t)
  (keymap nil)
  (state nil)
  (compose-table nil)
  (compose nil))

(defun locale ()
  "The locale for dead keys, as xkbcommon's documentation says to find it."
  (flet ((set-p (name)
           (let ((value (sb-ext:posix-getenv name)))
             (and value (plusp (length value)) value))))
    (or (set-p "LC_ALL") (set-p "LC_CTYPE") (set-p "LANG") "en_US.UTF-8")))

(defun make-keyboard ()
  "A keyboard with no keymap yet, with the locale's Compose table if there is one."
  (let ((keyboard (%make-keyboard (%context-new 0))))
    (let* ((context (keyboard-context keyboard))
           (locale (locale))
           ;; The C locale composes nothing; a session that has not set one types as en_US does.
           (table (%compose-table-new context (if (member locale '("C" "POSIX") :test #'string=)
                                                  "en_US.UTF-8"
                                                  locale)
                                      0)))
      (unless (cffi:null-pointer-p table)
        (setf (keyboard-compose-table keyboard) table
              (keyboard-compose keyboard) (%compose-state-new table 0))))
    keyboard))

(defun forget-keymap (keyboard)
  (when (keyboard-state keyboard)
    (%state-unref (keyboard-state keyboard)))
  (when (keyboard-keymap keyboard)
    (%keymap-unref (keyboard-keymap keyboard)))
  (setf (keyboard-state keyboard) nil
        (keyboard-keymap keyboard) nil))

(defun release-keyboard (keyboard)
  (forget-keymap keyboard)
  (when (keyboard-compose keyboard)
    (%compose-state-unref (keyboard-compose keyboard))
    (%compose-table-unref (keyboard-compose-table keyboard)))
  (%context-unref (keyboard-context keyboard))
  nil)

(defun keyboard-keymap-loaded-p (keyboard)
  (and (keyboard-state keyboard) t))

(defun use-keymap (keyboard keymap)
  (when (cffi:null-pointer-p keymap)
    (error "The keyboard's keymap could not be read."))
  (forget-keymap keyboard)
  (setf (keyboard-keymap keyboard) keymap
        (keyboard-state keyboard) (%state-new keymap)))

(defun load-keymap (keyboard fd size)
  "Take the keymap in the file FD, SIZE bytes of XKB text with a NUL at the end, as the compositor
sends it (wl_keyboard.keymap), and close FD."
  (unwind-protect
       (let ((map (posix:map-file fd size)))
         (unless map
           (error "The keyboard's keymap could not be mapped (errno ~d)." (posix:errno)))
         (unwind-protect
              (use-keymap keyboard (%keymap-new (keyboard-context keyboard) map (max 0 (1- size))
                                                +format-text-v1+ 0))
           (posix:unmap map size)))
    (posix:close-fd fd)))

(defun load-keymap-string (keyboard string)
  "Take the keymap that STRING, XKB text, describes."
  (cffi:with-foreign-string ((pointer length) string :encoding :utf-8)
    (use-keymap keyboard (%keymap-new (keyboard-context keyboard) pointer (1- length) +format-text-v1+ 0))))

(defun default-keymap (keyboard)
  "Take the system's default layout, as a test with no compositor does."
  (use-keymap keyboard (%keymap-from-names (keyboard-context keyboard) (cffi:null-pointer) 0)))

(defun update-modifiers (keyboard depressed latched locked group)
  (when (keyboard-state keyboard)
    (%update-mask (keyboard-state keyboard) depressed latched locked 0 0 group)))

(defun active-p (keyboard name)
  (= 1 (%mod-active (keyboard-state keyboard) name +mods-effective+)))

(defun modifiers (keyboard)
  "The library's modifier bits for the state of the keyboard. AltGr is none of them (it is Mod5, a
level of its own), so that what it types is typed."
  (if (keyboard-state keyboard)
      (logior (if (active-p keyboard "Shift") event:+modifier-shift+ 0)
              (if (active-p keyboard "Control") event:+modifier-control+ 0)
              (if (active-p keyboard "Mod1") event:+modifier-alt+ 0)
              (if (active-p keyboard "Mod4") event:+modifier-super+ 0))
      0))

(defun key-sym (keyboard code)
  "The keysym of the key CODE (an XKB key code: evdev's plus eight) in the current state."
  (%one-sym (keyboard-state keyboard) code))

(defun named-key (sym)
  "The library's logical key for SYM if it is a key that does not type (an arrow, Backspace, Return),
or NIL."
  (case sym
    (#xff08 #\Backspace)
    ((#xff09 #xfe20) #\Tab)             ; Tab, ISO_Left_Tab (Shift-Tab)
    ((#xff0d #xff8d) #\Return)          ; Return, KP_Enter
    (#xff1b #\Escape)
    (#xffc7 event:+key-f10+)
    ((#xff63 #xff9e) event:+key-insert+)
    (#xff67 event:+key-menu+)
    ((#xff50 #xff95) event:+key-home+)
    ((#xff51 #xff96) event:+key-left+)
    ((#xff52 #xff97) event:+key-up+)
    ((#xff53 #xff98) event:+key-right+)
    ((#xff54 #xff99) event:+key-down+)
    ((#xff55 #xff9a) event:+key-page-up+)
    ((#xff56 #xff9b) event:+key-page-down+)
    ((#xff57 #xff9c) event:+key-end+)
    ((#xffff #xff9f) event:+key-delete-forward+)))

(defun sym-character (sym)
  (let ((code (%sym-utf32 sym)))
    (and (< 31 code char-code-limit)
         (/= code 127)
         (let ((char (code-char code)))
           (and (graphic-char-p char) char)))))

(defun level-character (keyboard code layout level)
  (cffi:with-foreign-object (syms :pointer)
    (let ((count (%syms-by-level (keyboard-keymap keyboard) code layout level syms)))
      (when (plusp count)
        (sym-character (cffi:mem-ref (cffi:mem-ref syms :pointer) :uint32))))))

(defun logical-key (keyboard code &key shift command)
  "The character the key CODE types with SHIFT alone, or without, as macOS gives it for a key held with
Command, so that Control-A is A and not U+0001. With COMMAND, a layout that gives no ASCII character
there (Russian, Greek) is passed over for the first layout that does, so that Control-C copies."
  (let* ((layout (%key-layout (keyboard-state keyboard) code))
         (level (if shift 1 0)))
    (flet ((at (layout)
             (or (level-character keyboard code layout level)
                 (level-character keyboard code layout 0))))
      (let ((here (and (< layout 32) (at layout))))
        (if (and command (or (null here) (>= (char-code here) 128)))
            (or (loop :for other :below (%layouts-for-key (keyboard-keymap keyboard) code)
                      :for char := (at other)
                      :when (and char (< (char-code char) 128))
                        :return char)
                here)
            here)))))

(defun c-string (size function)
  "What FUNCTION writes into a buffer of SIZE bytes, as a string."
  (cffi:with-foreign-object (buffer :char size)
    (setf (cffi:mem-ref buffer :char) 0)
    (funcall function buffer size)
    (cffi:foreign-string-to-lisp buffer :encoding :utf-8)))

(defun key-text (keyboard code)
  "The text the key CODE types in the current state, or NIL if it types none (control characters are
keys, not text)."
  (let ((text (c-string 64 (lambda (buffer size) (%key-utf8 (keyboard-state keyboard) code buffer size)))))
    (and (plusp (length text))
         (let ((code (char-code (char text 0))))
           (and (>= code #x20) (/= code #x7F)))
         text)))

(defun key-repeats-p (keyboard code)
  (and (keyboard-keymap keyboard)
       (= 1 (%key-repeats (keyboard-keymap keyboard) code))))

(defun compose-key (keyboard sym)
  "Feed SYM, a key that was pressed while text is typed, to the Compose sequences. Returns :NONE if it
takes no part in one, :COMPOSING if it is held until the sequence ends, :CANCELLED if it ends one that
composes nothing, or the composed text."
  (let ((compose (keyboard-compose keyboard)))
    (if (null compose)
        :none
        (progn
          (%compose-feed compose sym)
          (case (%compose-status compose)
            (#.+compose-composing+ :composing)
            (#.+compose-composed+
             (let ((text (c-string 64 (lambda (buffer size) (%compose-utf8 compose buffer size)))))
               (%compose-reset compose)
               text))
            (#.+compose-cancelled+
             (%compose-reset compose)
             :cancelled)
            (t :none))))))

(defun reset-compose (keyboard)
  "Forget a Compose sequence that was begun."
  (when (keyboard-compose keyboard)
    (%compose-reset (keyboard-compose keyboard))))
