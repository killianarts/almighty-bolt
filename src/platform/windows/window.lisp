(defpackage #:almighty-bolt/platform/windows/window
  (:use #:cl)
  (:local-nicknames (#:win32 #:almighty-bolt/platform/windows/win32)
                    (#:menu #:almighty-bolt/platform/windows/menu)
                    (#:ime #:almighty-bolt/platform/windows/ime)
                    (#:clock #:almighty-bolt/clock)
                    (#:event #:almighty-bolt/event)
                    (#:identity #:almighty-bolt/identity))
  (:export #:window
           #:make-window
           #:window-hwnd
           #:window-scale
           #:window-pixel-size
           #:set-window-cursor
           #:set-window-menus
           #:follow-text-input
           #:end-composition
           #:window-appearance
           #:system-appearance
           #:show-window
           #:close-window
           #:destroy-window-now))

(in-package #:almighty-bolt/platform/windows/window)

(cffi:define-foreign-library advapi32 (:windows "advapi32.dll"))
(cffi:use-foreign-library advapi32)
(cffi:define-foreign-library dwmapi (:windows "dwmapi.dll"))
(cffi:use-foreign-library dwmapi)
(cffi:define-foreign-library shell32 (:windows "shell32.dll"))
(cffi:use-foreign-library shell32)

;;; A Win32 window, and its messages turned into the library's events. The window's size is asked
;;; for in points and kept in pixels, which are points times its scale: its screen's dots per inch
;;; over 96. The process is aware of each screen's scale (per-monitor, version 2), so Windows does not
;;; stretch what a window draws, and tells the window when its screen's scale changes.
;;;
;;; Each window's procedure is one callback, which finds the window by its handle. A Lisp error must
;;; not unwind through user32's frames, so the procedure reports it and lets Windows handle the message.

(defstruct (window (:constructor %make-window))
  (hwnd nil)
  ;; Called with each event, in order.
  (event-handler (constantly nil) :type function)
  ;; Called with no arguments when the window is to be drawn.
  (on-paint (constantly nil) :type function)
  ;; Called with no arguments when the window has been destroyed.
  (on-close (constantly nil) :type function)
  ;; Called with no arguments: true while the app takes text, when a key that types is given to it as
  ;; text (WM_CHAR) and not as a key, and then also the caret's x, y, width and height in points, by
  ;; which an input method puts its candidates.
  (text-input (constantly nil) :type function)
  ;; True while an input method composes (between the composition's start and its commit), and while
  ;; the window has the thread's input context, which it has only while the app takes text.
  (composing nil)
  (input-method t)
  ;; True while the input method is told to drop a composition (see END-COMPOSITION).
  (dropping nil)
  ;; Called with WM_GETOBJECT's wparam and lparam, returns the message's result, or NIL to leave it to
  ;; Windows: how a screen reader is given what the window shows (src/platform/windows/uia.lisp).
  (get-object (constantly nil) :type function)
  ;; Whether the system's apps are dark or light, as the window last heard, and what is called with
  ;; it when that changes.
  (appearance :light :type (member :dark :light))
  (on-appearance (constantly nil) :type function)
  ;; True after a key that types was given to the app as a key (a shortcut), until the next key goes
  ;; down: the WM_CHAR TranslateMessage makes of it is not text.
  (drop-char nil)
  ;; The first half of a character outside the Basic Multilingual Plane, from the WM_CHAR before.
  (high-surrogate nil)
  ;; The pointer's shape over the window, one of the context's +CURSORS+.
  (cursor :arrow :type keyword)
  ;; The app's menus as they are in the menu bar (see SET-WINDOW-MENUS), and the menu bar made of
  ;; them, or NIL when it has none.
  (menus nil :type list)
  (menu-bar nil)
  (scale 1d0 :type double-float)
  ;; True once WM_MOUSELEAVE has been asked for, after the pointer came in.
  (tracking nil)
  ;; Where the pointer was last, in points.
  (x 0d0 :type double-float)
  (y 0d0 :type double-float)
  ;; The last press, to count clicks: when (in milliseconds), where (in pixels), which button and its
  ;; count.
  (press-time 0)
  (press-x 0)
  (press-y 0)
  (press-button nil)
  (clicks 0 :type (unsigned-byte 8)))

(defvar *windows* (make-hash-table)
  "The windows that are open, by their handle's address.")

(defvar *creating* nil
  "The window being made, which the messages Windows sends before CreateWindowExW returns are for.")

(defvar *dpi-aware* nil "True once the process has asked to be given real pixels.")

(defvar *told-app-id* nil "The app id the taskbar was told, if it was.")

(defun tell-app-id ()
  "Tell the taskbar which app this process is, if it has said (ALMIGHTY-BOLT:APP-ID), so that its
windows are grouped with its pinned icon. It has to be said before the first window is made."
  (let ((id (identity:app-id)))
    (when (and id (not (equal id *told-app-id*)))
      (win32:with-wide-string (wide id)
        (cffi:foreign-funcall "SetCurrentProcessExplicitAppUserModelID" :pointer wide :int32))
      (setf *told-app-id* id))))

;;; --- events ---

(declaim (inline signed-16))
(defun signed-16 (bits)
  (let ((n (ldb (byte 16 0) bits)))
    (if (logbitp 15 n) (- n #x10000) n)))

(defun modifiers (wparam)
  "The library's modifier bits for a mouse message whose WPARAM is MK_ flags; Alt and the Windows key
are not in them and are read from the keyboard's state."
  (logior (if (logtest wparam win32:+mk-shift+) event:+modifier-shift+ 0)
          (if (logtest wparam win32:+mk-control+) event:+modifier-control+ 0)
          (if (win32:key-down-p win32:+vk-menu+) event:+modifier-alt+ 0)
          (if (or (win32:key-down-p win32:+vk-lwin+) (win32:key-down-p win32:+vk-rwin+))
              event:+modifier-super+
              0)))

(defun key-modifiers ()
  "The library's modifier bits for a key message, from the keyboard's state when it was posted."
  (logior (if (win32:key-down-p win32:+vk-shift+) event:+modifier-shift+ 0)
          (if (win32:key-down-p win32:+vk-control+) event:+modifier-control+ 0)
          (if (win32:key-down-p win32:+vk-menu+) event:+modifier-alt+ 0)
          (if (or (win32:key-down-p win32:+vk-lwin+) (win32:key-down-p win32:+vk-rwin+))
              event:+modifier-super+
              0)))

(defun buttons (wparam)
  "The buttons down, as the library's bits (1 the primary, 2 the secondary, 4 the middle), from a
mouse message's MK_ flags."
  (logior (if (logtest wparam win32:+mk-lbutton+) 1 0)
          (if (logtest wparam win32:+mk-rbutton+) 2 0)
          (if (logtest wparam win32:+mk-mbutton+) 4 0)))

(defun deliver (window event)
  (funcall (window-event-handler window) event))

(defun pointer (window kind lparam wparam &key button (click-count 0))
  (let* ((scale (window-scale window))
         (x (/ (signed-16 lparam) scale))
         (y (/ (signed-16 (ash lparam -16)) scale)))
    (setf (window-x window) x
          (window-y window) y)
    (deliver window (event:make-pointer-event :timestamp (clock:now-ns) :kind kind :x x :y y
                                              :button button :buttons (buttons wparam)
                                              :modifiers (modifiers wparam) :click-count click-count))))

(defun count-click (window button lparam)
  "The click count of a press of BUTTON at LPARAM: one more than the last press's if it was of the
same button, near enough and soon enough to make a double click, and otherwise 1."
  (let ((now (get-internal-real-time))
        (x (signed-16 lparam))
        (y (signed-16 (ash lparam -16))))
    (setf (window-clicks window)
          (if (and (eql button (window-press-button window))
                   (<= (* (- now (window-press-time window)) 1000)
                       (* (win32:double-click-time) internal-time-units-per-second))
                   (<= (* 2 (abs (- x (window-press-x window)))) (win32:system-metric win32:+sm-cxdoubleclk+))
                   (<= (* 2 (abs (- y (window-press-y window)))) (win32:system-metric win32:+sm-cydoubleclk+)))
              (min 255 (1+ (window-clicks window)))
              1)
          (window-press-time window) now
          (window-press-x window) x
          (window-press-y window) y
          (window-press-button window) button)
    (window-clicks window)))

(defun press (window hwnd button lparam wparam)
  ;; The window has the pointer until the last button is let go, so a drag that leaves it goes on.
  (win32:set-capture hwnd)
  (pointer window :down lparam wparam :button button :click-count (count-click window button lparam)))

(defun release (window button lparam wparam)
  (when (zerop (buttons wparam))
    (win32:release-capture))
  (pointer window :up lparam wparam :button button :click-count (window-clicks window)))

(defun named-key (virtual-key)
  "The logical key of VIRTUAL-KEY if it is one that does not type (an arrow, Backspace, Return), as the
library names it, or NIL."
  (cond ((= virtual-key win32:+vk-back+) #\Backspace)
        ((= virtual-key win32:+vk-tab+) #\Tab)
        ((= virtual-key win32:+vk-return+) #\Return)
        ((= virtual-key win32:+vk-escape+) #\Escape)
        ((= virtual-key win32:+vk-prior+) event:+key-page-up+)
        ((= virtual-key win32:+vk-next+) event:+key-page-down+)
        ((= virtual-key win32:+vk-end+) event:+key-end+)
        ((= virtual-key win32:+vk-home+) event:+key-home+)
        ((= virtual-key win32:+vk-left+) event:+key-left+)
        ((= virtual-key win32:+vk-up+) event:+key-up+)
        ((= virtual-key win32:+vk-right+) event:+key-right+)
        ((= virtual-key win32:+vk-down+) event:+key-down+)
        ((= virtual-key win32:+vk-delete+) event:+key-delete-forward+)
        ((= virtual-key win32:+vk-insert+) event:+key-insert+)
        ((= virtual-key win32:+vk-apps+) event:+key-menu+)
        ((= virtual-key win32:+vk-f10+) event:+key-f10+)))

(defun typed-character (text)
  "The first character of TEXT if it is one a key puts into text, or NIL."
  (and text (plusp (length text)) (graphic-char-p (char text 0)) (char text 0)))

(defun key (window kind wparam lparam)
  "The key message for VIRTUAL-KEY (WPARAM) going KIND, :down or :up. Its logical key is what the key
types with Shift alone, as on macOS with Command held, so that Control-A is A and not U+0001. While
the app takes text, a key that types without Control, Alt or the Windows key (or with AltGr, which
Windows gives as Control and Alt, and which types) goes to the app as the text of the WM_CHAR that
follows, and not as a key, as a Mac's view gives it to the input method; a key that is a command (an
arrow, Return, a shortcut) goes as a key, and what it types after, if anything, is dropped."
  (let* ((scan (ldb (byte 8 16) lparam))
         (named (named-key wparam))
         (modifiers (key-modifiers))
         (logical (or named (typed-character (win32:key-text wparam scan :shift-only t))))
         (alt-gr (and (null named)
                      (event:modifier-down-p modifiers event:+modifier-control+)
                      (event:modifier-down-p modifiers event:+modifier-alt+)
                      (typed-character (win32:key-text wparam scan))))
         (typing (and (eq kind :down) (null named) logical
                      (funcall (window-text-input window))
                      (or alt-gr (not (event:command-modifiers-p modifiers)))))
         (shortcut (and (eq kind :down) (not typing) (menu-shortcut window logical modifiers))))
    (when (eq kind :down)
      (setf (window-drop-char window) (and logical (null named) (not typing))))
    (when shortcut
      ;; A menu's shortcut is its item, chosen, and not a key for the app, as a Mac's menu bar takes
      ;; it before the view.
      (deliver window (event:make-menu-event :timestamp (clock:now-ns)
                                             :menu (first shortcut) :item (second shortcut))))
    (unless (or typing shortcut)
      (deliver window (event:make-key-event :timestamp (clock:now-ns) :kind kind
                                            :physical-key (logior scan (if (logbitp 24 lparam) #x100 0))
                                            :logical-key logical
                                            :modifiers modifiers
                                            :repeat-p (and (eq kind :down) (logbitp 30 lparam)))))))

(defun menu-shortcut (window logical modifiers)
  "The menu title and item, as a list, whose shortcut is the key LOGICAL with MODIFIERS: Control and
the key, with Shift and Alt as the item says, and nothing else."
  (when (and (characterp logical)
             (event:modifier-down-p modifiers event:+modifier-control+)
             (not (event:modifier-down-p modifiers event:+modifier-super+)))
    (let ((bar (window-menu-bar window)))
      (when bar
        (loop :for (key shift option menu item) :in (menu:menu-bar-shortcuts bar)
              :when (and (char-equal key logical)
                         (eq (and shift t) (event:modifier-down-p modifiers event:+modifier-shift+))
                         (eq (and option t) (event:modifier-down-p modifiers event:+modifier-alt+)))
                :return (list menu item))))))

(defun set-window-menus (window menus)
  "Give WINDOW a menu bar of the app's own MENUS (a vector of each menu's title then its items, see
APP-MENU), or none if there are none, if they are not the ones it has. The window grows or shrinks by
the menu bar's height, so that the app keeps the size it had."
  (let ((menus (coerce (or menus #()) 'list))
        (hwnd (window-hwnd window)))
    (unless (equal menus (window-menus window))
      (multiple-value-bind (client-width client-height) (win32:client-size hwnd)
        (declare (ignore client-width))
        (let ((old (window-menu-bar window))
              (new (and menus (menu:make-menu-bar menus))))
          (cffi:foreign-funcall "SetMenu" :pointer hwnd :pointer (if new (menu:menu-bar-handle new) (cffi:null-pointer))
                                          :int32)
          (menu:destroy-menu old)
          (setf (window-menus window) (copy-tree menus)
                (window-menu-bar window) new)
          (multiple-value-bind (width height) (win32:client-size hwnd)
            (declare (ignore width))
            (unless (= height client-height)
              (multiple-value-bind (x y frame-width frame-height) (win32:window-rect hwnd)
                (win32:set-window-pos hwnd x y frame-width (+ frame-height (- client-height height))
                                      :activate nil)))))))))

(defun typed (window unit)
  "WM_CHAR's UNIT of UTF-16: text for the app if it takes text and the key was not given to it as a
key. Control characters (Backspace, Return, Control-A's U+0001) are keys, not text."
  (cond ((<= #xD800 unit #xDBFF) (setf (window-high-surrogate window) unit))
        ((or (window-drop-char window) (not (funcall (window-text-input window))))
         (setf (window-high-surrogate window) nil))
        (t
         (let ((code (if (and (<= #xDC00 unit #xDFFF) (window-high-surrogate window))
                         (+ #x10000 (ash (- (window-high-surrogate window) #xD800) 10) (- unit #xDC00))
                         unit)))
           (setf (window-high-surrogate window) nil)
           (when (and (>= code #x20) (/= code #x7F) (not (<= #xD800 code #xDFFF)))
             (deliver window (event:make-text-input-event :timestamp (clock:now-ns)
                                                          :text (string (code-char code)))))))))

(defun place-candidates (window)
  "Have the input method put its candidates where the app says the caret is, if it takes text."
  (multiple-value-bind (active x y width height) (funcall (window-text-input window))
    (when active
      (let ((scale (window-scale window)))
        (ime:place-candidates (window-hwnd window) (round (* x scale)) (round (* y scale))
                              (round (* width scale)) (round (* height scale)))))))

(defun composed (window lparam)
  "WM_IME_COMPOSITION, whose flags are LPARAM: what was committed, then what is being composed now,
as the app's composition events, in that order (an input method commits a clause and goes on
composing the next in one message). Committed text with no composition before it is text. Nothing of
it is the app's while the app takes no text (see FOLLOW-TEXT-INPUT), or while the composition is being
dropped (see END-COMPOSITION)."
  (multiple-value-bind (result text start length)
      (if (and (window-input-method window) (not (window-dropping window)))
          (ime:read-composition (window-hwnd window) lparam)
          (values nil nil 0 0))
    (when (and result (plusp (length result)))
      (let ((composing (window-composing window)))
        (setf (window-composing window) nil)
        (deliver window (if composing
                            (event:make-composition-event :timestamp (clock:now-ns) :kind :committed
                                                          :text result)
                            (event:make-text-input-event :timestamp (clock:now-ns) :text result)))))
    (when text
      (cond ((plusp (length text))
             (let ((started (not (window-composing window))))
               (setf (window-composing window) t)
               (deliver window (event:make-composition-event :timestamp (clock:now-ns)
                                                             :kind (if started :started :changed)
                                                             :text text :selection-start start
                                                             :selection-length length))))
            ;; Emptied: it is over, with nothing in it.
            ((window-composing window)
             (setf (window-composing window) nil)
             (deliver window (event:make-composition-event :timestamp (clock:now-ns) :kind :committed
                                                           :text "")))))
    (unless (window-dropping window)
      (place-candidates window))))

(defun composition-ended (window)
  "WM_IME_ENDCOMPOSITION: a composition that was not committed was dropped (Escape, or it was
cancelled), and is over with nothing in it."
  (when (window-composing window)
    (setf (window-composing window) nil)
    (deliver window (event:make-composition-event :timestamp (clock:now-ns) :kind :committed :text ""))))

(defun end-composition (window)
  "Have the input method drop what it is composing, if anything, with no event for it, as a Mac's is:
the text widget it was composing in has let it go, and it is not to go on in another, or with none.
An input method may commit instead (Microsoft's Japanese IME did, now and then), so nothing it says
while it is told is the app's. It says it before the call returns, a commit too. Call on the windows'
thread."
  (when (window-composing window)
    (setf (window-composing window) nil
          (window-dropping window) t)
    (unwind-protect (ime:cancel-composition (window-hwnd window))
      (setf (window-dropping window) nil))))

(defun follow-text-input (window)
  "After a frame: the window has the input method while the app takes text and not otherwise, and a
composition's candidates follow the caret. A composition is over by the time the app takes no text
(the frame ends it, see END-COMPOSITION), and nothing the input method says from then on is the app's.
Call on the windows' thread."
  (let ((active (and (funcall (window-text-input window)) t)))
    (unless (eq active (window-input-method window))
      (setf (window-input-method window) active)
      (ime:allow-input-method (window-hwnd window) active))
    (when (window-composing window)
      (place-candidates window))))

;;; --- dark or light ---

(defconstant +wm-settingchange+ #x001A)
(defconstant +rrf-rt-reg-dword+ #x00000010)
(defconstant +dwmwa-use-immersive-dark-mode+ 20)

(defun system-appearance ()
  "Whether the person has the system's apps dark or light (Settings, Personalization, Colours): the
AppsUseLightTheme value of the current user, :LIGHT when there is none, as on a Windows that was
never set."
  (cffi:with-foreign-objects ((value :uint32) (size :uint32))
    (setf (cffi:mem-ref value :uint32) 1
          (cffi:mem-ref size :uint32) 4)
    (cffi:with-foreign-strings ((key "Software\\Microsoft\\Windows\\CurrentVersion\\Themes\\Personalize"
                                     :encoding :utf-16le)
                                (name "AppsUseLightTheme" :encoding :utf-16le))
      ;; HKEY_CURRENT_USER is (LONG) #x80000001, widened with its sign.
      (if (and (zerop (cffi:foreign-funcall "RegGetValueW" :pointer (cffi:make-pointer #xFFFFFFFF80000001)
                                            :pointer key :pointer name :uint32 +rrf-rt-reg-dword+
                                            :pointer (cffi:null-pointer) :pointer value :pointer size
                                            :int32))
               (zerop (cffi:mem-ref value :uint32)))
          :dark
          :light))))

(defun take-appearance (window)
  "WINDOW takes the system's appearance: its title bar is drawn dark or light, and ON-APPEARANCE is
called if it changed."
  (let ((appearance (system-appearance)))
    (cffi:with-foreign-object (dark :int32)
      (setf (cffi:mem-ref dark :int32) (if (eq appearance :dark) 1 0))
      (cffi:foreign-funcall "DwmSetWindowAttribute" :pointer (window-hwnd window)
                                                    :uint32 +dwmwa-use-immersive-dark-mode+
                                                    :pointer dark :uint32 4 :int32))
    (unless (eq appearance (window-appearance window))
      (setf (window-appearance window) appearance)
      (funcall (window-on-appearance window) appearance))))

(defun colour-set-changed-p (lparam)
  "True if WM_SETTINGCHANGE's LPARAM names the setting of dark and light (\"ImmersiveColorSet\")."
  (and (/= lparam 0)
       (string= (cffi:foreign-string-to-lisp (cffi:make-pointer (ldb (byte 64 0) lparam)) :encoding :utf-16le
                                                                                         :max-chars 32)
                "ImmersiveColorSet")))

(defun wheel (window hwnd wparam lparam across)
  "A wheel event for WM_MOUSEWHEEL (or, ACROSS, WM_MOUSEHWHEEL), in lines. Its position is on the
screen, not in the window. Turning the wheel away from the person scrolls up, which moves the content
down, a positive DY; tilting it right moves the content left, a negative DX."
  (multiple-value-bind (x y) (win32:screen-to-client hwnd (signed-16 lparam) (signed-16 (ash lparam -16)))
    (let ((lines (/ (signed-16 (ash wparam -16)) (float win32:+wheel-delta+ 1d0)))
          (scale (window-scale window)))
      (deliver window (event:make-wheel-event :timestamp (clock:now-ns)
                                              :x (/ x scale) :y (/ y scale)
                                              :dx (if across (- lines) 0d0)
                                              :dy (if across 0d0 lines)
                                              :precise-p nil
                                              :modifiers (modifiers wparam))))))

;;; --- the pointer's shape ---

(defun cursor-id (cursor)
  "The system cursor (an IDC_ number) for CURSOR, one of the context's +CURSORS+. Windows has no open
and closed hand, and the cursor that moves things stands for both."
  (ecase cursor
    (:arrow 32512)
    (:text 32513)
    (:crosshair 32515)
    (:pointing-hand 32649)
    ((:open-hand :closed-hand) 32646)
    (:not-allowed 32648)
    (:resize-left-right 32644)
    (:resize-up-down 32645)))

(defun show-cursor (window)
  (cffi:foreign-funcall "SetCursor"
                        :pointer (cffi:foreign-funcall "LoadCursorW" :pointer (cffi:null-pointer)
                                                       :pointer (cffi:make-pointer
                                                                 (cursor-id (window-cursor window)))
                                                       :pointer)
                        :pointer))

(defun set-window-cursor (window cursor)
  "Give the pointer the shape CURSOR over WINDOW: at once if it is over it now, and whenever it comes
over it after (WM_SETCURSOR)."
  (unless (eq cursor (window-cursor window))
    (setf (window-cursor window) cursor)
    (when (window-tracking window)
      (show-cursor window))))

;;; --- the window procedure ---

(defun handle-message (window hwnd message wparam lparam)
  "Answer MESSAGE for WINDOW, returning the message's result."
  (macrolet ((default () '(win32:def-window-proc hwnd message wparam lparam)))
    (cond
      ((= message win32:+wm-paint+)
       ;; Painted first, so that a frame asked for while this one is made is not lost.
       (win32:validate hwnd)
       (funcall (window-on-paint window))
       0)
      ;; The frame covers the window: nothing to erase, which would flicker.
      ((= message win32:+wm-erasebkgnd+) 1)
      ((= message win32:+wm-size+)
       (unless (= wparam 1)              ; SIZE_MINIMIZED
         (let ((scale (window-scale window)))
           (deliver window (event:make-resize-event :timestamp (clock:now-ns)
                                                    :width (/ (ldb (byte 16 0) lparam) scale)
                                                    :height (/ (ldb (byte 16 16) lparam) scale))))
         (win32:invalidate hwnd))
       0)
      ((= message win32:+wm-dpichanged+)
       ;; The window moved to a screen of another scale: it takes the size Windows suggests, which
       ;; keeps its size in points.
       (setf (window-scale window) (/ (ldb (byte 16 0) wparam) 96d0))
       (multiple-value-bind (x y width height) (win32:rect-at (cffi:make-pointer (ldb (byte 64 0) lparam)))
         (win32:set-window-pos hwnd x y width height :activate nil))
       (deliver window (event:make-scale-event :timestamp (clock:now-ns) :scale (window-scale window)))
       0)
      ((= message win32:+wm-setfocus+)
       (deliver window (event:make-focus-event :timestamp (clock:now-ns) :focused-p t))
       0)
      ((= message win32:+wm-killfocus+)
       (deliver window (event:make-focus-event :timestamp (clock:now-ns) :focused-p nil))
       0)
      ((= message win32:+wm-mousemove+)
       (unless (window-tracking window)
         (win32:track-mouse-leave hwnd)
         (setf (window-tracking window) t)
         (pointer window :enter lparam wparam))
       (pointer window :move lparam wparam)
       0)
      ((= message win32:+wm-mouseleave+)
       (setf (window-tracking window) nil)
       (deliver window (event:make-pointer-event :timestamp (clock:now-ns) :kind :leave
                                                 :x (window-x window) :y (window-y window)))
       0)
      ((= message win32:+wm-lbuttondown+) (press window hwnd 0 lparam wparam) 0)
      ((= message win32:+wm-rbuttondown+) (press window hwnd 1 lparam wparam) 0)
      ((= message win32:+wm-mbuttondown+) (press window hwnd 2 lparam wparam) 0)
      ((= message win32:+wm-lbuttonup+) (release window 0 lparam wparam) 0)
      ((= message win32:+wm-rbuttonup+) (release window 1 lparam wparam) 0)
      ((= message win32:+wm-mbuttonup+) (release window 2 lparam wparam) 0)
      ((= message win32:+wm-mousewheel+) (wheel window hwnd wparam lparam nil) 0)
      ((= message win32:+wm-mousehwheel+) (wheel window hwnd wparam lparam t) 0)
      ;; Over the client area the pointer has the app's shape; over the frame, Windows's.
      ((and (= message win32:+wm-setcursor+) (= (ldb (byte 16 0) lparam) win32:+htclient+))
       (show-cursor window)
       1)
      ;; A key the input method took: it is the composition's, not the app's.
      ((and (= message win32:+wm-keydown+) (= wparam ime:+vk-processkey+)) 0)
      ((= message win32:+wm-keydown+) (key window :down wparam lparam) 0)
      ((= message win32:+wm-keyup+) (key window :up wparam lparam) 0)
      ;; With Alt (and F10): the app has the key, and Windows too, for Alt-F4 and Alt-Space. Alt let
      ;; go of by itself is not Windows's: it would enter the menu, which a window with no menu bar
      ;; does not show, and the next key would go to it and not to the app.
      ((= message win32:+wm-syskeydown+) (key window :down wparam lparam) (default))
      ;; With a menu bar, Alt let go of and F10 go to it, as in any Windows program.
      ((= message win32:+wm-syskeyup+) (key window :up wparam lparam) (if (window-menu-bar window) (default) 0))
      ((= message win32:+wm-char+) (typed window (ldb (byte 16 0) wparam)) 0)
      ;; An input method's composition, which the window draws (in the field), with the candidates by
      ;; the caret. WM_IME_COMPOSITION is not Windows's: it would type what is committed again, as
      ;; WM_IME_CHAR.
      ((= message ime:+wm-ime-setcontext+)
       (win32:def-window-proc hwnd message wparam (ime:without-composition-window wparam lparam)))
      ((= message ime:+wm-ime-startcomposition+) (place-candidates window) 0)
      ((= message ime:+wm-ime-composition+) (composed window lparam) 0)
      ((= message ime:+wm-ime-endcomposition+) (composition-ended window) 0)
      ;; What Alt and a key type: the window has no menu for it to choose in, so Windows would beep,
      ;; except Alt-Space, its window menu.
      ;; With a menu bar, Alt and a letter open the menu whose title it begins.
      ((= message win32:+wm-syschar+) (if (or (= wparam win32:+vk-space+) (window-menu-bar window)) (default) 0))
      ;; An item of the menu bar was chosen.
      ((and (= message win32:+wm-command+) (zerop (ldb (byte 16 16) wparam)) (window-menu-bar window))
       (let ((items (menu:menu-bar-items (window-menu-bar window)))
             (index (- (ldb (byte 16 0) wparam) menu:+first-command+)))
         (when (< -1 index (length items))
           (deliver window (event:make-menu-event :timestamp (clock:now-ns)
                                                  :menu (car (svref items index))
                                                  :item (cdr (svref items index))))))
       0)
      ;; The person made the system's apps dark or light.
      ((and (= message +wm-settingchange+) (colour-set-changed-p lparam))
       (take-appearance window)
       (default))
      ((= message win32:+wm-getobject+)
       (or (funcall (window-get-object window) wparam lparam) (default)))
      ((= message win32:+wm-close+)
       (win32:destroy-window hwnd)
       0)
      ((= message win32:+wm-destroy+)
       ;; DestroyWindow destroyed its menu bar too.
       (setf (window-menu-bar window) nil)
       (unwind-protect (funcall (window-on-close window))
         (remhash (win32:hwnd-key hwnd) *windows*))
       0)
      (t (default)))))

(defun report (condition message)
  (let ((*print-pretty* nil))
    (format *error-output* "~&Error in a window's message #x~x: ~a~%" message condition))
  (finish-output *error-output*))

(cffi:defcallback window-procedure :int64 ((hwnd :pointer) (message :uint32) (wparam :uint64) (lparam :int64))
  (let ((window (or (gethash (win32:hwnd-key hwnd) *windows*)
                    ;; The first messages come while CreateWindowExW is making the window.
                    (when *creating*
                      (setf (window-hwnd *creating*) hwnd
                            (gethash (win32:hwnd-key hwnd) *windows*) *creating*)))))
    (if (null window)
        (win32:def-window-proc hwnd message wparam lparam)
        (handler-case (handle-message window hwnd message wparam lparam)
          (error (condition)
            (report condition message)
            (win32:def-window-proc hwnd message wparam lparam))))))

;;; --- making, showing and closing a window ---

(defun make-window (&key (title "almighty-bolt") (width 800) (height 600) event-handler on-paint on-close
                      text-input get-object on-appearance)
  "A window, not shown yet, whose client area is WIDTH by HEIGHT points, called TITLE. EVENT-HANDLER is
called with each of its events, ON-PAINT with no arguments when it is to be drawn, ON-CLOSE when it
has been destroyed, TEXT-INPUT, with no arguments, to ask whether the app takes text, GET-OBJECT
with WM_GETOBJECT's wparam and lparam, for its result or NIL (see WINDOW-GET-OBJECT), and
ON-APPEARANCE with :DARK or :LIGHT when the system's apps change to it (WINDOW-APPEARANCE is what it
is when the window is made). Call on the windows' thread."
  (unless *dpi-aware*
    (win32:set-process-dpi-aware)
    (setf *dpi-aware* t))
  (tell-app-id)
  (win32:register-class "AlmightyBoltWindow" (cffi:callback window-procedure))
  (let* ((window (%make-window :event-handler (or event-handler (constantly nil))
                               :on-paint (or on-paint (constantly nil))
                               :on-close (or on-close (constantly nil))
                               :text-input (or text-input (constantly nil))
                               :get-object (or get-object (constantly nil))
                               :appearance (system-appearance)))
         (hwnd (let ((*creating* window))
                 (win32:create-window "AlmightyBoltWindow" title))))
    (setf (window-hwnd window) hwnd
          (gethash (win32:hwnd-key hwnd) *windows*) window
          (window-scale window) (/ (win32:window-dpi hwnd) 96d0))
    ;; Its title bar has the appearance it has now; ON-APPEARANCE is called for changes from here on.
    (take-appearance window)
    (setf (window-on-appearance window) (or on-appearance (constantly nil)))
    (multiple-value-bind (x y) (win32:window-rect hwnd)
      (multiple-value-bind (frame-width frame-height)
          (win32:adjust-window-rect (round (* width (window-scale window)))
                                    (round (* height (window-scale window)))
                                    (win32:window-dpi hwnd))
        (win32:set-window-pos hwnd x y frame-width frame-height :activate nil)))
    window))

(defun window-pixel-size (window)
  "The width and height of WINDOW's client area, in pixels, as two values."
  (win32:client-size (window-hwnd window)))

;;; Where a window opens: as on macOS (src/platform/macos/window.lisp), its PLACEMENT is a property
;;; list. :TOP, :LEFT, :BOTTOM and :RIGHT are points from that edge of the screen's work area (the
;;; screen without the taskbar); :BESIDE is a window it opens next to on its :SIDE, :GAP points away, or
;;; on the other side if there is no room; :CASCADE is a window it opens below and to the right of.
;;; Wherever it goes, it is kept on the screen. Windows counts down from the top left of the primary
;;; screen, in pixels.

(defconstant +cascade-step+ 24 "How far down and right of the window before a new one opens, in points.")

(defun place-window (window placement)
  (destructuring-bind (&key top left bottom right beside (side :right) (gap 12) cascade) placement
    (let ((hwnd (window-hwnd window))
          (scale (window-scale window)))
      (multiple-value-bind (vx vy vw vh) (win32:work-area)
        (multiple-value-bind (fx fy w h) (win32:window-rect hwnd)
          (declare (ignore fx fy))
          (let ((gap (round (* gap scale)))
                (tx (+ vx (floor (- vw w) 2)))
                (ty (+ vy (floor (- vh h) 2))))
            (cond
              (beside
               (multiple-value-bind (ox oy ow oh) (win32:window-rect (window-hwnd beside))
                 (flet ((fits-p (x y) (and (<= vx x) (<= (+ x w) (+ vx vw)) (<= vy y) (<= (+ y h) (+ vy vh)))))
                   (let ((spots (list :right (list (+ ox ow gap) oy)
                                      :left (list (- ox gap w) oy)
                                      :below (list ox (+ oy oh gap))
                                      :above (list ox (- oy gap h))))
                         (other-side (ecase side
                                       (:right :left) (:left :right) (:below :above) (:above :below))))
                     (destructuring-bind (x y) (cond ((apply #'fits-p (getf spots side)) (getf spots side))
                                                     ((apply #'fits-p (getf spots other-side))
                                                      (getf spots other-side))
                                                     (t (getf spots side)))
                       (setf tx x ty y))))))
              (cascade
               (multiple-value-bind (ox oy) (win32:window-rect (window-hwnd cascade))
                 (let ((step (round (* +cascade-step+ scale))))
                   (setf tx (+ ox step) ty (+ oy step)))))
              (t
               (cond (left (setf tx (+ vx (round (* left scale)))))
                     (right (setf tx (- (+ vx vw) (round (* right scale)) w))))
               (cond (top (setf ty (+ vy (round (* top scale)))))
                     (bottom (setf ty (- (+ vy vh) (round (* bottom scale)) h))))))
            (setf tx (max vx (min tx (- (+ vx vw) w)))
                  ty (max vy (min ty (- (+ vy vh) h))))
            (win32:set-window-pos hwnd tx ty w h :activate nil)))))))

(defun show-window (window &optional placement)
  "Put WINDOW where PLACEMENT says and show it in front. Call on the windows' thread."
  (place-window window placement)
  (win32:show-window (window-hwnd window))
  (win32:set-foreground-window (window-hwnd window)))

(defun close-window (window)
  "Close WINDOW as its close button would. Safe from any thread."
  (win32:post-message (window-hwnd window) win32:+wm-close+))

(defun destroy-window-now (window)
  "Destroy WINDOW now, if it has not been. Call on the windows' thread."
  (let ((hwnd (window-hwnd window)))
    (when (and hwnd (win32:window-p hwnd))
      (win32:destroy-window hwnd))))
