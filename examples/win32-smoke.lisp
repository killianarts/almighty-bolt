;;;; Check, in a real window on Windows, what the Win32 platform gives the host: a window of the size
;;;; asked for, in points at the screen's scale; a frame drawn into its swap chain, read back; no frames
;;;; while nothing is asked for, and one when another thread asks; the mouse's presses, clicks and
;;;; wheel at the right points; a resize; keys pressed (through SendInput, as a keyboard would) in a
;;;; text field, with Control as the key of shortcuts and of moving by a word, and AltGr typing; an
;;;; input method's composition (Japanese, which the person signed in must have as an input language),
;;;; also left behind by the keyboard going to another field; copy and paste through the system's
;;;; clipboard; the pointer's shape over a field and off it; an image file read;the Save and Open dialogs, answered with keys; the app's menus in the window's menu
;;;; bar, chosen by their shortcuts, the mouse's message and the keyboard; what UI Automation reads of
;;;; a window and does to it, from another process, as Narrator does; the app
;;;; made again when code is compiled; work handed to the windows' thread; and the loop stopping when
;;;; the window closes, and starting again. From the
;;;; repository root, on the desktop of a person who is signed in (a session over SSH has no desktop):
;;;;   sbcl --non-interactive --no-sysinit --no-userinit --load examples/win32-smoke.lisp
;;;; It says "The Win32 check passed" when every check holds, and exits with 1 when one does not.

(require :asdf)
(asdf:initialize-source-registry
 (list :source-registry (list :tree (uiop:getcwd)) :ignore-inherited-configuration))
(asdf:load-system "almighty-bolt")
(asdf:load-system "almighty-bolt-almighty")

(defpackage #:almighty-bolt-examples/win32-smoke
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:host #:almighty-bolt/host)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:event #:almighty-bolt/event)
                    (#:ring #:almighty-bolt/ring)
                    (#:atlas #:almighty-bolt/render/d3d11/glyph-atlas)
                    (#:dl #:almighty-bolt/display-list)
                    (#:image #:almighty-bolt/image)
                    (#:win32 #:almighty-bolt/platform/windows/win32)
                    (#:window #:almighty-bolt/platform/windows/window)
                    (#:clipboard #:almighty-bolt/platform/windows/clipboard)
                    (#:ime #:almighty-bolt/platform/windows/ime)
                    (#:device #:almighty-bolt/render/d3d11/device)
                    (#:renderer #:almighty-bolt/render/d3d11/renderer)
                    (#:windows-host #:almighty-bolt/platform/windows/host)
                    (#:screen-reader #:almighty-bolt/screen-reader)))

(in-package #:almighty-bolt-examples/win32-smoke)

(defvar *failures* 0)

(defun check (what ok &optional detail)
  (unless ok (incf *failures*))
  (format t "~&~:[FAIL~;ok  ~] ~a~@[ (~a)~]~%" ok what detail)
  (finish-output)
  ok)

(defun wait-for (predicate &optional (seconds 5))
  (let ((end (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop
      (when (funcall predicate) (return t))
      (when (> (get-internal-real-time) end) (return nil))
      (sleep 0.01))))

;;; The app: it draws nothing (the window is cleared to *CLEAR-COLOR*) and keeps the events it is
;;; given.

(defclass probe (app-instance:app-instance)
  ((generation :initarg :generation :reader generation)
   (events :initform '() :accessor events)))

(defmethod app-instance:handle-event ((probe probe) event)
  (push event (events probe))
  nil)

(defvar *green* (image:make-image 4 4 (let ((pixels (make-array 64 :element-type '(unsigned-byte 8))))
                                         (dotimes (i 16 pixels)
                                           (replace pixels '(0 200 0 255) :start1 (* 4 i)))))
  "An image of four by four green pixels, at one pixel a point.")

(defparameter *label* "Hello, Windows"
  "The words the app draws, in white in the system's font at 20 points, from 10 points in and with
their baseline 70 points down.")

(defmethod app-instance:frame ((probe probe) context display-list)
  ;; A rectangle from 10, 10 to 50, 30 and the image from 60, 10 to 80, 30, in points, on the clear
  ;; colour, and the label under them.
  (dl:push-rect display-list 10 10 40 20 (dl:pack-color 200 40 90))
  (app-instance:context-push-image context display-list *green* 60 10 20 20)
  (app-instance:context-push-text context display-list (app-instance:context-font context "System" 20)
                                  *label* 10 70 (dl:pack-color 255 255 255))
  nil)

(defun label-box (host)
  "The box the label was measured to fill, in pixels: left, top, right and bottom."
  (let* ((context (host:host-context host))
         (scale (app-instance:context-scale context)))
    (multiple-value-bind (width ascent descent)
        (app-instance:context-measure context (app-instance:context-font context "System" 20) *label*)
      (list (floor (* 10 scale)) (floor (* (- 70 ascent) scale))
            (ceiling (* (+ 10 width) scale)) (ceiling (* (+ 70 descent) scale))))))

(defun rgb-at (pixels width x y)
  "The red, green and blue of the pixel at X, Y of PIXELS (blue, green, red, alpha), as a list."
  (let ((i (* 4 (+ x (* y width)))))
    (list (aref pixels (+ i 2)) (aref pixels (+ i 1)) (aref pixels i))))

(defun frames (host)
  (ring:frame-ring-total (host:host-ring host)))

(defun latest (host type &optional (test (constantly t)))
  (find-if (lambda (event) (and (typep event type) (funcall test event)))
           (events (host:host-app host))))

(defun hwnd (host)
  (window:window-hwnd (windows-host:win-host-window host)))

(defun lparam (x y)
  (logior (ldb (byte 16 0) x) (ash (ldb (byte 16 0) y) 16)))

(defun at-rest-p (host)
  "True if HOST makes no frame for half a second with nothing asked of it."
  (host:wait-for-idle host)
  (let ((before (frames host)))
    (sleep 0.5)
    (= before (frames host))))

;;; The keyboard, as a person's: SendInput puts keys in the input of the window in front, and Windows
;;; makes the messages of them, WM_CHAR and the modifiers' state included, as it does of a keyboard's.

(defvar *field-text* "" "What the text field of the typing app holds, as of its last frame.")
(defvar *saves* 0 "How many times the typing app's Control-S shortcut was pressed.")

(defun make-typing-app ()
  (let ((text ""))
    (lambda ()
      (bolt:column (:gap 8)
        (setf text (bolt:text-field text :id :field :width 300))
        (setf *field-text* text)
        (when (bolt:shortcut #\s :shortcut)
          (incf *saves*))))))

(defun send-keys (&rest strokes)
  "Press and let go of keys, each stroke a virtual key or a list of them (held, in order, then let go
of in the opposite order), as a keyboard would."
  (let ((inputs '()))
    (dolist (stroke strokes)
      (let ((keys (if (listp stroke) stroke (list stroke))))
        (dolist (key keys) (push (list key nil) inputs))
        (dolist (key (reverse keys)) (push (list key t) inputs))))
    (setf inputs (nreverse inputs))
    ;; INPUT is 40 bytes on a 64-bit Windows: its type, then KEYBDINPUT at 8: wVk, wScan, dwFlags,
    ;; time and dwExtraInfo.
    (cffi:with-foreign-object (buffer :uint8 (* 40 (length inputs)))
      (dotimes (i (* 40 (length inputs))) (setf (cffi:mem-aref buffer :uint8 i) 0))
      (loop :for (key up) :in inputs
            :for at :from 0 :by 40
            :do (let ((extended (member key '(#x21 #x22 #x23 #x24 #x25 #x26 #x27 #x28 #x2E #xA5))))
                  (setf (cffi:mem-ref buffer :uint32 at) 1
                        (cffi:mem-ref buffer :uint16 (+ at 8)) key
                        (cffi:mem-ref buffer :uint16 (+ at 10))
                        (cffi:foreign-funcall "MapVirtualKeyW" :uint32 key :uint32 0 :uint32)
                        (cffi:mem-ref buffer :uint32 (+ at 12))
                        (logior (if extended 1 0) (if up 2 0)))))
      (cffi:foreign-funcall "SendInput" :uint32 (length inputs) :pointer buffer :int32 40 :uint32))))

(defun type-letters (string)
  "Type STRING, of lowercase letters and spaces, as keys."
  (apply #'send-keys (map 'list (lambda (c) (if (char= c #\Space) #x20 (char-code (char-upcase c)))) string)))

(defun bring-to-front (hwnd)
  "Make HWND the window in front, which has the keyboard. Windows lets a process do so only after
input, so a press of Alt comes first."
  (send-keys #x12)
  (cffi:foreign-funcall "SetForegroundWindow" :pointer hwnd :int32)
  (wait-for (lambda () (cffi:pointer-eq (cffi:foreign-funcall "GetForegroundWindow" :pointer) hwnd))))

(defun pointer-to (hwnd x y)
  "Move the pointer, the person's, to X, Y pixels in HWND's client area."
  (cffi:with-foreign-object (point :int32 2)
    (setf (cffi:mem-aref point :int32 0) x (cffi:mem-aref point :int32 1) y)
    (cffi:foreign-funcall "ClientToScreen" :pointer hwnd :pointer point :int32)
    (cffi:foreign-funcall "SetCursorPos" :int32 (cffi:mem-aref point :int32 0)
                                         :int32 (cffi:mem-aref point :int32 1) :int32)))

(defun cursor-shown-p (id)
  "True if the pointer has the system's cursor ID (an IDC_ number) now."
  ;; CURSORINFO: cbSize, flags, then the cursor at 8 and the point.
  (cffi:with-foreign-object (info :uint8 24)
    (setf (cffi:mem-ref info :uint32 0) 24)
    (cffi:foreign-funcall "GetCursorInfo" :pointer info :int32)
    (cffi:pointer-eq (cffi:mem-ref info :pointer 8)
                     (cffi:foreign-funcall "LoadCursorW" :pointer (cffi:null-pointer)
                                                         :pointer (cffi:make-pointer id) :pointer))))

(defun raw-clipboard ()
  "The clipboard's text as other programs read it, line ends and all."
  (when (/= 0 (cffi:foreign-funcall "OpenClipboard" :pointer (cffi:null-pointer) :int32))
    (unwind-protect
         (let ((handle (cffi:foreign-funcall "GetClipboardData" :uint32 13 :pointer)))
           (unless (cffi:null-pointer-p handle)
             (prog1 (cffi:foreign-string-to-lisp (cffi:foreign-funcall "GlobalLock" :pointer handle :pointer)
                                                 :encoding :utf-16le)
               (cffi:foreign-funcall "GlobalUnlock" :pointer handle :int32))))
      (cffi:foreign-funcall "CloseClipboard" :int32))))

(defun send-text (string)
  "Type STRING as characters (KEYEVENTF_UNICODE), whatever keys the layout has for them."
  (cffi:with-foreign-object (buffer :uint8 (* 80 (length string)))
    (dotimes (i (* 80 (length string))) (setf (cffi:mem-aref buffer :uint8 i) 0))
    (loop :for c :across string
          :for at :from 0 :by 80
          :do (dolist (up '(0 2))
                (let ((at (+ at (* 20 up))))
                  (setf (cffi:mem-ref buffer :uint32 at) 1
                        (cffi:mem-ref buffer :uint16 (+ at 10)) (char-code c)
                        (cffi:mem-ref buffer :uint32 (+ at 12)) (logior 4 up)))))
    (cffi:foreign-funcall "SendInput" :uint32 (* 2 (length string)) :pointer buffer :int32 40 :uint32)))

(defvar *ask* nil "The dialog the dialogs app is to ask for on its next frame: :open or :save.")
(defvar *chosen* nil "What the dialogs app's last dialog gave back.")
(defparameter *save-name* (namestring (merge-pathnames "bolt-smoke-save" (uiop:temporary-directory))))

(defun make-dialogs-app ()
  (lambda ()
    (let ((opened (bolt:open-file-dialog :id :open :show (eq *ask* :open) :types '("png")))
          (saved (bolt:save-file-dialog :id :save :show (eq *ask* :save) :types '("txt")
                                        :name (substitute #\\ #\/ *save-name*))))
      (setf *ask* nil)
      (when (or opened saved)
        (setf *chosen* (or opened saved)))
      (bolt:label "Dialogs" :id :dialogs))))

(defun dialog-in-front-p (hwnd)
  "True if a dialog of the system's (class #32770) is in front, and not HWND."
  (let ((front (cffi:foreign-funcall "GetForegroundWindow" :pointer)))
    (and (not (cffi:pointer-eq front hwnd))
         (cffi:with-foreign-object (name :uint16 64)
           (let ((count (cffi:foreign-funcall "GetClassNameW" :pointer front :pointer name :int32 64 :int32)))
             (string= "#32770" (cffi:foreign-string-to-lisp name :count (* 2 count) :encoding :utf-16le)))))))

(defun check-file-dialogs ()
  (let* ((host (bolt:open-window #'make-dialogs-app :title "Win32 dialogs" :width 300 :height 100))
         (hwnd (hwnd host))
         (fixture (asdf:system-relative-pathname "almighty-bolt" "t/fixtures/images/test-image@2x.png")))
    (flet ((ask (kind)
             (setf *chosen* :none *ask* kind)
             (host:request-host-frame host)
             (wait-for (lambda () (dialog-in-front-p hwnd)) 10)))
      (check "the dialogs window opens, in front" (and (host:wait-for-first-frame host) (bring-to-front hwnd)))
      (check "the Save dialog opens in front of it, after the frame" (ask :save))
      (sleep 0.5)
      (send-keys #x0D)
      (check "and Return there gives back the name offered, with the first type's extension"
             (wait-for (lambda () (equal *chosen* (format nil "~a.txt" (substitute #\\ #\/ *save-name*)))) 10)
             *chosen*)
      (check "the Open dialog opens" (ask :open))
      (sleep 0.5)
      (send-text (substitute #\\ #\/ (namestring fixture)))
      (send-keys #x0D)
      (check "and the path typed there comes back"
             (wait-for (lambda () (and (stringp *chosen*) (equal (truename *chosen*) (truename fixture)))) 10)
             *chosen*)
      (check "the Open dialog opens again" (ask :open))
      ;; In front is not yet ready for keys: its folder view is still being filled.
      (sleep 0.5)
      (send-keys #x1B)
      (check "and Escape cancels it: the window is in front again, and nothing comes back"
             (and (wait-for (lambda () (cffi:pointer-eq (cffi:foreign-funcall "GetForegroundWindow" :pointer) hwnd)) 10)
                  (progn (sleep 0.3) (eq *chosen* :none)))
             *chosen*))
    (bolt:close-window host)))

(defvar *menu-chosen* nil "The item of the menus app's File menu last chosen.")
(defvar *menu-key-heard* 0 "How many times the menus app saw Control-S as a shortcut of its own.")

(defun make-menus-app ()
  (lambda ()
    (let ((chosen (bolt:app-menu "File" '(("Save" :key #\s) :separator ("Close & Quit")))))
      (when chosen
        (setf *menu-chosen* chosen))
      (when (bolt:shortcut #\s :shortcut)
        (incf *menu-key-heard*))
      (bolt:label "Menus" :id :menus))))

(defun menu-string (menu position)
  (cffi:with-foreign-object (text :uint16 64)
    (let ((count (cffi:foreign-funcall "GetMenuStringW" :pointer menu :uint32 position :pointer text
                                                        :int32 64 :uint32 #x400 :int32)))
      (cffi:foreign-string-to-lisp text :count (* 2 count) :encoding :utf-16le))))

(defun check-menus ()
  (let* ((host (bolt:open-window #'make-menus-app :title "Win32 menus" :width 300 :height 100))
         (hwnd (hwnd host))
         (scale (window:window-scale (windows-host:win-host-window host))))
    (flet ((bar () (cffi:foreign-funcall "GetMenu" :pointer hwnd :pointer))
           (chosen (item) (wait-for (lambda () (equal *menu-chosen* item)) 5)))
      (check "the menus window opens, in front" (and (host:wait-for-first-frame host) (bring-to-front hwnd)))
      (check "its menu bar has the app's menu, after the first frame"
             (wait-for (lambda () (not (cffi:null-pointer-p (bar))))))
      (let ((popup (cffi:foreign-funcall "GetSubMenu" :pointer (bar) :int32 0 :pointer)))
        (check "called File, with its items, the shortcut written as Windows writes it"
               (equal (list (menu-string (bar) 0) (menu-string popup 0) (menu-string popup 2))
                      (list "File" (format nil "Save~cCtrl+S" #\Tab) "Close && Quit"))
               (list (menu-string (bar) 0) (menu-string popup 0) (menu-string popup 2)))
        (check "the window grew by the menu bar: the app has the size asked for"
               (wait-for (lambda () (multiple-value-bind (width height) (window:window-pixel-size
                                                                         (windows-host:win-host-window host))
                                      (and (= width (round (* 300 scale))) (= height (round (* 100 scale)))))))
               (multiple-value-list (window:window-pixel-size (windows-host:win-host-window host))))
        ;; BRING-TO-FRONT pressed Alt, and Alt let go of in a window with a menu bar goes to the
        ;; menu bar, as in any Windows program: Escape leaves it.
        (send-keys #x1B)
        (sleep 0.2)
        (send-keys '(#x11 #x53))
        (check "Control-S chooses Save, and is not a key for the app"
               (and (chosen "Save") (progn (sleep 0.3) (zerop *menu-key-heard*)))
               (list *menu-chosen* *menu-key-heard*))
        (win32:post-message hwnd win32:+wm-command+
                            (cffi:foreign-funcall "GetMenuItemID" :pointer popup :int32 2 :uint32) 0)
        (check "an item chosen from the menu reaches the app by its name" (chosen "Close & Quit") *menu-chosen*))
      (setf *menu-chosen* nil)
      (send-keys #x79)
      (sleep 0.3)
      (send-keys #x28)
      (sleep 0.3)
      (send-keys #x0D)
      (check "F10, Down and Return choose the first item from the keyboard" (chosen "Save") *menu-chosen*))
    (bolt:close-window host)))

(defvar *reader-count* 0 "How many times the reading app's Count button was pressed.")
(defvar *reader-loud* nil)
(defvar *reader-level* 25d0)
(defvar *reader-pick* 0)
(defvar *reader-name* "Ada")
(defvar *reader-colour* 0)
(defvar *reader-menu* nil "What was chosen in the reading app's context menu.")

(defun make-reading-app ()
  (lambda ()
    (bolt:column (:gap 8)
      (bolt:label (princ-to-string *reader-count*) :id :count :live t)
      (when (bolt:button "Count" :id :count-button)
        (incf *reader-count*))
      (setf *reader-loud* (bolt:checkbox "Loud" *reader-loud* :id :loud))
      (setf *reader-level* (bolt:slider *reader-level* 0 100 :id :level))
      (setf *reader-pick* (bolt:choice '("Low" "High") *reader-pick* :id :pick))
      (setf *reader-name* (bolt:text-field *reader-name* :id :name :width 200))
      (bolt:button "Off" :id :off :enabled nil)
      (setf *reader-colour* (bolt:dropdown '("Red" "Green") *reader-colour* :id :colour))
      ;; A thing a secondary press opens a menu on, as a dock's tab is.
      (let ((chosen (bolt:context-menu (:id :tab-area :items '("Rename" "Remove"))
                      (bolt:button "Tab" :id :tab))))
        (when chosen (setf *reader-menu* chosen)))
      ;; Last, so that nothing moves when it goes.
      (when (zerop *reader-count*)
        (bolt:label "Soon gone" :id :gone)))))

(defparameter *reading-script* "
param([long]$hwnd)
Add-Type -AssemblyName UIAutomationClient
Add-Type -AssemblyName UIAutomationTypes
$ErrorActionPreference = 'Stop'
$A = [System.Windows.Automation.AutomationElement]
$walker = [System.Windows.Automation.TreeWalker]::RawViewWalker
$win = $A::FromHandle([IntPtr]$hwnd)
function Walk($e, $depth) {
  $c = $walker.GetFirstChild($e)
  while ($c -ne $null) {
    $p = $c.Current
    $r = $p.BoundingRectangle
    $patterns = ($c.GetSupportedPatterns() | ForEach-Object { $_.ProgrammaticName -replace 'PatternIdentifiers.Pattern','' }) -join ','
    'node|{0}|{1}|{2}|{3}|{4}|{5},{6},{7},{8}|{9}|{10}' -f $depth, $p.AutomationId, $p.ControlType.ProgrammaticName, $p.Name, $p.IsEnabled, [int]$r.X, [int]$r.Y, [int]$r.Width, [int]$r.Height, $patterns, (($c.GetRuntimeId()) -join '.')
    Walk $c ($depth + 1)
    $c = $walker.GetNextSibling($c)
  }
}
function ById($id) {
  $win.FindFirst([System.Windows.Automation.TreeScope]::Descendants,
    (New-Object System.Windows.Automation.PropertyCondition($A::AutomationIdProperty, $id)))
}
function Pattern($e, $type) { $e.GetCurrentPattern($type::Pattern) }
# What the window tells of its changes, heard as a screen reader hears it: through UI Automation's
# own client (the managed one follows the focus by WinEvents, which a window that draws itself does
# not send, and hears no notifications). Its interfaces are declared in C#, each method in its slot
# of the table (from uiautomationclient.h), the ones not called standing in as M<slot>.
function Slots($first, $last, $real) {
  ($first..$last | ForEach-Object { if ($real.ContainsKey($_)) { $real[$_] } else { 'void M' + $_ + '();' } }) -join \"`n\"
}
$automationSlots = Slots 3 68 @{
  6 = 'IUIAutomationElement ElementFromHandle(IntPtr hwnd);'
  7 = 'IUIAutomationElement ElementFromPoint(Pt point);'
  32 = 'void AddAutomationEventHandler(int eventId, IUIAutomationElement element, int scope, IntPtr cacheRequest, IUIAutomationEventHandler handler);'
  34 = 'void AddPropertyChangedEventHandlerNativeArray(IUIAutomationElement element, int scope, IntPtr cacheRequest, IUIAutomationPropertyChangedEventHandler handler, [MarshalAs(UnmanagedType.LPArray)] int[] properties, int count);'
  37 = 'void AddStructureChangedEventHandler(IUIAutomationElement element, int scope, IntPtr cacheRequest, IUIAutomationStructureChangedEventHandler handler);'
  39 = 'void AddFocusChangedEventHandler(IntPtr cacheRequest, IUIAutomationFocusChangedEventHandler handler);'
  68 = 'void AddNotificationEventHandler(IUIAutomationElement element, int scope, IntPtr cacheRequest, IUIAutomationNotificationEventHandler handler);'
}
$elementSlots = Slots 3 29 @{ 29 = 'string CurrentAutomationId { [return: MarshalAs(UnmanagedType.BStr)] get; }' }
$element3Slots = Slots 3 91 @{ 29 = 'string CurrentAutomationId { [return: MarshalAs(UnmanagedType.BStr)] get; }'; 91 = 'void ShowContextMenu();' }
Add-Type -TypeDefinition @\"
using System;
using System.Collections.Concurrent;
using System.Runtime.InteropServices;
[ComImport, Guid(\"d22108aa-8ac5-49a5-837b-37bbb3d7591e\"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
public interface IUIAutomationElement {
$elementSlots
}
[StructLayout(LayoutKind.Sequential)]
public struct Pt { public int X; public int Y; }
[ComImport, Guid(\"8471df34-aee0-4a01-a7de-7db9af12c296\"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
public interface IUIAutomationElement3 {
$element3Slots
}
[ComImport, Guid(\"146c3c17-f12e-4e22-8c27-f894b9b79c69\"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
public interface IUIAutomationEventHandler { void HandleAutomationEvent(IUIAutomationElement sender, int eventId); }
[ComImport, Guid(\"40cd37d4-c756-4b0c-8c6f-bddfeeb13b50\"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
public interface IUIAutomationPropertyChangedEventHandler { void HandlePropertyChangedEvent(IUIAutomationElement sender, int propertyId, object newValue); }
[ComImport, Guid(\"e81d1b4e-11c5-42f8-9754-e7036c79f054\"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
public interface IUIAutomationStructureChangedEventHandler { void HandleStructureChangedEvent(IUIAutomationElement sender, int changeType, [MarshalAs(UnmanagedType.SafeArray, SafeArraySubType = VarEnum.VT_I4)] int[] runtimeId); }
[ComImport, Guid(\"c270f6b5-5c69-4290-9745-7a7f97169468\"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
public interface IUIAutomationFocusChangedEventHandler { void HandleFocusChangedEvent(IUIAutomationElement sender); }
[ComImport, Guid(\"c7cb2637-e6c2-4d0c-85de-4948c02175c7\"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
public interface IUIAutomationNotificationEventHandler { void HandleNotificationEvent(IUIAutomationElement sender, int kind, int processing, [MarshalAs(UnmanagedType.BStr)] string text, [MarshalAs(UnmanagedType.BStr)] string activity); }
[ComImport, Guid(\"25f700c8-d816-4057-a9dc-3cbdee77e256\"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
public interface IUIAutomation5 {
$automationSlots
}
public class Heard : IUIAutomationEventHandler, IUIAutomationPropertyChangedEventHandler,
    IUIAutomationStructureChangedEventHandler, IUIAutomationFocusChangedEventHandler, IUIAutomationNotificationEventHandler {
  public static ConcurrentQueue<string> Lines = new ConcurrentQueue<string>();
  // Held here, as long as the process runs: let go of, the automation object takes its handlers
  // with it when it is collected.
  static Heard listener;
  static IUIAutomation5 automation;
  static IUIAutomationElement window;
  static string Id(IUIAutomationElement e) { try { return e.CurrentAutomationId; } catch (Exception) { return \"?\"; } }
  public void HandleAutomationEvent(IUIAutomationElement s, int id) { Lines.Enqueue(\"heard|event|\" + Id(s) + \"|\" + id); }
  public void HandlePropertyChangedEvent(IUIAutomationElement s, int id, object v) { Lines.Enqueue(\"heard|property|\" + Id(s) + \"|\" + id + \"|\" + v); }
  public void HandleStructureChangedEvent(IUIAutomationElement s, int type, int[] runtimeId) { Lines.Enqueue(\"heard|structure|\" + type); }
  public void HandleFocusChangedEvent(IUIAutomationElement s) { Lines.Enqueue(\"heard|focus|\" + Id(s)); }
  public void HandleNotificationEvent(IUIAutomationElement s, int kind, int processing, string text, string activity) { Lines.Enqueue(\"heard|notification|\" + text); }
  public static void Listen(long hwnd) {
    automation = (IUIAutomation5)Activator.CreateInstance(Type.GetTypeFromCLSID(new Guid(\"e22ad333-b25f-460c-83d0-0581107395c9\")));
    window = automation.ElementFromHandle(new IntPtr(hwnd));
    listener = new Heard();
    // TreeScope_Subtree (7): the window and everything in it.
    automation.AddFocusChangedEventHandler(IntPtr.Zero, listener);
    automation.AddPropertyChangedEventHandlerNativeArray(window, 7, IntPtr.Zero, listener, new int[] { 30005, 30045, 30086, 30047, 30079, 30070 }, 6);
    automation.AddStructureChangedEventHandler(window, 7, IntPtr.Zero, listener);
    automation.AddAutomationEventHandler(20012, window, 7, IntPtr.Zero, listener);
    automation.AddNotificationEventHandler(window, 7, IntPtr.Zero, listener);
  }
  // A screen reader's Show Context Menu on what is at X, Y on the screen: the element's id, and what
  // the call answered (OK, or why not).
  public static string ShowMenuAt(int x, int y) {
    IUIAutomationElement e = automation.ElementFromPoint(new Pt { X = x, Y = y });
    string id = Id(e);
    try { ((IUIAutomationElement3)e).ShowContextMenu(); return id + \"|OK\"; }
    catch (Exception caught) { return id + \"|\" + caught.GetType().Name; }
  }
}
\"@
function Failure($caught) {
  $e = $caught.Exception
  while ($e.InnerException -ne $null) { $e = $e.InnerException }
  $e.GetType().Name
}
'window|{0}|{1}' -f $win.Current.Name, $win.Current.ControlType.ProgrammaticName
Walk $win 0
[Heard]::Listen($hwnd)
# What the listener holds must outlive a collection.
[GC]::Collect()
[GC]::WaitForPendingFinalizers()
Start-Sleep -Milliseconds 500
$button = ById 'count-button'
$r = $button.Current.BoundingRectangle
'point|' + $A::FromPoint((New-Object System.Windows.Point(($r.X + $r.Width / 2), ($r.Y + $r.Height / 2)))).Current.AutomationId
'value|' + (Pattern (ById 'name') ([System.Windows.Automation.ValuePattern])).Current.Value
(ById 'name').SetFocus()
Start-Sleep -Milliseconds 700
'focus|' + $A::FocusedElement.Current.AutomationId
$gone = ById 'gone'
$runtime = ($button.GetRuntimeId()) -join '.'
(Pattern $button ([System.Windows.Automation.InvokePattern])).Invoke()
(Pattern (ById 'loud') ([System.Windows.Automation.TogglePattern])).Toggle()
(Pattern (ById 'level') ([System.Windows.Automation.RangeValuePattern])).SetValue(75)
(Pattern (ById 'pick.1') ([System.Windows.Automation.SelectionItemPattern])).Select()
try { (Pattern (ById 'off') ([System.Windows.Automation.InvokePattern])).Invoke(); 'off|invoked' }
catch { 'off|' + (Failure $_) }
Start-Sleep -Milliseconds 1500
'count|' + (ById 'count').Current.Name
'loud|' + (Pattern (ById 'loud') ([System.Windows.Automation.TogglePattern])).Current.ToggleState
'level|' + (Pattern (ById 'level') ([System.Windows.Automation.RangeValuePattern])).Current.Value
'pick|' + (Pattern (ById 'pick.1') ([System.Windows.Automation.SelectionItemPattern])).Current.IsSelected
'same|' + ($runtime -eq ((ById 'count-button').GetRuntimeId() -join '.'))
# Asked as a native client asks (Current.Name gives a default when the provider says it is gone).
try { 'gone|' + $gone.GetCurrentPropertyValue($A::NameProperty, $true) } catch { 'gone|' + (Failure $_) }
# Typed into a field, and a pop-up opened and closed.
(Pattern (ById 'name') ([System.Windows.Automation.ValuePattern])).SetValue('Grace')
function Shown($name) {
  $found = $win.FindFirst([System.Windows.Automation.TreeScope]::Descendants,
    (New-Object System.Windows.Automation.PropertyCondition($A::NameProperty, $name)))
  if ($found -eq $null) { 'none' } else { $found.Current.ControlType.ProgrammaticName }
}
function Opened() { (Pattern (ById 'colour') ([System.Windows.Automation.ExpandCollapsePattern])).Current.ExpandCollapseState }
'closed|' + (Opened) + '|' + (Shown 'Green')
(Pattern (ById 'colour') ([System.Windows.Automation.ExpandCollapsePattern])).Expand()
Start-Sleep -Milliseconds 1000
# Open already, it stays open.
(Pattern (ById 'colour') ([System.Windows.Automation.ExpandCollapsePattern])).Expand()
Start-Sleep -Milliseconds 1000
'typed|' + (Pattern (ById 'name') ([System.Windows.Automation.ValuePattern])).Current.Value
'opened|' + (Opened) + '|' + (Shown 'Green')
(Pattern (ById 'colour') ([System.Windows.Automation.ExpandCollapsePattern])).Collapse()
Start-Sleep -Milliseconds 1000
'collapsed|' + (Opened) + '|' + (Shown 'Green')
# Show Context Menu: on a button with no menu, then on one that has one, whose item is then chosen.
function Middle($id) { $r = (ById $id).Current.BoundingRectangle; [int]($r.X + $r.Width / 2), [int]($r.Y + $r.Height / 2) }
$at = Middle 'count-button'
'nomenu|' + [Heard]::ShowMenuAt($at[0], $at[1])
Start-Sleep -Milliseconds 1000
'nomenu-shown|' + (Shown 'Rename')
$at = Middle 'tab'
'menu|' + [Heard]::ShowMenuAt($at[0], $at[1])
Start-Sleep -Milliseconds 1000
'menu-shown|' + (Shown 'Rename')
$rename = $win.FindFirst([System.Windows.Automation.TreeScope]::Descendants,
  (New-Object System.Windows.Automation.PropertyCondition($A::NameProperty, 'Rename')))
if ($rename -ne $null) { (Pattern $rename ([System.Windows.Automation.InvokePattern])).Invoke() }
Start-Sleep -Milliseconds 1000
[Heard]::Lines.ToArray()
"
  "What a client of UI Automation in another process (as Narrator is) reads of the reading app's window,
and does to it, one line each: a kind, then what it found, split by bars.")

(defun read-window (hwnd)
  "Run *READING-SCRIPT* for the window HWND: its lines, split at the bars."
  (let ((script (merge-pathnames "bolt-smoke-reading.ps1" (uiop:temporary-directory))))
    (with-open-file (out script :direction :output :if-exists :supersede)
      (write-string *reading-script* out))
    (let ((output (uiop:run-program ;; In a multithreaded apartment, as a screen reader's client is: in PowerShell's usual
                                    ;; single-threaded one, events come through the thread's messages, which
                                    ;; a script that sleeps never takes.
                                    (list "powershell" "-MTA" "-NoProfile" "-ExecutionPolicy" "Bypass" "-File"
                                          (namestring script) (princ-to-string (cffi:pointer-address hwnd)))
                                    :output :string :error-output :output :ignore-error-status t)))
      (loop :for line :in (uiop:split-string output :separator '(#\Newline))
            :for trimmed := (string-trim '(#\Return #\Space) line)
            :when (plusp (length trimmed))
              :collect (uiop:split-string trimmed :separator "|")))))

(defun click-screen (x y)
  "Press and let go of the primary button at X, Y pixels on the screen, as a mouse would."
  (cffi:foreign-funcall "SetCursorPos" :int32 x :int32 y :int32)
  ;; INPUT is 40 bytes: its type (0, the mouse), then MOUSEINPUT at 8, whose flags are at 20.
  (cffi:with-foreign-object (buffer :uint8 80)
    (dotimes (i 80) (setf (cffi:mem-aref buffer :uint8 i) 0))
    (setf (cffi:mem-ref buffer :uint32 20) 2         ; MOUSEEVENTF_LEFTDOWN
          (cffi:mem-ref buffer :uint32 60) 4)        ; MOUSEEVENTF_LEFTUP
    (cffi:foreign-funcall "SendInput" :uint32 2 :pointer buffer :int32 40 :uint32)))

(defun check-screen-reader ()
  (let* ((host (bolt:open-window #'make-reading-app :title "Win32 reading" :width 320 :height 480))
         (hwnd (hwnd host)))
    (check "the reading window opens, in front" (and (host:wait-for-first-frame host) (bring-to-front hwnd)))
    (let* ((lines (read-window hwnd))
           (nodes (remove "node" lines :key #'first :test-not #'string=)))
      (flet ((node (id) (find id nodes :key #'third :test #'string=))
             (said (kind) (second (assoc kind lines :test #'string=))))
        (check "UI Automation reads the window by its title, as Windows gives it"
               (equal (assoc "window" lines :test #'string=) '("window" "Win32 reading" "ControlType.Window"))
               (assoc "window" lines :test #'string=))
        (check "and each widget in it, by its id, kind and name"
               (and (equal (subseq (node "count") 3 6) '("ControlType.Text" "0" "True"))
                    (equal (subseq (node "count-button") 3 6) '("ControlType.Button" "Count" "True"))
                    (equal (subseq (node "loud") 3 5) '("ControlType.CheckBox" "Loud"))
                    (equal (subseq (node "level") 3 4) '("ControlType.Slider"))
                    (equal (subseq (node "pick") 3 4) '("ControlType.Group"))
                    (equal (subseq (node "pick.1") 3 5) '("ControlType.RadioButton" "High"))
                    (equal (subseq (node "name") 3 4) '("ControlType.Edit")))
               (mapcar #'node '("count" "count-button" "loud" "level" "pick" "pick.1" "name")))
        (check "an option of a choice is inside it"
               (and (equal (second (node "pick")) "0") (equal (second (node "pick.1")) "1")))
        (check "each with the patterns that work it"
               (and (equal (nth 7 (node "count-button")) "Invoke")
                    (equal (nth 7 (node "loud")) "Toggle")
                    (equal (nth 7 (node "level")) "RangeValue")
                    (equal (nth 7 (node "pick.1")) "SelectionItem")
                    (equal (nth 7 (node "name")) "Value")
                    (equal (nth 7 (node "count")) "")
                    (search "ExpandCollapse" (nth 7 (node "colour"))))
               (mapcar (lambda (id) (nth 7 (node id))) '("count-button" "loud" "level" "pick.1" "name" "count" "colour")))
        (check "a button that is off says so" (equal (nth 5 (node "off")) "False") (node "off"))
        (check "a point finds the widget under it" (equal (said "point") "count-button") (said "point"))
        (check "a field's value is its text" (equal (said "value") "Ada") (said "value"))
        (check "a field given the focus by a screen reader has the keyboard" (equal (said "focus") "name")
               (said "focus"))
        (check "Invoke presses a button" (and (equal (said "count") "1") (= *reader-count* 1))
               (list (said "count") *reader-count*))
        (check "Toggle checks a check box" (and (equal (said "loud") "On") *reader-loud*) (said "loud"))
        (check "a slider is set to a value"
               (and (said "level") (< 73 (parse-integer (said "level") :junk-allowed t) 77) (< 73 *reader-level* 77))
               (list (said "level") *reader-level*))
        (check "Select chooses an option" (and (equal (said "pick") "True") (= *reader-pick* 1)) (said "pick"))
        (check "a button that is off is not pressed" (equal (said "off") "ElementNotEnabledException")
               (said "off"))
        (check "a widget is the same element after frames" (equal (said "same") "True") (said "same"))
        (let ((heard (mapcar #'rest (remove "heard" lines :key #'first :test-not #'string=))))
          (flet ((heard (&rest line) (member line heard :test #'equal)))
            (check "a client hears the focus come to a field" (heard "focus" "name") heard)
            (check "and a text's new words, a check box's new state, a slider's new value"
                   (and (heard "property" "count" "30005" "1")
                        (heard "property" "loud" "30086" "1")
                        (find-if (lambda (line)
                                   (and (= (length line) 4)
                                        (equal (subseq line 0 3) '("property" "level" "30047"))
                                        (< 73 (parse-integer (fourth line) :junk-allowed t) 77)))
                                 heard))
                   heard)
            (check "and an option chosen" (and (heard "event" "pick.1" "20012")
                                               (heard "property" "pick.1" "30079" "True"))
                   heard)
            (check "and that things came or went" (heard "structure" "2") heard)
            (check "and a live text's new words, read out" (heard "notification" "1") heard)))
        (check "one that went away answers that it is not there"
               (equal (said "gone") "ElementNotAvailableException") (said "gone"))
        (check "SetValue types into a field, in place of what it held"
               (and (equal (said "typed") "Grace") (equal *reader-name* "Grace"))
               (list (said "typed") *reader-name*))
        (flet ((state (kind) (rest (assoc kind lines :test #'string=))))
          (check "a pop-up button says it is closed, its options not shown"
                 (equal (state "closed") '("Collapsed" "none")) (state "closed"))
          (check "Expand opens it, and keeps it open, its options shown"
                 (equal (state "opened") '("Expanded" "ControlType.MenuItem")) (state "opened"))
          (check "and Collapse closes it" (equal (state "collapsed") '("Collapsed" "none")) (state "collapsed"))
          (check "a client hears it open and close"
                 (let ((heard (mapcar #'rest (remove "heard" lines :key #'first :test-not #'string=))))
                   (and (member '("property" "colour" "30070" "1") heard :test #'equal)
                        (member '("property" "colour" "30070" "0") heard :test #'equal)))
                 (remove "heard" lines :key #'first :test-not #'string=))
          (check "Show Context Menu on a thing with no menu opens none"
                 (and (equal (first (state "nomenu")) "count-button") (equal (state "nomenu-shown") '("none")))
                 (list (state "nomenu") (state "nomenu-shown")))
          (check "on one with a menu, opens its menu, as a secondary press there does"
                 (and (equal (state "menu") '("tab" "OK")) (equal (state "menu-shown") '("ControlType.MenuItem")))
                 (list (state "menu") (state "menu-shown")))
          (check "and what is chosen in it reaches the app" (equal *reader-menu* "Rename") *reader-menu*))
        ;; Where UI Automation says a widget is, a mouse presses it: the rectangle is on the screen,
        ;; in its pixels.
        (destructuring-bind (x y width height)
            (mapcar #'parse-integer (uiop:split-string (nth 6 (node "count-button")) :separator ","))
          (click-screen (+ x (floor width 2)) (+ y (floor height 2)))
          (check "the rectangle it gives a widget is where the widget is on the screen"
                 (wait-for (lambda () (= *reader-count* 2)) 3)
                 (list x y width height *reader-count*)))))
    (check "a text is read out by a screen reader, as a notification of the window's"
           (eql 0 (host:call-on-ui-thread host:*platform*
                                          (lambda ()
                                            (funcall (screen-reader:bridge-announcer
                                                      (windows-host:win-host-bridge host))
                                                     hwnd "Counted")))))
    (bolt:close-window host)))

(defun check-keyboard ()
  (let* ((host (bolt:open-window #'make-typing-app :title "Win32 keys" :width 400 :height 120))
         (hwnd (hwnd host))
         (context (host:host-context host)))
    (flet ((holds (text) (wait-for (lambda () (string= *field-text* text)) 3)))
      (check "the typing window opens" (host:wait-for-first-frame host))
      (check "and comes to the front, with the keyboard" (bring-to-front hwnd))
      (win32:post-message hwnd win32:+wm-lbuttondown+ win32:+mk-lbutton+
                          (lparam (round (* 40 (window:window-scale (windows-host:win-host-window host))))
                                  (round (* 14 (window:window-scale (windows-host:win-host-window host))))))
      (win32:post-message hwnd win32:+wm-lbuttonup+ 0
                          (lparam (round (* 40 (window:window-scale (windows-host:win-host-window host))))
                                  (round (* 14 (window:window-scale (windows-host:win-host-window host))))))
      (check "a press in the field gives it the keyboard, and the window takes text"
             (wait-for (lambda () (app-instance:context-text-input-p context))))
      (type-letters "hello world")
      (check "letters typed go into the field once each" (holds "hello world") *field-text*)
      (send-keys '(#x11 #x25))
      (type-letters "big ")
      (check "Control-Left moves back a word" (holds "hello big world") *field-text*)
      (send-keys '(#x11 #x08))
      (check "Control-Backspace deletes back a word" (holds "hello world") *field-text*)
      (send-keys '(#x11 #x41))
      (type-letters "x")
      (check "Control-A selects all, and types nothing" (holds "x") *field-text*)
      (send-keys '(#x10 #x59))
      (check "Shift and a letter type the capital" (holds "xY") *field-text*)
      (send-keys '(#x11 #x5A))
      (check "Control-Z undoes" (wait-for (lambda () (string/= *field-text* "xY")) 3) *field-text*)
      (send-keys '(#x11 #x59))
      (check "and Control-Y redoes" (holds "xY") *field-text*)
      (let ((before *saves*))
        (send-keys '(#x11 #x53))
        (check "Control-S is the app's shortcut, though the field has the keyboard, and types nothing"
               (and (wait-for (lambda () (= *saves* (1+ before))) 3) (string= *field-text* "xY"))
               (format nil "~d, ~s" *saves* *field-text*)))
      ;; AltGr, in a German layout, where AltGr-Q is @: Windows gives it as Control and Alt held.
      (let* ((layout (host:call-on-ui-thread host:*platform*
                      (lambda ()
                        (cffi:with-foreign-string (name "00000407" :encoding :utf-16le)
                          (let ((layout (cffi:foreign-funcall "LoadKeyboardLayoutW" :pointer name
                                                              :uint32 1 :pointer)))
                            (cffi:foreign-funcall "ActivateKeyboardLayout" :pointer layout :uint32 0
                                                                           :pointer)))))))
        (send-keys '(#xA5 #x51))
        (check "AltGr types the character it makes, as text (a German keyboard's AltGr-Q)"
               (holds "xY@") *field-text*)
        (host:call-on-ui-thread host:*platform*
         (lambda () (cffi:foreign-funcall "ActivateKeyboardLayout" :pointer layout :uint32 0 :pointer))))
      ;; Control-Space is a key, and the space Windows makes of it as well is not typed.
      (send-keys '(#x11 #x20))
      (type-letters "z")
      (check "Control-Space types nothing" (holds "xY@z") *field-text*)
      ;; The clipboard, the system's: what is copied is there for other programs, its lines ending in
      ;; CR LF, and what they put there is pasted.
      (clipboard:set-clipboard-text "")
      (send-keys '(#x11 #x41) '(#x11 #x43))
      (check "Control-C puts the selection on the system's clipboard"
             (wait-for (lambda () (equal (clipboard:clipboard-text) "xY@z")) 3)
             (clipboard:clipboard-text))
      (clipboard:set-clipboard-text (format nil "one~%two ~a" (code-char #x1F600)))
      (check "text put on it has its lines ending in CR LF, as Windows's programs read it"
             (equal (raw-clipboard) (format nil "one~c~ctwo ~a" #\Return #\Linefeed (code-char #x1F600))))
      (check "and the app reads them as Lisp's line ends"
             (equal (host:call-on-ui-thread host:*platform*
                                            (lambda () (app-instance:context-clipboard-text context)))
                    (format nil "one~%two ~a" (code-char #x1F600))))
      (send-keys '(#x11 #x41) '(#x11 #x56))
      (check "Control-V pastes what is on it, a line break as a space and a character past U+FFFF whole"
             (holds (format nil "one two ~a" (code-char #x1F600))) *field-text*)
      ;; The pointer, over the field and below it.
      (let ((scale (window:window-scale (windows-host:win-host-window host))))
        (pointer-to hwnd (round (* 60 scale)) (round (* 14 scale)))
        (check "the pointer over the field is the text cursor" (wait-for (lambda () (cursor-shown-p 32513)) 3))
        ;; Moved within the field, which makes no frame: Windows asks the window for the shape again.
        (host:wait-for-idle host)
        (pointer-to hwnd (round (* 80 scale)) (round (* 16 scale)))
        (sleep 0.3)
        (check "and still, moved within it" (cursor-shown-p 32513))
        (pointer-to hwnd (round (* 60 scale)) (round (* 100 scale)))
        (check "and off it the arrow" (wait-for (lambda () (cursor-shown-p 32512)) 3)))
      (bolt:close-window host)
      (check "the typing window closes" (wait-for (lambda () (not (host:host-open-p host))))))))

;;; An input method: Microsoft's Japanese IME, driven through IMM32 as the window's thread would be
;;; by its keys (they are given the composition by ImmSetCompositionStringW, which empties it too, and
;;; commit it by ImmNotifyIME), since keys sent by SendInput do not open it. It needs Japanese among the
;;; input languages of the person signed in.

(defun ui (function)
  (host:call-on-ui-thread host:*platform* function))

(defun with-input-context (hwnd function)
  "Call FUNCTION with HWND's input context (a null pointer if it has none), on the windows' thread."
  (ui (lambda ()
        (let ((context (cffi:foreign-funcall "ImmGetContext" :pointer hwnd :pointer)))
          (unwind-protect (funcall function context)
            (unless (cffi:null-pointer-p context)
              (cffi:foreign-funcall "ImmReleaseContext" :pointer hwnd :pointer context :int32)))))))

(defun compose (hwnd text)
  "Have the input method compose TEXT in HWND, as if its keys had been typed (SCS_SETSTR)."
  (with-input-context hwnd
    (lambda (context)
      (cffi:with-foreign-string (string text :encoding :utf-16le)
        (cffi:foreign-funcall "ImmSetCompositionStringW" :pointer context :uint32 9 :pointer string
                                                         :uint32 (* 2 (length text))
                                                         :pointer (cffi:null-pointer) :uint32 0 :int32)))))

(defun notify-composition (hwnd action)
  "NI_COMPOSITIONSTR with ACTION: 1 commits the composition (CPS_COMPLETE)."
  (with-input-context hwnd
    (lambda (context)
      (cffi:foreign-funcall "ImmNotifyIME" :pointer context :uint32 #x15 :uint32 action :uint32 0 :int32))))

(defun composition-text (hwnd)
  "What the input method is composing in HWND (GCS_COMPSTR), or NIL if it has no input context."
  (with-input-context hwnd
    (lambda (context)
      (unless (cffi:null-pointer-p context)
        (let ((size (cffi:foreign-funcall "ImmGetCompositionStringW" :pointer context :uint32 8
                                                                    :pointer (cffi:null-pointer) :uint32 0 :int32)))
          (if (<= size 0)
              ""
              (cffi:with-foreign-object (buffer :uint8 size)
                (cffi:foreign-funcall "ImmGetCompositionStringW" :pointer context :uint32 8
                                                                :pointer buffer :uint32 size :int32)
                (cffi:foreign-string-to-lisp buffer :count size :encoding :utf-16le))))))))

(defun candidates-place (hwnd)
  "Where the input method was told to put its candidates in HWND: CANDIDATEFORM's style, point and
area, as a list of pixels."
  (with-input-context hwnd
    (lambda (context)
      (cffi:with-foreign-object (form :int32 8)
        (dotimes (i 8) (setf (cffi:mem-aref form :int32 i) 0))
        (cffi:foreign-funcall "ImmGetCandidateWindow" :pointer context :uint32 0 :pointer form :int32)
        (loop :for i :from 1 :below 8 :collect (cffi:mem-aref form :int32 i))))))

(defun caret-rect (context)
  (coerce (app-instance:context-text-input-rect context) 'list))

(defun composed-width (host)
  "How wide the lines under what is being composed are, in points, in HOST's last frame: 0 while
nothing is."
  (ui (lambda ()
        (let ((list (host:host-display-list host)))
          (loop :for i :below (dl:display-list-count list)
                :when (and (= (dl:display-list-kind list i) dl:+command-rect+)
                           (<= (dl:display-list-height list i) 2f0)
                           ;; The field's own edges are as wide as it is.
                           (< (dl:display-list-width list i) 250f0))
                  :sum (dl:display-list-width list i))))))

(defvar *first-text* "" "What the first field of the two holds, as of its last frame.")
(defvar *second-text* "" "What the second field of the two holds, as of its last frame.")

(defun make-two-fields-app ()
  (let ((first "") (second ""))
    (lambda ()
      (bolt:column (:gap 30)
        (setf first (bolt:text-field first :id :first :width 300))
        (setf second (bolt:text-field second :id :second :width 300))
        (setf *first-text* first
              *second-text* second)))))

(defun commit-instead (cancel hwnd)
  "In place of CANCEL-COMPOSITION, on the windows' thread: the input method commits, as Microsoft's
did now and then when told to cancel."
  (declare (ignore cancel))
  (let ((context (cffi:foreign-funcall "ImmGetContext" :pointer hwnd :pointer)))
    (cffi:foreign-funcall "ImmNotifyIME" :pointer context :uint32 #x15 :uint32 1 :uint32 0 :int32)
    (cffi:foreign-funcall "ImmReleaseContext" :pointer hwnd :pointer context :int32)))

(defun check-composition-left-behind (what)
  "The keyboard goes from one field to another while the input method composes: the first field keeps
what was composed, once, nothing of it reaches the second, and what is composed next does. WHAT says
how the input method is made to stop."
  (let* ((host (bolt:open-window #'make-two-fields-app :title "Win32 fields" :width 400 :height 200))
         (hwnd (hwnd host))
         (context (host:host-context host))
         (te (string (code-char #x3066)))
         (ka (string (code-char #x304b))))
    (labels ((press (id)
               (multiple-value-bind (x y width height) (app-instance:lookup-target (host:host-app host) id)
                 (let* ((scale (app-instance:context-scale context))
                        (at (lparam (round (* (+ x (/ width 2)) scale)) (round (* (+ y (/ height 2)) scale)))))
                   (win32:post-message hwnd win32:+wm-lbuttondown+ win32:+mk-lbutton+ at)
                   (win32:post-message hwnd win32:+wm-lbuttonup+ 0 at))))
             (composing (text)
               "Compose TEXT, and wait until the field shows it."
               (compose hwnd text)
               (and (wait-for (lambda () (> (composed-width host) 5)) 3)
                    (progn (host:wait-for-idle host) t)))
             (settle ()
               (sleep 0.3)
               (host:wait-for-idle host)))
      (setf *first-text* "" *second-text* "")
      (host:wait-for-first-frame host)
      (bring-to-front hwnd)
      (host:wait-for-idle host)
      (press :first)
      (wait-for (lambda () (not (with-input-context hwnd #'cffi:null-pointer-p))) 3)
      (host:wait-for-idle host)
      ;; Composed at once, Microsoft's IME committed it by itself in 2 tries of 4 (as if its keys had
      ;; been typed the moment it was given the window); after 0.3 seconds, in none of 24.
      (sleep 0.5)
      (check (format nil "~a: a composition is going on in the first field" what)
             (and (composing te)
                  (progn (settle) (equal (composition-text hwnd) te))
                  (string= *first-text* ""))
             (format nil "~s, ~s" (composition-text hwnd) *first-text*))
      (let ((line (second (caret-rect context))))
        (press :second)
        (check (format nil "~a: the keyboard goes to the second field" what)
               (wait-for (lambda () (> (second (caret-rect context)) (+ line 10))) 3)))
      (settle)
      (check (format nil "~a: the input method composes nothing any more" what)
             (equal (composition-text hwnd) "")
             (format nil "~s" (composition-text hwnd)))
      ;; As Return would, were it still composing.
      (notify-composition hwnd 1)
      (settle)
      (check (format nil "~a: the first field keeps it, once, and nothing of it reaches the second" what)
             (and (string= *first-text* te) (string= *second-text* ""))
             (format nil "~s and ~s" *first-text* *second-text*))
      (composing ka)
      (notify-composition hwnd 1)
      (check (format nil "~a: what is composed next goes into the second field" what)
             (wait-for (lambda () (string= *second-text* ka)) 3)
             (format nil "~s" *second-text*)))
    (bolt:close-window host)
    (wait-for (lambda () (not (host:host-open-p host))))))

(defun check-composition-moving ()
  (check-composition-left-behind "dropped")
  (let ((told 0))
    (sb-int:encapsulate 'ime:cancel-composition 'commit-instead
                        (lambda (cancel hwnd)
                          (incf told)
                          (commit-instead cancel hwnd)))
    (unwind-protect (check-composition-left-behind "committed instead")
      (sb-int:unencapsulate 'ime:cancel-composition 'commit-instead))
    (check "the input method was told to stop once, and committed" (= told 1) told)))

(defun check-input-method ()
  (let* ((host (bolt:open-window #'make-typing-app :title "Win32 input method" :width 400 :height 120))
         (hwnd (hwnd host))
         (window (windows-host:win-host-window host))
         (context (host:host-context host))
         (japanese (code-char #x306b)))
    (flet ((holds (text) (wait-for (lambda () (string= *field-text* text)) 3))
           (press (y)
             (let ((scale (window:window-scale window)))
               (win32:post-message hwnd win32:+wm-lbuttondown+ win32:+mk-lbutton+
                                   (lparam (round (* 40 scale)) (round (* y scale))))
               (win32:post-message hwnd win32:+wm-lbuttonup+ 0 (lparam (round (* 40 scale)) (round (* y scale)))))))
      (check "the input method's window opens" (host:wait-for-first-frame host))
      (check "and comes to the front" (bring-to-front hwnd))
      (host:wait-for-idle host)
      (check "a window where nothing takes text has no input context: keys are the app's"
             (with-input-context hwnd #'cffi:null-pointer-p))
      (press 14)
      (check "a press in the field gives the window the input method"
             (and (wait-for (lambda () (app-instance:context-text-input-p context)))
                  (wait-for (lambda () (not (with-input-context hwnd #'cffi:null-pointer-p))))))
      (let* ((previous (ui (lambda () (cffi:foreign-funcall "GetKeyboardLayout" :uint32 0 :pointer))))
             (layout (ui (lambda ()
                           (cffi:with-foreign-string (name "00000411" :encoding :utf-16le)
                             (cffi:foreign-funcall "ActivateKeyboardLayout"
                                                   :pointer (cffi:foreign-funcall "LoadKeyboardLayoutW" :pointer name
                                                                                  :uint32 1 :pointer)
                                                   :uint32 0 :pointer)
                             (cffi:foreign-funcall "GetKeyboardLayout" :uint32 0 :pointer))))))
        (when (check "Japanese is an input language of the person signed in (Settings, Time & language)"
                     (= #x411 (ldb (byte 16 0) (cffi:pointer-address layout)))
                     (format nil "the layout is ~x" (cffi:pointer-address layout)))
          (host:wait-for-idle host)
          (let ((before (caret-rect context))
                (scale (window:window-scale window)))
            (compose hwnd (coerce (list japanese (code-char #x307b) (code-char #x3093)) 'string))
            (check "what is being composed is shown in the field, underlined, and is not its text yet"
                   (and (wait-for (lambda () (> (composed-width host) 10)) 3)
                        (string= *field-text* ""))
                   (format nil "~a under it, ~s" (composed-width host) *field-text*))
            (host:wait-for-idle host)
            (check "the input method is told of the start of what is composed, as a Windows field tells it"
                   (= (first (caret-rect context)) (first before))
                   (format nil "~a, ~a before composing" (caret-rect context) before))
            (destructuring-bind (x y width height) (caret-rect context)
              (let ((left (round (* x scale))) (top (round (* y scale)))
                    (right (round (* (+ x (max width 1)) scale))) (bottom (round (* (+ y height) scale))))
                (check "the candidates are put below the caret, keeping clear of it"
                       (equal (candidates-place hwnd) (list #x80 left bottom left top right bottom))
                       (format nil "~a, the caret ~a at ~a" (candidates-place hwnd) (caret-rect context) scale))))
            (notify-composition hwnd 1)
            (check "a composition committed goes into the field once"
                   (holds (coerce (list japanese (code-char #x307b) (code-char #x3093)) 'string))
                   *field-text*)
            (host:wait-for-idle host)
            ;; Emptied, as Escape empties it. Microsoft's IME commits it instead now and then (it
            ;; did one time in five here, and on CPS_CANCEL as well), which a window then types,
            ;; as Windows's own text box does: that try says nothing, its text is taken out again,
            ;; and the drop is tried again, up to three times.
            (let* ((committed (caret-rect context))
                   (before (coerce (list japanese (code-char #x307b) (code-char #x3093)) 'string))
                   (tries '()))
              (check "a composition dropped leaves the field as it was"
                     (loop :repeat 3
                           :do (compose hwnd (string (code-char #x304b)))
                               (wait-for (lambda () (and (equal (composition-text hwnd) (string (code-char #x304b)))
                                                         (> (composed-width host) 5)))
                                         3)
                               (host:wait-for-idle host)
                               (compose hwnd "")
                               (let ((dropped (wait-for (lambda () (and (zerop (composed-width host))
                                                                        (equal (caret-rect context) committed)))
                                                        3)))
                                 (push (list *field-text* (caret-rect context)) tries)
                                 (when (and dropped (string= *field-text* before))
                                   (return t))
                                 (when (string= *field-text* (concatenate 'string before (string (code-char #x304b))))
                                   ;; The IME committed it: out it goes.
                                   (send-keys #x08)
                                   (holds before)
                                   (host:wait-for-idle host))))
                     (format nil "~s, the caret was ~a" (reverse tries) committed)))
            ;; The keyboard goes elsewhere with a composition going on. The IME may commit it as the
            ;; press comes, as it does in Windows's own text box, or the window drops it: either
            ;; way it is over, once.
            (compose hwnd (string (code-char #x3066)))
            (wait-for (lambda () (string= (composition-text hwnd) (string (code-char #x3066)))) 3)
            (host:wait-for-idle host)
            (press 100)
            (let* ((before (coerce (list japanese (code-char #x307b) (code-char #x3093)) 'string))
                   (ended (and (wait-for (lambda () (not (app-instance:context-text-input-p context))))
                               (wait-for (lambda () (with-input-context hwnd #'cffi:null-pointer-p)) 3)
                               (progn (host:wait-for-idle host) t)))
                   (left *field-text*))
              (check "a press off the field ends what was being composed, and the input method goes"
                     (and ended (or (string= left before)
                                    (string= left (concatenate 'string before (string (code-char #x3066))))))
                     left)
              (press 14)
              (wait-for (lambda () (not (with-input-context hwnd #'cffi:null-pointer-p))) 3)
              (check "and none of it comes back when the field takes the keyboard again"
                     (and (equal (composition-text hwnd) "")
                          (progn (sleep 0.3) (host:wait-for-idle host) (string= *field-text* left)))
                     (format nil "~s, ~s, was ~s" (composition-text hwnd) *field-text* left))))
          (check-composition-moving))
        (ui (lambda () (cffi:foreign-funcall "ActivateKeyboardLayout" :pointer previous :uint32 0 :pointer))))
      (bolt:close-window host)
      (check "the input method's window closes" (wait-for (lambda () (not (host:host-open-p host))))))))

;;; Dark or light: the person's setting for apps, changed and put back, and the message Windows sends
;;; a window then.

(defun apps-light-p ()
  (eq (window:system-appearance) :light))

(defun set-apps-light (light)
  "Set the current user's AppsUseLightTheme to LIGHT, and tell HWND's of it as Windows tells every
window (WM_SETTINGCHANGE, \"ImmersiveColorSet\")."
  (cffi:with-foreign-strings ((key "Software\\Microsoft\\Windows\\CurrentVersion\\Themes\\Personalize"
                                   :encoding :utf-16le)
                              (name "AppsUseLightTheme" :encoding :utf-16le))
    (cffi:with-foreign-object (value :uint32)
      (setf (cffi:mem-ref value :uint32) (if light 1 0))
      ;; HKEY_CURRENT_USER; REG_DWORD is 4.
      (cffi:foreign-funcall "RegSetKeyValueW" :pointer (cffi:make-pointer #xFFFFFFFF80000001)
                                              :pointer key :pointer name :uint32 4 :pointer value
                                              :uint32 4 :int32))))

(defun tell-colour-set (hwnd)
  (cffi:with-foreign-string (setting "ImmersiveColorSet" :encoding :utf-16le)
    (cffi:foreign-funcall "SendMessageW" :pointer hwnd :uint32 #x001A :uint64 0
                                         :pointer setting :int64)))

(defun check-appearance ()
  (let* ((light (apps-light-p))
         (host (bolt:open-window #'make-typing-app :title "Win32 appearance" :width 300 :height 100))
         (hwnd (hwnd host))
         (context (host:host-context host)))
    (check "the appearance window opens" (host:wait-for-first-frame host))
    (check "a window is dark or light as the person has the system's apps"
           (eq (app-instance:context-appearance context) (if light :light :dark))
           (list (app-instance:context-appearance context) light))
    (unwind-protect
         (progn
           (set-apps-light (not light))
           (tell-colour-set hwnd)
           (check "and follows when they change"
                  (wait-for (lambda () (eq (app-instance:context-appearance context) (if light :dark :light))) 3)
                  (app-instance:context-appearance context)))
      (set-apps-light light)
      (tell-colour-set hwnd))
    (check "and when they change back"
           (wait-for (lambda () (eq (app-instance:context-appearance context) (if light :light :dark))) 3)
           (app-instance:context-appearance context))
    (bolt:close-window host)))

(defun redefined ()
  "Compiled again by the check of hot reload."
  1)

(defun run ()
  (setf device:*debug-layer* t
        windows-host:*clear-color* '(0.2 0.4 0.6 1))
  (let* ((generation 1)
         (host (host:open-host (make-instance 'probe :generation 1)
                               :title "Win32 check" :width 400 :height 300
                               :rebuild (lambda () (make-instance 'probe :generation (incf generation)))))
         (device (renderer:renderer-device (host:host-renderer host))))
    (check "the window draws a frame" (host:wait-for-first-frame host))
    (format t "~&     Direct3D: ~(~a~), feature level #x~x, debug layer ~:[off~;on~]~%"
            (device:device-driver device) (device:device-feature-level device) (device:device-debug-p device))
    ;; The size and the scale.
    (let* ((context (host:host-context host))
           (scale (app-instance:context-scale context)))
      (multiple-value-bind (pixel-width pixel-height) (win32:client-size (hwnd host))
        (check "the window has the screen's scale (2 at 200%)" (= scale (/ (win32:window-dpi (hwnd host)) 96))
               (format nil "~a" scale))
        (check "the scale is not 1 on this screen, so points and pixels differ" (/= scale 1))
        (check "the client area is the size asked for, in points" (and (= pixel-width (round (* 400 scale)))
                                                                       (= pixel-height (round (* 300 scale))))
               (format nil "~dx~d pixels at ~a" pixel-width pixel-height scale))
        (check "the frame has the window's size in points" (and (= (app-instance:context-width context) 400)
                                                                (= (app-instance:context-height context) 300)))))
    ;; What it drew, read back.
    (multiple-value-bind (width height pixels) (host:frame-pixels host)
      (check "frame-pixels gives the window's pixels" (and (= width 800) (= height 600)
                                                           (= (length pixels) (* width height 4)))
             (format nil "~dx~d" width height))
      (check "the frame is the clear colour, in blue, green, red, alpha"
             (and (equalp (subseq pixels 0 4) #(153 102 51 255))
                  (equalp (subseq pixels (- (length pixels) 4)) #(153 102 51 255)))
             (format nil "~a" (subseq pixels 0 4)))
      (check "with the app's rectangle drawn on it, in pixels at the scale"
             (and (equal (rgb-at pixels width 40 40) '(200 40 90))
                  (equal (rgb-at pixels width 19 40) '(51 102 153))
                  (equal (rgb-at pixels width 20 40) '(200 40 90))
                  (equal (rgb-at pixels width 99 59) '(200 40 90))
                  (equal (rgb-at pixels width 100 59) '(51 102 153)))
             (format nil "~a" (rgb-at pixels width 40 40)))
      (check "and the app's image, through the context's atlas"
             (equal (rgb-at pixels width 140 40) '(0 200 0))
             (format nil "~a" (rgb-at pixels width 140 40)))
      (destructuring-bind (left top right bottom) (label-box host)
        (let ((lit 0) (white 0) (outside 0))
          ;; Two pixels of antialiasing are allowed past the box, then a band of clear.
          (loop :for y :from (- top 8) :below (+ bottom 8)
                :do (loop :for x :from (- left 8) :below (+ right 8)
                          :for rgb := (rgb-at pixels width x y)
                          :for inside := (and (<= (- left 2) x (+ right 2)) (<= (- top 2) y (+ bottom 2)))
                          :unless (equal rgb '(51 102 153))
                            :do (if inside (incf lit) (incf outside))
                          :when (equal rgb '(255 255 255))
                            :do (incf white)))
          (check "the app's label is drawn in the box it was measured to fill, and not past it"
                 (and (> lit (* 0.1 (- right left) (- bottom top))) (zerop outside))
                 (format nil "~d lit, ~d outside, box ~a" lit outside (list left top right bottom)))
          (check "its stems are its colour, whole" (> white 50) (format nil "~d white" white))))
      (check "the glyph atlas is rasterized at the window's scale"
             (= (atlas:glyph-atlas-scale (renderer:renderer-atlas (host:host-renderer host)))
                (app-instance:context-scale (host:host-context host)))))
    ;; Frames only when asked.
    (check "the window makes no frames when nothing is asked" (at-rest-p host))
    (let ((before (frames host)))
      (host:request-host-frame host)
      (check "a frame asked for from another thread is made" (wait-for (lambda () (> (frames host) before))))
      (check "and then the window rests again" (at-rest-p host)))
    ;; What the screen shows: the swap chain's frame, presented, and not only drawn offscreen.
    (let ((hwnd (hwnd host)))
      (multiple-value-bind (origin-x origin-y) (win32:screen-to-client hwnd 0 0)
        (multiple-value-bind (pixel-width pixel-height) (win32:client-size hwnd)
          (multiple-value-bind (red green blue)
              (win32:screen-pixel (- (floor pixel-width 2) origin-x) (- (floor pixel-height 2) origin-y))
            (check "the screen shows the frame in the window" (and (= red 51) (= green 102) (= blue 153))
                   (format nil "~d ~d ~d" red green blue)))
          (let ((rect (multiple-value-list (win32:screen-pixel (- 40 origin-x) (- 40 origin-y))))
                (green (multiple-value-list (win32:screen-pixel (- 140 origin-x) (- 40 origin-y)))))
            (check "and the app's rectangle and image in it" (and (equal rect '(200 40 90))
                                                                 (equal green '(0 200 0)))
                   (format nil "~a ~a" rect green)))
          ;; Every third pixel of the label's box, on the screen and in the frame read back.
          (multiple-value-bind (width height pixels) (host:frame-pixels host)
            (declare (ignore height))
            (destructuring-bind (left top right bottom) (label-box host)
              (let ((differ (loop :for y :from top :below bottom :by 3
                                  :sum (loop :for x :from left :below right :by 3
                                             :count (not (equal (multiple-value-list
                                                                 (win32:screen-pixel (- x origin-x) (- y origin-y)))
                                                                (rgb-at pixels width x y)))))))
                (check "and the label, as frame-pixels has it" (zerop differ)
                       (format nil "~d pixels differ" differ))))))))
    ;; Work handed to the windows' thread.
    (check "call-on-ui-thread runs on the windows' thread and returns its values"
           (equal (multiple-value-list
                   (host:call-on-ui-thread host:*platform*
                                           (lambda () (values (host:ui-thread-p host:*platform*) 42))))
                  '(t 42)))
    (check "an error there is signalled in the caller"
           (handler-case (progn (host:call-on-ui-thread host:*platform* (lambda () (error "inside"))) nil)
             (error (condition) (search "inside" (princ-to-string condition)))))
    ;; The mouse.
    (let ((hwnd (hwnd host)))
      (win32:post-message hwnd win32:+wm-lbuttondown+ win32:+mk-lbutton+ (lparam 100 60))
      (win32:post-message hwnd win32:+wm-lbuttonup+ 0 (lparam 100 60))
      (win32:post-message hwnd win32:+wm-lbuttondown+ win32:+mk-lbutton+ (lparam 101 61))
      (win32:post-message hwnd win32:+wm-lbuttonup+ 0 (lparam 101 61))
      (check "a press arrives at its point in points"
             (wait-for (lambda () (latest host 'event:pointer-event
                                          (lambda (e) (and (eq (event:pointer-event-kind e) :down)
                                                           (= (event:pointer-event-x e) 50)
                                                           (= (event:pointer-event-y e) 30)
                                                           (= (event:pointer-event-buttons e) 1)
                                                           (eql (event:pointer-event-button e) 0)
                                                           (= (event:pointer-event-click-count e) 1)))))))
      (check "a second press soon after is a double click"
             (wait-for (lambda () (latest host 'event:pointer-event
                                          (lambda (e) (and (eq (event:pointer-event-kind e) :down)
                                                           (= (event:pointer-event-click-count e) 2)))))))
      (multiple-value-bind (origin-x origin-y) (win32:screen-to-client hwnd 0 0)
        (win32:post-message hwnd win32:+wm-mousewheel+ (ash win32:+wheel-delta+ 16)
                            (lparam (- 200 origin-x) (- 100 origin-y))))
      (check "a notch of the wheel arrives as a line, where the pointer is in the window"
             (wait-for (lambda () (latest host 'event:wheel-event
                                          (lambda (e) (and (= (event:wheel-event-x e) 100)
                                                           (= (event:wheel-event-y e) 50)
                                                           (= (event:wheel-event-dy e) 1)))))))
      ;; A resize.
      (multiple-value-bind (frame-width frame-height)
          (win32:adjust-window-rect 1200 800 (win32:window-dpi hwnd))
        (multiple-value-bind (x y) (win32:window-rect hwnd)
          (win32:set-window-pos hwnd x y frame-width frame-height)))
      (check "a resize is an event with the size in points"
             (wait-for (lambda () (latest host 'event:resize-event
                                          (lambda (e) (= (event:resize-event-width e) 600))))))
      (check "and the next frame has the new size"
             (wait-for (lambda () (and (host:host-idle-p host)
                                       (= (app-instance:context-width (host:host-context host)) 600)
                                       (= (app-instance:context-height (host:host-context host)) 400))))))
    ;; More windows, opened from this thread while the loop runs: where they open, and closing.
    (multiple-value-bind (fx fy fw) (win32:window-rect (hwnd host))
      (let* ((step (round (* 24 (app-instance:context-scale (host:host-context host)))))
             (gap (round (* 12 (app-instance:context-scale (host:host-context host)))))
             (second (host:open-host (make-instance 'probe :generation 1) :title "Second" :width 200
                                                                          :height 150 :main nil)))
        (check "a second window opens while the first is open" (host:wait-for-first-frame second))
        (multiple-value-bind (x y) (win32:window-rect (hwnd second))
          (check "with no placement, it opens below and to the right of the last" (and (= x (+ fx step))
                                                                                      (= y (+ fy step)))
                 (format nil "at ~d,~d; the first at ~d,~d" x y fx fy)))
        (let ((beside (host:open-host (make-instance 'probe :generation 1) :title "Beside" :width 200
                                                                           :height 150 :main nil
                                                                           :placement (list :beside host))))
          (check "a window opens beside another" (host:wait-for-first-frame beside))
          (multiple-value-bind (x y w) (win32:window-rect (hwnd beside))
            (check "on its right, or its left if there is no room, the gap apart, the tops lined up"
                   (and (= y fy) (or (= x (+ fx fw gap)) (= (+ x w) (- fx gap))))
                   (format nil "at ~d,~d, ~d wide; the first at ~d,~d, ~d wide" x y w fx fy fw)))
          (let ((owned (host:open-host (make-instance 'probe :generation 1) :title "Owned" :width 160
                                                                            :height 100 :main nil
                                                                            :owner second)))
            (check "a window that belongs to another opens" (host:wait-for-first-frame owned))
            (host:close-host :host second)
            (check "closing a window closes the windows that belong to it"
                   (wait-for (lambda () (not (host:host-open-p owned)))))
            (check "and leaves the loop running while a window is open"
                   (and (eq (host:event-loop-state) :running) (host:host-open-p host)
                        (host:host-open-p beside))))
          (host:close-host :host beside)
          (check "closing another leaves the loop running too" (eq (host:event-loop-state) :running)))))
    ;; Before the dialogs, which start COM on the windows' thread: UI Automation is read, and its
    ;; events heard, from a thread where COM was never started, as in an app that opens no dialog.
    (check-screen-reader)
    (check-keyboard)
    (check-input-method)
    (check-appearance)
    (check-file-dialogs)
    (check-menus)
    (let ((read (bolt:load-image (asdf:system-relative-pathname "almighty-bolt"
                                                                "t/fixtures/images/test-image@2x.png"))))
      (check "load-image reads a PNG, at the scale its name gives"
             (and (= (image:image-pixel-width read) 4) (= (image:image-scale read) 2))
             read))
    ;; Hot reload, through the windows' queue.
    (compile 'redefined '(lambda () 2))
    (check "compiling a definition makes the app again"
           (wait-for (lambda () (= (generation (host:host-app host)) 2)) 10))
    (check "and the window rests after it" (at-rest-p host))
    (device:report-debug-messages device)
    (check "the debug layer found nothing in any frame" (zerop (device:device-debug-count device))
           (format nil "~d" (device:device-debug-count device)))
    ;; Closing, and opening again.
    (host:close-host :host host)
    (check "the window closes" (not (host:host-open-p host)))
    (check "and the loop stops" (wait-for (lambda () (null (host:event-loop-state)))))
    (let ((again (host:open-host (make-instance 'probe :generation 1) :title "Win32 check, again"
                                                                       :width 300 :height 200)))
      (check "a window opened after the loop stopped starts it again" (host:wait-for-first-frame again))
      (host:close-host :host again)
      (check "and it closes too" (wait-for (lambda () (null (host:event-loop-state))))))))

(handler-case (run)
  (error (condition)
    (check "the check ran to the end" nil (princ-to-string condition))))
(format t "~&~:[The Win32 check FAILED (~d)~;The Win32 check passed~]~%" (zerop *failures*) *failures*)
(finish-output)
(uiop:quit (if (zerop *failures*) 0 1))
