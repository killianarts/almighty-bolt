(defpackage #:almighty-bolt/platform/windows/menu
  (:use #:cl)
  (:export #:make-menu-bar
           #:destroy-menu
           #:menu-bar-handle
           #:menu-bar-items
           #:menu-bar-shortcuts
           #:+first-command+))

(in-package #:almighty-bolt/platform/windows/menu)

;;; A window's menu bar, of the app's own menus (see APP-MENU): each a title and items, an item a
;;; string, :SEPARATOR or (string &key key shift option). An item with a key has the platform's
;;; shortcut, Control and the key (with Shift and Alt, which is Option's place, if those are true),
;;; written after a tab as Windows writes it ("Save\tCtrl+S"); the menu bar does not answer it, the
;;; window does, from its key messages, as Windows's own accelerator tables would. An item chosen comes
;;; to the window as WM_COMMAND with its number, which is +FIRST-COMMAND+ and up, in order.

(defconstant +first-command+ 100)
(defconstant +mf-string+ #x0000)
(defconstant +mf-popup+ #x0010)
(defconstant +mf-separator+ #x0800)

(defstruct (menu-bar (:constructor %make-menu-bar (handle items shortcuts)))
  ;; The HMENU.
  handle
  ;; Each item's menu title and its own, by its number less +FIRST-COMMAND+.
  (items #() :type simple-vector)
  ;; Each item with a shortcut: (character shift option menu item).
  (shortcuts '() :type list))

(defun shown-title (title)
  "TITLE as the menu shows it: an & would mark the next letter as the one Alt chooses it by."
  (with-output-to-string (out)
    (loop :for c :across title
          :do (when (char= c #\&) (write-char #\& out))
              (write-char c out))))

(defun append-item (menu flags id text)
  (cffi:with-foreign-string (wide text :encoding :utf-16le)
    (cffi:foreign-funcall "AppendMenuW" :pointer menu :uint32 flags :uint64 id :pointer wide :int32)))

(defun make-menu-bar (menus)
  "A menu bar of MENUS, a list of each menu's title then its items, which DESTROY-MENU lets go of."
  (let ((bar (cffi:foreign-funcall "CreateMenu" :pointer))
        (items '())
        (shortcuts '())
        (id +first-command+))
    (loop :for (title specs) :on menus :by #'cddr
          :do (let ((popup (cffi:foreign-funcall "CreatePopupMenu" :pointer)))
                (dolist (spec specs)
                  (if (eq spec :separator)
                      (append-item popup +mf-separator+ 0 "")
                      (destructuring-bind (name &key key shift option) (if (stringp spec) (list spec) spec)
                        (append-item popup +mf-string+ id
                                     (format nil "~a~@[~c~a~]" (shown-title name) (and key #\Tab)
                                             (and key (format nil "Ctrl+~:[~;Shift+~]~:[~;Alt+~]~:@(~c~)"
                                                              shift option key))))
                        (push (cons title name) items)
                        (when key (push (list key shift option title name) shortcuts))
                        (incf id))))
                (append-item bar +mf-popup+ (cffi:pointer-address popup) (shown-title title))))
    (%make-menu-bar bar (coerce (nreverse items) 'simple-vector) shortcuts)))

(defun destroy-menu (bar)
  "Let go of the menu bar BAR and its menus, if it is one."
  (when bar
    (cffi:foreign-funcall "DestroyMenu" :pointer (menu-bar-handle bar) :int32))
  nil)
