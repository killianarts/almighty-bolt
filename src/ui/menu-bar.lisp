(defpackage #:almighty-bolt/ui/menu-bar
  (:use #:cl)
  (:local-nicknames (#:event #:almighty-bolt/event)
                    (#:core #:almighty-bolt/internals)
                    (#:box #:almighty-bolt/ui/box)
                    (#:hash #:almighty-bolt/ui/hash)
                    (#:ui #:almighty-bolt/ui/ui)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:widgets #:almighty-bolt/ui/widgets)
                    (#:overlays #:almighty-bolt/ui/overlays))
  (:export #:menus
           #:take-shortcuts
           #:describe-menu-bar
           #:bar-height
           #:shortcut-words
           #:+header-padding+
           #:+bar-padding+))

(in-package #:almighty-bolt/ui/menu-bar)

;;; The menu bar of the app's own menus (APP-MENU), drawn in the window, for a system that shows none
;;; (Linux; macOS and Windows have their own, and a context says which: CONTEXT-NATIVE-MENUS-P). It
;;; is described before the app, from the menus of the frame before, so that an item chosen in it is
;;; known when the app describes that menu in the same frame, and so that its open menu takes the
;;; keys first. It floats along the top of the window, and the screen is laid out under it
;;; (immediate.lisp). Its shortcuts are matched before the app sees any key, as a system's menu bar
;;; takes them.

(defconstant +header-padding+ 10f0 "Each side of a menu's title in the bar.")
(defconstant +bar-padding+ 3f0 "Above and below the titles, and before the first.")

(defstruct (bar-state (:constructor make-bar-state ()))
  ;; The index of the menu that is open, or NIL.
  (open nil)
  (menu (overlays:make-menu-state)))

(defun bar-key (owner)
  "The key OPEN-FLOAT gives the bar of OWNER, from which its titles' keys come."
  (let ((key (hash:mix (hash:mix owner (hash:hash-of :float)) (hash:hash-of :menu-bar))))
    (if (zerop key) 1 key)))

(defun bar-height ()
  (+ (theme:theme-row-height theme:*theme*) (* 2 +bar-padding+)))

(defun menus (ui)
  "The menus described in the frame last built, each a list of its title and its items."
  (loop :for i :below (length (ui:ui-menus ui)) :by 2
        :collect (list (aref (ui:ui-menus ui) i) (aref (ui:ui-menus ui) (1+ i)))))

;;; --- shortcuts ---

(defun item-words (item)
  "What an item of APP-MENU is called: itself, or the first of its list; :SEPARATOR stays itself."
  (if (consp item) (first item) item))

(defun key-words (key)
  (cond ((eql key #\Space) "Space")
        ((eql key #\Return) "Enter")
        ((eql key #\Backspace) "Backspace")
        ((eql key event:+key-delete-forward+) "Delete")
        ((eql key event:+key-left+) "Left")
        ((eql key event:+key-right+) "Right")
        ((eql key event:+key-up+) "Up")
        ((eql key event:+key-down+) "Down")
        (t (string (char-upcase key)))))

(defun shortcut-words (item)
  "The keys of ITEM's shortcut as a menu says them (\"Ctrl+Shift+S\"), or NIL if it has none."
  (when (consp item)
    (destructuring-bind (&key key shift option) (rest item)
      ;; The bar is drawn on a Mac only in a test.
      (and key (format nil "~a+~:[~;Shift+~]~:[~;Alt+~]~a" #+darwin "Cmd" #-darwin "Ctrl" shift option
                       (key-words key))))))

(defun shortcut-p (item pressed modifiers)
  "True if the key PRESSED with MODIFIERS held is ITEM's shortcut: the platform's key of shortcuts,
with Shift and Alt as the item says and no other."
  (when (consp item)
    (destructuring-bind (&key key shift option) (rest item)
      (and key
           (if (and (characterp key) (alpha-char-p key))
               (char-equal pressed key)
               (eql pressed key))
           (= (logand modifiers (logior event:+modifier-super+ event:+modifier-shift+
                                        event:+modifier-alt+ event:+modifier-control+))
              (logior event:+modifier-shortcut+
                      (if shift event:+modifier-shift+ 0)
                      (if option event:+modifier-alt+ 0)))))))

(defun find-shortcut (menus event)
  "The (title . item) of the first item of MENUS whose shortcut the key EVENT is, or NIL."
  (let ((modifiers (event:key-event-modifiers event))
        (pressed (event:key-event-logical-key event)))
    (when pressed
      (loop :for (title items) :in menus
            :do (dolist (item items)
                  (when (shortcut-p item pressed modifiers)
                    (return-from find-shortcut (cons title (first item)))))))))

(defun take-shortcuts (ui menus)
  "Choose the item of MENUS whose shortcut was pressed, and take the key from the frame."
  (when menus
    (dolist (event (copy-list (ui:ui-keys ui)))
      (let ((found (and (eq (event:key-event-kind event) :down) (find-shortcut menus event))))
        (when found
          (ui:consume-key ui event)
          (ui:consume-input ui event)
          (setf (ui:ui-menu-chosen ui) found))))))

;;; --- the bar ---

(defun choosable-p (item)
  (not (eq item :separator)))

(defun first-choosable (items)
  (or (position-if #'choosable-p items) -1))

(defun open-bar-menu (state index menus &key highlight)
  (let ((items (second (nth index menus))))
    (setf (bar-state-open state) index)
    (overlays:open-menu (bar-state-menu state) (if highlight (first-choosable items) -1))))

(defun close-bar-menu (state)
  (setf (bar-state-open state) nil
        (overlays:menu-state-open (bar-state-menu state)) nil))

(defun take-bar-keys (ui state menus)
  "F10 opens the first menu and closes the open one; Left and Right go from one open menu to the next."
  (let ((count (length menus))
        (open (bar-state-open state)))
    (dolist (event (copy-list (ui:ui-keys ui)))
      (when (eq (event:key-event-kind event) :down)
        (let ((key (event:key-event-logical-key event)))
          (cond ((and (eql key event:+key-f10+) (zerop (event:key-event-modifiers event)))
                 (ui:consume-key ui event)
                 (if open
                     (close-bar-menu state)
                     (open-bar-menu state 0 menus :highlight t))
                 (setf open (bar-state-open state)))
                ((and open
                      (event:plain-modifiers-p (event:key-event-modifiers event))
                      (or (eql key event:+key-left+) (eql key event:+key-right+)))
                 (ui:consume-key ui event)
                 (setf open (mod (+ open (if (eql key event:+key-left+) -1 1)) count))
                 (open-bar-menu state open menus :highlight t))))))
    ;; What is typed while a menu is open is the menu's, not the field's that has the keyboard.
    (when (bar-state-open state)
      (dolist (event (copy-list (ui:ui-inputs ui)))
        (when (typep event '(or event:text-input-event event:composition-event))
          (ui:consume-input ui event))))))

(defun describe-menu-bar (ui menus)
  "Describe the bar of MENUS (see MENUS): its open menu, if one is, and the titles along the top."
  (let* ((owner (let ((key (hash:mix hash:+seed+ (hash:hash-of :menu-bar))))
                  (if (zerop key) 1 key)))
         (state (ui:state-of ui owner #'make-bar-state)))
    (when (and (bar-state-open state) (>= (bar-state-open state) (length menus)))
      (close-bar-menu state))
    (take-bar-keys ui state menus)
    ;; Each title's key, as OPEN-BOX will make it, for where the last frame put it.
    (let ((open (bar-state-open state)))
      (when open
        (destructuring-bind (title items) (nth open menus)
          (let ((rect (ui:rect-of ui (hash:mix (bar-key owner) (hash:hash-of open)))))
            (multiple-value-bind (chosen closed)
                (overlays:menu ui (bar-key owner) (bar-state-menu state)
                               (mapcar #'item-words items)
                               (ui:make-float-spec :placement :at
                                                   :x (if rect (ui:rect-x rect) 0f0)
                                                   :y (float (bar-height) 1f0))
                               :hints (mapcar #'shortcut-words items))
              (when chosen
                (setf (ui:ui-menu-chosen ui) (cons title (item-words (nth chosen items)))))
              (when closed
                (close-bar-menu state)))))))
    (multiple-value-bind (bar open-box)
        (ui:open-float ui :menu-bar owner :menu-bar
                       (ui:make-float-spec :placement :at
                                           :min-width (let ((context (ui:ui-context ui)))
                                                        (if context (core:context-width context) 0f0))))
      (setf (box:box-interactive bar) t)
      (when (and (= (ui:ui-hot ui) (box:box-key bar)) (ui:ui-pressed ui))
        (ui:consume-press ui))
      (loop :for (title) :in menus
            :for i :from 0
            :do (let* ((header (ui:open-box ui :menu-bar-item :id i))
                       (key (box:box-key header)))
                  (setf (box:box-text header) title
                        (box:box-interactive header) t)
                  (when (= (ui:ui-hot ui) key)
                    (cond ((ui:ui-pressed ui)
                           (ui:consume-press ui)
                           (if (eql (bar-state-open state) i)
                               (close-bar-menu state)
                               (open-bar-menu state i menus))
                           (setf (ui:ui-consumed ui) t))
                          ;; With a menu open, the pointer moving to another title opens that one.
                          ((and (bar-state-open state) (ui:ui-moved ui) (/= (bar-state-open state) i))
                           (open-bar-menu state i menus)
                           (setf (ui:ui-consumed ui) t))))
                  (setf (box:box-n2 header) (if (eql (bar-state-open state) i) 1f0 0f0)
                        (box:box-n3 header) (if (or (eql (bar-state-open state) i) (= (ui:ui-hot ui) key)) 1 0))
                  (ui:close-box ui)))
      (ui:close-float ui open-box))
    nil))
