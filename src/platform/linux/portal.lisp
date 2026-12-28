(defpackage #:almighty-bolt/platform/linux/portal
  (:use #:cl)
  (:local-nicknames (#:dbus #:almighty-bolt/platform/linux/dbus))
  (:export #:portal
           #:open-portal
           #:close-portal
           #:portal-bus
           #:portal-appearance
           #:portal-choose-file
           #:file-path))

(in-package #:almighty-bolt/platform/linux/portal)

;;; The desktop's portal (xdg-desktop-portal), over the session bus: whether the desktop is shown dark
;;; or light, and its Open and Save dialogs. Nothing here waits for the portal but the first asking of
;;; the appearance, and that for half a second; the rest comes to the windows' loop as it polls the
;;; bus. Without a session bus, or without a portal, windows are light and a file dialog answers as if
;;; cancelled.

(defparameter *destination* "org.freedesktop.portal.Desktop")
(defparameter *path* "/org/freedesktop/portal/desktop")

(defstruct (portal (:constructor %make-portal (bus on-appearance)))
  (bus nil)
  ;; :DARK or :LIGHT, as the desktop says.
  (appearance :light)
  (on-appearance (constantly nil))
  ;; The dialogs waited for: the request's object path and what is called with the path chosen.
  (requests (make-hash-table :test 'equal))
  (next-token 0))

(defun appearance-of (color-scheme)
  "1 is a preference for dark; 0 (none) and 2 (light) are light."
  (if (eql color-scheme 1) :dark :light))

(defun set-appearance (portal color-scheme)
  (let ((appearance (appearance-of color-scheme)))
    (unless (eq appearance (portal-appearance portal))
      (setf (portal-appearance portal) appearance)
      (funcall (portal-on-appearance portal) appearance))))

;;; --- files ---

(defun file-path (uri)
  "The path that URI, a file: URI, names, or NIL if it is no such URI."
  (let ((prefix "file://"))
    (when (and (> (length uri) (length prefix)) (string= prefix uri :end2 (length prefix)))
      (let* ((start (position #\/ uri :start (length prefix)))
             (octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
        (when start
          (loop :with i := start
                :while (< i (length uri))
                :do (let* ((char (char uri i))
                           (code (and (char= char #\%) (< (+ i 2) (length uri))
                                      (parse-integer uri :start (1+ i) :end (+ i 3) :radix 16 :junk-allowed t))))
                      (cond (code (vector-push-extend code octets)
                                  (incf i 3))
                            (t (loop :for octet :across (sb-ext:string-to-octets (string char) :external-format :utf-8)
                                     :do (vector-push-extend octet octets))
                               (incf i)))))
          (sb-ext:octets-to-string (coerce octets '(simple-array (unsigned-byte 8) (*)))
                                   :external-format :utf-8))))))

(defun finish-request (portal path chosen)
  (let ((callback (gethash path (portal-requests portal))))
    (when callback
      (remhash path (portal-requests portal))
      (funcall callback chosen))))

(defun response (portal message)
  "A dialog has closed: its response (0 is a choice made) and results."
  (destructuring-bind (&optional (code 1) results &rest rest) (dbus:message-arguments message)
    (declare (ignore rest))
    (let ((uri (first (cdr (assoc "uris" results :test #'equal)))))
      (finish-request portal (dbus:message-path message)
                      (and (eql code 0) uri (file-path uri))))))

(defun request-path (portal token)
  "Where the portal will put the request called TOKEN: under this connection's name."
  (let ((name (dbus:bus-name (portal-bus portal))))
    (format nil "~a/request/~a/~a" *path* (substitute #\_ #\. (remove #\: name)) token)))

(defun portal-choose-file (portal parent kind types name callback)
  "Show the desktop's dialog: KIND :open or :save, over the window PARENT names (\"wayland:HANDLE\", or
\"\"), allowing the extensions TYPES, offering NAME to save as. CALLBACK is called, later, with the
path chosen or NIL."
  (let* ((token (format nil "almightybolt~d" (incf (portal-next-token portal))))
         (path (request-path portal token))
         (options (append (list (cons "handle_token" (list :variant "s" token))
                                (cons "modal" (list :variant "b" t)))
                          (when types
                            (list (cons "filters"
                                        (list :variant "a(sa(us))"
                                              (list (list (format nil "~{*.~a~^, ~}" types)
                                                          (loop :for type :in types
                                                                :collect (list 0 (format nil "*.~a" type)))))))))
                          (when (and name (eq kind :save))
                            (list (cons "current_name" (list :variant "s" name)))))))
    (setf (gethash path (portal-requests portal)) callback)
    (dbus:call-async (portal-bus portal) *destination* *path* "org.freedesktop.portal.FileChooser"
                     (if (eq kind :save) "SaveFile" "OpenFile")
                     "ssa{sv}" (list parent (if (eq kind :save) "Save File" "Open File") options)
                     (lambda (reply &optional error)
                       (cond (error (finish-request portal path nil))
                             ;; A portal older than handle_token names the request itself.
                             ((and (first reply) (not (equal (first reply) path)))
                              (let ((callback (gethash path (portal-requests portal))))
                                (when callback
                                  (remhash path (portal-requests portal))
                                  (setf (gethash (first reply) (portal-requests portal)) callback)))))))))

;;; --- the portal ---

(defun open-portal (on-appearance)
  "The desktop's portal, or NIL if there is no session bus. ON-APPEARANCE is called with :DARK or
:LIGHT when that changes from :LIGHT, and each time after."
  (handler-case
      (let* ((bus (dbus:open-session-bus))
             (portal (%make-portal bus on-appearance))
             (answered nil))
        (dbus:add-match bus (format nil "type='signal',sender='~a',interface='org.freedesktop.portal.Request',~
                                         member='Response'" *destination*))
        (dbus:add-match bus (format nil "type='signal',sender='~a',interface='org.freedesktop.portal.Settings',~
                                         member='SettingChanged'" *destination*))
        (dbus:on-signal bus "org.freedesktop.portal.Request" "Response"
                     (lambda (message) (response portal message)))
        (dbus:on-signal bus "org.freedesktop.portal.Settings" "SettingChanged"
                     (lambda (message)
                       (destructuring-bind (&optional namespace key value) (dbus:message-arguments message)
                         (when (and (equal namespace "org.freedesktop.appearance") (equal key "color-scheme"))
                           (set-appearance portal value)))))
        (dbus:call-async bus *destination* *path* "org.freedesktop.portal.Settings" "Read"
                         "ss" (list "org.freedesktop.appearance" "color-scheme")
                         (lambda (reply &optional error)
                           (setf answered t)
                           (unless error
                             (set-appearance portal (first reply)))))
        ;; A moment for the answer, so that the first frame is right; a portal that has to be started
        ;; answers later.
        (dbus:wait-for bus (lambda () answered) 0.5)
        portal)
    (dbus:dbus-error () nil)))

(defun close-portal (portal)
  (when portal
    (dbus:close-bus (portal-bus portal))))
