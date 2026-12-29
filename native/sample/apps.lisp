(defpackage #:almighty-bolt-mobile-sample/apps
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:api #:almighty-bolt/mobile/c-api)
                    (#:counter #:almighty-bolt-examples/counter)
                    (#:todo #:almighty-bolt-examples/todo)
                    (#:gallery #:almighty-bolt-examples/gallery)
                    (#:registry #:almighty-bolt-7guis/common/registry)))

(in-package #:almighty-bolt-mobile-sample/apps)

;;; The apps of the phone samples: the examples and the 7GUIs tasks, as they are on a desktop, kept
;;; clear of the status bar, the home indicator and the keyboard, and one with somewhere to go back
;;; from.

(defun in-safe-area (constructor)
  (lambda ()
    (let ((view (funcall constructor)))
      (lambda ()
        (bolt:safe-area ()
          (funcall view))))))

(defun make-files ()
  "A picture and a font the app carries, which the system reads (build.sh puts them in the app)."
  (let ((picture (bolt:load-image (bolt:resource "assets/logo@2x.png")))
        (family (first (bolt:load-font-file
                        (bolt:resource "assets/fonts/DejaVuSansMono-Oblique.ttf")))))
    (lambda ()
      (bolt:padding (:all 24)
        (bolt:column (:gap 12)
          (bolt:image picture :id :picture :label "A lightning bolt")
          (bolt:label "Set in a font the app carries" :id :own :font family :size 17)
          (bolt:label family :id :family)
          ;; What the font lacks is drawn by the system's.
          (bolt:label "日本語 and 🥛" :id :fallback :font family :size 17))))))

(defun make-places ()
  "A list of places, each on a screen of its own, which back leaves. Back is asked for only there,
so that on the list it stays the system's."
  (bolt:session-let ((place nil))
    (lambda ()
      (bolt:padding (:all 24)
        (bolt:column (:gap 12)
          (cond (place
                 (bolt:label place :id :title)
                 (bolt:label "Go back for the list." :id :hint)
                 (when (bolt:back-pressed)
                   (setf place nil)))
                (t
                 (bolt:label "Places" :id :title)
                 (dolist (name '("Harbor" "Orchard"))
                   (when (bolt:button name :id name)
                     (setf place name))))))))))

(defun seconds-since (time)
  (/ (- (get-internal-real-time) time) internal-time-units-per-second))

(defun make-tabs ()
  "The phone's own ways about: a tab bar, screens pushed over one another, a list pulled to be
refreshed, a sheet, and a menu that a finger held still opens. The bars keep clear of the system's
parts themselves, so this one is not put in the safe area as the others are."
  (bolt:session-let ((tab 0) (path (list "Places")) (fetched 0) (asked nil) (sheet nil) (picked "Nothing"))
    (lambda ()
      ;; A refresh takes a second; what says it is busy asks for the frames meanwhile.
      (when (and asked (> (seconds-since asked) 1))
        (setf asked nil)
        (incf fetched))
      (bolt:column (:gap 0 :fill t)
        (case tab
          (0 (bolt:nav-stack (place path :id :stack :title place :back (pop path))
               (if (equal place "Places")
                   (bolt:scroll (:id :places :flex 1 :refreshing (and asked t)
                                 :on-refresh (lambda () (setf asked (get-internal-real-time))))
                     (bolt:label (format nil "Refreshed ~d times" fetched) :id :fetched)
                     (dotimes (i 30)
                       (let ((name (format nil "Place ~d" i)))
                         (when (bolt:button name :id (list :place i))
                           (push name path)))))
                   (bolt:padding (:all 24)
                     (bolt:label "Go back from the left edge, or with the button." :id :hint)))))
          (t (bolt:safe-area (:edges '(:top :left :right) :keyboard nil :flex 1)
               (bolt:padding (:all 24)
                 (bolt:column (:gap 16)
                   (bolt:label (format nil "Picked: ~a" picked) :id :picked)
                   (when (bolt:button "Open the sheet" :id :open)
                     (setf sheet t))
                   (let ((choice (bolt:context-menu (:id :held :items '("Copy" "Share" "Delete"))
                                   (bolt:label "Hold a finger here for a menu." :id :hold))))
                     (when choice
                       (setf picked choice)))
                   (when (bolt:bottom-sheet (:id :sheet :open sheet)
                           (bolt:scroll (:id :things :flex 1)
                             (dotimes (i 30)
                               (when (bolt:button (format nil "Thing ~d" i) :id (list :thing i))
                                 (setf picked (format nil "Thing ~d" i)
                                       sheet nil)))))
                     (setf sheet nil)))))))
        (multiple-value-bind (new changed) (bolt:tab-bar '("Places" "More") tab :id :tabs :badges (list nil (and (plusp fetched) fetched)))
          (when changed
            (setf tab new)))))))

(defun make-glass ()
  "Bands of color with a frosted pane over them, which a finger drags: a backdrop blur."
  (bolt:session-let ((at 80f0))
    (lambda ()
      (bolt:padding (:all 24)
        (bolt:column (:gap 12)
          (bolt:label "Drag the frosted pane" :id :title)
          (let ((top at))
            (dolist (event (bolt:canvas 320 480
                                        (lambda (list context width height)
                                          (declare (ignore context height))
                                          (loop :for i :below 12
                                                :for color :in '#1=(#xE0524AFF #xF2B134FF #x4BA36BFF
                                                                    #x2F6FB5FF . #1#)
                                                :do (bolt:push-rounded-rect list 0 (* 40 i) width 36 8 color))
                                          (bolt:push-backdrop-blur list 40 top 240 140 16 24
                                                                   (bolt:pack-color 255 255 255 90)))
                                        :id :pane :labelled-by :title))
              (when (member (first event) '(:press :drag))
                (setf at (float (- (third event) 70) 1f0))))))))))

(defun make-access ()
  "What a screen reader is to find though it says nothing yet: an empty text area, and a button
that opens a menu. For the shells' tests."
  (bolt:session-let ((notes "") (chosen "Nothing"))
    (lambda ()
      (bolt:padding (:all 24)
        (bolt:column (:gap 12)
          (let ((choice (bolt:menu-button "Actions" '("Copy" "Share") :id :actions)))
            (when choice
              (setf chosen choice)))
          (bolt:label (format nil "Chosen: ~a" chosen) :id :chosen)
          (multiple-value-bind (text changed)
              (bolt:text-area notes :id :notes :width 240 :rows 2)
            (when changed (setf notes text))))))))

(defun make-panels ()
  "A button for each thing the system shows over an app, and what came back of the last."
  (bolt:session-let ((answer "nothing"))
    (lambda ()
      (bolt:padding (:all 24)
        (bolt:column (:gap 12)
          (bolt:label answer :id :answer)
          (flet ((got (value)
                   (when value
                     (setf answer (princ-to-string value)))))
            (got (bolt:open-photo-dialog :id :photo :show (bolt:button "Photo" :id :photo-button)))
            (when (bolt:share-dialog :id :share :text "Bread and butter"
                                     :show (bolt:button "Share" :id :share-button))
              (setf answer "shared"))
            (got (bolt:alert-dialog :id :alert :show (bolt:button "Alert" :id :alert-button)
                                    :title "Delete it?" :message "It is gone for good."
                                    :buttons '("Keep" "Delete") :destructive "Delete"))
            (let ((date (bolt:date-dialog :id :date :show (bolt:button "Date" :id :date-button)
                                          :date '(2026 12 29))))
              (when date
                (setf answer (format nil "~{~d~^-~}" date))))
            (got (bolt:web-sign-in-dialog :id :web :show (bolt:button "Sign in" :id :web-button)
                                          :url "https://example.com/" :scheme "boltsample"))))))))

(api:register-app "panels" (in-safe-area 'make-panels))
(api:register-app "access" (in-safe-area 'make-access))
(api:register-app "tabs" 'make-tabs)
(api:register-app "glass" (in-safe-area 'make-glass))
(api:register-app "files" (in-safe-area 'make-files))
(api:register-app "places" (in-safe-area 'make-places))
(api:register-app "counter" (in-safe-area 'counter:make-counter))
(api:register-app "todo" (in-safe-area 'todo:make-todo))
(api:register-app "gallery" (in-safe-area 'gallery:make-gallery))

(dolist (app (registry:all-apps))
  (api:register-app (format nil "7guis-~(~a~)" (registry:app-task app))
                    (in-safe-area (registry:app-constructor app))))
