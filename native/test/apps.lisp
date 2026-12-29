(defpackage #:almighty-bolt-native-test/apps
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:api #:almighty-bolt/mobile/c-api)
                    (#:counter #:almighty-bolt-examples/counter)
                    (#:todo #:almighty-bolt-examples/todo)))

(in-package #:almighty-bolt-native-test/apps)

;;; The apps the C harness opens, by name. A phone's app registers its own the same way.

(defun make-probe ()
  "What the counter and the todo list do not ask of a shell: an image, a haptic, the file chooser and
text that wraps,
inside the safe area."
  (let ((picture (bolt:make-image 4 2 (coerce (loop :repeat 8 :append '(255 128 0 255))
                                              '(vector (unsigned-byte 8)))
                                  :scale 1)))
    (bolt:session-let ((chosen "none"))
      (lambda ()
        (bolt:safe-area ()
          (bolt:padding (:all 24)
            (bolt:column (:gap 12)
              (bolt:image picture :id :picture :label "Picture" :width 40 :height 20)
              (when (bolt:button "Buzz" :id :buzz)
                (bolt:haptic :success))
              (let* ((show (bolt:button "Choose" :id :choose))
                     (path (bolt:open-file-dialog :id :file :show show :types '("txt" "md"))))
                (when path
                  (setf chosen (namestring path))))
              ;; Back forgets the file, and is the system's while there is none.
              (when (and (string/= chosen "none") (bolt:back-pressed))
                (setf chosen "none"))
              (bolt:label chosen :id :chosen)
              (bolt:paragraph "Milk 🥛 and eggs, bread and butter, apples and pears and a bag of flour."
                              :id :long))))))))

(defun make-files ()
  "A picture and a font from the app's own files, which the shell reads."
  (let ((picture (bolt:load-image (bolt:resource "assets/logo@2x.png")))
        (family (first (bolt:load-font-file
                        (bolt:resource "assets/fonts/DejaVuSansMono-Oblique.ttf")))))
    (lambda ()
      (bolt:padding (:all 24)
        (bolt:column (:gap 12)
          (bolt:image picture :id :picture :label "Picture")
          (bolt:label family :id :family :font family))))))

(defun make-panels ()
  "A button for each thing the system shows over an app, and what came back of the last."
  (bolt:session-let ((answer "nothing"))
    (lambda ()
      (bolt:column ()
        (bolt:label answer :id :answer)
        (flet ((got (value)
                 (when value
                   (setf answer (format nil "~(~s~)" value)))))
          (got (bolt:open-photo-dialog :id :photo :show (bolt:button "Photo" :id :photo-button)))
          (when (bolt:share-dialog :id :share :show (bolt:button "Share" :id :share-button)
                                   :text "Bread" :url "https://example.com/")
            (setf answer "shared"))
          (got (bolt:alert-dialog :id :alert :show (bolt:button "Alert" :id :alert-button)
                                  :title "Delete it?" :message "It is gone for good."
                                  :buttons '("Keep" "Delete") :destructive "Delete"))
          (got (bolt:date-dialog :id :date :show (bolt:button "Date" :id :date-button)
                                 :date '(2026 12 29)))
          (got (bolt:web-sign-in-dialog :id :web :show (bolt:button "Sign in" :id :web-button)
                                        :url "https://example.com/sign-in" :scheme "boltsample")))))))

(defun make-reloadable ()
  "An app that the reload tests define again: what it counts is to outlast that."
  (bolt:session-let ((count 0))
    (lambda ()
      (bolt:row ()
        (bolt:label (format nil "~d" count) :id :count)
        (when (bolt:button "Count" :id :more)
          (incf count))))))

(api:register-app "reloadable" 'make-reloadable)
(api:register-app "panels" 'make-panels)
(api:register-app "files" 'make-files)
(api:register-app "counter" 'counter:make-counter)
(api:register-app "todo" 'todo:make-todo)
(api:register-app "probe" 'make-probe)
