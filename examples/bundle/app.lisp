(defpackage #:almighty-bolt-bundle-sample/app
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt))
  (:export #:make-sample))

(in-package #:almighty-bolt-bundle-sample/app)

;;; An app with files of its own: a picture and a font, both named relative to this directory. Run
;;; while it is developed, they are read from here; bundled (make bundle), from inside the bundle.
;;;
;;;   (bolt:open-app 'make-sample :title "Bolt Sample" :width 420 :height 320)

(bolt:resources-from)

(defun make-sample ()
  ;; Read when the app is made, not at top level: a bundled app has its files somewhere else than
  ;; they were when it was built.
  (let ((logo (bolt:load-image (bolt:resource "assets/logo@2x.png")))
        (family (first (bolt:load-font-file
                        (bolt:resource "assets/fonts/DejaVuSansMono-Oblique.ttf")))))
    (bolt:session-let ((count 0))
      (lambda ()
        (bolt:safe-area ()
          (bolt:padding (:all 24)
            (bolt:column (:gap 12 :cross-align :center)
              (bolt:image logo :id :logo :label "A lightning bolt")
              (bolt:label "Set in a font the app carries" :id :own-font :font family :size 17)
              (bolt:row (:gap 12 :cross-align :center)
                (bolt:label (format nil "Pressed ~d time~:p" count) :id :count :live t)
                (when (bolt:button "Press" :id :press)
                  (incf count)))
              (bolt:paragraph (format nil "Resources: ~a" (bolt:resource-directory))
                              :id :where :size 11 :selectable t))))))))
