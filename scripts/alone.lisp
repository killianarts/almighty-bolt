;;;; The library with no design system loaded: it has no theme and no style, it says so before it opens a
;;;; window, and a theme of the app's own is all that it needs. Run by scripts/test.lisp, from the project's
;;;; directory, in a Lisp of its own.

(require :asdf)
(asdf:initialize-source-registry
 (list :source-registry (list :exclude ".claude") (list :tree (uiop:getcwd)) :ignore-inherited-configuration))
(asdf:load-system "almighty-bolt/test-support")

(defun check (what true)
  (format t "~&~:[FAIL~;ok~]    ~a~%" true what)
  (unless true (uiop:quit 1)))

(check "There is no theme" (null (almighty-bolt:theme-names)))
(check "There is no style" (null (almighty-bolt:style-names)))
(check "Neither is any design system's code loaded"
       (loop :for package :in (list-all-packages)
             :never (search "ALMIGHTY-BOLT-" (package-name package))))

(defun make-hello ()
  (lambda () (almighty-bolt:label "Hello" :id :hello)))

(let ((condition (handler-case (progn (almighty-bolt:run-app 'make-hello) nil)
                   (almighty-bolt:no-window-theme (condition) condition))))
  (check "An app is not opened, and is told what to load"
         (and condition (search "almighty-bolt-almighty" (princ-to-string condition)))))

;;; A style that draws two things, and a theme for it.
(almighty-bolt:define-style bare-style ())
(defmethod almighty-bolt:paint-background ((style bare-style) canvas width height theme)
  (almighty-bolt:push-rect canvas 0 0 width height (almighty-bolt:theme-setting theme :background)))
(almighty-bolt:define-theme :bare ()
  :background "#203040" :text "#ffffff" :accent "#ffcc00" :style :bare)
(almighty-bolt:set-window-themes :light :bare)

(let ((screen (almighty-bolt/test-support/screen:show 'make-hello)))
  (check "An app is drawn in a theme and a style of its own"
         (and (eql #x203040FF (almighty-bolt/test-support/screen:color-at screen 1 1))
              (string= "Hello" (almighty-bolt/test-support/screen:text-in screen :hello)))))
