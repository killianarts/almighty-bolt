(defpackage #:almighty-bolt/render/host-context
  (:use #:cl)
  (:local-nicknames (#:app-instance #:almighty-bolt/app-instance)
                    (#:draw #:almighty-bolt/render/draw-text)
                    #+darwin (#:font #:almighty-bolt/text/font)
                    #+darwin (#:line #:almighty-bolt/text/line)
                    #+darwin (#:renderer #:almighty-bolt/render/metal/renderer)
                    #+win32 (#:font #:almighty-bolt/text/directwrite/font)
                    #+win32 (#:line #:almighty-bolt/text/directwrite/line)
                    #+win32 (#:renderer #:almighty-bolt/render/d3d11/renderer)
                    #+linux (#:font #:almighty-bolt/text/pango/font)
                    #+linux (#:line #:almighty-bolt/text/pango/line)
                    #+linux (#:renderer #:almighty-bolt/render/gl/renderer))
  (:export #:render-context
           #:render-context-renderer
           #:render-context-fonts))

(in-package #:almighty-bolt/render/host-context)

;;; Shared host drawing context: font cache, text measurement/shaping and glyph emission, shared
;;; between the macOS, Windows and Linux hosts.

(defstruct (render-context (:include app-instance:context)
                           (:constructor nil)
                           (:conc-name render-context-))
  (renderer nil :read-only t)
  (fonts (make-hash-table :test 'equal) :read-only t))

#+(or darwin win32 linux)
(progn
  (defmethod app-instance:context-font ((context render-context) name size &optional weight tracking)
    (let ((fonts (render-context-fonts context))
          (weight (or weight :regular))
          (tracking (or tracking 0)))
      (multiple-value-bind (entries present) (gethash name fonts)
        ;; By name, then by size, weight (as given: :bold and 700 are kept apart, which costs a
        ;; font) and tracking, so that asking again allocates nothing.
        (or (loop :for (key . font) :in entries
                  :when (and (= (first key) size) (eql (second key) weight) (= (third key) tracking))
                    :return font)
            (let ((font (font:make-font name size weight tracking)))
              ;; The caller's string may change later, so keep a copy as the key.
              (setf (gethash (if present name (copy-seq name)) fonts)
                    (acons (list size weight tracking) font entries))
              font)))))

  (defmethod app-instance:context-font-metrics ((context render-context) font)
    (values (font:font-ascent font) (font:font-descent font)))

  (defmethod app-instance:context-measure ((context render-context) font string)
    (line:measure-text font string))

  (defmethod app-instance:context-break-lines ((context render-context) font string width)
    (line:break-lines font string width))

  (defmethod app-instance:context-caret-x ((context render-context) font string index)
    (line:caret-x (line:get-line font string) index))

  (defmethod app-instance:context-index-at-x ((context render-context) font string x)
    (line:index-at-x (line:get-line font string) x))

  (defmethod app-instance:context-caret-rect ((context render-context) font string index)
    (line:caret-rect (line:get-line font string) index))

  (defmethod app-instance:context-push-text ((context render-context) display-list font string x baseline color
                                             &optional turn)
    (draw:push-line display-list (renderer:renderer-atlas (render-context-renderer context))
                    (line:get-line font string) (float x 1f0) (float baseline 1f0) color turn)))
