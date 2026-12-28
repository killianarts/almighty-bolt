(defpackage #:almighty-bolt/mobile/context
  (:use #:cl)
  (:local-nicknames (#:n #:almighty-bolt/mobile/native)
                    (#:text #:almighty-bolt/mobile/text)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:dl #:almighty-bolt/display-list))
  (:export #:mobile-context
           #:make-mobile-context
           #:mobile-context-native
           #:mobile-context-atlases
           #:mobile-context-file-choices))

(in-package #:almighty-bolt/mobile/context)

;;; What an app can see of a phone: its text, drawn through the shell, and the system's pasteboard,
;;; haptics and file picker.

(defstruct (mobile-context (:include app-instance:context))
  (native nil)
  (atlases nil)
  ;; Name -> ((size weight tracking) . font), as the desktop's hosts keep fonts.
  (fonts (make-hash-table :test 'equal) :read-only t)
  ;; The callbacks of the file pickers that are up, by their tokens.
  (file-choices (make-hash-table) :read-only t)
  (next-token 0 :type fixnum))

(defun weight-number (weight)
  (if (numberp weight)
      (round weight)
      (ecase weight
        (:thin 100) (:extra-light 200) (:light 300) (:regular 400) (:medium 500)
        (:semibold 600) (:bold 700) (:extra-bold 800) (:black 900))))

(defmethod app-instance:context-font ((context mobile-context) name size &optional weight tracking)
  (let ((fonts (mobile-context-fonts context))
        (weight (or weight :regular))
        (tracking (or tracking 0)))
    (multiple-value-bind (entries present) (gethash name fonts)
      (or (loop :for (key . font) :in entries
                :when (and (= (first key) size) (eql (second key) weight) (= (third key) tracking))
                  :return font)
          (let ((font (text:make-font (mobile-context-native context) name size
                                      (weight-number weight) tracking)))
            (setf (gethash (if present name (copy-seq name)) fonts)
                  (acons (list size weight tracking) font entries))
            font)))))

(defmethod app-instance:context-font-metrics ((context mobile-context) font)
  (values (text:font-ascent font) (text:font-descent font)))

(defmethod app-instance:context-measure ((context mobile-context) font string)
  (text:measure (mobile-context-native context) font string))

(defmethod app-instance:context-break-lines ((context mobile-context) font string width)
  (text:break-lines (mobile-context-native context) font string width))

(defmethod app-instance:context-caret-x ((context mobile-context) font string index)
  (text:caret-x (mobile-context-native context) font string index))

(defmethod app-instance:context-index-at-x ((context mobile-context) font string x)
  (text:index-at-x (mobile-context-native context) font string x))

(defmethod app-instance:context-caret-rect ((context mobile-context) font string index)
  (text:caret-rect (mobile-context-native context) font string index))

(defmethod app-instance:context-push-text ((context mobile-context) display-list font string x
                                           baseline color &optional turn)
  (text:push-line (mobile-context-native context) (mobile-context-atlases context) display-list
                  font string x baseline color turn))

(defmethod app-instance:context-push-image ((context mobile-context) display-list image x y width
                                            height &key tint (opacity 1))
  (let* ((atlases (mobile-context-atlases context))
         (scale (app-instance:context-scale context)))
    ;; The image's top left is put on a whole pixel, as a glyph's is.
    (dl:push-image display-list (/ (fround (* x scale)) scale) (/ (fround (* y scale)) scale)
                   width height
                   (text:image-index (mobile-context-native context) atlases image)
                   (or tint (dl:pack-color 255 255 255 (round (* 255 (max 0 (min 1 opacity))))))
                   (and tint t))))

(defmethod app-instance:context-forget-glyphs ((context mobile-context))
  (text:clear-atlases (mobile-context-native context) (mobile-context-atlases context)))

(defmethod app-instance:context-haptic ((context mobile-context) kind)
  (check-type kind (member :selection :light :medium :heavy :success :warning :error))
  (n:native-haptic (mobile-context-native context) kind)
  nil)

(defmethod app-instance:context-clipboard-text ((context mobile-context))
  (n:native-clipboard-text (mobile-context-native context)))

(defmethod app-instance:context-set-clipboard-text ((context mobile-context) string)
  (n:native-set-clipboard-text (mobile-context-native context) string)
  string)

(defmethod app-instance:context-choose-file ((context mobile-context) kind types name callback)
  (let ((token (incf (mobile-context-next-token context))))
    (setf (gethash token (mobile-context-file-choices context)) callback)
    (n:native-choose-file (mobile-context-native context) token kind types name)))
