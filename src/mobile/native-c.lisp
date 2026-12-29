(defpackage #:almighty-bolt/mobile/native-c
  (:use #:cl)
  (:local-nicknames (#:n #:almighty-bolt/mobile/native))
  (:export #:make-c-native
           #:decode
           #:encode))

(in-package #:almighty-bolt/mobile/native-c)

;;; The shell behind native/include/bolt_mobile.h: each generic function of native.lisp calls the
;;; callback the shell gave, through C written in place (ECL compiles it with the file; there is no
;;; foreign function interface at run time, which iOS would not allow).

;; The shell's callbacks are kept here, and filled in by native/src/bolt_mobile.c, so that this file
;; asks nothing of the linker: the compiler can load what it has compiled.
(ffi:clines "#include <string.h>"
            "#include \"bolt_internal.h\""
            "bolt_callbacks bolt_shell;"
            "void *bolt_userdata;"
            "static const bolt_line *bolt_shaped;")

(defun decode (octets)
  "The string that the UTF-8 bytes OCTETS, from the C side, write."
  (ext:octets-to-string octets :external-format :utf-8))

(defun encode (string)
  "STRING as UTF-8 bytes that end in a zero, for the C side."
  (let* ((octets (ext:string-to-octets string :external-format :utf-8))
         (ended (make-array (1+ (length octets)) :element-type '(unsigned-byte 8)
                                                 :initial-element 0)))
    (replace ended octets)))

(defclass c-native (n:native)
  ((instances :initform nil :accessor instances)))

(defun make-c-native ()
  (make-instance 'c-native))

(defun index-of (kind kinds)
  (or (position kind kinds) 0))

(defmethod n:native-now ((native c-native))
  (and (plusp (ffi:c-inline () () :int "bolt_shell.now_ns != NULL" :one-liner t))
       (ffi:c-inline () () :uint64-t "bolt_shell.now_ns(bolt_userdata)"
                     :one-liner t :side-effects t)))

(defmethod n:native-request-frame ((native c-native))
  (ffi:c-inline () () :void "bolt_shell.request_frame(bolt_userdata)" :one-liner t :side-effects t))

(defmethod n:native-font ((native c-native) name size weight tracking)
  (ffi:c-inline ((encode name) size weight tracking) (:object :float :int :float) :int
                "bolt_shell.font_open(bolt_userdata, (const char *)(#0)->vector.self.b8, #1, #2, #3)"
                :one-liner t :side-effects t))

(defmethod n:native-font-metrics ((native c-native) font)
  (ffi:c-inline (font) (:int) (values :float :float)
                "float ascent = 0, descent = 0;
                 bolt_shell.font_metrics(bolt_userdata, #0, &ascent, &descent);
                 @(return 0) = ascent;
                 @(return 1) = descent;"
                :side-effects t))

(defmethod n:native-shape ((native c-native) font string)
  (multiple-value-bind (glyph-count caret-count width ascent descent)
      (ffi:c-inline (font (encode string)) (:int :object) (values :int :int :float :float :float)
                    "const bolt_line *line =
                       bolt_shell.shape(bolt_userdata, #0, (const char *)(#1)->vector.self.b8);
                     bolt_shaped = line;
                     @(return 0) = line->glyph_count;
                     @(return 1) = line->caret_count;
                     @(return 2) = line->width;
                     @(return 3) = line->ascent;
                     @(return 4) = line->descent;"
                    :side-effects t)
    (let ((glyphs (make-array glyph-count :element-type 'fixnum))
          (fonts (make-array glyph-count :element-type 'fixnum))
          (xs (make-array glyph-count :element-type 'single-float))
          (ys (make-array glyph-count :element-type 'single-float))
          (carets (make-array caret-count :element-type 'single-float)))
      (ffi:c-inline (glyphs fonts xs ys carets glyph-count caret-count)
                    (:object :object :object :object :object :int :int) :void
                    "int i;
                     for (i = 0; i < #5; i++) {
                       (#0)->vector.self.fix[i] = bolt_shaped->glyphs[i];
                       (#1)->vector.self.fix[i] = bolt_shaped->fonts[i];
                       (#2)->vector.self.sf[i] = bolt_shaped->xs[i];
                       (#3)->vector.self.sf[i] = bolt_shaped->ys[i];
                     }
                     for (i = 0; i < #6; i++)
                       (#4)->vector.self.sf[i] = bolt_shaped->carets[i];"
                    :side-effects t)
      (values width ascent descent glyphs fonts xs ys carets))))

(defmethod n:native-line-break ((native c-native) font string start width)
  (ffi:c-inline (font (encode string) start width) (:int :object :int :float) :int
                "bolt_shell.line_break(bolt_userdata, #0, (const char *)(#1)->vector.self.b8, #2, #3)"
                :one-liner t :side-effects t))

(defmethod n:native-glyph-bounds ((native c-native) font glyph scale)
  (ffi:c-inline (font glyph scale) (:int :int :float) (values :int :int :int :int)
                "int width = 0, height = 0, bearing_x = 0, bearing_y = 0;
                 bolt_shell.glyph_bounds(bolt_userdata, #0, #1, #2, &width, &height,
                                         &bearing_x, &bearing_y);
                 @(return 0) = width;
                 @(return 1) = height;
                 @(return 2) = bearing_x;
                 @(return 3) = bearing_y;"
                :side-effects t))

(defmethod n:native-glyph-draw ((native c-native) font glyph scale index x y width height)
  (ffi:c-inline (font glyph scale index x y width height)
                (:int :int :float :int :int :int :int :int) :void
                "bolt_shell.glyph_draw(bolt_userdata, #0, #1, #2, #3, #4, #5, #6, #7)"
                :one-liner t :side-effects t))

(defmethod n:native-glyphs-reset ((native c-native))
  (ffi:c-inline () () :void "bolt_shell.glyphs_reset(bolt_userdata)" :one-liner t :side-effects t))

(defmethod n:native-image-draw ((native c-native) index x y width height pixels)
  (ffi:c-inline (index x y width height (coerce pixels '(simple-array (unsigned-byte 8) (*))))
                (:int :int :int :int :int :object) :void
                "bolt_shell.image_draw(bolt_userdata, #0, #1, #2, #3, #4, (#5)->vector.self.b8)"
                :one-liner t :side-effects t))

(defmethod n:native-images-reset ((native c-native))
  (ffi:c-inline () () :void "bolt_shell.images_reset(bolt_userdata)" :one-liner t :side-effects t))

(defmethod n:native-instances ((native c-native))
  (or (instances native)
      (setf (instances native)
            (ffi:c-inline () () :object
                          "ecl_make_foreign_data(ECL_NIL,
                             (cl_index)BOLT_INSTANCE_CAPACITY * BOLT_INSTANCE_BYTES,
                             bolt_shell.instances(bolt_userdata))"
                          :one-liner t :side-effects t))))

(defmethod n:native-frame-begin ((native c-native) width height scale clear-p clear-color)
  (ffi:c-inline (width height scale (if clear-p 1 0) clear-color)
                (:float :float :float :int :uint32-t) :void
                "bolt_shell.frame_begin(bolt_userdata, #0, #1, #2, #3, #4)"
                :one-liner t :side-effects t))

(defmethod n:native-draw-run ((native c-native) first count x y width height backdrop)
  (ffi:c-inline (first count x y width height (if backdrop 1 0))
                (:int :int :int :int :int :int :int) :void
                "bolt_shell.draw_run(bolt_userdata, #0, #1, #2, #3, #4, #5, #6)"
                :one-liner t :side-effects t))

(defmethod n:native-frame-end ((native c-native) count)
  (ffi:c-inline (count) (:int) :void "bolt_shell.frame_end(bolt_userdata, #0)"
                :one-liner t :side-effects t))

(defmethod n:native-haptic ((native c-native) kind)
  (ffi:c-inline ((index-of kind '(:selection :light :medium :heavy :success :warning :error)))
                (:int) :void "bolt_shell.haptic(bolt_userdata, #0)" :one-liner t :side-effects t))

(defmethod n:native-clipboard-text ((native c-native))
  (let ((octets (ffi:c-inline () () :object
                              "const char *text = bolt_shell.clipboard_get(bolt_userdata);
                               if (text == NULL) {
                                 @(return) = ECL_NIL;
                               } else {
                                 size_t length = strlen(text);
                                 cl_object v = ecl_alloc_simple_vector(length, ecl_aet_b8);
                                 memcpy(v->vector.self.b8, text, length);
                                 @(return) = v;
                               }"
                              :side-effects t)))
    (and octets (decode octets))))

(defmethod n:native-set-clipboard-text ((native c-native) string)
  (ffi:c-inline ((encode string)) (:object) :void
                "bolt_shell.clipboard_set(bolt_userdata, (const char *)(#0)->vector.self.b8)"
                :one-liner t :side-effects t))

(defmethod n:native-choose-file ((native c-native) token kind types name)
  (ffi:c-inline (token (if (eq kind :save) 1 0)
                 (encode (format nil "~{~a~^ ~}" types)) (encode (or name "")))
                (:int :int :object :object) :void
                "bolt_shell.choose_file(bolt_userdata, #0, #1, (const char *)(#2)->vector.self.b8,
                                        (const char *)(#3)->vector.self.b8)"
                :one-liner t :side-effects t))

(defmethod n:native-choose-photo ((native c-native) token)
  (ffi:c-inline (token) (:int) :void "bolt_shell.choose_photo(bolt_userdata, #0)"
                :one-liner t :side-effects t))

(defmethod n:native-share ((native c-native) text url)
  (ffi:c-inline ((encode text) (encode url)) (:object :object) :void
                "bolt_shell.share(bolt_userdata, (const char *)(#0)->vector.self.b8,
                                  (const char *)(#1)->vector.self.b8)"
                :one-liner t :side-effects t))

(defmethod n:native-alert ((native c-native) token title message buttons destructive)
  ;; The buttons go a line each.
  (ffi:c-inline (token (encode title) (encode message)
                 (encode (format nil "~{~a~^~%~}"
                                 (mapcar (lambda (button) (substitute #\Space #\Newline button))
                                         buttons)))
                 (or destructive -1))
                (:int :object :object :object :int) :void
                "bolt_shell.alert(bolt_userdata, #0, (const char *)(#1)->vector.self.b8,
                                  (const char *)(#2)->vector.self.b8,
                                  (const char *)(#3)->vector.self.b8, #4)"
                :one-liner t :side-effects t))

(defmethod n:native-pick-date ((native c-native) token date)
  (destructuring-bind (year month day) (or date '(0 0 0))
    (ffi:c-inline (token year month day) (:int :int :int :int) :void
                  "bolt_shell.pick_date(bolt_userdata, #0, #1, #2, #3)"
                  :one-liner t :side-effects t)))

(defmethod n:native-web-sign-in ((native c-native) token url scheme)
  (ffi:c-inline (token (encode url) (encode scheme)) (:int :object :object) :void
                "bolt_shell.web_sign_in(bolt_userdata, #0, (const char *)(#1)->vector.self.b8,
                                        (const char *)(#2)->vector.self.b8)"
                :one-liner t :side-effects t))

(defmethod n:native-text-input ((native c-native) shown keyboard return-key secure autocorrect text
                                selection-start selection-end revision x y width height)
  (if shown
      (ffi:c-inline ((index-of keyboard '(:default :email :number :phone :url :decimal))
                     (index-of return-key '(:default :done :go :next :search :send))
                     (if secure 1 0) (if autocorrect 1 0) (encode text)
                     selection-start selection-end revision x y width height)
                    (:int :int :int :int :object :int :int :int :float :float :float :float) :void
                    "bolt_text_input input;
                     input.keyboard = #0;
                     input.return_key = #1;
                     input.secure = #2;
                     input.autocorrect = #3;
                     input.text = (const char *)(#4)->vector.self.b8;
                     input.selection_start = #5;
                     input.selection_end = #6;
                     input.revision = #7;
                     input.caret_x = #8;
                     input.caret_y = #9;
                     input.caret_width = #a;
                     input.caret_height = #b;
                     bolt_shell.text_input(bolt_userdata, &input);"
                    :side-effects t)
      (ffi:c-inline () () :void "bolt_shell.text_input(bolt_userdata, NULL)"
                    :one-liner t :side-effects t)))

(defmethod n:native-announce ((native c-native) text)
  (ffi:c-inline ((encode text)) (:object) :void
                "bolt_shell.announce(bolt_userdata, (const char *)(#0)->vector.self.b8)"
                :one-liner t :side-effects t))

(defmethod n:native-accessibility-changed ((native c-native))
  (ffi:c-inline () () :void "bolt_shell.accessibility_changed(bolt_userdata)"
                :one-liner t :side-effects t))

(defmethod n:native-image-read ((native c-native) path)
  (multiple-value-bind (width height pixels)
      (ffi:c-inline ((encode path)) (:object) (values :object :object :object)
                    "int width = 0, height = 0;
                     const uint8_t *pixels = NULL;
                     if (bolt_shell.image_read != NULL &&
                         bolt_shell.image_read(bolt_userdata, (const char *)(#0)->vector.self.b8,
                                               &width, &height, &pixels) &&
                         width > 0 && height > 0) {
                       cl_index count = (cl_index)4 * width * height;
                       cl_object bytes = ecl_alloc_simple_vector(count, ecl_aet_b8);
                       memcpy(bytes->vector.self.b8, pixels, count);
                       @(return 0) = ecl_make_fixnum(width);
                       @(return 1) = ecl_make_fixnum(height);
                       @(return 2) = bytes;
                     } else {
                       @(return 0) = ECL_NIL;
                       @(return 1) = ECL_NIL;
                       @(return 2) = ECL_NIL;
                     }"
                    :side-effects t)
    (and width (values width height pixels))))

(defun lines (string)
  "The lines of STRING that have something in them."
  (loop :for start := 0 :then (1+ end)
        :for end := (position #\Newline string :start start)
        :for line := (subseq string start end)
        :when (plusp (length line))
          :collect line
        :while end))

(defmethod n:native-font-register ((native c-native) path)
  (let ((octets (ffi:c-inline ((encode path)) (:object) :object
                              "const char *names = bolt_shell.font_register == NULL ? NULL
                                 : bolt_shell.font_register(bolt_userdata,
                                                            (const char *)(#0)->vector.self.b8);
                               if (names == NULL) {
                                 @(return) = ECL_NIL;
                               } else {
                                 size_t length = strlen(names);
                                 cl_object v = ecl_alloc_simple_vector(length, ecl_aet_b8);
                                 memcpy(v->vector.self.b8, names, length);
                                 @(return) = v;
                               }"
                              :side-effects t)))
    (and octets (lines (decode octets)))))
