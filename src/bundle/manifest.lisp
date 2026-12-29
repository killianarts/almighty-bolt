(defpackage #:almighty-bolt/bundle/manifest
  (:use #:cl)
  (:export #:manifest
           #:manifest-p
           #:read-manifest
           #:parse-manifest
           #:manifest-string
           #:schema-keys
           #:read-data
           #:data-problems
           #:data-string
           #:write-manifest
           #:manifest-data
           #:manifest-file
           #:manifest-directory
           #:value
           #:platform-value
           #:manifest-path
           #:manifest-error
           #:manifest-error-problems))

(in-package #:almighty-bolt/bundle/manifest)

;;; bundle.sexp: what an app is, for every platform, as data. It is read and never evaluated (no
;;; #., no other reader syntax of #), checked against the schema below, and written back the same way
;;; every time (keys in the schema's order, one to a line), so that an editor and a person can both
;;; change it and a diff shows only what changed. Comments are not kept by the writer.

(define-condition manifest-error (error)
  ((file :initarg :file :reader manifest-error-file :initform nil)
   (problems :initarg :problems :reader manifest-error-problems))
  (:report (lambda (condition stream)
             (format stream "~@[~a: ~]~{~a~^~%  ~}"
                     (let ((file (manifest-error-file condition)))
                       (and file (namestring file)))
                     (manifest-error-problems condition)))))

;;; --- the schema ---

;; Each key: its name, the type of its value, and whether it must be there. The order is the order
;; the writer writes them in.

(defparameter *macos-keys*
  '((:minimum-system-version :version)
    (:category :string)
    (:entitlements :strings)
    (:usage-descriptions :pairs)
    (:info :pairs)))

(defparameter *windows-keys*
  '((:publisher :string)))

(defparameter *linux-keys*
  '((:summary :string)
    (:categories :strings)
    (:developer-name :string)
    (:metadata-license :string)
    (:project-license :string)
    (:homepage :string)
    (:runtime-version :string)
    (:finish-args :strings)))

(defparameter *ios-keys*
  '((:bundle-id :id)
    (:minimum-version :version)
    (:devices :strings)
    ;; T when the app keeps clear of the system's parts itself, with bolt:safe-area.
    (:edge-to-edge :boolean)
    (:usage-descriptions :pairs)
    (:privacy-manifest :relative-path)
    (:encryption :boolean)
    (:team-id :string)))

(defparameter *android-keys*
  '((:application-id :id)
    (:min-sdk :positive)
    (:target-sdk :positive)
    (:edge-to-edge :boolean)
    (:permissions :strings)))

(defparameter *window-keys*
  '((:width :positive)
    (:height :positive)))

(defparameter *file-type-keys*
  '((:extension :string t)
    (:name :string t)
    (:mime :string)))

(defparameter *keys*
  '((:bolt-bundle :schema t)
    (:name :name t)
    (:id :id t)
    (:version :version t)
    (:build :positive)
    (:description :string)
    (:publisher :string)
    (:copyright :string)
    (:system :string t)
    (:entry :entry t)
    (:window (:plist *window-keys*))
    (:heap :positive)
    (:source-directories :strings)
    (:icon :relative-path)
    ;; What a system that draws its own shape around an icon (iOS, Android) puts behind it.
    (:icon-background :string)
    (:assets :relative-paths)
    (:url-schemes :strings)
    (:file-types (:plists *file-type-keys*))
    (:macos (:plist *macos-keys*))
    (:windows (:plist *windows-keys*))
    (:linux (:plist *linux-keys*))
    (:ios (:plist *ios-keys*))
    (:android (:plist *android-keys*))))

(defun proper-list-p (value)
  (and (listp value) (handler-case (list-length value) (type-error () nil)) t))

(defun strings-p (value)
  (and (proper-list-p value) (every #'stringp value)))

(defun name-p (value)
  "A name a file can be named after on every system."
  (and (stringp value)
       (plusp (length value))
       (not (find-if (lambda (char) (or (find char "/\\:*?\"<>|") (< (char-code char) 32))) value))
       (char/= (char value 0) #\.)
       (char/= (char value (1- (length value))) #\.)
       (string= value (string-trim " " value))))

(defun id-segment-p (segment)
  (and (plusp (length segment))
       (alpha-char-p (char segment 0))
       (every (lambda (char)
                (and (< (char-code char) 128) (or (alphanumericp char) (find char "-_"))))
              segment)))

(defun split (string char)
  (loop :for start := 0 :then (1+ end)
        :for end := (position char string :start start)
        :collect (subseq string start end)
        :while end))

(defun id-p (value)
  (and (stringp value)
       (let ((segments (split value #\.)))
         (and (rest segments) (every #'id-segment-p segments)))))

(defun version-p (value)
  (and (stringp value)
       (let ((parts (split value #\.)))
         (and (<= (length parts) 3)
              (every (lambda (part) (and (plusp (length part)) (every #'digit-char-p part)))
                     parts)))))

(defun entry-p (value)
  (and (stringp value)
       (let ((colon (position #\: value)))
         (and colon (plusp colon) (< (1+ colon) (length value))))))

(defun relative-path-p (value)
  (and (stringp value)
       (plusp (length value))
       (char/= (char value 0) #\/)
       (not (find #\\ value))
       (not (find #\: value))
       (not (member ".." (split value #\/) :test #'string=))))

(defun pairs-p (value)
  (and (proper-list-p value)
       (every (lambda (pair)
                (and (proper-list-p pair) (= (length pair) 2) (every #'stringp pair)))
              value)))

(defun type-description (type)
  (case type
    (:schema "1")
    (:name "a name without / \\ : * ? \" < > |, not starting or ending with a dot or a space")
    (:id "a reverse-DNS identifier such as \"org.example.notes\"")
    (:version "one to three numbers with dots between, such as \"1.2.0\"")
    (:positive "a positive integer")
    (:string "a string")
    (:strings "a list of strings")
    (:entry "\"package:function\", the constructor of the app")
    (:relative-path "a path relative to the bundle.sexp, with slashes, without ..")
    (:relative-paths "a list of paths relative to the bundle.sexp, with slashes, without ..")
    (:boolean "t or nil")
    (:pairs "a list of (\"key\" \"value\") lists")
    (t "something else")))

(defun check-value (type value where)
  "The problems with VALUE, which is to be of TYPE, at WHERE (a string)."
  (if (consp type)
      (ecase (first type)
        (:plist (check-plist value (symbol-value (second type)) where))
        (:plists (if (proper-list-p value)
                     (loop :for item :in value
                           :for n :from 0
                           :append (check-plist item (symbol-value (second type))
                                                (format nil "~a ~d" where n)))
                     (list (format nil "~a has to be a list of plists" where)))))
      (unless (ecase type
                (:schema (eql value 1))
                (:name (name-p value))
                (:id (id-p value))
                (:version (version-p value))
                (:positive (typep value '(integer 1)))
                (:string (stringp value))
                (:strings (strings-p value))
                (:entry (entry-p value))
                (:relative-path (relative-path-p value))
                (:relative-paths (and (proper-list-p value) (every #'relative-path-p value)))
                (:boolean (member value '(t nil)))
                (:pairs (pairs-p value)))
        (list (format nil "~a has to be ~a, not ~s" where (type-description type) value)))))

(defun check-plist (value schema where)
  (unless (and (proper-list-p value) (evenp (length value))
               (loop :for (key) :on value :by #'cddr :always (keywordp key)))
    (return-from check-plist
      (list (format nil "~a has to be a list of keys and values, not ~s" where value))))
  (let ((problems '())
        (seen '()))
    (loop :for (key item) :on value :by #'cddr
          :for entry := (assoc key schema)
          :for at := (format nil "~a~:[~; ~]~(~s~)" where (plusp (length where)) key)
          :do (cond ((member key seen)
                     (push (format nil "~a is given twice" at) problems))
                    ((not entry)
                     (push (format nil "~a is not a key~@[ of ~a~]; the keys are ~{~(~s~)~^ ~}"
                                   at (and (plusp (length where)) where) (mapcar #'first schema))
                           problems))
                    (t (dolist (problem (check-value (second entry) item at))
                         (push problem problems))))
              (push key seen))
    (loop :for (key type required) :in schema
          :when (and required (not (member key seen)))
            :do (push (format nil "~a~:[~; ~]~(~s~) is missing" where (plusp (length where)) key)
                      problems))
    (nreverse problems)))

;;; --- for editors ---

(defun schema-keys (&optional platform)
  "The keys of a manifest, or of its PLATFORM's plist, in the order they are written: each a list
of the key, the type of its value and whether it must be there."
  (if platform
      (symbol-value (second (second (assoc platform *keys*))))
      *keys*))

(defun data-problems (data)
  "What is wrong with DATA as a manifest, as sentences that start with the key they are about."
  (check-plist data *keys* ""))

;;; --- reading ---

(defstruct (manifest (:constructor %make-manifest (data file)) (:copier nil))
  (data '() :type list :read-only t)
  ;; The bundle.sexp it was read from, or NIL.
  (file nil :read-only t))

(defun manifest-directory (manifest)
  "The directory that the paths in MANIFEST are relative to."
  (let ((file (manifest-file manifest)))
    (if file
        (make-pathname :name nil :type nil :version nil :defaults file)
        *default-pathname-defaults*)))

(defun read-data (string)
  "The one form in STRING, read as data: no reader macros but those of lists, strings and comments."
  (let ((package (make-package (format nil "ALMIGHTY-BOLT/BUNDLE/READ-~a" (gensym))
                               :use '())))
    (unwind-protect
         (let ((*readtable* (copy-readtable nil))
               (*package* package)
               (*read-eval* nil))
           (set-macro-character #\# (lambda (stream char)
                                      (declare (ignore stream char))
                                      (error "bundle.sexp is data: # is not read in it.")))
           (set-macro-character #\' (lambda (stream char)
                                      (declare (ignore stream char))
                                      (error "bundle.sexp is data: ' is not read in it.")))
           (set-macro-character #\` (lambda (stream char)
                                      (declare (ignore stream char))
                                      (error "bundle.sexp is data: ` is not read in it.")))
           ;; T and NIL are the only symbols that are not keywords; make them these.
           (import '(t nil) package)
           (with-input-from-string (stream string)
             (let ((form (read stream))
                   (end (list nil)))
               (unless (eq (read stream nil end) end)
                 (error "There is more than one form."))
               form)))
      (delete-package package))))

(defun parse-manifest (string &optional file)
  "The manifest that STRING holds, checked; FILE is where it came from. MANIFEST-ERROR lists all
that is wrong with it."
  (let ((data (handler-case (read-data string)
                (error (condition)
                  (error 'manifest-error :file file :problems (list (format nil "~a" condition)))))))
    (let ((problems (check-plist data *keys* "")))
      (when problems
        (error 'manifest-error :file file :problems problems)))
    (%make-manifest data file)))

(defun read-manifest (path)
  "The manifest in the file at PATH."
  (let ((file (probe-file path)))
    (unless (and file (pathname-name file))
      (error 'manifest-error :problems (list (format nil "there is no bundle manifest ~a" path))))
    (with-open-file (stream file :external-format :utf-8)
      (let ((string (make-string (file-length stream))))
        (parse-manifest (subseq string 0 (read-sequence string stream)) file)))))

(defun value (manifest key &optional default)
  (getf (manifest-data manifest) key default))

(defun platform-value (manifest platform key &optional default)
  "KEY of the plist MANIFEST has for PLATFORM (:macos, :android ...), or DEFAULT."
  (getf (value manifest platform) key default))

(defun manifest-path (manifest relative)
  "The pathname of RELATIVE, a path in the manifest (\"assets/\", \"icon.png\")."
  (let* ((directory (manifest-directory manifest))
         (parts (remove "" (split relative #\/) :test #'string=))
         (directory-p (char= (char relative (1- (length relative))) #\/))
         (name (and (not directory-p) (car (last parts))))
         (dot (and name (position #\. name :from-end t))))
    (make-pathname :directory (append (pathname-directory directory)
                                      (if directory-p parts (butlast parts)))
                   :name (if (and dot (plusp dot)) (subseq name 0 dot) name)
                   :type (and dot (plusp dot) (subseq name (1+ dot)))
                   :version nil
                   :defaults directory)))

;;; --- writing ---

(defun write-string-literal (string stream)
  (write-char #\" stream)
  (loop :for char :across string
        :do (when (find char "\"\\")
              (write-char #\\ stream))
            (write-char char stream))
  (write-char #\" stream))

(defun atom-string (value)
  (with-output-to-string (stream)
    (etypecase value
      (string (write-string-literal value stream))
      (integer (format stream "~d" value))
      ((member t) (write-string "t" stream))
      (null (write-string "nil" stream))
      (keyword (format stream ":~(~a~)" value)))))

(defun flat-string (strings)
  (format nil "(~{~a~^ ~})" (mapcar #'atom-string strings)))

(defun write-value (type value column stream)
  "Write VALUE, of TYPE, to STREAM, which is at COLUMN."
  (cond ((and (consp type) (eq (first type) :plist))
         (write-plist value (symbol-value (second type)) column stream))
        ((and (consp type) (eq (first type) :plists) value)
         (write-char #\( stream)
         (loop :for item :in value
               :for first := t :then nil
               :do (unless first
                     (format stream "~%~v@t" (1+ column)))
                   (write-plist item (symbol-value (second type)) (1+ column) stream))
         (write-char #\) stream))
        ((and (member type '(:strings :relative-paths :pairs)) value)
         (let* ((items (if (eq type :pairs)
                           (mapcar #'flat-string value)
                           (mapcar #'atom-string value)))
                (flat (format nil "(~{~a~^ ~})" items)))
           (if (<= (+ column (length flat)) 100)
               (write-string flat stream)
               (progn (write-char #\( stream)
                      (loop :for item :in items
                            :for first := t :then nil
                            :do (unless first
                                  (format stream "~%~v@t" (1+ column)))
                                (write-string item stream))
                      (write-char #\) stream)))))
        (t (write-string (atom-string value) stream))))

(defun write-plist (plist schema column stream)
  (write-char #\( stream)
  (loop :with first := t
        :for (key type) :in schema
        :for tail := (nth-value 2 (get-properties plist (list key)))
        :when tail
          :do (unless first
                (format stream "~%~v@t" (1+ column)))
              (setf first nil)
              (let ((name (format nil ":~(~a~)" key)))
                (write-string name stream)
                (write-char #\Space stream)
                (write-value type (second tail) (+ column 2 (length name)) stream)))
  (write-char #\) stream))

(defun data-string (data)
  "DATA, a manifest's plist with nothing wrong with it, as the text of a bundle.sexp. The same data
is the same text every time."
  (with-output-to-string (stream)
    (write-plist data *keys* 0 stream)
    (terpri stream)))

(defun manifest-string (manifest)
  "MANIFEST as the text of a bundle.sexp."
  (data-string (manifest-data manifest)))

(defun write-manifest (manifest path)
  (with-open-file (stream path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string (manifest-string manifest) stream))
  path)
