(defpackage #:almighty-bolt-bundle-assistant/document
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files))
  (:export #:document
           #:document-file
           #:open-document
           #:field-kind
           #:field-text
           #:edit
           #:document-data
           #:document-problems
           #:dirty-p
           #:new-p
           #:rewrites-p
           #:save))

(in-package #:almighty-bolt-bundle-assistant/document)

;;; A bundle.sexp being edited: what was in the file, and what has been typed into the fields that
;;; differ from it. Only those fields are applied to what was there, so that everything else is
;;; written back as it was. A path names a field: (:name), or (:macos :category).

(defstruct (document (:constructor %make-document (file text original drafts)) (:copier nil))
  (file nil :read-only t)
  ;; The file's text when it was opened, or NIL if there is no file yet.
  (text nil :read-only t)
  (original '() :read-only t)
  ;; A list of (path . what the field holds).
  (drafts '() :read-only t))

(defun identifier (string)
  "STRING as a part of an identifier."
  (let ((kept (remove-if-not (lambda (char) (and (< (char-code char) 128) (alphanumericp char)))
                             (string-downcase string))))
    (if (and (plusp (length kept)) (alpha-char-p (char kept 0))) kept "app")))

(defun starter (file)
  "What a new bundle.sexp at FILE starts with."
  (let* ((directory (car (last (pathname-directory file))))
         (name (if (stringp directory) directory "app"))
         (part (identifier name)))
    (list :bolt-bundle 1
          :name (string-capitalize part)
          :id (format nil "com.example.~a" part)
          :version "0.1.0"
          :system name
          :entry (format nil "~a:make-app" name))))

(defun open-document (path)
  "The bundle.sexp at PATH, or a new one if there is no file there. A file with a wrong value opens,
for the value to be put right; one that cannot be read at all signals."
  (let* ((named (merge-pathnames (uiop:parse-native-namestring path) (uiop:getcwd)))
         (found (probe-file named)))
    (cond ((and found (not (pathname-name found)))
           (files:fail "~a is a directory: name the bundle.sexp in it." path))
          (found
           (let* ((text (files:read-text found))
                  (data (manifest:read-data text)))
             (unless (and (listp data) (evenp (length data)))
               (files:fail "~a does not hold a list of keys and values." path))
             (%make-document found text data '())))
          (t (%make-document named nil (starter named) '())))))

;;; --- fields ---

(defun field-type (path)
  (second (assoc (car (last path))
                 (manifest:schema-keys (and (rest path) (first path))))))

(defun field-kind (path)
  "How the field at PATH is edited: :TEXT, :NUMBER, :LINES (one thing to a line), :PAIRS (a key, =
and a value to a line), :CHOICE (:DEFAULT, :YES or :NO) or :ROWS (the file types: a list of lists of
extension, name and MIME type)."
  (let ((type (field-type path)))
    (cond ((consp type) :rows)
          (t (case type
               (:positive :number)
               ((:strings :relative-paths) :lines)
               (:pairs :pairs)
               (:boolean :choice)
               (t :text))))))

(defun plist-p (value)
  (and (listp value) (handler-case (evenp (length value)) (type-error () nil))))

(defun value-at (data path)
  "The value at PATH in DATA, and whether there is one."
  (let ((plist (if (rest path) (getf data (first path)) data))
        (key (car (last path))))
    (if (plist-p plist)
        (let ((tail (nth-value 2 (get-properties plist (list key)))))
          (values (second tail) (and tail t)))
        (values nil nil))))

(defun value-text (kind value present)
  (flet ((string-of (value) (if (stringp value) value (princ-to-string value))))
    (case kind
      (:choice (cond ((not present) :default) (value :yes) (t :no)))
      ((:lines :pairs)
       (cond ((not (listp value)) (string-of value))
             (t (format nil "~{~a~^~%~}"
                        (mapcar (lambda (item)
                                  (if (and (eq kind :pairs) (listp item))
                                      (format nil "~{~a~^ = ~}" item)
                                      (string-of item)))
                                value)))))
      (:rows (loop :for row :in (and (listp value) value)
                   :when (plist-p row)
                     :collect (loop :for key :in '(:extension :name :mime)
                                    :collect (string-of (getf row key "")))))
      (t (if present (string-of value) "")))))

(defun original-text (document path)
  (multiple-value-bind (value present) (value-at (document-original document) path)
    (value-text (field-kind path) value present)))

(defun field-text (document path)
  "What the field at PATH holds: a string, for :CHOICE a keyword and for :ROWS a list."
  (let ((draft (assoc path (document-drafts document) :test #'equal)))
    (if draft
        (cdr draft)
        (original-text document path))))

(defun edit (document path text)
  "DOCUMENT with TEXT in the field at PATH."
  (let ((others (remove path (document-drafts document) :key #'car :test #'equal)))
    (%make-document (document-file document) (document-text document) (document-original document)
                    (if (equal text (original-text document path))
                        others
                        (append others (list (cons path text)))))))

(defun filled-lines (text)
  (remove "" (mapcar (lambda (line) (string-trim '(#\Space #\Tab #\Return) line))
                     (uiop:split-string text :separator '(#\Newline)))
          :test #'string=))

(defun text-value (kind text)
  "The value TEXT, a field's, stands for, and whether there is one at all. What is not of the
field's type is kept as it is, for the check to say so."
  (flet ((trim (string) (string-trim " " string)))
    (ecase kind
      (:text (values text (plusp (length text))))
      (:number (cond ((zerop (length text)) (values nil nil))
                     ((every #'digit-char-p text) (values (parse-integer text) t))
                     (t (values text t))))
      (:lines (let ((lines (filled-lines text)))
                (values lines (and lines t))))
      (:pairs (let ((pairs (mapcar (lambda (line)
                                     (let ((equals (position #\= line)))
                                       (if equals
                                           (list (trim (subseq line 0 equals))
                                                 (trim (subseq line (1+ equals))))
                                           (list line))))
                                   (filled-lines text))))
                (values pairs (and pairs t))))
      (:choice (ecase text
                 (:default (values nil nil))
                 (:yes (values t t))
                 (:no (values nil t))))
      (:rows (let ((rows (loop :for row :in text
                               :for plist := (loop :for key :in '(:extension :name :mime)
                                                   :for part :in row
                                                   :unless (zerop (length part))
                                                     :append (list key part))
                               :when plist :collect plist)))
               (values rows (and rows t)))))))

(defun put (plist key value present)
  (let ((others (loop :for (k v) :on plist :by #'cddr
                      :unless (eq k key) :append (list k v))))
    (if present
        (append others (list key value))
        others)))

(defun document-data (document)
  "The manifest's plist with what has been typed."
  (loop :with data := (document-original document)
        :for (path . text) :in (document-drafts document)
        :do (multiple-value-bind (value present) (text-value (field-kind path) text)
              (setf data
                    (if (rest path)
                        (let* ((old (getf data (first path)))
                               (inner (put (and (plist-p old) old) (second path) value present)))
                          (put data (first path) inner (and inner t)))
                        (put data (first path) value present))))
        :finally (return data)))

(defun document-problems (document)
  (manifest:data-problems (document-data document)))

(defun new-p (document)
  (not (document-text document)))

(defun dirty-p (document)
  "True if there is something to save."
  (or (new-p document) (and (document-drafts document) t)))

(defun rewrites-p (document)
  "True if saving would lay the file out anew, losing its comments, apart from what was edited."
  (and (not (new-p document))
       (not (manifest:data-problems (document-original document)))
       (string/= (document-text document)
                 (manifest:data-string (document-original document)))))

(defun save (document)
  "Write DOCUMENT and return it as opened again. Nothing is written over a file that someone else
has changed since it was opened, nor with something wrong in it."
  (let ((problems (document-problems document))
        (file (document-file document)))
    (when problems
      (files:fail "Not saved: ~{~a~^; ~}." problems))
    (unless (equal (and (probe-file file) (files:read-text file)) (document-text document))
      (files:fail "~a has changed on disk since it was opened: reload it." (files:native file)))
    (files:write-text file (manifest:data-string (document-data document)))
    (open-document (files:native file))))
