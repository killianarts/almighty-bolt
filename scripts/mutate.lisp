;;;; Run deliberate-defect mutations in a single SBCL process without touching source files or
;;;; ASDF's fasl cache. Loads the target system(s) once, compiles each mutant into a temporary
;;;; directory, loads it, runs only the targeted tests (stopping at the first failure), and reloads
;;;; the cached original fasl in UNWIND-PROTECT. Exits 0 iff every mutant is caught (none survived,
;;;; none errored).
;;;;
;;;; Usage:
;;;;   sbcl --noinform --non-interactive --no-sysinit --no-userinit --load scripts/mutate.lisp -- spec.sexp
;;;;   SPEC=spec.sexp sbcl --noinform --non-interactive --no-sysinit --no-userinit --load scripts/mutate.lisp
;;;;   sbcl --noinform --non-interactive --no-sysinit --no-userinit --load scripts/mutate.lisp <<'EOF'
;;;;   (:systems ("almighty-bolt/tests")
;;;;    :package :almighty-bolt/t/app
;;;;    :mutations
;;;;    ((:name "short description"
;;;;      :file "src/ui/text-widgets.lisp"
;;;;      :replace "exact original substring"
;;;;      :with "mutated replacement"
;;;;      :tests ("some-test"))))
;;;;   EOF

(require :asdf)

(defpackage #:almighty-bolt/scripts/mutate
  (:use #:cl))

(in-package #:almighty-bolt/scripts/mutate)

(defun elapsed-seconds (start)
  (/ (- (get-internal-real-time) start)
     internal-time-units-per-second
     1.0))

(defun trim-line (text &optional (limit 240))
  "Collapse whitespace/newlines in TEXT and truncate to LIMIT characters."
  (let* ((flat (with-output-to-string (out)
                 (let ((space nil))
                   (loop :for char :across (string-trim '(#\Space #\Tab #\Newline #\Return) text)
                         :do (cond ((member char '(#\Space #\Tab #\Newline #\Return))
                                    (setf space t))
                                   (t
                                    (when space
                                      (write-char #\Space out)
                                      (setf space nil))
                                    (write-char char out))))))))
    (if (> (length flat) limit)
        (concatenate 'string (subseq flat 0 (- limit 3)) "...")
        flat)))

(defun read-spec ()
  "Read the mutation spec plist from the first CLI argument, SPEC env var, or *STANDARD-INPUT*,
before loading project systems so string/keyword names do not fail in the reader."
  (let* ((raw-args (uiop:command-line-arguments))
         (args (if (and raw-args (string= (first raw-args) "--"))
                   (rest raw-args)
                   raw-args))
         (cli-path (and args (plusp (length (first args))) (first args)))
         (env-path (let ((value (uiop:getenv "SPEC")))
                     (and value (plusp (length value)) value)))
         (path (cond ((and cli-path (not (string= cli-path "-"))) cli-path)
                     ((and env-path (not (string= env-path "-"))) env-path)
                     (t nil)))
         (*package* (find-package :cl-user))
         (*read-eval* nil))
    (if path
        (with-open-file (in path :direction :input)
          (read in))
        (read *standard-input*))))

(defun initialize-registry ()
  "Point ASDF at this repository tree, excluding .claude so worktrees never shadow it."
  (asdf:initialize-source-registry
   (list :source-registry
         (list :exclude ".claude")
         (list :tree (uiop:getcwd))
         :ignore-inherited-configuration)))

(defun load-systems (systems)
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream))
        (*compile-verbose* nil)
        (*compile-print* nil)
        (*load-verbose* nil))
    (dolist (system systems)
      (asdf:load-system system))))

;;; --- source editing ---

(defun find-all-positions (pattern text)
  (let ((len (length pattern))
        (positions '()))
    (when (zerop len)
      (error "Empty :replace pattern."))
    (loop :for start := 0 :then (+ pos len)
          :for pos := (search pattern text :start2 start)
          :while pos
          :do (push pos positions))
    (nreverse positions)))

(defun apply-replacement (text old new &key occurrence)
  "Replace OLD with NEW in TEXT. Requires a unique match unless 1-based OCCURRENCE is given."
  (let* ((positions (find-all-positions old text))
         (count (length positions)))
    (cond ((zerop count)
           (error "Pattern not found: ~s" (trim-line old 120)))
          ((and (> count 1) (null occurrence))
           (error "Pattern matched ~d places; pass :occurrence or more context: ~s"
                  count (trim-line old 120)))
          ((and occurrence (or (< occurrence 1) (> occurrence count)))
           (error ":occurrence ~d out of range (1..~d) for pattern: ~s"
                  occurrence count (trim-line old 120)))
          (t
           (let ((pos (nth (if occurrence (1- occurrence) 0) positions)))
             (concatenate 'string
                          (subseq text 0 pos)
                          new
                          (subseq text (+ pos (length old)))))))))

(defun apply-edits (text edits)
  "Apply a list of edits to TEXT. Each edit is (OLD . NEW) or (OLD NEW &key OCCURRENCE)."
  (let ((current text))
    (dolist (edit edits current)
      (cond ((and (consp edit) (stringp (cdr edit)))
             (setf current (apply-replacement current (car edit) (cdr edit))))
            ((and (listp edit) (>= (length edit) 2))
             (destructuring-bind (old new &key occurrence) edit
               (setf current (apply-replacement current old new :occurrence occurrence))))
            (t
             (error "Invalid edit entry: ~s" edit))))))

(defun resolve-source-path (relative)
  (truename (merge-pathnames relative (uiop:getcwd))))

(defun mutant-file-edits (mutant)
  "Return a list of (TRUENAME . MUTATED-TEXT) for MUTANT."
  (let ((files (getf mutant :files)))
    (if files
        (loop :for entry :in files
              :for path := (resolve-source-path (getf entry :file))
              :for text := (uiop:read-file-string path)
              :for mutated := (if (getf entry :edits)
                                  (apply-edits text (getf entry :edits))
                                  (apply-replacement text
                                                     (getf entry :replace)
                                                     (getf entry :with)
                                                     :occurrence (getf entry :occurrence)))
              :collect (cons path mutated))
        (let* ((file (or (getf mutant :file)
                         (error "Mutation ~s must specify :file or :files." (getf mutant :name))))
               (path (resolve-source-path file))
               (text (uiop:read-file-string path))
               (mutated (if (getf mutant :edits)
                            (apply-edits text (getf mutant :edits))
                            (apply-replacement text
                                               (or (getf mutant :replace)
                                                   (error "Mutation ~s missing :replace or :edits."
                                                          (getf mutant :name)))
                                               (or (getf mutant :with)
                                                   (error "Mutation ~s missing :with."
                                                          (getf mutant :name)))
                                               :occurrence (getf mutant :occurrence)))))
          (list (cons path mutated))))))

;;; --- test resolution and execution ---

(defun resolve-test-symbol (package name)
  (let* ((cl-user (find-package :cl-user))
         (keyword (find-package :keyword))
         (symbol (cond ((stringp name)
                        (unless package
                          (error "Test name ~s requires :package." name))
                        (intern (string-upcase name) package))
                       ((symbolp name)
                        (if (or (eq (symbol-package name) keyword)
                                (eq (symbol-package name) cl-user))
                            (progn
                              (unless package
                                (error "Test name ~s requires :package." name))
                              (intern (symbol-name name) package))
                            name))
                       (t
                        (error "Invalid test designator: ~s" name))))
         (found (handler-bind ((warning #'muffle-warning))
                  (uiop:symbol-call :lisp-unit2 :get-tests :tests (list symbol)))))
    (unless found
      (error "Unknown test ~s~@[ in ~a~]." name (and package (package-name package))))
    symbol))

(defun resolve-tests (package-designator test-names)
  "Resolve TEST-NAMES (or all tests in PACKAGE-DESIGNATOR if NIL) to a list of test symbols."
  (let ((package (and package-designator
                      (or (find-package package-designator)
                          (error "Unknown package ~s." package-designator)))))
    (cond (test-names
           (loop :for name :in (if (listp test-names) test-names (list test-names))
                 :collect (resolve-test-symbol package name)))
          (t
           (unless package
             (error "Specify :package or :tests in the spec or mutation."))
           (let ((tests (uiop:symbol-call :lisp-unit2 :get-tests :package package)))
             (unless tests
               (error "No tests found in package ~a." (package-name package)))
             (loop :for test :in tests
                   :collect (uiop:symbol-call :lisp-unit2 :name test)))))))

(defun test-failed-p (test-symbol)
  "Run TEST-SYMBOL with lisp-unit2 quietly; return T if it failed or signalled an error."
  (let* ((*standard-output* (make-broadcast-stream))
         (db (uiop:symbol-call :lisp-unit2 :run-tests :tests (list test-symbol))))
    (and (or (uiop:symbol-call :lisp-unit2 :failed db)
             (uiop:symbol-call :lisp-unit2 :errors db))
         t)))

;;; --- compilation and loading ---

(defun call-with-redefinition-handlers (thunk)
  (handler-bind ((sb-kernel:redefinition-warning #'muffle-warning)
                 (style-warning #'muffle-warning)
                 (sb-ext:defconstant-uneql (lambda (condition)
                                             (declare (ignore condition))
                                             (invoke-restart 'continue))))
    (funcall thunk)))

(defun compile-to-fasl (source-path fasl-path)
  "Compile SOURCE-PATH to FASL-PATH quietly; signal an error on compilation failure."
  (let ((errors (make-string-output-stream))
        (*compile-verbose* nil)
        (*compile-print* nil)
        (*load-verbose* nil)
        (*standard-output* (make-broadcast-stream)))
    (let ((*error-output* errors))
      (multiple-value-bind (output warnings failure)
          (call-with-redefinition-handlers
           (lambda () (compile-file source-path :output-file fasl-path)))
        (declare (ignore warnings))
        (when (or failure (null output))
          (error "Compilation failed for ~a: ~a"
                 (file-namestring source-path)
                 (trim-line (get-output-stream-string errors))))
        output))))

(defun load-fasl (fasl-path)
  "Load FASL-PATH quietly with redefinition warnings muffled and defconstant-uneql continued."
  (let ((*load-verbose* nil)
        (*load-print* nil)
        (*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (call-with-redefinition-handlers (lambda () (load fasl-path)))))

(defun ensure-original-fasl (source-path originals temp-dir)
  "Return the cached original FASL for SOURCE-PATH, compiling it once into TEMP-DIR if needed."
  (or (gethash source-path originals)
      (let* ((fasl-name (format nil "orig-~d.fasl" (hash-table-count originals)))
             (fasl-path (merge-pathnames fasl-name temp-dir)))
        (setf (gethash source-path originals)
              (compile-to-fasl source-path fasl-path)))))

;;; --- running mutations ---

(defun run-mutant (index mutant default-package default-tests originals temp-dir)
  "Run one mutant and return (VALUES STATUS DETAIL SECONDS)."
  (let ((start (get-internal-real-time))
        (restore-fasls '())
        (mutated-files nil)
        (recompile-paths nil)
        (tests nil))
    (handler-case
        (progn
          (setf tests (resolve-tests (or (getf mutant :package) default-package)
                                     (or (getf mutant :tests) default-tests))
                mutated-files (mutant-file-edits mutant)
                recompile-paths (loop :for rel :in (getf mutant :recompile)
                                      :collect (resolve-source-path rel)))
          ;; Cache every original FASL before loading any mutant.
          (dolist (entry mutated-files)
            (ensure-original-fasl (car entry) originals temp-dir))
          (dolist (path recompile-paths)
            (ensure-original-fasl path originals temp-dir))
          (unwind-protect
               (progn
                 (loop :for (orig-path . mutated-text) :in mutated-files
                       :for j :from 0
                       :do (let ((mut-src (merge-pathnames (format nil "mut-~d-~d.lisp" index j)
                                                           temp-dir))
                                 (mut-fasl (merge-pathnames (format nil "mut-~d-~d.fasl" index j)
                                                            temp-dir)))
                             (with-open-file (out mut-src :direction :output :if-exists :supersede)
                               (write-string mutated-text out))
                             (compile-to-fasl mut-src mut-fasl)
                             (push (gethash orig-path originals) restore-fasls)
                             (load-fasl mut-fasl)))
                 (loop :for path :in recompile-paths
                       :for j :from 0
                       :do (let ((recomp-fasl (merge-pathnames (format nil "recomp-~d-~d.fasl" index j)
                                                               temp-dir)))
                             (compile-to-fasl path recomp-fasl)
                             (push (gethash path originals) restore-fasls)
                             (load-fasl recomp-fasl)))
                 (loop :for sym :in tests
                       :when (test-failed-p sym)
                         :return (values :caught (format nil "~a::~a"
                                                         (package-name (symbol-package sym))
                                                         (symbol-name sym))
                                         (elapsed-seconds start))
                       :finally (return (values :survived nil (elapsed-seconds start)))))
            (dolist (fasl (nreverse restore-fasls))
              (load-fasl fasl))))
      (error (condition)
        (values :error (trim-line (princ-to-string condition)) (elapsed-seconds start))))))

(defun main ()
  (let* ((total-start (get-internal-real-time))
         (spec (read-spec))
         (systems (or (getf spec :systems) '("almighty-bolt/tests")))
         (default-package (getf spec :package))
         (default-tests (getf spec :tests))
         (mutations (getf spec :mutations))
         (temp-dir (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "almighty-bolt-mutate-~d-~d/"
                                             (get-universal-time) (random 1000000))
                                     (uiop:temporary-directory))))
         (originals (make-hash-table :test 'equal)))
    (unless mutations
      (error "Mutation spec has no :mutations."))
    (ensure-directories-exist temp-dir)
    (unwind-protect
         (progn
           (let ((load-start (get-internal-real-time)))
             (initialize-registry)
             (load-systems systems)
             (format t "~&Loaded ~{~a~^, ~} in ~,2f s.~%"
                     systems (elapsed-seconds load-start))
             (finish-output))
           ;; Resolve all tests upfront and run the baseline once before mutating anything.
           (let ((baseline-tests '())
                 (baseline-start (get-internal-real-time)))
             (dolist (mutant mutations)
               (dolist (sym (resolve-tests (or (getf mutant :package) default-package)
                                           (or (getf mutant :tests) default-tests)))
                 (pushnew sym baseline-tests :test #'eq)))
             (setf baseline-tests (nreverse baseline-tests))
             (let ((failing (loop :for sym :in baseline-tests
                                  :when (test-failed-p sym)
                                    :collect sym)))
               (when failing
                 (format t "~&Baseline failed (~d/~d): ~{~s~^, ~}~%"
                         (length failing) (length baseline-tests) failing)
                 (finish-output)
                 (uiop:quit 1)))
             (format t "~&Baseline passed: ~d test~:p in ~,2f s.~%~%"
                     (length baseline-tests) (elapsed-seconds baseline-start))
             (finish-output))
           (let ((mut-start (get-internal-real-time))
                 (caught 0)
                 (survived 0)
                 (errors 0))
             (loop :for mutant :in mutations
                   :for index :from 0
                   :for name := (or (getf mutant :name) (format nil "mutant-~d" index))
                   :do (multiple-value-bind (status detail seconds)
                           (run-mutant index mutant default-package default-tests originals temp-dir)
                         (ecase status
                           (:caught
                            (incf caught)
                            (format t "~&  CAUGHT   ~a (~,2f s, ~a)~%" name seconds detail))
                           (:survived
                            (incf survived)
                            (format t "~&  SURVIVED ~a (~,2f s)~%" name seconds))
                           (:error
                            (incf errors)
                            (format t "~&  ERROR    ~a (~,2f s, ~a)~%" name seconds detail)))
                         (finish-output)))
             (format t "~&~%~d/~d mutants caught (~d survived, ~d error~:p) in ~,2f s (~,2f s total).~%"
                     caught (length mutations) survived errors
                     (elapsed-seconds mut-start)
                     (elapsed-seconds total-start))
             (finish-output)
             (uiop:quit (if (and (zerop survived) (zerop errors)) 0 1))))
      (uiop:delete-directory-tree temp-dir :validate t :if-does-not-exist :ignore))))

(main)
