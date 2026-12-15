(defpackage #:almighty-bolt/kept
  (:use #:cl)
  (:export #:session-let
           #:session-let*
           #:kept-state
           #:make-kept-state
           #:call-with-kept-state
           #:with-kept-state
           #:reset-kept-state
           #:kept-state-names
           #:kept-value
           #:kept-variables
           #:set-kept-value
           #:pin-kept
           #:kept-in-use-p))

(in-package #:almighty-bolt/kept)

;;; State that is still there when the app is made again. An app's own
;;; state is in variables that its constructor closes over, and a new call of the constructor makes
;;; new ones. SESSION-LET is LET for them: the window keeps a store of cells, by the name of the
;;; variable, and when the app is made again a name that is in the store gets the cell it had.
;;; It is named for the kind of state it keeps. Of the three copies of an app's data (what is
;;; saved in a file or a database, what the app works with while it is open, and what the widgets
;;; show), it is the second, session state: kept across reloads, and gone when the app quits.

(defvar *kept-state* nil
  "The store that SESSION-LET uses, or NIL: a SESSION-LET then makes new cells, as LET does.")

(defstruct (cell (:constructor make-cell (value form)) (:copier nil))
  value
  ;; The form the value was made from. If the form is not the same when the app is made again,
  ;; it was edited, and the cell is made again, unless it is pinned.
  form
  ;; True if the cell is kept even when its form was edited (PIN-KEPT).
  (pinned nil))

(defstruct (kept-state (:constructor make-kept-state ()) (:copier nil))
  "What an app keeps between the times it is made: its cells, by name and by how many of that name
the app had made before (an app may bind a name twice)."
  (cells (make-hash-table :test 'equal) :read-only t)
  ;; How many times each name has been bound in the pass that is being made.
  (seen (make-hash-table :test 'eq) :read-only t)
  ;; The cells that the pass made new. They go into the store when it ends without an error, so
  ;; that a pass that fails does not take the state of the app that is still running.
  (pending '()))

(defun call-with-kept-state (state function)
  "Call FUNCTION, which makes an app, with STATE as the store of its SESSION-LETs. A STATE of NIL
is no store. The cells that FUNCTION makes are kept if it returns, and forgotten if it does not."
  (cond ((null state) (funcall function))
        (t
         (clrhash (kept-state-seen state))
         (setf (kept-state-pending state) '())
         (let ((*kept-state* state))
           (multiple-value-prog1 (funcall function)
             (loop :for (key . cell) :in (kept-state-pending state)
                   :do (setf (gethash key (kept-state-cells state)) cell))
             (setf (kept-state-pending state) '()))))))

(defmacro with-kept-state ((state) &body body)
  "Run BODY, which makes an app, with STATE as the store of its SESSION-LETs (CALL-WITH-KEPT-STATE)."
  `(call-with-kept-state ,state (lambda () ,@body)))

(defun reset-kept-state (state)
  "Forget everything STATE keeps, so that the next time the app is made it starts from its
initial values."
  (clrhash (kept-state-cells state))
  nil)

(defun kept-state-names (state)
  "The names that STATE keeps cells for, each as many times as it has cells."
  (sort (loop :for (name . nil) :being :the :hash-keys :of (kept-state-cells state)
              :collect name)
        #'string< :key #'symbol-name))

(defun kept-value (state name &optional (occurrence 1))
  "The value of the variable NAME that STATE keeps (the OCCURRENCE-th of that name, for an app that
binds one twice), and true if there is one; for looking at what an app keeps from the REPL."
  (let ((cell (gethash (cons name occurrence) (kept-state-cells state))))
    (if cell
        (values (cell-value cell) t)
        (values nil nil))))

(defun kept-variables (state)
  "What STATE keeps, a list of one property list for each variable: :name (its symbol),
:occurrence (1, or more for a name the app binds again), :value, :form (the initial form it was
made from) and :pinned. In order of name, then occurrence."
  (sort (loop :for (name . occurrence) :being :the :hash-keys :of (kept-state-cells state)
                :using (hash-value cell)
              :collect (list :name name :occurrence occurrence :value (cell-value cell)
                             :form (cell-form cell) :pinned (cell-pinned cell)))
        (lambda (a b)
          (let ((x (symbol-name (getf a :name))) (y (symbol-name (getf b :name))))
            (or (string< x y)
                (and (string= x y) (< (getf a :occurrence) (getf b :occurrence))))))))

(defun state-cell (state name occurrence)
  (or (gethash (cons name occurrence) (kept-state-cells state))
      (error "~s keeps no variable ~s (occurrence ~d)." state name occurrence)))

(defun set-kept-value (state name value &optional (occurrence 1))
  "Give the variable NAME that STATE keeps (the OCCURRENCE-th of that name) VALUE: the app that
binds it sees VALUE where it reads it next. Returns VALUE."
  (setf (cell-value (state-cell state name occurrence)) value))

(defun pin-kept (state name pinned &optional (occurrence 1))
  "Pin the variable NAME that STATE keeps (the OCCURRENCE-th of that name), or with PINNED NIL
unpin it. A pinned variable keeps its value when the app is made again even if its initial form
was edited (and then takes the new form as its own, so that unpinned it is kept until the form is
edited again)."
  (setf (cell-pinned (state-cell state name occurrence)) (and pinned t)))

(defun kept-in-use-p ()
  "True if a SESSION-LET has run in the app that is being made, with a store: the app keeps state, and
what it shows can be carried to the next time it is made without showing what its variables do not
hold. The library asks as an app is made."
  (and *kept-state* (plusp (hash-table-count (kept-state-seen *kept-state*)))))

(defun kept-cell (name form thunk)
  "The cell for the variable NAME, whose initial value is made by calling THUNK and which was
written as FORM: the one that the store has, if it was made from the same FORM; and otherwise
a new one."
  (let ((state *kept-state*))
    (if (null state)
        (make-cell (funcall thunk) form)
        (let* ((key (cons name (incf (gethash name (kept-state-seen state) 0))))
               (cell (gethash key (kept-state-cells state))))
          (if (and cell (or (equal (cell-form cell) form) (cell-pinned cell)))
              (progn (setf (cell-form cell) form)
                     cell)
              (let ((new (make-cell (funcall thunk) form)))
                (push (cons key new) (kept-state-pending state))
                new))))))

(defmacro session-let (bindings &body body)
  "LET for the state of an app that is made again when its code changes. Each of BINDINGS is
(NAME INITIAL-FORM), as in LET. NAME is a place, so SETF and closures work as they do with LET.
When the app is made again with the same store, a NAME that has a cell in it gets that cell, with
the value it had, and INITIAL-FORM is not run; if INITIAL-FORM is not the form that the cell was
made from (it was edited), the cell is made again. Without a store this is LET. Put in it only
state: what is worked out from the state is made again from the new code, so keep it out."
  (let* ((bindings (mapcar (lambda (binding)
                             (if (consp binding) binding (list binding nil)))
                           bindings))
         (cells (mapcar (lambda (binding)
                          (declare (ignore binding))
                          (gensym "CELL"))
                        bindings)))
    `(let ,(loop :for (name initial) :in bindings
                 :for cell :in cells
                 :collect `(,cell (kept-cell ',name ',initial (lambda () ,initial))))
       (declare (ignorable ,@cells) (type cell ,@cells))
       (symbol-macrolet ,(loop :for (name) :in bindings
                               :for cell :in cells
                               :collect `(,name (cell-value ,cell)))
         ,@body))))

(defmacro session-let* (bindings &body body)
  "LET* for the state of an app: like SESSION-LET, but each INITIAL-FORM can refer to the variables
bound before it."
  (if (null bindings)
      `(progn ,@body)
      `(session-let (,(first bindings))
         (session-let* ,(rest bindings) ,@body))))
