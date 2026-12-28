;;;; What a frame of each stress app costs to build, on any Lisp the core runs on, to compare
;;;; them: make bench-portable (SBCL) and make bench-portable LISP=ecl. The stress apps' replay
;;;; scripts are played with the tests' fake text context, so a frame is its description, layout
;;;; and paint, with no text engine, renderer or window in it. A record is written to
;;;; results/portable/.

(require :asdf)
(asdf:initialize-source-registry
 (list :source-registry (list :tree (uiop:getcwd)) :ignore-inherited-configuration))
(asdf:load-system "almighty-bolt-stress/apps")
(asdf:load-system "almighty-bolt/test-support")

(defpackage #:almighty-bolt-bench/portable
  (:use #:cl)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:registry #:almighty-bolt-7guis/common/registry)
                    (#:fake #:almighty-bolt/test-support/fake-context)))

(in-package #:almighty-bolt-bench/portable)

(defparameter *scripts*
  '((:dashboard "dashboard-run") (:rows "rows-scroll") (:editor "editor-session")))

(defparameter *warmups* 3)
(defparameter *repetitions* 10)

(defun samples (app script)
  "The frames after the first of every repetition of SCRIPT in APP, each the list the replay
player measures: nanoseconds, builds, bytes consed and what came before it."
  (flet ((once ()
           (core:replay script (registry:make-app-object (registry:find-app app))
                        (fake:make-fake-context) :measure t)))
    (loop :repeat *warmups* :do (once))
    (loop :repeat *repetitions*
          :append (rest (coerce (core:replay-result-samples (once)) 'list)))))

(defun percentile (sorted fraction)
  (nth (min (1- (length sorted)) (floor (* fraction (length sorted)))) sorted))

(defun summary (app name)
  (let* ((script (core:load-script (format nil "bench/stress/replay/~a.script" name)))
         (samples (samples app script))
         (times (sort (mapcar #'first samples) #'<)))
    (list :app app
          :script name
          :frames (length times)
          :median-us (/ (percentile times 1/2) 1000.0)
          :p95-us (/ (percentile times 95/100) 1000.0)
          :max-us (/ (percentile times 1) 1000.0)
          :bytes-per-frame (round (reduce #'+ samples :key #'third) (length samples)))))

(defun shell (&rest command)
  (string-trim '(#\Space #\Newline)
               (uiop:run-program command :output :string :ignore-error-status t)))

(defun main ()
  (multiple-value-bind (second minute hour day month year) (decode-universal-time (get-universal-time) 0)
    (let* ((date (format nil "~4,'0d~2,'0d~2,'0dT~2,'0d~2,'0d~2,'0dZ" year month day hour minute second))
           (lisp (string-downcase (lisp-implementation-type)))
           (runs (loop :for (app name) :in *scripts* :collect (summary app name)))
           (record (list :almighty-bolt-portable-result 1
                         :date date
                         :commit (shell "git" "rev-parse" "--short" "HEAD")
                         :dirty (plusp (length (shell "git" "status" "--porcelain" "--untracked-files=no")))
                         :lisp (format nil "~a ~a" (lisp-implementation-type) (lisp-implementation-version))
                         :machine (format nil "~a ~a" (machine-type) (machine-version))
                         :repetitions *repetitions*
                         :warmups *warmups*
                         :runs runs))
           (path (format nil "results/portable/~a-~a.sexp" date lisp)))
      (dolist (run runs)
        (destructuring-bind (&key app script frames median-us p95-us max-us bytes-per-frame) run
          (format t "~&~(~10a~) ~16a ~5d frames  median ~8,1f us  p95 ~8,1f us  max ~8,1f us  ~8d B/frame~%"
                  app script frames median-us p95-us max-us bytes-per-frame)))
      (ensure-directories-exist path)
      (with-open-file (stream path :direction :output :if-exists :error)
        (with-standard-io-syntax
          (let ((*print-case* :downcase) (*print-readably* nil) (*print-pretty* nil))
            (prin1 record stream)
            (terpri stream))))
      (format t "~&~a~%" path))))

(main)
(uiop:quit 0)
