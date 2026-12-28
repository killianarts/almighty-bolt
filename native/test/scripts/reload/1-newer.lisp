;;; What the reload tests push into the running app (native/test/scripts/reload.txt).

(in-package #:almighty-bolt-native-test/apps)

(defun make-reloadable ()
  (bolt:session-let ((count 0))
    (lambda ()
      (bolt:row ()
        (bolt:label (format nil "~d so far" count) :id :count)
        (when (bolt:button "Count two" :id :more)
          (incf count 2))))))
