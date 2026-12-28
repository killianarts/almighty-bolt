;;;; Compile the library, its themes and the apps the C harness opens into one static library with
;;;; ECL, for this Mac: build/mobile/libbolt_app.a, whose init function is init_bolt_app. Run it
;;;; from the project's directory (make test-mobile does):
;;;;
;;;;   ecl -norc -shell native/build.lisp

(require :asdf)
(require :cmp)
(asdf:initialize-source-registry
 (list :source-registry (list :tree (uiop:getcwd)) :ignore-inherited-configuration))

(setf c:*user-cc-flags*
      (format nil "-I~a" (namestring (merge-pathnames "native/src/" (uiop:getcwd)))))

(handler-case
    (progn
      ;; Loaded first: ASDF's ECL builds the objects of a file without loading the ones before it.
      (asdf:load-system "almighty-bolt/mobile-harness")
     (let ((built (asdf:make-build "almighty-bolt/mobile-harness"
                                  :type :static-library :monolithic t :init-name "init_bolt_app"
                                  :move-here (namestring (merge-pathnames "build/mobile/"
                                                                          (uiop:getcwd))))))
      (uiop:rename-file-overwriting-target
       (first built) (merge-pathnames "build/mobile/libbolt_app.a" (uiop:getcwd)))
      (ext:quit 0)))
  (error (condition)
    (format t "~&The build failed: ~a~%" condition)
    (ext:quit 1)))
