;;;; Compile the library, its themes and the apps the C harness opens into one static library with
;;;; ECL: build/mobile/libbolt_app.a, whose init function is init_bolt_app. Run it from the project's
;;;; directory (make test-mobile does):
;;;;
;;;;   ecl -norc -shell native/build.lisp
;;;;
;;;; To cross compile, set BOLT_TARGET to the directory an ECL built for the target was installed
;;;; in, of the same version as the ecl running this, and BOLT_OUT to where the library is to go:
;;;;
;;;;   BOLT_TARGET=~/ecl-ios-sim BOLT_OUT=build/mobile/ios-sim/ ecl -norc -shell native/build.lisp
;;;;
;;;; BOLT_SYSTEM names the system to build in place of the harness's, and BOLT_SOURCE_REGISTRY a file
;;;; with the source registry to find it by, for a system that is not in this directory.

(require :asdf)
(require :cmp)
(asdf:initialize-source-registry
 (let ((file (ext:getenv "BOLT_SOURCE_REGISTRY")))
   (if (and file (plusp (length file)))
       (with-open-file (stream file :external-format :utf-8)
         (let ((*read-eval* nil))
           (read stream)))
       (list :source-registry (list :tree (uiop:getcwd)) :ignore-inherited-configuration))))

(setf c:*user-cc-flags*
      (format nil "-I~a" (namestring (merge-pathnames "native/src/" (uiop:getcwd)))))

(defun setting (name default)
  (let ((value (ext:getenv name)))
    (if (and value (plusp (length value))) value default)))

(defun sources (system)
  "The source files of SYSTEM and of all it depends on, in the order they are loaded."
  (mapcar #'asdf:component-pathname
          (asdf:required-components system :other-systems t :keep-operation 'asdf:load-op
                                           :keep-component 'asdf:cl-source-file)))

(defun build-here (system out)
  (let ((built (asdf:make-build system :type :static-library :monolithic t
                                       :init-name "init_bolt_app" :move-here (namestring out))))
    (uiop:rename-file-overwriting-target (first built) (merge-pathnames "libbolt_app.a" out))))

(defun build-for (system target out)
  ;; The files are loaded here already, for their macros; each is compiled again by the target's C
  ;; compiler, in the order they were loaded.
  (let ((info (c:read-target-info
               (first (directory (merge-pathnames "lib/*/target-info.lsp"
                                                  (uiop:ensure-directory-pathname
                                                   (uiop:parse-native-namestring target)))))))
        (objects '()))
    ;; An ECL configured for iOS does not say :darwin, and the library asks it which keys are which.
    (let ((flags (cdr (assoc 'c::*cc-flags* info))))
      (when (or (search "-mios" flags) (search "-miphoneos" flags))
        (let ((features (assoc '*features* info)))
          (setf (cdr features) (list* :darwin :ios (cdr features))))))
    (with-compilation-unit (:target info)
      (loop :for source :in (sources system)
            :for number :from 0
            :for object = (merge-pathnames (format nil "objects/~3,'0d-~a.o" number
                                                   (pathname-name source))
                                           out)
            :do (ensure-directories-exist object)
                (let ((output (compile-file source :output-file object :system-p t
                                                   :external-format :utf-8)))
                  (unless output
                    (error "~a did not compile." source))
                  (push output objects)))
      (unless (c:build-static-library (namestring (merge-pathnames "bolt_app" out))
                                      :lisp-files (reverse objects) :init-name "init_bolt_app")
        (error "The library could not be put together.")))))

(handler-case
    (let ((system (setting "BOLT_SYSTEM" "almighty-bolt/mobile-harness"))
          (target (setting "BOLT_TARGET" nil))
          (out (uiop:ensure-directory-pathname
                (merge-pathnames (setting "BOLT_OUT" "build/mobile/") (uiop:getcwd)))))
      (ensure-directories-exist out)
      ;; Compiled from nothing each time, into a directory of the build's own: ECL's ASDF takes a file
      ;; for current though a structure it was compiled against has since changed.
      (let ((fresh (merge-pathnames "fasl/" out)))
        (uiop:delete-directory-tree fresh :validate (lambda (path) (search "fasl" (namestring path)))
                                          :if-does-not-exist :ignore)
        (asdf:initialize-output-translations
         (list :output-translations (list t (merge-pathnames "**/*.*" fresh))
               :ignore-inherited-configuration)))
      ;; Loaded first: ASDF's ECL builds the objects of a file without loading the ones before it.
      (asdf:load-system system)
      (if target
          (build-for system target out)
          (build-here system out))
      (ext:quit 0))
  (error (condition)
    (format t "~&The build failed: ~a~%" condition)
    (ext:quit 1)))
