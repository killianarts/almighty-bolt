(defpackage #:almighty-bolt/t/bundle
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files)
                    (#:core #:almighty-bolt/bundle/core)
                    (#:icons #:almighty-bolt/bundle/icons)
                    (#:cli #:almighty-bolt/bundle/cli)
                    (#:pe #:almighty-bolt/bundle/pe)
                    (#:windows #:almighty-bolt/bundle/windows)
                    (#:linux #:almighty-bolt/bundle/linux)
                    (#:mobile #:almighty-bolt/bundle/mobile)
                    (#:ios #:almighty-bolt/bundle/ios)
                    (#:android #:almighty-bolt/bundle/android)
                    (#:resources #:almighty-bolt/resources)
                    (#:api #:almighty-bolt/mobile/c-api)
                    (#:driver #:almighty-bolt/test-support/mobile-driver)
                    (#:host #:almighty-bolt/host)
                    (#:clock #:almighty-bolt/clock)))

(in-package #:almighty-bolt/t/bundle)

;;; The bundler and what it builds on, from outside: the command line on files in a directory of
;;; their own, an app's resources looked up as the app looks them up, and the icon files read back.
;;; The bundles themselves are opened by make bundle-smoke, which needs a logged-in Mac, and on
;;; Windows by the same file run there.

(defun temporary-directory ()
  (let ((directory (files:under (uiop:temporary-directory)
                                (format nil "bolt-bundle-test-~36r" (random (expt 36 8))))))
    (ensure-directories-exist directory)
    directory))

(defmacro with-directory ((variable) &body body)
  `(let ((,variable (temporary-directory)))
     (unwind-protect (progn ,@body)
       ;; Windows may still be holding a program that has just run, and then it stays.
       (ignore-errors
        (uiop:delete-directory-tree ,variable :validate t :if-does-not-exist :ignore)))))

(defun sample (name)
  (asdf:system-relative-pathname "almighty-bolt" (format nil "examples/bundle/~a" name)))

(defun command (&rest arguments)
  "What the command line says and exits with, given ARGUMENTS."
  (let* ((output (make-string-output-stream))
         (status (let ((*standard-output* output)
                       (*error-output* output))
                   (cli:main arguments))))
    (values status (get-output-stream-string output))))

(defparameter *every-key*
  "(:bolt-bundle 1
 :name \"Notes & Things\"
 :id \"org.example.notes\"
 :version \"2.1\"
 :build 7
 :description \"Says \\\"hello\\\" and \\\\ more\"
 :publisher \"Example\"
 :copyright \"2026 Example\"
 :system \"notes\"
 :entry \"notes/app:make-notes\"
 :window (:width 640
          :height 480)
 :heap 2048
 :source-directories (\"../shared/\")
 :icon \"icon.png\"
 :icon-background \"#102030\"
 :assets (\"assets/\" \"help.txt\")
 :url-schemes (\"notes\")
 :file-types ((:extension \"note\"
               :name \"Note\"
               :mime \"application/x-note\")
              (:extension \"nb\"
               :name \"Notebook\"))
 :macos (:minimum-system-version \"13.0\"
         :category \"public.app-category.productivity\"
         :entitlements (\"com.apple.security.device.camera\")
         :usage-descriptions ((\"NSCameraUsageDescription\" \"To scan notes.\"))
         :info ((\"NSSupportsAutomaticTermination\" \"NO\")))
 :windows (:publisher \"CN=Example\")
 :linux (:summary \"Take notes\"
         :categories (\"Office\" \"Utility\")
         :developer-name \"Example\"
         :metadata-license \"CC0-1.0\"
         :project-license \"MIT\"
         :homepage \"https://example.org/\"
         :runtime-version \"24.08\"
         :finish-args (\"--socket=wayland\" \"--device=dri\"))
 :ios (:minimum-version \"15.0\"
       :usage-descriptions ((\"NSPhotoLibraryUsageDescription\" \"To add pictures.\"))
       :encryption nil
       :team-id \"ABCDE12345\")
 :android (:min-sdk 31
           :target-sdk 36
           :permissions (\"android.permission.INTERNET\")))
")

(define-test the-sample-manifest-is-as-the-writer-writes-it ()
  (assert-equal (files:read-text (sample "bundle.sexp"))
                (manifest:manifest-string (manifest:read-manifest (sample "bundle.sexp")))))

(define-test a-manifest-with-every-key-is-written-back-as-it-was ()
  (assert-equal *every-key* (manifest:manifest-string (manifest:parse-manifest *every-key*))))

(define-test format-puts-a-manifest-in-order ()
  (with-directory (directory)
    (let ((file (files:file-in directory "bundle.sexp")))
      (files:write-text file "; a note
(:entry \"a:b\" :system \"a\" :version \"1\" :id \"org.example.a\" :name \"A\" :bolt-bundle 1)")
      (assert-eql 0 (command "format" (files:native file)))
      (assert-equal "(:bolt-bundle 1
 :name \"A\"
 :id \"org.example.a\"
 :version \"1\"
 :system \"a\"
 :entry \"a:b\")
"
                    (files:read-text file)))))

(define-test a-wrong-manifest-says-every-thing-that-is-wrong ()
  (with-directory (directory)
    (let ((file (files:file-in directory "bundle.sexp")))
      (files:write-text file "(:bolt-bundle 2 :name \"a/b\" :id \"nodots\" :version \"1.x\"
 :entry \"nocolon\" :assets (\"../secret\") :colour 3)")
      (multiple-value-bind (status said) (command "check" (files:native file))
        (assert-eql 1 status)
        (dolist (part '(":bolt-bundle has to be 1" ":name has to be" ":id has to be"
                        ":version has to be" ":system is missing" ":entry has to be"
                        ":assets has to be" ":colour is not a key"))
          (assert-true (search part said) part))))))

(define-test reading-a-manifest-runs-nothing ()
  ;; Each would be a whole manifest if its odd part were read, so only refusing that part fails it.
  (let ((probe (intern "PROBE-RAN" :almighty-bolt/t/bundle))
        (rest ":id \"org.example.a\" :version \"1\" :system \"a\" :entry \"a:b\""))
    (makunbound probe)
    (dolist (form (list (format nil "(:bolt-bundle 1 :name #.(common-lisp:setf ~
                                     almighty-bolt/t/bundle::probe-ran \"x\") ~a)" rest)
                        (format nil "(:bolt-bundle #x1 :name \"a\" ~a)" rest)
                        (format nil "(:bolt-bundle 1 :name \"a\" :assets '() ~a)" rest)
                        (format nil "(:bolt-bundle 1 :name \"a\" ~a) (:more)" rest)))
      (assert-error 'manifest:manifest-error (manifest:parse-manifest form)))
    (assert-false (boundp probe))))

(define-test resources-are-found-under-the-apps-directory ()
  (with-directory (directory)
    (files:write-text (files:file-in directory "assets/a.b.txt") "here")
    (let ((before (bolt:resource-directory)))
      (unwind-protect
           (progn
             (setf (bolt:resource-directory) (files:native directory))
             (assert-equal "here" (files:read-text (bolt:resource "assets/a.b.txt")))
             (assert-equal "a.b" (pathname-name (bolt:resource "assets/a.b.txt")))
             (assert-error 'bolt:missing-resource (bolt:resource "assets/none.txt"))
             ;; A file that is there, and outside the app: the name is refused, not looked for.
             (files:write-text (files:file-in directory "outside.txt") "secret")
             (setf (bolt:resource-directory) (files:native (files:under directory "assets")))
             (dolist (name (list "../outside.txt" (files:native (files:file-in directory "outside.txt"))
                                 "a\\b" ""))
               (assert-error 'simple-error (bolt:resource name)))
             (setf (bolt:resource-directory) (files:native directory))
             ;; A delivered app's files are where its bundle put them, whatever its sources say.
             (with-directory (bundle)
               (files:write-text (files:file-in bundle "assets/a.b.txt") "bundled")
               (unwind-protect
                    (progn
                      (resources:set-release-resource-directory (files:native bundle))
                      (setf (bolt:resource-directory) (files:native directory))
                      (assert-equal "bundled" (files:read-text (bolt:resource "assets/a.b.txt"))))
                 (resources:set-release-resource-directory nil))))
        (setf (bolt:resource-directory) before)))))

(define-test resources-from-is-the-directory-of-the-source-file ()
  (with-directory (directory)
    (let ((source (files:file-in directory "app.lisp"))
          (before (bolt:resource-directory)))
      (files:write-text (files:file-in directory "data.txt") "beside")
      (files:write-text source "(almighty-bolt:resources-from)")
      (unwind-protect
           (let ((fasl (compile-file source :output-file (files:file-in directory "app.fasl"))))
             (setf (bolt:resource-directory) nil)
             (assert-error 'bolt:missing-resource (bolt:resource "data.txt"))
             (load fasl)
             (assert-equal "beside" (files:read-text (bolt:resource "data.txt"))))
        (setf (bolt:resource-directory) before)))))

(define-test the-assets-keep-their-places ()
  (with-directory (directory)
    (files:write-text (files:file-in directory "app/assets/deep/one.txt") "1")
    (files:write-text (files:file-in directory "app/help.txt") "2")
    (let* ((manifest (manifest:parse-manifest
                      "(:bolt-bundle 1 :name \"A\" :id \"org.example.a\" :version \"1\" :system \"a\"
                        :entry \"a:b\" :assets (\"assets\" \"help.txt\"))"
                      (files:file-in directory "app/bundle.sexp")))
           (to (files:under directory "out")))
      (assert-equal '("assets/deep/one.txt" "help.txt") (files:copy-assets manifest to))
      (assert-equal "1" (files:read-text (files:file-in to "assets/deep/one.txt")))
      (assert-equal "2" (files:read-text (files:file-in to "help.txt"))))))

(define-test what-an-app-depends-on-is-found ()
  (let ((asdf:*central-registry* asdf:*central-registry*))
    (let ((names (loop :for (nil . systems) :in (core:dependency-directories
                                                 '("almighty-bolt-bundle-sample"))
                       :append systems)))
      (dolist (name '("almighty-bolt-bundle-sample" "almighty-bolt" "almighty-bolt-almighty" "cffi"
                      "alexandria" "babel"))
        (assert-true (member name names :test #'string=) name)))))

(defun u (octets start count)
  "The little-endian number of COUNT bytes at START of OCTETS."
  (loop :for i :below count :sum (ash (aref octets (+ start i)) (* 8 i))))

(defun file-octets (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(define-test an-ico-holds-a-picture-of-each-size ()
  (with-directory (directory)
    (let ((master (icons:load-master (sample "icon.png")))
          (ico (files:file-in directory "a.ico")))
      (icons:write-ico master ico '(16 256))
      (let ((octets (file-octets ico)))
        (assert-eql 1 (u octets 2 2))
        (assert-eql 2 (u octets 4 2))
        (loop :for entry :from 0 :below 2
              :for size :in '(16 256)
              :for at := (+ 6 (* 16 entry))
              :for length := (u octets (+ at 8) 4)
              :for offset := (u octets (+ at 12) 4)
              :do (assert-eql (mod size 256) (aref octets at))
                  (assert-equalp #(137 80 78 71) (subseq octets offset (+ offset 4)))
                  ;; The PNG says its own width, big end first.
                  (assert-eql size (+ (ash (aref octets (+ offset 18)) 8)
                                      (aref octets (+ offset 19))))
                  (assert-true (<= (+ offset length) (length octets))))))))

(define-test an-icon-is-scaled-trimmed-and-given-a-background ()
  (let ((master (icons:load-master (sample "icon.png"))))
    (flet ((pixel (pixels size x y)
             (coerce (subseq pixels (* 4 (+ x (* y size))) (* 4 (+ x (* y size) 1))) 'list)))
      (let ((plain (icons:render master 64)))
        ;; The corner is outside the rounded square and the middle is on the bolt.
        (assert-equal '(0 0 0 0) (pixel plain 64 0 0))
        (assert-equal '(255 214 64 255) (pixel plain 64 31 31)))
      ;; Trimmed, the square reaches the edges; the background fills what it rounded off.
      (let ((trimmed (icons:render master 64 :trim t)))
        (assert-eql 255 (fourth (pixel trimmed 64 32 1))))
      (let ((backed (icons:render master 64 :trim t :background '(10 20 30))))
        (assert-equal '(10 20 30 255) (pixel backed 64 0 0)))
      ;; Drawn smaller than its canvas, it is in the middle of it.
      (let ((inset (icons:render master 64 :content 32 :trim t)))
        (assert-equal '(0 0 0 0) (pixel inset 64 15 32))
        (assert-eql 255 (fourth (pixel inset 64 17 32)))))))

(define-test a-flatpak-is-written-out-whole ()
  (with-directory (directory)
    (let* ((manifest (manifest:read-manifest (sample "bundle.sexp")))
           (json (linux:generate manifest directory))
           (source (files:under directory "source")))
      (flet ((staged (pattern)
               (directory (merge-pathnames pattern source)))
             (text (name)
               (files:read-text (files:file-in source name))))
        (assert-true (search "\"app-id\": \"com.almightylisp.boltsample\"" (files:read-text json)))
        ;; The app's systems and what they depend on, under names that ASDF here does not find.
        (assert-true (find "almighty-bolt.asd" (staged "lisp/**/*.asd.staged")
                           :key #'pathname-name :test #'string=))
        (assert-true (find "cffi.asd" (staged "lisp/**/*.asd.staged")
                           :key #'pathname-name :test #'string=))
        (assert-false (staged "lisp/**/*.asd"))
        (assert-true (search ".asd.staged" (text "build.sh")))
        (assert-true (probe-file (files:file-in source "resources/assets/logo@2x.png")))
        (assert-true (probe-file (files:file-in source "icons/128.png")))
        (assert-true (search "StartupWMClass=com.almightylisp.boltsample"
                             (text "com.almightylisp.boltsample.desktop"))))))
  (let ((entry (linux:desktop-entry
                (manifest:parse-manifest
                 "(:bolt-bundle 1 :name \"A\" :id \"org.example.a\" :version \"1\" :system \"a\"
                   :entry \"a:b\" :url-schemes (\"notes\")
                   :file-types ((:extension \"note\" :name \"Note\" :mime \"text/x-note\")))"))))
    (assert-true (search "MimeType=text/x-note;x-scheme-handler/notes;" entry))))

(define-test a-flatpak-builds-no-older-sbcl-than-the-one-bundling ()
  (with-directory (directory)
    (let ((manifest (manifest:read-manifest (sample "bundle.sexp")))
          (running (let ((version (lisp-implementation-version)))
                     (format nil "~{~a~^.~}" (subseq (uiop:split-string version :separator ".")
                                                     0 3)))))
      (flet ((tag (bootstrap &aux (name (pathname-name bootstrap)))
               (files:read-text
                (linux:generate manifest (files:under directory name)
                                :bootstrap (uiop:parse-native-namestring bootstrap)))))
        ;; The only binary there is for ARM64.
        (assert-true (search (format nil "\"tag\": \"sbcl-~a\"" running)
                             (tag "/tmp/sbcl-1.4.2-arm64-linux-binary.tar.bz2")))
        (assert-true (search "\"tag\": \"sbcl-99.0.1\""
                             (tag "/tmp/sbcl-99.0.1-x86-64-linux-binary.tar.bz2")))))))

;;; --- phones ---

(defun phone-app ()
  (lambda () (bolt:label "at the top" :id :top)))

(defun manifest-with (name id &rest more)
  "A manifest beside the sample's, so that its icon and files are found."
  (manifest:parse-manifest
   (format nil "(:bolt-bundle 1 :name ~s :id ~s :version \"1.2\" :build 7 :system \"a\"
                 :entry \"almighty-bolt/t/bundle:phone-app\" ~{~a ~})"
           name id more)
   (sample "bundle.sexp")))

(defun top-of-the-phones-app (manifest platform)
  "Load what the bundler writes to give MANIFEST's app to a shell, open it as a shell does under a
status bar of 40 points, and return how far down its first thing is."
  (with-directory (directory)
    (mobile:write-lisp-system manifest platform directory)
    (load (files:file-in directory "app.lisp"))
    (let ((platform host:*platform*)
          (time clock:*time-source*)
          (name (bolt:app-name))
          (id (bolt:app-id))
          (shell (driver:start (make-string-output-stream))))
      (unwind-protect
           (let ((said (make-string-output-stream)))
             (setf (driver:driver-handle shell) (api:host-create "" 2))
             (api:host-resize (driver:driver-handle shell) 320 480 2)
             (driver:command shell "insets 40 0 0 0 0")
             (driver:command shell "frame")
             (setf (driver:driver-output shell) said)
             (driver:command shell "dump")
             (assert-equal (manifest:value manifest :name) (bolt:app-name))
             (let* ((text (get-output-stream-string said))
                    (line (search "at the top" text))
                    (at (and line (search " at " text :start2 (+ line 10))))
                    (comma (and at (position #\, text :start at))))
               (assert-true comma text)
               (and comma (parse-integer text :start (1+ comma) :junk-allowed t))))
        (driver:finish shell)
        (setf host:*platform* platform
              clock:*time-source* time
              (bolt:app-name) name
              (bolt:app-id) id)))))

(define-test a-phones-app-is-the-manifests-entry-kept-in-the-safe-area ()
  (assert-eql 40 (top-of-the-phones-app (manifest-with "Notes" "org.example.notes") :ios))
  (assert-eql 0 (top-of-the-phones-app
                 (manifest-with "Notes" "org.example.notes" ":android (:edge-to-edge t)")
                 :android))
  (with-directory (directory)
    (mobile:write-lisp-system
     (manifest:parse-manifest "(:bolt-bundle 1 :name \"A\" :id \"org.example.a\" :version \"1\"
                                :system \"a\" :entry \"almighty-bolt/t/bundle:no-such-app\")")
     :ios directory)
    (assert-error 'error (load (files:file-in directory "app.lisp")))))

(defun has (text &rest parts)
  (dolist (part parts)
    (assert-true (search part text) part)))

(define-test an-android-project-is-written-from-the-manifest ()
  (with-directory (directory)
    (files:write-text (files:file-in directory "ndk/source.properties")
                      "Pkg.Desc = Android NDK
Pkg.Revision = 1.2.3
")
    (let* ((manifest (manifest-with "Sam's Notes & more" "org.example.notes"
                                    ":icon \"icon.png\"" ":assets (\"assets\")"
                                    ":url-schemes (\"notes\")"
                                    ":android (:permissions (\"CAMERA\"))"))
           (project (android:write-project manifest (files:under directory "out")
                                           (files:native (files:under directory "ndk")))))
      (flet ((text (name)
               (files:read-text (files:file-in project name))))
        (has (text "app/src/main/AndroidManifest.xml")
             "com.almightylisp.bolt.BoltActivity" "android.permission.CAMERA"
             "com.almightylisp.bolt.BoltRedirectActivity" "android:scheme=\"notes\""
             "@mipmap/ic_launcher")
        (has (text "app/src/main/res/values/strings.xml")
             "Sam\\'s Notes &amp; more")
        (has (text "app/build.gradle.kts")
             "applicationId = \"org.example.notes\"" "versionCode = 7" "versionName = \"1.2\""
             "ndkVersion = \"1.2.3\"" "isMinifyEnabled = true" "debugSymbolLevel = \"FULL\""))
      (assert-true (probe-file (files:file-in
                                project
                                "app/src/main/assets/bolt-resources/assets/logo@2x.png")))
      (assert-true (probe-file (files:file-in
                                project "app/src/main/res/mipmap-xxxhdpi/ic_launcher_foreground.png")))
      #+darwin
      (dolist (name '("app/src/main/AndroidManifest.xml" "app/src/main/res/values/strings.xml"
                      "app/src/main/res/values/styles.xml" "app/src/main/res/values/colors.xml"
                      "app/src/main/res/mipmap-anydpi-v26/ic_launcher.xml"))
        (assert-true (files:capture (list "xmllint" "--noout" (files:file-in project name)))
                     name)))))

#+darwin
(define-test an-ios-project-is-written-from-the-manifest ()
  (with-directory (directory)
    (let ((project (ios:write-project
                    (manifest-with "Sam's Notes & more" "org.example.notes"
                                   ":icon \"icon.png\"" ":assets (\"assets\")"
                                   ":ios (:devices (\"iphone\") :team-id \"ABCDE12345\")")
                    directory)))
      (dolist (file (list (files:file-in project "project.pbxproj")
                          (files:file-in directory "App/Info.plist")
                          (files:file-in directory "App/PrivacyInfo.xcprivacy")))
        (assert-true (files:capture (list "plutil" "-lint" file)) (files:native file)))
      (has (files:read-text (files:file-in project "project.pbxproj"))
           "org.example.notes" "Resources/assets" "ABCDE12345"
           "\"TARGETED_DEVICE_FAMILY\" = \"1\"" "dwarf-with-dsym")
      (has (files:read-text (files:file-in directory "App/Info.plist"))
           "<string>Sam's Notes &amp; more</string>" "<key>CFBundleVersion</key>"
           "<string>7</string>" "ITSAppUsesNonExemptEncryption")
      ;; The App Store takes no icon with an alpha channel: a PNG's color type 2 has none.
      (assert-eql 2 (aref (file-octets (files:file-in
                                        directory
                                        "App/Assets.xcassets/AppIcon.appiconset/icon-1024.png"))
                          25)))))

(define-test an-identifier-a-phone-cannot-take-is-refused ()
  (with-directory (directory)
    (let ((file (files:file-in directory "bundle.sexp")))
      (flet ((refused (platform id part)
               (files:write-text file (format nil "(:bolt-bundle 1 :name \"A\" :id ~s :version \"1\"
                                                    :system \"a\" :entry \"a:b\")" id))
               (multiple-value-bind (status said) (command platform (files:native file))
                 (assert-eql 1 status)
                 (assert-true (search part said) said))))
        (refused "android" "org.example.my-app" "application id")
        #+darwin
        (refused "ios" "org.example.my_app" "bundle identifier")))))

;;; --- CI ---

(defparameter *workflow-check*
  "w = YAML.load_file(ARGV[0])
w['jobs'].each do |name, job|
  Array(job['needs']).each { |n| abort \"#{name} needs #{n}\" unless w['jobs'][n] }
  job['steps'].each do |step|
    next unless step['run'] && step['shell'] != 'pwsh'
    IO.popen(['bash', '-n'], 'w') { |bash| bash.write(step['run']) }
    abort \"#{name}: #{step['name']}\" unless $?.success?
    abort \"an expression in the script of #{name}\" if step['run'].include?('${{')
  end
end
puts w['env']['MANIFEST']")

(define-test a-workflow-is-written-at-the-top-of-the-repository-once ()
  (with-directory (directory)
    (files:write-text (files:file-in directory ".git/HEAD") "ref: refs/heads/main")
    (let ((manifest (files:file-in directory "app/bundle.sexp"))
          (workflow (files:file-in directory ".github/workflows/bundle.yml")))
      (files:write-text manifest "(:bolt-bundle 1 :name \"Notes\" :id \"org.example.notes\"
                                   :version \"1.2\" :system \"a\" :entry \"a:b\")")
      (assert-eql 0 (command "ci" (files:native manifest)))
      (let ((text (files:read-text workflow)))
        (has text "Builds Notes for every system" "MANIFEST: \"app/app/bundle.sexp\"")
        (assert-false (search "@NAME@" text))
        (assert-false (search "@MANIFEST@" text))
        ;; It is the app's from then on.
        (files:write-text workflow "mine")
        (multiple-value-bind (status said) (command "ci" (files:native manifest))
          (assert-eql 1 status)
          (assert-true (search "is there already" said) said))
        (assert-equal "mine" (files:read-text workflow)))
      ;; Read as YAML, and each job's scripts by the shell that will run them.
      #+darwin
      (progn
        (uiop:delete-file-if-exists workflow)
        (command "ci" (files:native manifest))
        ;; Nothing is printed if it fails: the script ends with another status.
        (let ((said (files:capture (list "/usr/bin/ruby" "-ryaml" "-e" *workflow-check*
                                         (files:native workflow)))))
          (assert-true (and said (search "app/app/bundle.sexp" said))))))))

;;; --- the doctor ---

(define-test the-doctor-says-what-would-go-wrong ()
  (with-directory (directory)
    (let ((file (files:file-in directory "bundle.sexp")))
      (files:write-text file "(:bolt-bundle 1 :name \"A\" :id \"org.example.a\" :version \"1\"
 :system \"almighty-bolt-bundle-sample\"
 :entry \"almighty-bolt-bundle-sample/app:no-such-thing\"
 :icon \"nope.png\" :assets (\"gone.txt\")
 :macos (:entitlements (\"com.apple.security.device.camera\")))")
      (multiple-value-bind (status said) (command "doctor" (files:native file))
        (assert-eql 1 status)
        (dolist (part '("The asset \"gone.txt\" is not there" "The icon \"nope.png\" is not there"
                        "has no function" "needs NSCameraUsageDescription"
                        "4 errors to put right"))
          (assert-true (search part said) part)))))
  (multiple-value-bind (status said) (command "doctor" (files:native (sample "bundle.sexp")))
    (assert-eql 0 status said)
    (assert-true (search "The system loads and has its entry." said) said)))

;; On Windows the runtime running these tests is a program to rewrite, and the result can be run.
#+win32
(define-test the-runtime-becomes-the-apps-program ()
  (with-directory (directory)
    (let* ((manifest (manifest:read-manifest (sample "bundle.sexp")))
           (bytes (windows:program manifest (file-octets sb-ext:*runtime-pathname*) "App.exe"))
           (program (files:file-in directory "App.exe"))
           (said (pe:describe-program bytes)))
      (assert-eq :gui (getf said :subsystem))
      ;; An icon group, its pictures, the version and the application manifest.
      (assert-equal '(3 14 16 24)
                    (sort (remove-duplicates (mapcar #'first (getf said :resources))) #'<))
      (files:write-octets program bytes)
      (flet ((run (from)
               (files:capture (list program "--noinform" "--disable-ldb" "--non-interactive"
                                    "--no-sysinit" "--no-userinit"
                                    "--eval" "(write-string (namestring sb-ext:*core-pathname*))" "--quit")
                              :directory from)))
        ;; A core in the directory it is started in is not one it takes.
        (let ((elsewhere (files:under directory "elsewhere")))
          (ensure-directories-exist elsewhere)
          (uiop:copy-file sb-ext:*core-pathname* (files:file-in elsewhere "sbcl.core"))
          (assert-false (run elsewhere))
          ;; Beside itself it finds bolt.core, with nothing on its command line to say so.
          (uiop:copy-file sb-ext:*core-pathname* (files:file-in directory "bolt.core"))
          (assert-true (search "bolt.core" (run elsewhere))))))))
