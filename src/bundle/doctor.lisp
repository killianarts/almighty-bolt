(defpackage #:almighty-bolt/bundle/doctor
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files)
                    (#:core #:almighty-bolt/bundle/core)
                    (#:icons #:almighty-bolt/bundle/icons)
                    (#:macos #:almighty-bolt/bundle/macos)
                    (#:windows #:almighty-bolt/bundle/windows)
                    (#:ios #:almighty-bolt/bundle/ios)
                    (#:android #:almighty-bolt/bundle/android))
  (:export #:examine
           #:report
           #:parse-report
           #:finding
           #:finding-level
           #:finding-area
           #:finding-text))

(in-package #:almighty-bolt/bundle/doctor)

;;; What would go wrong, said before a build: with the app (an :ERROR, which stops every build of
;;; it), with what will be made (a :WARNING: unsigned, say) and with this machine (:MISSING, which
;;; stops the builds of one system). The command line prints them and the assistant shows them.

(defstruct (finding (:constructor make-finding (level area text)) (:copier nil))
  (level :ok :read-only t)
  (area "" :read-only t)
  (text "" :read-only t))

(defvar *findings*)

(defvar *area*)

(defun note (level control &rest arguments)
  (push (make-finding level *area* (apply #'format nil control arguments)) *findings*))

(defmacro in-area ((area) &body body)
  `(let ((*area* ,area))
     (handler-case (progn ,@body)
       ((or files:bundle-error manifest:manifest-error) (condition)
         (note :error "~a" condition))
       (error (condition)
         (note :error "The check itself failed: ~a" condition)))))

;;; --- the app ---

(defun entry-problem (manifest)
  "What is wrong with loading MANIFEST's system and finding its entry, or NIL."
  (let* ((system (manifest:value manifest :system))
         (entry (manifest:value manifest :entry))
         (colon (position #\: entry)))
    (handler-case
        (cond ((not (asdf:find-system system nil))
               (format nil "No system called ~s is found beside the bundle.sexp or in ~
                            :source-directories." system))
              (t
               (let ((*standard-output* (make-broadcast-stream))
                     (*error-output* (make-broadcast-stream)))
                 (handler-bind ((warning #'muffle-warning))
                   (asdf:load-system system)))
               (let ((symbol (find-symbol
                              (string-upcase (string-left-trim ":" (subseq entry colon)))
                              (string-upcase (subseq entry 0 colon)))))
                 (unless (and symbol (fboundp symbol))
                   (format nil "~s has no function ~s, the :entry." system entry)))))
      (error (condition)
        (format nil "The system ~s does not load: ~a" system condition)))))

(defun examine-app (manifest)
  (note :ok "bundle.sexp is well formed.")
  (dolist (asset (manifest:value manifest :assets))
    (unless (probe-file (manifest:manifest-path manifest asset))
      (note :error "The asset ~s is not there." asset)))
  (let ((icon (manifest:value manifest :icon)))
    (cond ((not icon)
           (note :warning "There is no :icon, and no store takes an app without one."))
          ((not (probe-file (manifest:manifest-path manifest icon)))
           (note :error "The icon ~s is not there." icon))
          (t
           (let* ((*standard-output* (make-broadcast-stream))
                  (width (icons:master-width
                          (icons:load-master (manifest:manifest-path manifest icon)))))
             (if (< width 1024)
                 (note :warning "The icon is ~d pixels square; give 1024." width)
                 (note :ok "The icon is ~d pixels square." width))))))
  (let ((problem (entry-problem manifest)))
    (if problem
        (note :error "~a" problem)
        (note :ok "The system loads and has its entry.")))
  (when (or (manifest:value manifest :url-schemes) (manifest:value manifest :file-types))
    (note :warning "A bundled app is not yet told which URL or file it was opened with."))
  (loop :for (entitlement key) :in '(("com.apple.security.device.camera" "NSCameraUsageDescription")
                                     ("com.apple.security.device.audio-input"
                                      "NSMicrophoneUsageDescription"))
        :when (and (member entitlement (manifest:platform-value manifest :macos :entitlements)
                           :test #'string=)
                   (not (assoc key (manifest:platform-value manifest :macos :usage-descriptions)
                               :test #'string=)))
          :do (note :error "The entitlement ~a needs ~a in :macos :usage-descriptions, or the app ~
                            is stopped when it asks." entitlement key)))

;;; --- this machine ---

(defun setting (name what &optional (part nil))
  "Note whether the environment names WHAT in NAME, with the file PART in it if one is given."
  (let ((value (files:env name)))
    (cond ((not value)
           (note :missing "~a is not set: ~a." name what))
          ((not (probe-file (if part
                                (files:file-in (uiop:ensure-directory-pathname
                                                (uiop:parse-native-namestring value))
                                               part)
                                (uiop:parse-native-namestring value))))
           (note :missing "~a names ~a, which is not ~a." name value what))
          (t (note :ok "~a: ~a" name value)))))

(defun program (name what &optional found)
  (if (or found (files:find-program name))
      (note :ok "~a is here." name)
      (note :missing "~a is not on the PATH: ~a." name what)))

(defun examine-macos (manifest)
  (if (not (uiop:os-macosx-p))
      (note :missing "The macOS app is built on a Mac.")
      (let* ((sbcl (core:find-sbcl))
             (problems (macos:runtime-problems
                        (core:sbcl-runtime sbcl)
                        (manifest:platform-value manifest :macos :minimum-system-version))))
        (dolist (problem problems)
          (note :warning "~a" problem))
        (let ((own (macos:minimum-version (core:sbcl-runtime sbcl))))
          (when (and own (not problems))
            (note :ok "The app runs on macOS ~a and later, on Macs like this one." own)))
        (let ((identity (files:env "BOLT_SIGNING_IDENTITY"))
              (identities (or (files:capture '("security" "find-identity" "-v" "-p" "codesigning"))
                              "")))
          (cond ((not identity)
                 (note :warning "BOLT_SIGNING_IDENTITY is not set, so the app is signed ad hoc and ~
                                 Gatekeeper stops it on other Macs."))
                ((search identity identities)
                 (note :ok "The signing identity is in the keychain."))
                (t (note :error "The keychain has no signing identity ~s." identity))))
        (if (files:env "BOLT_NOTARY_PROFILE")
            (note :ok "The .dmg is notarized with the profile ~a." (files:env "BOLT_NOTARY_PROFILE"))
            (note :warning "BOLT_NOTARY_PROFILE is not set, so the .dmg is not notarized.")))))

(defun examine-windows ()
  (if (not (uiop:os-windows-p))
      (note :missing "The Windows app is built on Windows.")
      (progn
        (program "ISCC" "without Inno Setup 6 there is the .zip and no installer"
                 (windows:inno-setup))
        (program "makeappx" "without the Windows SDK there is no .msix" (windows:sdk-tool "makeappx"))
        (unless (or (files:env "BOLT_SIGNING_IDENTITY") (files:env "BOLT_SIGN_COMMAND"))
          (note :warning "Nothing says how to sign, so Windows warns whoever downloads the app.")))))

(defun examine-linux (manifest)
  (unless (manifest:platform-value manifest :linux :project-license)
    (note :warning ":linux :project-license is not set, which Flathub asks for."))
  (program "flatpak-builder" "the Flatpak's sources are written, and not built")
  (setting "BOLT_SBCL_BOOTSTRAP" "a binary distribution of SBCL for the build to start from"))

(defun examine-ios (manifest)
  (ios:check-settings manifest)
  (if (not (uiop:os-macosx-p))
      (note :missing "The iOS app is built on a Mac.")
      (progn
        (if (or (files:env "DEVELOPER_DIR") (probe-file "/Applications/Xcode.app/"))
            (note :ok "Xcode is here.")
            (note :missing "Xcode is not in /Applications."))
        (setting "ECL" "the ecl of this Mac")
        (setting "ECL_IOS_SIM" "an ECL built for the iOS Simulator" "bin/ecl-config")
        (setting "ECL_IOS" "an ECL built for iOS devices" "bin/ecl-config")
        (unless (or (files:env "BOLT_IOS_TEAM_ID")
                    (manifest:platform-value manifest :ios :team-id))
          (note :warning "No team to sign for (:ios :team-id), so there is no .ipa.")))))

(defun examine-android (manifest)
  (android:check-settings manifest)
  (if (uiop:os-windows-p)
      (note :missing "The Android app is built on a Mac or Linux.")
      (progn
        (setting "ECL" "the ecl of this machine")
        (setting "ECL_ANDROID" "an ECL built for Android" "bin/ecl-config")
        (setting "ANDROID_HOME" "the Android SDK" "platforms/")
        (setting "ANDROID_NDK_HOME" "the Android NDK" "source.properties")
        (setting "HARFBUZZ_SRC" "the sources of HarfBuzz" "src/hb.h")
        (setting "FREETYPE_SRC" "the sources of FreeType" "include/ft2build.h")
        (program "gradle" "it packages the app; GRADLE can name it" (files:env "GRADLE"))
        (program "java" "Gradle needs a JDK, 17 or later")
        (unless (files:env "BOLT_ANDROID_KEYSTORE")
          (note :warning "BOLT_ANDROID_KEYSTORE is not set, so the release is signed with the ~
                          debug key, which no store takes.")))))

(defun examine (path)
  "Everything there is to say about the bundle.sexp at PATH and building it here, as findings."
  (let ((*findings* '())
        (manifest nil))
    (in-area ("app")
      (let ((read (manifest:read-manifest path)))
        (asdf:initialize-source-registry (core:source-registry read))
        (examine-app read)
        (setf manifest read)))
    (when manifest
      (in-area ("macos") (examine-macos manifest))
      (in-area ("windows") (examine-windows))
      (in-area ("linux") (examine-linux manifest))
      (in-area ("ios") (examine-ios manifest))
      (in-area ("android") (examine-android manifest)))
    (reverse *findings*)))

;;; --- as text ---

(defparameter *levels* '(:ok :warning :missing :error))

(defun report (findings stream)
  "Print FINDINGS by area, a line each, with the lines of a longer one set in under it."
  (let ((area nil))
    (dolist (finding findings)
      (unless (equal area (finding-area finding))
        (setf area (finding-area finding))
        (format stream "~&~a~%" area))
      (loop :for line :in (uiop:split-string (finding-text finding) :separator '(#\Newline))
            :for first := t :then nil
            :do (format stream "  ~7a  ~a~%"
                        (if first (string-downcase (finding-level finding)) "") line)))))

(defun parse-report (text)
  "The findings in TEXT, what REPORT printed, with whatever else was printed around it."
  (let ((findings '())
        (area nil))
    (dolist (line (uiop:split-string text :separator '(#\Newline)))
      (let* ((set-in (and (>= (length line) 11) (string= "  " line :end2 2)
                          (string= "  " line :start2 9 :end2 11)))
             (word (and set-in (string-right-trim " " (subseq line 2 9))))
             (level (and set-in (find word *levels* :key #'string-downcase :test #'string=))))
        (cond (level
               (push (make-finding level area (subseq line 11)) findings))
              ((and set-in (string= word "") findings)
               (let ((last (pop findings)))
                 (push (make-finding (finding-level last) (finding-area last)
                                     (format nil "~a~%~a" (finding-text last) (subseq line 11)))
                       findings)))
              ((member line '("app" "macos" "windows" "linux" "ios" "android") :test #'string=)
               (setf area line)))))
    (reverse findings)))

