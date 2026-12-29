(defpackage #:almighty-bolt/bundle/macos
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files)
                    (#:core #:almighty-bolt/bundle/core)
                    (#:icons #:almighty-bolt/bundle/icons))
  (:export #:build
           #:minimum-version
           #:libraries
           #:newer-version-p
           #:runtime-problems))

(in-package #:almighty-bolt/bundle/macos)

;;; Name.app, signed, in Name-1.0.dmg:
;;;
;;;   Name.app/Contents/Info.plist
;;;                    /MacOS/Name        native/macos/launcher.c, which runs
;;;                    /MacOS/sbcl        the release SBCL, with
;;;                    /Resources/app.core, AppIcon.icns, and the app's assets
;;;
;;; BOLT_SIGNING_IDENTITY names a Developer ID Application certificate in the keychain; without it
;;; the app is signed ad hoc, which runs on this Mac and no other. BOLT_NOTARY_PROFILE names the
;;; credentials xcrun notarytool store-credentials keeps, and has the .dmg notarized and stapled.

(defun words (line)
  (remove "" (uiop:split-string line :separator '(#\Space #\Tab)) :test #'string=))

(defun minimum-version (binary)
  "The oldest macOS the program at BINARY runs on, as a string, or NIL."
  (let ((output (files:capture (list "otool" "-l" binary)))
        (building nil))
    (when output
      (loop :for line :in (uiop:split-string output :separator '(#\Newline))
            :for parts := (words line)
            :do (cond ((member (second parts) '("LC_BUILD_VERSION" "LC_VERSION_MIN_MACOSX")
                               :test #'equal)
                       (setf building t))
                      ((and building (member (first parts) '("minos" "version") :test #'equal))
                       (return (second parts))))))))

(defun libraries (binary)
  "The libraries the program at BINARY is linked with."
  (let ((output (files:capture (list "otool" "-L" binary))))
    (and output
         (loop :for line :in (rest (uiop:split-string output :separator '(#\Newline)))
               :for parts := (words line)
               :when parts :collect (first parts)))))

(defun system-library-p (name)
  (or (uiop:string-prefix-p "/usr/lib/" name)
      (uiop:string-prefix-p "/System/" name)))

(defun version-numbers (version)
  (mapcar (lambda (part) (or (parse-integer part :junk-allowed t) 0))
          (uiop:split-string version :separator '(#\.))))

(defun newer-version-p (a b)
  "True if the version string A is newer than B."
  (let ((as (version-numbers a))
        (bs (version-numbers b)))
    (loop :while (or as bs)
          :do (let ((x (or (pop as) 0))
                    (y (or (pop bs) 0)))
                (when (/= x y)
                  (return (> x y))))
          :finally (return nil))))

(defun runtime-problems (runtime minimum)
  "What would keep the SBCL runtime at RUNTIME from running on another Mac, with macOS MINIMUM or
later (NIL for the runtime's own), as a list of sentences."
  (let ((problems '())
        (own (minimum-version runtime)))
    (when (and minimum own (newer-version-p own minimum))
      (push (format nil "The SBCL runtime needs macOS ~a, and the app says it runs on ~a."
                    own minimum)
            problems))
    (dolist (library (libraries runtime))
      (unless (system-library-p library)
        (push (format nil "The SBCL runtime needs ~a, which a clean Mac does not have." library)
              problems)))
    (when (and problems (not (files:env "BOLT_SBCL")))
      (push "Build one that does not (scripts/build-sbcl-macos.sh) and name it with BOLT_SBCL."
            problems))
    (reverse problems)))

(defun iconset (master directory)
  "The .iconset that iconutil makes a .icns from."
  (loop :for points :in '(16 32 128 256 512)
        :do (loop :for scale :in '(1 2)
                  :do (icons:write-png master
                                       (files:file-in directory
                                                      (format nil "icon_~dx~d~@[@~*2x~].png"
                                                              points points (= scale 2)))
                                       (* points scale)))))

(defun make-icns (manifest resources work)
  (let ((icon (manifest:value manifest :icon)))
    (when icon
      (let ((set (files:under work "AppIcon.iconset")))
        (files:delete-tree set)
        (iconset (icons:load-master (manifest:manifest-path manifest icon)) set)
        (files:run (list "iconutil" "--convert" "icns" "--output"
                         (files:file-in resources "AppIcon.icns") set)
                   :quiet t)
        (files:delete-tree set)
        t))))

(defun url-types (manifest)
  (let ((schemes (manifest:value manifest :url-schemes)))
    (when schemes
      `(("CFBundleURLTypes"
         (:array (:dict ("CFBundleURLName" ,(manifest:value manifest :id))
                        ("CFBundleURLSchemes" (:array ,@schemes)))))))))

(defun document-types (manifest)
  (let ((types (manifest:value manifest :file-types)))
    (when types
      `(("CFBundleDocumentTypes"
         (:array ,@(loop :for type :in types
                         :collect `(:dict ("CFBundleTypeName" ,(getf type :name))
                                          ("CFBundleTypeRole" "Editor")
                                          ("CFBundleTypeExtensions"
                                           (:array ,(getf type :extension)))))))))))

(defun info-plist (manifest executable minimum icon-p)
  (files:plist-xml
   `(:dict
     ("CFBundleDevelopmentRegion" "en")
     ("CFBundleExecutable" ,executable)
     ("CFBundleIdentifier" ,(manifest:value manifest :id))
     ("CFBundleInfoDictionaryVersion" "6.0")
     ("CFBundleName" ,(manifest:value manifest :name))
     ("CFBundleDisplayName" ,(manifest:value manifest :name))
     ("CFBundlePackageType" "APPL")
     ("CFBundleShortVersionString" ,(manifest:value manifest :version))
     ("CFBundleVersion" ,(princ-to-string (manifest:value manifest :build 1)))
     ,@(when icon-p '(("CFBundleIconFile" "AppIcon")))
     ("LSMinimumSystemVersion" ,minimum)
     ("NSHighResolutionCapable" t)
     ("NSPrincipalClass" "NSApplication")
     ,@(let ((category (manifest:platform-value manifest :macos :category)))
         (when category `(("LSApplicationCategoryType" ,category))))
     ,@(let ((copyright (manifest:value manifest :copyright)))
         (when copyright `(("NSHumanReadableCopyright" ,copyright))))
     ,@(url-types manifest)
     ,@(document-types manifest)
     ,@(manifest:platform-value manifest :macos :usage-descriptions)
     ,@(manifest:platform-value manifest :macos :info))))

(defun entitlements (manifest runtime)
  "What the hardened runtime allows the app. SBCL writes the code it compiles and loads into memory
it then runs, which needs allow-unsigned-executable-memory: with allow-jit alone macOS kills it. A
RUNTIME linked with a library that is not the system's (Homebrew's SBCL, with its libzstd) also
needs that library to be let in, or the app does not start even where the library is; such an app is
only ever signed ad hoc, to run on the Mac that built it."
  (files:plist-xml
   `(:dict
     ("com.apple.security.cs.allow-unsigned-executable-memory" t)
     ,@(unless (every #'system-library-p (libraries runtime))
         '(("com.apple.security.cs.disable-library-validation" t)))
     ,@(loop :for name :in (manifest:platform-value manifest :macos :entitlements)
             :collect (list name t)))))

(defun sign (path identity entitlements)
  (files:run (list "codesign" "--force" "--sign" identity
                   (and (string/= identity "-") "--timestamp")
                   "--options" "runtime"
                   (and entitlements "--entitlements") entitlements
                   path)))

(defun disk-image (manifest app work output identity)
  (let ((staging (files:under work "dmg"))
        (dmg (files:file-in output (format nil "~a-~a.dmg" (files:slug (manifest:value manifest :name))
                                           (manifest:value manifest :version)))))
    (files:delete-tree staging)
    (ensure-directories-exist staging)
    ;; ditto keeps the signature's attributes, as a copy of the files might not.
    (files:run (list "ditto" app (files:under staging (car (last (pathname-directory app)))))
               :quiet t)
    (files:run (list "ln" "-s" "/Applications" (files:file-in staging "Applications")) :quiet t)
    (files:run (list "hdiutil" "create" "-quiet" "-ov" "-format" "UDZO"
                     "-volname" (manifest:value manifest :name) "-srcfolder" staging dmg))
    (files:delete-tree staging)
    (unless (string= identity "-")
      (files:run (list "codesign" "--force" "--sign" identity "--timestamp" dmg)))
    dmg))

(defun build (manifest &key (dmg t))
  "Build MANIFEST's app for macOS, and return the .dmg, or the .app without DMG."
  (unless (uiop:os-macosx-p)
    (files:fail "A macOS app is built on a Mac."))
  (files:require-program "clang" "to compile the launcher (install Xcode's command line tools)")
  (let* ((name (manifest:value manifest :name))
         (identity (or (files:env "BOLT_SIGNING_IDENTITY") "-"))
         (sbcl (core:find-sbcl))
         (runtime (core:sbcl-runtime sbcl))
         (minimum (or (manifest:platform-value manifest :macos :minimum-system-version)
                      (minimum-version runtime)
                      "13.0"))
         (problems (runtime-problems runtime minimum))
         (output (files:output-directory manifest "macos"))
         (app (files:under output (format nil "~a.app" name)))
         (contents (files:under app "Contents"))
         (macos (files:under contents "MacOS"))
         (resources (files:under contents "Resources"))
         (executable (files:slug name)))
    (when problems
      (if (string= identity "-")
          (files:say "warning: this app will not run on every Mac.~{~%  ~a~}" problems)
          (files:fail "This app would not run on every Mac.~{~%  ~a~}" problems)))
    (when (string-equal executable "sbcl")
      (files:fail "An app cannot be called ~a: the runtime beside it is." name))
    (files:say "Building ~a ~a for macOS ~a" name (manifest:value manifest :version) minimum)
    (files:delete-tree app)
    (ensure-directories-exist macos)
    (ensure-directories-exist resources)
    (core:save-core manifest (files:file-in resources "app.core") :sbcl sbcl)
    (dolist (asset (files:copy-assets manifest resources))
      (when (member asset '("app.core" "AppIcon.icns") :test #'string-equal)
        (files:fail "An asset cannot be called ~a: the bundle has a file of that name." asset)))
    (let ((icon-p (make-icns manifest resources output))
          (heap (manifest:value manifest :heap)))
      (files:copy-file runtime (files:file-in macos "sbcl"))
      (files:run (list "chmod" "755" (files:file-in macos "sbcl")) :quiet t)
      (files:run (list* "clang" "-O2" "-Wall"
                        "-arch" (string-trim '(#\Space #\Newline)
                                             (or (files:capture (list "lipo" "-archs" runtime))
                                                 "arm64"))
                        (format nil "-mmacosx-version-min=~a" minimum)
                        "-o" (files:file-in macos executable)
                        (files:file-in (files:under (files:bolt-directory) "native" "macos")
                                       "launcher.c")
                        (when heap (list (format nil "-DBOLT_HEAP=\"~dMB\"" heap)))))
      (files:write-text (files:file-in contents "Info.plist")
                        (info-plist manifest executable minimum icon-p))
      (files:write-text (files:file-in contents "PkgInfo") "APPL????"))
    (let ((entitlements (files:write-text (files:file-in output "entitlements.plist")
                                          (entitlements manifest runtime))))
      (sign (files:file-in macos "sbcl") identity entitlements)
      (sign app identity entitlements))
    (files:run (list "codesign" "--verify" "--deep" "--strict" app))
    (cond (dmg
           (let ((image (disk-image manifest app output output identity))
                 (profile (files:env "BOLT_NOTARY_PROFILE")))
             (cond ((and profile (string/= identity "-"))
                    (files:run (list "xcrun" "notarytool" "submit" image
                                     "--keychain-profile" profile "--wait"))
                    (files:run (list "xcrun" "stapler" "staple" image))
                    (files:run (list "spctl" "--assess" "--type" "open" "--context"
                                     "context:primary-signature" image)))
                   ((string= identity "-")
                    (files:say "Signed ad hoc: it runs here. To give it to others, set ~
                                BOLT_SIGNING_IDENTITY and BOLT_NOTARY_PROFILE."))
                   (t
                    (files:say "Signed but not notarized: set BOLT_NOTARY_PROFILE, or Gatekeeper ~
                                stops it on other Macs.")))
             (files:say "Built ~a" (files:native image))
             image))
          (t
           (files:say "Built ~a" (files:native app))
           app))))
