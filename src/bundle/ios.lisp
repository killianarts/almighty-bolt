(defpackage #:almighty-bolt/bundle/ios
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files)
                    (#:icons #:almighty-bolt/bundle/icons)
                    (#:mobile #:almighty-bolt/bundle/mobile)
                    (#:xcode #:almighty-bolt/bundle/xcode))
  (:export #:build
           #:build-for-simulator
           #:write-project
           #:check-settings))

(in-package #:almighty-bolt/bundle/ios)

;;; An iOS app: an Xcode project written under build/bundle/ios/, linked with the app's library, then
;;; archived and, with a team to sign for, exported as an .ipa. Everything in that directory is
;;; written again on each build, and the project opens in Xcode as any other.

(defparameter *minimum* "15.0" "The oldest iOS that the shell and ECL are built for.")

;;; --- what the manifest says, as iOS takes it ---

(defun bundle-id (manifest)
  (let ((id (manifest:platform-value manifest :ios :bundle-id (manifest:value manifest :id))))
    (unless (every (lambda (char) (or (alphanumericp char) (find char ".-"))) id)
      (files:fail "~a cannot be an iOS bundle identifier, which has only letters, digits, hyphens ~
                   and dots. Give another in :ios (:bundle-id ...)." id))
    id))

(defun device-families (manifest)
  (loop :for device :in (manifest:platform-value manifest :ios :devices '("iphone" "ipad"))
        :collect (cond ((string-equal device "iphone") "1")
                       ((string-equal device "ipad") "2")
                       (t (files:fail ":ios :devices are \"iphone\" and \"ipad\", not ~s."
                                      device)))))

(defun version-parts (version)
  (loop :for part :in (uiop:split-string version :separator ".")
        :collect (parse-integer part)))

(defun minimum-version (manifest)
  (let ((version (manifest:platform-value manifest :ios :minimum-version *minimum*)))
    (when (< (first (version-parts version)) (first (version-parts *minimum*)))
      (files:fail ":ios :minimum-version is ~a or later, not ~a." *minimum* version))
    version))

(defun check-settings (manifest)
  "Signal if MANIFEST says something iOS cannot take."
  (bundle-id manifest)
  (device-families manifest)
  (minimum-version manifest))

(defun info-plist (manifest)
  (let ((schemes (manifest:value manifest :url-schemes))
        (name (manifest:value manifest :name)))
    (files:plist-xml
     `(:dict
       ("CFBundleDevelopmentRegion" "en")
       ("CFBundleExecutable" "$(EXECUTABLE_NAME)")
       ("CFBundleIdentifier" "$(PRODUCT_BUNDLE_IDENTIFIER)")
       ("CFBundleName" ,name)
       ("CFBundleDisplayName" ,name)
       ("CFBundlePackageType" "APPL")
       ("CFBundleShortVersionString" ,(manifest:value manifest :version))
       ("CFBundleVersion" ,(princ-to-string (or (manifest:value manifest :build) 1)))
       ("LSRequiresIPhoneOS" t)
       ("MinimumOSVersion" ,(minimum-version manifest))
       ("ITSAppUsesNonExemptEncryption"
        ,(if (manifest:platform-value manifest :ios :encryption) t :false))
       ("UILaunchScreen" (:dict))
       ("CADisableMinimumFrameDurationOnPhone" t)
       ("UISupportedInterfaceOrientations"
        (:array "UIInterfaceOrientationPortrait"
                "UIInterfaceOrientationLandscapeLeft"
                "UIInterfaceOrientationLandscapeRight"))
       ;; An iPad app that shares the screen has to take every orientation.
       ("UISupportedInterfaceOrientations~ipad"
        (:array "UIInterfaceOrientationPortrait"
                "UIInterfaceOrientationPortraitUpsideDown"
                "UIInterfaceOrientationLandscapeLeft"
                "UIInterfaceOrientationLandscapeRight"))
       ("UIApplicationSceneManifest"
        (:dict ("UIApplicationSupportsMultipleScenes" :false)
               ("UISceneConfigurations"
                (:dict ("UIWindowSceneSessionRoleApplication"
                        (:array (:dict ("UISceneConfigurationName" "Default")
                                       ("UISceneDelegateClassName" "SceneDelegate"))))))))
       ,@(when schemes
           `(("CFBundleURLTypes"
              (:array (:dict ("CFBundleURLName" ,(bundle-id manifest))
                             ("CFBundleURLSchemes" (:array ,@schemes)))))))
       ,@(manifest:platform-value manifest :ios :usage-descriptions)))))

(defun privacy-manifest ()
  "What an app built on ECL has to declare: it reads the dates and sizes of its own files (stat,
fstat, lstat), and of the files a person gives it. It tracks nothing and sends nothing."
  (files:plist-xml
   '(:dict
     ("NSPrivacyTracking" :false)
     ("NSPrivacyTrackingDomains" (:array))
     ("NSPrivacyCollectedDataTypes" (:array))
     ("NSPrivacyAccessedAPITypes"
      (:array
       (:dict ("NSPrivacyAccessedAPIType" "NSPrivacyAccessedAPICategoryFileTimestamp")
              ("NSPrivacyAccessedAPITypeReasons" (:array "C617.1" "3B52.1"))))))))

(defparameter *main*
  "// Written by almighty-bolt's bundler; written again on each build.
#import <UIKit/UIKit.h>

#import \"BoltView.h\"
#import \"bolt_mobile.h\"

@interface SceneDelegate : UIResponder <UIWindowSceneDelegate>
@property(nonatomic) UIWindow *window;
@end

@implementation SceneDelegate
- (void)scene:(UIScene *)scene
    willConnectToSession:(UISceneSession *)session
                 options:(UISceneConnectionOptions *)options {
  self.window = [[UIWindow alloc] initWithWindowScene:(UIWindowScene *)scene];
  self.window.rootViewController = [[BoltViewController alloc] initWithAppName:@\"\"];
  [self.window makeKeyAndVisible];
}
@end

@interface AppDelegate : UIResponder <UIApplicationDelegate>
@end

@implementation AppDelegate
@end

int main(int argc, char *argv[]) {
  @autoreleasepool {
    if (!bolt_runtime_init(argc, argv)) {
      NSLog(@\"The Lisp did not start\");
      return 1;
    }
    return UIApplicationMain(argc, argv, nil, NSStringFromClass([AppDelegate class]));
  }
}
")

;;; --- the project ---

(defun write-icons (manifest catalog)
  "An asset catalog at CATALOG with the app's icon, from which Xcode makes every size."
  (files:write-text (files:file-in catalog "Contents.json")
                    "{\"info\":{\"author\":\"xcode\",\"version\":1}}")
  (let ((set (files:under catalog "AppIcon.appiconset"))
        (icon (manifest:value manifest :icon)))
    (if icon
        (let ((master (icons:load-master (manifest:manifest-path manifest icon)))
              (background (icons:parse-background
                           (or (manifest:value manifest :icon-background) "#ffffff"))))
          (icons:write-png master (files:file-in set "icon-1024.png") 1024
                           ;; iOS rounds the icon itself, so a margin around the design goes.
                           :trim t :background background :alpha nil))
        (files:say "warning: there is no :icon, and the App Store takes no app without one."))
    (files:write-text
     (files:file-in set "Contents.json")
     (format nil "{\"images\":[{~:[~;\"filename\":\"icon-1024.png\",~]\"idiom\":\"universal\",~
                  \"platform\":\"ios\",\"size\":\"1024x1024\"}],~
                  \"info\":{\"author\":\"xcode\",\"version\":1}}"
             icon))))

(defun write-assets (manifest directory)
  "Copy the app's files into DIRECTORY, and return what the project is to copy into the app: each
of the top ones, a directory with a / after it."
  (files:delete-tree directory)
  (let ((top '()))
    (dolist (file (files:copy-assets manifest directory))
      (let* ((slash (position #\/ file))
             (entry (if slash (subseq file 0 (1+ slash)) file)))
        (pushnew entry top :test #'string=)))
    (sort top #'string<)))

(defun settings (manifest slug)
  (let ((bolt (files:bolt-directory)))
    (append
     `(("PRODUCT_NAME" ,slug)
       ("PRODUCT_BUNDLE_IDENTIFIER" ,(bundle-id manifest))
       ("INFOPLIST_FILE" "App/Info.plist")
       ("GENERATE_INFOPLIST_FILE" "NO")
       ("IPHONEOS_DEPLOYMENT_TARGET" ,(minimum-version manifest))
       ("TARGETED_DEVICE_FAMILY" ,(format nil "~{~a~^,~}" (device-families manifest)))
       ("ARCHS" "arm64")
       ("CLANG_ENABLE_OBJC_ARC" "YES")
       ("CLANG_ENABLE_MODULES" "YES")
       ("ASSETCATALOG_COMPILER_APPICON_NAME" "AppIcon")
       ("HEADER_SEARCH_PATHS"
        (,(files:native (files:under bolt "native" "ios" "BoltKit"))
         ,(files:native (files:under bolt "native" "include"))))
       ("BOLT_LIBRARY[sdk=iphonesimulator*]" "$(SRCROOT)/lib/simulator/libBoltKit.a")
       ("BOLT_LIBRARY[sdk=iphoneos*]" "$(SRCROOT)/lib/device/libBoltKit.a")
       ("OTHER_LDFLAGS"
        ("$(BOLT_LIBRARY)" "-lm"
         ,@(loop :for framework :in '("Foundation" "UIKit" "Metal" "QuartzCore" "CoreText"
                                      "CoreGraphics" "UniformTypeIdentifiers" "PhotosUI"
                                      "AuthenticationServices")
                 :append (list "-framework" framework))))
       ;; What an archive needs: the app installed, its symbols kept apart and stripped from it.
       ("INSTALL_PATH" "$(LOCAL_APPS_DIR)")
       ("SKIP_INSTALL" "NO")
       ("DEBUG_INFORMATION_FORMAT" "dwarf-with-dsym")
       ("STRIP_INSTALLED_PRODUCT" "YES")
       ("CODE_SIGN_STYLE" "Automatic"))
     (let ((team (team manifest)))
       (when team
         `(("DEVELOPMENT_TEAM" ,team)))))))

(defun team (manifest)
  (or (files:env "BOLT_IOS_TEAM_ID") (manifest:platform-value manifest :ios :team-id)))

(defun write-project (manifest output)
  "Write the Xcode project of MANIFEST's app under OUTPUT, for the libraries in OUTPUT's lib/.
Returns the project's path."
  (let* ((slug (files:slug (manifest:value manifest :name)))
         (app (files:under output "App"))
         (project (files:under output (format nil "~a.xcodeproj" slug)))
         (privacy (manifest:platform-value manifest :ios :privacy-manifest)))
    (files:write-text (files:file-in app "main.m") *main*)
    (files:write-text (files:file-in app "Info.plist") (info-plist manifest))
    (if privacy
        (files:copy-file (manifest:manifest-path manifest privacy)
                         (files:file-in app "PrivacyInfo.xcprivacy"))
        (files:write-text (files:file-in app "PrivacyInfo.xcprivacy") (privacy-manifest)))
    (write-icons manifest (files:under app "Assets.xcassets"))
    (let ((assets (write-assets manifest (files:under output "Resources"))))
      (files:write-text
       (files:file-in project "project.pbxproj")
       (xcode:project-file
        :name slug
        :sources '("App/main.m")
        :resources (append '("App/Assets.xcassets" "App/PrivacyInfo.xcprivacy")
                           (mapcar (lambda (asset) (format nil "Resources/~a" asset)) assets))
        :settings (settings manifest slug))))
    (files:write-text (files:file-in (files:under project "xcshareddata" "xcschemes")
                                     (format nil "~a.xcscheme" slug))
                      (xcode:scheme-file :name slug))
    project))

(defun prepare (manifest target)
  "Write the app's library for TARGET (\"device\" or \"simulator\") and its project. Returns the
output directory, the app's name as a file, and the project."
  (unless (uiop:os-macosx-p)
    (files:fail "An iOS app is built on a Mac, with Xcode."))
  (let ((output (files:output-directory manifest "ios"))
        (slug (files:slug (manifest:value manifest :name)))
        (variable (if (string= target "device") "ECL_IOS" "ECL_IOS_SIM")))
    ;; The settings, so that a mistake in them is told before the long part.
    (settings manifest slug)
    (info-plist manifest)
    (mobile:toolchain "ECL" "the ecl of this Mac")
    (mobile:toolchain variable (format nil "an ECL built for the iOS ~a"
                                       (if (string= target "device") "devices" "Simulator")))
    (when (manifest:value manifest :file-types)
      (files:say "warning: :file-types are not declared on iOS, where an opened file does not yet ~
                  reach the app."))
    (let* ((source (files:under output "lisp-source"))
           (registry (mobile:write-lisp-system manifest :ios source)))
      (mobile:build-library "ios" (list "lib" target) (files:under output "lib" target) registry))
    (values output slug (write-project manifest output))))

(defun xcodebuild (project slug output &rest arguments)
  (files:run (list* "xcodebuild" "-project" (string-right-trim "/" (files:native project))
                    "-scheme" slug "-configuration" "Release"
                    "-derivedDataPath" (files:under output "derived")
                    "-quiet"
                    arguments)
             :environment (and (not (files:env "DEVELOPER_DIR"))
                               (probe-file "/Applications/Xcode.app/")
                               '(("DEVELOPER_DIR"
                                  . "/Applications/Xcode.app/Contents/Developer")))))

(defun export-options (manifest)
  (files:plist-xml
   `(:dict
     ("method" ,(or (files:env "BOLT_IOS_EXPORT_METHOD") "app-store-connect"))
     ("teamID" ,(team manifest))
     ("signingStyle" "automatic")
     ("uploadSymbols" t))))

(defun account-arguments ()
  "What lets xcodebuild change the developer account: register the identifier and make profiles,
with the person signed into Xcode or, on a machine with nobody, an App Store Connect API key."
  (let ((key (files:env "BOLT_IOS_KEY")))
    (cond (key
           (let ((found (probe-file (merge-pathnames (uiop:parse-native-namestring key)
                                                     (uiop:getcwd))))
                 (id (files:env "BOLT_IOS_KEY_ID"))
                 (issuer (files:env "BOLT_IOS_ISSUER_ID")))
             (unless (and found id issuer)
               (files:fail "BOLT_IOS_KEY names an App Store Connect API key (a .p8 file), and ~
                            BOLT_IOS_KEY_ID and BOLT_IOS_ISSUER_ID go with it."))
             (list "-allowProvisioningUpdates"
                   "-authenticationKeyPath" (files:native found)
                   "-authenticationKeyID" id
                   "-authenticationKeyIssuerID" issuer)))
          ((files:env "BOLT_IOS_UPDATE_PROVISIONING")
           (list "-allowProvisioningUpdates")))))

(defun build (manifest)
  "An archive of the app for devices, and with a team to sign for, its .ipa."
  (multiple-value-bind (output slug project) (prepare manifest "device")
    (let ((archive (files:under output (format nil "~a.xcarchive" slug)))
          (team (team manifest))
          (account (account-arguments)))
      (files:delete-tree archive)
      (apply #'xcodebuild project slug output
             "archive" "-destination" "generic/platform=iOS"
             "-archivePath" (string-right-trim "/" (files:native archive))
             (if team
                 account
                 (list "CODE_SIGNING_ALLOWED=NO")))
      (files:say "Archived ~a, with its symbols in dSYMs/." (files:native archive))
      (if team
          (let ((options (files:file-in output "ExportOptions.plist"))
                (export (files:under output "export")))
            (files:write-text options (export-options manifest))
            (files:delete-tree export)
            (files:run (list* "xcodebuild" "-exportArchive"
                              "-archivePath" (string-right-trim "/" (files:native archive))
                              "-exportOptionsPlist" options
                              "-exportPath" (string-right-trim "/" (files:native export))
                              account))
            (files:say "Exported the .ipa to ~a" (files:native export)))
          (files:say "No .ipa: there is no team to sign for (:ios :team-id, or BOLT_IOS_TEAM_ID). ~
                      The archive is not signed."))
      (files:say "note: ECL, which is in the app, is under the LGPL. See docs/bundling.md before ~
                  you distribute an app whose source you do not give out.")
      archive)))

(defun build-for-simulator (manifest)
  "The app as it ships, stripped, built for the iOS Simulator."
  (multiple-value-bind (output slug project) (prepare manifest "simulator")
    (let ((root (files:under output "simulator")))
      (files:delete-tree root)
      (xcodebuild project slug output
                  "install" "-destination" "generic/platform=iOS Simulator"
                  (format nil "DSTROOT=~a" (string-right-trim "/" (files:native root))))
      (let ((app (files:under root "Applications" (format nil "~a.app" slug))))
        (unless (probe-file app)
          (files:fail "~a was not built." (files:native app)))
        (files:say "Built ~a~%To run it:  xcrun simctl install booted ~a~%~
                    ~12txcrun simctl launch booted ~a"
                   (files:native app) (files:native app) (bundle-id manifest))
        app))))
