(defpackage #:almighty-bolt/bundle/android
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files)
                    (#:icons #:almighty-bolt/bundle/icons)
                    (#:mobile #:almighty-bolt/bundle/mobile))
  (:export #:build
           #:write-project
           #:check-settings))

(in-package #:almighty-bolt/bundle/android)

;;; An Android app: a Gradle project written under build/bundle/android/project/, whose one module
;;; is the app (BoltKit's own activity, its icons, its files and its libraries) on top of BoltKit,
;;; then built as an .aab for Google Play and an .apk to install. Everything in that directory is
;;; written again on each build.

(defparameter *compile-sdk* 36)

(defparameter *minimum* 31 "The oldest Android that the shell is built for.")

;;; --- what the manifest says, as Android takes it ---

(defun application-id (manifest)
  (let ((id (manifest:platform-value manifest :android :application-id
                                     (manifest:value manifest :id))))
    (unless (every (lambda (segment)
                     (and (plusp (length segment))
                          (alpha-char-p (char segment 0))
                          (every (lambda (char) (or (alphanumericp char) (char= char #\_)))
                                 segment)))
                   (uiop:split-string id :separator "."))
      (files:fail "~a cannot be an Android application id, whose parts have only letters, digits ~
                   and underscores. Give another in :android (:application-id ...)." id))
    id))

(defun min-sdk (manifest)
  (let ((level (manifest:platform-value manifest :android :min-sdk *minimum*)))
    (when (< level *minimum*)
      (files:fail ":android :min-sdk is ~d or later, not ~d." *minimum* level))
    level))

(defun permission (name)
  (if (find #\. name)
      name
      (format nil "android.permission.~a" name)))

(defun check-settings (manifest)
  "Signal if MANIFEST says something Android cannot take."
  (application-id manifest)
  (min-sdk manifest))

;;; --- text ---

(defun kotlin-string (string)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop :for char :across string
          :do (when (member char '(#\\ #\" #\$))
                (write-char #\\ out))
              (write-char char out))
    (write-char #\" out)))

(defun resource-string (string)
  "STRING as the text of an Android string resource, which has escapes of its own on top of XML's."
  (files:xml-escape
   (with-output-to-string (out)
     (loop :for char :across string
           :for first := t :then nil
           :do (when (or (member char '(#\\ #\' #\"))
                         (and first (member char '(#\@ #\?))))
                 (write-char #\\ out))
               (write-char char out)))))

(defun properties-value (string)
  "STRING as a value in a .properties file."
  (with-output-to-string (out)
    (loop :for char :across string
          :do (when (char= char #\\)
                (write-char #\\ out))
              (write-char char out))))

;;; --- the project's files ---

(defun gradle-plugin-version ()
  "The version of the Android Gradle plugin that BoltKit is built with."
  (let* ((text (files:read-text (files:file-in (files:under (files:bolt-directory)
                                                            "native" "android")
                                               "build.gradle.kts")))
         (start (+ (or (search "version \"" text)
                       (files:fail "native/android/build.gradle.kts names no plugin version."))
                   (length "version \""))))
    (subseq text start (position #\" text :start start))))

(defun settings-gradle (manifest)
  (format nil "pluginManagement {
    repositories {
        google()
        mavenCentral()
        gradlePluginPortal()
    }
}
dependencyResolutionManagement {
    repositories {
        google()
        mavenCentral()
    }
}
rootProject.name = ~a
include(\":boltkit\", \":app\")
project(\":boltkit\").projectDir = file(~a)
"
          (kotlin-string (files:slug (manifest:value manifest :name)))
          (kotlin-string (string-right-trim
                          "/" (files:native (files:under (files:bolt-directory)
                                                         "native" "android" "boltkit"))))))

(defun root-gradle ()
  (let ((version (gradle-plugin-version)))
    (format nil "plugins {
    id(\"com.android.application\") version ~s apply false
    id(\"com.android.library\") version ~s apply false
}

// What is built stays beside the project, not in almighty-bolt's sources.
allprojects {
    layout.buildDirectory.set(rootDir.resolve(\"../gradle/${project.name}\"))
}
" version version)))

(defun ndk-version (ndk)
  "The version of the NDK in the directory NDK. Gradle strips the libraries, and keeps their
symbols, only when it is told the version of the one it is given."
  (let* ((file (files:file-in (files:directory-pathname (uiop:parse-native-namestring ndk))
                              "source.properties"))
         (line (and (probe-file file)
                    (find-if (lambda (line) (uiop:string-prefix-p "Pkg.Revision" line))
                             (uiop:split-string (files:read-text file)
                                                :separator '(#\Newline))))))
    (unless line
      (files:fail "ANDROID_NDK_HOME (~a) is not an NDK: it has no source.properties naming its ~
                   version." ndk))
    (string-trim '(#\Space #\= #\Return) (subseq line (length "Pkg.Revision")))))

(defun app-gradle (manifest ndk)
  (let ((id (application-id manifest)))
    (format nil "plugins {
    id(\"com.android.application\")
}

// The upload key, from the environment, so that no password is in a file. Without it the release
// is signed with the debug key, which installs and which no store takes.
val keystore: String? = System.getenv(\"BOLT_ANDROID_KEYSTORE\")?.ifEmpty { null }

android {
    namespace = ~a
    compileSdk = ~d
    ndkVersion = ~a
    ndkPath = ~a
    defaultConfig {
        applicationId = ~a
        minSdk = ~d
        targetSdk = ~d
        versionCode = ~d
        versionName = ~a
        ndk {
            abiFilters += \"arm64-v8a\"
        }
    }
    signingConfigs {
        if (keystore != null) {
            create(\"release\") {
                storeFile = file(keystore)
                storePassword = System.getenv(\"BOLT_ANDROID_KEYSTORE_PASSWORD\")
                keyAlias = System.getenv(\"BOLT_ANDROID_KEY_ALIAS\")
                keyPassword = System.getenv(\"BOLT_ANDROID_KEY_PASSWORD\")?.ifEmpty { null }
                    ?: System.getenv(\"BOLT_ANDROID_KEYSTORE_PASSWORD\")
            }
        }
    }
    buildTypes {
        release {
            isMinifyEnabled = true
            isShrinkResources = true
            proguardFiles(getDefaultProguardFile(\"proguard-android-optimize.txt\"))
            // The native symbols go in the bundle, for the store's crash reports.
            ndk {
                debugSymbolLevel = \"FULL\"
            }
            signingConfig = signingConfigs.getByName(if (keystore != null) \"release\" else \"debug\")
        }
    }
    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
    // There is no Java or Kotlin of the app's own to check.
    lint {
        checkReleaseBuilds = false
    }
}

dependencies {
    implementation(project(\":boltkit\"))
}
"
            (kotlin-string id) *compile-sdk* (kotlin-string (ndk-version ndk)) (kotlin-string ndk)
            (kotlin-string id)
            (min-sdk manifest)
            (manifest:platform-value manifest :android :target-sdk *compile-sdk*)
            (or (manifest:value manifest :build) 1)
            (kotlin-string (manifest:value manifest :version)))))

(defun android-manifest (manifest)
  (format nil "<?xml version=\"1.0\" encoding=\"utf-8\"?>
<manifest xmlns:android=\"http://schemas.android.com/apk/res/android\">
~{    <uses-permission android:name=\"~a\" />~%~}    <application
        android:label=\"@string/app_name\"
~:[~;        android:icon=\"@mipmap/ic_launcher\"~%        ~
android:roundIcon=\"@mipmap/ic_launcher\"~%~]        ~
android:enableOnBackInvokedCallback=\"true\"
        android:theme=\"@style/Full\">
        <activity
            android:name=\"com.almightylisp.bolt.BoltActivity\"
            android:exported=\"true\"
            android:windowSoftInputMode=\"adjustNothing\"
            android:configChanges=\"uiMode|fontScale|orientation|screenSize|screenLayout|~
smallestScreenSize|density|keyboard|keyboardHidden|navigation|locale|layoutDirection|colorMode\">
            <intent-filter>
                <action android:name=\"android.intent.action.MAIN\" />
                <category android:name=\"android.intent.category.LAUNCHER\" />
            </intent-filter>
        </activity>
~{        <activity
            android:name=\"com.almightylisp.bolt.BoltRedirectActivity\"
            android:exported=\"true\"
            android:theme=\"@android:style/Theme.NoDisplay\">
            <intent-filter>
                <action android:name=\"android.intent.action.VIEW\" />
                <category android:name=\"android.intent.category.DEFAULT\" />
                <category android:name=\"android.intent.category.BROWSABLE\" />
~{                <data android:scheme=\"~a\" />~%~}            </intent-filter>
        </activity>
~}    </application>
</manifest>
"
          (mapcar (lambda (name) (files:xml-escape (permission name)))
                  (manifest:platform-value manifest :android :permissions))
          (manifest:value manifest :icon)
          (let ((schemes (manifest:value manifest :url-schemes)))
            (and schemes (list (mapcar #'files:xml-escape schemes))))))

(defun values-xml (body)
  (format nil "<?xml version=\"1.0\" encoding=\"utf-8\"?>~%<resources>~%~a</resources>~%" body))

(defun styles (splash-color)
  (values-xml
   (format nil "    <style name=\"Full\" parent=\"android:Theme.DeviceDefault.DayNight\">
        <item name=\"android:windowActionBar\">false</item>
        <item name=\"android:windowNoTitle\">true</item>
~:[~;        <item name=\"android:windowSplashScreenBackground\">@color/ic_launcher_background</item>
~]    </style>
" splash-color)))

(defun write-icons (manifest res)
  "An adaptive icon, which the launcher cuts to its own shape: a design that fills its square is
drawn over the part that shows (72 of its 108), and one with clear around it inside the part that is
never cut (66)."
  (let* ((master (icons:load-master
                  (manifest:manifest-path manifest (manifest:value manifest :icon))))
         (opaque (icons:opaque-p master)))
    (loop :for (density size) :in '(("mdpi" 108) ("hdpi" 162) ("xhdpi" 216) ("xxhdpi" 324)
                                    ("xxxhdpi" 432))
          :do (icons:write-png master
                               (files:file-in (files:under res (format nil "mipmap-~a" density))
                                              "ic_launcher_foreground.png")
                               size
                               :content (round (* size (if opaque 72 66)) 108)
                               :trim (not opaque)))
    (files:write-text (files:file-in (files:under res "mipmap-anydpi-v26") "ic_launcher.xml")
                      "<?xml version=\"1.0\" encoding=\"utf-8\"?>
<adaptive-icon xmlns:android=\"http://schemas.android.com/apk/res/android\">
    <background android:drawable=\"@color/ic_launcher_background\" />
    <foreground android:drawable=\"@mipmap/ic_launcher_foreground\" />
</adaptive-icon>
")))

(defun write-project (manifest output ndk)
  "Write the Gradle project of MANIFEST's app under OUTPUT, for the libraries in OUTPUT's lib/ and
the NDK in the directory NDK. Returns the project's directory."
  (let* ((project (files:under output "project"))
         (main (files:under project "app" "src" "main"))
         (res (files:under main "res"))
         (values (files:under res "values"))
         (color (manifest:value manifest :icon-background)))
    (files:delete-tree (files:under project "app" "src"))
    (files:write-text (files:file-in project "settings.gradle.kts") (settings-gradle manifest))
    (files:write-text (files:file-in project "build.gradle.kts") (root-gradle))
    (files:write-text
     (files:file-in project "gradle.properties")
     (format nil "org.gradle.jvmargs=-Xmx2g~%android.useAndroidX=true~%bolt.jniLibs=~a~%"
             (properties-value
              (string-right-trim "/" (files:native (files:under output "lib" "jniLibs"))))))
    (files:write-text (files:file-in (files:under project "app") "build.gradle.kts")
                      (app-gradle manifest ndk))
    (files:write-text (files:file-in main "AndroidManifest.xml") (android-manifest manifest))
    (files:write-text (files:file-in values "strings.xml")
                      (values-xml (format nil "    <string name=\"app_name\">~a</string>~%"
                                          (resource-string (manifest:value manifest :name)))))
    (files:write-text (files:file-in values "styles.xml") (styles color))
    (files:write-text
     (files:file-in values "colors.xml")
     (values-xml (format nil "    <color name=\"ic_launcher_background\">~a</color>~%"
                         (progn (when color (icons:parse-background color))
                                (or color "#ffffff")))))
    (if (manifest:value manifest :icon)
        (write-icons manifest res)
        (files:say "warning: there is no :icon, so the app has Android's own."))
    ;; Where BoltKit looks for what to unpack for bolt:resource.
    (files:copy-assets manifest (files:under main "assets" "bolt-resources"))
    project))

;;; --- building ---

(defun signing-environment ()
  "The keystore of the environment by its whole path, as Gradle is run from the project."
  (let ((keystore (files:env "BOLT_ANDROID_KEYSTORE")))
    (when keystore
      (let ((found (probe-file (merge-pathnames (uiop:parse-native-namestring keystore)
                                                (uiop:getcwd)))))
        (unless found
          (files:fail "BOLT_ANDROID_KEYSTORE names ~a, which is not there." keystore))
        (dolist (variable '("BOLT_ANDROID_KEYSTORE_PASSWORD" "BOLT_ANDROID_KEY_ALIAS"))
          (unless (files:env variable)
            (files:fail "With BOLT_ANDROID_KEYSTORE, ~a is to be set too." variable)))
        (list (cons "BOLT_ANDROID_KEYSTORE" (files:native found)))))))

(defun build (manifest)
  "The app's .aab and .apk, signed with the upload key of the environment or else the debug key."
  (let ((output (files:output-directory manifest "android"))
        (slug (files:slug (manifest:value manifest :name))))
    ;; What is wrong with the settings is told before the long part.
    (application-id manifest)
    (min-sdk manifest)
    (mobile:toolchain "ECL" "the ecl of this machine")
    (mobile:toolchain "ECL_ANDROID" "an ECL built for Android")
    (mobile:toolchain "ANDROID_HOME" "the Android SDK")
    (mobile:toolchain "HARFBUZZ_SRC" "the sources of HarfBuzz")
    (mobile:toolchain "FREETYPE_SRC" "the sources of FreeType")
    (let* ((ndk (mobile:toolchain "ANDROID_NDK_HOME" "the Android NDK"))
           (gradle (or (files:env "GRADLE")
                       (files:require-program "gradle" "to package an Android app")))
           (signing (signing-environment))
           (source (files:under output "lisp-source"))
           (registry (mobile:write-lisp-system manifest :android source))
           (project (write-project manifest output ndk)))
      (mobile:build-library "android" '("lib") (files:under output "lib") registry)
      (files:run (list gradle "-p" (string-right-trim "/" (files:native project))
                       "--project-cache-dir" (files:under output "gradle-cache")
                       ":app:bundleRelease" ":app:assembleRelease")
                 :environment signing)
      (let ((built (files:under output "gradle" "app" "outputs"))
            (name (format nil "~a-~a~:[-debugsigned~;~]"
                          slug (manifest:value manifest :version) signing))
            (made '()))
        (loop :for (directory file as) :in `((("bundle" "release") "app-release.aab"
                                              ,(format nil "~a.aab" name))
                                             (("apk" "release") "app-release.apk"
                                              ,(format nil "~a.apk" name))
                                             (("mapping" "release") "mapping.txt"
                                              ,(format nil "~a-mapping.txt" name)))
              :for from := (files:file-in (apply #'files:under built directory) file)
              :for to := (files:file-in output as)
              :do (unless (probe-file from)
                    (files:fail "Gradle did not make ~a." (files:native from)))
                  (files:copy-file from to)
                  (push to made))
        (files:say "~{Built ~a~%~}" (mapcar #'files:native (nreverse made)))
        (unless signing
          (files:say "note: these are signed with the debug key, which no store takes. Set ~
                      BOLT_ANDROID_KEYSTORE and its password and alias for your own."))
        (files:say "note: ECL, which is in the app, is under the LGPL. See docs/bundling.md ~
                    before you distribute an app whose source you do not give out.")
        output))))
