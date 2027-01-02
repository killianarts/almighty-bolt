(defpackage #:almighty-bolt/bundle/linux
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files)
                    (#:core #:almighty-bolt/bundle/core)
                    (#:icons #:almighty-bolt/bundle/icons))
  (:export #:build
           #:generate
           #:json
           #:desktop-entry
           #:metainfo
           #:bundle-file))

(in-package #:almighty-bolt/bundle/linux)

;;; A Flatpak: what flatpak-builder needs, written to build/bundle/linux/flatpak/, and built when
;;; flatpak-builder is there.
;;;
;;;   <id>.json              the manifest
;;;   source/                what it builds from: the app's systems and all they depend on, the
;;;                          desktop entry, AppStream data, icons, resources and build.sh
;;;
;;; SBCL is built inside the SDK, so that it and the libraries it loads are the runtime's. That takes
;;; a Lisp to start from: BOLT_SBCL_BOOTSTRAP names a binary distribution of SBCL for the machine
;;; that builds (sbcl-X.Y.Z-x86-64-linux-binary.tar.bz2, from sbcl.org). The source is the archive
;;; BOLT_SBCL_SOURCE names, or else SBCL's repository at the version SBCL-TO-BUILD picks.
;;;
;;; The installed app is /app/lib/<id>/sbcl (the runtime), /app/share/<id>/app.core and its
;;; resources, and /app/bin/<id>, which starts the one with the other.

(defparameter *runtime-version* "25.08")

(defparameter *icon-sizes* '(16 24 32 48 64 128 256 512))

;;; --- JSON ---

(defun json-string (string stream)
  (write-char #\" stream)
  (loop :for char :across string
        :do (cond ((find char "\"\\") (write-char #\\ stream) (write-char char stream))
                  ((< (char-code char) 32) (format stream "\\u~4,'0x" (char-code char)))
                  (t (write-char char stream))))
  (write-char #\" stream))

(defun json (value &optional (stream nil) (indent 0))
  "VALUE as JSON: a string, a number, T, :FALSE, (:object (key value) ...) or (:array value ...)."
  (if (null stream)
      (with-output-to-string (out)
        (json value out)
        (terpri out))
      (flet ((items (open items close write-item)
               (write-char open stream)
               (loop :for (item . more) :on items
                     :do (format stream "~%~v@t" (+ indent 2))
                         (funcall write-item item)
                         (when more (write-char #\, stream)))
               (format stream "~%~v@t~c" indent close)))
        (cond ((stringp value) (json-string value stream))
              ((integerp value) (format stream "~d" value))
              ((eq value t) (write-string "true" stream))
              ((eq value :false) (write-string "false" stream))
              ((eq (first value) :object)
               (items #\{ (rest value) #\}
                      (lambda (pair)
                        (json-string (first pair) stream)
                        (write-string ": " stream)
                        (json (second pair) stream (+ indent 2)))))
              ((eq (first value) :array)
               (items #\[ (rest value) #\]
                      (lambda (item) (json item stream (+ indent 2)))))))))

;;; --- what the desktop reads ---

(defun one-line (string)
  (substitute #\Space #\Newline string))

(defun summary (manifest)
  (or (manifest:platform-value manifest :linux :summary)
      (manifest:value manifest :description)
      (manifest:value manifest :name)))

(defun desktop-entry (manifest)
  (let ((id (manifest:value manifest :id))
        (mimes (append (loop :for type :in (manifest:value manifest :file-types)
                             :when (getf type :mime) :collect (getf type :mime))
                       (loop :for scheme :in (manifest:value manifest :url-schemes)
                             :collect (format nil "x-scheme-handler/~a" scheme)))))
    (format nil "[Desktop Entry]~%Type=Application~%Name=~a~%Comment=~a~%Exec=~a~%Icon=~a~%~
                 Terminal=false~%StartupWMClass=~a~%Categories=~{~a;~}~%~@[MimeType=~{~a;~}~%~]"
            (one-line (manifest:value manifest :name))
            (one-line (summary manifest))
            id id id
            (or (manifest:platform-value manifest :linux :categories) '("Utility"))
            mimes)))

(defun today ()
  (multiple-value-bind (second minute hour day month year) (decode-universal-time (get-universal-time) 0)
    (declare (ignore second minute hour))
    (format nil "~4,'0d-~2,'0d-~2,'0d" year month day)))

(defun metainfo (manifest &key (date (today)))
  "The AppStream data that software centers show the app by."
  (flet ((text (string)
           (files:xml-escape (one-line string))))
    (let ((id (manifest:value manifest :id))
          (developer (or (manifest:platform-value manifest :linux :developer-name)
                         (manifest:value manifest :publisher)))
          (homepage (manifest:platform-value manifest :linux :homepage))
          (license (manifest:platform-value manifest :linux :project-license)))
      (with-output-to-string (out)
        (format out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%~
                     <component type=\"desktop-application\">~%")
        (format out "  <id>~a</id>~%" (text id))
        (format out "  <metadata_license>~a</metadata_license>~%"
                (text (or (manifest:platform-value manifest :linux :metadata-license) "CC0-1.0")))
        (when license
          (format out "  <project_license>~a</project_license>~%" (text license)))
        (format out "  <name>~a</name>~%" (text (manifest:value manifest :name)))
        (format out "  <summary>~a</summary>~%" (text (summary manifest)))
        (format out "  <description>~%    <p>~a</p>~%  </description>~%"
                (text (or (manifest:value manifest :description) (summary manifest))))
        (format out "  <launchable type=\"desktop-id\">~a.desktop</launchable>~%" (text id))
        (when developer
          (format out "  <developer id=\"~a\">~%    <name>~a</name>~%  </developer>~%"
                  (text (subseq id 0 (position #\. id :from-end t)))
                  (text developer)))
        (when homepage
          (format out "  <url type=\"homepage\">~a</url>~%" (text homepage)))
        (format out "  <content_rating type=\"oars-1.1\"/>~%")
        (format out "  <releases>~%    <release version=\"~a\" date=\"~a\"/>~%  </releases>~%"
                (text (manifest:value manifest :version)) date)
        (format out "</component>~%")))))

;;; --- the build inside the SDK ---

(defun launcher (manifest)
  (let ((id (manifest:value manifest :id))
        (heap (manifest:value manifest :heap)))
    (format nil "#!/bin/sh~%exec /app/lib/~a/sbcl --core /app/share/~a/app.core~@[ ~
                 --dynamic-space-size ~dMB~] --noinform --end-runtime-options \"$@\"~%"
            id id heap)))

(defun save-script (manifest)
  (with-standard-io-syntax
    (let ((*print-readably* nil)
          (*package* (find-package :cl-user)))
      (format nil "(require :asdf)~%~
                   (asdf:initialize-source-registry~%~
                   \ (list :source-registry~%~
                   \       (list :tree (merge-pathnames \"lisp/\" (uiop:getcwd)))~%~
                   \       :ignore-inherited-configuration))~%~
                   (asdf:load-system \"almighty-bolt/release\")~%~
                   (asdf:load-system ~s)~%~
                   (funcall (intern \"SAVE-RELEASE\" \"ALMIGHTY-BOLT/RELEASE/RELEASE\")~%~
                   ~{ ~s~})~%"
              (manifest:value manifest :system)
              (list (format nil "/app/share/~a/app.core" (manifest:value manifest :id))
                    :entry (manifest:value manifest :entry)
                    :name (manifest:value manifest :name)
                    :id (manifest:value manifest :id)
                    :version (manifest:value manifest :version)
                    :width (getf (manifest:value manifest :window) :width 800)
                    :height (getf (manifest:value manifest :window) :height 600))))))

(defun build-script (manifest version)
  (let ((id (manifest:value manifest :id)))
    (format nil "#!/bin/sh
# Run by flatpak-builder, in the SDK, with no network.
set -eu
here=$(pwd)
find lisp -name '*.asd.staged' -exec sh -c 'mv \"$1\" \"${1%.staged}\"' _ {} \\;
cd \"$here/sbcl\"
[ -f version.lisp-expr ] || echo '\"~a\"' > version.lisp-expr
sh make.sh --prefix=\"$here/sbcl-installed\" --with-sb-core-compression \\
  --xc-host=\"$here/bootstrap/run-sbcl.sh --no-sysinit --no-userinit\"
INSTALL_ROOT=\"$here/sbcl-installed\" sh install.sh
cd \"$here\"
mkdir -p /app/share/~a
cp -R resources/. /app/share/~a/
SBCL_HOME=\"$here/sbcl-installed/lib/sbcl\" \"$here/sbcl-installed/bin/sbcl\" \\
  --no-sysinit --no-userinit --non-interactive --load save-core.lisp
install -Dm755 \"$here/sbcl-installed/bin/sbcl\" /app/lib/~a/sbcl
install -Dm755 launcher /app/bin/~a
install -Dm644 ~a.desktop /app/share/applications/~a.desktop
install -Dm644 ~a.metainfo.xml /app/share/metainfo/~a.metainfo.xml
for icon in icons/*.png; do
  [ -f \"$icon\" ] || continue
  size=$(basename \"$icon\" .png)
  install -Dm644 \"$icon\" \"/app/share/icons/hicolor/${size}x${size}/apps/~a.png\"
done
"
            version id id id id id id id id id)))

(defun sbcl-sources (bootstrap source version)
  (list (list :object '("type" "archive") (list "path" (files:native bootstrap))
              '("dest" "bootstrap"))
        (if source
            (list :object '("type" "archive") (list "path" (files:native source)) '("dest" "sbcl"))
            (list :object '("type" "git") '("url" "https://github.com/sbcl/sbcl.git")
                  (list "tag" (format nil "sbcl-~a" version)) '("dest" "sbcl")))))

(defun flatpak-manifest (manifest sources)
  (let ((id (manifest:value manifest :id)))
    `(:object
      ("app-id" ,id)
      ("runtime" "org.freedesktop.Platform")
      ("runtime-version" ,(or (manifest:platform-value manifest :linux :runtime-version)
                              *runtime-version*))
      ("sdk" "org.freedesktop.Sdk")
      ("command" ,id)
      ;; The network only if the app asks; files are reached through the portals' dialogs.
      ("finish-args" (:array "--socket=wayland" "--device=dri"
                             ,@(manifest:platform-value manifest :linux :finish-args)))
      ;; A Lisp core is not a program that strip knows.
      ("build-options" (:object ("strip" :false) ("no-debuginfo" t)))
      ("modules"
       (:array
        ;; Window frames under Wayland, which the freedesktop runtime does not carry.
        (:object ("name" "libdecor")
                 ("buildsystem" "meson")
                 ("config-opts" (:array "-Ddemo=false"))
                 ("sources"
                  (:array (:object ("type" "git")
                                   ("url" "https://gitlab.freedesktop.org/libdecor/libdecor.git")
                                   ("tag" "0.2.3")))))
        (:object ("name" "app")
                 ("buildsystem" "simple")
                 ("build-commands" (:array "sh build.sh"))
                 ("sources" (:array (:object ("type" "dir") ("path" "source"))
                                    ,@sources))))))))

;;; --- generating ---

(defun release-number (string)
  "The \"X.Y.Z\" at the start of STRING, which is how SBCL tags its releases: a distribution's SBCL
calls itself 2.6.0.debian, and one built from a checkout 2.6.0.12-abc."
  (let ((parts (uiop:split-string (subseq string 0 (position-if-not
                                                   (lambda (char) (or (digit-char-p char)
                                                                      (char= char #\.)))
                                                   string))
                                  :separator ".")))
    (format nil "~{~a~^.~}" (subseq parts 0 (min 3 (length parts))))))

(defun sbcl-to-build (bootstrap)
  "The version of SBCL to build in the SDK: the one running this, or the one of the binary
distribution BOOTSTRAP if that is newer. The distribution only has to be able to build it, and the
newest there is for a machine can be years old (1.4.2 for ARM64)."
  (let* ((running (release-number (lisp-implementation-version)))
         (name (and bootstrap (file-namestring bootstrap)))
         (start (and name (search "sbcl-" name)))
         (given (and start (release-number (subseq name (+ start 5))))))
    (if (and given (uiop:version< running given))
        given
        running)))

(defun stage-systems (manifest to)
  "Copy the source of the app's systems and of all they depend on into the directory TO."
  (loop :for (directory . systems) :in (core:dependency-directories
                                        (list (manifest:value manifest :system)
                                              "almighty-bolt/release"))
        :for n :from 0
        :do (files:copy-directory
             directory
             (files:under to (format nil "~d-~a" n (files:slug (asdf:primary-system-name
                                                                (first systems)))))
             :exclude '(".git" ".claude" "build" "vendored" "node_modules")))
  ;; The copies are under build/, where the app's own ASDF may well look: it is not to find a
  ;; second definition of a system there. build.sh gives them their names back.
  (dolist (file (directory (merge-pathnames "**/*.asd" (files:directory-pathname to))))
    (rename-file file (format nil "~a.asd.staged" (pathname-name file)))))

(defun generate (manifest output &key bootstrap source)
  "Write what flatpak-builder needs for MANIFEST's app into the directory OUTPUT, and return the
manifest's pathname. BOOTSTRAP and SOURCE are SBCL's binary distribution and source archive."
  (let* ((id (manifest:value manifest :id))
         (version (sbcl-to-build bootstrap))
         (tree (files:under output "source"))
         (icon (manifest:value manifest :icon)))
    (files:delete-tree tree)
    (ensure-directories-exist tree)
    (stage-systems manifest (files:under tree "lisp"))
    (let ((resources (files:under tree "resources")))
      (ensure-directories-exist resources)
      (when (member "app.core" (files:copy-assets manifest resources) :test #'string=)
        (files:fail "An asset cannot be called app.core: the app has a file of that name.")))
    (when icon
      (let ((master (icons:load-master (manifest:manifest-path manifest icon))))
        (dolist (size *icon-sizes*)
          (icons:write-png master (files:file-in (files:under tree "icons")
                                                 (format nil "~d.png" size))
                           size))))
    (files:write-text (files:file-in tree (format nil "~a.desktop" id)) (desktop-entry manifest))
    (files:write-text (files:file-in tree (format nil "~a.metainfo.xml" id)) (metainfo manifest))
    (files:write-text (files:file-in tree "launcher") (launcher manifest))
    (files:write-text (files:file-in tree "save-core.lisp") (save-script manifest))
    (files:write-text (files:file-in tree "build.sh") (build-script manifest version))
    (files:write-text (files:file-in output (format nil "~a.json" id))
                      (json (flatpak-manifest
                             manifest
                             (and bootstrap (sbcl-sources bootstrap source version)))))))

(defun given-file (variable)
  (let ((name (files:env variable)))
    (and name
         (or (probe-file (uiop:parse-native-namestring name))
             (files:fail "~a names ~a, which is not there." variable name)))))

(defun bundle-file (manifest)
  "Where BUILD puts the .flatpak of MANIFEST's app."
  (files:file-in (files:under (files:output-directory manifest "linux") "flatpak")
                 (format nil "~a-~a.flatpak" (manifest:value manifest :id)
                         (manifest:value manifest :version))))

(defun build (manifest)
  "Write the Flatpak of MANIFEST's app, and build it into a .flatpak if flatpak-builder is here."
  (let* ((id (manifest:value manifest :id))
         (output (files:under (files:output-directory manifest "linux") "flatpak"))
         (bootstrap (given-file "BOLT_SBCL_BOOTSTRAP"))
         (json (generate manifest output
                         :bootstrap bootstrap :source (given-file "BOLT_SBCL_SOURCE")))
         (builder (files:find-program "flatpak-builder")))
    (files:say "Wrote ~a" (files:native json))
    (cond ((not bootstrap)
           (files:say "To build it, set BOLT_SBCL_BOOTSTRAP to a binary distribution of SBCL ~
                       (sbcl-X.Y.Z-<machine>-linux-binary.tar.bz2, from sbcl.org) and run this ~
                       again.")
           json)
          ((not builder)
           (files:say "flatpak-builder is not on the PATH. On Linux:~%  flatpak-builder ~
                       --user --install-deps-from=flathub --install --force-clean build-dir ~a.json" id)
           json)
          (t
           (let ((bundle (bundle-file manifest)))
             (files:run (list builder "--user" "--install-deps-from=flathub" "--force-clean"
                              "--repo=repo" "build-dir" json)
                        :directory output)
             (files:run (list "flatpak" "build-bundle" "repo" bundle id) :directory output)
             (files:say "Built ~a" (files:native bundle))
             bundle)))))
