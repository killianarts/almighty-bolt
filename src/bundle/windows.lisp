(defpackage #:almighty-bolt/bundle/windows
  (:use #:cl)
  (:local-nicknames (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files)
                    (#:core #:almighty-bolt/bundle/core)
                    (#:icons #:almighty-bolt/bundle/icons)
                    (#:pe #:almighty-bolt/bundle/pe))
  (:export #:build
           #:program
           #:installer-script
           #:package-manifest
           #:sdk-tool
           #:inno-setup))

(in-package #:almighty-bolt/bundle/windows)

;;; A directory that runs, and what installs it:
;;;
;;;   Name/Name.exe      SBCL's runtime, rewritten: no console, the app's icon, version and
;;;                      manifest, and told to load bolt.core from beside itself
;;;   Name/bolt.core     the app
;;;   Name/resources/    its files
;;;
;;; in Name-1.0-windows-x64.zip, with an Inno Setup script (run if Inno Setup is installed) and the
;;; layout of an MSIX package (packed if the Windows SDK is).
;;;
;;; BOLT_SIGNING_IDENTITY is the thumbprint of a code signing certificate in the store, for signtool;
;;; BOLT_SIGN_COMMAND is instead a program that is given the file to sign (Azure Trusted Signing's
;;; tool, say).

;; The runtime looks for its core in $SBCL_HOME, then in ../lib/sbcl from where it is, then in the
;; current directory. An app's looks for bolt.core beside itself and nowhere a user can plant one:
;; "<no.core>" is a name no file on Windows can have.
(defparameter *runtime-strings*
  '(("SBCL_HOME" "BOLT_HOME")
    ("/sbcl.core" "/bolt.core")
    ("sbcl.core" "<no.core>")
    ("../lib/sbcl" ".")))

(defconstant +icon+ 3)
(defconstant +icon-group+ 14)
(defconstant +version+ 16)
(defconstant +manifest+ 24)
(defconstant +english+ #x409)

(defun octets (&rest parts)
  (apply #'concatenate '(vector (unsigned-byte 8)) parts))

(defun word (value)
  (list (ldb (byte 8 0) value) (ldb (byte 8 8) value)))

(defun double-word (value)
  (append (word (ldb (byte 16 0) value)) (word (ldb (byte 16 16) value))))

(defun wide (string)
  "STRING in UTF-16, with its ending zero."
  (let ((out '()))
    (loop :for char :across string
          :for code := (char-code char)
          :do (if (< code #x10000)
                  (push (word code) out)
                  (let ((rest (- code #x10000)))
                    (push (word (+ #xd800 (ash rest -10))) out)
                    (push (word (+ #xdc00 (ldb (byte 10 0) rest))) out))))
    (apply #'octets (append (nreverse out) (list '(0 0))))))

;;; --- the icon ---

(defun icon-resources (master &optional (sizes '(16 20 24 32 40 48 64 256)))
  (let ((images (loop :for size :in sizes :collect (icons:png size (icons:render master size)))))
    (cons (list +icon-group+ 1 +english+
                (apply #'octets
                       (word 0) (word 1) (word (length sizes))
                       (loop :for size :in sizes
                             :for data :in images
                             :for id :from 1
                             :collect (append (list (mod size 256) (mod size 256) 0 0)
                                              (word 1) (word 32)
                                              (double-word (length data)) (word id)))))
          (loop :for data :in images
                :for id :from 1
                :collect (list +icon+ id +english+ data)))))

;;; --- the version ---

(defun padded (bytes)
  (octets bytes (make-list (mod (- (length bytes)) 4) :initial-element 0)))

(defun block-of (key value value-length type &rest children)
  "One block of a VERSIONINFO: its lengths, its name, its value, and the blocks inside it."
  (let* ((head (padded (octets (make-list 6 :initial-element 0) (wide key))))
         (body (if children
                   (apply #'octets (padded value)
                          (loop :for (child . more) :on children
                                :collect (if more (padded child) child)))
                   value))
         (all (octets head body)))
    (replace all (octets (word (length all)) (word value-length) (word type)))
    all))

(defun string-block (key value)
  (block-of key (wide value) (1+ (length value)) 1))

(defun version-numbers (manifest)
  "The version and the build as four numbers of sixteen bits."
  (let ((parts (mapcar #'parse-integer
                       (uiop:split-string (manifest:value manifest :version) :separator "."))))
    (loop :for i :below 4
          :collect (min 65535 (if (= i 3)
                                  (manifest:value manifest :build 0)
                                  (or (nth i parts) 0))))))

(defun version-resource (manifest file-name)
  (destructuring-bind (major minor patch build) (version-numbers manifest)
    (let* ((name (manifest:value manifest :name))
           (version (format nil "~d.~d.~d.~d" major minor patch build))
           (fixed (apply #'octets
                         (mapcar #'double-word
                                 (list #xfeef04bd #x00010000
                                       (+ (ash major 16) minor) (+ (ash patch 16) build)
                                       (+ (ash major 16) minor) (+ (ash patch 16) build)
                                       #x3f 0 #x00040004 1 0 0 0)))))
      (list +version+ 1 +english+
            (block-of
             "VS_VERSION_INFO" fixed (length fixed) 0
             (block-of "StringFileInfo" (octets) 0 1
                       (apply #'block-of "040904B0" (octets) 0 1
                              (loop :for (key value)
                                      :in (list (list "CompanyName" (publisher manifest))
                                                (list "FileDescription" name)
                                                (list "FileVersion" version)
                                                (list "InternalName" file-name)
                                                (list "LegalCopyright"
                                                      (manifest:value manifest :copyright ""))
                                                (list "OriginalFilename" file-name)
                                                (list "ProductName" name)
                                                (list "ProductVersion"
                                                      (manifest:value manifest :version)))
                                    :collect (string-block key value))))
             (block-of "VarFileInfo" (octets) 0 1
                       (block-of "Translation" (octets (word +english+) (word 1200)) 4 0)))))))

(defun publisher (manifest)
  (or (manifest:platform-value manifest :windows :publisher)
      (manifest:value manifest :publisher)
      (manifest:value manifest :name)))

;;; --- the application manifest ---

(defun application-manifest ()
  "What Windows is told about the program: it runs as the user, draws at each screen's own scale,
and its narrow strings are UTF-8."
  (list +manifest+ 1 +english+
        (sb-ext:string-to-octets
         "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>
<assembly xmlns=\"urn:schemas-microsoft-com:asm.v1\" manifestVersion=\"1.0\">
  <trustInfo xmlns=\"urn:schemas-microsoft-com:asm.v3\">
    <security>
      <requestedPrivileges>
        <requestedExecutionLevel level=\"asInvoker\" uiAccess=\"false\"/>
      </requestedPrivileges>
    </security>
  </trustInfo>
  <compatibility xmlns=\"urn:schemas-microsoft-com:compatibility.v1\">
    <application>
      <supportedOS Id=\"{8e0f7a12-bfb3-4fe8-b9a5-48fd50a15a9a}\"/>
    </application>
  </compatibility>
  <application xmlns=\"urn:schemas-microsoft-com:asm.v3\">
    <windowsSettings>
      <dpiAware xmlns=\"http://schemas.microsoft.com/SMI/2005/WindowsSettings\">true</dpiAware>
      <dpiAwareness xmlns=\"http://schemas.microsoft.com/SMI/2016/WindowsSettings\">PerMonitorV2</dpiAwareness>
      <longPathAware xmlns=\"http://schemas.microsoft.com/SMI/2016/WindowsSettings\">true</longPathAware>
      <activeCodePage xmlns=\"http://schemas.microsoft.com/SMI/2019/WindowsSettings\">UTF-8</activeCodePage>
    </windowsSettings>
  </application>
  <dependency>
    <dependentAssembly>
      <assemblyIdentity type=\"win32\" name=\"Microsoft.Windows.Common-Controls\" version=\"6.0.0.0\"
                        processorArchitecture=\"*\" publicKeyToken=\"6595b64144ccf1df\" language=\"*\"/>
    </dependentAssembly>
  </dependency>
</assembly>
"
         :external-format :utf-8)))

(defun program (manifest runtime file-name)
  "The bytes of the app's own .exe, FILE-NAME, made from the SBCL runtime's bytes."
  (let ((icon (manifest:value manifest :icon)))
    (pe:rewrite runtime
                :strings *runtime-strings*
                :subsystem :gui
                :resources (append (and icon (icon-resources
                                              (icons:load-master
                                               (manifest:manifest-path manifest icon))))
                                   (list (version-resource manifest file-name)
                                         (application-manifest))))))

;;; --- the installer ---

(defun inno-escape (string)
  "STRING in a value of an Inno Setup script, where { starts a constant and \" ends the value."
  (with-output-to-string (out)
    (loop :for char :across string
          :do (case char
                (#\{ (write-string "{{" out))
                (#\" (write-string "\"\"" out))
                (#\Newline (write-char #\Space out))
                (t (write-char char out))))))

(defun installer-script (manifest executable)
  "The Inno Setup script that makes an installer of the directory beside it named after the app."
  (let ((name (inno-escape (manifest:value manifest :name)))
        (id (manifest:value manifest :id))
        (version (manifest:value manifest :version)))
    (with-output-to-string (out)
      (format out "[Setup]~%AppId=~a~%AppName=~a~%AppVersion=~a~%AppPublisher=~a~%"
              id name version (inno-escape (publisher manifest)))
      (format out "DefaultDirName={autopf}\\~a~%UninstallDisplayIcon={app}\\~a~%" name executable)
      ;; Installed for the person installing, with no prompt for an administrator.
      (format out "PrivilegesRequired=lowest~%DisableProgramGroupPage=yes~%")
      (format out "ArchitecturesAllowed=x64compatible~%~
                   ArchitecturesInstallIn64BitMode=x64compatible~%")
      (format out "OutputDir=.~%OutputBaseFilename=~a-~a-setup~%Compression=lzma2~%~
                   SolidCompression=yes~%ChangesAssociations=yes~%"
              (files:slug (manifest:value manifest :name)) version)
      (format out "~%[Files]~%Source: \"~a\\*\"; DestDir: \"{app}\"; ~
                   Flags: recursesubdirs ignoreversion~%" name)
      (format out "~%[Icons]~%Name: \"{autoprograms}\\~a\"; Filename: \"{app}\\~a\"; ~
                   AppUserModelID: \"~a\"~%" name executable id)
      (let ((schemes (manifest:value manifest :url-schemes))
            (types (manifest:value manifest :file-types)))
        (when (or schemes types)
          (format out "~%[Registry]~%"))
        (flet ((key (subkey value &key value-name (flags "uninsdeletekey"))
                 (format out "Root: HKA; Subkey: \"Software\\Classes\\~a\"; ValueType: string; ~
                              ~@[ValueName: \"~a\"; ~]ValueData: \"~a\"; Flags: ~a~%"
                         subkey value-name value flags))
               ;; No %1: the app does not read its command line, so nothing is put on it.
               (command ()
                 (format nil "\"\"{app}\\~a\"\"" executable)))
          (dolist (scheme schemes)
            (key scheme (format nil "URL:~a" name))
            (key scheme "" :value-name "URL Protocol")
            (key (format nil "~a\\shell\\open\\command" scheme) (command)))
          (dolist (type types)
            (let ((class (format nil "~a.~a" id (getf type :extension))))
              (key (format nil ".~a\\OpenWithProgids" (getf type :extension)) ""
                   :value-name class :flags "uninsdeletevalue")
              (key class (inno-escape (getf type :name)))
              (key (format nil "~a\\shell\\open\\command" class) (command))))))
      (format out "~%[Run]~%Filename: \"{app}\\~a\"; Description: \"Start ~a\"; ~
                   Flags: nowait postinstall skipifsilent~%" executable name))))

(defun package-manifest (manifest executable publisher-subject)
  "The AppxManifest.xml of an MSIX package of the app. PUBLISHER-SUBJECT is the subject of the
certificate that signs it, which the two have to agree on."
  (destructuring-bind (major minor patch build) (version-numbers manifest)
    (declare (ignore build))
    (let ((name (files:xml-escape (manifest:value manifest :name)))
          (id (manifest:value manifest :id)))
      (with-output-to-string (out)
        (format out "<?xml version=\"1.0\" encoding=\"utf-8\"?>~%~
<Package xmlns=\"http://schemas.microsoft.com/appx/manifest/foundation/windows10\"~%~
         xmlns:uap=\"http://schemas.microsoft.com/appx/manifest/uap/windows10\"~%~
         xmlns:rescap=\"http://schemas.microsoft.com/appx/manifest/foundation/windows10/restrictedcapabilities\"~%~
         IgnorableNamespaces=\"uap rescap\">~%")
        ;; A package's name takes no underscore, and its version ends in a zero for the Store.
        (format out "  <Identity Name=\"~a\" Version=\"~d.~d.~d.0\" Publisher=\"~a\" ~
                     ProcessorArchitecture=\"x64\"/>~%"
                (substitute #\- #\_ id) major minor patch (files:xml-escape publisher-subject))
        (format out "  <Properties>~%    <DisplayName>~a</DisplayName>~%    ~
                     <PublisherDisplayName>~a</PublisherDisplayName>~%    ~
                     <Logo>Assets\\StoreLogo.png</Logo>~%  </Properties>~%"
                name (files:xml-escape (publisher manifest)))
        (format out "  <Dependencies>~%    <TargetDeviceFamily Name=\"Windows.Desktop\" ~
                     MinVersion=\"10.0.19041.0\" MaxVersionTested=\"10.0.26100.0\"/>~%  ~
                     </Dependencies>~%  <Resources><Resource Language=\"en-us\"/></Resources>~%")
        (format out "  <Applications>~%    <Application Id=\"App\" Executable=\"~a\" ~
                     EntryPoint=\"Windows.FullTrustApplication\">~%      ~
                     <uap:VisualElements DisplayName=\"~a\" Description=\"~a\" ~
                     BackgroundColor=\"transparent\" Square150x150Logo=\"Assets\\Square150x150Logo.png\" ~
                     Square44x44Logo=\"Assets\\Square44x44Logo.png\"/>~%"
                executable name
                (files:xml-escape (manifest:value manifest :description
                                                  (manifest:value manifest :name))))
        (let ((schemes (manifest:value manifest :url-schemes))
              (types (manifest:value manifest :file-types)))
          (when (or schemes types)
            (format out "      <Extensions>~%")
            (dolist (scheme schemes)
              (format out "        <uap:Extension Category=\"windows.protocol\">~
                           <uap:Protocol Name=\"~a\"/></uap:Extension>~%" (files:xml-escape scheme)))
            (dolist (type types)
              (format out "        <uap:Extension Category=\"windows.fileTypeAssociation\">~
                           <uap:FileTypeAssociation Name=\"~(~a~)\"><uap:SupportedFileTypes>~
                           <uap:FileType>.~a</uap:FileType></uap:SupportedFileTypes>~
                           </uap:FileTypeAssociation></uap:Extension>~%"
                      (files:xml-escape (getf type :extension))
                      (files:xml-escape (getf type :extension))))
            (format out "      </Extensions>~%")))
        (format out "    </Application>~%  </Applications>~%  <Capabilities>~%    ~
                     <rescap:Capability Name=\"runFullTrust\"/>~%  </Capabilities>~%</Package>~%")))))

;;; --- tools ---

(defun read-octets (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence bytes stream)
      bytes)))

(defun sdk-tool (name)
  "The Windows SDK's program NAME, the newest one installed, or NIL."
  (or (files:find-program name)
      (let ((kits (files:env "ProgramFiles(x86)")))
        (and kits
             (car (last (sort (mapcar #'files:native
                                      (directory
                                       (format nil "~a/Windows Kits/10/bin/*/x64/~a.exe"
                                               (substitute #\/ #\\ kits) name)))
                              #'string<)))))))

(defun inno-setup ()
  (let ((programs (files:env "ProgramFiles(x86)"))
        (local (files:env "LOCALAPPDATA")))
    (files:find-program "ISCC"
                        (and programs (format nil "~a\\Inno Setup 6\\" programs))
                        (and local (format nil "~a\\Programs\\Inno Setup 6\\" local)))))

(defun sign (path)
  "Sign PATH if something says how, and say whether it did."
  (let ((command (files:env "BOLT_SIGN_COMMAND"))
        (identity (files:env "BOLT_SIGNING_IDENTITY")))
    (cond (command
           (files:run (list command path))
           t)
          (identity
           (files:run (list (or (sdk-tool "signtool")
                                (files:fail "signtool is not there to sign with: install the ~
                                             Windows SDK, or name BOLT_SIGN_COMMAND."))
                            "sign" "/fd" "SHA256" "/td" "SHA256"
                            "/tr" (or (files:env "BOLT_TIMESTAMP_URL")
                                      "http://timestamp.digicert.com")
                            "/sha1" identity path))
           t))))

(defun zip (output directory-name archive)
  ;; Windows's own tar, which writes a .zip: the one a Git shell has on the PATH does not.
  (files:run (list (format nil "~a\\System32\\tar.exe" (files:env "SystemRoot"))
                   "-a" "-cf" archive "-C" output directory-name)))

(defun msix (manifest app output executable)
  "Lay out the MSIX package beside the app, and pack it if makeappx is there."
  (let ((layout (files:under output "msix"))
        (icon (manifest:value manifest :icon))
        (makeappx (sdk-tool "makeappx"))
        (package (files:file-in output (format nil "~a-~a.msix"
                                               (files:slug (manifest:value manifest :name))
                                               (manifest:value manifest :version)))))
    (when icon
      (files:delete-tree layout)
      (files:copy-directory app layout)
      (let ((master (icons:load-master (manifest:manifest-path manifest icon))))
        (loop :for (file size) :in '(("StoreLogo.png" 50) ("Square44x44Logo.png" 44)
                                     ("Square150x150Logo.png" 150))
              :do (icons:write-png master (files:file-in (files:under layout "Assets") file) size)))
      (files:write-text (files:file-in layout "AppxManifest.xml")
                        (package-manifest manifest executable
                                          (or (files:env "BOLT_PACKAGE_PUBLISHER")
                                              (format nil "CN=~a" (publisher manifest)))))
      (when makeappx
        (files:run (list makeappx "pack" "/o" "/d" layout "/p" package))
        (sign package)
        package))))

(defun build (manifest)
  "Build MANIFEST's app for Windows, and return the .zip."
  (unless (uiop:os-windows-p)
    (files:fail "A Windows app is built on Windows: the core is saved by the SBCL that runs it."))
  (let* ((name (manifest:value manifest :name))
         (sbcl (core:find-sbcl))
         (output (files:output-directory manifest "windows"))
         (app (files:under output name))
         (executable (format nil "~a.exe" (files:slug name)))
         (version (manifest:value manifest :version))
         (archive (files:file-in output (format nil "~a-~a-windows-x64.zip"
                                                (files:slug name) version))))
    (files:say "Building ~a ~a for Windows" name version)
    (when (manifest:value manifest :heap)
      (files:say "warning: :heap is not applied on Windows; the app has the runtime's default."))
    (files:delete-tree app)
    (ensure-directories-exist app)
    (core:save-core manifest (files:file-in app "bolt.core") :resources "resources" :sbcl sbcl)
    (files:copy-assets manifest (files:under app "resources"))
    (files:write-octets (files:file-in app executable)
                        (program manifest (read-octets (core:sbcl-runtime sbcl)) executable))
    (unless (sign (files:file-in app executable))
      (files:say "Not signed: set BOLT_SIGNING_IDENTITY, or Windows warns whoever downloads it."))
    (zip output name archive)
    (files:say "Built ~a" (files:native archive))
    (let ((script (files:write-text (files:file-in output (format nil "~a.iss" (files:slug name)))
                                    (installer-script manifest executable)))
          (iscc (inno-setup)))
      (cond (iscc
             (files:run (list iscc "/Q" script))
             (let ((setup (files:file-in output (format nil "~a-~a-setup.exe"
                                                        (files:slug name) version))))
               (sign setup)
               (files:say "Built ~a" (files:native setup))))
            (t
             (files:say "Inno Setup is not installed, so there is no installer: ~a makes one."
                        (files:native script)))))
    (let ((package (msix manifest app output executable)))
      (when package
        (files:say "Built ~a" (files:native package))))
    archive))
