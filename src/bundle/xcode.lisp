(defpackage #:almighty-bolt/bundle/xcode
  (:use #:cl)
  (:local-nicknames (#:files #:almighty-bolt/bundle/files))
  (:export #:project-file
           #:scheme-file))

(in-package #:almighty-bolt/bundle/xcode)

;;; The two files of an Xcode project for an app of one source file: the project and the scheme that
;;; xcodebuild archives. Xcode then does what a store asks of a build (compiles the icons, fills in
;;; what it knows about itself in Info.plist, keeps the symbols and strips the app, signs).

(defun id (number)
  "An object's identifier in a project: 24 hexadecimal digits."
  (format nil "B0170000~16,'0x" number))

(defun quoted (string)
  "STRING as a value in a project file."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop :for char :across string
          :do (when (member char '(#\\ #\"))
                (write-char #\\ out))
              (write-char char out))
    (write-char #\" out)))

(defun setting (value)
  (if (consp value)
      (format nil "(~{~a, ~})" (mapcar #'quoted value))
      (quoted value)))

(defun file-type (name)
  (cond ((uiop:string-suffix-p name "/") "folder")
        ((uiop:string-suffix-p name ".m") "sourcecode.c.objc")
        ((uiop:string-suffix-p name ".xcassets") "folder.assetcatalog")
        ((uiop:string-suffix-p name ".plist") "text.plist.xml")
        ((uiop:string-suffix-p name ".xcprivacy") "text.xml")
        (t "file")))

(defun project-file (&key name sources resources settings)
  "The project.pbxproj of an app called NAME. SOURCES and RESOURCES are paths relative to the
directory the project is in (a resource ending in / is a directory, copied with its name), and
SETTINGS a list of (name value) build settings, a value being a string or a list of them."
  (with-output-to-string (out)
    (let* ((next 0)
           (app (id 1))
           (target (id 2))
           (project (id 3))
           (group (id 4))
           (products (id 5))
           (sources-phase (id 6))
           (resources-phase (id 7))
           (project-configurations (id 8))
           (target-configurations (id 9))
           (configurations (loop :for name :in '("Debug" "Release")
                                 :for n :from 10 :by 2
                                 :collect (list name (id n) (id (1+ n))))))
      (setf next 100)
      (flet ((object (identifier control &rest arguments)
               (format out "~c~c~a = {~?};~%" #\Tab #\Tab identifier control arguments))
             (files-of (paths)
               (loop :for path :in paths
                     :collect (list path (id (incf next)) (id (incf next))))))
        (let ((sources (files-of sources))
              (resources (files-of resources)))
          (format out "// !$*UTF8*$!~%{~%~carchiveVersion = 1;~%~cclasses = {};~%~
                       ~cobjectVersion = 56;~%~cobjects = {~%"
                  #\Tab #\Tab #\Tab #\Tab)
          (loop :for (path file build) :in (append sources resources)
                :do (object file "isa = PBXFileReference; lastKnownFileType = ~a; path = ~a; ~
                                  sourceTree = \"<group>\"; "
                            (file-type path) (quoted (string-right-trim "/" path)))
                    (object build "isa = PBXBuildFile; fileRef = ~a; " file))
          (object app "isa = PBXFileReference; explicitFileType = wrapper.application; ~
                       path = ~a; sourceTree = BUILT_PRODUCTS_DIR; "
                  (quoted (format nil "~a.app" name)))
          (object products "isa = PBXGroup; children = (~a, ); name = Products; ~
                            sourceTree = \"<group>\"; " app)
          (object group "isa = PBXGroup; children = (~{~a, ~}~a, ); sourceTree = \"<group>\"; "
                  (mapcar #'second (append sources resources)) products)
          (object sources-phase "isa = PBXSourcesBuildPhase; buildActionMask = 2147483647; ~
                                 files = (~{~a, ~}); runOnlyForDeploymentPostprocessing = 0; "
                  (mapcar #'third sources))
          (object resources-phase "isa = PBXResourcesBuildPhase; buildActionMask = 2147483647; ~
                                   files = (~{~a, ~}); runOnlyForDeploymentPostprocessing = 0; "
                  (mapcar #'third resources))
          (loop :for (configuration of-project of-target) :in configurations
                :do (object of-project "isa = XCBuildConfiguration; buildSettings = {SDKROOT = ~
                                        iphoneos; }; name = ~a; " configuration)
                    (object of-target "isa = XCBuildConfiguration; buildSettings = ~
                                       {~:{~a = ~a; ~}}; name = ~a; "
                            (loop :for (setting value) :in settings
                                  :collect (list (quoted setting) (setting value)))
                            configuration))
          (object project-configurations "isa = XCConfigurationList; buildConfigurations = ~
                                          (~{~a, ~}); defaultConfigurationName = Release; "
                  (mapcar #'second configurations))
          (object target-configurations "isa = XCConfigurationList; buildConfigurations = ~
                                         (~{~a, ~}); defaultConfigurationName = Release; "
                  (mapcar #'third configurations))
          (object target "isa = PBXNativeTarget; buildConfigurationList = ~a; buildPhases = ~
                          (~a, ~a, ); buildRules = (); dependencies = (); name = ~a; ~
                          productName = ~a; productReference = ~a; ~
                          productType = \"com.apple.product-type.application\"; "
                  target-configurations sources-phase resources-phase (quoted name) (quoted name)
                  app)
          (object project "isa = PBXProject; attributes = {LastUpgradeCheck = 2660; }; ~
                           buildConfigurationList = ~a; compatibilityVersion = \"Xcode 14.0\"; ~
                           developmentRegion = en; knownRegions = (en, Base, ); mainGroup = ~a; ~
                           productRefGroup = ~a; projectDirPath = \"\"; projectRoot = \"\"; ~
                           targets = (~a, ); "
                  project-configurations group products target)
          (format out "~c};~%~crootObject = ~a;~%}~%" #\Tab #\Tab project))))))

(defun scheme-file (&key name)
  "The shared scheme of the project that PROJECT-FILE writes for NAME."
  (let ((reference (format nil "<BuildableReference BuildableIdentifier=\"primary\" ~
                                BlueprintIdentifier=\"~a\" BuildableName=\"~a.app\" ~
                                BlueprintName=\"~a\" ReferencedContainer=\"container:~a.xcodeproj\"/>"
                           (id 2) (files:xml-escape name) (files:xml-escape name)
                           (files:xml-escape name))))
    (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<Scheme LastUpgradeVersion=\"2660\" version=\"1.7\">
  <BuildAction parallelizeBuildables=\"YES\" buildImplicitDependencies=\"YES\">
    <BuildActionEntries>
      <BuildActionEntry buildForTesting=\"YES\" buildForRunning=\"YES\" buildForProfiling=\"YES\" ~
buildForArchiving=\"YES\" buildForAnalyzing=\"YES\">
        ~a
      </BuildActionEntry>
    </BuildActionEntries>
  </BuildAction>
  <LaunchAction buildConfiguration=\"Debug\">
    <BuildableProductRunnable runnableDebuggingMode=\"0\">
      ~a
    </BuildableProductRunnable>
  </LaunchAction>
  <ArchiveAction buildConfiguration=\"Release\" revealArchiveInOrganizer=\"YES\"/>
</Scheme>
" reference reference)))
