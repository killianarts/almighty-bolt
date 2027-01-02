(defpackage #:almighty-bolt-bundle-assistant/app
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:manifest #:almighty-bolt/bundle/manifest)
                    (#:files #:almighty-bolt/bundle/files)
                    (#:doctor #:almighty-bolt/bundle/doctor)
                    (#:document #:almighty-bolt-bundle-assistant/document)
                    (#:actions #:almighty-bolt-bundle-assistant/actions)
                    (#:pictures #:almighty-bolt-bundle-assistant/pictures))
  (:export #:make-assistant
           #:run))

(in-package #:almighty-bolt-bundle-assistant/app)

;;; The window: the bundle.sexp as a form, its icon as each system shows it, what the doctor says,
;;; and the command line's builds with their output.
;;;
;;;   sbcl --script scripts/assistant.lisp path/to/bundle.sexp

;;; --- the form ---

(defun label-of (key)
  "What the field of the manifest's KEY is called."
  (case key
    (:id "Identifier")
    (:url-schemes "URL schemes")
    (:application-id "Application id")
    (:bundle-id "Bundle identifier")
    (:min-sdk "Minimum SDK")
    (:target-sdk "Target SDK")
    (:team-id "Team id")
    (:info "Info.plist entries")
    (:mime "MIME type")
    (t (string-capitalize (substitute #\Space #\- (string-downcase key)) :end 1))))

(defun problems-of (path problems)
  "The PROBLEMS that are about the field at PATH."
  (let ((start (format nil "~{~(~s~)~^ ~} " path)))
    (remove-if-not (lambda (problem) (uiop:string-prefix-p start problem)) problems)))

(defun rows-field (document path)
  "The file types, a row of fields each."
  (let ((rows (document:field-text document path)))
    (bolt:column (:id (list :rows path) :gap 6)
      (loop :for row :in rows
            :for n :from 0
            :do (bolt:row (:id n :gap 6 :cross-align :center)
                  (loop :for text :in row
                        :for part :from 0
                        :for hint :in '("Extension" "Name" "MIME type")
                        :do (multiple-value-bind (new changed)
                                (bolt:text-field text :id (list path n part) :placeholder hint
                                                      :width (if (= part 0) 90 160)
                                                      :tooltip hint)
                              (when changed
                                (setf rows (loop :for each :in rows
                                                 :for i :from 0
                                                 :collect (if (= i n)
                                                              (loop :for old :in each
                                                                    :for j :from 0
                                                                    :collect (if (= j part) new old))
                                                              each))
                                      document (document:edit document path rows)))))
                  (when (bolt:button "Remove" :id (list :remove n) :style :secondary)
                    (setf rows (loop :for each :in rows
                                     :for i :from 0
                                     :unless (= i n) :collect each)
                          document (document:edit document path rows)))))
      (when (bolt:button "Add a file type" :id :add-file-type :style :secondary)
        (setf document (document:edit document path (append rows (list (list "" "" "")))))))
    document))

(defun field (document path problems)
  "The row that edits the field at PATH, and DOCUMENT with what was typed in it."
  (let* ((own (problems-of path problems))
         (name (list :label path))
         (kind (document:field-kind path))
         (value (document:field-text document path)))
    (bolt:row (:id (list :field path) :gap 12)
      (bolt:sized (:id (list :name path) :width 170)
        (bolt:label (label-of (car (last path))) :id name))
      (bolt:column (:id (list :value path) :gap 4)
        (case kind
          ((:text :number)
           (multiple-value-bind (text changed)
               (bolt:text-field value :id path :labelled-by name :width 380 :invalid (and own t))
             (when changed
               (setf document (document:edit document path text)))))
          ((:lines :pairs)
           (multiple-value-bind (text changed)
               (bolt:text-area value :id path :labelled-by name :width 380 :rows 3
                                     :placeholder (if (eq kind :pairs)
                                                      "key = value, one to a line"
                                                      "One to a line"))
             (when changed
               (setf document (document:edit document path text)))))
          (:choice
           (let* ((choices '(:default :yes :no))
                  (chosen (bolt:dropdown '("Default" "Yes" "No") (position value choices)
                                         :id path :labelled-by name :width 140)))
             (unless (eql chosen (position value choices))
               (setf document (document:edit document path (nth chosen choices))))))
          (:rows
           (setf document (rows-field document path))))
        (loop :for problem :in own
              :for n :from 0
              :do (bolt:paragraph problem :id (list :problem n) :weight :bold)))))
  document)

(defun section (title id)
  (bolt:label title :id id :font :heading))

(defun app-form (document)
  (let ((problems (document:document-problems document)))
    (loop :for (key type) :in (manifest:schema-keys)
          :unless (or (eq key :bolt-bundle)
                      (and (consp type) (eq (first type) :plist) (not (eq key :window))))
            :do (if (eq key :window)
                    (dolist (part (manifest:schema-keys :window))
                      (setf document (field document (list :window (first part)) problems)))
                    (setf document (field document (list key) problems)))))
  document)

(defun systems-form (document)
  (let ((problems (document:document-problems document)))
    (loop :for (platform title) :in '((:macos "macOS") (:windows "Windows") (:linux "Linux")
                                      (:ios "iOS") (:android "Android"))
          :do (section title (list :section platform))
              (loop :for (key) :in (manifest:schema-keys platform)
                    :do (setf document (field document (list platform key) problems)))))
  document)

;;; --- the pictures ---

(defun icon-source (document)
  "The icon's file, its background and when the file was written: what the pictures depend on."
  (let* ((data (document:document-data document))
         (relative (getf data :icon)))
    (when (stringp relative)
      (let ((file (probe-file (merge-pathnames
                               (uiop:parse-native-namestring relative)
                               (uiop:pathname-directory-pathname
                                (document:document-file document))))))
        (when file
          (list file (getf data :icon-background) (file-write-date file)))))))

(defun made-pictures (source)
  "The pictures for SOURCE, or a sentence that says why there are none."
  (cond ((not source) "Name a picture in Icon, relative to the bundle.sexp, to see it here.")
        (t (handler-case
               (pictures:make-pictures (first source) (second source))
             (error (condition) (format nil "~a" condition))))))

(defun shown (id title image)
  (bolt:column (:id id :gap 6 :cross-align :center)
    (bolt:image image :id :picture :width 96 :height 96 :label (format nil "The icon on ~a" title))
    (bolt:label title :id :title)))

(defun pictures-page (document made)
  (if (stringp made)
      (bolt:paragraph made :id :no-pictures)
      (let ((name (let ((name (getf (document:document-data document) :name)))
                    (if (stringp name) name ""))))
        (section "The icon" :icons)
        (bolt:row (:id :shapes :gap 32)
          (shown :desktop "macOS and Windows" (pictures:pictures-desktop made))
          (shown :iphone "iOS" (pictures:pictures-ios made))
          (shown :droid "Android" (pictures:pictures-android made)))
        (bolt:paragraph "macOS and Windows show the picture as it is; iOS rounds its corners and Android cuts it to the launcher's shape, over Icon background." :id :shapes-note)
        (section "The disk image" :dmg)
        (bolt:panel (:id :window :all 24 :border-color :field-border)
          (bolt:row (:id :items :gap 64 :cross-align :center)
            (shown :app-item name (pictures:pictures-desktop made))
            (bolt:label "Applications" :id :applications)))
        (bolt:paragraph "The .dmg holds the app and a link to Applications. It sets no background and no places: Finder lays them out." :id :dmg-note)
        (section "Starting up" :splash)
        (bolt:paragraph "Android shows the launcher icon on Icon background while the app starts. iOS shows a blank screen." :id :splash-note))))

;;; --- the checks ---

(defun findings-list (findings)
  (let ((area nil))
    (loop :for finding :in findings
          :for n :from 0
          :do (unless (equal area (doctor:finding-area finding))
                (setf area (doctor:finding-area finding))
                (section area (list :area area)))
              (bolt:row (:id (list :finding n) :gap 12)
                (bolt:sized (:id :level-box :width 70)
                  ;; What needs doing stands out by its weight: the themes' one color for what is
                  ;; wrong is faint on a dark window.
                  (let ((level (doctor:finding-level finding)))
                    (bolt:label (string-downcase level) :id :level
                                :weight (if (member level '(:error :warning)) :bold :regular)
                                :color (if (member level '(:error :warning)) :text :dim-text))))
                (bolt:sized (:id :text-box :width 560)
                  (bolt:paragraph (doctor:finding-text finding) :id :text :selectable t))))))

;;; --- builds ---

(defun build-commands ()
  "The builds this system can make, each a command and what its button says."
  (cond ((uiop:os-macosx-p)
         '(("macos" "macOS") ("ios-simulator" "iOS Simulator") ("ios" "iOS") ("android" "Android")))
        ((uiop:os-windows-p) '(("windows" "Windows")))
        (t '(("linux" "Flatpak") ("android" "Android")))))

(defun size-text (bytes)
  (if (< bytes 1000000)
      (format nil "~d KB" (round bytes 1000))
      (format nil "~,1f MB" (/ bytes 1000000))))

(defun built-list (artifacts)
  (when artifacts
    (section "Built" :built)
    (loop :for (path size) :in artifacts
          :for n :from 0
          :do (bolt:label (format nil "~a   ~a" (size-text size) (files:native path))
                          :id (list :artifact n) :selectable t))))

(defun built (document)
  "What has been built of DOCUMENT's app, or nothing while it cannot be read."
  (handler-case
      (actions:artifacts (manifest:read-manifest (document:document-file document)))
    (error () '())))

;;; --- the window ---

(defun attempt (function)
  "Call FUNCTION; returns what it returns and NIL, or NIL and what it said was wrong."
  (handler-case (values (funcall function) nil)
    (error (condition) (values nil (format nil "~a" condition)))))

(defun make-assistant (path)
  "The assistant on the bundle.sexp at PATH."
  (multiple-value-bind (opened trouble) (attempt (lambda () (document:open-document path)))
    (bolt:session-let ((document opened)
                       (path-draft path)
                       (message (or trouble ""))
                       (tab 0)
                       (discard nil)
                       (job nil)
                       (launch-after nil)
                       (log "")
                       (findings '())
                       (artifacts (if opened (built opened) '()))
                       (identities :unread)
                       (identity 0)
                       (keystore "")
                       (key-alias "upload")
                       (password "")
                       (source :unread)
                       (made nil))
      (labels ((open-path ()
                 (multiple-value-bind (opened trouble)
                     (attempt (lambda () (document:open-document path-draft)))
                   (setf message (or trouble "")
                         discard nil)
                   (when opened
                     (setf document opened
                           findings '()
                           log ""
                           artifacts (built opened)))))
               (ask-to-open ()
                 (if (and document (document:dirty-p document) (not (document:new-p document)))
                     (setf discard t)
                     (open-path)))
               (save ()
                 (multiple-value-bind (saved trouble)
                     (attempt (lambda () (document:save document)))
                   (setf message (or trouble "Saved."))
                   (when saved
                     (setf document saved))))
               (environment ()
                 (append
                  (when (and (consp identities) (plusp identity))
                    (list (list "BOLT_SIGNING_IDENTITY" (nth (1- identity) identities))))
                  (when (and (plusp (length keystore)) (plusp (length password)))
                    (list (list "BOLT_ANDROID_KEYSTORE" keystore)
                          (list "BOLT_ANDROID_KEY_ALIAS" key-alias)
                          (list "BOLT_ANDROID_KEYSTORE_PASSWORD" password)))))
               (start (command &key launch)
                 (multiple-value-bind (started trouble)
                     (attempt (lambda ()
                                (actions:start-job command (document:document-file document)
                                                   :environment (environment))))
                   (setf message (or trouble "")
                         job started
                         launch-after launch
                         log "")))
               (launch ()
                 (multiple-value-bind (ignored trouble)
                     (attempt (lambda ()
                                (actions:launch (manifest:read-manifest
                                                 (document:document-file document)))))
                   (declare (ignore ignored))
                   (setf message (or trouble "Opened the app."))))
               (install-or-launch (since)
                 ;; On Linux there is an install between the build and the launch.
                 (multiple-value-bind (started trouble)
                     (attempt (lambda ()
                                (actions:start-install (manifest:read-manifest
                                                        (document:document-file document))
                                                       since)))
                   (cond (trouble (setf message trouble))
                         (started (setf job started
                                        message ""))
                         (t (launch)))))
               (finish ()
                 ;; What a job that has ended leaves.
                 (let ((succeeded (actions:job-succeeded-p job))
                       (command (actions:job-command job))
                       (since (actions:job-started job)))
                   (setf log (concatenate 'string log (actions:job-log job))
                         job nil)
                   (if (string= command "doctor")
                       (setf findings (doctor:parse-report log)
                             message (if findings "Checked." "The check failed: see Build."))
                       (setf message (format nil "~a ~:[failed~;finished~]." command succeeded)
                             artifacts (built document)))
                   (when (and succeeded launch-after)
                     (if (string= command "install")
                         (launch)
                         (install-or-launch since)))))
               (header ()
                 (bolt:row (:id :header :gap 8 :cross-align :center :fill t)
                   (multiple-value-bind (text changed submitted)
                       (bolt:text-field path-draft :id :path :flex 1
                                                   :placeholder "path/to/bundle.sexp")
                     (when changed (setf path-draft text))
                     (when submitted (ask-to-open)))
                   (let ((chosen (bolt:open-file-dialog
                                  :id :choose :types '("sexp")
                                  :show (bolt:button "Choose..." :id :choose-button
                                                                 :style :secondary))))
                     (when chosen
                       (setf path-draft (files:native chosen))
                       (ask-to-open)))
                   (when (bolt:button "Open" :id :open :style :secondary)
                     (ask-to-open))
                   (let ((ready (and document (document:dirty-p document)
                                     (null (document:document-problems document)))))
                     (when (or (bolt:button "Save" :id :save :enabled (and ready t))
                               (and (bolt:shortcut #\s :shortcut) ready))
                       (save)))))
               (check-page ()
                 (let ((unsaved (document:dirty-p document)))
                   (bolt:row (:id :check-row :gap 12 :cross-align :center)
                     (when (bolt:button "Check" :id :check :enabled (and (not unsaved) (not job)))
                       (start "doctor"))
                     (when unsaved
                       (bolt:label "Save first: the file is what is checked." :id :save-first))))
                 (findings-list findings))
               (signing ()
                 (section "Signing" :signing)
                 (when (uiop:os-macosx-p)
                   (when (eq identities :unread)
                     (setf identities (actions:signing-identities)))
                   (bolt:row (:id :identity-row :gap 12 :cross-align :center)
                     (bolt:label "Identity" :id :identity-label)
                     (setf identity (bolt:dropdown (cons "Ad hoc (this Mac only)" identities)
                                                   (min identity (length identities))
                                                   :id :identity :labelled-by :identity-label))))
                 (bolt:paragraph "An Android upload keystore: name the one you have, or make one. Keep the file and its password; the store knows you by them. The password is kept only while this window is open." :id :keystore-note)
                 (bolt:row (:id :keystore-row :gap 8 :cross-align :center)
                   (multiple-value-bind (text changed)
                       (bolt:text-field keystore :id :keystore :width 280
                                                 :placeholder "path/to/upload.keystore")
                     (when changed (setf keystore text)))
                   (multiple-value-bind (text changed)
                       (bolt:text-field key-alias :id :key-alias :width 100 :tooltip "Key name")
                     (when changed (setf key-alias text)))
                   (multiple-value-bind (text changed)
                       (bolt:text-field password :id :password :width 160 :secure t
                                                 :placeholder "Password")
                     (when changed (setf password text)))
                   (when (bolt:button "Make it" :id :make-keystore :style :secondary)
                     (multiple-value-bind (made trouble)
                         (attempt (lambda ()
                                    (actions:create-keystore
                                     (merge-pathnames
                                      (uiop:parse-native-namestring
                                       (if (plusp (length keystore)) keystore "upload.keystore"))
                                      (uiop:pathname-directory-pathname
                                       (document:document-file document)))
                                     :alias key-alias :password password
                                     :name (princ-to-string
                                            (getf (document:document-data document) :name)))))
                       (if made
                           (setf keystore (files:native made)
                                 message "Keystore made. Back it up, and do not commit it.")
                           (setf message trouble))))))
               (build-page ()
                 (signing)
                 (section "Build" :build-title)
                 (let ((idle (and (not job) (not (document:dirty-p document)))))
                   (bolt:row (:id :builds :gap 8 :cross-align :center)
                     (when (bolt:button "Build and launch" :id :build-launch :enabled idle)
                       (start "build" :launch t))
                     (loop :for (command title) :in (build-commands)
                           :do (when (bolt:button title :id (list :build command)
                                                        :style :secondary :enabled idle)
                                 (start command)))
                     (when job
                       (bolt:spinner :id :busy)
                       (when (bolt:button "Stop" :id :stop :style :secondary)
                         (actions:stop-job job)))))
                 (when (document:dirty-p document)
                   (bolt:label "Save first: the file is what is built." :id :save-to-build))
                 (built-list artifacts)
                 (let ((text (if job
                                 (concatenate 'string log (actions:job-log job))
                                 log)))
                   (when (plusp (length text))
                     (section "Output" :output)
                     (bolt:scroll (:id :log :height 260 :follow t)
                       (bolt:paragraph text :id :log-text :font :code :selectable t))))))
        (lambda ()
          (when (and job (not (actions:job-running-p job)))
            (finish))
          (bolt:padding (:all 16)
            (bolt:column (:id :page :gap 10 :cross-align :stretch)
              (header)
              (bolt:row (:id :status :gap 8 :cross-align :center)
                (bolt:label message :id :message :live t)
                (when (and job (/= tab 4))
                  (bolt:spinner :id :working)))
              (when document
                (when (document:rewrites-p document)
                  (bolt:paragraph "Saving lays this file out the standard way; its comments are not kept." :id :rewrites))
                (setf tab (bolt:tabs '("App" "Systems" "Pictures" "Check" "Build") tab :id :tabs))
                (bolt:scroll (:id (list :body tab) :flex 1 :gap 10)
                  (case tab
                    (0 (setf document (app-form document)))
                    (1 (setf document (systems-form document)))
                    (2 (let ((now (icon-source document)))
                         (unless (equal now source)
                           (setf source now
                                 made (made-pictures now))))
                       (pictures-page document made))
                    (3 (check-page))
                    (4 (build-page)))))))
          (when (bolt:dialog (:id :discard :open discard :title "Discard what you have typed?")
                  (bolt:row (:id :discard-row :gap 8)
                    (when (bolt:button "Keep editing" :id :keep :style :secondary)
                      (setf discard nil))
                    (when (bolt:button "Discard" :id :discard-changes)
                      (open-path))))
            (setf discard nil)))))))

(defun run (path)
  "Open the assistant's window on the bundle.sexp at PATH, and end when it is closed."
  (bolt:run-app (lambda () (make-assistant path)) :title "Bundle Assistant"
                                                 :width 820 :height 720))
