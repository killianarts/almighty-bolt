(defpackage #:almighty-bolt/bundle/pe
  (:use #:cl)
  (:local-nicknames (#:files #:almighty-bolt/bundle/files))
  (:export #:rewrite
           #:describe-program))

(in-package #:almighty-bolt/bundle/pe)

;;; A Windows program (a PE file), rewritten: some of its strings changed, its subsystem set, its
;;; debugging sections left off and its resources (icons, version, manifest) replaced. It is what
;;; makes SBCL's runtime into an app's own .exe without a resource compiler or a linker, and it works
;;; on any system.

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun u16 (bytes at)
  (logior (aref bytes at) (ash (aref bytes (+ at 1)) 8)))

(defun u32 (bytes at)
  (logior (u16 bytes at) (ash (u16 bytes (+ at 2)) 16)))

(defun (setf u16) (value bytes at)
  (setf (aref bytes at) (ldb (byte 8 0) value)
        (aref bytes (+ at 1)) (ldb (byte 8 8) value))
  value)

(defun (setf u32) (value bytes at)
  (setf (u16 bytes at) (ldb (byte 16 0) value)
        (u16 bytes (+ at 2)) (ldb (byte 16 16) value))
  value)

(defun align (value to)
  (* to (ceiling value to)))

(defun zeros (size)
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))

(defconstant +resource-directory+ 2)
(defconstant +security-directory+ 4)
(defconstant +relocation-directory+ 5)

(defstruct (section (:copier nil))
  (header nil :type octets)             ; its 40 bytes, for the name and the flags
  (virtual-size 0)
  (address 0)
  (data nil :type octets))              ; its bytes in the file

(defun section-name (section)
  (let ((header (section-header section)))
    (map 'string #'code-char (subseq header 0 (or (position 0 header :end 8) 8)))))

(defstruct (program (:copier nil))
  (bytes nil :type octets)
  (coff 0)                              ; where the PE signature is
  (optional 0)                          ; where the optional header is
  (table 0)                             ; where the section headers are
  (sections '()))

(defun read-program (bytes)
  (unless (and (> (length bytes) 512) (= (u16 bytes 0) #x5a4d))
    (files:fail "That is not a Windows program."))
  (let* ((coff (u32 bytes #x3c))
         (optional (+ coff 24))
         (table (+ optional (u16 bytes (+ coff 20)))))
    (unless (= (u32 bytes coff) #x4550)
      (files:fail "That is not a Windows program."))
    (unless (= (u16 bytes optional) #x20b)
      (files:fail "Only 64-bit Windows programs can be rewritten."))
    (make-program
     :bytes bytes :coff coff :optional optional :table table
     :sections (loop :for i :below (u16 bytes (+ coff 6))
                     :for at := (+ table (* 40 i))
                     :collect (let ((size (u32 bytes (+ at 16)))
                                    (start (u32 bytes (+ at 20))))
                                (make-section :header (subseq bytes at (+ at 40))
                                              :virtual-size (u32 bytes (+ at 8))
                                              :address (u32 bytes (+ at 12))
                                              :data (subseq bytes start (+ start size))))))))

(defun directory-entry (program index)
  "Where the INDEXth data directory's address and size are written."
  (+ (program-optional program) 112 (* 8 index)))

(defun section-at (program address)
  (find-if (lambda (section)
             (<= (section-address section) address
                 (+ (section-address section) (max (section-virtual-size section)
                                                   (length (section-data section)))
                    -1)))
           (program-sections program)))

(defun bytes-at (program address size)
  (let* ((section (section-at program address))
         (start (- address (section-address section))))
    (subseq (section-data section) start (+ start size))))

;;; --- strings ---

(defun c-string (string)
  "The bytes of STRING between two zeros: a whole string of its own in a program."
  (concatenate 'octets (list 0) (map 'list #'char-code string) (list 0)))

(defun patch-string (bytes old new)
  "Change the one string of BYTES that is OLD into NEW, which is no longer."
  (assert (<= (length new) (length old)))
  (let* ((pattern (c-string old))
         (at (search pattern bytes)))
    (unless (and at (not (search pattern bytes :start2 (1+ at))))
      (files:fail "The program does not have the string ~s once, as SBCL's runtime does: this ~
                   version of SBCL is one the bundler does not know." old))
    (fill bytes 0 :start (1+ at) :end (+ at 1 (length old)))
    (loop :for char :across new
          :for i :from (1+ at)
          :do (setf (aref bytes i) (char-code char))))
  bytes)

;;; --- resources ---

(defun read-resources (program)
  "The program's resources as (type id language data), numbered ones only."
  (let ((address (u32 (program-bytes program) (directory-entry program +resource-directory+))))
    (when (zerop address)
      (return-from read-resources '()))
    (let* ((section (section-at program address))
           (data (section-data section))
           (root (- address (section-address section)))
           (found '()))
      (labels ((walk (at path)
                 (dotimes (i (+ (u16 data (+ at 12)) (u16 data (+ at 14))))
                   (let ((name (u32 data (+ at 16 (* 8 i))))
                         (to (u32 data (+ at 20 (* 8 i)))))
                     (if (logbitp 31 to)
                         (walk (+ root (ldb (byte 31 0) to)) (append path (list name)))
                         (let ((entry (+ root to)))
                           (push (append path
                                         (list name (bytes-at program (u32 data entry)
                                                              (u32 data (+ entry 4)))))
                                 found)))))))
        (walk root '()))
      (nreverse found))))

(defun resource-section (resources address)
  "The bytes of a resource section at ADDRESS holding RESOURCES, each (type id language data)."
  (let* ((sorted (sort (copy-list resources)
                       (lambda (a b)
                         (loop :for x :in (subseq a 0 3)
                               :for y :in (subseq b 0 3)
                               :when (/= x y) :return (< x y)))))
         (tree (loop :for (type . rest) :in (group sorted)
                     :collect (cons type (group rest))))
         ;; The directories come first, then the entries that point at the data, then the data.
         (directories (+ 16 (* 8 (length tree))
                         (loop :for (nil . ids) :in tree
                               :sum (+ 16 (* 8 (length ids))
                                       (loop :for (nil . languages) :in ids
                                             :sum (+ 16 (* 8 (length languages))))))))
         (entries (* 16 (length sorted)))
         (start (align (+ directories entries) 8))
         (size (+ start (loop :for resource :in sorted :sum (align (length (fourth resource)) 8))))
         (out (zeros size))
         (next 0)
         (entry directories)
         (data start))
    (labels ((table (children write-child)
               (let ((at next))
                 (incf next (+ 16 (* 8 (length children))))
                 (setf (u16 out (+ at 14)) (length children))
                 (loop :for (name . child) :in children
                       :for slot :from (+ at 16) :by 8
                       :do (setf (u32 out slot) name
                                 (u32 out (+ slot 4)) (funcall write-child child)))
                 at))
             (subdirectory (children write-child)
               (logior #x80000000 (table children write-child)))
             (leaf (bytes)
               (let ((at entry))
                 (incf entry 16)
                 (setf (u32 out at) (+ address data)
                       (u32 out (+ at 4)) (length bytes))
                 (replace out bytes :start1 data)
                 (incf data (align (length bytes) 8))
                 at)))
      (table tree
             (lambda (ids)
               (subdirectory ids
                             (lambda (languages)
                               (subdirectory languages
                                             (lambda (resource) (leaf (first resource)))))))))
    out))

(defun group (lists)
  "LISTS, sorted by their first elements, as (first-element . rests)."
  (let ((groups '()))
    (dolist (list lists)
      (if (and groups (eql (first list) (car (first groups))))
          (push (rest list) (cdr (first groups)))
          (push (list (first list) (rest list)) groups)))
    (mapcar (lambda (group) (cons (car group) (reverse (cdr group)))) (nreverse groups))))

;;; --- writing ---

(defun checksum (bytes)
  "The checksum of the PE file BYTES, whose own place for it still has zeros."
  (declare (type octets bytes))
  (let ((sum 0))
    (loop :for i :below (length bytes) :by 2
          :do (incf sum (logior (aref bytes i)
                                (if (< (1+ i) (length bytes)) (ash (aref bytes (1+ i)) 8) 0)))
              (setf sum (+ (ldb (byte 16 0) sum) (ash sum -16))))
    (+ (ldb (byte 16 0) (+ sum (ash sum -16))) (length bytes))))

(defun write-program (program)
  (let* ((bytes (program-bytes program))
         (optional (program-optional program))
         (section-alignment (u32 bytes (+ optional 32)))
         (file-alignment (u32 bytes (+ optional 36)))
         (headers (u32 bytes (+ optional 60)))
         (sections (program-sections program))
         (size (+ headers (loop :for section :in sections
                                :sum (align (length (section-data section)) file-alignment))))
         (out (zeros size))
         (at headers))
    (replace out bytes :end2 headers)
    (fill out 0 :start (program-table program) :end headers)
    (setf (u16 out (+ (program-coff program) 6)) (length sections)
          ;; No table of symbols: it came after the sections, and went with the debugging ones.
          (u32 out (+ (program-coff program) 12)) 0
          (u32 out (+ (program-coff program) 16)) 0
          (u32 out (directory-entry program +security-directory+)) 0
          (u32 out (+ 4 (directory-entry program +security-directory+))) 0)
    (loop :for section :in sections
          :for slot :from (program-table program) :by 40
          :for data := (section-data section)
          :for raw := (align (length data) file-alignment)
          :do (replace out (section-header section) :start1 slot)
              (setf (u32 out (+ slot 8)) (section-virtual-size section)
                    (u32 out (+ slot 12)) (section-address section)
                    (u32 out (+ slot 16)) raw
                    (u32 out (+ slot 20)) (if (zerop raw) 0 at))
              (replace out data :start1 at)
              (incf at raw))
    (let ((last (car (last sections))))
      (setf (u32 out (+ optional 56))
            (align (+ (section-address last) (section-virtual-size last)) section-alignment)))
    (setf (u32 out (+ optional 64)) 0
          (u32 out (+ optional 64)) (checksum out))
    out))

(defun leave-off-debugging (program)
  "Drop the sections a linker names by a number (\"/19\"): debugging information, at the end."
  (flet ((debugging-p (section)
           (uiop:string-prefix-p "/" (section-name section))))
    (let ((first (position-if #'debugging-p (program-sections program))))
      (when first
        (unless (every #'debugging-p (nthcdr first (program-sections program)))
          (files:fail "The program's debugging sections are not at its end."))
        (setf (program-sections program) (subseq (program-sections program) 0 first))))))

(defun replace-resources (program resources)
  "Give the program RESOURCES, keeping those of its own of which RESOURCES has no type."
  (let* ((bytes (program-bytes program))
         (entry (directory-entry program +resource-directory+))
         (old (section-at program (u32 bytes entry)))
         (kept (remove-if (lambda (resource) (find (first resource) resources :key #'first))
                          (read-resources program)))
         (after (and old (rest (member old (program-sections program))))))
    (unless (and old (every (lambda (section) (string= (section-name section) ".reloc")) after))
      (files:fail "The program's resources are not where SBCL's runtime keeps them."))
    (let* ((data (resource-section (append kept resources) (section-address old)))
           (alignment (u32 bytes (+ (program-optional program) 32)))
           (next (+ (section-address old) (align (length data) alignment))))
      (setf (section-data old) data
            (section-virtual-size old) (length data)
            (u32 bytes entry) (section-address old)
            (u32 bytes (+ entry 4)) (length data))
      ;; What follows moves up. .reloc is pointed at by its directory and by nothing else.
      (dolist (section after)
        (when (= (u32 bytes (directory-entry program +relocation-directory+))
                 (section-address section))
          (setf (u32 bytes (directory-entry program +relocation-directory+)) next))
        (setf (section-address section) next)
        (incf next (align (section-virtual-size section) alignment))))))

(defun rewrite (input &key strings subsystem resources)
  "The program INPUT (octets), rewritten: STRINGS is a list of (old new) strings to change,
SUBSYSTEM :GUI for a program that opens no console, and RESOURCES a list of
(type id language octets) with numbers for the first three."
  (let ((bytes (coerce (copy-seq input) 'octets)))
    (loop :for (old new) :in strings
          :do (patch-string bytes old new))
    (let ((program (read-program bytes)))
      (when subsystem
        (setf (u16 bytes (+ (program-optional program) 68))
              (ecase subsystem (:gui 2) (:console 3))))
      (leave-off-debugging program)
      (when resources
        (replace-resources program resources))
      (write-program program))))

(defun imports (program)
  "The names of the libraries the program is linked with."
  (let ((address (u32 (program-bytes program) (directory-entry program 1))))
    (if (zerop address)
        '()
        (loop :for at :from address :by 20
              :for name := (u32 (bytes-at program at 20) 12)
              :until (zerop name)
              :collect (loop :for i :from name
                             :for byte := (aref (bytes-at program i 1) 0)
                             :until (zerop byte)
                             :collect (code-char byte) :into chars
                             :finally (return (coerce chars 'string)))))))

(defun describe-program (input)
  "What the program INPUT (octets) says of itself: a plist of :SUBSYSTEM (:GUI or :CONSOLE),
:SECTIONS (names), :IMPORTS (names) and :RESOURCES, as REWRITE takes them."
  (let ((program (read-program (coerce input 'octets))))
    (list :subsystem (case (u16 (program-bytes program) (+ (program-optional program) 68))
                       (2 :gui)
                       (3 :console))
          :sections (mapcar #'section-name (program-sections program))
          :imports (imports program)
          :resources (read-resources program))))
