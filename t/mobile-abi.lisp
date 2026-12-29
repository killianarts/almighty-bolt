(defpackage #:almighty-bolt/t/mobile-abi
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:driver #:almighty-bolt/test-support/mobile-driver)
                    (#:api #:almighty-bolt/mobile/c-api)
                    (#:fake #:almighty-bolt/test-support/fake-native)
                    (#:host #:almighty-bolt/host)
                    (#:clock #:almighty-bolt/clock)))

(in-package #:almighty-bolt/t/mobile-abi)

;;; A phone's shell with no phone, calling the functions that native/include/bolt_mobile.h calls
;;; (t/support/mobile-driver.lisp says what a command does). make test-mobile holds the same library,
;;; compiled by ECL and called from C, against what these see on SBCL.

(defmacro with-shell ((shell) &body body)
  "Run BODY with a shell of its own, and give the platform and the clock back afterwards."
  (let ((platform (gensym)) (time (gensym)))
    `(let ((,platform host:*platform*)
           (,time clock:*time-source*)
           (,shell (driver:start (make-string-output-stream))))
       (unwind-protect (progn ,@body)
         (driver:finish ,shell)
         (setf host:*platform* ,platform
               clock:*time-source* ,time)))))

(defun said (shell &rest commands)
  "What the shell wrote while it did COMMANDS, a line each, without the commands."
  (let ((stream (make-string-output-stream)))
    (setf (driver:driver-output shell) stream)
    (dolist (command commands)
      (driver:command shell command))
    (with-input-from-string (in (get-output-stream-string stream))
      (loop :for line = (read-line in nil)
            :while line
            :unless (eql 0 (search "> " line))
              :collect line))))

(defun lines-with (part lines)
  (remove-if-not (lambda (line) (search part line)) lines))

(defun saw (part lines)
  "True if one of LINES holds PART."
  (and (lines-with part lines) t))

(define-test a-shell-opens-an-app-taps-it-and-reads-it ()
  (with-shell (shell)
    (assert-true (saw "host " (said shell "create counter 360 160 2")))
    (assert-true (saw "value=0" (said shell "frame" "dump")))
    (let ((tapped (said shell "tap Count" "frame")))
      (assert-true (saw "announce 1" tapped))
      (assert-true (saw "a11y changed" tapped)))
    (assert-true (saw "value=1" (said shell "cancel Count" "frame" "dump")))
    (assert-true (saw "value=2" (said shell "press Count" "frame" "dump")))
    ;; Another density: the glyphs are made again, and the app keeps what it has.
    (assert-true (saw "glyphs reset" (said shell "resize 360 160 3")))
    (assert-true (saw "value=2" (said shell "frame" "dump")))))

(define-test a-window-that-is-gone-is-not-an-error-and-one-is-open-at-a-time ()
  (with-shell (shell)
    (let ((*error-output* (make-broadcast-stream)))
      (said shell "create counter 360 160 2")
      (assert-equal '("host 0") (said shell "try counter"))
      (let ((after (said shell "destroy" "frame" "dump")))
        (assert-equal 1 (length after))
        (assert-true (saw "hash=0 " after)))
      (assert-equal '("host 0") (said shell "create nothing 360 160 2"))
      (assert-false (saw "host 0" (said shell "create counter 360 160 2")))
      ;; A display link's last tick after the app has ended.
      (assert-true (saw "hash=0 " (said shell "lifecycle terminate" "frame")))
      (assert-false (saw "host 0" (said shell "create counter 360 160 2"))))))

(define-test what-a-shell-types-reaches-the-field-and-the-keyboard-is-told-of-it ()
  (with-shell (shell)
    (said shell "create todo 360 480 2" "frame")
    (assert-true (saw "keyboard show default default secure=0 autocorrect=1 rev=1 sel=0,0 "
                      (said shell "tap role:text-field" "frame")))
    ;; Offsets count UTF-16 units: the glass of milk is two.
    (let ((typed (said shell "text Buy milk 🥛" "frame")))
      (assert-true (saw "sel=11,11 " typed))
      (assert-true (saw "text=Buy milk 🥛" typed)))
    (assert-true (saw "text=Sell milk 🥛" (said shell "edit 0 3 Sell" "frame")))
    ;; A change to text the keyboard has not been told of is dropped.
    (assert-false (saw "keyboard show" (said shell "stale 0 4 Nope" "frame")))
    (assert-true (saw "label=Sell milk 🥛" (said shell "key return" "frame" "dump")))
    ;; What an input method composes is drawn and not yet in the field, its caret where the input
    ;; method has it, counted in UTF-16 units: after two glasses of milk, four of them.
    ;; On Linux and Android the input method is told the caret inside what is composed; on a Mac and
    ;; an iPhone where the composition starts, which has not moved, so the keyboard is not told again.
    (let ((composing (said shell "compose-at 4 🥛🥛ab" "frame")))
      #+linux (progn
                (assert-true (saw "caret=42," composing))
                (assert-true (saw "text=" composing))
                (assert-false (saw "text=🥛" composing)))
      #-linux (assert-false (saw "keyboard show" composing))
      (assert-false (saw "value=🥛" (said shell "dump"))))
    (assert-false (saw "text=に" (said shell "compose にほん" "frame")))
    (assert-true (saw "text=日本" (said shell "commit 日本" "frame")))
    (let ((copied (said shell "chord a" "frame" "chord c" "frame")))
      (assert-true (saw "sel=0,2 " copied))
      (assert-true (saw "clipboard set 日本" copied)))
    (assert-true (saw "text=日本日本" (said shell "key backspace" "frame" "chord v" "chord v" "frame")))
    (assert-true (saw "text=Eggs" (said shell "set role:text-field Eggs" "frame")))
    (assert-true (saw "keyboard hide" (said shell "press Open a window from the REPL" "frame")))))

(define-test a-shell-is-asked-for-an-image-a-haptic-and-a-file ()
  (with-shell (shell)
    (assert-true (saw "image 0 0,0 4x2" (said shell "create probe 360 240 2" "frame")))
    ;; A paragraph is broken where the shell says a line ends.
    (assert-true (saw "at 24,158 312x28" (said shell "dump")))
    ;; Kept clear of the status bar and the sides.
    (assert-true (saw "label=Picture value= flags=1 at 44,71 "
                      (said shell "insets 47 10 34 20 0" "frame" "dump")))
    (assert-true (saw "label=Picture value= flags=1 at 24,24 "
                      (said shell "insets 0 0 0 0 0" "frame" "dump")))
    (assert-true (saw "haptic success" (said shell "tap Buzz" "frame")))
    (assert-true (saw "choose-file 1 open" (said shell "tap Choose" "frame")))
    (assert-true (saw "value=/tmp/notes/café.md"
                      (said shell "chosen /tmp/notes/café.md" "frame" "dump")))))

(define-test an-apps-picture-and-font-are-read-by-the-shell-from-where-it-says ()
  (with-shell (shell)
    (flet ((resources (directory)
             (format nil "resources ~a"
                     (namestring (asdf:system-relative-pathname "almighty-bolt" directory)))))
      ;; Where the files are not, the app cannot be made.
      (let ((*error-output* (make-broadcast-stream)))
        (assert-true (saw "host 0" (said shell (resources "native/")
                                         "create files 360 240 2"))))
      (let ((read (said shell (resources "examples/bundle/") "create files 360 240 2" "frame"
                        "dump")))
        (assert-true (saw "image-read logo@2x.png 192x192" read))
        (assert-true (saw "font-register DejaVuSansMono-Oblique.ttf" read))
        (assert-true (saw "image 0 0,0 192x192" read))
        ;; Of two pixels a point, as its name says, and the family is what the shell called it.
        (assert-true (saw "label=Picture value= flags=1 at 24,24 96x96" read))
        (assert-true (saw "value=DejaVuSansMono-Oblique " read))))))

(define-test a-shell-is-the-clock-only-until-the-runtime-is-shut-down ()
  (let ((before clock:*time-source*))
    (with-shell (shell)
      (assert-false (eq before clock:*time-source*))
      ;; As a second view does, which starts the runtime again.
      (api:runtime-init (fake:make-fake-native))
      (driver:finish shell)
      (assert-eq before clock:*time-source*))))

(define-test a-shells-screen-reader-is-told-each-widgets-id ()
  (with-shell (shell)
    (let ((read (said shell "create counter 360 160 2" "frame" "dump")))
      (assert-true (saw "label=Count value= " read))
      (assert-true (saw " id=count-button" read))
      (assert-true (saw " id=count" (lines-with "value=0" read))))))

(define-test what-the-system-shows-over-an-app-is-asked-for-and-answered ()
  (with-shell (shell)
    (said shell "create panels 360 480 2" "frame")
    (flet ((answer (&rest commands)
             ;; What the app's label says once COMMANDS are done.
             (let ((read (apply #'said shell (append commands '("frame" "dump")))))
               (first (lines-with "id=answer" read)))))
      (assert-true (saw "photo 1" (said shell "tap Photo" "frame")))
      (assert-true (search "value=\"/tmp/picture.png\"" (answer "chosen /tmp/picture.png")))
      (assert-true (saw "share text=Bread url=https://example.com/" (said shell "tap Share" "frame")))
      (assert-true (search "value=shared " (answer)))
      (assert-true (saw "alert 2 title=Delete it? message=It is gone for good. destructive=1 buttons=Keep|Delete"
                        (said shell "tap Alert" "frame")))
      (assert-true (search "value=\"delete\"" (answer "chosen 1")))
      (assert-true (saw "pick-date 3 on 2026 12 29" (said shell "tap Date" "frame")))
      (assert-true (search "value=(2027 3 4) " (answer "chosen 2027-03-04")))
      (assert-true (saw "web-sign-in 4 url=https://example.com/sign-in scheme=boltsample"
                        (said shell "tap Sign in" "frame")))
      (assert-true (search "value=\"boltsample:done?code=1\""
                           (answer "chosen boltsample:done?code=1")))
      ;; Cancelled, nothing comes back and it can be asked for again.
      (said shell "tap Alert" "frame")
      (assert-true (search "value=\"boltsample:done?code=1\"" (answer "cancelled")))
      (assert-true (saw "alert 6 " (said shell "tap Alert" "frame"))))))

(define-test code-pushed-to-a-running-app-is-taken-up-with-its-state-kept ()
  (with-shell (shell)
    (said shell "create reloadable 360 160 2" "frame" "tap Count" "frame")
    (flet ((read-after (&rest commands)
             (apply #'said shell (append commands '("frame" "dump")))))
      ;; A file that does not load changes nothing, and is not tried again.
      (let ((read (read-after "push native/test/scripts/reload/2-broken.lisp" "reload")))
        (assert-true (saw "reload 0" read))
        (assert-true (search "value=1 " (first (lines-with "id=count" read)))))
      (assert-true (saw "reload 0" (said shell "reload")))
      (let ((read (read-after "push native/test/scripts/reload/1-newer.lisp" "reload")))
        (assert-true (saw "reload 1" read))
        (assert-true (search "1 so far" (first (lines-with "id=count" read)))))
      (let ((read (read-after "tap Count two")))
        (assert-true (search "3 so far" (first (lines-with "id=count" read)))))
      (assert-true (saw "reload 0" (said shell "reload"))))))

