;;;; A pipe to an app's MCP server, for an MCP client that starts its server as a program and speaks
;;;; to it over that program's standard input and output: what nc does, on any system SBCL runs on
;;;; (Windows has no nc). Give the port that START-MCP-SERVER printed:
;;;;
;;;;   sbcl --script scripts/mcp-pipe.lisp 7071
;;;;
;;;; Each line that comes in is sent to 127.0.0.1:PORT, and each line the server answers is written
;;;; out. When the input ends, the server is told so, and the program exits when it has answered.

(require :sb-bsd-sockets)

(defpackage #:almighty-bolt/scripts/mcp-pipe
  (:use #:cl)
  (:local-nicknames (#:sockets #:sb-bsd-sockets)))

(in-package #:almighty-bolt/scripts/mcp-pipe)

(defun port ()
  (let ((port (and (second sb-ext:*posix-argv*)
                   (parse-integer (second sb-ext:*posix-argv*) :junk-allowed t))))
    (unless (and port (< 0 port 65536))
      (format *error-output* "Give the port of the MCP server: sbcl --script scripts/mcp-pipe.lisp 7071~%")
      (sb-ext:exit :code 2))
    port))

(defun main ()
  (let* ((port (port))
         (socket (make-instance 'sockets:inet-socket :type :stream :protocol :tcp)))
    (handler-case (sockets:socket-connect socket (sockets:make-inet-address "127.0.0.1") port)
      (error (condition)
        (format *error-output* "No MCP server answers on 127.0.0.1:~d: ~a~%" port condition)
        (sb-ext:exit :code 1)))
    (let* ((server (sockets:socket-make-stream socket :input t :output t :element-type 'character
                                                      :external-format :utf-8 :buffering :full))
           (input (sb-thread:make-thread
                   (lambda ()
                     ;; What the client says goes to the server, line by line; at its end the
                     ;; server reads the end too, answers what it has, and closes.
                     (ignore-errors
                      (loop :for line = (read-line *standard-input* nil nil)
                            :while line
                            :do (write-line (string-right-trim '(#\Return) line) server)
                                (finish-output server)))
                     (ignore-errors (sockets:socket-shutdown socket :direction :output)))
                   :name "to the server")))
      (declare (ignore input))
      ;; What the server says goes to the client, until the server closes.
      (ignore-errors
       (loop :for line = (read-line server nil nil)
             :while line
             :do (write-line line *standard-output*)
                 (finish-output *standard-output*)))
      (sb-ext:exit :code 0 :abort t))))

(main)
