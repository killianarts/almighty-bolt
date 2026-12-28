;;; The library is SBCL only for now (CFFI calls into AppKit and Metal, and it uses SBCL's own hooks for
;;; hot reload). Another Lisp gets as far as the first file that reads a constant at read time and fails
;;; with an error about an unbound variable; this says why, first.
#-sbcl
(error "almighty-bolt runs on SBCL only, and this is ~a. In Sly, M-x sly starts your default Lisp, and C-u M-x sly asks which."
       (lisp-implementation-type))

(defsystem "almighty-bolt"
  :version "0.4.0"
  :description "A GUI library for Common Lisp: the platform, the renderer, text and layout, and the immediate-mode ui"
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@almightylisp.com>"
  :license "MIT"
  :pathname "src"
  :serial t
  :depends-on ("cffi")
  :components ((:file "clock")
               (:file "ring")
               (:file "event")
               (:file "stats")
               (:file "trace")
               (:file "ring-summary")
               (:file "wheel-lock")
               (:file "text-edit")
               (:file "display-list")
               (:file "image")
               (:file "app-instance")
               (:file "settle")
               (:file "redefinition")
               (:file "kept")
               (:file "sources")
               ;; The host, which runs an app in a window; the platform supplies the window.
               (:file "host")
               (:file "screen-reader")
               (:module "replay"
                :serial t
                :components
                ((:file "script")
                 (:file "player")
                 (:file "recorder")))
               (:module "layout"
                :serial t
                :components
                ((:file "constraints")
                 (:file "box")
                 (:file "flex")))
               (:module "platform"
                :serial t
                :components
                ((:module "macos"
                  :serial t
                  :if-feature :darwin
                  :components
                  ((:file "objc")
                   (:file "main-queue")
                   (:file "ns-event")
                   (:file "app")
                   (:file "window")
                   (:file "accessibility")
                   (:file "view")
                   (:file "pasteboard")
                   (:file "file-panel")))
                 (:module "windows"
                  :serial t
                  :if-feature :win32
                  :components
                  ((:file "win32")
                   (:file "com")
                   (:file "ui-queue")
                   (:file "menu")
                   (:file "ime")
                   (:file "window")
                   (:file "clipboard")
                   (:file "wic")
                   (:file "file-dialog")
                   (:file "uia")))
                 (:module "linux"
                  :serial t
                  :if-feature :linux
                  :components
                  ((:file "posix")
                   (:file "image-file")))))
               (:module "text"
                :serial t
                :components
                ((:file "utf16")
                 (:file "utf8")
                 (:file "common")
                 (:file "core-foundation" :if-feature :darwin)
                 (:file "font" :if-feature :darwin)
                 (:file "line" :if-feature :darwin)
                 (:file "glyph-raster" :if-feature :darwin)
                 (:module "directwrite"
                  :serial t
                  :if-feature :win32
                  :components
                  ((:file "dwrite")
                   (:file "font")
                   (:file "line")
                   (:file "glyph-raster")))
                 (:module "pango"
                  :serial t
                  :if-feature :linux
                  :components
                  ((:file "pango")
                   (:file "font")
                   (:file "line")
                   (:file "glyph-raster")))))
               (:module "render"
                :serial t
                :components
                ((:file "instances")
                 (:file "shader-math")
                 (:file "atlas")
                 (:file "image-file" :if-feature :darwin)
                 (:module "gl"
                  :serial t
                  :if-feature :linux
                  :components
                  ((:file "device")
                   (:file "rect-pipeline")
                   (:file "glyph-atlas")
                   (:file "image-atlas")
                   (:file "renderer")))
                 (:module "d3d11"
                  :serial t
                  :if-feature :win32
                  :components
                  ((:file "device")
                   (:file "rect-pipeline")
                   (:file "glyph-atlas")
                   (:file "image-atlas")
                   (:file "renderer")))
                 (:module "metal"
                  :serial t
                  :if-feature :darwin
                  :components
                  ((:file "device")
                   (:file "target")
                   (:file "glyph-atlas")
                   (:file "image-atlas")
                   (:file "rect-pipeline")
                   (:file "renderer")))
                 (:file "draw-text")
                 (:file "host-context")))
               ;; The host joins the platform, the text engine and the renderer,
               ;; so it loads after all three.
               (:module "macos-host"
                :pathname "platform/macos"
                :if-feature :darwin
                :components
                ((:file "host")))
               (:module "windows-host"
                :pathname "platform/windows"
                :if-feature :win32
                :components
                ((:file "host")))
               (:module "linux-host"
                :pathname "platform/linux"
                :if-feature :linux
                :components
                ((:file "host")))
               (:file "package")
               ;; The ui: the interface is described again every frame, and unchanged layout
               ;; and painting are skipped by comparing what was described.
               (:module "ui"
                :serial t
                :components
                ((:file "hash")
                 (:file "theme")
                 (:file "box")
                 (:file "ui")
                 (:file "style")
                 (:file "widgets")
                 (:file "text-widgets")
                 (:file "overlays")
                 (:file "inspection")
                 (:file "drag")
                 (:file "split")
                 (:file "tree")
                 (:file "dock")
                 (:file "design-surface")
                 (:file "catalogue")
                 (:file "views")
                 (:file "layout")
                 (:file "paint")
                 (:file "immediate")
                 (:file "app-pane")
                 (:file "semantics")
                 (:file "inspector")))
               ;; How a program or an agent looks at an app and works it.
               (:module "machine"
                :serial t
                :components
                ((:file "png")
                 (:file "protocol")
                 (:file "inspector-pane")
                 (:file "host-session")))
               ;; How an app is started, and the face of the library.
               (:file "app")
               (:file "almighty-bolt"))
  :in-order-to ((test-op (test-op "almighty-bolt/tests"))))

(defsystem "almighty-bolt/mcp"
  :description "An MCP server for an open app, on a local socket: an agent sees the screen as a tree, works the app by what things are called, and waits for it. Opt-in; nothing starts it but a call."
  :depends-on ("almighty-bolt" "com.inuoe.jzon" "sb-bsd-sockets")
  :pathname "src/machine"
  :components ((:file "mcp")))

(defsystem "almighty-bolt/emacs"
  :description "The image's side of the bridge to Emacs (emacs/almighty-bolt.el): the studio and a buffer kept in step through the running Lisp, over Sly. Opt-in; nothing happens until Emacs asks."
  :depends-on ("almighty-bolt" "sb-introspect")
  :pathname "src/emacs"
  :components ((:file "bridge")))

(defsystem "almighty-bolt/test-support"
  :description "What the tests of apps and design systems share: a context with text that is easy to count, an app shown in it and worked, and what every style has to do"
  :depends-on ("almighty-bolt" "lisp-unit2")
  :pathname "t/support"
  :serial t
  :components ((:file "fake-context")
               (:file "screen")
               (:file "style-checks")))

(defsystem "almighty-bolt/tests"
  ;; Integration tests, against the real operating system, text engine and GPU.
  ;; flexi-streams is not used here. cl-unicode (lisp-unit2 -> cl-interpol ->
  ;; cl-unicode) generates its source files with it on first load, and vend
  ;; only finds it if some system names it.
  :depends-on ("almighty-bolt" "almighty-bolt/test-support" "almighty-bolt-almighty" "almighty-bolt-examples"
               "almighty-bolt/emacs" "lisp-unit2" "flexi-streams" "sb-introspect")
  :components ((:module "t"
                :serial t
                :components
                ((:file "app")
                 (:file "emacs")
                 (:module "ui"
                  :serial t
                  :components
                  ((:file "widgets")))
                 (:module "platform"
                  :serial t
                  :if-feature :darwin
                  :components
                  ((:module "macos"
                    :serial t
                    :components
                    ((:file "objc")
                     (:file "image")
                     (:file "text-input")
                     (:file "ns-event")
                     (:file "pasteboard")
                     (:file "file-panel")))))
                 (:module "text"
                  :serial t
                  :components
                  ((:file "line")
                   (:file "glyph-raster")))
                 (:module "render"
                  :serial t
                  :components
                  ((:file "renderer")
                   (:file "draw-text"))))))
  :perform (test-op (o s)
                    ;; Run every test package, then fail the build (and so
                    ;; `make test`) if any test failed or signalled an error.
                    (let* ((results
                             (loop :for package :in '(:almighty-bolt/t/app
                                                      :almighty-bolt/t/ui/widgets
                                                      :almighty-bolt/t/emacs
                                                      #+darwin :almighty-bolt/t/platform/macos/objc
                                                      #+darwin :almighty-bolt/t/platform/macos/image
                                                      #+darwin :almighty-bolt/t/platform/macos/text-input
                                                      #+darwin :almighty-bolt/t/platform/macos/ns-event
                                                      #+darwin :almighty-bolt/t/platform/macos/pasteboard
                                                      #+darwin :almighty-bolt/t/platform/macos/file-panel
                                                      :almighty-bolt/t/text/line
                                                      :almighty-bolt/t/text/glyph-raster
                                                      :almighty-bolt/t/render/renderer
                                                      :almighty-bolt/t/render/draw-text)
                                   :collect (uiop:symbol-call :lisp-unit2 :run-tests
                                                              :package package)))
                           (bad (loop :for db :in results
                                      :append (uiop:symbol-call :lisp-unit2 :failed db)
                                      :append (uiop:symbol-call :lisp-unit2 :errors db))))
                      (dolist (db results)
                        (uiop:symbol-call :lisp-unit2 :print-summary db))
                      (when bad
                        (error "~d almighty-bolt test~:p failed." (length bad))))))
