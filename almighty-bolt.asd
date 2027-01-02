;;; The desktop library is SBCL's: CFFI and SB-ALIEN calls into each system, and SBCL's own hooks for
;;; hot reload. ECL builds the core that has no platform in it, which iOS and Android run compiled
;;; ahead of time (src/compat.lisp is what the core asks of either). Another Lisp gets as far as the
;;; first file that reads a constant at read time and fails with an error about an unbound variable;
;;; this says why, first.
#-(or sbcl ecl)
(error "almighty-bolt runs on SBCL (and its core on ECL), and this is ~a. In Sly, M-x sly starts your default Lisp, and C-u M-x sly asks which."
       (lisp-implementation-type))

(defsystem "almighty-bolt"
  :version "0.6.0"
  :description "A GUI library for Common Lisp: the platform, the renderer, text and layout, and the immediate-mode ui"
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@almightylisp.com>"
  :license "MIT"
  :pathname "src"
  :serial t
  ;; The core that ECL builds calls into C with code written in place, and needs no CFFI.
  ;; :feature (:not :ecl), not #-ecl (vend runs on ECL and reads past it) or :feature :sbcl (vend
  ;; runs with no features set and skips positive feature guards).
  :depends-on ((:feature (:not :ecl) "cffi"))
  :components ((:file "compat")
               (:file "clock")
               (:file "ring")
               (:file "identity")
               (:file "resources")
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
               (:file "sources" :if-feature :sbcl)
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
                  :if-feature (:and :darwin :sbcl)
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
                  :if-feature (:and :win32 :sbcl)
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
                  :if-feature (:and :linux :sbcl)
                  :components
                  ((:file "posix")
                   (:file "image-file")
                   (:file "ui-queue")
                   (:file "wayland")
                   (:file "xkb")
                   (:file "clipboard")
                   (:file "ime")
                   (:file "window")
                   (:file "dbus")
                   (:file "portal")
                   (:file "atspi")))))
               (:module "text"
                :serial t
                :components
                ((:file "utf16")
                 (:file "utf8")
                 (:file "common")
                 (:file "core-foundation" :if-feature (:and :darwin :sbcl))
                 (:file "font" :if-feature (:and :darwin :sbcl))
                 (:file "line" :if-feature (:and :darwin :sbcl))
                 (:file "glyph-raster" :if-feature (:and :darwin :sbcl))
                 (:module "directwrite"
                  :serial t
                  :if-feature (:and :win32 :sbcl)
                  :components
                  ((:file "dwrite")
                   (:file "font")
                   (:file "line")
                   (:file "glyph-raster")))
                 (:module "pango"
                  :serial t
                  :if-feature (:and :linux :sbcl)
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
                 (:file "metal-shader")
                 (:file "glsl-shader")
                 (:file "atlas")
                 (:file "image-file" :if-feature (:and :darwin :sbcl))
                 (:module "gl"
                  :serial t
                  :if-feature (:and :linux :sbcl)
                  :components
                  ((:file "device")
                   (:file "rect-pipeline")
                   (:file "glyph-atlas")
                   (:file "image-atlas")
                   (:file "renderer")))
                 (:module "d3d11"
                  :serial t
                  :if-feature (:and :win32 :sbcl)
                  :components
                  ((:file "device")
                   (:file "rect-pipeline")
                   (:file "glyph-atlas")
                   (:file "image-atlas")
                   (:file "renderer")))
                 (:module "metal"
                  :serial t
                  :if-feature (:and :darwin :sbcl)
                  :components
                  ((:file "device")
                   (:file "target")
                   (:file "glyph-atlas")
                   (:file "image-atlas")
                   (:file "rect-pipeline")
                   (:file "renderer")))
                 ;; Text drawn with a renderer, and the context that joins them: there where one is.
                 (:file "draw-text" :if-feature (:and :sbcl (:or :darwin :win32 :linux)))
                 (:file "host-context" :if-feature (:and :sbcl (:or :darwin :win32 :linux)))))
               ;; The host joins the platform, the text engine and the renderer,
               ;; so it loads after all three.
               (:module "macos-host"
                :pathname "platform/macos"
                :if-feature (:and :darwin :sbcl)
                :components
                ((:file "host")))
               (:module "windows-host"
                :pathname "platform/windows"
                :if-feature (:and :win32 :sbcl)
                :components
                ((:file "host")))
               (:module "linux-host"
                :pathname "platform/linux"
                :if-feature (:and :linux :sbcl)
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
                 (:file "physics")
                 (:file "widgets")
                 (:file "animate")
                 (:file "edit-bar")
                 (:file "text-widgets")
                 (:file "overlays")
                 (:file "navigation")
                 (:file "menu-bar")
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
                 (:file "semantics")))
               ;; How a program or an agent looks at an app and works it.
               (:module "machine"
                :serial t
                :components
                ((:file "png")
                 (:file "protocol")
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

(defsystem "almighty-bolt/release"
  :description "How a delivered desktop app is saved and started; in the app's core"
  :depends-on ("almighty-bolt")
  :pathname "src/release"
  :components ((:file "release")))

(defsystem "almighty-bolt/bundle"
  :description "The bundler: an app described by a bundle.sexp made into each system's deliverable (scripts/bundle.lisp)"
  :depends-on ("almighty-bolt")
  :pathname "src/bundle"
  :serial t
  :components ((:file "manifest")
               (:file "files")
               (:file "core")
               (:file "icons")
               (:file "macos")
               (:file "pe")
               (:file "windows")
               (:file "linux")
               (:file "mobile")
               (:file "xcode")
               (:file "ios")
               (:file "android")
               (:file "ci")
               (:static-file "ci-template.yml")
               (:file "doctor")
               (:file "cli")))

(defsystem "almighty-bolt/mobile"
  :description "The layer between the library and a phone's native shell (native/include/bolt_mobile.h)"
  :depends-on ("almighty-bolt")
  :pathname "src/mobile"
  :serial t
  :components ((:file "native")
               (:file "text")
               (:file "context")
               (:file "host")
               (:file "c-api")))

;; Apart from the rest, as it is C written into Lisp that only ECL compiles, and only for a library
;; that native/build.lisp makes, which says where the header it includes is.
(defsystem "almighty-bolt/mobile-c"
  :description "What calls the callbacks of native/include/bolt_mobile.h, for ECL"
  :depends-on ("almighty-bolt/mobile")
  :pathname "src/mobile"
  :components ((:file "native-c")))

(defsystem "almighty-bolt/mobile-test-apps"
  :description "The example apps that the C harness in native/test opens through bolt_mobile.h"
  :depends-on ("almighty-bolt/mobile" "almighty-bolt-examples")
  :pathname "native/test"
  :components ((:file "apps")))

(defsystem "almighty-bolt/mobile-harness"
  :description "The static library that the C harness in native/test links: the C side and the apps"
  :depends-on ("almighty-bolt/mobile-c" "almighty-bolt/mobile-test-apps"))

(defsystem "almighty-bolt/mobile-sample"
  :description "The Lisp of the phone sample apps (native/ios and native/android build.sh)"
  :depends-on ("almighty-bolt/mobile-c" "almighty-bolt-examples" "almighty-bolt-7guis/apps")
  :pathname "native/sample"
  :components ((:file "apps")))

(defsystem "almighty-bolt/test-support"
  :description "What the tests of apps and design systems share: a context with text that is easy to count, an app shown in it and worked, and what every style has to do"
  :depends-on ("almighty-bolt" "almighty-bolt/mobile" "lisp-unit2")
  :pathname "t/support"
  :serial t
  :components ((:file "fake-context")
               (:file "screen")
               (:file "style-checks")
               (:file "fake-native")
               (:file "mobile-driver")))

(defsystem "almighty-bolt/tests"
  ;; Integration tests, against the real operating system, text engine and GPU.
  ;; flexi-streams is not used here. cl-unicode (lisp-unit2 -> cl-interpol ->
  ;; cl-unicode) generates its source files with it on first load, and vend
  ;; only finds it if some system names it.
  :depends-on ("almighty-bolt" "almighty-bolt/test-support" "almighty-bolt-almighty" "almighty-bolt-examples"
               "almighty-bolt/mobile-test-apps" (:feature :sbcl "almighty-bolt/bundle")
               (:feature :sbcl "almighty-bolt-bundle-assistant")
               "lisp-unit2" "flexi-streams" (:feature :sbcl "sb-introspect")
               (:feature (:and :sbcl :linux) "sb-bsd-sockets"))
  :components ((:module "t"
                :serial t
                :components
                ((:file "app")
                 (:file "mobile")
                 (:file "mobile-abi")
                 (:file "bundle" :if-feature :sbcl)
                 (:file "assistant" :if-feature :sbcl)
                 (:module "ui"
                  :serial t
                  :components
                  ((:file "widgets")))
                 (:module "platform"
                  :serial t
                  :if-feature (:and :darwin :sbcl)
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
                  :if-feature :sbcl
                  :components
                  ((:file "line")
                   (:file "glyph-raster")))
                 (:module "render"
                  :serial t
                  :if-feature :sbcl
                  :components
                  ((:file "renderer")
                   (:file "draw-text"))))))
  :perform (test-op (o s)
                    ;; Run every test package, then fail the build (and so
                    ;; `make test`) if any test failed or signalled an error.
                    (let* ((results
                             (loop :for package :in '(:almighty-bolt/t/app
                                                      :almighty-bolt/t/mobile
                                                      :almighty-bolt/t/mobile-abi
                                                      :almighty-bolt/t/ui/widgets
                                                      #+sbcl :almighty-bolt/t/bundle
                                                      #+sbcl :almighty-bolt/t/assistant
                                                       #+(and darwin sbcl) :almighty-bolt/t/platform/macos/objc
                                                       #+(and darwin sbcl) :almighty-bolt/t/platform/macos/image
                                                       #+(and darwin sbcl) :almighty-bolt/t/platform/macos/text-input
                                                       #+(and darwin sbcl) :almighty-bolt/t/platform/macos/ns-event
                                                       #+(and darwin sbcl) :almighty-bolt/t/platform/macos/pasteboard
                                                       #+(and darwin sbcl) :almighty-bolt/t/platform/macos/file-panel
                                                       #+sbcl :almighty-bolt/t/text/line
                                                       #+sbcl :almighty-bolt/t/text/glyph-raster
                                                       #+sbcl :almighty-bolt/t/render/renderer
                                                       #+sbcl :almighty-bolt/t/render/draw-text)
                                   :collect (uiop:symbol-call :lisp-unit2 :run-tests
                                                              :package package)))
                           (bad (loop :for db :in results
                                      :append (uiop:symbol-call :lisp-unit2 :failed db)
                                      :append (uiop:symbol-call :lisp-unit2 :errors db))))
                      (dolist (db results)
                        (uiop:symbol-call :lisp-unit2 :print-summary db))
                      (when bad
                        (error "~d almighty-bolt test~:p failed." (length bad))))))
