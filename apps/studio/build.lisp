(require :asdf)
;; The whole repository (two folders up from this file), as the Makefile's registry: the studio
;; needs the library, the GUI and theme designers, and vendored/, which are all outside apps/studio/.
(asdf:initialize-source-registry
 `(:source-registry
   (:tree ,(merge-pathnames "../../" (uiop:pathname-directory-pathname *load-truename*)))
   :ignore-inherited-configuration))
(asdf:load-system "almighty-bolt-studio")
