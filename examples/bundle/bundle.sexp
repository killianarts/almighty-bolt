(:bolt-bundle 1
 :name "Bolt Sample"
 :id "com.almightylisp.boltsample"
 :version "1.0.0"
 :build 1
 :description "A sample app for almighty-bolt's bundler"
 :publisher "almighty-bolt"
 :system "almighty-bolt-bundle-sample"
 :entry "almighty-bolt-bundle-sample/app:make-sample"
 :window (:width 420
          :height 420)
 :icon "icon.png"
 :icon-background "#2350B4"
 :assets ("assets/")
 :macos (:category "public.app-category.developer-tools")
 :linux (:summary "A sample app for almighty-bolt's bundler"
         :categories ("Utility")
         :project-license "MIT"))
