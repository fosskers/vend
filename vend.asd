(defsystem "vend"
  :version "0.4.1"
  :author "Colin Woodbury <colin@fosskers.ca>"
  :license "MPL-2.0"
  :homepage "https://github.com/fosskers/vend"
  :depends-on (:filepaths :simple-graph :transducers)
  :serial t
  :components ((:module "src"
                :components ((:file "package")
                             (:file "config")
                             (:file "registry")
                             (:file "asd")
                             (:file "vend"))))
  :description "Simply vendor your Common Lisp project dependencies.")
