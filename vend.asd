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
  :description "Simply vendor your Common Lisp project dependencies."
  :in-order-to ((test-op (test-op :vend/tests))))

(defsystem "vend/tests"
  :depends-on (:vend :know)
  :components ((:module "tests" :components ((:file "tests"))))
  :description "Test system for vend"
  :perform (test-op (op c) (symbol-call :know :run-tests :vend/tests)))
