(defsystem "know"
  :version "0.0.0"
  :author "Colin Woodbury <colin@fosskers.ca>"
  :license "MPL-2.0"
  :homepage "https://github.com/fosskers/know"
  :depends-on ()
  :serial t
  :components ((:module "src" :components ((:file "package"))))
  :description "Simple unit testing."
  :in-order-to ((test-op (test-op :know/tests))))

(defsystem "know/tests"
  :depends-on (:know)
  :components ((:module "tests" :components ((:file "tests"))))
  :description "Test system for know"
  :perform (test-op (op c) (symbol-call :know :run-tests :know/tests)))
