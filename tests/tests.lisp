(defpackage vend/tests
  (:use :cl :know)
  (:local-nicknames (:v :vend)))

(in-package :vend/tests)

(deftest asd-dependency-extraction
  "The `:depends-on' line can hold a variety of shapes, more than just a simple
  list of dependencies as keywords."
  (let ((ff '(asdf:defsystem float-features
              :depends-on (:trivial-features
                           :documentation-utils
                           (:feature :dotcl (:require :dotcl-float))))))
    (is (equal '(:trivial-features :documentation-utils)
               (vend::depends-from-system ff))))
  (let ((jzon '(defsystem #:com.inuoe.jzon
                :depends-on (#:closer-mop
                             #:flexi-streams
                             (:feature (:not :ecl) #:float-features)
                             #:trivial-gray-streams))))
    (is (equal '(:closer-mop :flexi-streams :float-features :trivial-gray-streams)
               (vend::depends-from-system jzon :features '(:sbcl))))
    (is (equal '(:closer-mop :flexi-streams :trivial-gray-streams)
               (vend::depends-from-system jzon :features '(:ecl))))))

#+nil
(run-tests)
