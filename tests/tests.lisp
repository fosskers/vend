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

;; TODO: 2026-12-14 Remove this if/when I have a more generalized CLI lib.
(deftest cli-flag-extraction
  "Without a generalized library, this is a manual process."
  (multiple-value-bind (focii features)
      (vend::extra-get-args '("foo" "bar"))
    (is (equal focii '("foo" "bar")))
    (is (equal features '())))
  (multiple-value-bind (focii features)
      (vend::extra-get-args '("--features" "baz" "apples"))
    (is (equal focii '()))
    (is (equal features '(:baz :apples))))
  (multiple-value-bind (focii features)
      (vend::extra-get-args '("foo" "bar" "--features" "baz" "apples"))
    (is (equal focii '("foo" "bar")))
    (is (equal features '(:baz :apples)))))

#+nil
(know:run-tests)
