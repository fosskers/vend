(defpackage know/tests
  (:use :cl :know))

(in-package :know/tests)

(deftest basic-assertions
  "Simple assertions."
  (is (= 1 1))
  ;; As many arguments as you want.
  (is (= 1 1 1))
  ;; Expressions can be arbitrarily complicated.
  (is (= (+ 1 1) (- 3 1)))
  ;; Doesn't need to be a multi-arg comparison.
  (is (evenp (+ 1 1))))

(deftest conditions
  "Sometimes you want to prove that a certain operations fails."
  (is (fails? (error "ack")))
  (is (not (fails? (+ 1 1)))))

(deftest type-checks
  "Sometimes you care about the type of a result, not its value."
  (is (type? string (string-upcase "hello")))
  (is (not (type? string 1.0))))

(deftest nesting
  "`is' can be detected even when nested under other forms like `let'."
  (let ((foo (+ 1 1)))
    (is (= foo 2))
    (is (evenp foo)))
  (multiple-value-bind (a b) (values 1 2)
    (is (= 1 a))
    (is (= 2 b))))

#+nil
(run-tests)
