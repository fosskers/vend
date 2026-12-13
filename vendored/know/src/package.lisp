(defpackage know
  (:use :cl)
  ;; Functions
  (:export #:run-tests)
  ;; Macros
  (:export #:deftest #:is #:fails? #:type?)
  (:documentation "Simple unit testing."))

(in-package :know)

;; --- Globals --- ;;

(defparameter *registered-tests* (make-hash-table)
  "All registered tests. Keyed on the name of the module (package) associated
  with the tests being registered.")

#+nil
*registered-tests*

;; --- Types --- ;;

(defstruct assertion-failure
  "An ordinary assertion failed."
  (expected nil :type list)
  results)

(defstruct condition-signaled
  "A condition was signaled during the execution of a test assertion."
  (expected nil :type list)
  condition)

(defstruct non-condition
  "We expected a condition but didn't get one."
  (expected nil :type list)
  results)

(defstruct type-mismatch
  "Some expression did not evaluate to an expected type."
  (expected nil :type list)
  results
  type)

(defstruct success
  "A successful test."
  (original nil :type list))

(defstruct test-results
  "The collected results of all `is' statements under a `deftest'."
  (fname ""    :type string)
  (results nil :type list))

;; --- Helpers --- ;;

(defun function? (x)
  "Does the given symbol reference a callable function?"
  (or (functionp x)
      (and (symbolp x)
           (fboundp x)
           (not (macro-function x))
           (not (special-operator-p x)))))

(defun into-keyword (s)
  "Turn anything stringy or symboly into a keyword."
  (etypecase s
    (keyword s)
    (string (intern (string-upcase s) "KEYWORD"))
    (symbol (intern (symbol-name s) "KEYWORD"))))

(defun report (failure)
  "Pretty-printing a failure case."
  (etypecase failure
    (condition-signaled
     (format t "original: ~s~%" (condition-signaled-expected failure))
     (format t "  result: ~a~%" (condition-signaled-condition failure)))
    (assertion-failure
     (format t "original: ~s~%" (assertion-failure-expected failure))
     (loop :for quoted :in (cdr (assertion-failure-expected failure))
           :for calculated :in (assertion-failure-results failure)
           :for i :from 0 :below (length (assertion-failure-results failure))
           :do (format t "[~a] ~s~%" i quoted)
               (format t "==> ~s~%" calculated)))
    (non-condition
     (format t "original: ~s~%" (non-condition-expected failure))
     (format t "  result: ~s~%" (non-condition-results failure)))
    (type-mismatch
     (format t "original: ~s~%" (type-mismatch-expected failure))
     (format t "  result: ~s~%" (type-mismatch-results failure))
     (format t "    type: ~a~%" (type-mismatch-type failure)))))

;; --- Macros --- ;;

(defmacro type? (type statement)
  "True if a given statement evaluates to an expected type. `values' of NIL,
the real result, and its type otherwise.

(type? float (+ 1 1.0))
=> T"
  `(let ((res ,statement))
     (typecase res
       (,type t)
       (t (values nil res (type-of res))))))

#+nil
(type? float (+ 1 1.0))
#+nil
(type? string (+ 1 1.0))

(defmacro fails? (statement &key on)
  "True if its inner expression signals a condition, `values' of NIL and the
real result otherwise. With `:on' you can specify a specific condition to match
against.

(fails? (/ 5 0) :on division-by-zero)
=> T"
  (cond ((not (null on))
         `(handler-case (let ((res ,statement))
                          (values nil res))
            (,on (c)
              (declare (ignore c))
              t)
            (error (c)
              (values nil c))))
        (t `(handler-case (let ((res ,statement))
                            (values nil res))
              (error (c)
                (declare (ignore c))
                t)))))

#+nil
(fails? (/ 5 0))
#+nil
(fails? (error "ah") :on division-by-zero)

(defmacro is (statement)
  "Make some assertion about a Lisp expression."
  (when (not (listp statement))
    (error "~a is not an s-expression" statement))
  (let ((op   (car statement))
        (args (cdr statement)))
    (cond
      ;; NOTE: 2026-12-11 This special detection of my macros fails if there is
      ;; a `not' in front of the main operator, but in that case it falls to the
      ;; catch-all branch at the bottom, and still behaves reasonably with
      ;; respect to condition handling, etc.
      ;;
      ;; Special handling for my `fails?' macro.
      ((eq 'fails? op)
       `(multiple-value-bind (failed? res) ,statement
          (cond (failed? t)
                (t (values nil (make-non-condition :expected (quote ,statement) :results res))))))
      ;; Special handling for my `type?' macro.
      ((eq 'type? op)
       `(handler-case (multiple-value-bind (passed? res type) ,statement
                        (cond (passed? t)
                              (t (values nil (make-type-mismatch :expected (quote ,statement)
                                                                 :results res
                                                                 :type type)))))
          (error (c)
            (values nil (make-condition-signaled :expected (quote ,statement) :condition c)))))
      ;; For ergonomics we want to be able to show the user what the arguments
      ;; of their comparison actually evaluated to, but we can only do that if
      ;; the operator is an actual function we can call after evaluating the
      ;; arguments separately.
      ((not (function? op)) (error "Macros are not allowed at the top-level of `is`."))
      ;; A regular function.
      (t `(handler-case (let* ((each (list ,@args))
                               (res  (apply #',op each)))
                          (cond ((not res)
                                 (values nil (make-assertion-failure :expected (quote ,statement)
                                                                     :results each)))
                                (t res)))
            (error (c)
              (values nil (make-condition-signaled :expected (quote ,statement) :condition c))))))))

(defmacro deftest (name doc-or-test &rest statements)
  "Define a set of unit tests."
  (let ((name-str (symbol-name name)))
    (multiple-value-bind (docstring statements)
        (cond ((stringp doc-or-test) (values doc-or-test statements))
              (t (values "" (cons doc-or-test statements))))
      `(progn
         (defun ,name ()
           ,docstring
           (let ((results '()))
             ,@(loop :for statement :in statements
                     :collect (cond ((and (listp statement)
                                          (or (eq 'let (car statement))
                                              (eq 'let* (car statement))))
                                     `(,(car statement) ,(cadr statement)
                                       ,@(loop :for sub :in (cddr statement)
                                               :collect `(multiple-value-bind (passed? res) ,sub
                                                           (cond (passed? (push (make-success :original (quote ,(cadr sub))) results))
                                                                 (t (push res results)))))))
                                    ((and (listp statement)
                                          (eq 'multiple-value-bind (car statement)))
                                     `(,(nth 0 statement)
                                       ,(nth 1 statement)
                                       ,(nth 2 statement)
                                       ,@(loop :for sub :in (cdddr statement)
                                               :collect `(multiple-value-bind (passed? res) ,sub
                                                           (cond (passed? (push (make-success :original (quote ,(cadr sub))) results))
                                                                 (t (push res results)))))))
                                    (t `(multiple-value-bind (passed? res) ,statement
                                          (cond (passed? (push (make-success :original (quote ,(cadr statement))) results))
                                                (t (push res results)))))))
             (make-test-results :fname ,name-str :results (reverse results))))
         (let* ((pkg    (into-keyword (package-name *package*)))
                (namekw (into-keyword ,name-str)))
           (setf (getf (gethash pkg know::*registered-tests*) namekw) #',name))))))

(defun run-tests (&rest packages)
  "Runs all all tests associated with given package names and prints their
results. If no package names are specified, uses the current package. Yields T
if everything passed, NIL otherwise."
  (let ((pkgs  (or packages (list (into-keyword (package-name *package*)))))
        (total  0)
        (passed 0)
        (fails  '()))
    (dolist (pkg pkgs)
      (let ((tests (gethash pkg *registered-tests*)))
        ;; NOTE: 2026-12-09 `deftest` registers its internal function within the
        ;; global registry in reverse order; this is simply a side-effect of how
        ;; `getf` works with plists. To restore the original testing order, we
        ;; reverse the whole list after fetching it, then be careful about the
        ;; order of the fun and key, as it's as if we are now iterating through
        ;; the plist backwards.
        (loop :for (fun key) :on (reverse tests) :by #'cddr
              :do (let* ((res (funcall fun))
                         (qualified-fname (format nil "~a::~a" pkg (test-results-fname res))))
                    (format t "--- ~a~%" qualified-fname)
                    (dolist (test (test-results-results res))
                      (incf total)
                      (etypecase test
                        (success
                         (format t "  OK : ~s~%" (success-original test))
                         (incf passed))
                        (assertion-failure
                         (format t "FAIL : ~s~%" (assertion-failure-expected test))
                         (push (cons qualified-fname test) fails))
                        (condition-signaled
                         (format t "FAIL : ~s~%" (condition-signaled-expected test))
                         (push (cons qualified-fname test) fails))
                        (non-condition
                         (format t "FAIL : ~s~%" (non-condition-expected test))
                         (push (cons qualified-fname test) fails))
                        (type-mismatch
                         (format t "FAIL : ~s~%" (type-mismatch-expected test))
                         (push (cons qualified-fname test) fails))))))))
    (when (not (null fails))
      (format t "~%")
      (format t "=== Failure Summary~%")
      (dolist (fail (reverse fails))
        (etypecase (cdr fail)
          (assertion-failure  (format t "--- ~a (Assertion Failure)~%"  (car fail)))
          (condition-signaled (format t "--- ~a (Condition Signaled)~%" (car fail)))
          (non-condition      (format t "--- ~a (Unexpected Success)~%" (car fail)))
          (type-mismatch      (format t "--- ~a (Type Mismatch)~%"      (car fail))))
        (report (cdr fail))
        (format t "~%")))
    (format t "Total: ~a | Passed: ~a | Failed: ~a~%" total passed (- total passed))
    (null fails)))

#+nil
(run-tests)
