;;;; kernel/tests/branches/definers.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The branches of the module definers that no other test reaches.
;;;; Covers definers/defs, definers/defun and definers/fragl.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite definers-branches
  :parent branches
  :documentation "The branches of the module definers.")

(deftest definition-by-the-name-of-a-function
    (:suite definers-branches
     :claim "DEFS-1 makes a macro for a body that is a symbol, and a function for another"
     :tags (defs-1))
  (flet ((definition (body &rest others)
           (let ((form (apply #'defs-1 'operator '(x) "What it does." body others)))
             (list (first form) (second form)))))
    (expect-equal '(defmacro operator) (definition 'body '(optimized x) nil nil nil))
    (expect-equal '(defmacro operator) (definition 'body '(optimized x) t nil nil))
    (expect-equal 'operator (second (definition '(body x) '(optimized x) nil nil nil)))))

(deftest functions-without-a-symbol-for-a-name
    (:suite definers-branches
     :claim "DEFUN of a SETF function works, and has no optimizer to take away"
     :tags (undefine-optimizable-series-fn))
  (expect-equal '(setf second-of) (undefine-optimizable-series-fn '(setf second-of)))
  (expect-equal '(1 2)
                (both-ways-after '(defun (setf second-of) (new old) (list new old))
                                 '(funcall #'(setf second-of) 1 2))))

(deftest declaration-beside-a-docstring
    (:suite definers-branches
     :claim "DEFUN hands DEFS the docstring of a function with its IGNORE, and both end up in the right place"
     :tags (defs-1 defun))
  (expect-equal '(operator (x) "What it does." (declare (ignore x)))
                (subseq (rest (defs-1 'operator '(x) '("What it does." declare (ignore x))
                                '(body) nil nil nil nil))
                        0 4))
  (expect-equal '(6 "The sum.")
                (list (both-ways-after '(defun sum-of-the-first (numbers others)
                                         "The sum."
                                         (declare (optimizable-series-function)
                                                  (type (series integer) numbers)
                                                  (ignore others))
                                         (collect-sum numbers))
                                       '(sum-of-the-first #Z(1 2 3) 0))
                      (documentation 'sum-of-the-first 'function))))

(deftest optimizable-function-of-a-variable
    (:suite definers-branches
     :claim "an optimizable function can give an input back"
     :tags (defun))
  (expect-equal '((3 4) (3 4))
                (both-ways-after '(defun two-of-the-same (x)
                                   (declare (optimizable-series-function 2))
                                   (values x x))
                                 '(multiple-value-bind (a b) (two-of-the-same #Z(3 4))
                                   (list (collect a) (collect b)))))
  (fixed-fault nil '(3 4)
               '(progn
                 (defun same-series (x)
                   (declare (optimizable-series-function))
                   x)
                 (eval '(collect (same-series #Z(3 4)))))
               "optimizable functions whose last form is a variable")
  ;; An expression that comes to a constant or a variable is one more case of it.
  (dolist (form '((let ((a #Z(3 4))) 7) (let ((a #Z(3 4)) (b 7)) b)))
    (fixed-fault nil 7 form
                 "optimizable functions whose last form is a variable")))

(deftest fragments-with-types-and-limits
    (:suite definers-branches
     :claim "*FRAGL-1 fills in *TYPE* and *LIMIT* where the fragment has them"
     :tags (*fragl-1))
  (let ((*optimize-series-expressions* t) (*type* 'integer) (*limit* 5))
    (loop for (stuff filled) in '(((((a)) *type* *limit*) (((a)) integer 5))
                                  ((((a)) *limit*) (((a)) 5))
                                  ((((a)) *type*) (((a)) integer))
                                  ((((a)) 2) (((a)) 2)))
          do (destructuring-bind (operator (list fragment input)) (*fragl-1 (copy-tree stuff))
               (expect-equal '(apply-literal-frag list a) (list operator list input))
               (expect-equal filled (eval fragment))
               ;; What needs nothing filled in is quoted as it is.
               (expect-equal (equal stuff filled) (eq 'quote (first fragment))))))
  (let ((*optimize-series-expressions* nil))
    (expect-equal t (consp (*fragl-1 (copy-tree '(((a)) ((b)) ((b (series-element-type a)))
                                                  () () () () nil)))))))

(deftest order-of-values
    (:suite definers-branches
     :claim "an optimizable series function returns its values in their order"
     :tags (defun preprocess-body))
  (dolist (example '((((6) 5) (collect (choose-if #'evenp x)) (collect-first x))
                     (((6) (5)) (collect (choose-if #'evenp x)) (collect (choose-if #'oddp x)))
                     (((6) 5 7) (collect (choose-if #'evenp x)) (collect-first x) 7)
                     (((6) 11 (5)) (collect (choose-if #'evenp x)) (collect-sum x)
                      (collect (choose-if #'oddp x)))))
    (destructuring-bind (values . forms) example
      (let ((definition `(defun values-in-order (x)
                           (declare (optimizable-series-function ,(length values)))
                           (values ,@forms))))
        ;; EVAL can expand all of a PROGN before it evaluates any of it, as in Clasp.
        (eval definition)
        (fixed-fault nil values
                     `(progn ,definition
                             (multiple-value-list (values-in-order (scan '(5 6)))))
                     "the order of the values of a series function"))))
  (let ((definition '(defun values-in-order (x)
                      (declare (optimizable-series-function 3))
                      (values (collect-sum x) (collect-length x) (collect-first x)))))
    (eval definition)
    (expect-equal '(11 2 5)
                  (both-ways `(progn ,definition
                                     (multiple-value-list (values-in-order (scan '(5 6)))))))))

(deftest local-definition-of-an-operator
    (:suite definers-branches
     :claim "SLET1 defines a function for its body, and for a macro it gives error 60 as the original does"
     :tags (slet1))
  (let ((form '(slet1 (total (numbers) "The sum." (collect-sum numbers))
                (list (total #Z(1 2))))))
    (expect-equal '(3) (both-ways form)))
  (expect-equal 5 (both-ways '(slet1 () (+ 2 3))))
  (expect-equal 60 (error-number-when-optimized
                    '(slet1 (total-of (numbers) "The sum." (collect-sum numbers) :trigger t)
                      (total-of (scan '(1 2)))))))

(deftest operator-after-a-local-definition
    (:suite definers-branches
     :claim "a name that had an operator has it again after SLET1"
     :tags (slet1))
  (when (classic-p) (skip-trial)) ; that one has no operators to compare
  (let ((operator (find-series-operator 'collect-sum)))
    (expect-equal 2 (optimized '(slet1 (collect-sum (numbers) "The number of them."
                                        (collect-length numbers)
                                        :optimizer `(collect-length ,numbers)
                                        :trigger t)
                                 (collect-sum (scan '(1 2))))))
    (expect-equal 3 (optimized '(collect-sum (scan '(1 2)))))
    (expect-equal t (eq operator (find-series-operator 'collect-sum)))))
