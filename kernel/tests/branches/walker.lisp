;;;; kernel/tests/branches/walker.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The branches of the module walker that no other test reaches.
;;;; Covers walker/walk.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite walker-branches
  :parent branches
  :documentation "The branches of the module walker.")

(deftest call-of-a-lambda-expression
    (:suite walker-branches
     :claim "a form whose operator is a LAMBDA expression works in a series expression"
     :tags (my-lambda-macro m-&-r1 my-macroexpand))
  (expect-equal '(3 6) (both-ways '(let ((x #Z(1 2))) (list (collect-sum x) ((lambda (y) (* y 2)) 3)))))
  (fixed-fault nil '(3 10)
               '(let ((x #Z(1 2))) (list (collect-sum x) ((lambda (&optional (y 5)) (* y 2)))))
               "LAMBDA forms with more than required parameters")
  (fixed-fault nil '((1) (2))
               '(collect (map-fn t (lambda (a) ((lambda (&rest y) y) a)) #Z(1 2)))
               "LAMBDA forms with more than required parameters")
  (expect-equal 'refused
                (handler-case (optimized '(let ((x #Z(1 2)))
                                            (list (collect-sum x) ((lambda ((y)) y) 1))))
                  (error () 'refused))))

(deftest special-form-without-a-template
    (:suite walker-branches
     :claim "a special form that the walker doesn't know is violation 6"
     :tags (m-&-r1 not-expr-like-special-form-p))
  (expect-equal '(((1 2) 3) 6)
                (multiple-value-list
                 (with-violation-number
                  '(let ((x #Z(1 2))) (list (collect x) (load-time-value 3)))))))

(deftest setq-of-nothing
    (:suite walker-branches
     :claim "SETQ without variables is NIL in a series expression too"
     :tags (my-setq-macro))
  (expect-equal '(3 nil) (both-ways '(let ((x #Z(1 2))) (list (collect-sum x) (setq))))))

(deftest special-forms-in-an-expression
    (:suite walker-branches
     :claim "special forms work as they are inside a series expression"
     :tags (m-&-r1))
  (expect-equal '(3 (1 2))
                (both-ways '(let ((x #Z(1 2)))
                             (list (collect-sum x) (multiple-value-call #'list (values 1 2))))))
  (expect-equal '(3 5) (both-ways '(let ((x #Z(1 2))) (list (collect-sum x) (load-time-value 5)))))
  (expect-equal '(3 5)
                (both-ways '(let ((x #Z(1 2))) (list (collect-sum x) (progv '() '() 5))))))

(deftest compiler-let-in-an-expression
    (:suite walker-branches
     :claim "COMPILER-LET works around a series expression, and inside one"
     :tags (compiler-let-template))
  #+clasp (when (classic-p) (skip-trial)) ; Clasp has no COMPILER-LET
  (expect-equal '(1 2) (both-ways '(compiler-let ((*unused* 1)) (let ((x #Z(1 2))) (collect x)))))
  (fixed-fault nil '(3 4)
               '(let ((x #Z(1 2))) (list (collect-sum x) (compiler-let ((*unused* 1)) 4)))
               "COMPILER-LET inside a series expression"))

(deftest expansion-let-around-expressions
    (:suite walker-branches
     :claim "EXPANSION-LET says for the expressions in it whether they are optimized, the innermost first"
     :tags (expansion-let))
  (when (classic-p) (skip-trial)) ; that one uses COMPILER-LET
  (flet ((loops-made (form)
           (setf *last-series-loop* nil)
           ;; A copy, since SERIES keeps the loop that it made of a form.
           (let ((value (funcall (compile nil `(lambda () ,(copy-tree form))))))
             (list value (not (null *last-series-loop*))))))
    (let ((sum '(collect-sum #Z(1 2)))
          (off '((*optimize-series-expressions* nil)))
          (on '((*optimize-series-expressions* t))))
      (expect-equal '(3 t) (loops-made sum))
      (expect-equal '(3 nil) (loops-made `(expansion-let ,off ,sum)))
      (expect-equal '(3 nil) (loops-made `(expansion-let ,off (let ((x 3)) x ,sum))))
      (expect-equal '(3 t) (loops-made `(expansion-let ,off (expansion-let ,on ,sum))))
      (expect-equal '(3 nil) (loops-made `(expansion-let ,on (expansion-let ,off ,sum))))
      (expect-equal '((3 3) t) (loops-made `(list (expansion-let ,off ,sum) ,sum)))
      ;; A variable without a value is NIL, and a value is evaluated.
      (expect-equal '(3 nil) (loops-made `(expansion-let (*optimize-series-expressions*) ,sum)))
      (expect-equal '(3 t)
                    (loops-made `(expansion-let ((*optimize-series-expressions* (not nil))) ,sum)))
      ;; Around a part of an expression.
      (expect-equal '((3 2) t)
                    (loops-made `(let ((x #Z(1 2)))
                                   (list (collect-sum x)
                                         (expansion-let ,off (collect-length #Z(1 2)))))))
      ;; What the walk over an expression has bound stays so for the macros inside.
      (loop for (outer inner value) in `((,on ,off 2) (,off ,on 1))
            do (expect-equal (list (list 3 value) t)
                             (loops-made `(expansion-let ,outer
                                            (let ((x #Z(1 2)))
                                              (expansion-let ,on
                                                (list (collect-sum x)
                                                      (expansion-let ,inner (eoptif 1 2))))))))))))

(deftest compiler-let-template-binds
    (:suite walker-branches
     :claim "COMPILER-LET-TEMPLATE walks the body of COMPILER-LET with its variables bound"
     :tags (compiler-let-template))
  (let ((*renames* '()) (*fn* nil) (*env* nil) (*in-series-expr* nil)
        (*not-straight-line-code* nil))
    (expect-equal '(list 3) (compiler-let-template '(compiler-let ((*unused* 1)) (list 3))))
    (expect-equal '("LET" () (list 3) 4)
                  (let ((walked (compiler-let-template
                                 '(compiler-let ((*unused* 1) *more*) (list 3) 4))))
                    (cons (symbol-name (first walked)) (rest walked))))))

(deftest template-that-is-a-function
    (:suite walker-branches
     :claim "M-&-R2 calls a template that is a function, and maps one that is a list"
     :tags (m-&-r2))
  (expect-equal '((a b) (a b)) (m-&-r2 '(a b) #'(lambda (code) (list code code))))
  (expect-equal '((a) 1) (m-&-r2 '(a 0) (list #'list #'1+))))
