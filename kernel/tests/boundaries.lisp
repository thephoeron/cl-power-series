;;;; kernel/tests/boundaries.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Values at the boundary of a numeric comparison, where a wrong one, such as <= for <,
;;;; would show.  Every other test may agree with both.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite boundaries
  :parent kernel
  :documentation "Values at the boundary of a numeric comparison.")

;;; library/collectors

(deftest collect-max-of-ties
    (:suite boundaries
     :claim "COLLECT-MAX gives the first of several greatest elements, or the item with it"
     :tags (collect-max))
  (expect-equal 'a (both-ways '(collect-max #Z(2 2) #Z(a b))))
  (expect-equal 'b (both-ways '(collect-max #Z(1 2 2.0 0) #Z(a b c d))))
  ;; EQUAL tells 2 from 2.0.
  (expect-equal 2 (both-ways '(collect-max #Z(2 2.0))))
  (expect-equal 2.0 (both-ways '(collect-max #Z(1 2.0 2)))))

(deftest collect-min-of-ties
    (:suite boundaries
     :claim "COLLECT-MIN gives the first of several least elements, or the item with it"
     :tags (collect-min))
  (expect-equal 'a (both-ways '(collect-min #Z(2 2) #Z(a b))))
  (expect-equal 'b (both-ways '(collect-min #Z(3 2 2.0 4) #Z(a b c d))))
  (expect-equal 2 (both-ways '(collect-min #Z(2 2.0))))
  (expect-equal 2.0 (both-ways '(collect-min #Z(3 2.0 2)))))

(deftest collect-nth-of-a-negative-index
    (:suite boundaries
     :claim "COLLECT-NTH gives the default for an index below 0"
     :tags (collect-nth))
  (expect-equal 'z (both-ways '(collect-nth -1 #Z(a b c) 'z))))

;;; library/special-forms

(deftest binding-of-variables-without-a-value
    (:suite boundaries
     :claim "a binding of two variables in MAPPING and ITERATE needs a value, and else is error 66"
     :tags (mapping iterate))
  (expect-equal 66 (error-number '(collect (mapping ((x #Z(1 2)) ((a b))) (list x a b)))))
  (expect-equal 66 (error-number '(iterate ((x #Z(1 2)) ((a b))) (list x a b)))))

(deftest multiple-value-bind-of-no-variable
    (:suite boundaries
     :claim "MULTIPLE-VALUE-BIND needs no variable")
  #-abcl ; its compiler makes invalid code of this; see FAULTS.md
  (expect-equal '((1 2) 1)
                (both-ways '(let ((i 0))
                             (list (multiple-value-bind () (incf i) (collect #Z(1 2))) i))))
  (fixed-fault nil '(1 2)
               '(multiple-value-bind () #Z(3 4) (collect #Z(1 2)))
               "MULTIPLE-VALUE-BIND of a series to no variable")
  (expect-equal 66 (error-number '(collect (mapping ((() #Z(3 4))) 1)))))

;;; library/gatherers

(deftest gatherer-without-an-input-or-a-value
    (:suite boundaries
     :claim "GATHERER of a function without an input, or without a value, is error 61"
     :tags (gatherer))
  (expect-equal 61 (error-number '(gatherer #'(lambda () (collect-sum (scan '(1)))))))
  (expect-equal 61 (error-number '(gatherer #'(lambda (x) (collect x) (values))))))

(deftest gathering-without-a-collector
    (:suite boundaries
     :claim "GATHERING and FGATHERING without a collector give no value"
     :tags (gathering fgathering))
  (expect-equal '() (both-ways '(multiple-value-list (gathering () (+ 1 1)))))
  (expect-equal '() (both-ways '(multiple-value-list (fgathering () (+ 1 1))))))

;;; library/mapping

(deftest encapsulated-scanner-of-the-wrong-length
    (:suite boundaries
     :claim "ENCAPSULATED of a SCAN-FN with an argument too few or too many is error 69"
     :tags (encapsulated))
  (dolist (scanner '((scan-fn t #'(lambda () 1) #'1+)
                     (scan-fn-inclusive t #'(lambda () 1) #'1+)
                     (scan-fn t #'(lambda () 1) #'1+ #'evenp 5)
                     (scan-fn-inclusive t #'(lambda () 1) #'1+ #'evenp 5)))
    (let ((form `(collect (encapsulated #'(lambda (body) body) ,scanner))))
      (expect-equal (list scanner 69) (list scanner (error-number form)))
      (expect-equal (list scanner 69) (list scanner (error-number-when-optimized form))))))

(deftest collect-fn-of-other-numbers-of-values
    (:suite boundaries
     :claim "COLLECT-FN keeps as many values as its type has, and adds NIL for those that are missing"
     :tags (collect-fn))
  (expect-equal '(4 2)
                (both-ways '(multiple-value-list
                             (collect-fn '(values t t) #'(lambda () (values 1 2 3))
                                         #'(lambda (x y e) (values (+ x e) y 9)) #Z(1 2)))))
  (expect-equal '(4 nil)
                (both-ways '(multiple-value-list
                             (collect-fn '(values t t) #'(lambda () 1)
                                         #'(lambda (x y e) y (+ x e)) #Z(1 2))))))

;;; library/scanners

(deftest scan-multiple-with-too-many-types
    (:suite boundaries
     :claim "SCAN-MULTIPLE with a type more than it has sequences is error 78"
     :tags (scan-multiple))
  (expect-equal 78 (error-number '(scan-multiple '(values list list list) '(1 2) '(3 4)))))

;;; graph/fragmentation

(defvar *calls* 0
  "How often COUNTED was called.")

(defun counted (x)
  "X, and one more call in *CALLS*."
  (incf *calls*)
  x)

(deftest implicit-mapping-stops-with-its-reader
    (:suite boundaries
     :claim "a function that is mapped implicitly gets no element that its reader doesn't need")
  (flet ((calls (form)
           (setf *calls* 0)
           (list (with-implicit-mapping form) *calls*)))
    (expect-equal '((1 2) 3)
                  (calls '(collect (until #Z(nil nil t)
                                          (choose #Z(t t t nil t) (counted #Z(1 2 3 4 5)))))))
    (expect-equal '(1 1) (calls '(collect-first (choose (counted #Z(1 2 3 4 5))))))))

;;; utilities/forms

(deftest fewer-values-than-variables
    (:suite boundaries
     :claim "MAKE-GENERAL-SETQ makes a PSETQ only of as many values as variables"
     :tags (make-general-setq))
  (expect-equal '(psetq x 1 y 2) (make-general-setq '(x y) '(values 1 2)))
  (expect-equal '(multiple-value-setq (x y) (values 1)) (make-general-setq '(x y) '(values 1)))
  (expect-equal '(multiple-value-setq (x y) (values 1 2 3))
                (make-general-setq '(x y) '(values 1 2 3))))

;;; walker/macroexpansion

(deftest lambda-form-with-a-wrong-number-of-arguments
    (:suite boundaries
     :claim "a LAMBDA form with an argument too few or too many stays as it is, and is an error"
     :tags (my-lambda-macro))
  (expect-equal '(let ((x 1)) x) (my-lambda-macro '((lambda (x) x) 1)))
  (dolist (form '(((lambda (x) x) 1 2) ((lambda (x y) (list x y)) 1)))
    (expect-equal form (my-lambda-macro form))
    ;; ECL's compiler leaves out the third part of the first form by itself, without an error.
    (unless (and (member :ecl *features*) (= (length form) 3))
      (expect-equal (list form 'refused)
                    (list form (handler-case (optimized `(let ((x #Z(1 2))) (list (collect x) ,form)))
                                 (error () 'refused)))))))

;;; code-generation/variables

(deftest variables-with-short-names-lifted
    (:suite boundaries
     :claim "LIFT-OUT-VARS takes a generated variable whose name has 4 characters"
     :tags (lift-out-vars))
  (let ((x (make-symbol "X-12")))
    (expect-equal (list (list (list x 3)) 'x)
                  (let ((code (lift-out-vars (list 'let (list x) (list 'setq x 3) 'x))))
                    (rest code)))))

;;; merging/substitution

(deftest constant-beside-an-assignment
    (:suite boundaries
     :claim "a constant is put in the place of its variable only when its code does nothing else")
  (expect-equal '(((1 a) (2 a)) 5)
                (both-ways '(let ((i 0))
                             (list (let ((x (values 'a (setq i 5))) (y #Z(1 2)))
                                     (collect (map-fn t #'(lambda (e) (list e x)) y)))
                                   i)))))

;;; merging/off-line

(deftest one-reader-stops-its-source
    (:suite boundaries
     :claim "a series with one reader isn't read on when that reader ends and the loop goes on")
  (expect-equal '((1 9) 2)
                (both-ways '(let ((n 0))
                             (list (let ((x (map-fn t #'(lambda (e) (incf n) e) #Z(1 2 3 4 5))))
                                     (collect (catenate (subseries x 0 1) #Z(9))))
                                   n)))))
