;;;; kernel/tests/situations/mapping.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The higher-order functions, and iteration, each in every situation that applies to it.
;;;; Covers the module library, in library/mapping and library/iteration.  See ../support.lisp for the situations.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite mapped-functions-situations
  :parent situations
  :documentation "The higher-order functions, and iteration, each in every situation.")

(deftest map-fn-situations
    (:suite mapped-functions-situations
     :claim "MAP-FN applies a function to the elements, in each situation that applies"
     :tags (map-fn))
  (in-situation :no-element nil '(collect (map-fn t #'list #Z())))
  (in-situation :one-element '((a)) '(collect (map-fn t #'list #Z(a))))
  (in-situation :lengths '((a 1) (b 2)) '(collect (map-fn t #'list #Z(a b c) #Z(1 2))))
  (in-situation :early-end '((a)) '(collect (until #Z(nil t) (map-fn t #'list #Z(a b)))))
  (in-situation :declared-type '(2 3)
                '(let ((x (map-fn 'integer #'1+ #Z(1 2))))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '((a) (c)) '(collect (map-fn t #'list (choose #Z(t nil t) #Z(a b c))))))

(deftest collecting-fn-situations
    (:suite mapped-functions-situations
     :claim "COLLECTING-FN gives the state after each element, in each situation that applies"
     :tags (collecting-fn))
  (in-situation :no-element nil '(collect (collecting-fn 'integer (lambda () 0) #'+ #Z())))
  (in-situation :one-element '(5) '(collect (collecting-fn 'integer (lambda () 0) #'+ #Z(5))))
  (in-situation :lengths '(4 14)
                '(collect (collecting-fn 'integer (lambda () 0) (lambda (sum x y) (+ sum (* x y)))
                                         #Z(1 2 3) #Z(4 5))))
  (in-situation :early-end '(1 3)
                '(collect (until #Z(nil nil t)
                                 (collecting-fn 'integer (lambda () 0) #'+ #Z(1 2 3)))))
  (in-situation :declared-type '(1 3 6)
                '(let ((x (collecting-fn 'integer (lambda () 0) #'+ #Z(1 2 3))))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(1 4)
                '(collect (collecting-fn 'integer (lambda () 0) #'+
                                         (choose #Z(t nil t) #Z(1 2 3))))))

(deftest encapsulated-situations
    (:suite mapped-functions-situations
     :claim "ENCAPSULATED puts a form around the loop, in each situation that applies"
     :tags (encapsulated))
  (fixed-fault :no-element nil
               '(collect (encapsulated #'(lambda (body) `(common-lisp:let ((n 0)) ,body))
                                       (scan-fn t (lambda () (incf n)) #'1+ #'plusp)))
               "unoptimized ENCAPSULATED of a scanner without elements")
  (in-situation :one-element '(1)
                '(collect (encapsulated #'(lambda (body) `(common-lisp:let ((n 0)) ,body))
                                        (scan-fn t (lambda () (incf n)) #'1+ (lambda (x) (> x 1))))))
  (in-situation :lengths 14
                '(encapsulated #'(lambda (body) `(common-lisp:let ((n 1)) ,body))
                               (collect-fn t (lambda () 0) (lambda (sum x y) (+ sum (* n x y)))
                                           #Z(1 2 3) #Z(4 5))))
  (in-situation :early-end '(5 6)
                '(collect (until #Z(nil nil t)
                                 (encapsulated #'(lambda (body) `(common-lisp:let ((n 5)) ,body))
                                               (scan-fn t (lambda () n) #'1+ (lambda (x) (> x 9)))))))
  (in-situation :declared-type '(5 6)
                '(let ((x (encapsulated #'(lambda (body) `(common-lisp:let ((n 5)) ,body))
                                        (scan-fn t (lambda () n) #'1+ (lambda (x) (> x 6))))))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line 14
                '(encapsulated #'(lambda (body) `(common-lisp:let ((n 10)) ,body))
                               (collect-fn t (lambda () n) #'+ (choose #Z(t nil t) #Z(1 2 3))))))

(deftest iterate-situations
    (:suite mapped-functions-situations
     :claim "ITERATE runs its body for each element, in each situation that applies"
     :tags (iterate))
  (in-situation :no-element nil
                '(let ((seen '())) (iterate ((x #Z())) (push x seen)) seen))
  (in-situation :one-element '(a)
                '(let ((seen '())) (iterate ((x #Z(a))) (push x seen)) seen))
  (in-situation :lengths '((b 2) (a 1))
                '(let ((seen '()))
                   (iterate ((x #Z(a b c)) (y #Z(1 2))) (push (list x y) seen))
                   seen))
  (in-situation :early-end '(b a)
                '(let ((seen '()))
                   (iterate ((x (until #Z(nil nil t) #Z(a b c)))) (push x seen))
                   seen))
  (in-situation :declared-type 6
                '(let ((sum 0))
                   (iterate ((x #Z(1 2 3)))
                     (declare (type integer x))
                     (incf sum x))
                   sum))
  (in-situation :off-line '(c a)
                '(let ((seen '()))
                   (iterate ((x (choose #Z(t nil t) #Z(a b c)))) (push x seen))
                   seen)))

(deftest mapping-situations
    (:suite mapped-functions-situations
     :claim "MAPPING gives the values of its body, in each situation that applies"
     :tags (mapping))
  (in-situation :no-element nil '(collect (mapping ((x #Z())) (list x))))
  (in-situation :one-element '((a)) '(collect (mapping ((x #Z(a))) (list x))))
  (in-situation :lengths '((a 1) (b 2))
                '(collect (mapping ((x #Z(a b c)) (y #Z(1 2))) (list x y))))
  (in-situation :early-end '((a)) '(collect (until #Z(nil t) (mapping ((x #Z(a b))) (list x)))))
  (in-situation :declared-type '(2 4)
                '(collect (mapping ((x #Z(1 2)))
                            (declare (type integer x))
                            (* 2 x))))
  (in-situation :off-line '((a) (c))
                '(collect (mapping ((x (choose #Z(t nil t) #Z(a b c)))) (list x)))))
