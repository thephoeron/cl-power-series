;;;; kernel/tests/situations/literals.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; SERIES, MAKE-SERIES and the readers, each in every situation that applies to it.
;;;; Covers the module library, in library/literals.  See ../support.lisp for the situations.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite literals-situations
  :parent situations
  :documentation "SERIES, MAKE-SERIES and the readers, each in every situation.")

(deftest series-situations
    (:suite literals-situations
     :claim "SERIES repeats its arguments without end, in each situation that applies"
     :tags (series))
  (does-not-apply :no-element "It never ends.")
  (in-situation :one-element '(a) '(collect (subseries (series 'a) 0 1)))
  (in-situation :lengths '((a 1) (a 2)) '(collect (map-fn t #'list (series 'a) #Z(1 2))))
  (in-situation :early-end '(a b a) '(collect (until #Z(nil nil nil t) (series 'a 'b))))
  (in-situation :declared-type 8
                '(let ((x (series 4)))
                   (declare (type (series integer) x))
                   (collect-sum (until #Z(nil nil t) x))))
  (in-situation :off-line '(z a a)
                '(collect (catenate #Z(z) (subseries (series 'a) 0 2)))))

(deftest make-series-situations
    (:suite literals-situations
     :claim "MAKE-SERIES gives its arguments once, in each situation that applies"
     :tags (make-series))
  (does-not-apply :no-element "It takes at least one element.")
  (in-situation :one-element '(a) '(collect (make-series 'a)))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '(a) '(collect (until #Z(nil t) (make-series 'a 'b))))
  (in-situation :declared-type 3
                '(let ((x (make-series 1 2)))
                   (declare (type (series integer) x))
                   (collect-sum x)))
  (in-situation :off-line '(a b c) '(collect (catenate (make-series 'a 'b) (make-series 'c)))))

(deftest literal-reader-situations
    (:suite literals-situations
     :claim "#Z reads a series that is a constant, in each situation that applies"
     :tags (series-reader))
  (in-situation :no-element nil '(collect #Z()))
  (in-situation :one-element '(a) '(collect #Z(a)))
  (does-not-apply :lengths "It is a constant.")
  (in-situation :early-end '(a) '(collect (until #Z(nil t) #Z(a b))))
  (in-situation :declared-type '(1 2)
                '(let ((x #Z(1 2)))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(a b c) '(collect (catenate #Z(a b) #Z(c)))))

(deftest mapping-reader-situations
    (:suite literals-situations
     :claim "#M maps the function that follows it, in each situation that applies"
     :tags (abbreviated-map-fn-reader))
  (in-situation :no-element nil '(collect (#Mlist #Z())))
  (in-situation :one-element '((a)) '(collect (#Mlist #Z(a))))
  (in-situation :lengths '((a 1) (b 2)) '(collect (#Mlist #Z(a b c) #Z(1 2))))
  (in-situation :early-end '((a)) '(collect (until #Z(nil t) (#Mlist #Z(a b)))))
  (in-situation :declared-type '(2 3)
                '(let ((x (#M1+ #Z(1 2))))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '((a) (c)) '(collect (#Mlist (choose #Z(t nil t) #Z(a b c))))))
