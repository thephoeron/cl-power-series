;;;; kernel/tests/situations/alteration.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; ALTER and TO-ALTER, each in every situation that applies to it.
;;;; Covers the module library, in library/alteration.  See ../support.lisp for the situations.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite alteration-situations
  :parent situations
  :documentation "ALTER and TO-ALTER, each in every situation.")

(deftest alter-situations
    (:suite alteration-situations
     :claim "ALTER writes the elements of a series back, in each situation that applies"
     :tags (alter))
  (in-situation :no-element nil
                '(let ((l (list))) (alter (scan l) #Z(1 2)) l))
  (in-situation :one-element '(1)
                '(let ((l (list 'a))) (alter (scan l) #Z(1)) l))
  (in-situation :lengths '(1 2 c)
                '(let ((l (list 'a 'b 'c))) (alter (scan l) #Z(1 2)) l))
  (in-situation :early-end '(1 b)
                '(let ((l (list 'a 'b))) (alter (until #Z(nil t) (scan l)) #Z(1 2)) l))
  (in-situation :declared-type '(2 3)
                '(let ((v (vector 1 2)))
                   (let ((x (scan 'vector v)))
                     (declare (type (series integer) x))
                     (alter x (map-fn 'integer #'1+ x)))
                   (coerce v 'list)))
  (in-situation :off-line '(1 b 2)
                '(let ((l (list 'a 'b 'c))) (alter (choose #Z(t nil t) (scan l)) #Z(1 2)) l)))

(deftest to-alter-situations
    (:suite alteration-situations
     :claim "TO-ALTER says how ALTER writes a series, in each situation that applies"
     :tags (to-alter))
  (in-situation :no-element nil
                '(let ((seen '()))
                   (alter (to-alter #Z() (lambda (new) (push new seen))) #Z(1 2))
                   seen))
  (in-situation :one-element '(1)
                '(let ((seen '()))
                   (alter (to-alter #Z(a) (lambda (new) (push new seen))) #Z(1 2))
                   seen))
  ;; In the classic SERIES, this meets a fault of ECL's compiler; see FAULTS.md.
  (unless (and (classic-p) (member :ecl *features*))
    (in-situation :lengths '((1 x))
                  '(let ((seen '()))
                     (alter (to-alter #Z(a b) (lambda (new state) (push (list new state) seen))
                                      #Z(x))
                            #Z(1 2))
                     seen)))
  (in-situation :early-end '(1)
                '(let ((seen '()))
                   (alter (until #Z(nil t) (to-alter #Z(a b) (lambda (new) (push new seen))))
                          #Z(1 2))
                   seen))
  (in-situation :declared-type '(3 2)
                '(let ((seen '()))
                   (let ((x (to-alter #Z(1 2) (lambda (new) (push new seen)))))
                     (declare (type (series integer) x))
                     (alter x (map-fn 'integer #'1+ x)))
                   seen))
  (in-situation :off-line '(2 1)
                '(let ((seen '()))
                   (alter (choose #Z(t nil t) (to-alter #Z(a b c) (lambda (new) (push new seen))))
                          #Z(1 2))
                   seen)))
