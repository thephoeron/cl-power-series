;;;; kernel/tests/situations/defined-operators.lisp

;;;; Copyright (c) 2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Operators as a user would define them with DEFINE-SERIES-OPERATOR. Three state their own
;;;; loops: they are COLLECT-SUM, POSITIONS and MASK once more, under other names. The tests in
;;;; definer.lisp compile this file, load it, and compare these with SERIES's own.

(defpackage #:series-kernel/defined-operators
  (:use #:common-lisp)
  (:documentation "Operators of a user's file, and functions that use them further down there.")
  (:import-from #:series-kernel
                #:collect #:collect-length #:collecting-fn #:define-series-operator #:scan
                #:subseries)
  (:export #:running-total #:total #:places #:marks #:mean
           #:mean-of-totals #:marked-places #:totals-of-rows))

(in-package #:series-kernel/defined-operators)

;;; With a form of other operators.

(define-series-operator running-total (numbers &optional (start 0))
  (:documentation "The series of the sums so far of the series NUMBERS, counted from START.")
  (:fused `(collecting-fn 'number (constantly ,start) #'+ ,numbers)))

;;; With a loop of its own.

(define-series-operator total (numbers &optional (type 'number))
  (:documentation "The sum of the series NUMBERS, as the number 0 of TYPE and the elements give it.")
  (:returns-series nil)
  (:fragment
   (:inputs numbers)
   (:outputs sum)
   (:variables (sum type (coerce 0 type)))
   (:body (setq sum (+ sum numbers)))))

(define-series-operator places (bools)
  (:documentation "The series of the places of the elements of the series BOOLS that aren't NIL.")
  (:fragment
   (:inputs (bools :at next))
   (:outputs index)
   (:variables (index fixnum -1))
   (:body again
          next
          (incf index)
          (if (not bools) (go again)))))

(define-series-operator marks (places)
  (:documentation "An endless series with T at each of PLACES, a rising series, and NIL elsewhere.")
  (:fragment
   (:inputs (places :at next :at-end done))
   (:outputs mark)
   (:variables (mark boolean t) (index fixnum 0))
   (:body (if (not mark) (go compare))
          next
          (go compare)
          done
          (setq index -1)
          compare
          (setq mark (and (not (minusp index))
                          (= (prog1 index (incf index)) places))))))

;;; A collector of two others, which reads its series once.

(define-series-operator mean (numbers &optional (default nil default-p))
  (:documentation "The mean of the series NUMBERS, or DEFAULT if it's empty.")
  (:returns-series nil)
  (:fused
   (let ((items (gensym "ITEMS"))
         (count (gensym "COUNT")))
     `(let* ((,items ,numbers)
             (,count (collect-length ,items)))
        (quotient (total ,items) ,count ,(if default-p default :none))))))

(defun quotient (sum count default)
  "SUM divided by COUNT, or DEFAULT if COUNT is zero."
  (if (zerop count)
      default
      (/ sum count)))

(defun mean-of-totals (numbers)
  "The mean of the running totals of the list NUMBERS, or :NONE if it's empty."
  (mean (running-total (scan numbers))))

(defun marked-places (items length)
  "A list of LENGTH elements, with T at each place where the list ITEMS has an element."
  (collect (subseries (marks (places (scan items))) 0 length)))

(defun totals-of-rows (rows)
  "The total of each of ROWS, a list of series."
  (mapcar #'total rows))
