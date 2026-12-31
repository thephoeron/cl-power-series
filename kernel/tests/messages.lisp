;;;; kernel/tests/messages.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The numbered messages that the original tests don't cause.  errors.lisp,
;;;; warnings.lisp and restrictions.lisp have the others.
;;;; Covers the module conditions, and library/producing, graph/fragmentation and
;;;; library/literals, which give these messages.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite messages
  :parent kernel
  :documentation "The numbered messages that the original tests don't cause.")

(deftest producing-setq-without-a-value
    (:suite messages
     :claim "an odd SETQ in PRODUCING is error 50 when it's optimized")
  (expect-equal 50
                (error-number-when-optimized
                 '(collect (producing (out) ((in #Z(1 2)) y)
                            (loop (tagbody (setq y) (next-out out y))))))))

(deftest implicit-mapping-of-a-special-form
    (:suite messages
     :claim "a special form that isn't like a function, with a series inside, is error 99 with implicit mapping")
  (expect-equal 99
                (error-number-with-implicit-mapping
                 '(block b (let ((x #Z(1 2))) (collect (return-from b x)))))))

(deftest endless-literal-series
    (:suite messages
     :claim "a circular list after #Z is error 100")
  ;; Not #1=(a . #1#), whose end the reader may put in place after #Z has seen it.
  (expect-equal 100
                (error-number
                 '(let ((*readtable* *series-readtable*))
                   (read-from-string "#Z#.(let ((l (list 1))) (setf (cdr l) l))")))))
