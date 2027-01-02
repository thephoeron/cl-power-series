;;;; kernel/tests/situations/user-operators.lisp

;;;; Copyright (c) 2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Two operators as a user would add them, each with a fused and an unfused form. The
;;;; tests in operators.lisp compile this file, load it, and use them.

(defpackage #:series-kernel/user-operators
  (:use #:common-lisp)
  (:documentation "Two operators that aren't the kernel's own, and functions that use them.")
  (:import-from #:series-kernel
                #:apply-operator #:collect-length #:collect-sum #:collecting-fn
                #:find-series-operator #:operator-fused-form #:scan #:series-operator)
  (:export #:collect-mean #:mean-of-totals #:running-total))

(in-package #:series-kernel/user-operators)

;;; The file uses the operators further down, so the compiler needs them as well.

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defclass running-total (series-operator)
    ()
    (:metaclass closer-mop:funcallable-standard-class)
    (:documentation "The series of the sums of a series of numbers so far."))

  (defmethod operator-fused-form ((operator running-total) arguments &key &allow-other-keys)
    "The form to put in the place of a call, where the loop is made."
    (destructuring-bind (numbers) arguments
      `(collecting-fn 'number #'(lambda () 0) #'+ ,numbers)))

  (defmethod apply-operator ((operator running-total) arguments &key &allow-other-keys)
    "The totals as a series of its own."
    (destructuring-bind (numbers) arguments
      (collecting-fn 'number #'(lambda () 0) #'+ numbers)))

  (setf (find-series-operator 'running-total) (make-instance 'running-total))

  (defclass collect-mean (series-operator)
    ()
    (:default-initargs :returns-series nil)
    (:metaclass closer-mop:funcallable-standard-class)
    (:documentation "The mean of a series of numbers, or a default if it's empty."))

  (defmethod operator-fused-form ((operator collect-mean) arguments &key &allow-other-keys)
    "The form to put in the place of a call, which reads the numbers once."
    (destructuring-bind (numbers &optional default) arguments
      (let ((items (gensym "ITEMS"))
            (count (gensym "COUNT")))
        `(let* ((,items ,numbers)
               (,count (collect-length ,items)))
           (mean (collect-sum ,items) ,count ,default)))))

  (defmethod apply-operator ((operator collect-mean) arguments &key &allow-other-keys)
    "The mean, from two passes over the numbers. A call of a collector by name would give warning 28."
    (destructuring-bind (numbers &optional default) arguments
      (mean (funcall (find-series-operator 'collect-sum) numbers)
            (funcall (find-series-operator 'collect-length) numbers)
            default)))

  (setf (find-series-operator 'collect-mean) (make-instance 'collect-mean)))

(defun mean (sum count default)
  "SUM divided by COUNT, or DEFAULT if COUNT is zero."
  (if (zerop count)
      default
      (/ sum count)))

(defun mean-of-totals (numbers)
  "The mean of the running totals of the list NUMBERS, or :NONE if it's empty."
  (collect-mean (running-total (scan numbers)) :none))
