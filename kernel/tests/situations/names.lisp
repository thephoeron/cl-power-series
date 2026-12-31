;;;; kernel/tests/situations/names.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The exported names that aren't operators: the variables and the declarations.
;;;; Covers the modules settings, graph and definers.  The other files of this folder have
;;;; the operators.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite situations
  :parent kernel
  :documentation "Every exported name, in every situation that applies to it.")

(defsuite names-situations
  :parent situations
  :documentation "The variables and the declarations.")

(deftest last-series-loop-is-the-loop
    (:suite names-situations
     :claim "*LAST-SERIES-LOOP* holds the loop of the last series expression, or NIL without one"
     :tags (*last-series-loop*))
  (expect-values '((10 t nil))
                 (optimized '(progn
                               (setf *last-series-loop* nil)
                               (list (eval '(collect-sum (scan-range :upto 4)))
                                     (consp *last-series-loop*)
                                     (progn (setf *last-series-loop* nil)
                                            (eval '(+ 1 2))
                                            *last-series-loop*)))))
  (expect-values '(10)
                 (optimized '(progn (eval '(collect-sum (scan-range :upto 4)))
                                    (eval *last-series-loop*)))))

(deftest last-series-error-is-the-report
    (:suite names-situations
     :claim "*LAST-SERIES-ERROR* holds what was last reported, with its number"
     :tags (*last-series-error*))
  (setf *last-series-error* nil)
  (expect-values '(6 28)
                 (values (optimized '(let ((f #'(lambda (x) (collect-sum x))))
                                       (let ((g (gatherer f)))
                                         (next-out g 6)
                                         (result-of g))))
                         (second *last-series-error*))))

(deftest series-expression-cache-keeps-expansions
    (:suite names-situations
     :claim "*SERIES-EXPRESSION-CACHE* gives the same expansion for the same form, unless it is NIL"
     :tags (*series-expression-cache*))
  (let ((form (list 'collect-sum (list 'scan-range :upto 4))))
    (expect-equal '(t nil)
                  (loop for cache in '(t nil)
                        collect (let ((*series-expression-cache* cache))
                                  (eq (macroexpand-1 form) (macroexpand-1 form)))))))

(deftest suppress-series-warnings-hides-warnings
    (:suite names-situations
     :claim "*SUPPRESS-SERIES-WARNINGS* hides the warnings that aren't always given"
     :tags (*suppress-series-warnings*))
  (flet ((warnings-with (hidden)
           ;; The form is a new one each time, since SERIES keeps the expansion of each.
           (let ((count 0)
                 (form (copy-tree '(iterate ((x (series 1))) (print x))))
                 (*suppress-series-warnings* hidden))
             (handler-bind ((warning (lambda (warning)
                                       (incf count)
                                       (muffle-warning warning))))
               (macroexpand form))
             count)))
    (expect-equal '(1 0) (list (warnings-with nil) (warnings-with t)))))

(deftest optimizable-series-function-fuses
    (:suite names-situations
     :claim "OPTIMIZABLE-SERIES-FUNCTION lets a function take part in the loop around it"
     :tags (optimizable-series-function))
  (expect-values '((2 4 6))
                 (both-ways-after '(defun twice-each (numbers)
                                     (declare (optimizable-series-function)
                                              (type (series integer) numbers))
                                     (map-fn 'integer (lambda (n) (* 2 n)) numbers))
                                  '(collect (twice-each #Z(1 2 3)))))
  (expect-values '((3 (2)))
                 (both-ways-after '(defun length-and-evens (numbers)
                                     (declare (optimizable-series-function 2))
                                     (values (collect-length numbers) (choose-if #'evenp numbers)))
                                  '(multiple-value-bind (n evens) (length-and-evens #Z(1 2 3))
                                     (list n (collect evens))))))

(deftest off-line-port-is-allowed
    (:suite names-situations
     :claim "OFF-LINE-PORT says which inputs and outputs of a function are off-line"
     :tags (off-line-port))
  (expect-values '((1 3))
                 (both-ways-after '(defun odd-ones (numbers)
                                     (declare (optimizable-series-function)
                                              (off-line-port 0))
                                     (choose-if #'oddp numbers))
                                  '(collect (odd-ones #Z(1 2 3))))))

(deftest propagate-alterability-lets-alter-through
    (:suite names-situations
     :claim "PROPAGATE-ALTERABILITY lets ALTER write through a function to its input"
     :tags (propagate-alterability))
  (expect-values '((1 2 c))
                 (both-ways-after '(defun two-of (items)
                                     (declare (optimizable-series-function)
                                              (propagate-alterability items items))
                                     (until #Z(nil nil t) items))
                                  '(let ((l (list 'a 'b 'c)))
                                     (alter (two-of (scan l)) #Z(1 2 3))
                                     l))))

(deftest indefinite-extent-lets-gatherers-escape
    (:suite names-situations
     :claim "INDEFINITE-EXTENT lets a gatherer be used after the form that binds it"
     :tags (indefinite-extent))
  (expect-values '(3)
                 (both-ways '(let ((g (gatherlet ((y collect-sum))
                                        (declare (indefinite-extent y))
                                        (next-out y 1)
                                        y)))
                               (next-out g 2)
                               (result-of g)))))

(deftest series-element-type-names-the-type
    (:suite names-situations
     :claim "SERIES-ELEMENT-TYPE stands for the type of the elements of a series"
     :tags (series-element-type))
  (expect-values '(6)
                 (both-ways '(let ((x #Z(1 2 3)) (sum 0))
                               (declare (type (series integer) x))
                               (iterate ((n x))
                                 (declare (type (series-element-type x) n))
                                 (incf sum n))
                               sum))))

(deftest series-type-specifier
    (:suite names-situations
     :claim "SERIES and (SERIES type) are types of series, whatever the type of the elements"
     :tags (series))
  (expect-values '((t t nil))
                 (unoptimized '(let ((x #Z(1 2)))
                                 (list (typep x 'series) (typep x '(series integer))
                                       (typep '(1 2) '(series integer)))))))
