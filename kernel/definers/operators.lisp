;;;; kernel/definers/operators.lisp

;;;; Copyright (c) 2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; How an operator gets its name.

(in-package #:series-kernel)

(cl:defun collector-expander (name)
  "The macro function of NAME, which names an operator that doesn't return a series. A call begins
a series expression where optimization is on, and applies the operator where it's off."
  #'(lambda (call *env*) ; the phases of an expansion go by this variable
      (with-expansion-bindings (*env*)
        (if *optimize-series-expressions*
            (process-top call)
            `(cl:funcall (find-series-operator ',name) ,@(cdr call))))))

(cl:defun (setf find-series-operator) (operator name)
  "Make the symbol NAME name OPERATOR, in series expressions and outside of them. NAME becomes the
function OPERATOR if that returns a series. If not, it becomes a macro, which begins a series
expression. If OPERATOR is NIL, NAME names no operator, function or macro any more.

For a file to use NAME further down, this has to be evaluated when the file is compiled, as well
as when it's loaded."
  (cond ((null operator)
         (remprop name 'series-operator)
         (fmakunbound name))
        (t
         (check-type operator series-operator)
         (when (null (operator-name operator))
           (setf (operator-name operator) name))
         (record-series-operator name operator)
         (fmakunbound name)
         (if (operator-returns-series operator)
             (setf (fdefinition name) operator)
             (setf (macro-function name) (collector-expander name)))))
  operator)
