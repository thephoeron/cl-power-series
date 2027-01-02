;;;; kernel/definers/operators.lisp

;;;; Copyright (c) 2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; How an operator gets its name.

(in-package #:series-kernel)

(cl:defun collector-compiler-macro (name)
  "The compiler macro of NAME, which names an operator that doesn't return a series. Where
optimization is on, a call begins a series expression. No argument gives warning 28, since a call of
a function can have any form there. The loop takes its series at run time."
  #'(lambda (call *env*) ; the phases of an expansion go by this variable
      (with-expansion-bindings (*env*)
        (if (and *optimize-series-expressions* (collector-function-p name))
            (cl:let* ((plain-call (if (eq (car call) name)
                                      call
                                      (cons name (cddr call)))) ; from (FUNCALL #'NAME ...)
                      (loop (process-top plain-call :function-p t)))
              ;; ABCL's compiler takes this for code whose macros have been expanded.
              #+abcl (when (not (eq loop plain-call))
                       (setq loop (ext:macroexpand-all loop *env*)))
              loop)
            call))))

(cl:defun (setf find-series-operator) (operator name)
  "Make the symbol NAME name OPERATOR, in series expressions and outside of them. NAME becomes the
function OPERATOR. If that doesn't return a series, a call of NAME begins a series expression, by a
compiler macro. If OPERATOR is NIL, NAME names no operator, function or macro any more.

For a file to use NAME further down, this has to be evaluated when the file is compiled, as well
as when it's loaded. DEFINE-SERIES-OPERATOR takes care of that."
  (when operator
    (check-type operator series-operator)
    (when (null (operator-name operator))
      (setf (operator-name operator) name)))
  (fmakunbound name)
  (setf (compiler-macro-function name) nil)
  (if operator
      (record-series-operator name operator)
      (remprop name 'series-operator))
  (when operator
    (setf (fdefinition name) operator)
    (when (not (operator-returns-series operator))
      (setf (compiler-macro-function name) (collector-compiler-macro name))))
  operator)
