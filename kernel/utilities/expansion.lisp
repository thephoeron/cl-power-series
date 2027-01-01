;;;; kernel/utilities/expansion.lisp

;;;; Copyright (c) 2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Variables that have a value while the operators of SERIES in a form are expanded.

(in-package #:series-kernel)

;;; SERIES used COMPILER-LET for this, which Common Lisp dropped, and which Clasp doesn't
;;; have.  Here the bindings are in the environment of the form, as the expansion of the
;;; symbol macro %EXPANSION-BINDINGS, which nothing evaluates.  The macros of SERIES that go
;;; by such variables look there first.

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *expansion-bindings* '()
    "The bindings of EXPANSION-LET that are in force, as an alist from variables to values.")

  (cl:defun expansion-bindings (env)
    "The bindings of each EXPANSION-LET in the environment ENV, as an alist, the innermost first."
    (cl:multiple-value-bind (bindings expanded-p)
        (macroexpand-1 '%expansion-bindings env)
      (when expanded-p
        bindings)))

  (defmacro expansion-let (bindings &body body &environment env)
    "Evaluate BODY, with the variables of BINDINGS bound while the operators of SERIES in it are
expanded. The values are evaluated when this form is expanded itself."
    `(symbol-macrolet ((%expansion-bindings
                        ,(append (mapcar #'(lambda (binding)
                                             (if (consp binding)
                                                 (cons (first binding) (eval (second binding)))
                                                 (list binding)))
                                         bindings)
                                 (expansion-bindings env))))
       ,@body))

  (cl:defun call-with-expansion-bindings (function env)
    "Call FUNCTION with the variables bound that an EXPANSION-LET in the environment ENV binds.
Those in force already stay as they are, since the walk over a series expression can have
bound them again."
    (cl:let* ((bindings (expansion-bindings env))
              (new (remove-duplicates (ldiff bindings *expansion-bindings*)
                                      :key #'car :from-end t))
              (*expansion-bindings* (or bindings *expansion-bindings*)))
      (progv (mapcar #'car new) (mapcar #'cdr new)
        (cl:funcall function))))

  (defmacro with-expansion-bindings ((env) &body body)
    "Evaluate BODY, a part of the expander of a macro that is called in the environment ENV, with
the variables bound that an EXPANSION-LET around the call binds."
    `(call-with-expansion-bindings #'(lambda () ,@body) ,env))

  ;; The other Lisps have a COMPILER-LET, which the package takes.
  #-(or harlequin-common-lisp abcl allegro clisp cmu ccl sbcl ecl)
  (defmacro compiler-let (bindings &body body)
    "Evaluate BODY, with the variables of BINDINGS bound while the operators of SERIES in it are
expanded. In other macros they aren't bound."
    `(expansion-let ,bindings ,@body)))
