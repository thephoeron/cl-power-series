;;;; kernel/fragments/operators.lisp

;;;; Copyright (c) 2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The operators of SERIES as objects. Each is a function too, and carries the fragment
;;;; that its calls become in a loop.

(in-package #:series-kernel)

;;; SERIES kept two functions on the property list of an operator's name: one that says if a
;;; call returns a series, and one that gives the call's fragment.  Now the name has one
;;; object there.  The expansion of a series expression asks it through the generic
;;; functions below, so a class of a user's own can answer as well.

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defclass series-operator-class (closer-mop:funcallable-standard-class)
    ((lambda-list
      :initarg :lambda-list
      :initform '()
      :reader operator-lambda-list
      :documentation "The lambda list that the operators of the class have as functions."))
    (:documentation "The metaclass of the operators that DEFINE-SERIES-OPERATOR defines. A class
that DEFCLASS defines can have it too."))

  (defmethod closer-mop:validate-superclass ((class series-operator-class)
                                             (superclass closer-mop:funcallable-standard-class))
    "An operator's class can inherit from SERIES-OPERATOR, and from other functions with slots."
    t)

  (defmethod closer-mop:validate-superclass ((class series-operator-class)
                                             (superclass standard-class))
    "It can inherit from ordinary classes as well."
    t)

  (defclass series-operator (closer-mop:funcallable-standard-object)
    ((name
      :initarg :name
      :initform nil
      :accessor operator-name
      :documentation "The symbol that names the operator, or NIL.")
     (returns-series
      :initarg :returns-series
      :initform t
      :reader operator-returns-series
      :documentation "NIL if no call of the operator returns a series."))
    (:metaclass closer-mop:funcallable-standard-class)
    (:documentation "An operator on series, which can be called as a function. DEFINE-SERIES-OPERATOR
makes a subclass for each. In a subclass that DEFCLASS makes, it's for you to add a method on
OPERATOR-FUSED-FORM and one on APPLY-OPERATOR, and to install an instance with (SETF
FIND-SERIES-OPERATOR). With :RETURNS-SERIES NIL it's a collector."))

  (defgeneric operator-fused-form (operator arguments &key environment name &allow-other-keys)
    (:documentation "The form that stands for a call of OPERATOR on the forms ARGUMENTS, in a
series expression. It's made of other operators of SERIES, and evaluates each of ARGUMENTS once.
ENVIRONMENT is the lexical environment of the call. NAME is the name of OPERATOR in the call, since
it can have several."))

  (defgeneric apply-operator (operator arguments &key &allow-other-keys)
    (:documentation "The values of OPERATOR for ARGUMENTS, a list of series and other values. This
is what calling OPERATOR as a function does, and what its name means where a series expression
isn't optimized.

In a method, the name of a collector of SERIES begins a series expression. For an argument that gives
warning 28, since only at run time is it known to be a series. Apply the collector's own object
in its place, as in (APPLY (FIND-SERIES-OPERATOR 'COLLECT-SUM) ARGUMENTS)."))

  (defgeneric call-returns-series-p (operator call)
    (:documentation "True if CALL, a call of OPERATOR, returns a series."))

  (defmethod initialize-instance :after ((operator series-operator) &key)
    "Make OPERATOR a function that goes through APPLY-OPERATOR."
    ;; CMUCL looks for the variables of a closure in the wrong place when a funcallable
    ;; object calls it, unless the closure is made for that.
    (closer-mop:set-funcallable-instance-function
     operator
     #'(#-cmu lambda #+cmu kernel:instance-lambda (&rest arguments)
         (apply-operator operator arguments))))

  (defmethod print-object ((operator series-operator) stream)
    "Print OPERATOR with its name, if it has one. The prototype of its class has none."
    (print-unreadable-object (operator stream :type t :identity t)
      (when (slot-boundp operator 'name)
        (prin1 (operator-name operator) stream))))

  (cl:defun unfused-call-form (name arguments)
    "An ordinary call of the operator NAME on the forms ARGUMENTS, which isn't part of a loop."
    `(cl:funcall (find-series-operator ',name) ,@arguments))

  (defmethod describe-object ((operator series-operator) stream)
    "Describe OPERATOR by how it's called, what it returns, its docstring, and its slots. CLISP
describes the prototype of a class as well, whose slots have no values."
    (cl:let ((class (class-of operator)))
      (format stream "~&~s is ~:[a collector~;an operator that returns series~].~%"
              operator
              (or (not (slot-boundp operator 'returns-series)) (operator-returns-series operator)))
      (when (typep class 'series-operator-class)
        (format stream "Lambda list: ~s~%" (operator-lambda-list class)))
      (format stream "~@[Documentation: ~a~%~]" (documentation operator 't))
      (dolist (slot (mapcar #'closer-mop:slot-definition-name (closer-mop:class-slots class)))
        (format stream "Slot ~s: ~:[unbound~;~:*~{~s~}~]~%" slot
                (when (slot-boundp operator slot)
                  (list (slot-value operator slot))))))
    (values))

  (defmethod documentation ((operator series-operator) (doc-type (eql 't)))
    "The docstring of the class of OPERATOR, if the class is for this operator."
    (when (typep (class-of operator) 'series-operator-class)
      (documentation (class-of operator) 'type)))

  (defmethod documentation ((operator series-operator) (doc-type (eql 'function)))
    "The docstring of OPERATOR as a function, which is that of its class."
    (documentation operator 't))

  (defmethod operator-fused-form ((operator series-operator) arguments
                                  &key (name (operator-name operator)) &allow-other-keys)
    "An ordinary call, which blocks the optimization if a series is among the values."
    (unfused-call-form name arguments))

  (defmethod call-returns-series-p ((operator series-operator) call)
    "What OPERATOR says of all its calls."
    (declare (ignore call))
    (operator-returns-series operator))

  (defclass kernel-operator (series-operator)
    ((optimizer
      :initarg :optimizer
      :reader operator-optimizer
      :documentation "The function from the forms in a call to its fragment, or to another form.")
     (discriminator
      :initarg :discriminator
      :reader operator-discriminator
      :documentation "The function that says of a call whether it returns a series.")
     (unfused
      :initarg :unfused
      :initform nil
      :reader operator-unfused
      :documentation "The function that the operator is without optimization, or NIL if it takes
parts of its call unevaluated."))
    (:metaclass closer-mop:funcallable-standard-class)
    (:documentation "An operator of SERIES, or a series function that its DEFUN defines."))

  (defmethod operator-fused-form ((operator kernel-operator) arguments
                                  &key &allow-other-keys)
    "The fragment of the call, or another form."
    (apply (operator-optimizer operator) arguments))

  (defmethod apply-operator ((operator kernel-operator) arguments &key &allow-other-keys)
    "The values of the unfused function of OPERATOR."
    (apply (or (operator-unfused operator)
               (error "~s takes parts of its call unevaluated, so it can't be applied."
                      (operator-name operator)))
           arguments))

  (defmethod call-returns-series-p ((operator kernel-operator) call)
    "What the discriminator of OPERATOR says of CALL."
    (cl:funcall (operator-discriminator operator) call))

  (cl:defun find-series-operator (name)
    "The operator of SERIES that the symbol NAME names, or NIL."
    (get name 'series-operator))

  (cl:defun collector-name-p (name)
    "True if the symbol NAME names an operator that doesn't return a series."
    (cl:let ((operator (find-series-operator name)))
      (and operator (not (operator-returns-series operator)))))

  (cl:defun collector-function-p (name)
    "True if NAME is a name as for COLLECTOR-NAME-P, and its function now is that operator."
    (and (collector-name-p name)
         (fboundp name)
         (not (macro-function name))
         (eq (fdefinition name) (find-series-operator name))))

  (cl:defun record-series-operator (name operator)
    "Make the symbol NAME name OPERATOR in series expressions, and nothing else. Return OPERATOR."
    (setf (get name 'series-operator) operator))

  (cl:defun record-kernel-operator (name optimizer discriminator
                                    &key (returns-series t) unfused)
    "Make the symbol NAME name a new operator of SERIES, with the functions OPTIMIZER,
DISCRIMINATOR and UNFUSED. RETURNS-SERIES is NIL if no call of it returns a series."
    (record-series-operator name
                            (make-instance 'kernel-operator
                                           :name name
                                           :returns-series returns-series
                                           :optimizer optimizer
                                           :discriminator discriminator
                                           :unfused unfused))))
