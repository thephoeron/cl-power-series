;;;; kernel/definers/series-operators.lisp

;;;; Copyright (c) 2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; DEFINE-SERIES-OPERATOR, which defines an operator of a user's own: its class, its methods,
;;;; and its name.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; A parameter is a list of its kind (:REQUIRED, &OPTIONAL, &REST or &KEY), its variable, the
  ;; form of its default, the variable that says if it's supplied or NIL, and its keyword.

  (cl:defun decode-parameters (name lambda-list)
    "The parameters in LAMBDA-LIST, that of the operator NAME, each as a list of its parts."
    (cl:let ((kind :required)
             (found '()))
      (dolist (item lambda-list (nreverse found))
        (cond ((member item '(&optional &rest &key)) (setq kind item))
              ((eq item '&allow-other-keys))
              ((or (member item lambda-list-keywords)
                   (and (consp item) (not (member kind '(&optional &key)))))
               (definition-error name "its lambda list has ~s, and can only have what one for an ~
                                       ordinary function has, without &AUX."
                                 item))
              (t (destructuring-bind (variable &optional default supplied)
                     (if (consp item) item (list item))
                   (cl:let ((keyword (if (consp variable)
                                         (first variable)
                                         (intern (symbol-name variable) '#:keyword))))
                     (push (list kind (if (consp variable) (second variable) variable)
                                 default supplied keyword)
                           found))))))))

  (cl:defun encode-parameters (parameters lambda-list)
    "A lambda list with PARAMETERS, which are made from those of LAMBDA-LIST."
    (cl:flet ((items (kind)
                (mapcan #'(lambda (parameter)
                            (destructuring-bind (own-kind variable default supplied keyword) parameter
                              (when (eq own-kind kind)
                                (list (case kind
                                        ((:required &rest) variable)
                                        (t `(,(if (eq kind '&key) (list keyword variable) variable)
                                             ,default ,@(when supplied (list supplied)))))))))
                        parameters)))
      `(,@(items :required)
        ,@(when (member '&optional lambda-list) (cons '&optional (items '&optional)))
        ,@(when (member '&rest lambda-list) (cons '&rest (items '&rest)))
        ,@(when (member '&key lambda-list) (cons '&key (items '&key)))
        ,@(when (member '&allow-other-keys lambda-list) '(&allow-other-keys)))))

  (cl:defun parameter-variables (parameters)
    "The variables of PARAMETERS, with those that say if one is supplied."
    (mapcan #'(lambda (parameter)
                (destructuring-bind (kind variable default supplied keyword) parameter
                  (declare (ignore kind default keyword))
                  (if supplied (list variable supplied) (list variable))))
            parameters))

  (cl:defun check-defaults (name parameters)
    "Report an error if the default of one of PARAMETERS uses another. In a loop the variables hold
forms, so there would be no value to use."
    (cl:let ((variables (parameter-variables parameters)))
      (cl:labels ((check (default)
                    (cond ((member default variables)
                           (definition-error name "a default uses the parameter ~s, which has no ~
                                                   value yet in :FUSED and :FRAGMENT."
                                             default))
                          ((and (consp default) (not (eq (car default) 'quote)))
                           (loop while (consp default) do (check (pop default)))))))
        (dolist (parameter parameters)
          (when (third parameter)
            (check (third parameter)))))))

  (cl:defun literal-keywords-p (arguments count)
    "True if ARGUMENTS, the forms in a call, have a keyword in each place where one belongs after the
first COUNT."
    (loop for (key) on (nthcdr count arguments) by #'cddr
          always (keywordp key)))

  (cl:defun slot-form (name slot)
    "The form for the value that the operator NAME has in SLOT."
    `(slot-value (find-series-operator ',name) ',slot))

  (cl:defun binding-form (bindings form)
    "FORM with BINDINGS around it, if there are any. FORM needn't use all of them."
    (if bindings
        `(cl:let ,bindings
           (declare (ignorable ,@(mapcar #'first bindings)))
           ,form)
        form))

  ;; In :FUSED the variables hold forms, as in a macro: a default is the form that stands there,
  ;; and a slot is the form that reads it.

  (cl:defun fused-method (name lambda-list parameters slots body)
    "The method on OPERATOR-FUSED-FORM for the operator NAME, which evaluates the forms of BODY with
the variables of PARAMETERS, those of LAMBDA-LIST, and of SLOTS."
    (cl:let* ((operator (gensym "OPERATOR"))
              (arguments (gensym "ARGUMENTS"))
              (call-name (gensym "NAME"))
              (places (count-if #'(lambda (parameter) (member (car parameter) '(:required &optional)))
                                parameters))
              (form `(apply #'(lambda ,(encode-parameters
                                        (mapcar #'(lambda (parameter)
                                                    (destructuring-bind (kind variable default &rest rest)
                                                        parameter
                                                      `(,kind ,variable ',default ,@rest)))
                                                parameters)
                                        lambda-list)
                                ,@body)
                            ,arguments)))
      (setq form (binding-form (mapcar #'(lambda (slot) `(,slot (slot-form ,call-name ',slot)))
                                       slots)
                               form))
      (when (member '&key lambda-list)
        (setq form `(if (literal-keywords-p ,arguments ,places)
                        ,form
                        (unfused-call-form ,call-name ,arguments))))
      `(defmethod operator-fused-form ((,operator ,name) ,arguments
                                       &key ((:name ,call-name) (operator-name ,operator))
                                       &allow-other-keys)
         ,(format nil "The form for a call of ~(~a~) in a series expression." name)
         (declare (ignorable ,call-name))
         ,form)))

  (cl:defun unfused-method (name operator arguments form)
    "The method on APPLY-OPERATOR for the operator NAME. FORM gives the values, from what is in the
variables OPERATOR and ARGUMENTS."
    `(defmethod apply-operator ((,operator ,name) ,arguments &key &allow-other-keys)
       ,(format nil "The values of ~(~a~) where there's no loop to put it in." name)
       (declare (ignorable ,operator))
       (expansion-let ((*optimize-series-expressions* nil))
         ,form)))

  (cl:defun unfused-from-values (name lambda-list slots body)
    "The method on APPLY-OPERATOR for the operator NAME, which evaluates the forms of BODY with the
variables of LAMBDA-LIST and the SLOTS of the operator."
    (cl:let* ((operator (gensym "OPERATOR"))
              (arguments (gensym "ARGUMENTS"))
              (form `(apply #'(lambda ,lambda-list ,@body) ,arguments)))
      (unfused-method name operator arguments
                      (if slots
                          `(with-slots ,slots ,operator ,form)
                          form))))

  ;; Without :UNFUSED, the code comes from :FUSED: its forms are evaluated once more, with
  ;; variables in the place of the arguments, when the method is compiled.  These variables are
  ;; new, so the code can't bind them itself.

  (cl:defun unfused-by-cases (form parameters cases)
    "The code that calls the local macro FORM with T or NIL for each variable of PARAMETERS that says
if one is supplied. CASES has those for the parameters before these, the last first."
    (if (null parameters)
        `(,form ,@(reverse cases))
        (destructuring-bind (kind variable default supplied keyword) (first parameters)
          (declare (ignore variable default keyword))
          (cl:flet ((next (case)
                      (unfused-by-cases form (rest parameters) (cons case cases))))
            (cond ((null supplied)
                   (unfused-by-cases form (rest parameters) cases))
                  ((eq kind '&optional) ; if this isn't supplied, nothing after it is
                   `(if ,supplied
                        ,(next t)
                        (,form ,@(reverse cases)
                               ,@(mapcan #'(lambda (parameter) (when (fourth parameter) (list nil)))
                                         parameters))))
                  (t `(if ,supplied ,(next t) ,(next nil))))))))

  (cl:defun unfused-from-forms (name lambda-list parameters slots body)
    "The method on APPLY-OPERATOR for the operator NAME, from BODY, its option :FUSED. The other
arguments are those of FUSED-METHOD."
    (cl:let* ((operator (gensym "OPERATOR"))
              (arguments (gensym "ARGUMENTS"))
              (form (gensym "FORM"))
              (variables (parameter-variables parameters))
              (supplied (remove nil (mapcar #'fourth parameters)))
              (fresh (mapcar #'(lambda (variable) (cons variable (gensym (symbol-name variable))))
                             (append slots variables)))
              (renamed (mapcar #'(lambda (parameter)
                                   (destructuring-bind (kind variable default supplied keyword)
                                       parameter
                                     (list kind (cdr (assoc variable fresh)) default
                                           (cdr (assoc supplied fresh)) keyword)))
                               parameters)))
      (cl:flet ((fresh-name (variable)
                  (cdr (assoc variable fresh))))
        (unfused-method
         name operator arguments
         `(macrolet ((,form ,(mapcar #'fresh-name supplied)
                       ,(binding-form
                         (mapcar #'(lambda (slot) `(,slot ',(fresh-name slot))) slots)
                         `(cl:let ,(mapcar #'(lambda (variable)
                                               ;; The macro is called with T or NIL for some.
                                               (list variable
                                                     (if (member variable supplied)
                                                         (fresh-name variable)
                                                         `',(fresh-name variable))))
                                           variables)
                            ,@body))))
            (with-slots ,(mapcar #'(lambda (slot) (list (fresh-name slot) slot)) slots) ,operator
              (apply #'(lambda ,(encode-parameters renamed lambda-list)
                         (declare (ignorable ,@(mapcar #'fresh-name variables)))
                         ,(unfused-by-cases form renamed '()))
                     ,arguments)))))))

  (cl:defun fragment-methods (name lambda-list parameters slots fragment)
    "Two methods for the operator NAME, on OPERATOR-FUSED-FORM and APPLY-OPERATOR, from FRAGMENT, as
DECODE-FRAGMENT gives it. The other arguments are those of FUSED-METHOD."
    (cl:let* ((variables (parameter-variables parameters))
              ;; A slot that the loop doesn't use needn't have a value.
              (slots (remove-if-not #'(lambda (slot) (contains-p slot fragment)) slots))
              (names (append variables slots))
              (rest (second (find '&rest parameters :key #'first))))
      (list (fused-method name lambda-list parameters slots
                          `((fused-fragment-form
                             ',fragment
                             (list ,@(mapcar #'(lambda (variable)
                                                 `(cons ',variable ,(if (eq variable rest)
                                                                        `(cons 'list ,variable)
                                                                        variable)))
                                             names)))))
            (unfused-from-values name lambda-list slots
                                 `((declare (ignorable ,@variables))
                                   ,(binding-form
                                     (mapcar #'(lambda (slot) (list slot slot)) slots)
                                     (unfused-fragment-form fragment names)))))))

  (cl:defun operator-methods (name lambda-list options slots returns-series)
    "The methods for the operator NAME, which has the parameters of LAMBDA-LIST, the OPTIONS of
DEFINE-SERIES-OPERATOR and, among these, new SLOTS. RETURNS-SERIES is NIL if it's a collector."
    (cl:let* ((parameters (decode-parameters name lambda-list))
              (variables (parameter-variables parameters))
              (fused (assoc :fused options))
              (unfused (assoc :unfused options))
              (fragment (assoc :fragment options)))
      (dolist (slot slots)
        (when (member slot variables)
          (definition-error name "~s is both a slot and a parameter." slot)))
      (when (and fused fragment)
        (definition-error name "it has both :FUSED and :FRAGMENT."))
      (when (or fused fragment)
        (check-defaults name parameters))
      (when (and fused (not unfused) (member '&rest lambda-list))
        (definition-error name "with &REST it needs :UNFUSED as well as :FUSED."))
      (when (not (or fused unfused fragment (assoc :superclasses options)))
        (definition-error name "it has none of :FUSED, :FRAGMENT and :UNFUSED."))
      (destructuring-bind (&optional fused-method unfused-method)
          (cond (fragment
                 (fragment-methods name lambda-list parameters slots
                                   (decode-fragment name (cdr fragment) (append variables slots)
                                                    returns-series)))
                (fused
                 (list (fused-method name lambda-list parameters slots (cdr fused))
                       (when (not unfused)
                         (unfused-from-forms name lambda-list parameters slots (cdr fused)))))
                (unfused
                 ;; A superclass can have a form that does something else.
                 (list `(defmethod operator-fused-form ((operator ,name) arguments
                                                        &key (name (operator-name operator))
                                                        &allow-other-keys)
                          "An ordinary call, since there's no form for a loop."
                          (unfused-call-form name arguments)))))
        (remove nil (list fused-method
                          (if unfused
                              (unfused-from-values name lambda-list slots (cdr unfused))
                              unfused-method))))))

  (defmacro define-series-operator (name lambda-list &body options)
    "(define-series-operator name lambda-list {option}*)

Define NAME as an operator on series, which is called with arguments for LAMBDA-LIST, and return
NAME. In a series expression a call becomes part of the loop, and anywhere else NAME is an ordinary
function. Each option is a list, and may be there once:

(:DOCUMENTATION string) is the docstring of NAME, as a function and as a class.

(:FUSED {form}*) gives the form that stands for a call in a loop, made of other operators. The
variables of LAMBDA-LIST hold the forms in the call, as in a macro. The form should evaluate each of
them once.

(:FRAGMENT {part}*) states a new loop, in the place of :FUSED. See below.

(:UNFUSED {form}*) gives the values of a call without a loop. The variables hold the values of the
arguments, as in a function, and no series expression in it is made a loop. Without this option, the
code is made from :FUSED or :FRAGMENT. With &REST, :FUSED needs it.

(:RETURNS-SERIES nil) says that no call returns a series, so NAME is a collector: a call begins a
series expression. It's a function for #'NAME and for APPLY all the same. Where the Lisp doesn't
compile a call, as it may not at its prompt, the value is the same and there can be no loop. By
default NAME is a collector only if one of its superclasses is the class of one.

(:SLOTS {slot}*) gives the operator slots of its own, as DEFCLASS takes them. In the other options
the name of a slot is a variable for its value, or for a form that reads it. A slot of a superclass
has to be here again for that.

(:SUPERCLASSES {class}*) are classes to inherit slots and methods from.

NAME is a class too, of the metaclass SERIES-OPERATOR-CLASS, and a subclass of SERIES-OPERATOR. The
operator is an instance of it, and (FIND-SERIES-OPERATOR 'NAME) is that.

The parts of a :FRAGMENT are lists too, all but the second optional:

(:INPUTS {input}*) names the parameters that are series. In the body each has the next element as its
value. Every other parameter and slot has the value that it has before the loop. None can be set: it's
an error if the code does that with SETQ, SETF, INCF, PUSH or another operator of Common Lisp like
these, even where it binds the name again. What other macros and the :WRAPPERS do isn't checked. A
place inside the value, like (CAR ITEM), can be set.

(:OUTPUTS {output}*) names the variables that have the values to return: elements of a series, or
what's there after the loop for a collector.

(:VARIABLES {variable}*) are the variables of the loop, each a name or (name type first-value). In a
type and in (COERCE number type), a parameter that is a quoted type in the call stands for that type.

(:PROLOG {form}*) runs before the loop, (:BODY {form-or-label}*) for each element, and (:EPILOG
{form}*) after the loop. (GO :END) in the body ends the loop.

(:ALTERABLE {(output new-value form)}*) says how ALTER changes an element of an output, by evaluating
FORM with the variable NEW-VALUE bound.

(:WRAPPERS {(place (code) {form}*)}*) puts a form around the code, as in
(:LOOP (CODE) `(WITH-OPEN-FILE (FILE NAME) ,CODE)). PLACE is :LOOP, :EPILOG or :ALL.
A variable that such a form binds, like FILE, isn't one of the :VARIABLES.

An input is a name or (name :AT label :AT-END label). The element is then taken at the label :AT,
which can be jumped over or back to, so this series needn't move in step with the others. When it
ends, the body goes on at the label :AT-END, or the loop ends without one. An output is a name or
(name :AT label :SERIES boolean), where the element is given at the label. Each name and label must be
used for one thing only: it can't be the name of a function that the code calls."
    (when (not (and name (symbolp name)))
      (definition-error name "its name has to be a symbol."))
    (cl:let* ((options (decode-options name options
                                       '(:documentation :fused :fragment :unfused :returns-series
                                         :slots :superclasses)))
              (documentation (second (assoc :documentation options)))
              (superclasses (cdr (assoc :superclasses options)))
              (returns-series (or (assoc :returns-series options)
                                  (list :returns-series
                                        (notany #'collector-name-p superclasses))))
              (slots (cdr (assoc :slots options))))
      (when (not (typep (or (assoc :documentation options) '(nil "")) '(cons t (cons string null))))
        (definition-error name "its :DOCUMENTATION isn't one string."))
      (when (not (member (cdr returns-series) '((t) (nil)) :test #'equal))
        (definition-error name "its :RETURNS-SERIES isn't T or NIL."))
      `(eval-when (:compile-toplevel :load-toplevel :execute)
         (defclass ,name (,@superclasses
                          ,@(when (not (member 'series-operator superclasses)) '(series-operator)))
           ,slots
           (:metaclass series-operator-class)
           (:lambda-list ,@lambda-list)
           (:default-initargs ,@returns-series)
           ,@(when documentation `((:documentation ,documentation))))
         ,@(operator-methods name lambda-list options
                             (mapcar #'(lambda (slot) (if (consp slot) (car slot) slot)) slots)
                             (second returns-series))
         (setf (find-series-operator ',name) (make-instance ',name))
         ,@(when documentation `((setf (documentation ',name 'function) ,documentation)))
         ',name))))
