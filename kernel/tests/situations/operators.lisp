;;;; kernel/tests/situations/operators.lisp

;;;; Copyright (c) 2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Operators as objects: the kernel's own, and those that a user adds. The classic SERIES
;;;; has none, so these tests are skipped there. Covers fragments/operators and
;;;; definers/operators.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite operators
  :parent situations
  :documentation "Operators as objects.")

(defun user-operator-results (names arguments)
  "What the functions called NAMES in user-operators.lisp give for ARGUMENTS, as one list. The
file is compiled and loaded first, as a user's would be, and SERIES has nothing to report."
  (setf *last-series-error* nil)
  (let ((*standard-output* (make-broadcast-stream)))
    (uiop:with-temporary-file (:pathname output :type (pathname-type (compile-file-pathname "a")))
      (load (compile-file (asdf:system-relative-pathname "cl-power-series"
                                                         "kernel/tests/situations/user-operators.lisp")
                          :output-file output))))
  (expect-equal nil *last-series-error*)
  (mapcar #'(lambda (name)
              (apply (find-symbol (symbol-name name) '#:series-kernel/user-operators) arguments))
          names))

(defun calls-p (name form)
  "True if the symbol called NAME is anywhere in FORM."
  (if (consp form)
      (or (calls-p name (car form)) (calls-p name (cdr form)))
      (and (symbolp form) (string= name form))))

(defparameter *doubled*
  '(progn
    (defclass doubled (series-operator)
      ()
      (:metaclass closer-mop:funcallable-standard-class)
      (:documentation "Each number of a series times two."))
    (defmethod operator-fused-form ((operator doubled) arguments &key &allow-other-keys)
      "The form for a loop."
      `(map-fn 'number #'(lambda (x) (* 2 x)) ,@arguments))
    (defmethod apply-operator ((operator doubled) arguments &key &allow-other-keys)
      "The series, without a loop."
      (map-fn 'number #'(lambda (x) (* 2 x)) (first arguments)))
    (setf (find-series-operator 'doubled) (make-instance 'doubled)))
  "The form that defines an operator which returns a series.")

(defparameter *product-of*
  '(progn
    (defclass product-of (series-operator)
      ()
      (:default-initargs :returns-series nil)
      (:metaclass closer-mop:funcallable-standard-class)
      (:documentation "The product of a series of numbers."))
    (defmethod operator-fused-form ((operator product-of) arguments &key &allow-other-keys)
      "The form for a loop."
      `(collect-product ,@arguments))
    (defmethod apply-operator ((operator product-of) arguments &key &allow-other-keys)
      "The product, without the optimization."
      (reduce #'* (collect (first arguments))))
    (setf (find-series-operator 'product-of) (make-instance 'product-of)))
  "The form that defines a collector.")

(deftest operators-that-a-user-adds
    (:suite operators
     :claim "an operator and a collector of a user's file work in the functions after them there"
     :tags (find-series-operator operator-fused-form apply-operator))
  (when (classic-p) (skip-trial))
  (expect-equal '(10/3) (user-operator-results '(#:mean-of-totals) '((1 2 3))))
  (expect-equal '(:none) (user-operator-results '(#:mean-of-totals) '(()))))

(deftest operator-in-a-loop
    (:suite operators
     :claim "a user's operator is part of the loop, and gives the same unoptimized"
     :tags (series-operator operator-fused-form apply-operator))
  (when (classic-p) (skip-trial))
  (expect-equal '(2 4 6) (both-ways-after *doubled* '(collect (doubled (scan '(1 2 3))))))
  (optimized '(collect (doubled (scan '(1 2 3)))))
  (expect-equal '(nil t) (list (calls-p '#:doubled *last-series-loop*)
                               (calls-p '#:tagbody *last-series-loop*)))
  (expect-equal '(2 4) (both-ways '(let ((numbers (doubled #Z(1 2)))) (collect numbers))))
  ;; Without an answer that it returns a series, each collector would have a loop of its own.
  (expect-equal '((2 4) 6)
                (optimized '(let ((numbers (doubled (scan '(1 2)))))
                             (list (collect numbers) (collect-sum numbers)))))
  (expect-equal '(nil nil) (list (calls-p '#:doubled *last-series-loop*)
                                 (calls-p '#:generator *last-series-loop*)))
  (expect-equal '(4 8) (both-ways '(collect (doubled (doubled #Z(1 2))))))
  (expect-equal '(2 4) (both-ways '(collect (funcall #'doubled #Z(1 2))))))

(deftest operator-as-a-function
    (:suite operators
     :claim "the name of an operator that returns a series is a function, and it's the operator"
     :tags (find-series-operator))
  (when (classic-p) (skip-trial))
  (expect-equal '(2 4) (both-ways-after *doubled* '(collect (doubled #Z(1 2)))))
  (expect-equal '((t t doubled) ((2) (4)))
                (both-ways '(cl:let ((operator (find-series-operator 'doubled)))
                             (list (list (eq operator #'doubled) (functionp operator)
                                         (operator-name operator))
                                   (mapcar #'(lambda (series) (collect series))
                                           (mapcar #'doubled (list #Z(1) #Z(2)))))))))

(deftest collector-of-a-user
    (:suite operators
     :claim "a user's collector begins a loop, and its object can be called"
     :tags (find-series-operator operator-fused-form apply-operator))
  (when (classic-p) (skip-trial))
  (expect-equal 24 (both-ways-after *product-of* '(product-of (scan '(2 3 4)))))
  (optimized '(product-of (scan '(2 3 4))))
  (expect-equal nil (calls-p '#:product-of *last-series-loop*))
  (setf *last-series-loop* nil)
  (unoptimized '(product-of (scan '(2 3 4))))
  (expect-equal nil *last-series-loop*)
  (expect-equal 1 (both-ways '(product-of #Z())))
  (expect-equal '(2 12) (both-ways '(mapcar (find-series-operator 'product-of)
                                     (list #Z(1 2) #Z(3 4)))))
  (expect-equal 6 (both-ways '(funcall #'product-of #Z(1 2 3))))
  (expect-equal '(6 (1 2 3)) (both-ways '(let ((numbers #Z(1 2 3)))
                                          (list (product-of numbers) (collect numbers))))))

(deftest operator-without-a-fused-form
    (:suite operators
     :claim "an operator without a fused form works, and blocks the optimization"
     :tags (operator-fused-form))
  (when (classic-p) (skip-trial))
  (expect-equal '(3 2 1)
                (both-ways-after
                 '(progn
                   (defclass reversed (series-operator)
                     ()
                     (:metaclass closer-mop:funcallable-standard-class)
                     (:documentation "A series from its end to its start."))
                   (defmethod apply-operator ((operator reversed) arguments
                                              &key &allow-other-keys)
                     "The new series."
                     (scan (reverse (collect (first arguments)))))
                   (setf (find-series-operator 'reversed) (make-instance 'reversed)))
                 '(collect (reversed (scan '(1 2 3))))))
  (expect-values '((3 2 1) 13)
                 (with-violation-number '(collect (reversed (scan '(1 2 3)))))))

(deftest later-keyword-arguments
    (:suite operators
     :claim "the generic functions, and methods on them, take keyword arguments that come later"
     :tags (operator-fused-form apply-operator))
  (when (classic-p) (skip-trial))
  (both-ways *doubled*)
  (expect-equal '(map-fn (4) 3)
                (both-ways
                 '(list (first (operator-fused-form (find-series-operator 'doubled) '(x)
                                                    :environment nil :not-there-yet 1))
                        (collect (apply-operator (find-series-operator 'doubled) (list #Z(2))
                                                 :not-there-yet 1))
                        (apply-operator (find-series-operator 'collect-sum) (list #Z(1 2))
                                        :not-there-yet 1)))))

(deftest keyword-arguments-of-generic-functions
    (:suite operators
     :claim "each exported generic function, and each method on it, takes other keyword arguments"
     :tags (operator-fused-form apply-operator))
  (when (classic-p) (skip-trial))
  (let ((found '()))
    (do-external-symbols (name '#:series-kernel)
      (let* ((function (and (fboundp name) (fdefinition name)))
             (methods (and (typep function 'generic-function)
                           ;; A slot's reader and writer take what the standard says.
                           (remove-if #'(lambda (method)
                                          (typep method 'closer-mop:standard-accessor-method))
                                      (closer-mop:generic-function-methods function)))))
        (when methods
          (push name found)
          (expect-equal (list name '())
                        (list name
                              (remove-if #'(lambda (lambda-list)
                                             (subsetp '(&key &allow-other-keys) lambda-list))
                                         (cons (closer-mop:generic-function-lambda-list function)
                                               (mapcar #'closer-mop:method-lambda-list
                                                       methods))))))))
    (expect-equal '(apply-operator operator-fused-form) (sort found #'string<))))

(deftest operator-with-two-names
    (:suite operators
     :claim "a call by one name of an operator doesn't depend on its other name, also without a fused form"
     :tags (find-series-operator operator-fused-form))
  (when (classic-p) (skip-trial))
  (both-ways-after
   '(progn
     (defclass labelled (series-operator)
       ((label :initarg :label :reader label-of :documentation "What goes before the elements."))
       (:default-initargs :returns-series nil)
       (:metaclass closer-mop:funcallable-standard-class)
       (:documentation "A list of a label and the elements."))
     (defmethod apply-operator ((operator labelled) arguments &key &allow-other-keys)
       "The list, without a loop."
       (cons (label-of operator) (apply (find-series-operator 'collect) arguments))))
   nil)
  (flet ((define-names (last)
           `(progn (setf (find-series-operator 'by-one-name) (make-instance 'labelled :label 'first))
                   (setf (find-series-operator 'by-another) (find-series-operator 'by-one-name))
                   (setf (find-series-operator 'by-one-name) ,last)
                   nil)))
    (dolist (last '((make-instance 'labelled :label 'second) nil))
      (expect-equal '(first 1 2)
                    (both-ways-after (define-names last) '(by-another (scan '(1 2)))))
      ;; Here nothing says that the argument is a series, so the optimization isn't blocked.
      (expect-equal '(first 1 2)
                    (both-ways '(cl:let ((x (cl:funcall 'scan '(1 2)))) (by-another x)))))))

(deftest environment-of-an-operator
    (:suite operators
     :claim "the fused form is asked for with the lexical environment of the call"
     :tags (operator-fused-form))
  (when (classic-p) (skip-trial))
  (expect-equal '(11 12)
                (both-ways-after
                 '(progn
                   (defclass shifted (series-operator)
                     ()
                     (:metaclass closer-mop:funcallable-standard-class)
                     (:documentation "The numbers plus ten times a number that is known at compile time."))
                   (defmethod operator-fused-form ((operator shifted) arguments
                                                   &key environment &allow-other-keys)
                     "The form for a loop. The product is made here, so the macro has to be known."
                     (destructuring-bind (numbers amount) arguments
                       (let ((ten-times (* 10 (macroexpand-1 amount environment))))
                         `(map-fn 'number #'(lambda (x) (+ x ,ten-times)) ,numbers))))
                   (defmethod apply-operator ((operator shifted) arguments &key &allow-other-keys)
                     "The series, without a loop."
                     (destructuring-bind (numbers amount) arguments
                       (map-fn 'number #'(lambda (x) (+ x (* 10 amount))) numbers)))
                   (setf (find-series-operator 'shifted) (make-instance 'shifted)))
                 '(macrolet ((amount () 1))
                   (collect (shifted (scan '(1 2)) (amount)))))))

(deftest operators-of-the-kernel
    (:suite operators
     :claim "the object of an operator of SERIES can be called where it takes values alone"
     :tags (find-series-operator apply-operator))
  (when (classic-p) (skip-trial))
  (expect-equal '(3 7) (both-ways '(mapcar (find-series-operator 'collect-sum)
                                    (list #Z(1 2) #Z(3 4)))))
  (expect-equal '((1 2) "ab" b)
                (both-ways '(list (apply (find-series-operator 'collect) (list #Z(1 2)))
                             (cl:funcall (find-series-operator 'collect) 'string
                              #Z(#\a #\b))
                             (cl:funcall (find-series-operator 'collect-max) #Z(1 2) #Z(a b)))))
  (expect-equal '((3) (3 2))
                (both-ways '(mapcar #'(lambda (type function series)
                                        (multiple-value-list
                                         (cl:funcall (find-series-operator 'collect-fn)
                                          type #'(lambda () (values 0 0)) function series)))
                             (list t '(values integer integer))
                             (list #'+ #'(lambda (sum count x) (values (+ sum x) (1+ count))))
                             (list #Z(1 2) #Z(1 2)))))
  (expect-equal '(1 2 :end)
                (both-ways '(cl:let ((g (cl:funcall (find-series-operator 'generator) #Z(1 2))))
                             (list (next-in g) (next-in g) (next-in g :end)))))
  (expect-equal '(collect scan) (both-ways '(mapcar #'operator-name
                                             (mapcar #'find-series-operator '(collect scan)))))
  (expect-equal '(nil nil) (both-ways '(list (find-series-operator 'car)
                                        (find-series-operator 'nothing-of-this-name))))
  (expect-equal :error (handler-case (unoptimized '(cl:funcall (find-series-operator 'let) 1))
                         (error () :error))))

(deftest name-of-an-operator
    (:suite operators
     :claim "an operator can have several names, lose one, and is printed with its first"
     :tags (find-series-operator operator-name))
  (when (classic-p) (skip-trial))
  (both-ways-after *doubled* nil)
  (expect-equal '(2) (both-ways-after '(setf (find-series-operator 'twice)
                                        (find-series-operator 'doubled))
                                      '(collect (twice #Z(1)))))
  (expect-equal 3 (both-ways-after '(setf (find-series-operator 'total)
                                      (find-series-operator 'collect-sum))
                                    '(total (scan '(1 2)))))
  (optimized '(total (scan '(1 2))))
  (expect-equal nil (calls-p '#:generator *last-series-loop*))
  ;; The collectors of SERIES are macros, and under another name they are functions as well.
  (expect-equal '(nil (3 7)) (both-ways '(list (macro-function 'total)
                                          (mapcar #'total (list #Z(1 2) #Z(3 4))))))
  (expect-equal t (both-ways '(cl:let ((text (prin1-to-string (find-series-operator 'twice))))
                               (and (search "DOUBLED" text) (not (search "TWICE" text))))))
  (expect-equal '(nil nil nil)
                (both-ways-after '(setf (find-series-operator 'twice) nil)
                                 '(list (find-series-operator 'twice) (fboundp 'twice)
                                   (null (find-series-operator 'doubled)))))
  (expect-equal :error (handler-case (unoptimized '(setf (find-series-operator 'twice) 2))
                         (error () :error))))

(deftest function-in-the-place-of-an-operator
    (:suite operators
     :claim "a later DEFUN takes the name of an operator for an ordinary function"
     :tags (find-series-operator defun))
  (when (classic-p) (skip-trial))
  (both-ways-after *product-of* nil)
  (expect-equal '((5) nil)
                (both-ways-after '(defun product-of (x) (list x))
                                 '(list (product-of 5) (find-series-operator 'product-of)))))
