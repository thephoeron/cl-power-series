;;;; kernel/definers/fragment-parts.lisp

;;;; Copyright (c) 2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; A new loop for an operator, stated with a name for each of its parts. This is what the
;;;; option :FRAGMENT of DEFINE-SERIES-OPERATOR takes.

(in-package #:series-kernel)

;;; The parts become a list as FRAGL takes it: inputs, outputs, variables, alterable outputs,
;;; prolog, body, epilog, wrappers and purity.  Nothing reads the purity yet, so it's always T,
;;; which promises nothing about the code.

(eval-when (:compile-toplevel :load-toplevel :execute)

  (cl:defun definition-error (name message &rest arguments)
    "Signal the error that the definition of the operator NAME is wrong. MESSAGE is a format string
for ARGUMENTS."
    (error "The definition of the series operator ~s is wrong: ~?" name message arguments))

  (cl:defun decode-options (name options known)
    "OPTIONS as an alist from keywords to lists, once it's sure that each is a list that starts with
one of KNOWN, and that none is there twice."
    (cl:let ((found '()))
      (dolist (option options (nreverse found))
        (cond ((not (and (consp option) (member (car option) known)))
               (definition-error name "~s isn't one of the options ~{~s~^, ~}." option known))
              ((assoc (car option) found)
               (definition-error name "the option ~s is there twice." (car option)))
              (t (push option found))))))

  (cl:defun expand-backquotes (form)
    "FORM, with what the reader made of a backquote expanded, if that's a macro in this Lisp. A
variable after a comma can be out of reach before that."
    (cl:let* ((head (car (read-from-string "`(a ,b)")))
              (backquote (and (macro-function head) head)))
      (cl:labels ((expand (form)
                    (cond ((atom form) form)
                          ((and backquote (eq (car form) backquote))
                           (expand (macroexpand-1 form)))
                          (t (cons (expand (car form)) (expand (cdr form)))))))
        (expand form))))

  (cl:defun decode-port (name port options)
    "The name of PORT, an input or output of the operator NAME, and its OPTIONS as a property list.
OPTIONS says which are possible."
    (cond ((and port (symbolp port))
           (values port nil))
          ((and (consp port) (symbolp (car port)) (evenp (length (cdr port)))
                (loop for (key) on (cdr port) by #'cddr always (member key options)))
           (values (car port) (cdr port)))
          (t (definition-error name "~s isn't a name, or a list of one and some of the options ~
                                     ~{~s~^, ~}."
                               port options))))

  (cl:defun check-labels (name labels body)
    "Report an error unless each of LABELS, those of the off-line ports, is in BODY once, and is used
by one port alone."
    (dolist (label labels)
      (cond ((not (= (count label body) 1))
             (definition-error name "the label ~s of a port has to be in the :BODY once." label))
            ((not (= (count label labels) 1))
             (definition-error name "the label ~s is used for two ports." label)))))

  (cl:defun check-names (name names code)
    "Report an error if one of NAMES is there twice, or if CODE uses it for something else. Each
gets a new symbol in its place everywhere, so it can't be the name of a function that CODE calls,
or a part of a constant."
    (dolist (item names)
      (when (not (= (count item names) 1))
        (definition-error name "~s names two things in the :FRAGMENT." item)))
    (cl:labels ((check (form)
                  (when (consp form)
                    (cl:let ((used (cond ((eq (car form) 'quote)
                                          (find-if #'(lambda (item) (contains-p item (cdr form)))
                                                   names))
                                         ((eq (car form) 'cl:function)
                                          (find (cadr form) names))
                                         ((and (symbolp (car form)) (fboundp (car form)))
                                          (find (car form) names)))))
                      (when used
                        (definition-error name "the :FRAGMENT uses ~s for a variable or a label, ~
                                                and for something else too. Give it another name."
                                          used)))
                    (loop while (consp form) do (check (pop form))))))
      (check code)))

  (cl:defun place-variables (place)
    "The variables that get a new value when PLACE does. (CAR X) is a place in the value of X, so
that has none, but a new value for (GETF X :KEY) is one for X."
    (if (atom place)
        (list place)
        (case (car place)
          (values (mapcan #'place-variables (cdr place)))
          (getf (place-variables (second place)))
          ((the ldb mask-field) (place-variables (third place)))
          (t '()))))

  (cl:defun set-variables (form)
    "The variables that FORM sets itself, if it's a call of SETQ or of a macro of Common Lisp that
sets places."
    (cl:flet ((places (list)
                (mapcan #'place-variables list)))
      (case (car form)
        ((setq psetq setf psetf) (places (loop for (place) on (cdr form) by #'cddr collect place)))
        (multiple-value-setq (copy-list (second form)))
        ((incf decf pop remf) (places (list (second form))))
        ((push pushnew) (places (list (third form))))
        (rotatef (places (cdr form)))
        (shiftf (places (butlast (cdr form)))))))

  (cl:defun check-settings (name values code)
    "Report an error if CODE sets one of VALUES, the names of parameters and slots. What else reads
the same series would get the new value in a loop, and the old one without."
    (cl:labels ((check (form)
                  (when (consp form)
                    (cl:let ((set (find-if #'(lambda (item) (member item values))
                                           (set-variables form))))
                      (when set
                        (definition-error name "the :FRAGMENT sets ~s, a parameter or a slot, with ~s. ~
                                                Set a variable of its own in its place."
                                          set (car form))))
                    (loop while (consp form) do (check (pop form))))))
      (check code)))

  (cl:defun check-types (name variables)
    "Report an error if a type in VARIABLES has the name of one of them. It would get the new symbol
of that variable too. Only the form SERIES-ELEMENT-TYPE takes a variable."
    (cl:labels ((check (type)
                  (cond ((eq-car type 'series-element-type))
                        ((consp type) (check (car type)) (check (cdr type)))
                        ((assoc type variables)
                         (definition-error name "the :FRAGMENT uses ~s for a variable, and for a type ~
                                                 too. Give it another name."
                                           type)))))
      (dolist (entry variables)
        (check (second entry)))))

  (cl:defun decode-alterable (name entry outputs names)
    "ENTRY, a part of :ALTERABLE, as FRAGL has it: the output, the form that alters it, and the
variables that the form uses, which are some of NAMES."
    (if (and (consp entry) (= (length entry) 3) (member (first entry) outputs)
             (symbolp (second entry)))
        (destructuring-bind (output new form) entry
          `(,output ,(subst '*alt* new form)
                    ,@(remove-if-not #'(lambda (item) (contains-p item form)) names)))
        (definition-error name "~s in :ALTERABLE isn't an output, a variable for its new value, and ~
                                a form."
                          entry)))

  (cl:defun decode-wrapper (name entry)
    "ENTRY, a part of :WRAPPERS, as FRAGL has it: a function of the code, and what it goes around."
    (if (and (consp entry) (member (first entry) '(:loop :epilog :all))
             (consp (cdr entry)) (consp (second entry)))
        (destructuring-bind (place lambda-list &rest body) entry
          `(#'(lambda ,lambda-list ,@body) ,(if (eq place :all) t place)))
        (definition-error name "~s in :WRAPPERS isn't :LOOP, :EPILOG or :ALL, a list of one variable, ~
                                and a body."
                          entry)))

  (cl:defun decode-variable (name entry)
    "ENTRY, a part of :VARIABLES, as FRAGL has it: the variable, its type, and its first value."
    (cond ((and entry (symbolp entry)) (list entry t))
          ((and (consp entry) (symbolp (car entry)) (<= (length entry) 3))
           `(,(first entry) ,(if (cdr entry) (second entry) t) ,@(cddr entry)))
          (t (definition-error name "~s in :VARIABLES isn't a name, or a list of one, a type and a ~
                                     first value."
                               entry))))

  (cl:defun decode-fragment (name parts values returns-series)
    "The list, as FRAGL takes it, for PARTS, the option :FRAGMENT of the operator NAME. VALUES has
the names of its parameters and slots. Those that aren't among the :INPUTS are values that the loop
gets before it starts. RETURNS-SERIES says what the outputs are by default."
    (cl:let* ((parts (decode-options name parts '(:inputs :outputs :variables :alterable :prolog
                                                  :body :epilog :wrappers)))
              (code (subst `(go ,end) '(go :end)
                           (expand-backquotes
                            (mapcar #'(lambda (key) (cdr (assoc key parts)))
                                    '(:variables :alterable :prolog :body :epilog)))
                           :test #'equal))
              (labels '())
              (inputs (mapcar #'(lambda (port)
                                  (cl:multiple-value-bind (input options)
                                      (decode-port name port '(:at :at-end))
                                    (destructuring-bind (&key at at-end) options
                                      (when (not (member input values))
                                        (definition-error name "the input ~s isn't a parameter."
                                                          input))
                                      (when (and at-end (not at))
                                        (definition-error name "the input ~s has :AT-END without :AT."
                                                          input))
                                      (setq labels (list* at at-end labels))
                                      (list input t at at-end))))
                              (cdr (assoc :inputs parts))))
              (outputs (mapcar #'(lambda (port)
                                   (cl:multiple-value-bind (output options)
                                       (decode-port name port '(:at :series))
                                     (destructuring-bind (&key at (series returns-series)) options
                                       (push at labels)
                                       (list output series at))))
                               (cdr (assoc :outputs parts)))))
      (destructuring-bind (variables alterable prolog body epilog) code
        (setq variables (mapcar #'(lambda (entry) (decode-variable name entry)) variables))
        (when (null outputs)
          (definition-error name "the :FRAGMENT has no :OUTPUTS."))
        ;; An output that is nothing else is a variable of any type.
        (dolist (output (mapcar #'car outputs))
          (when (not (or (member output values) (assoc output variables)))
            (setq variables (append variables (list (list output t))))))
        (check-labels name (remove nil labels) body)
        (cl:let ((names (append values (mapcar #'car variables))))
          (check-names name (append names (remove-if-not #'symbolp body))
                       (list (mapcar #'cddr variables) (cdr code)))
          (check-settings name values (list (mapcar #'cddr variables) (cdr code)))
          (check-types name variables)
          (list inputs outputs variables
                (mapcar #'(lambda (entry)
                            (decode-alterable name entry (mapcar #'car outputs) names))
                        alterable)
                prolog body epilog
                (mapcar #'(lambda (entry) (decode-wrapper name entry))
                        (cdr (assoc :wrappers parts)))
                t)))))

  (cl:defun known-value (form)
    "Two values: the value of FORM and true, if FORM is a constant that can be read off."
    (cond ((eq-car form 'quote) (values (cadr form) t))
          ((or (consp form) (and (symbolp form) (not (keywordp form)) (not (member form '(t nil)))))
           (values nil nil))
          (t (values form t))))

  (cl:defun fold-coercion (form values)
    "FORM, or its value if it coerces one constant to another. VALUES is an alist from names to
forms."
    (if (and (eq-car form 'coerce) (= (length form) 3))
        (cl:let ((thing (sublis values (second form)))
                 (type (sublis values (third form))))
          (if (and (nth-value 1 (known-value thing)) (nth-value 1 (known-value type)))
              (handler-case (cl:let ((value (coerce (known-value thing) (known-value type))))
                              (if (numberp value) value form))
                (error () form))
              form))
        form))

  (cl:defun fill-fragment (fragment values)
    "FRAGMENT, from DECODE-FRAGMENT, for VALUES, an alist from the names of parameters and slots to
forms. Two values: the list as FRAGL takes it, with all of its inputs, and the forms for these. A
type that is known from VALUES is put into the fragment, and any other becomes T."
    (destructuring-bind (inputs outputs variables &rest code) fragment
      (cl:let* ((others (remove-if #'(lambda (entry) (assoc (car entry) inputs)) values))
                (constants (remove-if-not #'(lambda (entry) (nth-value 1 (known-value (cdr entry))))
                                          others))
                ;; A number, for one, is a constant and no type.
                (types (mapcan #'(lambda (entry)
                                   (cl:let ((value (known-value (cdr entry))))
                                     (when (or (eq-car (cdr entry) 'quote) (member value '(t nil)))
                                       (list (cons (car entry) value)))))
                               constants)))
        (setq variables
              (mapcar #'(lambda (entry)
                          (destructuring-bind (variable type &rest first-value) entry
                            (list* variable
                                   (if (some #'(lambda (other)
                                                 (and (contains-p (car other) type)
                                                      (not (assoc (car other) types))))
                                             others)
                                       t
                                       (sublis types type))
                                   (mapcar #'(lambda (form) (fold-coercion form others))
                                           first-value))))
                      variables))
        ;; A constant that isn't used any more needn't be computed.
        (cl:let ((used (remove-if #'(lambda (entry)
                                      (and (assoc (car entry) constants)
                                           (not (contains-p (car entry)
                                                            (list outputs (mapcar #'cddr variables)
                                                                  code)))))
                                  values)))
          (values `(,(mapcar #'(lambda (entry)
                                 (or (assoc (car entry) inputs) (list (car entry))))
                             used)
                    ,outputs ,variables ,@code)
                  (mapcar #'cdr used))))))

  (cl:defun fused-fragment-form (fragment values)
    "The form that puts FRAGMENT, from DECODE-FRAGMENT, into the graph. VALUES is an alist from the
names of parameters and slots to forms."
    (cl:multiple-value-bind (stuff forms) (fill-fragment fragment values)
      `(stated-fragment ',stuff ,@forms)))

  (cl:defun unfused-fragment-form (fragment names)
    "The form for FRAGMENT, from DECODE-FRAGMENT, as ordinary code. NAMES, those of its parameters
and slots, are variables there."
    `(fragl ,@(fill-fragment fragment (mapcar #'(lambda (name) (cons name name)) names))))

  (cl:defun stated-fragment-opt (stuff &rest values)
    "The fragment that STUFF describes, a quoted list, with VALUES for its inputs."
    (apply-literal-frag (cons (cadr stuff) values)))

  (record-kernel-operator 'stated-fragment #'stated-fragment-opt #'yes))
