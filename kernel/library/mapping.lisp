;;;; kernel/library/mapping.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors, for the changes since SERIES 2.2.11.
;;;; The code is from s-code.lisp of SERIES, whose notice is:
;;;;
;;;; Copyright Massachusetts Institute of Technology, Cambridge, Massachusetts.
;;;;
;;;; Permission to use, copy, modify, and distribute this software and its
;;;; documentation for any purpose and without fee is hereby granted,
;;;; provided that this copyright and permission notice appear in all
;;;; copies and supporting documentation, and that the name of M.I.T. not
;;;; be used in advertising or publicity pertaining to distribution of the
;;;; software without specific, written prior permission. M.I.T. makes no
;;;; representations about the suitability of this software for any
;;;; purpose.  It is provided "as is" without express or implied warranty.
;;;;
;;;;     M.I.T. DISCLAIMS ALL WARRANTIES WITH REGARD TO THIS SOFTWARE, INCLUDING
;;;;     ALL IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS, IN NO EVENT SHALL
;;;;     M.I.T. BE LIABLE FOR ANY SPECIAL, INDIRECT OR CONSEQUENTIAL DAMAGES OR
;;;;     ANY DAMAGES WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS,
;;;;     WHETHER IN AN ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION,
;;;;     ARISING OUT OF OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS
;;;;     SOFTWARE.

;;;; MAP-FN, SCAN-FN, COLLECT-FN and their relatives, and the reader for #M.

(in-package #:series-kernel)

(declaim (special *state*))

(setf (documentation '*state* 'variable)
      "The variables that the functions of a fragment use so far, as
HANDLE-NON-SERIES-STUFF returns them.")

(cl:defun list-of-next (at-end list-of-generators)
  "The next element of each of LIST-OF-GENERATORS, in a list. AT-END is called if there is none."
  (mapcar #'(lambda (g) (do-next-in g at-end)) list-of-generators))

(cl:defun values-of-next (at-end list-of-generators)
  "The next element of each of LIST-OF-GENERATORS, as values. AT-END is called if there is none."
  (polyapply #'(lambda (g) (do-next-in g at-end)) list-of-generators))

;; HELPER
(cl:defun handle-fn-arg (frag function params)
  "FUNCTION and PARAMS, as two values. If FUNCTION isn't a quoted function with required parameters
alone, it's computed when the expression runs: FRAG gets an input for it, whose variable takes its
place, and PARAMS has the form."
  (unless (or (and (eq-car function 'function)
                   (or (symbolp (cadr function))
                       (and (eq-car (cadr function) 'lambda)
                            (every #'(lambda (a)
                                       (and (symbolp a)
                                            (not (member a lambda-list-keywords))))
                                   (cadr (cadr function))))))
              (and (eq-car function 'lambda)
                   (every #'(lambda (a)
                              (and (symbolp a)
                                   (not (member a lambda-list-keywords))))
                          (cadr function))))
    (cl:let ((fn-var (new-var 'function)))
      (+arg (make-sym :var fn-var) frag)
      (setq params (nconc params (list function)))
      (setq function fn-var)))
  (values function params))

;; HELPER
(cl:defun handle-fn-call (frag out-vars fn in-vars &optional (last? nil))
  "A list of one form that sets OUT-VARS to the values of FN for IN-VARS. Variables of SERIES's LET
that FN uses become inputs of FRAG, and are linked where LAST? is true, which is for the last
function of the fragment. Until then *STATE* has them. The macros in FN are expanded apart from
the series expression, so that there can be others in it."
  (declare (type list out-vars)
           (type list in-vars))
  (cl:let ((*in-series-expr* nil) (*not-straight-line-code* nil)
           (*user-names* nil) (*renames* *renames*) (fn-quoted? nil))
    (when (eq-car fn 'lambda)
      (setq fn-quoted? t))
    (when (eq-car fn 'function)
      (setq fn-quoted? t)
      (setq fn (cadr fn)))
    (cl:multiple-value-bind (fn free-ins free-outs setqed state)
        (handle-non-series-stuff fn *state*)
      (declare (ignore setqed))
      (setq *state* state)
      (when last?
        (dolist (entry free-ins)
          (cl:let ((arg (make-sym :var (car entry))))
            (+arg arg frag)
            (+dflow (cdr entry) arg)))
        (dolist (entry free-outs)
          (cl:let ((new (make-sym :var (car entry)))
                   (v (cdr entry)))
            (when (not (find (car entry) (args frag) :key #'var))
              (add-aux frag (car entry) t))
            (setf (free-out new) v)
            (+ret new frag)
            (rplacd (assoc v *renames*) new))))
      (setq fn (if (not fn-quoted?)
                   `(cl:funcall ,fn)
                   `(,fn)))
      (cond ((null out-vars) `((,@fn ,@in-vars)))
            ((= (length out-vars) 1)
             `((setq ,(car out-vars) (,@fn ,@in-vars))))
            (t `((multiple-value-setq ,out-vars (,@fn ,@in-vars))))))))

;; API
(defS map-fn (type function &rest args)
  "(map-fn type function &rest args)

The higher-order function MAP-FN supports the general concept of mapping.  The TYPE argument is a
type specifier indicating the type of values returned by FUNCTION.  The VALUES construct can be
used to indicate multiple types; however, TYPE cannot indicate zero values.  If TYPE indicates m
types t1, ..., tm, then MAP-FN returns m series T1, ..., Tm, where Ti has the type (SERIES ti).
The argument FUNCTION is a function.  The remaining arguments are all series, and the output ends
with the shortest of them.  Without any, it's unbounded."
  (cl:let ((n (length (decode-type-arg type))))
    (setq args (copy-list args))
    (cond ((= n 1)
           (fragl ((function) (args)) ((items t))
                  ((items t)
                   (list-of-generators list (mapcar #'generator args)))
                  ()
                  ()
                  ((setq items (cl:multiple-value-call function
                                 (values-of-next #'(lambda () (go end))
                                                 list-of-generators))))
                  ()
                  ()
                  :fun)) ; Assumes impure function for now
          (t (values-lists n (apply #'map-fn t
                                    #'(lambda (&rest vals)
                                        (multiple-value-list
                                         (apply function vals)))
                                    args)))))
  :optimizer
  (cl:let* ((types (decode-type-arg (must-be-quoted type)))
            (params nil)
            (frag (make-frag :impure :fun))
            (in-vars (n-gensyms (length args) (symbol-name '#:m-)))
            (out-vars (n-gensyms (length types) (symbol-name '#:items-)))
            (*state* nil))
    (dolist (var out-vars)
      (+ret (make-sym :var var :series-var-p t) frag))
    (setf (aux frag)
          (makeaux (mapcar #'list out-vars types)))
    (multiple-value-setq (function params)
      (handle-fn-arg frag function params))
    (setq params (mapcar #'retify (nconc params args)))
    (dolist (var in-vars)
      (+arg (make-sym :var var :series-var-p t) frag))
    (setf (body frag) (handle-fn-call frag out-vars function in-vars t))
    (apply-frag frag params)))

;; OPTIMIZER
(cl:defun scan-fn-opt (wrap-fn inclusive-p type init step
                       &optional (test nil test-p))
  "The fragment of a SCAN-FN, or of a SCAN-FN-INCLUSIVE if INCLUSIVE-P is true. WRAP-FN is the
function of an ENCAPSULATED, or NIL."
  (cl:let* ((types (decode-type-arg (must-be-quoted type)))
            (params nil)
            (frag (make-frag :impure :fun))
            (state-vars (n-gensyms (length types) (symbol-name '#:state-)))
            (out-vars (n-gensyms (length types) (symbol-name '#:items-)))
            (*state* nil))
    (when wrap-fn
      (add-wrapper frag wrap-fn))
    (dolist (var out-vars)
      (+ret (make-sym :var var :series-var-p t) frag))
    (setf (aux frag)
          (makeaux (append (mapcar #'list state-vars types)
                           (mapcar #'list out-vars types))))
    (multiple-value-setq (init params) (handle-fn-arg frag init params))
    (multiple-value-setq (step params) (handle-fn-arg frag step params))
    (when test-p
      (multiple-value-setq (test params)
        (handle-fn-arg frag test params)))
    (setq params (mapcar #'retify params))
    (setf (prolog frag) (makeprolog (handle-fn-call frag state-vars init
                                                    nil)))
    (cl:let ((output-expr `(setq ,@(mapcan #'list out-vars state-vars))))
      (if (not inclusive-p)
          (setf (body frag)
                `(,@(if test-p
                        `((if ,(car (handle-fn-call frag nil test
                                                    state-vars))
                              (go ,end))))
                  ,output-expr
                  ,(car (handle-fn-call frag state-vars step state-vars
                                        t))))
          (cl:let ((done (new-var 'd)))
            (add-literal-aux frag done 'boolean nil)
            (setf (body frag)
                  `((if ,done (go ,end))
                    ,(car (handle-fn-call frag (list done) test state-vars))
                    ,output-expr
                    (if (not ,done)
                        ,(car (handle-fn-call frag state-vars step state-vars
                                              t))))))))
    (apply-frag frag params)))

;; OPTIMIZER
(cl:defun collect-fn-opt (wrap-fn type inits function &rest args)
  "The fragment of a COLLECT-FN. WRAP-FN is the function of an ENCAPSULATED, or NIL."
  (declare (type list args))
  (cl:let* ((types (decode-type-arg (must-be-quoted type)))
            (params nil)
            (frag (make-frag :impure :fun))
            (in-vars (n-gensyms (length args) (symbol-name '#:items-)))
            (out-vars (n-gensyms (length types) (symbol-name '#:c-)))
            (*state* nil))
    (when wrap-fn
      (add-wrapper frag wrap-fn))
    (dolist (var out-vars)
      (+ret (make-sym :var var) frag))
    (setf (aux frag)
          (makeaux (mapcar #'list out-vars types)))
    (multiple-value-setq (inits params) (handle-fn-arg frag inits params))
    (multiple-value-setq (function params) (handle-fn-arg frag function params))
    (setq params (mapcar #'retify (nconc params args)))
    (dolist (var in-vars)
      (+arg (make-sym :var var :series-var-p t)
            frag)) ; must be before other possible args
    (setf (prolog frag) (makeprolog (handle-fn-call frag out-vars inits nil)))
    (setf (body frag)
          (handle-fn-call frag out-vars function (append out-vars in-vars) t))
    (apply-frag frag params)))

(cl:defun basic-collect-list (items)
  "The elements of the series ITEMS in a list. COLLECT is a macro, and can't be used here."
  (expansion-let ((*optimize-series-expressions* nil))
    (fragl ((items t)) ((lst))
           ((lastcons cons (list nil))
            (lst list))
           ()
           ((setq lst lastcons))
           ((setq lastcons (setf (cdr lastcons) (cons items nil))))
           ((setq lst (cdr lst)))
           ()
           nil)))

(cl:defun scan-multi-out->scan-list-out (fn type init step test)
  "The series that FN, which is SCAN-FN or SCAN-FN-INCLUSIVE, makes of INIT, STEP and TEST for the
values of TYPE, as one series of lists."
  (expansion-let ((*optimize-series-expressions* nil))
    (cl:let ((n (length (decode-type-arg type))))
      (cl:flet ((new-init () (forceL n (multiple-value-list (cl:funcall init))))
                (new-step (state) (forceL n (multiple-value-list (apply step state))))
                (new-test (state) (apply test state)))
        (declare (indefinite-extent #'new-init #'new-step #'new-test))
        (cl:funcall fn t #'new-init #'new-step #'new-test)))))

(defmacro encapsulated-macro (encapsulating-fn scanner-or-collector)
  "ENCAPSULATED where it isn't optimized. A scanner runs to its end at once there."
  (unless (or (eq-car encapsulating-fn 'function)
              (eq-car encapsulating-fn 'lambda))
    (ers 68 "~%First ENCAPSULATING arg " encapsulating-fn
         " is not quoted function."))
  (cond ((and (or (eq-car scanner-or-collector 'scan-fn)
                  (eq-car scanner-or-collector 'scan-fn-inclusive))
              (= (length scanner-or-collector) 5))
         (cl:let ((body `(basic-collect-list
                          (scan-multi-out->scan-list-out
                           #',(car scanner-or-collector)
                           ,@(cdr scanner-or-collector)))))
           `(cl:let ((data ,(cl:funcall (eval encapsulating-fn) body)))
              ;; The type has the number of outputs, also when there are no elements.
              (values-lists (length (decode-type-arg ,(cadr scanner-or-collector)))
                            (scan data)))))
        ((eq-car scanner-or-collector 'collect-fn)
         (cl:funcall (eval encapsulating-fn) scanner-or-collector))
        (t (ers 69 "~%Malformed second arg to ENCAPSULATING arg "
                scanner-or-collector "."))))

;; API
(defS encapsulated (encapsulating-fn scanner-or-collector)
  "(encapsulated encapsulating-fn scanner-or-collector)

Specifies an encapsulating form to be used with a scanner or collector.  ENCAPSULATING-FN is a
quoted function that takes the code of the loop and returns it with the form around it.
SCANNER-OR-COLLECTOR is a call of SCAN-FN with a test, SCAN-FN-INCLUSIVE or COLLECT-FN."
  encapsulated-macro
  :optimizer
  (progn
    (unless (or (eq-car encapsulating-fn 'function)
                (eq-car encapsulating-fn 'lambda))
      (ers 68 "~%First ENCAPSULATING arg " encapsulating-fn
           " is not quoted function."))
    (cond ((and (or (eq-car scanner-or-collector 'scan-fn)
                    (eq-car scanner-or-collector 'scan-fn-inclusive))
                (= (length scanner-or-collector) 5))
           (apply #'scan-fn-opt encapsulating-fn
                  (eq-car scanner-or-collector 'scan-fn-inclusive)
                  (cdr scanner-or-collector)))
          ((eq-car scanner-or-collector 'collect-fn)
           (apply #'collect-fn-opt encapsulating-fn (cdr scanner-or-collector)))
          (t (ers 69 "~%Malformed second arg to ENCAPSULATING arg "
                  scanner-or-collector "."))))
  :trigger t
  :discriminator (or (eq-car (caddr call) 'scan-fn)
                     (eq-car (caddr call) 'scan-fn-inclusive)))

(cl:defun basic-collect-fn (inits function &rest args)
  "COLLECT-FN for one value. COLLECT-FN is a macro, and can't be used here."
  (declare (dynamic-extent args))
  (declare (type list args))
  (cl:flet ((gen-unopt ()
              (expansion-let ((*optimize-series-expressions* nil))
                (fragl ((inits) (function) (args))
                       ((result))
                       ((result t (cl:funcall inits))
                        (list-of-generators list (mapcar #'generator args)))
                       ()
                       ()
                       ((setq result (cl:multiple-value-call function
                                       result
                                       (values-of-next #'(lambda () (go end))
                                                       list-of-generators))))
                       ()
                       ()
                       :fun)))) ; assumes function is impure for now
    (eoptif-q
      (funcase (fun inits)
        ((name anonymous)
         (efragl ((function) (args))
                 `(((result))
                   ((result t (,(if (symbolp fun) fun (process-fn fun))))
                    (list-of-generators list (mapcar #'generator args)))
                   ()
                   ()
                   ((setq result (cl:multiple-value-call function
                                   result
                                   (values-of-next #'(lambda () (go end))
                                                   list-of-generators))))
                   ()
                   ()
                   :fun))) ; assumes function is impure for now
        (t
         (funcase (f function)
           ((name anonymous)
            (efragl ((inits) (args))
                    `(((result))
                      ((result t (cl:funcall inits))
                       (list-of-generators list (mapcar #'generator args)))
                      ()
                      ()
                      ((setq result (cl:multiple-value-call (function ,f)
                                      result
                                      (values-of-next #'(lambda () (go end))
                                                      list-of-generators))))
                      ()
                      ()
                      :fun))) ; assumes function is impure for now
           (t
            (gen-unopt)))))
      (gen-unopt))))

;; API
(defS collect-fn (type inits function &rest args)
  "(collect-fn type inits function &rest args)

Computes a cumulative value by applying FUNCTION to the value so far and the elements of the
series ARGS.  INITS is a function that returns the initial value(s).  Like COLLECTING-FN, but only
the last element of each series is returned, or the initial value(s) if there is none."
  (cl:let ((n (length (decode-type-arg type))))
    (setq args (copy-list args))
    (cond ((= n 1) (apply #'basic-collect-fn inits function args))
          (t (values-list
              (apply #'basic-collect-fn
                     #'(lambda ()
                         (forceL n (multiple-value-list (cl:funcall inits))))
                     #'(lambda (state &rest args)
                         (declare (dynamic-extent args))
                         (forceL n (multiple-value-list
                                    (apply function (nconc state args)))))
                     args)))))
  :optimizer
  (apply #'collect-fn-opt nil type inits function args)
  :trigger t)

;;; To do without INITS, have one more value that acts as a flag.

;; API
(defS collecting-fn (type inits function &rest args)
  "(collecting-fn type inits function &rest args)

Computes cumulative values by applying FUNCTION to the elements of the series ARGS, s1, ..., sn.
TYPE specifies the type of values returned by FUNCTION.  INITS is a function that returns the
initial values for the series.  The output series, t1, ..., tm, are computed as follows:

 (values t1[0] ... tm[0]) =
   (multiple-value-call function (funcall inits) s1[0] ... sn[0])

 (values t1[j] ... tm[j]) =
   (funcall function t1[j-1] ... tm[j-1] s1[j] ... sn[j])

where s1[j], ..., sn[j] are the j'th elements of the n input series."
  (cl:let ((n (length (decode-type-arg type))))
    (setq args (copy-list args))
    (cond ((= n 1)
           (fragl ((inits) (function) (args)) ((result t))
                  ((result t (cl:funcall inits))
                   (list-of-generators list (mapcar #'generator args)))
                  ()
                  ()
                  ((setq result (cl:multiple-value-call function
                                  result
                                  (values-of-next #'(lambda () (go end))
                                                  list-of-generators))))
                  ()
                  ()
                  :fun)) ; assumes function is impure for now
          (t (values-lists n
                           (apply #'collecting-fn t
                                  #'(lambda ()
                                      (forceL n (multiple-value-list (cl:funcall inits))))
                                  #'(lambda (state &rest args)
                                      (declare (dynamic-extent args))
                                      (forceL n (multiple-value-list
                                                 (apply function (append state args)))))
                                  args)))))
  :optimizer
  (cl:let* ((types (decode-type-arg (must-be-quoted type)))
            (params nil)
            (frag (make-frag :impure :fun))
            (in-vars (n-gensyms (length args) (symbol-name '#:items-)))
            (out-vars (n-gensyms (length types) (symbol-name '#:c-)))
            (*state* nil))
    (dolist (var out-vars)
      (+ret (make-sym :var var :series-var-p t) frag))
    (setf (aux frag)
          (makeaux (mapcar #'list out-vars types)))
    (multiple-value-setq (inits params) (handle-fn-arg frag inits params))
    (multiple-value-setq (function params) (handle-fn-arg frag function params))
    (setq params (mapcar #'retify (nconc params args)))
    (dolist (var in-vars)
      (+arg (make-sym :var var :series-var-p t) frag))
    (setf (prolog frag) (makeprolog (handle-fn-call frag out-vars inits nil)))
    (setf (body frag)
          (handle-fn-call frag out-vars function (append out-vars in-vars) t))
    (apply-frag frag params)))

;; API
(defS scan-fn (type init step &optional (test nil test-p))
  "(scan-fn type init step &optional test)

Enumerates a series.  TYPE specifies the type of the value(s) returned by INIT and STEP.  The
elements are computed as follows:

 (values t1[0] ... tm[0]) = (funcall init)
 (values t1[j] ... tm[j]) = (funcall step t1[j-1] ... tm[j-1])

where t1, ..., tm are the output series.

If TEST is not specified, the output is unbounded.  If TEST is specified, the output is terminated
when (funcall test t1[j] ... tm[j]) is non-NIL.  The elements that cause termination are not part
of the output."
  (cl:let ((n (length (decode-type-arg type))))
    (when (not test-p)
      (setq test #'never))
    (cond ((= n 1)
           (fragl ((init) (step) (test)) ((prior-state t))
                  ((state t (cl:funcall init))
                   (prior-state t))
                  ()
                  ()
                  ((if (cl:funcall test state) (go end))
                   (prog1 (setq prior-state state)
                     (setq state (cl:funcall step state))))
                  ()
                  ()
                  :fun)) ; assumes init step and test are impure for now
          (t (cl:let ((data (scan-multi-out->scan-list-out
                             #'scan-fn type init step test)))
               (values-lists n data)))))
  :optimizer
  (if test-p
      (scan-fn-opt nil nil type init step test)
      (scan-fn-opt nil nil type init step)))

;; API
(defS scan-fn-inclusive (type init step test)
  "(scan-fn-inclusive type init step test)

Enumerates a series.  TYPE specifies the type of the value(s) returned by INIT and STEP.  The
elements are computed as follows:

 (values t1[0] ... tm[0]) = (funcall init)
 (values t1[j] ... tm[j]) = (funcall step t1[j-1] ... tm[j-1])

where t1, ..., tm are the output series.

The output is terminated when (funcall test t1[j] ... tm[j]) is non-NIL.  The elements that cause
termination are part of the output."
  (cl:let ((n (length (decode-type-arg type))))
    (cond ((= n 1)
           (fragl ((init) (step) (test)) ((prior-state t))
                  ((state t (cl:funcall init))
                   (prior-state t) (done t nil))
                  ()
                  ()
                  ((if done (go end))
                   (setq done (cl:funcall test state))
                   (prog1 (setq prior-state state)
                     (if (not done) (setq state (cl:funcall step state)))))
                  ()
                  ()
                  :fun)) ; assumes init step and test are impure for now
          (t (cl:let ((data (scan-multi-out->scan-list-out
                             #'scan-fn-inclusive type init step test)))
               (values-lists n data)))))
  :optimizer
  (scan-fn-opt nil t type init step test))

;; CODEGEN
(cl:defun mapit (type fn args)
  "The MAP-FN form that maps FN, the name of a function or macro or a LAMBDA expression, over ARGS,
for values of TYPE."
  (if (not (symbolp fn))
      `(map-fn ',type (function ,fn) ,@args)
      (cl:let ((vars (do ((a args (cdr a))
                          (l nil (cons (gensym "V-") l)))
                         ((null a) (return l)))))
        `(map-fn ',type (function (lambda ,vars (,fn ,@vars))) ,@args))))

(cl:defun abbreviated-map-fn-reader (stream subchar arg)
  "Read #M, or #nM with the number of values ARG, as the symbol of the macro that does the mapping."
  (declare (ignore stream subchar))
  (case arg
    ((nil) '\#M)
    (1 '\#1M)
    (2 '\#2M)
    (3 '\#3M)
    (4 '\#4M)
    (5 '\#5M)
    (otherwise
     (error "The numeric argument to #M must be between 1 and 5 inclusive"))))

(defmacro \#M (fn &rest args)
  "Map FN over the series ARGS, as MAP-FN does. The reader gives this for #M."
  (mapit t fn args))

(defmacro \#1M (fn &rest args)
  "Map FN over the series ARGS, as MAP-FN does. The reader gives this for #1M."
  (mapit t fn args))

(defmacro \#2M (fn &rest args)
  "Map FN over the series ARGS, as MAP-FN does, for two values. The reader gives this for #2M."
  (mapit '(values t t) fn args))

(defmacro \#3M (fn &rest args)
  "Map FN over the series ARGS, as MAP-FN does, for three values. The reader gives this for #3M."
  (mapit '(values t t t) fn args))

(defmacro \#4M (fn &rest args)
  "Map FN over the series ARGS, as MAP-FN does, for four values. The reader gives this for #4M."
  (mapit '(values t t t t) fn args))

(defmacro \#5M (fn &rest args)
  "Map FN over the series ARGS, as MAP-FN does, for five values. The reader gives this for #5M."
  (mapit '(values t t t t t) fn args))

;; API
(defS collect-ignore (items)
  "(collect-ignore items)

Like COLLECT, but any output that would have been returned is discarded.  In particular, no
results are consed at all. The value NIL is returned."
  (fragl ((items t)) (nil) () () () () () () nil)
  :trigger t)
