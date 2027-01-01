;;;; kernel/library/mapping.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors, for the changes since SERIES 2.2.11.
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

;; Next we have the definitions of the basic higher order functions.

(declaim (special *state*))

;; Helping functions

(cl:defun list-of-next (at-end list-of-generators)
  (mapcar #'(lambda (g) (do-next-in g at-end)) list-of-generators))

(cl:defun values-of-next (at-end list-of-generators)
  (polyapply #'(lambda (g) (do-next-in g at-end)) list-of-generators))

;; HELPER
;;
;; If function is not a simple quoted function, then a non-series
;; input is added to frag, and a parameter is added to params so that
;; the function will get processed right.
(cl:defun handle-fn-arg (frag function params)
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
;;
;; This makes code for `(multiple-value-setq ,out-vars (funcall ,fn ,@
;; in-vars)). It always returns a list of a single statement.  Also,
;; any free references to series::let vars are made non-series inputs
;; of frag and hooked up to the right things.  (Note macro expansion
;; has to be done in a nested context so that nested series
;; expressions will be ok.) (Note also that this has to bypass what
;; usually happens when macroexpanding function quoted things.  Things
;; should be sructured differently so that this is not necessary.)
(cl:defun handle-fn-call (frag out-vars fn in-vars &optional (last? nil))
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
  "(map-fn type function &rest series-inputs)

The higher-order function map-fn supports the general concept of
mapping. The TYPE argument is a type specifier indicating the type of
values returned by FUNCTION. The values construct can be used to
indicate multiple types; however, TYPE cannot indicate zero values. If
TYPE indicates m types , then map-fn returns m series T1, ..., Tm,
where Ti has the type (series ). The argument FUNCTION is a
function. The remaining arguments (if any) are all series. "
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

;; needed because collect is a macro
(cl:defun basic-collect-list (items)
  (compiler-let ((*optimize-series-expressions* nil))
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
  (compiler-let ((*optimize-series-expressions* nil))
    (cl:let ((n (length (decode-type-arg type))))
      (cl:flet ((new-init () (forceL n (multiple-value-list (cl:funcall init))))
                (new-step (state) (forceL n (multiple-value-list (apply step state))))
                (new-test (state) (apply test state)))
        (declare (indefinite-extent #'new-init #'new-step #'new-test))
        (cl:funcall fn t #'new-init #'new-step #'new-test)))))

(defmacro encapsulated-macro (encapsulating-fn scanner-or-collector)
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
  "Specifies an encapsulating form to be used with a scanner or collector."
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

;;needed because collect-fn is macro
(cl:defun basic-collect-fn (inits function &rest args)
  (declare (dynamic-extent args))
  (declare (type list args))
  (cl:flet ((gen-unopt ()
              (compiler-let ((*optimize-series-expressions* nil))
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
  "(collect-fn type init-function function &rest args)

Computes a cumulative value by applying FUNCTION to the elements of ITEMS.
INIT-FUNCTION specifies the initial value(s).  Like COLLECTING-FN, but
only the last element of each series is returned."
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

;;; Hint to users: to avoid inits, add an extra init that acts like a flag.

;; API
(defS collecting-fn (type inits function &rest args)
  "(collecting-fn type init function &rest series-inputs)

Computes cumulative values by applying FUNCTION to the elements of
ITEMS.  TYPE specifies the type of values returned by FUNCTION.  INIT
is a function that returns the initial values for the series.  The
output, t1,..., tm, are computed as follows:

 (values t1[0] ... tm[0] =
	(multiple-value-call function (funcall init) s1[0] ... sn[0])
	
 (values t1[j] ... tm[j] =
	(funcall function t1[j-1] ... tm[j-1] s1[j] ... sn[j])

where s1[j],...,sn[j] are the j'th elements of the n input series.	
"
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

Enumerates a series.  TYPE specifies the type of the value(s) returned
by INIT and STEP.  The elements are computed as follows:

 (values t1[0] ... tm[0]) = (funcall init)
 (values t1[j] ... tm[j]) = (funcall step t1[j-1] ... tm[j-1])

where t1, ..., tm are the output series.

If TEST is not specified, the output is unbounded.  If TEST is
specified, the output is terminated when (funcall tests t1[j]
... tm[j]) is non-NIL.  The elements that cause termination are 
not part of the output."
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
  "(scan-fn-inclusive type init step &optional test)

Enumerates a series.  TYPE specifies the type of the value(s) returned
by INIT and STEP.  The elements are computed as follows:

 (values t1[0] ... tm[0]) = (funcall init)
 (values t1[j] ... tm[j]) = (funcall step t1[j-1] ... tm[j-1])

where t1, ..., tm are the output series.

If TEST is not specified, the output is unbounded.  If TEST is
specified, the output is terminated when (funcall tests t1[j]
... tm[j]) is non-NIL.  The elements that cause termination are 
part of the output."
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

;;; various easy ways of doing mapping

;; CODEGEN
(cl:defun mapit (type fn args)
  (if (not (symbolp fn))
      `(map-fn ',type (function ,fn) ,@args)
      (cl:let ((vars (do ((a args (cdr a))
                          (l nil (cons (gensym "V-") l)))
                         ((null a) (return l)))))
        `(map-fn ',type (function (lambda ,vars (,fn ,@vars))) ,@args))))

;; put on #M
(cl:defun abbreviated-map-fn-reader (stream subchar arg)
  (declare (ignore stream subchar))
  (case arg
    ((nil) '\#M) ; the macros actually do the work.
    (1 '\#1M)
    (2 '\#2M)
    (3 '\#3M)
    (4 '\#4M)
    (5 '\#5M)
    (otherwise
     (error "The numeric argument to #M must be between 1 and 5 inclusive"))))

; (set-dispatch-macro-character #\# #\M (cl:function abbreviated-map-fn-reader))

(defmacro \#M (fn &rest args) (mapit t fn args))

(defmacro \#1M (fn &rest args) (mapit t fn args))

(defmacro \#2M (fn &rest args) (mapit '(values t t) fn args))

(defmacro \#3M (fn &rest args) (mapit '(values t t t) fn args))

(defmacro \#4M (fn &rest args) (mapit '(values t t t t) fn args))

(defmacro \#5M (fn &rest args) (mapit '(values t t t t t) fn args))

;; API
(defS collect-ignore (items)
  "(collect-ignore series)

Like COLLECT, but any output that would have been returned is
discarded.  In particular, no results are consed at all."
  (fragl ((items t)) (nil) () () () () () () nil)
  :trigger t)
