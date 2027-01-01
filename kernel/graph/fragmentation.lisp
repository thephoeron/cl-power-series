;;;; kernel/graph/fragmentation.lisp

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

;;;; Turning an expression into fragments with links between them.

(in-package #:series-kernel)

;; This macro-expands everything in the code making sure that all free
;; variables (that are not free in the whole series expression) are
;; appropriately changed to gensyms.  It returns the new code plus
;;
;; (a) list of pairs of internal var gensyms and external values.
;;     Typically, dflow should be inserted from the external values to
;;     ports made with these gensyms.
;;
;; (b) list of pairs of output gensyms and the actual var names they modify.
;; (c) list of vars from the list CHECK-SETQ that are setqed.
;;
;; If the state argument is supplied, it contains lists of input and
;; output info that is used to initialize things. error messages are
;; issued if a series value is used in an improper context.

(cl:defun handle-non-series-stuff (code &optional (state nil) (check-setq nil))
  "CODE with its macros expanded, and with a new variable in the place of each of SERIES's own, and
four more values: 1. a list of conses of a new variable and the output whose value it takes. 2. a
list of conses of a new variable and the variable of the user's that it sets. 3. the variables of
the list CHECK-SETQ that CODE sets. 4. both lists in the form that STATE has, for going on with
more code. An error says where a series is used and can't be."
  (cl:let ((free-ins (car state)) (free-outs (cadr state)) (setqed nil))
    (setq code
          (m-&-r code
                 #'(lambda (cd)
                     (when (and check-setq (symbolp cd) *being-setqed*
                                (member cd check-setq))
                       (setq setqed (adjoin cd setqed)))
                     (cl:let ((c (if (frag-p cd)
                                     (retify cd)
                                     cd))
                              temp)
                       (when (sym-p c)
                         (if *being-setqed*
                             (if (setq temp (assoc c free-outs))
                                 (setq c (car (cdr temp)))
                                 (cl:let ((new (if (setq temp (assoc c free-ins))
                                                   (car (cdr temp))
                                                   (new-var 'freeout)))
                                          (v (car (rassoc cd *renames*))))
                                   (push (cons c (cons new v)) free-outs)
                                   (setq c new)))
                             (if (setq temp (assoc c free-ins))
                                 (setq c (car (cdr temp)))
                                 (cl:let ((arg (if (setq temp (assoc c free-outs))
                                                   (car (cdr temp))
                                                   (new-var 'freein))))
                                   (when (series-var-p c)
                                     (when *not-straight-line-code*
                                       (rrs 20 "~%Not straight line code~%" code))
                                     (when (not *in-series-expr*)
                                       (rrs 12 "~%Series var " (car (rassoc c *renames*))
                                            " referenced in nested non-series LAMBDA.")))
                                   (push (cons c (cons arg c)) free-ins)
                                   (setq c arg)))))
                       c))))
    (values code (mapcar #'cdr free-ins) (mapcar #'cdr free-outs)
            setqed (list free-ins free-outs))))

;; This parses code down to fundamental chunks creating a graph of the
;; expression.  Note that macroexpanding and renaming is applied while
;; this happens. (`fragmentation')

;; FRAGMENTATION
(cl:defun decode-type-arg (type &optional (allow-zero nil))
  "The list of types that TYPE, the type of a form, has for its values, or * for any values. An
error says so if there are none, unless ALLOW-ZERO is true."
  (cond ((eq type '*) '*)
        ((eq-car type 'values)
         (when (and (not allow-zero) (equal type '(values)))
           (ers 62
                "~%The type (VALUES) specified where at least one value required."))
         (subst t '* (cdr type)))
        ((and (not (symbolp type)) (functionp type))
         (ers 70 "~%Function supplied where type expected."))
        (t (list type))))

;; FRAGMENTATION
(cl:defun pass-through-frag (rets)
  "A new fragment of the graph whose outputs are the values of RETS."
  (cl:let ((frag (make-frag)))
    (dolist (ret rets)
      (cl:let* ((series-p (series-var-p ret))
                (in (new-var 'passin))
                (in-sym (make-sym :var in :series-var-p series-p))
                (out-sym (make-sym :var in :series-var-p series-p)))
        (+arg in-sym frag)
        (+ret out-sym frag)
        (+dflow ret in-sym)))
    (+frag frag)))

;; FRAGMENTATION
;;
;; note this can assume that the vars are gensyms that they only
;; appear where they are really used.  HERE with the way if works,
;; because it will not catch nested lets!

;; This is only called from isolate-non-series
(cl:defun map-exp (exp vars)
  "EXP with its parts that have none of VARS taken out, for a loop that maps EXP over VARS. Three
values: the forms that compute these parts before the loop, the rest of EXP, and the variables
between the two. VARS must be used in EXP for nothing else, and a LET inside EXP isn't understood."
  (cl:let ((prolog-exps nil)
           (new-aux nil))
    (cl:labels ((map-exp0 (exp) ; can assume exp contains vars
                  (cond ((symbolp exp) exp)
                        ((eq (car exp) 'if) exp)
                        ((not-expr-like-special-form-p (car exp))
                         (ers 99 "~%Implicit mapping cannot be applied to the special form "
                              (car exp)))
                        (t `(,(car exp)
                             ,@(mapcar #'(lambda (x)
                                           (cond ((contains-any vars x) (map-exp0 x))
                                                 ((or (symbolp x)
                                                      (constantp x)
                                                      (eq-car x 'cl:function)
                                                      (eq-car x 'cl:lambda)) x)
                                                 (t (cl:let ((v (new-var 'm)))
                                                      (push v new-aux)
                                                      (push `(setq ,v ,x) prolog-exps)
                                                      v))))
                                       (cdr exp)))))))
      (declare (dynamic-extent #'map-exp0))
      (cl:let ((body-exp (map-exp0 exp)))
        (values (nreverse prolog-exps) body-exp (nreverse new-aux))))))

;; FRAGMENTATION
;;
;; note that this does implicit mapping when appropriate.  Note also
;; that it only maps the absolute minimum necessary.  This is to
;; ensure that things will come out the same no matter how they were
;; syntactically expresssed in the input.  Also mapping of special
;; forms other than if is not allowed. If it were it could lead to all
;; kinds of problems with binding scopes and scopes for gos and the
;; like.

;; This is called only from fragify
(cl:defun isolate-non-series (n code)
  "A new fragment of the graph that computes CODE, which isn't of SERIES, for N values. Where CODE
uses a series and implicit mapping is on, no more than needs it is mapped. Special forms other
than IF aren't mapped, since their bindings and jumps could go wrong."
  (cl:multiple-value-bind (exp free-ins free-outs)
      (handle-non-series-stuff code)
    (cl:let* ((vars (n-gensyms n (symbol-name '#:out-)))
              (mapped-inputs nil)
              (frag (make-frag :aux (makeaux (mapcar #'(lambda (v) (list v t)) vars)))))
      (dolist (entry free-ins)
        (cl:let ((arg (make-sym :var (car entry))))
          (when (and *series-implicit-map* (series-var-p (cdr entry)))
            (push (car entry) mapped-inputs)
            (setf (series-var-p arg) t))
          (+arg arg frag)
          (+dflow (cdr entry) arg)))
      (dolist (v vars)
        (+ret (make-sym :var v :series-var-p mapped-inputs) frag))
      (when (zerop n)
        (setf (must-run frag) t))
      (if (null mapped-inputs)
          (setf (prolog frag) (makeprolog (list (make-general-setq vars exp))))
          (cl:multiple-value-bind (prolog-exps body-exp new-aux)
              (map-exp exp mapped-inputs)
            (when prolog-exps
              (setf (prolog frag) (makeprolog prolog-exps))
              (dolist (a new-aux)
                (add-aux frag a t)))
            (setf (body frag) (list (make-general-setq vars body-exp)))))
      (dolist (entry free-outs)
        (cl:let ((new (make-sym :var (car entry)
                                :series-var-p mapped-inputs))
                 (v (cdr entry)))
          (when (not (find (car entry) (args frag) :key #'var))
            (add-aux frag (car entry) t))
          (setf (free-out new) v)
          (+ret new frag)
          (rplacd (assoc v *renames*) new)))
      (+frag frag))))

;; FRAGMENTATION
(cl:defun fragify (code type)
  "A new fragment of the graph that computes CODE, for values of TYPE."
  (cl:let* ((expansion (my-macroexpand code))
            (ret (when (symbolp expansion)
                   (cdr (assoc expansion *renames*))))
            (types (decode-type-arg type t)))
    (coerce-to-types types
                     (cond ((frag-p expansion) expansion) ; must always make a new frag
                           ((sym-p ret) (annotate code (pass-through-frag (list ret))))
                           ((eq-car expansion 'the)
                            (fragify (caddr expansion) (cadr expansion)))
                           ((eq-car expansion 'values)
                            ;; The values are those of the expansion, not of CODE:
                            ;; (NTH-VALUE 0 x) becomes (VALUES x), and has one value.
                            (cl:let ((rets (mapcar #'(lambda (form)
                                                       (car (rets (fragify form t))))
                                                   (cdr expansion))))
                              (when (and (cdr rets) (some #'series-var-p rets))
                                (rrs 7 "~%VALUES returns multiple series:~%" code))
                              (annotate code (pass-through-frag rets))))
                           (t (annotate code (isolate-non-series
                                              (if (listp types)
                                                  (length types)
                                                  1)
                                              expansion)))))))

;; Have to be careful not to macroexpand things twice. If you did, you
;; could get two copies of some frags on *graph*. Note that a type of
;; '* means any number of arguments.
(cl:defun retify (code &optional (type t))
  "The output that has the value of CODE, which is of TYPE. A form isn't expanded twice, since that
could put its fragments into the graph twice."
  (if (sym-p code)
      code ; might have been retified/fragified before.
      (cl:let* ((expansion (my-macroexpand code))
                (ret (when (symbolp expansion)
                       (cdr (assoc expansion *renames*)))))
        (if (sym-p ret)
            ret
            (car (rets (fragify expansion type)))))))

;;; What the following is doing with the free variables may not be
;;; quite right.  All in all, it is pretty scary if you refer to local
;;; lexical vars in a fn in a series expression.  HERE Note that for
;;; the moment, Series does not realize that you have used a variable
;;; if this is the only way you use it.
(cl:defun process-fn (code)
  "CODE, a function inside a series expression, with its macros expanded and its variables renamed.
A variable of the expression that is used nowhere else isn't seen to be used."
  (cl:let ((*in-series-expr* nil) (*not-straight-line-code* nil)
           (*user-names* nil) (*renames* *renames*))
    (cl:multiple-value-bind (fn free-ins free-outs)
        (handle-non-series-stuff code)
      (dolist (f free-ins)
        (setq fn (nsubst (var (cdr f)) (car f) fn)))
      (dolist (f free-outs)
        (setq fn (nsubst (cdr f) (car f) fn)))
      fn)))
