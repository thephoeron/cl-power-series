;;;; kernel/library/producing.lisp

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

;;;; PRODUCING, for operators written out as a loop.

(in-package #:series-kernel)

;; HELPER
(cl:defun protect-from-setq (in type)
  "Let the body of IN's fragment set the variable of the input IN, by giving it a copy of the value.
TYPE is the type of the variable."
  (cl:let ((frag (fr in))
           (var (var in))
           (new (new-var 'in)))
    (coerce-to-type type in)
    (if (not (series-var-p in))
        (add-nonliteral-aux (fr in) var type new)
        (progn
          (add-aux (fr in) var type)
          (if (not (off-line-spot in))
              (push `(setq ,var ,new) (body frag))
              (nsubst-inline `((setq ,var ,new)) (off-line-spot in) (body frag) t))))
    (setf (var in) new)))

;; CHECKER
(cl:defun validate-producing (output-list input-list body)
  "Report an error if these aren't the parts of a PRODUCING form. Two values: the inputs that are
read by NEXT-IN and the outputs that are written by NEXT-OUT."
  (when (not (and (every #'(lambda (f) (eq-car f 'declare)) (butlast body))
                  (eq-car (car (last body)) 'loop)
                  (eq-car (cadr (car (last body))) 'tagbody)))
    (ers 73 "~%PRODUCING body not of the form ({DECL}* (LOOP (TAGBODY ...)))~%"
         (list* 'producing output-list input-list body)))
  (when (null output-list)
    (ers 74 "~%PRODUCING fails to have any outputs~%"
         (list* 'producing output-list input-list body)))
  (mapc #'(lambda (p) (normalize-pair p nil)) output-list)
  (mapc #'(lambda (p) (normalize-pair p nil)) input-list)
  (cl:let ((visited-inputs nil) (visited-outputs nil))
    (dolist (f (cdadar (last body)))
      (cond ((and (eq-car f 'setq)
                  (eq-car (caddr f) 'next-in))
             (when (not (and (null (cdddr f))
                             (cadr (caddr f)) (symbolp (cadr (caddr f)))
                             (find (cadr (caddr f)) input-list
                                   :key #'(lambda (e) (when (consp e) (car e))))
                             (not (member (cadr (caddr f)) visited-inputs))
                             (cddr (caddr f))))
               (ers 75 "~%Malformed NEXT-IN call: " (caddr f)))
             (push (cadr (caddr f)) visited-inputs))
            ((eq-car f 'next-out)
             (when (not (and (null (cdddr f))
                             (member (cadr f) output-list)
                             (not (member (cadr f) visited-outputs))))
               (ers 76 "~%Malformed NEXT-OUT call: " f))
             (push (cadr f) visited-outputs))))
    (values visited-inputs visited-outputs)))

;; CHECKER
(cl:defun check-propagations (propagations series-inputs output-list)
  "Report error 81 if an output is to get the alterability of something that isn't a series input.
PROPAGATIONS are the pairs of input and output that the declarations name."
  (dolist (pair propagations)
    (when (and (member (cadr pair) output-list)
               (not (member (car pair) series-inputs)))
      (ers 81 "~%PRODUCING can't pass on the alterability of what isn't a series input: "
           (cons 'propagate-alterability pair)))))

;; TRANSLATOR
(cl:defun basic-prod-form->frag-body (forms input-alist series-output-alist)
  "FORMS, the statements of the TAGBODY in a PRODUCING form, as the body of a fragment. The alists
have the ports for the variables. This says for each port that it carries a series, and where it's
off-line. An input that is read before anything else passes in step with the loop, if it ends the
form when it runs out."
  (setq forms ; this replaces the form in quoted lists too
        (subst `(go ,end) `(terminate-producing) forms :test #'equal))
  (cl:let ((revbody nil)
           (state :prolog)
           (epilog-start
            (do ((l (cons nil (reverse forms)) (cdr l)))
                ((or (null (cdr l)) (not (eq-car (cadr l) 'next-out)))
                 (car l)))))
    (dolist (f forms)
      (cl:flet ((xform-assignment (destination from)
                  (list destination
                        (if (eq-car from 'next-in)
                            (cl:let* ((source (cadr from))
                                      (arg (cdr (assoc source input-alist)))
                                      (actions (cddr from))
                                      (ends-p (equal actions `((go ,end))))
                                      (e (new-var 'ee))
                                      (d (new-var 'dd))
                                      (-x- (new-var '-xxx-)))
                              (setf (series-var-p arg) t)
                              (cond ((and ends-p (eq state :prolog)) ; it's on-line
                                     nil)
                                    (ends-p
                                     (setf (off-line-spot arg) -x-) (push -x- revbody))
                                    (t (setq state :middle)
                                     (setf (off-line-spot arg) -x-)
                                     (setf (off-line-exit arg) e)
                                     (setq revbody
                                           (append (reverse `(,-x- (go ,d) ,e ,@actions ,d))
                                                   revbody))))
                              (var arg))
                            (progn
                              (setq state :middle)
                              from)))))
        (declare (dynamic-extent #'xform-assignment))
        (cond ((and (consp f) (case (car f) ((setq) t)))
               (cl:multiple-value-bind (vars lastbind binds) (detangle2 (cdr f))
                 (unless (cdr lastbind)
                   (ers 50 "~%missing value in assignment: " f))
                 ;; SETF isn't supported here.
                 (cl:let ((expr (cons 'setq
                                      (mapcan #'xform-assignment vars binds))))
                   (push expr revbody))))
              ((eq-car f 'next-out)
               (setq state (if (or (eq state :epilog) (eq f epilog-start))
                               :epilog
                               :middle))
               (cl:let* ((ret (cdr (assoc (cadr f) series-output-alist)))
                         (-x- (new-var '-xxxx-)))
                 (setf (series-var-p ret) t)
                 (push `(setq ,(var ret) ,(caddr f)) revbody)
                 (when (not (eq state :epilog))
                   (setf (off-line-spot ret) -x-)
                   (push -x- revbody))))
              (t (setq state :middle)
               (push f revbody)))))
    (nreverse revbody)))

;; OPTIMIZER
(cl:defun optimize-producing (output-list input-list body)
  "The fragment of a PRODUCING form."
  (cl:let ((series-ins (validate-producing output-list input-list body)))
    (cl:multiple-value-bind (bod type-alist propagations)
        (decode-dcls body '(types props))
      (check-propagations propagations series-ins output-list)
      (cl:let* ((forms (cdadar bod))
                (frag (make-frag :impure t))
                (input-alist nil)
                (series-output-alist nil)
                (*renames* *renames*)
                (new-renames *renames*))
        (dolist (p (append (remove-if-not #'consp output-list) input-list))
          (setq p (normalize-pair p nil))
          (cl:let* ((value (retify (cadr p)
                                   (or (cdr (assoc (caar p) type-alist)) t)))
                    (arg (make-sym :var (gensym (root (caar p)))
                                   :series-var-p
                                   (not (null (member (caar p) series-ins))))))
            (+arg arg frag)
            (+dflow value arg)
            (setf (free-out value) (caar p))
            (push (cons (caar p) (var arg)) new-renames)
            (push (cons (caar p) arg) input-alist)))
        (setq *renames* new-renames) ; only now, as in a LET
        (dolist (p output-list)
          (if (consp p)
              (+ret (make-sym :var (var (cdr (assoc (car p) input-alist)))) frag)
              (cl:let ((ret (make-sym :var (gensym (root p)) :series-var-p t))
                       (type (cdr (assoc p type-alist))))
                (cl:flet ((upgrade-type (typ)
                            (if (eq-car typ 'series)
                                (cadr typ)
                                typ)))
                  (declare (dynamic-extent #'upgrade-type))
                  (if (eq-car type 'series)
                      (setq type (cadr type))
                      (if (eq-car type 'or)
                          (setq type (cons 'or (mapcar #'upgrade-type (cdr type))))
                          (setq type t))))
                (+ret ret frag)
                (add-aux frag (var ret) type)
                (push (cons p (var ret)) *renames*)
                (push (cons p ret) series-output-alist))))
        (cl:let* ((label-alist nil) (new-forms nil))
          (dolist (f forms)
            (cond ((not (symbolp f)) (push f new-forms))
                  (t (cl:let ((new (gensym (root f))))
                       (push (cons `(go ,f) `(go ,new)) label-alist)
                       (push new new-forms)))))
          (when label-alist
            (setq forms (sublis label-alist (nreverse new-forms) :test #'equal))))
        (cl:let ((*in-series-expr* nil)
                 (*not-straight-line-code* nil)
                 (body (basic-prod-form->frag-body
                        forms input-alist series-output-alist)))
          (cl:multiple-value-bind (bod free-ins free-outs setqed)
              (handle-non-series-stuff `(progn ,@body) nil
                                       (mapcar #'(lambda (s) (var (cdr s)))
                                               input-alist))
            (setf (body frag) (cdr bod))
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
                (rplacd (assoc v *renames*) new)))
            (dolist (v setqed)
              (protect-from-setq
               (cdr (find-if #'(lambda (s)
                                 (eq v (var (cdr s))))
                             input-alist))
               (or (cdr (assoc (car (rassoc v *renames*))
                               type-alist))
                   t))))
          (dolist (pair propagations)
            (cl:let ((input (cdr (assoc (car pair) input-alist)))
                     (output (cdr (assoc (cadr pair) series-output-alist))))
              (when (and input output)
                (setf (var output) (var input)))))
          (+frag frag))))))

;; API
(defS producing (output-list input-list &rest body)
  "(producing output-list input-list {declaration}* (loop (tagbody {statement}*)))

PRODUCING computes and returns a group of series and non-series outputs given a group of series
and non-series inputs. The body has to be a LOOP of one TAGBODY.

The OUTPUT-LIST has the same syntax as the binding list of a LET.  The names of the variables must
be distinct from each other and from the names of the variables in the INPUT-LIST.  If there are N
variables in the OUTPUT-LIST, PRODUCING computes N outputs.  There must be at least one output
variable.  The variables act as the names for the outputs and can be used in either of two ways.
First, if an output variable has a value associated with it in the OUTPUT-LIST, then the variable
is treated as holding a non-series value.  The variable is initialized to the indicated value and
can be used in any way desired in the body.  The eventual output value is whatever value is in the
variable when the execution of the body terminates.  Second, if an output variable does not have a
value associated with it in the OUTPUT-LIST, the variable is given as its value a gatherer that
collects elements.  The only valid way to use the variable in the body is in a call on NEXT-OUT,
and there can be only one such call for it.  The output returned is a series containing these
elements.  If the body never terminates, this series is unbounded.

The INPUT-LIST also has the same syntax as the binding list of a LET.  The names of the variables
must be distinct from each other and the names of the variables in the OUTPUT-LIST.  The values
can be series or non-series.  If the value is not explicitly specified, it defaults to NIL.  The
variables act logically both as inputs and state variables and can be used in one of two ways.
First, if an input variable is associated with a non-series value, then it is given this value
before the evaluation of the body begins and can be used in any way desired in the body.  Second,
if an input variable is associated with a series, then the variable is given a generator
corresponding to this series as its initial value.  The only valid way to use the variable in the
body is in a call on NEXT-IN, of the form (SETQ var (NEXT-IN input {action}*)), and there can be
only one such call for it.  Once the actions have been executed, that call mustn't be reached again.

An input is on-line, so that it passes in step with the loop, if that call comes before everything
but other such calls, and its only action is (TERMINATE-PRODUCING).  Any other input is off-line.

The body ends when it evaluates (TERMINATE-PRODUCING)."
  non-opt-producing
  :optimizer
  (optimize-producing output-list input-list body)
  :trigger
  (dolist (pair (caddr call) nil)
    (when (and (consp pair) (cdr pair) (produces-optimizable-series (cadr pair)))
      (return t)))
  :discriminator
  (dolist (pair (cadr call) nil)
    (when (not (consp pair))
      (return t))))

(defmacro terminate-producing ()
  "Ends the PRODUCING form around it."
  `(go ,end))

;; This turns a producing form into a frag that fits the requirements
;; of a frag well enough that we can call FRAG->PHYSICAL on it.  The
;; key to this is that we only keep the series inputs and outputs, and
;; we know exactly where they can be used.

(defmacro non-opt-producing (output-list input-list &body body)
  "PRODUCING where it isn't optimized. The inputs and outputs that are series are all that the
fragment for FRAG->PHYSICAL has as ports, since it's known where they are used."
  (cl:let ((series-inputs (validate-producing output-list input-list body)))
    (cl:multiple-value-bind (bod props) (decode-dcls body '(props no-complaints))
      (check-propagations props series-inputs output-list)
      (setq input-list
            (mapcar #'(lambda (p)
                        (if (consp p)
                            p
                            (list p nil)))
                    input-list))
      (cl:let* ((forms (cdadar bod))
                (frag (make-frag :code `(producing ,output-list ,input-list
                                          ,@body)
                                 :impure t))
                (input-alist nil)
                (series-output-alist nil))
        (dolist (in series-inputs)
          (cl:let* ((v (new-var 'inpt))
                    (arg (make-sym :var v :series-var-p t)))
            (+arg arg frag)
            (push (cons in arg) input-alist)))
        (dolist (out output-list)
          (cl:let* ((prop-input (dolist (p props nil)
                                  (when (eq (cadr p) out)
                                    (return (car p)))))
                    (v (cond (prop-input
                              (var (cdr (assoc prop-input input-alist))))
                             ((consp out) (car out))
                             (t (new-var 'out))))
                    (ret (make-sym :var v :series-var-p (not (consp out)))))
            (+ret ret frag)
            (unless prop-input
              (add-aux frag v t))
            (if (not (consp out))
                (push (cons out ret) series-output-alist)
                (add-prolog frag `(setq ,(car out) ,(cadr out))))))
        (setf (body frag)
              (basic-prod-form->frag-body forms input-alist series-output-alist))
        `(cl:let ,input-list
           ,(frag->physical frag series-inputs (some #'consp output-list)))))))
