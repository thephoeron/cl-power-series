;;;; kernel/walker/walk.lisp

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

;;;; The walk over code: templates, M-&-R, and the functions that templates name.

(in-package #:series-kernel)

;;; M-&-R takes in a piece of code.  It assumes CODE is a semantic
;;; whole.  Ie, it is something which could be evaled (as opposed to a
;;; disembodied cond clause). It scans over CODE macroexpanding all of
;;; the parts of it, and performing renames as specified by *RENAMES*.
;;; M-&-R puts entries on the variable *RENAMES* which block the
;;; renaming of bound variables.
;;;
;;; M-&-R also calls FN (if any) on every subpart of CODE (including
;;; the whole thing) which could possibly be evaluated.  The result of
;;; consing together all of the results of FN is returned.  Ie, the
;;; result is isomorphic to the input with each part replaced with
;;; what FN returned.  This is done totally by copying.  The input is
;;; not altered.
;;;
;;; In addition, M-&-R checks to see that the code isn't setqing
;;; variables it shouldn't be.
;;;
;;; In order to do the above, M-&-R has to be able to understand
;;; fexprs.  It understands fexprs by having a description of each of
;;; the standard ones (see below).  It will not work on certain weird
;;; ones.
;;;
;;; fexprs are understood by means of templates which are (usually
;;; circular) lists of function names.  These fns are called in order
;;; to processes the various fields of the fexpr.  The template can be
;;; a single fn in which case this fn is called to process the fexpr
;;; as a whole.

(defmacro make-template (head rest)
  "A list that starts with HEAD and goes on with REST again and again. It's circular."
  `(cl:let ((h (append ',head nil))
            (r (append ',rest nil)))
     (nconc h r r)))

(defmacro deft (name head rest)
  "Say how the walk goes through the forms of the operator NAME: HEAD has the functions for the
first parts of a form, and REST those for all parts after them, again and again."
  `(setf (get ',name 'scan-template) (make-template ,head ,rest)))

;; These two should be DEFCONSTANTs, but CMUCL gets confused by
;; circularity.  This happens when you load up series and then try to
;; reload series.  CMUCL tries to compare the old value with the new
;; value to see if they differ.  If the objects are circular, CMUCL
;; gets stuck.

(defvar +expr-template+ (make-template (q) (e))
  "The template of an ordinary call: the operator stays, and each argument is evaluated.")

(defvar +eval-all-template+ (make-template () (e))
  "The template of a form whose parts are all evaluated.")

(cl:defun m-&-r (code &optional (*fn* nil))
  "CODE, a form, with its macros expanded and its variables renamed by *RENAMES*. FN, if any, gives
what goes in the place of each part that is evaluated. CODE itself isn't altered."
  (cl:let ((*being-setqed* nil))
    (m-&-r1 code)))

(defconst-once +fexprs-not-handled+ '(flet labels #-:lispworks macrolet)
  "The special operators that can't be in a series expression.")

(defconst-once +expr-like-special-forms+
  '(multiple-value-call multiple-value-prog1 progn progv the throw
    ;; some simple additions for lispm
    *catch multiple-value-return progw return-list
    variable-boundp variable-location variable-makunbound)
  "The special operators whose arguments are all evaluated, as those of a function are, so that they
can go by +EXPR-TEMPLATE+.")

(cl:defun not-expr-like-special-form-p (sym)
  "True if SYM is a special operator that doesn't evaluate all of its arguments."
  (and (special-operator-p sym)
       (not (member sym +expr-like-special-forms+))))

(cl:defun m-&-r2 (code template)
  "CODE, with TEMPLATE applied to its parts, or to the whole if TEMPLATE is a function."
  (if (not (listp template))
      (cl:funcall template code)
      (mapcar #'(lambda (tm c) (cl:funcall tm c)) template code)))

(cl:defun m-&-r1 (code)
  "As M-&-R, for a part of the form, with the function that is in *FN*."
  (cl:let ((*renames* *renames*))
    (setq code (my-macroexpand code))
    (when (symbolp code)
      (setq code (or (cdr (assoc code *renames*)) code)))
    (when *fn*
      (setq code (cl:funcall *fn* code)))
    (if (not (consp code))
        code
        (cl:let* ((head (car code))
                  (template (and (symbolp head) (get head 'scan-template))))
          (when (or (member head +fexprs-not-handled+)
                    (and (symbolp head) (not-expr-like-special-form-p head) (null template))
                    (and *in-series-expr* (eq head 'multiple-value-call)))
            (rrs 6 "~%The form " head " not allowed in SERIES expressions."))
          (m-&-r2 code
                  (if (symbolp head)
                      (or template +expr-template+)
                      +eval-all-template+))))))

(cl:defun bind-list (args sequential &aux (pending nil))
  "ARGS, the bindings of a LET, with their values walked, and the variables kept from renaming after
them. With SEQUENTIAL, each variable is kept from it in the next values too, as in LET*."
  (prog1 (mapcar #'(lambda (arg)
                     (cl:let* ((val-p (and (consp arg) (cdr arg)))
                               (new-val (when val-p
                                          (m-&-r1 (cadr arg))))
                               (var (if (consp arg)
                                        (car arg)
                                        arg)))
                       (if sequential
                           (push (list var) *renames*)
                           (push (list var) pending))
                       (if val-p
                           (list (car arg) new-val)
                           arg)))
                 args)
    (setq *renames* (append pending *renames*))))

(cl:defun arg-list (args)
  "ARGS, a lambda list, with its default values walked, and its variables kept from renaming."
  (mapcar #'(lambda (arg)
              (cl:let* ((vars (vars-of arg))
                        (val-p (and (consp arg) (cdr arg)))
                        (new-val (when val-p
                                   (m-&-r1 (cadr arg)))))
                (setq *renames* (append (mapcar #'list vars) *renames*))
                (if val-p
                    (list* (car arg) new-val (cddr arg))
                    arg)))
          args))

(cl:defun q (code)
  "CODE as it is, for a part that isn't evaluated."
  code)

(cl:defun e (code)
  "CODE walked, for a part that is evaluated."
  (m-&-r1 code))

(cl:defun ex (code)
  "CODE walked as an ordinary call whose arguments may not be evaluated in order, or at all."
  (cl:let* ((*not-straight-line-code* *in-series-expr*)
            (*in-series-expr* nil))
    (m-&-r2 code +expr-template+)))

(cl:defun el (code)
  "CODE walked, for a part that may not be evaluated exactly once."
  (cl:let* ((*not-straight-line-code* *in-series-expr*)
            (*in-series-expr* nil))
    (m-&-r1 code)))

(cl:defun elm (code)
  "CODE walked, for a part that may not be evaluated exactly once, unless functions are mapped
implicitly."
  (if *series-implicit-map*
      (m-&-r1 code)
      (el code)))

(cl:defun s (code)
  "CODE walked, for a variable that is set."
  (cl:let ((*being-setqed* t)) (m-&-r1 code)))

(cl:defun b (code)
  "CODE walked, for the bindings of a LET."
  (bind-list code nil))

(cl:defun b* (code)
  "CODE walked, for the bindings of a LET*."
  (bind-list code t))

(cl:defun a (code)
  "CODE walked, for a lambda list."
  (arg-list code))

(cl:defun lab (code)
  "CODE walked, for a statement of a TAGBODY. A label stays as it is."
  (if (symbolp code) code (el code)))

(cl:defun compiler-let-template (form)
  "The body of FORM, a COMPILER-LET or EXPANSION-LET, walked while its variables have the values
that it gives them."
  (cl:let ((symbols (mapcar #'(lambda (p) (if (consp p) (car p) p)) (cadr form)))
           (values (mapcar #'(lambda (p) (when (consp p) (eval (cadr p)))) (cadr form)))
           (body (cddr form)))
    (progv symbols values
      (e (if (null (cdr body))
             (car body)
             (list* 'let nil body))))))

(setf (get 'compiler-let 'scan-template) #'compiler-let-template)

(setf (get 'expansion-let 'scan-template) #'compiler-let-template)

(cl:defun vars-of (arg)
  "The variables that ARG, an element of a lambda list, binds."
  (cond ((member arg lambda-list-keywords) nil)
        ((not (consp arg)) (list arg))
        (t (cons (if (consp (car arg))
                     (cadar arg)
                     (car arg))
                 (copy-list (cddr arg))))))
