;;;; kernel/definers/defun.lisp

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

;;;; The DEFUN that defines optimizable series functions.

(in-package #:series-kernel)

(cl:defun preprocess-body (arglist series-vars type-alist ignore-vars forms outs)
  "The fragment for FORMS, the body of a series function with the parameters ARGLIST, those in
SERIES-VARS being series. TYPE-ALIST has the types of the parameters, IGNORE-VARS those that are
declared IGNORE, and OUTS the number of values, or NIL if it isn't declared."
  (cl:let* ((arg-frag-rets
             (mapcar #'(lambda (a)
                         (cl:let* ((ret
                                    (make-sym
                                     :var (new-var 'arg)
                                     :series-var-p
                                     (not (null (member a series-vars)))))
                                   (arg-frag (make-frag :code a)))
                           (+ret ret arg-frag)
                           (push (cons a ret) *renames*)
                           ret))
                     arglist))
            (*graph* nil)
            (last-form (car (last forms)))
            (outputs nil)
            (frag (progn (mapc #'(lambda (f) (fragify f '(values)))
                               (butlast forms))
                         (if (not (eq-car last-form 'values))
                             (fragify last-form
                                      (if (not outs) '*
                                          (cons 'values
                                                (make-list outs
                                                           :initial-element t))))
                             (dolist (f (cdr last-form))
                               (setq outputs
                                     (append outputs (copy-list (rets (fragify f '(values t))))))))
                         (mergify *graph*)))
            (input-info nil))
    (when (subsetp (rets frag) outputs) ; merging can change the order of the values
      (setf (rets frag)
            (remove-if-not #'(lambda (ret) (member ret (rets frag))) outputs)))
    (setf (args frag) ; in the right order, without the unused ones
          (mapcan #'(lambda (ret a)
                      (cl:let ((arg (car (nxts ret))))
                        (cond ((null arg) ; the input isn't used, as far as this can tell
                               (cond ((member a ignore-vars) nil)
                                     (t (list ret))))
                              (t
                               (when (member a ignore-vars)
                                 (wrs 51 t "~%The input " a
                                      " declared IGNORE and yet used."))
                               (push (cons a `(series-element-type ,(var arg))) input-info)
                               (setf (prv arg) nil)
                               (dolist (a (cdr (nxts ret)))
                                 ;; input used more than once.
                                 (nsubst-in-node (var arg) (var a) (fr a)))
                               (list arg)))))
                  arg-frag-rets arglist))
    (dolist (e type-alist)
      (when (and (member (car e) arglist)
                 (eq-car (cdr e) 'series)
                 (cadr (cdr e))
                 (not (eq (cadr (cdr e)) t)))
        (push (cons (car e) (cadr (cdr e))) input-info)))
    (doaux (v (aux frag))
      (propagate-types (cdr v) (aux frag) input-info))
    frag))

(cl:defun compute-optimizable-series-fn (definer name lambda-list expr-list)
  "Two values: the arguments of DEFS that define the series function NAME, with EXPR-LIST as its
body, and true. If a restriction is violated, those of DEFINER, an ordinary definition, and NIL."
  (cl:let ((call (list* definer name lambda-list expr-list))
           (*optimize-series-expressions* t)
           (*suppress-series-warnings* nil))
    (dolist (v lambda-list)
      (when (and (symbolp v) (not (eq v '&optional))
                 (member v lambda-list-keywords))
        (ers 71 "~%Unsupported &-keyword " v " in OPTIMIZABLE-SERIES-FN arglist.")))
    (top-starting-series-expr call
      (cl:let ((vars nil) (rev-arglist nil))
        (dolist (a lambda-list)
          (cond ((not (member '&optional rev-arglist))
                 (push a rev-arglist)
                 (when (not (eq a '&optional))
                   (push a vars)))
                (t (setq a (iterative-copy-tree a))
                 (setq vars (revappend (vars-of a) vars))
                 (push a rev-arglist))))
        (setq vars (nreverse vars))
        (dolist (v vars)
          (when (not (variable-p v))
            (ers 72 "~%Malformed OPTIMIZABLE-SERIES-FUNCTION argument " v ".")))
        (cl:multiple-value-bind
            (forms type-alist ignore-vars doc off-line-ports outs)
            (decode-dcls expr-list '(types ignores doc off-line-ports opts))
          (cl:let* ((series-vars
                     (mapcar #'car
                             (remove-if-not #'(lambda (e)
                                                (or (eq (cdr e) 'series)
                                                    (eq-car (cdr e) 'series)))
                                            type-alist)))
                    (frag (preprocess-body vars series-vars
                                           type-alist ignore-vars forms outs))
                    (used-vars (mapcan #'(lambda (v)
                                           (when (not (member v ignore-vars))
                                             (list v)))
                                       vars))
                    (series-p (some #'(lambda (r) (series-var-p r)) (rets frag)))
                    (frag-list (frag->list frag))
                    (dcls (when ignore-vars
                            `((ignore ,@ignore-vars)))))
            (check-off-line-ports frag vars off-line-ports)
            (when (and (not series-p) (notany #'series-var-p (args frag)))
              (wrs 44 t
                   "~%OPTIMIZABLE-SERIES-FUNCTION neither uses nor returns a series."))
            `(,name ,(reverse rev-arglist)
              ,(if (not dcls) doc (cons doc `(declare . ,dcls)))
              ;; DEFS takes a symbol there for the name of a function.
              ,(cl:let ((code (frag->physical frag used-vars)))
                 (if (symbolp code)
                     `(progn ,code)
                     code))
              :optimizer
              (apply-frag (list->frag1 ',frag-list) (list ,@used-vars))
              :trigger ,(not series-p)))))
      (cl:multiple-value-bind (forms decls doc)
          (decode-dcls expr-list '(no-complaints doc opts))
        `(,name ,lambda-list
          ,@(when doc (list doc))
          ,@(when decls `((declare ,@decls)))
          (expansion-let ((*optimize-series-expressions* nil)) ,@forms))))))

(cl:defun define-optimizable-series-fn (name lambda-list expr-list)
  "The form that defines the series function NAME, with EXPR-LIST as its body."
  (cl:multiple-value-bind (form opt-p)
      (compute-optimizable-series-fn 'defun name lambda-list expr-list)
    (if opt-p
        (cons 'defS form)
        (cons 'cl:defun form))))

(cl:defun undefine-optimizable-series-fn (name)
  "Make NAME, which is returned, an operator that isn't of SERIES."
  (when (symbolp name)
    (when (collector-function-p name)
      (setf (compiler-macro-function name) nil))
    (remprop name 'series-operator))
  name)

;; EXTENSION
(defmacro defun (name lambda-list &environment *env* &body body)
  "Define the function NAME. With the declaration OPTIMIZABLE-SERIES-FUNCTION in BODY, it's one
whose calls become part of the loop of a series expression. Otherwise this is the DEFUN of Common
Lisp."
  (if (dolist (form body)
        (cond ((and (stringp form) (eq form (car body))))
              ((and (consp form) (eq-car form 'declare))
               (if (assoc 'optimizable-series-function (cdr form)) (return t)))
              (t (return nil))))
      (with-expansion-bindings (*env*)
        (define-optimizable-series-fn name lambda-list body))
      (progn (undefine-optimizable-series-fn name)
             `(cl:defun ,name ,lambda-list
                . ,body))))
