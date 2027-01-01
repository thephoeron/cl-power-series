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
                               (setq outputs (append outputs (copy-list (rets (fragify f '(values t))))))))
                         (mergify *graph*)))
            (input-info nil))
    (when (subsetp (rets frag) outputs) ; merging can change the order of the values
      (setf (rets frag)
            (remove-if-not #'(lambda (ret) (member ret (rets frag))) outputs)))
    (setf (args frag) ; get into the right order.  Discard unused args.
          (mapcan #'(lambda (ret a)
                      (cl:let ((arg (car (nxts ret))))
                        (cond ((null arg) ; input never used
                               (cond ((member a ignore-vars) nil)
                                     (t #| ;HERE can get false positives.
                                        (wrs 50 t "~%The input " a " never used.")|#
                                      (list ret)))) ; assume was used anyway.
                              (t ; here probably want to pretend was not declared ignore.
                               (when (member a ignore-vars)
                                 (wrs 51 t "~%The input " a
                                      " declared IGNORE and yet used."))
                               (push (cons a `(series-element-type ,(var arg))) input-info)
                               (setf (prv arg) nil)
                               (dolist (a (cdr (nxts ret)))
                                 ;; input used more than once.
                                 (nsubst (var arg) (var a) (fr a)))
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
  "Defines a series function, see lambda-series."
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
          (compiler-let ((*optimize-series-expressions* nil)) ,@forms))))))

(cl:defun define-optimizable-series-fn (name lambda-list expr-list)
  (cl:multiple-value-bind (form opt-p)
      (compute-optimizable-series-fn 'defun name lambda-list expr-list)
    (if opt-p
        (cons 'defS form)
        (cons 'cl:defun form))))

(cl:defun undefine-optimizable-series-fn (name)
  (when (symbolp name)
    (remprop name 'series-optimizer)
    (remprop name 'returns-series))
  name)

;; EXTENSION
(defmacro defun (name lambda-list &environment *env* &body body)
  (if (dolist (form body)
        (cond ((and (stringp form) (eq form (car body))))
              ((and (consp form) (eq-car form 'declare))
               (if (assoc 'optimizable-series-function (cdr form)) (return t)))
              (t (return nil))))
      (define-optimizable-series-fn name lambda-list body)
      (progn (undefine-optimizable-series-fn name)
             `(cl:defun ,name ,lambda-list
                . ,body))))
