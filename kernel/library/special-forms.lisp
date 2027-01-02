;;;; kernel/library/special-forms.lisp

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

;;;; LET, LET*, MULTIPLE-VALUE-BIND, FUNCALL and SETQ over series.

(in-package #:series-kernel)

(cl:defun my-multi-setq (vars value form)
  "The fragment of FORM, a form that sets the variables VARS to the values of VALUE. If the first
variable is one of a LET of SERIES, its output is there twice, since it can be a value of the form
as well."
  (cl:let* ((type (if (null (cdr vars))
                      t
                      `(values ,@(make-list (length vars) :initial-element t))))
            (frag (fragify value type)))
    (dolist (out (rets frag))
      (cl:let* ((v (pop vars))
                (entry (assoc v *renames*)))
        (cond (entry
               (rplacd entry out)
               (setf (free-out out) v)
               (when (eq out (car (rets frag)))
                 (cl:let* ((v (new-var 'copy))
                           (ret (make-sym :var v :series-var-p (series-var-p out)))
                           (assignment `((setq ,v ,(var out)))))
                   (setf (fr ret) frag)
                   (push ret (rets frag))
                   (add-aux frag v t)
                   (cond ((off-line-spot out)
                          (setf (off-line-spot ret) (new-var '-C-))
                          (setf (body frag)
                                (nsubst-inline `(,@assignment
                                                 ,(off-line-spot ret)
                                                 ,(off-line-spot out))
                                               (off-line-spot out) (body frag))))
                         ((series-var-p out)
                          (setf (body frag) (append (body frag) assignment)))
                         ((or (body frag) (epilog frag))
                          (setf (epilog frag) (append (epilog frag) assignment)))
                         (t (append-prolog frag assignment))))))
              ((series-var-p out)
               (rrs 11 "~%series value assigned to free variable~%" form))
              (t (if (or (body frag) (epilog frag))
                     (setf (epilog frag)
                           (append (epilog frag) `((setq ,v ,(var out)))))
                     (append-prolog frag `((setq ,v ,(var out)))))
               (when (not (eq out (car (rets frag))))
                 (kill-ret out))))))
    frag))

(cl:defun setq-opt (var exp)
  "The fragment of a SETQ of the variable VAR to EXP."
  (my-multi-setq (list var) exp `(setq ,var ,exp)))

(setf (get 'setq 'series-optimizer) #'setq-opt)

(setf (get 'setq 'returns-series) #'no)

(cl:defun multiple-value-setq-opt (vars exp)
  "The fragment of a MULTIPLE-VALUE-SETQ of the variables VARS to EXP."
  (my-multi-setq vars exp `(multiple-value-setq ,vars ,exp)))

(setf (get 'multiple-value-setq 'series-optimizer) #'multiple-value-setq-opt)

(setf (get 'multiple-value-setq 'returns-series) #'no)

(cl:defun produces-optimizable-series (original-code)
  "True if ORIGINAL-CODE returns a series that can be part of a loop."
  (cl:let ((flag t) pred (code original-code))
    (loop
      (cond ((not (and flag (consp code) (symbolp (car code))))
             (return nil))
            ((eq (car code) 'values)
             (return (some #'produces-optimizable-series (cdr code))))
            ((eq (car code) 'the)
             (return (produces-optimizable-series (caddr code))))
            (t
             (setq pred (get (car code) 'returns-series))
             (cond (pred
                    (return (cl:funcall pred code)))
                   ((not-expr-like-special-form-p (car code))
                    (return nil))
                   ((not (macro-function (car code)))
                    (return (some #'produces-optimizable-series (cdr code))))
                   (t
                    (when (eq code original-code)
                      (setq code (iterative-copy-tree code)))
                    (multiple-value-setq (code flag) (macroexpand-1 code *env*)))))))))

;; What an unoptimized FUNCALL is.  Collectors are macros, so nothing can call one.
(defmacro funcall-by-name (function &rest expr-list)
  "Call FUNCTION on the values of EXPR-LIST, also when it's the name of a collector."
  (if (and (eq-car function 'function) (symbolp (cadr function))
           (get (cadr function) 'series-optimizer))
      (cons (cadr function) expr-list)
      `(cl:funcall ,function ,@expr-list)))

;; EXTENSION
(defS funcall (function &rest expr-list)
  "Call FUNCTION on the values of EXPR-LIST. In a series expression, the body of a LAMBDA expression
becomes part of it, and so does an operator of SERIES, a collector too."
  funcall-by-name
  :optimizer
  (cond ((and (eq-car function 'function) (symbolp (cadr function))
              (get (cadr function) 'series-optimizer))
         (cons (cadr function) expr-list))
        ((not (simple-quoted-lambda function))
         (list* 'cl:funcall function expr-list))
        ((not (= (length expr-list)
                 (length (simple-quoted-lambda-arguments function))))
         (ers 67 "~%Wrong number of args to funcall:~%" (cons function expr-list)))
        (t `(let ,(mapcar #'list (simple-quoted-lambda-arguments function) expr-list)
              ,@(simple-quoted-lambda-body function))))
  :trigger
  (cl:let* ((function (my-macroexpand (cadr call)))
            (expr-list (cddr call)))
    (or (and (eq-car function 'function) (symbolp (cadr function))
             (get (cadr function) 'series-optimizer))
        (and (simple-quoted-lambda function)
             (some #'produces-optimizable-series expr-list))))
  :discriminator
  (cl:let* ((function (my-macroexpand (cadr call))))
    (or (and (eq-car function 'function) (symbolp (cadr function))
             (get (cadr function) 'series-optimizer))
        (and (simple-quoted-lambda function)
             (produces-optimizable-series
              (car (last (simple-quoted-lambda-body function))))))))

;; HELPER
(cl:defun normalize-pair (p allow-multiple-vars)
  "P, a binding of a LET, as a list of a list of variables and a form. ALLOW-MULTIPLE-VARS is true
for a list of variables, and :OR-NONE if it may be empty."
  (cond ((variable-p p) (list (list p) nil))
        ((and (consp p) (variable-p (car p)) (= (length p) 2))
         (list (list (car p)) (cadr p)))
        ((and (consp p) (variable-p (car p)) (= (length p) 1))
         (list (list (car p)) nil))
        ((and allow-multiple-vars (consp p)
              (or (consp (car p))
                  (and (null (car p)) (eq allow-multiple-vars :or-none)))
              (every #'variable-p (car p))
              (= (length p) 2)) p)
        (t (ers 66 "~%Malformed binding pair " p "."))))

(cl:defun process-let-series-pair (p type-alist allow-multiple-vars)
  "An alist from the variables that P binds to the outputs that have their values. P is a binding as
NORMALIZE-PAIR takes it, and TYPE-ALIST has the types of the variables."
  (setq p (normalize-pair p allow-multiple-vars))
  (cl:let* ((vars (car p))
            (types (mapcar #'(lambda (v) (or (cdr (assoc v type-alist)) t))
                           vars))
            (rets
             (if (= (length vars) 1)
                 (list (retify (cadr p) (car types)))
                 (rets (fragify (cadr p) `(values ,@types))))))
    (mapcar #'(lambda (v r)
                (push (cons (var r) v) *user-names*)
                (setf (free-out r) v)
                (cons v r))
            vars rets)))

(cl:defun process-let-forms (forms)
  "The fragment of the last of FORMS, or of NIL if there are none, with the others put into the
graph before it."
  (mapc #'(lambda (f) (fragify f '(values))) (butlast forms))
  (fragify (car (last forms)) '*))

(cl:defun process-let-series-body (ignore-vars forms alist)
  "The fragment of the last of FORMS, the body of a LET whose variables are those of ALIST, which is
now in *RENAMES*. Warn about those of IGNORE-VARS that are used."
  (cl:let* ((initial-alist (mapcar #'(lambda (e) (cons (car e) (cdr e))) alist))
            (frag (process-let-forms forms)))
    (mapc #'(lambda (old new)
              (cond ((and (eq (cdr old) (cdr new)) ; not set
                          (null (nxts (cdr new)))) ; and not used, as far as this can tell
                     (if (not (member (car old) ignore-vars))
                         nil))
                    ((member (car old) ignore-vars)
                     (wrs 53 t "~%The variable " (car old)
                          " is declared IGNORE and yet used in:~%" *call*))))
          initial-alist alist)
    frag))

;; EXTENSION
(defS multiple-value-bind (vars values &rest body)
  "Evaluate BODY with VARS bound to the values of VALUES, as Common Lisp does. In a series
expression a value can be a series."
  cl:multiple-value-bind
  :optimizer
  (cl:multiple-value-bind (forms type-alist ignore-vars opt-decls)
      (decode-dcls body '(types ignores generic-opts))
    (declare (ignore opt-decls))
    (cl:let* ((bindings (process-let-series-pair (list vars values)
                                                 type-alist :or-none))
              (*renames* (revappend bindings *renames*)))
      (process-let-series-body ignore-vars forms bindings)))
  :trigger (produces-optimizable-series (caddr call))
  :discriminator (produces-optimizable-series (car (last call))))

(setf (get 'cl:multiple-value-bind 'series-optimizer)
      (get 'multiple-value-bind 'series-optimizer))

(setf (get 'cl:multiple-value-bind 'returns-series)
      (get 'multiple-value-bind 'returns-series))

;; EXTENSION
(defS let (pairs &rest body)
  "Evaluate BODY with the bindings PAIRS, as Common Lisp does. In a series expression the value of a
variable can be a series."
  cl:let
  :optimizer
  (cl:multiple-value-bind (forms type-alist ignore-vars opt-decls)
      (decode-dcls body '(types ignores generic-opts))
    (declare (ignore opt-decls))
    (cl:let* ((bindings (mapcan #'(lambda (p)
                                    (process-let-series-pair p type-alist nil))
                                pairs))
              (*renames* (revappend bindings *renames*)))
      (process-let-series-body ignore-vars forms bindings)))
  :trigger
  (dolist (pair (cadr call) nil)
    (when (and (consp pair) (cdr pair) (produces-optimizable-series (cadr pair)))
      (return t)))
  :discriminator (produces-optimizable-series (car (last call))))

(setf (get 'cl:let 'series-optimizer) (get 'let 'series-optimizer))

(setf (get 'cl:let 'returns-series) (get 'let 'returns-series))

;; EXTENSION
(defS let* (pairs &rest body)
  "Evaluate BODY with the bindings PAIRS, one after another, as Common Lisp does. In a series
expression the value of a variable can be a series."
  cl:let*
  :optimizer
  (cl:multiple-value-bind (forms type-alist ignore-vars opt-decls)
      (decode-dcls body '(types ignores generic-opts))
    (declare (ignore opt-decls))
    (cl:let* ((old-top *renames*)
              (*renames* *renames*))
      (dolist (p pairs)
        (setq *renames*
              (nconc (process-let-series-pair p type-alist nil) *renames*)))
      (process-let-series-body ignore-vars forms (ldiff *renames* old-top))))
  :trigger
  (dolist (pair (cadr call) nil)
    (when (and (consp pair) (cdr pair) (produces-optimizable-series (cadr pair)))
      (return t)))
  :discriminator (produces-optimizable-series (car (last call))))

(setf (get 'cl:let* 'series-optimizer) (get 'let* 'series-optimizer))

(setf (get 'cl:let* 'returns-series) (get 'let* 'returns-series))
