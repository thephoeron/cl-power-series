;;;; kernel/utilities/declarations.lisp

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

;;;; Finding, collecting and merging declarations, and types that allow NIL.

(in-package #:series-kernel)

(cl:defun extract-declarations (forms)
  "Grab all the DECLARE expressions at the beginning of the list forms"
  (cl:let ((decls nil))
    (do* ((r forms (cdr r))
          (i (car r) (car r)))
         ((not (eq-car i 'declare)) (values decls r))
      (push i decls))))

(cl:defun collect-decls (category decls)
  (mapcan #'(lambda (d)
              (remove-if-not #'(lambda (x)
                                 (string-equal (string-upcase (symbol-name (car x)))
                                               (string-upcase (symbol-name category))))
                             (cdr d)))
          decls))

(cl:defun collect-other-decls (category decls)
  (mapcan #'(lambda (d)
              (remove-if #'(lambda (x)
                             (string-equal (string-upcase (symbol-name (car x)))
                                           (string-upcase (symbol-name category))))
                         (cdr d)))
          decls))

(cl:defun merge-decs (decls)
  (when decls
    (mapcan #'cdr decls)))

(cl:defun collect-declared (category decls)
  "Given a list of DECLARE forms, concatenate all declarations of the same category, with  DECLAREs and category removed"
  (merge-decs (collect-decls category decls)))

(cl:defun dynamize-vars (vars forms test)
  (cl:multiple-value-bind (declarations body) (extract-declarations forms)
    (cl:let ((indef (collect-declared 'indefinite-extent declarations))
             (notindecls (collect-other-decls 'indefinite-extent declarations)))
      (values
       `(,@(when-bind (dynvars (set-difference vars indef :test test))
             `((declare ,(cons 'dynamic-extent dynvars))))
         ,@(when-bind (indefvars (set-difference indef vars :test test))
             `((declare ,(cons 'indefinite-extent indefvars))))
         ,@(when notindecls
             `((declare ,@notindecls))))
       body))))

(cl:defun variable-p (thing)
  "Return T if thing is a non-keyword symbol different from T and NIL"
  (and thing (symbolp thing) (not (eq thing t)) (not (keywordp thing))))

(cl:defun simple-quoted-lambda (form)
  (or (and (eq-car form 'cl:function)
           (eq-car (cadr form) 'cl:lambda)
           (every #'variable-p (cadr (cadr form))))
      (and (eq-car form 'cl:lambda)
           (every #'variable-p (cadr form)))))

(cl:defun simple-quoted-lambda-arguments (form)
  (ecase (car form)
    (cl:function (cadr (cadr form)))
    (cl:lambda (cadr form))))

(cl:defun simple-quoted-lambda-body (form)
  (ecase (car form)
    (cl:function (cddr (cadr form)))
    (cl:lambda (cddr form))))

(cl:defun nullable-p (typ)
  (or (member typ '(t null list boolean))
      (and (consp typ)
           (cl:let ((a (car typ)))
             (or (eq a 'null-or)
                 (eq a 'list)
                 (and (eq a 'or)
                      (some #'nullable-p (cdr typ))))))))

(cl:defun make-nullable (typ)
  "Make a type specifier of the form: (or FOO NULL)"
  (if (nullable-p typ)
      typ
      `(null-or ,typ)))

(cl:defun type-or-list-of-type (typ)
  "Make a type specifier of the form: (or FOO (list FOO))"
  `(or ,typ list))

(cl:defun never (&rest stuff)
  "Always returns NIL"
  (declare (ignore stuff)) nil)
