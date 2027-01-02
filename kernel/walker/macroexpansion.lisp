;;;; kernel/walker/macroexpansion.lisp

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

;;;; Macro expansion inside a series expression.

(in-package #:series-kernel)

;; How the walker of LispWorks goes through MACROLET:
;;
;; CL-USER 1> (defmacro foo (x)
;;              `(bar ,x))
;; FOO
;;
;; CL-USER 2> (walker:walk-form '(macrolet ((bar (x) `(print ,x)))
;;                                  (foo 3)))
;; (MACROLET ((BAR (X) (LIST (QUOTE PRINT) X)))
;;   (PRINT 3))
;;
;; CL-USER 3> (walker:walk-form '(macrolet ((bar (x) `(print ,x)))
;;                                 (macrolet ((baz (x) `(bar ,x)))
;;                                   (baz 3))))
;; (MACROLET ((BAR (X) (LIST (QUOTE PRINT) X)))
;;   (MACROLET ((BAZ (X) (LIST (QUOTE BAR) X)))
;;     (PRINT 3)))
;;
;; CL-USER 4> (walker::walk-form '(macrolet ((bar (x) `(print ,x)))
;;                                  (macrolet ((baz (x) `(bar ,x))
;;                                             (froboz (x) `(format t ,x)))
;;                                    (baz 3)
;;                                    (froboz 5))))
;; (MACROLET ((BAR (X) (LIST (QUOTE PRINT) X)))
;;   (MACROLET ((BAZ (X) (LIST (QUOTE BAR) X))
;;              (FROBOZ (X) (LIST (QUOTE FORMAT) T X)))
;;     (PRINT 3)
;;     (FORMAT T 5)))

(cl:defun expand-macrolet (code)
  "CODE, with the macros that it defines locally expanded in it, if it's a MACROLET or
SYMBOL-MACROLET form and the Lisp has a walker that does this. Else, CODE itself."
  ;; The walker of LispWorks can handle MACROLET, but the MACROLET form is
  ;; still around its expansion (see above), and is taken away here.
  ;;
  ;; CMUCL's PCL walker behaves like LispWorks.
  ;;
  ;; CLISP's walker doesn't leave the MACROLET form around.
  #+:lispworks
  (loop
    (unless (and (listp code)
                 (case (car code)
                   ((cl:macrolet cl:symbol-macrolet) t)
                   (t nil)))
      (return code))
    (setq code (cons 'progn (cddr (walker::walk-form code)))))
  #+cmu
  (cl:let ((pcl::walk-form-macroexpand-p t))
    (loop
      (unless (and (listp code)
                   (case (car code)
                     ((cl:macrolet cl:symbol-macrolet) t)
                     (t nil)))
        (return code))
      (setq code (cons 'progn (cddr (walker::walk-form code))))))
  #+clisp
  (loop
    (unless (and (listp code)
                 (case (car code)
                   ((cl:macrolet cl:symbol-macrolet) t)
                   (t nil)))
      (return code))
    (cl:let ((system::*fenv* nil) (system::*venv* nil))
      (setq code (list 'progn (sys::%expand-form code)))))
  #- (or :lispworks :cmu :clisp)
  code)

(cl:defun my-macroexpand (original-code)
  "ORIGINAL-CODE with its outermost macros expanded, until it's a form that SERIES knows, a call of
an ordinary function, or a fragment. Operators of SERIES become fragments here."
  (cl:let ((code original-code))
    (setq code (expand-macrolet code))
    (cl:let ((flag (not (frag-p original-code))) head operator temp)
      (loop
        (when (not (and flag (consp code)))
          (return code))
        (when (setq temp (or (and (symbolp (setq head (car code)))
                                  (get head 'my-macro))
                             (and (consp head)
                                  (symbolp (car head))
                                  (get (car head) 'my-macro))))
          (setq code (expand-macrolet (cl:funcall temp code))))
        (when (not (symbolp (setq head (car code))))
          (return code))
        (loop
          ;; An operator of a user's can become a variable, or a call of a LAMBDA expression.
          (when (or (atom code)
                    (not (symbolp (car code)))
                    (not (setq operator (find-series-operator (car code)))))
            (return nil))
          (when (not *in-series-expr*)
            (when (and *not-straight-line-code*
                       (call-returns-series-p operator code))
              (rrs 20 "~%Not straight-line code~%" *not-straight-line-code*))
            (return nil))
          (cl:let ((*call* code))
            (setq code (expand-macrolet
                        (operator-fused-form operator (cdr code)
                                             :environment *env*
                                             :name (car code))))))
        (when (atom code)
          (return (annotate original-code code)))
        (when (symbolp (car code))
          (when (get (car code) 'scan-template)
            (return code))
          ;; protects from any macro side-effects
          (when (eq code original-code)
            (setq code (expand-macrolet (iterative-copy-tree code))))
          (multiple-value-setq (code flag)
            ;; A Lisp needn't use the compiler macro of a collector, and then there would be no loop.
            (if (collector-function-p (car code))
                (cl:let ((loop (cl:funcall (compiler-macro-function (car code)) code *env*)))
                  (values loop (not (eq loop code))))
                (macroexpand-1 code *env*)))
          (setq code (expand-macrolet code)))))))

;; LAMBDA forms and SETQ have functions of their own in the place of macros.
;; PSETQ is a macro already.

(cl:defun my-lambda-macro (form)
  "FORM as a LET, if it's a call of a LAMBDA expression with required parameters alone. Else, FORM
itself."
  (if (not (consp (car form)))
      form
      (cl:let ((args (cadar form))
               (body (cddar form))
               (vals (cdr form)))
        (if (and (every #'(lambda (a)
                            (and (symbolp a) (not (member a lambda-list-keywords))))
                        args)
                 (= (length args) (length vals)))
            `(let ,(mapcar #'list args vals) . ,body)
            form))))

(setf (get 'lambda 'my-macro) #'my-lambda-macro)

(cl:defun my-setq-macro (form)
  "FORM, a SETQ of any number of variables, with one SETQ for each."
  (cond ((null (cdr form)) nil)
        ((cdddr form)
         `(progn ,@(do ((l (cdr form) (cddr l))
                        (r nil (cons `(setq ,(car l) ,(cadr l)) r)))
                       ((null l) (nreverse r)))))
        (t form)))

(setf (get 'setq 'my-macro) #'my-setq-macro)
