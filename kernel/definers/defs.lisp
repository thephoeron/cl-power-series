;;;; kernel/definers/defs.lisp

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

;;;; DEFS, which defines a series function with its optimized and unoptimized forms, and
;;;; PROCESS-TOP, which expands a series expression.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (cl:defun compute-prologing-macform (name body-code)
    "The definition of a macro NAME that stands for a call of BODY-CODE, the name of another
operator."
    `(,name (&rest stuff)
      (cons ',body-code stuff)))

  (cl:defun compute-series-funform (name arglist doc dcl body-code opt-p)
    "The definition of a function NAME with the lambda list ARGLIST, the docstring DOC, the
declarations DCL and the body BODY-CODE. OPT-P says whether series expressions in it are
optimized."
    `(,name ,arglist
      ,@(when doc (list doc))
      ,@(when dcl (list dcl))
      (expansion-let ((*optimize-series-expressions* ,opt-p))
        ,body-code)))

  (cl:defun compute-series-macform-2 (name arglist doc body-code trigger
                                      local-p disc-expr opt-expr
                                      unopt-expansion)
    "The definition of a macro NAME that begins a series expression where TRIGGER is true and
optimization is on, and else becomes UNOPT-EXPANSION. If LOCAL-P is true, NAME has DISC-EXPR and
OPT-EXPR as its discriminator and its optimizer only while it's expanded."
    (declare (ignore arglist))
    (cl:let ((unopt (if (symbolp body-code)
                        `(cons ',body-code stuff)
                        unopt-expansion)))
      `(,name (&whole call &rest stuff &environment *env*)
        ,@(when doc (list doc))
        (with-expansion-bindings (*env*)
          ,(if trigger
               `(if ,(if (eq trigger t)
                         '*optimize-series-expressions*
                         `(and *optimize-series-expressions* ,trigger))
                    ,(if local-p
                         (cl:let ((operator (gensym))
                                  (result (gensym)))
                           `(cl:let ((,operator (find-series-operator ',name))
                                     ,result)
                              (record-kernel-operator ',name #',opt-expr #',disc-expr)
                              (setq ,result (process-top call))
                              (record-series-operator ',name ,operator)
                              ,result))
                         `(process-top call))
                    ,unopt)
               unopt)))))

  (cl:defun compute-series-macform-1 (name arglist body-code body-fn trigger
                                      local-p disc-expr opt-expr)
    "As COMPUTE-SERIES-MACFORM-2, where the unoptimized form is a call of the function in BODY-FN."
    (compute-series-macform-2 name arglist nil body-code trigger
                              local-p disc-expr opt-expr
                              `(list* 'cl:funcall ',body-fn stuff)))

  (cl:defun compute-series-macform (name arglist doc dcl body-code body-fn trigger
                                    local-p disc-expr opt-expr)
    "As COMPUTE-SERIES-MACFORM-2, where the unoptimized form is a call of a local function BODY-FN
with the lambda list ARGLIST, the docstring DOC, the declarations DCL and the body BODY-CODE,
which can call NAME itself."
    (compute-series-macform-2 name arglist doc body-code trigger
                              local-p disc-expr opt-expr
                              `(macrolet (,(compute-series-macform-1
                                               name arglist body-code body-fn trigger
                                             local-p disc-expr opt-expr))
                                 `(cl:flet (,',(compute-series-funform
                                                body-fn arglist doc dcl body-code nil))
                                    (,',body-fn ,@stuff)))))

  ;; The body runs when optimization is not happening.
  ;; The optimizer runs when optimization is happening.
  ;; The trigger says whether or not a series expression is beginning.
  ;;  it forces NAME to be a macro instead of a function.
  ;; The discriminator says whether or not series are being returned.
  (cl:defun defS-1 (name arglist doc body optimizer trigger discriminator local-p)
    "Four values for the function or macro NAME of SERIES, as DEFS takes its parts: the definition,
the expression that says if it returns a series, the one that optimizes a call, and the one for the
function that it is without optimization, or NIL. If LOCAL-P is true, it's for a local definition."
    (cl:let* ((body-code body)
              (dcl (when (consp doc)
                     (prog1 (cdr doc) (setq doc (car doc)))))
              (opt-code (or optimizer body))
              (body-fn (cond ((symbolp body-code) body-code)
                             (trigger (new-var (string name)))))
              (desc-fn (cond (discriminator nil)
                             (trigger 'no)
                             (t 'yes)))
              (opt-arglist ; makes up for extra level of evaluation.
               (mapcar #'(lambda (a)
                           (if (and (listp a) (listp (cdr a)))
                               (list* (car a) `(copy-tree ',(cadr a)) (cddr a))
                               a))
                       arglist))
              (disc-expr (if discriminator
                             `(lambda (call) ,discriminator)
                             desc-fn))
              (opt-expr `(lambda ,@(cdr (compute-series-funform
                                         nil opt-arglist nil dcl opt-code t)))))
      (values (cond (trigger
                     (cons 'defmacro (compute-series-macform
                                      name arglist doc dcl body-code body-fn trigger
                                      local-p disc-expr opt-expr)))
                    ((symbolp body-code)
                     (cons 'defmacro
                           (compute-prologing-macform name body-code)))
                    ((not (symbolp body-code))
                     (cons 'cl:defun
                           (compute-series-funform
                            name arglist doc dcl body-code nil))))
              disc-expr
              opt-expr
              (cond ((symbolp body-code) nil)
                    (trigger
                     `(lambda ,@(cdr (compute-series-funform nil arglist nil dcl body-code nil))))
                    (t name)))))

  (defmacro defS (name arglist doc body &key optimizer trigger discriminator)
    "Define NAME, with the lambda list ARGLIST, as an operator of SERIES. DOC is a docstring, or a
cons of one and a declaration.

BODY runs where the call isn't optimized, and OPTIMIZER where it is. Without an OPTIMIZER, BODY is
used for both. If BODY is a symbol, a call of NAME becomes one of that operator.

TRIGGER is T if NAME begins a series expression, or a form that says so. NAME is then a macro.
DISCRIMINATOR is a form that says whether the form in the variable CALL returns a series. By
default a macro doesn't, and a function does."
    (cl:multiple-value-bind (topdef
                             discriminator-expr
                             optimizer-expr
                             unfused-expr)
        (defS-1 name arglist doc body optimizer trigger discriminator nil)
      `(eval-when (:compile-toplevel :load-toplevel :execute)
         ,topdef
         (record-kernel-operator ',name #',optimizer-expr #',discriminator-expr
                                 ,@(when (eq discriminator-expr 'no) '(:returns-series nil))
                                 ,@(when unfused-expr `(:unfused #',unfused-expr)))
         ',name)))

  (defmacro slet1 (def &body forms)
    "Evaluate FORMS with the operator of SERIES that DEF describes, which has the arguments of DEFS.
This is an unfinished part of the original, and nothing uses it."
    (if def
        (destructuring-bind (name arglist doc body &key optimizer trigger discriminator) def
          (cl:multiple-value-bind (topdef
                                   discriminator-expr
                                   optimizer-funform)
              (defS-1 name arglist doc body optimizer trigger discriminator t)
            (declare (ignore discriminator-expr optimizer-funform))
            (list* (case (car topdef)
                     ((defmacro) 'macrolet)
                     ((cl:defun) 'cl:flet))
                   (list (cdr topdef))
                   forms)))
        `(progn ,@forms)))

  (defmacro slet* (defs &body forms)
    "Evaluate FORMS with the operators of SERIES that DEFS describes, each of which can use those
before it. This is an unfinished part of the original, and nothing uses it."
    (destarrify 'slet1 defs nil nil nil forms)))

(cl:defun process-top (call &key function-p)
  "The expansion of CALL, a series expression: a loop, or CALL itself without optimization if it
breaks a restriction. It's kept in *SERIES-EXPRESSION-CACHE* if that is in use. FUNCTION-P is true
if CALL is one of a function. Then there's no warning for an argument that may be no series, and a
CALL that can't be a loop is returned as it is, as a compiler macro should."
  (when (and *series-expression-cache*
             (not (hash-table-p *series-expression-cache*)))
    (setq *series-expression-cache* (make-hash-table :test #'eq)))
  (cl:let ((cached-value (and *series-expression-cache*
                              (gethash call *series-expression-cache*))))
    (cond (cached-value)
          (t (setq cached-value
                   (cl:let ((*series-from-function-p* function-p))
                     (top-starting-series-expr call
                       (codify (mergify (graphify call)))
                       (if function-p
                           call
                           `(expansion-let ((*optimize-series-expressions* nil)) ,call)))))
           (when *series-expression-cache*
             (setf (gethash call *series-expression-cache*) cached-value))
           cached-value))))
