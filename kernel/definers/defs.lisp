;;;; kernel/definers/defs.lisp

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

;;;; DEFS, which defines a series function with its optimized and unoptimized forms, and
;;;; PROCESS-TOP, which expands a series expression.

(in-package #:series-kernel)

;;;;                          ---- DEFS ----
;;;; Macro to define arbitrary SERIES functions.

(eval-when (:compile-toplevel :load-toplevel :execute)

  (cl:defun compute-prologing-macform (name body-code)
    `(,name (&rest stuff)
      (cons ',body-code stuff)))

  (cl:defun compute-series-funform (name arglist doc dcl body-code opt-p)
    `(,name ,arglist
      ,@(when doc (list doc))
      ,@(when dcl (list dcl))
      (compiler-let ((*optimize-series-expressions* ,opt-p))
        ,body-code)))

  (cl:defun compute-series-macform-2 (name arglist doc body-code trigger
                                      local-p disc-expr opt-expr
                                      unopt-expansion)
    (declare (ignore arglist))
    (cl:let ((unopt (if (symbolp body-code)
                        `(cons ',body-code stuff)
                        unopt-expansion)))
      `(,name (&whole call &rest stuff &environment *env*)
        ,@(when doc (list doc))
        ,(if trigger
             `(if ,(if (eq trigger t)
                       '*optimize-series-expressions*
                       `(and *optimize-series-expressions* ,trigger))
                  ,(if local-p
                       (cl:let ((retprop (gensym))
                                (optprop (gensym))
                                (result (gensym)))
                         `(cl:let ((,retprop (get ',name 'returns-series))
                                   (,optprop (get ',name 'series-optimizer)))
                            (setf (get ',name 'returns-series) (function ,disc-expr))
                            (setf (get ',name 'series-optimizer) (function ,opt-expr))
                            (setq ,result (process-top call))
                            (setf (get ',name 'series-optimizer) ,optprop)
                            (setf (get ',name 'returns-series) ,retprop)
                            ,result))
                       `(process-top call))
                  ,unopt)
             unopt))))

  (cl:defun compute-series-macform-1 (name arglist body-code body-fn trigger
                                      local-p disc-expr opt-expr)
    (compute-series-macform-2 name arglist nil body-code trigger
                              local-p disc-expr opt-expr
                              `(list* 'cl:funcall ',body-fn stuff)))

  ;; It's a macro and body can refer to it
  (cl:defun compute-series-macform (name arglist doc dcl body-code body-fn trigger
                                    local-p disc-expr opt-expr)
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
              opt-expr)))

  (defmacro defS (name arglist doc body &key optimizer trigger discriminator)
    (cl:multiple-value-bind (topdef
                             discriminator-expr
                             optimizer-expr)
        (defS-1 name arglist doc body optimizer trigger discriminator nil)
      `(eval-when (:compile-toplevel :load-toplevel :execute)
         ,topdef
         (setf (get ',name 'returns-series) (cl:function ,discriminator-expr))
         (setf (get ',name 'series-optimizer) (cl:function ,optimizer-expr))
         ',name)))

  ;; PROTOTYPE VERSION ONLY - DO NOT USE YET
  (defmacro slet1 (def &body forms)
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

  ;; DO NOT USE YET
  (defmacro slet* (defs &body forms)
    (destarrify 'slet1 defs nil nil nil forms)))

(cl:defun process-top (call)
  (when (and *series-expression-cache*
             (not (hash-table-p *series-expression-cache*)))
    (setq *series-expression-cache* (make-hash-table :test #'eq)))
  (cl:let ((cached-value (and *series-expression-cache*
                              (gethash call *series-expression-cache*))))
    (cond (cached-value)
          (t (setq cached-value
                   (top-starting-series-expr call
                     (codify (mergify (graphify call)))
                     `(compiler-let ((*optimize-series-expressions* nil)) ,call)))
           (when *series-expression-cache*
             (setf (gethash call *series-expression-cache*) cached-value))
           cached-value))))
