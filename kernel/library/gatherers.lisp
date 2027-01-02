;;;; kernel/library/gatherers.lisp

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

;;;; Gatherers: collectors that are given one value at a time.

(in-package #:series-kernel)

;;; The following functions support gatherers. No optimization ever
;;; applies to gatherers except in PRODUCING and GATHERING.  A
;;; gatherer is a function of two arguments.  If the second argument
;;; is NIL, the first argument is added into the accumulator of the
;;; gatherer.  If the second argument is not NIL, the accumulated
;;; result is returned.  It is an error to call the gatherer again
;;; after the accumulated result has been returned.

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defmacro gather-next (gatherer item)
    "Give ITEM to GATHERER."
    `(cl:funcall ,gatherer ,item nil))

  (defmacro gather-result (gatherer)
    "The result of GATHERER, which can't be used after this."
    `(cl:funcall ,gatherer nil t)))

(cl:defun next-out (gatherer item)
  "Give ITEM to GATHERER, and return NIL."
  (gather-next gatherer item)
  nil)

(cl:defun result-of (gatherer)
  "The result of GATHERER, which can't be used after this."
  (gather-result gatherer))

;; A collector can have something to do before it reads its input, or after the input ends.
(cl:defun goes-beyond-input-p (frag)
  "True if the collector FRAG does anything before its first element or after its last one."
  (cl:let* ((arg (car (args frag)))
            (tail (member (off-line-spot arg) (body frag))))
    (and tail
         (or (off-line-exit arg)
             (not (falls-through-p (ldiff (body frag) tail)))))))

;; This code runs for each element, and then for the result, when RESULT-P is true and the
;; input is at its end.  In between it waits where the collector reads its input.
(cl:defun gatherer-with-ends (frag)
  "The code of a gatherer for the collector FRAG, when GOES-BEYOND-INPUT-P."
  (cl:let* ((arg (car (args frag)))
            (tail (member (off-line-spot arg) (body frag)))
            (at-end (or (off-line-exit arg) end))
            (started (new-var 'started))
            (ended (new-var 'ended))
            (read (new-var 'read))
            (next (new-var 'next))
            (more (new-var 'more)))
    (add-literal-aux frag started 'boolean nil)
    (add-literal-aux frag ended 'boolean nil)
    `(tagbody (if ,ended (go ,end))
              (if (null ,started) (go ,next))
      ,read (if result-p (go ,at-end))
              ,@(cdr tail)
      ,next ,@(ldiff (body frag) tail)
              (when (null ,started) (setq ,started t) (go ,read))
              (if result-p (go ,at-end))
              (go ,more)
      ,end (setq ,ended t)
      ,more)))

;; A collector that has its result before the last element jumps to END.
;; The gatherer notes that, and ignores the values that come after.
(cl:defun gathererify (frag)
  "The code of a gatherer for the collector FRAG, a fragment with one input and one output. If it
has wrappers, they are for the epilog alone."
  (cl:let* ((with-ends (goes-beyond-input-p frag))
            (code (cond (with-ends (gatherer-with-ends frag))
                        (t
                         (when (off-line-spot (car (args frag)))
                           (convert-to-reducer (car (args frag))))
                         (if (contains-p end (body frag))
                             (cl:let ((ended (new-var 'ended))
                                      (more (new-var 'more)))
                               (add-literal-aux frag ended 'boolean nil)
                               `(tagbody (if ,ended (go ,end))
                                         ,@(body frag)
                                         (go ,more)
                                 ,end (setq ,ended t)
                                 ,more))
                             `(tagbody ,@(body frag))))))
            (ecode `(progn ,@(epilog frag)))
            (wrps (wrappers frag)))
    (setq ecode (apply-wrappers wrps ecode #'epilog-wrapper-p))
    (setf (wrappers frag) (delete-if #'epilog-wrapper-p wrps))
    (codify-1 (aux frag)
              (prolog frag)
              `((function (lambda (,(var (car (args frag))) result-p)
                            ,@(if with-ends
                                  `(,code (when result-p ,ecode ,(var (car (rets frag)))))
                                  `((cond ((null result-p) ,code)
                                          (t ,ecode ,(var (car (rets frag)))))))))))))

(cl:defun frag-for-collector (collector *env*)
  "The fragment of COLLECTOR, the name of a collector or a LAMBDA expression. Error 61 is reported
if it doesn't have one series input and one output that isn't a series."
  (cl:let ((frag
            (top-starting-series-expr collector
              (progn
                (when (not (eq-car collector 'lambda))
                  (cl:let ((x (new-var 'gatherer)))
                    (setq collector `(lambda (,x) (,collector ,x)))))
                (cl:multiple-value-bind (forms type-alist ignore-vars outs)
                    (decode-dcls (cddr collector) '(types ignores opts))
                  (cl:let* ((series-vars
                             (mapcar #'car
                                     (remove-if-not
                                      #'(lambda (e)
                                          (or (eq (cdr e) 'series)
                                              (eq-car (cdr e) 'series)))
                                      type-alist))))
                    (preprocess-body (cadr collector) series-vars
                                     type-alist ignore-vars forms outs))))
              nil)))
    (when (not (and (frag-p frag)
                    (= 1 (length (args frag)))
                    (series-var-p (car (args frag)))
                    (= 1 (length (rets frag)))
                    (not (series-var-p (car (rets frag))))))
      (ers 61 "~%Input to GATHERER fails to be one-input one-output collector."))
    frag))

(cl:defun gather-sanitize (collector)
  "A function that applies COLLECTOR to a list in the place of a series. Nothing uses this."
  (cl:let ((x (new-var 'gather)))
    `#'(lambda (,x) (funcall ,collector (scan (collect ,x))))))

(cl:defun gatherlet-1 (binder bindifier decls var-collector-pairs *env* body)
  "BODY inside BINDER, which binds the variables of VAR-COLLECTOR-PAIRS to gatherers for their
collectors. BINDIFIER makes a binding of the code of a gatherer, in a list, and DECLS are the
declarations of BODY."
  (cl:let* ((frags (mapcar #'(lambda (p) (frag-for-collector (cadr p) *env*))
                           var-collector-pairs))
            (stuff (mapcar #'gathererify frags))
            (fns (mapcar #'(lambda (p s) (cons (car p) (cl:funcall bindifier
                                                                   (cl:let ((f (car (last s))))
                                                                     (if (and (listp f)
                                                                              (eq (car f) 'locally))
                                                                         (car (last f))
                                                                         f)))))
                         var-collector-pairs stuff))
            (fullbody `(,binder ,fns ,@decls ,@body)))
    (dolist (s (reverse stuff))
      (cl:let ((f (car (last s))))
        (setq fullbody (nconc (butlast s)
                              (list (if (and (listp f)
                                             (eq (car f) 'locally))
                                        (nconc (butlast f) (list fullbody))
                                        fullbody))))))
    (cl:let ((wrps (mapcan #'(lambda (f)
                               (prog1 (frag-wrappers f) (setf (wrappers f) nil)))
                           frags)))
      (setq fullbody (apply-wrappers wrps fullbody)))
    fullbody))

(cl:defun gathering-1 (binder bindifier result-op decls var-collector-pairs *env* body)
  "As GATHERLET-1, with the results of the gatherers as the values, which RESULT-OP gets."
  (cl:let ((returns (mapcar #'(lambda (p) `(,result-op ,(car p)))
                            var-collector-pairs)))
    (gatherlet-1 binder bindifier decls var-collector-pairs *env*
                 `(,@body ,(if (= (length returns) 1)
                               (car returns)
                               `(values ,@returns))))))

(eval-when (:load-toplevel :execute)

  (defmacro fgather-next (gatherer item)
    "Give ITEM to GATHERER, a local function of FGATHERLET or FGATHERING."
    `(,gatherer ,item nil))

  (defmacro fgather-result (gatherer)
    "The result of GATHERER, a local function of FGATHERLET or FGATHERING, which can't be used after
this."
    `(,gatherer nil t))

  (defmacro gatherer (collector &environment *env*)
    "A gatherer for COLLECTOR, a function that takes a series and returns one value. NEXT-OUT gives
it an element, and RESULT-OF takes its result."
    (unless (or (eq-car collector 'function)
                (eq-car collector 'lambda))
      (cl:let ((x (new-var 'gather)))
        (setq collector
              `#'(lambda (,x)
                   (cl:funcall ,collector (cl:funcall #'scan (collect ,x)))))))
    (with-expansion-bindings (*env*)
      (cl:let ((frag (frag-for-collector (if (eq-car collector 'function)
                                             (cadr collector)
                                             collector) *env*)))
        (when (wrappers frag)
          (cl:let ((x (new-var 'gather)))
            (setq frag (frag-for-collector
                        `(lambda (,x) (funcall ,collector (scan (collect ,x))))
                        *env*))))
        (gathererify frag))))

  (defmacro gatherlet (var-collector-pairs &environment *env* &body body)
    "Evaluate BODY with the variables of VAR-COLLECTOR-PAIRS bound to gatherers for their
collectors."
    (with-expansion-bindings (*env*)
      (gatherlet-1 'cl:let #'list nil var-collector-pairs *env* body)))

  (defmacro fgatherlet (var-collector-pairs &environment *env* &body body)
    "As GATHERLET, where the gatherers are local functions, for FGATHER-NEXT and FGATHER-RESULT."
    (with-expansion-bindings (*env*)
      (gatherlet-1 'cl:flet #'cdadr nil var-collector-pairs *env* body)))

  (defmacro gathering (var-collector-pairs &environment *env* &body forms)
    "(gathering ({(var collector)}*) {form}*)

Evaluate FORMS with each variable bound to a gatherer for its collector, and return the results of
the gatherers as the values.  In FORMS, (NEXT-OUT var item) gives an element to a gatherer."
    (cl:multiple-value-bind (decls body)
        (dynamize-vars (mapcar #'car var-collector-pairs) forms #'eq)
      (with-expansion-bindings (*env*)
        (gathering-1 'cl:let #'list 'gather-result decls var-collector-pairs *env* body))))

  (defmacro fgathering (var-collector-pairs &environment *env* &body forms)
    "As GATHERING, where the gatherers are local functions. In FORMS, (FGATHER-NEXT var item) gives
an element to one."
    (cl:multiple-value-bind (decls body)
        (dynamize-vars (mapcar #'(lambda (x)
                                   `(function ,(car x)))
                               var-collector-pairs)
                       forms
                       #'equal)
      (with-expansion-bindings (*env*)
        (gathering-1 'cl:flet #'cdadr 'fgather-result decls var-collector-pairs *env* body)))))
