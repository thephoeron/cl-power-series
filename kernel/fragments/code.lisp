;;;; kernel/fragments/code.lisp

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

;;;; The code in a fragment: labels, TAGBODY, wrappers, and marks on the graph.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; Only inputs can have off-line exits, so FREE-OUT can reuse the same
  ;; field.  If an output is assigned to a variable on
  ;; *renames*, the variable is recorded here.  This is used in some
  ;; situations to hook up data flow correctly.  It also indicates a
  ;; few additional things.
  ;;
  ;;  (A) you cannot ever kill this ret, because you may need it even if
  ;;      you do not need it for dflow by nesting of expressions.
  ;;
  ;;  (B) if you have it still existing at the end of everything, because
  ;;      it was never used, then this is something to issue a warning about,
  ;;      but it is not a value to be returned by the expression as a whole.
  ;;
  ;; The third key internal form is a graph of frags.  This is
  ;; represented in an indirect way.  The special variable *graph*
  ;; contains a list of all of the frags in the series expression
  ;; currently being processed.  The order of the frags in this list is
  ;; vitally important.  It corresponds to their lexical order in the
  ;; input expression and controls the default way things with no data
  ;; flow between them are ordered when combined.  In addition, many of
  ;; the algorithms depend on the fact that the order in *graph* is
  ;; compatible with the data flow in that there can never be data flow
  ;; from a frag to an earlier frag in the list.
  ;;
  ;; Subexpressions and regions within the expression as a whole are
  ;; delineated by setting marking bits in the frags in the region.
  ;;
  ;; lambda-series makes special frags for arguments which are not in
  ;; the list *graph*.  They exist to record info about the arguments
  ;; and to preserve an invariant that every input of every frag in
  ;; *graph* must have data flow ending on it.  A related invariant
  ;; states that if a frag in *graph* has a ret then this ret must be
  ;; used either by having dflow from it, or as an output of the
  ;; expression as a whole.  Unused rets are removed from frags when
  ;; the frags are created.
  ;;
  ;; for the purposes of testing whether a subexpression is strongly
  ;; connected to its outputs, a frag with no rets is considered to be
  ;; an output of the subexpression.

  (cl:defun non-series-p (frag)
    "True if no port of FRAG carries a series."
    (and (notany #'series-var-p (rets frag))
         (notany #'series-var-p (args frag))))

  ;; this assumes that every instance of one of series's funny labels is
  ;; really an instance of that label made by the macros below.
  (cl:defun branches-to (label tree)
    "True if TREE has a GO to LABEL that leaves TREE. A LABEL of SERIES's own is assumed to be used
for nothing else."
    (cond ((and (eq-car tree 'tagbody) (member label tree)) nil)
          ((and (eq-car tree 'go) (eq-car (cdr tree) label)) t)
          (t (do ((tt tree (cdr tt)))
                 ((not (consp tt)) nil)
               (when (branches-to label (car tt))
                 (return t))))))

  (cl:defun prolog-branches-to (label frag)
    "True if the prolog of FRAG has a GO to LABEL."
    (some #'(lambda (p) (branches-to label p)) (prolog frag)))

  (cl:defun active-terminator-p (frag)
    "True if FRAG can end the loop, by a GO to END."
    (or (prolog-branches-to end frag)
        (branches-to end (body frag))))

  ;; This gets rid of duplicate labs in a row.
  (cl:defun clean-labs (frag stmtns)
    "FRAG with one label in the place of several in a row in STMTNS. This alters both."
    (cl:let ((alist nil))
      (do ((l stmtns (cdr l))) ((not (consp (cdr l))))
        CLEANL (when (and (car l) (symbolp (car l))
                          (cadr l) (symbolp (cadr l)))
                 (push (cons (pop (cdr l)) (car l)) alist)
                 (go CLEANL)))
      (nsublis alist frag)))

  (cl:defun apply-wrappers (wrps code &optional (test #'identity))
    "CODE with the wrappers in WRPS for which TEST is true around it, the first innermost."
    (dolist (wrp wrps)
      (when (cl:funcall test wrp)
        (setq code (cl:funcall (eval (wrapper-function wrp)) code))))
    code)

  (cl:defun wrap-code (wrps code &optional (test #'identity))
    "A list with one form, which runs the forms of CODE inside the wrappers in WRPS for which TEST
is true."
    (if (cdr code)
        (setq code (cons 'progn code))
        (setq code (car code)))
    (list (apply-wrappers wrps code test)))

  (cl:defun clean-tagbody-redundancy (expr)
    "EXPR, the body of a TAGBODY, without a GO to the label right after it, and true if there was
one. This alters EXPR."
    (if expr
        (cl:let ((a (car expr)))
          (if (and (eq-car a 'go)
                   (eq (cadr a) (cadr expr)))
              (values (rplacd (cdr expr) (clean-tagbody-redundancy (cddr expr)))
                      t)
              (cl:multiple-value-bind (remaining cleaned) (clean-tagbody-redundancy (cdr expr))
                (if cleaned
                    (values (rplacd expr remaining) t)
                    (values expr nil)))))
        (values nil nil)))

  (cl:defun clean-tagbody-deadcode (expr)
    "EXPR, the body of a TAGBODY, without what stands between a GO and the next label, and true if
there was any. This alters EXPR."
    (if expr
        (cl:let ((a (car expr)))
          (if (eq-car a 'go)
              (cl:let ((remaining (member-if #'symbolp (cdr expr))))
                (values (rplacd expr
                                (and remaining
                                     (rplacd remaining
                                             (clean-tagbody-deadcode (cdr remaining)))))
                        t))
              (cl:multiple-value-bind (remaining cleaned) (clean-tagbody-deadcode (cdr expr))
                (if cleaned
                    (values (rplacd expr remaining) t)
                    (values expr nil)))))
        (values nil nil)))

  (cl:defun clean-tagbody-body (expr)
    "EXPR, the body of a TAGBODY, without jumps and code that do nothing, or NIL if nothing is left.
This alters EXPR."
    (when expr
      (cl:let ((cleaned t))
        (clean-tagbody-deadcode expr)

        ;; This should be done better, with the list reversed
        (tagbody
         L
         (cl:multiple-value-setq (expr cleaned) (clean-tagbody-redundancy expr))
         (if cleaned (go L)))

        (if (every #'symbolp expr)
            nil
            (if (every #'(lambda (x) (or (symbolp x) (eq-car x 'go))) expr)
                (cl:let ((tags (remove-if-not #'symbolp expr))
                         (stms (remove-if #'symbolp expr)))
                  (setq cleaned nil)
                  (dolist (s tags)
                    (unless (find-if #'(lambda (x) (eq (cadr x) s)) stms)
                      (setq expr (delete s expr))
                      (setq cleaned t)))
                  (if cleaned
                      (clean-tagbody-body expr)
                      expr))
                expr)))))

  (cl:defun clean-tagbody (expr)
    "The TAGBODY form EXPR without jumps and code that do nothing, or the one form that is left of
it, or NIL. This alters EXPR."
    (when-bind (body (clean-tagbody-body (cdr expr)))
      (if (cdr body)
          (cons 'tagbody body)
          (car body))))

  ;; This takes a series frag all of whose inputs and outputs are
  ;; non-series things and makes it into a non-series frag.
  (cl:defun maybe-de-series (frag &optional (prologize t))
    "FRAG, as a fragment without a loop of its own if no port carries a series. Its loop and epilog
become code of its prolog, or of its body if PROLOGIZE is NIL."
    (when (non-series-p frag)
      (cl:let ((bod (body frag)))
        (when (or bod (epilog frag))
          (cl:let ((loop nil)
                   (wrps (wrappers frag)))
            (when bod
              (when (not (active-terminator-p frag))
                (wrs 29 nil "~%Non-terminating series expression:~%" (code frag)))
              (cl:let ((lab (new-var 'll)))
                (setq loop (clean-tagbody
                            `(tagbody ,lab ,@bod (go ,lab)
                                      ,@(when (branches-to end bod) `(,end))))))
              (when (and wrps loop)
                (setq loop (apply-wrappers wrps loop #'loop-wrapper-p))))
            (when wrps
              (setf (wrappers frag) (delete-if #'loop-wrapper-p wrps)))
            (cl:let ((ending (if loop
                                 (append (list loop) (epilog frag))
                                 (epilog frag))))
              (if prologize
                  (progn
                    (append-prolog frag ending)
                    (setf (body frag) nil))
                  (setf (body frag) ending)))
            (setf (epilog frag) nil)
            (clean-labs frag (cdr loop))))))
    frag)

  (cl:defun reset-marks (&optional (value 0))
    "Set the marks of all fragments of the graph to VALUE."
    (dolist (f *graph*)
      (setf (marks f) value)))

  (cl:defun mark (mask frag)
    "Set the bits of MASK in the marks of FRAG."
    (setf (marks frag) (logior mask (marks frag))))

  (cl:defun marked-p (mask frag)
    "True if all bits of MASK are set in the marks of FRAG."
    (zerop (logandc2 mask (marks frag))))

  (defmacro dofrags ((var . mask) &body body)
    "Run BODY with VAR bound to each fragment of the graph, or to those alone that have all bits of
MASK, a constant."
    (when mask
      (setq body `((when (marked-p ,(car mask) ,var) ,@body))))
    `(dolist (,var *graph*) ,@body)))
