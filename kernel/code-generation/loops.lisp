;;;; kernel/code-generation/loops.lisp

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

;;;; CODIFY, which turns a fragment into a loop.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; Set this to non-NIL to activate LIFT-OUT-VARS when generating the
  ;; series expansion.
  (defvar *lift-out-vars-p* t
    "True if the values that a loop sets its variables to at its start go into the bindings.")

  (cl:defun codify (frag)
    "The code for FRAG, which has no inputs and whose outputs aren't series. *LAST-SERIES-LOOP* is
set to it."
    (dolist (r (rets frag))
      (when (series-var-p r)
        (rrs 10 "~%Series value returned by~%" (code frag))))
    (maybe-de-series frag nil)
    (cl:let ((rets (mapcan #'(lambda (r)
                               (when (not (free-out r))
                                 (list (var r))))
                           (rets frag)))
             (aux (aux frag))
             (prologs (prolog frag))
             (code (body frag))
             (wrps (wrappers frag)))
      (cl:let ((last-form (car (last (if code code (last-prolog-block prologs))))))
        (if (and rets (null (cdr rets)))
            (cl:let ((r (car rets)))
              (cond ((and (eq-car last-form 'setq)
                          (eq-car (cdr last-form) r))
                     (if code
                         (setq code (delete last-form code))
                         (setq prologs (delete-last-prolog prologs)))
                     (when (and (not (contains-p r code))
                                (not (contains-p r prologs)))
                       (setq aux (delete-aux r aux)))
                     (setq rets (caddr last-form)))
                    (t (setq rets r))))
            (setq rets `(values ,@rets))))
      (setq code (codify-1 aux prologs (nconc code (list rets))))
      (when wrps
        (setq code (car (wrap-code wrps (list code)))))
      (use-user-names aux code)
      ;; The code is an atom when all of it is an input or a constant.
      (when (and *lift-out-vars-p* (consp code))
        (setf code (lift-out-vars code)))
      (setq *last-series-loop* code))))
