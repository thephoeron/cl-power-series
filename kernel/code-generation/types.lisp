;;;; kernel/code-generation/types.lisp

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

;;;; The types of variables, and the values that they start with.

(in-package #:series-kernel)

;;;;                      --- CODE GENERATION ---

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; This tries to get a correct init in situations where NIL won't do.

  ;; This function converts a type to a "canonical" type.  Mainly meant
  ;; to handle things that have been deftype'd.  We want to convert that
  ;; deftype'd thing to the underlying Lisp type.
  #+cmu
  (cl:defun canonical-type (type)
    (kernel:type-specifier (c::specifier-type (if (and (not (atom type))
                                                       (eq 'quote (first type)))
                                                  (cdr type)
                                                  type))))

  #+CLISP
  (cl:defun canonical-type (type)
    (ext:type-expand type))

  #- (or cmu clisp)
  (cl:defun canonical-type (type)
    type)

  ;; toy@rtp.ericsson.se:
  ;; Actually, to be correct, we need to be more careful about how we
  ;; init things because CLtL2 says it's wrong and CMU Lisp complains
  ;; and fails if we don't init things correctly.  In particular, we
  ;; need to handle the case of arrays, strings, and "(member t)" that
  ;; is used in a few places.  I think all cases that occur in the test
  ;; suite are handled here.

  ;; fdmm: LOCALLY makes this unnecessary. Return NIL whenever not sure it works.

  (cl:defun zero-of-type (type)
    "The number 0 as TYPE has it, or NIL if it has none, as in (INTEGER 1)."
    (cl:let ((zero (ignore-errors (coerce-maybe-fold 0 type))))
      (when (typep zero type)
        zero)))

  (cl:defun init-elem (type)
    (cl:let ((var-type (canonical-type type)))
      (cond ((subtypep var-type 'complex)
             (cond ((atom var-type) ; Plain old complex
                    #C (0.0 0.0))
                   ((and (eq-car var-type 'complex)
                         (cdr var-type))
                    ;; Can find elem-type.
                    ;; With rational parts, 0 isn't of the type either.
                    (cl:let* ((part (zero-of-type (cadr var-type)))
                              (zero (when part (complex part))))
                      (when (typep zero var-type)
                        zero)))
                   (t
                    ;; BUG: Can't find elem-type.
                    nil)))
            ((subtypep var-type 'number)
             (zero-of-type var-type))
            ((subtypep var-type 'cons)
             nil)
            ((typep nil var-type)
             ;; Use NIL as the initializer if the resulting type would
             ;; be t for the given implementation.
             nil)
            ((subtypep var-type 'sequence)
             nil
             ;; #+:ignore ; I can't ignore (at least in CMUCL)!! Why?
             (cl:multiple-value-bind (arr len elem-type)
                 (decode-seq-type `',var-type)
               (declare (ignore arr elem-type))
               ;; BUG: Only as good as DECODE-SEQ-TYPE.
               (make-sequence var-type (or len 0))))
            ((subtypep var-type 'array)
             nil)
            ((eq t (upgraded-array-element-type var-type))
             ;; Use NIL as the initializer if the resulting type would
             ;; be t for the given implementation.
             nil)
            (t
             nil)))))
