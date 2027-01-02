;;;; kernel/code-generation/types.lisp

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

;;;; The types of variables, and the values that they start with.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  #+cmu
  (cl:defun canonical-type (type)
    "TYPE without names that DEFTYPE defined, where the Lisp can tell."
    (kernel:type-specifier (c::specifier-type (if (and (not (atom type))
                                                       (eq 'quote (first type)))
                                                  (cdr type)
                                                  type))))

  #+clisp
  (cl:defun canonical-type (type)
    "TYPE without names that DEFTYPE defined, where the Lisp can tell."
    (ext:type-expand type))

  #- (or cmu clisp)
  (cl:defun canonical-type (type)
    "TYPE without names that DEFTYPE defined, where the Lisp can tell."
    type)

  ;; A variable that starts with a value that isn't of its declared type has
  ;; undefined consequences, and CMUCL signals an error.  Where nothing suits, as
  ;; with arrays, INIT-ELEM returns NIL, and the type is declared after the
  ;; variable is set, by a LOCALLY.

  (cl:defun zero-of-type (type)
    "The number 0 as TYPE has it, or NIL if it has none, as in (INTEGER 1)."
    (cl:let ((zero (ignore-errors (coerce-maybe-fold 0 type))))
      (when (typep zero type)
        zero)))

  (cl:defun init-elem (type)
    "A value that a variable of type TYPE can start with, or NIL if none is found or NIL will do."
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
                    ;; The type of the parts can't be told.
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
             (cl:multiple-value-bind (arr len elem-type)
                 (decode-seq-type `',var-type)
               (declare (ignore arr elem-type))
               ;; This is only as good as DECODE-SEQ-TYPE.
               (make-sequence var-type (or len 0))))
            ((subtypep var-type 'array)
             nil)
            ((eq t (upgraded-array-element-type var-type))
             ;; Use NIL as the initializer if the resulting type would
             ;; be t for the given implementation.
             nil)
            (t
             nil)))))
