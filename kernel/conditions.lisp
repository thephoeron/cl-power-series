;;;; kernel/conditions.lisp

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

;;;; The numbered errors, warnings and restriction violations.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; HELPER
  (cl:defun report-error (type info)
    "Signal what INFO says, as the TYPE asks for: an ERROR, or a warning for WARNING and
RESTRICTION. INFO is a list of format strings and of objects to print between them. It stays in
*LAST-SERIES-ERROR*."
    (setq *last-series-error* info)
    (cl:let ((message
              (with-output-to-string (*error-output*)
                (loop (unless info (return nil))
                      (if (stringp (car info))
                          (format *error-output* (pop info))
                          (write (pop info) :stream *error-output* :escape t :pretty t
                                 :level nil :length nil :case :upcase))))))
      (ecase type
        (error (error "~a" message))
        (warning (warn "~a" message))
        (restriction (warn "~a" message)))))

  (cl:defun ers (id &rest args)
    "Signal the error of SERIES with the number ID. ARGS, as the INFO of REPORT-ERROR, say what is
wrong."
    (when *testing-errors*
      (throw :testing-errors id))
    (report-error 'error
                  (if *in-series-expr*
                      (list* "Error " id " in series expression:~%"
                             *in-series-expr* (copy-list args))
                      (list* "Error " id (copy-list args)))))

  (cl:defun wrs (id always-report-p &rest args)
    "Signal the warning of SERIES with the number ID, unless *SUPPRESS-SERIES-WARNINGS* is true.
With ALWAYS-REPORT-P it's signaled in any case. ARGS are as for REPORT-ERROR."
    (when (or always-report-p (not *suppress-series-warnings*))
      (report-error 'warning
                    (list* "Warning " id
                           " in series expression:~%"
                           (or *in-series-expr*
                               (and (boundp '*not-straight-line-code*)
                                    *not-straight-line-code*))
                           (copy-list args)))))

  ;; HELPER
  (cl:defun rrs (id &rest args)
    "Report the restriction violation with the number ID, and give up making the expression a loop.
The report is a warning, and *SUPPRESS-SERIES-WARNINGS* turns it off. ARGS are as for
REPORT-ERROR."
    (when (not *suppress-series-warnings*)
      (report-error 'restriction
                    (list* "Restriction violation " id
                           " in series expression:~%"
                           (or *in-series-expr* *not-straight-line-code*)
                           (copy-list args))))
    (throw :series-restriction-violation nil)))

;; HELPER
(cl:defun must-be-quoted (type)
  "The type in TYPE, which has to be quoted, T or NIL. Anything else is restriction violation 2."
  (declare (type (or list symbol) type))
  (cond ((eq-car type 'quote) (cadr type))
        ((member type '(t nil)) type)
        (t (rrs 2 "~%Non-quoted type " type "."))))
