;;;; kernel/graph/expressions.lisp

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

;;;; The start of an expansion, and applying a fragment to arguments.

(in-package #:series-kernel)

;;;;                  ---- TURNING AN EXPRESSION INTO A GRAPH ----

;;; The form below has to be called to set things up right, before
;;; processing of a series expression can proceed.

;;; should have some general error catching thing but common lisp has
;;; none.

(defmacro starting-series-expr (call body)
  `(cl:let ((*renames* nil)
            (*user-names* nil)
            (*not-straight-line-code* nil)
            (*in-series-expr* ,call))
     ,body))

;; assumes opt result cannot be NIL
(defmacro top-starting-series-expr (call opt non-opt)
  (cl:let ((res (gensym)))
    `(cl:let ((,res (catch :series-restriction-violation (starting-series-expr ,call ,opt))))
       (if ,res
           (values ,res t)
           (values ,non-opt nil)))))

;; FRAGMENTATION
;; Main fragmentation function

;; This is only called from process-top
(cl:defun graphify (code &optional (return-type '*))
  (cl:let ((*graph* nil))
    (fragify code return-type)
    *graph*))

(cl:defun check-off-line-ports (frag vars off-line-ports)
  (do ((vars vars (cdr vars))
       (args (args frag) (cdr args)))
      ((null args))
    (if (off-line-spot (car args))
        (when (not (member (car vars) off-line-ports))
          (wrs 40 t "~%The input " (car vars) " unexpectedly off-line."))
        (when (member (car vars) off-line-ports)
          (wrs 41 t "~%The input " (car vars) " unexpectedly on-line."))))
  (do ((i 0 (1+ i))
       (rets (rets frag) (cdr rets)))
      ((null rets))
    (if (off-line-spot (car rets))
        (when (not (member i off-line-ports))
          (wrs 42 t "~%The " i "th output unexpectedly off-line."))
        (when (member i off-line-ports)
          (wrs 43 t "~%The " i "th output unexpectedly on-line.")))))

;; Important that this allows extra args and doesn't check.
(cl:defun apply-frag (frag values)
  (mapc #'(lambda (v a) (+dflow (retify v) a)) values (args frag))
  (+frag frag))

(cl:defun funcall-frag (frag &rest values)
  (apply-frag frag values))

;; Macroexpansion may result in unexpected arcana we should let through.
(defconst-once /allowed-generic-opts/
  '(optimize
    #+:lispworks (CLOS::VARIABLE-REBINDING)
    #+:clisp system::read-only))
