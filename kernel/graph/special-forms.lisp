;;;; kernel/graph/special-forms.lisp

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

;;;; The templates of the special forms, and of functions inside them.

(in-package #:series-kernel)

(cl:defun fun (code)
  "CODE walked, for the function that a FUNCTION form names or holds."
  (if (not (consp code)) code (process-fn code)))

(cl:defun fbind-list (args)
  "ARGS, the bindings of a FLET, with each of them walked as a function."
  (mapcar #'fun args))

(cl:defun f (code)
  "CODE walked, for the bindings of a FLET."
  (fbind-list code))

;;; The templates of the special forms.  +FEXPRS-NOT-HANDLED+ has those that
;;; can't be in a series expression all the same.

(deft block (q q) (el))

(deft catch (q e) (el))

;; Nothing in a declaration is a form, so no part of it is expanded.
(deft declare (q) (q))

(deft eval-when (q q) (e))

(deft function (q fun) ())

(deft go (q q) ())

(deft if (q e) (elm))

(deft cl:let (q b) (e))

(deft cl:let* (q b*) (e))

(deft multiple-value-call (q) (e))

(deft multiple-value-prog1 (q) (e))

(deft progn (q) (e))

(deft progv (q) (e))

(deft quote (q q) ())

(deft return-from (q q) (e))

(deft setq (q) (s e))

(deft tagbody (q) (lab))

(deft the (q q) (e))

(deft throw (q) (e))

(deft unwind-protect (q) (el))

(deft lambda (q a) (e))

(deft flet (f) (e))

(deft macrolet (q) (e))

(deft labels (f) (e))

(deft type (q q) (e))

(deft setf (q) (e))

(deft locally (q) (e))
