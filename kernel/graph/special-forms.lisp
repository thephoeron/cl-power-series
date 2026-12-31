;;;; kernel/graph/special-forms.lisp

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

;;;; The templates of the special forms, and of functions inside them.

(in-package #:series-kernel)

;;;                        ---- MACROEXPANSION TEMPLATES ----

;; The following are the fns allowed in templates.

(cl:defun fun (code) (if (not (consp code)) code (process-fn code)))

;; This handles binding lists for FLET.

(cl:defun fbind-list (args)
  (mapcar #'fun args))

(cl:defun f   (code) (fbind-list code))

;;; templates for special forms.  Note that the following are not
;;; handled
;;;
;;;   COMPILER-LET FLET LABELS MACROLET but must not macroexpand.
;;;
;;; FLET and DECLARE in particular are macros in lucid and messed
;;; things up by expanding at the wrong time.

(deft                block (q q)  (el))

(deft                catch (q e)  (el))

;;
;; I (RLT) changed this.  I don't think the rest of a declaration
;; should be macro-expanded at all.  Is this right?  Did I do this
;; right?

;;(deft declare (q) (ex)) ;needed by xerox cl
(deft              declare (q)    (q))

(deft            eval-when (q q)  (e))

(deft             function (q fun)())

(deft                   go (q q)  ())

(deft                   if (q e)  (elm))

(deft               cl:let (q b)  (e))

(deft              cl:let* (q b*) (e))

(deft  multiple-value-call (q)    (e))

(deft multiple-value-prog1 (q)    (e))

(deft                progn (q)    (e))

(deft                progv (q)    (e))

(deft                quote (q q)  ())

(deft          return-from (q q)  (e))

(deft                 setq (q)    (s e))

(deft              tagbody (q)    (lab))

(deft                  the (q q)  (e))

(deft                throw (q)    (e))

(deft       unwind-protect (q)    (el))

(deft               lambda (q a)  (e))

(deft                 flet (f)    (e))

(deft         compiler-let (q)    (e))

(deft             macrolet (q)    (e))

(deft               labels (f)    (e))

(deft                 type (q q)  (e))

(deft                  setf (q)   (e))   ;fixes weird interaction with lispm setf 

(deft               locally (q)   (e))
