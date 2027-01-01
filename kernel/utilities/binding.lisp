;;;; kernel/utilities/binding.lisp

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

;;;; Macros that bind the result of a test.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defmacro when-bind ((symbol predicate) &body body)
    "Bind SYMBOL to the value of PREDICATE, and execute BODY if that isn't NIL."
    `(cl:let ((,symbol ,predicate))
       (when ,symbol
         ,@body)))

  (defmacro bind-if ((symbol predicate) then &optional else)
    "Bind SYMBOL to the value of PREDICATE, and evaluate THEN if that isn't NIL, or else ELSE."
    `(cl:let ((,symbol ,predicate))
       (if ,symbol
           ,then
           ,@(when else `(,else)))))

  (defmacro bind-if* ((symbol predicate) then &body else)
    "Bind SYMBOL to the value of PREDICATE, and evaluate THEN if that isn't NIL, or else the forms
ELSE."
    `(cl:let ((,symbol ,predicate))
       (if ,symbol
           ,then
           ,@(when else
               `(,(if (cdr else)
                      `(progn ,@else)
                      (car else)))))))

  ;; DEBUG
  (defmacro definline (&rest args)
    "Define a function as CL:DEFUN does. The name only says that it's small enough to be made
inline."
    `(cl:defun ,@args)))
