;;;; kernel/tests/definitions.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors, for the changes that make this port.
;;;; The definitions derive from s-test.lisp of SERIES, whose notice is:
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

;;;; What the forms in the tests use.  The names are the original's.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite kernel
  :documentation "The tests of SERIES, ported from the original, and those added to them.")

(defun phys-scan-list (l)
  "Scan the list L in a function that isn't declared to be about series."
  (scan l))

(defvar *x* 0
  "A variable that some of the tests change.")

(defun incx (&optional (val *x*))
  "Add 1 to *X* and return VAL, by default the old value."
  (incf *x*)
  val)

(defstruct test-struct
  "A structure with no slots, used as an element type.")

(defvar *str* (make-test-struct)
  "An instance of TEST-STRUCT.")

(defstruct vec
  "A structure with three slots, to be altered through a series."
  x
  y
  z)

(defun scan-vec (vec)
  "The slots of VEC, as a series that can be altered."
  (declare (optimizable-series-function))
  (to-alter (make-series (vec-x vec) (vec-y vec) (vec-z vec))
            #'(lambda (new-value index v)
                (ecase index
                  (0 (setf (vec-x v) new-value))
                  (1 (setf (vec-y v) new-value))
                  (2 (setf (vec-z v) new-value))))
            (scan-range :from 0)
            (make-series vec vec vec)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconst-once +constant+ '#(1 2 3 4)
    "A vector that is a constant."))
