;;;; kernel/merging/phases.lisp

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

;;;; MERGIFY, which runs the phases in order.

(in-package #:series-kernel)

;;; This proceeds in several phases:
;;;
;;;  (1) check for series/non-series type conflicts.  This operates in
;;;      one of two different ways depending on the value of
;;;      *SERIES-IMPLICIT-MAP*.  If this control variable is non-nil then:
;;;      (a) If a frag that does not process any series at all
;;;          (i.e., came from totally non-series stuff in the source) receives
;;;          a series for any of its inputs, then it was implicitly mapped
;;;          by isolate-non-series. (Note, if the output is not connected to
;;;          anything, it is marked as being forced to run.)
;;;      (b) If a non-series is supplied where a series is expected, we
;;;          coerce it into an infinite series of the single value.
;;;      Whether or not *SERIES-IMPLICIT-MAP* is non-nil we then:
;;;      (a) if a series is supplied where a non-series is expected,
;;;          issue a restriction violation warning.
;;;          It would not be in the spirit of things to create a physical series.
;;;          And would be very hard to boot.
;;;      (b) if a non-series is supplied where a series is expected,
;;;          assume that this non-series item is really a physical series and
;;;          add a physical interface.  (Note this cannot happen when
;;;          *SERIES-IMPLICIT-MAP* is non-nil.)
;;;  (2) Do substitutions to get rid of trivial frags representing constant values and
;;;      references to variables.
;;;  (2.5) get rid of dead code.
;;;  (3) Scan the graph to find places where the expression can be split because it is
;;;      in disconnected places or there is an isolated dflow touching a non-series
;;;      or off-line port.  If the graph cannot be split, then it consists solely of
;;;      dflow connecting on-line ports.  A list structure is created showing all of
;;;      the split points that will be merged in the next step.
;;;  (4) The structure created above is evaluated doing a sequence of merge steps
;;;      that reduces the whole expression to a single frag.
;;;
;;; Since implicit mapping is a bit tricky, but quite possibly the
;;; most useful single part of the series macro package, it deserves a
;;; few words.  To understand what happens, some initial definitions
;;; are necessary.  First, a compile-time-known series function is one
;;; of the predefined series functions or a function DEFUNed with an
;;; optimizable-series-function declaration. (There may be lots of
;;; other functions around manipulating series, but that is not
;;; relevant to the implicit mapping that is going on here.) A
;;; compile-time-known series value is a series output of a
;;; compile-time-known series function or such an output bound to a
;;; variable by one of the forms below.  A compile-time-known series
;;; input is a series input of a compile-time-known series function.
;;;
;;; Every non-compile-time-known function that receives a
;;; compile-time-known series value as an input is mapped.  Note that
;;; once a non-compile-time-known function is mapped, the result is a
;;; compile-time-known series function.  This may cause more mapping to
;;; occur.  Special forms are never mapped.  This is flagged as an
;;; error if it appears that it needs to be done.  Note that
;;; non-series functions that appear in a context where their value is
;;; not used, are flagged to indicate that they must be run anyway.
;;; This carries through if they are mapped.
;;;
;;; In addition to the above, any non-series value that appears where
;;; a series is expected is automatically converted into an infinite
;;; series of that value.  If side-effects are involved, you might
;;; want multiple evaluation.  However, you will have to specifically
;;; indicate this using map-fn or something.  (This may not be the
;;; best default in many ways, but it is the only way to make things
;;; come out the same without depending on the exact syntactic form of
;;; the input.  For instance note that INCF expands into a let in some
;;; lisps and this would force the let to be in a separate expression
;;; even though it does not look like it at first glance.)

;;; As an example of all the above consider the following:
;;;
;;; (let* ((x (car (scan '((1) (2) (3)))))
;;;        (y (1+ x))
;;;        (z (collect-sum (* x y))))
;;;   (print (list x y 4))
;;;   (print z)
;;;   (collect (list x (catenate #Z(a) (gensym)))))
;;;
;;; It is equivalent to this:
;;;
;;; (let* ((x (#Mcar (scan '((1) (2) (3)))))
;;;        (y (#M1+ x))
;;;        (z (collect-sum (#M* x y))))
;;;   (collect-last (#Mprint (#Mlist x y (series 4))))
;;;   (print z)
;;;   (collect (#Mlist x (catenate #Z(a) (series (gensym))))))

;;; Note that compile-time-known series functions are never
;;; mapped. Therefore (collect (collect (scan (scan x)))) is not
;;; equivalent to (collect (mapping ((y (scan x))) (collect (scan
;;; y)))).  You have to write the latter if you want it.  Also while
;;; series/non-series conflicts are less likely to arise, there is no
;;; guarantee that the restrictions will be satisfied after implicit
;;; mapping is applied.

;; Main graph merging function
(cl:defun mergify (*graph*)
  "The fragments of *GRAPH* in one fragment."
  (reset-marks)
  (do-coercion)
  (do-substitution)
  (kill-dead-code)
  (cl:let ((splits (do-splitting *graph*)) (*goals* nil))
    (eval splits)))
