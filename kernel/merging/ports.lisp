;;;; kernel/merging/ports.lisp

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

;;;; Turning on-line ports into off-line ones.

(in-package #:series-kernel)

(cl:defun find-on-line (syms)
  "The ports among SYMS that carry a series and are on-line."
  (do ((s syms (cdr s)) (r nil))
      ((null s) (nreverse r))
    (when (and (series-var-p (car s)) (null (off-line-spot (car s))))
      (push (car s) r))))

(cl:defun make-inputs-off-line (frag off-line-exit)
  "Make the on-line series inputs of FRAG off-line, at the start of its body, but for those that
come from a fragment with mark 1. OFF-LINE-EXIT is the label to go to when one of them ends, or
NIL. CHECK-TERMINATION needs the marks."
  (dolist (in (find-on-line (args frag)))
    (when (not (marked-p 1 (fr (prv in))))
      (cl:let ((-X- (new-var '-xx-)))
        (setf (off-line-spot in) -X-)
        (setf (off-line-exit in) off-line-exit)
        (setf (body frag) `(,-X- ,@(body frag)))))))

(cl:defun make-outputs-off-line (frag)
  "Make the on-line series outputs of FRAG off-line, at the end of its body, but for those that go
to fragments with mark 1 alone. CHECK-TERMINATION needs the marks."
  (dolist (out (find-on-line (rets frag)))
    (when (or (null (nxts out))
              (some #'(lambda (in)
                        (not (marked-p 1 (fr in))))
                    (nxts out)))
      (cl:let ((-X- (new-var '-x-)))
        (setf (off-line-spot out) -X-)
        (setf (body frag) `(,@(body frag) ,-X-))))))

(cl:defun make-ports-off-line (frag off-line-exit)
  "Make the on-line series ports of FRAG off-line, as MAKE-INPUTS-OFF-LINE and MAKE-OUTPUTS-OFF-LINE
do."
  (make-inputs-off-line frag off-line-exit)
  (make-outputs-off-line frag))
