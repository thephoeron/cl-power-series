;;;; kernel/utilities/types.lisp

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

;;;; Number types, and marks for values that aren't there yet.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (deftype nonnegative-fixnum ()
    "The integers from 0 up to, but not including, MOST-POSITIVE-FIXNUM."
    `(mod ,most-positive-fixnum))

  (deftype nonnegative-integer ()
    "The integers from 0 on."
    `(integer 0))

  (deftype positive-integer ()
    "The integers from 1 on."
    `(integer 1))

  (deftype -integer (m &optional (n nil) (under 1))
    "The integers from UNDER below M up to N, or from there on without N."
    `(integer ,(- m under) ,@(when n `(,n))))

  (deftype integer+ (m &optional (n nil) (over 1))
    "The integers from M up to OVER above N, or from M on without N."
    `(integer ,m ,@(when n `(,(+ n over)))))

  (deftype integer- (m &optional (n nil) (over 1))
    "The integers from M up to OVER below N, or from M on without N."
    `(integer ,m ,@(when n `(,(- n over)))))

  (deftype -integer- (m &optional (n nil) (over 1) (under 1))
    "The integers from UNDER below M up to OVER below N, or from there on without N."
    `(integer ,(- m under) ,@(when n `(,(- n over)))))

  (deftype mod+ (n &optional (over 1))
    "The integers from 0 up to, but not including, OVER above N."
    `(mod ,(+ n over)))

  (deftype null-or (&rest types)
    "NIL, and whatever is of one of TYPES."
    `(or null ,@types))

  (deftype uninitialized (typ)
    "What a variable for something of the type TYP holds before it has a value."
    `(null-or ,typ))

  (deftype defaulted (typ)
    "What a variable for something of the type TYP holds when NIL stands for none."
    `(null-or ,typ))

  (deftype -vector-index ()
    "The places in a vector, and -1 before the first."
    `(-integer- 0 ,array-total-size-limit))

  (deftype vector-index ()
    "The places in a vector."
    `(integer- 0 ,array-total-size-limit))

  (deftype vector-index+ ()
    "The places in a vector, and the one after the last."
    `(integer 0 ,array-total-size-limit))

  (deftype -vector-index+ ()
    "The places in a vector, -1 before the first, and the one after the last."
    `(-integer 0 ,array-total-size-limit)))
