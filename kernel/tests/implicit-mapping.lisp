;;;; kernel/tests/implicit-mapping.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors, for the changes that make this port.
;;;; The tests derive from s-test.lisp of SERIES, whose notice is:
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

;;;; Ordinary functions that map over series, when that is turned on.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite implicit-mapping
  :parent kernel
  :documentation "Ordinary functions that map over series, when that is turned on.")

(deftest implicit-map-of-car
    (:suite implicit-mapping
     :claim "with implicit mapping, CAR maps over a series")
  (expect-values '((1 2 3)) (with-implicit-mapping '(collect (car (scan '((1) (2) (3))))))))

(deftest implicit-map-inside-progn
    (:suite implicit-mapping
     :claim "with implicit mapping, PROGN maps over a series")
  (expect-values '(((1 0) (2 0) (3 0)))
                 (with-implicit-mapping
                  '(let ((*x* 0))
                     (collect (progn (list #Z(1 2 3) (incx))))))))

(deftest implicit-map-with-catenate
    (:suite implicit-mapping
     :claim "with implicit mapping, an ordinary form inside CATENATE is one element")
  (expect-values '(((1 a) (2 0) (3 0)))
                 (with-implicit-mapping
                  '(let ((*x* 0))
                     (collect (list #Z(1 2 3) (catenate #Z(a) (incx))))))))

(deftest implicit-map-of-flags
    (:suite implicit-mapping
     :claim "with implicit mapping, a predicate maps over a series")
  (expect-values '((2 4))
                 (with-implicit-mapping
                  '(let ((e #Z(1 2 3 4)))
                     (collect (choose (evenp e) e))))))

(deftest implicit-map-of-and
    (:suite implicit-mapping
     :claim "with implicit mapping, AND maps over a series")
  (expect-values '((t nil nil t nil))
                 (with-implicit-mapping
                  '(let ((x #Z(1 nil (a) 3 4)))
                     (collect (and (numberp x) (oddp x)))))))

(deftest implicit-map-of-when-and-if
    (:suite implicit-mapping
     :claim "with implicit mapping, WHEN and IF map over a series")
  (expect-values '((1 (nil) ((a)) 2 2))
                 (with-implicit-mapping
                  '(let ((*x* 1))
                     (let* ((x #Z(1 nil (a) 3 4)) (z (list x)))
                       (when (null x) (incx))
                       (collect
                        (if (numberp x)
                            *x*
                            z)))))))

(deftest implicit-map-of-side-effects
    (:suite implicit-mapping
     :claim "with implicit mapping, side effects happen for each element")
  (expect-values '((((1 a) (2 b) (3 b)) 5))
                 (with-implicit-mapping
                  '(let ((*x* 0))
                     (let* ((x (car (scan '((1) (2) (3))))) (y (1+ x)) (z (collect-sum (* x y))))
                       (incx (list x y 4))
                       (incx z)
                       (list (collect (list x (catenate #Z(a) (incx 'b)))) *x*))))))
