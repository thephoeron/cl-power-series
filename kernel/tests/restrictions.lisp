;;;; kernel/tests/restrictions.lisp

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

;;;; Each numbered restriction violation. The results are right all the same.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite restrictions
  :parent kernel
  :documentation "Each numbered restriction violation. The results are right all the same.")

(deftest special-declaration-in-let
    (:suite restrictions
     :claim "a SPECIAL declaration in LET is violation 1")
  (expect-values '((1 2 3 4 5) 1)
                 (with-violation-number
                  '(let ((*print-length* 2) (x #Z(1 2 3 4 5)))
                     (declare (special *print-length*))
                     (collect x)))))

(deftest off-line-port-in-let
    (:suite restrictions
     :claim "an OFF-LINE-PORT declaration in LET is violation 1")
  (expect-values '((1 2 3 4 5) 1)
                 (with-violation-number
                  '(let ((*print-length* 2) (x #Z(1 2 3 4 5)))
                     (declare (off-line-port 2))
                     (collect x)))))

(deftest special-declaration-in-defun
    (:suite restrictions
     :claim "a SPECIAL declaration in an optimizable function is violation 1")
  (expect-values '((nil (1 2 3)) 1)
                 (with-violation-number
                  '(progn
                    (eval
                     '(defun zzt (x)
                        "doc"
                        (declare (optimizable-series-function 2)
                                 (special x))
                        (values (null x) (collect x))))
                    (multiple-value-list (zzt #Z(1 2 3)))))))

(deftest propagate-alterability-in-defun
    (:suite restrictions
     :claim "PROPAGATE-ALTERABILITY in an optimizable function is violation 1")
  (expect-values '((nil (1 2 3)) 1)
                 (with-violation-number
                  '(progn
                    (eval
                     '(defun zzt (x)
                        "doc"
                        (declare (optimizable-series-function 2)
                                 (propagate-alterability x y))
                        (values (null x) (collect x))))
                    (multiple-value-list (zzt #Z(1 2 3)))))))

(deftest optimizable-declaration-in-let
    (:suite restrictions
     :claim "OPTIMIZABLE-SERIES-FUNCTION in LET is violation 1")
  (expect-values '((1 2 3) 1)
                 (with-violation-number
                  '(let ((x #Z(1 2 3)))
                     (declare (optimizable-series-function))
                     (collect x)))))

(deftest map-fn-type-from-variable
    (:suite restrictions
     :claim "a VALUES type from a variable is violation 2")
  (expect-values '(((-1 -2 -3) (1 2 3)) 2)
                 (with-violation-number
                  '(let ((x '(values t t)))
                     (multiple-value-bind (a b)
                         (map-fn x #'(lambda (z) (values (- z) z)) #Z(1 2 3))
                       (list (collect a) (collect b)))))))

(deftest chunk-width-from-variable
    (:suite restrictions
     :claim "a width of CHUNK from a variable is violation 3")
  (expect-values '(((a c e) (b d f)) 3)
                 (with-violation-number
                  '(let ((x 2))
                     (multiple-value-bind (a b)
                         (chunk x 2 #Z(a b c d e f))
                       (list (collect a) (collect b)))))))

(deftest chunk-step-from-variable
    (:suite restrictions
     :claim "a step of CHUNK from a variable is violation 4")
  (expect-values '(((a c e) (b d f)) 4)
                 (with-violation-number
                  '(let ((x 2))
                     (multiple-value-bind (a b)
                         (chunk 2 x #Z(a b c d e f))
                       (list (collect a) (collect b)))))))

(deftest alter-series-from-unknown-function
    (:suite restrictions
     :claim "ALTER of a series from an unknown function is violation 5")
  (expect-values '((a b 3) 5)
                 (with-violation-number
                  '(let ((l (list 1 2 3)))
                     (alter (phys-scan-list l) #Z(a b))
                     l))))

(deftest flet-around-series
    (:suite restrictions
     :claim "FLET around a series expression is violation 6")
  (expect-values '(1 6)
                 (with-violation-number
                  '(let ((x #Z(1)))
                     (flet ((a (b)
                              (car b)))
                       (a (collect x)))))))

(deftest values-of-two-series
    (:suite restrictions
     :claim "VALUES of two series in an unknown context is violation 7")
  (expect-values '(((1 2 3) (4 5)) 7)
                 (with-violation-number
                  '(multiple-value-bind (x y)
                       (values #Z(1 2 3) #Z(4 5))
                     (list (collect x) (collect y))))))

(deftest series-as-function-argument
    (:suite restrictions
     :claim "a series given to NOT is violation 10")
  (expect-values '(nil 10)
                 (with-violation-number
                  '(not
                    (let ((x #Z(1 2)))
                      (#M1+ x))))))

(deftest series-stored-in-variable
    (:suite restrictions
     :claim "a series stored in a free variable is violation 11")
  (expect-values '(3 11)
                 (with-violation-number
                  '(let ((x (scan '(1 2))))
                     (setq xx x)
                     (collect-sum x)))))

(deftest series-variable-set-in-mapped-function
    (:suite restrictions
     :claim "a series variable set in a mapped function is violation 12")
  (expect-values '(((2 3) 3 (3 4) (1 2)) 12)
                 (with-violation-number
                  '(let* ((a 3) (z (scan '(1 2))) (b (collect z)))
                     (list (collect (#M(lambda (y) (setq z (#M1+ z)) (1+ y)) z)) a (collect z)
                           b)))))

(deftest series-tested-by-null
    (:suite restrictions
     :claim "a series given to NULL is violation 13")
  (expect-values '(20 13)
                 (with-violation-number
                  '(let ((x #Z(1 2 3)))
                     (if (null x)
                         10
                         20)))))

(deftest argument-used-both-ways
    (:suite restrictions
     :claim "an argument used as a series and as an ordinary value is violation 14")
  (expect-values '((nil (1 2 3)) 14)
                 (with-violation-number
                  '(progn
                    (eval
                     '(defun zzt (x)
                        (declare (optimizable-series-function 2))
                        (values (null x) (collect x))))
                    (multiple-value-list (zzt #Z(1 2 3)))))))

(deftest when-setq-to-series
    (:suite restrictions
     :claim "a conditional SETQ to a series is violation 20")
  (expect-values '(((9 8) (1 2) (1 2)) 20)
                 (with-violation-number
                  '(let* ((a nil) (z (scan '(1 2))) (b (collect z)))
                     (when (not a) (setq a #Z(9 8)))
                     (list (collect a) (collect z) b)))))

(deftest if-returns-series
    (:suite restrictions
     :claim "a series in one branch of IF is violation 20")
  (expect-values '((3 (1 2)) 20)
                 (with-violation-number
                  '(let ((x #Z(1 2)))
                     (list
                      (if t
                          3
                          (scan-range :upto 3))
                      (collect x))))))

(deftest if-returns-outer-series
    (:suite restrictions
     :claim "a series from outside in a branch of IF is violation 20")
  (expect-values '(5 20)
                 (with-violation-number
                  '(let ((x #Z(1 2)))
                     (if t
                         (collect-sum #Z(2 3))
                         x)))))

(deftest collected-value-in-mapped-function
    (:suite restrictions
     :claim "a collection used in a map over the same series is violation 21")
  (expect-values '(((1 1 2) (2 1 2)) 21)
                 (with-violation-number
                  '(let* ((e #Z(1 2)) (w (collect e)))
                     (collect (#M(lambda (x) (cons x w)) e))))))

(deftest collected-value-in-mapped-function-of-lists
    (:suite restrictions
     :claim "the same with elements that are lists is violation 21")
  (expect-values '(((1 (1) (2)) (2 (1) (2))) 21)
                 (with-violation-number
                  '(let* ((e #Z((1) (2))) (w (collect e)))
                     (collect (#M(lambda (x) (cons (car x) w)) e))))))

(deftest two-collected-values-in-mapped-functions
    (:suite restrictions
     :claim "two collections used in maps over the same series are violation 21")
  (expect-values '((((1 3) (2 3)) ((1 1 2) (2 1 2))) 21)
                 (with-violation-number
                  '(let* ((e #Z(1 2)) (w (collect e)) (x (collect-sum e)))
                     (list (collect (#M(lambda (z) (list z x)) e))
                           (collect (#M(lambda (z) (list* z w)) e)))))))

(deftest split-part-beside-whole
    (:suite restrictions
     :claim "a part of a split mapped with the whole is violation 22")
  (expect-values '(((1 1) (-2 3)) 22)
                 (with-violation-number
                  '(let* ((e #Z(1 -2 3)) (w (split-if e #'plusp)))
                     (collect (#Mlist e w))))))

(deftest split-part-beside-whole-twice
    (:suite restrictions
     :claim "a part of a split mapped with the whole twice is violation 22")
  (expect-values '(((1 1 1) (-2 -2 3)) 22)
                 (with-violation-number
                  '(let* ((e #Z(1 -2 3)) (w (split-if e #'plusp)))
                     (collect (#Mlist e e w))))))

(deftest two-split-parts-together
    (:suite restrictions
     :claim "two parts of a split mapped together are violation 22")
  (expect-values '(((1 -2) (3 -4)) 22)
                 (with-violation-number
                  '(let* ((e #Z(1 -2 -4 3)))
                     (multiple-value-bind (w x) (split-if e #'plusp) (collect (#Mlist w x)))))))

(deftest chosen-beside-whole
    (:suite restrictions
     :claim "chosen elements mapped with the whole are violation 23")
  (expect-values '(((1 1) (-2 3)) 23)
                 (with-violation-number
                  '(let* ((e #Z(1 -2 -4 3)) (w (choose-if #'plusp e)))
                     (collect (#Mlist e w))))))

(deftest chosen-beside-whole-twice
    (:suite restrictions
     :claim "chosen elements mapped with the whole twice are violation 23")
  (expect-values '(((1 1 1) (-2 -2 3)) 23)
                 (with-violation-number
                  '(let* ((e #Z(1 -2 -4 3)) (w (choose-if #'plusp e)))
                     (collect (#Mlist e e w))))))

(deftest catenate-with-itself
    (:suite restrictions
     :claim "a series joined with itself is violation 23")
  (expect-values '((1 2 1 2) 23)
                 (with-violation-number
                  '(let* ((e #Z(1 2)))
                     (collect (catenate e e))))))

(deftest catenate-with-itself-beside-whole
    (:suite restrictions
     :claim "a series joined with itself and mapped with the whole is violation 23")
  (expect-values '(((1 1) (2 2)) 23)
                 (with-violation-number
                  '(let* ((e #Z(1 2)))
                     (collect (#Mlist e (catenate e e)))))))

(deftest catenate-choices-beside-whole
    (:suite restrictions
     :claim "joined choices mapped with the whole are violation 23")
  (expect-values '(((1 1) (-2 4) (-3 -2) (4 -3)) 23)
                 (with-violation-number
                  '(let* ((e #Z(1 -2 -3 4)))
                     (collect
                      (#Mlist e (catenate (choose-if #'plusp e) (choose-if #'minusp e))))))))

(deftest catenate-split-parts-beside-whole
    (:suite restrictions
     :claim "joined parts of a split mapped with the whole are violation 23")
  (expect-values '(((1 1) (-2 4) (-3 -2) (4 -3)) 23)
                 (with-violation-number
                  '(let* ((e #Z(1 -2 -3 4)))
                     (multiple-value-bind (w x)
                         (split-if e #'plusp)
                       (collect (#Mlist e (catenate w x))))))))

(deftest generator-and-sum-together
    (:suite restrictions
     :claim "NEXT-IN without an action beside a collector is violation 24")
  (expect-values '((6 1) 24)
                 (with-violation-number
                  '(let ((x #Z(1 2 3)) (g (generator (scan '(1 2 3)))))
                     (list (collect-sum x) (next-in g))))))
