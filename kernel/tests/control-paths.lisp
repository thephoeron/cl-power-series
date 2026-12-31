;;;; kernel/tests/control-paths.lisp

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

;;;; Paths through the code that the other tests don't take.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite control-paths
  :parent kernel
  :documentation "Paths through the code that the other tests don't take.")

(deftest literal-is-of-type-series
    (:suite control-paths
     :claim "a literal series is of the type SERIES")
  (expect-values '(t) (unoptimized '(typep #Z(1 2 3) 'series))))

(deftest cotruncated-is-of-type-series
    (:suite control-paths
     :claim "a series from COTRUNCATE is of the type SERIES")
  (expect-values '(t) (unoptimized '(typep (cotruncate #Z(1 2 3) #Z(1 2)) 'series))))

(deftest funcall-of-named-scanner
    (:suite control-paths
     :claim "a scanner can be called through FUNCALL")
  (expect-values '((1 2)) (both-ways '(collect (funcall #'scan '(1 2))))))

(deftest funcall-of-named-collector
    (:suite control-paths
     :claim "a collector can be called through FUNCALL")
  (expect-values '((1 2)) (optimized '(funcall #'collect #Z(1 2)))))

(deftest funcall-optional-parameter
    (:suite control-paths
     :claim "FUNCALL of a lambda expression with an optional parameter works")
  (expect-values '((1 2)) (both-ways '(funcall #'(lambda (x &optional (y 2)) (list x y)) 1))))

(deftest one-value-bound-to-two
    (:suite control-paths
     :claim "a second variable for a collector with one value is NIL")
  (expect-values '(((1 2 3) nil))
                 (both-ways
                  '(let ((x #Z(1 2 3)))
                     (multiple-value-bind (a b) (collect x) (list a b))))))

(deftest collect-and-catenate
    (:suite control-paths
     :claim "a series is collected and joined with another")
  (expect-values '(((a b c) (a b c 1 2)))
                 (both-ways
                  '(let ((x #Z(a b c)))
                     (list (collect x) (collect (catenate x #Z(1 2))))))))

(deftest catenate-producing
    (:suite control-paths
     :claim "CATENATE takes a series from PRODUCING")
  (expect-values '((((1) (2) (3) 1 2) 3))
                 (both-ways
                  '(let ((xx nil))
                     (list
                      (collect
                       (catenate
                        (producing (a (b nil))
                            ((x #Z(1 2 3)))
                          (loop
                           (tagbody
                             (setq b (next-in x (terminate-producing)))
                             (setq xx b)
                             (next-out a (list b)))))
                        #Z(1 2)))
                      xx)))))

(deftest producing-ends-by-second-input
    (:suite control-paths
     :claim "PRODUCING goes on after one input has ended")
  (expect-values '(((1 2 3) (1 2 3 3)))
                 (both-ways
                  '(let ((x #Z(1 2 3)))
                     (list (collect x)
                           (collect
                            (producing (a)
                                ((xx x) (yy #Z(0 0 0 0 1)) (flag nil) xval yval)
                              (loop
                               (tagbody
                                 (setq yval (next-in yy (terminate-producing)))
                                 (if (plusp yval)
                                     (terminate-producing))
                                 (if flag
                                     (go j))
                                 (setq xval (next-in xx (go f)))
                                 (if (minusp xval)
                                     (terminate-producing))
                                 (go j)
                                f
                                 (setq flag t)
                                j
                                 (next-out a xval))))))))))

(deftest producing-ends-before-first-input
    (:suite control-paths
     :claim "PRODUCING can end before its first input does")
  (expect-values '(((1 2 3) (1 2)))
                 (both-ways
                  '(let ((x #Z(1 2 3)))
                     (list (collect x)
                           (collect
                            (producing (a)
                                ((xx x) (yy #Z(0 0 1)) (flag nil) xval yval)
                              (loop
                               (tagbody
                                 (setq yval (next-in yy (terminate-producing)))
                                 (if (plusp yval)
                                     (terminate-producing))
                                 (if flag
                                     (go j))
                                 (setq xval (next-in xx (go f)))
                                 (if (minusp xval)
                                     (terminate-producing))
                                 (go j)
                                f
                                 (setq flag t)
                                j
                                 (next-out a xval))))))))))

(deftest producing-ends-by-element
    (:suite control-paths
     :claim "PRODUCING can end at an element")
  (expect-values '(((1 2 -3) (1 2)))
                 (both-ways
                  '(let ((x #Z(1 2 -3)))
                     (list (collect x)
                           (collect
                            (producing (a)
                                ((xx x) (yy #Z(0 0 0 0 1)) (flag nil) xval yval)
                              (loop
                               (tagbody
                                 (setq yval (next-in yy (terminate-producing)))
                                 (if (plusp yval)
                                     (terminate-producing))
                                 (if flag
                                     (go j))
                                 (setq xval (next-in xx (go f)))
                                 (if (minusp xval)
                                     (terminate-producing))
                                 (go j)
                                f
                                 (setq flag t)
                                j
                                 (next-out a xval))))))))))

(deftest collect-two-and-catenate-both
    (:suite control-paths
     :claim "two series are collected and then joined")
  (expect-values '(((a b c) (0) (a b c 0 1 2)))
                 (both-ways
                  '(let ((x #Z(a b c)) (y #Z(0)))
                     (list (collect x) (collect y) (collect (catenate x y #Z(1 2))))))))

(deftest defun-catenate-off-line
    (:suite control-paths
     :claim "an optimizable function can join a series of its own with its argument")
  (expect-values '(((a b c) (a b c 1 2)))
                 (both-ways-after
                  '(defun comp5 (numbers)
                     (declare (optimizable-series-function)
                              (off-line-port numbers))
                     (let ((x #Z(a b c)))
                       (list (collect x) (collect (catenate x numbers)))))
                  '(comp5 #Z(1 2)))))

(deftest catenate-twice-from-one
    (:suite control-paths
     :claim "one series can be joined with two others")
  (expect-values '(((a b c -1 -2) (a b c 1 2)))
                 (both-ways
                  '(let ((x #Z(a b c)))
                     (list (collect (catenate x #Z(-1 -2))) (collect (catenate x #Z(1 2))))))))

(deftest defun-split-part-used-twice
    (:suite control-paths
     :claim "an optimizable function can use a part of a split in two ways")
  (expect-values '(((1 2) (2)))
                 (both-ways-after
                  '(defun comp6 (numbers)
                     (declare (optimizable-series-function))
                     (let ((numbers (split-if numbers #'plusp)))
                       (list (collect numbers) (collect (subseries numbers 1)))))
                  '(comp6 #Z(1 -1 2)))))

(deftest defun-split-part-with-argument
    (:suite control-paths
     :claim "an optimizable function can pair a part of a split with its argument")
  (expect-values '(((1 a) (2 b)))
                 (both-ways-after
                  '(defun comp7 (x)
                     (declare (optimizable-series-function))
                     (let ((numbers (split-if #Z(1 -1 2) #'plusp)))
                       (collect (#Mlist numbers x))))
                  '(comp7 #Z(a b c)))))

(deftest sum-beside-product-with-catenate
    (:suite control-paths
     :claim "a series is summed and multiplied with a joined one")
  (expect-values '((6 4))
                 (both-ways
                  '(let ((x #Z(1 2 3)) (y #Z(2)))
                     (list (collect-sum x) (collect-sum (#M* x (catenate y #Z(1)))))))))

(deftest mapping-of-do-star
    (:suite control-paths
     :claim "MAPPING can hold a DO* loop")
  (expect-values '((1 4))
                 (both-ways
                  '(collect
                    (mapping ((x #Z(1 2)))
                      (do* ((i 1 (1+ i))
                            (r 0 (+ x r)))
                           ((> i x) r)))))))

(deftest mapping-of-lambda-form
    (:suite control-paths
     :claim "MAPPING can hold a lambda form")
  (expect-values '(((2) (3)))
                 (both-ways
                  '(collect
                    (mapping ((x #Z(1 2)))
                      ((lambda (i) (list i)) (1+ x)))))))

(deftest mapping-multiple-value-setq
    (:suite control-paths
     :claim "MAPPING can hold a MULTIPLE-VALUE-SETQ")
  (expect-values '(((0 1) (1 0) (1 1)))
                 (both-ways
                  '(let (a b)
                     (collect
                      (mapping ((x #Z(1 2 3)))
                        (multiple-value-setq (a b) (floor x 2))
                        (list a b)))))))

(deftest multiple-value-setq-before-collect
    (:suite control-paths
     :claim "MULTIPLE-VALUE-SETQ works in a LET with a series")
  (expect-values '((1 0 (1 2 3)))
                 (both-ways
                  '(let (a b)
                     (let ((x #Z(1 2 3)))
                       (multiple-value-setq (a b) (floor 1 1))
                       (list a b (collect x)))))))

(deftest bind-two-values-of-collect-fn
    (:suite control-paths
     :claim "MULTIPLE-VALUE-BIND binds two values of a COLLECT-FN")
  (expect-values '(((7) (8)))
                 (both-ways
                  '(let ((x #Z(1 2 3)))
                     (multiple-value-bind (x y)
                         (collect-fn '(values t t) #'(lambda () (values 1 2))
                                     #'(lambda (x y z) (values (+ x z) (+ y z))) x)
                       (list (list x) (list y)))))))

(deftest defun-ordinary
    (:suite control-paths
     :claim "the package's DEFUN defines ordinary functions")
  (expect-values '(2) (both-ways-after '(defun zz () 2) '(zz))))

(deftest defun-ordinary-with-declaration
    (:suite control-paths
     :claim "the package's DEFUN keeps an IGNORE declaration")
  (expect-values '("foo") (both-ways-after '(defun zz1 (x) (declare (ignore x)) "foo") '(zz1 1))))
