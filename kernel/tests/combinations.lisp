;;;; kernel/tests/combinations.lisp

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

;;;; Several uses of one series, side effects, and series of different lengths.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite combinations
  :parent kernel
  :documentation "Several uses of one series, side effects, and series of different lengths.")

(deftest two-choices-by-if-and-if
    (:suite combinations
     :claim "two sums over parts chosen with CHOOSE-IF from one series")
  (expect-values '((3 -3))
                 (both-ways
                  '(let ((x #Z(2 -1 0 1 -2)))
                     (list (collect-sum (choose-if #'plusp x))
                           (collect-sum (choose-if #'minusp x)))))))

(deftest two-choices-by-if-and-flags
    (:suite combinations
     :claim "two sums over parts chosen with CHOOSE-IF and with CHOOSE")
  (expect-values '((3 -3))
                 (both-ways
                  '(let ((x #Z(2 -1 0 1 -2)))
                     (list (collect-sum (choose-if #'plusp x))
                           (collect-sum (choose (#Mminusp x) x)))))))

(deftest split-sum-and-choice
    (:suite combinations
     :claim "a part of a split is summed whole and chosen from")
  (expect-values '((0 -3))
                 (both-ways
                  '(let ((x (split-if #Z(2 -1 a 0 b 1 -2) #'numberp)))
                     (list (collect-sum x) (collect-sum (choose-if #'minusp x)))))))

(deftest split-sum-and-chosen-bag
    (:suite combinations
     :claim "a part of a split is summed and collected into a bag")
  (expect-values '((0 (1 2)))
                 (both-ways
                  '(let ((x (split-if #Z(2 -1 a 0 b 1 -2) #'numberp)))
                     (list (collect-sum x) (collect 'bag (choose-if #'plusp x)))))))

(deftest split-sum-bag-and-chosen-sum
    (:suite combinations
     :claim "a part of a split has three uses, two of them the same choice")
  (expect-values '((0 (1 2) 3))
                 (both-ways
                  '(let ((x (split-if #Z(2 -1 a 0 b 1 -2) #'numberp)))
                     (list (collect-sum x) (collect 'bag (choose-if #'plusp x))
                           (collect-sum (choose-if #'plusp x)))))))

(deftest split-two-choices-by-if
    (:suite combinations
     :claim "a part of a split is chosen from twice with CHOOSE-IF")
  (expect-values '((3 -3))
                 (both-ways
                  '(let ((x (split-if #Z(2 -1 a 0 b 1 -2) #'numberp)))
                     (list (collect-sum (choose-if #'plusp x))
                           (collect-sum (choose-if #'minusp x)))))))

(deftest split-two-choices-by-if-and-flags
    (:suite combinations
     :claim "a part of a split is chosen from with CHOOSE-IF and with CHOOSE")
  (expect-values '((3 -3))
                 (both-ways
                  '(let ((x (split-if #Z(2 -1 a 0 b 1 -2) #'numberp)))
                     (list (collect-sum (choose-if #'plusp x))
                           (collect-sum (choose (#Mminusp x) x)))))))

(deftest split-same-choice-twice
    (:suite combinations
     :claim "one choice from a part of a split is made twice")
  (expect-values '((3 (1 2)))
                 (both-ways
                  '(let ((x (split-if #Z(2 -1 a 0 b 1 -2) #'numberp)))
                     (list (collect-sum (choose-if #'plusp x))
                           (collect 'bag (choose-if #'plusp x)))))))

(deftest split-same-choice-three-times
    (:suite combinations
     :claim "one choice from a part of a split is made three times")
  (expect-values '((3 (1 2) 3))
                 (both-ways
                  '(let ((x (split-if #Z(2 -1 a 0 b 1 -2) #'numberp)))
                     (list (collect-sum (choose-if #'plusp x))
                           (collect 'bag (choose-if #'plusp x))
                           (collect-sum (choose-if #'plusp x)))))))

(deftest until-if-alterable-in-let-star
    (:suite combinations
     :claim "ALTER works through UNTIL-IF when LET* binds each step")
  (expect-values '((-1 -2 3))
                 (both-ways
                  '(let ((v (list 1 -2 3)))
                     (let* ((e (scan v)) (x (until-if #'minusp e)))
                       (alter x (#M- x)))
                     v))))

(deftest mask-of-positions-of-series
    (:suite combinations
     :claim "MASK undoes POSITIONS")
  (expect-values '((t nil t nil nil))
                 (both-ways '(collect (subseries (mask (positions #Z(t nil t nil))) 0 5)))))

(deftest macrolet-around-series
    (:suite combinations
     :claim "a local macro can be used inside a series expression")
  (expect-values '(((1 2 3)))
                 (both-ways
                  '(let ((x '(1 2 3)))
                     (macrolet ((bab (z)
                                  `(list ,z)))
                       (collect (scan (bab x))))))))

(deftest let-body-sets-variable-first
    (:suite combinations
     :claim "an ordinary form in a LET body runs before the series is returned")
  (expect-values '(((1 3) 1))
                 (both-ways
                  '(let (xx)
                     (list
                      (collect
                       (let ((x (car '(1))) (y (scan '(1 2))))
                         (when x (setq xx x))
                         (#M+ y (scan-range :upto x))))
                      xx)))))

(deftest let-body-collects-first
    (:suite combinations
     :claim "a form in a LET body can collect a series of its own")
  (expect-values '(((1 3) (0 1)))
                 (both-ways
                  '(let (xx)
                     (list
                      (collect
                       (let ((x (car '(1))) (y (scan '(1 2))))
                         (when x (setq xx (collect (scan-range :upto x))))
                         (#M+ y (scan-range :upto x))))
                      xx)))))

(deftest let-body-collects-constant-range
    (:suite combinations
     :claim "a form in a LET body can collect a range that doesn't depend on it")
  (expect-values '(((1 3) (0 1 2)))
                 (both-ways
                  '(let (xx)
                     (list
                      (collect
                       (let ((x (car '(1))) (y (scan '(1 2))))
                         (when t (setq xx (collect (scan-range :upto 2))))
                         (#M+ y (scan-range :upto x))))
                      xx)))))

(deftest if-on-collected-value
    (:suite combinations
     :claim "IF can test a collected value")
  (expect-values '(1)
                 (both-ways
                  '(let ((x #Z(1 2)))
                     (if (collect-sum x)
                         1
                         2)))))

(deftest let-star-nil-first
    (:suite combinations
     :claim "LET* binds an ordinary variable before a series and its collection")
  (expect-values '((nil (1 2) (1 2)))
                 (both-ways
                  '(let* ((a nil) (z (scan '(1 2))) (b (collect z)))
                     (list a (collect z) b)))))

(deftest setq-inside-list
    (:suite combinations
     :claim "SETQ of an ordinary variable keeps its place among collectors")
  (expect-values '((nil 0 0 (1 2) (1 2)))
                 (both-ways
                  '(let* ((a nil) (z (scan '(1 2))) (b (collect z)))
                     (list a (setq a (length a)) a (collect z) b)))))

(deftest setq-to-constant-inside-list
    (:suite combinations
     :claim "SETQ to a constant keeps its place among collectors")
  (expect-values '((nil 3 3 (1 2) (1 2)))
                 (both-ways
                  '(let* ((a nil) (z (scan '(1 2))) (b (collect z)))
                     (list a (setq a 3) a (collect z) b)))))

(deftest multiple-value-setq-inside-list
    (:suite combinations
     :claim "MULTIPLE-VALUE-SETQ keeps its place among collectors")
  (expect-values '((nil 2 1 2 (1 2) (1 2)))
                 (both-ways
                  '(let ((zz nil))
                     (let* ((a nil) (z (scan '(1 2))) (b (collect z)))
                       (list a (multiple-value-setq (zz a) (truncate 5 2)) a zz (collect z) b))))))

(deftest setq-of-series-variable
    (:suite combinations
     :claim "SETQ can give a series variable a new series")
  (expect-values '((nil (2 3) (1 2)))
                 (both-ways
                  '(let* ((a nil) (z (scan '(1 2))) (b (collect z)))
                     (setq z (#M1+ z))
                     (list a (collect z) b)))))

(deftest setq-of-collected-variable
    (:suite combinations
     :claim "SETQ can change a variable that holds a collection")
  (expect-values '(((1 2) 4 nil (1 2) 4))
                 (both-ways
                  '(let* ((a nil) (z (scan '(1 2))) (b (collect z)))
                     (list b (setq b 4) a (collect z) b)))))

(deftest setq-ordinary-to-series
    (:suite combinations
     :claim "SETQ can give an ordinary variable a series")
  (expect-values '(((2 3) (1 2) (1 2)))
                 (both-ways
                  '(let* ((a nil) (z (scan '(1 2))) (b (collect z)))
                     (setq a (#M1+ z))
                     (list (collect a) (collect z) b)))))

(deftest setq-series-to-collected
    (:suite combinations
     :claim "SETQ can give a series variable an ordinary value")
  (expect-values '((nil 3 (1 2)))
                 (both-ways
                  '(let* ((a nil) (z (scan '(1 2))) (b (collect z)))
                     (setq z (collect-sum z))
                     (list a z b)))))

(deftest when-setq-before-list
    (:suite combinations
     :claim "a conditional SETQ before the collectors takes effect")
  (expect-values '((nil (1 2) (3)))
                 (both-ways
                  '(let* ((a nil) (z (scan '(1 2))) (b (collect z)))
                     (when (not a) (setq b '(3)))
                     (list a (collect z) b)))))

(deftest when-setq-inside-list
    (:suite combinations
     :claim "a conditional SETQ among the collectors keeps its place")
  (expect-values '((nil (1 2) (1 2) (3) (3)))
                 (both-ways
                  '(let* ((a nil) (z (scan '(1 2))) (b (collect z)))
                     (list a (collect z) b (when (not a) (setq b '(3))) b)))))

(deftest when-setq-after-collectors
    (:suite combinations
     :claim "a conditional SETQ after the collectors keeps its place")
  (expect-values '((2 (1 2) (1 2) 3 3))
                 (both-ways
                  '(let* ((a 2) (z (scan '(1 2))) (b (collect z)))
                     (list a (collect z) b (when a (setq a 3)) a)))))

(deftest setq-inside-mapped-function
    (:suite combinations
     :claim "a mapped function can set a variable outside it")
  (expect-values '((3 (5 7) 5 (1 2) (1 2)))
                 (both-ways
                  '(let* ((a 3) (z (scan '(1 2))) (b (collect z)))
                     (list a (collect (#M(lambda (y) (setq a (1+ a)) (+ a y)) z)) a (collect z)
                           b)))))

(deftest setq-of-series-variable-in-mapped-function
    (:suite combinations
     :claim "a mapped function can set a variable that held a series")
  (expect-values '(((1 2) (2 3) 3 -3 (1 2)))
                 (both-ways
                  '(let* ((a 3) (z (scan '(1 2))) (b (collect z)))
                     (list (collect z) (collect (#M(lambda (y) (setq z -3) (1+ y)) z)) a z b)))))

(deftest scan-fn-with-side-effects
    (:suite combinations
     :claim "SCAN-FN calls its functions in the documented order")
  (expect-values '((0 ((1 2 3) (2 3) (3)) ((1 2 3) 1 (2 3) 2 (3) 3 nil nil)))
                 (both-ways
                  '(let* ((z 0))
                     (list z
                           (collect
                            (scan-fn t #'(lambda () (car (setq z (list '(1 2 3)))))
                                     #'(lambda (l) (car (push (cdr l) z)))
                                     #'(lambda (l) (push (car l) z) (null l))))
                           (reverse z))))))

(deftest collect-before-other-side-effects
    (:suite combinations
     :claim "a sum comes before the side effects that follow it")
  (expect-values '((b a 6))
                 (both-ways
                  '(let ((z nil))
                     (let* ((x #Z(1 2 3)))
                       (setq z (cons (collect-sum x) z))
                       (setq z (cons 'a z))
                       (cons 'b z))))))

(deftest collect-between-side-effects
    (:suite combinations
     :claim "a sum keeps its place between side effects")
  (expect-values '((b 6 a))
                 (both-ways
                  '(let ((z nil))
                     (let* ((x #Z(1 2 3)))
                       (setq z (cons 'a z))
                       (setq z (cons (collect-sum x) z))
                       (cons 'b z))))))

(deftest side-effects-in-scanned-expressions
    (:suite combinations
     :claim "the arguments of two scanners are evaluated in order")
  (expect-values '((b 4 3 2 1))
                 (both-ways
                  '(let ((z nil))
                     (let* ((x (scan (progn (push 1 z) '(1 2))))
                            (y (scan (progn (push 2 z) '(1 3)))))
                       (setq z (cons (collect-sum x) z))
                       (setq z (cons (collect-sum y) z))
                       (cons 'b z))))))

(deftest print-series
    (:suite combinations
     :claim "a series prints with the reader syntax #Z")
  (expect-values '("#Z(1 2)")
                 (both-ways
                  '(let ((*print-length* nil) (*print-level* nil))
                     (with-output-to-string (s) (prin1 #Z(1 2) s))))))

(deftest print-series-print-length
    (:suite combinations
     :claim "printing a series respects *PRINT-LENGTH*")
  (expect-values '("#Z(1 ...)")
                 (both-ways
                  '(let ((*print-length* 1) (*print-level* 3))
                     (with-output-to-string (s) (prin1 #Z(1 2) s))))))

(deftest collected-into-its-input
    (:suite combinations
     :claim "a variable can be read by a series and then set to its collection")
  (expect-values '((5 6 7))
                 (both-ways
                  '(let ((x #Z(1 2 3)) (y 4))
                     (setq y (collect (#M+ (series y) x)))))))

(deftest series-variable-set-to-split
    (:suite combinations
     :claim "a series variable can be set to a part of a split of itself")
  (expect-values '((6 8))
                 (both-ways
                  '(collect
                    (let ((x #Z(1 2 3 4)) (y (series 4)))
                      (setq y (split-if (#M+ y x) #'evenp)))))))

(deftest defun-sets-its-argument
    (:suite combinations
     :claim "an optimizable function can change its argument first")
  (expect-values '(((3 a b) (a b)))
                 (both-ways-after
                  '(defun pip1 (x)
                     (declare (optimizable-series-function)
                              (off-line-port 0))
                     (push 3 x)
                     (values (scan x) (scan (cdr x))))
                  '(multiple-value-bind (a b) (pip1 '(a b)) (list (collect a) (collect b))))))

(deftest first-and-sum
    (:suite combinations
     :claim "one series can end early for one collector and not for the other")
  (expect-values '((1 6))
                 (both-ways
                  '(let ((x #Z(1 2 3)))
                     (list (collect-first x) (collect-sum x))))))

(deftest and-and-list
    (:suite combinations
     :claim "COLLECT-AND can end early beside COLLECT")
  (expect-values '((nil (foo nil bar)))
                 (both-ways
                  '(let ((x #Z(foo nil bar)))
                     (list (collect-and x) (collect x))))))

(deftest first-beside-iterate
    (:suite combinations
     :claim "ITERATE sees every element although COLLECT-FIRST ends early")
  (expect-values '((1 6))
                 (both-ways
                  '(let ((z 0))
                     (list
                      (let ((x #Z(1 2 3)))
                        (iterate ((v x))
                          (setq z (+ z v)))
                        (collect-first x))
                      z)))))

(deftest first-beside-unused-mapping
    (:suite combinations
     :claim "a MAPPING whose result isn't used does nothing")
  (expect-values '((1 0))
                 (both-ways
                  '(let ((z 0))
                     (list
                      (let ((x #Z(1 2 3)))
                        (mapping ((v x))
                          (setq z (+ z v)))
                        (collect-first x))
                      z)))))

(deftest alter-inside-inner-let
    (:suite combinations
     :claim "ALTER in an inner LET works on a series bound outside")
  (expect-values '(((a b c d) (a b c d) (1 2 c d)))
                 (both-ways
                  '(multiple-value-list
                    (let* ((x (list 'a 'b 'c 'd)) (e (scan x)))
                      (values (collect e)
                              (let ()
                                (alter e (scan '(1 2)))
                                (collect e))
                              x))))))

(deftest sums-of-different-lengths
    (:suite combinations
     :claim "a longer series goes on after a shorter one has ended")
  (expect-values '((21 22))
                 (both-ways
                  '(let ((x #Z(1 2 3)) (y #Z(4 5 6 7)))
                     (list (collect-sum (#M+ x y)) (collect-sum y))))))

(deftest sums-of-different-lengths-three-uses
    (:suite combinations
     :claim "the longer series can have two more collectors")
  (expect-values '((21 22 22))
                 (both-ways
                  '(let ((x #Z(1 2 3)) (y #Z(4 5 6 7)))
                     (list (collect-sum (#M+ x y)) (collect-sum y) (collect-sum y))))))

(deftest split-beside-short-series
    (:suite combinations
     :claim "one part of a split ends with a short series and the other goes on")
  (expect-values '((((1) (3)) ((-2 a))))
                 (both-ways
                  '(let* ((e #Z(1 -2 -4 3)) (f #Z(a)))
                     (multiple-value-bind (w x)
                         (split-if e #'plusp)
                       (list (collect (#Mlist w)) (collect (#Mlist x f))))))))

(deftest subseries-beside-whole
    (:suite combinations
     :claim "a part of a series and the whole can be collected together")
  (expect-values '(((1 -2 -4 3 5 6) (-2 -4)))
                 (both-ways
                  '(let ((e #Z(1 -2 -4 3 5 6)))
                     (list (collect e) (collect (subseries e 1 3)))))))

(deftest subseries-with-short-series
    (:suite combinations
     :claim "a part of a series ends with a short one while the whole goes on")
  (expect-values '(((1 -2 -4 3 5 6) ((-2 a))))
                 (both-ways
                  '(let ((e #Z(1 -2 -4 3 5 6)))
                     (list (collect e) (collect (#Mlist (subseries e 1 3) #Z(a))))))))

(deftest split-parts-with-whole
    (:suite combinations
     :claim "the parts of a split pair with other series of other lengths")
  (expect-values '((((1 1) (-2 3)) ((1 -2) (3 -4))))
                 (both-ways
                  '(let* ((e1 #Z(1 -2 -4 3))
                          (e2 #Z(1 -2 -4 3))
                          (e3 #Z(1 -2 -4 3))
                          (w1 (split-if e2 #'plusp)))
                     (multiple-value-bind (x1 x2)
                         (split-if e3 #'plusp)
                       (declare (ignore x1))
                       (list (collect (#Mlist e1 w1)) (collect (#Mlist w1 x2))))))))

(deftest defun-off-line-argument
    (:suite combinations
     :claim "an optimizable function can declare its argument off-line")
  (expect-values '(6)
                 (both-ways-after
                  '(defun bar1 (numbers)
                     (declare (optimizable-series-function)
                              (off-line-port numbers))
                     (scan (collect numbers)))
                  '(collect-sum (bar1 (scan-range :upto 3))))))

(deftest defun-two-off-line-arguments
    (:suite combinations
     :claim "two off-line arguments end independently")
  (expect-values '((6 0))
                 (both-ways-after
                  '(defun bar2 (numbers others)
                     (declare (optimizable-series-function)
                              (type (series integer) numbers)
                              (off-line-port numbers others))
                     (list (collect-sum numbers) (collect-sum others)))
                  '(bar2 (scan-range :upto 3) (scan-range :upto -1)))))

(deftest defun-iterate-off-line
    (:suite combinations
     :claim "an off-line argument can be iterated over before another is summed")
  (expect-values '((0 3))
                 (both-ways-after
                  '(defun bar3 (numbers others)
                     (declare (type series numbers others)
                              (optimizable-series-function)
                              (off-line-port numbers others))
                     (iterate ((n numbers))
                       (setq *x* n))
                     (collect-sum others))
                  '(list (bar3 (scan-range :upto 3) (scan-range :upto 0)) *x*))))

(deftest defun-two-values-off-line
    (:suite combinations
     :claim "two values come from two off-line arguments")
  (expect-values '((6 0))
                 (both-ways-after
                  '(defun bar4 (numbers others)
                     (declare (optimizable-series-function 2)
                              (type (series nil) y others)
                              (off-line-port numbers others))
                     (values (collect-sum numbers) (collect-sum others)))
                  '(multiple-value-list (bar4 (scan-range :upto 3) (scan-range :upto -1))))))

(deftest defun-floor-two-values
    (:suite combinations
     :claim "an optimizable function returns both values of FLOOR")
  (expect-values '((1 2))
                 (both-ways-after
                  '(defun bar5 (numbers)
                     (declare (optimizable-series-function 2)
                              (type (series t) numbers))
                     (floor (collect-sum numbers) 4))
                  '(multiple-value-list (bar5 (scan-range :upto 3))))))
