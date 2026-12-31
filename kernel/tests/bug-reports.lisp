;;;; kernel/tests/bug-reports.lisp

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

;;;; Faults that were reported and fixed, and extensions.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite bug-reports
  :parent kernel
  :documentation "Faults that were reported and fixed, and extensions.")

(deftest variable-set-after-limit-is-read
    (:suite bug-reports
     :claim "a limit is read once, before a mapped form changes its variable")
  (expect-values '((3 4))
                 (both-ways
                  '(let ((x 3))
                     (list
                      (collect-last
                       (mapping ((i (scan-range :upto x)))
                         (setq x 4)
                         i))
                      x)))))

(deftest variable-named-like-function
    (:suite bug-reports
     :claim "a series variable can have the name of the predicate")
  (expect-values '((1 3))
                 (both-ways
                  '(let ((oddp #Z(1 2 3)))
                     (collect (choose-if #'oddp oddp))))))

(deftest choose-if-lambda-with-let
    (:suite bug-reports
     :claim "the predicate of CHOOSE-IF can have a LET")
  (expect-values '((1 3))
                 (both-ways
                  '(collect
                    (choose-if
                     #'(lambda (x)
                         (let ((y (1+ x)))
                           (evenp y)))
                     #Z(1 2 3))))))

(deftest fringe-lambda-with-let
    (:suite bug-reports
     :claim "the leaf test of a tree scanner can have a LET")
  (expect-values '((1 1 2 (2 3)))
                 (both-ways
                  '(collect
                    (scan-lists-of-lists-fringe '(1 (1 2) (2 3))
                                                #'(lambda (x)
                                                    (let ((y (car x)))
                                                      (evenp y))))))))

(deftest limit-from-lambda-with-let
    (:suite bug-reports
     :claim "a limit can come from a lambda form with a LET")
  (expect-values '((0 1 2 3 4))
                 (both-ways
                  '(collect
                    (scan-range :upto
                                ((lambda (x)
                                   (let ((y (1+ x)))
                                     (* 2 y)))
                                 1))))))

(deftest sum-and-sum-of-catenated
    (:suite bug-reports
     :claim "a series is summed alone and joined with another")
  (expect-values '((6 15))
                 (both-ways
                  '(let ((x #Z(1 2 3)))
                     (list (collect-sum x) (collect-sum (catenate x #Z(4 5))))))))

(deftest two-parts-of-endless-series
    (:suite bug-reports
     :claim "two parts of one endless series have different lengths")
  (expect-values '((3 10))
                 (both-ways
                  '(let ((x (scan-range)))
                     (list (collect-sum (subseries x 0 3)) (collect-sum (subseries x 0 5)))))))

(deftest split-part-ends-early-first
    (:suite bug-reports
     :claim "one part of a split ends early before the other is summed")
  (expect-values '((4 -12))
                 (both-ways
                  '(multiple-value-bind (x+ x-)
                       (split-if #Z(1 -2 3 -4 5 -6) #'plusp)
                     (list (collect-sum (subseries x+ 0 2)) (collect-sum x-))))))

(deftest split-part-ends-early-second
    (:suite bug-reports
     :claim "one part of a split ends early after the other is summed")
  (expect-values '((-12 4))
                 (both-ways
                  '(multiple-value-bind (x+ x-)
                       (split-if #Z(1 -2 3 -4 5 -6) #'plusp)
                     (list (collect-sum x-) (collect-sum (subseries x+ 0 2)))))))

(deftest split-first-of-second-part
    (:suite bug-reports
     :claim "the first element of one part and the sum of the other")
  (expect-values '((9 -2))
                 (both-ways
                  '(multiple-value-bind (x+ x-)
                       (split-if #Z(1 -2 3 -4 5 -6) #'plusp)
                     (list (collect-sum x+) (collect-first x-))))))

(deftest defun-lambda-with-free-variable
    (:suite bug-reports
     :claim "a lambda form in a lambda sees the argument of the function")
  (expect-values '((10 8 6 4 2))
                 (both-ways-after
                  '(defun zzz1 (x)
                     (declare (optimizable-series-function))
                     (scan-fn t #'(lambda () 10)
                              #'(lambda (z) (funcall #'(lambda (z) (- z x)) z)) #'zerop))
                  '(collect (zzz1 2)))))

(deftest make-series-from-variable
    (:suite bug-reports
     :claim "MAKE-SERIES takes a variable")
  (expect-values '((3))
                 (both-ways
                  '(let* ((x 3) (e (make-series x)))
                     (collect e)))))

(deftest funcall-of-computed-function
    (:suite bug-reports
     :claim "FUNCALL of a computed function works")
  (expect-values '(1)
                 (both-ways
                  '(let ((a #'car))
                     (funcall (or a a) '(1 2))))))

(deftest variable-named-mask
    (:suite bug-reports
     :claim "a variable can have the name of a series function")
  (expect-values '((a b c))
                 (both-ways
                  '(let ((mask
                          (mapping ((a (scan '(a b c))))
                            a)))
                     (collect mask)))))

(deftest until-if-variable-named-end
    (:suite bug-reports
     :claim "UNTIL-IF works with a variable named END")
  (expect-values '((1 2))
                 (both-ways
                  '(let ((end 3) (data #Z(1 2 3 4)))
                     (collect (until-if #'(lambda (obj) (eql obj end)) data))))))

(deftest choose-if-variable-named-end
    (:suite bug-reports
     :claim "CHOOSE-IF works with a variable named END")
  (expect-values '((3))
                 (both-ways
                  '(let ((end 3) (data #Z(1 2 3 4)))
                     (collect (choose-if #'(lambda (obj) (eql obj end)) data))))))

(deftest split-if-variable-named-end
    (:suite bug-reports
     :claim "SPLIT-IF works with a variable named END")
  (expect-values '((3))
                 (both-ways
                  '(let ((end 3) (data #Z(1 2 3 4)))
                     (collect (split-if data #'(lambda (obj) (eql obj end))))))))

(deftest limit-from-user-function
    (:suite bug-reports
     :claim "a limit can come from a function of the user")
  (expect-values '((0 1 2 3 4))
                 (both-ways-after '(defun foo4 (number) (declare (integer number)) (1+ number))
                                  '(collect (scan-range :below (foo4 4))))))

(deftest mapping-of-do-with-odd-bindings
    (:suite bug-reports
     :claim "MAPPING can hold a DO with every kind of binding")
  (expect-values '((1 4))
                 (both-ways
                  '(collect
                    (mapping ((x #Z(1 2)))
                      (do ((i 1 (1+ i))
                           a
                           (b)
                           (c 0)
                           (r 0 (+ x r)))
                          ((> i x) r)
                        (setq b i
                              a i)
                        (if (> (+ a b c) 100)
                            (return nil))))))))

(deftest collect-as-string
    (:suite bug-reports
     :claim "COLLECT makes a STRING")
  (expect-values '("BAR") (both-ways '(collect 'string #Z(#\B #\A #\R)))))

(deftest collect-as-simple-string
    (:suite bug-reports
     :claim "COLLECT makes a SIMPLE-STRING")
  (expect-values '("BAR") (both-ways '(collect 'simple-string #Z(#\B #\A #\R)))))

(deftest collect-as-base-string
    (:suite bug-reports
     :claim "COLLECT makes a BASE-STRING")
  (expect-values '("BAR") (both-ways '(collect 'base-string #Z(#\B #\A #\R)))))

(deftest collect-as-simple-base-string
    (:suite bug-reports
     :claim "COLLECT makes a SIMPLE-BASE-STRING")
  (expect-values '("BAR") (both-ways '(collect 'simple-base-string #Z(#\B #\A #\R)))))

(deftest collect-as-bit-vector
    (:suite bug-reports
     :claim "COLLECT makes a BIT-VECTOR")
  (expect-values '(#*1011) (both-ways '(collect 'bit-vector #Z(1 0 1 1)))))

(deftest collect-as-simple-bit-vector
    (:suite bug-reports
     :claim "COLLECT makes a SIMPLE-BIT-VECTOR")
  (expect-values '(#*1011) (both-ways '(collect 'simple-bit-vector #Z(1 0 1 1)))))

(deftest series-in-function-with-files
    (:suite bug-reports
     :claim "a series works in a function that also uses LOOP and a file")
  (expect-values '((0 1 2))
                 (both-ways-after
                  '(defun dtest ()
                     (with-open-file (s test-file :direction :output :if-exists :supersede)
                       (format s "Hello, world!~%"))
                     (let* ((foo (scan 'list '(1 2 3)))
                            (max (collect-max foo))
                            (bar
                             (with-open-file (file test-file :direction :input)
                               (loop for line of-type (or null simple-string) = (read-line
                                                                                 file
                                                                                 nil)
                                     until (null line)))))
                       max))
                  '(collect (scan-range :below (dtest))))))

(deftest alter-structure-through-to-alter
    (:suite bug-reports
     :claim "ALTER can change every slot of a structure")
  (expect-values '((0 0 0))
                 (optimized
                  '(let ((vec (make-vec :x 1 :y 2 :z 3)))
                     (alter (scan-vec vec) (series 0))
                     (list (vec-x vec) (vec-y vec) (vec-z vec))))))

(deftest alter-third-of-three-arrays
    (:suite bug-reports
     :claim "ALTER can write one array from two others that are shorter")
  (expect-values '((1 4 9 16 25 36 49 64 0))
                 (both-ways
                  '(let* ((m1 (make-array 8 :element-type 'fixnum))
                          (m2 (make-array 8 :element-type 'fixnum))
                          (m3 (make-array 9 :element-type 'fixnum)))
                     (loop :for j :of-type fixnum :from 0 :below 8
                           :do (setf (aref m1 j) (+ 1 j))
                           :do (setf (aref m2 j) (+ 1 j))
                           :do (setf (aref m3 j) 0))
                     (setf (aref m3 8) 0)
                     (multiple-value-bind (s1 s2 s3)
                         (scan-multiple '(simple-array fixnum) m1 m2 m3)
                       (alter s3 (map-fn 'fixnum #'* s1 s2)))
                     (coerce m3 'list)))))

(deftest print-endless-series
    (:suite bug-reports
     :claim "printing an endless series stops at *PRINT-LENGTH*")
  (expect-values '("#Z(T NIL T NIL T NIL T NIL T NIL T NIL T NIL T NIL T NIL T NIL ...) ")
                 (both-ways
                  '(let ((*print-length* 20) (*print-case* :upcase))
                     (subseq (with-output-to-string (s) (print (series t nil) s)) 1)))))

(deftest print-endless-positions
    (:suite bug-reports
     :claim "printing endless positions stops at *PRINT-LENGTH*")
  (expect-values '("#Z(0 2 4 6 8 10 12 14 16 18 20 22 24 26 28 30 32 34 36 38 ...) ")
                 (both-ways
                  '(let ((*print-length* 20))
                     (subseq (with-output-to-string (s) (print (positions (series t nil)) s))
                             1)))))

(deftest scan-vector-with-fill-pointer
    (:suite bug-reports
     :claim "SCAN of a vector respects its fill pointer")
  (expect-values '((0 10))
                 (both-ways
                  '(let* ((v1 (make-array 10 :fill-pointer 0))
                          (v2 (make-array 10 :fill-pointer t)))
                     (list (collect-length (scan 'vector v1))
                           (collect-length (scan 'vector v2)))))))

(deftest collect-vector-in-order
    (:suite bug-reports
     :claim "COLLECT 'VECTOR keeps the order of the elements")
  (expect-values '((1 2 3)) (both-ways '(coerce (collect 'vector (scan '(1 2 3))) 'list))))

(deftest scan-constant-vector
    (:suite bug-reports
     :claim "SCAN works on a vector that is a constant")
  (expect-values '((1 2 3 4)) (both-ways '(collect 'list (scan 'vector +constant+)))))

(deftest collect-of-scanned-literal-expands-to-list
    (:suite bug-reports
     :claim "COLLECT of a scanned literal list expands to the list")
  (expect-values '('(1 2 3)) (optimized '(values (macroexpand '(collect (scan '(1 2 3))))))))

(deftest map-fn-of-structure-type
    (:suite bug-reports
     :claim "MAP-FN takes the name of a structure class as its type")
  (expect-values (list *str*)
                 (both-ways
                  '(elt (collect 'vector (map-fn 'test-struct #'identity (scan (list *str*))))
                        0))))
