;;;; kernel/tests/scanners.lisp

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

;;;; Literal series, and the functions that make series.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite scanners
  :parent kernel
  :documentation "Literal series, and the functions that make series.")

(deftest literal-of-symbols
    (:suite scanners
     :claim "#Z reads a literal series")
  (expect-values '((a b c)) (both-ways '(collect #Z(a b c)))))

(deftest literal-with-no-elements
    (:suite scanners
     :claim "#Z() is an empty series")
  (expect-values '(nil) (both-ways '(collect #Z()))))

(deftest constant-series
    (:suite scanners
     :claim "SERIES of one value repeats it without end")
  (expect-values '(((a0 a) (a0 b))) (both-ways '(collect (#Mlist (series 'a0) #Z(a b))))))

(deftest alternating-series
    (:suite scanners
     :claim "SERIES of two values takes them in turn")
  (expect-values '(((a0 a) (a1 b) (a0 c)))
                 (both-ways '(collect (#1Mlist (series 'a0 'a1) #Z(a b c))))))

(deftest make-series-of-two
    (:suite scanners
     :claim "MAKE-SERIES has exactly the elements it is given")
  (expect-values '((b c)) (both-ways '(collect (make-series 'b 'c)))))

(deftest make-series-of-one
    (:suite scanners
     :claim "MAKE-SERIES works with one element")
  (expect-values '((b)) (both-ways '(collect (make-series 'b)))))

(deftest scan-fn-over-tails
    (:suite scanners
     :claim "SCAN-FN steps until its test is true")
  (expect-values '((a b c))
                 (both-ways '(collect (#Mcar (scan-fn t #'(lambda () '(a b c)) #'cdr #'null))))))

(deftest scan-fn-one-value-type
    (:suite scanners
     :claim "SCAN-FN accepts a VALUES type with one value")
  (expect-values '((a b c))
                 (both-ways
                  '(collect (#Mcar (scan-fn '(values t) #'(lambda () '(a b c)) #'cdr #'null))))))

(deftest scan-fn-named-step
    (:suite scanners
     :claim "SCAN-FN accepts a symbol as the step function")
  (expect-values '((a b c))
                 (both-ways
                  '(collect
                    (#Mcar (scan-fn t #'(lambda () '(a b c)) 'cdr #'(lambda (x) (null x))))))))

(deftest scan-fn-without-test
    (:suite scanners
     :claim "SCAN-FN without a test goes on without end")
  (expect-values '(((a 1) (b 2) (c nil)))
                 (both-ways
                  '(collect
                    (#M(lambda (x y) (list x (car y))) #Z(a b c)
                     (scan-fn t #'(lambda () '(1 2)) #'cdr))))))

(deftest scan-fn-two-values
    (:suite scanners
     :claim "SCAN-FN can scan two series at once")
  (expect-values '(((a b c) ((a b c) (b c) (c))))
                 (both-ways
                  '(let* ((lst (list 'a 'b 'c)))
                     (multiple-value-bind (e l)
                         (scan-fn '(values t t) #'(lambda () (values (car lst) lst))
                                  #'(lambda (element parent)
                                      (declare (ignore element))
                                      (values (cadr parent) (cdr parent)))
                                  #'(lambda (element parent)
                                      (declare (ignore element))
                                      (null parent)))
                       (list (collect e) (collect l)))))))

(deftest scan-fn-encapsulated
    (:suite scanners
     :claim "SCAN-FN keeps a variable that ENCAPSULATED binds around the loop")
  (expect-values '((0 1 3 6 10))
                 (both-ways
                  '(collect
                    (encapsulated #'(lambda (b) `(common-lisp:let ((xx 0)) ,b))
                                  (scan-fn t #'(lambda () 0)
                                           #'(lambda (sum) (incf xx) (+ sum xx))
                                           #'(lambda (x) (> x 10))))))))

(deftest scan-fn-encapsulated-two-values
    (:suite scanners
     :claim "ENCAPSULATED works for a SCAN-FN with two values")
  (expect-values '(((0 1 3 6 10) (1 1 2 6 24)))
                 (both-ways
                  '(multiple-value-bind (a b)
                       (encapsulated #'(lambda (b) `(common-lisp:let ((xx 0)) ,b))
                                     (scan-fn '(values t t) #'(lambda () (values 0 1))
                                              #'(lambda (sum prod)
                                                  (incf xx)
                                                  (values (+ sum xx) (* prod xx)))
                                              #'(lambda (x y) (> (min x y) 10))))
                     (list (collect a) (collect b))))))

(deftest scan-fn-inclusive-over-tails
    (:suite scanners
     :claim "SCAN-FN-INCLUSIVE includes the element that ends it")
  (expect-values '((a b c nil))
                 (both-ways
                  '(collect (#Mcar (scan-fn-inclusive t #'(lambda () '(a b c)) #'cdr #'null))))))

(deftest scan-fn-inclusive-ends-at-once
    (:suite scanners
     :claim "SCAN-FN-INCLUSIVE has one element when the first one ends it")
  (expect-values '((nil))
                 (both-ways
                  '(collect (#Mcar (scan-fn-inclusive t #'(lambda () nil) #'cdr #'null))))))

(deftest scan-fn-inclusive-two-values
    (:suite scanners
     :claim "SCAN-FN-INCLUSIVE can scan two series at once")
  (expect-values '(((1 2 3 -4) ((1 2 3 -4 5) (2 3 -4 5) (3 -4 5) (-4 5))))
                 (both-ways
                  '(let* ((lst (list 1 2 3 -4 5)))
                     (multiple-value-bind (e l)
                         (scan-fn-inclusive '(values t t) #'(lambda () (values (car lst) lst))
                                            #'(lambda (element parent)
                                                (declare (ignore element))
                                                (values (cadr parent) (cdr parent)))
                                            #'(lambda (element parent)
                                                (declare (ignore parent))
                                                (minusp element)))
                       (list (collect e) (collect l)))))))

(deftest scan-fn-inclusive-encapsulated
    (:suite scanners
     :claim "ENCAPSULATED works for SCAN-FN-INCLUSIVE")
  (expect-values '((0 1 3 6 10 15))
                 (both-ways
                  '(collect
                    (encapsulated #'(lambda (b) `(common-lisp:let ((xx 0)) ,b))
                                  (scan-fn-inclusive t #'(lambda () 0)
                                                     #'(lambda (sum) (incf xx) (+ sum xx))
                                                     #'(lambda (x) (> x 10))))))))

(deftest scan-fn-inclusive-encapsulated-two-values
    (:suite scanners
     :claim "ENCAPSULATED works for a SCAN-FN-INCLUSIVE with two values")
  (expect-values '(((0 1 3 6 10 15) (1 1 2 6 24 120)))
                 (both-ways
                  '(multiple-value-bind (a b)
                       (encapsulated #'(lambda (b) `(common-lisp:let ((xx 0)) ,b))
                                     (scan-fn-inclusive '(values t t) #'(lambda () (values 0 1))
                                                        #'(lambda (sum prod)
                                                            (incf xx)
                                                            (values (+ sum xx) (* prod xx)))
                                                        #'(lambda (x y) (> (min x y) 10))))
                     (list (collect a) (collect b))))))

(deftest scan-empty-list
    (:suite scanners
     :claim "SCAN of the empty list has no elements")
  (expect-values '(nil) (both-ways '(collect (scan nil)))))

(deftest scan-list-alterable
    (:suite scanners
     :claim "ALTER of a scanned list changes the list and not the series")
  (expect-values '(((a b c) nil (a b c) (0 1 2)))
                 (both-ways
                  '(let* ((x (list 'a 'b 'c)) (e (scan 'list x)))
                     (list (collect e) (alter e (scan-range)) (collect e) x)))))

(deftest scan-empty-vector
    (:suite scanners
     :claim "SCAN of an empty vector has no elements")
  (expect-values '(nil) (both-ways '(collect (scan 'vector '#())))))

(deftest scan-vector-alterable
    (:suite scanners
     :claim "ALTER of a scanned vector changes the vector")
  (expect-values '(((#\F #\O #\O) nil "---"))
                 (both-ways
                  '(let* ((v (copy-seq "FOO")) (e (scan 'vector v)))
                     (list (collect e) (alter e (series #\-)) v)))))

(deftest scan-sequence-alterable-string
    (:suite scanners
     :claim "SCAN of the type SEQUENCE works on a string and can be altered")
  (expect-values '(((#\F #\O #\O) nil "---"))
                 (both-ways
                  '(let* ((v (copy-seq "FOO")) (e (scan 'sequence v)))
                     (list (collect e) (alter e (series #\-)) v)))))

(deftest scan-sequence-alterable-list
    (:suite scanners
     :claim "SCAN of the type SEQUENCE works on a list and can be altered")
  (expect-values '(((1 2 3) nil (0 0 0)))
                 (both-ways
                  '(let* ((v (copy-seq '(1 2 3))) (e (scan 'sequence v)))
                     (list (collect e) (alter e (series 0)) v)))))

(deftest scan-type-from-variable
    (:suite scanners
     :claim "SCAN accepts a type that is known only at run time")
  (expect-values '(((#\F #\O #\O) nil "---"))
                 (both-ways
                  '(let* ((type 'string) (v (copy-seq "FOO")) (e (scan type v)))
                     (list (collect e) (alter e (series #\-)) v)))))

(deftest scan-vector-with-stated-length
    (:suite scanners
     :claim "SCAN of a vector type with a length stops there")
  (expect-values '(((#\F #\O #\O) nil "---BAR"))
                 (both-ways
                  '(let* ((v (copy-seq "FOOBAR")) (e (scan '(simple-vector 3) v)))
                     (list (collect e) (alter e (series #\-)) v)))))

(deftest scan-multiple-lists
    (:suite scanners
     :claim "SCAN-MULTIPLE of one type ends with the first sequence")
  (expect-values '(((1 2 3) (3 4 5)))
                 (both-ways
                  '(multiple-value-bind (a b)
                       (scan-multiple 'list '(1 2 3) '(3 4 5 6))
                     (list (collect a) (collect b))))))

(deftest scan-multiple-mixed-types
    (:suite scanners
     :claim "SCAN-MULTIPLE accepts a type for each sequence, and the first sets the length")
  (expect-values '(((1 2 3) (3 4 nil)))
                 (both-ways
                  '(multiple-value-bind (a b)
                       (scan-multiple '(values vector list) '#(1 2 3) '(3 4))
                     (list (collect a) (collect b))))))

(deftest scan-multiple-computed-type
    (:suite scanners
     :claim "SCAN-MULTIPLE accepts a type that is computed")
  (expect-values '((1 2))
                 (both-ways
                  '(collect
                    (until-if #'null (scan-multiple (cadr '(values list)) '(1 2 nil 3)))))))

(deftest scan-multiple-alterable
    (:suite scanners
     :claim "ALTER of a series from SCAN-MULTIPLE changes the list")
  (expect-values '(((a b nil c) nil (0 1 2 3)))
                 (both-ways
                  '(let* ((x (list 'a 'b nil 'c)) (e (scan-multiple 'list x)))
                     (list (collect e) (alter e (scan-range)) x)))))

(deftest scan-multiple-alterable-until
    (:suite scanners
     :claim "ALTER through UNTIL-IF changes only the elements before the end")
  (expect-values '(((a b) nil (a b) (0 1 nil c)))
                 (both-ways
                  '(let* ((x (list 'a 'b nil 'c)) (e (until-if #'null (scan-multiple 'list x))))
                     (list (collect e) (alter e (scan-range)) (collect e) x)))))

(deftest scan-sublists-of-list
    (:suite scanners
     :claim "SCAN-SUBLISTS has every tail of a list")
  (expect-values '(((a b c) (b c) (c))) (both-ways '(collect (scan-sublists '(a b c))))))

(deftest scan-sublists-of-empty-list
    (:suite scanners
     :claim "SCAN-SUBLISTS of the empty list has no elements")
  (expect-values '(nil) (both-ways '(collect (scan-sublists nil)))))

(deftest scan-range-default
    (:suite scanners
     :claim "SCAN-RANGE counts up from 0 without end")
  (expect-values '(((0 a) (1 b) (2 c))) (both-ways '(collect (#Mlist (scan-range) #Z(a b c))))))

(deftest scan-range-from-by
    (:suite scanners
     :claim "SCAN-RANGE takes a start and a step")
  (expect-values '(((4 a) (7 b) (10 c)))
                 (both-ways '(collect (#Mlist (scan-range :from 4 :by 3) #Z(a b c))))))

(deftest scan-range-upto
    (:suite scanners
     :claim "SCAN-RANGE :UPTO includes the limit")
  (expect-values '((0 1 2 3)) (both-ways '(collect (scan-range :upto 3)))))

(deftest scan-range-below
    (:suite scanners
     :claim "SCAN-RANGE :BELOW leaves out the limit")
  (expect-values '((0 1 2)) (both-ways '(collect (scan-range :below 3)))))

(deftest scan-range-length
    (:suite scanners
     :claim "SCAN-RANGE :LENGTH counts the elements")
  (expect-values '((0 1 2)) (both-ways '(collect (scan-range :length 3)))))

(deftest scan-range-from-upto
    (:suite scanners
     :claim "SCAN-RANGE goes from a start up to a limit")
  (expect-values '((2 3)) (both-ways '(collect (scan-range :from 2 :upto 3)))))

(deftest scan-range-from-below
    (:suite scanners
     :claim "SCAN-RANGE goes from a start to below a limit")
  (expect-values '((2)) (both-ways '(collect (scan-range :from 2 :below 3)))))

(deftest scan-range-from-length
    (:suite scanners
     :claim "SCAN-RANGE has a stated length from a start")
  (expect-values '((2 3 4)) (both-ways '(collect (scan-range :from 2 :length 3)))))

(deftest scan-range-from-above-upto
    (:suite scanners
     :claim "SCAN-RANGE is empty when it starts above :UPTO")
  (expect-values '(nil) (both-ways '(collect (scan-range :from 4 :upto 3)))))

(deftest scan-range-from-above-below
    (:suite scanners
     :claim "SCAN-RANGE is empty when it starts above :BELOW")
  (expect-values '(nil) (both-ways '(collect (scan-range :from 4 :below 3)))))

(deftest scan-range-from-4-length
    (:suite scanners
     :claim "SCAN-RANGE :LENGTH doesn't depend on the start")
  (expect-values '((4 5 6)) (both-ways '(collect (scan-range :from 4 :length 3)))))

(deftest scan-range-upto-odd-by-2
    (:suite scanners
     :claim "SCAN-RANGE :UPTO stops before a limit that the step misses")
  (expect-values '((0 2)) (both-ways '(collect (scan-range :upto 3 :by 2)))))

(deftest scan-range-upto-even-by-2
    (:suite scanners
     :claim "SCAN-RANGE :UPTO includes a limit that the step meets")
  (expect-values '((0 2 4)) (both-ways '(collect (scan-range :upto 4 :by 2)))))

(deftest scan-range-below-odd-by-2
    (:suite scanners
     :claim "SCAN-RANGE :BELOW stops before a limit that the step misses")
  (expect-values '((0 2)) (both-ways '(collect (scan-range :below 3 :by 2)))))

(deftest scan-range-below-even-by-2
    (:suite scanners
     :claim "SCAN-RANGE :BELOW leaves out a limit that the step meets")
  (expect-values '((0 2)) (both-ways '(collect (scan-range :below 4 :by 2)))))

(deftest scan-range-length-by-2
    (:suite scanners
     :claim "SCAN-RANGE :LENGTH counts elements and not steps of 1")
  (expect-values '((0 2 4)) (both-ways '(collect (scan-range :length 3 :by 2)))))

(deftest scan-range-of-floats
    (:suite scanners
     :claim "SCAN-RANGE works with floats")
  (expect-values '((15 17 19))
                 (both-ways
                  '(collect
                    (#M(lambda (x) (round (* 10 x))) (scan-range :from 1.5 :by 0.2 :below 2.0))))))

(deftest scan-range-down-without-end
    (:suite scanners
     :claim "SCAN-RANGE goes down with a negative step")
  (expect-values '(((4 a) (1 b) (-2 c)))
                 (both-ways '(collect (#Mlist (scan-range :from 4 :by -3) #Z(a b c))))))

(deftest scan-range-downto
    (:suite scanners
     :claim "SCAN-RANGE :DOWNTO includes the limit")
  (expect-values '((0 -1 -2 -3)) (both-ways '(collect (scan-range :by -1 :downto -3)))))

(deftest scan-range-above
    (:suite scanners
     :claim "SCAN-RANGE :ABOVE leaves out the limit")
  (expect-values '((0 -1 -2)) (both-ways '(collect (scan-range :by -1 :above -3)))))

(deftest scan-range-down-length
    (:suite scanners
     :claim "SCAN-RANGE :LENGTH works with a negative step")
  (expect-values '((0 -1 -2)) (both-ways '(collect (scan-range :by -1 :length 3)))))

(deftest scan-range-from-downto
    (:suite scanners
     :claim "SCAN-RANGE goes from a start down to a limit")
  (expect-values '((4 3)) (both-ways '(collect (scan-range :from 4 :by -1 :downto 3)))))

(deftest scan-range-from-above
    (:suite scanners
     :claim "SCAN-RANGE goes from a start to above a limit")
  (expect-values '((4)) (both-ways '(collect (scan-range :from 4 :by -1 :above 3)))))

(deftest scan-range-from-down-length
    (:suite scanners
     :claim "SCAN-RANGE has a stated length down from a start")
  (expect-values '((4 3 2)) (both-ways '(collect (scan-range :from 4 :by -1 :length 3)))))

(deftest scan-range-downto-odd-by-minus-2
    (:suite scanners
     :claim "SCAN-RANGE :DOWNTO stops before a limit that the step misses")
  (expect-values '((0 -2)) (both-ways '(collect (scan-range :downto -3 :by -2)))))

(deftest scan-range-downto-even-by-minus-2
    (:suite scanners
     :claim "SCAN-RANGE :DOWNTO includes a limit that the step meets")
  (expect-values '((0 -2 -4)) (both-ways '(collect (scan-range :downto -4 :by -2)))))

(deftest scan-range-above-odd-by-minus-2
    (:suite scanners
     :claim "SCAN-RANGE :ABOVE stops before a limit that the step misses")
  (expect-values '((0 -2)) (both-ways '(collect (scan-range :above -3 :by -2)))))

(deftest scan-range-above-even-by-minus-2
    (:suite scanners
     :claim "SCAN-RANGE :ABOVE leaves out a limit that the step meets")
  (expect-values '((0 -2)) (both-ways '(collect (scan-range :above -4 :by -2)))))

(deftest scan-range-length-by-minus-2
    (:suite scanners
     :claim "SCAN-RANGE :LENGTH counts elements with a step of -2")
  (expect-values '((0 -2 -4)) (both-ways '(collect (scan-range :length 3 :by -2)))))

(deftest scan-lists-of-lists-whole-tree
    (:suite scanners
     :claim "SCAN-LISTS-OF-LISTS has every node of a tree, parents first")
  (expect-values '(((1 (2 3) 4) 1 (2 3) 2 3 4))
                 (both-ways '(collect (scan-lists-of-lists '(1 (2 3) 4))))))

(deftest scan-lists-of-lists-atoms-as-leaves
    (:suite scanners
     :claim "SCAN-LISTS-OF-LISTS with ATOM as its test is the default")
  (expect-values '(((1 (2 3) 4) 1 (2 3) 2 3 4))
                 (both-ways '(collect (scan-lists-of-lists '(1 (2 3) 4) #'atom)))))

(deftest scan-lists-of-lists-leaf-test
    (:suite scanners
     :claim "SCAN-LISTS-OF-LISTS doesn't enter what its test calls a leaf")
  (expect-values '(((1 (2 3) 4) 1 (2 3) 4))
                 (both-ways
                  '(collect
                    (scan-lists-of-lists '(1 (2 3) 4)
                                         #'(lambda (n) (not (and (consp n) (cddr n)))))))))

(deftest scan-lists-of-lists-of-nil
    (:suite scanners
     :claim "SCAN-LISTS-OF-LISTS of NIL has the one element NIL")
  (expect-values '((nil)) (both-ways '(collect (scan-lists-of-lists nil)))))

(deftest fringe-of-tree
    (:suite scanners
     :claim "SCAN-LISTS-OF-LISTS-FRINGE has the leaves only, and ignores dotted ends")
  (expect-values '((1 2 3 4 5 nil 6))
                 (both-ways
                  '(collect (scan-lists-of-lists-fringe '((1 2 ((3 . 4) 4) (5) nil (((6))))))))))

(deftest fringe-with-leaf-test
    (:suite scanners
     :claim "SCAN-LISTS-OF-LISTS-FRINGE takes a test for leaves")
  (expect-values '((1 2 3 4 (5) nil (((6)))))
                 (both-ways
                  '(collect
                    (scan-lists-of-lists-fringe '(1 2 ((3 . 4) 4) (5) nil (((6))))
                                                #'(lambda (n) (not (and (consp n) (cdr n)))))))))

(deftest fringe-with-partial-leaf-test
    (:suite scanners
     :claim "SCAN-LISTS-OF-LISTS-FRINGE applies its test below the top")
  (expect-values '(((2) nil))
                 (both-ways
                  '(collect
                    (scan-lists-of-lists-fringe '((2) (nil)) #'(lambda (e) (numberp (car e))))))))

(deftest fringe-of-nil
    (:suite scanners
     :claim "SCAN-LISTS-OF-LISTS-FRINGE of NIL has the one element NIL")
  (expect-values '((nil)) (both-ways '(collect (scan-lists-of-lists-fringe nil)))))

(deftest fringe-alter-chosen-leaves
    (:suite scanners
     :claim "ALTER of chosen leaves changes the tree")
  (expect-values '(((3) -4))
                 (both-ways
                  '(let ((tree (list (list 3) 4)))
                     (let ((leaf (choose-if #'evenp (scan-lists-of-lists-fringe tree))))
                       (alter leaf (#M- leaf)))
                     tree))))

(deftest fringe-alter-all-leaves
    (:suite scanners
     :claim "ALTER of all leaves changes the tree")
  (expect-values '(((a) (b) ((3) . e) (d)))
                 (both-ways
                  '(let ((z (list 'a 'b (cons 3 'e) 'd)))
                     (let* ((x (scan-lists-of-lists-fringe z)))
                       (alter x (#Mlist x)))
                     z))))

(deftest scan-alist-keys
    (:suite scanners
     :claim "SCAN-ALIST skips NIL and repeated keys")
  (expect-values '((1 2)) (both-ways '(collect (scan-alist '((1 . a) nil (2) (1 . c)))))))

(deftest scan-alist-empty
    (:suite scanners
     :claim "SCAN-ALIST of the empty list has no elements")
  (expect-values '(nil) (both-ways '(collect (scan-alist nil)))))

(deftest scan-alist-keys-and-values
    (:suite scanners
     :claim "SCAN-ALIST has the first value of each key")
  (expect-values '(((1 a) (2 nil)))
                 (both-ways
                  '(multiple-value-bind (key value)
                       (scan-alist '((1 . a) nil (2) (1 . c)))
                     (collect (#Mlist key value))))))

(deftest scan-alist-alterable
    (:suite scanners
     :claim "ALTER changes the keys and the values of an alist")
  (expect-values '((((a) 1) ((b) 2)))
                 (both-ways
                  '(let ((alist (list (cons 'a 1) (cons 'b 2))))
                     (multiple-value-bind (key val)
                         (scan-alist alist)
                       (alter key (#Mlist key))
                       (alter val (#Mlist val)))
                     alist))))

(deftest scan-plist-keys
    (:suite scanners
     :claim "SCAN-PLIST skips repeated indicators")
  (expect-values '((p1 p2 p3)) (both-ways '(collect (scan-plist '(p1 1 p2 2 p1 3 p3 4))))))

(deftest scan-plist-empty
    (:suite scanners
     :claim "SCAN-PLIST of the empty list has no elements")
  (expect-values '(nil) (both-ways '(collect (scan-plist nil)))))

(deftest scan-plist-keys-and-values
    (:suite scanners
     :claim "SCAN-PLIST has the first value of each indicator")
  (expect-values '(((p1 1) (p2 2)))
                 (both-ways
                  '(multiple-value-bind (key value)
                       (scan-plist '(p1 1 p2 2 p1 3))
                     (collect (#Mlist key value))))))

(deftest scan-plist-alterable
    (:suite scanners
     :claim "ALTER changes the indicators and the values of a plist")
  (expect-values '(((a) (1) (b) (2)))
                 (both-ways
                  '(let ((plist (list 'a 1 'b 2)))
                     (multiple-value-bind (key val)
                         (scan-plist plist)
                       (alter key (#Mlist key))
                       (alter val (#Mlist val)))
                     plist))))

(deftest scan-hash-entries
    (:suite scanners
     :claim "SCAN-HASH has the keys and the values of a hash table")
  (expect-values '(((color . brown) (name . fred)))
                 (both-ways
                  '(multiple-value-bind (key val)
                       (scan-hash
                        (let ((x (make-hash-table)))
                          (setf (gethash 'color x) 'brown)
                          (setf (gethash 'name x) 'fred)
                          x))
                     (sort (collect (#Mcons key val))
                           #'(lambda (x y) (string-lessp (string (car x)) (string (car y)))))))))

(deftest scan-symbols-of-current-package
    (:suite scanners
     :claim "SCAN-SYMBOLS works without a package")
  (expect-values '(nil) (both-ways '(progn (collect-first (scan-symbols)) nil))))

(deftest scan-symbols-of-given-package
    (:suite scanners
     :claim "SCAN-SYMBOLS works with a package")
  (expect-values '(nil)
                 (both-ways '(progn (collect-first (scan-symbols (find-package :common-lisp))) nil))))
