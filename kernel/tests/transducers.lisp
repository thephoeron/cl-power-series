;;;; kernel/tests/transducers.lisp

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

;;;; The functions that make series from other series.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite transducers
  :parent kernel
  :documentation "The functions that make series from other series.")

(deftest previous-by-one
    (:suite transducers
     :claim "PREVIOUS delays by one element and fills with NIL")
  (expect-values '((nil a b)) (both-ways '(collect (previous #Z(a b c))))))

(deftest previous-by-two-with-filler
    (:suite transducers
     :claim "PREVIOUS takes a filler and a distance")
  (expect-values '((fill fill a)) (both-ways '(collect (previous #Z(a b c) 'fill 2)))))

(deftest previous-with-filler
    (:suite transducers
     :claim "PREVIOUS takes a filler alone")
  (expect-values '((0 a b)) (both-ways '(collect (previous #Z(a b c) 0)))))

(deftest latch-default
    (:suite transducers
     :claim "LATCH passes elements up to the first that isn't NIL")
  (expect-values '((nil 3 nil nil nil)) (both-ways '(collect (latch #Z(nil 3 nil 4 5))))))

(deftest latch-after-2
    (:suite transducers
     :claim "LATCH :AFTER counts the elements that aren't NIL")
  (expect-values '((nil 3 nil 4 nil)) (both-ways '(collect (latch #Z(nil 3 nil 4 5) :after 2)))))

(deftest latch-after-0
    (:suite transducers
     :claim "LATCH :AFTER 0 is latched from the start")
  (expect-values '((nil nil nil nil nil))
                 (both-ways '(collect (latch #Z(nil 3 nil 4 5) :after 0)))))

(deftest latch-after-pre
    (:suite transducers
     :claim "LATCH :PRE replaces the elements before the latch")
  (expect-values '((a a a a 5)) (both-ways '(collect (latch #Z(nil 3 nil 4 5) :after 2 :pre 'a)))))

(deftest latch-after-pre-post
    (:suite transducers
     :claim "LATCH takes :PRE and :POST together after a count")
  (expect-values '((a a a a b))
                 (both-ways '(collect (latch #Z(nil 3 nil 4 5) :after 2 :pre 'a :post 'b)))))

(deftest latch-after-post
    (:suite transducers
     :claim "LATCH :POST replaces the elements after the latch")
  (expect-values '((nil 3 nil 4 b))
                 (both-ways '(collect (latch #Z(nil 3 nil 4 5) :after 2 :post 'b)))))

(deftest latch-before-2
    (:suite transducers
     :claim "LATCH :BEFORE closes before the counted element")
  (expect-values '((nil 3 nil nil nil))
                 (both-ways '(collect (latch #Z(nil 3 nil 4 5) :before 2)))))

(deftest latch-before-0
    (:suite transducers
     :claim "LATCH :BEFORE 0 is latched from the start")
  (expect-values '((nil nil nil nil nil))
                 (both-ways '(collect (latch #Z(nil 3 nil 4 5) :before 0)))))

(deftest latch-before-pre
    (:suite transducers
     :claim "LATCH :PRE works with :BEFORE")
  (expect-values '((a a a 4 5))
                 (both-ways '(collect (latch #Z(nil 3 nil 4 5) :before 2 :pre 'a)))))

(deftest latch-before-pre-post
    (:suite transducers
     :claim "LATCH takes :PRE and :POST together with :BEFORE")
  (expect-values '((a a a b b))
                 (both-ways '(collect (latch #Z(nil 3 nil 4 5) :before 2 :pre 'a :post 'b)))))

(deftest latch-before-post
    (:suite transducers
     :claim "LATCH :POST works with :BEFORE")
  (expect-values '((nil 3 nil b b))
                 (both-ways '(collect (latch #Z(nil 3 nil 4 5) :before 2 :post 'b)))))

(deftest until-one-series
    (:suite transducers
     :claim "UNTIL ends a series at the first true flag")
  (expect-values '((1 2)) (both-ways '(collect (until #Z(nil nil t nil t) #Z(1 2 3))))))

(deftest until-two-series
    (:suite transducers
     :claim "UNTIL ends two series together")
  (expect-values '(((1 2) (a b)))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (until #Z(nil nil t nil t) #Z(1 2 3) #Z(a b c d))
                     (list (collect x) (collect y))))))

(deftest until-flags-run-out
    (:suite transducers
     :claim "UNTIL ends when its flags do")
  (expect-values '(((1 2) (a b)))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (until #Z(nil nil) #Z(1 2 3) #Z(a b c d))
                     (list (collect x) (collect y))))))

(deftest until-first-items-run-out
    (:suite transducers
     :claim "UNTIL ends when its first series of items does")
  (expect-values '(((1 2 3) (a b c)))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (until #Z(nil nil nil nil t) #Z(1 2 3) #Z(a b c d))
                     (list (collect x) (collect y))))))

(deftest until-second-items-run-out
    (:suite transducers
     :claim "UNTIL ends when its second series of items does")
  (expect-values '(((a b c) (1 2 3)))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (until #Z(nil nil nil nil t) #Z(a b c d) #Z(1 2 3))
                     (list (collect x) (collect y))))))

(deftest until-three-series
    (:suite transducers
     :claim "UNTIL ends three series together")
  (expect-values '(((a b) (1 2) (5 6)))
                 (both-ways
                  '(multiple-value-bind (x y z)
                       (until #Z(nil nil t nil t) #Z(a b c d) #Z(1 2 3) #Z(5 6 7))
                     (list (collect x) (collect y) (collect z))))))

(deftest until-no-flags
    (:suite transducers
     :claim "UNTIL has no elements when it has no flags")
  (expect-values '(nil) (both-ways '(collect (until #Z() #Z(1 2 3))))))

(deftest until-delayed-flag
    (:suite transducers
     :claim "UNTIL with a delayed flag includes the element that ends it")
  (expect-values '((1 2 3 nil))
                 (both-ways
                  '(let ((x #Z(1 2 3 nil nil)))
                     (collect (until (previous (#Mnull x)) x))))))

(deftest until-if-null
    (:suite transducers
     :claim "UNTIL-IF ends a series before the first element that passes")
  (expect-values '((1 2 3)) (both-ways '(collect (until-if #'null #Z(1 2 3 nil nil))))))

(deftest until-if-two-series
    (:suite transducers
     :claim "UNTIL-IF tests the first series and ends both")
  (expect-values '(((1 2) (a b)))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (until-if #'listp #Z(1 2 (3)) #Z(a b c d))
                     (list (collect x) (collect y))))))

(deftest until-if-function-in-variable
    (:suite transducers
     :claim "UNTIL-IF takes a function from a variable, with two series")
  (expect-values '(((1 2) (a b)))
                 (both-ways
                  '(let ((z #'listp))
                     (multiple-value-bind (x y)
                         (until-if z #Z(1 2 (3)) #Z(a b c d))
                       (list (collect x) (collect y)))))))

(deftest until-if-first-runs-out
    (:suite transducers
     :claim "UNTIL-IF ends when the series it tests does")
  (expect-values '(((1 2) (a b)))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (until-if #'listp #Z(1 2) #Z(a b c d))
                     (list (collect x) (collect y))))))

(deftest until-if-second-runs-out
    (:suite transducers
     :claim "UNTIL-IF ends when the other series does")
  (expect-values '(((a b) (1 2)))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (until-if #'listp #Z(a b c d) #Z(1 2))
                     (list (collect x) (collect y))))))

(deftest until-if-three-series
    (:suite transducers
     :claim "UNTIL-IF ends three series together")
  (expect-values '(((a b) (1 2) (5 6)))
                 (both-ways
                  '(multiple-value-bind (x y z)
                       (until-if #'listp #Z(a b (c) d) #Z(1 2 3) #Z(5 6 7))
                     (list (collect x) (collect y) (collect z))))))

(deftest until-if-function-in-variable-one-series
    (:suite transducers
     :claim "UNTIL-IF takes a function from a variable")
  (expect-values '((1 2 3))
                 (both-ways
                  '(let ((fn #'null))
                     (collect (until-if fn #Z(1 2 3 nil nil)))))))

(deftest until-if-alterable
    (:suite transducers
     :claim "ALTER through UNTIL-IF stops where the series does")
  (expect-values '((-1 -2 3))
                 (both-ways
                  '(let ((v (list 1 -2 3)))
                     (let ((x (until-if #'minusp (scan v))))
                       (collect-sum x)
                       (alter x (#M- x)))
                     v))))

(deftest map-fn-any-type
    (:suite transducers
     :claim "MAP-FN applies a function to each element")
  (expect-values '(((1) (2) (3))) (both-ways '(collect (map-fn t #'list #Z(1 2 3))))))

(deftest map-fn-type-list
    (:suite transducers
     :claim "MAP-FN takes the type of its result")
  (expect-values '(((1) (2) (3))) (both-ways '(collect (map-fn 'list #'list #Z(1 2 3))))))

(deftest map-fn-values-type
    (:suite transducers
     :claim "MAP-FN takes a VALUES type with one value")
  (expect-values '(((1) (2) (3))) (both-ways '(collect (map-fn '(values list) #'list #Z(1 2 3))))))

(deftest map-fn-values-star
    (:suite transducers
     :claim "MAP-FN takes the type (VALUES *)")
  (expect-values '(((1) (2) (3))) (both-ways '(collect (map-fn '(values *) #'list #Z(1 2 3))))))

(deftest map-fn-named-function
    (:suite transducers
     :claim "MAP-FN takes a symbol as its function")
  (expect-values '(((1) (2) (3))) (both-ways '(collect (map-fn t 'list #Z(1 2 3))))))

(deftest map-fn-lambda
    (:suite transducers
     :claim "MAP-FN takes a lambda expression")
  (expect-values '(((1) (2) (3)))
                 (both-ways '(collect (map-fn t #'(lambda (z) (list z)) #Z(1 2 3))))))

(deftest map-fn-two-values
    (:suite transducers
     :claim "MAP-FN returns a series for each value")
  (expect-values '(((1 2) (2 3) (3 4)))
                 (both-ways
                  '(multiple-value-bind (a b)
                       (map-fn '(values integer integer) #'(lambda (x) (values x (1+ x)))
                               #Z(1 2 3))
                     (collect (#Mlist a b))))))

(deftest map-fn-free-variable
    (:suite transducers
     :claim "MAP-FN sees the variables around it")
  (expect-values '((3 4 5))
                 (both-ways
                  '(let ((z 2))
                     (collect (map-fn t #'(lambda (x) (+ x z)) #Z(1 2 3)))))))

(deftest map-fn-free-variable-again
    (:suite transducers
     :claim "MAP-FN sees the variables around it, in the original's second copy of this test")
  (expect-values '((3 4 5))
                 (both-ways
                  '(let ((z 2))
                     (collect (map-fn t #'(lambda (x) (+ x z)) #Z(1 2 3)))))))

(deftest mapping-one-variable
    (:suite transducers
     :claim "MAPPING maps its body over a series")
  (expect-values '((2 3 4))
                 (both-ways
                  '(collect
                    (mapping ((e #Z(1 2 3)))
                      (1+ e))))))

(deftest mapping-two-values
    (:suite transducers
     :claim "MAPPING binds several variables to several values")
  (expect-values '(((a . 1) (b . 2)))
                 (both-ways
                  '(collect
                    (mapping (((e f) (scan-plist '(a 1 b 2))))
                      (cons e f))))))

(deftest mapping-mixed-bindings
    (:suite transducers
     :claim "MAPPING takes both kinds of binding together")
  (expect-values '(((10 a . 1) (20 b . 2)))
                 (both-ways
                  '(collect
                    (mapping ((d #Z(10 20 30 40)) ((e f) (scan-plist '(a 1 b 2))))
                      (list* d e f))))))

(deftest map-without-arguments
    (:suite transducers
     :claim "#M maps a function without arguments as long as is needed")
  (expect-values '(((a . 2) (b . 3) (c . 4)))
                 (both-ways
                  '(let ((c 1))
                     (collect (#Mcons #Z(a b c) (#M(lambda () (incf c)))))))))

(deftest map-of-nested-loop-using-both
    (:suite transducers
     :claim "#M can hold a whole series expression over one argument")
  (expect-values '((((2 1) (1 2)) ((4 3) (3 4))))
                 (both-ways
                  '(let* ((tt '((1 2) (3 4))) (e (scan tt)))
                     (collect (#M(lambda (x y) (list (collect 'bag (scan x)) y)) e e))))))

(deftest map-of-nested-sum
    (:suite transducers
     :claim "#M can hold a sum over each element")
  (expect-values '((3 7))
                 (both-ways
                  '(let ((e #Z((1 2) (3 4))))
                     (collect (#M(lambda (x) (collect-sum (scan x))) e))))))

(deftest collecting-fn-running-sum
    (:suite transducers
     :claim "COLLECTING-FN has every partial result")
  (expect-values '((1 3 6))
                 (both-ways '(collect (collecting-fn t #'(lambda () 0) #'+ #Z(1 2 3))))))

(deftest collecting-fn-typed
    (:suite transducers
     :claim "COLLECTING-FN takes the type of its result")
  (expect-values '((1 3 6))
                 (both-ways '(collect (collecting-fn 'integer #'(lambda () 0) #'+ #Z(1 2 3))))))

(deftest collecting-fn-named-function
    (:suite transducers
     :claim "COLLECTING-FN takes a symbol as its function")
  (expect-values '((1 3 6)) (both-ways '(collect (collecting-fn t #'(lambda () 0) '+ #Z(1 2 3))))))

(deftest collecting-fn-lambda
    (:suite transducers
     :claim "COLLECTING-FN takes a lambda expression")
  (expect-values '((1 3 6))
                 (both-ways
                  '(collect
                    (collecting-fn t #'(lambda () 0) #'(lambda (s z) (+ s z)) #Z(1 2 3))))))

(deftest collecting-fn-two-states
    (:suite transducers
     :claim "COLLECTING-FN keeps two values as its state")
  (expect-values '((1 4 4))
                 (both-ways
                  '(collect
                    (collecting-fn '(values t t) #'(lambda () (values nil t))
                                   #'(lambda (max flag n)
                                       (values
                                        (if flag
                                            n
                                            (max max n))
                                        nil))
                                   #Z(1 4 2))))))

(deftest collecting-fn-two-inputs
    (:suite transducers
     :claim "COLLECTING-FN reads two series")
  (expect-values '((((a 1 0)) ((b 2 1) (a 1 0)) ((c 3 2) (b 2 1) (a 1 0))))
                 (both-ways
                  '(collect 'list
                            (collecting-fn '(values list integer) #'(lambda () (values nil 0))
                                           #'(lambda (a b x y)
                                               (values (cons (list x y b) a) (1+ b)))
                                           #Z(a b c) #Z(1 2 3))))))

(deftest collecting-fn-minus
    (:suite transducers
     :claim "COLLECTING-FN passes the state first")
  (expect-values '((-1 -3 -6))
                 (both-ways '(collect (collecting-fn t #'(lambda () 0) #'- #Z(1 2 3))))))

(deftest cotruncate-two
    (:suite transducers
     :claim "COTRUNCATE ends two series together")
  (expect-values '((3 9))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (cotruncate #Z(1 2 3) #Z(4 5))
                     (list (collect-sum x) (collect-sum y))))))

(deftest cotruncate-three
    (:suite transducers
     :claim "COTRUNCATE ends three series together")
  (expect-values '((3 9 17))
                 (both-ways
                  '(multiple-value-bind (x y z)
                       (cotruncate #Z(1 2 3) #Z(4 5) #Z(9 8 7))
                     (list (collect-sum x) (collect-sum y) (collect-sum z))))))

(deftest cotruncate-with-empty
    (:suite transducers
     :claim "COTRUNCATE with an empty series leaves nothing")
  (expect-values '((0 0))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (cotruncate #Z() #Z(4 5))
                     (list (collect-sum x) (collect-sum y))))))

(deftest cotruncate-used-twice
    (:suite transducers
     :claim "a series from COTRUNCATE can be used twice")
  (expect-values '((12 9))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (cotruncate #Z(1 2 3) #Z(4 5))
                     (list (collect-sum (#M+ x y)) (collect-sum y))))))

(deftest cotruncate-alterable
    (:suite transducers
     :claim "ALTER through COTRUNCATE changes only the elements that are left")
  (expect-values '(((1 2) nil (4 5 3 4) 9))
                 (both-ways
                  '(let ((ll (list 1 2 3 4)))
                     (multiple-value-bind (x y)
                         (cotruncate (scan ll) #Z(4 5))
                       (list (collect x) (alter x y) ll (collect-sum y)))))))

(deftest catenate-two
    (:suite transducers
     :claim "CATENATE joins two series")
  (expect-values '((a b c 1 2 3))
                 (both-ways
                  '(let ((x '(b c)))
                     (collect (catenate (scan (cons 'a x)) #Z(1 2 3)))))))

(deftest catenate-with-empty-ones
    (:suite transducers
     :claim "CATENATE passes over empty series")
  (expect-values '((a b c a b c)) (both-ways '(collect (catenate #Z() #Z(a b c) #Z() #Z(a b c))))))

(deftest catenate-from-variables
    (:suite transducers
     :claim "CATENATE joins series from variables")
  (expect-values '((1 2 3 4))
                 (both-ways
                  '(let ((x #Z(1 2)) (y #Z(3 4)))
                     (collect (catenate x y))))))

(deftest subseries-start-and-end
    (:suite transducers
     :claim "SUBSERIES takes a start and an end")
  (expect-values '((b))
                 (both-ways
                  '(let ((x '(b c)))
                     (collect (subseries (scan (cons 'a x)) 1 2))))))

(deftest subseries-start-only
    (:suite transducers
     :claim "SUBSERIES without an end goes to the end")
  (expect-values '((b c)) (both-ways '(collect (subseries #Z(a b c) 1)))))

(deftest subseries-alterable
    (:suite transducers
     :claim "ALTER through SUBSERIES changes only that part")
  (expect-values '((1 2 -3))
                 (both-ways
                  '(let ((v (list 1 -2 3)))
                     (let ((x (subseries (scan v) 1)))
                       (alter x (#M- x)))
                     v))))

(deftest positions-of-true-elements
    (:suite transducers
     :claim "POSITIONS has the indices of the elements that aren't NIL")
  (expect-values '((0 2 4)) (both-ways '(collect (positions #Z(a nil 3 nil t nil))))))

(deftest positions-of-scanned-list
    (:suite transducers
     :claim "POSITIONS works on a list built at run time")
  (expect-values '((1 2))
                 (both-ways
                  '(let ((x '(3 t nil)))
                     (collect (positions (scan (cons nil x))))))))

(deftest positions-of-nothing
    (:suite transducers
     :claim "POSITIONS has no elements when all are NIL")
  (expect-values '(nil) (both-ways '(collect (positions #Z(nil nil))))))

(deftest mask-of-nothing
    (:suite transducers
     :claim "MASK of no positions is NIL without end")
  (expect-values '((nil nil nil nil nil nil)) (both-ways '(collect (subseries (mask #Z()) 0 6)))))

(deftest mask-of-positions
    (:suite transducers
     :claim "MASK is true at the given positions")
  (expect-values '((t nil t nil t nil)) (both-ways '(collect (subseries (mask #Z(0 2 4)) 0 6)))))

(deftest mingle-first-smaller
    (:suite transducers
     :claim "MINGLE merges two ordered series")
  (expect-values '((1 3 4 5 7 8 9)) (both-ways '(collect (mingle #Z(1 3 7 9) #Z(4 5 8) #'<)))))

(deftest mingle-second-smaller
    (:suite transducers
     :claim "MINGLE merges them in either order")
  (expect-values '((1 3 4 5 7 8 9)) (both-ways '(collect (mingle #Z(4 5 8) #Z(1 3 7 9) #'<)))))

(deftest mingle-is-stable
    (:suite transducers
     :claim "MINGLE takes equal elements from the first series first")
  (expect-values '(((1 a) (1 c) (2 b) (3 d)))
                 (both-ways
                  '(collect
                    (mingle #Z((1 a) (2 b)) #Z((1 c) (3 d))
                            #'(lambda (x y) (< (car x) (car y))))))))

(deftest choose-by-flags
    (:suite transducers
     :claim "CHOOSE keeps the elements whose flags are true")
  (expect-values '((1 2 -4)) (both-ways '(collect (choose #Z(t t nil nil t) #Z(1 2 nil nil -4))))))

(deftest choose-alone
    (:suite transducers
     :claim "CHOOSE of one series keeps what isn't NIL")
  (expect-values '((1 2 -4)) (both-ways '(collect (choose #Z(1 2 nil nil -4))))))

(deftest choose-by-mapped-flags
    (:suite transducers
     :claim "CHOOSE takes flags computed from the same series")
  (expect-values '((1 2))
                 (both-ways
                  '(let ((x #Z(1 -1 2 -2)))
                     (collect (choose (#Mplusp x) x))))))

(deftest map-if-without-else
    (:suite transducers
     :claim "#M of an IF without an else has NIL there")
  (expect-values '((1 nil 2 nil))
                 (both-ways
                  '(let ((x #Z(1 -1 2 -2)))
                     (collect
                      (#M(lambda (x)
                           (if (plusp x)
                               x))
                       x))))))

(deftest map-if-with-else
    (:suite transducers
     :claim "#M of an IF with an else keeps every element")
  (expect-values '((1 1 2 2))
                 (both-ways
                  '(let ((x #Z(1 -1 2 -2)))
                     (collect
                      (#M(lambda (x)
                           (if (plusp x)
                               x
                               (- x)))
                       x))))))

(deftest choose-beside-range
    (:suite transducers
     :claim "a chosen series lines up with the start of a range")
  (expect-values '(((1 0) (2 1)))
                 (both-ways
                  '(let ((x #Z(0 1 -1 2 -2)))
                     (collect (#Mlist (choose (#Mplusp x) x) (scan-range)))))))

(deftest choose-beside-range-in-variable
    (:suite transducers
     :claim "a chosen series lines up with a range from a variable")
  (expect-values '(((1 0) (2 1)))
                 (both-ways
                  '(let ((x #Z(0 1 -1 2 -2)) (tag (scan-range)))
                     (collect (#Mlist (choose (#Mplusp x) x) tag))))))

(deftest choose-alterable
    (:suite transducers
     :claim "ALTER through CHOOSE changes only the chosen elements")
  (expect-values '(((1 2 -4) nil ((1) (2) nil nil (-4))))
                 (both-ways
                  '(let* ((l (list 1 2 nil nil -4)) (e (choose #Z(t t nil nil t) (scan l))))
                     (list (collect e) (alter e (#Mlist e)) l)))))

(deftest choose-if-minusp
    (:suite transducers
     :claim "CHOOSE-IF keeps the elements that pass")
  (expect-values '((-2 -4)) (both-ways '(collect (choose-if #'minusp #Z(1 2 -2 3 -4))))))

(deftest choose-if-function-in-variable
    (:suite transducers
     :claim "CHOOSE-IF takes a function from a variable")
  (expect-values '((-2 -4))
                 (both-ways
                  '(let ((fn #'minusp))
                     (collect (choose-if fn #Z(1 2 -2 3 -4)))))))

(deftest choose-if-alterable
    (:suite transducers
     :claim "ALTER through CHOOSE-IF changes only the chosen elements")
  (expect-values '((1 2 3))
                 (both-ways
                  '(let ((v (list 1 -2 3)))
                     (let ((x (choose-if #'minusp (scan v))))
                       (alter x (#M- x)))
                     v))))

(deftest expand-default-filler
    (:suite transducers
     :claim "EXPAND puts elements where the flags are true and NIL elsewhere")
  (expect-values '((nil a nil b nil))
                 (both-ways '(collect (expand #Z(nil t nil t nil) #Z(a b c))))))

(deftest expand-with-filler
    (:suite transducers
     :claim "EXPAND takes a filler, and ends with the flags")
  (expect-values '((t a t b)) (both-ways '(collect (expand #Z(nil t nil t) #Z(a b c) t)))))

(deftest spread-with-filler
    (:suite transducers
     :claim "SPREAD puts a filler before each element")
  (expect-values '((-1 2 -1 4)) (both-ways '(collect (spread #Z(1 1) #Z(2 4) -1)))))

(deftest spread-default-filler
    (:suite transducers
     :claim "SPREAD fills with NIL")
  (expect-values '((a nil nil b)) (both-ways '(collect (spread #Z(0 2 4) #Z(a b))))))

(deftest spread-gaps-run-out
    (:suite transducers
     :claim "SPREAD ends when its gaps do")
  (expect-values '((nil a)) (both-ways '(collect (spread #Z(1) #Z(a b))))))

(deftest split-in-two
    (:suite transducers
     :claim "SPLIT sends each element to the first true flag, or to the last series")
  (expect-values '(((1 -1 2 -2) (1 2) (-1 -2)))
                 (both-ways
                  '(let* ((x #Z(1 -1 2 -2)))
                     (multiple-value-bind (y+ y-)
                         (split x (series t nil t nil))
                       (list (collect x) (collect y+) (collect y-)))))))

(deftest split-in-three
    (:suite transducers
     :claim "SPLIT makes one more series than it has flags")
  (expect-values '(((1 2) (-1 -2) (0 0) (1 0 -1 2 0 -2)))
                 (both-ways
                  '(let* ((x #Z(1 0 -1 2 0 -2)))
                     (multiple-value-bind (y+ y- y0)
                         (split x (series t nil nil t nil nil) (series nil nil t nil nil t))
                       (list (collect y+) (collect y-) (collect y0) (collect x)))))))

(deftest split-alterable
    (:suite transducers
     :claim "ALTER through SPLIT changes only that part")
  (expect-values '(((1 -1 2 -2) nil (1 2) (-1 -2) ((1) -1 (2) -2)))
                 (both-ways
                  '(let* ((l (list 1 -1 2 -2)) (x (scan l)))
                     (multiple-value-bind (y+ y-)
                         (split x (series t nil t nil))
                       (list (collect x) (alter y+ (#Mlist y+)) (collect y+) (collect y-) l))))))

(deftest split-if-in-two
    (:suite transducers
     :claim "SPLIT-IF splits by a predicate")
  (expect-values '(((1 -1 2 -2) (1 2) (-1 -2)))
                 (both-ways
                  '(let* ((x #Z(1 -1 2 -2)))
                     (multiple-value-bind (y+ y-)
                         (split-if x #'plusp)
                       (list (collect x) (collect y+) (collect y-)))))))

(deftest split-if-used-twice
    (:suite transducers
     :claim "one part from SPLIT-IF can be used twice in one expression")
  (expect-values '((2 4))
                 (both-ways
                  '(let* ((x #Z(1 -1 2 -2)) (y+ (split-if x #'plusp)))
                     (collect (#M+ y+ y+))))))

(deftest split-if-collected-twice
    (:suite transducers
     :claim "one part from SPLIT-IF can be collected twice")
  (expect-values '(((1 2) 3))
                 (both-ways
                  '(let* ((x #Z(1 -1 2 -2)) (y+ (split-if x #'plusp)))
                     (list (collect y+) (collect-sum y+))))))

(deftest split-if-then-catenate
    (:suite transducers
     :claim "a part from SPLIT-IF can be joined with another series")
  (expect-values '((1 2 5 6))
                 (both-ways
                  '(let* ((x #Z(1 -1 2 -2)) (y+ (split-if x #'plusp)))
                     (collect (catenate y+ #Z(5 6)))))))

(deftest split-if-in-three
    (:suite transducers
     :claim "SPLIT-IF takes two predicates")
  (expect-values '(((1 2) (-1 -2) (0 0) (1 0 -1 2 0 -2)))
                 (both-ways
                  '(let* ((x #Z(1 0 -1 2 0 -2)))
                     (multiple-value-bind (y+ y- y0)
                         (split-if x #'plusp #'minusp)
                       (list (collect y+) (collect y-) (collect y0) (collect x)))))))

(deftest split-if-tests-in-order
    (:suite transducers
     :claim "SPLIT-IF calls the second predicate only when the first one fails")
  (expect-values '(((1) ((3)) ((nil))))
                 (both-ways
                  '(let* ((x #Z(1 (nil) (3))))
                     (multiple-value-bind (y+ y- y0)
                         (split-if x #'numberp #'car)
                       (list (collect y+) (collect y-) (collect y0)))))))

(deftest chunk-moving-pairs
    (:suite transducers
     :claim "CHUNK moves its window by one unless told otherwise")
  (expect-values '(((1 2 3) (2 3 4)))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (chunk 2 #Z(1 2 3 4))
                     (list (collect x) (collect y))))))

(deftest chunk-separate-pairs
    (:suite transducers
     :claim "CHUNK by 2 has pairs that don't overlap")
  (expect-values '(((1 3) (2 4)))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (chunk 2 2 #Z(1 2 3 4))
                     (list (collect x) (collect y))))))

(deftest chunk-with-gaps
    (:suite transducers
     :claim "CHUNK can skip elements between windows")
  (expect-values '(((1 4) (2 5)))
                 (both-ways
                  '(multiple-value-bind (x y)
                       (chunk 2 3 #Z(1 2 3 4 5))
                     (list (collect x) (collect y))))))

(deftest chunk-exactly-one
    (:suite transducers
     :claim "CHUNK has one window when the elements just suffice")
  (expect-values '(((1) (2)))
                 (both-ways
                  '(multiple-value-bind (x y) (chunk 2 #Z(1 2)) (list (collect x) (collect y))))))

(deftest chunk-too-short
    (:suite transducers
     :claim "CHUNK has no window when there are too few elements")
  (expect-values '((nil nil))
                 (both-ways
                  '(multiple-value-bind (x y) (chunk 2 #Z(1)) (list (collect x) (collect y))))))

(deftest chunk-of-width-1
    (:suite transducers
     :claim "CHUNK of width 1 takes every second element")
  (expect-values '((1 3)) (both-ways '(collect (chunk 1 2 #Z(1 2 3))))))

(deftest chunk-of-width-3
    (:suite transducers
     :claim "CHUNK returns as many series as its width")
  (expect-values '(((1 3) (2 4) (3 5)))
                 (both-ways
                  '(multiple-value-bind (x y z)
                       (chunk 3 2 #Z(1 2 3 4 5))
                     (list (collect x) (collect y) (collect z))))))
