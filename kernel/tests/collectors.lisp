;;;; kernel/tests/collectors.lisp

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

;;;; The functions that make an ordinary value from series.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite collectors
  :parent kernel
  :documentation "The functions that make an ordinary value from series.")

(deftest collect-list
    (:suite collectors
     :claim "COLLECT makes a list")
  (expect-values '((a b c)) (both-ways '(collect #Z(a b c)))))

(deftest collect-bag
    (:suite collectors
     :claim "COLLECT 'BAG makes a list in any order, here reversed")
  (expect-values '((c b a)) (both-ways '(collect 'bag #Z(a b c)))))

(deftest collect-append-lists
    (:suite collectors
     :claim "COLLECT-APPEND joins lists")
  (expect-values '((a b c a b c)) (both-ways '(collect-append 'list #Z((a b c) (a b c))))))

(deftest collect-append-computed-type
    (:suite collectors
     :claim "COLLECT-APPEND takes a type that is computed")
  (expect-values '((a b c a b c)) (both-ways '(collect-append (car '(list)) #Z((a b c) (a b c))))))

(deftest collect-append-nothing
    (:suite collectors
     :claim "COLLECT-APPEND of nothing is empty")
  (expect-values '(nil) (both-ways '(collect-append 'list #Z()))))

(deftest collect-append-copies
    (:suite collectors
     :claim "COLLECT-APPEND doesn't change its lists")
  (expect-values '((1 2))
                 (both-ways
                  '(let ((a (list 1 2)) (b '(3 4)))
                     (collect-append (scan (list a b)))
                     a))))

(deftest collect-nconc-lists
    (:suite collectors
     :claim "COLLECT-NCONC joins lists, some of them empty")
  (expect-values '((a b c d e))
                 (both-ways
                  '(collect-nconc (scan (list nil (list 'a 'b) nil (list 'c 'd) (list 'e) nil))))))

(deftest collect-nconc-nothing
    (:suite collectors
     :claim "COLLECT-NCONC of nothing is empty")
  (expect-values '(nil) (both-ways '(collect-nconc #Z()))))

(deftest collect-nconc-destroys
    (:suite collectors
     :claim "COLLECT-NCONC changes its lists")
  (expect-values '((1 2 3 4))
                 (both-ways
                  '(let ((a (list 1 2)) (b '(3 4)))
                     (collect-nconc (scan (list a b)))
                     a))))

(deftest collect-alist-later-first
    (:suite collectors
     :claim "COLLECT-ALIST puts later entries first")
  (expect-values '(((d . c) (e . b) (d . a))) (both-ways '(collect-alist #Z(d e d) #Z(a b c)))))

(deftest collect-alist-nothing
    (:suite collectors
     :claim "COLLECT-ALIST is empty when there are no values")
  (expect-values '(nil) (both-ways '(collect-alist #Z(d e d) #Z()))))

(deftest collect-plist-later-first
    (:suite collectors
     :claim "COLLECT-PLIST puts later entries first")
  (expect-values '((d c e b d a)) (both-ways '(collect-plist #Z(d e d) #Z(a b c)))))

(deftest collect-plist-nothing
    (:suite collectors
     :claim "COLLECT-PLIST is empty when there are no values")
  (expect-values '(nil) (both-ways '(collect-plist #Z(d e d) #Z()))))

(deftest collect-hash-entries
    (:suite collectors
     :claim "COLLECT-HASH makes a table of keys and values")
  (expect-values '(((color . brown) (name . fred)))
                 (both-ways
                  '(let ((h (collect-hash #Z(color name) #Z(brown fred))))
                     (multiple-value-bind (key val)
                         (scan-hash h)
                       (sort (collect (#Mcons key val))
                             #'(lambda (x y)
                                 (string-lessp (string (car x)) (string (car y))))))))))

(deftest collect-vector
    (:suite collectors
     :claim "COLLECT 'VECTOR makes a vector")
  (expect-values '((a b c)) (both-ways '(coerce (collect 'vector #Z(a b c)) 'list))))

(deftest collect-empty-vector
    (:suite collectors
     :claim "COLLECT 'VECTOR of nothing is an empty vector")
  (expect-values '(nil) (both-ways '(coerce (collect 'vector #Z()) 'list))))

(deftest collect-string-of-length
    (:suite collectors
     :claim "COLLECT takes a string type with its length")
  (expect-values '("bar") (both-ways '(collect '(simple-string 3) #Z(#\b #\a #\r)))))

(deftest collect-vector-of-length
    (:suite collectors
     :claim "COLLECT takes a vector type with its length")
  (expect-values '((a b c)) (both-ways '(coerce (collect '(vector t 3) #Z(a b c)) 'list))))

(deftest file-round-trip
    (:suite collectors
     :claim "COLLECT-FILE writes what SCAN-FILE reads")
  (expect-values '((a b c))
                 (both-ways
                  '(progn
                    (if (probe-file test-file)
                        (delete-file test-file))
                    (collect-file test-file #Z(a b c))
                    (collect (scan-file test-file))))))

(deftest file-round-trip-with-functions
    (:suite collectors
     :claim "COLLECT-FILE and SCAN-FILE take the functions that write and read")
  (expect-values '(("a " "c"))
                 (both-ways
                  '(progn
                    (if (probe-file test-file)
                        (delete-file test-file))
                    (collect-file test-file #Z(#\a #\  #\Newline #\c) #'write-char)
                    (collect (scan-file test-file #'read-line))))))

(deftest collect-last-element
    (:suite collectors
     :claim "COLLECT-LAST returns the last element")
  (expect-values '(c) (both-ways '(collect-last #Z(a b c)))))

(deftest collect-last-of-nothing
    (:suite collectors
     :claim "COLLECT-LAST of nothing is NIL")
  (expect-values '(nil) (both-ways '(collect-last #Z()))))

(deftest collect-last-default
    (:suite collectors
     :claim "COLLECT-LAST takes a default")
  (expect-values '(fill) (both-ways '(collect-last #Z() 'fill))))

(deftest collect-length-of-three
    (:suite collectors
     :claim "COLLECT-LENGTH counts the elements")
  (expect-values '(3) (both-ways '(collect-length #Z(a b c)))))

(deftest collect-length-of-nothing
    (:suite collectors
     :claim "COLLECT-LENGTH of nothing is 0")
  (expect-values '(0) (both-ways '(collect-length #Z()))))

(deftest collect-length-of-chosen
    (:suite collectors
     :claim "COLLECT-LENGTH counts only the chosen elements")
  (expect-values '(2) (both-ways '(collect-length (choose (#Mplusp #Z(1 -1 2 -2)))))))

(deftest collect-sum-of-integers
    (:suite collectors
     :claim "COLLECT-SUM adds the elements")
  (expect-values '(6) (both-ways '(collect-sum #Z(1 2 3)))))

(deftest collect-sum-as-float
    (:suite collectors
     :claim "COLLECT-SUM takes the type of its result")
  (expect-values '(6.0) (both-ways '(collect-sum #Z(1 2 3) 'float))))

(deftest collect-sum-of-nothing
    (:suite collectors
     :claim "COLLECT-SUM of nothing is a zero of its type")
  (expect-values '(0.0) (both-ways '(collect-sum #Z() 'float))))

(deftest collect-min-of-three
    (:suite collectors
     :claim "COLLECT-MIN returns the least element")
  (expect-values '(1) (both-ways '(collect-min #Z(1 2 3)))))

(deftest collect-min-with-item
    (:suite collectors
     :claim "COLLECT-MIN returns the item that goes with the least number")
  (expect-values '(b) (both-ways '(collect-min #Z(2 1 3) #Z(a b c) 4))))

(deftest collect-min-of-nothing
    (:suite collectors
     :claim "COLLECT-MIN of nothing is NIL")
  (expect-values '(nil) (both-ways '(collect-min #Z()))))

(deftest collect-min-default-no-numbers
    (:suite collectors
     :claim "COLLECT-MIN returns its default without numbers")
  (expect-values '(4) (both-ways '(collect-min #Z() #Z(a b c) 4))))

(deftest collect-min-default-no-items
    (:suite collectors
     :claim "COLLECT-MIN returns its default without items")
  (expect-values '(4) (both-ways '(collect-min #Z(a b c) #Z() 4))))

(deftest collect-max-of-three
    (:suite collectors
     :claim "COLLECT-MAX returns the greatest element")
  (expect-values '(3) (both-ways '(collect-max #Z(1 2 3)))))

(deftest collect-max-with-item
    (:suite collectors
     :claim "COLLECT-MAX returns the item that goes with the greatest number")
  (expect-values '(b) (both-ways '(collect-max #Z(1 3 2) #Z(a b c)))))

(deftest collect-max-of-nothing
    (:suite collectors
     :claim "COLLECT-MAX of nothing is NIL")
  (expect-values '(nil) (both-ways '(collect-max #Z()))))

(deftest collect-max-default
    (:suite collectors
     :claim "COLLECT-MAX takes a default")
  (expect-values '(4) (both-ways '(collect-max #Z() #Z(a b c) 4))))

(deftest collect-fn-sum
    (:suite collectors
     :claim "COLLECT-FN returns the last state")
  (expect-values '(6) (both-ways '(collect-fn t #'(lambda () 0) #'+ #Z(1 2 3)))))

(deftest collect-fn-typed
    (:suite collectors
     :claim "COLLECT-FN takes the type of its result")
  (expect-values '(6) (both-ways '(collect-fn 'integer #'(lambda () 0) #'+ #Z(1 2 3)))))

(deftest collect-fn-lambda
    (:suite collectors
     :claim "COLLECT-FN takes a lambda expression")
  (expect-values '(6)
                 (both-ways
                  '(collect-fn 'integer #'(lambda () 0) #'(lambda (x y) (+ x y)) #Z(1 2 3)))))

(deftest collect-fn-rest-arguments
    (:suite collectors
     :claim "COLLECT-FN takes a function with a rest parameter")
  (expect-values '(6)
                 (both-ways
                  '(collect-fn t #'(lambda () 0) #'(lambda (&rest args) (apply #'+ args))
                               #Z(1 2 3)))))

(deftest collect-fn-minus
    (:suite collectors
     :claim "COLLECT-FN passes the state first")
  (expect-values '(-6) (both-ways '(collect-fn t #'(lambda () 0) #'- #Z(1 2 3)))))

(deftest collect-fn-of-nothing
    (:suite collectors
     :claim "COLLECT-FN of nothing returns the initial state")
  (expect-values '(0) (both-ways '(collect-fn t #'(lambda () 0) #'+ #Z()))))

(deftest collect-fn-of-nothing-not-called
    (:suite collectors
     :claim "COLLECT-FN doesn't call its function for an empty series")
  (expect-values '(t) (both-ways '(collect-fn t #'(lambda () t) #'+ #Z()))))

(deftest collect-fn-two-values
    (:suite collectors
     :claim "COLLECT-FN returns two values from two inputs")
  (expect-values '((((c 3 2) (b 2 1) (a 1 0)) 3))
                 (both-ways
                  '(multiple-value-list
                    (collect-fn '(values list integer) #'(lambda () (values nil 0))
                                #'(lambda (a b x y) (values (cons (list x y b) a) (1+ b)))
                                #Z(a b c) #Z(1 2 3))))))

(deftest collect-fn-two-values-again
    (:suite collectors
     :claim "COLLECT-FN returns two values, in the original's second copy of this test")
  (expect-values '((((c 3 2) (b 2 1) (a 1 0)) 3))
                 (both-ways
                  '(multiple-value-list
                    (collect-fn '(values list integer) #'(lambda () (values nil 0))
                                #'(lambda (a b x y) (values (cons (list x y b) a) (1+ b)))
                                #Z(a b c) #Z(1 2 3))))))

(deftest collect-fn-encapsulated
    (:suite collectors
     :claim "COLLECT-FN keeps a variable that ENCAPSULATED binds around the loop")
  (expect-values '(66)
                 (both-ways
                  '(encapsulated #'(lambda (b) `(common-lisp:let ((xx 0)) ,b))
                                 (collect-fn t #'(lambda () 0)
                                             #'(lambda (sum x) (incf xx) (+ sum x xx))
                                             #Z(10 20 30))))))

(deftest collect-fn-encapsulated-two-values
    (:suite collectors
     :claim "ENCAPSULATED works for a COLLECT-FN with two values")
  (expect-values '((66 36000))
                 (both-ways
                  '(multiple-value-list
                    (encapsulated #'(lambda (b) `(common-lisp:let ((xx 0)) ,b))
                                  (collect-fn '(values t t) #'(lambda () (values 0 1))
                                              #'(lambda (sum prod x)
                                                  (incf xx)
                                                  (values (+ sum x xx) (* prod x xx)))
                                              #Z(10 20 30)))))))

(deftest collect-first-element
    (:suite collectors
     :claim "COLLECT-FIRST returns the first element")
  (expect-values '(a) (both-ways '(collect-first #Z(a b c)))))

(deftest collect-first-of-nothing
    (:suite collectors
     :claim "COLLECT-FIRST of nothing is NIL")
  (expect-values '(nil) (both-ways '(collect-first #Z()))))

(deftest collect-first-default
    (:suite collectors
     :claim "COLLECT-FIRST takes a default")
  (expect-values '(t) (both-ways '(collect-first #Z() 't))))

(deftest collect-first-stops-early
    (:suite collectors
     :claim "COLLECT-FIRST doesn't compute the elements after the first")
  (expect-values '(t) (both-ways '(collect-first (#Mcar #Z((t) (nil) 4))))))

(deftest collect-first-of-positions
    (:suite collectors
     :claim "COLLECT-FIRST works on POSITIONS")
  (expect-values '(1) (both-ways '(collect-first (positions (#Mplusp #Z(-3 1 -1 3 -2)))))))

(deftest collect-first-of-chosen
    (:suite collectors
     :claim "COLLECT-FIRST works on CHOOSE")
  (expect-values '(1) (both-ways '(collect-first (choose #Z(nil t nil) #Z(0 1 -1 3 -2))))))

(deftest collect-nth-element
    (:suite collectors
     :claim "COLLECT-NTH returns the element with that index")
  (expect-values '(b) (both-ways '(collect-nth 1 #Z(a b c)))))

(deftest collect-nth-of-nothing
    (:suite collectors
     :claim "COLLECT-NTH of nothing is NIL")
  (expect-values '(nil) (both-ways '(collect-nth 1 #Z()))))

(deftest collect-nth-default
    (:suite collectors
     :claim "COLLECT-NTH takes a default")
  (expect-values '(t) (both-ways '(collect-nth 1 #Z() 't))))

(deftest collect-nth-stops-early
    (:suite collectors
     :claim "COLLECT-NTH doesn't compute the elements after its own")
  (expect-values '(nil) (both-ways '(collect-nth 1 (#Mcar #Z((t) (nil) 4))))))

(deftest collect-and-last-value
    (:suite collectors
     :claim "COLLECT-AND returns the last element when none is NIL")
  (expect-values '(2) (both-ways '(collect-and #Z(1 2)))))

(deftest collect-and-stops-early
    (:suite collectors
     :claim "COLLECT-AND stops at the first NIL")
  (expect-values '(nil) (both-ways '(collect-and (#Mcar #Z((t) (nil) 4))))))

(deftest collect-and-of-nothing
    (:suite collectors
     :claim "COLLECT-AND of nothing is true")
  (expect-values '(t) (both-ways '(collect-and #Z()))))

(deftest collect-or-none
    (:suite collectors
     :claim "COLLECT-OR is NIL when every element is")
  (expect-values '(nil) (both-ways '(collect-or #Z(nil)))))

(deftest collect-or-stops-early
    (:suite collectors
     :claim "COLLECT-OR stops at the first element that isn't NIL")
  (expect-values '(t) (both-ways '(collect-or (#Mcar #Z((t) (nil) 4))))))

(deftest collect-or-of-nothing
    (:suite collectors
     :claim "COLLECT-OR of nothing is NIL")
  (expect-values '(nil) (both-ways '(collect-or #Z()))))
