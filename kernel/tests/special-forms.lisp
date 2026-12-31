;;;; kernel/tests/special-forms.lisp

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

;;;; Alterability, LET and its relatives, functions on series, ITERATE, PRODUCING and FUNCALL.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite special-forms
  :parent kernel
  :documentation "Alterability, LET and its relatives, functions on series, ITERATE, PRODUCING and FUNCALL.")

(deftest to-alter-one-input
    (:suite special-forms
     :claim "TO-ALTER makes a mapped series alterable")
  (expect-values '(((a b c) nil (a b c) ((a) (b) (c))))
                 (both-ways
                  '(let* ((lst (list 'a 'b 'c))
                          (l (scan-sublists lst))
                          (e (to-alter (#Mcar l) #'(lambda (new parent) (rplaca parent new)) l)))
                     (list (collect e) (alter e (#Mlist e)) (collect e) lst)))))

(deftest to-alter-two-inputs
    (:suite special-forms
     :claim "TO-ALTER passes further series to its function")
  (expect-values '((12 13 14))
                 (both-ways
                  '(let* ((lst (list 1 2 3))
                          (l (scan-sublists lst))
                          (e
                           (to-alter (#Mcar l)
                                     #'(lambda (new parent num) (rplaca parent (+ new num))) l
                                     (series 10))))
                     (alter e (#M1+ e))
                     lst))))

(deftest let-star-later-uses-earlier
    (:suite special-forms
     :claim "LET* lets a series use the one before it")
  (expect-values '(((a (a)) (b (b)) (c (c))))
                 (both-ways
                  '(let* ((x #Z(a b c)) (xx (#Mlist x)))
                     (collect (#Mlist x xx))))))

(deftest let-star-same-name-twice
    (:suite special-forms
     :claim "LET* can bind one name twice")
  (expect-values '(((a) (b) (c)))
                 (both-ways
                  '(let* ((x #Z(a b c)) (x (#Mlist x)))
                     (collect x)))))

(deftest let-binds-in-parallel
    (:suite special-forms
     :claim "LET evaluates its values before it binds")
  (expect-values '(((a (9)) (b (9)) (c (9))))
                 (both-ways
                  '(let ((x 9))
                     (let ((x #Z(a b c)) (xx (series (list x))))
                       (collect (#Mlist x xx)))))))

(deftest let-without-bindings
    (:suite special-forms
     :claim "LET works without bindings")
  (expect-values '((a b c))
                 (both-ways
                  '(let ()
                     (collect #Z(a b c))))))

(deftest let-star-mixed-values
    (:suite special-forms
     :claim "LET* binds series and other values together")
  (expect-values '((3 (a b c) (a b c)))
                 (both-ways
                  '(let* ((e 3) (f #Z(a b c)) (g (collect f)) (h (collect #Z(a b c))))
                     (list e g h)))))

(deftest let-value-used-twice
    (:suite special-forms
     :claim "a collected value can be used twice in a body")
  (expect-values '((1 2 3))
                 (both-ways
                  '(let ((x (collect #Z(1 2 3))))
                     (list x)
                     x))))

(deftest let-empty
    (:suite special-forms
     :claim "LET with nothing in it returns NIL")
  (expect-values '(nil) (both-ways '(let ()))))

(deftest bind-two-series
    (:suite special-forms
     :claim "MULTIPLE-VALUE-BIND binds two series")
  (expect-values '(((a 1) (b 2)))
                 (both-ways
                  '(multiple-value-bind (key value)
                       (scan-alist '((a . 1) (b . 2)))
                     (collect (#Mlist key value))))))

(deftest let-binds-first-series-only
    (:suite special-forms
     :claim "LET binds only the first of two series")
  (expect-values '((a b))
                 (both-ways
                  '(let ((key (scan-alist '((a . 1) (b . 2)))))
                     (collect key)))))

(deftest constant-expression-as-series
    (:suite special-forms
     :claim "SERIES takes any expression")
  (expect-values '(((b . 6) (a . 6))) (both-ways '(collect-alist #Z(a b) (series (* 2 3))))))

(deftest series-evaluates-once
    (:suite special-forms
     :claim "SERIES evaluates its argument once")
  (expect-values '(((b . 2) (a . 2)))
                 (both-ways
                  '(let ((x 1))
                     (collect-alist #Z(a b) (series (setq x (1+ x))))))))

(deftest map-reader-then-sum
    (:suite special-forms
     :claim "#M works inside a collector")
  (expect-values '(3) (both-ways '(collect-sum (#Mcar #Z((1) (2)))))))

(deftest map-lambda-then-sum
    (:suite special-forms
     :claim "#M of a lambda expression works inside a collector")
  (expect-values '(6) (both-ways '(collect-sum (#M(lambda (x) (* 2 x)) #Z(1 2))))))

(deftest map-with-side-effect
    (:suite special-forms
     :claim "a side effect in a mapped function happens for each element")
  (expect-values '(((a 2) (b 3)))
                 (both-ways
                  '(let ((x 1))
                     (collect (#M(lambda (y) (list y (setq x (1+ x)))) #Z(a b)))))))

(deftest series-side-effect-happens-once
    (:suite special-forms
     :claim "a side effect in the argument of SERIES happens once")
  (expect-values '(((a 2) (b 2)))
                 (both-ways
                  '(let ((x 1))
                     (collect (#Mlist #Z(a b) (series (setq x (1+ x)))))))))

(deftest map-if-over-two
    (:suite special-forms
     :claim "#M of an IF reads two series")
  (expect-values '((0 nil 2))
                 (both-ways
                  '(collect
                    (#M(lambda (x y)
                         (if (plusp x)
                             y))
                     #Z(10 -11 12) (scan-range))))))

(deftest choose-from-range
    (:suite special-forms
     :claim "CHOOSE takes its elements from a range")
  (expect-values '((0 2)) (both-ways '(collect (choose (#Mplusp #Z(10 -11 12)) (scan-range))))))

(deftest map-of-do-loop
    (:suite special-forms
     :claim "#M can hold a DO loop")
  (expect-values '((1 3))
                 (both-ways
                  '(let ((z #Z(1 2)))
                     (collect
                      (#M(lambda (z)
                           (do ((x 1 (1+ x))
                                (sum 0 (+ sum x)))
                               ((> x z) sum)))
                       z))))))

(deftest map-of-nested-collect
    (:suite special-forms
     :claim "#M can hold a COLLECT over each element")
  (expect-values '(((1 2) (3 4)))
                 (both-ways
                  '(let ((z #Z((1 2) (3 4))))
                     (collect (#M(lambda (x) (collect (scan x))) z))))))

(deftest defun-with-documentation
    (:suite special-forms
     :claim "an optimizable function can have a docstring before its declarations")
  (expect-values '(((a b c)))
                 (both-ways-after
                  '(defun foo (list)
                     "doc"
                     (declare (optimizable-series-function))
                     (#Mcar (scan list)))
                  '(list (collect (foo '((a) (b) (c))))))))

(deftest defun-with-type-declaration
    (:suite special-forms
     :claim "an optimizable function can declare the type of an argument")
  (expect-values '(((a b c)))
                 (both-ways-after
                  '(defun foo02 (v)
                     (declare (optimizable-series-function)
                              ((vector *) v))
                     "doc"
                     (#Mcar (scan 'vector v)))
                  '(list (collect (foo02 '#((a) (b) (c))))))))

(deftest defun-optional-argument
    (:suite special-forms
     :claim "an optimizable function can have an optional argument")
  (expect-values '(((4 5 6) (2 3 4)))
                 (both-ways-after
                  '(defun foo1 (list &optional (plus 1))
                     (declare (optimizable-series-function))
                     (#M(lambda (x) (+ x plus)) (scan list)))
                  '(list (collect (foo1 '(1 2 3) 3)) (collect (foo1 '(1 2 3)))))))

(deftest defun-supplied-p
    (:suite special-forms
     :claim "an optimizable function can ask whether an argument was supplied")
  (expect-values '((((1 t) (2 t) (3 t)) ((1 nil) (2 nil) (3 nil))))
                 (both-ways-after
                  '(defun foo2 (list &optional (plus 1 p?))
                     (declare (ignore plus)
                              (optimizable-series-function))
                     (#M(lambda (x) (list x p?)) (scan list)))
                  '(list (collect (foo2 '(1 2 3) 3)) (collect (foo2 '(1 2 3)))))))

(deftest defun-collector
    (:suite special-forms
     :claim "an optimizable function can be a collector")
  (expect-values '(12)
                 (both-ways-after
                  '(defun foo3 (numbers)
                     (declare (optimizable-series-function))
                     (collect-sum (#M1+ numbers)))
                  '(foo3
                    (mapping ((x (scan '(1 2 3))))
                      (1+ x))))))

(deftest defun-element-type
    (:suite special-forms
     :claim "SERIES-ELEMENT-TYPE names the element type of an argument")
  (expect-values '((nil 2))
                 (both-ways-after
                  '(defun my-collect-last (items &optional (default nil))
                     (declare (optimizable-series-function))
                     (collect-fn '(series-element-type items) #'(lambda () default)
                                 #'(lambda (old new) (declare (ignore old)) new) items))
                  '(list (my-collect-last #Z()) (my-collect-last #Z(1 2))))))

(deftest defun-element-type-of-unknown
    (:suite special-forms
     :claim "SERIES-ELEMENT-TYPE of an unknown variable does no harm")
  (expect-values '((nil 2))
                 (both-ways-after
                  '(defun my-collect-last2 (items &optional (default nil))
                     (declare (optimizable-series-function))
                     (collect-fn '(series-element-type foo) #'(lambda () default)
                                 #'(lambda (old new) (declare (ignore old)) new) items))
                  '(list (my-collect-last2 #Z()) (my-collect-last2 #Z(1 2))))))

(deftest values-of-two-collectors
    (:suite special-forms
     :claim "two collectors over one series return two values")
  (expect-values '(((a b) (b a)))
                 (both-ways
                  '(multiple-value-list
                    (let ((x #Z(a b)))
                      (values (collect x) (collect 'bag x)))))))

(deftest map-reader-two-values
    (:suite special-forms
     :claim "#2M returns a series for each of two values")
  (expect-values '(((x :internal) (y :internal)))
                 (both-ways
                  '(multiple-value-bind (a b)
                       (#2M(lambda (x)
                             (let ((*package* (find-package :series-kernel/tests)))
                               (intern (string x))))
                        #Z(x y))
                     (collect (#Mlist a b))))))

(deftest alter-chosen
    (:suite special-forms
     :claim "ALTER changes the elements that CHOOSE-IF keeps")
  (expect-values '((1 2 3))
                 (both-ways
                  '(let ((v (list 1 -2 3)))
                     (let ((x (choose-if #'minusp (scan v))))
                       (alter x (#M- x)))
                     v))))

(deftest alter-from-range
    (:suite special-forms
     :claim "ALTER takes its new values from a series")
  (expect-values '((0 1 2))
                 (both-ways
                  '(let ((x (list 'a 'b 'c)))
                     (alter (scan x) (scan-range))
                     x))))

(deftest iterate-two-series
    (:suite special-forms
     :claim "ITERATE runs its body for the side effects")
  (expect-values '(((0) (1) (2)))
                 (both-ways
                  '(let ((x '((a) (b) (c))))
                     (iterate ((a (scan x)) (b (scan-range)))
                       (setf (car a) b))
                     x))))

(deftest alter-leaves-series-alone
    (:suite special-forms
     :claim "ALTER changes the list and not the series that was scanned")
  (expect-values '((1 2))
                 (both-ways
                  '(let ((e (scan (list 1 2))))
                     (alter e (#M1+ e))
                     (collect e)))))

(deftest two-unrelated-sums
    (:suite special-forms
     :claim "two series of different lengths can be summed in one LET")
  (expect-values '((6 9))
                 (both-ways
                  '(let ((x #Z(1 2 3)) (y #Z(4 5)))
                     (list (collect-sum x) (collect-sum y))))))

(deftest two-unrelated-sums-in-list
    (:suite special-forms
     :claim "two series expressions can stand in one call")
  (expect-values '((6 9)) (both-ways '(list (collect-sum #Z(1 2 3)) (collect-sum #Z(4 5))))))

(deftest producing-transducer
    (:suite special-forms
     :claim "PRODUCING reads one series and makes another")
  (expect-values '((1 2))
                 (both-ways
                  '(collect
                    (producing (y)
                        ((x #Z((1) (2))) (item nil))
                      (loop
                       (tagbody
                         (setq item (next-in x (terminate-producing)))
                         (next-out y (car item)))))))))

(deftest producing-collector-with-declarations
    (:suite special-forms
     :claim "PRODUCING returns a value, and takes declarations")
  (expect-values '(5)
                 (both-ways
                  '(producing ((number 0))
                       ((numbers #Z(1 2)) (num 0))
                     (declare ((series integer) numbers)
                              (integer number num))
                     (loop
                      (tagbody
                        (setq num (next-in numbers (terminate-producing)))
                        (setq num (1+ num))
                        (setq number (+ number num))))))))

(deftest producing-value-and-series
    (:suite special-forms
     :claim "PRODUCING returns a value and a series together")
  (expect-values '((5 (2 3)))
                 (both-ways
                  '(multiple-value-bind (sum y)
                       (producing ((number 0) y)
                           ((numbers #Z(1 2)) num)
                         (loop
                          (tagbody
                            (setq num (next-in numbers (terminate-producing)))
                            (setq num (1+ num))
                            (setq number (+ number num))
                            (next-out y num))))
                     (list sum (collect y))))))

(deftest producing-with-go
    (:suite special-forms
     :claim "PRODUCING can jump over its output")
  (expect-values '((5 (3)))
                 (both-ways
                  '(multiple-value-bind (sum y)
                       (producing ((number 0) y)
                           ((numbers #Z(1 2)) num)
                         (loop
                          (tagbody
                            (setq num (next-in numbers (terminate-producing)))
                            (setq num (1+ num))
                            (if (evenp num)
                                (go j))
                            (next-out y num)
                           j
                            (setq number (+ number num)))))
                     (list sum (collect y))))))

(deftest producing-side-effect
    (:suite special-forms
     :claim "PRODUCING can be used for a side effect alone")
  (expect-values '((2 1))
                 (both-ways
                  '(let ((list nil))
                     (producing ((x nil))
                         ((numbers #Z(1 2)) num)
                       (loop
                        (tagbody
                          (setq num (next-in numbers (terminate-producing)))
                          (push num list))))
                     list))))

(deftest producing-list
    (:suite special-forms
     :claim "PRODUCING can build a list")
  (expect-values '((1 2))
                 (both-ways
                  '(nreverse
                    (producing ((list nil))
                        ((items #Z(1 2)) item)
                      (declare (list list))
                      (loop
                       (tagbody
                         (setq item (next-in items (terminate-producing)))
                         (setq list (cons item list)))))))))

(deftest producing-scanner
    (:suite special-forms
     :claim "PRODUCING can make a series without reading one")
  (expect-values '((1 2))
                 (both-ways
                  '(collect
                    (producing (items)
                        ((list '(1 2)) item)
                      (loop
                       (tagbody
                         (if (endp list)
                             (terminate-producing))
                         (setq item (car list))
                         (setq list (cdr list))
                         (next-out items item))))))))

(deftest producing-catenate
    (:suite special-forms
     :claim "PRODUCING can read two series one after the other")
  (expect-values '((1 2 4 5))
                 (both-ways
                  '(collect
                    (producing (items)
                        ((nitems1 #Z(1 2)) (nitems2 #Z(3 4)) (done nil) item)
                      (loop
                       (tagbody
                         (if done
                             (go d))
                         (setq item (next-in nitems1 (setq done t) (go d)))
                         (go f)
                        d
                         (setq item (next-in nitems2 (terminate-producing)))
                         (setq item (1+ item))
                        f
                         (next-out items item))))))))

(deftest producing-split
    (:suite special-forms
     :claim "PRODUCING can write two series")
  (expect-values '((4 -6))
                 (both-ways
                  '(multiple-value-bind (x+ x-)
                       (producing (nitems1 nitems2)
                           ((items #Z(1 -2 3 -4)) (pred #'plusp) item)
                         (loop
                          (tagbody
                            (setq item (next-in items (terminate-producing)))
                            (if (not (funcall pred item))
                                (go d))
                            (next-out nitems1 item)
                            (go f)
                           d
                            (next-out nitems2 item)
                           f)))
                     (list (collect-sum x+) (collect-sum x-))))))

(deftest producing-choose
    (:suite special-forms
     :claim "PRODUCING can skip elements")
  (expect-values '((1 3))
                 (both-ways
                  '(collect
                    (producing (items)
                        ((nitems #Z(1 -2 3)) item)
                      (declare (type (series integer) nitems))
                      (loop
                       (tagbody
                        l
                         (setq item (next-in nitems (terminate-producing)))
                         (if (not (plusp item))
                             (go l))
                         (next-out items item))))))))

(deftest producing-alterable
    (:suite special-forms
     :claim "PROPAGATE-ALTERABILITY lets ALTER through PRODUCING")
  (expect-values '(((1 2 3) nil (1 2 3) (2 3 4)))
                 (both-ways
                  '(let* ((lst (list 1 2 3))
                          (e
                           (producing (items)
                               ((nitems (scan lst)) item)
                             (declare (type (series integer) nitems)
                                      (propagate-alterability nitems items))
                             (loop
                              (tagbody
                               l
                                (setq item (next-in nitems (terminate-producing)))
                                (if (not (plusp item))
                                    (go l))
                                (next-out items item))))))
                     (list (collect e) (alter e (#M1+ e)) (collect e) lst)))))

(deftest producing-alterable-chosen
    (:suite special-forms
     :claim "PROPAGATE-ALTERABILITY works when elements are skipped")
  (expect-values '((2 3 -3 5))
                 (both-ways
                  '(let* ((lst (list 1 2 -3 4))
                          (y
                           (producing (items)
                               ((nitems (scan lst)) item)
                             (declare (type (series integer) nitems)
                                      (propagate-alterability nitems items))
                             (loop
                              (tagbody
                               l
                                (setq item (next-in nitems (terminate-producing)))
                                (if (not (plusp item))
                                    (go l))
                                (next-out items item))))))
                     (alter y (#M1+ y))
                     lst))))

(deftest producing-without-series
    (:suite special-forms
     :claim "PRODUCING can loop without any series")
  (expect-values '(3)
                 (both-ways
                  '(let ((x '(1 2 3)))
                     (producing ((xx nil))
                         nil
                       (loop
                        (tagbody
                          (setq xx
                                  (if (null x)
                                      (terminate-producing)
                                      (pop x))))))))))

(deftest encapsulated-in-macro
    (:suite special-forms
     :claim "a macro can build its own ENCAPSULATED")
  (expect-values '(3)
                 (both-ways-after
                  '(defmacro rcount (items)
                     (let ((counter (gensym)))
                       `(encapsulated #'(lambda (body) (list 'let '((,counter 0)) body))
                                      (collect-fn 'fixnum #'(lambda () 0)
                                                  #'(lambda (count x)
                                                      (declare (ignore count x))
                                                      (incf ,counter))
                                                  ,items))))
                  '(rcount #Z(1 2 3)))))

(deftest funcall-ordinary-lambda
    (:suite special-forms
     :claim "FUNCALL of a lambda expression works on ordinary values")
  (expect-values '(((4)))
                 (both-ways
                  '(funcall
                    #'(lambda (x)
                        (let ((z (list x)))
                          (list z)))
                    4))))

(deftest funcall-collector
    (:suite special-forms
     :claim "FUNCALL of a lambda expression can collect")
  (expect-values '((a b c))
                 (both-ways '(funcall #'(lambda (x) (nreverse (collect 'bag x))) #Z(a b c)))))

(deftest funcall-map-and-collect
    (:suite special-forms
     :claim "FUNCALL of a lambda expression can map and collect")
  (expect-values '(((a) (b) (c)))
                 (both-ways '(funcall #'(lambda (x) (collect (#Mlist x))) #Z(a b c)))))

(deftest funcall-on-line-then-off-line
    (:suite special-forms
     :claim "FUNCALL can use one input whole and choose from the other")
  (expect-values '(((a b c) (1 3)))
                 (both-ways
                  '(funcall #'(lambda (x y) (list (collect x) (collect (choose (#Mplusp y) y))))
                            #Z(a b c) #Z(1 -2 3)))))

(deftest funcall-off-line-then-on-line
    (:suite special-forms
     :claim "FUNCALL can choose from one input and use the other whole")
  (expect-values '(((1 3) (a b c)))
                 (both-ways
                  '(funcall #'(lambda (x y) (list (collect (choose (#Mplusp y) y)) (collect x)))
                            #Z(a b c) #Z(1 -2 3)))))

(deftest funcall-mingle-then-catenate
    (:suite special-forms
     :claim "FUNCALL can hold MINGLE inside CATENATE")
  (expect-values '((1 1 2 3 3 4 0))
                 (both-ways
                  '(collect
                    (funcall #'(lambda (x y z) (catenate (mingle x y #'<) z)) #Z(1 2 4) #Z(1 3 3)
                             #Z(0))))))

(deftest expand-keys-beside-values
    (:suite special-forms
     :claim "one of two scanned series can be expanded while the other is collected")
  (expect-values '(((2 4) (nil nil k1 nil k2 nil nil nil)))
                 (both-ways
                  '(multiple-value-bind (a b)
                       (scan-plist '(k1 2 k2 4))
                     (list (collect b)
                           (collect (expand (series nil nil t nil t nil nil nil t) a nil)))))))

(deftest funcall-unused-expand
    (:suite special-forms
     :claim "an unused EXPAND inside FUNCALL does no harm")
  (expect-values '((2 4))
                 (both-ways
                  '(collect
                    (funcall
                     #'(lambda (x)
                         (multiple-value-bind (a b)
                             (scan-plist x)
                           (expand #Z(nil nil t nil t nil nil nil t) a nil)
                           b))
                     '(k1 2 k2 4))))))

(deftest funcall-catenate-mapped
    (:suite special-forms
     :claim "FUNCALL can join a mapped series with another")
  (expect-values '(((1) (2) (3) 5 6))
                 (both-ways
                  '(collect (funcall #'(lambda (x) (catenate (#Mlist x) #Z(5 6))) #Z(1 2 3))))))

(deftest funcall-catenate-chosen
    (:suite special-forms
     :claim "FUNCALL can join a chosen series with another")
  (expect-values '((1 3 5 6))
                 (both-ways
                  '(collect
                    (funcall #'(lambda (x) (catenate (choose (#Mplusp x) x) #Z(5 6)))
                             #Z(1 -2 3))))))

(deftest funcall-choose-from-split
    (:suite special-forms
     :claim "FUNCALL can choose from a part of a split")
  (expect-values '((2 4))
                 (both-ways
                  '(collect
                    (funcall #'(lambda (x) (choose-if #'evenp (split-if x #'plusp)))
                             #Z(1 2 -2 3 4))))))

(deftest funcall-map-over-split
    (:suite special-forms
     :claim "FUNCALL can map over a part of a split")
  (expect-values '(((1) (2) (3) (4)))
                 (both-ways
                  '(collect
                    (funcall #'(lambda (x) (#Mlist (split-if x #'plusp))) #Z(1 2 -2 3 4))))))

(deftest choose-values-beside-keys
    (:suite special-forms
     :claim "one of two scanned series can be chosen from while the other is collected")
  (expect-values '(((k1 k2) (1)))
                 (both-ways
                  '(multiple-value-bind (a b)
                       (scan-plist '(k1 1 k2 -2))
                     (list (collect a) (collect (choose-if #'plusp b)))))))

(deftest funcall-unused-choice
    (:suite special-forms
     :claim "a collected value that isn't used does no harm inside FUNCALL")
  (expect-values '((k1 k2))
                 (both-ways
                  '(collect
                    (funcall
                     #'(lambda (x)
                         (multiple-value-bind (a b)
                             (scan-plist x)
                           (collect (choose-if #'plusp b))
                           a))
                     '(k1 1 k2 -2))))))

(deftest funcall-sets-outer-variable
    (:suite special-forms
     :claim "a series function can set a variable outside it")
  (expect-values '((((k1) (k2)) (1)))
                 (both-ways
                  '(let (z)
                     (list
                      (collect
                       (funcall
                        #'(lambda (x)
                            (multiple-value-bind (a b)
                                (scan-plist x)
                              (setq z (collect 'bag (choose-if #'plusp b)))
                              (#Mlist a)))
                        '(k1 1 k2 -2)))
                      z)))))

(deftest funcall-cotruncate-chosen
    (:suite special-forms
     :claim "COTRUNCATE works on a chosen series inside FUNCALL")
  (expect-values '(((1 3) (a b)))
                 (both-ways
                  '(multiple-value-bind (a b)
                       (funcall #'(lambda (x y) (cotruncate (choose (#Mplusp x) x) (scan y)))
                                #Z(1 -2 3) '(a b c))
                     (list (collect a) (collect b))))))

(deftest funcall-cotruncate-chosen-again
    (:suite special-forms
     :claim "COTRUNCATE works on a chosen series, in the original's second copy of this test")
  (expect-values '(((1 3) (a b)))
                 (both-ways
                  '(multiple-value-bind (a b)
                       (funcall #'(lambda (x y) (cotruncate (choose (#Mplusp x) x) (scan y)))
                                #Z(1 -2 3) '(a b c))
                     (list (collect a) (collect b))))))

(deftest scan-backquoted-list
    (:suite special-forms
     :claim "SCAN works on a backquoted list, before a function that isn't about series")
  (expect-values '((cond :inherited))
                 (both-ways
                  '(multiple-value-list
                    (let ((strings (choose-if #'stringp (scan `(1 2 ,(symbol-name 'cond) 4)))))
                      (find-symbol (collect-first strings)))))))

(deftest defun-off-line-input
    (:suite special-forms
     :claim "an optimizable function can return two values and declare an off-line input")
  (expect-values '(((6 7) (3 7) (1 3)))
                 (both-ways-after
                  '(defun weighted-sum (numbers weights)
                     (declare (optimizable-series-function 2)
                              (off-line-port weights))
                     (values (collect-sum numbers) (collect-sum (#M* numbers weights))))
                  '(list (multiple-value-list (weighted-sum #Z(1 2 3) #Z(3 2)))
                         (multiple-value-list (weighted-sum #Z(1 2) #Z(3 2)))
                         (multiple-value-list (weighted-sum #Z(1) #Z(3 2)))))))

(deftest defun-argument-used-twice
    (:suite special-forms
     :claim "an argument that isn't a series is evaluated once when it is used twice")
  (expect-values '((3 6))
                 (both-ways-after
                  '(defun non-series-used-twice (x)
                     (declare (optimizable-series-function))
                     (let ((s (scan-range)))
                       (scan (list (collect-nth x s) (+ x (collect-nth x s))))))
                  '(collect (non-series-used-twice (1+ 2))))))

(deftest defun-rebinds-argument
    (:suite special-forms
     :claim "an optimizable function can bind its argument again under the same name")
  (expect-values '((1 2 3))
                 (both-ways-after
                  '(defun baz (items)
                     (declare (optimizable-series-function))
                     (let ((items items))
                       (collect items)))
                  '(baz #Z(1 2 3)))))

(deftest set-outer-from-inner
    (:suite special-forms
     :claim "a variable outside can be set from a collector inside")
  (expect-values '(3)
                 (both-ways
                  '(let ((z -1))
                     (let ((e #Z(1 2 3)))
                       (setq z (collect-last e))
                       z)))))

(deftest last-of-mapped-side-effects
    (:suite special-forms
     :claim "COLLECT-LAST runs every side effect before it")
  (expect-values '((a b c))
                 (both-ways
                  '(let ((x (list 1 2 3)))
                     (collect-last
                      (#M(lambda (x y) (list (setf (car x) y))) (scan-sublists x) #Z(a b c d)))
                     x))))

(deftest first-chosen-pair
    (:suite special-forms
     :claim "COLLECT-FIRST finds the first element that passes")
  (expect-values '((a . b))
                 (both-ways
                  '(collect-first
                    (choose-if #'(lambda (x) (and (car x) (cdr x)))
                               #Z((a) (nil . b) (a . b) (c)))))))

(deftest scan-one-list-twice
    (:suite special-forms
     :claim "one list can be scanned twice side by side")
  (expect-values '(((1 1) (2 2) (3 3) (4 4)))
                 (both-ways
                  '(let ((l (car '((1 2 3 4)))))
                     (collect (#Mlist (scan l) (scan l)))))))

(deftest iterate-pushes
    (:suite special-forms
     :claim "ITERATE can push onto a variable")
  (expect-values '((2 1))
                 (both-ways
                  '(let ((x nil))
                     (iterate ((y #Z(1 2)))
                       (push y x))
                     x))))
