;;;; kernel/tests/branches/library.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The branches of the module library that no other test reaches.
;;;; Covers library/collectors, library/special-forms, library/mapping, library/iteration,
;;;; library/alteration, library/scanners, library/gatherers, library/producing and
;;;; library/literals.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite library-branches
  :parent branches
  :documentation "The branches of the module library.")

;;; library/collectors

(deftest collect-each-type
    (:suite library-branches
     :claim "COLLECT makes each type of sequence, set and bag"
     :tags (collect))
  (dolist (type '(set ordered-set (set symbol) (ordered-set symbol)))
    (expect-equal (list type '(a b))
                  (list type (sort (both-ways `(collect ',type #Z(a b a))) #'string<))))
  (dolist (type '(bag (bag t) (bag (or symbol null))))
    (expect-equal (list type '(a a b))
                  (list type (sort (both-ways `(collect ',type #Z(a b a))) #'string<))))
  (dolist (type '(list (list) (list symbol) (list (or null symbol))))
    (expect-equal (list type '(a b a)) (list type (both-ways `(collect ',type #Z(a b a))))))
  (dolist (type '(string (string) (string 3) (string *) simple-string (simple-string 3)
                  base-string (base-string 3) simple-base-string (simple-base-string 3)))
    (expect-equal (list type "abc")
                  (list type (both-ways `(coerce (collect ',type #Z(#\a #\b #\c)) 'simple-string)))))
  (dolist (type '(bit-vector (bit-vector 3) simple-bit-vector (simple-bit-vector 3)
                  vector (vector *) (vector * *) (vector t *) (vector t 3) (vector integer)
                  (simple-vector 3) (simple-array * (3)) (simple-array t (3)) (array t (3))
                  (array * (*))))
    (expect-equal (list type '(1 0 1))
                  (list type (both-ways `(coerce (collect ',type #Z(1 0 1)) 'list)))))
  (expect-equal '(1 2) (both-ways '(let ((type 'vector)) (coerce (collect type #Z(1 2)) 'list))))
  (expect-equal '(1 2)
                (both-ways '(let ((type '(vector t 2))) (coerce (collect type #Z(1 2)) 'list)))))

(deftest collect-types-with-faults
    (:suite library-branches
     :claim "COLLECT and SCAN take a type of any length or rank, also a computed one, but not SEQUENCE"
     :tags (collect))
  (fixed-fault nil '(1 0 1) '(coerce (collect 'sequence #Z(1 0 1)) 'list)
               "COLLECT with the type SEQUENCE" :error 80)
  (dolist (type '(simple-vector (simple-vector) (simple-vector *)))
    (fixed-fault nil '(1 0 1) `(coerce (collect ',type #Z(1 0 1)) 'list)
                 "COLLECT with the type SIMPLE-VECTOR" :lisps '(:sbcl :cmu :ccl :ecl)))
  (fixed-fault nil '(1 0 1) '(coerce (collect '(array t 1) #Z(1 0 1)) 'list)
               "COLLECT with an array type of rank 1")
  ;; The expression (VECTOR T 3) reads like a type, and it's a vector.  CMUCL goes by the first.
  #-cmu
  (expect-equal 'refused
                (handler-case (optimized '(collect (vector t 3) #Z(1 0 1))) (error () 'refused)))
  (fixed-fault nil '(1 2) '(let ((v (collect (list 'vector t) #Z(1 2))))
                            (and (vectorp v) (coerce v 'list)))
               "a sequence type that a call of LIST computes")
  (fixed-fault nil '(1 2) '(collect (scan (list 'vector t) (vector 1 2)))
               "a sequence type that a call of LIST computes")
  (fixed-fault nil '(1 2) '(let* ((list 'vector) (v (collect list #Z(1 2))))
                            (and (vectorp v) (coerce v 'list)))
               "a sequence type that a call of LIST computes")
  (fixed-fault nil '(1 0 1) '(coerce (collect '(simple-array t 1) #Z(1 0 1)) 'list)
               "COLLECT with an array type of rank 1")
  (fixed-fault nil '(1 0 1) '(collect (scan '(array t 1) (vector 1 0 1)))
               "COLLECT with an array type of rank 1")
  (fixed-fault nil '(1 0 1) '(coerce (collect-append 'sequence #Z((1 0) (1))) 'list)
               "COLLECT with the type SEQUENCE" :error 80))

(deftest range-of-a-narrow-type
    (:suite library-branches
     :claim "a SCAN-RANGE needs only the numbers that it gives to be of its type"
     :tags (scan-range wider-number-type narrow-range-frag))
  (dolist (example '(((0 1 2) :upto 2 :type '(unsigned-byte 8))
                     ((0 1) :below 2 :type 'bit)
                     ((0 1 2) :below 3 :type '(mod 3))
                     ((254 255) :from 254 :upto 255 :type '(unsigned-byte 8))
                     ((2 1 0) :from 2 :downto 0 :by -1 :type '(unsigned-byte 8))
                     ((2 1) :from 2 :above 0 :by -1 :type '(integer 1 2))
                     ((0 1 2) :length 3 :type '(unsigned-byte 8))
                     ((255) :from 255 :length 1 :type '(unsigned-byte 8))
                     (() :length 0 :type '(unsigned-byte 8))
                     ((0 1) :upto 1 :type 'unsigned-byte)
                     ((0 1) :upto 1 :type '(unsigned-byte 64))
                     ((0.5 1.0) :from 0.5 :by 0.5 :upto 1.0 :type '(single-float 0.5 1.0))
                     ((0.5d0 1.0d0) :from 0.5d0 :by 0.5d0 :below 1.5d0 :type '(double-float 0.5d0))
                     ((1/2 3/2) :from 1/2 :upto 2 :type 'ratio)
                     ((1/2 1) :from 1/2 :by 1/2 :upto 1 :type '(rational 1/2 1))
                     ((0 1) :upto 1 :type '(real 0 1))))
    (destructuring-bind (value . arguments) example
      (fixed-fault nil value `(collect (scan-range ,@arguments))
                   "a SCAN-RANGE whose type leaves out a number beside the range" :lisps '(:sbcl))))
  (fixed-fault nil (list most-negative-fixnum (1+ most-negative-fixnum))
               '(collect (scan-range :from most-negative-fixnum :length 2 :type 'fixnum))
               "a SCAN-RANGE whose type leaves out a number beside the range" :lisps '(:sbcl))
  (fixed-fault nil (list most-positive-fixnum)
               '(collect (scan-range :from most-positive-fixnum :upto most-positive-fixnum :type 'fixnum))
               "a SCAN-RANGE whose type leaves out a number beside the range" :lisps '(:sbcl))
  (fixed-fault nil '(0 1)
               '(collect (subseries (scan-range :type '(unsigned-byte 8)) 0 2))
               "a SCAN-RANGE whose type leaves out a number beside the range" :lisps '(:sbcl))
  (fixed-fault nil (list most-positive-fixnum)
               `(collect (scan-range :from most-positive-fixnum :length 1
                                     :type '(integer 0 ,most-positive-fixnum)))
               "a SCAN-RANGE whose type leaves out a number beside the range" :lisps '(:sbcl)))

(deftest range-of-floats-from-an-integer
    (:suite library-branches
     :claim "a SCAN-RANGE gives numbers of its type also from the integer 0 that it starts from by default"
     :tags (scan-range number-of-type))
  (dolist (example '(((0.0 1.0 2.0) :upto 2 :type 'single-float)
                     ((0.0d0 1.0d0) :below 2 :type 'double-float)
                     ((1.0 0.0) :from 1 :by -1 :downto 0 :type '(single-float 0.0 1.0))
                     ((#c(0.0 0.0) #c(1.0 0.0)) :length 2 :type '(complex single-float))))
    (destructuring-bind (value . arguments) example
      (fixed-fault nil value `(collect (scan-range ,@arguments))
                   "a SCAN-RANGE of floats from an integer")))
  (dolist (example '(((0.0 1.0 2.0) single-float) ((0.0d0 1.0d0 2.0d0) double-float)))
    (destructuring-bind (value type) example
      (fixed-fault nil value
                   `(let ((type ',type)) (collect (scan-range :upto 2 :type type)))
                   "a SCAN-RANGE of floats from an integer")))
  (dolist (type '(fixnum integer rational real number (unsigned-byte 8)))
    (expect-equal (list type '(0 1 2))
                  (list type (both-ways `(let ((type ',type)) (collect (scan-range :upto 2 :type type)))))))
  (expect-equal '(1/2 3/2) (both-ways '(let ((type 'ratio)) (collect (scan-range :from 1/2 :upto 2 :type type)))))
  (fixed-fault nil '(0.0 1.0) '(collect (scan-range :upto 1 :type 'float))
               "a SCAN-RANGE of floats from an integer")
  (fixed-fault nil '(0.0 1.0) '(collect (scan-range :upto 1 :type '(float 0.0 1.0)))
               "a SCAN-RANGE of floats from an integer")
  ;; The first number is of the format, and that it's out of range doesn't matter here.
  (fixed-fault nil '() '(collect (scan-range :from 2 :upto 1 :type '(single-float 0.0 1.0)))
               "a SCAN-RANGE of floats from an integer" :lisps '(:sbcl)))

(deftest compiling-an-unoptimized-collect
    (:suite library-branches
     :claim "an unoptimized COLLECT compiles without a full warning"
     :tags (collect))
  (dolist (type '(() ('list) ('bag) ('set) ('ordered-set) ('vector)))
    (fixed-fault nil '(nil (1))
                 `(let ((*error-output* (make-broadcast-stream)))
                    (multiple-value-bind (function warnings failure)
                        (compile nil '(lambda () (collect ,@type #Z(1))))
                      (declare (ignore warnings))
                      (list failure (coerce (funcall function) 'list))))
                 "a warning for each unoptimized COLLECT" :lisps '(:sbcl))))

;;; library/special-forms

(deftest binding-shapes
    (:suite library-branches
     :claim "LET and LET* take a variable alone, in a list, or with a value"
     :tags (let let* normalize-pair))
  (dolist (form '((let (y (x #Z(1 2))) (list y (collect-sum x)))
                  (let ((x #Z(1 2)) (y)) (list y (collect-sum x)))
                  (let* (y (x #Z(1 2))) (list y (collect-sum x)))
                  (let* ((x #Z(1 2)) y) (list y (collect-sum x)))))
    (expect-equal (list form '(nil 3)) (list form (both-ways form))))
  (expect-equal '(1 nil) (both-ways '(let ((x 1) y) (list x y))))
  (expect-equal '(((1 2)) ((3 4)))
                (mapcar #'(lambda (pairs) (both-ways `(collect (mapping (((a b) (scan-alist ',pairs)))
                                                                 (list a b)))))
                        '(((1 . 2)) ((3 . 4)))))
  (dolist (form '((mapping (((a 3) (scan-alist '((1 . 2))))) a)
                  (mapping ((5 (scan-alist '((1 . 2))))) a)
                  (mapping (((a b) (scan-alist '((1 . 2))) 3)) a)))
    (expect-equal (list form 66) (list form (error-number form))))
  (dolist (form '((let ((:a 1) (y #Z(1 2))) (collect y))
                  (let (((a b) 5) (x #Z(1 2))) (collect x))
                  (let* ((5 5) (x #Z(1))) (collect x))
                  (multiple-value-bind ((a) b) #Z(1 2) (collect a))))
    (expect-equal (list form 66) (list form (error-number-when-optimized form)))))

(deftest assignment-of-results
    (:suite library-branches
     :claim "SETQ and MULTIPLE-VALUE-SETQ take what a series expression collects"
     :tags (my-multi-setq multiple-value-setq))
  (expect-equal '(3 1)
                (both-ways '(let ((y 0)) (let ((s #Z(1 2))) (setq y (collect-sum s)) (list y 1)))))
  (expect-equal '(3 3)
                (both-ways '(let ((y 0)) (list (let ((s #Z(1 2))) (setq y (collect-sum s))) y))))
  (expect-equal '(3 2)
                (both-ways '(let ((y 0) (z 0))
                             (let ((s #Z(1 2)))
                               (multiple-value-setq (y z) (values (collect-sum s) (collect-length s))))
                             (list y z))))
  (expect-equal '(1 1)
                (both-ways '(let ((x #Z(1 2)) (y 0) (z 0))
                             (multiple-value-setq (y z) (floor (collect-sum x) 2))
                             (list y z))))
  (expect-equal '(1) (both-ways '(let ((s #Z(1 2)) (q 0))
                                  (setq q (choose-if #'oddp s))
                                  (collect q)))))

(deftest assignment-with-an-epilogue
    (:suite library-branches
     :claim "MY-MULTI-SETQ assigns after the epilogue of a fragment that has one and no body"
     :tags (my-multi-setq))
  (let ((*renames* '()) (*graph* '()))
    (expect-equal '((print 1) (setq v a))
                  (epilog (my-multi-setq (list 'v)
                                         (fragment '() (list (port 'a)) '()
                                                   :epilog (list '(print 1)))
                                         '(setq v some-form)))))
  (let ((*renames* (list (cons 'v nil))) (*graph* '()))
    (let ((after (epilog (my-multi-setq (list 'v)
                                        (fragment '() (list (port 'a)) '()
                                                  :epilog (list '(print 1)))
                                        '(setq v some-form)))))
      (expect-equal '((print 1) setq a) (list (first after) (first (second after)) (third (second after)))))))

(deftest which-forms-give-series
    (:suite library-branches
     :claim "PRODUCES-OPTIMIZABLE-SERIES looks through macros, THE and VALUES"
     :tags (produces-optimizable-series))
  (eval '(defmacro scan-1 (x) `(scan-2 ,x)))
  (eval '(defmacro scan-2 (x) `(scan ,x)))
  (let ((*env* nil))
    (expect-equal '(t t t nil nil)
                  (mapcar #'(lambda (form) (not (null (produces-optimizable-series form))))
                          '((scan-1 x) (the series (scan x)) (values 1 (scan x)) (when x 1) x)))))

(deftest funcall-shapes
    (:suite library-branches
     :claim "FUNCALL works with a LAMBDA expression, a named function, a collector and a variable"
     :tags (funcall))
  (expect-equal 3 (both-ways '(funcall (lambda (x) (collect-sum x)) #Z(1 2))))
  (expect-equal 3 (both-ways '(funcall #'(lambda (x) (collect-sum x)) #Z(1 2))))
  (expect-equal '(1 2) (both-ways '(collect (funcall #'scan '(1 2)))))
  (expect-equal '((1 2) 3)
                (both-ways '(let ((f #'list) (x #Z(1 2))) (list (funcall f 1 2) (collect-sum x)))))
  (expect-equal t (both-ways '(let ((x (funcall (car (list #'list)) (scan '(1))))) (consp x))))
  (expect-equal 67 (error-number-when-optimized '(funcall (lambda (x y) (list (collect x) y)) #Z(1 2))))
  (fixed-fault nil 3 '(funcall #'collect-sum #Z(1 2)) "FUNCALL of a collector by name")
  (fixed-fault nil '((1 2) 3 2) '(list (funcall #'collect 'list #Z(1 2))
                                       (funcall #'collect-last #Z(1 3))
                                       (funcall #'(lambda (x) (funcall #'collect-length x)) #Z(a b)))
               "FUNCALL of a collector by name")
  ;; Another macro stays with Common Lisp's FUNCALL.  To run that is undefined: ECL crashes.
  (expect-equal '(cl:funcall #'and 1 2) (unoptimized '(macroexpand '(funcall #'and 1 2)))))

;;; library/mapping

(deftest mapped-lambda-lists
    (:suite library-branches
     :claim "MAP-FN takes a function with optional and rest parameters, and a function by any name"
     :tags (map-fn handle-fn-arg simple-quoted-lambda))
  (expect-equal '((1 5) (2 5))
                (both-ways '(collect (map-fn t #'(lambda (x &optional (y 5)) (list x y)) #Z(1 2)))))
  (expect-equal '((1) (2)) (both-ways '(collect (map-fn t (lambda (&rest x) x) #Z(1 2)))))
  (expect-equal '(1 2)
                (both-ways-after '(defun (setf second-of) (new old) (declare (ignore old)) new)
                                 '(collect (map-fn t #'(setf second-of) #Z(1 2) #Z(3 4)))))
  (dolist (function '((lambda ((x)) x) #'(lambda ((x)) x)))
    (expect-equal 'refused
                  (handler-case (optimized `(collect (map-fn t ,function #Z(1 2))))
                    (error () 'refused)))))

(deftest collect-fn-functions
    (:suite library-branches
     :claim "COLLECT-FN takes each kind of function, and functions with several values"
     :tags (collect-fn basic-collect-fn encapsulated))
  (both-ways '(defun two-zeros () (values 0 0)))
  (both-ways '(defun add-and-take (a b x) (values (+ a x) (- b x))))
  (dolist (form '((collect-fn t #'(lambda () 0) #'(lambda (a b) (+ a b)) #Z(1 2))
                  (let ((f #'+)) (collect-fn t (lambda () 0) f #Z(1 2)))
                  (let ((i (lambda () 0))) (collect-fn t i #'+ #Z(1 2)))
                  (collect-fn 'integer #'two-zeros #'+ #Z(1 2))
                  (encapsulated (lambda (b) `(progn ,b)) (collect-fn t (lambda () 0) #'+ #Z(1 2)))))
    (expect-equal (list form 3) (list form (both-ways form))))
  (dolist (functions '((#'two-zeros #'add-and-take)
                       ((lambda () (values 0 0)) (lambda (a b x) (values (+ a x) (- b x))))))
    (expect-equal '(3 -3)
                  (both-ways `(multiple-value-list
                               (collect-fn '(values t t) ,@functions #Z(1 2)))))))

(deftest mapping-over-too-few-values
    (:suite library-branches
     :claim "MAPPING of two variables over an operator with one output isn't possible"
     :tags (mapping forcel))
  (expect-equal 60 (error-number-when-optimized
                    '(collect (mapping (((a b c) (scan-alist '((1 . 2) (3 . 4))))) (list a b c)))))
  (expect-equal 60 (error-number-when-optimized
                    '(collect (mapping (((a b) (series 1)) (c #Z(1 2))) (list a b c))))))

;;; library/alteration

(deftest where-an-alterable-output-comes-from
    (:suite library-branches
     :claim "FIND-ALTER-FORM and FIND-ALTER-FORMS follow a copied output back to the alterable one"
     :tags (find-alter-form find-alter-forms))
  (flet ((copy-of (variable output)
           (let* ((in (port variable)) (copy (port 'c))
                  (to (fragment (list in) (list copy) '())))
             (setf (prolog to) (makeprolog (list (list 'setq 'c variable))))
             (+dflow output in)
             copy)))
    (let* ((output (port 'a)) (from (fragment '() (list output) '())))
      (setf (alterable from) '((a (setf a *alt*))))
      (expect-equal '((a (setf a *alt*))) (find-alter-forms output))
      (expect-equal '((a (setf a *alt*))) (find-alter-forms (copy-of 'b output)))
      (expect-equal '(setf a *alt*) (find-alter-form output))
      (expect-equal '(setf a *alt*) (find-alter-form (copy-of 'b output)))
      (expect-equal '(setf a *alt*) (find-alter-form (copy-of 'c output))))
    (let ((alone (port 'q)))
      (fragment (list (port 'z)) (list alone) '())
      (expect-equal nil (find-alter-form alone)))))

(deftest alteration-through-other-forms
    (:suite library-branches
     :claim "ALTER reaches the list through VALUES, THE, SETQ and transducers that keep elements"
     :tags (alter))
  (dolist (example '(((4 5 3) (alter (values (scan l)) #Z(4 5)))
                     ((4 5 3) (alter (the (series integer) (scan l)) #Z(4 5)))
                     ((4 5 3) (let ((x 0)) (setq x (scan l)) (alter x #Z(4 5))))
                     ((4 5 3) (let* ((x (scan l)) (y x)) (alter y #Z(4 5))))
                     ((4 2 5) (let* ((x (scan l)) (y (choose-if #'oddp x))) (alter y #Z(4 5))))
                     ((4 5 3) (let* ((x (scan l)) (y (cotruncate x #Z(7 8)))) (alter y #Z(4 5))))))
    (destructuring-bind (value form) example
      (expect-equal (list form value) (list form (both-ways `(let ((l (list 1 2 3))) ,form l)))))))

;;; library/scanners

(deftest scan-each-type
    (:suite library-branches
     :claim "SCAN takes each type of sequence, constant or not, and empty ones"
     :tags (scan scan* null-scan))
  (dolist (form '((scan '(array * (3)) #(1 2 3)) (scan '(array t (3)) #(1 2 3))
                  (scan '(simple-array t (*)) #(1 2 3)) (scan 'sequence '(1 2 3))
                  (scan 'sequence #(1 2 3)) (scan '(vector * 3) (vector 1 2 3))
                  (scan '(vector t 3) (vector 1 2 3)) (scan (vector 1 2 3))
                  (scan 'list '(1 2 3)) (scan '#(1 2 3)) (scan '(1 2 3))
                  (scan (list* 1 2 '(3))) (scan (list* '(1 2 3))) (scan (copy-seq (list 1 2 3)))
                  (scan (copy-seq (vector 1 2 3))) (scan (collect #Z(1 2 3)))))
    (expect-equal (list form '(1 2 3)) (list form (both-ways `(collect ,form)))))
  (dolist (form '((scan '()) (scan 'list '()) (scan 'vector #()) (scan "") (scan #())
                  (scan '(vector t 0) #()) (scan '(vector t 0) (vector))))
    (expect-equal (list form '()) (list form (both-ways `(collect ,form)))))
  (expect-equal '(1 2 3 4) (both-ways '(collect (scan '(array t (2 2)) #2A((1 2) (3 4))))))
  (dolist (form '((scan "abc") (scan '(string 3) "abc") (scan '(string *) "abc")))
    (expect-equal (list form '(#\a #\b #\c)) (list form (both-ways `(collect ,form)))))
  (expect-equal '(1 0 1) (both-ways '(collect (scan #*101))))
  (expect-equal '((1 3) (2 4))
                (both-ways '(collect (mapping (((a b) (scan-multiple 'sequence #(1 2) '(3 4))))
                                      (list a b)))))
  (expect-equal '(0 1 2) (both-ways '(let ((type 'integer)) (collect (scan-range :upto 2 :type type)))))
  (expect-equal '(1 2)
                (both-ways '(let ((v (make-array 3 :fill-pointer 2 :initial-contents '(1 2 3))))
                             (collect (scan 'vector v)))))
  (fixed-fault nil '(1 2)
               '(let ((v (make-array 3 :fill-pointer 2 :initial-contents '(1 2 3))))
                 (collect (scan v)))
               "SCAN of a vector with a fill pointer"))

;;; library/gatherers

(deftest gatherer-that-goes-on-after-its-input
    (:suite library-branches
     :claim "a gatherer also does what its collector does before the first element and after the last"
     :tags (gatherer gathererify gatherer-with-ends goes-beyond-input-p))
  (dolist (example '(((1 2 5) (1 2) (catenate x #Z(5)))
                     ((5) () (catenate x #Z(5)))
                     ((4 1 2 5 6) (1 2) (catenate #Z(4) x #Z(5 6)))
                     ((4 5 6) () (catenate #Z(4) x #Z(5 6)))
                     ((4) () (catenate #Z(4) x))
                     ((1 2 5 6 9) (2 6) (mingle x #Z(1 5 9) #'<))))
    (destructuring-bind (value elements series) example
      (fixed-fault nil value
                   `(let ((g (gatherer (lambda (x) (collect ,series)))))
                      ,@(mapcar #'(lambda (element) `(next-out g ,element)) elements)
                      (result-of g))
                   "a gatherer of a collector that goes on after its input")))
  (expect-equal '(4 1 2)
                (both-ways '(let ((g (gatherer (lambda (x) (collect (catenate #Z(4) x))))))
                             (next-out g 1) (next-out g 2)
                             (result-of g))))
  (fixed-fault nil 1
               '(let ((g (gatherer (lambda (x) (collect-nth 1 (catenate #Z(4) x #Z(5)))))))
                 (next-out g 1) (next-out g 2)
                 (result-of g))
               "gatherers of collectors that end early")
  (fixed-fault nil '((4 1 2 5) 3 (4 5))
               '(multiple-value-list
                 (fgathering ((a (lambda (x) (collect (catenate #Z(4) x #Z(5)))))
                              (b collect-sum)
                              (c (lambda (x) (collect (catenate #Z(4) x #Z(5))))))
                   (dolist (i '(1 2)) (fgather-next a i) (fgather-next b i))))
               "a gatherer of a collector that goes on after its input")
  ;; This one does nothing before it reads its input.
  (fixed-fault nil -7
               '(let ((g (gatherer (lambda (x)
                                     (declare (type series x))
                                     (producing ((sum 0)) ((in x) element)
                                       (loop
                                         (tagbody
                                            (setq element (next-in in
                                                            (setq sum (- sum))
                                                            (terminate-producing)))
                                            (setq sum (+ sum element)))))))))
                 (next-out g 3) (next-out g 4)
                 (result-of g))
               "a gatherer of a collector that goes on after its input"))

(deftest gatherers-that-end-early
    (:suite library-branches
     :claim "a gatherer ignores what it gets once its collector has its result"
     :tags (gatherer gathering gathererify))
  (dolist (example '((nil (collect (subseries x 0 0))) ((2) (collect (subseries x 1 2)))
                     ((1) (collect (until-if #'evenp x)))
                     (((1 . 4) (2 . 5)) (collect (map-fn t #'cons x #Z(4 5))))))
    (fixed-fault nil (first example)
                 `(let ((g (gatherer (lambda (x) ,(second example)))))
                    (next-out g 1) (next-out g 2) (next-out g 3)
                    (result-of g))
                 "gatherers of collectors that end early"))
  (fixed-fault nil '(1 (1 2 3) (1))
               '(multiple-value-list
                 (gathering ((a collect-first) (b collect)
                             (c (lambda (x) (collect (until-if #'evenp x)))))
                   (dolist (i '(1 2 3)) (next-out a i) (next-out b i) (next-out c i))))
               "gatherers of collectors that end early"))

(deftest gatherers-with-local-declarations
    (:suite library-branches
     :claim "GATHERLET takes collectors of a type that no first value has"
     :tags (gatherlet gatherlet-1))
  (expect-equal 2
                (both-ways '(gatherlet ((g (lambda (x)
                                             (declare (type (series function) x))
                                             (collect-fn 'function (lambda () #'car)
                                                         (lambda (old new) (declare (ignore old)) new)
                                                         x))))
                             (next-out g #'cdr)
                             (funcall (result-of g) '(1 . 2)))))
  (expect-equal '(1 2)
                (both-ways '(gatherlet ((g collect-sum) (h collect-max))
                             (next-out g 1) (next-out h 2)
                             (list (result-of g) (result-of h))))))

;;; library/producing

(deftest producing-assignments
    (:suite library-branches
     :claim "PRODUCING takes several assignments in one SETQ, and assignments to an input"
     :tags (producing protect-from-setq basic-prod-form->frag-body))
  (dolist (example '((((1) (2) (3)) (((in #Z(1 2 3)) x y)
                                     (setq x (next-in in (terminate-producing)))
                                     (setq y x x (list y))
                                     (next-out out x)))
                     ((2 3 4) (((in #Z(1 2 3)))
                               (setq in (next-in in (terminate-producing)))
                               (setq in (+ in 1))
                               (next-out out in)))
                     (((2 1) (4 3)) (((in #Z(1 2 3)) x)
                                     again
                                     (setq x (next-in in (terminate-producing)))
                                     (if (evenp x) (go again))
                                     (setq in (+ x 1))
                                     (next-out out (list in x))))
                     ((6 8 11) (((n 5) (in #Z(1 2 3)) x)
                                (setq x (next-in in (terminate-producing)))
                                (setq n (+ x n))
                                (next-out out n)))
                     ((4 4 4 4) (((in #Z(1 2 3)))
                                 (next-out out 4)
                                 (setq in (next-in in (terminate-producing)))))
                     ((1) (() (next-out out 1) (terminate-producing)))))
    (destructuring-bind (value (inputs . body)) example
      (expect-equal (list body value)
                    (list body (both-ways `(collect (producing (out) ,inputs
                                                     (loop (tagbody ,@body))))))))))

(deftest producing-over-outer-variables
    (:suite library-branches
     :claim "PRODUCING can read and assign a variable from outside"
     :tags (producing optimize-producing))
  (expect-equal '((6 8 11) 11)
                (both-ways '(let ((k 5) (s #Z(1 2 3)))
                             (list (collect (producing (out) ((in s) x)
                                              (loop (tagbody
                                                       (setq x (next-in in (terminate-producing)))
                                                       (setq k (+ x k))
                                                       (next-out out k)))))
                                   k))))
  (expect-equal '((1 2 3) 3)
                (both-ways '(let ((k 5) (s #Z(1 2 3)))
                             (list (collect (producing (out) ((in s) x)
                                              (loop (tagbody
                                                       (setq x (next-in in (terminate-producing)))
                                                       (setq k x)
                                                       (next-out out x)))))
                                   k)))))

(deftest producing-with-two-outputs
    (:suite library-branches
     :claim "PRODUCING can give two outputs, and an outer variable a value"
     :tags (producing))
  (expect-equal '((1 2 3) (1 4 9))
                (both-ways '(multiple-value-bind (a b)
                             (producing (out more) ((in #Z(1 2 3)) x)
                               (declare (propagate-alterability in out))
                               (loop (tagbody
                                        (setq x (next-in in (terminate-producing)))
                                        (next-out more (* x x))
                                        (next-out out x))))
                             (list (collect a) (collect b)))))
  (expect-equal 6
                (both-ways '(producing ((sum 0)) ((in #Z(1 2 3)) x)
                             (loop (tagbody
                                      (setq x (next-in in (terminate-producing)))
                                      (setq sum (+ sum x)))))))
  (expect-equal '(1 1)
                (both-ways '(let ((x (producing (out more) ()
                                       (loop (tagbody (next-out out 1) (next-out more 2))))))
                             (collect (subseries x 0 2))))))

(deftest producing-declarations
    (:suite library-branches
     :claim "PRODUCING takes declarations of its outputs, and refuses alterability from no series input"
     :tags (producing non-opt-producing))
  (dolist (declaration '((type (series integer) out)
                         (type (or (series integer) (series symbol)) out)
                         (type (or null (series integer)) out)
                         (propagate-alterability in out)))
    (expect-equal (list declaration '(1 2 3))
                  (list declaration
                        (both-ways `(collect (producing (out) ((in #Z(1 2 3)) x)
                                               (declare ,declaration)
                                               (loop (tagbody
                                                        (setq x (next-in in (terminate-producing)))
                                                        (next-out out x)))))))))
  (fixed-fault nil '(1 2 3)
               '(collect (producing (out) ((in #Z(1 2 3)) x)
                          (declare (propagate-alterability other out))
                          (loop (tagbody
                                   (setq x (next-in in (terminate-producing)))
                                   (next-out out x)))))
               "PRODUCING that passes on the alterability of no input" :error 81)
  (fixed-fault nil '(1 2 3)
               '(collect (producing (out) ((in #Z(1 2 3)) x)
                          (declare (propagate-alterability x out))
                          (loop (tagbody
                                   (setq x (next-in in (terminate-producing)))
                                   (next-out out x)))))
               "PRODUCING that passes on the alterability of no input" :error 81)
  ;; An output that isn't there is ignored.
  (expect-equal '(1 2 3)
                (both-ways '(collect (producing (out) ((in #Z(1 2 3)) x)
                                       (declare (propagate-alterability in other))
                                       (loop (tagbody
                                                (setq x (next-in in (terminate-producing)))
                                                (next-out out x))))))))

(deftest producing-malformed
    (:suite library-branches
     :claim "PRODUCING refuses each malformed use of NEXT-IN and NEXT-OUT"
     :tags (validate-producing))
  (dolist (example '((75 (setq x (next-in in (terminate-producing)) in (list x)) (next-out out x))
                     (75 (setq x (next-in (car in) (terminate-producing))) (next-out out x))
                     (75 (setq x (next-in other (terminate-producing))) (next-out out x))
                     (75 (setq x (next-in in (terminate-producing)))
                      (setq x (next-in in (terminate-producing)))
                      (next-out out x))
                     (76 (setq x (next-in in (terminate-producing))) (next-out out x 5))
                     (76 (setq x (next-in in (terminate-producing))) (next-out out x) (next-out out x))))
    (destructuring-bind (number . body) example
      (expect-equal (list body number)
                    (list body (error-number `(producing (out) ((in #Z(1 2)) x)
                                                (loop (tagbody ,@body)))))))))

(deftest producing-inputs-in-step
    (:suite library-branches
     :claim "an input that PRODUCING reads first is on-line, if it ends the form, and so are others right after it"
     :tags (producing next-in))
  (flet ((violation (statements &optional (inputs '((in x))))
           ;; The value of a map over a series and what PRODUCING makes of the same one, and
           ;; the number of what SERIES reports about that.
           `(progn (setf *last-series-error* nil)
                   (list (eval '(let ((x (scan '(1 2 3))) (z (scan '(0 10))))
                                 (collect (map-fn t #'+ x
                                           (producing (y) (,@inputs (n 0) d (e 0))
                                             (loop (tagbody ,@statements
                                                            (next-out y (+ e (* 10 d))))))))))
                         (second *last-series-error*)))))
    (fixed-fault nil '((11 22 33) nil)
                 (violation '((setq d (next-in in (terminate-producing)))))
                 "PRODUCING whose first inputs are off-line")
    (fixed-fault nil '((11 32) nil)
                 (violation '((setq d (next-in in (terminate-producing)))
                                  (setq e (next-in more (terminate-producing))))
                                '((in x) (more z)))
                 "PRODUCING whose first inputs are off-line")
    ;; Something comes before these, or they do something else at the end.
    (dolist (statements '(((setq n (1+ n)) (setq d (next-in in (terminate-producing))))
                          (again (setq d (next-in in (terminate-producing)))
                           (if (minusp d) (go again)))
                          ((setq d (next-in in (setq n 1) (terminate-producing))))))
      (expect-equal '((11 22 33) 23) (optimized (violation statements))))))
