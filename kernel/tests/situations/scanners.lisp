;;;; kernel/tests/situations/scanners.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The scanners, each in every situation that applies to it.
;;;; Covers the module library, in library/scanners.  See ../support.lisp for the situations.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite scanners-situations
  :parent situations
  :documentation "The scanners, each in every situation.")

(deftest scan-situations
    (:suite scanners-situations
     :claim "SCAN gives the elements of a sequence, in each situation that applies"
     :tags (scan))
  (in-situation :no-element nil '(collect (scan '())))
  (in-situation :one-element '(a) '(collect (scan '(a))))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '(a b) '(collect (until #Z(nil nil t) (scan '(a b c)))))
  (in-situation :declared-type '(1 2)
                '(let ((x (scan 'vector #(1 2))))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(a b c) '(collect (catenate (scan '(a b)) (scan '(c))))))

(deftest scan-multiple-situations
    (:suite scanners-situations
     :claim "SCAN-MULTIPLE scans sequences together, as long as the first, in each situation"
     :tags (scan-multiple))
  (in-situation :no-element '(nil nil)
                '(multiple-value-bind (x y) (scan-multiple 'list '() '())
                   (list (collect x) (collect y))))
  (in-situation :one-element '((a) (1))
                '(multiple-value-bind (x y) (scan-multiple 'list '(a) '(1))
                   (list (collect x) (collect y))))
  (in-situation :lengths '((a b) (1 2))
                '(multiple-value-bind (x y) (scan-multiple 'list '(a b) '(1 2 3))
                   (list (collect x) (collect y))))
  (in-situation :early-end '((a . 1))
                '(collect (until #Z(nil t)
                                 (multiple-value-bind (x y) (scan-multiple 'list '(a b) '(1 2))
                                   (map-fn t #'cons x y)))))
  (in-situation :declared-type '((2 3) (1 2))
                '(multiple-value-bind (x y) (scan-multiple 'list '(2 3) '(1 2))
                   (declare (type (series integer) x y))
                   (list (collect x) (collect y))))
  (in-situation :off-line '(a b 1 2)
                '(multiple-value-bind (x y) (scan-multiple 'list '(a b) '(1 2))
                   (collect (catenate x y)))))

(deftest scan-range-situations
    (:suite scanners-situations
     :claim "SCAN-RANGE counts, in each situation that applies"
     :tags (scan-range))
  (in-situation :no-element nil '(collect (scan-range :from 1 :upto 0)))
  (in-situation :one-element '(1) '(collect (scan-range :from 1 :upto 1)))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '(5 7) '(collect (until #Z(nil nil t) (scan-range :from 5 :by 2))))
  (in-situation :declared-type '(0 1 2)
                '(let ((x (scan-range :below 3 :type 'fixnum)))
                   (declare (type (series fixnum) x))
                   (collect x)))
  (in-situation :off-line '(0 1 3 2)
                '(collect (catenate (scan-range :below 2) (scan-range :from 3 :by -1 :downto 2)))))

(deftest scan-sublists-situations
    (:suite scanners-situations
     :claim "SCAN-SUBLISTS gives the tails of a list, in each situation that applies"
     :tags (scan-sublists))
  (in-situation :no-element nil '(collect (scan-sublists '())))
  (in-situation :one-element '((a)) '(collect (scan-sublists '(a))))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '((a b c) (b c))
                '(collect (until #Z(nil nil t) (scan-sublists '(a b c)))))
  (in-situation :declared-type '((a b) (b))
                '(let ((x (scan-sublists '(a b))))
                   (declare (type (series list) x))
                   (collect x)))
  (in-situation :off-line '((a b) (b) (c))
                '(collect (catenate (scan-sublists '(a b)) (scan-sublists '(c))))))

(deftest scan-lists-of-lists-situations
    (:suite scanners-situations
     :claim "SCAN-LISTS-OF-LISTS gives every node of a tree, in each situation that applies"
     :tags (scan-lists-of-lists))
  (in-situation :no-element '(nil) '(collect (scan-lists-of-lists nil)))
  (in-situation :one-element '(a) '(collect (scan-lists-of-lists 'a)))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '((a (b)) a)
                '(collect (until #Z(nil nil t) (scan-lists-of-lists '(a (b))))))
  (in-situation :declared-type '((1 2) 1 2)
                '(let ((x (scan-lists-of-lists '(1 2))))
                   (declare (type (series t) x))
                   (collect x)))
  (in-situation :off-line '((a) a (b) b)
                '(collect (catenate (scan-lists-of-lists '(a)) (scan-lists-of-lists '(b))))))

(deftest scan-lists-of-lists-fringe-situations
    (:suite scanners-situations
     :claim "SCAN-LISTS-OF-LISTS-FRINGE gives the leaves of a tree, in each situation"
     :tags (scan-lists-of-lists-fringe))
  (in-situation :no-element '(nil) '(collect (scan-lists-of-lists-fringe nil)))
  (in-situation :one-element '(a) '(collect (scan-lists-of-lists-fringe '((a)))))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '(a b)
                '(collect (until #Z(nil nil t) (scan-lists-of-lists-fringe '(a (b c))))))
  (in-situation :declared-type '(1 2 3)
                '(let ((x (scan-lists-of-lists-fringe '(1 (2 3)))))
                   (declare (type (series t) x))
                   (collect x)))
  (in-situation :off-line '(a b c)
                '(collect (catenate (scan-lists-of-lists-fringe '(a (b)))
                                    (scan-lists-of-lists-fringe '((c)))))))

(deftest scan-alist-situations
    (:suite scanners-situations
     :claim "SCAN-ALIST gives the keys and the values of an alist, in each situation"
     :tags (scan-alist))
  (in-situation :no-element '(nil nil)
                '(multiple-value-bind (k v) (scan-alist '()) (list (collect k) (collect v))))
  (in-situation :one-element '((a) (1))
                '(multiple-value-bind (k v) (scan-alist '((a . 1))) (list (collect k) (collect v))))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '(a) '(collect (until #Z(nil t) (scan-alist '((a . 1) (b . 2))))))
  (in-situation :declared-type 3
                '(multiple-value-bind (k v) (scan-alist '((a . 1) (b . 2)))
                   (declare (type (series integer) v) (ignore k))
                   (collect-sum v)))
  (in-situation :off-line '(a b 1 2)
                '(multiple-value-bind (k v) (scan-alist '((a . 1) (b . 2)))
                   (collect (catenate k v)))))

(deftest scan-plist-situations
    (:suite scanners-situations
     :claim "SCAN-PLIST gives the indicators and the values of a plist, in each situation"
     :tags (scan-plist))
  (in-situation :no-element '(nil nil)
                '(multiple-value-bind (k v) (scan-plist '()) (list (collect k) (collect v))))
  (in-situation :one-element '((a) (1))
                '(multiple-value-bind (k v) (scan-plist '(a 1)) (list (collect k) (collect v))))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '(a) '(collect (until #Z(nil t) (scan-plist '(a 1 b 2)))))
  (in-situation :declared-type 3
                '(multiple-value-bind (k v) (scan-plist '(a 1 b 2))
                   (declare (type (series integer) v) (ignore k))
                   (collect-sum v)))
  (in-situation :off-line '(a b 1 2)
                '(multiple-value-bind (k v) (scan-plist '(a 1 b 2))
                   (collect (catenate k v)))))

(deftest scan-hash-situations
    (:suite scanners-situations
     :claim "SCAN-HASH gives the keys and the values of a hash table, in each situation"
     :tags (scan-hash))
  (in-situation :no-element '(nil nil)
                '(multiple-value-bind (k v) (scan-hash (make-hash-table))
                   (list (collect k) (collect v))))
  (in-situation :one-element '((a) (1))
                '(multiple-value-bind (k v) (scan-hash (collect-hash #Z(a) #Z(1)))
                   (list (collect k) (collect v))))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end 1
                '(collect-length (until #Z(nil t) (scan-hash (collect-hash #Z(a b) #Z(1 2))))))
  (in-situation :declared-type 3
                '(multiple-value-bind (k v) (scan-hash (collect-hash #Z(a b) #Z(1 2)))
                   (declare (type (series integer) v) (ignore k))
                   (collect-sum v)))
  (in-situation :off-line '(a 1)
                '(multiple-value-bind (k v) (scan-hash (collect-hash #Z(a) #Z(1)))
                   (collect (catenate k v)))))

(deftest scan-symbols-situations
    (:suite scanners-situations
     :claim "SCAN-SYMBOLS gives the symbols of a package, in each situation that applies"
     :tags (scan-symbols))
  (in-situation :no-element nil
                '(let ((p (make-package "SERIES-KERNEL-TESTS-EMPTY" :use '())))
                   (unwind-protect (collect (scan-symbols p))
                     (delete-package p))))
  (in-situation :one-element '("X")
                '(let ((p (make-package "SERIES-KERNEL-TESTS-ONE" :use '())))
                   (intern "X" p)
                   (unwind-protect (collect (map-fn t #'symbol-name (scan-symbols p)))
                     (delete-package p))))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end 1 '(collect-length (until #Z(nil t) (scan-symbols :common-lisp))))
  (in-situation :declared-type t
                '(let ((x (scan-symbols)))
                   (declare (type (series symbol) x))
                   (collect-or (map-fn 'boolean (lambda (s) (eq s 'collect)) x))))
  (in-situation :off-line 2
                '(let ((p (make-package "SERIES-KERNEL-TESTS-TWICE" :use '())))
                   (intern "X" p)
                   (unwind-protect (collect-length (catenate (scan-symbols p) (scan-symbols p)))
                     (delete-package p)))))

(deftest scan-fn-situations
    (:suite scanners-situations
     :claim "SCAN-FN repeats a step until a test holds, in each situation that applies"
     :tags (scan-fn))
  (in-situation :no-element nil '(collect (scan-fn t (lambda () '()) #'cdr #'null)))
  (in-situation :one-element '((a)) '(collect (scan-fn t (lambda () '(a)) #'cdr #'null)))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '(1 2)
                '(collect (until #Z(nil nil t) (scan-fn 'integer (lambda () 1) #'1+))))
  (in-situation :declared-type '(3 2 1)
                '(let ((x (scan-fn 'integer (lambda () 3) #'1- #'zerop)))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(2 1 1)
                '(collect (catenate (scan-fn 'integer (lambda () 2) #'1- #'zerop)
                                    (scan-fn 'integer (lambda () 1) #'1- #'zerop)))))

(deftest scan-fn-inclusive-situations
    (:suite scanners-situations
     :claim "SCAN-FN-INCLUSIVE gives the element that ends it too, in each situation"
     :tags (scan-fn-inclusive))
  (does-not-apply :no-element "It always gives the element for which the test holds.")
  (in-situation :one-element '(nil)
                '(collect (scan-fn-inclusive t (lambda () '()) #'cdr #'null)))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '(3 2)
                '(collect (until #Z(nil nil t)
                                 (scan-fn-inclusive 'integer (lambda () 3) #'1- #'zerop))))
  (in-situation :declared-type '(2 1 0)
                '(let ((x (scan-fn-inclusive 'integer (lambda () 2) #'1- #'zerop)))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(1 0 0)
                '(collect (catenate (scan-fn-inclusive 'integer (lambda () 1) #'1- #'zerop)
                                    (scan-fn-inclusive 'integer (lambda () 0) #'1- #'zerop)))))

(deftest scan-file-situations
    (:suite scanners-situations
     :claim "SCAN-FILE reads the objects in a file, in each situation that applies"
     :tags (scan-file))
  (in-situation :no-element nil
                '(progn (delete-test-file)
                        (collect-file test-file #Z())
                        (collect (scan-file test-file))))
  (in-situation :one-element '(a)
                '(progn (delete-test-file)
                        (collect-file test-file #Z(a))
                        (collect (scan-file test-file))))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '(a b)
                '(progn (delete-test-file)
                        (collect-file test-file #Z(a b c))
                        (collect (until #Z(nil nil t) (scan-file test-file)))))
  (fixed-fault :declared-type '(1 2)
                '(progn (delete-test-file)
                        (collect-file test-file #Z(1 2))
                        (let ((x (scan-file test-file)))
                          (declare (type (series integer) x))
                          (collect x)))
                "readers of files and streams with a declared type" :lisps '(:sbcl :cmu :ecl))
  (in-situation :off-line '(a a)
                '(progn (delete-test-file)
                        (collect-file test-file #Z(a))
                        (collect (catenate (scan-file test-file) (scan-file test-file))))))

(deftest scan-stream-situations
    (:suite scanners-situations
     :claim "SCAN-STREAM reads the objects in a stream, in each situation that applies"
     :tags (scan-stream))
  (in-situation :no-element nil
                '(with-input-from-string (s "") (collect (scan-stream s))))
  (in-situation :one-element '(5)
                '(with-input-from-string (s "5") (collect (scan-stream s))))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '(1 2)
                '(with-input-from-string (s "1 2 3")
                   (collect (until #Z(nil nil t) (scan-stream s)))))
  (fixed-fault :declared-type '(1 2)
                '(with-input-from-string (s "1 2")
                   (let ((x (scan-stream s)))
                     (declare (type (series integer) x))
                     (collect x)))
                "readers of files and streams with a declared type" :lisps '(:sbcl :cmu :ecl))
  (in-situation :off-line '(1 2 3 4)
                '(with-input-from-string (s "1 2")
                   (with-input-from-string (r "3 4")
                     (collect (catenate (scan-stream s) (scan-stream r)))))))
