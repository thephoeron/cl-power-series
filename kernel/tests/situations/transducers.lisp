;;;; kernel/tests/situations/transducers.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The transducers, each in every situation that applies to it.
;;;; Covers the module library, in library/transducers.  See ../support.lisp for the situations.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite transducers-situations
  :parent situations
  :documentation "The transducers, each in every situation.")

(deftest previous-situations
    (:suite transducers-situations
     :claim "PREVIOUS delays a series, in each situation that applies"
     :tags (previous))
  (in-situation :no-element nil '(collect (previous #Z())))
  (in-situation :one-element '(z) '(collect (previous #Z(a) 'z)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(z a) '(collect (until #Z(nil nil t) (previous #Z(a b c) 'z))))
  (in-situation :declared-type '(0 0 1)
                '(let ((x (previous #Z(1 2 3) 0 2)))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(z a z c)
                '(collect (catenate (previous #Z(a b) 'z)
                                    (previous (choose #Z(t nil t) #Z(c b d)) 'z)))))

(deftest latch-situations
    (:suite transducers-situations
     :claim "LATCH changes the elements after a number of them, in each situation that applies"
     :tags (latch))
  (in-situation :no-element nil '(collect (latch #Z())))
  (in-situation :one-element '(a) '(collect (latch #Z(a))))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(nil b)
                '(collect (until #Z(nil nil t) (latch #Z(nil b c) :after 1 :post 'z))))
  (in-situation :declared-type '(0 0 3)
                '(let ((x (latch #Z(1 2 3) :after 2 :pre 0)))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(a nil c nil)
                '(collect (catenate (latch #Z(a b)) (latch (choose #Z(t nil t) #Z(c b d)))))))

(deftest until-situations
    (:suite transducers-situations
     :claim "UNTIL ends series at the first true element of another, in each situation"
     :tags (until))
  (in-situation :no-element nil '(collect (until #Z() #Z(a b))))
  (in-situation :one-element '(a) '(collect (until #Z(nil) #Z(a))))
  (in-situation :lengths '((a b) (1 2))
                '(multiple-value-bind (x y) (until #Z(nil nil nil t) #Z(a b c d) #Z(1 2))
                   (list (collect x) (collect y))))
  (in-situation :early-end '(a) '(collect (until #Z(nil nil t) (until #Z(nil t) #Z(a b c)))))
  (in-situation :declared-type '(1 2)
                '(let ((x (until #Z(nil nil t) #Z(1 2 3))))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(a c)
                '(collect (until (choose #Z(t nil t t) #Z(nil t nil t))
                                 (choose #Z(t nil t) #Z(a b c))))))

(deftest until-if-situations
    (:suite transducers-situations
     :claim "UNTIL-IF ends series at the first element that passes a test, in each situation"
     :tags (until-if))
  (in-situation :no-element nil '(collect (until-if #'evenp #Z())))
  (in-situation :one-element '(1) '(collect (until-if #'evenp #Z(1))))
  (in-situation :lengths '((1 3) (a b))
                '(multiple-value-bind (x y) (until-if #'evenp #Z(1 3 5 6) #Z(a b))
                   (list (collect x) (collect y))))
  (in-situation :early-end '(1)
                '(collect (until #Z(nil t) (until-if #'evenp #Z(1 3 4)))))
  (in-situation :declared-type '(1 3)
                '(let ((x (until-if #'evenp #Z(1 3 4 5))))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(1 5)
                '(collect (until-if #'evenp (choose #Z(t nil t t) #Z(1 2 5 6))))))

(deftest cotruncate-situations
    (:suite transducers-situations
     :claim "COTRUNCATE ends series with the shortest, in each situation that applies"
     :tags (cotruncate))
  (in-situation :no-element '(nil nil)
                '(multiple-value-bind (x y) (cotruncate #Z() #Z(1 2))
                   (list (collect x) (collect y))))
  (in-situation :one-element '((a) (1))
                '(multiple-value-bind (x y) (cotruncate #Z(a) #Z(1))
                   (list (collect x) (collect y))))
  (in-situation :lengths '((a b) (1 2) (x y))
                '(multiple-value-bind (x y z) (cotruncate #Z(a b c) #Z(1 2) #Z(x y z w))
                   (list (collect x) (collect y) (collect z))))
  (in-situation :early-end '((a) (1))
                '(multiple-value-bind (x y) (cotruncate (until #Z(nil t) #Z(a b)) #Z(1 2))
                   (list (collect x) (collect y))))
  (in-situation :declared-type 3
                '(multiple-value-bind (x y) (cotruncate #Z(1 2 3) #Z(a b))
                   (declare (type (series integer) x) (ignore y))
                   (collect-sum x)))
  (in-situation :off-line '((a c) (1 2))
                '(multiple-value-bind (x y) (cotruncate (choose #Z(t nil t) #Z(a b c)) #Z(1 2 3))
                   (list (collect x) (collect y)))))

(deftest choose-situations
    (:suite transducers-situations
     :claim "CHOOSE keeps the elements beside true ones, in each situation that applies"
     :tags (choose))
  (in-situation :no-element nil '(collect (choose #Z() #Z())))
  (in-situation :one-element '(a) '(collect (choose #Z(t) #Z(a))))
  (in-situation :lengths '(a) '(collect (choose #Z(t nil) #Z(a b c))))
  (in-situation :early-end '(a) '(collect (until #Z(nil t) (choose #Z(t nil t) #Z(a b c)))))
  (in-situation :declared-type '(1 3)
                '(let ((x (choose #Z(t nil t) #Z(1 2 3))))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(a)
                '(collect (choose (choose #Z(t nil t) #Z(t t nil)) #Z(a b)))))

(deftest choose-if-situations
    (:suite transducers-situations
     :claim "CHOOSE-IF keeps the elements that pass a test, in each situation that applies"
     :tags (choose-if))
  (in-situation :no-element nil '(collect (choose-if #'evenp #Z())))
  (in-situation :one-element '(2) '(collect (choose-if #'evenp #Z(2))))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(2) '(collect (until #Z(nil t) (choose-if #'evenp #Z(1 2 3 4)))))
  (in-situation :declared-type '(2 4)
                '(let ((x (choose-if #'evenp #Z(1 2 3 4))))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(4) '(collect (choose-if #'evenp (choose #Z(t nil t) #Z(1 2 4))))))

(deftest expand-situations
    (:suite transducers-situations
     :claim "EXPAND puts elements beside true ones, in each situation that applies"
     :tags (expand))
  (in-situation :no-element nil '(collect (expand #Z() #Z(a))))
  (in-situation :one-element '(a) '(collect (expand #Z(t) #Z(a))))
  (in-situation :lengths '(nil a nil) '(collect (expand #Z(nil t nil t) #Z(a))))
  (in-situation :early-end '(z a) '(collect (until #Z(nil nil t) (expand #Z(nil t t) #Z(a b) 'z))))
  (in-situation :declared-type '(0 1)
                '(let ((x (expand #Z(nil t) #Z(1) 0)))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(a nil)
                '(collect (expand (choose #Z(t nil t) #Z(t t nil)) (choose #Z(t nil) #Z(a b))))))

(deftest mask-situations
    (:suite transducers-situations
     :claim "MASK is true at the given positions, in each situation that applies"
     :tags (mask))
  (in-situation :no-element '(nil nil) '(collect (subseries (mask #Z()) 0 2)))
  (in-situation :one-element '(nil t nil) '(collect (subseries (mask #Z(1)) 0 3)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(t nil) '(collect (until #Z(nil nil t) (mask #Z(0 2)))))
  (in-situation :declared-type '(t nil t)
                '(let ((x (mask #Z(0 2))))
                   (declare (type (series boolean) x))
                   (collect (subseries x 0 3))))
  (in-situation :off-line '(t nil nil t)
                '(collect (subseries (mask (choose #Z(t nil t) #Z(0 1 3))) 0 4))))

(deftest positions-situations
    (:suite transducers-situations
     :claim "POSITIONS gives the numbers of the true elements, in each situation that applies"
     :tags (positions))
  (in-situation :no-element nil '(collect (positions #Z())))
  (in-situation :one-element '(0) '(collect (positions #Z(t))))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(1) '(collect (until #Z(nil t) (positions #Z(nil t t)))))
  (in-situation :declared-type 3
                '(let ((x (positions #Z(nil t t))))
                   (declare (type (series integer) x))
                   (collect-sum x)))
  (in-situation :off-line '(1) '(collect (positions (choose #Z(t nil t) #Z(nil t t))))))

(deftest spread-situations
    (:suite transducers-situations
     :claim "SPREAD puts gaps before elements, in each situation that applies"
     :tags (spread))
  (in-situation :no-element nil '(collect (spread #Z() #Z(a))))
  (in-situation :one-element '(nil a) '(collect (spread #Z(1) #Z(a))))
  (in-situation :lengths '(a nil b) '(collect (spread #Z(0 1) #Z(a b c))))
  (in-situation :early-end '(z a) '(collect (until #Z(nil nil t) (spread #Z(1 1) #Z(a b) 'z))))
  (in-situation :declared-type '(0 5)
                '(let ((x (spread #Z(1) #Z(5) 0)))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(nil a c)
                '(collect (spread #Z(1 0) (choose #Z(t nil t) #Z(a b c))))))

(deftest subseries-situations
    (:suite transducers-situations
     :claim "SUBSERIES gives a part of a series, in each situation that applies"
     :tags (subseries))
  (in-situation :no-element nil '(collect (subseries #Z() 1)))
  (in-situation :one-element '(a) '(collect (subseries #Z(a) 0)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(b) '(collect (until #Z(nil t) (subseries #Z(a b c) 1))))
  (in-situation :declared-type '(2 3)
                '(let ((x (subseries #Z(1 2 3 4) 1 3)))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(c) '(collect (subseries (choose #Z(t nil t) #Z(a b c)) 1))))

(deftest mingle-situations
    (:suite transducers-situations
     :claim "MINGLE merges two series by order, in each situation that applies"
     :tags (mingle))
  (in-situation :no-element nil '(collect (mingle #Z() #Z() #'<)))
  (in-situation :one-element '(1) '(collect (mingle #Z(1) #Z() #'<)))
  (in-situation :lengths '(1 2 3 4) '(collect (mingle #Z(1 3 4) #Z(2) #'<)))
  (in-situation :early-end '(1 2) '(collect (until #Z(nil nil t) (mingle #Z(1 3) #Z(2 4) #'<))))
  (in-situation :declared-type '(1 2 3)
                '(let ((x (mingle #Z(1 3) #Z(2) #'<)))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(1 2 3)
                '(collect (mingle (choose #Z(t nil t) #Z(1 9 3)) #Z(2) #'<))))

(deftest catenate-situations
    (:suite transducers-situations
     :claim "CATENATE joins series end to end, in each situation that applies"
     :tags (catenate))
  (in-situation :no-element nil '(collect (catenate #Z() #Z())))
  (in-situation :one-element '(a) '(collect (catenate #Z() #Z(a))))
  (in-situation :lengths '(a b c) '(collect (catenate #Z(a) #Z() #Z(b c))))
  (in-situation :early-end '(a b) '(collect (until #Z(nil nil t) (catenate #Z(a) #Z(b c)))))
  (in-situation :declared-type '(1 2 3)
                '(let ((x (catenate #Z(1) #Z(2 3))))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(a c d) '(collect (catenate (choose #Z(t nil t) #Z(a b c)) #Z(d)))))

(deftest split-situations
    (:suite transducers-situations
     :claim "SPLIT divides a series by others that hold truth values, in each situation"
     :tags (split))
  (in-situation :no-element '(nil nil)
                '(multiple-value-bind (x y) (split #Z() #Z())
                   (list (collect x) (collect y))))
  (in-situation :one-element '((a) nil)
                '(multiple-value-bind (x y) (split #Z(a) #Z(t))
                   (list (collect x) (collect y))))
  (in-situation :lengths '((a) (b))
                '(multiple-value-bind (x y) (split #Z(a b c) #Z(t nil))
                   (list (collect x) (collect y))))
  (in-situation :early-end '(a) '(collect (until #Z(nil t) (split #Z(a b c) #Z(t nil t)))))
  (in-situation :declared-type '((1) (2) (3))
                '(multiple-value-bind (x y z) (split #Z(1 2 3) #Z(t nil nil) #Z(nil t nil))
                   (declare (type (series integer) x y z))
                   (list (collect x) (collect y) (collect z))))
  (in-situation :off-line '((a) (c))
                '(multiple-value-bind (x y) (split (choose #Z(t nil t) #Z(a b c)) #Z(t nil))
                   (list (collect x) (collect y)))))

(deftest split-if-situations
    (:suite transducers-situations
     :claim "SPLIT-IF divides a series by tests, in each situation that applies"
     :tags (split-if))
  (in-situation :no-element '(nil nil)
                '(multiple-value-bind (x y) (split-if #Z() #'evenp)
                   (list (collect x) (collect y))))
  (in-situation :one-element '((2) nil)
                '(multiple-value-bind (x y) (split-if #Z(2) #'evenp)
                   (list (collect x) (collect y))))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(2) '(collect (until #Z(nil t) (split-if #Z(1 2 3 4) #'evenp))))
  (in-situation :declared-type '((2 4) (1) (-3))
                '(multiple-value-bind (x y z) (split-if #Z(1 2 -3 4) #'evenp #'plusp)
                   (declare (type (series integer) x y z))
                   (list (collect x) (collect y) (collect z))))
  (in-situation :off-line '((4) (1))
                '(multiple-value-bind (x y) (split-if (choose #Z(t nil t) #Z(1 2 4)) #'evenp)
                   (list (collect x) (collect y)))))

(deftest chunk-situations
    (:suite transducers-situations
     :claim "CHUNK gives overlapping parts of a series, in each situation that applies"
     :tags (chunk))
  (in-situation :no-element '(nil nil)
                '(multiple-value-bind (x y) (chunk 2 #Z())
                   (list (collect x) (collect y))))
  (in-situation :one-element '((a) (b))
                '(multiple-value-bind (x y) (chunk 2 #Z(a b))
                   (list (collect x) (collect y))))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(a) '(collect (until #Z(nil t) (chunk 2 1 #Z(a b c)))))
  (in-situation :declared-type '((1 3) (2 4))
                '(multiple-value-bind (x y) (chunk 2 2 #Z(1 2 3 4))
                   (declare (type (series integer) x y))
                   (list (collect x) (collect y))))
  (in-situation :off-line '((a c) (c d))
                '(multiple-value-bind (x y) (chunk 2 (choose #Z(t nil t t) #Z(a b c d)))
                   (list (collect x) (collect y)))))
