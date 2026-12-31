;;;; kernel/tests/situations/collectors.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The collectors, each in every situation that applies to it.
;;;; Covers the module library, in library/collectors.  See ../support.lisp for the situations.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite collectors-situations
  :parent situations
  :documentation "The collectors, each in every situation.")

(deftest collect-situations
    (:suite collectors-situations
     :claim "COLLECT makes a sequence, in each situation that applies"
     :tags (collect))
  (in-situation :no-element nil '(collect #Z()))
  (in-situation :one-element '(a) '(collect #Z(a)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(a b) '(collect (until #Z(nil nil t nil) #Z(a b c d))))
  (in-situation :declared-type '(1 2)
                '(let ((x #Z(1 2)))
                   (declare (type (series integer) x))
                   (collect x)))
  (in-situation :off-line '(a c) '(collect (choose #Z(t nil t) #Z(a b c)))))

(deftest collect-append-situations
    (:suite collectors-situations
     :claim "COLLECT-APPEND joins sequences, in each situation that applies"
     :tags (collect-append))
  (in-situation :no-element nil '(collect-append #Z()))
  (in-situation :one-element '(a b) '(collect-append #Z((a b))))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(a b) '(collect-append (until #Z(nil nil t) #Z((a) (b) (c)))))
  (in-situation :declared-type '(a b)
                '(let ((x #Z((a) (b))))
                   (declare (type (series list) x))
                   (collect-append x)))
  (in-situation :off-line '(a c) '(collect-append (choose #Z(t nil t) #Z((a) (b) (c))))))

(deftest collect-nconc-situations
    (:suite collectors-situations
     :claim "COLLECT-NCONC joins fresh lists, in each situation that applies"
     :tags (collect-nconc))
  (in-situation :no-element nil '(collect-nconc #Z()))
  (in-situation :one-element '(a) '(collect-nconc (map-fn t #'list #Z(a))))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(a b)
                '(collect-nconc (until #Z(nil nil t) (map-fn t #'list #Z(a b c)))))
  (in-situation :declared-type '(a b)
                '(let ((x (map-fn 'list #'list #Z(a b))))
                   (declare (type (series list) x))
                   (collect-nconc x)))
  (in-situation :off-line '(a c)
                '(collect-nconc (choose #Z(t nil t) (map-fn t #'list #Z(a b c))))))

(deftest collect-fn-situations
    (:suite collectors-situations
     :claim "COLLECT-FN folds series with a function, in each situation that applies"
     :tags (collect-fn))
  (in-situation :no-element 0 '(collect-fn 'integer (lambda () 0) #'+ #Z()))
  (in-situation :one-element 5 '(collect-fn 'integer (lambda () 0) #'+ #Z(5)))
  (in-situation :lengths 11
                '(collect-fn 'integer (lambda () 0) (lambda (sum x y) (+ sum (* x y)))
                             #Z(1 2 3) #Z(3 4)))
  (in-situation :early-end 3
                '(collect-fn 'integer (lambda () 0) #'+ (until #Z(nil nil t) #Z(1 2 3))))
  (in-situation :declared-type 6
                '(let ((x #Z(1 2 3)))
                   (declare (type (series integer) x))
                   (collect-fn 'integer (lambda () 0) #'+ x)))
  (in-situation :off-line 4
                '(collect-fn 'integer (lambda () 0) #'+ (choose #Z(t nil t) #Z(1 2 3)))))

(deftest collect-first-situations
    (:suite collectors-situations
     :claim "COLLECT-FIRST gives the first element, in each situation that applies"
     :tags (collect-first))
  (in-situation :no-element 'z '(collect-first #Z() 'z))
  (in-situation :one-element 'a '(collect-first #Z(a)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end 'z '(collect-first (until #Z(t) #Z(a b)) 'z))
  (in-situation :declared-type 1
                '(let ((x #Z(1 2)))
                   (declare (type (series integer) x))
                   (collect-first x 0)))
  (in-situation :off-line 'b '(collect-first (choose #Z(nil t t) #Z(a b c)))))

(deftest collect-last-situations
    (:suite collectors-situations
     :claim "COLLECT-LAST gives the last element, in each situation that applies"
     :tags (collect-last))
  (in-situation :no-element 'z '(collect-last #Z() 'z))
  (in-situation :one-element 'a '(collect-last #Z(a)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end 'b '(collect-last (until #Z(nil nil t) #Z(a b c))))
  (in-situation :declared-type 2
                '(let ((x #Z(1 2)))
                   (declare (type (series integer) x))
                   (collect-last x 0)))
  (in-situation :off-line 'b '(collect-last (choose #Z(t t nil) #Z(a b c)))))

(deftest collect-nth-situations
    (:suite collectors-situations
     :claim "COLLECT-NTH gives one element by its number, in each situation that applies"
     :tags (collect-nth))
  (in-situation :no-element 'z '(collect-nth 1 #Z() 'z))
  (in-situation :one-element 'a '(collect-nth 0 #Z(a)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end 'z '(collect-nth 2 (until #Z(nil nil t) #Z(a b c)) 'z))
  (in-situation :declared-type 2
                '(let ((x #Z(1 2)))
                   (declare (type (series integer) x))
                   (collect-nth 1 x 0)))
  (in-situation :off-line 'c '(collect-nth 1 (choose #Z(t nil t) #Z(a b c)))))

(deftest collect-length-situations
    (:suite collectors-situations
     :claim "COLLECT-LENGTH counts the elements, in each situation that applies"
     :tags (collect-length))
  (in-situation :no-element 0 '(collect-length #Z()))
  (in-situation :one-element 1 '(collect-length #Z(a)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end 2 '(collect-length (until #Z(nil nil t) #Z(a b c))))
  (in-situation :declared-type 2
                '(let ((x #Z(1 2)))
                   (declare (type (series integer) x))
                   (collect-length x)))
  (in-situation :off-line 1 '(collect-length (choose #Z(nil t nil) #Z(a b c)))))

(deftest collect-sum-situations
    (:suite collectors-situations
     :claim "COLLECT-SUM adds the elements, in each situation that applies"
     :tags (collect-sum))
  (in-situation :no-element 0 '(collect-sum #Z()))
  (in-situation :one-element 5 '(collect-sum #Z(5)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end 3 '(collect-sum (until #Z(nil nil t) #Z(1 2 3))))
  (in-situation :declared-type 6
                '(let ((x #Z(1 2 3)))
                   (declare (type (series integer) x))
                   (collect-sum x 'integer)))
  (in-situation :off-line 4 '(collect-sum (choose #Z(t nil t) #Z(1 2 3)))))

(deftest collect-product-situations
    (:suite collectors-situations
     :claim "COLLECT-PRODUCT multiplies the elements, in each situation that applies"
     :tags (collect-product))
  (in-situation :no-element 1 '(collect-product #Z()))
  (in-situation :one-element 5 '(collect-product #Z(5)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end 6 '(collect-product (until #Z(nil nil t) #Z(2 3 4))))
  (in-situation :declared-type 24
                '(let ((x #Z(2 3 4)))
                   (declare (type (series integer) x))
                   (collect-product x 'integer)))
  (in-situation :off-line 8 '(collect-product (choose #Z(t nil t) #Z(2 3 4)))))

(deftest collect-max-situations
    (:suite collectors-situations
     :claim "COLLECT-MAX finds the greatest number, in each situation that applies"
     :tags (collect-max))
  (in-situation :no-element 'z '(collect-max #Z() #Z() 'z))
  (in-situation :one-element 5 '(collect-max #Z(5)))
  (in-situation :lengths 'b '(collect-max #Z(1 2 3) #Z(a b)))
  (in-situation :early-end 2 '(collect-max (until #Z(nil nil t) #Z(1 2 3))))
  (in-situation :declared-type 3
                '(let ((x #Z(1 3 2)))
                   (declare (type (series integer) x))
                   (collect-max x)))
  (in-situation :off-line 2 '(collect-max (choose #Z(t nil t) #Z(1 3 2)))))

(deftest collect-min-situations
    (:suite collectors-situations
     :claim "COLLECT-MIN finds the least number, in each situation that applies"
     :tags (collect-min))
  (in-situation :no-element 'z '(collect-min #Z() #Z() 'z))
  (in-situation :one-element 5 '(collect-min #Z(5)))
  (in-situation :lengths 'b '(collect-min #Z(3 2 1) #Z(a b)))
  (in-situation :early-end 2 '(collect-min (until #Z(nil nil t) #Z(3 2 1))))
  (in-situation :declared-type 1
                '(let ((x #Z(3 1 2)))
                   (declare (type (series integer) x))
                   (collect-min x)))
  (in-situation :off-line 2 '(collect-min (choose #Z(t nil t) #Z(3 1 2)))))

(deftest collect-and-situations
    (:suite collectors-situations
     :claim "COLLECT-AND is AND over a series, in each situation that applies"
     :tags (collect-and))
  (in-situation :no-element t '(collect-and #Z()))
  (in-situation :one-element 'a '(collect-and #Z(a)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end 'b '(collect-and (until #Z(nil nil t) #Z(a b nil))))
  (in-situation :declared-type t
                '(let ((x #Z(t t)))
                   (declare (type (series boolean) x))
                   (collect-and x)))
  (in-situation :off-line 'c '(collect-and (choose #Z(t nil t) #Z(a nil c)))))

(deftest collect-or-situations
    (:suite collectors-situations
     :claim "COLLECT-OR is OR over a series, in each situation that applies"
     :tags (collect-or))
  (in-situation :no-element nil '(collect-or #Z()))
  (in-situation :one-element 'a '(collect-or #Z(a)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end nil '(collect-or (until #Z(nil nil t) #Z(nil nil c))))
  (in-situation :declared-type t
                '(let ((x #Z(nil t)))
                   (declare (type (series boolean) x))
                   (collect-or x)))
  (in-situation :off-line 'c '(collect-or (choose #Z(t nil t) #Z(nil b c)))))

(deftest collect-alist-situations
    (:suite collectors-situations
     :claim "COLLECT-ALIST pairs keys and values, the last first, in each situation"
     :tags (collect-alist))
  (in-situation :no-element nil '(collect-alist #Z() #Z()))
  (in-situation :one-element '((a . 1)) '(collect-alist #Z(a) #Z(1)))
  (in-situation :lengths '((b . 2) (a . 1)) '(collect-alist #Z(a b c) #Z(1 2)))
  (in-situation :early-end '((a . 1)) '(collect-alist (until #Z(nil t) #Z(a b)) #Z(1 2)))
  (in-situation :declared-type '((b . 2) (a . 1))
                '(let ((x #Z(1 2)))
                   (declare (type (series integer) x))
                   (collect-alist #Z(a b) x)))
  (in-situation :off-line '((b . 2) (a . 1))
                '(collect-alist (choose #Z(t nil t) #Z(a z b)) #Z(1 2))))

(deftest collect-plist-situations
    (:suite collectors-situations
     :claim "COLLECT-PLIST makes a property list, the last first, in each situation"
     :tags (collect-plist))
  (in-situation :no-element nil '(collect-plist #Z() #Z()))
  (in-situation :one-element '(a 1) '(collect-plist #Z(a) #Z(1)))
  (in-situation :lengths '(b 2 a 1) '(collect-plist #Z(a b c) #Z(1 2)))
  (in-situation :early-end '(a 1) '(collect-plist (until #Z(nil t) #Z(a b)) #Z(1 2)))
  (in-situation :declared-type '(b 2 a 1)
                '(let ((x #Z(1 2)))
                   (declare (type (series integer) x))
                   (collect-plist #Z(a b) x)))
  (in-situation :off-line '(b 2 a 1)
                '(collect-plist (choose #Z(t nil t) #Z(a z b)) #Z(1 2))))

(deftest collect-hash-situations
    (:suite collectors-situations
     :claim "COLLECT-HASH fills a hash table, in each situation that applies"
     :tags (collect-hash))
  (in-situation :no-element 0 '(hash-table-count (collect-hash #Z() #Z())))
  (in-situation :one-element 1 '(gethash 'a (collect-hash #Z(a) #Z(1))))
  (in-situation :lengths 2 '(hash-table-count (collect-hash #Z(a b c) #Z(1 2))))
  (in-situation :early-end 1
                '(hash-table-count (collect-hash (until #Z(nil t) #Z(a b)) #Z(1 2))))
  (in-situation :declared-type 2
                '(let ((x #Z(1 2)))
                   (declare (type (series integer) x))
                   (gethash "b" (collect-hash #Z("a" "b") x :test #'equal))))
  (in-situation :off-line 2
                '(gethash 'b (collect-hash (choose #Z(t nil t) #Z(a z b)) #Z(1 2)))))

(deftest collect-ignore-situations
    (:suite collectors-situations
     :claim "COLLECT-IGNORE runs a series and gives NIL, in each situation that applies"
     :tags (collect-ignore))
  (in-situation :no-element '(nil 0)
                '(let ((n 0))
                   (list (collect-ignore (map-fn t (lambda (x) (incf n x)) #Z())) n)))
  (in-situation :one-element '(nil 5)
                '(let ((n 0))
                   (list (collect-ignore (map-fn t (lambda (x) (incf n x)) #Z(5))) n)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(nil 3)
                '(let ((n 0))
                   (list (collect-ignore (map-fn t (lambda (x) (incf n x))
                                                 (until #Z(nil nil t) #Z(1 2 3))))
                         n)))
  (in-situation :declared-type '(nil 6)
                '(let ((n 0))
                   (list (let ((x (map-fn 'integer (lambda (x) (incf n x)) #Z(1 2 3))))
                           (declare (type (series integer) x))
                           (collect-ignore x))
                         n)))
  (in-situation :off-line '(nil 4)
                '(let ((n 0))
                   (list (collect-ignore (map-fn t (lambda (x) (incf n x))
                                                 (choose #Z(t nil t) #Z(1 2 3))))
                         n))))

(deftest collect-stream-situations
    (:suite collectors-situations
     :claim "COLLECT-STREAM prints the elements onto a stream, in each situation that applies"
     :tags (collect-stream))
  (in-situation :no-element "" '(with-output-to-string (s) (collect-stream s #Z())))
  (in-situation :one-element "a"
                '(with-output-to-string (s) (collect-stream s #Z("a") #'write-string)))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end "ab"
                '(with-output-to-string (s)
                   (collect-stream s (until #Z(nil nil t) #Z("a" "b" "c")) #'write-string)))
  (in-situation :declared-type "12"
                '(with-output-to-string (s)
                   (let ((x #Z(1 2)))
                     (declare (type (series integer) x))
                     (collect-stream s x #'princ))))
  (in-situation :off-line "ac"
                '(with-output-to-string (s)
                   (collect-stream s (choose #Z(t nil t) #Z("a" "b" "c")) #'write-string))))

(deftest collect-file-situations
    (:suite collectors-situations
     :claim "COLLECT-FILE prints the elements into a file, in each situation that applies"
     :tags (collect-file))
  (in-situation :no-element '(t nil)
                '(progn (delete-test-file)
                        (list (collect-file test-file #Z())
                              (collect (scan-file test-file)))))
  (in-situation :one-element '(t (a))
                '(progn (delete-test-file)
                        (list (collect-file test-file #Z(a))
                              (collect (scan-file test-file)))))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(t (a b))
                '(progn (delete-test-file)
                        (list (collect-file test-file (until #Z(nil nil t) #Z(a b c)))
                              (collect (scan-file test-file)))))
  (in-situation :declared-type '(t (1 2))
                '(progn (delete-test-file)
                        (list (let ((x #Z(1 2)))
                                (declare (type (series integer) x))
                                (collect-file test-file x))
                              (collect (scan-file test-file)))))
  (in-situation :off-line '(t ("a" "c"))
                '(progn (delete-test-file)
                        (list (collect-file test-file (choose #Z(t nil t) #Z("a" "b" "c"))
                                            #'write-line)
                              (collect (scan-file test-file #'read-line))))))
