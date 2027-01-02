;;;; kernel/tests/situations/generators.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Generators, gatherers and PRODUCING, each in every situation that applies to it.
;;;; Covers the module library, in library/gatherers and library/producing, and the module
;;;; series-objects.  See ../support.lisp for the situations.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite generators-situations
  :parent situations
  :documentation "Generators, gatherers and PRODUCING, each in every situation.")

(deftest generator-situations
    (:suite generators-situations
     :claim "GENERATOR gives the elements one at a time, in each situation that applies"
     :tags (generator))
  (in-situation :no-element 'end '(let ((g (generator #Z()))) (next-in g 'end)))
  (in-situation :one-element '(a end)
                '(let ((g (generator #Z(a)))) (list (next-in g 'end) (next-in g 'end))))
  (does-not-apply :lengths "It takes one series.")
  (in-situation :early-end '(a end)
                '(let ((g (generator (until #Z(nil t) #Z(a b)))))
                   (list (next-in g 'end) (next-in g 'end))))
  (in-situation :declared-type '(1 2)
                '(let ((x #Z(1 2)))
                   (declare (type (series integer) x))
                   (let ((g (generator x)))
                     (list (next-in g) (next-in g)))))
  (in-situation :off-line '(a c end)
                '(let ((g (generator (choose #Z(t nil t) #Z(a b c)))))
                   (list (next-in g) (next-in g) (next-in g 'end)))))

(deftest next-in-situations
    (:suite generators-situations
     :claim "NEXT-IN takes an element or acts at the end, in each situation that applies"
     :tags (next-in))
  (in-situation :no-element 'done
                '(let ((g (generator #Z())))
                   (block b (next-in g (return-from b 'done)))))
  (in-situation :one-element '(a (one two))
                '(let ((g (generator #Z(a))) (seen '()))
                   (list (next-in g (push 'never seen))
                         (progn (next-in g (push 'two seen) (push 'one seen)) seen))))
  (does-not-apply :lengths "It takes one generator.")
  (in-situation :early-end '(a b end)
                '(let ((g (generator (until #Z(nil nil t) #Z(a b c)))))
                   (list (next-in g) (next-in g) (next-in g 'end))))
  (in-situation :declared-type 3
                '(let ((g (generator #Z(1 2))))
                   (+ (the integer (next-in g)) (the integer (next-in g)))))
  (in-situation :off-line '(a b end)
                '(let ((g (generator (catenate #Z(a) #Z(b)))))
                   (list (next-in g) (next-in g) (next-in g 'end)))))

(deftest gatherer-situations
    (:suite generators-situations
     :claim "GATHERER turns a collector into a gatherer, in each situation that applies"
     :tags (gatherer))
  (in-situation :no-element 0 '(let ((g (gatherer #'collect-sum))) (result-of g)))
  (in-situation :one-element 5
                '(let ((g (gatherer #'collect-sum))) (next-out g 5) (result-of g)))
  (does-not-apply :lengths "Its collector takes one series.")
  (fixed-fault :early-end 'a
                '(let ((g (gatherer (lambda (x) (collect-first x)))))
                   (next-out g 'a) (next-out g 'b) (result-of g))
               "gatherers of collectors that end early")
  (in-situation :declared-type 3
                '(let ((g (gatherer (lambda (x)
                                      (declare (type (series integer) x))
                                      (collect-sum x)))))
                   (next-out g 1) (next-out g 2) (result-of g)))
  (in-situation :off-line '(2 4)
                '(let ((g (gatherer (lambda (x) (collect (choose-if #'evenp x))))))
                   (next-out g 1) (next-out g 2) (next-out g 4) (result-of g))))

(deftest next-out-situations
    (:suite generators-situations
     :claim "NEXT-OUT gives an element to a gatherer, in each situation that applies"
     :tags (next-out))
  (does-not-apply :no-element "It gives one element.")
  (in-situation :one-element '(nil (a))
                '(let ((g (gatherer #'collect))) (list (next-out g 'a) (result-of g))))
  (does-not-apply :lengths "It takes no series.")
  (fixed-fault :early-end t
                '(let ((g (gatherer #'collect-or))) (next-out g t) (next-out g nil) (result-of g))
               "gatherers of collectors that end early")
  (in-situation :declared-type 6
                '(let ((g (gatherer (lambda (x)
                                      (declare (type (series integer) x))
                                      (collect-product x)))))
                   (next-out g 2) (next-out g 3) (result-of g)))
  (in-situation :off-line 1
                '(let ((g (gatherer (lambda (x) (collect-length (choose x))))))
                   (next-out g nil) (next-out g 'a) (result-of g))))

(deftest result-of-situations
    (:suite generators-situations
     :claim "RESULT-OF gives the result of a gatherer, in each situation that applies"
     :tags (result-of))
  (in-situation :no-element nil '(let ((g (gatherer #'collect))) (result-of g)))
  (in-situation :one-element 1
                '(let ((g (gatherer #'collect-length))) (next-out g 'a) (result-of g)))
  (does-not-apply :lengths "It takes no series.")
  (fixed-fault :early-end nil
                '(let ((g (gatherer #'collect-and))) (next-out g nil) (next-out g t) (result-of g))
               "gatherers of collectors that end early")
  (in-situation :declared-type 7
                '(let ((g (gatherer (lambda (x)
                                      (declare (type (series integer) x))
                                      (collect-max x)))))
                   (next-out g 7) (next-out g 2) (result-of g)))
  (in-situation :off-line '(1)
                '(let ((g (gatherer (lambda (x) (collect (positions x))))))
                   (next-out g nil) (next-out g t) (result-of g))))

(deftest gather-next-and-result-situations
    (:suite generators-situations
     :claim "GATHER-NEXT and GATHER-RESULT are NEXT-OUT and RESULT-OF as macros, in each situation"
     :tags (gather-next gather-result))
  (in-situation :no-element 0 '(let ((g (gatherer #'collect-sum))) (gather-result g)))
  (in-situation :one-element '(a)
                '(let ((g (gatherer #'collect))) (gather-next g 'a) (gather-result g)))
  (does-not-apply :lengths "They take no series.")
  (fixed-fault :early-end 'a
                '(let ((g (gatherer (lambda (x) (collect-first x)))))
                   (gather-next g 'a) (gather-next g 'b) (gather-result g))
               "gatherers of collectors that end early")
  (in-situation :declared-type 3
                '(let ((g (gatherer (lambda (x)
                                      (declare (type (series integer) x))
                                      (collect-sum x)))))
                   (gather-next g 1) (gather-next g 2) (gather-result g)))
  (in-situation :off-line '(2)
                '(let ((g (gatherer (lambda (x) (collect (choose-if #'evenp x))))))
                   (gather-next g 1) (gather-next g 2) (gather-result g))))

(deftest fgather-next-and-result-situations
    (:suite generators-situations
     :claim "FGATHER-NEXT and FGATHER-RESULT work on a function's name, in each situation"
     :tags (fgather-next fgather-result))
  (in-situation :no-element 0 '(fgatherlet ((g collect-sum)) (fgather-result g)))
  (in-situation :one-element '(a)
                '(fgatherlet ((g collect)) (fgather-next g 'a) (fgather-result g)))
  (does-not-apply :lengths "They take no series.")
  (fixed-fault :early-end 'a
                '(fgatherlet ((g (lambda (x) (collect-first x))))
                   (fgather-next g 'a) (fgather-next g 'b) (fgather-result g))
               "gatherers of collectors that end early")
  (in-situation :declared-type 3
                '(fgatherlet ((g (lambda (x)
                                   (declare (type (series integer) x))
                                   (collect-sum x))))
                   (fgather-next g 1) (fgather-next g 2) (fgather-result g)))
  (in-situation :off-line '(2)
                '(fgatherlet ((g (lambda (x) (collect (choose-if #'evenp x)))))
                   (fgather-next g 1) (fgather-next g 2) (fgather-result g))))

(deftest gatherlet-situations
    (:suite generators-situations
     :claim "GATHERLET binds gatherers and gives the value of its body, in each situation"
     :tags (gatherlet))
  (in-situation :no-element 0 '(gatherlet ((g collect-sum)) (result-of g)))
  (in-situation :one-element '(5 body)
                '(let ((sum nil))
                   (list (gatherlet ((g collect-sum)) (next-out g 5) (setq sum (result-of g)) 'body)
                         sum)
                   (list sum 'body)))
  (does-not-apply :lengths "It takes no series.")
  (fixed-fault :early-end '(a 3)
                '(gatherlet ((f (lambda (x) (collect-first x))) (g collect-sum))
                   (next-out f 'a) (next-out f 'b) (next-out g 1) (next-out g 2)
                   (list (result-of f) (result-of g)))
               "gatherers of collectors that end early")
  (in-situation :declared-type 3
                '(gatherlet ((g (lambda (x)
                                  (declare (type (series integer) x))
                                  (collect-sum x))))
                   (next-out g 1) (next-out g 2) (result-of g)))
  (in-situation :off-line '(2)
                '(gatherlet ((g (lambda (x) (collect (choose-if #'evenp x)))))
                   (next-out g 1) (next-out g 2) (result-of g))))

(deftest fgatherlet-situations
    (:suite generators-situations
     :claim "FGATHERLET binds gatherers as functions, in each situation that applies"
     :tags (fgatherlet))
  (in-situation :no-element 0 '(fgatherlet ((g collect-sum)) (result-of #'g)))
  (in-situation :one-element 'body
                '(fgatherlet ((g collect-sum)) (fgather-next g 5) 'body))
  (does-not-apply :lengths "It takes no series.")
  (fixed-fault :early-end '(a 3)
                '(fgatherlet ((f (lambda (x) (collect-first x))) (g collect-sum))
                   (fgather-next f 'a) (fgather-next f 'b) (fgather-next g 1) (fgather-next g 2)
                   (list (fgather-result f) (fgather-result g)))
               "gatherers of collectors that end early")
  (in-situation :declared-type 3
                '(fgatherlet ((g (lambda (x)
                                   (declare (type (series integer) x))
                                   (collect-sum x))))
                   (next-out #'g 1) (next-out #'g 2) (fgather-result g)))
  (in-situation :off-line 1
                '(fgatherlet ((g (lambda (x) (collect-length (choose x)))))
                   (fgather-next g nil) (fgather-next g 'a) (fgather-result g))))

(deftest gathering-situations
    (:suite generators-situations
     :claim "GATHERING gives the results of its gatherers, in each situation that applies"
     :tags (gathering))
  (in-situation :no-element '(nil 0)
                '(multiple-value-list (gathering ((x collect) (y collect-sum)))))
  (in-situation :one-element 5 '(gathering ((y collect-sum)) (next-out y 5)))
  (does-not-apply :lengths "It takes no series.")
  (fixed-fault :early-end 'a
                '(gathering ((f (lambda (x) (collect-first x)))) (next-out f 'a) (next-out f 'b))
               "gatherers of collectors that end early")
  (in-situation :declared-type 3
                '(gathering ((g (lambda (x)
                                  (declare (type (series integer) x))
                                  (collect-sum x))))
                   (next-out g 1) (next-out g 2)))
  (in-situation :off-line '(2)
                '(gathering ((g (lambda (x) (collect (choose-if #'evenp x)))))
                   (next-out g 1) (next-out g 2))))

(deftest fgathering-situations
    (:suite generators-situations
     :claim "FGATHERING gives the results of its functions, in each situation that applies"
     :tags (fgathering))
  (in-situation :no-element '(nil 0)
                '(multiple-value-list (fgathering ((x collect) (y collect-sum)))))
  (in-situation :one-element 5 '(fgathering ((y collect-sum)) (fgather-next y 5)))
  (does-not-apply :lengths "It takes no series.")
  (fixed-fault :early-end 'a
                '(fgathering ((f (lambda (x) (collect-first x))))
                   (fgather-next f 'a) (fgather-next f 'b))
               "gatherers of collectors that end early")
  (in-situation :declared-type 3
                '(fgathering ((g (lambda (x)
                                   (declare (type (series integer) x))
                                   (collect-sum x))))
                   (fgather-next g 1) (fgather-next g 2)))
  (in-situation :off-line '(2)
                '(fgathering ((g (lambda (x) (collect (choose-if #'evenp x)))))
                   (fgather-next g 1) (fgather-next g 2))))

(deftest producing-situations
    (:suite generators-situations
     :claim "PRODUCING writes an operator as a loop, in each situation that applies"
     :tags (producing))
  (in-situation :no-element nil
                '(collect (producing (out) ((in #Z()) x)
                            (loop (tagbody (setq x (next-in in (terminate-producing)))
                                           (next-out out (list x)))))))
  (in-situation :one-element '((a))
                '(collect (producing (out) ((in #Z(a)) x)
                            (loop (tagbody (setq x (next-in in (terminate-producing)))
                                           (next-out out (list x)))))))
  (in-situation :lengths '((a 1) (b 2))
                '(collect (producing (out) ((in #Z(a b c)) (more #Z(1 2)) x y)
                            (loop (tagbody (setq x (next-in in (terminate-producing)))
                                           (setq y (next-in more (terminate-producing)))
                                           (next-out out (list x y)))))))
  (in-situation :early-end '((a))
                '(collect (until #Z(nil t)
                                 (producing (out) ((in #Z(a b)) x)
                                   (loop (tagbody (setq x (next-in in (terminate-producing)))
                                                  (next-out out (list x))))))))
  (in-situation :declared-type 3
                '(producing ((sum 0)) ((in #Z(1 2)) x)
                   (declare (type integer sum x))
                   (loop (tagbody (setq x (next-in in (terminate-producing)))
                                  (setq sum (+ sum x))))))
  (in-situation :off-line '(2 4)
                '(collect (producing (out) ((in #Z(1 2 3 4)) x)
                            (loop (tagbody
                                    again
                                     (setq x (next-in in (terminate-producing)))
                                     (if (oddp x) (go again))
                                     (next-out out x)))))))

(deftest terminate-producing-situations
    (:suite generators-situations
     :claim "TERMINATE-PRODUCING ends PRODUCING, in each situation that applies"
     :tags (terminate-producing))
  (in-situation :no-element nil
                '(collect (producing (out) ((in #Z(-1 1)) x)
                            (loop (tagbody (setq x (next-in in (terminate-producing)))
                                           (if (minusp x) (terminate-producing))
                                           (next-out out x))))))
  (in-situation :one-element '(1)
                '(collect (producing (out) ((in #Z(1 -1 1)) x)
                            (loop (tagbody (setq x (next-in in (terminate-producing)))
                                           (if (minusp x) (terminate-producing))
                                           (next-out out x))))))
  (does-not-apply :lengths "It takes no series.")
  (in-situation :early-end '(0 1)
                '(collect (until #Z(nil nil t)
                                 (producing (out) ((n 0))
                                   (loop (tagbody (if (> n 5) (terminate-producing))
                                                  (next-out out n)
                                                  (setq n (+ n 1))))))))
  (in-situation :declared-type 3
                '(producing ((sum 0)) ((n 0))
                   (declare (type integer sum n))
                   (loop (tagbody (if (> n 2) (terminate-producing))
                                  (setq sum (+ sum n))
                                  (setq n (+ n 1))))))
  (in-situation :off-line '(0 1 a)
                '(collect (catenate (producing (out) ((n 0))
                                      (loop (tagbody (if (> n 1) (terminate-producing))
                                                     (next-out out n)
                                                     (setq n (+ n 1)))))
                                    #Z(a)))))
