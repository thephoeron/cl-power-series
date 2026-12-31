;;;; kernel/tests/branches/graph.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The branches of the module graph that no other test reaches.
;;;; Covers graph/types, graph/fragmentation and graph/declarations.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite graph-branches
  :parent branches
  :documentation "The branches of the module graph.")

(deftest combined-series-types
    (:suite graph-branches
     :claim "a declared type can combine types of series, or types of elements"
     :tags (some-series-type-p deserialize-type truefy-type))
  (dolist (type '((or null (series integer)) (or (series integer) (series symbol))
                  (series (or integer symbol)) (series (and integer (not symbol)))
                  (series (or * integer)) (series *)))
    (expect-equal (list type '(1 2 3))
                  (list type
                        (both-ways `(let ((x #Z(1 2 3))) (declare (type ,type x)) (collect x))))))
  (fixed-fault nil '(1 2 3)
               '(let ((x #Z(1 2 3))) (declare (type (and series (series integer)) x)) (collect x))
               "AND in the declared type of a series" :lisps '(:sbcl :cmu :ccl :clisp))
  (expect-equal '(integer 1) (deserialize-type '(integer 1)))
  (expect-equal '(and number integer) (deserialize-type '(and (series number) (series integer))))
  (expect-equal '(vector t) (truefy-type '(vector t)))
  (expect-equal '(or t integer) (truefy-type '(or * integer)))
  (expect-equal '(1 2 3)
                (both-ways '(let ((x #Z(1 2 3)))
                             (declare (type (and (series number) (series integer)) x))
                             (collect x)))))

(deftest variable-assigned-twice
    (:suite graph-branches
     :claim "a form inside a series expression can assign a variable twice"
     :tags (handle-non-series-stuff))
  (expect-equal 2 (both-ways '(let ((y 0) (s #Z(1 2)))
                               (when (plusp (collect-sum s)) (setq y 1) (setq y 2))
                               y)))
  (expect-equal '((2 4) 4)
                (both-ways '(let ((y 0) (s #Z(1 2)))
                             (list (collect (map-fn t (lambda (x) (setq y x) (setq y (+ y x)) y) s))
                                   y)))))

(deftest one-value-of-values
    (:suite graph-branches
     :claim "VALUES of one series is that series"
     :tags (fragify))
  (expect-equal '(1 2) (both-ways '(let ((x #Z(1 2))) (collect (values x))))))

(deftest implicit-mapping-of-calls
    (:suite graph-branches
     :claim "implicit mapping reaches into calls, and keeps constants and other variables"
     :tags (map-exp))
  (expect-equal '((1 4 "a" :a) (2 4 "a" :a))
                (with-implicit-mapping '(let ((x #Z(1 2)) (z 4)) (collect (list x z "a" :a)))))
  (expect-equal '((1) (2)) (with-implicit-mapping '(let ((x #Z(1 2))) (collect (list (the integer x))))))
  (expect-equal '((2 6) (3 6))
                (with-implicit-mapping '(let ((x #Z(1 2))) (collect (mapcar #'1+ (list x 5))))))
  (expect-equal '((2 5) (3 5))
                (with-implicit-mapping
                 '(let ((x #Z(1 2)) (z 4))
                   (collect (mapcar (lambda (a) (+ a 1)) (list x z))))))
  (expect-equal '((z 1 3 5) (z 2 3 5))
                (with-implicit-mapping '(let ((x #Z(1 2))) (collect (list 'z x (+ 1 2) 5))))))

(deftest optimization-qualities
    (:suite graph-branches
     :claim "the declarations of LET with a series can have OPTIMIZE and other types"
     :tags (decode-dcls))
  (expect-equal '(3 (1 2))
                (both-ways '(let ((x 3) (s #Z(1 2)))
                             (declare (optimize (speed 3)) (type integer x))
                             (list x (collect s)))))
  (expect-equal '(3 (1 2))
                (both-ways '(let ((x 3) (s #Z(1 2)))
                             (declare (type (or integer symbol) x))
                             (list x (collect s))))))
