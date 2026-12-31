;;;; kernel/tests/branches/utilities.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The branches of the module utilities that no other test reaches.
;;;; Covers utilities/binding, utilities/sequences, utilities/forms and utilities/declarations.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite branches
  :parent kernel
  :documentation "The branches that the original tests and the situations leave out, by module.")

(defsuite utilities-branches
  :parent branches
  :documentation "The branches of the module utilities.")

(deftest nmerge-of-nothing
    (:suite utilities-branches
     :claim "NMERGE of an empty list and another list is the other list"
     :tags (nmerge))
  (expect-equal '((1)) (nmerge '() (list (list 1))))
  (expect-equal '((1)) (nmerge (list (list 1)) '())))

(deftest noverlap-by-length
    (:suite utilities-branches
     :claim "NOVERLAP joins two lists of blocks, with the last N of the first over the second"
     :tags (noverlap))
  (expect-equal '((1) (2)) (noverlap 0 (list (list 1)) (list (list 2))))
  (expect-equal '((2)) (noverlap 2 '() (list (list 2))))
  (expect-equal '((1) (2 3) (4)) (noverlap 1 (list (list 1) (list 2)) (list (list 3) (list 4))))
  (expect-equal '((2) (1 3)) (noverlap 2 (list (list 1)) (list (list 2) (list 3))))
  (expect-equal '((2) (3) (1 4) (5))
                (noverlap 3 (list (list 1)) (list (list 2) (list 3) (list 4) (list 5))))
  (expect-equal '((3) (1) (2)) (noverlap 3 (list (list 1) (list 2)) (list (list 3))))
  (expect-equal '((2) nil nil nil (1)) (noverlap 5 (list (list 1)) (list (list 2)))))

(deftest several-mapcans
    (:suite utilities-branches
     :claim "2MAPCAN and 3MAPCAN join each of the lists that the function gives"
     :tags (2mapcan 3mapcan))
  (expect-equal '(((1) (2)) ((1 1) (2 2)))
                (multiple-value-list (2mapcan #'(lambda (x) (values (list x) (list x x))) '(1 2))))
  (expect-equal '(nil nil) (multiple-value-list (2mapcan #'list '())))
  (expect-equal '(((1) (2)) ((1 1) (2 2)) ((-1) (-2)))
                (multiple-value-list
                 (3mapcan #'(lambda (x) (values (list x) (list x x) (list (- x)))) '(1 2))))
  (expect-equal '(nil nil nil) (multiple-value-list (3mapcan #'list '()))))

(deftest detangle-of-pairs
    (:suite utilities-branches
     :claim "DETANGLE2 parts a list into its odd places, its last pair and its even places"
     :tags (detangle2))
  (expect-equal '((a b) (b 2) (1 2)) (multiple-value-list (detangle2 '(a 1 b 2))))
  (expect-equal '((a) (b) (1)) (multiple-value-list (detangle2 '(a 1 b))))
  (expect-equal '((a) (a) nil) (multiple-value-list (detangle2 '(a)))))

(deftest atom-or-car-of-both
    (:suite utilities-branches
     :claim "ATOM-OR-CAR is the first of a list, and any other object itself"
     :tags (atom-or-car))
  (expect-equal 1 (atom-or-car 1))
  (expect-equal 1 (atom-or-car '(1 2))))

(deftest funcase-binding-both
    (:suite utilities-branches
     :claim "FUNCASE can bind the function's name and the whole expression"
     :tags (funcase))
  (expect-equal '(car (function car))
                (eval '(funcase ((f whole) '(function car)) (name (list f whole)) (t 'other))))
  (expect-equal 'car (eval '(funcase ((f) '(function car)) (name f) (t 'other)))))

(deftest bind-if-forms
    (:suite utilities-branches
     :claim "BIND-IF and BIND-IF* bind the test's value, and take several forms for the other case"
     :tags (bind-if bind-if*))
  (expect-equal 1 (eval '(bind-if (a 1) a 3)))
  (expect-equal 3 (eval '(bind-if (a nil) a 3)))
  (expect-equal 1 (eval '(bind-if* (a 1) a)))
  (expect-equal nil (eval '(bind-if* (a nil) a)))
  (expect-equal 3 (eval '(bind-if* (a nil) a 2 3)))
  (fixed-fault nil 2 '(eval '(bind-if* (a nil) a 2)) "BIND-IF* with one other form"))

(deftest nullable-types
    (:suite utilities-branches
     :claim "NULLABLE-P knows the types that have NIL, and MAKE-NULLABLE leaves those alone"
     :tags (nullable-p make-nullable))
  (expect-equal '(t t t t nil nil nil)
                (mapcar #'(lambda (type) (not (null (nullable-p type))))
                        '(list (list integer) (null-or integer) (or null integer)
                          (or integer symbol) integer (integer 1))))
  (expect-equal 'list (make-nullable 'list))
  (expect-equal '(null-or integer) (make-nullable 'integer)))

(deftest sequence-types
    (:suite utilities-branches
     :claim "DECODE-SEQ-TYPE has the kind, the length and the element type of each sequence type"
     :tags (decode-seq-type compute-total-size))
  (mapc #'(lambda (example)
            (expect-equal example
                          (cons (car example)
                                (multiple-value-list (decode-seq-type (list 'quote (car example)))))))
        '((bag bag nil t) ((bag integer) bag nil integer)
          (set set nil t) ((set integer) set nil integer)
          (ordered-set ordered-set nil t) ((ordered-set integer) ordered-set nil integer)
          (list list nil t) ((list integer) list nil integer)
          (sequence sequence nil t) (nil sequence nil t) ((sequence t) sequence nil t)
          (string vector nil character) ((string) vector nil character)
          ((string 3) vector 3 character) ((string *) vector nil character)
          (simple-string simple-array nil character) ((simple-string) simple-array nil character)
          ((simple-string 3) simple-array 3 character)
          (base-string vector nil base-char) ((base-string) vector nil base-char)
          ((base-string 3) vector 3 base-char)
          (simple-base-string simple-array nil base-char)
          ((simple-base-string) simple-array nil base-char)
          ((simple-base-string 3) simple-array 3 base-char)
          (bit-vector vector nil bit) ((bit-vector) vector nil bit) ((bit-vector 3) vector 3 bit)
          (simple-bit-vector simple-array nil bit) ((simple-bit-vector) simple-array nil bit)
          ((simple-bit-vector 3) simple-array 3 bit)
          (vector vector nil t) ((vector * *) vector nil t) ((vector integer) vector nil integer)
          ((vector integer 3) vector 3 integer)
          (simple-vector simple-vector nil t) ((simple-vector) simple-vector nil t)
          ((simple-vector 3) simple-vector 3 t)
          (simple-array simple-array nil t) ((simple-array integer) simple-array nil integer)
          ((simple-array * (3)) simple-array 3 t) ((simple-array t (2 3)) simple-array 6 t)
          (array array nil t) ((array) array nil nil) ((array t) array nil t)
          ((array integer (3)) array 3 integer) ((array t *) array nil t) ((array * (*)) array nil t)
          ((array * (2 *)) array nil t)))
  (expect-equal (if (classic-p) 0 nil) (nth-value 1 (decode-seq-type ''(array t 2)))))

(deftest forms-that-give-lists
    (:suite utilities-branches
     :claim "LISTER-P finds the forms that surely give a list"
     :tags (lister-p))
  (expect-equal '(t t nil t nil t nil t nil t t nil nil nil)
                (mapcar #'(lambda (form) (not (null (lister-p form))))
                        '((list 1) '(1) '5 (list* 1 '()) (list* 1) (list* '(1 2))
                          (copy-seq x) (copy-seq (list 1)) (vector 1)
                          (collect x) (collect 'set x) (unknown x) x 5)))
  (expect-equal (classic-p) (not (null (lister-p '(collect 'vector x)))))
  (fixed-fault nil '(1 2) '(collect (scan (collect 'vector #Z(1 2)))) "SCAN of what COLLECT gives"))

(deftest keyword-is-no-variable
    (:suite utilities-branches
     :claim "VARIABLE-P is false of keywords, constants and numbers"
     :tags (variable-p))
  (expect-equal '(t nil nil nil)
                (mapcar #'(lambda (thing) (not (null (variable-p thing)))) '(x :x nil 5))))
