;;;; kernel/tests/branches/code-generation.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The branches of the module code-generation that no other test reaches.
;;;; Covers code-generation/types, code-generation/variables, code-generation/loops
;;;; and code-generation/physical.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite code-generation-branches
  :parent branches
  :documentation "The branches of the module code-generation.")

(deftest first-values-of-complex-types
    (:suite code-generation-branches
     :claim "INIT-ELEM has a first value for each kind of complex number"
     :tags (init-elem))
  ;; In CLISP the imaginary part of (COMPLEX 0.0) is the integer 0.
  (dolist (type '(complex #-clisp (complex single-float) #-clisp (complex double-float)))
    (expect-equal (list type t) (list type (typep (init-elem type) type))))
  ;; A comment in INIT-ELEM says that it doesn't find one here.
  (expect-equal nil (init-elem '(or (complex single-float) (complex double-float)))))

(deftest number-types-without-zero
    (:suite code-generation-branches
     :claim "a declared type of numbers can leave 0 out"
     :tags (init-elem))
  (fixed-fault nil '(5 6)
               '(let ((x #Z(5 6))) (declare (type (series (integer 1)) x)) (collect x))
               "a declared number type without 0")
  (fixed-fault nil '(#C(5 6))
               '(let ((x #Z(#C(5 6)))) (declare (type (series (complex (integer 1))) x)) (collect x))
               "a declared number type without 0")
  (fixed-fault nil '((1 1) nil nil (2))
               '(list (collect (map-fn '(integer 1 10) #'1+ #Z(0 0)))
                      (collect (map-fn '(integer 1 10) #'1+ #Z()))
                      (collect-last (map-fn '(integer 1 10) #'1+ #Z()))
                      (collect (choose-if #'evenp (map-fn '(integer 1 10) #'1+ #Z(0 1)))))
               "a declared number type without 0")
  ;; A complex number with rational parts is never 0.
  (fixed-fault nil '(#C(5 6))
               '(let ((x #Z(#C(5 6)))) (declare (type (series (complex rational)) x)) (collect x))
               "a declared number type without 0" :lisps '(:sbcl :cmu :ecl)))

(deftest order-of-variables
    (:suite code-generation-branches
     :claim "AUX-ORDERING compares variables by name, with a value or without"
     :tags (aux-ordering))
  (expect-equal '(t nil t nil)
                (mapcar #'(lambda (pair) (not (null (aux-ordering (first pair) (second pair)))))
                        '((a b) (b a) ((a 1) b) (b (a 1))))))

(deftest declarations-of-variables
    (:suite code-generation-branches
     :claim "COMPUTE-BINDS-AND-DECLS binds each variable and declares its type, quoted or not"
     :tags (compute-binds-and-decls))
  (multiple-value-bind (bindings declarations)
      (compute-binds-and-decls (list (list (list 'b ''integer 1) (list 'c 'integer 2)
                                           (list 'd t 3))))
    (expect-equal '(((b 1) (c 2) (d 3))) bindings)
    (expect-equal '(((type integer b) (type integer c) nil)) declarations))
  ;; The type of B, with room for a default, which SERIES doesn't have.
  (unless (classic-p)
    (expect-equal '(((type integer a) (type integer b) (type (null-or integer) c) nil nil nil
                      (type integer g)))
                  (nth-value 1 (compute-binds-and-decls
                                (list (list (list 'a '(series-element-type b 7) 1)
                                            (list 'b ''integer 1)
                                            (list 'c '(series-element-type b nil) 1)
                                            (list 'd '(series-element-type b 'x) 1)
                                            (list 'e '(series-element-type b f) 1)
                                            (list 'f '(series-element-type g 'x) 1)
                                            (list 'g '(series-element-type b) 1))))))))

(deftest output-variables-lifted
    (:suite code-generation-branches
     :claim "LIFT-OUT-VARS gives the output variables the values that the first SETQs do"
     :tags (lift-out-vars find-initializers remove-initializers))
  (let ((a (make-symbol "OUT-1")) (b (make-symbol "OUT-2")))
    (flet ((bindings-and-body (bindings &rest body)
             (let ((lifted (lift-out-vars (list* 'let bindings (copy-tree body)))))
               (list (second lifted) (cddr lifted)))))
      (expect-equal (list (list (list a 2) (list b 1)) '(5))
                    (bindings-and-body (list a b) (list 'setq b 1) (list 'setq a 2) 5))
      (expect-equal (list (list (list a 2) b) (list '(setq x 1) 5))
                    (bindings-and-body (list (list a nil) b) '(setq x 1) (list 'setq a 2) 5))
      (expect-equal (list (list a b) '(5)) (bindings-and-body (list a b) 5))
      ;; SERIES lifts these values out too, and some are lost.
      (unless (classic-p)
        (dolist (body (list (list (list 'setq a (list 'list b)) (list 'setq b 1) 5)
                            (list (list 'setq 'x 1) (list 'setq a 'x) 5)
                            (list (list 'setq 'x a) (list 'setq a 1) 5)
                            (list (list 'setq a (list 'print b)) (list 'setq a 1) 5)))
          (expect-equal (list (list a b) body) (apply #'bindings-and-body (list a b) body)))
        (expect-equal (list (list (list a '(print 1)) b) (list (list 'setq a 2) 5))
                      (bindings-and-body (list a b) (list 'setq a '(print 1)) (list 'setq a 2) 5))
        (expect-equal (list (list (list a 1) b) (list (list 'setq a (list '1+ a)) 5))
                      (bindings-and-body (list a b) (list 'setq a 1) (list 'setq a (list '1+ a)) 5))))))

(deftest collect-of-an-empty-list
    (:suite code-generation-branches
     :claim "a list that is known to be empty can be collected beside other values"
     :tags (lift-out-vars find-initializers))
  (dolist (example '(((nil 1) (list (collect x) 1))
                     ((nil nil) (list (collect x) (collect x)))
                     ((nil 0) (list (collect x) (collect-sum x)))
                     (nil (values (collect x) 1))))
    (fixed-fault nil (first example) `(let ((x (scan '()))) ,(second example))
                 "COLLECT of an empty list beside another value"))
  (fixed-fault nil '(nil 1) '(let ((x (scan nil))) (list (collect x) 1))
               "COLLECT of an empty list beside another value")
  ;; SERIES gives the right result for these.
  (dolist (example '((nil (collect x)) ((nil 3) (list (collect x) (collect-first x 3)))))
    (expect-equal (first example) (both-ways `(let ((x (scan '()))) ,(second example))))))

(deftest output-already-assigned
    (:suite code-generation-branches
     :claim "CODIFY leaves out the output that a variable of the user's already has"
     :tags (codify))
  (let ((assigned (port 'a)) (wanted (port 'b)) (*user-names* '()))
    (setf (free-out assigned) 'x)
    (expect-equal 2
                  (eval (codify (fragment '() (list assigned wanted) '()
                                          :prolog (makeprolog (copy-tree '((setq a 1) (setq b 2))))
                                          :aux (list (list (list 'a t) (list 'b t)))))))))

(deftest physical-fragments-with-wrappers
    (:suite code-generation-branches
     :claim "an optimizable function that opens a file works without optimization too"
     :tags (frag->physical))
  (delete-test-file)
  (expect-equal '(t (1 2))
                (both-ways-after
                 '(defun write-numbers (numbers)
                   (declare (optimizable-series-function))
                   (collect-file test-file numbers))
                 '(progn
                   (delete-test-file)
                   (list (write-numbers #Z(1 2)) (collect (scan-file test-file))))))
  (delete-test-file))

(deftest defaults-of-another-type
    (:suite code-generation-branches
     :claim "a default can be of another type than the elements, in series and in collectors"
     :tags (propagate-types previous expand spread collect-first collect-last collect-nth
            collect-max collect-min))
  (flet ((check (example &optional (fault-p t))
           (let ((form `(let ((x (map-fn 'fixnum #'1+ #Z(1 2)))) ,(second example))))
             (if fault-p
                 (fixed-fault nil (first example) form
                              "a default that isn't of the type of the elements" :lisps '(:sbcl))
                 (expect-equal (first example) (both-ways form))))))
    (mapc #'check '(((nil 2 3) (collect (spread #Z(1 0) x)))
                    ((a 2 3) (collect (spread #Z(1 0) x 'a)))
                    ((nil 2) (collect (expand #Z(nil t) x)))
                    ((nil 2) (collect (previous x)))
                    ((a 2) (collect (previous x 'a)))
                    ((a a) (collect (previous x 'a 2)))
                    ((0 a) (collect (previous (previous x 'a) 0)))
                    (2 (collect-last (previous x)))
                    (2 (collect-first x 'a))
                    (3 (collect-last x 'a))
                    (a (collect-nth 3 x 'a))
                    ((a 2 3) (let ((d (car (list 'a)))) (collect (spread #Z(1 0) x d))))
                    ((a 2 3) (collect (spread #Z(1 0) x (car (list 'a)))))))
    ;; SERIES gives the right result for these.
    (dolist (example '(((0 2 3) (collect (spread #Z(1 0) x 0)))
                       ((0 2 3) (let ((d (car (list 0))))
                                  (declare (type fixnum d))
                                  (collect (spread #Z(1 0) x d))))
                       (3 (collect-max #Z(1 2) x 'a))
                       (a (collect-max (scan '()) x 'a))
                       (2 (collect-min #Z(1 2) x))
                       (a (collect-min (scan '()) x 'a))))
      (check example nil))
    (mapc #'check '((a (collect-max (choose-if #'evenp #Z(1 3)) x 'a))
                    (a (collect-min (choose-if #'evenp #Z(1 3)) x 'a)))))
  (fixed-fault nil '((a 1) (nil b 1) (c nil 2))
               '(progn
                 (defun shifted (x d)
                   (declare (optimizable-series-function) (type (series fixnum) x))
                   (previous x d))
                 (defun shifted-once-more (x d)
                   (declare (optimizable-series-function))
                   (previous (previous x d)))
                 (let ((x (map-fn 'fixnum #'1- #Z(2 3 4))))
                   (list (collect (until-if #'(lambda (e) (eql e 2)) (shifted x 'a)))
                         (collect (shifted-once-more x 'b))
                         (collect (spread #Z(0 1) (shifted (subseries x 1) 'c))))))
               "a default that isn't of the type of the elements" :lisps '(:sbcl)))
