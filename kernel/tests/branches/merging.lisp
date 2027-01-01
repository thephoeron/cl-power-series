;;;; kernel/tests/branches/merging.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The branches of the module merging that no other test reaches.
;;;; Covers merging/coercion, merging/substitution, merging/on-line and merging/off-line.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite merging-branches
  :parent branches
  :documentation "The branches of the module merging.")

(deftest off-line-output-coerced
    (:suite merging-branches
     :claim "with implicit mapping a constant beside a series becomes a series"
     :tags (series-coerce))
  (expect-equal '((1 5) (2 5))
                (with-implicit-mapping '(let ((x #Z(1 2))) (collect (map-fn t #'list x 5)))))
  (expect-equal '(1 1)
                (with-implicit-mapping '(let ((x #Z(1 2))) (collect (choose x (car '(1))))))))

(deftest constants-put-in-place
    (:suite merging-branches
     :claim "DO-SUBSTITUTION puts a constant where its variable is read, when that's safe"
     :tags (do-substitution))
  (flet ((left-and-body (constant &key epilog spot)
           (let* ((out (port 'a)) (in (port 'b))
                  (from (fragment '() (list out) (list (list 'setq 'a constant)) :epilog epilog))
                  (to (fragment (list in) '() '((print b)))))
             (setf (off-line-spot in) spot)
             (+dflow out in)
             (let ((*graph* (list from to)))
               (do-substitution)
               (list (length *graph*) (body to))))))
    (expect-equal '(1 ((print 5))) (left-and-body 5))
    (expect-equal '(1 ((print #\a))) (left-and-body #\a))
    (expect-equal '(1 ((print #'car))) (left-and-body '#'car))
    (expect-equal '(1 ((print '(1 2)))) (left-and-body ''(1 2)))
    (expect-equal '(2 ((print b))) (left-and-body '(some call)))
    (expect-equal '(2 ((print b))) (left-and-body 5 :epilog (list '(print 1))))
    (expect-equal '(2 ((print b))) (left-and-body 5 :spot '-b-))))

(deftest one-fragment-to-merge
    (:suite merging-branches
     :claim "ON-LINE-MERGE of one fragment is that fragment"
     :tags (on-line-merge))
  (let ((only (make-frag)))
    (expect-equal t (eq only (on-line-merge (list only))))))

(deftest value-before-the-first-element
    (:suite merging-branches
     :claim "an optimizable function can use a value of one input for each element of another"
     :tags (eval-on-first-cycle))
  (expect-equal '(6 7)
                (both-ways-after
                 '(defun add-the-sum (a b c)
                   (declare (optimizable-series-function))
                   (let ((sum (collect-sum (catenate a b))))
                     (map-fn t #'+ c (series sum))))
                 '(collect (add-the-sum #Z(1) #Z(2) #Z(3 4))))))

(deftest reading-to-the-end
    (:suite merging-branches
     :claim "MAKE-READ-ARG-COMPLETELY gives the other inputs an exit, unless they have one"
     :tags (make-read-arg-completely))
  (let ((read (port 'a :series-var-p t :off-line-spot '-a-))
        (without (port 'b :series-var-p t :off-line-spot '-b-))
        (with (port 'c :series-var-p t :off-line-spot '-c- :off-line-exit 'e)))
    (fragment (list read without with) '() (list '-a- '-b- '-c- (list 'if 'a (list 'go end)) 'e))
    (make-read-arg-completely read)
    (expect-equal '(nil t e)
                  (list (off-line-exit read)
                        (not (null (off-line-exit without)))
                        (off-line-exit with)))))

(deftest several-readers-of-a-series
    (:suite merging-branches
     :claim "a series can have several readers, whichever ends first"
     :tags (off-line-merge make-read-arg-completely some-other-termination))
  (expect-equal '((1 3 7) (nil t nil t nil))
                (both-ways '(let ((x (scan (list 1 3))))
                             (list (collect (catenate x #Z(7))) (collect (subseries (mask x) 0 5))))))
  (expect-equal '((1 2 3) (1 3 9))
                (both-ways '(let* ((a #Z(1 2 3)) (x (choose-if #'oddp a)))
                             (list (collect a) (collect (catenate x #Z(9)))))))
  (expect-equal '((1 2 3 7 8) (1 2 3 5 6))
                (both-ways '(let ((x (scan (list 1 2 3))))
                             (list (collect (catenate x #Z(7 8))) (collect (catenate x #Z(5 6)))))))
  (fixed-fault nil '(((1 . 5) (2 . 6)) (1 2 3 7))
               '(let ((x (scan (list 1 2 3))))
                 (list (collect (map-fn t #'cons x #Z(5 6))) (collect (catenate x #Z(7)))))
               "a series whose readers end at different times")
  (dolist (example '(((1 (1 2)) (collect-first x) (collect (subseries x 0 2)))
                     (((1 2) (1 2)) (collect (subseries x 0 2)) (collect (until #Z(nil nil t) x)))
                     (((1 2) (1 9))
                      (collect (until #Z(nil nil t) x)) (collect (catenate (subseries x 0 1) #Z(9))))
                     (((nil 1 nil 2) (0 1 0 2))
                      (collect (expand #Z(nil t nil t) x)) (collect (spread #Z(1 1) x 0)))))
    (fixed-fault nil (first example)
                 `(let ((x (map-fn t #'identity #Z(1 2 3 4 5)))) (list ,@(rest example)))
                 "a series whose readers end at different times")))

(deftest readers-with-elements-before-a-series
    (:suite merging-branches
     :claim "a reader that puts elements before a series gives them also when the series is empty"
     :tags (off-line-merge convert-to-reducer falls-through-p))
  (fixed-fault nil '((4 7) (5 8))
               '(let ((x (scan '())))
                 (list (collect (catenate #Z(4 7) x)) (collect (catenate #Z(5 8) x))))
               "readers that put elements before an empty series")
  (dolist (example '((((4 7) ()) (collect y)) (((4) ()) (collect (until-if #'oddp y)))
                     ((4 (4) ()) (collect-first y) (collect (until-if #'oddp y)))
                     ((11 ()) (collect-sum y))))
    (fixed-fault nil (first example)
                 `(let* ((x (scan '())) (y (catenate #Z(4 7) x)) (z (choose-if #'evenp x)))
                    (list ,@(rest example) (collect-first z)))
                 "readers that put elements before an empty series"))
  (dolist (example '((((4 7 1 2) 2) (1 2)) (((4 7 2) 2) (2)) (((4 7 1) ()) (1))))
    (expect-equal (first example)
                  (both-ways `(let* ((x (scan ',(second example)))
                                     (y (catenate #Z(4 7) x))
                                     (z (choose-if #'evenp x)))
                                (list (collect y) (collect-first z))))))
  (let ((definition '(defun evens-and-more (x)
                      (declare (optimizable-series-function 2) (off-line-port x))
                      (values (collect (choose-if #'evenp x)) (collect (catenate #Z(4 5) x))))))
    ;; EVAL can expand all of a PROGN before it evaluates any of it, as in Clasp.
    (eval definition)
    (fixed-fault nil '((() (4 5)) ((2) (4 5 1 2)))
                 `(progn ,definition
                         (mapcar #'(lambda (list)
                                     (multiple-value-list (evens-and-more (scan list))))
                                 '(() (1 2))))
                 "readers that put elements before an empty series"))
  (fixed-fault nil 9
               '(let ((g (gatherer (lambda (x)
                                     (let ((y (catenate #Z(4 5) x)) (z (choose-if #'evenp x)))
                                       (collect-sum y))))))
                 (result-of g))
               "readers that put elements before an empty series"))

(deftest readers-that-end-together
    (:suite merging-branches
     :claim "a loop goes on while several readers that end together still need it"
     :tags (check-termination make-test))
  (fixed-fault nil '((1 2 3) 6 1)
               '(let* ((x (map-fn t #'identity #Z(1 2 3 -1 5))) (y (until-if #'minusp x)))
                 (list (collect y) (collect-sum y) (collect-first x)))
               "several readers that end together")
  (fixed-fault nil '((1 2 3) 6 (1) 1 1)
               '(let* ((x (map-fn t #'identity #Z(1 2 3 -1 5)))
                       (y (until-if #'minusp x))
                       (z (until-if #'evenp x)))
                 (list (collect y) (collect-sum y) (collect z) (collect-sum z) (collect-first x)))
               "several readers that end together")
  ;; With a reader of all elements nothing was wrong.
  (expect-equal '((1 2 3) 6 1 5)
                (both-ways '(let* ((x (map-fn t #'identity #Z(1 2 3 -1 5)))
                                   (y (until-if #'minusp x)))
                             (list (collect y) (collect-sum y) (collect-first x)
                                   (collect-last x))))))

(deftest endless-choice-between-readers
    (:suite merging-branches
     :claim "a loop ends when a choice from two series is joined to another, and both are read as well"
     :tags (check-termination))
  ;; The loop calls nothing of the user's, so only a time limit can stop it.
  #-sbcl (when (classic-p) (skip-trial)) ; no time limit in standard Common Lisp
  (dolist (example '((((1 2 3) (4 5 6) (9)) (4 5 6) oddp)
                     (((1 2 3) (4 5) (4 10 9)) (4 5) evenp)
                     (((1 2 3) (4 5 6 7) (4 10 18 9)) (4 5 6 7) evenp)))
    (destructuring-bind (value elements test) example
      (let ((form `(let* ((a #Z(1 2 3)) (b (scan ',elements))
                          (x (choose-if #',test (map-fn t #'* a b))))
                     (list (collect a) (collect b) (collect (catenate x #Z(9)))))))
        (fixed-fault nil value
                     #+sbcl `(handler-case (sb-ext:with-timeout 1 ,form)
                               (sb-ext:timeout () 'endless))
                     #-sbcl form
                     "a choice from two series that others read too")))))

(defun within-time (form)
  "FORM with a time limit, if the Lisp has one.  The classic SERIES gets little, since it never ends."
  #+sbcl `(handler-case (sb-ext:with-timeout ,(if (classic-p) 1/2 20) ,form)
            (sb-ext:timeout () 'endless))
  #-sbcl form)

(deftest unbounded-series-with-several-readers
    (:suite merging-branches
     :claim "a loop over an unbounded series ends when all of its readers have ended"
     :tags (off-line-merge make-read-arg-completely merge-goals go-when-needs-are-met))
  #-sbcl (when (classic-p) (skip-trial)) ; no time limit in standard Common Lisp
  (dolist (example '(((0 1) (collect-first x) (collect-first (choose-if #'plusp x)))
                     ((1 0) (collect-first (choose-if #'plusp x)) (collect-first (choose-if #'evenp x)))
                     ((1 0 7)
                      (collect-first (choose-if #'plusp x)) (collect-first (choose-if #'evenp x))
                      (collect-nth 7 x))
                     ((1 (0 2 4) (1 3 5 7 9) 3)
                      (collect-first (choose-if #'plusp x))
                      (collect (subseries (choose-if #'evenp x) 0 3))
                      (collect (until-if #'(lambda (e) (> e 9)) (choose-if #'oddp x)))
                      (collect-nth 3 x))
                     ((0 6 0)
                      (collect-first (choose-if #'evenp x))
                      (collect-nth 2 (choose-if #'plusp (choose-if #'evenp x)))
                      (collect-first x))))
    (fixed-fault nil (first example)
                 (within-time `(let ((x (scan-range))) (list ,@(rest example))))
                 "an unbounded series whose readers all end"))
  (fixed-fault nil '(4 7)
               (within-time '(multiple-value-bind (even odd) (split-if (scan-range) #'evenp)
                              (list (collect-nth 2 even) (collect-nth 3 odd))))
               "an unbounded series whose readers all end"))

(deftest unbounded-scanners-with-several-readers
    (:suite merging-branches
     :claim "a loop over any unbounded series ends when all of its readers have ended"
     :tags (off-line-merge merge-goals go-when-needs-are-met))
  #-sbcl (when (classic-p) (skip-trial)) ; no time limit in standard Common Lisp
  (dolist (example '(((4 (4 7) 13) (scan-range :from 1 :by 3))
                     ((2 (3 3) 2) (series 1 2 3))
                     ((2 (4 8) 16) (scan-fn t #'(lambda () 1) #'(lambda (e) (* 2 e))))
                     ((6 (6 3) 3) (catenate #Z(6) (scan-range)))
                     ((0 (4 9) 16) (map-fn t #'* (scan-range) (scan-range)))
                     ((0 (3 6) 10) (collecting-fn t #'(lambda () 0) #'+ (scan-range)))))
    (fixed-fault nil (first example)
                 (within-time `(let ((x ,(second example)))
                                 (list (collect-first (choose-if #'evenp x))
                                       (collect (subseries (choose-if #'(lambda (e) (> e 2)) x) 0 2))
                                       (collect-nth 4 x))))
                 "an unbounded series whose readers all end")))

(deftest unbounded-series-through-a-choice
    (:suite merging-branches
     :claim "a loop ends with its readers when a choice from an unbounded series gives nothing more"
     :tags (check-termination go-when-needs-are-met))
  (expect-equal '(0 2)
                (both-ways '(let ((x (choose-if #'(lambda (e) (< e 3)) (scan-range))))
                             (list (collect-first x) (collect-nth 2 x)))))
  #-sbcl (when (classic-p) (skip-trial)) ; no time limit in standard Common Lisp
  (fixed-fault nil '(1 0 2)
               (within-time '(let* ((x (scan-range)) (y (choose-if #'(lambda (e) (< e 3)) x)))
                              (list (collect-first (choose-if #'plusp x))
                                    (collect-first y)
                                    (collect-nth 2 y))))
               "an unbounded series whose readers all end"))

(deftest unbounded-series-before-others
    (:suite merging-branches
     :claim "a part of a loop goes on after an unbounded series that nothing needs any more"
     :tags (off-line-merge merge-goals can-be-met-later-p ends-later-p add-late-flag))
  #-sbcl (when (classic-p) (skip-trial)) ; no time limit in standard Common Lisp
  (dolist (example '(((1 (0 1 2 a))
                      (collect-first (choose-if #'plusp x))
                      (collect (catenate (until-if #'(lambda (e) (> e 2)) x) #Z(a))))
                     ((1 (0 1 2 a) (0 b) 5)
                      (collect-first (choose-if #'plusp x))
                      (collect (catenate (until-if #'(lambda (e) (> e 2)) x) #Z(a)))
                      (collect (catenate (until-if #'plusp x) #Z(b)))
                      (collect-nth 5 x))
                     ((a b) (collect-first (catenate #Z(a) x)) (collect-first (catenate #Z(b) x)))))
    (fixed-fault nil (first example)
                 (within-time `(let ((x (scan-range))) (list ,@(rest example))))
                 "an unbounded series whose readers all end"))
  ;; Here the loop still needs one series when it doesn't need the other any more.
  (dolist (example '(((8 () (0 1)) (collect (subseries x 0 2)))
                     ((8 () 0) (collect-first (catenate x #Z(a))))))
    (fixed-fault nil (first example)
                 (within-time `(let* ((x (scan-range))
                                      (y (choose-if #'(lambda (e) (> e 4)) #Z(1 0 1 7 0 8)))
                                      (z (catenate #Z(1 2) y)))
                                 (list (collect-first (choose-if #'evenp y))
                                       (collect (until (map-fn t #'oddp z) x))
                                       ,(second example))))
                 "an unbounded series whose readers all end"))
  (fixed-fault nil '((a) (0 b) 0 0)
               (within-time '(let* ((x (scan-range))
                                    (y (choose-if #'evenp (scan-range)))
                                    (z (map-fn t #'+ x y)))
                              (list (collect (catenate (until-if #'plusp (choose-if #'plusp y)) #Z(a)))
                                    (collect (catenate (until-if #'plusp z) #Z(b)))
                                    (collect-first y)
                                    (collect-first x))))
               "an unbounded series whose readers all end")
  ;; Here nothing needs a value of one of the readers, but it has a side effect.
  (fixed-fault nil '(0 4 (6 5 4 3 2 1 0))
               (within-time '(let ((seen nil) (x (scan-range)))
                              (collect-ignore
                               (map-fn t #'(lambda (e) (push e seen)) (until-if #'(lambda (e) (> e 6)) x)))
                              (list (collect-first x) (collect-nth 2 (choose-if #'evenp x)) seen)))
               "an unbounded series whose readers all end"))

(deftest off-line-output-into-an-exit
    (:suite merging-branches
     :claim "OFF-LINE-MERGE turns the producer around when the consumer's input has an exit of its own"
     :tags (off-line-merge))
  (flet ((series-port (variable &rest options)
           (apply #'port variable :series-var-p t options)))
    (let* ((out (series-port 'r :off-line-spot '-r-))
           (in (series-port 'a :off-line-spot '-a- :off-line-exit 'e))
           (*graph* '())
           (sources (list (series-port 's) (series-port 't) (series-port 'u)))
           (inputs (list (series-port 'p) (series-port 'q) (series-port 'n)))
           (from (fragment inputs (list out) '((setq r (list p q n)) -r-)))
           (to (fragment (list in) (list (series-port 'o)) '(-a- (setq o a) e))))
      (setf (aux from) (list (list (list 'r t))) (aux to) (list (list (list 'o t))))
      (mapc #'(lambda (source input)
                (fragment '() (list source) '())
                (+dflow source input))
            sources inputs)
      (+dflow out in)
      (expect-equal 3 (length (args (off-line-merge from out to in)))))))

(deftest series-read-beside-one-that-ends-first
    (:suite merging-branches
     :claim "a reader of two series leaves all of each one to its other readers, whichever ends first"
     :tags (make-read-arg-completely))
  (flet ((example (reader &rest others)
           `(let* ((a (scan '(1))) (b (scan '(5 7))) (c (scan '(2 5 7))))
              a c
              (list (collect ,reader) ,@others))))
    (dolist (example
             '((((2 1) (5 7)) (map-fn t #'+ (catenate #Z(2) a) (catenate #Z(0 0 0) b)) (collect b))
               (((2 1) 5) (map-fn t #'+ (catenate #Z(2) a) (catenate #Z(0 0 0) b)) (collect-first b))
               (((2 1) 7) (map-fn t #'+ (catenate #Z(2) a) (catenate #Z(0 0 0) b)) (collect-and b))
               (((2 1) (5 7)) (map-fn t #'+ (catenate #Z(0 0 0) b) (catenate #Z(2) a)) (collect b))
               (((2 1) (1) (5 7))
                (map-fn t #'+ (catenate #Z(2) a) (catenate #Z(0 0 0) b)) (collect a) (collect b))
               (((6) (2 5 7)) (map-fn t #'+ (subseries a 0) (choose-if #'oddp c)) (collect c))
               (((6) (5 7)) (map-fn t #'+ (choose-if #'oddp a) (choose-if #'oddp b)) (collect b))
               (((1) (5 7)) (map-fn t #'+ (choose-if #'oddp a) (catenate #Z(0 0 0) b)) (collect b))
               (((0 nil 0) (5 7))
                (expand (catenate #Z(t nil) a) (catenate #Z(0 0 0 1) b)) (collect b))))
      (fixed-fault nil (first example) (apply #'example (rest example))
                   "a series that is read beside one that ends first"))
    ;; SERIES gives the right result for these.
    (dolist (example
             '(((((0 2 3) (0 1 1)) (5 7))
                (map-fn t #'list (catenate #Z(0 0 0) b) (catenate #Z(2) a) (catenate #Z(3) a))
                (collect b))
               ((((2 0 4) (1 0 5)) (5 7))
                (map-fn t #'list (catenate #Z(2) a) (catenate #Z(0 0 0) b) #Z(4 5 6)) (collect b))
               (((2) (5 7)) (map-fn t #'+ (until-if #'oddp c) (catenate #Z(0 0 0) b)) (collect b))
               (((7 8) (5 7)) (map-fn t #'+ (catenate #Z(2) a) (until-if #'evenp b)) (collect b))
               (((7) (5 7)) (map-fn t #'+ (catenate #Z(0) a) (subseries b 1)) (collect b))
               (((1) (5 7)) (map-fn t #'+ a (catenate #Z(0 0 0) b)) (collect b))))
      (expect-equal (first example) (both-ways (apply #'example (rest example)))))))
