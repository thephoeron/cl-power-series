;;;; kernel/tests/branches/merging.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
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
  #-sbcl (when (classic-p) (skip-trial "Standard Common Lisp has no time limit."))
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

(deftest unbounded-series-with-several-readers
    (:suite merging-branches
     :claim "a loop goes on when all the readers of an unbounded series have ended"
     :tags (off-line-merge make-read-arg-completely))
  #-sbcl (skip-trial "Standard Common Lisp has no time limit.")
  #+sbcl (known-fault nil '(0 1)
                      '(handler-case
                        (sb-ext:with-timeout 1
                          (let ((x (scan-range)))
                            (list (collect-first x) (collect-first (choose-if #'plusp x)))))
                        (sb-ext:timeout () 'endless))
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
