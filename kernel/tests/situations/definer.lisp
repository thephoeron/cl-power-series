;;;; kernel/tests/situations/definer.lisp

;;;; Copyright (c) 2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; DEFINE-SERIES-OPERATOR: each of its options, each error, and what it makes. The classic
;;;; SERIES has no such thing, so these tests are skipped there. Covers
;;;; definers/series-operators, definers/fragment-parts and definers/operators.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite definer
  :parent situations
  :documentation "Operators that DEFINE-SERIES-OPERATOR defines.")

(defun defined-operator (name)
  "The symbol called NAME of defined-operators.lisp."
  (find-symbol (symbol-name name) '#:series-kernel/defined-operators))

(defun load-defined-operators ()
  "Compile defined-operators.lisp, take away what the compiler has defined, and load the result.
SERIES has nothing to report."
  (setf *last-series-error* nil)
  (let ((source (asdf:system-relative-pathname "cl-power-series"
                                               "kernel/tests/situations/defined-operators.lisp"))
        (*standard-output* (make-broadcast-stream)))
    (uiop:with-temporary-file (:pathname output :type (pathname-type (compile-file-pathname "a")))
      (compile-file source :output-file output)
      (dolist (name '(#:running-total #:total #:places #:marks #:mean))
        (funcall (fdefinition (list 'setf (tested-symbol '#:find-series-operator)))
                 nil (defined-operator name)))
      (load output)))
  (expect-equal nil *last-series-error*))

(defun in-loops (names form)
  "FORM with the symbols of defined-operators.lisp in the place of NAMES."
  (sublis (mapcar #'(lambda (name) (cons name (defined-operator name))) names) form))

(defun numbered (form)
  "FORM with a number in the place of each symbol without a package, the same for the same one."
  (let ((symbols '()))
    (labels ((walk (form)
               (cond ((consp form) (cons (walk (car form)) (walk (cdr form))))
                     ((and form (symbolp form) (null (symbol-package form)))
                      (pushnew form symbols)
                      (length (member form symbols)))
                     (t form))))
      (walk form))))

(defun loop-of (form)
  "The loop that SERIES makes of FORM, as NUMBERED has it, or NIL if it makes none."
  (optimized form)
  (numbered *last-series-loop*))

(defun without-report (value form)
  "Expect VALUE from FORM both ways, a loop where it's optimized, and nothing to report there."
  (expect-equal value (both-ways form))
  (expect-equal '(t nil) (list (not (null *last-series-loop*)) *last-series-error*)))

(defun definition-fails-p (form)
  "True if expanding FORM, a definition, signals the error that the definition is wrong."
  (handler-case (let ((*package* (find-package '#:series-kernel/tests)))
                  (macroexpand-1 form)
                  nil)
    (error (condition)
      (not (null (search "definition of the series operator" (princ-to-string condition)))))))

(deftest operators-of-a-compiled-file
    (:suite definer
     :claim "the compiled file alone defines its operators, which work further down in it and elsewhere"
     :tags (define-series-operator))
  (when (classic-p) (skip-trial))
  (load-defined-operators)
  (flet ((result (name &rest arguments)
           (apply (defined-operator name) arguments)))
    (expect-equal '(10/3 :none) (list (result '#:mean-of-totals '(1 2 3))
                                      (result '#:mean-of-totals '())))
    (expect-equal '(t nil t nil nil) (result '#:marked-places '(a nil b nil) 5))
    (expect-equal '(3 7) (result '#:totals-of-rows (list (make-series 1 2) (make-series 3 4)))))
  (without-report '(6 (11 13))
                  (in-loops '(total running-total)
                            '(list (total (scan '(1 2 3)))
                              (collect (running-total (scan '(1 2)) 10))))))

(deftest loops-as-those-of-series
    (:suite definer
     :claim "stated with :FRAGMENT, COLLECT-SUM, POSITIONS and MASK have the same loops as SERIES's own"
     :tags (define-series-operator))
  (when (classic-p) (skip-trial))
  (load-defined-operators)
  (loop for (own original) in '(((total (scan '(1 2 3))) (collect-sum (scan '(1 2 3))))
                                ((total (scan '(1 2)) 'fixnum) (collect-sum (scan '(1 2)) 'fixnum))
                                ((total (scan '(1.0)) 'single-float)
                                 (collect-sum (scan '(1.0)) 'single-float))
                                ((collect (places (scan '(a nil b)))) (collect (positions (scan '(a nil b)))))
                                ((collect (cotruncate (marks (scan '(0 2))) #Z(1 2 3)))
                                 (collect (cotruncate (mask (scan '(0 2))) #Z(1 2 3)))))
        do (expect-equal (loop-of original) (loop-of (in-loops '(total places marks) own)))))

(deftest values-as-those-of-series
    (:suite definer
     :trials 60
     :claim "stated with :FRAGMENT, COLLECT-SUM, POSITIONS and MASK give what SERIES's own give"
     :tags (define-series-operator))
  (when (classic-p) (skip-trial))
  (unless (and (find-package '#:series-kernel/defined-operators)
               (fboundp (defined-operator '#:total)))
    (load-defined-operators))
  (with-factors ((numbers (list-of (integers -9 9)))
                 (bools (list-of (booleans) :max-length 20))
                 (length (integers 1 25)))
    (let ((form `(list (total (scan ',numbers))
                       (total (places (scan ',bools)) 'integer)
                       (collect (places (scan ',bools)))
                       (collect (subseries (marks (places (scan ',bools))) 0 ,length))
                       (let* ((bools (scan ',bools))
                              (both (map-fn t #'list (marks (places bools)) (scan ',numbers))))
                         (list (collect-length bools) (collect both))))))
      (expect-equal (both-ways (sublis '((total . collect-sum) (places . positions) (marks . mask))
                                       form))
                    (both-ways (in-loops '(total places marks) form))))))

(deftest operator-from-a-form
    (:suite definer
     :claim ":FUSED makes the loop, and the code without one"
     :tags (define-series-operator))
  (when (classic-p) (skip-trial))
  (expect-equal 'summed
                (values-of '(define-series-operator summed (numbers &optional (start 0))
                             (:documentation "The sums so far.")
                             (:fused `(collecting-fn 'number (let ((s ,start)) #'(lambda () s))
                                       #'+ ,numbers)))))
  (without-report '(1 3 6) '(collect (summed (scan '(1 2 3)))))
  (expect-equal nil (calls-p '#:summed *last-series-loop*))
  (without-report '(11 13) '(collect (summed (scan '(1 2)) 10)))
  (expect-equal '((1 3) (3 7)) (both-ways '(mapcar #'(lambda (series) (collect series))
                                            (mapcar #'summed (list #Z(1 2) #Z(3 4))))))
  ;; The form can be one of the arguments, a constant, or a call of a LAMBDA expression.
  (values-of '(define-series-operator unchanged (items) (:fused items)))
  (without-report '((1 2) 3) '(let ((numbers (scan '(1 2))))
                               (list (collect (unchanged numbers)) (collect-sum numbers))))
  (values-of '(define-series-operator five () (:returns-series nil) (:fused 5)))
  (without-report '(5 (6 7)) '(list (five) (collect (map-fn 'number #'+ (scan '(1 2)) (series (five))))))
  (values-of '(define-series-operator added (first second)
               (:fused `((lambda (one other) (map-fn 'number #'+ one other)) ,first ,second))))
  (without-report '(5 7) '(collect (added (scan '(1 2)) (scan '(4 5)))))
  ;; The variables of the code without a loop are its own, so this binding can't catch one.
  (values-of '(define-series-operator offset (numbers amount)
               (:fused `(let* ((numbers 100))
                         (map-fn 'number #'(lambda (x) (+ x numbers ,amount)) ,numbers)))))
  (expect-equal '(111 112) (unoptimized '(collect (offset #Z(1 2) 10)))))

(deftest operator-from-values
    (:suite definer
     :claim ":UNFUSED gives the values without a loop, and blocks the optimization if it's alone"
     :tags (define-series-operator))
  (when (classic-p) (skip-trial))
  (values-of '(define-series-operator backwards (items)
               (:unfused (scan (reverse (collect items))))))
  (expect-values '((3 2 1) 13) (with-violation-number '(collect (backwards (scan '(1 2 3))))))
  (expect-equal '(3 2 1) (both-ways '(collect (backwards (scan '(1 2 3))))))
  (values-of '(define-series-operator listed (&rest items)
               (:fused `(make-series :fused ,@items))
               (:unfused (apply #'make-series :unfused items))))
  (expect-equal '(:fused 1 2) (optimized '(collect (listed 1 2))))
  (expect-equal '(:unfused 1 2) (unoptimized '(collect (listed 1 2))))
  ;; The names of collectors can be used there as they are.
  (setf *last-series-error* nil)
  (values-of '(define-series-operator spread-of (numbers)
               (:returns-series nil)
               (:unfused (- (collect-max numbers) (collect-min numbers)))))
  (expect-equal nil *last-series-error*)
  (expect-equal 4 (both-ways '(spread-of (scan '(3 1 5))))))

(deftest parameters-that-are-not-supplied
    (:suite definer
     :claim "defaults, and variables that say if an argument is supplied, work both ways"
     :tags (define-series-operator))
  (when (classic-p) (skip-trial))
  (let ((*error-output* (make-broadcast-stream)))
    (handler-bind ((warning #'muffle-warning)) ; some Lisps don't like &OPTIONAL with &KEY
      (values-of '(define-series-operator noted
                   (items &optional (by 'one by-p) (to 2) &key (from '(0) from-p) ((:with other) nil other-p))
                   (:fused `(map-fn t #'(lambda (x)
                                          (list x ,by ,(if by-p :by :no) ,to ,from ,(if from-p :from :no)
                                                ,other ,(if other-p :with :no)))
                             ,items))))))
  (loop for (arguments . expected) in '((() one :no 2 (0) :no nil :no)
                                        ((1) 1 :by 2 (0) :no nil :no)
                                        ((1 3) 1 :by 3 (0) :no nil :no)
                                        ((1 3 :from 4) 1 :by 3 4 :from nil :no)
                                        ((1 3 :with 4) 1 :by 3 (0) :no 4 :with)
                                        ((1 3 :with 4 :from 5) 1 :by 3 5 :from 4 :with))
        do (without-report (list (cons 'a expected)) `(collect (noted (scan '(a)) ,@arguments))))
  (values-of '(define-series-operator lenient (items &key (note :none) &allow-other-keys)
               (:fused `(map-fn t #'(lambda (x) (list x ,note)) ,items))))
  (without-report '((a :none)) '(collect (lenient (scan '(a)) :another 1)))
  (without-report '((a :note)) '(collect (lenient (scan '(a)) :another 1 :note :note)))
  (expect-equal '((a 1 :by 3 (0) :no 4 :with))
                (both-ways '(cl:let ((keyword :with)) (collect (noted #Z(a) 1 3 keyword 4))))))

(deftest ports-of-a-fragment
    (:suite definer
     :claim "the inputs and outputs of a :FRAGMENT can be off-line, several, or no series"
     :tags (define-series-operator))
  (when (classic-p) (skip-trial))
  (values-of '(define-series-operator parted (numbers)
               (:fragment
                (:inputs numbers)
                (:outputs (even :at give-even) (odd :at give-odd) (seen :series nil))
                (:variables (seen fixnum 0))
                (:body (incf seen)
                       (if (oddp numbers) (go odd-one))
                       (setq even numbers)
                       give-even
                       (go done)
                       odd-one
                       (setq odd numbers)
                       give-odd
                       done))))
  (without-report '((2 4) (1 3 5) 5)
                  '(multiple-value-bind (evens odds count) (parted (scan '(1 2 3 4 5)))
                    (list (collect evens) (collect odds) count)))
  ;; The second series goes on after the first has ended.
  (values-of '(define-series-operator chained (first second)
               (:fragment
                (:inputs (first :at from-first :at-end first-done) (second :at from-second))
                (:outputs item)
                (:variables (ended boolean nil))
                (:body (if ended (go second-one))
                       from-first
                       (setq item first)
                       (go done)
                       first-done
                       (setq ended t)
                       second-one
                       from-second
                       (setq item second)
                       done))))
  (without-report '(1 2 a b) '(collect (chained (scan '(1 2)) (scan '(a b)))))
  (without-report '(a) '(collect (chained (scan '()) (scan '(a)))))
  ;; An input can be the output, and a fragment can have no input.
  (values-of '(define-series-operator present (items)
               (:fragment (:inputs (items :at next)) (:outputs items)
                (:body again next (if (null items) (go again))))))
  (without-report '(1 2) '(collect (present (scan '(nil 1 nil 2)))))
  (values-of '(define-series-operator down-from (number)
               (:fragment (:outputs (count)) (:variables (count integer number) (unused))
                (:body (if (zerop count) (go :end)) (decf count)))))
  (without-report '(2 1 0) '(collect (down-from 3))))

(deftest code-of-a-fragment
    (:suite definer
     :claim "each part of the code of a :FRAGMENT runs where it belongs"
     :tags (define-series-operator))
  (when (classic-p) (skip-trial))
  (values-of '(define-series-operator framed (&rest items)
               (:returns-series nil)
               (:fragment
                (:outputs result)
                (:variables result (left list) item)
                (:prolog (setq left items) (push :start result))
                (:body (if (null left) (go :end))
                       (setq item (pop left))
                       (push `(got ,item ,@(list item)) result))
                (:epilog (push :end result) (setq result (reverse result))))))
  (without-report '(:start (got 1 1) (got 2 2) :end) '(framed 1 2))
  (without-report '(:start :end) '(framed))
  ;; Without any element, no more than the epilog is left, which needs the variable that it sets.
  (values-of '(define-series-operator stacked (items)
               (:returns-series nil)
               (:fragment (:inputs items) (:outputs all) (:variables (all list '()))
                (:body (push items all)) (:epilog (setq all (nreverse all))))))
  (without-report '(nil (1 2)) '(list (stacked (scan '())) (stacked (scan '(1 2)))))
  (values-of '(define-series-operator cells-of (list-of-items)
               (:fragment
                (:outputs item)
                (:variables (cell list) (rest list list-of-items) item)
                (:alterable (item new (setf (car cell) new)))
                (:body (if (endp rest) (go :end))
                       (setq cell rest item (car cell) rest (cdr rest))))))
  (without-report '(2 3) '(cl:let ((items (list 1 2)))
                           (let ((series (cells-of items)))
                             (alter series (map-fn t #'1+ series)))
                           items))
  ;; A variable that is a wrapper's own isn't among the :VARIABLES.
  (values-of '(define-series-operator lines-of (text)
               (:fragment
                (:outputs line)
                (:wrappers (:loop (code) `(with-input-from-string (stream text) ,code)))
                (:body (setq line (read-line stream nil nil))
                       (if (null line) (go :end))))))
  (without-report '("a" "b") '(collect (lines-of (format nil "a~%b"))))
  (values-of '(define-series-operator shown (items)
               (:returns-series nil)
               (:fragment
                (:inputs items)
                (:outputs text)
                (:variables (found list '()) text)
                (:wrappers (:epilog (code) `(cl:let ((*print-base* 2)) ,code))
                           (:all (code) `(cl:let ((*print-radix* t)) ,code)))
                (:body (push items found))
                (:epilog (setq text (prin1-to-string found))))))
  (without-report "(#b11 #b10)" '(shown (scan '(2 3)))))

(deftest types-of-a-fragment
    (:suite definer
     :claim "a quoted type in a call is the type of the variable, and any other form leaves it open"
     :tags (define-series-operator))
  (when (classic-p) (skip-trial))
  (load-defined-operators)
  (flet ((types (form)
           (let ((loop (loop-of (in-loops '(total) form))))
             (mapcar #'(lambda (name) (calls-p name loop)) '(#:fixnum #:coerce)))))
    (expect-equal '((t nil) (nil t) (nil nil))
                  (list (types '(total (scan '(1 2)) 'fixnum))
                        (types '(cl:let ((type 'fixnum)) (total (scan '(1 2)) type)))
                        (types '(total (scan '(1 2)) t)))))
  (expect-equal '(3 3.0) (both-ways (in-loops '(total)
                                              '(cl:let ((type 'single-float))
                                                (list (total #Z(1 2)) (total #Z(1 2) type))))))
  ;; Only a number is put in the place of its COERCE.
  (values-of '(define-series-operator coerced (first type)
               (:fragment (:outputs item) (:variables (given boolean nil) (item t (coerce first type)))
                (:body (if given (go :end)) (setq given t)))))
  (without-report '((3.0) (3.0) ((1 2)) (3))
                  '(cl:let ((three 3))
                    (list (collect (coerced 3 'single-float)) (collect (coerced three 'single-float))
                     (collect (coerced #(1 2) 'list)) (collect (coerced 3 't)))))
  (without-report '(:note :note) '(list (collect-first (coerced :note 't)) (collect-last (coerced :note 'symbol))))
  (expect-equal :error (handler-case (optimized '(collect (coerced 'a 'single-float)))
                         (error () :error)))
  ;; A parameter can have the name of a type, and a number that stands for it is none.
  (values-of '(define-series-operator counted-from (integer items)
               (:returns-series nil)
               (:fragment (:inputs items) (:outputs count) (:variables (count integer integer))
                (:body (setq count (if items (+ count 1) count))))))
  (without-report 5 '(counted-from 3 (scan '(a b))))
  (expect-equal nil (search "TYPE 3" (remove #\Newline (prin1-to-string *last-series-loop*))))
  ;; A type that has an unknown one inside isn't used in part.
  (values-of '(define-series-operator gathered (items type)
               (:returns-series nil)
               (:fragment (:inputs items) (:outputs all) (:variables (all (or null (vector type)) nil))
                (:body (setq all (concatenate 'vector all (list items)))))))
  (expect-equal t (both-ways '(cl:let ((type 'fixnum)) (equalp #(1 2) (gathered (scan '(1 2)) type)))))
  (expect-equal nil (calls-p '#:or (loop-of '(cl:let ((type 'fixnum)) (gathered (scan '(1 2)) type)))))
  (expect-equal t (calls-p '#:or (loop-of '(gathered (scan '(1 2)) 't)))))

(deftest arguments-of-a-fragment
    (:suite definer
     :claim "each argument of a :FRAGMENT is evaluated once and in order, also if it isn't used"
     :tags (define-series-operator))
  (when (classic-p) (skip-trial))
  (values-of '(define-series-operator repeated (item unused times)
               (:fragment (:outputs (item :at next)) (:variables (count fixnum 0))
                (:body (if (>= count times) (go :end)) (incf count) next))))
  (without-report '((a a a) (1 2 3))
                  '(cl:let ((seen '()))
                    (cl:flet ((note (number value) (setq seen (append seen (list number))) value))
                      (cl:let ((items (collect (repeated (note 1 'a) (note 2 nil) (note 3 3)))))
                        (list items seen)))))
  (without-report '(a a) '(collect (repeated 'a 'b 2))))

(deftest slots-and-superclasses
    (:suite definer
     :claim "an operator has slots that its options can read, and inherits from other operators"
     :tags (define-series-operator))
  (when (classic-p) (skip-trial))
  (values-of '(define-series-operator scaled (numbers)
               (:slots (factor :initarg :factor :initform 2) unused)
               (:fused `(map-fn 'number #'(lambda (x) (* ,factor x)) ,numbers))))
  (without-report '(2 4) '(collect (scaled (scan '(1 2)))))
  (values-of '(define-series-operator tripled (numbers)
               (:superclasses scaled)
               (:slots (factor :initform 3))))
  (without-report '(3 6) '(collect (tripled (scan '(1 2)))))
  (values-of '(setf (find-series-operator 'by-ten) (make-instance 'scaled :factor 10)))
  (without-report '((10 20) (2 4)) '(list (collect (by-ten (scan '(1 2)))) (collect (scaled #Z(1 2)))))
  (values-of '(define-series-operator scaled-total (numbers)
               (:slots (factor :initform 2) unused)
               (:returns-series nil)
               (:fragment (:inputs numbers) (:outputs sum) (:variables (sum number 0))
                (:body (setq sum (+ sum (* factor numbers)))))))
  (without-report 12 '(scaled-total (scan '(1 2 3))))
  (values-of '(define-series-operator counted-calls (items)
               (:slots (calls :initform 0))
               (:unfused (incf calls) (scan (list calls (collect-length items))))))
  (expect-equal '((1 1) (2 0)) (unoptimized '(list (collect (counted-calls #Z(a)))
                                              (collect (counted-calls #Z())))))
  ;; Without its own form for a loop, it mustn't have that of the superclass.
  (values-of '(define-series-operator halved (numbers)
               (:superclasses scaled)
               (:unfused (map-fn 'number #'(lambda (x) (/ x 2)) numbers))))
  (expect-equal '(1 2) (both-ways '(collect (halved (scan '(2 4))))))
  ;; A subclass of a collector is one too, also in what its :FRAGMENT gives back.
  (values-of '(define-series-operator squares-total (numbers)
               (:superclasses scaled-total)
               (:fragment (:inputs numbers) (:outputs sum) (:variables (sum number 0))
                (:body (setq sum (+ sum (* numbers numbers)))))))
  (without-report 14 '(squares-total (scan '(1 2 3))))
  ;; Ordinary classes can be there as well.
  (values-of '(defclass remark () ((remark :initform "a remark" :reader remark-of))))
  (values-of '(define-series-operator remarked (items)
               (:superclasses remark)
               (:fused `(map-fn t #'identity ,items))))
  (expect-equal '((1) "a remark") (both-ways '(list (collect (remarked #Z(1)))
                                               (remark-of (find-series-operator 'remarked))))))

(deftest collector-as-a-function
    (:suite definer
     :claim "a collector is a function, and a call of it begins a loop without any warning"
     :tags (define-series-operator find-series-operator))
  (when (classic-p) (skip-trial))
  (values-of '(define-series-operator largest (numbers)
               (:returns-series nil)
               (:fused `(collect-max ,numbers))))
  (expect-equal '(nil t) (both-ways '(list (macro-function 'largest)
                                      (eq #'largest (find-series-operator 'largest)))))
  (without-report 3 '(largest (scan '(1 3 2))))
  (expect-equal 3 (both-ways '(cl:funcall #'largest (scan '(1 3 2)))))
  ;; A Lisp can leave it at that, but where it asks for a loop, it gets one.
  (expect-equal t (calls-p '#:tagbody (cl:funcall (compiler-macro-function 'largest)
                                                  '(cl:funcall #'largest (scan '(1 3 2)))
                                                  nil)))
  (without-report 3 '(funcall #'largest (scan '(1 3 2))))
  (expect-equal '((2 4) 4 4)
                (both-ways '(list (mapcar #'largest (list #Z(1 2) #Z(4 3)))
                             (apply #'largest (list #Z(4 3)))
                             (cl:funcall 'largest #Z(4 3)))))
  ;; An ordinary variable: for a collector of SERIES, this gives warning 28, also inside a
  ;; function in the call of another one.
  (let ((*suppress-series-warnings* nil))
    (without-report 3 '(cl:let ((numbers (scan '(1 3 2)))) (largest numbers))))
  (expect-values '(3 28) (with-warning-number '(cl:let ((numbers (scan '(1 3 2)))) (collect-max numbers))))
  (expect-values '(3 28)
                 (with-warning-number '(cl:let ((numbers (scan '(1 3 2))))
                                        (largest (map-fn t #'(lambda (x) (+ x (collect-max numbers)))
                                                         (scan '(0)))))))
  (expect-equal 3 (both-ways '(locally (declare (notinline largest)) (largest (scan '(1 3 2))))))
  (expect-equal '(2 4) (both-ways '(collect (mapping ((row (scan '((1 2) (4 3))))) (largest (scan row))))))
  (expect-equal nil (calls-p '#:largest *last-series-loop*))
  ;; Inside a function, a call that can't be a loop stays a call.
  (values-of '(define-series-operator in-reverse (items) (:unfused (scan (reverse (collect items))))))
  (expect-equal '(2 4) (both-ways '(collect (map-fn t #'(lambda (row) (largest (in-reverse (scan row))))
                                             (scan '((1 2) (4 3)))))))
  (let ((call '(largest (in-reverse (scan '(1 2)))))
        (*suppress-series-warnings* t))
    (expect-equal t (eq call (cl:funcall (compiler-macro-function 'largest) call nil))))
  ;; There, the whole call is one loop, with the LET inside it.
  (without-report '(3 5) '(collect (map-fn t #'(lambda (row)
                                                 (largest (let ((numbers (scan row)))
                                                            (map-fn t #'1+ numbers))))
                                    (scan '((1 2) (4 3))))))
  (expect-equal '(nil nil) (list (calls-p '#:make-phys *last-series-loop*)
                                 (calls-p '#:generator *last-series-loop*)))
  ;; It can be given one element at a time.
  (expect-equal '(5) (both-ways '(multiple-value-list
                                  (gathering ((best largest)) (next-out best 4) (next-out best 5)))))
  (load-defined-operators)
  (expect-equal '(9) (both-ways (in-loops '(total)
                                          '(multiple-value-list
                                            (gathering ((sum total)) (next-out sum 4) (next-out sum 5)))))))

(deftest class-of-an-operator
    (:suite definer
     :claim "what Common Lisp does with classes works on an operator and its class"
     :tags (define-series-operator series-operator-class operator-lambda-list))
  (when (classic-p) (skip-trial))
  (values-of '(define-series-operator classy (items &optional (test #'identity))
               (:documentation "What is written here.")
               (:fused `(choose-if ,test ,items))))
  (expect-equal '(t t t t t) (both-ways '(cl:let ((class (find-class 'classy)))
                                          (list (eq class (class-of #'classy))
                                           (typep class 'series-operator-class)
                                           (typep #'classy 'classy)
                                           (typep #'classy 'function)
                                           (values (subtypep 'classy 'series-operator))))))
  (expect-equal '(items &optional (test #'identity))
                (both-ways '(operator-lambda-list (find-class 'classy))))
  (expect-equal (make-list 3 :initial-element "What is written here.")
                (both-ways '(list (documentation 'classy 'type)
                             (documentation #'classy 'function) (documentation #'classy t))))
  #-clisp ; it finds the docstrings of ordinary functions only, in this way
  (expect-equal "What is written here." (both-ways '(documentation 'classy 'function)))
  (expect-equal nil (both-ways '(documentation (find-series-operator 'collect-sum) t)))
  (expect-equal '("is an operator that returns series" "Lambda list: (" "What is written here."
                  "RETURNS-SERIES: T")
                (remove-if-not #'(lambda (part)
                                   (search part (unoptimized '(with-output-to-string (stream)
                                                               (describe-object #'classy stream)))))
                               '("is an operator that returns series" "Lambda list: ("
                                 "What is written here." "RETURNS-SERIES: T" "no such thing")))
  (values-of '(define-series-operator unset (items) (:slots a-slot) (:returns-series nil)
               (:unfused (collect items))))
  (expect-equal '("a collector" "A-SLOT: unbound")
                (remove-if-not #'(lambda (part)
                                   (search part (unoptimized '(with-output-to-string (stream)
                                                               (describe-object #'unset stream)))))
                               '("a collector" "A-SLOT: unbound" "Documentation")))
  ;; The operators of SERIES have a class for all of them, which says nothing of a lambda list.
  (expect-equal '("NAME: SCAN")
                (remove-if-not #'(lambda (part)
                                   (search part (unoptimized '(with-output-to-string (stream)
                                                               (describe-object
                                                                (find-series-operator 'scan) stream)))))
                               '("NAME: SCAN" "Lambda list")))
  (expect-equal '(t t t t t)
                (mapcar #'(lambda (form)
                            (not (null (search "CLASSY" (string-upcase (unoptimized form))))))
                        '((prin1-to-string #'classy)
                          (prin1-to-string (closer-mop:class-prototype (find-class 'classy)))
                          (with-output-to-string (stream)
                           (describe-object (closer-mop:class-prototype (find-class 'classy)) stream))
                          #-clasp ; its DESCRIBE fails for any function with slots
                          (with-output-to-string (stream) (describe #'classy stream))
                          #+clasp (prin1-to-string 'classy)
                          (with-output-to-string (stream) (describe (find-class 'classy) stream))))))

(deftest definition-that-changes
    (:suite definer
     :claim "a definition can be evaluated again with a change, and the name given to something else"
     :tags (define-series-operator find-series-operator defun))
  (when (classic-p) (skip-trial))
  (flet ((define (collector-p by)
           (values-of `(define-series-operator changing (numbers)
                         (:returns-series ,(not collector-p))
                         (:fused ,(if collector-p
                                      ``(* ,',by (collect-sum ,numbers))
                                      ``(map-fn 'number #'(lambda (x) (* ,',by x)) ,numbers)))))))
    (define nil 2)
    (without-report '(2 4) '(collect (changing (scan '(1 2)))))
    (define nil 3)
    (without-report '(3 6) '(collect (changing (scan '(1 2)))))
    (define t 2)
    (without-report 6 '(changing (scan '(1 2))))
    (define nil 2)
    (without-report '(2 4) '(collect (changing (scan '(1 2)))))
    (expect-equal nil (values-of '(compiler-macro-function 'changing)))
    (define t 2)
    (expect-equal '((5) nil) (both-ways-after '(defun changing (x) (list x))
                                              '(list (changing 5) (compiler-macro-function 'changing))))
    ;; The DEFUN of Common Lisp takes the function away, and then the compiler macro does nothing.
    (define t 2)
    (values-of '(setf (fdefinition 'changing) #'list))
    (expect-equal '(5) (both-ways '(changing 5)))
    (define t 2)
    (values-of '(fmakunbound 'changing))
    (expect-equal '(5) (both-ways-after '(defun changing (x) (list x)) '(changing 5)))
    (define t 2)
    (values-of '(setf (find-series-operator 'changing) nil))
    (expect-equal '(nil nil nil) (values-of '(list (fboundp 'changing) (find-series-operator 'changing)
                                              (compiler-macro-function 'changing))))))

(deftest definitions-that-are-wrong
    (:suite definer
     :claim "a wrong definition is an error that says so, when it's expanded"
     :tags (define-series-operator))
  (when (classic-p) (skip-trial))
  (dolist (definition
           `(("x" (a) (:fused a)) (nil (a) (:fused a))
             ;; options
             (x (a)) (x (a) :fused) (x (a) (:fussed a)) (x (a) (:fused a) (:fused a))
             (x (a) (:fused a) (:fragment (:outputs b)))
             (x (a) (:documentation) (:fused a)) (x (a) (:documentation b) (:fused a))
             (x (a) (:returns-series) (:fused a)) (x (a) (:returns-series 1) (:fused a))
             (x (a) (:slots a) (:fused a)) (x (a) (:slots (a :initform 1)) (:fused a))
             ;; parameters
             (x (&rest a) (:fused a)) (x (a &aux (b a)) (:fused a)) (x ((a b)) (:fused a))
             (x (&body a) (:unfused a))
             (x (a &optional (b (list a))) (:fused b)) (x (a &key (b a)) (:fragment (:outputs b)))
             (x (a &optional (b nil b-p) (c (if b-p 1 2))) (:fused c))
             ;; parts
             (x (a) (:fragment)) (x (a) (:fragment (:inputs a)))
             (x (a) (:fragment (:outputs b) (:code b))) (x (a) (:fragment (:outputs b) (:outputs c)))
             (x (a) (:fragment (:inputs b) (:outputs b))) (x (a) (:fragment (:inputs 1) (:outputs b)))
             (x (a) (:fragment (:inputs (a :on next)) (:outputs b) (:body next)))
             (x (a) (:fragment (:inputs (a :at)) (:outputs b) (:body next)))
             (x (a) (:fragment (:inputs ((a) :at next)) (:outputs b) (:body next)))
             (x (a) (:fragment (:inputs (a :at next)) (:outputs b) (:body (setq b a))))
             (x (a) (:fragment (:inputs (a :at next)) (:outputs b) (:body next (setq b a) next)))
             (x (a) (:fragment (:inputs (a :at next :at-end done)) (:outputs b) (:body next)))
             (x (a) (:fragment (:inputs (a :at-end done)) (:outputs b) (:body (setq b a) done)))
             (x (a) (:fragment (:inputs (a :at next)) (:outputs (b :at next)) (:body next)))
             (x (a) (:fragment (:inputs a) (:outputs b) (:variables (b t 1 2))))
             (x (a) (:fragment (:inputs a) (:outputs b) (:variables 1)))
             (x (a) (:fragment (:inputs a) (:outputs b) (:variables nil)))
             (x (a) (:fragment (:inputs a) (:outputs b) (:alterable (a c (print c)))))
             (x (a) (:fragment (:inputs a) (:outputs b) (:alterable (b (print c)))))
             (x (a) (:fragment (:inputs a) (:outputs b) (:wrappers (:body (code) code))))
             (x (a) (:fragment (:inputs a) (:outputs b) (:wrappers (:loop code))))
             ;; names
             (x (a) (:fragment (:inputs a) (:outputs b) (:variables (a fixnum))))
             (x (a) (:fragment (:inputs a) (:outputs b) (:body a (setq b a))))
             (x (list) (:fragment (:inputs list) (:outputs b) (:body (setq b (list list)))))
             (x (list) (:fragment (:inputs list) (:outputs b) (:body (setq b (mapcar #'list b)))))
             (x (a) (:fragment (:inputs a) (:outputs b) (:body (setq b '(a)))))
             (x (a) (:fragment (:inputs a) (:outputs b) (:variables (list list (list a)))))
             (x (a) (:fragment (:inputs a) (:outputs list) (:variables (list t) (b (or null list)))))
             ;; a parameter or a slot that is set
             (x (a) (:fragment (:inputs a) (:outputs b) (:variables (b t (setq a 1)))))
             (x (a) (:fragment (:inputs a) (:outputs b) (:alterable (b c (setq a c)))))
             (x (a) (:fragment (:inputs a) (:outputs b) (:prolog (setq a 1))))
             (x (a) (:fragment (:inputs a) (:outputs b) (:epilog (setq a 1))))
             (x (a c) (:fragment (:inputs a) (:outputs b) (:body (setq b a c 1))))
             (x (a) (:slots c) (:fragment (:inputs a) (:outputs b) (:body (setq c a))))
             (x (a) (:slots (c :initform 1)) (:fragment (:inputs a) (:outputs b) (:body (incf c))))
             (x (a) (:fragment (:inputs a) (:outputs b) (:body (let ((a a)) (setq b (incf a))))))
             ,@(mapcar #'(lambda (form)
                           `(x (a) (:fragment (:inputs a) (:outputs b) (:body (when a ,form)))))
                       '((setq a 1) (setq b 1 a 2) (psetq b 1 a 2) (setf a 1) (setf (car b) 1 a 2)
                         (psetf b 1 a 2) (multiple-value-setq (b a) (floor 1)) (incf a) (decf a 2)
                         (pop a) (push b a) (pushnew b a) (remf a :b) (rotatef b a) (shiftf a b 1)
                         (setf (values b a) (floor 1)) (setf (getf a :b) 1)
                         (setf (the fixnum a) 1) (incf (ldb (byte 1 0) a))
                         (setf (mask-field (byte 1 0) a) 1)))))
    (expect-equal (list definition t)
                  (list definition (definition-fails-p `(define-series-operator ,@definition)))))
  ;; These look like some of them, and are right.
  (dolist (definition
           `((x (a) (:slots b) (:fused a)) (x (a &optional (b 'a)) (:fused b))
             (x (a) (:superclasses series-operator))
             (x (a) (:fragment (:inputs a) (:outputs b) (:body (setq b '(c)))))
             (x (a) (:fragment (:inputs a) (:outputs b)
                     (:variables (b (or null (series-element-type c))) c)))
             ;; a place inside the value, or the value alone
             ,@(mapcar #'(lambda (form)
                           `(x (a) (:fragment (:inputs a) (:outputs b) (:body ,form))))
                       '((setf (car a) 1) (incf (aref a 0)) (push 1 (cdr a)) (pop (car a))
                         (setq b a) (psetf b a) (incf b a) (push a b) (pushnew a b)
                         (setf (getf b a) a) (shiftf b (car a) a) (setf (ldb (byte 1 a) b) a)
                         (setf (gethash 1 a) a) (setq b '(d (setq c 1)))))))
    (expect-equal (list definition nil)
                  (list definition (definition-fails-p `(define-series-operator ,@definition))))))
