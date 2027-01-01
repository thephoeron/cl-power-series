;;;; kernel/library/transducers.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors, for the changes since SERIES 2.2.11.
;;;; The code is from s-code.lisp of SERIES, whose notice is:
;;;;
;;;; Copyright Massachusetts Institute of Technology, Cambridge, Massachusetts.
;;;;
;;;; Permission to use, copy, modify, and distribute this software and its
;;;; documentation for any purpose and without fee is hereby granted,
;;;; provided that this copyright and permission notice appear in all
;;;; copies and supporting documentation, and that the name of M.I.T. not
;;;; be used in advertising or publicity pertaining to distribution of the
;;;; software without specific, written prior permission. M.I.T. makes no
;;;; representations about the suitability of this software for any
;;;; purpose.  It is provided "as is" without express or implied warranty.
;;;;
;;;;     M.I.T. DISCLAIMS ALL WARRANTIES WITH REGARD TO THIS SOFTWARE, INCLUDING
;;;;     ALL IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS, IN NO EVENT SHALL
;;;;     M.I.T. BE LIABLE FOR ANY SPECIAL, INDIRECT OR CONSEQUENTIAL DAMAGES OR
;;;;     ANY DAMAGES WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS,
;;;;     WHETHER IN AN ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION,
;;;;     ARISING OUT OF OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS
;;;;     SOFTWARE.

;;;; Transducers: from series to series.

(in-package #:series-kernel)

;; API
(defS previous (items &optional (default nil) (amount 1))
  "(previous items &optional (default nil) (amount 1))

The series returned by PREVIOUS is the same as the input series ITEMS
except that it is shifted to the right by the positive integer AMOUNT.  The
shifting is done by inserting AMOUNT copies of DEFAULT before ITEMS and
discarding AMOUNT elements from the end of ITEMS."
  (cond ((eql amount 1)
         (fragl ((items t) (default)) ((shifted-items t))
                ((shifted-items (series-element-type items default))
                 (state (series-element-type items default) default))
                ()
                ()
                ((setq shifted-items state) (setq state items))
                ()
                ()
                nil)) ; series dataflow constraint takes care
        (t (fragl ((items t) (default) (amount)) ((shifted-items t))
                  ((shifted-items (series-element-type items default))
                   (ring list (make-list (1+ amount) :initial-element default)))
                  ()
                  ((nconc ring ring))
                  ((rplaca ring items)
                   (setq ring (cdr ring))
                   (setq shifted-items (car ring)))
                  ()
                  ()
                  nil)))) ; series dataflow constraint takes care

;; API
(defS latch (items &key (after nil) (before nil) (pre nil pre-p) (post nil post-p))
  "(latch items &key after before pre post)

The series returned by LATCH is the same as the input series ITEMS except
that some of the elements are replaced by other values.  LATCH acts like a
LATCH electronic circuit component.  Each input element causes the creation
of a corresponding output element.  After a specified number of non-null
input elements have been encountered, the latch is triggered and the output
mode is permanently changed.

The :AFTER and :BEFORE arguments specify the latch point.  The latch point
is just after the :AFTER-th non-null element in ITEMS or just before the
:BEFORE-th non-null element.  If neither :AFTER nor :BEFORE is specified,
an :AFTER of 1 is assumed.  If both are specified, it is an error.

If a :PRE is specified, every element prior to the latch point is replaced
by this value.  If a :POST is specified, every element after the latch
point is replaced by this value.  If neither is specified, a :POST of NIL
is assumed."
  (progn (when (and after before)
           (ers 79 "~%:AFTER and :BEFORE both specified in a call on LATCH."))
         (when (not (or before after))
           (setq after 1))
         (when (null pre-p)
           (setq post-p t))
         (cond (after
                (fragl ((items t) (after) (pre) (pre-p) (post) (post-p))
                       ((masked-items t))
                       ((masked-items t)
                        (state fixnum after))
                       ()
                       ()
                       ((cond ((plusp state) (if items (decf state))
                               (setq masked-items (if pre-p pre items)))
                              (t (setq masked-items (if post-p post items))))) ()
                       ()
                       nil)) ; series dataflow constraint takes care
               (t (fragl ((items t) (before) (pre) (pre-p) (post) (post-p))
                         ((masked-items t))
                         ((masked-items t)
                          (state fixnum before))
                         ()
                         ()
                         ((cond ((and (plusp state)
                                      (or (null items)
                                          (not (zerop (setq state (1- state))))))
                                 (setq masked-items (if pre-p pre items)))
                                (t (setq masked-items
                                         (if post-p post items)))))
                         ()
                         ()
                         nil))))) ; series dataflow constraint takes care

(defS until1 (bools items)
  "Returns ITEMS up to, but not including, the first non-null element of BOOLS."
  (fragl ((bools t) (items t)) ((items t)) () ()
         ()
         ((if bools (go end)))
         ()
         ()
         nil))

;; API
(defS until (bools items-1 &rest items-i)
  "(until bools items-1 &rest series-inputs)

Returns ITEMS-I up to, but not including, the first non-null element of BOOLS."
  (if (null items-i)
      (until1 bools items-1)
      (apply #'cotruncate
             (mapcar #'(lambda (i) (until1 bools i)) (cons items-1 items-i))))
  :optimizer
  (cl:let ((extra-ins (mapcar #'(lambda (x) (declare (ignore x))
                                  (list (gensym "ITEMS") t))
                              items-i)))
    (apply-literal-frag
     (list* `(((bools t) (items t) ,@extra-ins)
              ((items t) ,@(copy-tree extra-ins))
              () ()
              () ((if bools (go end))) () () nil)
            bools items-1 items-i))))

(defS until-if1 (pred items other-items)
  "Returns ITEMS up to, but not including, the first element which satisfies PRED."
  (fragl ((pred) (items t) (other-items t)) ((other-items t)) () ()
         () ((if (cl:funcall pred items) (go end))) () () nil))

;; API
(defS until-if (pred items-1 &rest items-i)
  "(until-if pred items-1 &rest series-inputs)

Returns ITEMS-i up to, but not including, the first element which
satisfies PRED."
  (if (null items-i)
      (until-if1 pred items-1 items-1)
      (apply #'cotruncate
             (mapcar #'(lambda (i) (until-if1 pred items-1 i))
                     (cons items-1 items-i))))
  :optimizer
  (cl:let* ((params nil)
            (frag (make-frag :impure nil))
            (item-vars (n-gensyms (1+ (length items-i)) (symbol-name '#:items-)))
            (*state* nil))
    (multiple-value-setq (pred params) (handle-fn-arg frag pred params))
    (setq params (mapcar #'retify (nconc params (cons items-1 items-i))))
    (dolist (var item-vars)
      (+arg (make-sym :var var :series-var-p t) frag)
      (+ret (make-sym :var var :series-var-p t) frag))
    (setf (body frag)
          `((if ,(car (handle-fn-call frag nil pred (list (car item-vars)) t))
                (go ,end))))
    (apply-frag frag params)))

;; API
(defS positions (bools)
  "(positions bools)

Returns a series of the positions of non-null elements in bools.
Positions are counted from 0."
  (fragl ((bools t -X-)) ((index t)) ((index fixnum -1))
         ()
         ()
         (L -X- (incf index) (if (not bools) (go L))) () () nil))

;; API
(defS mask (monotonic-indices)
  "(mask monotonic-indices)

Creates a series containing T in the indicated positions and NIL
elsewhere.  The positions must be a strictly increasing series of
non-negative integers."
  (fragl ((monotonic-indices t -x- d)) ((bools t))
         ((bools boolean t) (index fixnum 0))
         ()
         ()
         ((if (not bools) (go f))
          -x- (go f) d (setq index -1)
          f (setq bools (and (not (minusp index))
                             (= (prog1 index (incf index))
                                monotonic-indices))))
         () () nil))

;; API
(defS choose (bools &optional (items nil items-p))
  "(choose bools &optional (items bools))

Chooses the elements of ITEMS corresponding to non-null elements of
BOOLS.  If ITEMS is not given, then the non-null elements of BOOLS is
returned"
  (cond (items-p
         (fragl ((bools t) (items t)) ((items t -X-)) () ()
                () ((if (not bools) (go F)) -X- F) () () nil))
        (t (fragl ((bools t -X-)) ((bools t)) () ()
                  () (L -X- (if (not bools) (go L))) () () nil))))

;; API
(defS choose-if (pred items)
  "(choose-if pred items)

Chooses the elements of ITEMS for which PRED is non-null."
  (cl:flet ((gen-unopt ()
              (fragl ((pred) (items t -X-)) ((items t)) () ()
                     () (L -X- (if (not (cl:funcall pred items)) (go L))) () () nil)))
    (eoptif-q
      (funcase (fun pred)
        ((name anonymous)
         (efragl ((items t -X-))
                 `(((items t)) () ()
                   ()
                   (L -X- (if (not (,(if (symbolp fun) fun (process-fn fun)) items))
                              (go L)))
                   () () nil)))
        (t
         (gen-unopt)))
      (gen-unopt))))

;; API
(defS expand (bools items &optional (default nil))
  "(expand bools items &optional (default nil))

The output contains the elements of the input series ITEMS spread out
into the positions specified by the non-null elements in BOOLS---that
is, ITEMS[j] is in the position occupied by the jth non-null element
in BOOLS.  The other positions in the output are occupied by DEFAULT.
The output stops as soon as BOOLS runs out of elements or a non-null
element in BOOLS is encountered for which there is no corresponding
element in ITEMS."
  (fragl ((bools t) (items t -X-) (default)) ((expanded t))
         ((expanded (series-element-type items default)))
         ()
         ()
         ((when (not bools) (setq expanded default) (go F))
          -X- (setq expanded items)
          F)
         () () nil))

;; API
(defS spread (gaps items &optional (default nil))
  "(spread gaps items &optional (default nil)

SPREAD is quite similar to EXPAND, except instead of giving booleans
on where to put the items, GAPS are specified which indicate how far
apart the items should be.  A gap of 0 means the items will be
adjacent."
  (fragl ((gaps t) (items t) (default)) ((expanded t -X-))
         ((expanded (series-element-type items default)) (count fixnum))
         ()
         ()
         ((setq count gaps)
          L (setq expanded (if (zerop count) items default))
          -X-
          (when (plusp count) (decf count) (go L)))
         () () nil))

;; API
(defS subseries (items start &optional (below nil below-p))
  "(subseries items start &optional below)

SUBSERIES returns a series containing the elements of the input series
ITEMS indexed by the non-negative integers from START up to, but not
including, BELOW.  If BELOW is omitted or greater than the length of ITEMS,
the output goes all of the way to the end of ITEMS."
  (cond (below-p
         (fragl ((items t -X-) (start) (below)) ((items t))
                ((index (integer -1) -1))
                ()
                ()
                (LP -X-
                    (incf index)
                    (locally
                      (declare (type nonnegative-integer index))
                      (if (>= index below) (go end))
                      (if (< index start) (go LP))))
                () () nil))
        (t (fragl ((items t -X-) (start)) ((items t))
                  ((index integer (- -1 start)))
                  ()
                  ()
                  (LP -X-
                      (incf index)
                      (if (minusp index) (go LP)))
                  () () nil))))

;; API
(defS mingle (items1 items2 comparator)
  "(mingle items1 items2 comparator)

Merges two series into one, with the same elements and order as ITEMS1
and ITEMS2.

The COMPARATOR must accept two arguments and return non-null if and only if
its first argument is strictly less than its second argument (in some
appropriate sense).  At each step, the COMPARATOR is used to compare the
current elements in the two series.  If the current element from ITEMS2 is
strictly less than the current element from ITEMS1, the current element is
removed from ITEMS2 and transferred to the output.  Otherwise, the next
output element comes from ITEMS1. "
  (fragl ((items1 t -X1- F1) (items2 t -X2- F2) (comparator)) ((items t))
         ((items (or (series-element-type items1)
                     (series-element-type items2)))
          (need1 fixnum 1) (need2 fixnum 1))
         ()
         ()
         ((if (not (plusp need1)) (go F1))
          (setq need1 -1)
          -X1-
          (setq need1 0)
          F1 (if (not (plusp need2)) (go F2))
          (setq need2 -1)
          -X2-
          (setq need2 0)
          F2 (cond ((and (minusp need1) (minusp need2)) (go end))
                   ((minusp need1) (setq items items2) (setq need2 1))
                   ((minusp need2) (setq items items1) (setq need1 1))
                   ((not (cl:funcall comparator items2 items1))
                    (setq items items1) (setq need1 1))
                   (t (setq items items2) (setq need2 1))))
         () () nil))

;;; Concatenation

(defS catenate2 (items1 items2) ""
  (fragl ((items1 t -X- F) (items2 t -Y-)) ((items t))
         ((items t) (flag boolean nil))
         ()
         ()
         ((if flag (go B))
          -X- (setq items items1) (go D)
          F (setq flag t)
          B -Y- (setq items items2) D)
         () () nil))

;; API
(defS catenate (items1 items2 &rest more-items)
  "(catenate items1 items2 &rest more-items)

Concatenates two or more series end to end."
  (if more-items
      (catenate2 items1 (apply #'catenate items2 more-items))
      (catenate2 items1 items2))
  :optimizer
  (if more-items
      `(catenate2 ,items1 (catenate ,items2 ,@more-items))
      `(catenate2 ,items1 ,items2)))

#|
(defS collect-union (&rest items)
  "Collect the union of 0 or more series sets"
  (cond ((cddr items)
	 (collect 'set (apply #'catenate items)))
	(items
	 (collect 'list items))
	(t
	 nil))
  :optimizer
    (cond ((cddr items)
	   `(collect 'set (catenate ,@items)))
	  (items
	   (basic-collect-list items))
	  (t
	   nil))
  :trigger t)
|#

;;; Splitting

;; HELPER
(cl:defun image-of-with-datum (g datum)
  (cl:let (item)
    (loop (setq item (basic-do-next-in g))
          (when (or (null (gen-state g))
                    (eql (car item) datum))
            (return (cdr item))))))

;; OPTIMIZER
(cl:defun do-split (items stuff bools-p)
  (cl:let ((frag (make-frag :impure nil))
           (ivar (new-var 'splititems))
           (D (new-var 'dne)))
    (+arg (make-sym :var ivar :series-var-p t) frag)
    (dotimes (i (length stuff) i)
      (cl:let ((var (new-var 'h))
               (-X- (new-var '-z-))
               (S (new-var 'ss)))
        (+arg (make-sym :var var :series-var-p bools-p) frag)
        (+ret (make-sym :var ivar :series-var-p t :off-line-spot -X-) frag)
        (setf (body frag)
              `(,@(body frag)
                (if (not ,(if bools-p var `(cl:funcall ,var ,ivar))) (go ,S))
                ,-X-
                (go ,D)
                ,S))))
    (cl:let ((-X- (new-var '-Y-)))
      (+ret (make-sym :var ivar :series-var-p t :off-line-spot -X-) frag)
      (setf (body frag)
            `(,@(body frag)
              ,-X- ,D)))
    (apply-frag frag (cons items stuff))))

;; API
(defS split (items bools &rest more-bools)
  "(split items bools &rest more-bools)

Partition the input series ITEMS between several outputs.  If there
are N test inputs following ITEMS, then there are N+1 outputs.  Each
input element is placed in exactly one output series, depending on the
outcome of a sequence of tests.  If the element ITEMS[j] fails the
first K-1 tests and passes the kth test, it is put in the kth output.
If ITEMS[j] fails every test, it is placed in the last output.  In
addition, all output stops as soon as any series input runs out of
elements."
  (cl:let* ((pos-lists
             (apply #'map-fn t
                    #'(lambda (item &rest bools)
                        (cons (apply #'pos bools) item))
                    (promote-series items)
                    (list* bools (copy-list more-bools)))))
    (values-list
     (mapcar #'(lambda (i)
                 (make-image-series :alter-fn (alter-fn items)
                                    :image-fn #'image-of-with-datum
                                    :image-datum i
                                    :image-base pos-lists))
             (n-integers (+ 2 (length more-bools))))))
  :optimizer
  (do-split items (cons bools (copy-list more-bools)) t))

;; API
(defS split-if (items pred &rest more-pred)
  "(split-if items pred &rest more-pred)

Partition the input series ITEMS between several outputs.  If there
are N test inputs following ITEMS, then there are N+1 outputs.  Each
input element is placed in exactly one output series, depending on the
outcome of a sequence of tests.  If the element ITEMS[j] fails the
first K-1 predicate tests and passes the kth test, it is put in the
kth output.  If ITEMS[j] fails every test, it is placed in the last
output.  In addition, all output stops as soon as any series input
runs out of elements."
  (cl:let* ((preds (list* pred (copy-list more-pred))))
    ;; FIXME
    ;;
    ;; This is a really gross hack because I don't know how
    ;; this works.  According to bug 516952, the following
    ;; doesn't work
    ;;
    ;; (split-if (scan '(1 2 1 2 3)) (lambda (item) (evenp item)))
    ;;
    ;; What happens is something like '(1 (1 2 1 2 3) ..)
    ;; gets passed to pos-if, which is not expecting a list.
    ;;
    ;; However the obvious fix of just taking the car then fails for
    ;;
    ;; (split-if #z(1 2 1 2 3) (lambda (item) (evenp item)))
    ;;
    ;; because pos-if would have been passed the individual items.
    ;;
    ;; So the hack is to see if there is to have promote-series return
    ;; a second value that tells whether we're returning the series as
    ;; is (NIL) or we copied the series (T).  Then, if T, we take the
    ;; car of the item, otherwise just the item.
    ;;
    ;; If I (rtoy) were smarter I'd fix this better, but I'm
    ;; too stupid.
    (multiple-value-bind (ps altered)
        (promote-series items)
      (let ((pos-lists
             (map-fn t
                     #'(lambda (item)
                         (let ((it (if altered
                                       (car item)
                                       item)))
                           (cons (apply #'pos-if it preds) item)))
                     ps)))
        (values-list
         (mapcar #'(lambda (i)
                     (make-image-series :alter-fn (alter-fn items)
                                        :image-fn #'image-of-with-datum
                                        :image-datum i
                                        :image-base pos-lists))
                 (n-integers (+ 2 (length more-pred))))))))
  :optimizer
  (do-split items (cons pred (copy-list more-pred)) nil))

;; API
(defS every-nth (m n items)
  "Returns a series of every Nth element of ITEMS, after skipping M elements."
  (fragl ((m) (n) (items t -X-)) ((items t))
         ((count fixnum (1- m)))
         ()
         ()
         (L -X- (cond ((plusp count) (decf count) (go L))
                      (t (setq count (1- n))))) () () :args))

;; API
(defS chunk (m n &optional (items nil items-p))
  "(chunk m n items)

Break up the input series ITEMS into (possibly overlapping) chunks of
length M.  The starting positions of successive chunks differ by N.
The inputs M and N must both be positive integers.

CHUNK produces M output series.  The ith chunk consists of the ith
elements of the M outputs.  Suppose that the length of ITEMS is L.
The length of each output is the floor of 1+(L-M)/N.  The ith element
of the kth output is the (i*n+k)th element of ITEMS (i and k counting
from zero)."
  (progn
    (when (not items-p) ; it is actually n that is optional
      (setq items n)
      (setq n 1))
    (cond ((not (typep m 'positive-integer))
           (ers 63 "~%M argument " m " to CHUNK fails to be a positive integer."))
          ((not (typep n 'positive-integer))
           (ers 64 "~%N argument " n " to CHUNK fails to be a positive integer."))
          (t (values-list
              (mapcar #'(lambda (i)
                          (every-nth m n
                                     (if (zerop i)
                                         items
                                         (previous items nil i))))
                      (nreverse (n-integers m)))))))
  :optimizer
  (progn
    (when (not items-p) ; it is actually n that is optional
      (setq items n)
      (setq n 1))
    (cond ((not (typep m 'positive-integer))
           (rrs 3 "~%M argument " m " to CHUNK fails to be a positive integer."))
          ((not (typep n 'positive-integer))
           (rrs 4 "~%N argument " n " to CHUNK fails to be a positive integer."))
          (t (cl:let* ((vars (n-gensyms m (symbol-name '#:chunk-)))
                       (outs (mapcar #'(lambda (v) (list v t)) vars))
                       (auxes (mapcar #'(lambda (v)
                                          `(,v ,(copy-list
                                                 '(series-element-type in))))
                                      vars))
                       (setqs (mapcar #'(lambda (u v) (list 'setq u v))
                                      vars (cdr vars))))
               (apply-frag
                (literal-frag
                 `(((in t -X-)) ,outs ((count fixnum) ,@auxes) ()
                   ((setq count ,(1- m)))
                   (L -X- ,@setqs (setq ,(car (last vars)) in)
                      (cond ((plusp count) (decf count) (go L))
                            (t (setq count ,(1- n))))) () () :args))
                (list items)))))))
