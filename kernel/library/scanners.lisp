;;;; kernel/library/scanners.lisp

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

;;;; Scanners: from a value to a series.

(in-package #:series-kernel)

(deftype *type* ()
  "Any type. A type that holds this symbol until the type of a series takes its place has to mean
something to the compiler."
  t)

;; The variables that count in a SCAN-RANGE are declared to be of its type, so the
;; numbers that they start from are coerced to that type.  A compiler that folds
;; constants doesn't do this again in each cycle.

;; A loop counts from one step before the first number, and stops one step after the last.  Where
;; the type of the numbers leaves those out, it counts in a variable of a wider type.

;; HELPER
(cl:defun wider-number-type (type)
  "A type with the numbers of TYPE and those one step before and after them, or NIL when TYPE has
them. A step is a number of TYPE, or the negative of one."
  (cl:let ((least most-negative-fixnum) (most most-positive-fixnum))
    (cond ((subtypep type `(integer ,(ceiling least 2) ,(floor most 2))) 'fixnum)
          ((subtypep type 'fixnum) `(integer ,(* 2 least) ,(* 2 most)))
          (t (cl:let ((wider (find-if #'(lambda (wider) (subtypep type wider))
                                      '(integer short-float single-float double-float long-float
                                        float rational real))))
               (unless (subtypep wider type)
                 wider))))))

;; CODEGEN
(cl:defun narrow-range-frag (type wider bound-test)
  "The literal fragment of a SCAN-RANGE whose numbers are of TYPE, and which counts in the type
WIDER.  Its second input is the bound or the length, which BOUND-TEST compares with the variable
NEXT.  If BOUND-TEST is LENGTH, it is the length, and if NIL, there is no end."
  (cl:flet ((converted (form)
              (if (subtypep wider 'float)
                  `(coerce-maybe-fold ,form ',wider)
                  form)))
    `(((from) (bound) (by)) ((numbers t))
      ((next ,wider ,(converted '(- from by)))
       (numbers ,type)
       ,@(when (eq bound-test 'length) '((counter fixnum bound))))
      ()
      ()
      ((setq next (+ next ,(converted 'by)))
       ,@(cond ((eq bound-test 'length)
                '((if (not (plusp counter)) (go end))
                  (decf counter)))
               (bound-test `((if ,bound-test (go end)))))
       (setq numbers next))
      ()
      ()
      :args)))

;; HELPER
(cl:defun number-of-type (number type)
  "NUMBER, or the float nearest to it of the format of TYPE, if TYPE is a type of floats."
  (if (subtypep type '(or float (complex float)))
      (coerce number (or (wider-number-type type) type))
      number))

;; API
(defS scan-range (&key (from 0) (by 1)
                  (upto nil) (below nil)
                  (downto nil) (above nil)
                  (length nil) (type 'number))
  "(scan-range &key (:from 0) (:by 1) (:type 'number) :upto :below
                      :downto :above :length)

The function SCAN-RANGE returns a series of numbers starting with the :FROM argument (default
integer 0) and counting up by the :BY argument (default integer 1).  The :TYPE argument (default
NUMBER) is a type specifier indicating the type of numbers in the series produced.  The :TYPE
argument must be a (not necessarily proper) subtype of NUMBER.  The :FROM and :BY arguments must
be of that type.  For a type of floats they can be other real numbers too, which are converted.

One of the last five arguments may be used to specify the kind of end test to be used; these are
called termination arguments.  If :UPTO is specified, counting continues only so long as the
numbers generated are less than or equal to :UPTO.  If :BELOW is specified, counting continues
only so long as the numbers generated are less than :BELOW.  If :DOWNTO is specified, counting
continues only so long as the numbers generated are greater than or equal to :DOWNTO.  If :ABOVE
is specified, counting continues only so long as the numbers generated are greater than :ABOVE.
If :LENGTH is specified, it must be a non-negative integer and the output series has this length.

If none of the termination arguments are specified, the output has unbounded length.  If more than
one termination argument is specified, it is an error."
  (cl:let* ((*type* (optif (if (eq-car type 'quote)
                               (cadr type)
                               'number)
                           type))
            (wider (eoptif (wider-number-type *type*) nil)))
    (when (> (length (delete nil (list upto below downto above length))) 1)
      (ers 77 "~%Too many keywords specified in a call on SCAN-RANGE."))
    ;; The loop knows a quoted type, and converts the numbers itself.  Any other way, a first
    ;; number of the type makes the others be of it too.
    (eoptif (unless (eq-car type 'quote)
              (setq from `(number-of-type ,from ,type)))
            (setq from (number-of-type from type)))
    (cond (wider
           (apply-literal-frag
            (list (narrow-range-frag *type* wider
                                     (cond (upto '(> next bound))
                                           (below '(not (< next bound)))
                                           (downto '(< next bound))
                                           (above '(not (> next bound)))
                                           (length 'length)))
                  from (or upto below downto above length 0) by)))
          (upto
           (*fragl ((from) (upto) (by)) ((numbers t))
                   ((numbers *type* (coerce-maybe-fold (- from by) '*type*)))
                   ()
                   ()
                   ((setq numbers (+ numbers (coerce-maybe-fold by '*type*)))
                    (if (> numbers upto) (go end)))
                   ()
                   ()
                   :args))
          (below
           (*fragl ((from) (below) (by)) ((numbers t))
                   ((numbers *type* (coerce-maybe-fold (- from by) '*type*)))
                   ()
                   ()
                   ((setq numbers (+ numbers (coerce-maybe-fold by '*type*)))
                    (if (not (< numbers below)) (go end)))
                   ()
                   ()
                   :args))
          (downto
           (*fragl ((from) (downto) (by)) ((numbers t))
                   ((numbers *type* (coerce-maybe-fold (- from by) '*type*)))
                   ()
                   ()
                   ((setq numbers (+ numbers (coerce-maybe-fold by '*type*)))
                    (if (< numbers downto) (go end)))
                   ()
                   ()
                   :args))
          (above
           (*fragl ((from) (above) (by)) ((numbers t))
                   ((numbers *type* (coerce-maybe-fold (- from by) '*type*)))
                   ()
                   ()
                   ((setq numbers (+ numbers (coerce-maybe-fold by '*type*)))
                    (if (not (> numbers above)) (go end)))
                   ()
                   ()
                   :args))
          (length
           (*fragl ((from) (length) (by)) ((numbers t))
                   ((numbers *type* (coerce-maybe-fold (- from by) '*type*))
                    (counter fixnum length))
                   ()
                   ()
                   ((setq numbers (+ numbers (coerce-maybe-fold by '*type*)))
                    (if (not (plusp counter)) (go end))
                    (decf counter))
                   ()
                   ()
                   :args))
          (t (*fragl ((from) (by)) ((numbers t))
                     ((numbers *type* (coerce-maybe-fold (- from by) '*type*)))
                     ()
                     ()
                     ((setq numbers (+ numbers (coerce-maybe-fold by '*type*))))
                     ()
                     ()
                     :args)))))

;; CODEGEN
(defmacro null-scan (type)
  "A fragment that gives an empty series with elements of TYPE."
  `(efragl ()
           `(((elements t))
             ((elements ,,type))
             ()
             ()
             ((go end))
             ()
             ()
             nil)))

(defmacro limited-scan (type unopt-type-limit opt-type-limit unopt-limit &optional opt-limit)
  "A fragment that gives the elements of SEQ, an array whose length is known. TYPE is that of the
elements. Optimized, the length is OPT-LIMIT or OPT-TYPE-LIMIT, and OPT-TYPE-LIMIT is the limit in
the types. Unoptimized, these are UNOPT-LIMIT and UNOPT-TYPE-LIMIT."
  `(eoptif-q
     (*fragl ((seq) ,@(when opt-limit `((,opt-limit))))
             ((elements t))
             ((elements ,type)
              (temp t seq)
              (index (integer -1 ,@(when opt-type-limit
                                     `(,opt-type-limit))) -1))
             ((elements (setf (row-major-aref temp (the (integer-
                                                         0
                                                         ,@(when opt-type-limit
                                                             `(,opt-type-limit)))
                                                        index)) *alt*) temp index))
             ()
             ((incf index)
              (locally
                (declare (type (integer 0 ,opt-type-limit) index))
                (if (= index ,(or opt-limit opt-type-limit)) (go end))
                (setq elements (row-major-aref seq (the (integer-
                                                         0
                                                         ,@(when opt-type-limit
                                                             `(,opt-type-limit)))
                                                        index)))))
             ()
             ()
             :mutable)
     (*fragl ((seq) (,unopt-limit)) ((elements t))
             ((elements ,type)
              (temp t seq)
              (index (integer -1 ,@(when unopt-type-limit `(,unopt-type-limit))) -1))
             ((elements (setf (row-major-aref temp (the (integer-
                                                         0
                                                         ,@(when unopt-type-limit
                                                             `(,unopt-type-limit)))
                                                        index)) *alt*) temp index))
             ()
             ((incf index)
              (locally
                (declare (type (integer 0 ,@(when unopt-type-limit `(,unopt-type-limit))) index))
                (if (= index ,unopt-limit) (go end))
                (setq elements (row-major-aref seq (the (integer-
                                                         0
                                                         ,@(when unopt-type-limit
                                                             `(,unopt-type-limit)))
                                                        index)))))
             ()
             ()
             :mutable)))

(defmacro list-scan (type)
  "A fragment that gives the elements of the list SEQ, which are of TYPE."
  `(efragl ((seq))
           `(((elements t))
             ((elements ,,type)
              (listptr list seq)
              (parent list))
             ((elements (setf (car parent) *alt*) parent))
             ()
             ((if (endp listptr) (go end))
              (setq parent listptr)
              (setq elements (car listptr))
              (setq listptr (cdr listptr)))
             ()
             ()
             :mutable)))

;; API
(defS scan (seq-type &optional (seq nil seq-p))
  "(scan [seq-type] seq)

SCAN returns a series containing the elements of the sequence SEQ in order.  The SEQ-TYPE argument
is a type specifier indicating the type of sequence to be scanned; it must be a (not necessarily
proper) subtype of SEQUENCE.  If it is omitted, SEQ can be any sequence, which is slower than a
known type.  An array of several dimensions is scanned in row-major order."
  (cl:let (type limit *limit* *type*)
    (when (not seq-p) ; it is actually seq-type that is optional
      (setq seq seq-type)
      (setq seq-type nil))
    (multiple-value-setq (type limit *type*) (decode-seq-type (non-optq seq-type)))
    (cond ((member type '(list bag))
           (if (null seq)
               (null-scan (eoptif-q *type* t))
               (list-scan (eoptif-q *type* t))))
          (limit
           (setq *limit* limit)
           (if (= *limit* 0)
               (if (constantp seq)
                   (null-scan (eoptif *type* t))
                   (efragl ((seq))
                           `(((elements t))
                             ((elements ,(eoptif-q *type* t))
                              (temp t seq))
                             ()
                             ()
                             ((go end))
                             ()
                             ()
                             :args)))
               (limited-scan *type* nil *limit* limit)))
          ((not (eq type 'sequence)) ; some kind of array
           ;; Check to see if SEQ is constant.
           (if (constantp seq)
               (cl:let ((thing (if (symbolp seq)
                                   (symbol-value seq)
                                   seq)))
                 ;; THING should be either the SEQ or if SEQ is a
                 ;; symbol, the value of the symbol.
                 (when (and (consp seq) (eq (car seq) 'quote))
                   (setq thing (cadr seq)))
                 (setq limit (array-fill-pointer-or-total-size thing))
                 (when (eq *type* t)
                   (setq *type* (array-element-type thing)))
                 (if (= limit 0)
                     (null-scan (eoptif-q *type* t))
                     (progn
                       (setq *limit* limit)
                       (limited-scan *type* array-total-size-limit *limit* limit))))
               (efragl ((seq))
                       `(((elements t))
                         ((elements ,(eoptif-q *type* t))
                          (temp t seq)
                          (limit vector-index+ (array-fill-pointer-or-total-size seq))
                          (index -vector-index+ -1))
                         ((elements (setf (row-major-aref temp (the vector-index index)) *alt*)
                                    temp index))
                         ()
                         ((incf index)
                          (locally
                            (declare (type vector-index+ index))
                            (if (= index limit) (go end))
                            (setq elements (row-major-aref seq (the vector-index index)))))
                         ()
                         ()
                         :mutable))))
          (t
           (if (constantp seq)
               (if (null seq)
                   (null-scan (eoptif-q *type* t))
                   (cl:let ((thing seq))
                     (when (eq-car seq 'quote)
                       (setq thing (cadr seq)))
                     (when (and (eq *type* t) (not (listp thing)))
                       (setq *type* (array-element-type thing)))
                     (setq limit
                           (if (listp thing)
                               (length thing)
                               (array-fill-pointer-or-total-size thing)))
                     (if (= limit 0)
                         (null-scan (eoptif-q *type* t))
                         (if (consp thing)
                             (list-scan (eoptif-q *type* t))
                             (progn
                               (setq *limit* limit)
                               (limited-scan *type* array-total-size-limit *limit* limit))))))
               (if (lister-p seq)
                   (list-scan (if *optimize-series-expressions* *type* t))
                   (efragl ((seq-type) (seq)) ; dummy type input avoids warn
                           `(((elements t))
                             ((elements ,(eoptif-q *type* t))
                              (parent list)
                              (listptr list)
                              (temp array)
                              (limit vector-index+)
                              (index -vector-index -1)
                              (lstp boolean))
                             ((elements (if lstp
                                            (setf (car parent) *alt*)
                                            (setf (row-major-aref temp (the vector-index index))
                                                  *alt*))
                                        parent temp index lstp))
                             ((if (setq lstp (listp seq))
                                  (setq listptr seq
                                        temp #())
                                  (locally
                                    (declare (type array seq))
                                    (setq temp seq)
                                    (setq limit (array-fill-pointer-or-total-size seq)))))
                             ((if lstp
                                  (progn
                                    (if (endp listptr) (go end))
                                    (setq parent listptr)
                                    (setq elements (car listptr))
                                    (setq listptr (cdr listptr)))
                                  (progn
                                    (incf index)
                                    (locally
                                      (declare (type array seq) (type vector-index index))
                                      (if (>= index limit) (go end))
                                      (setq elements (the *type* (row-major-aref seq index)))))))
                             ()
                             ()
                             :mutable))))))))

;; API
(defS cotruncate (&rest items-list)
  "(cotruncate &rest items-list)

Truncates the series ITEMS-LIST so that they are all no longer than the shortest one, and returns
each as a value."
  (values-lists (length items-list)
                (apply #'map-fn t #'list (mapcar #'promote-series items-list))
                (mapcar #'alter-fn items-list))
  :optimizer
  (cl:let* ((args (copy-list items-list))
            (vars (n-gensyms (length args) (symbol-name '#:cotrunc-)))
            (ports (mapcar #'(lambda (v) (list v t)) vars)))
    (apply-frag
     (literal-frag `(,ports ,(copy-list ports) nil nil nil nil nil nil nil))
     args)))

;; API
(defS scan* (seq-type seq)
  "(scan* seq-type seq)

Enumerates a series of the values in SEQ without checking for the end.  Another series has to end
the loop in time."
  (cl:multiple-value-bind (type limit *type*)
      (decode-seq-type (non-optq seq-type))
    (declare (ignore limit))
    (cond ((member type '(list bag))
           (efragl ((seq))
                   `(((elements t))
                     ((elements ,(eoptif-q *type* t))
                      (listptr list seq)
                      (parent list))
                     ((elements (setf (car parent) *alt*) parent))
                     ()
                     ((setq parent listptr)
                      (setq elements (car listptr))
                      (setq listptr (cdr listptr)))
                     ()
                     ()
                     :mutable)))
          ((not (eq type 'sequence)) ; some kind of array
           (efragl ((seq))
                   `(((elements t))
                     ((elements ,(eoptif-q *type* t))
                      (temp array seq)
                      (index -vector-index -1))
                     ((elements (setf (row-major-aref temp (the vector-index index)) *alt*)
                                temp index))
                     ()
                     ((incf index)
                      (setq elements
                            (row-major-aref seq (the vector-index index))))
                     ()
                     ()
                     :mutable)))
          (t (efragl ((seq-type) (seq)) ; dummy type input avoids warn
                     `(((elements t))
                       ((elements ,(eoptif-q *type* t))
                        (temp t seq)
                        (index nonnegative-integer 0))
                       ((elements (setf (elt temp index) *alt*) temp index))
                       ()
                       ((setq elements (elt seq index))
                        (incf index))
                       ()
                       ()
                       :mutable))))))

;; HELPER
(cl:defun decode-multiple-types-arg (type n)
  "The types of N sequences, quoted, which TYPE gives. TYPE is one type for all, or a quoted (VALUES
...) with one for each."
  (cond ((or (not (eq-car type 'quote))
             (not (eq-car (cadr type) 'values)))
         (make-list n :initial-element type))
        (t (when (not (= (length (cdadr type)) n))
             (ers 78 "~%SCAN-MULTIPLE: type and number of sequences conflict."))
         (mapcar #'(lambda (x) `(quote ,x)) (cdadr type)))))

;; API
(defS scan-multiple (type sequence &rest sequences)
  "(scan-multiple type sequence &rest sequences)

Like several calls to SCAN, but scans multiple sequences in parallel efficiently.  TYPE is the
type of all, or a VALUES type with one for each.  Only SEQUENCE is checked for its end, so the
SEQUENCES must be at least as long."
  (cl:let ((types (mapcar #'cadr
                          (decode-multiple-types-arg (list 'quote type)
                                                     (1+ (length sequences))))))
    (apply #'cotruncate
           (scan (car types) sequence)
           (mapcar #'scan* (cdr types) sequences)))
  :optimizer
  (cl:let ((types (decode-multiple-types-arg type (1+ (length sequences)))))
    `(cotruncate (scan ,(car types) ,sequence)
                 ,@(mapcar #'(lambda (type seq) `(scan* ,type ,seq))
                           (cdr types) sequences))))

;; API
(defS scan-sublists (lst)
  "(scan-sublists lst)

Creates a series of the sublists in a list.

  (SCAN-SUBLISTS '(A B C)) => #Z((A B C) (B C) (C))"
  (fragl ((lst)) ((sublists t))
         ((sublists list)
          (lstptr list lst))
         ()
         ()
         ((if (endp lstptr) (go end))
          (setq sublists lstptr)
          (setq lstptr (cdr lstptr)))
         ()
         ()
         :mutable))

;; API
(defS scan-alist (alist &optional (test #'eql))
  "(scan-alist alist &optional (test #'eql))

Creates two series containing the keys and values in an alist.  Entries that are NIL are left out,
and so are those whose key an earlier entry has, by TEST."
  (fragl ((alist) (test)) ((keys t) (values t))
         ((alistptr list alist)
          (keys t) (values t) (parent list))
         ((keys (setf (car parent) *alt*) parent)
          (values (setf (cdr parent) *alt*) parent))
         ()
         (L (if (null alistptr) (go end))
            (setq parent (car alistptr))
            (setq alistptr (cdr alistptr))
            (if (or (null parent)
                    (not (eq parent (assoc (car parent) alist :test test))))
                (go L))
            (setq keys (car parent))
            (setq values (cdr parent)))
         ()
         ()
         :mutable))

;; API
(defS scan-plist (plist)
  "(scan-plist plist)

Creates two series containing the indicators and values in a plist.  Entries whose indicator an
earlier entry has are left out."
  (fragl ((plist)) ((indicators t) (values t))
         ((indicators t) (values t)
          (plistptr list plist)
          (parent list))
         ((indicators (setf (car parent) *alt*) parent)
          (values (setf (cadr parent) *alt*) parent))
         ()
         (L (if (null plistptr) (go end))
            (setq parent plistptr)
            (setq indicators (car plistptr))
            (setq plistptr (cdr plistptr))
            (setq values (car plistptr))
            (setq plistptr (cdr plistptr))
            (do ((ptr plist (cddr ptr)))
                ((eq (car ptr) indicators)
                 (if (not (eq ptr parent)) (go L)))))
         ()
         ()
         :mutable))

;; API
(defS scan-lists-of-lists (tree &optional (test #'atom test-p))
  "(scan-lists-of-lists tree &optional (test #'atom))

Creates a series of the nodes in a tree, in preorder.  TEST returns non-NIL if a node is a leaf.
An atom always is one."
  (if test-p
      (fragl ((tree) (test)) ((nodes t))
             ((nodes t)
              (state list (list tree)))
             ()
             ()
             ((if (null state) (go end))
              (setq nodes (car state))
              (setq state (cdr state))
              (when (not (or (atom nodes) (cl:funcall test nodes)))
                (do ((ns nodes (cdr ns))
                     (r nil (cons (car ns) r)))
                    ((not (consp ns))
                     (setq state (nreconc r state))))))
             ()
             ()
             :mutable)
      (fragl ((tree)) ((nodes t))
             ((nodes t)
              (state list (list tree)))
             ()
             ()
             ((if (null state) (go end))
              (setq nodes (car state))
              (setq state (cdr state))
              (when (not (atom nodes))
                (do ((ns nodes (cdr ns))
                     (r nil (cons (car ns) r)))
                    ((not (consp ns))
                     (setq state (nreconc r state))))))
             ()
             ()
             :mutable)))

;; API
(defS scan-lists-of-lists-fringe (tree &optional (test #'atom test-p))
  "(scan-lists-of-lists-fringe tree &optional (test #'atom))

Creates a series of the leaves of a tree, in preorder.  TEST returns non-NIL if a node is a leaf.
An atom always is one."
  (if test-p
      (fragl ((tree) (test)) ((leaves t))
             ((leaves t) (parent list)
              (state list (list (list tree))))
             ((leaves (setf (car parent) *alt*) parent))
             ()
             (L (if (null state) (go end))
                (setq leaves (car state))
                (setq state (cdr state))
                (setq parent leaves)
                (setq leaves (car leaves))
                (when (not (or (atom leaves) (cl:funcall test leaves)))
                  (do ((ns leaves (cdr ns))
                       (r nil (cons ns r)))
                      ((not (consp ns)) (setq state (nreconc r state))))
                  (go L)))
             ()
             ()
             :mutable)
      (fragl ((tree)) ((leaves t))
             ((leaves t) (parent list)
              (state list (list (list tree))))
             ((leaves (setf (car parent) *alt*) parent))
             ()
             (L (if (null state) (go end))
                (setq leaves (car state))
                (setq state (cdr state))
                (setq parent leaves)
                (setq leaves (car leaves))
                (when (not (atom leaves))
                  (do ((ns leaves (cdr ns))
                       (r nil (cons ns r)))
                      ((not (consp ns)) (setq state (nreconc r state))))
                  (go L)))
             ()
             ()
             :mutable)))

;; API
(defS scan-symbols (&optional (package nil))
  "(scan-symbols &optional (package *package*))

Creates a series of the symbols that are accessible in PACKAGE, in no particular order.  A symbol
that is inherited from several packages can be there more than once."
  (fragl ((package)) ((symbols t))
         ((symbols symbol)
          (lst list nil))
         ()
         ((do-symbols (s (or package *package*)) (push s lst)))
         ((if (null lst) (go end))
          (setq symbols (car lst))
          (setq lst (cdr lst)))
         ()
         ()
         :context)) ; the package can change

;; API
(defS scan-file (name &optional (reader #'read))
  "(scan-file name &optional (reader #'read))

SCAN-FILE opens the file named by the string NAME and applies the function READER to it repeatedly
until the end of the file is reached.  READER must accept the standard input function arguments
input-stream, eof-error-p, and eof-value as its arguments.  (For instance, READER can be READ,
READ-PRESERVING-WHITESPACE, READ-LINE, or READ-CHAR.)  If omitted, READER defaults to READ.
SCAN-FILE returns a series of the values returned by READER, up to but not including the value
returned when the end of the file is reached.  The file is correctly closed, even if an abort
occurs."
  (fragl ((name) (reader)) ((items t))
         ((items t)
          (lastcons cons (list nil))
          (lst list))
         ()
         ((setq lst lastcons)
          (with-open-file (f name :direction :input)
            (cl:let ((done (list nil)))
              (loop
                (cl:let ((item (cl:funcall reader f nil done)))
                  (when (eq item done)
                    (return nil))
                  (setq lastcons (setf (cdr lastcons) (cons item nil)))))))
          (setq lst (cdr lst)))
         ((if (null lst) (go end))
          (setq items (car lst))
          (setq lst (cdr lst)))
         ()
         ()
         :context) ; the file can change
  :optimizer
  (apply-literal-frag
   (cl:let ((file (new-var 'file)))
     `((((reader)) ((items t))
        ;; The mark for the end isn't of the type declared for the items.
        ((items t) (item t) (done t (list nil)))
        ()
        ()
        ((setq item (cl:funcall reader ,file nil done))
         (if (eq item done) (go end))
         (setq items item))
        ()
        ((#'(lambda (code)
              (list 'with-open-file
                    '(,file ,name :direction :input)
                    code)) :loop))
        :context)
       ,reader))))

;; API
(defS scan-stream (name &optional (reader #'read))
  "(scan-stream name &optional (reader #'read))

Creates a series of what the function READER reads from the stream NAME, which stays open.
Similar to SCAN-FILE, except that it reads from an existing stream."
  (fragl ((name) (reader)) ((items t))
         ((items t)
          (lastcons cons (list nil))
          (lst list))
         ()
         ((setq lst lastcons)
          (cl:let ((done (list nil)))
            (loop
              (cl:let ((item (cl:funcall reader name nil done)))
                (when (eq item done)
                  (return nil))
                (setq lastcons (setf (cdr lastcons) (cons item nil))))))
          (setq lst (cdr lst)))
         ((if (null lst) (go end))
          (setq items (car lst))
          (setq lst (cdr lst)))
         ()
         ()
         :mutable) ; stream can change - OK if scan-private stream
  :optimizer
  (apply-literal-frag
   `((((reader)) ((items t))
      ;; The mark for the end isn't of the type declared for the items.
      ((items t) (item t) (done t (list nil)))
      ()
      ()
      ((setq item (cl:funcall reader ,name nil done))
       (if (eq item done) (go end))
       (setq items item))
      ()
      ()
      :mutable) ; stream can change - OK if scan-private stream
     ,reader)))

;; API
(defS scan-hash (table)
  "(scan-hash table)

Scans the entries of the hash table TABLE and returns two series containing the keys and their
associated values.  The first element of the key series is the key of the first entry in the hash
table, and the first element of the values series is the value of the first entry, and so on.  The
order of scanning the hash table is not specified."
  #-CLISP
  (fragl ((table))
         ((keys t) (values t))
         ((keys t) (values t)
          (lst list nil))
         ()
         ((maphash #'(lambda (key val) (push (cons key val) lst)) table))
         ((if (null lst) (go end))
          (setq keys (caar lst))
          (setq values (cdar lst))
          (setq lst (cdr lst)))
         ()
         ()
         :mutable) ; table can change - OK if scan-private table
  #+CLISP
  (fragl ((table))
         ((keys t) (values t))
         ((state t (sys::hash-table-iterator table))
          (nextp t) (keys t) (values t))
         ()
         ()
         ((multiple-value-setq (nextp keys values) (sys::hash-table-iterate state))
          (unless nextp (go end)))
         ()
         ()
         :mutable) ; table can change - OK if scan-private table
  :optimizer
  (apply-literal-frag
   (cl:let ((next (new-var 'next)))
     `((() ; args
        ((keys t) (values t)) ; rets
        ((keys t) (values t)) ; aux
        () ; alt
        () ; prolog
        (; body:
         (cl:multiple-value-bind (more? key value)
             (,next)
           (unless more? (go end))
           (setq keys key
                 values value)))
        () ; epilog
        (; wraprs:
         ((lambda (code)
            `(with-hash-table-iterator (,',next ,',table) ,code))
          :loop))
        :mutable))))) ; impure
