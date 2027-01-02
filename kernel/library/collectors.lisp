;;;; kernel/library/collectors.lisp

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

;;;; Collectors: from a series to a value.

(in-package #:series-kernel)

;; COLLECT comes before the gatherers, which the compiler would otherwise take for
;; calls of a function.

;; CHECKER
(cl:defun check-collected-type (type name)
  "Report error 80 for the collector NAME if TYPE, a quoted type, is SEQUENCE itself. SEQUENCE
doesn't say what to make, and only a proper subtype of it is allowed."
  (when (equal type '(quote sequence))
    (ers 80 "~%The type SEQUENCE doesn't say what to make. Give a proper subtype of it, such ~
               as LIST, to " name ".")))

;; HELPER
(cl:defun any-type (type)
  "Give TYPE itself, without letting the compiler know which type it is."
  type)

;; CODEGEN
(eval-when (:compile-toplevel :load-toplevel :execute)

  (cl:defun make-sequence-form (length)
    "The form for a loop that makes a sequence of the type SEQ-TYPE and the length LENGTH.
Unoptimized, this is also in the code for a list or a set, in a place that never runs. There it
mustn't show the type, or SBCL gives a full warning."
    `(make-sequence ,(optif 'seq-type '(any-type seq-type)) ,length)))

;; API
(defS collect (seq-type &optional (items nil items-p))
  "(collect [seq-type] items)

Create a sequence of the elements of the series ITEMS. SEQ-TYPE says what type of sequence, and
must be a proper subtype of SEQUENCE, or one of these three, which give a list: BAG, for the
elements in any order, SET, for each element once in any order, and ORDERED-SET, for each element
once in the order of the series. Elements are the same if they are EQL. If SEQ-TYPE is omitted,
it's LIST."
  (cl:let (*type* limit el-type)
    (unless items-p ; it is actually seq-type that is optional
      (setq items seq-type)
      (setq seq-type (optq 'list)))
    (check-collected-type (non-optq seq-type) 'collect)
    (multiple-value-setq (*type* limit el-type)
      (decode-seq-type (non-optq seq-type)))
    (cond ((eq *type* 'list)
           (or (matching-scan-p items #'lister-p)
               (fragl ((items t)) ((lst))
                      ((lastcons cons (list nil))
                       (lst list))
                      ()
                      ((setq lst lastcons))
                      ((setq lastcons (setf (cdr lastcons) (cons items nil))))
                      ((setq lst (cdr lst)))
                      ()
                      nil)))
          ((eq *type* 'bag)
           (or (matching-scan-p items #'lister-p)
               (fragl ((items t)) ((lst))
                      ((lst list nil))
                      ()
                      ()
                      ((setq lst (cons items lst)))
                      ()
                      ()
                      nil)))
          ((eq *type* 'set)
           (fragl ((items t)) ((lst))
                  ((table t (make-hash-table))
                   (lst list nil))
                  ()
                  ()
                  ((setf (gethash items table) t))
                  ((with-hash-table-iterator (next-entry table)
                                             (loop (cl:multiple-value-bind (more key) (next-entry)
                                                     (unless more (return lst))
                                                     (push key lst)))))
                  () nil))
          ((eq *type* 'ordered-set)
           (fragl ((items t)) ((lst))
                  ((table t (make-hash-table))
                   (lastcons cons (list nil))
                   (lst list))
                  ()
                  ((setq lst lastcons))
                  ((cl:multiple-value-bind (val found)
                       (gethash items table)
                     (declare (ignore val))
                     (unless found
                       (setf (gethash items table) t)
                       (setq lastcons (setf (cdr lastcons) (cons items nil))))))
                  ((setq lst (cdr lst)))
                  () nil))
          (limit
           ;; It's good to have the type exactly right so CMUCL can
           ;; optimize better.
           ;; Unoptimized, SEQ-TYPE isn't quoted, and can be a symbol.
           (setq *type* (if (and (consp seq-type) (consp (cadr seq-type)))
                            (cadr seq-type)
                            seq-type))
           (efragl
            ((seq-type) (items t) (limit))
            `(((seq))
              ((seq ,(optif *type* 'sequence))
               (index vector-index+ 0))
              ()
              (#-cmu
               (setq seq ,(make-sequence-form 'limit))
               ;; In CMUCL, SEQ must have a value before this, or it signals an
               ;; error when the expression isn't optimized.
               #+cmu
               (setq seq (if seq
                             seq
                             ,(make-sequence-form 'limit))))
              ((setf (aref seq (the vector-index index)) items) (incf index))
              ()
              ()
              nil)))
          ((not (eq *type* 'sequence)) ; some kind of array with no dimension
           ;; It's good to have the type exactly right so CMUCL can
           ;; optimize better.
           (setq *type* (case *type*
                          (simple-array (list *type* el-type '(*)))
                          ;; Its elements have no type of their own.
                          (simple-vector *type*)
                          (t (list *type* el-type))))
           (bind-if* (l (matching-scan-p items #'lister-p))
             (apply-literal-frag
              `((()
                 ((seq))
                 ((seq (null-or ,*type*)))
                 ()
                 ()
                 ()
                 ((cl:let* ((lst ,l)
                            (num (length lst)))
                    (declare (type nonnegative-integer num))
                    (setq seq (make-sequence ,seq-type num))
                    (dotimes (i num)
                      (setf (aref seq i) (pop lst)))))
                 ()
                 nil)))
             (setq *type* (make-nullable *type*))
             (efragl ((seq-type) (items t))
                     `(((seq))
                       ((seq ,(optif *type* 'sequence) nil)
                        (lst list))
                       ()
                       ()
                       ((setq lst (cons items lst)))
                       ((cl:let ((num (length lst)))
                          (declare (type nonnegative-integer num))
                          (setq seq ,(make-sequence-form 'num))
                          (do ((i (1- num) (1- i))) ((minusp i))
                            (setf (aref seq i) (pop lst)))))
                       ()
                       nil))))
          (t
           (efragl ((seq-type) (items t))
                   `(((seq))
                     ((seq t)
                      (limit (null-or nonnegative-integer)
                             (cl:multiple-value-bind (x y)
                                 (decode-seq-type (list 'quote seq-type))
                               (declare (ignore x))
                               y)) ; y is not restricted to fixnum!
                      (lst list nil))
                     ()
                     ()
                     ((setq lst (cons items lst)))
                     ((cl:let ((num (length lst)))
                        (declare (type nonnegative-integer num))
                        (setq seq ,(make-sequence-form '(or limit num)))
                        (do ((i (1- num) (1- i))) ((minusp i))
                          (setf (elt seq i) (pop lst)))))
                     ()
                     nil)))))
  :trigger t)

;; API
(defS collect-append (seq-type &optional (items nil items-p))
  "(collect-append [type] items)

Given a series of sequences, COLLECT-APPEND returns a new sequence by
concatenating these sequences together in order.  The TYPE is a type
specifier indicating the type of sequence created and must be a proper
subtype of SEQUENCE.  If TYPE is omitted, it defaults to LIST.  For
example:

  (COLLECT-APPEND #Z((A B) NIL (C D))) => (A B C D)"
  (progn
    (when (not items-p) ; it is actually seq-type that is optional
      (setq items seq-type)
      (setq seq-type (optq 'list)))
    (check-collected-type (non-optq seq-type) 'collect-append)
    (cond ((equal seq-type (optq 'list))
           (fragl ((items t)) ((lst))
                  ((lst list nil) (list-end list nil))
                  ()
                  ()
                  ((when items
                     (cl:multiple-value-bind (copy lastcons) (copy-list-last items)
                       (when list-end (rplacd list-end copy))
                       (setq list-end lastcons)
                       (when (null lst) (setq lst copy)))))
                  () () nil))
          (t (fragl ((seq-type) (items t)) ((seq))
                    ((seq t nil))
                    ()
                    ()
                    ((setq seq (cons items seq)))
                    ((setq seq (apply #'concatenate seq-type (nreverse seq))))
                    ()
                    nil))))
  :trigger t)

;; API
(defS collect-nconc (items)
  "(collect-nconc items)

COLLECT-NCONC NCONCs the elements of the series ITEMS together in order and returns the result.
This is the same as COLLECT-APPEND except that the input must be a series of lists, the output is
always a list, the concatenation is done rapidly by destructively modifying the input elements,
and therefore the output shares all of its structure with the input elements."
  (fragl ((items t)) ((lst))
         ((lst list nil) (list-end list nil))
         ()
         ()
         ((when items
            (when list-end (setf (cdr (last list-end)) items))
            (setq list-end items)
            (when (null lst) (setq lst items))))
         () () nil)
  :trigger t)

;; API
(defS collect-hash (keys values &rest option-plist)
  "(collect-hash keys values &rest option-plist)

Combines a series of keys and a series of values together into a hash table.  The keyword
arguments :TEST, :SIZE, :REHASH-SIZE and :REHASH-THRESHOLD specify the attributes of the hash
table to be produced.  They are used as arguments to MAKE-HASH-TABLE."
  (fragl ((keys t) (values t) (option-plist))
         ((table))
         ((table t (apply #'make-hash-table option-plist)))
         ()
         ()
         ((setf (gethash keys table) values)) () () nil)
  :optimizer
  (apply-literal-frag
   (list '(((keys t) (values t) (table)) ((table)) () ()
           () ((setf (gethash keys table) values)) () () nil)
         keys values `(make-hash-table ,@option-plist)))
  :trigger t)

;; API
(defS collect-file (name items &optional (printer #'print))
  "(collect-file name items &optional (printer #'print))

This creates a file named NAME and writes the elements of the series ITEMS into it using the
function PRINTER.  PRINTER must accept two inputs: an object and an output stream.  (For instance,
PRINTER can be PRINT, PRIN1, PRINC, PPRINT, WRITE-CHAR, WRITE-STRING, or WRITE-LINE.)  If omitted,
PRINTER defaults to PRINT.  The value T is returned.  The file is correctly closed, even if an
abort occurs."
  (fragl ((name) (items t) (printer)) ((out))
         ((out boolean t)
          (lastcons cons (list nil))
          (lst list))
         ()
         ((setq lst lastcons))
         ((setq lastcons (setf (cdr lastcons) (cons items nil))))
         ((with-open-file (f name :direction :output)
            (dolist (item (cdr lst))
              (cl:funcall printer item f))))
         ()
         :context)
  :optimizer
  (apply-literal-frag
   (cl:let ((file (new-var 'outfile)))
     `((((items t) (printer)) ((out))
        ((out boolean t))
        ()
        ()
        ((cl:funcall printer items ,file))
        ()
        ((#'(lambda (c)
              (list 'with-open-file '(,file ,name :direction :output) c)) :loop))
        :context)
       ,items ,printer)))
  :trigger t)

;; API
(defS collect-stream (name items &optional (printer #'print))
  "(collect-stream name items &optional (printer #'print))

Writes the elements of the series ITEMS onto the stream NAME using the function PRINTER, as
COLLECT-FILE does with a file.  The value NIL is returned."
  (fragl ((name) (items t) (printer)) (())
         ((lastcons cons (list nil))
          (lst list))
         ()
         ((setq lst lastcons))
         ((setq lastcons (setf (cdr lastcons) (cons items nil))))
         ((dolist (item (cdr lst))
            (cl:funcall printer item name)))
         ()
         :context)
  :optimizer
  (apply-literal-frag
   `((((items t) (printer)) (()) () ()
      () ((cl:funcall printer items ,name)) ()
      ((#'(lambda (c)
            c) :loop))
      :context)
     ,items ,printer))
  :trigger t)

;; API
(defS collect-alist (keys values)
  "(collect-alist keys values)

Combines a series of keys and a series of values together into an alist.  The last pair comes
first, so that it's the one that ASSOC finds if a key is there twice."
  (fragl ((keys t) (values t)) ((alist))
         ((alist list nil))
         ()
         ()
         ((setq alist (cons (cons keys values) alist)))
         () () nil)
  :trigger t)

;; API
(defS collect-plist (indicators values)
  "(collect-plist indicators values)

Combines a series of indicators and a series of values together into a plist.  The last pair comes
first, so that it's the one that GETF finds if an indicator is there twice."
  (fragl ((indicators t) (values t)) ((plist))
         ((plist list nil))
         ()
         ()
         ((setq plist (list* indicators values plist)))
         () () nil)
  :trigger t)

;; API
(defS collect-last (items &optional (default nil))
  "(collect-last items &optional (default nil))

Returns the last element of the series ITEMS.  If ITEMS has no
elements, DEFAULT is returned."
  (fragl ((items t) (default)) ((item))
         ((item (null-or (series-element-type items default)) default))
         ()
         ()
         ((setq item items))
         () () nil)
  :trigger t)

;; API
(defS collect-first (items &optional (default nil))
  "(collect-first items &optional (default nil))

Returns the first element of the series ITEMS.  If ITEMS has no
elements, DEFAULT is returned."
  (fragl ((items t) (default)) ((item))
         ((item (null-or (series-element-type items default)) default))
         ()
         ()
         ((setq item items) (go end))
         () () nil)
  :trigger t)

;; API
(defS collect-nth (n items &optional (default nil))
  "(collect-nth n items &optional (default nil))

Returns the Nth element of the series ITEMS, counting from 0.  If ITEMS has no Nth element,
DEFAULT is returned."
  (fragl ((n) (items t) (default)) ((item))
         ((counter fixnum n)
          (item (null-or (series-element-type items default)) default))
         ()
         ()
         ((when (zerop counter) (setq item items) (go end))
          (decf counter)) () () nil)
  :trigger t)

;; API
(defS collect-and (bools)
  "(collect-and bools)

Computes the AND of the elements of BOOLS: NIL if one of them is NIL, and else the last one, or T
if there are none."
  (fragl ((bools t)) ((bool))
         ((bool t t))
         ()
         ()
         ((if (null (setq bool bools)) (go end))) () () nil)
  :trigger t)

;; API
(defS collect-or (bools)
  "(collect-or bools)

Computes the OR of the elements of BOOLS: the first one that isn't NIL, or NIL if there is none."
  (fragl ((bools t)) ((bool))
         ((bool t nil))
         ()
         ()
         ((if (setq bool bools) (go end))) () () nil)
  :trigger t)

;; API
(defS collect-length (items)
  "(collect-length items)
Returns the number of elements in ITEMS."
  (fragl ((items t)) ((number))
         ((number fixnum 0))
         ()
         ()
         ((incf number)) () () nil)
  :trigger t)

;; API
(defS collect-sum (numbers &optional (type 'number))
  "(collect-sum numbers &optional (type 'number))

Computes the sum of the elements in NUMBERS.  TYPE specifies the
type of sum to be created."
  (fragl ((numbers t) (type)) ((sum))
         ((sum t (coerce-maybe-fold 0 type)))
         ()
         ()
         ((setq sum (+ sum numbers)))
         () () nil)
  :optimizer
  (apply-literal-frag
   `((((numbers t)) ((sum))
      ((sum ,(must-be-quoted type) ,(coerce-maybe-fold 0 (must-be-quoted type)))) ()
      ()
      ((setq sum (+ sum numbers))) () () nil)
     ,numbers))
  :trigger t)

;; API
(defS collect-product (numbers &optional (type 'number))
  "(collect-product numbers &optional (type 'number))

Computes the product of the elements in NUMBERS.  TYPE specifies the
type of product to be created."
  (fragl ((numbers t)
          (type)) ((mul))
         ((mul t (coerce-maybe-fold 1 type)))
         ()
         ()
         ((setq mul (* mul numbers)))
         () () nil)
  :optimizer
  (apply-literal-frag
   `((((numbers t)) ((mul))
      ((mul ,(must-be-quoted type) ,(coerce-maybe-fold 1 (must-be-quoted type)))) ()
      ()
      ((setq mul (* mul numbers))) () () nil)
     ,numbers))
  :trigger t)

;; API
(defS collect-max (numbers &optional (items numbers items-p) (default nil))
  "(collect-max numbers &optional (items numbers) (default nil))

Returns the element of ITEMS that corresponds to the maximum element of NUMBERS, the first one if
there are several.  If ITEMS is omitted, then the maximum of NUMBERS itself is returned.  The
value DEFAULT is returned if either NUMBERS or ITEMS has zero length."
  (if items-p
      (fragl ((numbers t) (items t) (default)) ((result))
             ((number t nil)
              (result (null-or (series-element-type items default))))
             ()
             ()
             ((if (or (null number) (< number numbers))
                  (setq number numbers result items)))
             ((if (null number) (setq result default)))
             ()
             nil)
      (fragl ((numbers t) (default)) ((number))
             ((number t nil))
             ()
             ()
             ((if (or (null number) (< number numbers)) (setq number numbers)))
             ((if (null number) (setq number default)))
             ()
             nil))
  :trigger t)

;; API
(defS collect-min (numbers &optional (items numbers items-p) (default nil))
  "(collect-min numbers &optional (items numbers) (default nil))

Returns the element of ITEMS that corresponds to the minimum element of NUMBERS, the first one if
there are several.  If ITEMS is omitted, then the minimum of NUMBERS itself is returned.  The
value DEFAULT is returned if either NUMBERS or ITEMS has zero length."
  (if items-p
      (fragl ((numbers t) (items t) (default)) ((result))
             ((number t nil)
              (result (null-or (series-element-type items default))))
             ()
             ()
             ((if (or (null number) (> number numbers))
                  (setq number numbers result items)))
             ((if (null number) (setq result default)))
             ()
             nil)
      (fragl ((numbers t) (default)) ((number))
             ((number t nil))
             ()
             ()
             ((if (or (null number) (> number numbers)) (setq number numbers)))
             ((if (null number) (setq number default)))
             ()
             nil))
  :trigger t)
