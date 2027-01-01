;;;; kernel/utilities/sequences.lisp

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

;;;; Lists: copying, merging, mapping two or three at once, and finding symbols in them.

(in-package #:series-kernel)

(cl:defun atom-or-car (x)
  "The first element of X, or X itself when it isn't a list."
  (if (listp x)
      (car x)
      x))

(cl:defun array-fill-pointer-or-total-size (seq)
  "How many elements of the array SEQ are in use: its fill pointer, or else its total size."
  (if (array-has-fill-pointer-p seq)
      (fill-pointer seq)
      (array-total-size seq)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (cl:defun eq-car (thing item)
    "True if THING is a cons whose car is ITEM."
    (and (consp thing) (eq (car thing) item)))

  (cl:defun copy-list-last (orig)
    "A copy of the list ORIG, and its last cons. Whatever ends ORIG, NIL or a dotted tail, is in the
copy too."
    (if orig
        (cl:let* ((lastcons (list nil))
                  (lst lastcons))
          (do ((remains orig (cdr remains)))
              ((not (consp remains)) (values (cdr lst) (rplacd lastcons remains)))
            (setq lastcons (setf (cdr lastcons) (cons (car remains) nil)))))
        (values nil nil)))

  (cl:defun nmerge-1 (l1 l2)
    "Merge two lists of lists, place by place: each list in L2 goes to the end of the one in L1, and
the rest of a longer L2 after L1. Both are destroyed. L1 mustn't be empty."
    (do ((x l1 (cdr x))
         (y l2 (cdr y))
         z)
        ((or (endp x) (endp y)) (when (endp x) (rplacd z y)))
      (rplaca x (nconc (car x) (car y)))
      (setq z x))
    l1)

  (cl:defun nmerge (l1 l2)
    "Merge two lists of lists, place by place, as NMERGE-1 does. Either can be empty."
    (cond ((null l1) l2)
          ((null l2) l1)
          (t (nmerge-1 l1 l2))))

  (cl:defun noverlap (n l1 l2)
    "Merge two lists of lists so that the first N places of L2 meet the last N of L1. Both are
destroyed. When N is more than the length of L1, L2 starts before L1, and NIL fills the places
between them."
    (cond ((eql n 0) (nconc l1 l2))
          ((null l1) l2)
          (t
           (cl:let ((n1 (length l1)))
             (if (<= n n1)
                 (cl:let ((l (last l1 n)))
                   (nmerge-1 l l2)
                   l1)
                 (cl:let* ((n2 (length l2))
                           (nt (+ n1 n2)))
                   (cond ((>= n nt) (nconc l2 (make-list (- n nt)) l1))
                         (t
                          (cl:let ((l (nthcdr (- n n1) l2)))
                            (do ((x l (cdr x))
                                 (y l1 (cdr y))
                                 z)
                                ((or (endp x) (endp y)) (when (endp x) (rplacd z y)))
                              (rplaca x (nconc (car y) (car x)))
                              (setq z x)))))
                   l2))))))

  (cl:defun n-gensyms (n &optional (root (symbol-name '#:g)))
    "Generate n uninterned symbols with basename root"
    (do ((i n (1- i))
         (l nil (cons (gensym root) l)))
        ((zerop i) l)))

  (defmacro valuate (&rest args)
    "All the values of all ARGS, in order, as multiple values."
    `(cl:multiple-value-call #'values ,@args))

  (defmacro multiple-value-setf (places vals)
    "Set each of PLACES to the value of VALS at its position, and return these values."
    (cl:let* ((n (length places))
              (vars (n-gensyms n)))
      `(cl:multiple-value-bind ,vars ,vals
         (values
          ,@(mapcar #'(lambda (p v) `(setf ,p ,v)) places vars)))))

  (cl:defun polyapply (fun args)
    "Call FUN on each element of ARGS, and return all the values of all the calls, in order."
    (declare (dynamic-extent args))
    (cl:labels ((polyapply-1 (args &rest results)
                  (declare (dynamic-extent args results))
                  (cl:let ((d (cdr args)))
                    (if d
                        (cl:multiple-value-call #'polyapply-1
                          d
                          (values-list results) (cl:funcall fun (car args)))
                        (valuate (values-list results) (cl:funcall fun (car args)))))))
      (if args
          (polyapply-1 args)
          (values))))

  (declaim (inline polycall))

  (cl:defun polycall (fun &rest args)
    "Call FUN on each of ARGS, and return all the values of all the calls, in order."
    (declare (dynamic-extent args))
    (polyapply fun args))

  (defmacro multiple-value-polycall (fun vals)
    "Call FUN on each value of VALS, and return all the values of all the calls, in order."
    `(cl:multiple-value-call #'polycall ,fun ,vals))

  (cl:defun 2mapcar (fun orig)
    "Call FUN, which returns two values, on each element of ORIG, and return the two lists of them."
    (if orig
        (cl:let* ((lastcons1 (list nil))
                  (lastcons2 (list nil))
                  (lst1 lastcons1)
                  (lst2 lastcons2))
          (do ((remains orig (cdr remains)))
              ((not (consp remains)) (values (cdr lst1) (cdr lst2)))
            (multiple-value-setq (lastcons1 lastcons2)
              (multiple-value-setf ((cdr lastcons1) (cdr lastcons2))
                (multiple-value-polycall #'list
                                         (cl:funcall fun (car remains)))))))
        (values nil nil)))

  (cl:defun 3mapcar (fun orig)
    "Call FUN, which returns three values, on each element of ORIG, and return the three lists of
them."
    (if orig
        (cl:let* ((lastcons1 (list nil))
                  (lastcons2 (list nil))
                  (lastcons3 (list nil))
                  (lst1 lastcons1)
                  (lst2 lastcons2)
                  (lst3 lastcons3))
          (do ((remains orig (cdr remains)))
              ((not (consp remains)) (values (cdr lst1) (cdr lst2) (cdr lst3)))
            (multiple-value-setq (lastcons1 lastcons2 lastcons3)
              (multiple-value-setf ((cdr lastcons1) (cdr lastcons2) (cdr lastcons3))
                (multiple-value-polycall #'list
                                         (cl:funcall fun (car remains)))))))
        (values nil nil nil)))

  (cl:defun 2mapcan (fun orig)
    "Call FUN, which returns two lists, on each element of ORIG, and join the first ones and the
second ones, destructively. Returns both results."
    (if orig
        (cl:let* ((lastcons1 (list nil))
                  (lastcons2 (list nil))
                  (lst1 lastcons1)
                  (lst2 lastcons2))
          (do ((remains orig (cdr remains)))
              ((not (consp remains)) (values (cdr lst1) (cdr lst2)))
            (multiple-value-setq (lastcons1 lastcons2)
              (multiple-value-polycall
               #'last
               (multiple-value-setf ((cdr lastcons1) (cdr lastcons2))
                 (multiple-value-polycall #'list
                                          (cl:funcall fun (car remains))))))))
        (values nil nil)))

  (cl:defun 3mapcan (fun orig)
    "Call FUN, which returns three lists, on each element of ORIG, and join the first, the second
and the third ones, destructively. Returns the three results."
    (if orig
        (cl:let* ((lastcons1 (list nil))
                  (lastcons2 (list nil))
                  (lastcons3 (list nil))
                  (lst1 lastcons1)
                  (lst2 lastcons2)
                  (lst3 lastcons3))
          (do ((remains orig (cdr remains)))
              ((not (consp remains)) (values (cdr lst1) (cdr lst2) (cdr lst3)))
            (multiple-value-setq (lastcons1 lastcons2 lastcons3)
              (multiple-value-polycall
               #'last
               (multiple-value-setf ((cdr lastcons1) (cdr lastcons2) (cdr lastcons3))
                 (multiple-value-polycall #'list
                                          (cl:funcall fun (car remains))))))))
        (values nil nil nil)))

  (cl:defun nsubst-inline (new-list old list &optional (save-spot nil))
    "Put the elements of NEW-LIST in the place of the first OLD in LIST, destructively, and return
LIST. With SAVE-SPOT, OLD stays, and they come after it."
    (cl:let ((tail (member old list)))
      (cond ((not tail) old)
            (save-spot (rplacd tail (nconc new-list (cdr tail))))
            (new-list (rplaca tail (car new-list))
             (rplacd tail (nconc (cdr new-list) (cdr tail))))
            ((cdr tail) (rplaca tail (cadr tail))
             (rplacd tail (cddr tail)))
            (t (setq list (nbutlast list)))))
    list)

  ;; Each call on this uses a different atom, so that you can tell
  ;; where a given variable came from when debugging.
  (cl:defun new-var (atom)
    "A new uninterned symbol whose name starts with ATOM and a hyphen. Each call in the kernel has
an ATOM of its own, so that one can tell where a variable comes from."
    (cl:let ((root (string atom)))
      (when (not (eql (aref root (1- (length root))) #\-))
        (setq root (concatenate 'string root "-")))
      (gensym root)))

  (cl:defun contains-p (item thing)
    "True if ITEM is THING or anywhere in it, in the sense of EQ."
    (do ((tt thing (cdr tt)))
        ((not (consp tt)) (eq tt item))
      (when (contains-p item (car tt))
        (return t))))

  (cl:defun contains-any (items thing)
    "True if one of ITEMS is THING or anywhere in it, in the sense of EQL."
    (do ((tt thing (cdr tt)))
        ((not (consp tt)) (member tt items))
      (when (contains-any items (car tt))
        (return t))))

  ;; some Common Lisps implement copy-tree tail recursively.
  (cl:defun iterative-copy-tree (tree)
    "Copy TREE as COPY-TREE does, but with a loop along each list, since some Lisps recur there."
    (if (not (consp tree))
        tree
        (prog (tail result ptr)
          (setq tail (cdr tree))
          (setq result (cons (iterative-copy-tree (car tree)) nil))
          (setq ptr result)
          L (when (not (consp tail))
              (rplacd ptr tail)
              (return result))
          (rplacd ptr (cons (iterative-copy-tree (car tail)) nil))
          (setq ptr (cdr ptr))
          (setq tail (cdr tail))
          (go L))))

  (cl:defun detangle2 (args)
    "Take ARGS, variables and values in turn, apart. Returns the variables, the last variable with
its value as a list, and the values."
    (cl:let ((vars '())
             (binds '())
             (lastbind '())
             (more (cdr args)))
      (if (null more)
          (values args args nil)
          (do* ((var-list args (cddr var-list))
                (bind-list more (cdr var-list)))
               ((endp bind-list)
                (values (nreverse vars)
                        (if (endp var-list) lastbind (cddr lastbind))
                        (nreverse binds)))
            (setq lastbind var-list)
            (push (first var-list) vars)
            (push (first bind-list) binds)))))

  ;; FDMM: SETQ can make parallel assignments.
  ;; But SERIES does not take that into account yet.
  (cl:defun setq-p (thing)
    "The variable of THING when that is a SETQ of a single one, and else NIL. A SETQ with several
variables isn't taken into account yet."
    (when (and (eq-car thing 'setq) (= (length thing) 3))
      (cadr thing)))

  (cl:defun n-integers (n)
    "The list of the integers from 0 up to, but not including, N."
    (do ((i (1- n) (1- i))
         (l nil (cons i l)))
        ((minusp i) l)))

  (cl:defun n-integer-values (n)
    "The integers from 0 up to, but not including, N, as multiple values."
    (cl:labels ((n-integer-values-1 (n &rest args)
                  (declare (dynamic-extent args))
                  (cond ((> n 0) (apply #'n-integer-values-1 (1- n) (1- n) args))
                        (t (values-list args)))))
      (n-integer-values-1 n)))

  (cl:defun not-contained (items &rest things)
    "Those of the symbols ITEMS that are nowhere in THINGS."
    (cl:let ((found-once nil))
      (cl:labels ((look-at (tree)
                    (cond ((symbolp tree)
                           (when-bind (found (car (member tree items)))
                             (push found found-once)))
                          (t (do ((tt tree (cdr tt)))
                                 ((not (consp tt)) nil)
                               (look-at (car tt)))))))
        (declare (dynamic-extent #'look-at))
        (dolist (thing things)
          (look-at thing)))
      (set-difference items found-once)))

  (cl:defun not-contained-twice (items &rest things)
    "Those of the symbols ITEMS that are in THINGS once at the most, and those that aren't there at
all."
    (cl:let ((found-once nil) (found-twice nil))
      (cl:labels ((look-at (tree)
                    (cond ((symbolp tree)
                           (when-bind (found (car (member tree items)))
                             (if (member found found-once)
                                 (pushnew found found-twice)
                                 (push found found-once))))
                          (t (do ((tt tree (cdr tt)))
                                 ((not (consp tt)) nil)
                               (look-at (car tt)))))))
        (declare (dynamic-extent #'look-at))
        (dolist (thing things)
          (look-at thing)))
      (values (set-difference items found-twice) (set-difference items found-once)))))
