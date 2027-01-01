;;;; kernel/utilities/forms.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors, for the changes since SERIES 2.2.11.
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

;;;; Taking source code apart and building it: LET and its declarations, sequence types,
;;;; and SETQ.

(in-package #:series-kernel)

;;; Code generation utilities

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defmacro funcase ((binds funexpr) &rest cases)
    (cl:let (var expr
             (a (gensym)))
      (if (consp binds)
          (destructuring-bind (v &optional (e (gensym))) binds
            (setq var v
                  expr e))
          (setq var binds
                expr (gensym)))
      (cl:flet ((nameguard () `(and (eq ,a 'function) (symbolp (setq ,var (cadr ,expr)))))
                (anonguard () `(setq ,var (cond ((eq ,a 'function) (cadr ,expr))
                                                ((eq ,a 'lambda) ,expr)
                                                (t nil))))
                (varguard () `(symbolp ,expr))
                (compguard () `(and ,a (case ,a ((function lambda) nil) (t t))))
                (elseguard () t))
        (cl:flet ((compute-guard-1 (tag)
                    (ecase tag
                      (name (nameguard))
                      (anonymous (anonguard))
                      (variable (varguard))
                      (computed (compguard))
                      ((t otherwise else) (elseguard)))))
          (cl:flet ((compute-guard (tag)
                      (if (consp tag)
                          (cons 'or (mapcar #'compute-guard-1 tag))
                          (compute-guard-1 tag))))
            `(cl:let* ((,expr ,funexpr)
                       (,a (when (consp ,expr) (car ,expr)))
                       ,var)
               (cond ,@(mapcar #'(lambda (x) (list* (compute-guard (car x)) (cdr x)))
                        cases))))))))

  (cl:defun prognize (forms &optional (prognize-p t))
    (if prognize-p
        (values
         (if (cdr forms)
             `(progn ,@forms)
             (car forms))
         nil)
        (values forms t)))

  (cl:defun lister (wrapped-p)
    (if wrapped-p
        #'list*
        #'list))

  (cl:defun localize (decls forms wrapped-p)
    (values
     (cl:funcall (lister wrapped-p)
                 'locally
                 (cons 'declare decls)
                 forms)
     nil))

  (cl:defun prologize (prologs forms wrapped-prologs-p wrapped-p)
    (cl:let ((body (if prologs
                       (cl:funcall (if wrapped-prologs-p
                                       #'nconc
                                       #'append)
                                   (if wrapped-prologs-p
                                       (apply #'append prologs)
                                       prologs)
                                   (if wrapped-p
                                       forms
                                       (progn
                                         (setq wrapped-p t)
                                         (list forms))))
                       forms)))
      (values body wrapped-p)))

  (cl:defun declarize (wrapper decls localdecls prologs forms wrapped-p &optional (prognize-p t) (wrapped-prologs-p nil))
    (when decls
      (setq decls (delete nil (cl:funcall wrapper decls))))
    (when localdecls
      (setq localdecls (delete nil (cl:funcall wrapper localdecls))))
    (cl:multiple-value-bind (body wrapped-p)
        (prologize prologs forms wrapped-prologs-p wrapped-p)
      (if decls
          (values
           (if localdecls
               (list
                (cons 'declare decls)
                (localize localdecls body wrapped-p))
               (cl:funcall (lister wrapped-p)
                           (cons 'declare decls)
                           body))
           t)
          (if localdecls
              (localize localdecls body wrapped-p)
              (if wrapped-p
                  (prognize body prognize-p)
                  (values body nil))))))

  (cl:defun destarrify-1 (base binds decls localdecls prologs forms
                          &optional (wrapper #'list) (prognize-p t) (wrapped-prologs-p nil))
    (cl:let ((b (car binds))
             (d (cdr binds)))
      (if b
          (values
           (if d
               (cl:multiple-value-bind (body wrapped-p)
                   (cl:multiple-value-call #'declarize
                                           wrapper (car decls) (car localdecls) (car prologs)
                                           (destarrify-1 base d (cdr decls) (cdr localdecls) (cdr prologs)
                                                         forms wrapper nil wrapped-prologs-p) ; do not prognize
                                           nil ; do not prognize
                                           nil)
                 (cl:funcall (lister wrapped-p)
                             base
                             (cl:funcall wrapper b)
                             body))
               (cl:multiple-value-bind (body wrapped-p)
                   (declarize wrapper (car decls) (car localdecls) (car prologs) forms t nil nil) ; do not prognize
                 (cl:funcall (lister wrapped-p)
                             base (cl:funcall wrapper b) body)))
           nil)
          (if d
              (cl:multiple-value-call #'declarize
                                      wrapper (car decls) (car localdecls) (car prologs)
                                      (destarrify-1 base d (cdr decls) (cdr localdecls) (cdr prologs)
                                                    forms wrapper prognize-p wrapped-prologs-p)
                                      prognize-p nil)
              (declarize wrapper decls localdecls prologs forms t prognize-p wrapped-prologs-p)))))

  (cl:defun destarrify (base binds decls localdecls prologs forms &optional (wrapper #'list) (wrapped-prologs-p nil))
    "Covert a BASE* form into a nested set of BASE forms"
    ;; (declare (dynamic-extent #'destarrify-1))
    (if binds
        (destarrify-1 base binds decls localdecls prologs forms wrapper t wrapped-prologs-p)
        (prognize (prologize prologs forms wrapped-prologs-p t) t)))

  (cl:defun compute-total-size (dims)
    (cond ((consp dims)
           (cl:let ((n 1))
             (dolist (d dims)
               (if (eq d '*)
                   (return-from compute-total-size nil)
                   (setq n (* n d))))
             n))
          ;; A star, or the number of the dimensions.
          (t nil)))

  ;; DECODE-SEQ-TYPE
  ;;
  ;; DECODE-SEQ-TYPE tries to canonicalize the given type into the
  ;; underlying type.  It returns three values: the sequence type
  ;; (string, vector, simple-array, sequence), the length of the
  ;; sequence (or NIL if not known) and the element type of the
  ;; sequence (or T if not known).  Only a quoted type is known.  Any
  ;; other form computes one when the expression runs.
  (cl:defun decode-seq-type (type)
    (setq type (when (eq-car type 'quote) (cadr type)))
    (if type
        (cond ((and (symbolp type)
                    (string= (string type) #.(string 'bag)))
               (values 'bag nil t))
              ((and (consp type)
                    (symbolp (car type))
                    (string= (string (car type)) #.(string 'bag)))
               (values 'bag nil (cadr type)))
              ((and (symbolp type)
                    (string= (string type) #.(string 'set)))
               (values 'set nil t))
              ((and (consp type)
                    (symbolp (car type))
                    (string= (string (car type)) #.(string 'set)))
               (values 'set nil (cadr type)))
              ((and (symbolp type)
                    (string= (string type) #.(string 'ordered-set)))
               (values 'ordered-set nil t))
              ((and (consp type)
                    (symbolp (car type))
                    (string= (string (car type)) #.(string 'ordered-set)))
               (values 'ordered-set nil (cadr type)))
              (t
               ;; Hmm, should we use subtypep to handle these?  Might be easier.
               (cond ((eq type 'list)
                      (values 'list nil t))
                     ((eq-car type 'list)
                      (values 'list nil (cadr type)))
                     ((eq type 'sequence)
                      (values 'sequence nil t))
                     ;; A STRING is canonicalized to (VECTOR CHARACTER)
                     ((eq type 'string)
                      (values 'vector nil 'character))
                     ((eq-car type 'string)
                      (values 'vector
                              (when (numberp (cadr type))
                                (cadr type))
                              'character))
                     ;; But SIMPLE-STRING's are really (SIMPLE-ARRAY
                     ;; CHARACTER (*))
                     ((eq type 'simple-string)
                      (values 'simple-array nil 'character))
                     ((eq-car type 'simple-string)
                      (values 'simple-array
                              (when (numberp (cadr type))
                                (cadr type))
                              'character))
                     ;; A BASE-STRING is (VECTOR BASE-CHAR)
                     ((eq type 'base-string)
                      (values 'vector nil 'base-char))
                     ((eq-car type 'base-string)
                      (values 'vector
                              (when (numberp (cadr type))
                                (cadr type))
                              'base-char))
                     ;; But SIMPLE-BASE-STRING's are really (SIMPLE-ARRAY
                     ;; BASE-CHAR (*))
                     ((or (eq type 'simple-base-string))
                      (values 'simple-array nil 'base-char))
                     ((or (eq-car type 'simple-base-string))
                      (values 'simple-array
                              (when (numberp (cadr type))
                                (cadr type))
                              'base-char))
                     ;; A BIT-VECTOR is (VECTOR BIT)
                     ((eq type 'bit-vector)
                      (values 'vector nil 'bit))
                     ((eq-car type 'bit-vector)
                      (values 'vector (if (numberp (cadr type)) (cadr type)) 'bit))
                     ;; But a SIMPLE-BIT-VECTOR is really a
                     ;; (SIMPLE-ARRAY BIT (*))
                     ((eq type 'simple-bit-vector)
                      (values 'simple-array nil 'bit))
                     ((eq-car type 'simple-bit-vector)
                      (values 'simple-array
                              (when (numberp (cadr type))
                                (cadr type))
                              'bit))
                     ;; A VECTOR is just a VECTOR
                     ((eq type 'vector)
                      (values 'vector nil t))
                     ((eq-car type 'vector)
                      (values 'vector (if (numberp (caddr type)) (caddr type))
                              (if (not (eq (cadr type) '*))
                                  (cadr type)
                                  t)))
                     ;; And a SIMPLE-VECTOR is just a SIMPLE-VECTOR
                     ((eq type 'simple-vector)
                      (values 'simple-vector nil t))
                     ((eq-car type 'simple-vector)
                      (values 'simple-vector (if (numberp (cadr type)) (cadr type)) t))
                     ((eq type 'simple-array)
                      (values 'simple-array nil t))
                     ((eq-car type 'simple-array)
                      (values 'simple-array
                              (when (caddr type)
                                (compute-total-size (caddr type)))
                              (if (not (eq (cadr type) '*))
                                  (cadr type)
                                  t)))
                     ;; An ARRAY is an ARRAY.  We treat arrays
                     ;; essentially as 1D array, in row-major order.
                     ((eq type 'array)
                      (values 'array nil t))
                     ((eq-car type 'array)
                      (values 'array
                              (when (caddr type)
                                (compute-total-size (caddr type)))
                              (if (not (eq (cadr type) '*))
                                  (cadr type)
                                  t)))
                     ;; Everything else is a sequence
                     (t
                      (values 'sequence nil t)))))
        (values 'sequence nil t))) ; "SEQUENCE" - It might be a multidimensional array

  (declaim (inline retuns-list-p))

  (cl:defun retuns-list-p (expr)
    (or (null expr) (lister-p expr)))

  (cl:defun lister-p (expr)
    (when-bind (a (and (consp expr) (car expr)))
      (case a
        ((cons list
               push pushnew
               last
               copy-list make-list append nconc member butlast nbutlast revappend nreconc
               rplaca rplacd
               mapcar mapcan mapl maplist mapcon
               assoc pairlis acons copy-alist assoc-if assoc-if-not
               subst subst-if subst-if-not
               nsubst nsubst-if nsubst-if-not
               sublis nsublis
               intersection nintersection set-difference nset-difference
               adjoin union nunion set-exclusive-or nset-exclusive-or
               get-properties ldiff) expr)
        (quote (when (listp (cadr expr)) expr))
        (collect (when (or (null (cddr expr))
                           (case (decode-seq-type (cadr expr))
                             ((list bag set ordered-set) t)
                             (t nil)))
                   expr))
        (list* (when (or (caddr expr) (retuns-list-p (cadr expr)))
                 expr))
        (copy-seq (when (retuns-list-p (cadr expr))
                    expr))
        (t nil))))

  (cl:defun matching-scan-p (expr pred)
    (cl:let (a)
      (and (eq-car expr 'scan)
           (or (and (setq a (cadr expr)) (not (caddr expr)) (cl:funcall pred a))
               (and (setq a (caddr expr)) (cl:funcall pred a)))))))

(cl:defun make-general-setq (vars value)
  (cond ((= (length vars) 0) value)
        ((= (length vars) 1) `(setq ,(car vars) ,value))
        ((and (eq-car value 'values)
              (= (length (cdr value)) (length vars)))
         `(psetq ,@(mapcan #'list vars (cdr value))))
        (t `(multiple-value-setq ,vars ,value))))

(cl:defun pos (&rest bools)
  (declare (dynamic-extent bools))
  (do ((bs bools (cdr bs))
       (i 0 (1+ i)))
      ((null bs) i)
    (when (car bs)
      (return i))))

(cl:defun pos-if (item &rest fns)
  (declare (dynamic-extent fns))
  (do ((fs fns (cdr fs))
       (i 0 (1+ i)))
      ((null fs) i)
    (when (cl:funcall (car fs) item)
      (return i))))

(cl:defun forceL (n list)
  (declare (type fixnum n)
           (type list list))
  (if (= n (length list))
      list
      (cl:let* ((new (make-list n :initial-element nil))
                (ptr new))
        (do ((i (min n (length list)) (1- i)))
            ((zerop i))
          (rplaca ptr (pop list))
          (pop ptr))
        new)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (cl:defun yes (call) (declare (ignore call)) t)

  (cl:defun no (call) (declare (ignore call)) nil))
