;;;; kernel/code-generation/variables.lisp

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

;;;; The variables of a loop: which are left out, their types, their bindings, and which
;;;; can be lifted out.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (cl:defun aux-init (aux)
    (destructuring-bind (var-name &optional (var-type t) (var-value nil value-provided-p))
        aux
      (list var-name (if value-provided-p
                         var-value
                         (init-elem var-type)))))

  ;; This is only called from clean-code
  (cl:defun clean-code1 (suspicious prologs code)
    (cl:let ((dead nil))
      (cl:labels ((clean-code2 (prev-parent parent code &aux var)
                    (tagbody
                     R (when (setq var (car (member (setq-p code) suspicious)))
                         (push var dead)
                         (rplaca parent (setq code (caddr code)))
                         (when (or (symbolp code) ; Symbol macros should have already expanded
                                   (constantp code))
                           (cond ((consp (cdr parent))
                                  (rplaca parent (cadr parent))
                                  (rplacd parent (cddr parent))
                                  (setq code (car parent))
                                  (go R)) ; do would skip the next element
                                 (prev-parent (pop (cdr prev-parent)))))))
                    (when (consp code)
                      (clean-code2 nil code (car code))
                      (do ((tt code (cdr tt)))
                          ((not (and (consp tt) (consp (cdr tt)))) nil)
                        (clean-code2 tt (cdr tt) (cadr tt))))))
        (declare (dynamic-extent #'clean-code2))
        (dolist (p prologs)
          (clean-code2 nil nil p))
        (clean-code2 nil nil code) ; depends on code not being setq at top.
        dead)))

  (cl:defun clean-code (aux prologs code)
    (cl:multiple-value-bind (goes aux) (segregate-aux #'(lambda (v) (eq (cadr v) 'null)) aux)
      ;; Let's get rid of silly constant NIL variables first
      (when goes
        (setq goes (mapauxn #'(lambda (v) (cons (car v) nil)) goes))
        (clean-code1 (mapcar #'car goes) prologs code)
        (when prologs
          (setq prologs (nsublis goes prologs)))
        (when code
          (setq code (nsublis goes code))))

      (do ((unfinished t))
          ((not unfinished) (values aux prologs code))
        (cl:multiple-value-bind (bound unbound) (segregate-aux #'cddr aux)
          (setq unbound (delete nil unbound))
          (cl:let ((suspicious (delete-aux-if-not #'(lambda (v)
                                                      (cl:let ((val (caddr v)))
                                                        (or (symbolp val) ; Symbol macros should have already expanded
                                                            (constantp val))))
                                                  bound)))
            (setq goes (not-contained (mapauxn #'car suspicious)
                                      (mapauxn #'caddr bound) prologs code))
            (setq unfinished goes)
            (setq aux (delete-aux-if #'(lambda (v) (member (car v) goes)) aux))
            (multiple-value-setq (suspicious goes)
                                 (not-contained-twice (mapauxn #'car unbound)
                                                      (mapauxn #'caddr aux) prologs code))
            (setq suspicious (set-difference suspicious goes))
            (when suspicious
              (setq suspicious (clean-code1 suspicious prologs code))
              (setq goes (nconc goes suspicious)))
            (when goes
              (setq unfinished goes)
              (setq aux (delete-aux-if #'(lambda (v) (member (car v) goes)) aux))))))))

  ;; The type of a variable that gets elements of TYPE, and DEFAULT where there is
  ;; none.  DEFAULT is the code for a value, and needn't be of that type.
  (cl:defun padded-type (type default aux)
    (when (eq-car type 'quote)
      (setq type (cadr type)))
    (cond ((eq type t) t)
          ((null default) `(null-or ,type))
          ((if (constantp default)
               (typep (eval default) type)
               (subtypep (or (cadr (find-aux default aux)) t) type))
           type)
          (t t)))

  (cl:defun propagate-types (expr aux &optional (input-info nil))
    (do ((tt expr (cdr tt)))
        ((not (consp tt)) nil)
      (do () ((not (eq-car (car tt) 'series-element-type)))
        (when-bind (info (cdr (assoc (cadar tt) input-info)))
          (rplaca tt info)
          (return nil))
        (cl:let ((type (or (cadr (find-aux (cadar tt) aux)) t)))
          (when (cddar tt) ; the element type and a default
            (setq type (list (copy-tree type)))
            (propagate-types type aux)
            (setq type (padded-type (car type) (caddar tt) aux)))
          (setf (car tt) type)))
      (when (consp (car tt))
        (propagate-types (car tt) aux)
        (when (and (eq-car (car tt) 'null-or) (eq-car (cadar tt) 'null-or))
          (setf (car tt) (cadar tt))))))

  (cl:defun compute-binds-and-decls (aux)
    (doaux (v aux)
      (propagate-types (cdr v) aux))
    (3mapaux #'(lambda (v)
                 (if (atom v)
                     (values v nil nil)
                     (destructuring-bind (var-name &optional (typ t) (var-value nil value-provided-p))
                         v
                       ;; Sometimes the desired type is quoted.  Remove the
                       ;; quote.  (Is this right?)
                       (when (and (listp typ)
                                  (eq 'quote (car typ)))
                         (setq typ (cadr typ)))
                       (if (eq typ t)
                           (values
                            (if value-provided-p
                                `(,var-name ,var-value)
                                var-name)
                            nil
                            nil)
                           (cl:let ((localtyp nil))
                             (or value-provided-p
                                 (setq var-value (init-elem typ)))
                             (or var-value
                                 ;; That the ones allowing nil show no explicit initializers should
                                 ;; be enough to indicate they should be considered unititialized.
                                 ;; Let's not penalize implementations not so good at LOCALLY,
                                 ;; nor generate gratuitous compilation overhead.
                                 (typep nil typ) ; (and (typep nil typ) value-provided-p)
                                 (if value-provided-p
                                     (setq typ `(null-or ,typ))
                                     (setq localtyp `(type ,typ ,var-name) typ nil)))
                             (values (if (or value-provided-p var-value)
                                         `(,var-name ,var-value)
                                         var-name)
                                     (when typ `(type ,typ ,var-name))
                                     localtyp))))))
     aux))

  (cl:defun codify-2 (aux prologs code)
    (cl:multiple-value-bind (binds decls localdecls) (compute-binds-and-decls aux)
      (destarrify 'cl:let binds decls localdecls prologs code #'identity t)))

  (cl:defun codify-1 (aux prologs code)
    (cl:multiple-value-call #'codify-2 (clean-code aux prologs code)))

  ;;                        TURNING A FRAG INTO CODE

  ;; this takes a non-series frag and makes it into a garden variety
  ;; chunk of code. It assumes that it will never be called on a frag
  ;; with any inputs.

  (cl:defun aux-ordering (a b)
    (when (consp a) (setq a (car a)))
    (when (consp b) (setq b (car b)))
    (string-lessp (string a) (string b)))

  (cl:defun use-user-names (aux loop)
    (cl:let ((alist nil))
      (doaux (v-info aux)
        (cl:let* ((v (car v-info))
                  (u (cdr (assoc v *user-names*))))
          (when (and u (not (contains-p u loop)) (not (rassoc u alist)))
            (push (cons v u) alist))))
      (when alist
        (nsublis alist loop))))

  (cl:defun liftable-var-p (var)
    ;; Is VAR the name of a variable we can lift?  This says yes to
    ;; everything except #:SEQ-nnn variables.
    (if (symbol-package var)
        var
        (cl:let ((var-name (symbol-name var)))
          (when (>= (length var-name) 4)
            (not (string-equal "SEQ-" (subseq var-name 0 4)))))))

  (cl:defun find-out-vars (code)
    ;; If code looks something like (let (bindings) ...) we peek at the
    ;; bindings.  Return a list of the variables being defined in the
    ;; bindings.  (Ignore any intializations being done in the binding.)
    (when (member (first code) '(let cl:let))
      (destructuring-bind (let (&rest bindings) &rest body)
          code
        (declare (ignore let body))
        (remove-if-not #'liftable-var-p
                       (mapcar #'(lambda (x)
                                   (if (listp x)
                                       (first x)
                                       x))
                               bindings)))))

  (cl:defun find-initializers (vars-to-init code)
    ;; We try to find initializers to the variables in VARS-TO-INIT.  We
    ;; assume CODE looks like
    ;;
    ;; (let (#:out-1 #:out-2 ...)
    ;;   (setq #:out-1 <init-1>)
    ;;   (setq #:out-2 <init-2>)
    ;;   <other stuff>
    ;; )
    ;;
    ;; We return an alist of the variable and the initializer from the
    ;; setq expression.
    ;;
    ;; A setq stays where it is when its variable already has a value
    ;; that something before it uses, or when it uses a variable that
    ;; doesn't have its value yet in the bindings.
    (do ((inits nil)
         (unlifted nil)
         (names (mapcar #'(lambda (b) (if (consp b) (car b) b)) (second code)))
         (used (mapcar #'(lambda (b) (when (consp b) (cdr b))) (second code)))
         (list (cddr code) (rest list)))
        ((not (and (listp (first list))
                   (member (first (first list)) '(setq cl:setq declare cl:declare))))
         ;; Exit the loop if we've gone past the last setq, ignoring any
         ;; declare expressions
         inits)
      ;; (format t "setq = ~A~%" (first list))
      (cl:let* ((setq-p (member (first (first list)) '(setq cl:setq)))
                (var (second (first list)))
                (name (when setq-p (find var vars-to-init)))
                (init (third (first list))))
        ;; (format t "name = ~A~%" name)
        (cond ((not setq-p))
              ((and name
                    (not (assoc name inits))
                    (not (contains-p name used))
                    (not (contains-any unlifted (list name init)))
                    (not (contains-any (member name names) init)))
               ;; (format t "init = ~%" (third (first list)))
               (push (list name init) inits))
              (t (push var unlifted)))
        (when setq-p (push init used)))))

  (cl:defun remove-initializers (inits code)
    (do ((new-code '())
         (list (cddr code) (rest list)))
        ((not (and (listp (first list))
                   (member (first (first list)) '(setq cl:setq declare cl:declare))))
         (append new-code list))
      ;; (format t "looking at ~A~%" (first list))
      ;; (format t "new-code = ~A~%" new-code)
      (cl:let ((init (find (second (first list)) inits :key #'first)))
        (if (and init (member (first (first list)) '(setq cl:setq)))
            (setq inits (remove init inits))
            ;; (format t "saving ~A~%" (first list))
            (setf new-code (append new-code (list (first list))))))))

  ;; Try to lift the initialization of out vars to the let.  This is a
  ;; heuristic that I (toy@rtp.ericsson.se) hope works.
  (cl:defun lift-out-vars (code)
    ;; We look for something like
    ;; (let (out-1 out-2)
    ;;   (setq out-1 <init-1>)
    ;;   (setq out-2 <init-2>)
    ;;   <stuff>)
    ;; and try to convert that to
    ;;
    ;; (let ((out-1 <init-1>) (out-2 <init-2>))
    ;;   <stuff>)
    ;;
    ;; This assumes that nothing but setq's of out variables occurs
    ;; between the binding and <stuff>.
    (cl:let ((bindings (second code))
             (out-vars (find-out-vars code)))
      (if out-vars
          ;; There are output vars.  Find the initializers associated with
          ;; those output vars.
          (cl:let* ((inits (find-initializers out-vars code))
                    (new-bindings
                     (mapcar #'(lambda (v)
                                 ;; Create a new bindings
                                 ;; list that initializes the
                                 ;; variables appropriately.
                                 (cl:let ((var (if (listp v) (first v) v)))
                                   (or (assoc var inits :key #'(lambda (x)
                                                                 (if (listp x)
                                                                     (first x)
                                                                     x)))
                                       v)))
                             bindings)))
            `(cl:let* ,new-bindings ,@(remove-initializers inits code)))
          code))))
