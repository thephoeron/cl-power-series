;;;; kernel/utilities/constants.lisp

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

;;;; Folding constant expressions, which Allegro CL needs.

(in-package #:series-kernel)

#-allegro
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro coerce-maybe-fold (thing type)
    "Coerce THING to TYPE. Where the Lisp doesn't fold constants itself, this does."
    `(coerce ,thing ,type)))

#+allegro
(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Joe Marshall made these changes, because Allegro CL doesn't fold constants
  ;; in COERCE, and so calls it very often.
  ;;
  ;; The basic problem is that there (constantp '(+ 2 3)) is NIL.
  ;; (foldable-constant-expression-p '(+ 2 3) nil) is T.

  (defconst-once /foldable-operator-table/ (make-hash-table)
    "The operators that fold when all of their operands do, as the keys.")

  (defconst-once /unfoldable-operator-table/ (make-hash-table)
    "The operators that never fold, as the keys.")

  (defmacro declare-foldable-constant-operators (&rest names)
    "Say that calls of the operators NAMES fold when all of their operands do."
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (dolist (name (quote (,@names)))
         (setf (gethash name /foldable-operator-table/) t))))

  (defmacro declare-unfoldable-constant-operators (&rest names)
    "Say that calls of the operators NAMES never fold."
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (dolist (name (quote (,@names)))
         (setf (gethash name /unfoldable-operator-table/) t))))

  (declare-foldable-constant-operators
   * + - / /= 1+ 1- < <= = > >=
   abs acos acosh alpha-char-p alphanumericp arrayp ash asin asinh atan atanh atom
   assert

   block both-case-p byte

   caaaar caaadr caaar caadar caaddr caadr caar cadaar cadadr cadar caddar cadddr caddr
   cadr car cdaaar cdaadr cdaar cdadar cdaddr cdadr cdar cddaar cddadr
   cddar cdddar cddddr cdddr cddr cdr ceiling char-code char-downcase char-equal
   char-greaterp char-int char-lessp char-name char-not-equal char-not-greaterp
   char-not-lessp char-upcase char/= char< char<= char= char> char>= character
   characterp cis code-char coerce complex complexp concatenate conjugate
   consp constantp cos cosh

   denominator digit-char digit-char-p double-float

   eighth endp eq eql equal equalp evenp exp expt

   fceiling ffloor fifth first float float-digits float-precision float-radix float-sign
   floatp floor fourth fround ftruncate

   gcd graphic-char-p

   identity imagpart integer-decode-float integer-length integerp isqrt

   keywordp

   lcm ldb ldb-test length listp list-length locally log logand logandc1 logandc2
   logbitp logcount logeqv logior lognand lognor lognot logorc1 logorc2 logtest
   logxor lower-case-p

   max min minusp mod

   name-char ninth not null numberp numerator

   oddp

   phase plusp progn

   rationalp realp realpart rem rest round

   seventh sin single-float sinh sixth sqrt standard-char-p string-equal string-greaterp
   string-lessp string-not-equal string-not-greaterp string-not-lessp string/= string<
   string<= string= string> string>= stringp symbolp

   tailp tan tanh tenth third truncate typep

   zerop)

  ;; a few macros that aren't worth the bother
  ;; to walk, stuff that we know won't fold, etc.

  (declare-unfoldable-constant-operators
   case
   cons
   check-type
   do
   dolist
   dotimes
   ecase
   lambda
   loop
   random)

  (cl:defun foldable-constant-expression-p (expression env)
    "True if EXPRESSION has a value that is known before it runs, in the environment ENV."
    (or (constantp expression env)
        (and
         (consp expression)
         (cl:let ((operator (car expression))
                  (operands (cdr expression)))
           (cond ((symbolp operator)
                  (case operator

                    ;; AND can be folded if first arg is foldable
                    (and (or (null operands)
                             (and (foldable-constant-expression-p (first operands) env)
                                  (cl:let ((value (eval (first operands))))
                                    (or (null value)
                                        (null (cdr operands))
                                        (foldable-constant-expression-p `(and ,@(rest operands))
                                                                        env))))))

                    ;; COND can be folded if first clause is foldable
                    (cond (or (null operands)
                              (and (foldable-constant-expression-p (car (first operands)) env)
                                   (cl:let ((value (eval (car (first operands)))))
                                     (if value
                                         (foldable-constant-expression-p* (cdr (first operands))
                                                                          env)
                                         (foldable-constant-expression-p `(cond ,@(rest operands))
                                                                         env))))))
                    (declare t)

                    ;; IF can be folded if condition is foldable
                    (if (and (foldable-constant-expression-p (first operands) env)
                             (cl:let ((condition (eval (first operands))))
                               (if condition
                                   (foldable-constant-expression-p (second operands) env)
                                   (foldable-constant-expression-p (third operands) env)))))

                    ;; CL:LET can be folded if all the bindings are foldable,
                    ;; and the body is foldable.
                    ((cl:let cl:let*) (and (every (lambda (binding)
                                                    (or (not (consp binding))
                                                        (foldable-constant-expression-p
                                                         (second binding) env)))
                                                  (car operands))
                                           (foldable-constant-expression-p* (rest operands) env)))

                    ;; OR can be folded if the first arg is foldable
                    (or (or (null operands)
                            (and (foldable-constant-expression-p (first operands) env)
                                 (cl:let ((value (eval (first operands))))
                                   (or value
                                       (null (cdr operands))
                                       (foldable-constant-expression-p `(or ,@(rest operands))
                                                                       env))))))

                    ;; THE can be folded if the value clause is foldable
                    (the (foldable-constant-expression-p (second operands) env))

                    ;; UNLESS can be folded if the condition is foldable
                    (unless (and (foldable-constant-expression-p (first operands) env)
                                 (cl:let ((condition (eval (first operands))))
                                   (or condition
                                       (foldable-constant-expression-p* (cdr operands) env)))))

                    ;; WHEN can be folded if the condition is foldable
                    (when (and (foldable-constant-expression-p (first operands) env)
                               (cl:let ((condition (eval (first operands))))
                                 (or (null condition)
                                     (foldable-constant-expression-p* (cdr operands) env)))))

                    ;; Otherwise, look it up in the table.
                    (t
                     (unless (gethash operator /unfoldable-operator-table/)
                       (and (gethash operator /foldable-operator-table/)
                            (foldable-constant-expression-p* operands env))))))

                 ;; A literal lambda can be folded if it is in operator
                 ;; position, all its arguments are foldable, and its body
                 ;; is foldable
                 ((and (consp operator)
                       (eq (car operator) 'lambda)
                       (foldable-constant-expression-p* operands env))
                  (foldable-constant-expression-p* (cddr operator) env))
                 ;; nothing else is foldable
                 (t nil))))))

  (cl:defun foldable-constant-expression-p* (forms env)
    "True if each of FORMS has a value that is known before it runs, in the environment ENV."
    (every (lambda (form)
             (foldable-constant-expression-p form env))
           forms))

  (cl:defun fold-constant-expression (expression &optional expected-type)
    "The value of EXPRESSION, a foldable one. When it isn't of EXPECTED-TYPE, a warning says so."
    (cl:let ((value (eval expression)))
      (when (and expected-type
                 (not (typep value expected-type)))
        (warn "While folding expression ~s, ~
             the value ~s was not of the expected type ~s."
              expression value expected-type))
      value))

  (cl:defun fold-if-possible (form env &optional expected-type)
    "The value of FORM if it's known before FORM runs, and else FORM itself. When it isn't of
EXPECTED-TYPE, a warning says so, and FORM itself is returned."
    (cl:let ((is-constant (foldable-constant-expression-p form env)))
      (if is-constant
          (cl:let ((value (fold-constant-expression form)))
            (if (and expected-type
                     (not (typep value expected-type)))
                (progn
                  (warn "While folding expression ~s, ~
                       the value ~s was not of the expected type ~s."
                        form value expected-type)
                  form)
                value))
          form)))

  (cl:defun expression-is-constant-equal-to (form env value)
    "True if the value of FORM is known before it runs, in the environment ENV, and is VALUE."
    (eq (fold-if-possible form env) value))

  (defmacro coerce-maybe-fold (&environment env thing type)
    "Coerce THING to TYPE. Where the Lisp doesn't fold constants itself, this does."
    (if (and (foldable-constant-expression-p thing env)
             (foldable-constant-expression-p type env))
        (coerce (fold-constant-expression thing)
                (fold-constant-expression type))
        `(coerce ,thing ,type))))
