;;;; kernel/definers/fragl.lisp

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

;;;; The forms that state a fragment as a literal: FRAGL, *FRAGL and EFRAGL.

(in-package #:series-kernel)

;;; A note on types.  Things are set up so that every aux variable
;;; (except the variable that is necessary when a non-series input is
;;; not a constant) is given a type declaration whereas inputs are
;;; never given types.  This ensures that everything is given a type
;;; definition and only once.  The only exception is that a user can
;;; use a type decl in a series::let which will then override the
;;; default type.  You can also wrap a (THE TYPE ...) around any
;;; series function call to override the types of the output.

;;; Some types are given in the form (series-element-type var) where
;;; var is a series input.  A final pass substitutes this type if it
;;; can be found.  With a second part, the code for a value, the type
;;; also has room for that value.  Note that this is a purely one-way propagation of
;;; information starting on the inputs. The final pass also discards
;;; any type declarations which are t.

(cl:defun apply-literal-frag (frag-and-values)
  "The fragment that the first element of FRAG-AND-VALUES describes, in the graph, with its inputs
linked to the rest."
  (apply-frag (literal-frag (car frag-and-values)) (cdr frag-and-values)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; this forms are useful for making code that comes out one way in the
  ;; body and another way in the optimizer

  (defmacro optif (f1 f2)
    "F1 where series expressions are optimized, and F2 where they aren't, decided where this is
evaluated."
    `(if *optimize-series-expressions* ,f1 ,f2))

  (defmacro eoptif (f1 f2 &environment env)
    "F1 where series expressions are optimized, and F2 where they aren't, decided when this is
expanded."
    (with-expansion-bindings (env)
      (if *optimize-series-expressions* f1 f2)))

  (defmacro eoptif-q (f1 f2 &environment env)
    "As EOPTIF, for use where a macro is expanded."
    (with-expansion-bindings (env)
      (optif `,f1 `,f2)))

  (defmacro optif-q (f1 f2)
    "The form F1 where series expressions are optimized, and F2 where they aren't, unevaluated."
    `(optif ',f1 ',f2))

  (defmacro non-optq (x)
    "X, evaluated where series expressions are optimized, and as it is where they aren't."
    `(eoptif ,x (list 'quote ,x)))

  (defmacro optq (x)
    "X as it is where series expressions are optimized, and evaluated where they aren't."
    `(eoptif ',x ,x))

  (cl:defun apply-physical-frag (stuff args)
    "The code for the fragment that STUFF describes, as an ordinary function of the variables ARGS."
    (frag->physical (literal-frag stuff)
                    args))

  (cl:defun funcall-physical-frag (stuff &rest args)
    "As APPLY-PHYSICAL-FRAG, with the variables as arguments."
    (frag->physical (literal-frag stuff)
                    args))

  (declaim (inline unopt-fragl))

  (cl:defun unopt-fragl (stuff)
    "The code for the fragment that STUFF describes, as an ordinary function of its own variables."
    (apply-physical-frag stuff (mapcar #'car (car stuff))))

  (cl:defun opt-fragl (stuff inputs)
    "The form that puts the fragment STUFF into the graph, with its inputs linked to INPUTS. STUFF
is a form too."
    `(apply-literal-frag
      (list ,stuff
            ,@inputs)))

  (cl:defun fragl-2 (stuff args)
    "The expansion of FRAGL, for the fragment STUFF and the forms ARGS as its inputs."
    (optif
      (opt-fragl `(quote ,stuff) args)
      (apply-physical-frag stuff args)))

  (defmacro efragl (a stuff &environment env)
    "As FRAGL, where A has the inputs and STUFF is a form that gives the other parts of the
fragment."
    (with-expansion-bindings (env)
      (optif
        `(funcall-frag (literal-frag (cons ',a ,stuff)) ,@(mapcar #'car a))
        (apply-physical-frag (cons a (eval stuff)) (mapcar #'car a)))))

  (declaim (inline fragl-1))

  (cl:defun fragl-1 (stuff)
    "The expansion of FRAGL for the fragment STUFF, whose inputs are the variables of the same
names."
    (fragl-2 stuff (mapcar #'car (car stuff))))

  (cl:defun sublis-limits (tree)
    "TREE with numbers in the place of the names of limits."
    (sublis `((*limit* . ,most-positive-fixnum)
              (most-positive-fixnum . ,most-positive-fixnum)
              (array-total-size-limit . ,array-total-size-limit)
              (array-dimension-limit . ,array-dimension-limit))
            tree))

  (cl:defun *fragl-1 (stuff)
    "The expansion of *FRAGL for the fragment STUFF."
    (optif
      (opt-fragl (if (not (contains-p '*type* stuff))
                     (if (not (contains-p '*limit* stuff))
                         `(quote ,stuff)
                         `(subst *limit* '*limit* ',stuff))
                     (if (not (contains-p '*limit* stuff))
                         `(subst *type* '*type* ',stuff)
                         `(sublis `((*type* . ,*type*)
                                    (*limit* . ,*limit*))
                                  ',stuff)))
                 (mapcar #'car (car stuff)))
      (unopt-fragl (list* (car stuff)
                          (cadr stuff)
                          (mapcar #'(lambda (data)
                                      (if (or (eq (cadr data) '*type*)
                                              (eq-car (cadr data)
                                                      'series-element-type))
                                          (list* (car data) t (cddr data))
                                          (list* (car data)
                                                 (sublis-limits (cadr data))
                                                 (cddr data))))
                                  (caddr stuff))
                          (sublis-limits (cdddr stuff)))))))

(defmacro fragl (&rest stuff &environment env)
  "State a fragment: its args, rets, auxiliary variables, alterable outputs, prolog, body, epilog,
wrappers and purity. Where series expressions are optimized it goes into the graph, and elsewhere
it becomes ordinary code."
  (with-expansion-bindings (env)
    (fragl-1 stuff)))

(defmacro *fragl (&rest stuff &environment env)
  "As FRAGL, where the symbols *TYPE* and *LIMIT* stand for the values of these variables."
  (with-expansion-bindings (env)
    (*fragl-1 stuff)))
