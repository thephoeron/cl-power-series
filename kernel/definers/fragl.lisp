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

;;;;                          ---- fragL ----

(cl:defun apply-literal-frag (frag-and-values)
  (apply-frag (literal-frag (car frag-and-values)) (cdr frag-and-values)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; this forms are useful for making code that comes out one way in the
  ;; body and another way in the optimizer

  (defmacro optif (f1 f2)
    `(if *optimize-series-expressions* ,f1 ,f2))

  (defmacro eoptif (f1 f2)
    (if *optimize-series-expressions* f1 f2))

  (defmacro eoptif-q (f1 f2)
    (optif `,f1 `,f2))

  (defmacro optif-q (f1 f2)
    `(optif ',f1 ',f2))

  (defmacro non-optq (x) `(eoptif ,x (list 'quote ,x)))

  (defmacro optq (x) `(eoptif ',x ,x))

  (cl:defun apply-physical-frag (stuff args)
    (frag->physical (literal-frag stuff)
                    args))

  (cl:defun funcall-physical-frag (stuff &rest args)
    (frag->physical (literal-frag stuff)
                    args))

  (declaim (inline unopt-fragl))

  (cl:defun unopt-fragl (stuff)
    (apply-physical-frag stuff (mapcar #'car (car stuff))))

  (cl:defun opt-fragl (stuff inputs)
    `(apply-literal-frag
      (list ,stuff
            ,@inputs)))

  (cl:defun fragl-2 (stuff args)
    (optif
      (opt-fragl `(quote ,stuff) args)
      (apply-physical-frag stuff args)))

  #|
(cl:defun fragl-2 (stuff args)
  (optif
      `(apply-literal-frag (list (quote ,stuff) ,args))
    (apply-physical-frag stuff args)))
|#

  (cl:defmacro efragl (a stuff)
    (optif
      `(funcall-frag (literal-frag (cons ',a ,stuff)) ,@(mapcar #'car a))
      (apply-physical-frag (cons a (eval stuff)) (mapcar #'car a))))

  (declaim (inline fragl-1))

  (cl:defun fragl-1 (stuff)
    (fragl-2 stuff (mapcar #'car (car stuff))))

  (cl:defun sublis-limits (tree)
    (sublis `((*limit* . ,most-positive-fixnum)
              (most-positive-fixnum . ,most-positive-fixnum)
              (array-total-size-limit . ,array-total-size-limit)
              (array-dimension-limit . ,array-dimension-limit))
            tree))

  (cl:defun *fragl-1 (stuff)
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

(defmacro fragl (&rest stuff)
  (fragl-1 stuff))

(defmacro *fragl (&rest stuff)
  (*fragl-1 stuff))
