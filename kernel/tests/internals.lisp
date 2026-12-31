;;;; kernel/tests/internals.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors, for the changes that make this port.
;;;; The tests derive from s-test.lisp of SERIES, whose notice is:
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

;;;; The declarations in the generated loops, and internal functions.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite internals
  :parent kernel
  :documentation "The declarations in the generated loops, and internal functions.")

(defun first-declaration (tree)
  "The first DECLARE expression in TREE, or NIL."
  (cond ((not (consp tree)) nil)
        ((eq (car tree) 'declare) tree)
        (t (do ((rest tree (cdr rest)))
               ((not (consp rest)) nil)
             (let ((found (first-declaration (car rest))))
               (when found
                 (return found)))))))

(defun decls (value)
  "The first DECLARE expression in the last loop that SERIES made.  VALUE is what it computed."
  (declare (ignore value))
  (first-declaration *last-series-loop*))

(deftest loop-declares-declared-element-type
    (:suite internals
     :claim "a declared element type reaches the generated loop")
  (expect-values '(t)
                 (optimized
                  '(not
                    (null
                     (member '(type integer x)
                             (decls
                              (let ((x #Z(1 2 3)))
                                (declare (type (series integer) x))
                                (collect-sum x)))
                             :test #'equal))))))

(deftest loop-declares-type-from-the
    (:suite internals
     :claim "a type given with THE reaches the generated loop")
  (expect-values '(t)
                 (optimized
                  '(not
                    (null
                     (member '(type integer x)
                             (decls
                              (let* ((y #Z(1 2)) (x (the integer (collect-sum y))))
                                (list x x)))
                             :test #'equal))))))

(deftest loop-leaves-unknown-type-out
    (:suite internals
     :claim "(SERIES *) puts no type in the generated loop")
  (expect-values '(nil)
                 (optimized
                  '(not
                    (null
                     (member '(type integer y)
                             (decls
                              (let* ((y (the (series *) #Z(1 2))) (x (collect-sum y)))
                                (list x x)))
                             :test #'equal))))))

(deftest loop-declares-series-type-from-the
    (:suite internals
     :claim "an element type given with THE reaches the generated loop")
  (expect-values '(t)
                 (optimized
                  '(not
                    (null
                     (member '(type integer y)
                             (decls
                              (let* ((y (the (series integer) #Z(1 2))) (x (collect-sum y)))
                                (list x x)))
                             :test #'equal))))))

(deftest nsubst-inline-removes-element
    (:suite internals
     :claim "NSUBST-INLINE with NIL takes an element out of a list")
  (expect-values '((3 2)) (both-ways '(nsubst-inline nil 1 (list 3 1 2)))))

(deftest nsubst-inline-without-match
    (:suite internals
     :claim "NSUBST-INLINE leaves a list alone without a match")
  (expect-values '((3 1 2)) (both-ways '(nsubst-inline nil 4 (list 3 1 2)))))

(deftest nsubst-inline-removes-last
    (:suite internals
     :claim "NSUBST-INLINE takes the last element out")
  (expect-values '((3 1)) (both-ways '(nsubst-inline nil 2 (list 3 1 2)))))

(deftest active-terminator-in-prolog
    (:suite internals
     :claim "a jump to END in a prolog is an active terminator")
  (expect-values '(t)
                 (both-ways
                  '(active-terminator-p
                    (make-frag :prolog
                               `((if (car x)
                                     (go ,end))))))))

(deftest inner-end-is-no-terminator
    (:suite internals
     :claim "a jump to an END of an inner TAGBODY isn't one")
  (expect-values '(nil)
                 (both-ways
                  '(active-terminator-p
                    (make-frag :prolog
                               `((tagbody
                                  ,end
                                   (if (car x)
                                       (go ,end)))))))))

(deftest active-terminator-in-inner-tagbody
    (:suite internals
     :claim "a jump out of an inner TAGBODY to END is one")
  (expect-values '(t)
                 (both-ways
                  '(active-terminator-p
                    (make-frag :prolog
                               `((tagbody
                                   (if (car x)
                                       (go ,end)))))))))

(deftest vars-of-binding-lists
    (:suite internals
     :claim "VARS-OF has the variables and leaves out keywords and numbers")
  (expect-values '((bar bar-p)) (both-ways '(vars-of '((:foo bar) 1 bar-p)))))

(deftest general-setq-of-equal-lengths
    (:suite internals
     :claim "MAKE-GENERAL-SETQ makes a PSETQ from as many values as variables")
  (expect-values
   '((psetq x 1
            y 2))
   (both-ways '(make-general-setq '(x y) '(values 1 2)))))

(deftest general-setq-of-unequal-lengths
    (:suite internals
     :claim "MAKE-GENERAL-SETQ keeps VALUES when the numbers differ")
  (expect-values '((multiple-value-setq (x y) (values 1 2 3)))
                 (both-ways '(make-general-setq '(x y) '(values 1 2 3)))))

(deftest clean-code-drops-unused-setq
    (:suite internals
     :claim "CLEAN-CODE1 drops the SETQ of an unused variable")
  (expect-values '(((setq y 4)))
                 (both-ways
                  '(let ((code (copy-tree '((setq x 3) (setq y 4)))))
                     (clean-code1 '(x) nil code)
                     code))))

(deftest clean-code-keeps-last-value
    (:suite internals
     :claim "CLEAN-CODE1 keeps the value of a last SETQ")
  (expect-values '((3))
                 (both-ways
                  '(let ((code (copy-tree '((setq x 3)))))
                     (clean-code1 '(x) nil code)
                     code))))

(deftest clean-code-dotted-end
    (:suite internals
     :claim "CLEAN-CODE1 copes with a dotted form")
  (expect-values '(((progn . 4)))
                 (both-ways
                  '(let ((code (copy-tree '((progn (setq x 3) . 4)))))
                     (clean-code1 '(x) nil code)
                     code))))

(deftest clean-code-inside-progn
    (:suite internals
     :claim "CLEAN-CODE1 works inside PROGN")
  (expect-values '(((progn)))
                 (both-ways
                  '(let ((code (copy-tree '((progn (setq x 3))))))
                     (clean-code1 '(x) nil code)
                     code))))

(deftest make-test-of-nothing
    (:suite internals
     :claim "MAKE-TEST of no clauses is true")
  (expect-values '(t) (both-ways '(make-test nil))))

(deftest make-test-absorbs
    (:suite internals
     :claim "MAKE-TEST drops a clause that another one implies")
  (expect-values '(x) (both-ways '(make-test '((x y) (x))))))

(deftest make-test-common-variable
    (:suite internals
     :claim "MAKE-TEST takes out a variable that the clauses share")
  (expect-values '((or x (and z (or y w)))) (both-ways '(make-test '((x z) (x y w))))))

(deftest make-test-single-variable-clause
    (:suite internals
     :claim "MAKE-TEST puts a clause of one variable last")
  (expect-values '((and (or x y w) z)) (both-ways '(make-test '((x z) (x y w) (z))))))
