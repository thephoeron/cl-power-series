;;;; kernel/tests/branches/fragments.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The branches of the module fragments that no other test reaches.
;;;; Covers fragments/structures, fragments/code and fragments/operations.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite fragments-branches
  :parent branches
  :documentation "The branches of the module fragments.")

(defun port (variable &rest options)
  "An input or output of a fragment: VARIABLE with OPTIONS as for MAKE-SYM."
  (apply #'make-sym :var variable options))

(defun fragment (inputs outputs body &rest options)
  "A fragment with the ports INPUTS and OUTPUTS, whose body is a copy of BODY, with OPTIONS as for MAKE-FRAG."
  (let ((new (apply #'make-frag options)))
    (dolist (input inputs)
      (+arg input new))
    (dolist (output outputs)
      (+ret output new))
    (setf (body new) (copy-tree body))
    new))

(deftest annotate-of-both
    (:suite fragments-branches
     :claim "ANNOTATE notes the code of a fragment, and gives any other object back"
     :tags (annotate))
  (expect-equal 3 (annotate '(some code) 3))
  (expect-equal '(some code) (code (annotate '(some code) (make-frag)))))

(deftest wrap-code-of-both
    (:suite fragments-branches
     :claim "WRAP-CODE makes one form of its code, and puts it in the wrappers"
     :tags (wrap-code))
  (expect-equal '((progn 1 2)) (wrap-code '() (list 1 2)))
  (expect-equal '(1) (wrap-code '() (list 1))))

(deftest clean-tagbody-shapes
    (:suite fragments-branches
     :claim "CLEAN-TAGBODY drops the tags that nothing jumps to, and the TAGBODY when it can"
     :tags (clean-tagbody clean-tagbody-body))
  (flet ((clean (&rest body)
           (clean-tagbody (cons 'tagbody (copy-tree body)))))
    (expect-equal '(tagbody a (go a)) (clean 'a '(go a)))
    (expect-equal '(tagbody a (go a)) (clean 'a 'b '(go a)))
    (expect-equal '(tagbody a (go a)) (clean 'a '(go b) 'b '(go a)))
    (expect-equal '(tagbody a (print 1) (go a)) (clean 'a '(print 1) '(go a)))
    (expect-equal '(print 1) (clean '(print 1)))
    (expect-equal nil (clean 'a))
    (expect-equal nil (clean))))

(deftest worsen-purity-order
    (:suite fragments-branches
     :claim "WORSEN-PURITY has the worse of two purities, whichever comes first"
     :tags (worsen-purity))
  (let ((from-worst '(t :context :mutable :args :fun nil)))
    (dolist (a from-worst)
      (dolist (b from-worst)
        (expect-equal (list a b (if (member b (member a from-worst)) a b))
                      (list a b (worsen-purity a b)))))))

(deftest delete-once
    (:suite fragments-branches
     :claim "DELETE1A takes the first of equal items out of a list"
     :tags (delete1a))
  (expect-equal '(2) (delete1a 1 (list 1 2)))
  (expect-equal '(1) (delete1a 2 (list 1 2)))
  (expect-equal '(1 2) (delete1a 2 (list 1 2 2)))
  (expect-equal nil (delete1a 1 (list 1)))
  ;; In the classic SERIES, this ends for no longer list.
  (if (classic-p)
      (expect-equal nil (delete1a 3 (list 1)))
      (dolist (list '(() (1) (1 2) (1 2 3)))
        (expect-equal list (delete1a 4 (copy-list list))))))

(deftest merge-without-variables
    (:suite fragments-branches
     :claim "MERGE-FRAGS joins fragments that have neither variables nor prologues"
     :tags (merge-frags))
  (let* ((out (port 'a)) (in (port 'b))
         (from (fragment '() (list out) '((setq a 1))))
         (to (fragment (list in) '() '((print b)))))
    (+dflow out in)
    (merge-frags from to)
    (expect-equal '(((setq a 1) (print b)) nil nil) (list (body to) (aux to) (prolog to)))))
