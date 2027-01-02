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

(defun part-list (node)
  "The parts of NODE, as MAP-NODE goes through them."
  (let ((parts '()))
    (map-node #'(lambda (part) (push part parts)) node)
    (nreverse parts)))

(deftest walks-over-a-graph
    (:suite fragments-branches
     :claim "the walks over a fragment go through its parts and its ports, and through no other fragment"
     :tags (map-node nmap-node nsubst-in-node nsublis-in-node node-contains-p))
  (when (classic-p) (skip-trial)) ; that one goes through lists
  (let* ((in (port 'b :series-var-p t :off-line-spot 'x :off-line-exit 'e))
         (out (port 'a))
         (from (fragment '() (list out) '((setq a 1))))
         (to (fragment (list in) '() '((print b)) :code 'f :aux '(((c t))) :epilog '(g)
                                                  :wrappers '((#'h :loop)) :alterable '((i j))
                                                  :prolog '(((setq c 2))))))
    (+dflow out in)
    (nmap-node #'copy-tree to) ; the walks below alter it
    (expect-equal '(f b t x e (((c t))) ((i j)) (((setq c 2))) ((print b)) (g) ((#'h :loop)))
                  (part-list to))
    (expect-equal '(t t t nil) (list (node-contains-p 'x to) (node-contains-p 'c to)
                                     (node-contains-p 'x in) (node-contains-p 'a to)))
    (expect-equal t (eq to (nsubst-in-node 'z 'b to)))
    (expect-equal '(z ((print z)) a ((setq a 1)))
                  (list (var in) (body to) (var out) (body from)))
    (nsublis-in-node '((z . y) (x . w) (e . u) (g . v)) to)
    (expect-equal '(y w u ((print y)) (v))
                  (list (var in) (off-line-spot in) (off-line-exit in) (body to) (epilog to)))))

(deftest copies-of-a-fragment
    (:suite fragments-branches
     :claim "a copy of a fragment shares no variable, port or link with it"
     :tags (copy-node copy-fragment frag->list list->frag1))
  (when (classic-p) (skip-trial)) ; that one copies lists
  (let* ((a (make-symbol "A-1")) (b (make-symbol "B-2")) (x (make-symbol "X"))
         (out (port a :series-var-p t))
         (in (port b :series-var-p t :off-line-spot x))
         (source (port 'c :series-var-p t))
         (original (fragment (list in) (list out) `(,x (setq ,a (1+ ,b)))
                             :code '(some code) :must-run t :impure :fun)))
    (fragment '() (list source) '())
    (+dflow source in)
    (dolist (copy (list (copy-fragment original) (list->frag1 (frag->list original))))
      (let* ((new-in (first (args copy))) (new-out (first (rets copy)))
             (new-a (var new-out)) (new-b (var new-in)) (new-x (off-line-spot new-in)))
        (expect-equal '("A-" "B-" "X-")
                      (mapcar #'(lambda (symbol)
                                  (string-right-trim "0123456789" (symbol-name symbol)))
                              (list new-a new-b new-x)))
        (expect-equal nil (intersection (list a b x) (list new-a new-b new-x)))
        (expect-equal `(,new-x (setq ,new-a (1+ ,new-b))) (body copy))
        (expect-equal (list t t nil nil :fun)
                      (list (eq copy (fr new-in)) (eq copy (fr new-out)) (prv new-in) (nxts new-out)
                            (impure copy)))))
    (expect-equal '(some code) (code (copy-fragment original)))
    (expect-equal t (must-run (copy-fragment original)))
    (expect-equal (list source `(,x (setq ,a (1+ ,b)))) (list (prv in) (body original)))))
