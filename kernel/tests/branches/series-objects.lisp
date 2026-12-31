;;;; kernel/tests/branches/series-objects.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The branches of the module series-objects that no other test reaches.
;;;; Covers series-objects.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite series-objects-branches
  :parent branches
  :documentation "The branches of the module series-objects.")

(deftest generator0-of-each-kind
    (:suite series-objects-branches
     :claim "GENERATOR0 takes a physical series and an image of one, and nothing else"
     :tags (generator0))
  (expect-equal '(1 2 end)
                (unoptimized '(let ((g (generator0 (scan (list 1 2)))))
                               (list (next-in g) (next-in g) (next-in g 'end)))))
  (expect-equal '(2 end)
                (unoptimized '(let ((g (generator0 (nth-value 1 (scan-alist (list (cons 1 2)))))))
                               (list (next-in g) (next-in g 'end)))))
  (expect-equal 60 (error-number '(generator0 5))))

(deftest alterable-images-lose-it
    (:suite series-objects-branches
     :claim "a series that comes from an alterable one of several outputs is a copy that can't be altered"
     :tags (promote-series))
  (expect-equal '(1) (both-ways '(collect (cotruncate (scan-alist (list (cons 1 2))) #Z(1 2)))))
  (expect-equal '((1) (4))
                (both-ways '(multiple-value-bind (keys values) (scan-alist (list (cons 1 2) (cons 3 4)))
                             (list (collect (split keys #Z(t nil)))
                                   (collect (nth-value 1 (split values #Z(t nil)))))))))
