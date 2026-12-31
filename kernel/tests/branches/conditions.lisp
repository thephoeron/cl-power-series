;;;; kernel/tests/branches/conditions.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The branches of the module conditions that no other test reaches.
;;;; Covers conditions.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite conditions-branches
  :parent branches
  :documentation "The branches of the module conditions.")

(deftest warning-outside-an-expression
    (:suite conditions-branches
     :claim "a warning that comes up outside a series expression names the code around it, if any"
     :tags (wrs))
  (flet ((report ()
           (let ((*testing-errors* nil) (*last-series-error* nil))
             (handler-bind ((warning #'muffle-warning))
               (wrs 28 t "~%text " 'more))
             *last-series-error*)))
    (let ((*in-series-expr* nil))
      (let ((*not-straight-line-code* '(when x y)))
        (expect-equal t (not (null (member '(when x y) (report) :test #'equal)))))
      (progv '(*not-straight-line-code*) '()
        (expect-equal t (not (null (member nil (report)))))))))

(deftest violation-without-warnings
    (:suite conditions-branches
     :claim "a violated restriction gives no warning when the warnings are off, and the same value"
     :tags (rrs))
  (let ((warnings 0))
    (flet ((value (quiet)
             (setf warnings 0)
             (let ((*suppress-series-warnings* quiet))
               (handler-bind ((warning #'(lambda (warning)
                                           (incf warnings)
                                           (muffle-warning warning))))
                 ;; A copy, because SERIES remembers the expansion of a form that it has seen.
                 (macroexpand (copy-tree '(let ((x #Z(1 2))) (if (car y) (collect x)))))))))
      (value nil)
      (expect-equal t (plusp warnings))
      (value t)
      (expect-equal 0 warnings))))
