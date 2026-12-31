;;;; tests/tools/classic.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Runs the kernel's tests on the classic SERIES, from its release in
;;;; Quicklisp.  A ported test that fails there is a mistake in the port.
;;;; With Quicklisp loaded, from the root of the repository:
;;;;   sbcl --non-interactive --load tests/tools/classic.lisp
;;;; It prints CLASSIC-TESTS-PASSED when all pass, and exits with 1 otherwise.
;;;;
;;;; The tests are loaded from source.  Compiled by ASDF, they would take the
;;;; place of the files that were compiled for the kernel.

(handler-bind ((warning #'muffle-warning))
  (funcall (find-symbol "QUICKLOAD" '#:ql) '("series" "cl-falsify") :silent t))

(when (find-package '#:series-kernel)
  (error "The kernel is loaded, so the tests would run on it and not on the classic."))

(pushnew (merge-pathnames "../../" (make-pathname :name nil :type nil :defaults *load-truename*))
         asdf:*central-registry* :test #'equal)

(let ((system (asdf:find-system "cl-power-series/kernel/tests")))
  (handler-bind ((warning #'muffle-warning))
    (labels ((load-files (component)
               (cond ((typep component 'asdf:parent-component)
                      (mapc #'load-files (asdf:component-children component)))
                     ((typep component 'asdf:cl-source-file)
                      (load (asdf:component-pathname component))))))
      (load-files system)))
  (format t "~&Testing ~a.~%" (symbol-value (find-symbol "*TESTED-PACKAGE*" '#:series-kernel/test-support)))
  (handler-case (funcall (find-symbol "TEST-SYSTEM" '#:cl-falsify) "SERIES-KERNEL/TESTS:KERNEL")
    (error (condition)
      (format t "~&~a~%" condition)
      (uiop:quit 1)))
  (format t "~&CLASSIC-TESTS-PASSED~%")
  (uiop:quit 0))
