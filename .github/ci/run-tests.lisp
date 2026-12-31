;;;; .github/ci/run-tests.lisp

;;;; Load the kernel and its tests from this checkout through Quicklisp, and run
;;;; them.  Print KERNEL-TESTS-PASSED and exit with 0 only when all pass, and
;;;; with 1 otherwise.  The workflow looks for the line as well as the exit
;;;; code, because on ECL an internal error can end the run with exit code 0.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(format t "~&IMPLEMENTATION: ~a ~a~%"
        (lisp-implementation-type) (lisp-implementation-version))

(push (uiop:getcwd) asdf:*central-registry*)

(handler-case
    (progn
      ;; The original tests, to compare the port with.  They aren't loaded.
      (funcall (find-symbol "ENSURE-INSTALLED" '#:ql-dist)
               (funcall (find-symbol "FIND-SYSTEM" '#:ql-dist) "series"))
      (ql:quickload "cl-power-series/kernel/tests")
      (asdf:test-system "cl-power-series/kernel/tests")
      (format t "~&KERNEL-TESTS-PASSED~%")
      (finish-output)
      (uiop:quit 0))
  (serious-condition (condition)
    (format t "~&Test run failed: ~s: ~a~%" (type-of condition) condition)
    (finish-output)
    (uiop:quit 1)))
