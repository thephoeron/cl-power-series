;;;; .github/ci/run-classic.lisp

;;;; Run the same tests on the classic SERIES.  See tests/tools/classic.lisp.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(handler-case
    (load (merge-pathnames "tests/tools/classic.lisp" (uiop:getcwd)))
  (serious-condition (condition)
    (format t "~&Test run failed: ~s: ~a~%" (type-of condition) condition)
    (finish-output)
    (uiop:quit 1)))
