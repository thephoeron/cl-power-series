;;;; .github/ci/run-comparison.lisp

;;;; Compare the kernel with the classic SERIES.  See tests/tools/compare.lisp.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(load (merge-pathnames "tests/tools/compare.lisp" (uiop:getcwd)))
