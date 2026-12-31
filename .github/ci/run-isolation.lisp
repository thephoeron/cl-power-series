;;;; .github/ci/run-isolation.lisp

;;;; Check that each file of the kernel states what it needs.  See tests/tools/isolation.lisp.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(load (merge-pathnames "tests/tools/isolation.lisp" (uiop:getcwd)))
