;;;; .github/ci/run-measures.lisp

;;;; Check what the tests of the kernel reach.  See tests/tools/measures.lisp.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(load (merge-pathnames "tests/tools/measures.lisp" (uiop:getcwd)))
