;;;; .github/ci/run-style.lisp

;;;; Check the layout and the docstrings.  See tests/tools/style.lisp.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(load (merge-pathnames "tests/tools/style.lisp" (uiop:getcwd)))
