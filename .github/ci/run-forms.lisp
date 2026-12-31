;;;; .github/ci/run-forms.lisp

;;;; Check that every form of the original is in the kernel.  See tests/tools/forms.lisp.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(load (merge-pathnames "tests/tools/forms.lisp" (uiop:getcwd)))
