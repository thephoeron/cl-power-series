;;;; kernel/tests/branches/installation.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The branches of the module installation that no other test reaches.
;;;; Covers installation.

(in-package #:series-kernel/internal-tests)

(use-series-syntax)

(defsuite installation-branches
  :parent branches
  :documentation "The branches of the module installation.")

(defun after-install (prepare &rest options)
  "What INSTALL does to a new package that the function PREPARE has made ready: how UNTIL,
COLLECT and LET are found there, or CONFLICT if there's a name conflict.  OPTIONS are INSTALL's."
  (let ((package (make-package (symbol-name (gensym "INSTALL-TEST-")) :use '(#:common-lisp)))
        (*readtable* (copy-readtable nil))
        (*series-implicit-map* nil))
    (unwind-protect
         (handler-case
             (progn
               (funcall prepare package)
               (apply #'install :pkg package options)
               (mapcar #'(lambda (name)
                           (multiple-value-bind (symbol status) (find-symbol name package)
                             (list status (eq (symbol-package symbol) *tested-package*))))
                       '("UNTIL" "COLLECT" "LET")))
           (package-error () 'conflict))
      (delete-package package))))

(deftest install-over-loop-words
    (:suite installation-branches
     :claim "INSTALL takes the place of an UNTIL or COLLECT that LOOP put there, and of no other"
     :tags (install))
  (let ((installed '((:inherited t) (:inherited t) (:internal t))))
    (expect-equal installed (after-install #'identity))
    (expect-equal installed
                  (after-install #'(lambda (package)
                                     (intern "UNTIL" package)
                                     (intern "COLLECT" package)))))
  (dolist (name '("UNTIL" "COLLECT"))
    (dolist (use (list #'(lambda (symbol) (setf (symbol-value symbol) 1))
                       #'(lambda (symbol) (setf (symbol-function symbol) #'car))
                       #'(lambda (symbol) (setf (get symbol 'some-property) 1))))
      (expect-equal (list name 'conflict)
                    (list name
                          (after-install #'(lambda (package)
                                             (funcall use (intern name package)))
                                         :macro nil))))))

(deftest install-options
    (:suite installation-branches
     :claim "INSTALL takes the name of a package, can leave the macros of COMMON-LISP alone, and undoes itself"
     :tags (install))
  (expect-equal '((:inherited t) (:inherited t) (:inherited nil))
                (after-install #'identity :shadow nil))
  (let* ((package (make-package (symbol-name (gensym "INSTALL-TEST-")) :use '(#:common-lisp)))
         (*readtable* (copy-readtable nil))
         (*series-implicit-map* nil))
    (unwind-protect
         (progn
           (install :pkg (package-name package))
           (expect-equal t (not (null (member *tested-package* (package-use-list package)))))
           (install :pkg package :remove t)
           (expect-equal nil (member *tested-package* (package-use-list package)))
           (expect-equal (find-symbol "LET" '#:common-lisp) (find-symbol "LET" package))
           (expect-equal t (install :pkg package :remove t)))
      (delete-package package))))

(deftest install-in-its-own-package
    (:suite installation-branches
     :claim "INSTALL in the kernel's own package only sets the syntax"
     :tags (install))
  (let ((*readtable* (copy-readtable nil)) (*series-implicit-map* nil))
    (expect-equal t (install :pkg *tested-package*))
    (expect-equal t (not (null (get-dispatch-macro-character #\# #\Z))))))
