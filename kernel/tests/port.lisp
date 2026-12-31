;;;; kernel/tests/port.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Is the port faithful?  These tests read the original s-test.lisp from
;;;; SERIES's release, and compare each form and its values with those of the
;;;; port.  original-tests.sexp says which test is the port of which.

(in-package #:series-kernel/tests)

(defsuite port
  :parent kernel
  :documentation "The port of the original tests, compared with the original.")

(defparameter *port-files*
  '("scanners" "transducers" "collectors" "special-forms" "combinations" "internals" "generators"
    "control-paths" "errors" "warnings" "restrictions" "bug-reports" "implicit-mapping")
  "The files with ported tests.")

(defparameter *runners*
  '((ton both-ways) (to optimized) (tn unoptimized) (td both-ways-after)
    (te error-number) (teo error-number-when-optimized) (tw with-warning-number)
    (tr with-violation-number) (tm with-implicit-mapping))
  "The original's macros, and the functions that stand for them here.")

(defun port-file (name)
  "The path of the file NAME among these tests."
  (asdf:system-relative-pathname "cl-power-series" (concatenate 'string "kernel/tests/" name)))

(defun original-file ()
  "The path of the original tests, or NIL when SERIES's release isn't there."
  (let ((system (asdf:find-system "series" nil)))
    (when system
      (probe-file (asdf:system-relative-pathname system "s-test.lisp")))))

(defun text-of (file)
  "The text of FILE, with any kind of line end as a newline."
  (with-open-file (in file :external-format #+clisp charset:utf-8 #-clisp :utf-8)
    (with-output-to-string (out)
      (do ((line (read-line in nil) (read-line in nil)))
          ((null line))
        (write-line (string-right-trim '(#\Return) line) out)))))

(defun with-tested-package-named (text)
  "TEXT with the package under test in place of the prefix series."
  (with-output-to-string (out)
    (let ((name (string-downcase (package-name *tested-package*)))
          (start 0))
      (do ((at (search "series:" text) (search "series:" text :start2 start)))
          ((null at) (write-string text out :start start))
        (write-string text out :start start :end at)
        (write-string name out)
        (setf start (+ at (length "series")))))))

(defun forms-of (text package)
  "The forms in TEXT, read in PACKAGE with the syntax of SERIES."
  (let ((*package* (find-package package))
        (*readtable* series-kernel/test-support::*series-readtable*)
        (*read-eval* nil))
    (with-input-from-string (in text)
      (let ((forms '()))
        (do ((form (read in nil in) (read in nil in)))
            ((eq form in) (nreverse forms))
          (push form forms))))))

(defun ported-form (form)
  "FORM, a call of one of the original's macros, as a call of a function here."
  (cons (second (assoc (first form) *runners* :test #'string=))
        (mapcar (lambda (part)
                  (list 'quote
                        (if (and (consp part) (assoc (first part) *runners* :test #'string=))
                            (ported-form part)
                            part)))
                (rest form))))

(defun original-tests (package)
  "A table from the number of each original test, read in PACKAGE, to what its port has to be."
  (let ((table (make-hash-table))
        (definers '("DEFOK" "DEFCMUKERNEL" "DEFCMUMISMATCH" "EDEFTEST")))
    (dolist (form (forms-of (with-tested-package-named (text-of (original-file))) package) table)
      (when (and (consp form) (symbolp (first form)) (member (first form) definers :test #'string=)
                 (integerp (second form)))
        (setf (gethash (second form) table)
              (list (if (string= (first form) "EDEFTEST")
                        (cons 'list (cdddr form))
                        (list 'quote (cdddr form)))
                    (ported-form (third form))))))))

(defun ported-tests ()
  "A table from the name of each ported test, a string, to its package, its values and its form."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (name *port-files* table)
      (let ((package (if (string= name "internals")
                         '#:series-kernel/internal-tests
                         '#:series-kernel/tests)))
        (dolist (form (forms-of (text-of (port-file (concatenate 'string name ".lisp"))) package))
          (when (and (consp form) (eq (first form) 'deftest))
            (setf (gethash (symbol-name (second form)) table)
                  (cons package (rest (fourth form))))))))))

(defun recorded-tests ()
  "The record: lists of a number, the name of the port and perhaps the reason for a difference."
  (first (forms-of (text-of (port-file "original-tests.sexp")) '#:series-kernel/tests)))

(defun same-form-p (one other)
  "True when ONE and OTHER read the same.  The case of letters in strings counts."
  (cond ((and (consp one) (consp other))
         (and (same-form-p (car one) (car other))
              (same-form-p (cdr one) (cdr other))))
        ((and (stringp one) (stringp other)) (string= one other))
        ((and (vectorp one) (vectorp other))
         (and (= (length one) (length other)) (every #'same-form-p one other)))
        ((symbolp one) (eq one other))
        (t (equalp one other))))

(deftest every-original-has-one-port
    (:suite port
     :claim "each original test has exactly one port, and each ported test one original")
  (let ((record (recorded-tests))
        (ported '()))
    (maphash (lambda (name test) (declare (ignore test)) (push name ported)) (ported-tests))
    (expect-equal 567 (length record))
    (expect-equal 567 (length (remove-duplicates record :key #'first)))
    (expect-equal '() (set-exclusive-or (mapcar (lambda (entry) (symbol-name (second entry))) record)
                                        ported :test #'string=))
    (when (original-file)
      (let ((numbers '()))
        (maphash (lambda (number test) (declare (ignore test)) (push number numbers))
                 (original-tests '#:series-kernel/tests))
        (expect-equal '() (set-exclusive-or (mapcar #'first record) numbers))))))

(deftest ports-equal-originals
    (:suite port
     :claim "a port has the form and the values of its original, or the record gives a reason")
  (unless (original-file)
    (skip-trial "SERIES's release isn't there to compare with."))
  (let ((ports (ported-tests))
        (originals (mapcar (lambda (package) (cons package (original-tests package)))
                           '(#:series-kernel/tests #:series-kernel/internal-tests)))
        (wrong '()))
    (dolist (entry (recorded-tests))
      (destructuring-bind (number name &optional reason) entry
        (destructuring-bind (package values form) (gethash (symbol-name name) ports)
          (let ((original (gethash number (cdr (assoc package originals :test #'string=)))))
            (unless (eq (null reason)
                        (same-form-p (list values form) original))
              (push number wrong))))))
    (expect-equal '() wrong)))
