;;;; kernel/tests/package.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The packages of the kernel's tests.  The same tests run on the kernel and
;;;; on the classic SERIES, so the packages take their names from whichever of
;;;; the two is loaded.  With both in one image, they test the kernel.

(defpackage #:series-kernel/test-support
  (:documentation "How the kernel's tests run a form.")
  (:use #:common-lisp)
  (:import-from #:cl-falsify #:expect-equal)
  (:export #:*tested-package* #:tested-symbol #:use-series-syntax
           #:test-file #:*observer*
           #:both-ways #:both-ways-after #:optimized #:unoptimized
           #:error-number #:error-number-when-optimized
           #:with-warning-number #:with-violation-number #:with-implicit-mapping
           #:*situations* #:in-situation #:does-not-apply #:known-fault #:delete-test-file))

(defpackage #:series-kernel/tests
  (:documentation "The tests of the kernel.")
  (:use #:common-lisp #:series-kernel/test-support)
  (:import-from #:cl-falsify #:defsuite #:deftest #:expect #:expect-equal #:expect-values #:skip-trial)
  (:export #:kernel))

(defpackage #:series-kernel/internal-tests
  (:documentation "The tests of the kernel's internal functions.")
  (:use #:common-lisp #:series-kernel/test-support)
  (:import-from #:cl-falsify #:defsuite #:deftest #:expect-values)
  (:import-from #:series-kernel/tests #:kernel))

(in-package #:series-kernel/test-support)

(defparameter *tested-package*
  (or (find-package '#:series-kernel)
      (find-package '#:series)
      (error "Load cl-power-series/kernel, or the classic SERIES, before these tests."))
  "The package under test: that of the kernel, or of the classic SERIES.")

(defun tested-symbol (name)
  "The symbol of the package under test whose name is that of the symbol NAME, or NIL."
  (values (find-symbol (symbol-name name) *tested-package*)))

(defun take-names (package names)
  "Import into PACKAGE the symbols of the package under test that NAMES name."
  (dolist (name names)
    (let ((symbol (tested-symbol name)))
      (when symbol
        (import (list symbol) package)))))

(let ((switches '(#:*series-implicit-map* #:*optimize-series-expressions* #:*testing-errors*
                  #:*last-series-loop* #:*last-series-error* #:*suppress-series-warnings*
                  #:iterative-copy-tree))
      (internals '(#:end #:make-frag #:nsubst-inline #:active-terminator-p #:vars-of
                   #:make-general-setq #:clean-code1 #:make-test)))
  (take-names '#:series-kernel/test-support switches)
  (dolist (package '(#:series-kernel/tests #:series-kernel/internal-tests))
    (funcall (tested-symbol '#:install) :pkg package :macro nil)
    ;; Clasp has no COMPILER-LET, and SERIES takes it from the other Lisps.
    (take-names package '(#:compiler-let #:defconst-once)))
  (take-names '#:series-kernel/internal-tests internals))

(defparameter *series-readtable*
  (let ((table (copy-readtable nil)))
    (set-dispatch-macro-character #\# #\Z (tested-symbol '#:series-reader) table)
    (set-dispatch-macro-character #\# #\M (tested-symbol '#:abbreviated-map-fn-reader) table)
    table)
  "The standard syntax with #Z and #M.")

(defmacro use-series-syntax ()
  "Read the rest of the file with #Z and #M.  LOAD and COMPILE-FILE undo it at the end."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf *readtable* *series-readtable*)))
