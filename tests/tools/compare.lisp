;;;; tests/tools/compare.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Compares the kernel with the classic SERIES, from its release in
;;;; Quicklisp, each in an SBCL image of its own.  With Quicklisp loaded:
;;;;   sbcl --non-interactive --load tests/tools/compare.lisp
;;;;
;;;; 1. Every test runs in both.  For each run with optimization, the value,
;;;;    the loop that SERIES made and the last thing that it reported have to be
;;;;    the same, once generated names are numbered in order.  Printed forms are
;;;;    among the values.  The names of the package under test count as equal.
;;;;    kernel/changes.sexp lists the forms that differ since a fault of the
;;;;    original is fixed.  Each of them has to differ, and in what the list says.
;;;; 2. Times and allocation are measured in both, in turns, and the ratios of
;;;;    the least times are printed beside the limits of the speed gate.  The
;;;;    least, because a whole image can be 40% slower than the next one with
;;;;    the same code, on a machine that has other work.
;;;;
;;;; It prints COMPARISON-PASSED and exits with 0 when the first part finds the
;;;; listed differences and no other, and with 1 otherwise.  The second part never decides, because
;;;; other work on the machine changes times.  ROUNDS=0 in the environment
;;;; leaves it out.

(defpackage #:cl-power-series/compare
  (:documentation "The comparison of the kernel with the classic SERIES.")
  (:use #:common-lisp))

(in-package #:cl-power-series/compare)

(defparameter *root*
  (truename (merge-pathnames "../../" (make-pathname :name nil :type nil
                                                     :defaults *load-truename*)))
  "The root of the repository.")

(defparameter *this-file* *load-truename*
  "This file, which the other images load too.")

;;; ------------------------------------------------------------------
;;; In an image with one of the two

(defun quickload (&rest systems)
  "Load SYSTEMS through Quicklisp, quietly."
  (handler-bind ((warning #'muffle-warning))
    (funcall (find-symbol "QUICKLOAD" '#:ql) systems :silent t)))

(defun load-side (side)
  "Load the kernel, or the classic SERIES, as SIDE says, and the tests from source."
  (pushnew *root* asdf:*central-registry* :test #'equal)
  (if (string= side "kernel")
      (quickload "cl-power-series/kernel" "cl-falsify")
      (quickload "series" "cl-falsify"))
  (handler-bind ((warning #'muffle-warning))
    (labels ((load-files (component)
               (cond ((typep component 'asdf:parent-component)
                      (mapc #'load-files (asdf:component-children component)))
                     ((typep component 'asdf:cl-source-file)
                      (load (asdf:component-pathname component))))))
      (load-files (asdf:find-system "cl-power-series/kernel/tests")))))

(defun support (name)
  "The symbol NAME of the package that runs the tests' forms."
  (find-symbol name '#:series-kernel/test-support))

(defun normalized (tree)
  "TREE with generated names numbered in order, and the names of the package under
test in a package that both sides have."
  (let ((numbers (make-hash-table :test #'eq))
        (tested (symbol-value (support "*TESTED-PACKAGE*")))
        (common (or (find-package '#:under-test) (make-package '#:under-test :use '()))))
    (labels ((name (symbol)
               (cond ((null (symbol-package symbol))
                      (or (gethash symbol numbers)
                          (setf (gethash symbol numbers)
                                (make-symbol (format nil "~a~d"
                                                     (string-right-trim "0123456789" (symbol-name symbol))
                                                     (hash-table-count numbers))))))
                     ((eq (symbol-package symbol) tested)
                      (intern (symbol-name symbol) common))
                     (t symbol)))
             (walk (tree)
               (cond ((consp tree)
                      (let* ((first (list (walk (car tree)))) (last first))
                        (loop for rest = (cdr tree) then (cdr rest)
                              while (consp rest)
                              do (setf (cdr last) (list (walk (car rest)))
                                       last (cdr last))
                              finally (setf (cdr last) (walk rest)))
                        first))
                     ((and (symbolp tree) tree) (name tree))
                     ((simple-vector-p tree) (map 'vector #'walk tree))
                     (t tree))))
      (walk tree))))

(defun printed (tree)
  "TREE, normalized, as one line."
  (with-standard-io-syntax
    (let ((*print-readably* nil) (*package* (find-package '#:keyword)))
      (substitute #\Space #\Newline (prin1-to-string (normalized tree))))))

(defun write-trace (file)
  "Run every test, and write to FILE what SERIES made of each form."
  (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
    (let ((name nil))
      (setf (symbol-value (support "*OBSERVER*"))
            (lambda (form values loop)
              (declare (ignore form))
              (format out "~a~c~a~c~a~c~a~%" name #\Tab (printed values) #\Tab (printed loop) #\Tab
                      (printed (symbol-value (support "*LAST-SERIES-ERROR*"))))))
      (dolist (test (funcall (find-symbol "LIST-TESTS" '#:cl-falsify)))
        (setf name (funcall (find-symbol "TEST-NAME" '#:cl-falsify) test))
        (let ((report (funcall (find-symbol "RUN" '#:cl-falsify) name :print nil :seed 1 :replay nil)))
          (format out "~a~c~a~%" name #\Tab
                  (cond ((not (funcall (find-symbol "REPORT-PASSED-P" '#:cl-falsify) report)) "failed")
                        ((plusp (getf (funcall (find-symbol "REPORT-COUNTS" '#:cl-falsify) report)
                                      :skipped 0))
                         "skipped")
                        (t "passed"))))))))

(defparameter *measured*
  '(("fused: sum of chosen squares" 20
     "(lambda () (let ((x (scan-range :upto 20000000)))
        (declare (type (series fixnum) x))
        (collect-sum (choose-if #'evenp (#M(lambda (n) (logand (* n n) 1023)) x)) 'fixnum)))")
    ("fused: list and sum in one loop" 20
     "(lambda () (let ((x (subseries (scan-range) 0 300000)))
        (list (length (collect x)) (collect-sum x))))")
    ("fused: vector of floats altered" 20
     "(let ((v (make-array 4000000 :element-type 'double-float :initial-element 1d0)))
        (lambda () (let ((x (scan '(simple-array double-float (*)) v))) (alter x (#M1+ x)))))")
    ("fused: hash table of 100000 keys" 10
     "(lambda () (hash-table-count (collect-hash (scan-range :below 100000) (scan-range))))")
    ("unfused: 100000 elements in order" 10
     "(let ((*optimize-series-expressions* nil))
        (eval '(lambda () (collect-sum (choose-if #'evenp (scan-range :below 100000))))))")
    ("unfused: catenated and cut" 10
     "(let ((*optimize-series-expressions* nil))
        (eval '(lambda () (collect-length (subseries (catenate (scan-range :below 50000) (scan-range)) 10 90000)))))"))
  "What is timed: its name, how often in a round, and the text of a function that does it.")

(defun least (numbers)
  "The least of NUMBERS."
  (reduce #'min numbers))

(defun measured (function times)
  "The least time in milliseconds of TIMES calls of FUNCTION, and the bytes that one allocates."
  (sb-ext:gc :full t)
  (funcall function)
  (let ((bytes (sb-ext:get-bytes-consed)))
    (funcall function)
    (setf bytes (- (sb-ext:get-bytes-consed) bytes))
    (list (least (loop repeat times
                       collect (let ((start (get-internal-real-time)))
                                 (funcall function)
                                 (/ (- (get-internal-real-time) start)
                                    (/ internal-time-units-per-second 1000)))))
          bytes)))

(defun read-in-tests (text)
  "The form that TEXT holds, read as the tests are."
  (let ((*package* (find-package '#:series-kernel/internal-tests))
        (*readtable* (symbol-value (support "*SERIES-READTABLE*"))))
    (dolist (name '("*OPTIMIZE-SERIES-EXPRESSIONS*" "ITERATIVE-COPY-TREE"))
      (import (support name) *package*))
    (read-from-string text)))

(defun observed-forms ()
  "The forms that the tests of the function library run."
  (let ((forms '()))
    (setf (symbol-value (support "*OBSERVER*"))
          (lambda (form values loop) (declare (ignore values loop)) (push form forms)))
    (dolist (suite '("SCANNERS" "TRANSDUCERS" "COLLECTORS"))
      (funcall (find-symbol "RUN" '#:cl-falsify) (find-symbol suite '#:series-kernel/tests)
               :print nil :seed 1))
    (setf (symbol-value (support "*OBSERVER*")) nil)
    (nreverse forms)))

(defun write-measures (file)
  "Write to FILE the time and the allocation of each measured function, and of the
macro expansion and the compilation of the forms in the tests of the function library."
  (let ((copy (support "ITERATIVE-COPY-TREE"))
        (forms (observed-forms))
        (*error-output* (make-broadcast-stream))
        (results '()))
    (flet ((measure (name times function)
             (push (cons name (measured function times)) results)))
      (dolist (entry *measured*)
        (destructuring-bind (name times text) entry
          (let ((function (let ((form (read-in-tests text)))
                            (funcall (compile nil `(lambda () ,form))))))
            (measure name times (if (functionp function) function (compile nil function))))))
      (measure (format nil "macro expansion of ~d forms" (length forms)) 7
               (lambda () (dolist (form forms) (macroexpand (funcall copy form)))))
      (measure (format nil "compilation of ~d functions" (length forms)) 3
               (lambda ()
                 (with-compilation-unit (:override t)
                   (dolist (form forms)
                     (compile nil `(lambda () ,(funcall copy form))))))))
    (with-open-file (out file :direction :output :if-exists :supersede)
      (with-standard-io-syntax
        (prin1 (mapcar (lambda (result)
                         (list (first result) (float (second result) 1d0) (third result)))
                       (nreverse results))
               out)))))

;;; ------------------------------------------------------------------
;;; In the image that compares

(defun file-lines (file)
  "The lines of FILE."
  (with-open-file (in file :external-format :utf-8)
    (loop for line = (read-line in nil) while line collect line)))

(defun output-file (file)
  "The file for what an image prints whose results go to FILE."
  (merge-pathnames (make-pathname :type "log") file))

(defun side-program (side job file)
  "Start an image that loads SIDE and does JOB, with FILE for its results."
  (uiop:launch-program
   (list sb-ext:*runtime-pathname* "--dynamic-space-size" "2GB" "--non-interactive" "--no-userinit"
         "--load" (namestring (merge-pathnames "setup.lisp" (symbol-value (find-symbol "*QUICKLISP-HOME*" '#:ql))))
         "--eval" (format nil "(progn (sb-posix:setenv \"COMPARE_SIDE\" ~s 1) ~
                                  (sb-posix:setenv \"COMPARE_JOB\" ~s 1) ~
                                  (sb-posix:setenv \"COMPARE_FILE\" ~s 1))"
                          side job (namestring file))
         "--load" (namestring *this-file*))
   :output (output-file file) :error-output :output))

(defun finish (program side file)
  "Wait for PROGRAM, the image with SIDE whose results go to FILE. When it failed, print the end of
its output, and stop."
  (let ((code (uiop:wait-process program))
        (output (output-file file)))
    (unless (eql code 0)
      (format t "~&The end of ~a:~%~{  ~a~%~}" (namestring output) (last (file-lines output) 40))
      (finish-output)
      (error "The image with the ~a ended with ~d." side code))
    (delete-file output)))

(defun result-file (side job)
  "A file for the results of JOB in the image with SIDE."
  (merge-pathnames (format nil "series-~a-~a-~36r.txt" side job (random (expt 36 6) (make-random-state t)))
                   (uiop:temporary-directory)))

(defun fields (line)
  "The parts of a LINE of a trace."
  (uiop:split-string line :separator '(#\Tab)))

(defun by-test (lines)
  "The LINES of a trace as lists of the name of a test and a list of what each of its forms gave."
  (let ((tests '()))
    (dolist (line lines (nreverse tests))
      (let* ((fields (fields line)) (name (first fields)))
        (unless (and tests (string= name (first (first tests))))
          (push (list name) tests))
        ;; The line that says whether the test passed has two fields.
        (when (= (length fields) 4)
          (setf (rest (first tests)) (append (rest (first tests)) (list (rest fields)))))))))

(defun tests-that (did lines)
  "The names of the tests that, by the LINES of a trace, DID what this string says."
  (loop for line in lines
        for (name result . rest) = (fields line)
        when (and (null rest) (string= did result))
          collect name))

(defun differences (classic kernel)
  "What differs between two lists that BY-TEST makes: lists of the test, the number of the
form and the kinds of difference, each with what the two sides gave."
  (loop for (name . forms) in classic
        for others = (rest (assoc name kernel :test #'string=))
        if (/= (length forms) (length others))
          collect (list (list (string-downcase name) :all :number) (length forms) (length others))
        else
          append (loop for one in forms for other in others for number from 1
                       for kinds = (loop for kind in '(:value :loop :report)
                                         for part in one for its in other
                                         unless (string= part its) collect kind)
                       when kinds
                         collect (list (list* (string-downcase name) number kinds) one other))))

(defun listed-differences ()
  "The differences that kernel/changes.sexp lists."
  (loop for (nil . plist) in (uiop:read-file-form (merge-pathnames "kernel/changes.sexp" *root*))
        append (getf plist :results)))

(defun check-differences (found)
  "Print each of the differences FOUND that isn't listed, and each listed one that isn't found.
Returns true when there's neither."
  (let* ((listed (listed-differences))
         (new (remove-if (lambda (entry) (member (first entry) listed :test #'equal)) found))
         (stale (remove-if (lambda (entry) (member entry found :key #'first :test #'equal)) listed)))
    (format t "~d of the forms differ, and ~d are listed for a fault that is fixed.~%"
            (length found) (length listed))
    (loop for (entry one other) in new
          for count from 1
          do (format t "NOT LISTED: ~(~s~)~%" entry)
             (when (or (<= count 3) (uiop:getenvp "VERBOSE"))
               (format t "  classic: ~a~%  kernel:  ~a~%" one other)))
    (format t "~{NO LONGER DIFFERS: ~(~s~)~%~}" stale)
    (and (null new) (null stale))))

(defun compare-traces ()
  "Compare what SERIES made of every form.  Returns true when only what is listed differs."
  (let* ((sides '("classic" "kernel"))
         (files (mapcar (lambda (side) (result-file side "trace")) sides))
         (programs (mapcar (lambda (side file) (side-program side "trace" file)) sides files)))
    (mapc #'finish programs sides files)
    (destructuring-bind (classic kernel) (mapcar #'file-lines files)
      (mapc #'delete-file files)
      (let* ((runs (count-if (lambda (line) (> (count #\Tab line) 1)) classic))
             (loops (count-if-not (lambda (line)
                                    (let ((parts (fields line)))
                                      (or (< (length parts) 4) (string= (third parts) "COMMON-LISP:NIL"))))
                                  classic))
             (failures (length (tests-that "failed" (append classic kernel))))
             ;; What the classic doesn't have is tested in the kernel alone.
             (new (set-difference (tests-that "skipped" classic) (tests-that "skipped" kernel)
                                  :test #'string=)))
        (format t "~&~d forms run in both, with ~d loops, in ~d tests, of which ~d failed on a side.~%"
                runs loops (- (length classic) runs) failures)
        (format t "~d of the tests are about what only the kernel has.~%" (length new))
        (and (check-differences
              (differences (remove-if (lambda (test) (member (first test) new :test #'string=))
                                      (by-test classic))
                           (by-test kernel)))
             (zerop failures) (plusp runs))))))

(defun compare-measures (rounds)
  "Measure both sides ROUNDS times in turns, and print the least times."
  (let ((results (list '() '()))
        (sides '("classic" "kernel")))
    (loop for round below rounds
          ;; Each side goes first in every other round.
          do (dolist (position (if (evenp round) '(0 1) '(1 0)))
               (let* ((side (nth position sides))
                      (file (result-file side "measure")))
                 (finish (side-program side "measure" file) side file)
                 (push (with-standard-io-syntax (uiop:read-file-form file)) (nth position results))
                 (delete-file file))))
    (format t "~&~%Least times of ~d rounds in turns; ratios are kernel to classic. The gate: time 1.05 for
fused loops, 1.25 unfused, 3 for expansion and 1.10 for compilation.~2%~36a~{~14@a~}~%"
            rounds "" '("classic, ms" "kernel, ms" "time" "allocation"))
    (loop for entry in (first (first results)) for position from 0
          do (destructuring-bind (classic kernel)
                 (loop for side in results
                       collect (list (least (mapcar (lambda (round) (second (nth position round))) side))
                                     (least (mapcar (lambda (round) (third (nth position round))) side))))
               (format t "~36a~14,2f~14,2f~14,2f~14@a~%" (first entry) (first classic) (first kernel)
                       (/ (first kernel) (max 1d-3 (first classic)))
                       (cond ((plusp (second classic))
                              (format nil "~,2f" (/ (second kernel) (float (second classic) 1d0))))
                             ((plusp (second kernel)) "new")
                             (t "none")))))))

(defun main ()
  "Compare, or do the part of this image."
  (let ((side (uiop:getenvp "COMPARE_SIDE")))
    (cond (side
           (load-side side)
           (let ((file (uiop:getenv "COMPARE_FILE")))
             (if (string= (uiop:getenv "COMPARE_JOB") "trace")
                 (write-trace file)
                 (write-measures file))))
          (t
           (let ((same (compare-traces))
                 (rounds (parse-integer (or (uiop:getenvp "ROUNDS") "6"))))
             (when (plusp rounds)
               (compare-measures rounds))
             (format t "~&COMPARISON-~:[FAILED~;PASSED~]~%" same)
             (finish-output)
             (uiop:quit (if same 0 1)))))))

(main)
