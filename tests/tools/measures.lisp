;;;; tests/tools/measures.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Checks the first four measures of BUILD-PLAN.md, "What makes the tests
;;;; comprehensive", and writes what it finds to kernel/tests/MEASURES.md:
;;;;   1. every exported name has a test, and so have #Z, #M and (SERIES type);
;;;;   2. every operator has a test, or a reason, for every situation;
;;;;   3. every numbered message has a test that causes it;
;;;;   4. every branch outcome of the kernel is reached, or kernel/tests/unreached.sexp says
;;;;      why it can't be.
;;;; It also checks that each fault that a test expects is in kernel/FAULTS.md, and that
;;;; each fault there has a test.  With Quicklisp loaded, from the root of the repository:
;;;;   sbcl --non-interactive --load tests/tools/measures.lisp
;;;; With CHECK=1 it writes nothing, and MEASURES.md has to be up to date.  It prints
;;;; MEASURES-PASSED when nothing is missing, and exits with 1 otherwise.  SBCL only,
;;;; since it's SBCL that records the branches.

(require :sb-cover)

(defpackage #:cl-power-series/tools/measures
  (:use #:cl)
  (:documentation "The measures of what the tests reach."))

(in-package #:cl-power-series/tools/measures)

(defparameter *root*
  (truename (merge-pathnames "../../" (make-pathname :name nil :type nil :defaults *load-truename*)))
  "The root of the repository.")

(defvar *problems* '()
  "What is missing, as lines of text, newest first.")

(defun problem (control &rest arguments)
  "Note a problem, as FORMAT makes it of CONTROL and ARGUMENTS."
  (push (apply #'format nil control arguments) *problems*))

(defun in-repository (name)
  "The file called NAME in the repository."
  (merge-pathnames name *root*))

(defun load-with-coverage ()
  "Compile and load the kernel so that it records its branches, and then the tests as usual."
  (pushnew *root* asdf:*central-registry* :test #'equal)
  (funcall (find-symbol "QUICKLOAD" '#:ql) "cl-falsify" :silent t)
  (asdf:initialize-output-translations
   `(:output-translations
     (,(namestring *root*)
      (,(namestring (merge-pathnames "cl-power-series-measures/" (uiop:temporary-directory)))
       :**/ :*.*.*))
     :inherit-configuration))
  (let ((silence (make-broadcast-stream)))
    (let ((*standard-output* silence)
          (*error-output* silence))
      (handler-bind ((warning #'muffle-warning))
        (proclaim '(optimize sb-cover:store-coverage-data))
        (asdf:load-system "cl-power-series/kernel" :force t)
        (proclaim '(optimize (sb-cover:store-coverage-data 0)))
        (asdf:load-system "cl-power-series/kernel/tests")))))

(load-with-coverage)

(defun source-files (component)
  "The source files in the ASDF component COMPONENT, in order."
  (cond ((typep component 'asdf:parent-component)
         (mapcan #'source-files (asdf:component-children component)))
        ((typep component 'asdf:cl-source-file) (list (asdf:component-pathname component)))))

(defun read-forms (file package)
  "The forms in FILE.  PACKAGE is current at first, and IN-PACKAGE forms change it."
  (with-open-file (in file :external-format :utf-8)
    (let ((*package* (find-package package))
          (*readtable* (copy-readtable (symbol-value (find-symbol "*SERIES-READTABLE*"
                                                                  '#:series-kernel/test-support)))))
      (loop for form = (read in nil in)
            until (eq form in)
            when (and (consp form) (eq (first form) 'in-package))
              do (setf *package* (find-package (second form)))
            collect form))))

(defun map-forms (function tree)
  "Call FUNCTION on each cons in TREE that can be a form."
  (loop for rest = tree then (cdr rest)
        while (consp rest)
        when (consp (car rest))
          do (map-forms function (car rest)))
  (when (consp tree)
    (funcall function tree)))

(defun named-p (form name)
  "True if FORM's operator is a symbol called NAME."
  (and (consp form) (symbolp (first form)) (string= (first form) name)))

;;; The tests

(defstruct (test-source (:conc-name test-))
  "A DEFTEST form: its NAME, its TAGS, its BODY and the FILE that it's in."
  name tags body file)

(defun tests-in (file)
  "The tests that FILE defines."
  (loop for form in (read-forms file '#:series-kernel/tests)
        when (named-p form '#:deftest)
          collect (destructuring-bind (name options &rest body) (rest form)
                    (make-test-source :name name :tags (getf options :tags) :body body
                                      :file (enough-namestring file (in-repository "kernel/tests/"))))))

(defparameter *tests*
  (mapcan #'tests-in (source-files (asdf:find-system "cl-power-series/kernel/tests")))
  "Every test of the kernel.")

;;; 1 and 2: the exported names, and their situations

(defparameter *kernel* (find-package '#:series-kernel)
  "The package of the kernel.")

(defun kernel-symbol (name)
  "The symbol of the kernel called NAME."
  (or (find-symbol (symbol-name name) *kernel*)
      (error "The kernel has no ~a." name)))

(defun exported-names ()
  "The symbols that the kernel exports, in alphabetical order."
  (let ((names '()))
    (do-external-symbols (name *kernel*)
      (push name names))
    (sort names #'string<)))

(defun situations ()
  "The names of the situations, in order."
  (mapcar #'first (symbol-value (find-symbol "*SITUATIONS*" '#:series-kernel/test-support))))

(defun situation-tests ()
  "The tests of the exported names."
  (remove-if-not (lambda (test) (uiop:string-prefix-p "situations/" (test-file test))) *tests*))

(defun situations-tested (test)
  "What TEST says of each situation: an alist from situation to :TESTED, :NOT-APPLICABLE or :FAULT."
  (let ((found '()))
    (map-forms (lambda (form)
                 (let ((kind (cond ((named-p form '#:in-situation) :tested)
                                   ((named-p form '#:does-not-apply) :not-applicable)
                                   ((named-p form '#:fixed-fault) :tested)
                                   ((named-p form '#:known-fault) :fault))))
                   (when kind
                     (push (cons (second form) kind) found))))
               (test-body test))
    (nreverse found)))

(defun situation-cell (situation found)
  "What the table says of SITUATION, given the alist FOUND."
  (let ((kinds (loop for (name . kind) in found
                     when (eq name situation)
                       collect kind)))
    (cond ((null kinds) nil)
          ((member :fault kinds) "fault")
          ((member :tested kinds) "yes")
          (t "n/a"))))

(defun name-rows ()
  "The rows of the table of names: how a name is written, its test, and a cell for each situation."
  (let ((tests (situation-tests)))
    (loop for (name . written) in (append (mapcar (lambda (name) (cons name (string-downcase name)))
                                                  (exported-names))
                                          `((,(kernel-symbol '#:series-reader) . "#Z")
                                            (,(kernel-symbol '#:abbreviated-map-fn-reader) . "#M")))
          for own = (remove-if-not (lambda (test) (member name (test-tags test) :test #'string=)) tests)
          for found = (mapcan #'situations-tested own)
          for operator = (find-if-not (lambda (test)
                                        (member (test-file test)
                                                '("situations/names.lisp" "situations/operators.lisp"
                                                  "situations/definer.lisp")
                                                :test #'string=))
                                      own)
          do (when (null own)
               (problem "no test for the name ~a" written))
          collect (list* written
                         (and own (string-downcase (test-name (or operator (first own)))))
                         (loop for situation in (situations)
                               for cell = (situation-cell situation found)
                               do (when (and operator (null cell))
                                    (problem "~a: nothing about the situation ~(~a~)" written situation))
                               collect (or cell "not an operator"))))))

;;; 3: the numbered messages

(defparameter *message-kinds* '((#:ers . "error") (#:rrs . "restriction") (#:wrs . "warning"))
  "The kernel's functions that give a numbered message, and what the message is.")

(defun message-text (arguments)
  "The first words of a message, from the ARGUMENTS after its number."
  (let ((words (uiop:split-string (uiop:frob-substrings (or (find-if #'stringp arguments) "")
                                                        '("~%" "~&") " ")
                                  :separator '(#\Space #\Newline #\Tab #\Return))))
    ;; A tilde alone ends a line of the source.
    (string-trim ".: " (format nil "~{~a~^ ~}" (remove "~" (remove "" words :test #'string=)
                                                        :test #'string=)))))

(defun messages ()
  "The numbered messages in the source of the kernel, as lists of number, kind and text, in order."
  (let ((found '()))
    (dolist (file (source-files (asdf:find-system "cl-power-series/kernel")))
      (dolist (form (read-forms file *kernel*))
        (map-forms (lambda (form)
                     (let ((kind (assoc-if (lambda (name) (named-p form name)) *message-kinds*)))
                       (when (and kind (integerp (second form)))
                         (pushnew (list (second form) (cdr kind) (message-text (cddr form)))
                                  found :key #'first))))
                   form)))
    (sort found #'< :key #'first)))

(defun numbers-expected (test)
  "The numbers of messages that TEST expects SERIES to give."
  (let ((numbers '()))
    (map-forms
     (lambda (form)
       (when (named-p form '#:fixed-fault)
         (let ((number (getf (nthcdr 5 form) :error)))
           (when number
             (pushnew number numbers))))
       (when (or (named-p form '#:expect-values) (named-p form '#:expect-equal))
         (destructuring-bind (expected &optional actual &rest more) (rest form)
           (declare (ignore more))
           (let ((reports nil))
             (map-forms (lambda (form)
                          (when (member (first form) '(#:error-number #:error-number-when-optimized
                                                       #:error-number-with-implicit-mapping
                                                       #:with-warning-number #:with-violation-number)
                                        :test (lambda (a b) (and (symbolp a) (string= a b))))
                            (setf reports t)))
                        (list actual))
             (when reports
               ;; The number is the last value, as in '(60) and '(value 28).
               (let ((last (if (and (consp expected) (eq (first expected) 'quote))
                               (let ((values (second expected)))
                                 (if (consp values) (first (last values)) values))
                               expected)))
                 (when (integerp last)
                   (pushnew last numbers))))))))
     (test-body test))
    numbers))

(defun message-rows ()
  "The rows of the table of messages: number, kind, text and the first test that causes it."
  (loop for (number kind text) in (messages)
        for test = (find-if (lambda (test) (member number (numbers-expected test))) *tests*)
        do (when (null test)
             (problem "no test causes message ~d, ~a" number text))
        collect (list number kind text (and test (string-downcase (test-name test))))))

;;; 4: the branches

(defun run-tests ()
  "Run the tests, and note a problem if they don't all pass."
  (handler-case (funcall (find-symbol "TEST-SYSTEM" '#:cl-falsify) "SERIES-KERNEL/TESTS:KERNEL")
    (error (condition)
      (problem "the tests don't pass: ~a" condition))))

(defun part-at (form path)
  "The part of FORM at PATH, a list of positions as SBCL counts them."
  (dolist (position path form)
    (setf form (if (sb-int:comma-p form)
                   (sb-int:comma-expr form)
                   (nth position form)))))

(defun definition-name (form)
  "What the top-level FORM defines."
  (let ((name (second form)))
    (if (consp name) (first name) name)))

(defun file-name (file)
  "The name of the kernel's FILE with its module's, such as library/scanners."
  (namestring (make-pathname :type nil :defaults (enough-namestring file (in-repository "kernel/")))))

(defun outcome-name (file path outcome forms)
  "OUTCOME of the test at PATH in FILE, as a list: the file, what it's in, the outcome and the test."
  (destructuring-bind (top . rest) (reverse path)
    (let* ((form (nth top forms))
           (container (member (first form) '(eval-when progn))))
      (list (file-name file)
            (string-downcase (definition-name (if container (nth (first rest) form) form)))
            outcome
            (let ((*package* *kernel*) (*print-case* :downcase) (*print-pretty* t)
                  (*print-right-margin* 10000) (*print-length* nil) (*print-level* nil))
              (substitute #\Space #\Newline (prin1-to-string (part-at form rest))))))))

(defun branch-outcomes ()
  "The number of branch outcomes of the kernel, and a list of those that nothing reached."
  (sb-cover:save-coverage)
  (let ((count 0) (missed '()))
    (maphash
     (lambda (file record)
       (let ((forms (read-forms file *kernel*))
             (reached (make-hash-table :test 'equal)))
         (loop for path across (sb-c::covered-file-paths record)
               for bit across (sb-c::covered-file-executed record)
               when (member (first path) '(:then :else))
                 do (setf (gethash path reached) (or (gethash path reached) (= bit 1))))
         (maphash (lambda (path reached)
                    (incf count)
                    (unless reached
                      (push (outcome-name file (rest path) (first path) forms) missed)))
                  reached)))
     (sb-cover::code-coverage-hashtable))
    (values count missed)))

(defun stated-reasons ()
  "The entries of kernel/tests/unreached.sexp: file, definition, outcome, test and reason."
  (with-open-file (in (in-repository "kernel/tests/unreached.sexp") :external-format :utf-8)
    (read in)))

(defun branch-rows (missed)
  "The rows of the table of outcomes that nothing reaches, given those that are MISSED."
  (let ((left (copy-list missed)) (rows '()))
    (dolist (entry (stated-reasons))
      (destructuring-bind (file definition outcome test reason) entry
        (let ((found (member (list file definition outcome test) left :test #'equal)))
          (cond ((null found)
                 (problem "unreached.sexp has an outcome that is reached, or isn't there: ~{~a~^, ~}"
                          (list file definition outcome test)))
                ((zerop (length reason))
                 (problem "unreached.sexp gives no reason for ~{~a~^, ~}"
                          (list file definition outcome test)))
                (t
                 (setf left (append (ldiff left found) (rest found)))))
          (push entry rows))))
    (dolist (outcome left)
      (problem "no test reaches, and unreached.sexp doesn't have, ~{~s~^ ~}" outcome))
    (nreverse rows)))

;;; The faults

(defun faults-expected ()
  "The names of the faults that tests expect, or expect to be fixed, in alphabetical order."
  (let ((names '()))
    (dolist (test *tests* (sort names #'string<))
      (map-forms (lambda (form)
                   (when (or (named-p form '#:known-fault) (named-p form '#:fixed-fault))
                     (pushnew (fifth form) names :test #'string=)))
                 (test-body test)))))

(defun faults-described ()
  "The names of the faults that kernel/FAULTS.md describes: its headings of the third level."
  (loop for line in (uiop:read-file-lines (in-repository "kernel/FAULTS.md"))
        for text = (string-right-trim '(#\Return) line)
        when (uiop:string-prefix-p "### " text)
          collect (remove #\` (subseq text 4))))

(defun check-faults ()
  "Note each fault that only a test or only FAULTS.md has, and return how many tests expect."
  (let ((expected (faults-expected)) (described (faults-described)))
    (dolist (name (set-difference expected described :test #'string-equal))
      (problem "FAULTS.md doesn't describe ~s" name))
    (dolist (name (set-difference described expected :test #'string-equal))
      (problem "no test shows the fault ~s of FAULTS.md" name))
    (length expected)))

;;; The document

(defun table (headings rows)
  "A Markdown table of ROWS, lists of cells, under HEADINGS."
  (flet ((row (cells)
           (format nil "| ~{~a~^ | ~} |"
                   (mapcar (lambda (cell) (uiop:frob-substrings (princ-to-string (or cell "none")) '("|") "\\|"))
                           cells))))
    (list* (row headings)
           (format nil "|~{~a~}" (mapcar (constantly "---|") headings))
           (mapcar #'row rows))))

(defun code (text)
  "TEXT as code in Markdown."
  (and text (format nil "`~a`" text)))

(defun document (names messages count rows faults)
  "The lines of MEASURES.md."
  (append
   (list "# What the kernel's tests reach"
         ""
         "`tests/tools/measures.lisp` writes this file, and CI checks that it's up to date. The"
         "measures are those of [the build plan](../../BUILD-PLAN.md#what-makes-the-tests-comprehensive)."
         ""
         (format nil "- ~d tests" (length *tests*))
         (format nil "- ~d exported names, `#Z` and `#M`, each with a test"
                 (- (length names) 2))
         (format nil "- ~d situations, in which each operator has a test or a reason" (length (situations)))
         (format nil "- ~d numbered messages, each caused by a test" (length messages))
         (format nil "- ~d of ~d branch outcomes reached in SBCL, and a reason for each of the other ~d"
                 (- count (length rows)) count (length rows))
         (format nil "- ~d faults of the original that tests show, in [FAULTS.md](../FAULTS.md)" faults)
         ""
         "## Names and situations"
         ""
         "*yes*: the test tries it. *n/a*: the situation isn't possible, and the test says why."
         "*fault*: the test shows a fault that the original has too. The tests are in `situations/`."
         "")
   (loop for (name . meaning) in (mapcar (lambda (entry) (cons (first entry) (second entry)))
                                         (symbol-value (find-symbol "*SITUATIONS*"
                                                                    '#:series-kernel/test-support)))
         collect (format nil "- **~(~a~)**: ~a" name meaning))
   (list "")
   (table (list* "Name" "Test" (mapcar #'string-downcase (situations)))
          (mapcar (lambda (row) (list* (code (first row)) (code (second row)) (cddr row))) names))
   (list "" "## Messages" "" "The first test that causes each message." "")
   (table '("Number" "Kind" "Message" "Test")
          (mapcar (lambda (row) (list (first row) (second row) (third row) (code (fourth row)))) messages))
   (list "" "## Branch outcomes that no test reaches" ""
         "From `unreached.sexp`. Each is one way out of a test in the code, in SBCL's count." "")
   (table '("File" "In" "Outcome" "Of the test" "Why nothing reaches it")
          (mapcar (lambda (row)
                    (list (code (first row)) (code (second row)) (string-downcase (third row))
                          (code (fourth row)) (fifth row)))
                  rows))))

(defun finish (lines)
  "Write LINES to MEASURES.md, or check that it has them, and exit."
  (let ((file (in-repository "kernel/tests/MEASURES.md")))
    (if (uiop:getenvp "CHECK")
        (unless (and (probe-file file)
                     (equal lines (mapcar (lambda (line) (string-right-trim '(#\Return) line))
                                          (uiop:read-file-lines file))))
          (problem "kernel/tests/MEASURES.md isn't up to date"))
        (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
          (format out "~{~a~%~}" lines))))
  (format t "~&~{~a~%~}" (remove-if-not (lambda (line) (uiop:string-prefix-p "- " line))
                                        (subseq lines 0 12)))
  (format t "~{MISSING: ~a~%~}" (reverse *problems*))
  (format t "~:[MEASURES-FAILED~;MEASURES-PASSED~]~%" (null *problems*))
  (finish-output)
  (uiop:quit (if *problems* 1 0)))

(run-tests)

(multiple-value-bind (count missed) (branch-outcomes)
  (let ((names (name-rows)) (messages (message-rows)) (rows (branch-rows missed)))
    (finish (document names messages count rows (check-faults)))))
