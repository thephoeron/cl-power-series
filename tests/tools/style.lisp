;;;; tests/tools/style.lisp

;;;; Copyright (c) 2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Checks what can be checked of the style guide of Learn Lisp The Hard Way: that no Lisp file
;;;; of the repository has a tab, a space at the end of a line, a line of more than 120
;;;; characters or a line of closing parentheses alone, and that each definition has a
;;;; docstring.  It sees the definitions that the running Lisp reads, and not those for others.
;;;; With Quicklisp loaded, from the root of the repository:
;;;;   sbcl --non-interactive --load tests/tools/style.lisp
;;;; Prints STYLE-PASSED, or each fault and STYLE-FAILED, and the exit code says the same.

(require :asdf)

(defpackage #:cl-power-series/tools/style
  (:use #:cl)
  (:documentation "The check of the layout and the docstrings of the repository."))

(in-package #:cl-power-series/tools/style)

(defparameter *root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*)))
  "The root of the repository.")

(defparameter *line-length* 120
  "How many characters a line can have.  The guide has no number for this.")

(defparameter *docstring-after*
  '(("DEFUN" . 3) ("DEFMACRO" . 3) ("DEFINLINE" . 3) ("DEFTYPE" . 3) ("DEFS" . 3)
    ("DEFINE-COMPILER-MACRO" . 3) ("DEFVAR" . 3) ("DEFPARAMETER" . 3) ("DEFCONSTANT" . 3)
    ("DEFCONST-ONCE" . 3) ("DEFSTRUCT" . 2))
  "The definers whose docstring is a part of the form, with how many parts come before it.")

(defparameter *docstring-option*
  '("DEFPACKAGE" "DEFGENERIC" "DEFCLASS" "DEFINE-CONDITION")
  "The definers whose docstring is in a :DOCUMENTATION option.")

(defvar *faults* 0
  "How many faults there are so far.")

(defun fault (file format &rest arguments)
  "Print a fault of FILE, which FORMAT and ARGUMENTS describe, and count it."
  (incf *faults*)
  (format t "~a: ~?~%" (uiop:enough-pathname file *root*) format arguments))

(defun lisp-files ()
  "The Lisp files of the repository, its system definition first."
  (append (uiop:directory-files *root* "*.asd")
          (sort (remove-if #'(lambda (file)
                               (find-if #'(lambda (directory)
                                            (and (stringp directory)
                                                 (string= directory "quicklisp")))
                                        (pathname-directory file)))
                           (directory (merge-pathnames "**/*.lisp" *root*)))
                #'string< :key #'namestring)))

(defun check-lines (file)
  "Check the layout of each line of FILE."
  (loop for line in (uiop:read-file-lines file :external-format :utf-8)
        for number from 1
        for text = (string-right-trim '(#\Return) line)
        for code = (string-left-trim '(#\Space) text)
        do (when (find #\Tab text)
             (fault file "line ~d has a tab" number))
           (when (and (plusp (length text))
                      (char= #\Space (char text (1- (length text)))))
             (fault file "line ~d ends with a space" number))
           (when (> (length text) *line-length*)
             (fault file "line ~d has ~d characters" number (length text)))
           (when (and (plusp (length code)) (every #'(lambda (char) (char= char #\))) code))
             (fault file "line ~d has only closing parentheses" number))))

(defun documented-slot-p (slot)
  "True if the slot definition SLOT has a docstring."
  (and (consp slot) (stringp (getf (rest slot) :documentation))))

(defun check-definition (file form)
  "Check that FORM, if it's a definition, has a docstring."
  (let* ((definer (string (first form)))
         (place (rest (assoc definer *docstring-after* :test #'string=))))
    (flet ((undocumented (&optional (what ""))
             (fault file "(~(~a~) ~(~s~)) has no docstring~a" definer (second form) what)))
      (cond (place
             (when (not (and (stringp (nth place form))
                             (plusp (length (nth place form)))))
               (undocumented)))
            ((find definer *docstring-option* :test #'string=)
             (when (not (assoc :documentation (remove-if-not #'consp form)))
               (undocumented))
             (when (find definer '("DEFCLASS" "DEFINE-CONDITION") :test #'string=)
               (dolist (slot (fourth form))
                 (when (not (documented-slot-p slot))
                   (undocumented (format nil " for the slot ~(~s~)" slot))))))))))

(defun check-form (file form)
  "Check each definition in FORM, a top-level form of FILE, and change the package if it says so."
  (when (consp form)
    (cond ((member (first form) '(eval-when progn))
           (dolist (part (rest form))
             (check-form file part)))
          ((member (first form) '(in-package require))
           (eval form))
          ((and (eq (first form) 'defpackage) (not (find-package (second form))))
           (eval form)
           (check-definition file form))
          ((symbolp (first form))
           (check-definition file form)))))

(defun check-docstrings (file)
  "Check the definitions of FILE, whose packages are there already."
  (let ((*package* (find-package '#:cl-user))
        (*readtable* *readtable*))
    (with-open-file (stream file :external-format :utf-8)
      (loop for form = (read stream nil stream)
            until (eq form stream)
            do (when (and (consp form) (symbolp (first form))
                          (string= (first form) '#:use-series-syntax))
                 (eval form))
               (check-form file form)))))

(defun main ()
  "Check every file, print the faults, and leave the Lisp with an exit code."
  (let ((files (lisp-files)))
    (dolist (file files)
      (check-lines file)
      (check-docstrings file))
    (format t "~&~d Lisp files checked, with ~d fault~:p.~%STYLE-~:[FAILED~;PASSED~]~%"
            (length files) *faults* (zerop *faults*))
    (uiop:quit (if (zerop *faults*) 0 1))))

(asdf:load-asd (merge-pathnames "cl-power-series.asd" *root*))

(let ((*standard-output* (make-broadcast-stream)))
  (uiop:symbol-call '#:ql '#:quickload "cl-power-series/kernel/tests" :silent t))

(main)
