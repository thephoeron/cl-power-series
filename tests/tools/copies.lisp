;;;; tests/tools/copies.lisp

;;;; Copyright (c) 2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Times copies of one loop, that over a vector of floats in compare.lisp, from the kernel and
;;;; from the classic SERIES, in one SBCL image.  With Quicklisp loaded:
;;;;   sbcl --non-interactive --load tests/tools/copies.lisp
;;;;
;;;; A ratio in compare.lisp can be over the limit of the speed gate though both sides have the
;;;; same machine code.  This shows how far copies of the same code differ on a machine.  It
;;;; prints the least time of each copy, in milliseconds, and the instructions that differ between the
;;;; two sides.  That's one: each calls a function of its own, once before the loop.  It decides
;;;; nothing, and CI doesn't run it.

(handler-bind ((warning #'muffle-warning))
  (pushnew (truename (merge-pathnames "../../" (make-pathname :name nil :type nil
                                                              :defaults *load-truename*)))
           asdf:*central-registry* :test #'equal)
  (funcall (find-symbol "QUICKLOAD" '#:ql) '("series" "cl-power-series/kernel") :silent t))

(defpackage #:cl-power-series/copies
  (:documentation "The times of copies of one loop, from the kernel and the classic SERIES.")
  (:use #:common-lisp))

(in-package #:cl-power-series/copies)

(defparameter *copies* 10
  "How many copies of the loop each side gets.")

(defparameter *rounds* 300
  "How often each copy is timed, in turns with the others.")

(defvar *floats* (make-array 4000000 :element-type 'double-float :initial-element 1d0)
  "The vector that every copy changes.")

(defparameter *loop*
  "(lambda ()
     (let ((v cl-power-series/copies::*floats*))
       (declare (type (simple-array double-float (*)) v))
       (let ((x (scan '(simple-array double-float (*)) v)))
         (alter x (map-fn t #'1+ x)))))"
  "The text of the function that is compiled. Each side reads it in a package of its own.")

(defun loop-copy (side)
  "A new copy of the loop, compiled with the SERIES in the package SIDE."
  (let ((*package* (make-package (gensym "COPY") :use '(#:common-lisp))))
    (funcall (find-symbol "INSTALL" side) :pkg *package*)
    (handler-bind ((warning #'muffle-warning))
      (compile nil (read-from-string *loop*)))))

(defun milliseconds (function)
  "How long a call of FUNCTION takes."
  (let ((start (get-internal-real-time)))
    (funcall function)
    (/ (- (get-internal-real-time) start)
       (/ internal-time-units-per-second 1000.0))))

(defun hexadecimal-p (word)
  "True if WORD has hexadecimal digits alone."
  (every #'(lambda (character) (digit-char-p character 16)) word))

(defun instruction (line)
  "The instruction in LINE of a disassembly, a list of words without its address, its label, its
bytes and its comment. NIL if LINE has something else."
  (let* ((text (string-left-trim "; " line))
         (words (remove "" (uiop:split-string (subseq text 0 (position #\; text))) :test #'string=))
         (address (pop words)))
    (when (and address (uiop:string-suffix-p address ":")
               (hexadecimal-p (string-right-trim ":" address)))
      (when (and words (uiop:string-suffix-p (first words) ":"))
        (pop words))
      (when (and words (hexadecimal-p (first words)))
        (rest words)))))

(defun instructions (function)
  "The machine instructions of FUNCTION, each a list of words."
  (with-input-from-string (lines (with-output-to-string (stream)
                                   (sb-disassem:disassemble-code-component function :stream stream)))
    (remove nil (loop for line = (read-line lines nil)
                      while line
                      collect (instruction line)))))

(defun least-times (functions)
  "The least time of each of FUNCTIONS. They are timed in turns, after a first call of each."
  (let ((least (make-list (length functions) :initial-element most-positive-single-float)))
    (mapc #'funcall functions)
    (loop repeat *rounds*
          do (setf least (mapcar #'(lambda (function time) (min (milliseconds function) time))
                                 functions least)))
    least))

(defun run ()
  "Time the copies of both sides in turns, and print what came out."
  (let* ((sides '(#:series #:series-kernel))
         (copies (loop repeat *copies*
                       append (mapcar #'(lambda (side) (cons side (loop-copy side))) sides)))
         (times (least-times (mapcar #'cdr copies)))
         (code (mapcar #'(lambda (side) (instructions (cdr (assoc side copies)))) sides)))
    (dolist (side sides)
      (format t "~&~(~13a~) ~{~5,2f~^ ~}~%" side
              (sort (loop for (own-side) in copies
                          for time in times
                          when (eq own-side side) collect time)
                    #'<)))
    (format t "~d and ~d instructions. These differ:~:{~%  ~{~a~^ ~}, and ~{~a~^ ~}~}~%"
            (length (first code)) (length (second code))
            (remove-if #'(lambda (pair) (equal (first pair) (second pair)))
                       (mapcar #'list (first code) (second code))))))

(run)
