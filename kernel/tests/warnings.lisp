;;;; kernel/tests/warnings.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors, for the changes that make this port.
;;;; The tests derive from s-test.lisp of SERIES, whose notice is:
;;;;
;;;; Copyright Massachusetts Institute of Technology, Cambridge, Massachusetts.
;;;;
;;;; Permission to use, copy, modify, and distribute this software and its
;;;; documentation for any purpose and without fee is hereby granted,
;;;; provided that this copyright and permission notice appear in all
;;;; copies and supporting documentation, and that the name of M.I.T. not
;;;; be used in advertising or publicity pertaining to distribution of the
;;;; software without specific, written prior permission. M.I.T. makes no
;;;; representations about the suitability of this software for any
;;;; purpose.  It is provided "as is" without express or implied warranty.
;;;;
;;;;     M.I.T. DISCLAIMS ALL WARRANTIES WITH REGARD TO THIS SOFTWARE, INCLUDING
;;;;     ALL IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS, IN NO EVENT SHALL
;;;;     M.I.T. BE LIABLE FOR ANY SPECIAL, INDIRECT OR CONSEQUENTIAL DAMAGES OR
;;;;     ANY DAMAGES WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS,
;;;;     WHETHER IN AN ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION,
;;;;     ARISING OUT OF OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS
;;;;     SOFTWARE.

;;;; Each numbered warning.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite warnings
  :parent kernel
  :documentation "Each numbered warning.")

(deftest series-declared-integer
    (:suite warnings
     :claim "an ordinary type declared for a series is warning 30")
  (expect-values '((1 2 3) 30)
                 (with-warning-number
                  '(let ((x (scan '(1 2 3))))
                     (declare (integer x))
                     (collect x)))))

(deftest non-series-declared-series
    (:suite warnings
     :claim "SERIES declared for an ordinary variable is warning 31")
  (expect-values '((4 5 6) 31)
                 (with-warning-number
                  '(let ((x (scan '(1 2 3))) (y 3))
                     (declare (series y))
                     (collect (#M+ (series y) x))))))

(deftest defun-off-line-not-declared
    (:suite warnings
     :claim "an off-line input that isn't declared is warning 40")
  (expect-values '(ugh1 40)
                 (with-warning-number
                  '(defun ugh1 (a b)
                     (declare (optimizable-series-function))
                     (collect (#Mcons a (choose-if #'plusp b)))))))

(deftest defun-off-line-declared-wrongly
    (:suite warnings
     :claim "an on-line input that is declared off-line is warning 41")
  (expect-values '(ugh2 41)
                 (with-warning-number
                  '(defun ugh2 (a b)
                     "doc"
                     (declare (optimizable-series-function)
                              (off-line-port b)
                              (integer a))
                     (collect (#Mcons a b))))))

(deftest defun-off-line-output-not-declared
    (:suite warnings
     :claim "an off-line output that isn't declared is warning 42")
  (expect-values '(ugh3 42)
                 (with-warning-number
                  '(defun ugh3 (a b) (declare (optimizable-series-function)) (choose a b)))))

(deftest defun-off-line-output-declared-wrongly
    (:suite warnings
     :claim "an on-line output that is declared off-line is warning 43")
  (expect-values '(ugh4 43)
                 (with-warning-number
                  '(defun ugh4 (a b)
                     (declare (optimizable-series-function)
                              (off-line-port 0))
                     (collect (#Mcons a b))))))

(deftest defun-without-series
    (:suite warnings
     :claim "an optimizable function with no series in or out is warning 44")
  (expect-values '(ugh44 44)
                 (with-warning-number
                  '(defun ugh44 (a)
                     (declare (optimizable-series-function))
                     (collect-sum (scan a))))))

(deftest ignored-variable-used
    (:suite warnings
     :claim "a variable that is declared ignored and used is warning 53")
  (expect-values '((1 2 3) 53)
                 (with-warning-number
                  '(let ((e #Z(1 2 3)))
                     (declare (ignore e))
                     (collect e)))))

(deftest scan-in-unknown-function
    (:suite warnings
     :claim "a series from an unknown function is warning 28")
  (expect-values '((1 2 3) 28) (with-warning-number '(collect (phys-scan-list '(1 2 3))))))

(deftest gatherer-of-variable
    (:suite warnings
     :claim "a GATHERER of a function in a variable is warning 28")
  (expect-values '(7 28)
                 (with-warning-number
                  '(let ((f #'(lambda (x) (collect-sum x))))
                     (let ((g (gatherer f)))
                       (next-out g 3)
                       (next-out g 4)
                       (result-of g))))))

(deftest endless-expression-left-by-return
    (:suite warnings
     :claim "an endless expression that only RETURN-FROM leaves is warning 29")
  (expect-values '(2 29)
                 (with-warning-number
                  '(block bar
                     (iterate ((x (series -1 2 3)))
                       (if (plusp x)
                           (return-from bar x)))))))

(deftest compiler-let-suppresses-warnings
    (:suite warnings
     :claim "COMPILER-LET can turn a warning off")
  (expect-values '(2 nil)
                 (with-warning-number
                  '(compiler-let ((*suppress-series-warnings* t))
                     (block bar
                       (iterate ((x (series -1 2 3)))
                         (if (plusp x)
                             (return-from bar x))))))))

(deftest defun-ignored-argument-used
    (:suite warnings
     :claim "an argument that is declared ignored and used is warning 51")
  (expect-values '(ugh6 51)
                 (with-warning-number
                  '(defun ugh6 (a)
                     (declare (optimizable-series-function)
                              (ignore a))
                     (scan a)))))
