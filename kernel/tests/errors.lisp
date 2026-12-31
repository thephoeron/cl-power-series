;;;; kernel/tests/errors.lisp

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

;;;; Each numbered error.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite errors
  :parent kernel
  :documentation "Each numbered error.")

(deftest generator-of-no-series
    (:suite errors
     :claim "GENERATOR of a number is error 60")
  (expect-values '(60) (error-number '(generator 3))))

(deftest gatherer-with-two-values
    (:suite errors
     :claim "GATHERER of a function with two values is error 61")
  (expect-values '(61) (error-number '(gatherer #'(lambda (x) (values (collect x) (collect x)))))))

(deftest gatherer-with-two-inputs
    (:suite errors
     :claim "GATHERER of a function with two inputs is error 61")
  (expect-values '(61) (error-number '(gatherer #'(lambda (x y) (collect (#M+ x y)))))))

(deftest gatherer-of-scanning-lambda
    (:suite errors
     :claim "GATHERER of a function that scans is error 61")
  (expect-values '(61) (error-number '(gatherer #'(lambda (x) (scan x))))))

(deftest gatherer-of-scanner
    (:suite errors
     :claim "GATHERER of SCAN is error 61")
  (expect-values '(61) (error-number '(gatherer #'scan))))

(deftest gatherer-of-transducer
    (:suite errors
     :claim "GATHERER of POSITIONS is error 61")
  (expect-values '(61) (error-number '(gatherer #'positions))))

(deftest gatherer-of-scanner-unoptimized-check
    (:suite errors
     :claim "GATHERER of SCAN is error 61 inside the checker of restrictions too")
  (expect-values '(61) (error-number '(with-violation-number '(gatherer #'scan)))))

(deftest map-fn-of-no-values
    (:suite errors
     :claim "MAP-FN with no values is error 62")
  (expect-values '(62) (error-number '(map-fn '(values) #'1+ #Z(1 2 3)))))

(deftest chunk-negative-width
    (:suite errors
     :claim "CHUNK with a negative width is error 63")
  (expect-values '(63) (error-number '(chunk -1 #Z(1 2 3)))))

(deftest chunk-negative-step
    (:suite errors
     :claim "CHUNK with a negative step is error 64")
  (expect-values '(64) (error-number '(chunk 1 -1 #Z(1 2 3)))))

(deftest alter-range
    (:suite errors
     :claim "ALTER of a range is error 65")
  (expect-values '(65) (error-number '(alter (scan-range :upto 4) (series 5)))))

(deftest alter-mapped
    (:suite errors
     :claim "ALTER of a mapped series is error 65")
  (expect-values '(65) (error-number '(alter (#Mcar (scan '((1)))) (series 5)))))

(deftest alter-positions
    (:suite errors
     :claim "ALTER of POSITIONS is error 65")
  (expect-values '(65) (error-number '(alter (positions (scan '(1))) (series 5)))))

(deftest let-binds-constant-t
    (:suite errors
     :claim "LET of T is error 66")
  (expect-values '(66)
                 (error-number-when-optimized
                  '(let ((t #Z(1)))
                     a))))

(deftest bind-malformed-variable
    (:suite errors
     :claim "MULTIPLE-VALUE-BIND of a list is error 66")
  (expect-values '(66) (error-number-when-optimized '(multiple-value-bind ((a)) #Z(1) a))))

(deftest bind-constant-t
    (:suite errors
     :claim "MULTIPLE-VALUE-BIND of T is error 66")
  (expect-values '(66) (error-number-when-optimized '(multiple-value-bind (t b) #Z(1) a))))

(deftest let-binds-number
    (:suite errors
     :claim "LET of a number is error 66")
  (expect-values '(66)
                 (error-number-when-optimized
                  '(let ((2 #Z(1)))
                     nil))))

(deftest let-binding-too-long
    (:suite errors
     :claim "a LET binding with three parts is error 66")
  (expect-values '(66)
                 (error-number-when-optimized
                  '(let ((a #Z(1) nil))
                     nil))))

(deftest funcall-too-few-arguments
    (:suite errors
     :claim "FUNCALL with too few arguments is error 67")
  (expect-values '(67) (error-number-when-optimized '(funcall #'(lambda (a b) (car a)) #Z(1)))))

(deftest funcall-too-many-arguments
    (:suite errors
     :claim "FUNCALL with too many arguments is error 67")
  (expect-values '(67)
                 (error-number-when-optimized '(funcall #'(lambda (a) (car a)) #Z(1) #Z(2)))))

(deftest encapsulated-without-function
    (:suite errors
     :claim "ENCAPSULATED without a quoted function is error 68")
  (expect-values '(68) (error-number '(encapsulated foo (collect-fn t #'f #'cons #Z(1 2 3))))))

(deftest encapsulated-of-collecting-fn
    (:suite errors
     :claim "ENCAPSULATED of COLLECTING-FN is error 69")
  (expect-values '(69)
                 (error-number '(encapsulated #'foo (collecting-fn t #'f #'cons #Z(1 2 3))))))

(deftest map-fn-without-type
    (:suite errors
     :claim "MAP-FN without a type is error 70")
  (expect-values '(70) (error-number '(map-fn #'car #Z(1 2 3)))))

(deftest defun-key-parameter
    (:suite errors
     :claim "a key parameter in an optimizable function is error 71")
  (expect-values '(71)
                 (error-number-when-optimized
                  '(defun ff (&key b) (declare (optimizable-series-function)) (car a)))))

(deftest defun-rest-parameter
    (:suite errors
     :claim "a rest parameter in an optimizable function is error 71")
  (expect-values '(71)
                 (error-number
                  '(defun ff (a &rest b) (declare (optimizable-series-function)) (list a b)))))

(deftest defun-allow-other-keys
    (:suite errors
     :claim "&ALLOW-OTHER-KEYS in an optimizable function is error 71")
  (expect-values '(71)
                 (error-number
                  '(defun ff (a &allow-other-keys b)
                     (declare (optimizable-series-function))
                     (list a b)))))

(deftest defun-list-parameter
    (:suite errors
     :claim "a list as a parameter is error 72")
  (expect-values '(72)
                 (error-number-when-optimized
                  '(defun ff ((a) b) (declare (optimizable-series-function)) (car a)))))

(deftest defun-constant-t-parameter
    (:suite errors
     :claim "T as a parameter is error 72")
  (expect-values '(72)
                 (error-number-when-optimized
                  '(defun ff (t b) (declare (optimizable-series-function)) (car a)))))

(deftest defun-nil-parameter
    (:suite errors
     :claim "NIL as a parameter is error 72")
  (expect-values '(72)
                 (error-number-when-optimized
                  '(defun ff (() b) (declare (optimizable-series-function)) (car a)))))

(deftest producing-without-loop
    (:suite errors
     :claim "PRODUCING without its loop is error 73")
  (expect-values '(73)
                 (error-number
                  '(producing (x)
                       (y z)
                     (print y)))))

(deftest producing-without-outputs
    (:suite errors
     :claim "PRODUCING without outputs is error 74")
  (expect-values '(74)
                 (error-number
                  '(producing nil
                       (y z)
                     (loop (tagbody (print y)))))))

(deftest next-in-malformed
    (:suite errors
     :claim "NEXT-IN without arguments in PRODUCING is error 75")
  (expect-values '(75)
                 (error-number
                  '(producing (x)
                       ((y #Z(1 2)) z)
                     (loop (tagbody (setq z (next-in))))))))

(deftest next-out-malformed
    (:suite errors
     :claim "NEXT-OUT without an item in PRODUCING is error 76")
  (expect-values '(76)
                 (error-number
                  '(producing (x)
                       ((y #Z(1 2)) z)
                     (loop (tagbody (next-out z)))))))

(deftest scan-range-two-limits
    (:suite errors
     :claim "SCAN-RANGE with two limits is error 77")
  (expect-values '(77) (error-number '(collect (scan-range :upto 5 :below 6)))))

(deftest scan-multiple-too-few-types
    (:suite errors
     :claim "SCAN-MULTIPLE with too few types is error 78")
  (expect-values '(78) (error-number '(scan-multiple '(values list) '(1 2) '(3 4)))))

(deftest latch-after-and-before
    (:suite errors
     :claim "LATCH with both :AFTER and :BEFORE is error 79")
  (expect-values '(79) (error-number '(collect (latch #Z(1 2) :after 2 :before 3)))))
