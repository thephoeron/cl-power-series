;;;; kernel/tests/generators.lisp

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

;;;; Generators and gatherers.
;;;; See support.lisp for the functions that run the forms.

(in-package #:series-kernel/tests)

(use-series-syntax)

(defsuite generators
  :parent kernel
  :documentation "Generators and gatherers.")

(deftest generator-until-end
    (:suite generators
     :claim "NEXT-IN reads a generator and runs its action at the end")
  (expect-values '((1 2 + 3 4 +))
                 (both-ways
                  '(let ((l nil) (x (generator (scan '(1 2 3 4)))))
                     (loop (push (next-in x (return nil)) l)
                           (push (next-in x (return nil)) l)
                           (push '+ l))
                     (nreverse l)))))

(deftest generator-nested-next-in
    (:suite generators
     :claim "the action of NEXT-IN can be another NEXT-IN")
  (expect-values '((1 2 + 3 4 +))
                 (both-ways
                  '(let ((l nil) (x (generator (scan '(1 2 3 4)))))
                     (loop (push (next-in x (next-in x (return nil))) l)
                           (push (next-in x (return nil)) l)
                           (push '+ l))
                     (nreverse l)))))

(deftest generator-default-at-end
    (:suite generators
     :claim "the action of NEXT-IN can give a value")
  (expect-values '((1 2 + 3 4 + 44))
                 (both-ways
                  '(let ((l nil) (x (generator (scan '(1 2 3 4)))))
                     (loop (push (next-in x 44) l)
                           (if (= 44 (car l))
                               (return nil))
                           (push (next-in x 55) l)
                           (if (= 55 (car l))
                               (return nil))
                           (push '+ l))
                     (nreverse l)))))

(deftest gatherer-of-sum
    (:suite generators
     :claim "NEXT-OUT feeds a gatherer and RESULT-OF asks for its result")
  (expect-values '(7)
                 (both-ways
                  '(let ((g (gatherer #'collect-sum)))
                     (next-out g 3)
                     (next-out g 4)
                     (result-of g)))))

(deftest gatherer-given-nothing
    (:suite generators
     :claim "a gatherer that is given nothing has the result of an empty series")
  (expect-values '(nil)
                 (both-ways
                  '(let ((g (gatherer #'(lambda (x) (collect x)))))
                     (result-of g)))))

(deftest gatherer-of-choose-if
    (:suite generators
     :claim "a gatherer can choose elements with a predicate")
  (expect-values '((3 4))
                 (both-ways
                  '(let ((g (gatherer #'(lambda (x) (collect (choose-if #'plusp x))))))
                     (next-out g 3)
                     (next-out g -3)
                     (next-out g 4)
                     (result-of g)))))

(deftest gatherer-of-choose
    (:suite generators
     :claim "a gatherer can choose elements with flags")
  (expect-values '((3 4))
                 (both-ways
                  '(let ((g (gatherer #'(lambda (x) (collect (choose (#Mplusp x) x))))))
                     (next-out g 3)
                     (next-out g -3)
                     (next-out g 4)
                     (result-of g)))))

(deftest gatherer-of-file
    (:suite generators
     :claim "a gatherer can write a file")
  (expect-values '((t (3 4)))
                 (both-ways
                  '(progn
                    (if (probe-file test-file)
                        (delete-file test-file))
                    (let ((g (gatherer #'(lambda (x) (collect-file test-file x)))))
                      (next-out g 3)
                      (next-out g 4)
                      (list (result-of g) (collect (scan-file test-file))))))))

(deftest two-gatherers-interleaved
    (:suite generators
     :claim "two gatherers can be fed in turn")
  (expect-values '(((0 0 1 2 20 3) 4))
                 (both-ways
                  '(let ((x (gatherer #'(lambda (x) (collect x))))
                         (y (gatherer #'(lambda (ns) (collect-sum (choose-if #'oddp ns))))))
                     (dotimes (i 4)
                       (next-out x i)
                       (next-out y i)
                       (if (evenp i)
                           (next-out x (* i 10))))
                     (list (result-of x) (result-of y))))))

(deftest gathering-one-collector
    (:suite generators
     :claim "GATHERING returns the result of its collector")
  (expect-values '(3)
                 (both-ways
                  '(gathering ((y collect-sum))
                     (next-out y 1)
                     (next-out y 2)))))

(deftest gathering-file
    (:suite generators
     :claim "GATHERING can write a file and closes it")
  (expect-values '((t (3 4)))
                 (both-ways
                  '(progn
                    (if (probe-file test-file)
                        (delete-file test-file))
                    (prog1
                        (list
                         (gathering ((g (lambda (x) (collect-file test-file x))))
                           (next-out g 3)
                           (next-out g 4))
                         (collect (scan-file test-file)))
                      (if (probe-file test-file)
                          (delete-file test-file)))))))

(deftest gathering-two-collectors
    (:suite generators
     :claim "GATHERING returns the results of two collectors")
  (expect-values '(((0 20) 3))
                 (both-ways
                  '(multiple-value-list
                    (gathering ((x (lambda (x) (collect x))) (y collect-sum))
                      (dotimes (i 3)
                        (next-out y i)
                        (if (evenp i)
                            (next-out x (* i 10)))))))))

(deftest producing-values-unused
    (:suite generators
     :claim "PRODUCING runs its side effects when its values aren't used")
  (expect-values '(((1 2 3) (4 1)))
                 (both-ways
                  '(let ((xx 0))
                     (list
                      (let ((x #Z(1 2 3)))
                        (producing ((number 0) y)
                            ((numbers x) num)
                          (loop
                           (tagbody
                             (setq num (next-in numbers (terminate-producing)))
                             (setq num (1+ num))
                             (setq xx (cons num '(1)))
                             (setq number (+ number num))
                             (next-out y num))))
                        (collect x))
                      xx)))))

(deftest gathering-indefinite-extent
    (:suite generators
     :claim "a gatherer from GATHERING can outlive it when that is declared")
  (expect-values '(3)
                 (both-ways
                  '(let* ((g 1)
                          (res
                           (gathering ((y collect-sum))
                             (declare (indefinite-extent y))
                             (next-out y 1)
                             (next-out y 2)
                             (setq g y))))
                     (declare (ignore res))
                     (result-of g)))))

(deftest fgathering-one-collector
    (:suite generators
     :claim "FGATHERING returns the result of its collector")
  (expect-values '(3)
                 (both-ways
                  '(fgathering ((y collect-sum))
                     (fgather-next y 1)
                     (fgather-next y 2)))))

(deftest fgathering-indefinite-extent
    (:suite generators
     :claim "a gatherer from FGATHERING can outlive it when that is declared")
  (expect-values '(3)
                 (both-ways
                  '(let* ((g 1)
                          (res
                           (fgathering ((y collect-sum))
                             (declare (indefinite-extent #'y))
                             (fgather-next y 1)
                             (fgather-next y 2)
                             (setq g #'y))))
                     (declare (ignore res))
                     (result-of g)))))

(deftest fgathering-file
    (:suite generators
     :claim "FGATHERING can write a file and closes it")
  (expect-values '((t (3 4)))
                 (both-ways
                  '(progn
                    (if (probe-file test-file)
                        (delete-file test-file))
                    (prog1
                        (list
                         (fgathering ((g (lambda (x) (collect-file test-file x))))
                           (fgather-next g 3)
                           (fgather-next g 4))
                         (collect (scan-file test-file)))
                      (if (probe-file test-file)
                          (delete-file test-file)))))))

(deftest fgathering-two-collectors
    (:suite generators
     :claim "FGATHERING returns the results of two collectors")
  (expect-values '(((0 20) 3))
                 (both-ways
                  '(multiple-value-list
                    (fgathering ((x (lambda (x) (collect x))) (y collect-sum))
                      (dotimes (i 3)
                        (fgather-next y i)
                        (if (evenp i)
                            (fgather-next x (* i 10)))))))))
