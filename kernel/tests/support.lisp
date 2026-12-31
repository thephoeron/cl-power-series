;;;; kernel/tests/support.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors, for the changes that make this port.
;;;; The functions derive from macros in s-test.lisp of SERIES, whose notice is:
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

;;;; The ways in which a test runs a form.  In the original each is a macro that
;;;; quotes its argument, and here it is a function on a quoted form:
;;;;   ton  both-ways              te   error-number
;;;;   to   optimized              teo  error-number-when-optimized
;;;;   tn   unoptimized            tw   with-warning-number
;;;;   td   both-ways-after        tr   with-violation-number
;;;;                               tm   with-implicit-mapping

(in-package #:series-kernel/test-support)

(defvar test-file
  (namestring (merge-pathnames (format nil "series-kernel-~36r.tmp"
                                       (random (expt 36 8) (make-random-state t)))
                               (uiop:temporary-directory)))
  "The scratch file of the tests.  Without earmuffs, because the original's tests name it so.")

(defun delete-test-file ()
  "Delete the scratch file if it's there.  SERIES doesn't write over a file."
  (when (probe-file test-file)
    (delete-file test-file)))

(defvar *observer* nil
  "NIL, or a function that is called after each optimized run with the form, the
list of its values, and the loop that SERIES made.  In place of the values it gets
:NO-VALUES when the run ended in another way, as with an error.  The comparison with
the original sets it.")

(defun values-of (form &key compiled (optimized t) implicit-map)
  "The values of FORM, compiled or evaluated, with the switches of SERIES as given.
It runs on a copy, because SERIES may change a form in place."
  (setf *last-series-loop* nil
        *last-series-error* nil)
  (let ((*series-implicit-map* implicit-map)
        (*optimize-series-expressions* optimized)
        (*package* (find-package '#:series-kernel/tests))
        (*error-output* (make-broadcast-stream))
        (copy (iterative-copy-tree form)))
    (flet ((run ()
             (if compiled
                 (funcall (compile nil `(lambda () ,copy)))
                 (eval copy))))
      ;; Some of the tests bind symbols of COMMON-LISP.
      (let ((values :no-values))
        (unwind-protect
             (setf values (multiple-value-list
                           #+sbcl (sb-ext:with-unlocked-packages (:common-lisp) (run))
                           #-sbcl (run)))
          (when (and optimized *observer*)
            (funcall *observer* form values *last-series-loop*)))
        (values-list values)))))

(defun optimized (form)
  "The values of FORM, compiled, with each series expression made into a loop."
  (values-of form :compiled t))

(defun unoptimized (form)
  "The values of FORM, evaluated, with series that compute their elements on demand."
  (values-of form :optimized nil))

(defun agreed (unoptimized optimized)
  "The value OPTIMIZED if it equals UNOPTIMIZED, and else a list that says so."
  (if (equal unoptimized optimized)
      optimized
      (list "optimized and unoptimized disagree" optimized unoptimized)))

(defun both-ways (form)
  "The value of FORM, when it is the same optimized and unoptimized."
  (let ((unoptimized (unoptimized form)))
    (agreed unoptimized (optimized form))))

(defun both-ways-after (definition form)
  "The value of FORM after DEFINITION, when it is the same optimized and unoptimized."
  (values-of definition)
  (both-ways form))

(defun error-number-when-optimized (form)
  "The number of the error that SERIES signals for FORM when it is optimized."
  (let ((*testing-errors* t))
    (catch :testing-errors
      (optimized form))))

(defun error-number (form)
  "The number of the error that SERIES signals for FORM, when it is the same both ways."
  (let* ((*testing-errors* t)
         (optimized (catch :testing-errors (optimized form))))
    (agreed (catch :testing-errors (unoptimized form)) optimized)))

(defun value-and-number (form)
  "The value of FORM, and the number of the last thing that SERIES reported about it."
  (let ((value (let ((*testing-errors* t))
                 (values-of form))))
    (values value (cadr *last-series-error*))))

(defun with-warning-number (form)
  "The value of FORM, and the number of the warning that it gives, or NIL."
  (value-and-number form))

(defun with-violation-number (form)
  "The value of FORM, and the number of the restriction that it violates, or NIL."
  (let ((*suppress-series-warnings* nil))
    (value-and-number form)))

(defun with-implicit-mapping (form)
  "The value of FORM when ordinary functions map over series."
  (let ((*suppress-series-warnings* nil))
    (values-of form :compiled t :implicit-map t)))

(defun error-number-with-implicit-mapping (form)
  "The number of the error that SERIES signals for FORM when ordinary functions map over series."
  (let ((*testing-errors* t))
    (catch :testing-errors
      (with-implicit-mapping form))))

;;; The situations that each exported name is tried in.  A test of a name says for each of
;;; them what the name does there, or why the situation doesn't apply.

(defparameter *situations*
  '((:no-element "every series is empty, or the operator gives none")
    (:one-element "there is one element")
    (:lengths "several series have different lengths")
    (:early-end "something ends the series before its last element")
    (:declared-type "a type is declared for the elements")
    (:off-line "an input or an output is off-line, so elements don't pass in step"))
  "The situations, and what each means.")

(defun in-situation (situation value form)
  "Expect VALUE from FORM both optimized and unoptimized, and name SITUATION in the report."
  (assert (assoc situation *situations*))
  (expect-equal (list situation value) (list situation (both-ways form))))

(defun known-fault (situation value form fault &key (lisps '(:common-lisp)))
  "Expect that FORM fails to give VALUE, the right one, at least one way.
SITUATION is as for IN-SITUATION, or NIL.  FAULT is the name of the reason in kernel/FAULTS.md.
When the fault is gone this fails, and IN-SITUATION or EXPECT-EQUAL takes its place.
LISPS are the features of the Lisps that show it."
  (assert (and (or (null situation) (assoc situation *situations*)) (stringp fault)))
  (when (intersection lisps *features*)
    (let ((ways (mapcar #'(lambda (runner)
                            (handler-case (equal value (funcall runner form))
                              (error () nil)))
                        '(unoptimized optimized))))
      (expect-equal (list situation fault 'wrong)
                    (list situation fault (if (every #'identity ways) 'right 'wrong))))))

(defun classic-p ()
  "True if the tests run on the classic SERIES, and not on the kernel."
  (not (string= (package-name *tested-package*) '#:series-kernel)))

(defun fixed-fault (situation value form fault &key (lisps '(:common-lisp)) error)
  "Expect VALUE from FORM both ways on the kernel, and that the classic SERIES fails to give it.
The other arguments are as for KNOWN-FAULT.  With ERROR, a number, the kernel refuses FORM
with that error both ways instead."
  (if (classic-p)
      (known-fault situation value form fault :lisps lisps)
      (expect-equal (list situation (or error value))
                    (list situation (if error (error-number form) (both-ways form))))))

(defun does-not-apply (situation reason)
  "Say that SITUATION isn't possible for the name under test, for REASON."
  (assert (and (assoc situation *situations*) (stringp reason))))
