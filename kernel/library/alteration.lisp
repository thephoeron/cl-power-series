;;;; kernel/library/alteration.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors, for the changes since SERIES 2.2.11.
;;;; The code is from s-code.lisp of SERIES, whose notice is:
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

;;;; ALTER and TO-ALTER.

(in-package #:series-kernel)

;; The alter form found probably refers to variables which are not OLD
;; itself. For this to be OK, these variables must never be renamed.
;; To ensure that, we must ensure that none of
;; these variables are ever inputs.  (Aux variables are not renamed
;; and return variables are not renamed as long as they are not also
;; inputs.)  This requires care on the part of all standard functions
;; that are alterable (i.e. scan) and particularly in to-alter which
;; would be much easier to write if it just passed the inputs through.
;;
;; This is ok because outputs never get renamed.  Also the input old
;; to the frag most likely never gets used, but this makes sure that
;; the dflow is logically correct.

(cl:defun find-alter-form (ret)
  "The form that alters an element of the output RET, or NIL. It comes from the fragment that made
the element, if others only passed it on. Nothing uses this: FIND-ALTER-FORMS took its place."
  (cl:let* ((v (var ret))
            (form (cadr (assoc v (alterable (fr ret))))))
    (if form
        form
        (dolist (a (args (fr ret)))
          (when (or (eq v (var a))
                    (equal (prolog (fr ret)) (makeprolog `((setq ,v ,(var a))))))
            (return (find-alter-form (prv a))))))))

;; A fragment can have several forms that alter the same output, as in this example,
;; and ALTER needs all of them:
;;
;; (defstruct vec x y z)
;;
;; (defun scan-vec (vec)
;;   (declare (optimizable-series-function))
;;   (to-alter (make-series (vec-x vec) (vec-y vec) (vec-z vec))
;;             #'(lambda (new-value index v)
;;                 (ecase index
;;                   (0 (setf (vec-x v) new-value))
;;                   (1 (setf (vec-y v) new-value))
;;                   (2 (setf (vec-z v) new-value))))
;;             (scan-range :from 0)
;;             (make-series vec vec vec)))
;;
;; (let ((vec (make-vec :x 1 :y 2 :z 3)))
;;   (alter (scan-vec vec) (series 0))
;;   vec)
(cl:defun find-alter-forms (ret)
  "The entries of the alterable outputs that alter an element of the output RET, or NIL. They come
from the fragment that made the element, if others only passed it on."
  (cl:let* ((v (var ret))
            (forms (remove-if-not #'(lambda (item)
                                      (eql v (car item)))
                                  (alterable (fr ret)))))
    (if forms
        forms
        (dolist (a (args (fr ret)))
          (when (or (eq v (var a))
                    (equal (prolog (fr ret)) (makeprolog `((setq ,v ,(var a))))))
            (return (find-alter-forms (prv a))))))))

;; API
(defS alter (destinations items)
  "(alter destinations items)

Alters the elements of the series DESTINATIONS to be those of the series ITEMS, in the object that
they come from, and returns NIL.  It stops at the end of the shorter series.  DESTINATIONS has to
be alterable, as a series from SCAN or TO-ALTER is."
  (fragl ((destinations) (items t)) ((result))
         ((gen generator (generator destinations))
          (result null nil))
         ()
         ()
         ((do-next-in gen #'(lambda () (go end)) items))
         ()
         ()
         nil) ; series dataflow constraint takes care
  :optimizer
  (cl:let ((ret (retify destinations)))
    (when (not (series-var-p ret))
      (rrs 5 "~%Alter applied to a series that is not known at compile time:~%"
           *call*))
    (cl:let ((all-forms (find-alter-forms ret))
             (frag (literal-frag '(((old t) (items t)) ((result)) ((result null))
                                   ()
                                   ((setq result nil))
                                   ()
                                   ()
                                   ()
                                   nil)))) ; series dataflow constraint takes care
      (unless all-forms
        (ers 65 "~%Alter applied to an unalterable series:~%" *call*))
      ;; Look through all forms that match and do the appropriate
      ;; thing so that the body has all alterable forms we need.  See
      ;; comments for FIND-ALTER-FORMS.
      (setf (body frag) (mapcar #'(lambda (f)
                                    (subst (var (cadr (args frag))) '*alt* (cadr f)))
                                all-forms))
      (apply-frag frag (list ret items))))
  :trigger t)

;; API
(defS to-alter (series alter-function &rest other-inputs)
  "(to-alter series alter-function &rest other-inputs)

Returns SERIES with ALTER-FUNCTION as what alters it.  When ALTER changes an element, it calls
ALTER-FUNCTION with the new value and the elements of the series OTHER-INPUTS at the same place."
  (progn (setq other-inputs (copy-list other-inputs))
         (cl:let ((series (generator series))
                  (others (mapcar #'generator other-inputs)))
           (make-phys
            :gen-fn
            #'(lambda ()
                ;; The name is for ECL and ABCL, where a RETURN in MAPCAR only leaves that.
                (block ended
                  (cons (cons (next-in series (return-from ended nil))
                              (mapcar #'(lambda (x) (next-in x (return-from ended nil)))
                                      others))
                        t)))
            :alter-fn
            #'(lambda (alter &rest other-info)
                (apply alter-function alter other-info)))))
  :optimizer
  (cl:let* ((params (list series))
            (frag (make-frag))
            (input-vars (n-gensyms (length other-inputs) (symbol-name '#:state-in-)))
            (state-vars (n-gensyms (length other-inputs) (symbol-name '#:state-)))
            (var (new-var 'items)))
    (+ret (make-sym :var var :series-var-p t) frag)
    (+arg (make-sym :var var :series-var-p t) frag)
    (multiple-value-setq (alter-function params)
      (handle-fn-arg frag alter-function params))
    (mapc #'(lambda (in-var state-var)
              (+arg (make-sym :var in-var :series-var-p t) frag)
              (add-aux frag state-var t)
              (push `(setq ,state-var ,in-var) (body frag)))
          input-vars state-vars)
    (setq params (append params other-inputs))
    (setf (alterable frag)
          `((,var (cl:funcall ,alter-function *alt* ,@state-vars) ,@state-vars)))
    (apply-frag frag params)))
