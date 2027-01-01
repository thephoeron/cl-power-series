;;;; kernel/graph/types.lisp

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

;;;; The types of series expressions, and warnings where a series meets what isn't one.

(in-package #:series-kernel)

;; TYPING
(cl:defun some-series-type-p (type)
  "True if TYPE is a type of series, or an OR or AND that has one."
  (cl:flet ((s-car-p (typ)
              (eq-car typ 'series)))
    (declare (dynamic-extent #'s-car-p))
    (or (s-car-p type)
        (and (or (eq-car type 'or)
                 (eq-car type 'and))
             (some #'s-car-p (cdr type))))))

;; TYPING
(cl:defun deserialize-type (type)
  "The type of the elements of a series of type TYPE."
  (cl:let ((cartyp (car type)))
    (cl:flet ((upgrade-type (typ)
                (if (eq-car typ 'series)
                    (cadr typ)
                    typ)))
      (declare (dynamic-extent #'upgrade-type))
      (if (eq cartyp 'series)
          (cadr type)
          (case cartyp
            (or (cons cartyp (mapcar #'upgrade-type (cdr type))))
            ;; The other parts are about the series, not its elements.
            (and (cl:let ((types (mapcar #'cadr
                                         (remove-if-not #'(lambda (part) (eq-car part 'series))
                                                        (cdr type)))))
                   (if (cdr types)
                       (cons cartyp types)
                       (car types))))
            (t type))))))

;; TYPING
(cl:defun truefy-type (type)
  "TYPE with T in the place of *."
  (cl:flet ((star2t (typ)
              (if (eq typ '*)
                  t
                  typ)))
    (declare (dynamic-extent #'star2t))
    (typecase type
      (list (cl:let ((cartyp (car type)))
              (if (or (eq cartyp 'or)
                      (eq cartyp 'and))
                  (cons cartyp (mapcar #'star2t (cdr type)))
                  type)))
      (t (star2t type)))))

;; TYPING
;; this is also used by PROTECT-FROM-SETQ in an odd way.
(cl:defun coerce-to-type (type ret)
  "Give the variable of the output RET the type TYPE, if that says more than the type it has, and
warn where one is a series and the other isn't. The walk over the variables that are set calls
this too."
  (when (eq type 'series)
    (setq type '(series t)))
  (when (not (eq type t))
    (when (and (not (some-series-type-p type))
               (series-var-p ret))
      (wrs 30 t "~%Series encountered where not expected."))
    (when (some-series-type-p type)
      (when (not (series-var-p ret))
        (wrs 31 t "~%Non-series value encountered where series expected."))
      (setq type (deserialize-type type))
      (setq type (truefy-type type)))
    (cl:let ((aux (find-aux (var ret) (aux (fr ret)))))
      (when (and aux (not (subtypep (cadr aux) type)))
        (setf (cadr aux) type)))))

;; This is only used by fragify
(cl:defun coerce-to-types (types frag)
  "FRAG, with as many outputs as TYPES has types, and of these types. Outputs that are missing are
NIL. TYPES can be *, for any outputs."
  (when (not (eq types '*))
    (cl:let ((n (length types))
             (current-n (length (rets frag))))
      (cond ((= n current-n))
            ((< n current-n)
             (mapc #'(lambda (r) (when (not (free-out r)) (kill-ret r)))
                   (nthcdr n (rets frag))))
            (t (dolist (v (n-gensyms (- n current-n) (symbol-name '#:xtra-)))
                 (+ret (make-sym :var v) frag)
                 (add-literal-aux frag v t nil))))
      (mapc #'coerce-to-type types (rets frag))))
  frag)
