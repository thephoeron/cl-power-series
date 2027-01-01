;;;; kernel/code-generation/physical.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors, for the changes since SERIES 2.2.11.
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

;;;; Fragments that take or return physical series, for unoptimized code.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (cl:defun do-alter-prop (value gen)
    (if (alter-fn (gen-base gen))
        (cons value (current-alter-info gen))
        value))

  ;; alter-info has priority
  (cl:defun out-value (ret alter-prop flag-off-line?)
    (cl:let* ((var (var ret))
              (alter-info (cdr (assoc var (alterable (fr ret))))))
      (values (cond (alter-info `(list ,var ,@(cdr alter-info)))
                    (alter-prop `(do-alter-prop ,var ,(cdr alter-prop)))
                    ((and flag-off-line? (off-line-spot ret)) `(list ,var))
                    (t var))
              (cond (alter-info
                     (cl:let ((alter (new-var 'alter)))
                       `#'(lambda (,alter ,@(cdr alter-info))
                            ,(subst alter '*alt* (car alter-info)))))
                    (alter-prop `(alter-fn ,(car alter-prop)))))))

  ;; This is used to allow a fragment to accept a physical series in
  ;; lieu of one computed be another frag.
  (cl:defun add-physical-interface (arg)
    (cl:let ((frag (fr arg))
             (var (var arg))
             (off-line-spot (off-line-spot arg))
             (off-line-exit (off-line-exit arg))
             (series (new-var 'series))
             (generator (new-var 'generator)))
      (setf (var arg) series)
      (setf (series-var-p arg) nil)
      (setf (off-line-spot arg) nil)
      (setf (off-line-exit arg) nil)
      (add-aux frag var t)
      (add-nonliteral-aux frag generator 'generator `(generator ,series))
      (if (not off-line-spot)
          (push `(setq ,var (next-in ,generator (go ,end))) (body frag))
          (setf (body frag)
                (nsubst-inline
                 `((setq ,var (next-in ,generator
                                (go ,(cond (off-line-exit) (t end))))))
                 off-line-spot (body frag))))
      generator))

  ;; This turns a series output into a non-series output returning a
  ;; physical series. (Note this assumes that if alterability is being
  ;; propogated, the corresponding input has already been changed
  ;; using add-physical-interface.  Alter-prop is a cons of the new
  ;; input var (a physical series) and the var holding the generator.)

  (cl:defun add-physical-out-interface (ret alter-prop)
    (cl:let* ((frag (fr ret))
              (off-line-spot (off-line-spot ret))
              (new-list (new-var 'list))
              (new-out (new-var 'out)))
      (cl:multiple-value-bind (out-value alterer) (out-value ret alter-prop nil)
        (cl:let* ((new-body-code `((push ,out-value ,new-list)))
                  (new-epilog-code
                   `(setq ,new-out (make-phys :data-list (nreverse ,new-list)
                                              :alter-fn ,alterer))))
          (setf (var ret) new-out)
          (setf (series-var-p ret) nil)
          (setf (off-line-spot ret) nil)
          (add-literal-aux frag new-list 'list '())
          (add-aux frag new-out 'series)
          (if (not off-line-spot)
              (setf (body frag) (nconc (body frag) new-body-code))
              (setf (body frag)
                    (nsubst-inline new-body-code off-line-spot (body frag))))
          (push new-epilog-code (epilog frag))
          frag))))

  ;; This is used when optimization is not possible.
  ;;
  ;; It makes one main physical frag that computes the series returned
  ;; by frag. (If there is more than one output, then several
  ;; subsidiary frags have to be created to pick the right values
  ;; out.)
  ;;
  ;; It assumes that actual-args must be a list of variables.

  ;; This is only called from frag->physical
  (cl:defun precompute-frag->physical (frag alter-prop-alist)
    (dolist (r (rets frag))
      (when (series-var-p r)
        (add-physical-out-interface r (cdr (assoc (var r) alter-prop-alist)))))
    (cl:let ((*last-series-loop* nil) (*user-names* nil))
      (declare (special *last-series-loop* *user-names*))
      (codify frag)))

  ;; This is only called from series-frag->physical
  (cl:defun f->p-off-line (i frag new-out out-values done flag)
    (cl:let* ((ret (nth i (rets frag)))
              (off-line-spot (off-line-spot ret))
              (restart (new-var 'restart))
              (out-value (if (null (cdr out-values))
                             (car out-values)
                             `(list ,@(mapcar #'(lambda (r o)
                                                  (when (eq r ret) o))
                                              (rets frag) out-values))))
              (new-body-code `((setq ,new-out (cons ,out-value t))
                               (setq ,flag ,i)
                               (go ,done)
                               ,restart)))
      (push `(if (= ,flag ,i) (go ,restart)) (body frag))
      (setf (body frag) (nsubst-inline new-body-code off-line-spot (body frag)))))

  ;; This is only called from series-frag->physical
  (cl:defun f->p-on-line (frag new-out out-values done flag)
    (cl:let* ((out-value (if (null (cdr out-values))
                             (car out-values)
                             `(list ,@(mapcar #'(lambda (r o)
                                                  (when (not (off-line-spot r)) o))
                                              (rets frag) out-values))))
              (new-body-code `((setq ,new-out (cons ,out-value t))
                               ,@(when flag
                                   `((setq ,flag -1)))
                               (go ,done))))
      (setf (body frag) (nconc (body frag) new-body-code))))

  (cl:defun image-of-non-null-datum-th (g datum)
    (cl:let (item)
      (loop (setq item (nth datum (basic-do-next-in g)))
            (when (or (null (gen-state g)) (not (null item)))
              (return item)))))

  (cl:defun car-image-of-non-null-datum-th (g datum)
    (car (image-of-non-null-datum-th g datum)))

  ;; This is only called from frag->physical
  (cl:defun series-frag->physical (frag alter-prop-alist)
    (cl:let* ((out-values nil)
              (alterers nil)
              (done-on-line nil)
              (new-out (new-var 'item))
              (n (length (rets frag)))
              (done (new-var 'done))
              (rts (rets frag))
              (flag (when (some #'off-line-spot rts)
                      (new-var 'flag)))
              (label (when flag
                       (new-var 'l))))
      (dolist (r (reverse rts))
        (cl:multiple-value-bind (out-value alterer)
            (out-value r (cdr (assoc (var r) alter-prop-alist)) (not (= n 1)))
          (push out-value out-values)
          (push alterer alterers)))
      (when flag
        (add-literal-aux frag flag 'fixnum -1)
        (push label (body frag)))
      (dotimes (i n)
        (cond ((off-line-spot (nth i (rets frag)))
               (f->p-off-line i frag new-out out-values done flag))
              ((not done-on-line)
               (setq done-on-line t)
               (f->p-on-line frag new-out out-values done flag))))
      (cl:let* ((basic-out (new-var 'series-of-lists))
                (code `(make-phys
                        :alter-fn ,(when (= n 1) (car alterers))
                        :gen-fn #'(lambda ()
                                    (cl:let (,new-out)
                                      (tagbody ,@(body frag)
                                               ,@(when (and flag (not done-on-line))
                                                   `((go ,label)))
                                               ,@(when (branches-to end (body frag)) `(,end))
                                               ,@(epilog frag)
                                               (setq ,new-out nil)
                                       ,done)
                                      ,new-out)))))
        (when (not (= n 1))
          (setq code
                `(cl:let ((,basic-out ,code))
                   (values
                    ,@(mapcar
                       #'(lambda (i r a)
                           `(make-image-series
                             :alter-fn ,a
                             :image-base ,basic-out
                             :image-datum ,i
                             :image-fn ,(cond ((and (not a) (off-line-spot r))
                                               '#'car-image-of-non-null-datum-th)
                                              ((notany #'off-line-spot (rets frag))
                                               '#'image-of-datum-th)
                                              (t '#'image-of-non-null-datum-th))))
                       (n-integers n) (rets frag) alterers)))))
        (codify-1 (aux frag) (prolog frag) (list code)))))

  (cl:defun frag->physical (frag actual-args &optional (force-precompute? nil))
    (cl:let ((alter-prop-alist
              (mapcar #'(lambda (a actual)
                          (prog1 (when (series-var-p a)
                                   (list* (var a) actual
                                          (add-physical-interface a)))
                            (nsubst actual (var a) frag)))
                      (args frag) actual-args)))
      (setf (args frag) nil)
      (if (or force-precompute? (wrappers frag)
              (some #'(lambda (r) (not (series-var-p r))) (rets frag)))
          (precompute-frag->physical frag alter-prop-alist)
          (series-frag->physical frag alter-prop-alist)))))
