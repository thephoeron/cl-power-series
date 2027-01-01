;;;; kernel/merging/splitting.lisp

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

;;;; Phase 3: splitting the graph into parts that can be merged.

(in-package #:series-kernel)

;;; Splitting cuts up the graph at all of the correct places, and
;;; creates a lisp expression which, when evaluated will merge
;;; everything together.  Things are done this way so that all of the
;;; splitting will happen before any of the merging.  This makes error
;;; messages better and allows all the right code motion to happen
;;; easily.

;; This splits the graph by dividing it into two parts (part1 and
;; part2) so that to-follow is in part1, there is no data flow from
;; part2 to part1 and all of the data flow from part1 to part2
;; satisfies the predicate CROSSABLE.
;;
;; The splitting is done by marker propagation (using the marker
;; 2). The algorithm used has the effect of minimizing part1, which
;; among other things, guarantees that it is fully connected.
(cl:defun split-after (frag crossable)
  "The graph in two parts, as two values: FRAG with the fragments that have to be with it, and the
rest. Nothing goes from the second part to the first, and CROSSABLE is true for the output and the
input of each link that goes from the first to the second. The first part is as small as it can
be, so it's connected. This sets mark 2, and clears all marks at the end."
  (mark 2 frag)
  (cl:let ((to-follow (list frag)))
    (loop (when (null to-follow)
            (return nil))
          (cl:let ((frag (pop to-follow)))
            (dolist (a (args frag))
              (cl:let* ((r (prv a)))
                (when (= (marks (fr r)) 1) ; 1 but not 2
                  (push (fr r) to-follow)
                  (mark 2 (fr r)))))
            (dolist (r (rets frag))
              (dolist (a (nxts r))
                (when (and (= (marks (fr a)) 1) ; 1 but not 2
                           (not (cl:funcall crossable r a)))
                  (push (fr a) to-follow)
                  (mark 2 (fr a))))))))
  (cl:let ((part1 nil) (part2 nil))
    (dofrags (f 1)
      (if (marked-p 2 f)
          (push f part1)
          (push f part2)))
    (reset-marks 0)
    (values (nreverse part1) (nreverse part2))))

;;; This finds internal non-series dflows and splits the graph at that
;;; point. It may be necessary to cut more than one dflow when
;;; splitting.  Therefore, no matter how we do things, it will always
;;; be possible that either of the parts will have more non-series
;;; dflow in it.  To see this, note the following example:
;;;
;;; (let ((e (scan x)))
;;;   (values (foo (reverse (collect e)))
;;;           (collect-last e (car (bar y)))))
;;;
;;; The order of frags on the graph is going to be scan, collect,
;;; reverse, foo, bar, car, collect-last.  If you start on either the
;;; first frag, or the first non-series dflow, or the last frag, or
;;; the last dflow, there are going to be another non-series dflow in
;;; each half.  (Note starting from the front, the non-series dflow
;;; from car to collect-last is going to be pulled into the first
;;; part.  And in general, starting from the front puts lots of
;;; non-series dflow in the second part.)
;;;
;;; The best we can do is construct one part so that it is known that
;;; that part is connected.  The method used here ensures that the
;;; first part is connected by minimizing it.
;;;
;;; Note there is an implicit assumption here that making a cut
;;; through a bundle of isolated non-series dflows cannot convert a
;;; non-isolated one into an isolated one.  If this could happen, we
;;; would fail to detect some problems, and the overall theory would
;;; be overly strict.

;; This is only called from non-series-dflow-split
(cl:defun do-non-series-dflow-split (ret arg)
  "Split the graph at the link from RET to ARG, which carries no series, and split both parts
further. The value is a list that starts with DFLOW."
  (cl:let ((frag1 (fr ret))
           (frag2 (fr arg)))
    (cl:multiple-value-bind (part1 part2)
        (split-after frag1 #'(lambda (r a)
                               (declare (ignore r))
                               (not (series-var-p a))))
      (when (member frag2 part1)
        (rrs 21 "~%Constraint cycle passes through the non-series output ~
                  at the beginning of the data flow from:~%"
             (code frag1) "~%to:~%" (code frag2)))
      (setq part1 (non-series-dflow-split part1))
      (setq part2 (disconnected-split part2))
      `(dflow ,@(if (eq-car part1 'dflow)
                    (cdr part1)
                    (list part1))
              ,@(if (eq-car part2 'dflow)
                    (cdr part2)
                    (list part2))))))

;; HELPER
(defmacro doing-splitting (&body body)
  "Evaluate BODY with mark 1 on all fragments of the graph. A graph of one fragment is that
fragment, quoted."
  `(cond ((null (cdr *graph*)) (list 'quote (car *graph*)))
         (t (reset-marks 1) (prog1 (progn ,@body) (reset-marks 0)))))

;; HELPER
(defmacro doing-splitting1 (&body body)
  "Evaluate BODY with mark 1 on all fragments of the graph. A graph of one fragment stays as it is."
  `(cond ((null (cdr *graph*)) *graph*)
         (t (reset-marks 1) (prog1 (progn ,@body) (reset-marks 0)))))

(cl:defun non-series-dflow-split (*graph*)
  "The graph, split at each link that carries no series."
  (doing-splitting1
    (block top
      (dofrags (f)
        (dolist (ret (rets f))
          (when (not (series-var-p ret))
            (dolist (arg (nxts ret))
              (when (marked-p 1 (fr arg))
                (return-from top (do-non-series-dflow-split ret arg)))))))
      *graph*)))

;; We have to do non-dflow splitting and non-series-dflow-splitting
;; separately in order to get error messages about non-isolated
;; non-series dflow right. This breaks the expression up at points
;; where there is no data flow between the subexpressions.  Since the
;; size of part1 is minimized it is known that part1 must be fully
;; connected.

(cl:defun disconnected-split (*graph*)
  "The graph, split where no link goes from one part to another, and then at each link that carries
no series. The value is a graph, or a list that starts with DFLOW or NO-DFLOW and has the parts."
  (doing-splitting1
    (cl:multiple-value-bind (part1 part2)
        (split-after (car *graph*) #'(lambda (r a) (declare (ignore r a)) nil))
      (cond ((null part2) (non-series-dflow-split part1))
            (t (setq part1 (non-series-dflow-split part1))
             (setq part2 (disconnected-split part2))
             `(no-dflow ,part1
                        ,@(if (eq-car part2 'no-dflow)
                              (cdr part2)
                              (list part2))))))))

;; The following breaks the expression up at all the points where
;; there is no series data flow between the subexpressions.
;; Non-series port isolation guarantees that this split is possible,
;; cutting only non-series dflows. (If there is no data flow, you
;; might not have to cut any data flow.)  If *graph* is a complete
;; expression (i.e., one that does not have any series inputs or
;; outputs overall), then the subexpressions cannot have external
;; series inputs or outputs.
;;
;; Non-series splitting typically breaks the expression up into a
;; large number of fragments.  Great care is taken to make sure that
;; these fragments will be reassembled without changing their order.
;; This is important so that the user's side-effects will look
;; reasonable.  Careful attention has to be paid to the dflow
;; constraints when figuring out where to put the series
;; subexpressions.  They are put where the last fn in them suggests,
;; within the limits of dflow.
;;
;; Note that the only way the user can write something that has some
;; side-effects is to write a side-effect expression that turns into a
;; non-series-computation (via isolate-non-series) or to write
;; something in a functional argument to a higher-order series
;; function.  The functions here make things come out pretty well in
;; the first case; there is not much anybody could do about the second
;; case.

(definline order-num (frags)
  (position (car (last frags)) *graph*))

(cl:defun reorder-frags (form)
  "The graphs in FORM, a value of DISCONNECTED-SPLIT, in the order that their last fragments have in
the expression, as far as the links allow."
  (cond ((eq-car form 'dflow) (mapcan #'reorder-frags (cdr form)))
        ((eq-car form 'no-dflow)
         (cl:let ((sublists (mapcar #'reorder-frags (cdr form)))
                  (result nil) min-num min-sublist)
           (setq sublists
                 (mapcar #'(lambda (l) (cons (order-num (car l)) l)) sublists))
           (loop (when (null (cdr sublists))
                   (return (nreconc result (cdr (car sublists)))))
                 (setq min-num (car (car sublists)) min-sublist (car sublists))
                 (dolist (sub (cdr sublists))
                   (when (< (car sub) min-num)
                     (setq min-num (car sub) min-sublist sub)))
                 (push (pop (cdr min-sublist)) result)
                 (if (null (cdr min-sublist))
                     (setq sublists (delete min-sublist sublists))
                     (setf (car min-sublist) (order-num (cadr min-sublist)))))))
        (t (list form))))

;; At this next stage, we split based on off-line ports.  (Note that all
;; non-series splitting must be totally complete at this time.)  Several
;; other things are important to keep in mind.  First, whenever we split on
;; an off-line output that has more than one dflow from it to on-line ports,
;; we insert a dummy identity frag so that there will be only one dflow from
;; the off-line port to on-line ports (the multiple dflows come from the
;; output of the dummy frag).  There are three benefits to this.  First,
;; doing this allows us to make the split cutting only one dflow arc.  This
;; guarantees that both parts remain connected and therefore we don't have to
;; call disconnected-split again.
;;
;; Second, when checking for isolation when doing splitting at the
;; same time, we need to have the property that doing a split cannot
;; cause a non-isolated arc to become isolated.  If we cut more than
;; one series dflow when splitting we could make something else be
;; isolated. Consider the program below.
;;
;; (let ((e (split #'plusp (scan x))))
;;   (collect (#M+ e (f (g e)))))
;;
;; Note that the offline output of split is isolated, but neither the
;; input of f or the output of g is isolated.  If you cut both dflows
;; from the split when doing a split, these two ports look isolated in
;; the part they are in.
;;
;; Third, the dummy frag helps keep things straight during later
;; merging.  The key problem is that if there is more than one on-line
;; destination port, then we must make sure that they stay on-line,
;; because they may not be isolated.  The dummy frag essentially
;; records the requirement that the destinations must keep in
;; synchrony.
;;
;; Note that when splitting, things will come out exactly the same no
;; matter which part is minimized, because the whole expression is
;; connected and there is no non-series dflow.  As a result, there
;; cannot be more than one way to split the expression---Every
;; function must be forced to one half or the other.
;;
;; By the same argument used with regard to non-series dflow, either
;; part can still have off-line ports in it that have not been split
;; on.
;;
;; Note that even if the whole does not have any external series
;; ports, the two pieces can.  At least one will be off-line, the
;; other can be on-line.  Note that if the splitting is being done
;; based on an off-line input, then the output in part one can be used
;; in more than one place.  In particular, it can be used by another
;; off-line input which is now still in part1.  This forces complex
;; merging cases to be handled.

;; This is only called from off-line-split
(cl:defun insert-off-line-dummy-frag (ret args)
  "Put a fragment that changes nothing between the output RET and its inputs ARGS, and return its
input."
  (cl:let* ((var (new-var 'oo))
            (dummy-ret (make-sym :var var :series-var-p t))
            (dummy-arg (make-sym :var var :series-var-p t))
            (dummy-frag (make-frag :code (code (fr (car (nxts ret)))))))
    (+arg dummy-arg dummy-frag)
    (+ret dummy-ret dummy-frag)
    (dolist (arg args)
      (-dflow ret arg)
      (+dflow dummy-ret arg))
    (+dflow ret dummy-arg)
    (cl:let ((spot (member (fr ret) *graph*)))
      (rplacd spot (cons dummy-frag (cdr spot))))
    (mark 1 dummy-frag) ; it belongs to the part that is being split
    dummy-arg))

;; This is only called from off-line-split
(cl:defun do-off-line-split (ret arg)
  "Split the graph at the link from RET to ARG, one of which at least is off-line, and split both
parts further. The value is the form that merges them."
  (cl:let ((frag1 (fr ret))
           (frag2 (fr arg)))
    (cl:multiple-value-bind (part1 part2)
        (split-after frag1 #'(lambda (r a)
                               (and (eq r ret) (eq a arg))))
      (when (member frag2 part1)
        (if (off-line-spot arg)
            (rrs 23 "~%Constraint cycle passes through the off-line input ~
                       at the end of the data flow from:~%"
                 (code frag1) "~%to:~%" (code frag2)))
        (rrs 22 "~%Constraint cycle passes through the off-line output ~
                       at the start of the data flow from:~%"
             (code frag1) "~%to:~%" (code frag2)))
      `(off-line-merge ,(off-line-split part1) ',ret
                       ,(off-line-split part2) ',arg))))

(cl:defun off-line-split (*graph*)
  "The form that merges the graph, split at each link that has an off-line port."
  (doing-splitting
    (block top
      (dofrags (f)
        (dolist (ret (rets f))
          (cl:let ((args nil))
            (dolist (arg (nxts ret))
              (when (marked-p 1 (fr arg))
                (cond ((off-line-spot arg)
                       (setq args (list arg))
                       (return nil))
                      ((off-line-spot ret)
                       (push arg args)))))
            (when args
              (when (and (cdr args) (off-line-spot ret))
                (setq args (list (insert-off-line-dummy-frag ret args))))
              (return-from top (do-off-line-split ret (car args)))))))
      `(on-line-merge ',*graph*))))

;; This is only called from do-splitting
(cl:defun non-series-split (*graph*)
  "The form that merges the graph, split where no series goes from one part to another, and then at
the off-line ports."
  (cl:let ((subexprs (disconnected-split *graph*)))
    (setq subexprs (reorder-frags subexprs))
    (cons 'non-series-merge-list
          (mapcar #'off-line-split subexprs))))

;; This is only called from mergify
(cl:defun do-splitting (*graph*)
  "The form that merges the graph. All splitting is done before any of the merging."
  (reset-marks 0)
  (non-series-split *graph*))
