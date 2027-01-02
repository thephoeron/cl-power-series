;;;; kernel/merging/off-line.lisp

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

;;;; Phase 4: merging fragments that are linked by off-line ports.

(in-package #:series-kernel)

;;; Two frags are connected by dflow touching at least one off-line
;;; port. (Even in complete expressions, there can be extraneous
;;; series ports.  (e.g., going to other subexpressions created in
;;; other splits.) However, any dflow touching these ports must be
;;; isolated.) Note that if the output port is on-line there may be
;;; other dflow starting on it other than the one in question.
;;;
;;; The first difficulty in this case involves termination.  With
;;; regard to the second frag, there is no problem.  If the second
;;; frag is the first to stop, then it must have produced all its
;;; outputs.  If the first frag is the first to stop, then it must
;;; have produced all its outputs which either means that the second
;;; must also stop, or the second will catch the termination of the
;;; first.
;;;
;;; Further there is no trouble with the first frag as long as either
;;; (1) the second frag has no termination points other than the one
;;; in question (i.e., has no series inputs without off-line-exits
;;; other than possibly the one in question and cannot by itself
;;; terminate) or (2) the first frag does not have any output points
;;; other than the one in question (i.e., has no other outputs, and
;;; does not have the must-run flag set) and this output is not used
;;; anywhere other than by the input in question.  In case (1) running
;;; the second frag forces the complete running of the first frag.  In
;;; case (2), it does not matter if the first frag is run completely
;;; or not.
;;;
;;; If neither of the cases above applies, we have to do some hard
;;; work.  We know that the destination frag is a termination point
;;; and either, (a) the source frag has a non-series output or has the
;;; must-run flag set or (b) there is data flow from series outputs of
;;; the source frag to more than one place (i.e., either fan out from
;;; one, or dflow from two different ones).
;;;
;;; In case (a) things are simple, we just have to change the
;;; destination frag so that it always reads all of the elements of
;;; the input in question. This can be done by catching the
;;; termination of the frag caused by other things, and using a flag
;;; to force execution to continue until the input runs out.  This
;;; transformation causes all the other series ports to become
;;; off-line.
;;;
;;; Case (b) is more complex, the source frag might not be able to
;;; terminate at all, and even if it can, it might not terminate soon
;;; enough.  We must look at all of the destinations of dflow from it
;;; (not just the one we are looking at now) and see which ones of
;;; them are termination points.  What we want is for the source to
;;; terminate exactly when all of the destinations terminate (if
;;; ever).  If at least one of the destinations is not a termination
;;; point, then we can proceed exactly as in case (a).  If all of them
;;; are, then we can still proceed the same, but we have to add tests
;;; that cause termination as soon as all of the destinations have
;;; stopped.  This requires flags to be set in the destinations.  The
;;; non-series outputs of case (a) can have such flags as well.  The
;;; goals of a frag (see merging/on-line) keep track of them.
;;;
;;; (Note that we could probably use simpler frags and things if we
;;; figured out all the places where we were going to have to do this
;;; before merging the on-line subexpressions in the first place.
;;; However, this would make the code more complex and is not worth
;;; doing given that it is rather unlikely for series expressions to
;;; have more than one output in any case.  Note that the prior
;;; version of this macro package just outlawed every problematical
;;; case.)
;;;
;;; The second difficulty involves actually doing the merging.
;;;
;;;   A- The ret is off-line and the arg is on-line.  There are two
;;;   basic ways in which this can be handled.
;;;
;;;  A1- The most straightforward way is to insert the arg frag into
;;;  the off-line-spot in the ret-frag.  This is very simple and
;;;  allows on-line inputs and outputs of the ret-frag to remain
;;;  unchanged.  However, on-line inputs and outputs of the arg-frag
;;;  are forced to become off-line.
;;;
;;;  A2- The ret-frag is turned inside out and converted into an
;;;  enumerator, which has on-line data flow to the arg-frag.  This
;;;  requires the use of a flag variable, and the making off-line of
;;;  any on-line inputs or outputs of the ret-frag.  However, it
;;;  allows any extraneous inputs and outputs of the arg-frag to
;;;  remain unchanged.
;;;
;;;  If either of the two frags has no extraneous on-line ports, then
;;;  the appropriate combination method above is used and everything
;;;  works out great. If they both have extraneous on-line ports, then
;;;  whichever one has fewer of these ports has them changed to
;;;  off-line ports and the appropriate process above is then applied.
;;;
;;; In either case, special care has to be taken to ensure that the
;;; off-line output will still exist if it is used some place other
;;; than in the arg-frag. (It is possible that it will exist, but will
;;; get changed to on-line.  This does not cause confusion since the
;;; input it is connected to must be off-line--otherwise there would
;;; be only one dflow from the output.)
;;;
;;;   B- The ret is on-line and the arg is off-line.  This case is
;;;   closely analogous to the one above.  Again, there are two basic
;;;   ways to proceed.
;;;
;;;  B1- The most straightforward way is to insert the ret frag into
;;;  the off-line-spot in the arg-frag.  This has the feature that it
;;;  is very simple and allows all on-line inputs and outputs of the
;;;  arg-frag to remain unchanged. However, on-line inputs and outputs
;;;  of the ret-frag are forced to become off-line.
;;;
;;;  B2- The arg-frag is turned inside out and converted into a
;;;  reducer which receives on-line data flow from the ret-frag.  This
;;;  requires the use of a flag variable, and it forces off-line any
;;;  extraneous on-line inputs or outputs of the arg-frag.  However,
;;;  it allows any extraneous inputs and outputs of the ret-frag to
;;;  remain unchanged.
;;;
;;; If either of the two frags has no extraneous ports, then the
;;; appropriate combination method above is used and everything works
;;; out great.  If they both have extraneous ports then whichever has
;;; fewer has them changed to off-line and things proceed as above.
;;;
;;;   C- the ret and arg are both off-line.  Here it is not possible
;;;   to simultaneously substitute the frags into each other.
;;;   However, it is possible to combine them after A2 is applied to
;;;   the ret-frag or B2 is applied to the arg-frag.  Again this
;;;   presents two options and it is possible to preserve either the
;;;   extraneous ports of the ret-frag or the arg-frag, but not both.
;;;
;;; Note we have to be prepared for the general case more often than
;;; you might expect, because the combination process can cause ports
;;; to become off-line.

(cl:defun some-other-termination (arg)
  "True if the fragment of the input ARG can end the loop, by itself or by an input other than ARG."
  (or (active-terminator-p (fr arg))
      (plusp (count-if #'(lambda (a)
                           (and (not (eq a arg))
                                (series-var-p a)
                                (not (off-line-exit a))))
                       (args (fr arg))))))

(cl:defun count-on-line (frag)
  "How many on-line series ports FRAG has."
  (+ (length (find-on-line (args frag))) (length (find-on-line (rets frag)))))

;; With an off-line-exit, READY-TO-TERMINATE is also set when the input ends, after which the
;; frag goes on.  So a test needs another flag there.  The property ENDING says where to set it
;; if there is such a test.
(cl:defun make-read-arg-completely (arg &optional (may-end nil))
  "Let the fragment of the input ARG read all of ARG, also after it would have ended. Two values:
the flag that is set when the fragment ends by itself, and the label to go to for that. Both are
NIL if it never does. MAY-END says that it can still come to that."
  (cl:let* ((frag (fr arg))
            (terminates-p (or may-end (some-other-termination arg)))
            (B (when terminates-p (new-var 'bbb)))
            (C (new-var 'ccc))
            (flag (new-var 'ready-to-terminate))
            (done (when terminates-p
                    (if (off-line-exit arg) (new-var 'terminated) flag))))
    (make-ports-off-line frag nil)
    (when terminates-p
      (dolist (a (args frag))
        (when (and (not (eq a arg)) (not (off-line-exit a)))
          (setf (off-line-exit a) B)))
      (nsubst B end (body frag)))
    (add-literal-aux frag flag 'boolean nil)
    (when (not (member done (list nil flag)))
      (setf (get done 'ending) B))
    (setf (body frag)
          (nsubst-inline (if (not (off-line-exit arg))
                             `(,@(when terminates-p
                                   `((go ,C) ,B (setq ,flag t)))
                               ,C ,(off-line-spot arg) (if ,flag (go ,C)))
                             (cl:let ((CF (new-var 'CF))
                                      (CD (new-var 'CD))
                                      (exit (off-line-exit arg)))
                               (setf (off-line-exit arg) CF)
                               `(,@(when terminates-p
                                     `((go ,C) ,B (if ,flag (go ,end)) (setq ,flag t)))
                                 ,C ,(off-line-spot arg) (go ,CD)
                                 ,CF (if ,flag (go ,end)) (setq ,flag t) (go ,exit)
                                 ,CD (if ,flag (go ,C)))))
                         (off-line-spot arg) (body frag)))
    (values done B)))

(cl:defun convert-to-enumerator (ret off-line-exit)
  "The fragment of RET, an off-line output, turned inside out, so that RET is on-line. Its other
ports become off-line. OFF-LINE-EXIT is the label to go to when an input ends, or NIL."
  (cl:let ((frag (fr ret)))
    (make-ports-off-line frag off-line-exit)
    (cl:let* ((tail (member (off-line-spot ret) (body frag)))
              (head (ldiff (body frag) tail))
              (flag (new-var 'flg))
              (e (new-var 'e)))
      (setf (off-line-spot ret) nil)
      (add-literal-aux frag flag 'boolean nil)
      (setf (body frag)
            `((when (null ,flag) (setq ,flag t) (go ,e))
              ,@(cdr tail)
              ,e ,@head)))
    frag))

(cl:defun falls-through-p (body)
  "True if BODY only passes labels and jumps between its start and its end."
  (do ((l body (if (eq-car (car l) 'go)
                   (member (cadar l) body)
                   (cdr l))))
      ((null l) t)
    (when (not (or (symbolp (car l))
                   (and (eq-car (car l) 'go) (member (cadar l) (cdr l)))))
      (return nil))))

(cl:defun convert-to-reducer (arg &optional (ret-frag nil))
  "The fragment of ARG, an off-line input, turned inside out, so that it reads ARG at its start. Its
outputs become off-line. What it does before it first reads the input comes first of all, in the
body of RET-FRAG, since there may be no element at all. Without a RET-FRAG it has to be nothing."
  (cl:let ((frag (fr arg)))
    (make-outputs-off-line frag)
    (cl:let* ((tail (member (off-line-spot arg) (body frag)))
              (head (ldiff (body frag) tail))
              (flag (new-var 'fl))
              (M (new-var 'm))
              (N (new-var 'n)))
      (add-literal-aux frag flag 'boolean nil)
      (cond ((or (null ret-frag) (falls-through-p head))
             (setf (body frag)
                   `((if (null ,flag) (go ,M))
                     ,N ,@(cdr tail)
                     ,M ,@head
                     (when (null ,flag) (setq ,flag t) (go ,N)))))
            (t
             (make-inputs-off-line ret-frag nil)
             (setf (body ret-frag) `((if (null ,flag) (go ,M)) ,N ,@(body ret-frag)))
             (setf (body frag)
                   `(,@(cdr tail)
                     ,M ,@head
                     (when (null ,flag) (setq ,flag t) (go ,N)))))))
    frag))

(cl:defun substitute-in-output (ret arg)
  "Put the body of ARG's fragment into that of RET's, where the off-line output RET has its
elements."
  (cl:let ((ret-frag (fr ret))
           (arg-frag (fr arg)))
    (make-ports-off-line arg-frag (off-line-exit arg))
    (setf (body ret-frag)
          (nsubst-inline (body arg-frag) (off-line-spot ret) (body ret-frag)
                         (nxts ret)))
    (setf (body arg-frag) nil)))

(cl:defun substitute-in-input (ret arg)
  "Put the body of RET's fragment into that of ARG's, where the off-line input ARG takes its
elements."
  (cl:let ((ret-frag (fr ret))
           (arg-frag (fr arg))
           (ex (off-line-exit arg)))
    (make-ports-off-line ret-frag ex)
    (when ex
      (dolist (a (args (fr ret)))
        (when (and (series-var-p a) (not (off-line-exit a)))
          (setf (off-line-exit a) ex)))
      (nsubst ex end (body ret-frag)))
    (setf (body arg-frag)
          (nsubst-inline (body ret-frag) (off-line-spot arg) (body arg-frag)))
    (setf (body ret-frag) nil)))

;; When the ret-frag is merged with the arg-frag, what the arg-frag is needed for takes the
;; place of the dflow between them.  If the arg-frag reads all of its input, this is only that
;; DONE gets set, which happens at the label ENDING.  The arg-frag comes there by itself, or
;; once its own needs are met.
;;
;; The flags of the dflow say that no more elements come.  Without an EXIT that ends the
;; arg-frag as well.  With one the arg-frag goes on from there, once the ret-frag has ended.  So
;; what the ret-frag is needed for before that is a goal of its own, with that label.
(cl:defun merge-goals (ret-goals ret arg-goals arg exit done ending)
  "The goals of a frag with RET-GOALS and one with ARG-GOALS, merged along the dflow RET to ARG.
The second value is a list of those that need tests now.  The others have theirs, or can't be met."
  (cl:let ((ret-needs (cdar ret-goals))
           (arg-needs (cdar arg-goals))
           (untested nil))
    (labels ((dflow-p (need)
               (and (eq (caar need) ret) (eq (cdar need) arg)))
             (new-needs (flags)
               (if done
                   (list (list* nil done flags))
                   (mapcar #'(lambda (need) (cons (car need) (append (cdr need) flags)))
                           arg-needs)))
             (elements-needs (needs)
               (mapcan #'(lambda (need)
                           (cond ((not (dflow-p need)) (list need))
                                 ((null (cdr need)) (new-needs nil))
                                 (done (list (list* nil done (cdr need))))
                                 (t (list (cons nil (cdr need))))))
                       needs))
             (make-goal (label needs old-needs)
               (cl:let ((goal (cons label needs)))
                 (when (and (can-be-met-p needs)
                            (or (not (can-be-met-p old-needs))
                                (and done (some #'dflow-p old-needs))))
                   (push goal untested))
                 goal)))
      (cl:let ((dflow (find-if #'dflow-p ret-needs)))
        (values
         (append (list (make-goal end
                                  (append (remove dflow ret-needs :test #'eq)
                                          (when (or exit dflow)
                                            (new-needs (when (not exit) (cdr dflow)))))
                                  ret-needs))
                 (when (and exit (or (null dflow) (cdr dflow)))
                   (list (make-goal exit (elements-needs ret-needs) ret-needs)))
                 (mapcar #'(lambda (goal)
                             (make-goal (car goal) (elements-needs (cdr goal)) (cdr goal)))
                         (cdr ret-goals))
                 (when (and done (not (can-be-met-p arg-needs)))
                   (list (cons ending arg-needs)))
                 (cdr arg-goals))
         untested)))))

(cl:defun off-line-merge (ret-frag ret arg-frag arg)
  "RET-FRAG and ARG-FRAG in one fragment. The output RET goes to the input ARG, and one of the two
at least is off-line."
  (cl:let* ((ret-goals (frag-goals ret-frag))
            (arg-goals (frag-goals arg-frag))
            (may-end (can-be-met-later-p (cdar arg-goals)))
            (done nil)
            (ending nil)
            (exit nil)
            (result nil))
    (when (and (or may-end (some-other-termination arg))
               (or (> (length (rets ret-frag)) 1)
                   (must-run ret-frag)
                   (> (length (nxts ret)) 1)))
      (cl:multiple-value-setq (done ending) (make-read-arg-completely arg may-end)))
    (setq exit (off-line-exit arg))
    (handle-dflow (fr ret) #'(lambda (r a) (declare (ignore r)) (eq (fr a) arg-frag)))
    (cl:let* ((ret-rating (count-on-line ret-frag))
              (arg-rating (count-on-line arg-frag)))
      (cond ((not (off-line-spot arg))
             (if (> arg-rating ret-rating)
                 (convert-to-enumerator ret nil)
                 (substitute-in-output ret arg)))
            ((not (off-line-spot ret))
             (if (and (> ret-rating arg-rating) (null (off-line-exit arg)))
                 (convert-to-reducer arg ret-frag)
                 (substitute-in-input ret arg)))
            (t (cond ((and (> ret-rating arg-rating) (null (off-line-exit arg)))
                      (convert-to-reducer arg ret-frag)
                      (substitute-in-output ret arg))
                     (t (convert-to-enumerator ret (off-line-exit arg))
                      (substitute-in-input ret arg))))))
    (setq result (merge-frags ret-frag arg-frag))
    (cl:multiple-value-bind (goals untested)
        (merge-goals ret-goals ret arg-goals arg exit done ending)
      (push (cons result goals) *goals*)
      (dolist (goal untested)
        (go-when-needs-are-met (list result) goal)))
    (maybe-de-series result)))
