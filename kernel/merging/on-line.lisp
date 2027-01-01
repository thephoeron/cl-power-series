;;;; kernel/merging/on-line.lisp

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

;;;; Phase 4: merging fragments that are linked by on-line ports, or by no series.

(in-package #:series-kernel)

;;; The merging of frags into a single frag follows the pattern of
;;; splitting determined above.  At the leaves of the tree of splits
;;; are subexpressions where some number of frags are connected solely
;;; by on-line series data flow.  All these frags are combined into a
;;; single frag in one step.  As long as every termination point is
;;; connected to every output point, this is a trivial operation.  If
;;; not, flags and such have to be inserted to ensure that the result
;;; will have the property that all of the outputs are produced as
;;; soon as ANY input runs out of elements.
;;;
;;; After this is done, things proceed by doing two different kinds of
;;; mergings based on the two different types of splitting.  One case
;;; is particularly simple.  Merging frags connected by non-series data
;;; flow or no data flow at all, is trivial.
;;;
;;; Merging frags connected by series dflow touching at least one
;;; off-line port is where the key difficulties lie.  There are three
;;; areas of trouble. First, things have to be carefully arranged so
;;; that termination will work out right in situations where not every
;;; termination point is connected to every output.  Second, if an
;;; off-line output is connected to an off-line input, one of the
;;; frags has to be turned inside out.
;;;
;;; Third, operations concerning these issues and even the simple
;;; cases of off-line merging can convert extraneous on-line ports
;;; (one not directly participating in the merging) into off-line
;;; ports.
;;;
;;; (One issue here is that we must be sure that this port is
;;; isolated. We know it is, because it cannot be an extraneous port
;;; on the frag unless it is either a port on the expression as a
;;; whole (and therefore touched by no dflow) or touched by isolated
;;; dflow.)
;;;
;;; When conversion to off-line happens as part of the internal course
;;; of events, it indicates that the code is going to get messy, but
;;; need not concern the user.  (In fact, the code may even be quite
;;; efficient, it will just look like a real mess.)  Note that if you
;;; are just writing a simple series expression that neither reads nor
;;; writes a series as a whole, there will be no externally visible
;;; series ports, and you need not worry about this issue.
;;;
;;; However, when you are defining a new series function, there are
;;; external series ports.  Given that on-line ports are much more
;;; usable than off-line ones, it is unfortunate that doing odd things
;;; with the termination (for example) can make all your ports be
;;; off-line.
;;;
;;; Two cases are always simple.  If an extraneous input or output
;;; carries a non-series value, then there is never a problem.  If it
;;; is an input then it must be available from the very start of
;;; computation and therefore will always be readable no matter how
;;; the frags are combined.  If the port is an output, then it does
;;; not need to be available until after everything is done, and the
;;; strongly connected check ensures that it will be eventually
;;; computed.
;;;
;;; Things are also basically simple if an extraneous input or output
;;; is off-line.  In this situation, a specific marker says exactly
;;; where connected computation should be put, and this marker will
;;; always end up in an appropriate place no matter how the fragments
;;; are combined. The only thing which requires care is making sure
;;; that these markers stay at top level.
;;;
;;; One problem case, however, is that it is possible for an off-line
;;; output to be used by an off-line input.  This can cause a splitting
;;; to happen that ends up in a situation where an off-line output is used
;;; both internally and externally.  If so, the output has to be
;;; preserved the first time it is used so that it can be used again.
;;;
;;; On the other hand, if an extraneous input or output is on-line,
;;; significant complexities can arise.  If an extraneous port is
;;; on-line then it may have to be changed into an off-line
;;; port. Fortunately, things are arranged so that a graph is never
;;; split by breaking an on-line to on-line data flow.  However, an
;;; on-line port can be on one end of a broken data flow.
;;; Nevertheless, most instances of extraneous on-line ports come from
;;; weird lambda-series bodies. Except in simple situations extraneous
;;; on-line ports are not supported unless they come from complete
;;; expressions.
;;;
;;; Consider the simplest mergings first.
;;;
;;; Two frags are connected by non-series dflow (or no dflow). (When
;;; processing complete series expressions it will always be the case
;;; that both frags are non-series frags.  Further, the way splitting
;;; happens guarantees that any series ports are direct ports of the
;;; expression as a whole.)
;;;
;;; Merging is trivial as long as at least one of the frags is
;;; non-series.  If one has series ports, it can be left totally
;;; alone.  The other can be placed entirely in the prolog (if it is
;;; first) or epilog.
;;;
;;; If both frags are series frags, things are complex.  You must
;;; evaluate the first one first and completely to get the non-series
;;; output(s) (if any) that are used by the second.  This will force
;;; the first frag to make all its outputs normally.  Then you have to
;;; evaluate the other one.  To do this, one frag or the other has to
;;; be severely distorted.  This process will make all of the series
;;; ports on the modified frag be off-line.
;;;
;;; The program below converts the first frag into a tight loop that
;;; runs in the beginning of the body.  (This is essential to preserve
;;; the invariant that off-line-spots are only in bodies, but it makes
;;; a real mess and forces all the series inputs off-line.  Also note
;;; the way the prolog of the other frag has to be moved.)  (Note that
;;; the off-line ports created are isolated, because they are on the
;;; outside of the expression as a whole.)

;; This is used for the variable renaming part of all kinds of dflow.
;; Rets must be saved either if they have no dflow from them (they are
;; outputs of the whole top level expression) or if there is a dflow
;; to a frag that is not currently being dealt with.  The functional
;; argument specifies which dflow are which.

(cl:defun handle-dflow (source handle-this-dflow &optional (kill-dflow t))
  "Give the variables of SOURCE's outputs to the inputs that they go to, where HANDLE-THIS-DFLOW is
true for the output and the input, and take those inputs away. An output that then goes nowhere is
taken away too. It stays if it went nowhere before, as a value of the whole expression, or if it
still goes elsewhere.

With KILL-DFLOW NIL, the links and the outputs stay for now. Three values say what there is to
take away: the outputs, the inputs, and the links, as conses of both, if they stay."
  (cl:let ((killable nil)
           (deadargs nil)
           (deadflows nil))
    (dolist (ret (rets source))
      (cl:let ((ret-killable (not (null (nxts ret)))))
        (dolist (arg (nxts ret))
          (cond ((not (cl:funcall handle-this-dflow ret arg))
                 (setq ret-killable nil))
                (t (nsubst (var ret) (var arg) (fr arg))
                 (if kill-dflow
                     (-dflow ret arg)
                     (push (cons ret arg) deadflows))
                 (-arg arg)
                 (push arg deadargs))))
        (when ret-killable
          (if kill-dflow
              (-ret ret))
          (push ret killable))))
    (values killable deadargs deadflows)))

;; This is only called from non-series-merge
(cl:defun implicit-epilog (frag)
  "FRAG, which has no series, with all of its code in the epilog."
  (setf (epilog frag) (flatten-prolog (merge-prologs (aux->prolog (aux frag))
                                                     (prolog frag))))
  (setf (prolog frag) nil)
  (setf (aux frag) (simplify-aux (aux frag)))
  frag)

;; This is only called from non-series-merge
(cl:defun eval-on-first-cycle (frag arg-frag)
  "Let FRAG, a fragment with series, run to its end in the first cycle of ARG-FRAG, the one that it
will be merged with. This makes all series ports of FRAG off-line, and the series inputs of
ARG-FRAG."
  (cl:let ((b (new-var 'b))
           (c (new-var 'c))
           (lab (new-var 's))
           (flag (new-var 'terminate)))
    (make-ports-off-line frag nil)
    (dolist (a (args frag))
      (when (and (series-var-p a) (null (off-line-exit a)))
        (setf (off-line-exit a) b)))
    (make-inputs-off-line arg-frag nil)
    (nsubst b end frag)
    (setf (body frag)
          `((if ,flag (go ,c))
            ,@(flatten-prolog (merge-prologs (aux->prolog (aux frag)) (prolog frag)))
            ,lab ,@(body frag) (go ,lab)
            ,b ,@(epilog frag) (setq ,flag t)
            ,@(flatten-prolog (merge-prologs (aux->prolog (aux arg-frag))
                                             (prolog arg-frag)))
            ,c))
    (setf (aux arg-frag) (simplify-aux (aux arg-frag)))
    (setf (aux frag) (simplify-aux (aux frag)))
    (add-aux frag flag 'boolean nil)

    (setf (prolog frag) nil)
    (setf (prolog arg-frag) nil)
    (setf (epilog frag) nil)))

;; This is only called from non-series-merge-list
(cl:defun non-series-merge (ret-frag arg-frag)
  "RET-FRAG and ARG-FRAG in one fragment. ARG-FRAG comes second, and no series goes from one to the
other."
  (cl:multiple-value-bind (killable deadargs deadflows)
      (handle-dflow ret-frag
                    #'(lambda (r a) (declare (ignore r)) (eq (fr a) arg-frag))
                    nil) ; the outputs are needed until the fragments are merged
    (when (not (non-series-p ret-frag))
      (if (non-series-p arg-frag)
          (implicit-epilog arg-frag)
          (eval-on-first-cycle ret-frag arg-frag)))
    (dolist (a deadargs)
      (pusharg a (fr a)))
    (cl:let ((result (merge-frags ret-frag arg-frag)))
      (dolist (r killable)
        (-ret r))
      (dolist (f deadflows)
        (-dflow (car f) (cdr f)))
      (dolist (a deadargs)
        (-arg a))
      result)))

(cl:defun non-series-merge-list (&rest frags)
  "FRAGS in one fragment. No series goes from one to another, and the values go from earlier ones to
later ones."
  (declare (dynamic-extent frags))
  (cl:let ((frag (pop frags)))
    (loop (when (null frags)
            (return frag))
          (setq frag (non-series-merge frag (pop frags))))))

;;; A graph of many frags is connected solely by on-line data
;;; flow. (Here, even when operating on complete series expressions,
;;; it is expected that there are extraneous series inputs and
;;; outputs, and that internally used series ports can be used outside
;;; as well.  However, every external use must be isolated.)
;;;
;;; Here things are in general simple, and everything can just be
;;; merged together in an order compatible with the dflow and
;;; everything will be fine and all of the extraneous ports will be
;;; left alone.
;;;
;;; However, if there are any termination points that are not
;;; connected to every output point, we have a problem.  Things have
;;; to be altered so that these termination points don't prematurely
;;; stop things they should not stop.  This is done by inserting flags
;;; that delay termination until the correct time.  This is done as
;;; follows.
;;;
;;; (1) find each termination point and output point.  Test each
;;; termination point to see whether it is total (i.e., is connected
;;; to every output and therefore calls for stopping everything.)
;;; Total termination points can act by simply branching to END when
;;; they trigger.
;;;
;;; If a termination point is not total, then a flag has to be
;;; gensymed corresponding to it and the point has to be changed so
;;; that it sets the flag (which starts with a value of NIL) to t
;;; instead of branching when exit occurs.  For non-total termination
;;; points that are series inputs, this means that the input will have
;;; to become an off-line port that catches termination.
;;;
;;; (2) for each non-total termination point we have to figure out
;;; what frags it controls.  First, frags the termination point has
;;; data flow to are forced to stop when it stops.  Second, once EVERY
;;; output a frag has data flow to has been completed, the frag can
;;; stop too.
;;;
;;; (In addition, we must note that once every frag has stopped, the
;;; loop as a whole should stop.  If there is at least one total
;;; termination point and there is at least one output point that is
;;; controlled only by total termination points, then we don't have to
;;; do anything special.  When a total termination point stops
;;; everything stops and we always have to continue computing as long
;;; as none of the total termination points have stopped.  However, if
;;; the above is not the case, we have to add a new termination test
;;; that checks to see if all of the outputs have completed, and stop
;;; everything.)
;;;
;;; (2a) follow the dflow from each non-total termination point and
;;; note that the termination point itself, and every frag you reach
;;; must stop as soon as the termination point does.  This is done by
;;; adding FLAG into the list of control flags for each frag.  (This
;;; list is an implicit OR that specifies when to STOP executing the
;;; frag)
;;;
;;; (2b) Start at each output point and get the set of flags that
;;; control it. Follow the dflow backward from each output point and
;;; note what frags feed into it.  Once this is done, create a new
;;; entry (AND (OR . output-flag-set1) (OR . output-flag-set2) ...) in
;;; the list of control flags.
;;;
;;; The above can be done in two highly efficient marking sweeps.  The
;;; first of which also determines whether there are any non-total
;;; termination points we have to worry about.
;;;
;;; Finally, we simplify each of the control expressions and do the
;;; merging inserting the correct tests of flags.  (I could think
;;; about sorting the frags as much as possible consistent with dflow
;;; so that adjacent frags have the same expressions, however, this
;;; might be bad with respect to side-effects.)

;;; What the marks mean in CHECK-TERMINATION:
;;;
;;; 1 marks the region of interest.
;;; 2 marks the places where the sweep from the output points starts.
;;; 4 marks the places where the sweep from the termination points starts.
;;; The other bits mark the single output points and termination points.

;; This is only called from check-termination
(cl:defun make-set-flag-rather-than-terminate (frag)
  "Let FRAG set a flag where it would end the loop, and return the flag."
  (cl:let* ((B (new-var 'bb))
            (C (new-var 'cc))
            (flag (new-var 'terminated)))
    (make-ports-off-line frag nil)
    (dolist (a (args frag))
      (when (and (series-var-p a) (not (off-line-exit a)))
        (setf (off-line-exit a) B)))
    (nsubst B end (body frag))
    (add-literal-aux frag flag 'boolean nil)
    (setf (body frag) (nconc (body frag) `((go ,C) ,B (setq ,flag t) ,C)))
    flag))

(cl:defun make-test (and-of-ors)
  "A form that is true when each list of AND-OF-ORS has a flag that is true, as short as it can be."
  (if (null and-of-ors)
      t
      (cl:let ((top-level-or nil) (residual-and-of-ors nil))
        ;; Each of two equal ors would drop the other below.
        (setq and-of-ors
              (remove-duplicates and-of-ors
                                 :test #'(lambda (x y) (and (subsetp x y) (subsetp y x)))
                                 :from-end t))
        (dolist (f (car and-of-ors))
          (when (every #'(lambda (or) (member f or)) (cdr and-of-ors))
            (push f top-level-or)
            (setq and-of-ors (mapcar #'(lambda (or) (remove f or)) and-of-ors))))
        (when (member nil and-of-ors) (setq and-of-ors nil))
        (dolist (or and-of-ors)
          (when (notany #'(lambda (other-or)
                            (and (not (eq or other-or)) (subsetp other-or or)))
                        and-of-ors)
            (push or residual-and-of-ors)))
        (setq residual-and-of-ors
              (mapcar #'(lambda (or)
                          (if (cdr or)
                              `(or . ,or)
                              (car or)))
                      residual-and-of-ors))
        (when residual-and-of-ors
          (push `(and . ,(nreverse residual-and-of-ors)) top-level-or))
        (cond ((null top-level-or) nil)
              ((null (cdr top-level-or)) (car top-level-or))
              (t `(or . ,(nreverse top-level-or)))))))

;;; What a loop is still needed for.
;;;
;;; A frag made by merging can end its loop once nothing needs it any more.  Each of its
;;; output points is such a need: that it must run, an output of the whole expression, and
;;; each dflow to a frag that isn't merged with it yet.  A need is a list (DFLOW . FLAGS).
;;; DFLOW is the pair (RET . ARG), or NIL if it isn't a dflow.  The need is met once any one
;;; of the FLAGS is true.  With no FLAGS it lasts until the loop ends by itself.
;;;
;;; A goal is a list (LABEL . NEEDS): the loop can go to LABEL once all of the NEEDS are met.
;;; The first goal of a frag has the label END and all needs of the frag.  If a part of
;;; the loop goes on after one of its inputs ends, a further goal has the label where it
;;; does so, and the needs of the part that makes the input.

(defvar *goals* nil
  "An alist from each frag that merging has made to the list of its goals.")

(cl:defun graph-needs (*graph* outputs)
  "The needs of the frags of *GRAPH* together, with the flags that CHECK-TERMINATION gave OUTPUTS."
  (cl:let ((needs nil))
    (dofrags (f)
      (cl:let ((flags (cddr (find f outputs :key #'cadr))))
        (when (must-run f)
          (push (cons nil flags) needs))
        (dolist (ret (rets f))
          (when (null (nxts ret))
            (push (cons nil flags) needs))
          (dolist (arg (nxts ret))
            (when (not (member (fr arg) *graph*))
              (push (cons (cons ret arg) flags) needs))))))
    (nreverse needs)))

(cl:defun frag-goals (frag)
  "The goals of FRAG, which merging has made, or which is still alone."
  (cl:let ((entry (assoc frag *goals* :test #'eq)))
    (if entry
        (cdr entry)
        (list (cons end (graph-needs (list frag) nil))))))

(cl:defun can-be-met-p (needs)
  "True if there is a flag for each of NEEDS."
  (every #'cdr needs))

(cl:defun ends-later-p (frag)
  "True if FRAG, or a frag that gets something from it, can end by itself."
  (or (active-terminator-p frag)
      (some #'(lambda (arg) (ends-later-p (fr arg))) (all-nxts frag))))

(cl:defun can-be-met-later-p (needs)
  "True if each of NEEDS has a flag or can still get one, and not all of them have one."
  (and (not (can-be-met-p needs))
       (every #'(lambda (need)
                  (or (cdr need)
                      (and (car need) (ends-later-p (fr (cdar need))))))
              needs)))

(cl:defun add-late-flag (frags flag)
  "Let the loop of FRAGS set FLAG, if it's one from MAKE-READ-ARG-COMPLETELY that isn't set yet."
  (cl:let ((label (get flag 'ending)))
    (when label
      (dolist (f frags)
        (cl:let ((place (cddr (member label (body f)))))
          (when place
            (push `(setq ,flag t) (cdr place))
            (add-literal-aux f flag 'boolean nil)
            (remprop flag 'ending)))))))

(cl:defun go-when-needs-are-met (frags goal)
  "Make the loop of FRAGS go to the label of GOAL when the last of its needs is met."
  (cl:let ((label (car goal))
           (ors (mapcar #'cdr (cdr goal))))
    (dolist (flag (remove-duplicates (apply #'append ors)))
      (add-late-flag frags flag)
      (cl:let* ((test (make-test (remove-if #'(lambda (or) (member flag or)) ors)))
                (jump `(if ,test (go ,label))))
        (dolist (f frags)
          (do ((l (body f) (cdr l))) ((null l))
            (when (and (equal (car l) `(setq ,flag t))
                       (not (equal (cadr l) jump)))
              (push (copy-tree jump) (cdr l)))))))))

;; This is only called from on-line-merge
(cl:defun check-termination (*graph*)
  "Let the fragments of *GRAPH* go on until each has given all that it has to, where one of them
ends before the others. Return the entries of the output points, (COUNTER FRAG . FLAGS), or NIL if
no flags are needed. ON-LINE-MERGE has to merge the fragments in the order of the graph."
  (block nil
    (cl:let ((counter 8.) (all-term-counters 0) (all-output-counters 0)
             (outputs nil) (terminations nil)
             (problem-terminations nil) all-terminated conditions current-label)
      (dofrags (f 1)
        (when (or (must-run f)
                  (some #'(lambda (r)
                            (or (null (nxts r))
                                (some #'(lambda (a) (not (marked-p 1 (fr a))))
                                      (nxts r))))
                        (rets f)))
          (push (list counter f) outputs)
          (mark (+ 2 counter) f)
          (setq all-output-counters (+ all-output-counters counter))
          (setq counter (* 2 counter)))
        (when (or (active-terminator-p f)
                  (some #'(lambda (a)
                            (and (series-var-p a)
                                 (not (off-line-exit a))
                                 (not (marked-p 1 (fr (prv a))))))
                        (args f)))
          (push (list counter f) terminations)
          (mark (+ 4 counter) f)
          (setq all-term-counters (+ all-term-counters counter))
          (setq counter (* 2 counter))))

      ;; first sweep to test connection of terms to outputs.
      ;; An output point can have dflow to other frags here, which don't
      ;; feed into it.  So its own mark must not go along with the dflow.
      (dofrags (f 5) ; 5 = 1+4
        (cl:let ((current-marks (logandc1 (+ 2 all-output-counters) ; strips out 2 bit
                                          (marks f))))
          (dolist (a (all-nxts f))
            (when (marked-p 1 (fr a))
              (mark current-marks (fr a))))))
      (dolist (oentry outputs)
        (when (not (marked-p all-term-counters
                             (cadr oentry)))
          (dolist (tentry terminations)
            (when (not (marked-p (car tentry) (cadr oentry)))
              (pushnew tentry problem-terminations)))))
      (when (null problem-terminations)
        (return nil))

      ;; make the flags and get them initialized
      (dolist (tentry problem-terminations)
        (cl:let ((flag (make-set-flag-rather-than-terminate (cadr tentry))))
          (dolist (oentry outputs)
            (when (marked-p (car tentry) (cadr oentry))
              (push flag (cddr oentry))))))

      ;; second sweep to test connection of everything to outputs.
      (cl:let ((*graph* (reverse *graph*)))
        (dofrags (f 3) ; 3 = 1+2
          (cl:let ((current-marks (logandc1 4 (marks f)))) ; strips out 4 bit
            (dolist (a (all-prvs f))
              (when (marked-p 1 (fr a))
                (mark current-marks (fr a)))))))
      (setq all-terminated (make-test (mapcar #'cddr outputs)))

      ;; add conditionalization to each frag
      (setq conditions
            (mapcar #'(lambda (f)
                        (make-test
                         (mapcar #'cddr
                                 (remove-if-not #'(lambda (e)
                                                    (marked-p (car e) f))
                                                outputs))))
                    *graph*))
      (dotimes (i (length *graph*))
        (cl:let ((condition (elt conditions i))
                 (frag (elt *graph* i)))
          (when (not (equal condition all-terminated))
            (make-outputs-off-line frag)
            ;; inputs are termination points and are already off-line if need be.
            (when (or (= i 0) (not (equal condition (elt conditions (1- i))))
                      (find (elt *graph* (1- i)) problem-terminations :key #'cadr))
              (setq current-label (new-var 'skip))
              (push `(if ,condition (go ,current-label)) (body frag)))
            (when (or (= i (1- (length *graph*)))
                      (not (equal condition (elt conditions (1+ i))))
                      (find frag problem-terminations :key #'cadr))
              (setf (body frag) (nconc (body frag) `(,current-label)))))))
      ;; If all elements come from frags of this graph, a test at the start of each cycle is
      ;; enough.  It comes first of all, before the one that can skip the first frag.  If not,
      ;; the next element may never come.  So the test has to follow each setting of a flag.
      (when all-terminated
        (if (some #'(lambda (f)
                      (some #'(lambda (a)
                                (and (series-var-p a) (not (marked-p 1 (fr (prv a))))))
                            (args f)))
                  *graph*)
            (go-when-needs-are-met *graph* (cons end (mapcar #'cdr outputs)))
            (push `(if ,all-terminated (go ,end)) (body (car *graph*)))))
      outputs)))

(cl:defun on-line-merge (*graph*)
  "The fragments of *GRAPH* in one fragment. All links between them are between on-line ports."
  (if (null (cdr *graph*))
      (car *graph*)
      (cl:let ((frag nil) (needs nil))
        (reset-marks 1)
        (setq needs (graph-needs *graph* (check-termination *graph*)))
        (dofrags (f)
          (handle-dflow f
                        #'(lambda (r a) (declare (ignore r)) (marked-p 1 (fr a))))
          (if (null frag)
              (setq frag f)
              (setq frag (merge-frags frag f))))
        (reset-marks 0)
        (push (list frag (cons end needs)) *goals*)
        (maybe-de-series frag))))
