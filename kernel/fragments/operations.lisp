;;;; kernel/fragments/operations.lisp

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

;;;; Merging, copying and linking fragments.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (cl:defun worsen-purity (p1 p2)
    "The purity of two fragments together, which are of purity P1 and P2: the one that allows less."
    (if p1
        (if p2
            (ecase p1
              ((t) t)
              (:context (if (eq p2 t) t :context))
              (:fun p2)
              (:args (if (eq p2 :fun)
                         :args
                         p2))
              (:mutable (if (or (eq p2 :fun)
                                (eq p2 :args))
                            :mutable
                            p2)))
            p1)
        p2))

  (cl:defun merge-frags (frag1 frag2)
    "FRAG2, with everything of FRAG1 put before its own. This alters both fragments."
    (when (must-run frag1) (setf (must-run frag2) t))
    (cl:let ((a1 (aux frag1))
             (a2 (aux frag2))
             (p1 (prolog frag1))
             (p2 (prolog frag2)))
      (if (some #'(lambda (i)
                    (some #'(lambda (o)
                              (member i (nxts o)))
                          (rets frag1)))
                (args frag2))
          (progn
            (when (or p1 p2)
              (setf (prolog frag2)
                    (nconc (if a1
                               (or p1 (make-list (length a1)))
                               p1)
                           (if a2
                               (or p2 (make-list (length a2)))
                               p2))))
            (when (or a1 a2)
              (setf (aux frag2)
                    (nconc (if p1
                               (or a1 (make-list (length p1)))
                               a1)
                           (if p2
                               (or a2 (make-list (length p2)))
                               a2)))))
          (progn
            (setf (prolog frag2)
                  (noverlap 1 (if a1
                                  (or p1 (make-list (length a1)))
                                  p1)
                            (if a2
                                (or p2 (make-list (length a2)))
                                p2)))
            (setf (aux frag2)
                  (noverlap 1 (if p1
                                  (or a1 (make-list (length p1)))
                                  a1)
                            (if p2
                                (or a2 (make-list (length p2)))
                                a2))))))
    (mapc #'(lambda (s) (setf (fr s) frag2)) (rets frag1))
    (mapc #'(lambda (s) (setf (fr s) frag2)) (args frag1))
    (setf (args frag2) (nconc (args frag1) (args frag2)))
    (setf (rets frag2) (nconc (rets frag1) (rets frag2)))
    (setf (alterable frag2) (nconc (alterable frag1) (alterable frag2)))
    (setf (body frag2) (nconc (body frag1) (body frag2)))
    (setf (epilog frag2) (nconc (epilog frag1) (epilog frag2)))
    (setf (wrappers frag2) (nconc (wrappers frag1) (wrappers frag2)))
    (setf (impure frag2) (worsen-purity (impure frag1)
                                        (impure frag2)))
    frag2)

  (cl:defun find-gensyms (tree &optional (found nil))
    "The uninterned symbols in TREE that aren't in FOUND yet, and FOUND."
    (do ((tt tree (cdr tt)))
        ((not (consp tt))
         (if (and (symbolp tt) (null (symbol-package tt)))
             (adjoin tt found)
             found))
      (setq found (find-gensyms (car tt) found))))

  (cl:defun node-gensyms (node)
    "The uninterned symbols in the parts of NODE."
    (cl:let ((found nil))
      (map-node #'(lambda (part)
                    (setq found (find-gensyms part found)))
                node)
      found))

  (cl:defun copy-fragment (frag)
    "A copy of FRAG with variables and labels of its own, and without links."
    (cl:let* ((alist (mapcar #'(lambda (v) (cons v (gensym (root v))))
                             (node-gensyms frag)))
              (new-frag (nmap-node #'(lambda (part)
                                       (nsublis alist (iterative-copy-tree part)))
                                   (copy-node frag))))
      (annotate (code frag) new-frag)))

  (cl:defun sym->list (sym)
    "The list from which LIST->SYM makes a port like SYM."
    (list (var sym) (series-var-p sym) (off-line-spot sym) (off-line-exit sym)))

  (cl:defun frag->list (frag)
    "A list from which LIST->FRAG1 makes copies of FRAG. It starts with the symbols that each copy
gets anew."
    (cl:let ((gensyms (node-gensyms frag)))
      (sublis (mapcar #'(lambda (v) (cons v (new-var (root v)))) gensyms)
              (cons gensyms
                    (iterative-copy-tree
                     (list (mapcar #'sym->list (args frag)) (mapcar #'sym->list (rets frag))
                           (aux frag) (alterable frag) (prolog frag) (body frag) (epilog frag)
                           (wrappers frag) (impure frag)))))))

  (cl:defun root (symbol)
    "The name of SYMBOL up to its first hyphen, or with a hyphen added, for naming a new variable
after it."
    (cl:let* ((string (string symbol))
              (pos (position #\- string :start (min (length string) 1))))
      (if pos
          (subseq string 0 (1+ pos))
          (concatenate 'string string "-"))))

  (cl:defun list->sym (list frag)
    "The port of FRAG that LIST describes: its variable, whether it's a series, and where it's
off-line."
    (cl:let ((s (make-sym :var (car list) :series-var-p (cadr list)
                          :off-line-spot (caddr list)
                          :off-line-exit (cadddr list))))
      (setf (fr s) frag)
      s))

  (cl:defun list->frag1 (list)
    "The fragment that LIST describes, as FRAG->LIST makes it, and an alist from the symbols in LIST
to the new ones."
    (cl:let ((alist (mapcar #'(lambda (v) (cons v (gensym (root v)))) (pop list))))
      (destructuring-bind (&optional args rets aux alterable prolog body epilog wrappers impure)
          (nsublis alist (iterative-copy-tree list))
        (cl:let ((frag (make-frag :aux aux :alterable alterable :prolog prolog :body body
                                  :epilog epilog :wrappers wrappers :impure impure)))
          (setf (args frag) (mapcar #'(lambda (s) (list->sym s frag)) args))
          (setf (rets frag) (mapcar #'(lambda (s) (list->sym s frag)) rets))
          (values frag alist)))))

  (cl:defun list->frag (list)
    "As LIST->FRAG1, for a LIST whose auxiliary variables and prolog aren't in blocks."
    (cl:multiple-value-bind (frag alist) (list->frag1 list)
      (setf (aux frag) (makeaux (aux frag)))
      (setf (prolog frag) (makeprolog (prolog frag)))
      (values frag alist)))

  ;; Special form for defining series functions directly in the internal
  ;; form. The various variables and the exit label must be unique in
  ;; the body. The exit label must be END.

  (cl:defun literal-frag (stuff)
    "The fragment that STUFF describes, which is a list of its args, rets, auxiliary variables,
alterable outputs, prolog, body, epilog, wrappers and purity. Each variable and label must have a
name that is used for nothing else in STUFF, and the label after the loop is END."
    (cl:let ((gensyms (nconc (mapcar #'car (nth 0 stuff))
                             (mapcar #'car (nth 2 stuff)))))
      (dolist (f (nth 5 stuff))
        (when (symbolp f)
          (push f gensyms)))
      (list->frag (cons gensyms stuff))))

  (defmacro delete1 (thing list)
    "Take THING out of LIST once, and set the place LIST."
    `(setf ,list (delete1a ,thing ,list)))

  (cl:defun delete1a (item list)
    "LIST without the first place that holds ITEM, or LIST itself if none does. This alters LIST."
    (if (eq item (car list))
        (cdr list)
        (do ((l list (cdr l)))
            ((null (cdr l)) list)
          (when (eq item (cadr l))
            (rplacd l (cddr l))
            (return list)))))

  (cl:defun pusharg (arg frag)
    "Make the port ARG the first input of FRAG."
    (setf (fr arg) frag)
    (setf (args frag) (cons arg (args frag))))

  (cl:defun +arg (arg frag)
    "Make the port ARG the last input of FRAG. COTRUNCATE needs that order."
    (setf (fr arg) frag)
    (setf (args frag) (nconc (args frag) (list arg))))

  (cl:defun -arg (arg)
    "Take the input ARG away from its fragment."
    (delete1 arg (args (fr arg))))

  (cl:defun +ret (ret frag)
    "Make the port RET the last output of FRAG. COERCE-TO-TYPES needs that order."
    (setf (fr ret) frag)
    (setf (rets frag) (nconc (rets frag) (list ret))))

  (cl:defun delete-ret (ret frag)
    "Take the output RET away from FRAG."
    (delete1 ret (rets frag)))

  (cl:defun -ret (ret)
    "Take the output RET away from its fragment."
    (delete1 ret (rets (fr ret))))

  (cl:defun kill-ret (ret)
    "Take the output RET away from its fragment, which must still run for its side effects."
    (when (off-line-spot ret)
      (setf (body (fr ret))
            (nsubst-inline nil (off-line-spot ret) (body (fr ret)))))
    (when (and (not (series-var-p ret))
               (every #'(lambda (r) (or (eq r ret) (series-var-p r)))
                      (rets (fr ret))))
      (setf (must-run (fr ret)) t)) ; signal must run to cause any side-effects.
    (-ret ret))

  (cl:defun +frag (frag)
    "Put FRAG at the end of the graph."
    (setf *graph* (nconc *graph* (list frag)))
    frag)

  (cl:defun -frag (frag)
    "Take FRAG out of the graph, and clear its marks, so that DOFRAGS passes it over."
    (delete1 frag *graph*)
    (setf (marks frag) 0)
    frag)

  (cl:defun +dflow (source dest)
    "Let the value of the output SOURCE go to the input DEST."
    (push dest (nxts source))
    (setf (prv dest) source))

  (cl:defun -dflow (source dest)
    "Take away the link from the output SOURCE to the input DEST."
    (delete1 dest (nxts source))
    (setf (prv dest) nil))

  (cl:defun all-nxts (frag)
    "The inputs that the outputs of FRAG go to."
    (apply #'append (mapcar #'(lambda (r) (nxts r)) (rets frag))))

  (cl:defun all-prvs (frag)
    "The outputs that the inputs of FRAG come from."
    (delete nil (mapcar #'(lambda (a) (prv a)) (args frag)))))
