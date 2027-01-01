;;;; kernel/fragments/structures.lisp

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

;;;; The structures FRAG and SYM, and the parts of a FRAG: wrappers, prologs and aux
;;;; variables.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar end 'end
    "The label after the end of a loop. Comparing with this variable, and not with a quoted symbol,
makes the Lisp copy the lists of a fragment.")

  ;; The key internal form is an entity called a frag (short for fragment).

  (defstruct (frag (:conc-name nil) (:type list) :named)
    "A part of a series expression, which is a list: its code in phases, and its ports. The comments
below say what each part holds, and FAULTS.md what was learned about them."
    (code :||) ; the surface code corresponding to this, for error messages
    (marks 0) ; mark bits used in sweeps over a graph
    (must-run nil) ; indicates contains computation that must be run completely
    (args nil) ; a list of sym structures for the args of the frag.
    (rets nil) ; a list of sym structs for the return values of the frag.
    (aux nil) ; the auxiliary variables if any and their types.
    (alterable nil) ; specifications for alterable outputs
    (prolog nil) ; list of forms (without labels).
    (body nil) ; list of forms (possibly containing labels).
    (epilog nil) ; list of forms (without labels).
    (wrappers nil) ; functions that wrap forms around the whole loop.
    (impure nil)) ; how far this can be moved: see below.

  ;; IMPURE is one of these, the later ones the worse:
  ;;
  ;; NIL: the fragment is referentially transparent, and only the flow of the
  ;;   series says where it can be.
  ;;
  ;; :FUN: it calls a function of which nothing is known.
  ;;
  ;; :ARGS: it depends on its arguments.
  ;;
  ;; :MUTABLE: it depends on mutable arguments, which could be literal or private.
  ;;
  ;; :CONTEXT: the whole expression says whether it can be moved, because of
  ;;   mutable arguments that can't be literal or private.
  ;;
  ;; T: it isn't referentially transparent at all.

  (defmacro frag-wrappers (f)
    "The wrappers of the fragment F."
    `(wrappers ,f))

  ;; what whould be nil if loop wrapper only
  (declaim (inline add-wrapper))

  (cl:defun add-wrapper (frag wrap-fn &optional (what t))
    "Put the function WRAP-FN around the code of FRAG. WHAT is :LOOP for the loop alone, :EPILOG for
the epilog, and T for the whole."
    (push `(,wrap-fn ,what) (wrappers frag)))

  (declaim (inline wrapper-function))

  (cl:defun wrapper-function (w)
    "The function of the wrapper W, as the form that gives it."
    (car w))

  (declaim (inline wrapper-type))

  (cl:defun wrapper-type (w)
    "What the wrapper W goes around: :LOOP, :EPILOG or T."
    (cadr w))

  (declaim (inline loop-wrapper-p))

  (cl:defun loop-wrapper-p (w)
    "True if the wrapper W goes around the loop alone."
    (eq (wrapper-type w) :loop))

  (declaim (inline epilog-wrapper-p))

  (cl:defun epilog-wrapper-p (w)
    "True if the wrapper W goes around the epilog."
    (eq (wrapper-type w) :epilog))

  ;; Prologs

  (defmacro doprolog ((v prologs) &body body)
    "Run BODY with V bound to each form of PROLOGS, a list of blocks of forms."
    (cl:let ((b (gensym)))
      `(dolist (,b ,prologs)
         (dolist (,v ,b)
           ,@body))))

  (declaim (inline makeprolog))

  (cl:defun makeprolog (prologlist)
    "A prolog with one block, which has the forms of PROLOGLIST."
    (when prologlist
      (list prologlist)))

  (declaim (inline flatten-prolog))

  (cl:defun flatten-prolog (prologs)
    "The forms of all the blocks of PROLOGS, in one list."
    (apply #'append prologs))

  (declaim (inline mapprolog))

  (cl:defun mapprolog (fun prologs)
    "The values of FUN for each form of PROLOGS, in one list."
    (mapcan #'(lambda (b) (mapcar fun b)) prologs))

  (declaim (inline 2mapprolog))

  (cl:defun 2mapprolog (fun prologs)
    "PROLOGS taken apart by FUN, which returns two values for each form. Both values are made of
blocks."
    (2mapcar #'(lambda (b) (2mapcar fun b)) prologs))

  (declaim (inline 3mapprolog))

  (cl:defun 3mapprolog (fun prologs)
    "PROLOGS taken apart by FUN, which returns three values for each form. All three values are made
of blocks."
    (3mapcar #'(lambda (b) (3mapcar fun b)) prologs))

  (declaim (inline first-prolog-block))

  (cl:defun first-prolog-block (prologs)
    "The first block of PROLOGS."
    (car prologs))

  (declaim (inline last-prolog-block))

  (cl:defun last-prolog-block (prologs)
    "The last block of PROLOGS."
    (car (last prologs)))

  (cl:defun add-prolog (frag p)
    "Put the form P at the start of the prolog of FRAG."
    (cl:let ((prologs (prolog frag)))
      (if prologs
          (progn
            (push p
                  (car prologs))
            prologs)
          (setf (prolog frag) (makeprolog (list p))))))

  (cl:defun prolog-append (prologs l)
    "PROLOGS with the forms of the list L at the end of the last block."
    (if l
        (if prologs
            (cl:let* ((p (copy-list prologs))
                      (la (last p)))
              (rplaca la (append (car la) l))
              p)
            (makeprolog l))
        prologs))

  (cl:defun prolog-length (p)
    "How many forms the blocks of the prolog P have."
    (cl:let ((x 0))
      (dolist (l p)
        (setq x (+ x (length l))))
      x))

  (declaim (inline merge-prologs))

  (cl:defun merge-prologs (p1 p2)
    "The blocks of P1 and P2, the first with the first, and so on. This alters P1."
    (nmerge p1 p2))

  (declaim (inline find-prolog))

  (cl:defun find-prolog (var prologs)
    "The entry of the variable VAR in PROLOGS, whose entries start with a variable, or NIL."
    (dolist (b prologs)
      (when-bind (a (assoc var b))
        (return a))))

  (declaim (inline delete-prolog))

  (cl:defun delete-prolog (var prologs)
    "PROLOGS without the entries that start with VAR. This alters the blocks."
    (mapcar #'(lambda (b) (delete var b :key #'car)) prologs))

  (declaim (inline delete-last-prolog))

  (cl:defun delete-last-prolog (prologs)
    "PROLOGS without the last form of the last block. This alters PROLOGS."
    (cl:let ((l (last prologs)))
      (rplaca l (nbutlast (car l)))
      prologs))

  (declaim (inline remove-prolog-if))

  (cl:defun remove-prolog-if (p prologs)
    "PROLOGS without the forms for which P is true."
    (mapcar #'(lambda (b) (remove-if p b)) prologs))

  ;; Local variable handling (Auxs)

  (defmacro doaux ((v auxs) &body body)
    "Run BODY with V bound to each entry of AUXS, a list of blocks of auxiliary variables."
    (cl:let ((b (gensym)))
      `(dolist (,b ,auxs)
         (dolist (,v ,b)
           ,@body))))

  (declaim (inline makeaux))

  (cl:defun makeaux (auxlist)
    "Auxiliary variables in one block, which has the entries of AUXLIST."
    (when auxlist
      (list auxlist)))

  (declaim (inline flatten-aux))

  (cl:defun flatten-aux (auxs)
    "The entries of all the blocks of AUXS, in one list."
    (apply #'append auxs))

  (declaim (inline mapauxn))

  (cl:defun mapauxn (fun auxs)
    "The values of FUN for each entry of AUXS, in one list."
    (mapcan #'(lambda (b) (mapcar fun b)) auxs))

  (declaim (inline mapaux))

  (cl:defun nmapaux (fun auxs)
    "AUXS with the list that FUN returns in the place of each entry. This alters those lists."
    (mapcar #'(lambda (b) (mapcan fun b)) auxs))

  (declaim (inline mapaux))

  (cl:defun mapaux (fun auxs)
    "AUXS with the value of FUN in the place of each entry."
    (mapcar #'(lambda (b) (mapcar fun b)) auxs))

  (declaim (inline 2mapaux))

  (cl:defun 2mapaux (fun auxs)
    "AUXS taken apart by FUN, which returns two values for each entry. Both values are made of
blocks."
    (2mapcar #'(lambda (b) (2mapcar fun b)) auxs))

  (declaim (inline 3mapaux))

  (cl:defun 3mapaux (fun auxs)
    "AUXS taken apart by FUN, which returns three values for each entry. All three values are made
of blocks."
    (3mapcar #'(lambda (b) (3mapcar fun b)) auxs))

  (declaim (inline first-aux-block))

  (cl:defun first-aux-block (auxs)
    "The first block of AUXS."
    (car auxs))

  (cl:defun add-aux (frag var typ &optional (val nil val-p))
    "Give FRAG the auxiliary variable VAR of type TYP, with the initial value VAL if one is given."
    (cl:let ((auxs (aux frag))
             (entry (if val-p
                        `(,var ,typ ,val)
                        `(,var ,typ))))
      (if auxs
          (progn
            (push entry
                  (car auxs))
            auxs)
          (setf (aux frag) (makeaux (list entry))))))

  (declaim (inline find-aux))

  (cl:defun find-aux (var auxs)
    "The entry of the variable VAR in AUXS, or NIL."
    (dolist (b auxs)
      (when-bind (a (assoc var b))
        (return a))))

  (declaim (inline delete-aux))

  (cl:defun delete-aux (var auxs)
    "AUXS without the variable VAR. This alters the blocks."
    (mapcar #'(lambda (b) (delete var b :key #'car)) auxs))

  (declaim (inline delete-aux-if))

  (cl:defun delete-aux-if (p auxs)
    "AUXS without the entries for which P is true. This alters the blocks."
    (mapcar #'(lambda (b) (delete-if p b)) auxs))

  (declaim (inline delete-aux-if-not))

  (cl:defun delete-aux-if-not (p auxs)
    "AUXS with only the entries for which P is true."
    (mapcar #'(lambda (b) (remove-if-not p b)) auxs))

  (declaim (inline segregate-aux))

  (cl:defun segregate-aux (p auxs)
    "Two values: AUXS with only the entries for which P is true, and AUXS with only the others."
    (2mapcar #'(lambda (b) (values (remove-if-not p b) (remove-if p b))) auxs))

  (declaim (inline first-prolog))

  (cl:defun first-prolog (prologs)
    "The first form of the first block of PROLOGS."
    (car (first-prolog-block prologs)))

  (cl:defun append-prolog (frag p)
    "Put the forms of the list P at the end of the prolog of FRAG."
    (setf (prolog frag)
          (prolog-append (prolog frag) p)))

  (declaim (inline first-aux))

  (cl:defun first-aux (auxs)
    "The first entry of the first block of AUXS."
    (car (first-aux-block auxs)))

  (declaim (inline add-literal-aux))

  (cl:defun add-literal-aux (frag var typ val)
    "Give FRAG the auxiliary variable VAR of type TYP, with the constant VAL as its initial value."
    (add-aux frag var typ val))

  (cl:defun add-nonliteral-aux (frag var typ val)
    "Give FRAG the auxiliary variable VAR of type TYP, with the form VAL for its initial value."
    (add-aux frag var typ val))

  (cl:defun simplify-aux (auxs)
    "AUXS without the initial values that aren't constant."
    (mapaux #'(lambda (v)
                (cl:let ((d (cddr v)))
                  (if (and d (not (constantp (car d))))
                      `(,(car v) ,(cadr v))
                      v)))
            auxs))

  (cl:defun aux->prolog (auxs)
    "A prolog that sets the variables of AUXS whose initial values aren't constant."
    (nmapaux #'(lambda (v)
                 (cl:let ((d (cddr v)))
                   (when (and d (not (constantp (car d))))
                     `((setq ,(car v) ,(car d))))))
             auxs))

  ;; There cannot be any redundancy in or between the args and aux.
  ;; Each ret variable must be either on the args list or the aux list.
  ;; The args and ret have additional data as discussed below.  The aux
  ;; is just a list of lists of a symbol and a type specifier.  Every
  ;; symbol used in a frag which could possibly clash with other frags
  ;; (eg args, rets, aux, and also labels) must be gensyms and unique
  ;; in the whole world.
  ;;
  ;; The order of the args is important when the frag is first
  ;; instantiated and funcalled.  However, it does not matter after
  ;; that. Similarly, the order of the rets also matters at the time it
  ;; is instantiated, and at the time that a whole expression is turned
  ;; into one frag, but it does not matter at other times.
  ;;
  ;; There are two basic kinds of frags, series frags and non-series
  ;; frags.  A non-series frag is a frag which just has a simple
  ;; computation which has to be performed only once.  The rets and
  ;; args must be non-series values, and the body and epilog must be
  ;; empty.  (The code below maintains the invariant that if all the
  ;; ports of a frag are non-series then the body and epilog are
  ;; empty.)
  ;;
  ;; A frag has three internal parts so that a wide variety of
  ;; fragmentary series functions can be compressed into a single frag.
  ;;
  ;; Inside frags there is a label which has a special meaning.
  ;;  END is used as the label after the end of the loop created.  If the
  ;;     body of a fragment contains (go END) then the fragment is an
  ;;     active terminator.
  ;;
  ;; If a programmer uses these symbols in his program, very bad things
  ;; could happen.  However, it is in the kernel's package, so there
  ;; should not be any conflict problems.  The code of the kernel
  ;; assumes in many places that no symbol in that package can
  ;; possibly clash with a user symbol.
  ;;
  ;; The code field is used solely to generate error messages.
  ;; However, it is nevertheless very important.  In particular, it
  ;; is important that the code field only contain things that were
  ;; actually in the user's source code.  It is also important that it
  ;; always contain something.
  ;;
  ;; There are several reasons why the code might end up being
  ;; something the user did not write.  The foremost reason is macro
  ;; expansion.  It might be the result of some expansion that turns
  ;; into a frag.  To fix this, my-macroexpand saves the first form
  ;; before macro expansion, and puts that in the code field.  To make
  ;; this work, it must be the case that every macro that can possibly
  ;; expand into something that will trigger the process of converting
  ;; an expression into a loop must call PROCESS-TOP.  To ensure this
  ;; it must be the case that every macro the user can type must be
  ;; defined with defS or DEFUN with an OPTIMIZABLE-SERIES-FUNCTION
  ;; declaration.  (Note it is fine for things the user cannot type
  ;; anyway to be defined with defmacro.)  (Unfortunately, the end user
  ;; can break this rule if they define a new collector with DEFMACRO,
  ;; but you cannot make everything work.  At least all they will see
  ;; is things generated by their own macro)

  (cl:defun annotate (code frag)
    "FRAG, with CODE recorded as the user's code that it came from. FRAG may be something else, and
is then left alone."
    (when (frag-p frag)
      (setf (code frag) code))
    frag)

  ;; Considerable effort is expended to see that the code field usually
  ;; contains code that makes sense to the user.  Extensive testing
  ;; indicates that it never ends up containing :||, and that the code it
  ;; contains always is part of the code the user types except that an
  ;; optional argument can end up having the default value which ends up
  ;; in the annotation.
  ;;
  ;; Each arg and ret has the following parts.

  (defstruct (sym (:conc-name nil) (:type list) :named)
    "A port of a fragment, which is a list: the variable that carries its value, and how it's used."
    (back-ptrs (make-array 2 :initial-element nil))
    (var nil) ; gensymed variable.
    (series-var-p nil) ; T if holds a series.
    (off-line-spot nil) ; if off-line, place to insert the computation.
    (off-line-exit nil)) ; if non-passive input, label to catch exit.

  ;; If there is an on-line-spot, it must appear in the frag code exactly
  ;; once at top level.  It cannot be nested in a form.  It also can only be
  ;; referred to from a single input or output.

  ;; A number of functions depend on the fact that frags and syms are list
  ;; structures which can be traversed by functions like nsubst.  The
  ;; following three circular pointers are hidden in an array so they
  ;; won't be followed.  (Note that ins only have prv and rets only have
  ;; nxts, as a result, they can both be stored in the same place.  Two
  ;; names are used in order to enhance the readability of the program.)

  (defmacro fr (s)
    "The fragment that the port S belongs to."
    `(aref (back-ptrs ,s) 0))

  (defmacro nxts (s)
    "The ports that take their value from the port S, an output."
    `(aref (back-ptrs ,s) 1))

  (defmacro prv (s)
    "The port that the port S, an input, takes its value from, or NIL."
    `(aref (back-ptrs ,s) 1))

  ;; The sym vars are symbols which appear in the body of the frag
  ;; where they should.  All of the symbols must be unique in all the
  ;; world.  Every instance of the symbol anywhere must be a use of the
  ;; symbol.
  ;;
  ;; Output variables can be freely read and written. Input variables
  ;; can be read freely, but cannot ever be written.
  ;;
  ;; These restrictions guarantee that when frags are combined, it is
  ;; OK to rename the input var of one to be the output var of the
  ;; other.  In addition, the creator of an output can depend on the
  ;; output variable being unchanged by the user(s).  However, this is
  ;; not the main point. More critical is the situation where two frags
  ;; use the same value. The second frag can be sure that the first
  ;; frag did not mess up the value. (Side-effects could still cause
  ;; problems.  The user must guard against destroying some other
  ;; fragment's internal state.)
  ;;
  ;; In the interest of good output code, some work is done to simplify
  ;; things when frags are merged.  If an output is of the form (setq
  ;; out c) where c is T, nil, or a number, then c is substituted
  ;; directly for the input.  Substitution is also applied if c is a
  ;; variable which is not bound in the destination frag.  In addition,
  ;; other kinds of constants are substituted if they are only used in
  ;; one place.  A final pass gets rid of setqs to variables that are
  ;; never used for anything.

  (defmacro free-out (s)
    "The user's variable that the port S, an output, sets, or NIL. It's kept where an input has its
OFF-LINE-EXIT, since an output never has one."
    `(off-line-exit ,s)))
