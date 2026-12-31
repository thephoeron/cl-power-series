;;;; tests/tools/forms.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Checks that the files of the kernel together are s-package.lisp and s-code.lisp of
;;;; SERIES 2.2.11, from its release in Quicklisp, less the code for Lisps and switches
;;;; that are gone.  Every top-level form of the original has to be in exactly one file,
;;;; the same and at the same times of evaluation, and no file may have another form.
;;;; With Quicklisp loaded, from the root of the repository:
;;;;   sbcl --non-interactive --load tests/tools/forms.lisp
;;;; The definitions that a fix changes, adds or takes out are listed in kernel/changes.sexp,
;;;; each for a fault of the original.  Only those may differ, and each of them has to.
;;;;
;;;; It prints FORMS-PASSED when that holds, and exits with 1 otherwise.  With REMOVED=1
;;;; in the environment it also prints each form and each branch that is gone, with its
;;;; line in the original and the reason.
;;;;
;;;; The files are read as text, into trees of tokens, so neither SERIES nor the kernel
;;;; is loaded, and the code for every Lisp is compared, not only for the one that runs
;;;; the check.  Comments, blanks and the case of symbols don't count.
;;;;
;;;; It holds while nearly all of the code is the original's.  The milestone that changes the
;;;; style of every file retires it, and the comparison of the generated loops goes on.

(defpackage #:cl-power-series/tools/forms
  (:use #:cl))

(in-package #:cl-power-series/tools/forms)

;;; What has changed since SERIES 2.2.11, as data.

(defparameter *settled*
  '(("SYMBOLICS" nil "Symbolics Genera")
    ("GENERA" nil "Symbolics Genera")
    ("GCL" nil "GCL, before it had the ANSI standard's packages")
    ("MCL" nil "Macintosh Common Lisp")
    ("SCL" nil "Scieneer CL")
    ("CMU18" nil "CMUCL 18")
    ("CMU18E" nil "CMUCL 18")
    ("ALLEGRO-V6.1" nil "Allegro CL 6.1")
    ("ALLEGRO-VERSION>=" t "Allegro CL 5.0")
    ("SERIES-ANSI" t "Lisps from before the ANSI standard")
    ("SERIES-PLAIN" nil "the switch series-plain, which nothing turns on")
    ("CLTL2-SERIES" nil "the switch cltl2-series, which nothing turns on")
    ("OLD-SCAN-RANGE" nil "the switch old-scan-range, which nothing turns on")
    ("EXTENSIONS" nil "the switch extensions, which nothing turns on")
    ("IGNORE" nil "code marked to be ignored")
    ("NIL" nil "code marked to be ignored"))
  "Features whose value is known wherever the kernel asks for them: the name, whether it's
present, and what the code for the other value was for.")

(defparameter *dropped*
  '(("cl:pushnew ':series-ansi cl:*features*" "a feature that every Lisp would have now")
    ("cl:pushnew ':allegro-modern cl:*features*" "a feature that nothing tests"))
  "Top-level forms that are gone although no settled feature says so: a part of the text of
each, and the reason.")

(defparameter *renamed*
  '((":SERIES" . ":SERIES-KERNEL")
    ("\"SERIES\"" . "\"SERIES-KERNEL\""))
  "Tokens of the original that name its package, feature or module, and the kernel's.")

;;; Reading: a file becomes a list of trees.  A token is a string, a list is a list, and
;;; a quote or the like is a list that starts with a symbol of this package.  A reader
;;; conditional is a structure, so that it can be settled later.

(defstruct conditional
  "A form behind #+ or #-."
  (line 0 :type integer)
  (sign #\+ :type character)
  (test nil)
  (form nil))

(defstruct top-level
  "A top-level form: its line, the times when it's evaluated, the form, and its file."
  (line 0 :type integer)
  (times '() :type list)
  (form nil)
  (file "" :type string))

(defvar *text* "" "The text that is read.")
(defvar *position* 0 "The place in *TEXT* that is read next.")
(defvar *removed* '() "What was settled away in a file: lists of the line, the tree and the reasons.")
(defvar *notes* '() "What is gone, as lists of the file, the line, the text and the reason.")
(defvar *kept* nil "True when the kernel has code that should be gone.")

(declaim (ftype function read-tree))

(defun peek (&optional (ahead 0))
  "The character AHEAD places after the next one, or NIL after the end."
  (let ((position (+ *position* ahead)))
    (when (< position (length *text*))
      (char *text* position))))

(defun blank-p (character)
  "True if CHARACTER separates tokens."
  (member character '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun line ()
  "The number of the line that is read."
  (1+ (count #\Newline *text* :end *position*)))

(defun skip-block-comment ()
  "Move past a comment between #| and |#, and the comments in it."
  (incf *position* 2)
  (loop with depth = 1
        while (plusp depth)
        do (cond ((and (eql (peek) #\|) (eql (peek 1) #\#))
                  (decf depth)
                  (incf *position* 2))
                 ((and (eql (peek) #\#) (eql (peek 1) #\|))
                  (incf depth)
                  (incf *position* 2))
                 ((peek)
                  (incf *position*))
                 (t (error "A comment has no end.")))))

(defun skip-blanks ()
  "Move to the next token."
  (loop
    (let ((next (peek)))
      (cond ((null next)
             (return))
            ((blank-p next)
             (incf *position*))
            ((char= next #\;)
             (setf *position* (or (position #\Newline *text* :start *position*)
                                  (length *text*))))
            ((and (char= next #\#) (eql (peek 1) #\|))
             (skip-block-comment))
            (t (return))))))

(defun read-string-token ()
  "Read a string, with its quotes and as it's written, whatever the ends of its lines."
  (let ((start *position*))
    (incf *position*)
    (loop until (char= (peek) #\")
          do (incf *position* (if (char= (peek) #\\) 2 1)))
    (incf *position*)
    (remove #\Return (subseq *text* start *position*))))

(defun read-symbol-token ()
  "Read a symbol, a number or a character.  Its case counts only behind a bar or a backslash."
  (with-output-to-string (token)
    (loop for next = (peek)
          until (or (null next) (blank-p next) (find next "()\"';`,"))
          do (cond ((char= next #\\)
                    (write-char next token)
                    (write-char (peek 1) token)
                    (incf *position* 2))
                   ((char= next #\|)
                    (let ((end (position #\| *text* :start (1+ *position*))))
                      (write-string *text* token :start *position* :end (1+ end))
                      (setf *position* (1+ end))))
                   (t (write-char (char-upcase next) token)
                      (incf *position*))))))

(defun read-elements ()
  "Read the elements of a list, and its closing parenthesis."
  (incf *position*)
  (loop do (skip-blanks)
        until (eql (peek) #\))
        collect (if (peek) (read-tree) (error "A list has no end."))
        finally (incf *position*)))

(defun read-marked (mark length)
  "Read the form after a prefix of LENGTH characters, as a list of MARK and the form."
  (incf *position* length)
  (list mark (read-tree)))

(defun read-conditional ()
  "Read a reader conditional: its test, and the form behind it."
  (let ((line (line))
        (sign (peek 1)))
    (incf *position* 2)
    (let* ((test (read-tree))
           (form (read-tree)))
      (make-conditional :line line :sign sign :test test :form form))))

(defun read-tree ()
  "Read the next form of *TEXT* as a tree."
  (skip-blanks)
  (let ((next (peek))
        (second (peek 1)))
    (case next
      (#\( (read-elements))
      (#\" (read-string-token))
      (#\' (read-marked 'quote-mark 1))
      (#\` (read-marked 'backquote-mark 1))
      (#\, (case second
             (#\@ (read-marked 'splice-mark 2))
             (#\. (read-marked 'destructive-splice-mark 2))
             (t (read-marked 'comma-mark 1))))
      (#\# (case second
             ((#\+ #\-) (read-conditional))
             (#\' (read-marked 'function-mark 2))
             (#\. (read-marked 'read-time-mark 2))
             (#\( (incf *position*)
              (cons 'vector-mark (read-elements)))
             (#\\ (let ((start *position*))
                    (incf *position* 3)
                    (loop while (and (peek) (alphanumericp (peek)))
                          do (incf *position*))
                    (let ((name (subseq *text* start *position*)))
                      (if (= (length name) 3) name (string-upcase name)))))
             (t (read-symbol-token))))
      (t (read-symbol-token)))))

;;; Settling the reader conditionals

(defun feature-name (test)
  "The name of the feature TEST, with or without its colon."
  (string-left-trim ":" test))

(defun settle-test (test)
  "TEST with the settled features replaced by their values: T, NIL or what is left."
  (flet ((settle-all (tests unit)
           ;; Drop the tests that have the value UNIT.
           (remove unit (mapcar #'settle-test tests)))
         (join (operator tests)
           (if (rest tests) (cons operator tests) (first tests))))
    (if (stringp test)
        (let ((entry (assoc (feature-name test) *settled* :test #'string=)))
          (if entry (second entry) (feature-name test)))
        (let ((operator (feature-name (first test)))
              (operands (rest test)))
          (cond ((string= operator "NOT")
                 (let ((value (settle-test (first operands))))
                   (if (member value '(t nil)) (not value) (list "NOT" value))))
                ((string= operator "AND")
                 (let ((left (settle-all operands t)))
                   (cond ((member nil left) nil)
                         ((null left) t)
                         (t (join "AND" left)))))
                ((string= operator "OR")
                 (let ((left (settle-all operands nil)))
                   (cond ((member t left) t)
                         ((null left) nil)
                         (t (join "OR" left)))))
                ;; Every Allegro CL in use is later than those that SERIES asks about.
                ((string= operator "VERSION>=") t)
                (t (error "~s isn't a test of features." test)))))))

(defun reasons (test)
  "What the settled features in TEST stood for."
  (if (stringp test)
      (let ((entry (assoc (feature-name test) *settled* :test #'string=)))
        (when entry (list (third entry))))
      (remove-duplicates (mapcan #'reasons (rest test)) :test #'string=)))

(defun settle (tree)
  "TREE with its reader conditionals settled, as a list of no trees or one."
  (cond ((conditional-p tree)
         (let* ((test (settle-test (conditional-test tree)))
                (plus (char= (conditional-sign tree) #\+))
                (value (if (or plus (not (member test '(t nil)))) test (not test))))
           (case value
             ((t) (settle (conditional-form tree)))
             ((nil)
              (push (list (conditional-line tree) tree
                          (reasons (conditional-test tree)))
                    *removed*)
              '())
             (t (let ((form (settle (conditional-form tree))))
                  (when form
                    (list (list 'conditional-mark (conditional-sign tree) test
                                (first form)))))))))
        ((consp tree)
         (list (mapcan #'settle tree)))
        (t (list tree))))

;;; Top-level forms

(defparameter *all-times* '(":COMPILE-TOPLEVEL" ":LOAD-TOPLEVEL" ":EXECUTE")
  "The times of EVAL-WHEN that mean always, by their names in the ANSI standard.")

(defun standard-times (times)
  "TIMES, as written in an EVAL-WHEN, by their names in the ANSI standard and in one order."
  (let ((names (sublis '(("COMPILE" . ":COMPILE-TOPLEVEL") ("LOAD" . ":LOAD-TOPLEVEL")
                         ("EVAL" . ":EXECUTE"))
                       times :test #'equal)))
    (remove-if-not (lambda (time) (member time names :test #'string=)) *all-times*)))

(defun open-form (form line times file)
  "The top-level forms in FORM: itself, or those inside a PROGN or an EVAL-WHEN."
  (cond ((equal (first form) "PROGN")
         (loop for inner in (rest form)
               append (open-form inner line times file)))
        ((member (first form) '("EVAL-WHEN" "CL:EVAL-WHEN") :test #'equal)
         (loop with inner-times = (standard-times (second form))
               for inner in (cddr form)
               append (open-form inner line inner-times file)))
        ((equal (first form) "IN-PACKAGE")
         '())
        (t (list (make-top-level :line line :times times :form form :file file)))))

(defun read-text (file)
  "The text of FILE.  Every octet is a character, so that no encoding is in the way."
  (with-open-file (in file :external-format :latin-1)
    (let* ((text (make-string (file-length in)))
           (end (read-sequence text in)))
      (subseq text 0 end))))

(defun top-level-forms (file name)
  "The top-level forms of FILE, which is called NAME, with the conditionals settled."
  (let ((*text* (read-text file))
        (*position* 0))
    (loop do (skip-blanks)
          while (peek)
          append (let ((line (line)))
                   (loop for tree in (settle (read-tree))
                         append (open-form tree line '() name))))))

;;; Notes on what is gone

(defun written (tree)
  "TREE as text that can be read again, more or less."
  (cond ((null tree) "()")
        ((stringp tree) (string-downcase tree))
        ((conditional-p tree)
         (format nil "#~a~a ~a" (conditional-sign tree) (written (conditional-test tree))
                 (written (conditional-form tree))))
        ((and (consp tree) (eq (first tree) 'conditional-mark))
         (format nil "#~a~a ~a" (second tree) (written (third tree)) (written (fourth tree))))
        ((symbolp tree) (string-downcase tree))
        (t (let ((prefix (getf '(quote-mark "'" backquote-mark "`" comma-mark ","
                                 splice-mark ",@" destructive-splice-mark ",."
                                 function-mark "#'" read-time-mark "#.")
                               (first tree))))
             (if prefix
                 (concatenate 'string prefix (written (second tree)))
                 (format nil "(~{~a~^ ~})" (mapcar #'written tree)))))))

(defun shortened (text)
  "The start of TEXT, on one line."
  (let ((line (substitute #\Space #\Newline text)))
    (if (> (length line) 90)
        (concatenate 'string (subseq line 0 87) "...")
        line)))

(defun note-removed (file removed)
  "Add what was REMOVED from FILE to the notes."
  (loop for (line tree reasons) in removed
        do (push (list file line (shortened (written tree)) (format nil "~{~a~^; ~}" reasons))
                 *notes*)))

;;; The two sides

(defun rename-tokens (tree)
  "TREE of the original with the kernel's names for the package, the feature and the module."
  (cond ((stringp tree)
         (let ((entry (assoc tree *renamed* :test #'string=)))
           (if entry (cdr entry) tree)))
        ((consp tree) (mapcar #'rename-tokens tree))
        (t tree)))

(defun renamed (form)
  "FORM of the original as the kernel should have it."
  (if (equal (first form) "DEFPACKAGE")
      (list* (first form) "#:SERIES-KERNEL" (rest (rest form)))
      (rename-tokens form)))

(defun original-directory ()
  "The directory of SERIES's release."
  (let ((directory (funcall (find-symbol "WHERE-IS-SYSTEM" '#:ql) "series")))
    (or directory
        (progn (funcall (find-symbol "ENSURE-INSTALLED" '#:ql-dist)
                        (funcall (find-symbol "FIND-SYSTEM" '#:ql-dist) "series"))
               (funcall (find-symbol "WHERE-IS-SYSTEM" '#:ql) "series"))
        (error "SERIES isn't in Quicklisp."))))

(defun original-forms ()
  "The forms that the kernel should have, from the original."
  (loop for name in '("s-package.lisp" "s-code.lisp")
        append (let ((*removed* '()))
                 (prog1 (top-level-forms (merge-pathnames name (original-directory)) name)
                   (note-removed name *removed*)))))

(defun kernel-forms ()
  "The forms that the kernel has, from every file of its system."
  (let ((system (asdf:find-system "cl-power-series/kernel"))
        (*removed* '()))
    (labels ((files (component)
               (if (typep component 'asdf:parent-component)
                   (mapcan #'files (asdf:component-children component))
                   (list component))))
      (prog1 (loop for file in (files system)
                   append (top-level-forms (asdf:component-pathname file)
                                           (format nil "~{~a~^/~}"
                                                   (rest (asdf:component-find-path file)))))
        (when *removed*
          (format t "The kernel still has code for:~%~{  ~a~%~}"
                  (remove-duplicates (mapcan #'third *removed*) :test #'string=))
          (setf *kept* t))))))

(defun drop-listed (forms)
  "FORMS without those of *DROPPED*, which are noted."
  (loop for form in forms
        for text = (written (top-level-form form))
        for entry = (find-if (lambda (dropped) (search (first dropped) text)) *dropped*)
        if entry
          do (push (list (top-level-file form) (top-level-line form) (shortened text)
                         (second entry))
                   *notes*)
        else
          collect form))

(defun key (form)
  "What has to be the same of FORM in both."
  (list (top-level-times form) (top-level-form form)))

;;; What the fixes change

(defun definition-name (form)
  "The name of what the top-level FORM defines, as text."
  (labels ((name (tree)
             ;; A form after #+ or #- is the last part of its mark.
             (if (and (consp tree) (eq (first tree) 'conditional-mark))
                 (name (fourth tree))
                 (written (second tree)))))
    (name (top-level-form form))))

(defun listed (key)
  "The definitions that kernel/changes.sexp has under KEY, as lists of the file and the name."
  (remove-duplicates
   (loop for (nil . plist) in (uiop:read-file-form
                               (asdf:system-relative-pathname "cl-power-series" "kernel/changes.sexp"))
         append (getf plist key))
   :test #'equal))

(defun place (form)
  "The file of the kernel's FORM, and the name of what it defines."
  (list (top-level-file form) (definition-name form)))

(defun without-listed (missing extra)
  "MISSING and EXTRA, the forms that only one side has, without those that a fix explains.
The third value is the listed definitions that aren't changed, added or removed."
  (let ((changed (listed :changed)) (added (listed :added)) (removed (listed :removed)))
    (flet ((counterpart (form)
             ;; The entry for a form of the original that is changed.
             (find (definition-name form) changed :key #'second :test #'equal)))
      (values (remove-if (lambda (form)
                           (or (counterpart form)
                               (find (definition-name form) removed :key #'second :test #'equal)))
                         missing)
              (remove-if (lambda (form)
                           (or (member (place form) changed :test #'equal)
                               (member (place form) added :test #'equal)))
                         extra)
              (append (remove-if (lambda (entry)
                                   (and (find (second entry) missing :key #'definition-name :test #'equal)
                                        (find entry extra :key #'place :test #'equal)))
                                 changed)
                      (remove-if (lambda (entry) (find entry extra :key #'place :test #'equal))
                                 added)
                      (remove-if (lambda (entry)
                                   (and (find (second entry) missing :key #'definition-name :test #'equal)
                                        (not (find entry extra :key #'place :test #'equal))))
                                 removed))))))

(defun compare-forms ()
  "Compare both sides, print the outcome, and return true if every form is in its place."
  (let* ((original (drop-listed (original-forms)))
         (kernel (kernel-forms))
         (left (make-hash-table :test #'equal)))
    (dolist (form kernel)
      (push form (gethash (key form) left)))
    (let* ((missing (loop for form in original
                          for wanted = (list (top-level-times form)
                                             (renamed (top-level-form form)))
                          unless (pop (gethash wanted left))
                            collect form))
           (extra (loop for forms being the hash-values of left
                        append forms))
           (stale '()))
      (multiple-value-setq (missing extra stale) (without-listed missing extra))
      (flet ((show (title forms)
               (when forms
                 (format t "~a:~%~{  ~{(~s ~s), line ~d: ~a~}~%~}" title
                         (loop for form in forms
                               collect (list (top-level-file form) (definition-name form)
                                             (top-level-line form)
                                             (shortened (written (top-level-form form)))))))))
        (format t "~&~d top-level forms of the original are left, and ~d are in ~d files of the kernel.~%"
                (length original) (length kernel)
                (length (remove-duplicates (mapcar #'top-level-file kernel) :test #'string=)))
        (format t "~d are changed, ~d added and ~d taken out, each for a fault on the list.~%"
                (length (listed :changed)) (length (listed :added)) (length (listed :removed)))
        (show "In the original and not the same in the kernel" missing)
        (show "In the kernel and not the same in the original" extra)
        (format t "~{On the list, and not changed: ~{~a, ~a~}~%~}" stale))
      (and (null missing) (null extra) (null stale) (not *kept*)))))

(defun print-removed ()
  "Print what is gone, in the order of the original."
  (let ((notes (stable-sort (sort (copy-list *notes*) #'< :key #'second)
                            #'string> :key #'first)))
    (format t "~&~d forms and branches are gone:~%~{~{~a:~d: ~a~%    for ~a~}~%~}"
            (length notes) notes)))

(defun main ()
  "Run the check, print what is asked for, and exit."
  (let ((same (compare-forms)))
    (format t "~d forms and branches of the original are gone, each for a reason on the list.~%"
            (length *notes*))
    (when (uiop:getenvp "REMOVED")
      (print-removed))
    (format t "~&FORMS-~:[FAILED~;PASSED~]~%" same)
    (finish-output)
    (uiop:quit (if same 0 1))))

(pushnew (merge-pathnames "../../" (make-pathname :name nil :type nil :defaults *load-truename*))
         asdf:*central-registry* :test #'equal)

(main)
