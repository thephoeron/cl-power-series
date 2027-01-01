;;;; tests/tools/diagrams.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Draws the Hasse diagrams of the documents.  From the root of the
;;;; repository, on SBCL:
;;;;   sbcl --script tests/tools/diagrams.lisp
;;;; writes the images in docs/assets/images/hasse/, and in each document the
;;;; image and its description between two comments:
;;;;   <!-- diagrams.lisp: NAME -->  and  <!-- end of NAME -->
;;;; With CHECK=1 in the environment it writes nothing, and exits with 1 when an
;;;; image or a document isn't what it would write.  It also exits with 1 when a
;;;; line goes down, or repeats what other lines already say.
;;;;
;;;; The diagrams have no background, and their two colors can be read on light
;;;; and on dark pages.

(require :asdf)

(defpackage #:cl-power-series/diagrams
  (:documentation "The tool that draws the Hasse diagrams of the documents.")
  (:use #:common-lisp))

(in-package #:cl-power-series/diagrams)

;;; ------------------------------------------------------------------
;;; The diagrams

(defparameter *diagrams*
  '((:name "releases"
     :document "BUILD-PLAN.md"
     :title "Hasse diagram of releases, each above those it waits for"
     :width 840
     :height 340
     :nodes ((kernel "cl-power-series 0.1" 330 320 t)
             (series "0.2" 330 245 t)
             (polygon "0.3" 220 170 t)
             (rational "0.4" 330 170 t)
             (exponents "0.6" 400 170 t)
             (variables "0.7" 470 170 t)
             (evaluation "0.8" 540 170 t)
             (d-finite "0.5" 330 95 t)
             (stable "1.0.0" 330 20 t)
             (modern "cl-modern-series 0.1" 120 245 nil)
             (p-adic "cl-p-adic 0.1" 80 170 nil)
             (p-adic-later "cl-p-adic 0.2 to 0.6" 110 95 nil)
             (time-1 "cl-time-series 0.1" 680 320 nil)
             (time-2 "cl-time-series 0.2" 600 245 nil)
             (time-3 "cl-time-series 0.3" 670 170 nil)
             (changepoint "cl-changepoint 0.1" 760 245 nil))
     :edges ((series kernel) (modern kernel)
             (polygon series) (rational series) (exponents series)
             (variables series) (evaluation series) (p-adic series) (time-3 series)
             (d-finite rational)
             (p-adic-later polygon) (p-adic-later p-adic)
             (time-2 time-1) (changepoint time-1) (time-3 time-2)
             (stable polygon) (stable d-finite) (stable exponents)
             (stable variables) (stable evaluation)))
    (:name "modules"
     :document "BUILD-PLAN.md"
     :title "Hasse diagram of the kernel's modules, each above those it uses"
     :verb "uses"
     :width 520
     :height 560
     :nodes ((package "package" 260 540 t)
             (settings "settings" 180 480 t)
             (utilities "utilities" 340 480 t)
             (conditions "conditions" 260 420 t)
             (fragments "fragments" 200 360 t)
             (objects "series-objects" 400 360 t)
             (walker "walker" 120 300 t)
             (graph "graph" 120 240 t)
             (generation "code-generation" 340 270 t)
             (merging "merging" 230 180 t)
             (definers "definers" 230 125 t)
             (library "library" 230 70 t)
             (installation "installation" 230 20 t))
     :edges ((settings package) (utilities package)
             (conditions settings) (conditions utilities)
             (fragments conditions) (objects conditions)
             (walker fragments) (graph walker)
             (generation fragments) (generation objects)
             (merging graph) (merging generation)
             (definers merging) (library definers) (installation library))))
  "The diagrams.  A node is a key, a label, the middle of its box, and whether it
belongs to this library.  An edge is a node and one directly below it, and :VERB
says in words what an edge means.")

(defparameter *images* "docs/assets/images/hasse/"
  "The folder of the images, seen from the root of the repository.")

(defparameter *ink* "#797979"
  "The gray of text, of lines and of the boxes of other libraries.")

(defparameter *blue* "#0578e7"
  "The color of the boxes of this library.")

(defvar *problems* 0
  "How many things were wrong.")

(defun complain (control &rest arguments)
  "Print a problem and count it."
  (incf *problems*)
  (format t "~&~?~%" control arguments))

;;; ------------------------------------------------------------------
;;; The order

(defun below (key edges)
  "The keys of the nodes directly below KEY."
  (loop for (upper lower) in edges
        when (eq upper key)
          collect lower))

(defun reaches-p (upper lower edges)
  "True when a path of one or more EDGES goes down from UPPER to LOWER."
  (some (lambda (next)
          (or (eq next lower) (reaches-p next lower edges)))
        (below upper edges)))

(defun check-order (nodes edges)
  "Complain about each edge that goes down on the page, or that a longer path repeats."
  (loop for (upper lower) in edges
        for upper-node = (assoc upper nodes)
        for lower-node = (assoc lower nodes)
        do (cond ((not (and upper-node lower-node))
                  (complain "~a or ~a isn't a node." upper lower))
                 ((not (< (fourth upper-node) (fourth lower-node)))
                  (complain "~a isn't placed above ~a." upper lower))
                 ((some (lambda (between) (reaches-p between lower edges))
                        (remove lower (below upper edges)))
                  (complain "A longer path already says that ~a is above ~a." upper lower)))))

;;; ------------------------------------------------------------------
;;; Drawing

(defun box-width (label)
  "The width of the box of LABEL."
  (+ 16 (ceiling (* 73/10 (length label)))))

(defun draw-edge (stream upper lower)
  "Draw the line between the nodes UPPER and LOWER on STREAM."
  (format stream "<line x1=\"~d\" y1=\"~d\" x2=\"~d\" y2=\"~d\" stroke=\"~a\" stroke-width=\"1.5\"/>~%"
          (third lower) (- (fourth lower) 13) (third upper) (+ (fourth upper) 13) *ink*))

(defun draw-node (stream node page-width)
  "Draw the box and the label of NODE on STREAM."
  (destructuring-bind (key label x y own) node
    (let* ((width (box-width label))
           (left (- x (floor width 2))))
      (unless (<= 1 left (+ left width) (1- page-width))
        (complain "~a is too wide for its place." key))
      (format stream "<rect x=\"~d\" y=\"~d\" width=\"~d\" height=\"26\" rx=\"4\" ~
                      fill=\"none\" stroke=\"~a\" stroke-width=\"1.5\"/>~%"
              left (- y 13) width (if own *blue* *ink*))
      (format stream "<text x=\"~d\" y=\"~d\" text-anchor=\"middle\" fill=\"~a\">~a</text>~%"
              x (+ y 4) *ink* label))))

(defun full-label (node)
  "The label of NODE with the name of its library."
  (destructuring-bind (label own) (list (second node) (fifth node))
    (if (and own (digit-char-p (char label 0)))
        (format nil "cl-power-series ~a" label)
        label)))

(defun order-in-words (nodes edges verb)
  "A sentence for each node with others below it, where VERB says what an edge means."
  (loop for node in nodes
        for lower = (below (first node) edges)
        when lower
          collect (format nil "~a ~a ~{~a~^ and ~}"
                          (full-label node)
                          verb
                          (mapcar (lambda (key) (full-label (assoc key nodes))) lower))))

(defun draw (diagram)
  "The SVG image of DIAGRAM, a string."
  (destructuring-bind (&key title width height nodes edges (verb "waits for") &allow-other-keys)
      diagram
    (with-output-to-string (out)
      (format out "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"~d\" height=\"~d\" viewBox=\"0 0 ~2:*~d ~d\" ~
                   role=\"img\" ~
                   font-family=\"ui-monospace, Menlo, Consolas, Noto Sans Mono, monospace\" font-size=\"12\">~%"
              width height)
      (format out "<title>~a</title>~%<desc>~%~{~a~%~}</desc>~%"
              title (order-in-words nodes edges verb))
      (loop for (upper lower) in edges
            do (draw-edge out (assoc upper nodes) (assoc lower nodes)))
      (dolist (node nodes)
        (draw-node out node width))
      (format out "</svg>~%"))))

;;; ------------------------------------------------------------------
;;; The files

(defun text-lines (text)
  "The lines of the string TEXT, without the CR of a CR LF."
  (with-input-from-string (in text)
    (loop for line = (read-line in nil)
          while line
          collect (string-right-trim '(#\Return) line))))

(defun file-lines (name)
  "The lines of the file NAME, or NIL when there is none."
  (when (probe-file name)
    (text-lines (uiop:read-file-string name :external-format :utf-8))))

(defun put-file (name lines)
  "Write LINES to the file NAME.  With CHECK in the environment, compare them instead."
  (cond ((not (uiop:getenvp "CHECK"))
         (with-open-file (out (ensure-directories-exist name)
                              :direction :output
                              :if-exists :supersede
                              :external-format :utf-8)
           (format out "~{~a~%~}" lines)))
        ((not (equal lines (file-lines name)))
         (complain "~a isn't up to date.  Run this file without CHECK." name))))

(defun put-diagram (diagram)
  "Write the image of DIAGRAM, and its place in the document that shows it."
  (destructuring-bind (&key name document title nodes edges (verb "waits for")
                       &allow-other-keys)
      diagram
    (check-order nodes edges)
    (let* ((image (format nil "~a~a.svg" *images* name))
           (drawing (text-lines (draw diagram)))
           (lines (file-lines document))
           (start (position (format nil "<!-- diagrams.lisp: ~a -->" name) lines
                            :test #'string=))
           (end (position (format nil "<!-- end of ~a -->" name) lines :test #'string=)))
      (cond ((not (and start end (< start end)))
             (complain "~a has no place for ~a." document name))
            ((zerop *problems*)
             (put-file image drawing)
             (put-file document
                       (append (subseq lines 0 (1+ start))
                               (list (format nil "![~a: ~{~a~^; ~}](~a)"
                                             title (order-in-words nodes edges verb) image))
                               (nthcdr end lines))))))))

(mapc #'put-diagram *diagrams*)
(format t "~&~:[~d problem~:p~;The diagrams are right.~]~%" (zerop *problems*) *problems*)
(uiop:quit (if (zerop *problems*) 0 1))
