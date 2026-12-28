;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: LET-OVER-LAMBDA-TEST; Base: 10 -*-
;;;; file: t/suite.lisp

;;;; Copyright (c) 2015--2026, the LET-OVER-LAMBDA Authors.
;;;; Released under the BSD License (BSD Simplified).  See LICENSE.

(in-package #:let-over-lambda-test)

;;; The cl-falsify suites for LET-OVER-LAMBDA.  Run them with
;;; (asdf:test-system "let-over-lambda") or (cl-falsify:run 'let-over-lambda-test:all).
;;;
;;; Each test states a claim that a run could show to be false.  Tests with
;;; one fixed case run once.  Tests over drawn inputs run 150 trials and ask
;;; for a failure rate below 1/50: (trials-needed 1/50) is 149 failure-free
;;; trials at the default 95% confidence.  cl-falsify prints the seed of each
;;; run and of each failing trial, and replays a failure from its seed before
;;; it gives a verdict.  A pass corroborates a claim; it never proves it.
;;;
;;; These files are read with the standard readtable.  Text in the Let Over
;;; Lambda syntax is built as strings and read with LOL-READ, so the tests
;;; can give it either line ending: no string in these files spans two
;;; lines, and line ends are written as +LINEFEED+ and +RETURN+, so the
;;; tests read the same whether a checkout has LF or CR LF line endings.

(defsuite all :documentation "Every test of LET-OVER-LAMBDA.")
(defsuite known-answers :parent all
  :documentation "The package, the systems and each operator compared with known values.")
(defsuite properties :parent all
  :documentation "Claims about the operators, tested on drawn inputs.")
(defsuite hardening :parent all
  :documentation "Wrong arguments, hostile input and misuse.")

;;; The published API of 1.1.0, which 1.2.0 keeps.

(defparameter +exports+
  '("LOL-SYNTAX" "MKSTR" "SYMB" "GROUP" "FLATTEN" "FACT" "CHOOSE"
    "G!-SYMBOL-P" "DEFMACRO/G!" "O!-SYMBOL-P" "O!-SYMBOL-TO-G!-SYMBOL"
    "DEFMACRO!" "DEFUN!" "#\"-reader" "SEGMENT-READER"
    "MATCH-MODE-PPCRE-LAMBDA-FORM" "SUBST-MODE-PPCRE-LAMBDA-FORM" "#~-reader"
    "DLAMBDA" "ALAMBDA" "AIF" "#`-reader" "#f-reader" "NLET-TAIL" "ALET%"
    "ALET" "IT" "THIS" "SELF" "LET-BINDING-TRANSFORM" "PANDORICLET"
    "PANDORICLET-GET" "PANDORICLET-SET" "GET-PANDORIC" "WITH-PANDORIC"
    "PANDORIC-HOTPATCH" "PANDORIC-RECODE" "PLAMBDA" "PANDORIC-EVAL"
    "FAST-PROGN" "SAFE-PROGN" "FFORMAT" "MAKE-TLIST" "TLIST-LEFT"
    "TLIST-RIGHT" "TLIST-EMPTY-P" "TLIST-ADD-LEFT" "TLIST-ADD-RIGHT"
    "TLIST-REM-LEFT" "TLIST-UPDATE" "BUILD-BATCHER-SN" "SORTF"
    "DOLLAR-SYMBOL-P" "PRUNE-IF-MATCH-BODIES-FROM-SUB-LEXICAL-SCOPE"
    "IF-MATCH" "WHEN-MATCH")
  "The names of the symbols LET-OVER-LAMBDA 1.1.0 exports.")

(defparameter +restored-exports+
  '("FACT" "CHOOSE" "PRUNE-IF-MATCH-BODIES-FROM-SUB-LEXICAL-SCOPE")
  "Exported names that had no definition from 2013 to 1.1.1 and have one again in 1.2.0.")

(defparameter +non-operator-exports+
  '("LOL-SYNTAX" "IT" "THIS" "SELF")
  "Exported names of a readtable and of the variables the anaphoric macros bind.")

(defun lol-symbol (name)
  "The external symbol NAME of LET-OVER-LAMBDA."
  (multiple-value-bind (symbol status) (find-symbol name :let-over-lambda)
    (and (eq status :external) symbol)))

(defparameter +inline-exports+
  '("GET-PANDORIC" "MAKE-TLIST" "TLIST-LEFT" "TLIST-RIGHT" "TLIST-EMPTY-P"
    "TLIST-ADD-LEFT" "TLIST-ADD-RIGHT" "TLIST-REM-LEFT" "TLIST-UPDATE")
  "Exported functions the library declaims inline.")

(declaim (inline %inline-probe))
(defun %inline-probe ()
  "A docstring that this Lisp may drop, as it is declaimed inline."
  nil)

(defun keeps-inline-docstrings-p ()
  "True when this Lisp keeps the docstring of a function declaimed inline.
The standard lets an implementation drop docstrings (CLHS DOCUMENTATION);
CLISP 2.49.93 drops those of inline functions."
  (stringp (documentation '%inline-probe 'function)))

(defun operator-exports ()
  "The exported symbols that name a function or macro."
  (loop for name in +exports+
        unless (member name +non-operator-exports+ :test #'string=)
          collect (lol-symbol name)))

(defun semantic-version-p (string)
  "True when STRING is a Semantic Versioning 2.0.0 core version, MAJOR.MINOR.PATCH,
with no leading zeros."
  (and (stringp string)
       (cl-ppcre:scan "^(0|[1-9][0-9]*)\\.(0|[1-9][0-9]*)\\.(0|[1-9][0-9]*)$" string)
       t))

;;; Reading the Let Over Lambda syntax

(defparameter +linefeed+ (code-char 10))
(defparameter +return+ (code-char 13))

(defun lol-read (string &optional (readtable-name :lol-syntax))
  "Read the first form of STRING with the named readtable READTABLE-NAME, in
this package, without #. evaluation."
  (let ((*readtable* (named-readtables:find-readtable readtable-name))
        (*package* (find-package :let-over-lambda-test))
        (*read-eval* nil))
    (read-from-string string)))

(defun standard-read (string)
  "Read the first form of STRING with the standard readtable, in this package."
  (let ((*readtable* (copy-readtable nil))
        (*package* (find-package :let-over-lambda-test))
        (*read-eval* nil))
    (read-from-string string)))

(defun lol-eval (string)
  "Evaluate the first form of STRING read in the Let Over Lambda syntax, with
this package current, as it is when a file in this package is compiled:
IF-MATCH interns its $N symbols in the current package."
  (let ((*package* (find-package :let-over-lambda-test)))
    (eval (lol-read string))))

(declaim (notinline call-closure))
(defun call-closure (function &rest arguments)
  "Apply FUNCTION to ARGUMENTS, out of line.  LispWorks 8.1.2's compiler binds
a &REST variable to the first argument alone when a LAMBDA form wrapped in a
LET is called where it is written.  DLAMBDA expands to such a form, so
(FUNCALL (LOL:DLAMBDA ...) :B 2) goes wrong there; passing the closure
through this function avoids that."
  (apply function arguments))

(defun lines (&rest strings)
  "STRINGS joined by linefeeds."
  (format nil (concatenate 'string "~{~A~^" (string +linefeed+) "~}") strings))

(defun crlf (string)
  "STRING with a return before each linefeed."
  (with-output-to-string (out)
    (loop for ch across string
          do (when (char= ch +linefeed+) (write-char +return+ out))
             (write-char ch out))))

(defun without-returns (string)
  (remove +return+ string))

;;; Oracles

(defun flatten-oracle (tree)
  "The non-NIL atoms of the cons tree TREE, left to right."
  (let ((out '()))
    (labels ((walk (x)
               (cond ((null x))
                     ((atom x) (push x out))
                     (t (walk (car x)) (walk (cdr x))))))
      (walk tree))
    (nreverse out)))

(defun sorted-under-p (list predicate)
  "True when PREDICATE is false for each element and the one before it."
  (loop for rest on list
        while (cdr rest)
        never (funcall predicate (second rest) (first rest))))

(defun applies-network (network vector)
  "VECTOR, a fresh copy, after each comparator (I J) of NETWORK puts the
smaller of its two elements at I."
  (let ((v (copy-seq vector)))
    (loop for (i j) in network
          do (when (< (aref v j) (aref v i)) (rotatef (aref v i) (aref v j))))
    v))

(defun zero-one-vectors (n)
  "All 2^N vectors of N zeros and ones."
  (loop for bits below (expt 2 n)
        collect (let ((v (make-array n)))
                  (dotimes (i n v) (setf (aref v i) (if (logbitp i bits) 1 0))))))

;;; Generators

(defun trees (depth)
  "Cons trees of depth up to DEPTH, holding symbols, integers and NIL, with
dotted ends."
  (make-generator
   (lambda (prng)
     (labels ((tree (d)
                (case (prng-below prng (if (plusp d) 6 3))
                  (0 nil)
                  (1 (prng-below prng 100))
                  (2 (nth (prng-below prng 5) '(a b c :k g!x)))
                  (3 (cons (tree (1- d)) (tree (1- d))))
                  (t (loop repeat (prng-below prng 4) collect (tree (1- d)))))))
       (tree depth)))
   (format nil "cons trees of depth up to ~D" depth)))

(defun symbol-names ()
  "Symbol names of zero to five characters, often starting with G!, O! or $."
  (make-generator
   (lambda (prng)
     (let ((prefix (nth (prng-below prng 5) '("" "G!" "O!" "$" "G")))
           (tail (with-output-to-string (out)
                   (loop repeat (prng-below prng 4)
                         do (write-char (char "AG!1$0" (prng-below prng 6)) out)))))
       (concatenate 'string prefix tail)))
   "symbol names with G!, O! and $ prefixes"))

;;; Macros defined with the library's definers, read with the standard
;;; readtable: on SBCL their bodies hold its comma objects, which FLATTEN
;;; must look inside.

(defvar *evaluations* 0)

(lol:defmacro! %square (o!x)
  "Square the value of X, which is evaluated once."
  `(* ,g!x ,g!x))

(lol:defmacro/g! %swap-with-temp (a b)
  "Exchange the places A and B through a gensym G!TEMP."
  `(let ((,g!temp ,a))
     (setf ,a ,b ,b ,g!temp)
     (values ,a ,b)))

(lol:defun! %binding-form (value)
  "A LET form binding a fresh gensym to VALUE and returning it."
  `(let ((,g!test ,value))
     ,g!test))

(defmacro %binding-macro (value)
  (%binding-form value))

(defun counted (value)
  "VALUE, counting the call in *EVALUATIONS*."
  (incf *evaluations*)
  value)

;;; SORTF on a fixed number of places: one function for each count.

(defmacro define-sortf-sorters (max)
  `(progn
     ,@(loop for n from 1 to max
             collect (let ((vars (loop for i below n collect (intern (format nil "V~D" i)))))
                       `(defun ,(intern (format nil "SORTF-~D" n)) (list predicate)
                          (destructuring-bind ,vars list
                            (lol:sortf (lambda (a b) (funcall predicate a b)) ,@vars)
                            (list ,@vars)))))))

(define-sortf-sorters 9)

(defun sortf-sort (list predicate)
  "LIST sorted with SORTF, for one to nine elements."
  (funcall (intern (format nil "SORTF-~D" (length list)) :let-over-lambda-test)
           list predicate))

;; EOF
