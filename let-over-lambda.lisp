;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: LET-OVER-LAMBDA; Base: 10 -*- file: let-over-lambda.lisp

(in-package :let-over-lambda)

(named-readtables:in-readtable :fare-quasiquote)

;; Antiweb (C) Doug Hoyte

;; This is a "production" version of LOL with bug-fixes
;; and new features in the spirit of the book.

;; See http://letoverlambda.com

;; This is the source code for the book
;; _Let_Over_Lambda_ by Doug Hoyte.
;; This code is (C) 2002-2008, Doug Hoyte.
;;
;; You are free to use, modify, and re-distribute
;; this code however you want, except that any
;; modifications must be clearly indicated before
;; re-distribution. There is no warranty,
;; expressed nor implied.
;;
;; Attribution of this code to me, Doug Hoyte, is
;; appreciated but not necessary. If you find the
;; code useful, or would like documentation,
;; please consider buying the book!

;; Modifications by "the Phoeron" Colin J.E. Lupton, 2012--2023
;; - Support for ASDF/Quicklisp
;; - Cheap hacks to support new Backquote implementation in SBCL v1.2.2

;; Modifications by Claude (Anthropic), orchestrated by "the Phoeron"
;; Colin J.E. Lupton, 2026 (version 1.2.0; see CHANGELOG.md):
;; - FACT and CHOOSE are restored from the book (chapter 1)
;; - PRUNE-IF-MATCH-BODIES-FROM-SUB-LEXICAL-SCOPE is restored from the
;;   production code, with the corrections in issue 3
;; - Docstrings on the exported definitions
;; Faults fixed in the book's code (lol-orig.lisp):
;; - FFORMAT's compiler macro passed the destination to a FORMATTER
;;   function as its stream, so compiled calls with destination T, a
;;   string, or NIL only at run time did not do what FORMAT does; it now
;;   expands to FORMAT with a FORMATTER function as the control
;; - FACT never returned for an argument that is not a non-negative
;;   integer, nor CHOOSE for R greater than N; both now signal TYPE-ERROR
;; - DEFMACRO/G! bound gensyms a body might not use; it now declares them
;;   ignorable
;; - #> kept the CR of a CR LF line in its terminator and read on to the
;;   end of the file; it now drops the CR
;; - NLET-TAIL bound a loop variable it never used; it no longer does
;; - SORTF's template used #1= and #2= labels, which fare-quasiquote can't
;;   expand on CLISP; it now repeats the places, with the same expansion
;; Faults fixed in the production code:
;; - #~ signalled END-OF-FILE when the text ended after the expression; it
;;   now reads to the end of the text
;; - PRUNE-IF-MATCH-BODIES-FROM-SUB-LEXICAL-SCOPE kept the bodies of nested
;;   IF-MATCH and WHEN-MATCH forms and dropped their match forms; it now
;;   drops the bodies and walks the match forms and ELSE parts (issue 3)
;; Faults fixed in later changes to this repository:
;; - The readtable is named LOL:LOL-SYNTAX again, as well as :LOL-SYNTAX
;; - DEFUN! declares its gensym variables ignorable

;; Safety feature for SBCL>=v1.2.2
#+sbcl
(eval-when (:compile-toplevel :execute)
  (handler-case
      (progn
        (sb-ext:assert-version->= 1 2 2)
        (setq *features* (remove 'old-sbcl *features*)))
    (error ()
      (pushnew 'old-sbcl *features*))))

(defun group (source n)
  "Split the list SOURCE into a list of sublists of N elements each, the
last holding what is left.  Signal an error when N is zero."
  (if (zerop n) (error "zero length"))
  (labels ((rec (source acc)
             (let ((rest (nthcdr n source)))
               (if (consp rest)
                   (rec rest (cons
                               (subseq source 0 n)
                               acc))
                   (nreverse
                     (cons source acc))))))
    (if source (rec source nil) nil)))

(eval-when (:compile-toplevel :execute :load-toplevel)
  (defun mkstr (&rest args)
    "The string of each of ARGS printed with PRINC, one after another."
    (with-output-to-string (s)
      (dolist (a args) (princ a s))))

  (defun symb (&rest args)
    "Intern the MKSTR of ARGS in the current package and return the symbol."
    (values (intern (apply #'mkstr args))))

  (defun flatten (x)
    "The atoms of the tree X, other than NIL, in order from left to right.
On SBCL it also looks inside the comma objects of its backquote syntax."
    (labels ((rec (x acc)
                  (cond ((null x) acc)
                        #+(and sbcl (not lol::old-sbcl))
                        ((typep x 'sb-impl::comma) (rec (sb-impl::comma-expr x) acc))
                        ((atom x) (cons x acc))
                        (t (rec
                             (car x)
                             (rec (cdr x) acc))))))
      (rec x nil)))

  (defun g!-symbol-p (s)
    "True when S is a symbol whose name starts with G! and goes on."
    (and (symbolp s)
         (> (length (symbol-name s)) 2)
         (string= (symbol-name s)
                  "G!"
                  :start1 0
                  :end1 2)))

  (defun o!-symbol-p (s)
    "True when S is a symbol whose name starts with O! and goes on."
    (and (symbolp s)
         (> (length (symbol-name s)) 2)
         (string= (symbol-name s)
                  "O!"
                  :start1 0
                  :end1 2)))

  (defun o!-symbol-to-g!-symbol (s)
    "The symbol G!NAME, interned in the current package, for the symbol O!NAME."
    (symb "G!"
          (subseq (symbol-name s) 2))))

(defun fact (x)
  "The factorial of the non-negative integer X.  Signal a TYPE-ERROR for any
other X."
  (check-type x (integer 0))
  (if (= x 0)
    1
    (* x (fact (- x 1)))))

(defun choose (n r)
  "The number of ways to choose R things from N, the binomial coefficient, for
non-negative integers R no greater than N.  Signal a TYPE-ERROR otherwise."
  (check-type n (integer 0))
  (check-type r (integer 0))
  (unless (<= r n)
    (error 'type-error :datum r :expected-type `(integer 0 ,n)))
  (/ (fact n)
     (fact (- n r))
     (fact r)))

(defmacro defmacro/g! (name args &rest body)
  "Define a macro as DEFMACRO does, binding each G!NAME symbol in BODY to a
fresh GENSYM, so that the expansion can use it without capturing a variable.
A G! symbol that BODY only quotes or names as a function draws no warning."
  (let ((syms (remove-duplicates
               (remove-if-not #'g!-symbol-p
                              (flatten body)))))
    (multiple-value-bind (body declarations docstring)
        (parse-body body :documentation t)
      `(defmacro ,name ,args
         ,@(when docstring
             (list docstring))
         ,@declarations
         (let ,(mapcar
                (lambda (s)
                  `(,s (gensym ,(subseq
                                 (symbol-name s)
                                 2))))
                syms)
           (declare (ignorable ,@syms))
           ,@body)))))

(defmacro defmacro! (name args &rest body)
  "Define a macro as DEFMACRO/G! does, and evaluate the argument of each
O!NAME parameter once, in order, binding its value to the gensym G!NAME."
  (let* ((os (remove-if-not #'o!-symbol-p (flatten args)))
         (gs (mapcar #'o!-symbol-to-g!-symbol os)))
    (multiple-value-bind (body declarations docstring)
        (parse-body body :documentation t)
      `(defmacro/g! ,name ,args
         ,@(when docstring
            (list docstring))
         ,@declarations
         `(let ,(mapcar #'list (list ,@gs) (list ,@os))
            ,(progn ,@body))))))

(defmacro defun! (name args &body body)
  "Define a function as DEFUN does, binding each G!NAME symbol in BODY to a
fresh GENSYM on every call: for functions that build code for macros."
  (let ((syms (remove-duplicates
               (remove-if-not #'g!-symbol-p
                              (flatten body)))))
    (multiple-value-bind (body declarations docstring)
        (parse-body body :documentation t)
      `(defun ,name ,args
         ,@(when docstring
             (list docstring))
         ,@declarations
         (let ,(mapcar (lambda (s)
                         `(,s (gensym ,(subseq (symbol-name s)
                                               2))))
                       syms)
           (declare (ignorable ,@syms))
           ,@body)))))

;; Nestable suggestion from Daniel Herring
(eval-when (:compile-toplevel :load-toplevel :execute)
 (defun |#"-reader| (stream sub-char numarg)
   "Read a string up to \"#, with no escape characters.  Inside it, #\"
opens a nested string that a later \"# closes, and both stay in the text."
   (declare (ignore sub-char numarg))
   (let (chars (state 'normal) (depth 1))
     (loop do
          (let ((curr (read-char stream)))
            (cond ((eq state 'normal)
                   (cond ((char= curr #\#)
                          (push #\# chars)
                          (setq state 'read-sharp))
                         ((char= curr #\")
                          (setq state 'read-quote))
                         (t
                          (push curr chars))))
                  ((eq state 'read-sharp)
                   (cond ((char= curr #\")
                          (push #\" chars)
                          (incf depth)
                          (setq state 'normal))
                         (t
                          (push curr chars)
                          (setq state 'normal))))
                  ((eq state 'read-quote)
                   (cond ((char= curr #\#)
                          (decf depth)
                          (if (zerop depth) (return))
                          (push #\" chars)
                          (push #\# chars)
                          (setq state 'normal))
                         (t
                          (push #\" chars)
                          (if (char= curr #\")
                              (setq state 'read-quote)
                              (progn
                                (push curr chars)
                                (setq state 'normal)))))))))
     (coerce (nreverse chars) 'string))))

; (set-dispatch-macro-character #\# #\" #'|#"-reader|)

; This version is from Martin Dirichs
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun |#>-reader| (stream sub-char numarg)
    "Read a here-document: the rest of the line names a terminator, and the
string is the text after that line up to the terminator's first occurrence.
A return at the end of the terminator's line, as in a file with CR LF line
endings read as LF, is not part of the terminator."
    (declare (ignore sub-char numarg))
    (let (chars)
      (do ((curr (read-char stream)
                 (read-char stream)))
          ((char= #\newline curr))
        (push curr chars))
      (when (and chars (char= (first chars) (code-char 13)))
        (pop chars))
      (let ((pattern (nreverse chars))
            output)
        (labels ((match (pos chars)
                   (if (null chars)
                       pos
                       (if (char= (nth pos pattern) (car chars))
                           (match (1+ pos) (cdr chars))
                           (match 0 (cdr (append (subseq pattern 0 pos) chars)))))))
          (do (curr
               (pos 0))
              ((= pos (length pattern)))
            (setf curr (read-char stream)
                  pos (match pos (list curr)))
            (push curr output))
          (coerce
           (nreverse
            (nthcdr (length pattern) output))
           'string))))))

; (set-dispatch-macro-character #\# #\> #'|#>-reader|)

(defun segment-reader (stream ch n)
  "Read N strings from STREAM, each ending at the character CH, and return
them as a list."
  (if (> n 0)
    (let ((chars))
      (do ((curr (read-char stream)
                 (read-char stream)))
          ((char= ch curr))
        (push curr chars))
      (cons (coerce (nreverse chars) 'string)
            (segment-reader stream ch (- n 1))))))

#+cl-ppcre
(defmacro! match-mode-ppcre-lambda-form (o!args o!mods)
 "The form of a function that scans a string with the regular expression
(FIRST ARGS) and returns CL-PPCRE:SCAN-TO-STRINGS's values: the match and
the captures.  MODS is a string of embedded modifiers, such as \"i\"."
 ``(lambda (,',g!str)
     (ppcre:scan-to-strings
       ,(if (zerop (length ,g!mods))
          (car ,g!args)
          (format nil "(?~a)~a" ,g!mods (car ,g!args)))
       ,',g!str)))

#+cl-ppcre
(defmacro! subst-mode-ppcre-lambda-form (o!args)
 "The form of a function that replaces every match of the regular expression
(FIRST ARGS) in a string with (SECOND ARGS)."
 ``(lambda (,',g!str)
     (cl-ppcre:regex-replace-all
       ,(car ,g!args)
       ,',g!str
       ,(cadr ,g!args))))

#+cl-ppcre
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun |#~-reader| (stream sub-char numarg)
    "Read #~m/regex/mods as a function that matches a string, or
#~s/regex/replacement/ as one that replaces every match.  Any character
may stand for the slash."
    (declare (ignore sub-char numarg))
    (let ((mode-char (read-char stream)))
      (cond
        ((char= mode-char #\m)
         (match-mode-ppcre-lambda-form
          (segment-reader stream
                          (read-char stream)
                          1)
          (coerce (loop for c = (read-char stream nil nil)
                     while (and c (alpha-char-p c))
                     collect c
                     finally (when c (unread-char c stream)))
                  'string)))
        ((char= mode-char #\s)
         (subst-mode-ppcre-lambda-form
          (segment-reader stream
                          (read-char stream)
                          2)))
        (t (error "Unknown #~~ mode character"))))))

; #+cl-ppcre (set-dispatch-macro-character #\# #\~ #'|#~-reader|)

(defmacro! dlambda (&rest ds)
  "A function that dispatches on its first argument: each of DS is (KEY
LAMBDA-LIST . BODY), called with the other arguments when the first is
KEY; a clause with the key T takes every argument when no key matches."
  `(lambda (&rest ,g!args)
     (case (car ,g!args)
       ,@(mapcar
           (lambda (d)
             `(,(if (eq t (car d))
                  t
                  (list (car d)))
               (apply (lambda ,@(cdr d))
                      ,(if (eq t (car d))
                         g!args
                         `(cdr ,g!args)))))
           ds))))

;; Graham's alambda
(defmacro alambda (parms &body body)
  "A function of PARMS and BODY in which SELF names the function itself, so
that it can call itself."
  `(labels ((self ,parms ,@body))
     #'self))

;; Graham's aif
(defmacro aif (test then &optional else)
  "IF on TEST, with IT bound to TEST's value in THEN and ELSE."
  `(let ((it ,test))
     (if it ,then ,else)))

(eval-when (:compile-toplevel :execute :load-toplevel)

  (defun |#`-reader| (stream sub-char numarg)
    "Read #`template, or #N`template for N parameters, as a lambda of the
parameters A1 to AN (A1 alone by default) that returns the backquoted
template."
    (declare (ignore sub-char))
    (unless numarg (setq numarg 1))
    `(lambda ,(loop for i from 1 to numarg
                 collect (symb 'a i))
       ,(funcall
         (get-macro-character #\`) stream nil)))

  (defun |#f-reader| (stream sub-char numarg)
    "Read #Nf as (DECLARE (OPTIMIZE (SPEED N) (SAFETY 3-N))); N is 3 by default
and must be from 0 to 3."
    (declare (ignore stream sub-char))
    (setq numarg (or numarg 3))
    (unless (<= numarg 3)
      (error "Bad value for #f: ~a" numarg))
    `(declare (optimize (speed ,numarg)
                        (safety ,(- 3 numarg)))))

  (named-readtables:defreadtable :lol-syntax
    (:fuse :standard :fare-quasiquote)
    (:dispatch-macro-char #\# #\" #'|#"-reader|)
    (:dispatch-macro-char #\# #\> #'|#>-reader|)
    #+cl-ppcre
    (:dispatch-macro-char #\# #\~ #'|#~-reader|)
    (:dispatch-macro-char #\# #\` #'|#`-reader|)
    (:dispatch-macro-char #\# #\f #'|#f-reader|))

  ;; Version 1.1.0 renamed the readtable from LOL:LOL-SYNTAX, the name the
  ;; README and the exports give, to the keyword :LOL-SYNTAX, which broke code
  ;; that selects it by its old name (issue 19).  Both names now select the
  ;; same syntax.
  (named-readtables:defreadtable lol-syntax
    "The Let Over Lambda reader syntax: the standard syntax with
FARE-QUASIQUOTE's backquote, plus #\"...\"#, #>, #~, #` and #f.  The keyword
:LOL-SYNTAX names the same syntax."
    (:merge :lol-syntax)))

(named-readtables:in-readtable :lol-syntax)

(defmacro! nlet-tail (n letargs &body body)
  "Like a named LET whose name N may only be called in tail position: a call
of N sets the variables of LETARGS and jumps back to the start of BODY,
so a loop of any length uses no stack."
  (let ((gs (loop repeat (length letargs)
               collect (gensym))))
    `(macrolet
         ((,n ,gs
            `(progn
               (psetq
                ,@(apply #'nconc
                         (mapcar
                          #'list
                          ',(mapcar #'car letargs)
                          (list ,@gs))))
               (go ,',g!n))))
       (block ,g!b
         (let ,letargs
           (tagbody
              ,g!n (return-from
                    ,g!b (progn ,@body))))))))

(defmacro alet% (letargs &rest body)
  "LET over LETARGS, with THIS bound to the value of the last form of BODY;
run the other forms of BODY, then return THIS."
  `(let ((this) ,@letargs)
     (setq this ,@(last body))
     ,@(butlast body)
     this))

(defmacro alet (letargs &rest body)
  "Like ALET%, but return a function that applies THIS to its arguments, so
that BODY can change what the function does by setting THIS."
  `(let ((this) ,@letargs)
     (setq this ,@(last body))
     ,@(butlast body)
     (lambda (&rest params)
       (apply this params))))

(defun let-binding-transform (bs)
  "The LET bindings BS with each lone symbol made a list of one element."
  (if bs
    (cons
      (cond ((symbolp (car bs))
              (list (car bs)))
            ((consp (car bs))
              (car bs))
            (t
              (error "Bad let bindings")))
      (let-binding-transform (cdr bs)))))

(defmacro pandoriclet (letargs &rest body)
  "Like ALET, but the function also answers :PANDORIC-GET and :PANDORIC-SET
for the variables of LETARGS and THIS, so that GET-PANDORIC and
WITH-PANDORIC can reach them from outside."
  (let ((letargs (cons
                   '(this)
                   (let-binding-transform
                     letargs))))
    `(let (,@letargs)
       (setq this ,@(last body))
       ,@(butlast body)
       (dlambda
         (:pandoric-get (sym)
           ,(pandoriclet-get letargs))
         (:pandoric-set (sym val)
           ,(pandoriclet-set letargs))
         (t (&rest args)
           (apply this args))))))

(defun pandoriclet-get (letargs)
  "The form that returns the variable of LETARGS named by SYM, for PANDORICLET."
  `(case sym
     ,@(mapcar #`((,(car a1)) ,(car a1))
               letargs)
     (t (error
          "Unknown pandoric get: ~a"
          sym))))

(defun pandoriclet-set (letargs)
  "The form that sets the variable of LETARGS named by SYM to VAL, for
PANDORICLET."
  `(case sym
     ,@(mapcar #`((,(car a1))
                   (setq ,(car a1) val))
               letargs)
     (t (error
          "Unknown pandoric set: ~a"
          sym))))

(declaim (inline get-pandoric))

(defun get-pandoric (box sym)
  "The value of the variable SYM inside the pandoric function BOX.  SETF
sets it."
  (funcall box :pandoric-get sym))

(defsetf get-pandoric (box sym) (val)
  `(progn
     (funcall ,box :pandoric-set ,sym ,val)
     ,val))

(defmacro with-pandoric (syms box &rest body)
  "Run BODY with each symbol of SYMS standing for the variable of that name
inside the pandoric function BOX, for reading and for SETF."
  (let ((g!box (gensym "box")))
    `(let ((,g!box ,box))
       (declare (ignorable ,g!box))
       (symbol-macrolet
         (,@(mapcar #`(,a1 (get-pandoric ,g!box ',a1))
                    syms))
         ,@body))))

(defun pandoric-hotpatch (box new)
  "Make the pandoric function BOX run the function NEW from now on."
  (with-pandoric (this) box
    (setq this new)))

(defmacro pandoric-recode (vars box new)
  "Make the pandoric function BOX run NEW from now on, NEW being evaluated
with VARS standing for BOX's variables of those names."
  `(with-pandoric (this ,@vars) ,box
     (setq this ,new)))

(defmacro plambda (largs pargs &rest body)
  "A lambda of LARGS and BODY that is also pandoric: GET-PANDORIC and
WITH-PANDORIC can reach its variables PARGS."
  (let ((pargs (mapcar #'list pargs)))
    `(let (this self)
       (setq
         this (lambda ,largs ,@body)
         self (dlambda
                (:pandoric-get (sym)
                  ,(pandoriclet-get pargs))
                (:pandoric-set (sym val)
                  ,(pandoriclet-set pargs))
                (t (&rest args)
                  (apply this args)))))))

(defvar pandoric-eval-tunnel)

(defmacro pandoric-eval (vars expr)
  "EVAL the value of EXPR with VARS standing for the lexical variables of
those names around the call."
  `(let ((pandoric-eval-tunnel
           (plambda () ,vars t)))
     (eval `(with-pandoric
              ,',vars pandoric-eval-tunnel
              ,,expr))))

;; Chapter 7


(defmacro fast-progn (&rest body)
  "BODY compiled for speed 3 and safety 0."
  `(locally #f ,@body))

(defmacro safe-progn (&rest body)
  "BODY compiled for speed 0 and safety 3."
  `(locally #0f ,@body))

(defun fformat (&rest all)
  "FORMAT, whose compiler macro turns a literal control string into a
FORMATTER function at compile time."
  (apply #'format all))

(define-compiler-macro fformat
                       (&whole form
                        &optional stream (fmt nil fmt-p) &rest args)
  "Compile a call whose control string is a literal string into a call of
FORMAT with a FORMATTER function, which writes to or returns for any
destination as FORMAT does; leave any other call as it is."
  (if (and fmt-p (stringp fmt))
    `(format ,stream (formatter ,fmt) ,@args)
    form))


(declaim (inline make-tlist tlist-left
                 tlist-right tlist-empty-p))

(defun make-tlist ()
  "A new, empty tlist: a queue that is a cons of its first and last conses."
  (cons nil nil))
(defun tlist-left (tl)
  "The leftmost element of the tlist TL, or NIL when it is empty."
  (caar tl))
(defun tlist-right (tl)
  "The rightmost element of the tlist TL, or NIL when it is empty."
  (cadr tl))
(defun tlist-empty-p (tl)
  "True when the tlist TL has no elements."
  (null (car tl)))

(declaim (inline tlist-add-left
                 tlist-add-right))

(defun tlist-add-left (tl it)
  "Add IT to the left end of the tlist TL."
  (let ((x (cons it (car tl))))
    (if (tlist-empty-p tl)
      (setf (cdr tl) x))
    (setf (car tl) x)))

(defun tlist-add-right (tl it)
  "Add IT to the right end of the tlist TL."
  (let ((x (cons it nil)))
    (if (tlist-empty-p tl)
      (setf (car tl) x)
      (setf (cddr tl) x))
    (setf (cdr tl) x)))

(declaim (inline tlist-rem-left))

(defun tlist-rem-left (tl)
  "Remove the leftmost element of the tlist TL and return it.  Signal an
error when TL is empty."
  (if (tlist-empty-p tl)
    (error "Remove from empty tlist")
    (let ((x (car tl)))
      (setf (car tl) (cdar tl))
      (if (tlist-empty-p tl)
        (setf (cdr tl) nil)) ;; For gc
      (car x))))

(declaim (inline tlist-update))

(defun tlist-update (tl)
  "Point the tlist TL's last cons at the end of its list again, after the
list was changed directly."
  (setf (cdr tl) (last (car tl))))

(defun build-batcher-sn (n)
  "The comparators of Batcher's merge-exchange sorting network for N
elements: a list of (I J), with I less than J, in the order they apply."
  (let* (network
         (tee (ceiling (log n 2)))
         (p (ash 1 (- tee 1))))
    (loop while (> p 0) do
      (let ((q (ash 1 (- tee 1)))
            (r 0)
            (d p))
        (loop while (> d 0) do
          (loop for i from 0 to (- n d 1) do
            (if (= (logand i p) r)
              (push (list i (+ i d))
                    network)))
          (setf d (- q p)
                q (ash q -1)
                r p)))
      (setf p (ash p -1)))
    (nreverse network)))

(defmacro! sortf (comparator &rest places)
  "Sort the values of PLACES in place with a sorting network, so that
COMPARATOR is false for each place and the one before it."
  (if places
    `(tagbody
       ,@(mapcar
           #`(let ((,g!a ,(nth (car a1) places))
                   (,g!b ,(nth (cadr a1) places)))
               (if (,comparator ,g!b ,g!a)
                 (setf ,(nth (car a1) places) ,g!b
                       ,(nth (cadr a1) places) ,g!a)))
           (build-batcher-sn (length places))))))

;;;;;; NEW CODE FOR ANTIWEB
#+cl-ppcre
(defun dollar-symbol-p (s)
  "The integer N when S is a symbol named $N, else false."
  (and (symbolp s)
       (> (length (symbol-name s)) 1)
       (string= (symbol-name s)
                "$"
                :start1 0
                :end1 1)
       (ignore-errors (parse-integer (subseq (symbol-name s) 1)))))

;; WARNING: Not %100 correct. Removes forms like (... if-match ...) from the
;; sub-lexical scope even though this isn't an invocation of the macro.
(defun prune-if-match-bodies-from-sub-lexical-scope (tree)
  "TREE without the THEN part of each IF-MATCH form in it and the body of each
WHEN-MATCH form, which bind $1, $2 and so on of their own; the match and the
string of each, and the ELSE part of each IF-MATCH, stay and are pruned in
turn.  From Doug Hoyte's production code, with the corrections in issue 3.
IF-MATCH has not used it since 2015, as its $ variables are symbol macros
that an inner IF-MATCH shadows."
  (cond ((atom tree) tree)
        ((and (eq (car tree) 'if-match)
              (consp (cdr tree))
              (consp (cddr tree)))
         (list* (car tree)
                (prune-if-match-bodies-from-sub-lexical-scope (cadr tree))
                (prune-if-match-bodies-from-sub-lexical-scope (cdddr tree))))
        ((and (eq (car tree) 'when-match)
              (consp (cdr tree)))
         (list (car tree)
               (prune-if-match-bodies-from-sub-lexical-scope (cadr tree))))
        (t (cons (prune-if-match-bodies-from-sub-lexical-scope (car tree))
                 (prune-if-match-bodies-from-sub-lexical-scope (cdr tree))))))

(defmacro! if-match ((match-regex str) then &optional else)
  "Call MATCH-REGEX, usually a #~m function, on STR; if it matches, run THEN
with $1, $2 and so on standing for the captures, else run ELSE.  Using a
capture the match does not have signals an error."
  (let* ((dollars (remove-duplicates
                   (remove-if-not #'dollar-symbol-p
                                  (flatten then))))
         (top (or (car (sort (mapcar #'dollar-symbol-p dollars) #'>))
                  0)))
    `(multiple-value-bind (,g!matches ,g!captures) (,match-regex ,str)
       (declare (ignorable ,g!matches ,g!captures))
       (let ((,g!captures-len (length ,g!captures)))
         (declare (ignorable ,g!captures-len))
         (symbol-macrolet ,(mapcar #`(,(symb "$" a1)
                                       (if (< ,g!captures-len ,a1)
                                           (error "Too few matchs: ~a unbound." ,(mkstr "$" a1))
                                           (aref ,g!captures ,(1- a1))))
                                   (loop for i from 1 to top collect i))
           (if ,g!matches
               ,then
               ,else))))))


(defmacro when-match ((match-regex str) &body forms)
  "IF-MATCH with FORMS as the THEN part and no ELSE part."
  `(if-match (,match-regex ,str)
     (progn ,@forms)))

;; EOF
