;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-USER; Base: 10 -*-
;;;; file: t/tools/deliberate-breaks.lisp

;;;; Copyright (c) 2026, the LET-OVER-LAMBDA Authors.
;;;; Released under the BSD License (BSD Simplified).  See LICENSE.

;;;; Shows that the tests can fail: for each break, a fresh SBCL loads the
;;;; library, breaks it on purpose, compiles the tests afresh (so that broken
;;;; macros and readers reach them), and runs the tests aimed at the break,
;;;; each of which must end falsified.  A last fresh SBCL runs the whole
;;;; suite on the unbroken library, which must pass.  Each break lives only
;;;; in its own child process, so nothing needs restoring.  From the
;;;; repository root:
;;;;   sbcl --non-interactive --no-userinit --load t/tools/deliberate-breaks.lisp

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "let-over-lambda-test" :silent t)

;;; Each break is (DESCRIPTION FORM TEST-NAMES).  FORM is evaluated in the
;;; child, in CL-USER, after the library is loaded and before the tests are
;;; compiled; a FORM written (:AFTER-TESTS FORM) is evaluated after they are
;;; compiled.  A break that redefines a function the library declaims inline
;;; declaims it NOTINLINE first: inlining the redefinition into the tests
;;; trips a failed AVER in SBCL 2.6.11's compiler.  Readers are broken in the
;;; readtable :LOL-SYNTAX only, so that LOL:LOL-SYNTAX keeps the unbroken
;;; syntax where a break says so.

(defparameter *breaks*
  '(;; The package, the systems and the readtable
    ("FACT is no longer exported"
     (:after-tests (unexport 'lol:fact :let-over-lambda))
     ("EXPORTS-ARE-THE-PUBLISHED-API"))
    ("a 63rd symbol is exported"
     (export (intern "EXTRA" :let-over-lambda) :let-over-lambda)
     ("EXPORTS-ARE-THE-PUBLISHED-API"))
    ("DLAMBDA has no docstring"
     (setf (documentation 'lol:dlambda 'function) nil)
     ("OPERATORS-ARE-DEFINED-AND-DOCUMENTED"))
    ("the system's version differs from the VERSION file"
     (setf (asdf:component-version (asdf:find-system "let-over-lambda")) "9.9.9")
     ("VERSIONS-AGREE"))
    ("the readtable named LOL:LOL-SYNTAX is gone (1.1.0, issue 19)"
     (named-readtables:unregister-readtable 'lol:lol-syntax)
     ("READTABLE-HAS-BOTH-NAMES"))
    ("CHOOSE loses its definition, as from 2013 to 1.1.1"
     (fmakunbound 'lol:choose)
     ("RESTORED-EXPORTS-ARE-FUNCTIONS"))
    ;; FACT and CHOOSE
    ("FACT of 0 is 2"
     (let ((original (fdefinition 'lol:fact)))
       (setf (fdefinition 'lol:fact)
             (lambda (x) (if (eql x 0) 2 (funcall original x)))))
     ("FACT-AND-CHOOSE-KNOWN-ANSWERS" "FACT-IS-A-PRODUCT"))
    ("FACT returns 1 for a negative argument"
     (let ((original (fdefinition 'lol:fact)))
       (setf (fdefinition 'lol:fact)
             (lambda (x) (if (and (integerp x) (minusp x)) 1 (funcall original x)))))
     ("FACT-AND-CHOOSE-REFUSE-BAD-ARGUMENTS"))
    ("CHOOSE leaves out (N-R)!"
     (defun lol:choose (n r) (/ (lol:fact n) (lol:fact r)))
     ("FACT-AND-CHOOSE-KNOWN-ANSWERS" "CHOOSE-FOLLOWS-PASCALS-RULE"))
    ("CHOOSE returns 0 for R greater than N"
     (let ((original (fdefinition 'lol:choose)))
       (setf (fdefinition 'lol:choose)
             (lambda (n r) (if (and (integerp n) (integerp r) (> r n)) 0 (funcall original n r)))))
     ("FACT-AND-CHOOSE-REFUSE-BAD-ARGUMENTS"))
    ;; Strings, symbols and lists
    ("MKSTR prints with PRIN1"
     (defun lol:mkstr (&rest args)
       (with-output-to-string (s) (dolist (a args) (prin1 a s))))
     ("MKSTR-AND-SYMB-KNOWN-ANSWERS" "MKSTR-AND-SYMB-AGREE-WITH-PRINC"))
    ("SYMB interns in LET-OVER-LAMBDA, not the current package"
     (defun lol:symb (&rest args)
       (values (intern (apply #'lol:mkstr args) :let-over-lambda)))
     ("MKSTR-AND-SYMB-KNOWN-ANSWERS" "MKSTR-AND-SYMB-AGREE-WITH-PRINC"
      "PREFIX-PREDICATES-KNOWN-ANSWERS"))
    ("GROUP drops the short last group"
     (defun lol:group (source n)
       (loop for rest on source by (lambda (x) (nthcdr n x))
             when (>= (length rest) n) collect (subseq rest 0 n)))
     ("GROUP-KNOWN-ANSWERS" "GROUP-PARTITIONS-ITS-LIST"))
    ("GROUP returns NIL for size zero"
     (let ((original (fdefinition 'lol:group)))
       (setf (fdefinition 'lol:group)
             (lambda (source n) (if (zerop n) nil (funcall original source n)))))
     ("BAD-ARGUMENTS-SIGNAL-ERRORS"))
    ("FLATTEN keeps NIL"
     (defun lol:flatten (x)
       (let ((out '()))
         (labels ((walk (y)
                    (cond ((atom y) (push y out))
                          (t (walk (car y)) (unless (null (cdr y)) (walk (cdr y)))))))
           (walk x))
         (nreverse out)))
     ("FLATTEN-KNOWN-ANSWERS" "FLATTEN-AGREES-WITH-THE-ORACLE"))
    ("FLATTEN no longer looks inside SBCL's comma objects (the SBCL 1.2.2 problem)"
     (defun lol:flatten (x)
       (let ((out '()))
         (labels ((walk (y)
                    (cond ((null y))
                          ((atom y) (push y out))
                          (t (walk (car y)) (walk (cdr y))))))
           (walk x))
         (nreverse out)))
     ("FLATTEN-KNOWN-ANSWERS" "FLATTEN-FINDS-BACKQUOTED-SYMBOLS"
      "DEFMACRO/G!-GENSYMS-DO-NOT-CAPTURE"))
    ("G!-SYMBOL-P accepts the bare G!"
     (defun lol:g!-symbol-p (s)
       (and (symbolp s) (> (length (symbol-name s)) 1)
            (string= (symbol-name s) "G!" :end1 2)))
     ("PREFIX-PREDICATES-KNOWN-ANSWERS" "PREFIX-PREDICATES-FOLLOW-THEIR-NAMES"))
    ("O!-SYMBOL-P looks for G!"
     (defun lol:o!-symbol-p (s)
       (and (symbolp s) (> (length (symbol-name s)) 2)
            (string= (symbol-name s) "G!" :end1 2)))
     ("PREFIX-PREDICATES-KNOWN-ANSWERS" "PREFIX-PREDICATES-FOLLOW-THEIR-NAMES"))
    ("DOLLAR-SYMBOL-P takes $A for $0"
     (defun lol:dollar-symbol-p (s)
       (and (symbolp s) (> (length (symbol-name s)) 1)
            (char= #\$ (char (symbol-name s) 0))
            (or (parse-integer (symbol-name s) :start 1 :junk-allowed t) 0)))
     ("DOLLAR-SYMBOL-P-KNOWN-ANSWERS" "PREFIX-PREDICATES-FOLLOW-THEIR-NAMES"))
    ("DOLLAR-SYMBOL-P signals for objects that are not symbols"
     (defun lol:dollar-symbol-p (s)
       (let ((name (symbol-name s)))
         (and (> (length name) 1) (char= #\$ (char name 0))
              (ignore-errors (parse-integer name :start 1)))))
     ("PREDICATES-ACCEPT-ANY-OBJECT"))
    ("LET-BINDING-TRANSFORM drops lone symbols"
     (defun lol:let-binding-transform (bs) (remove-if #'symbolp bs))
     ("LET-BINDING-TRANSFORM-KNOWN-ANSWERS"))
    ("LET-BINDING-TRANSFORM accepts any binding"
     (defun lol:let-binding-transform (bs) (mapcar (lambda (b) (if (consp b) b (list b))) bs))
     ("BAD-ARGUMENTS-SIGNAL-ERRORS"))
    ;; The definers
    ("DEFMACRO! evaluates each O! argument wherever it is used"
     (defmacro lol:defmacro! (name args &rest body)
       (let* ((os (remove-if-not #'lol:o!-symbol-p (lol:flatten args)))
              (renamed (sublis (mapcar (lambda (o) (cons o (lol:o!-symbol-to-g!-symbol o))) os)
                               args)))
         (list* 'defmacro name renamed body)))
     ("DEFMACRO!-EVALUATES-ONCE" "DEFMACRO!-EVALUATES-EACH-ARGUMENT-ONCE"
      "DEFINERS-IN-THE-LOL-SYNTAX"))
    ("DEFMACRO/G! binds each G!NAME to the interned NAME, which captures"
     (defmacro lol:defmacro/g! (name args &rest body)
       (let ((syms (remove-duplicates (remove-if-not #'lol:g!-symbol-p (lol:flatten body)))))
         (list 'defmacro name args
               (list* 'let (mapcar (lambda (s) (list s (list 'intern (subseq (symbol-name s) 2))))
                                   syms)
                      (list 'declare (cons 'ignorable syms))
                      body))))
     ("DEFMACRO/G!-GENSYMS-DO-NOT-CAPTURE"))
    ("DEFUN! makes its gensyms once, when it is defined"
     (defmacro lol:defun! (name args &body body)
       (let ((syms (remove-duplicates (remove-if-not #'lol:g!-symbol-p (lol:flatten body)))))
         (list 'defun name args
               (list* 'let (mapcar (lambda (s) (list s (list 'quote (gensym (subseq (symbol-name s) 2)))))
                                   syms)
                      (list 'declare (cons 'ignorable syms))
                      body))))
     ("DEFUN!-BINDS-FRESH-GENSYMS"))
    ("DEFMACRO/G! no longer declares its gensyms ignorable (1.1.0, issue 18)"
     (defmacro lol:defmacro/g! (name args &rest body)
       (let ((syms (remove-duplicates (remove-if-not #'lol:g!-symbol-p (lol:flatten body)))))
         (list 'defmacro name args
               (list* 'let (mapcar (lambda (s) (list s (list 'gensym (subseq (symbol-name s) 2))))
                                   syms)
                      body))))
     ("G!-SYMBOLS-ONLY-QUOTED-DRAW-NO-WARNING"))
    ;; The reader macros
    ("#\" ends at the first \"#, ignoring nesting"
     (set-dispatch-macro-character
      #\# #\"
      (lambda (stream sub-char numarg)
        (declare (ignore sub-char numarg))
        (with-output-to-string (out)
          (loop for c = (read-char stream)
                do (if (and (char= c #\") (eql (peek-char nil stream nil) #\#))
                       (progn (read-char stream) (return))
                       (write-char c out)))))
      (named-readtables:find-readtable :lol-syntax))
     ("SHARP-QUOTE-KNOWN-ANSWERS" "SHARP-QUOTE-READS-ANY-TEXT-BACK"))
    ("#\" drops a # that opens nothing"
     (let ((original (get-dispatch-macro-character #\# #\" (named-readtables:find-readtable :lol-syntax))))
       (set-dispatch-macro-character
        #\# #\"
        (lambda (stream sub-char numarg)
          (let ((text (funcall original stream sub-char numarg)))
            (with-output-to-string (out)
              (loop for i from 0 below (length text)
                    for c = (char text i)
                    unless (and (char= c #\#) (< (1+ i) (length text))
                                (char/= (char text (1+ i)) #\"))
                      do (write-char c out)))))
        (named-readtables:find-readtable :lol-syntax)))
     ("SHARP-QUOTE-KNOWN-ANSWERS"))
    ("#\" returns what it has read at the end of the text"
     (set-dispatch-macro-character
      #\# #\"
      (lambda (stream sub-char numarg)
        (declare (ignore sub-char numarg))
        (with-output-to-string (out)
          (loop for c = (read-char stream nil nil)
                while c
                do (if (and (char= c #\") (eql (peek-char nil stream nil) #\#))
                       (progn (read-char stream) (return))
                       (write-char c out)))))
      (named-readtables:find-readtable :lol-syntax))
     ("BAD-SYNTAX-SIGNALS-ERRORS"))
    ("#> keeps the return of a CR LF line in its terminator (1.1.0)"
     (set-dispatch-macro-character
      #\# #\>
      (lambda (stream sub-char numarg)
        (declare (ignore sub-char numarg))
        (let ((chars '()))
          (do ((curr (read-char stream) (read-char stream)))
              ((char= #\Newline curr))
            (push curr chars))
          (let ((pattern (nreverse chars)) (output '()))
            (labels ((match (pos chars)
                       (if (null chars)
                           pos
                           (if (char= (nth pos pattern) (car chars))
                               (match (1+ pos) (cdr chars))
                               (match 0 (cdr (append (subseq pattern 0 pos) chars)))))))
              (do ((curr nil) (pos 0))
                  ((= pos (length pattern)))
                (setf curr (read-char stream)
                      pos (match pos (list curr)))
                (push curr output))
              (coerce (nreverse (nthcdr (length pattern) output)) 'string)))))
      (named-readtables:find-readtable :lol-syntax))
     ("HEREDOC-KNOWN-ANSWERS" "HEREDOC-READS-ANY-BODY-BACK"))
    ("SEGMENT-READER keeps the delimiter"
     (let ((original (fdefinition 'lol:segment-reader)))
       (setf (fdefinition 'lol:segment-reader)
             (lambda (stream ch n)
               (mapcar (lambda (s) (concatenate 'string s (string ch)))
                       (funcall original stream ch n)))))
     ("SEGMENT-READER-KNOWN-ANSWERS" "REGEX-READER-KNOWN-ANSWERS"
      "REGEX-READERS-AGREE-WITH-CL-PPCRE"))
    ("#~ signals END-OF-FILE at the end of the text (1.1.0)"
     (let ((original (get-dispatch-macro-character #\# #\~ (named-readtables:find-readtable :lol-syntax))))
       (set-dispatch-macro-character
        #\# #\~
        (lambda (stream sub-char numarg)
          (prog1 (funcall original stream sub-char numarg)
            (unread-char (read-char stream) stream)))
        (named-readtables:find-readtable :lol-syntax)))
     ("REGEX-READER-AT-THE-END-OF-THE-TEXT" "REGEX-READER-KNOWN-ANSWERS"
      "REGEX-READERS-AGREE-WITH-CL-PPCRE"))
    ("MATCH-MODE-PPCRE-LAMBDA-FORM ignores the modifiers"
     (defmacro lol:match-mode-ppcre-lambda-form (args mods)
       (declare (ignore mods))
       (list 'list ''lambda ''(s) (list 'list ''cl-ppcre:scan-to-strings (list 'car args) ''s)))
     ("PPCRE-LAMBDA-FORMS-KNOWN-ANSWERS"))
    ("#` numbers its parameters from A0"
     (set-dispatch-macro-character
      #\# #\`
      (lambda (stream sub-char numarg)
        (declare (ignore sub-char))
        (let ((n (or numarg 1)))
          (list 'lambda
                (loop for i from 0 below n collect (intern (format nil "A~D" i)))
                (funcall (get-macro-character #\`) stream nil))))
      (named-readtables:find-readtable :lol-syntax))
     ("SHARP-BACKQUOTE-KNOWN-ANSWERS" "SHARP-BACKQUOTE-TAKES-N-ARGUMENTS"))
    ("#f gives speed 3 - N and safety N"
     (set-dispatch-macro-character
      #\# #\f
      (lambda (stream sub-char numarg)
        (declare (ignore stream sub-char))
        (let ((n (or numarg 3)))
          (list 'declare (list 'optimize (list 'speed (- 3 n)) (list 'safety n)))))
      (named-readtables:find-readtable :lol-syntax))
     ("SHARP-F-KNOWN-ANSWERS" "SHARP-F-SUMS-TO-THREE" "READTABLE-HAS-BOTH-NAMES"))
    ("#f accepts any number"
     (set-dispatch-macro-character
      #\# #\f
      (lambda (stream sub-char numarg)
        (declare (ignore stream sub-char))
        (let ((n (or numarg 3)))
          (list 'declare (list 'optimize (list 'speed n) (list 'safety (max 0 (- 3 n)))))))
      (named-readtables:find-readtable :lol-syntax))
     ("BAD-SYNTAX-SIGNALS-ERRORS"))
    ;; Closures and control
    ("DLAMBDA's T clause gets the arguments without the key"
     (defmacro lol:dlambda (&rest ds)
       (let ((args (gensym "ARGS")))
         (list 'lambda (list '&rest args)
               (list* 'case (list 'car args)
                      (mapcar (lambda (d)
                                (list (if (eq t (car d)) t (list (car d)))
                                      (list 'apply (cons 'lambda (cdr d)) (list 'cdr args))))
                              ds)))))
     ("DLAMBDA-KNOWN-ANSWERS" "DLAMBDA-DISPATCHES-ON-ITS-KEY"))
    ("DLAMBDA signals for a key it lacks"
     (defmacro lol:dlambda (&rest ds)
       (let ((args (gensym "ARGS")))
         (list 'lambda (list '&rest args)
               (list* 'ecase (list 'car args)
                      (mapcar (lambda (d)
                                (list (list (car d))
                                      (list 'apply (cons 'lambda (cdr d))
                                            (if (eq t (car d)) args (list 'cdr args)))))
                              ds)))))
     ("DLAMBDA-WITHOUT-A-DEFAULT"))
    ("ALAMBDA's SELF can't call the function"
     (defmacro lol:alambda (parms &body body)
       (list 'flet (list (list* 'lol:self parms body)) '(function lol:self)))
     ("ANAPHORS-KNOWN-ANSWERS" "ALAMBDA-RECURSES"))
    ("AIF binds IT to T"
     (defmacro lol:aif (test then &optional else)
       (list 'let (list (list 'lol:it (list 'and test t))) (list 'if 'lol:it then else)))
     ("ANAPHORS-KNOWN-ANSWERS"))
    ("NLET-TAIL assigns the new values to the variables in reverse"
     (defmacro lol:nlet-tail (n letargs &body body)
       (let ((gs (loop repeat (length letargs) collect (gensym)))
             (tag (gensym "N")) (block (gensym "B")))
         (list 'macrolet
               (list (list n gs
                           (list 'list ''progn
                                 (list 'list* ''psetq
                                       (list 'mapcan '(function list)
                                             (list 'quote (reverse (mapcar #'car letargs)))
                                             (cons 'list gs)))
                                 (list 'list ''go (list 'quote tag)))))
               (list 'block block
                     (list 'let letargs
                           (list 'tagbody tag (list 'return-from block (cons 'progn body))))))))
     ("NLET-TAIL-KNOWN-ANSWERS" "NLET-TAIL-SUMS"))
    ("ALET% returns NIL"
     (defmacro lol:alet% (letargs &rest body)
       (list* 'let (list* '(lol:this) letargs) (append (butlast body) (list 'lol:this))))
     ("ALET-KNOWN-ANSWERS"))
    ("ALET returns THIS itself, so replacing THIS changes nothing"
     (defmacro lol:alet (letargs &rest body)
       (list* 'let (list* '(lol:this) letargs)
              (list 'setq 'lol:this (car (last body)))
              (append (butlast body) (list 'lol:this))))
     ("ALET-KNOWN-ANSWERS"))
    ("PANDORICLET-SET sets nothing"
     (defun lol:pandoriclet-set (letargs)
       (declare (ignore letargs))
       '(case lol::sym (t lol::val)))
     ("PANDORIC-KNOWN-ANSWERS" "PANDORIC-FORMS-KNOWN-ANSWERS" "PANDORIC-VARIABLES-ROUND-TRIP"))
    ("a pandoric closure answers NIL for a variable it lacks"
     (defun lol:pandoriclet-get (letargs)
       (list* 'case 'lol::sym
              (append (mapcar (lambda (a) (list (list (car a)) (car a))) letargs)
                      (list '(t nil)))))
     ("PANDORIC-MISUSE-SIGNALS-ERRORS"))
    ("GET-PANDORIC returns a copy"
     (progn
       (declaim (notinline lol:get-pandoric))
       (defun lol:get-pandoric (box sym)
         (copy-tree (funcall box :pandoric-get sym))))
     ("PANDORIC-READERS-HAND-OUT-NO-INTERNALS"))
    ("PANDORIC-HOTPATCH does nothing"
     (defun lol:pandoric-hotpatch (box new)
       (declare (ignore box new))
       nil)
     ("PANDORIC-KNOWN-ANSWERS"))
    ("PANDORIC-EVAL evaluates in the null lexical environment"
     (defmacro lol:pandoric-eval (vars expr)
       (declare (ignore vars))
       (list 'eval expr))
     ("PANDORIC-KNOWN-ANSWERS"))
    ("FAST-PROGN and SAFE-PROGN are swapped"
     (progn
       (defmacro lol:fast-progn (&rest body)
         (list* 'locally '(declare (optimize (speed 0) (safety 3))) body))
       (defmacro lol:safe-progn (&rest body)
         (list* 'locally '(declare (optimize (speed 3) (safety 0))) body)))
     ("PROGN-VARIANTS-KNOWN-ANSWERS"))
    ("FFORMAT's compiler macro drops the last argument"
     (define-compiler-macro lol:fformat (&whole form stream fmt &rest args)
       (declare (ignore form))
       (list* 'format stream fmt (butlast args)))
     ("FFORMAT-AGREES-WITH-FORMAT"))
    ("FFORMAT's compiler macro passes the destination to FORMATTER as its stream, as the book's did"
     (define-compiler-macro lol:fformat (&whole form &optional stream (fmt nil fmt-p) &rest args)
       (cond ((not (and fmt-p (stringp fmt))) form)
             (stream (list* 'funcall (list 'formatter fmt) stream args))
             (t (let ((g (gensym)))
                  (list 'with-output-to-string (list g)
                        (list* 'funcall (list 'formatter fmt) g args))))))
     ("FFORMAT-COMPILED-DESTINATIONS"))
    ("FFORMAT's compiler macro leaves every call as it is"
     (define-compiler-macro lol:fformat (&whole form &rest args)
       (declare (ignore args))
       form)
     ("FFORMAT-COMPILES-LITERAL-CONTROL-STRINGS"))
    ;; Tlists and sorting
    ("TLIST-ADD-LEFT leaves the right end of an empty tlist unset"
     (progn
       (declaim (notinline lol:tlist-add-left))
       (defun lol:tlist-add-left (tl it)
         (setf (car tl) (cons it (car tl)))))
     ("TLIST-KNOWN-ANSWERS" "TLIST-BEHAVES-AS-A-DEQUE"))
    ("TLIST-REM-LEFT returns NIL for an empty tlist"
     (progn
       (declaim (notinline lol:tlist-rem-left))
       (defun lol:tlist-rem-left (tl)
         (if (null (car tl))
             nil
             (let ((x (car tl)))
               (setf (car tl) (cdar tl))
               (when (null (car tl)) (setf (cdr tl) nil))
               (car x)))))
     ("BAD-ARGUMENTS-SIGNAL-ERRORS"))
    ("BUILD-BATCHER-SN drops its last comparator"
     (let ((original (fdefinition 'lol:build-batcher-sn)))
       (setf (fdefinition 'lol:build-batcher-sn)
             (lambda (n) (butlast (funcall original n)))))
     ("BATCHER-KNOWN-ANSWERS" "BATCHER-NETWORKS-SORT" "SORTF-SORTS-ANY-LIST"))
    ("BUILD-BATCHER-SN returns NIL for no elements"
     (let ((original (fdefinition 'lol:build-batcher-sn)))
       (setf (fdefinition 'lol:build-batcher-sn)
             (lambda (n) (if (zerop n) nil (funcall original n)))))
     ("BAD-ARGUMENTS-SIGNAL-ERRORS"))
    ("SORTF exchanges when the comparator holds the right way round"
     (defmacro lol:sortf (comparator &rest places)
       (when places
         (cons 'tagbody
               (mapcar (lambda (pair)
                         (let ((a (gensym "A")) (b (gensym "B"))
                               (pa (nth (first pair) places)) (pb (nth (second pair) places)))
                           (list 'let (list (list a pa) (list b pb))
                                 (list 'if (list comparator a b)
                                       (list 'setf pa b pb a)))))
                       (lol:build-batcher-sn (length places))))))
     ("SORTF-KNOWN-ANSWERS" "SORTF-SORTS-ANY-LIST"))
    ;; The IF-MATCH pruner
    ("the pruner keeps the bodies and drops the match forms, as before issue 3"
     (defun lol:prune-if-match-bodies-from-sub-lexical-scope (tree)
       (if (consp tree)
           (if (or (eq (car tree) 'lol:if-match) (eq (car tree) 'lol:when-match))
               (cddr tree)
               (cons (lol:prune-if-match-bodies-from-sub-lexical-scope (car tree))
                     (lol:prune-if-match-bodies-from-sub-lexical-scope (cdr tree))))
           tree))
     ("PRUNER-KNOWN-ANSWERS" "PRUNER-LEAVES-OTHER-TREES-ALONE"))
    ("the pruner drops the ELSE part of an IF-MATCH"
     (let ((original (fdefinition 'lol:prune-if-match-bodies-from-sub-lexical-scope)))
       (setf (fdefinition 'lol:prune-if-match-bodies-from-sub-lexical-scope)
             (lambda (tree)
               (if (and (consp tree) (eq (car tree) 'lol:if-match) (consp (cdr tree)) (consp (cddr tree)))
                   (list (car tree) (funcall original (cadr tree)))
                   (funcall original tree)))))
     ("PRUNER-KNOWN-ANSWERS" "PRUNER-LEAVES-OTHER-TREES-ALONE"))
    ("the pruner does not walk into nested forms"
     (defun lol:prune-if-match-bodies-from-sub-lexical-scope (tree) (copy-tree tree))
     ("PRUNER-KNOWN-ANSWERS" "PRUNER-LEAVES-OTHER-TREES-ALONE"))
    ;; IF-MATCH and WHEN-MATCH
    ("IF-MATCH binds $N to capture N+1"
     (let ((original (macro-function 'lol:if-match)))
       (setf (macro-function 'lol:if-match)
             (lambda (form env)
               (destructuring-bind ((match-regex str) then &optional else) (rest form)
                 (funcall original
                          (list 'lol:if-match
                                (list (list 'lambda '(s)
                                            (list 'multiple-value-bind '(m r) (list match-regex 's)
                                                  '(values m (and r (subseq r (min 1 (length r)))))))
                                      str)
                                then else)
                          env)))))
     ("IF-MATCH-KNOWN-ANSWERS" "IF-MATCH-BINDS-THE-CAPTURES" "WHEN-MATCH-KNOWN-ANSWERS"))
    ("IF-MATCH gives NIL for a capture the match lacks"
     (let ((original (macro-function 'lol:if-match)))
       (setf (macro-function 'lol:if-match)
             (lambda (form env)
               (list 'handler-case (funcall original form env) '(error () nil)))))
     ("IF-MATCH-KNOWN-ANSWERS"))
    ("WHEN-MATCH runs its forms when nothing matches"
     (defmacro lol:when-match ((match-regex str) &body forms)
       (list 'lol:if-match (list match-regex str) (cons 'progn forms) (cons 'progn forms)))
     ("WHEN-MATCH-KNOWN-ANSWERS"))))

;;; With the environment variable LOL_BREAKS set, only the breaks whose
;;; description contains its text run (for checking a few; the other checks
;;; then report every test without a break).

(let ((only (uiop:getenv "LOL_BREAKS")))
  (when (and only (plusp (length only)))
    (setf *breaks* (remove-if-not (lambda (b) (search only (first b))) *breaks*))))

(defun child-setup ()
  "Evals that load the library and the test framework in a child SBCL, but
not the tests, which the child compiles after the break."
  (list "(load (merge-pathnames \"quicklisp/setup.lisp\" (user-homedir-pathname)))"
        (format nil "(push ~S asdf:*central-registry*)" (namestring (uiop:getcwd)))
        "(ql:quickload '(\"let-over-lambda\" \"cl-falsify\" \"cl-ppcre\" \"named-readtables\" \"uiop\") :silent t)"))

(defun child-load-tests ()
  "Evals that compile and load the tests afresh in the child, letting
compilation warnings that a break causes through, so that the tests run and
record the break."
  (list "(let ((asdf:*compile-file-warnings-behaviour* :ignore)
      (asdf:*compile-file-failure-behaviour* :ignore))
  (handler-bind ((warning (function muffle-warning))
                 (error (lambda (c) (format t \"~&CHILD-ERROR ~S: ~A~%\" (type-of c) c))))
    (asdf:load-system \"let-over-lambda-test\" :force '(\"let-over-lambda-test\"))))"))

(defun child-script (break-form test-names)
  "Evals for a child SBCL: load, break, compile the tests, run TEST-NAMES,
print each verdict.  A BREAK-FORM of the form (:AFTER-TESTS FORM) runs FORM
after the tests are compiled instead, for a break that would stop them
compiling, such as an unexported symbol they name."
  (let* ((*package* (find-package :cl-user))
         (after (and (consp break-form) (eq (first break-form) :after-tests)))
         (break-eval (format nil "(handler-bind ((warning (function muffle-warning))) ~S)"
                             (if after (second break-form) break-form))))
    (append (child-setup)
            (unless after (list break-eval))
            (child-load-tests)
            (when after (list break-eval))
            (list (format nil "(dolist (name (quote ~S))
  (let ((test (find-symbol name \"LET-OVER-LAMBDA-TEST\")))
    (format t \"~~%VERDICT ~~A ~~A~~%\" name
            (cl-falsify:result-verdict
             (first (cl-falsify:report-results (cl-falsify:run test :print nil)))))))" test-names)
                  "(uiop:quit 0)"))))

(defun run-child (evals)
  (uiop:run-program (list* (namestring sb-ext:*runtime-pathname*)
                           "--noinform" "--non-interactive" "--no-userinit"
                           (loop for e in evals append (list "--eval" e)))
                    :output :string :error-output :output :ignore-error-status t))

(defun verdicts (output)
  (with-input-from-string (in output)
    (loop for line = (read-line in nil) while line
          when (and (> (length line) 8) (string= "VERDICT " line :end2 8))
            collect (subseq line 8))))

(let* ((failures 0) (n 0) (checks 0)
       (all-tests (remove-if #'cl-falsify:test-pending
                             (cl-falsify:list-tests 'let-over-lambda-test:all)))
       (untargeted (set-difference (mapcar (lambda (test) (symbol-name (cl-falsify:test-name test)))
                                           all-tests)
                                   (loop for b in *breaks* append (third b))
                                   :test #'string=)))
  (when untargeted
    (format t "~&No break is aimed at: ~{~A~^, ~}~%" untargeted)
    (incf failures))
  (dolist (b *breaks*)
    (destructuring-bind (description form tests) b
      (incf n)
      (incf checks (length tests))
      (let* ((output (run-child (child-script form tests)))
             (vs (verdicts output))
             (caught (and (= (length vs) (length tests))
                          (every (lambda (v) (search "FALSIFIED" v)) vs))))
        (unless caught (incf failures))
        (format t "~&~:[NOT CAUGHT~;caught    ~]  ~A~%~{            ~A~%~}" caught description vs)
        (unless vs
          (format t "~&            no verdicts; the child's errors:~%")
          (with-input-from-string (in output)
            (loop for line = (read-line in nil) while line
                  when (or (search "CHILD-ERROR" line) (search "Unhandled" line))
                    do (format t "            ~A~%" line))))
        (finish-output))))
  (let* ((output (run-child (append (child-setup) (child-load-tests)
                                    (list "(format t \"~&VERDICT all ~A~%\" (cl-falsify:report-passed-p (cl-falsify:run (quote let-over-lambda-test:all) :print nil)))"
                                          "(uiop:quit 0)"))))
         (clean (equal (verdicts output) '("all T"))))
    (format t "~&~D of ~D breaks caught (~D test verdicts); unbroken suite ~:[FAILED~;passes~]~%"
            (- n failures) n checks clean)
    (uiop:quit (if (and clean (zerop failures)) 0 1))))

;; EOF
