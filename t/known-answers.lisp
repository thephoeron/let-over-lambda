;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: LET-OVER-LAMBDA-TEST; Base: 10 -*-
;;;; file: t/known-answers.lisp

;;;; Copyright (c) 2015--2026, the LET-OVER-LAMBDA Authors.
;;;; Released under the BSD License (BSD Simplified).  See LICENSE.

(in-package #:let-over-lambda-test)

;;; The package and the systems

(deftest exports-are-the-published-api
    (:suite known-answers
     :claim "LET-OVER-LAMBDA, nicknamed LOL, exports exactly the 62 symbols of 1.1.0")
  (expect (find-package :lol) "the nickname LOL")
  (expect (eq (find-package :lol) (find-package :let-over-lambda)))
  (expect-equal '() (remove-if #'lol-symbol +exports+)
                :description "every 1.1.0 export is still exported")
  (expect-equal '()
                (let (extra)
                  (do-external-symbols (s :let-over-lambda extra)
                    (unless (member (symbol-name s) +exports+ :test #'string=)
                      (push s extra))))
                :description "nothing else is exported"))

(deftest operators-are-defined-and-documented
    (:suite known-answers
     :claim "Every exported operator names a function or macro with a docstring, where this Lisp keeps docstrings")
  (dolist (symbol (operator-exports))
    (expect (fboundp symbol) (format nil "~S is defined" symbol))
    (unless (and (member (symbol-name symbol) +inline-exports+ :test #'string=)
                 (not (keeps-inline-docstrings-p)))
      (expect (stringp (documentation symbol 'function))
              (format nil "~S has a docstring" symbol)))))

(deftest restored-exports-are-functions
    (:suite known-answers
     :claim "FACT, CHOOSE and PRUNE-IF-MATCH-BODIES-FROM-SUB-LEXICAL-SCOPE, exported with no definition from 2013 to 1.1.1, name functions again")
  (dolist (name +restored-exports+)
    (let ((symbol (lol-symbol name)))
      (expect (and (fboundp symbol) (not (macro-function symbol))) name))))

(deftest fact-and-choose-known-answers
    (:suite known-answers
     :claim "FACT and CHOOSE, restored from chapter 1 of the book, give the textbook values")
  (expect-equal '(1 1 2 6 24 120 3628800) (mapcar #'lol:fact '(0 1 2 3 4 5 10)))
  (expect-equal 2432902008176640000 (lol:fact 20))
  (expect-equal '(1 5 10 10 5 1) (loop for r from 0 to 5 collect (lol:choose 5 r)))
  (expect-equal 1 (lol:choose 0 0))
  (expect-equal 100891344545564193334812497256 (lol:choose 100 50)))

(deftest versions-agree
    (:suite known-answers
     :claim "The VERSION file, the system, the test system and LOL/SYS:*LOL-VERSION* give one Semantic Versioning 2.0.0 version")
  (let ((file (uiop:read-file-form
               (asdf:system-relative-pathname "let-over-lambda" "VERSION")))
        (system (asdf:component-version (asdf:find-system "let-over-lambda")))
        (variable (symbol-value (find-symbol "*LOL-VERSION*" "LET-OVER-LAMBDA/ASDF"))))
    (expect (semantic-version-p file) "the version is MAJOR.MINOR.PATCH")
    (expect-equal file system)
    (expect-equal file variable)
    (expect-equal file (asdf:component-version (asdf:find-system "let-over-lambda-test")))))

(deftest readtable-has-both-names
    (:suite known-answers
     :claim "The readtable is named both LOL:LOL-SYNTAX, as in 1.0.x and the README, and :LOL-SYNTAX, as in 1.1.0, and both read the same (issue 19)")
  (let ((by-symbol (named-readtables:find-readtable 'lol:lol-syntax))
        (by-keyword (named-readtables:find-readtable :lol-syntax)))
    (expect by-symbol "LOL:LOL-SYNTAX names a readtable")
    (expect by-keyword ":LOL-SYNTAX names a readtable")
    (dolist (text (list "#f" "#2f" "#\"a\"b\"#" "#`(,a1 ,a1)"
                        (lines "#>X" "text" "X")))
      (expect-equal (lol-read text :lol-syntax) (lol-read text 'lol:lol-syntax)
                    :description text))))

;;; Strings, symbols and lists

(deftest mkstr-and-symb-known-answers
    (:suite known-answers
     :claim "MKSTR prints its arguments with PRINC; SYMB interns that name in the current package")
  (expect-equal "A1bc" (lol:mkstr 'a 1 "b" #\c))
  (expect-equal "" (lol:mkstr))
  (let ((*package* (find-package :let-over-lambda-test)))
    (expect (eq 'foo-2 (lol:symb 'foo "-" 2)))
    (expect-values '(g!x) (lol:symb "G!" 'x))))

(deftest group-known-answers
    (:suite known-answers
     :claim "GROUP splits a list into sublists of N, the last holding what is left")
  (expect-equal '((1 2) (3 4) (5)) (lol:group '(1 2 3 4 5) 2))
  (expect-equal '((1 2 3)) (lol:group '(1 2 3) 3))
  (expect-equal '((1 2 3)) (lol:group '(1 2 3) 7))
  (expect-equal '() (lol:group '() 2)))

(deftest flatten-known-answers
    (:suite known-answers
     :claim "FLATTEN gives the README's answer, drops NIL, and finds the symbols under the commas of a backquote")
  (expect-equal '(a b c d e f g h i j k)
                (lol:flatten '((a . b) (c . d) (e . (f g h (i . j) . k)))))
  (expect-equal '(a b c d e f g) (lol:flatten '((a . b) (c d (e) (f (g))))))
  (expect-equal '(a b) (lol:flatten '(nil (a nil (nil)) b)))
  (expect-equal '() (lol:flatten nil))
  ;; Read with this Lisp's own backquote, then with fare-quasiquote's.
  (dolist (form (list (standard-read "`(a ,b (c ,@d))")
                      (lol-read "`(a ,b (c ,@d))")))
    (let ((atoms (lol:flatten form)))
      (expect (member (find-symbol "B" :let-over-lambda-test) atoms))
      (expect (member (find-symbol "D" :let-over-lambda-test) atoms)))))

(deftest prefix-predicates-known-answers
    (:suite known-answers
     :claim "G!-SYMBOL-P and O!-SYMBOL-P need a symbol whose name has the prefix and more; O!-SYMBOL-TO-G!-SYMBOL swaps the prefix")
  (expect (lol:g!-symbol-p 'g!x))
  (expect (not (lol:g!-symbol-p 'g!)))
  (expect (not (lol:g!-symbol-p 'o!x)))
  (expect (not (lol:g!-symbol-p "G!X")))
  (expect (lol:o!-symbol-p 'o!x))
  (expect (not (lol:o!-symbol-p 'o!)))
  (expect (not (lol:o!-symbol-p 'g!x)))
  (let ((*package* (find-package :let-over-lambda-test)))
    (expect (eq 'g!foo (lol:o!-symbol-to-g!-symbol 'o!foo)))))

(deftest let-binding-transform-known-answers
    (:suite known-answers
     :claim "LET-BINDING-TRANSFORM makes a lone symbol a binding of one element and keeps the rest")
  (expect-equal '((a) (b 1) (c)) (lol:let-binding-transform '(a (b 1) c)))
  (expect-equal '() (lol:let-binding-transform '())))

(deftest dollar-symbol-p-known-answers
    (:suite known-answers
     :claim "DOLLAR-SYMBOL-P gives N for a symbol named $N, and false otherwise")
  (expect-equal 12 (lol:dollar-symbol-p '$12))
  (expect-equal 1 (lol:dollar-symbol-p '$1))
  (expect (not (lol:dollar-symbol-p '$)))
  (expect (not (lol:dollar-symbol-p '$a)))
  (expect (not (lol:dollar-symbol-p 'x1)))
  (expect (not (lol:dollar-symbol-p "$1"))))

;;; The definers, read with this Lisp's backquote

(deftest defmacro!-evaluates-once
    (:suite known-answers
     :claim "A DEFMACRO! macro evaluates the argument of an O! parameter once, and keeps its docstring")
  (let ((*evaluations* 0))
    (expect-equal 9 (%square (counted 3)))
    (expect-equal 1 *evaluations*))
  (expect-equal "Square the value of X, which is evaluated once."
                (documentation '%square 'function)))

(deftest defmacro/g!-gensyms-do-not-capture
    (:suite known-answers
     :claim "A DEFMACRO/G! macro binds its G! symbols to gensyms, so a user variable of the same name is not captured")
  (let ((temp 1) (other 2))
    (expect-values '(2 1) (%swap-with-temp temp other))
    (expect-equal '(2 1) (list temp other))))

(deftest defun!-binds-fresh-gensyms
    (:suite known-answers
     :claim "A DEFUN! function binds each G! symbol to a fresh uninterned symbol on each call (the 1.1.0 Prove test)")
  (let* ((one (macroexpand-1 '(%binding-macro 123)))
         (two (macroexpand-1 '(%binding-macro 123)))
         (variable (first (first (second one)))))
    (expect (eq 'let (first one)))
    (expect (and (symbolp variable) (null (symbol-package variable))))
    (expect (eq variable (third one)) "the body returns the bound gensym")
    (expect (not (eq variable (first (first (second two))))) "each call makes a new gensym")
    (expect-equal 123 (%binding-macro 123))))

(deftest definers-in-the-lol-syntax
    (:suite known-answers
     :claim "DEFMACRO! works the same in the Let Over Lambda syntax, whose backquote is fare-quasiquote's")
  (lol-eval "(lol:defmacro! lol-test-cube (o!x) \"Cube X.\" `(* ,g!x ,g!x ,g!x))")
  (let ((*evaluations* 0))
    (expect-equal 8 (lol-eval "(lol-test-cube (counted 2))"))
    (expect-equal 1 *evaluations*))
  (expect-equal "Cube X." (documentation (find-symbol "LOL-TEST-CUBE" :let-over-lambda-test)
                                         'function)))

(deftest g!-symbols-only-quoted-draw-no-warning
    (:suite known-answers
     :claim "A G! symbol that a DEFMACRO/G! or DEFUN! body only quotes draws no warning (issue 18)")
  (let ((warnings '()))
    (handler-bind ((warning (lambda (w)
                              (push (princ-to-string w) warnings)
                              (muffle-warning w))))
      (compile nil '(lambda ()
                     (lol:defmacro/g! lol-test-quoting () ''(g!quoted 1))))
      (compile nil '(lambda ()
                     (lol:defun! lol-test-quoting-function () '(g!quoted 1)))))
    (expect-equal '() warnings)))

;;; The reader macros

(deftest sharp-quote-known-answers
    (:suite known-answers
     :claim "#\"...\"# reads a string with no escapes, keeps a # that opens nothing, and nests (the 1.1.0 Prove test)")
  (expect-equal "Contains \" and \\." (lol-read "#\"Contains \" and \\.\"#"))
  (expect-equal "a #\"b\"# c" (lol-read "#\"a #\"b\"# c\"#"))
  (expect-equal "" (lol-read "#\"\"#"))
  (expect-equal "a#b ## c" (lol-read "#\"a#b ## c\"#")))

(deftest heredoc-known-answers
    (:suite known-answers
     :claim "#> reads up to its terminator, with LF or CR LF line endings (the 1.1.0 Prove test)")
  (let ((body (lines "I can put anything here: \", , \"# and ># are"
                     "no problem. The only thing that will terminate"
                     "the reading of this string is...")))
    (expect-equal body (lol-read (concatenate 'string "#>END" (string +linefeed+) body "END")))
    (expect-equal (crlf body)
                  (lol-read (crlf (concatenate 'string "#>END" (string +linefeed+) body "END")))
                  :description "CR LF: the text keeps its returns, the terminator ends it")))

(deftest regex-reader-known-answers
    (:suite known-answers
     :claim "#~m reads a matching function and #~s a replacing one (the 1.1.0 Prove tests)")
  (let ((form (lol-read "#~m|\\w+tp://|")))
    (expect (eq 'lambda (first form)))
    (expect-equal "\\w+tp://" (second (third form)))
    (expect (string= "SCAN-TO-STRINGS" (symbol-name (first (third form))))))
  (expect-values '("abc" #()) (funcall (lol-eval "#~m/abc/") "123abc") :test #'equalp)
  (expect-values '("abbc" #("bb")) (funcall (lol-eval "#~m/a(b+)c/") "xabbc") :test #'equalp)
  (expect-equal "aBC" (funcall (lol-eval "#~m/abc/i") "xaBC"))
  (expect-equal nil (funcall (lol-eval "#~m/abc/") "xaBC"))
  (expect-equal "Testing def testing def" (funcall (lol-eval "#~s/abc/def/") "Testing abc testing abc"))
  (expect-equal "x-y" (funcall (lol-eval "#~s_\\s+_-_") "x   y")))

(deftest sharp-backquote-known-answers
    (:suite known-answers
     :claim "#` reads a lambda of A1 to AN returning its template (the 1.1.0 Prove tests)")
  (let ((one (lol-read "#`((,a1))"))
        (three (lol-read "#3`(((,@a2)) ,a3 (,a1 ,a1))")))
    (expect (eq 'lambda (first one)))
    (expect-equal '("A1") (mapcar #'symbol-name (second one)))
    (expect-equal '("A1" "A2" "A3") (mapcar #'symbol-name (second three)))
    (expect-equal '((x)) (funcall (eval one) 'x))
    (expect-equal '(((a b c)) hello (g g)) (funcall (eval three) 'g '(a b c) 'hello))))

(deftest sharp-f-known-answers
    (:suite known-answers
     :claim "#Nf reads a declaration of speed N and safety 3-N, N being 3 by default (the 1.1.0 Prove tests)")
  (expect-equal '(declare (optimize (speed 3) (safety 0))) (lol-read "#f"))
  (expect-equal '(declare (optimize (speed 0) (safety 3))) (lol-read "#0f"))
  (expect-equal '((declare (optimize (speed 1) (safety 2)))
                  (declare (optimize (speed 2) (safety 1))))
                (lol-read "(#1f #2f)")))

(deftest segment-reader-known-answers
    (:suite known-answers
     :claim "SEGMENT-READER reads N strings each ended by the character given")
  (expect-equal '("ab" "cd") (with-input-from-string (s "ab/cd/rest") (lol:segment-reader s #\/ 2)))
  (expect-equal '("") (with-input-from-string (s "|") (lol:segment-reader s #\| 1)))
  (expect-equal '() (with-input-from-string (s "ab/") (lol:segment-reader s #\/ 0))))

(deftest ppcre-lambda-forms-known-answers
    (:suite known-answers
     :claim "The match and substitution forms call CL-PPCRE on their argument, adding modifiers to the pattern")
  (let ((match (lol:match-mode-ppcre-lambda-form '("a+") ""))
        (match-i (lol:match-mode-ppcre-lambda-form '("a+") "i"))
        (subst (lol:subst-mode-ppcre-lambda-form '("a" "b"))))
    (expect-equal "a+" (second (third match)))
    (expect-equal "(?i)a+" (second (third match-i)))
    (expect-equal "aa" (funcall (eval match) "baab"))
    (expect-equal "AA" (funcall (eval match-i) "bAAb"))
    (expect-equal "bbnbnb" (funcall (eval subst) "banana"))))

;;; Closures and control

(deftest dlambda-known-answers
    (:suite known-answers
     :claim "DLAMBDA calls the clause of its first argument's key, or the T clause with every argument")
  (let ((f (lol:dlambda (:inc (n) (+ n 1))
                        (:dec (n) (- n 1))
                        (t (&rest r) (list* :other r)))))
    (expect-equal 2 (funcall f :inc 1))
    (expect-equal 0 (funcall f :dec 1))
    (expect-equal '(:other :zap 3) (funcall f :zap 3))))

(deftest anaphors-known-answers
    (:suite known-answers
     :claim "ALAMBDA's SELF calls the function itself; AIF binds IT to the test's value")
  (expect-equal 3628800 (funcall (lol:alambda (n) (if (< n 2) 1 (* n (lol:self (1- n))))) 10))
  (expect-equal '(3) (lol:aif (find 3 '(1 3)) (list lol:it) :no))
  (expect-equal '(:no nil) (lol:aif (find 4 '(1 3)) (list lol:it) (list :no lol:it))))

(deftest nlet-tail-known-answers
    (:suite known-answers
     :claim "NLET-TAIL loops a million times without using stack")
  (expect-equal 500000500000
                (lol:nlet-tail lp ((i 0) (s 0))
                  (if (> i 1000000) s (lp (1+ i) (+ s i))))))

(deftest alet-known-answers
    (:suite known-answers
     :claim "ALET% returns THIS after running the other forms; ALET returns a function that calls THIS, which the body can replace")
  (expect-equal 5 (funcall (lol:alet% ((n 0)) (setq n 5) (lambda () n))))
  (let ((f (lol:alet ((acc 0)) (lambda (n) (incf acc n)))))
    (funcall f 3)
    (expect-equal 7 (funcall f 4)))
  (let ((g (lol:alet ((count 0))
             (lambda (n)
               (incf count)
               (when (= count 2) (setq lol:this (lambda (m) (- m))))
               n))))
    (expect-equal '(1 2 -3) (list (funcall g 1) (funcall g 2) (funcall g 3)))))

(deftest pandoric-known-answers
    (:suite known-answers
     :claim "Pandoric closures expose their variables to GET-PANDORIC, its SETF, WITH-PANDORIC, the hot-patching macros and PANDORIC-EVAL")
  (let ((box (lol:pandoriclet ((acc 0)) (lambda (n) (incf acc n)))))
    (funcall box 3)
    (expect-equal 7 (funcall box 4))
    (expect-equal 7 (lol:get-pandoric box 'acc))
    (expect-equal 100 (setf (lol:get-pandoric box 'acc) 100))
    (expect-equal 101 (funcall box 1))
    (lol:with-pandoric (acc) box (setf acc 5))
    (expect-equal 5 (lol:get-pandoric box 'acc))
    (lol:pandoric-hotpatch box (lambda (n) (* n 10)))
    (expect-equal 20 (funcall box 2))
    (lol:pandoric-recode (acc) box (lambda (n) (decf acc n)))
    (expect-equal 4 (funcall box 1)))
  (let ((count 0))
    (let ((p (lol:plambda (n) (count) (incf count n))))
      (funcall p 2)
      (expect-equal 2 (lol:get-pandoric p 'count))
      (setf (lol:get-pandoric p 'count) 10)
      (expect-equal 13 (funcall p 3))))
  (let ((x 2))
    (expect-equal 20 (lol:pandoric-eval (x) '(* x 10)))
    (lol:pandoric-eval (x) '(setf x 7))
    (expect-equal 7 x)))

(deftest pandoric-forms-known-answers
    (:suite known-answers
     :claim "PANDORICLET-GET and PANDORICLET-SET build CASE forms on SYM that read and set each variable")
  (expect-equal 2 (eval `(let ((lol::sym 'b) (a 1) (b 2))
                           (declare (ignorable a))
                           ,(lol:pandoriclet-get '((a 1) (b))))))
  (expect-equal '(1 9) (eval `(let ((lol::sym 'b) (lol::val 9) (a 1) (b 2))
                                ,(lol:pandoriclet-set '((a 1) (b)))
                                (list a b)))))

(deftest progn-variants-known-answers
    (:suite known-answers
     :claim "FAST-PROGN and SAFE-PROGN wrap their body in LOCALLY with the speed and safety declarations")
  (expect-equal '(locally (declare (optimize (speed 3) (safety 0))) 1 2)
                (macroexpand-1 '(lol:fast-progn 1 2)))
  (expect-equal '(locally (declare (optimize (speed 0) (safety 3))) 1 2)
                (macroexpand-1 '(lol:safe-progn 1 2)))
  (expect-equal 3 (lol:fast-progn 1 (+ 1 2)))
  (expect-equal 3 (lol:safe-progn 1 (+ 1 2))))

(deftest fformat-agrees-with-format
    (:suite known-answers
     :claim "FFORMAT, called and compiled, returns what FORMAT returns for a NIL or stream destination written in the call, and a control string given at run time")
  (let ((compiled (compile nil '(lambda (x y) (lol:fformat nil "~A-~A" x y))))
        (to-stream (compile nil '(lambda (x) (with-output-to-string (s) (lol:fformat s "<~A>" x))))))
    (expect-equal "1-2" (funcall compiled 1 2))
    (expect-equal "<1>" (funcall to-stream 1))
    (expect-equal "1-2" (lol:fformat nil "~A-~A" 1 2))
    (expect-equal "1-2" (funcall #'lol:fformat nil "~A-~A" 1 2))
    (expect-equal "1-2" (funcall (compile nil '(lambda (control) (lol:fformat nil control 1 2)))
                                 "~A-~A")
                  :description "a control string known only at run time")))

(deftest fformat-compiled-destinations
    (:suite known-answers
     :claim "Compiled FFORMAT with destination T, a string with a fill pointer, or a variable that is NIL at run time, does what FORMAT does (the book's compiler macro wrote elsewhere or failed)")
  (let ((to-t (compile nil '(lambda () (lol:fformat t "hi~A" 1))))
        (funcall-to-t (compile nil '(lambda () (funcall #'lol:fformat t "hi~A" 1)))))
    (expect-equal "hi1" (with-output-to-string (*standard-output*) (funcall to-t))
                  :description "compiled before the output is captured, as ECL's COMPILE writes notes")
    (expect-equal "hi1" (with-output-to-string (*standard-output*) (funcall funcall-to-t))))
  (expect-equal "hi1" (funcall (compile nil '(lambda (s) (lol:fformat s "hi~A" 1))) nil))
  (let ((buffer (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
    (expect-equal nil (funcall (compile nil '(lambda (b) (lol:fformat b "hi~A" 1))) buffer))
    (expect-equal "hi1" (coerce buffer 'simple-string)))
  (expect-equal "hi1" (funcall (compile nil '(lambda () (lol:fformat nil (quote "hi~A") 1))))
                :description "a quoted control string, which the book's compiler macro passed to FORMATTER"))

(deftest fformat-compiles-literal-control-strings
    (:suite known-answers
     :claim "FFORMAT's compiler macro turns a literal control string into a FORMATTER function and leaves any other call as it is")
  (let ((expander (compiler-macro-function 'lol:fformat)))
    (expect expander "FFORMAT has a compiler macro")
    (let ((expansion (funcall expander '(lol:fformat nil "~A" x) nil)))
      (expect-equal 'format (first expansion))
      (expect-equal '(formatter "~A") (third expansion)))
    (dolist (form '((lol:fformat nil control x) (lol:fformat nil) (lol:fformat)))
      (expect (eq form (funcall expander form nil)) (format nil "~S is left as it is" form)))))


;;; Tlists and sorting

(deftest tlist-known-answers
    (:suite known-answers
     :claim "A tlist adds at both ends, removes on the left, and finds its end again after TLIST-UPDATE")
  (let ((tl (lol:make-tlist)))
    (expect (lol:tlist-empty-p tl))
    (expect-equal nil (lol:tlist-left tl))
    (expect-equal nil (lol:tlist-right tl))
    (lol:tlist-add-right tl 1)
    (lol:tlist-add-right tl 2)
    (lol:tlist-add-left tl 0)
    (expect-equal '(0 2) (list (lol:tlist-left tl) (lol:tlist-right tl)))
    (expect-equal '(0 1 2) (list (lol:tlist-rem-left tl) (lol:tlist-rem-left tl)
                                 (lol:tlist-rem-left tl)))
    (expect (lol:tlist-empty-p tl))
    (lol:tlist-add-left tl :only)
    (expect-equal '(:only :only) (list (lol:tlist-left tl) (lol:tlist-right tl)))
    (setf (car tl) (list 1 2 3))
    (lol:tlist-update tl)
    (expect-equal 3 (lol:tlist-right tl))))

(deftest batcher-known-answers
    (:suite known-answers
     :claim "BUILD-BATCHER-SN gives Batcher's merge-exchange networks: (0 1) for two, the three-sorter (0 2) (0 1) (1 2), and five comparators for four")
  (expect-equal '() (lol:build-batcher-sn 1))
  (expect-equal '((0 1)) (lol:build-batcher-sn 2))
  (expect-equal '((0 2) (0 1) (1 2)) (lol:build-batcher-sn 3))
  (expect-equal '((0 2) (1 3) (0 1) (2 3) (1 2)) (lol:build-batcher-sn 4)))

(deftest sortf-known-answers
    (:suite known-answers
     :claim "SORTF sorts its places in place under the comparator")
  (let ((a 3) (b 1) (c 2))
    (lol:sortf < a b c)
    (expect-equal '(1 2 3) (list a b c)))
  (let ((v (vector 5 4 3 2 1)))
    (lol:sortf > (aref v 0) (aref v 1) (aref v 2) (aref v 3) (aref v 4))
    (expect-equal #(5 4 3 2 1) v :test #'equalp))
  (expect-equal nil (lol:sortf <)))

;;; IF-MATCH and WHEN-MATCH

(defun %match-abc (string)
  (cl-ppcre:scan-to-strings "a(b)c" string))

(defun %match-def (string)
  (cl-ppcre:scan-to-strings "(d)(e)f" string))

(deftest pruner-known-answers
    (:suite known-answers
     :claim "PRUNE-IF-MATCH-BODIES-FROM-SUB-LEXICAL-SCOPE removes the THEN part of each IF-MATCH and the body of each WHEN-MATCH, and keeps and prunes their match, string and ELSE parts (issue 3)")
  (flet ((prune (tree) (lol:prune-if-match-bodies-from-sub-lexical-scope tree)))
    (expect-equal '(a $1 (lol:if-match (m $2) $4) (lol:when-match (m2 $5)))
                  (prune '(a $1 (lol:if-match (m $2) $3 $4) (lol:when-match (m2 $5) $6 $7))))
    (expect-equal '(lol:if-match (m s) (lol:if-match (n $1) $3))
                  (prune '(lol:if-match (m s) $9 (lol:if-match (n $1) $2 $3)))
                  :description "an IF-MATCH in an ELSE part is pruned too")
    (expect-equal '(lol:if-match (m (lol:when-match (n s))) x)
                  (prune '(lol:if-match (m (lol:when-match (n s) $1)) $2 x))
                  :description "a WHEN-MATCH in a match form is pruned too")
    (expect-equal 'x (prune 'x))
    (expect-equal '(lol:if-match) (prune '(lol:if-match))
                  :description "a short IF-MATCH form is walked as a list")
    (expect-equal '(lol:if-match (m s) . $1) (prune '(lol:if-match (m s) . $1)))
    (expect-equal '(lol:when-match . $1) (prune '(lol:when-match . $1)))))

(deftest if-match-known-answers
    (:suite known-answers
     :claim "IF-MATCH binds $N to capture N in THEN, runs ELSE on no match, nests, and signals an error for a capture the match lacks (the 1.1.0 Prove tests)")
  (expect-equal "b" (lol:if-match (%match-abc "abc") $1))
  (expect-equal :else (lol:if-match (%match-abc "def") $1 :else))
  (expect-equal '("d" "e") (lol:if-match (%match-abc "abc")
                               (lol:if-match (%match-def "def") (list $1 $2) :no-second-match)
                               $1))
  (expect-equal :no-second-match (lol:if-match (%match-abc "abc")
                                     (lol:if-match (%match-def "d ef") (list $1 $2) :no-second-match)
                                     $1))
  (expect-signals error (lol:if-match (%match-abc "abc") $2))
  (expect-signals error (lol:if-match (%match-abc "ab c")
                            (lol:if-match (%match-def "d ef") (list $1 $2) :no-second-match)
                            $1))
  (expect-equal "b" (lol-eval "(lol:if-match (#~m_a(b)c_ \"abc\") $1)")))

(deftest when-match-known-answers
    (:suite known-answers
     :claim "WHEN-MATCH runs its forms with the captures bound when the match succeeds, and returns NIL otherwise")
  (expect-equal '("d") (lol:when-match (%match-def "xdef") (list $1)))
  (expect-equal nil (lol:when-match (%match-def "xyz") (list $1)))
  (expect-equal "e" (lol:when-match (%match-def "def") :first $2)))

;; EOF
