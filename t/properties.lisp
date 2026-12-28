;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: LET-OVER-LAMBDA-TEST; Base: 10 -*-
;;;; file: t/properties.lisp

;;;; Copyright (c) 2015--2026, the LET-OVER-LAMBDA Authors.
;;;; Released under the BSD License (BSD Simplified).  See LICENSE.

(in-package #:let-over-lambda-test)

;;; Lists and symbols

(deftest choose-follows-pascals-rule
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "CHOOSE is symmetric, follows Pascal's rule, and agrees with FACT: C(n,r) = C(n,n-r) = C(n-1,r-1) + C(n-1,r) = n!/(r!(n-r)!)")
  (with-factors ((n (integers 1 60))
                 (k (integers 0 60)))
    (let ((r (mod k (1+ n))))
      (observe :edge (or (= r 0) (= r n)))
      (expect-equal (lol:choose n r) (lol:choose n (- n r)))
      (expect-equal (/ (lol:fact n) (* (lol:fact r) (lol:fact (- n r))))
                    (lol:choose n r))
      (when (< 0 r n)
        (expect-equal (lol:choose n r)
                      (+ (lol:choose (1- n) (1- r)) (lol:choose (1- n) r)))))))

(deftest fact-is-a-product
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "FACT of N is N times FACT of N-1, and agrees with a loop")
  (with-factors ((n (integers 1 200)))
    (expect-equal (* n (lol:fact (1- n))) (lol:fact n))
    (expect-equal (loop with p = 1 for i from 2 to n do (setf p (* p i)) finally (return p))
                  (lol:fact n))))

(deftest group-partitions-its-list
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "GROUP's sublists append to the list, every one but the last has N elements, and the last has 1 to N")
  (with-factors ((list (list-of (integers 0 9) :max-length 20))
                 (n (integers 1 6)))
    (let ((groups (lol:group list n)))
      (observe :groups (length groups))
      (expect-equal list (apply #'append groups))
      (expect (every (lambda (g) (= n (length g))) (butlast groups)))
      (expect (or (null groups) (<= 1 (length (car (last groups))) n))))))

(deftest flatten-agrees-with-the-oracle
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "FLATTEN returns the non-NIL atoms of any cons tree, left to right")
  (with-factors ((tree (trees 5)))
    (expect-equal (flatten-oracle tree) (lol:flatten tree))))

(deftest flatten-finds-backquoted-symbols
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "Whatever this Lisp's backquote reads into, FLATTEN finds each symbol written after a comma, at any depth")
  (with-factors ((depth (integers 0 3))
                 (splice (booleans)))
    (let* ((open (make-string depth :initial-element #\())
           (close (make-string depth :initial-element #\)))
           (text (format nil "`(a ~A,~:[~;@~]g!inner~A)" open splice close))
           (form (standard-read text)))
      (observe :text text)
      (expect (member (find-symbol "G!INNER" :let-over-lambda-test) (lol:flatten form))))))

(deftest mkstr-and-symb-agree-with-princ
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "MKSTR is the concatenation of PRINC-TO-STRING of its arguments, and SYMB interns a symbol of that name in the current package")
  (with-factors ((args (list-of (one-of '(1 -2 a :k "s" #\c 3/4 nil)) :max-length 5)))
    (let ((expected (apply #'concatenate 'string (mapcar #'princ-to-string args)))
          (*package* (find-package :let-over-lambda-test)))
      (expect-equal expected (apply #'lol:mkstr args))
      (let ((symbol (apply #'lol:symb args)))
        (expect-equal expected (symbol-name symbol))
        (expect (eq symbol (find-symbol expected)) "the symbol is the one the current package has")))))

(deftest prefix-predicates-follow-their-names
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "G!-SYMBOL-P, O!-SYMBOL-P and DOLLAR-SYMBOL-P are true exactly for names with their prefix followed by more (digits only, for $)")
  (with-factors ((name (symbol-names)))
    (let ((symbol (make-symbol name))
          (longer (> (length name) 2)))
      (expect-equal (and longer (string= "G!" name :end2 2)) (lol:g!-symbol-p symbol))
      (expect-equal (and longer (string= "O!" name :end2 2)) (lol:o!-symbol-p symbol))
      (expect-equal (and (> (length name) 1)
                         (char= #\$ (char name 0))
                         (every #'digit-char-p (subseq name 1))
                         (parse-integer name :start 1))
                    (lol:dollar-symbol-p symbol)))))

;;; The definers

(deftest defmacro!-evaluates-each-argument-once
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A DEFMACRO! macro evaluates its O! argument once whatever the value, and squares it")
  (with-factors ((n (integers -1000 1000)))
    (let ((*evaluations* 0))
      (expect-equal (* n n) (%square (counted n)))
      (expect-equal 1 *evaluations*))))

;;; The reader macros

(deftest sharp-quote-reads-any-text-back
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "#\"TEXT\"# reads TEXT back for any text without #, and a nested #\"INNER\"# stays in the text")
  (with-factors ((text (string-of :alphabet "ab\"\\ |" :max-length 12))
                 (inner (string-of :alphabet "xy\"\\" :max-length 6)))
    (expect-equal text (lol-read (format nil "#\"~A\"#" text)))
    (let ((nested (format nil "~A#\"~A\"#~A" (string-right-trim "\"" text) inner text)))
      (expect-equal nested (lol-read (format nil "#\"~A\"#" nested))))))

(deftest heredoc-reads-any-body-back
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "#> reads back any body without its terminator, with LF line endings, and the same body with CR LF ones")
  (with-factors ((body-lines (list-of (string-of :alphabet "ab \"#>," :max-length 8) :max-length 4))
                 (terminator (one-of '("END" "X" "EOT"))))
    (let* ((body (apply #'lines body-lines))
           (text (concatenate 'string "#>" terminator (string +linefeed+) body terminator)))
      (expect-equal body (lol-read text))
      (expect-equal (crlf body) (lol-read (crlf text)))
      (expect-equal body (without-returns (lol-read (crlf text)))))))

(deftest regex-readers-agree-with-cl-ppcre
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "#~m returns what CL-PPCRE:SCAN-TO-STRINGS returns, and #~s what CL-PPCRE:REGEX-REPLACE-ALL returns, for drawn patterns and strings")
  (with-factors ((pattern (one-of '("a+" "(a)(b?)" "b|c" "^a" "c$" "[ab]{2}" "(a+)b")))
                 (replacement (string-of :alphabet "xy" :max-length 2))
                 (string (string-of :alphabet "abc" :max-length 10)))
    (expect-values (multiple-value-list (cl-ppcre:scan-to-strings pattern string))
                   (funcall (lol-eval (format nil "#~~m/~A/" pattern)) string)
                   :test #'equalp)
    (expect-equal (cl-ppcre:regex-replace-all pattern string replacement)
                  (funcall (lol-eval (format nil "#~~s/~A/~A/" pattern replacement)) string))))

(deftest sharp-backquote-takes-n-arguments
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "#N` reads a lambda of N parameters A1 to AN whose template returns them in order")
  (with-factors ((n (integers 1 6)))
    (let* ((template (format nil "#~D`(~{,a~D~^ ~})" n (loop for i from 1 to n collect i)))
           (form (lol-read template))
           (args (loop for i below n collect (* i i))))
      (expect-equal n (length (second form)))
      (expect-equal args (apply (eval form) args)))))

(deftest sharp-f-sums-to-three
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "#Nf declares speed N and safety 3-N for each N from 0 to 3")
  (with-factors ((n (integers 0 3)))
    (expect-equal `(declare (optimize (speed ,n) (safety ,(- 3 n))))
                  (lol-read (format nil "#~Df" n)))))

;;; Closures and control

(deftest dlambda-dispatches-on-its-key
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "DLAMBDA runs the clause of the key given, passing the other arguments, and the T clause for any other key")
  (with-factors ((key (one-of '(:a :b :c :d)))
                 (x (integers -50 50)))
    (let ((f (lol:dlambda (:a (n) (list :a n))
                          (:b (n) (list :b (* 2 n)))
                          (t (&rest all) (list :default all)))))
      (expect-equal (case key
                      (:a (list :a x))
                      (:b (list :b (* 2 x)))
                      (t (list :default (list key x))))
                    (funcall f key x)))))

(deftest nlet-tail-sums
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "An NLET-TAIL loop that adds 0 to N returns N(N+1)/2")
  (with-factors ((n (integers 0 100000)))
    (expect-equal (/ (* n (1+ n)) 2)
                  (lol:nlet-tail lp ((i 0) (s 0))
                    (if (> i n) s (lp (1+ i) (+ s i)))))))

(deftest alambda-recurses
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "An ALAMBDA factorial agrees with a loop")
  (with-factors ((n (integers 0 30)))
    (expect-equal (loop with p = 1 for i from 2 to n do (setf p (* p i)) finally (return p))
                  (funcall (lol:alambda (k) (if (< k 2) 1 (* k (lol:self (1- k))))) n))))

(deftest pandoric-variables-round-trip
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A value set with SETF of GET-PANDORIC is the one GET-PANDORIC and the closure see")
  (with-factors ((value (one-of '(0 1 -7 :k "s" nil (1 2))))
                 (other (integers 0 99)))
    (let ((box (lol:pandoriclet ((x 0) (y other)) (lambda () (list x y)))))
      (setf (lol:get-pandoric box 'x) value)
      (expect-equal value (lol:get-pandoric box 'x))
      (expect-equal (list value other) (funcall box)))))

;;; Tlists and sorting

(deftest tlist-behaves-as-a-deque
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "After any sequence of additions at both ends and removals on the left, a tlist's ends and removed elements agree with a list")
  (with-factors ((ops (list-of (one-of '(:left :right :remove)) :max-length 25)))
    (let ((tl (lol:make-tlist)) (model '()) (counter 0))
      (dolist (op ops)
        (ecase op
          (:left (lol:tlist-add-left tl (incf counter)) (push counter model))
          (:right (lol:tlist-add-right tl (incf counter)) (setf model (append model (list counter))))
          (:remove (when model
                     (expect-equal (pop model) (lol:tlist-rem-left tl))))))
      (expect-equal (null model) (lol:tlist-empty-p tl))
      (expect-equal (first model) (lol:tlist-left tl))
      (expect-equal (car (last model)) (lol:tlist-right tl))
      (expect-equal model (car tl)))))

(deftest batcher-networks-sort
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "BUILD-BATCHER-SN's network for N sorts every vector of zeros and ones, so by the 0-1 principle every vector, and each comparator is (I J) with I below J below N")
  (with-factors ((n (integers 1 12)))
    (let ((network (lol:build-batcher-sn n)))
      (observe :comparators (length network))
      (expect (every (lambda (c) (and (<= 0 (first c)) (< (first c) (second c) n))) network))
      (expect (every (lambda (v) (sorted-under-p (coerce (applies-network network v) 'list) #'<))
                     (zero-one-vectors n))))))

(deftest sortf-sorts-any-list
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "SORTF on one to nine places leaves them sorted, holding the same values")
  (with-factors ((list (list-of (integers -20 20) :min-length 1 :max-length 9))
                 (predicate (one-of (list #'< #'>))))
    (let ((sorted (sortf-sort list predicate)))
      (expect (sorted-under-p sorted predicate))
      (expect-equal (sort (copy-list list) #'<) (sort (copy-list sorted) #'<)))))

;;; IF-MATCH

(deftest pruner-leaves-other-trees-alone
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "PRUNE-IF-MATCH-BODIES-FROM-SUB-LEXICAL-SCOPE returns a tree with no IF-MATCH or WHEN-MATCH unchanged, and never adds an atom")
  (with-factors ((tree (trees 5))
                 (then (trees 3)))
    (expect-equal tree (lol:prune-if-match-bodies-from-sub-lexical-scope tree))
    (let* ((wrapped (list 'lol:if-match (list 'm tree) then tree))
           (atoms (lol:flatten (lol:prune-if-match-bodies-from-sub-lexical-scope wrapped))))
      (expect (subsetp atoms (lol:flatten wrapped)))
      (expect-equal (append '(lol:if-match m) (lol:flatten tree) (lol:flatten tree)) atoms))))

(deftest if-match-binds-the-captures
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "IF-MATCH's $1 and $2 are the registers CL-PPCRE:SCAN-TO-STRINGS gives, and ELSE runs when it does not match")
  (with-factors ((string (string-of :alphabet "abx" :max-length 10)))
    (multiple-value-bind (match registers) (cl-ppcre:scan-to-strings "(a+)(b*)" string)
      (expect-equal (if match (list (aref registers 0) (aref registers 1)) :no-match)
                    (lol:if-match ((lambda (s) (cl-ppcre:scan-to-strings "(a+)(b*)" s)) string)
                                  (list $1 $2)
                                  :no-match)))))

;; EOF
