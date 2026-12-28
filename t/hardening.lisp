;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: LET-OVER-LAMBDA-TEST; Base: 10 -*-
;;;; file: t/hardening.lisp

;;;; Copyright (c) 2015--2026, the LET-OVER-LAMBDA Authors.
;;;; Released under the BSD License (BSD Simplified).  See LICENSE.

(in-package #:let-over-lambda-test)

(deftest bad-arguments-signal-errors
    (:suite hardening
     :claim "GROUP of size 0, removing from an empty tlist, a bad LET binding and a Batcher network for 0 signal errors")
  (expect-signals error (lol:group '(1 2) 0))
  (expect-signals error (lol:tlist-rem-left (lol:make-tlist)))
  (expect-signals error (lol:let-binding-transform '(a 1)))
  (expect-signals error (lol:build-batcher-sn 0)))

(deftest fact-and-choose-refuse-bad-arguments
    (:suite hardening
     :claim "FACT and CHOOSE signal a TYPE-ERROR for an argument that is not a non-negative integer, and CHOOSE for R greater than N, where the book's versions never return")
  (expect-signals type-error (lol:fact -1))
  (expect-signals type-error (lol:fact 3/2))
  (expect-signals type-error (lol:fact 2.0))
  (expect-signals type-error (lol:fact 'x))
  (expect-signals type-error (lol:choose 3 4))
  (expect-signals type-error (lol:choose -1 0))
  (expect-signals type-error (lol:choose 4 -1))
  (expect-signals type-error (lol:choose 4.0 2)))

(deftest bad-syntax-signals-errors
    (:suite hardening
     :claim "#4f, an unknown #~ mode and text that ends inside #\"...\"# or a here-document signal errors; the last two END-OF-FILE")
  (expect-signals error (lol-read "#4f"))
  (expect-signals error (lol-read "#~x/a/ "))
  (expect-signals end-of-file (lol-read "#\"no end"))
  (expect-signals end-of-file (lol-read (lines "#>END" "no terminator"))))

(deftest regex-reader-at-the-end-of-the-text
    (:suite hardening
     :claim "#~m and #~s read the same at the very end of the text as before a space")
  (expect-equal "aa" (funcall (lol-eval "#~m/a+/") "baa"))
  (expect-equal "AA" (funcall (lol-eval "#~m/a+/i") "bAA"))
  (expect-equal "b" (funcall (lol-eval "#~s/a/b/") "a"))
  (expect-equal "aa" (funcall (lol-eval "#~m/a+/ ") "baa")))

(deftest pandoric-misuse-signals-errors
    (:suite hardening
     :claim "Reading or setting a variable a pandoric closure lacks signals an error and leaves its variables alone")
  (let ((box (lol:pandoriclet ((x 1)) (lambda () x))))
    (expect-signals error (lol:get-pandoric box 'no-such-variable))
    (expect-signals error (setf (lol:get-pandoric box 'no-such-variable) 2))
    (expect-equal 1 (funcall box))))

(deftest predicates-accept-any-object
    (:suite hardening :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "G!-SYMBOL-P, O!-SYMBOL-P and DOLLAR-SYMBOL-P return false for objects that are not symbols, whatever they are")
  (with-factors ((object (one-of (list 1 -1.5 "G!X" "$1" #\G '(g!x) #(1) (make-hash-table) 3/4))))
    (expect (not (lol:g!-symbol-p object)))
    (expect (not (lol:o!-symbol-p object)))
    (expect (not (lol:dollar-symbol-p object)))))

(deftest dlambda-without-a-default
    (:suite hardening
     :claim "A DLAMBDA with no T clause returns NIL for a key it lacks")
  ;; Through CALL-CLOSURE, as LispWorks 8.1.2 compiles the direct call wrongly.
  (expect-equal nil (call-closure (lol:dlambda (:a () 1)) :b 2)))

(deftest pandoric-readers-hand-out-no-internals
    (:suite hardening
     :claim "Changing a list returned through GET-PANDORIC changes the closure's variable, as it shares the object: the closure hands out its own value, not a copy")
  ;; The book's design: GET-PANDORIC returns the variable's value itself.
  ;; This records it, so that a change to it is seen.
  (let* ((list (list 1 2))
         (box (lol:pandoriclet ((x list)) (lambda () x))))
    (setf (first (lol:get-pandoric box 'x)) :changed)
    (expect-equal '(:changed 2) (funcall box))))

;; EOF
