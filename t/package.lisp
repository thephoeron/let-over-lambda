;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-USER; Base: 10 -*-
;;;; file: t/package.lisp

;;;; Copyright (c) 2015--2026, the LET-OVER-LAMBDA Authors.
;;;; Released under the BSD License (BSD Simplified).  See LICENSE.

(in-package :cl-user)

;;; The test package does not use LET-OVER-LAMBDA, so that every library
;;; symbol in the tests is written with its package: LOL:NAME for the
;;; public API, LOL::NAME for the internals the tests look at.

(defpackage #:let-over-lambda-test
  (:use #:cl #:cl-falsify)
  (:export #:all))

;; EOF
