;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-USER; Base: 10 -*-
;;;; file: let-over-lambda-test.asd

;;;; Copyright (c) 2015--2026, the LET-OVER-LAMBDA Authors.
;;;; Released under the BSD License (BSD Simplified).  See LICENSE.

;;;; The cl-falsify test suite for LET-OVER-LAMBDA.  Run it with
;;;;   (asdf:test-system "let-over-lambda")
;;;; cl-falsify is in Quicklisp from its 2026-12-26 dist.

(asdf:defsystem #:let-over-lambda-test
  :serial t
  :version "1.1.1"
  :description "The cl-falsify test suite for LET-OVER-LAMBDA."
  :author "the LET-OVER-LAMBDA Authors"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <sysop@thephoeron.com>"
  :license "BSD Simplified"
  :depends-on (#:let-over-lambda
               #:cl-ppcre
               #:named-readtables
               #:uiop
               #:cl-falsify)
  :components ((:module "t"
                :serial t
                :components ((:file "package")
                             (:file "suite")
                             (:file "known-answers")
                             (:file "properties")
                             (:file "hardening"))))
  :perform (asdf:test-op (op c)
             (uiop:symbol-call :cl-falsify :test-system "LET-OVER-LAMBDA-TEST:ALL")))

;; EOF
