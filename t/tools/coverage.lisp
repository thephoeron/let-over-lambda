;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: CL-USER; Base: 10 -*-
;;;; file: t/tools/coverage.lisp

;;;; Copyright (c) 2026, the LET-OVER-LAMBDA Authors.
;;;; Released under the BSD License (BSD Simplified).  See LICENSE.

;;;; Branch coverage of LET-OVER-LAMBDA under its cl-falsify suite, on SBCL
;;;; with sb-cover.  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load t/tools/coverage.lisp
;;;; writes an HTML report to ./coverage/ and prints the totals.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(require :sb-cover)
(push (uiop:getcwd) asdf:*central-registry*)
;; The dependencies are loaded first, so that only the library is compiled
;; with coverage instrumentation.
(ql:quickload '("cl-falsify" "alexandria" "cl-ppcre" "named-readtables"
                "fare-quasiquote-extras")
              :silent t)
(declaim (optimize sb-cover:store-coverage-data))
(asdf:load-system "let-over-lambda" :force '("let-over-lambda"))
(declaim (optimize (sb-cover:store-coverage-data 0)))
;; The tests are compiled afresh, so that the macro expanders they call are
;; counted as well as the code that runs, and they call the functions the
;; library declaims inline out of line, so that the instrumented copies run.
(declaim (notinline lol:get-pandoric lol:make-tlist lol:tlist-left lol:tlist-right
                    lol:tlist-empty-p lol:tlist-add-left lol:tlist-add-right
                    lol:tlist-rem-left lol:tlist-update))
(ql:quickload '("cl-ppcre" "named-readtables" "uiop") :silent t)
(asdf:load-system "let-over-lambda-test" :force '("let-over-lambda-test"))
(cl-falsify:run 'let-over-lambda-test:all)
(sb-cover:report (merge-pathnames "coverage/" (uiop:getcwd)))
(uiop:quit 0)

;; EOF
