;;;; .github/ci/run-tests.lisp

;;;; Copyright (c) 2026, the LET-OVER-LAMBDA Authors.
;;;; Released under the BSD License (BSD Simplified).  See LICENSE.

;;;; Load LET-OVER-LAMBDA and its tests from this checkout through Quicklisp
;;;; and run them.  Print LET-OVER-LAMBDA-TESTS-PASSED and exit with 0 only
;;;; when they pass, and exit with 1 otherwise.  The workflow looks for the
;;;; line as well as the exit code, because on ECL an internal error can end
;;;; the run with exit code 0.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(format t "~&IMPLEMENTATION: ~A ~A~%"
        (lisp-implementation-type) (lisp-implementation-version))

(push (uiop:getcwd) asdf:*central-registry*)

(handler-case
    (progn
      (ql:quickload "let-over-lambda-test")
      (format t "~&CL-FALSIFY-VERSION: ~A~%"
              (asdf:component-version (asdf:find-system "cl-falsify")))
      (asdf:test-system "let-over-lambda")
      (format t "~&LET-OVER-LAMBDA-TESTS-PASSED~%")
      (finish-output)
      (uiop:quit 0))
  (serious-condition (condition)
    (format *error-output* "~&Test run failed: ~S: ~A~%" (type-of condition) condition)
    (finish-output *error-output*)
    (uiop:quit 1)))
