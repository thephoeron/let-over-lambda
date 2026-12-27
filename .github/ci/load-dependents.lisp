;;;; .github/ci/load-dependents.lisp

;;;; Copyright (c) 2026, the LET-OVER-LAMBDA Authors.
;;;; Released under the BSD License (BSD Simplified).  See LICENSE.

;;;; Load each system in the Quicklisp dist that depends on LET-OVER-LAMBDA
;;;; against this checkout, and exit with 1 if any fails to load.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(push (uiop:getcwd) asdf:*central-registry*)

(defparameter *dependents* '("flute" "http2" "illusion" "perlre")
  "The systems of the Quicklisp dist that depend on LET-OVER-LAMBDA.")

(let ((failed '()))
  (dolist (system *dependents*)
    (handler-case
        (progn (ql:quickload system :silent t)
               (format t "~&loaded ~A~%" system))
      (serious-condition (condition)
        (push system failed)
        (format t "~&FAILED ~A: ~S: ~A~%" system (type-of condition) condition))))
  (format t "~&let-over-lambda loaded from ~A~%"
          (asdf:system-source-directory "let-over-lambda"))
  (finish-output)
  (uiop:quit (if failed 1 0)))
