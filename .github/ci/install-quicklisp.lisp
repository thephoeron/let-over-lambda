;;;; .github/ci/install-quicklisp.lisp

;;;; Install Quicklisp from quicklisp.lisp in the current directory, then
;;;; print QUICKLISP-INSTALLED and quit.  UIOP is named at run time
;;;; because it only exists once the install has loaded ASDF.

(load "quicklisp.lisp")
(funcall (intern "INSTALL" "QUICKLISP-QUICKSTART"))
(format t "~&QUICKLISP-INSTALLED~%")
(finish-output)
(funcall (intern "QUIT" "UIOP") 0)
