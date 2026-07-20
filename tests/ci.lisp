(defun do-all()
  (handler-case
      (asdf:load-system :cl-libtiff/tests)
    (asdf:compile-file-error ()
      (uiop:quit 1)))
  (uiop:quit
   (if (uiop:call-function "cl-libtiff/tests:run-tests")
       0 1)))

(do-all)
