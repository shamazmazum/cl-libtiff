(defsystem :cl-libtiff
  :name :cl-libtiff
  :version "0.1.1"
  :author "Vasily Postnicov <shamaz.mazum@gmail.com>"
  :description "A wrapper around libtiff"
  :license "2-clause BSD"
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "types")
               (:file "libtiff"))
  :depends-on (:cffi :serapeum)
  :in-order-to ((test-op (load-op "cl-libtiff/tests")))
  :perform (test-op (op system)
                    (declare (ignore op system))
                    (uiop:symbol-call :cl-libtiff/tests '#:run-tests)))

(defsystem :cl-libtiff/tests
  :name :cl-libtiff/tests
  :author "Vasily Postnicov <shamaz.mazum@gmail.com>"
  :license "2-clause BSD"
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "tests"))
  :depends-on (:cl-libtiff :fiveam :cl-value-noise))

(defsystem :cl-libtiff/docs
  :name :cl-libtiff/docs
  :author "Vasily Postnicov <shamaz.mazum@gmail.com>"
  :license "2-clause BSD"
  :depends-on (:cl-libtiff :codex))
