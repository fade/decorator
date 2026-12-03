(asdf:defsystem #:decorator
  :description "Download wallpapers from the Wallhaven API."
  :author "Brian O'Reilly <fade@deepsky.com>"
  :license "Lisp Lesser General Public License."
  :version "0.1.0"
  :serial t
  :depends-on (#:dexador #:quri #:yason #:ironclad #:simple-date-time
               #:net.didierverna.clon #:sqlite)
  :components ((:file "app-utils") (:file "decorator") (:file "index") (:file "interface"))
  :in-order-to ((asdf:test-op (asdf:test-op "decorator/tests"))))

(asdf:defsystem #:decorator/tests
  :depends-on (#:decorator #:zebra)
  :components ((:file "test/tests"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :decorator.tests :run-tests)))
