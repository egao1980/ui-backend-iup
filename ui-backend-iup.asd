(defsystem "ui-backend-iup"
  :version "0.0.1"
  :description "ui-protocol backend: native widgets through IUP 4 (Win32, Cocoa, GTK3)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ui-protocol" "0.3.0"))
  :serial t
  :pathname "src"
  :components ((:file "package"))
  :in-order-to ((test-op (test-op "ui-backend-iup/tests"))))

(defsystem "ui-backend-iup/tests"
  :depends-on ("ui-backend-iup" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
