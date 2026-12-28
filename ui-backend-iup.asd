(defsystem "ui-backend-iup"
  :version "0.7.5"
  :description "ui-protocol backend: native widgets through IUP 4 (Win32, Cocoa, GTK3)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ui-protocol" "0.23.0")
               (:version "cl-stack-iup" "4.0.0.8")
               "cffi"
               "bordeaux-threads")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "native")
               (:file "backend")
               (:file "sizes")
               (:file "caret")
               (:file "mapping")
               (:file "vocabulary")
               (:file "rows")
               (:file "questions")
               (:file "callbacks")
               (:file "gestures")
               (:file "ops")
               (:file "loop")
               (:file "services"))
  :in-order-to ((test-op (test-op "ui-backend-iup/tests"))))

(defsystem "ui-backend-iup/layout"
  :version "0.7.4"
  :description "The constrained container of ui-layout in native widgets: load it to have it"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("ui-backend-iup"
               (:version "ui-layout" "0.4.0")
               (:version "log-protocol" "0.3.0"))
  :pathname "layout"
  :components ((:file "constrained")))

(defsystem "ui-backend-iup/tests"
  :depends-on ("ui-backend-iup"
               "ui-protocol/headless"
               "ui-protocol/gallery"
               "ui-backend-iup/layout"
               "ui-layout/gallery"
               (:version "log-protocol" "0.3.0")
               "canvas-protocol"
               (:version "cl-stack-iup" "4.0.0.8")
               "cffi"
               "bordeaux-threads"
               (:version "cl-stack-accesskit/desktop" "0.24.0.0")
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "surface-test")
               (:file "mapping-test")
               (:file "size-test")
               (:file "gallery-test")
               (:file "events-test")
               (:file "perform-test")
               (:file "loop-test")
               (:file "thread-test")
               (:file "dialogs-test")
               (:file "question-test")
               (:file "errors-test")
               (:file "secret-test")
               (:file "read-only-test")
               (:file "text-selection-test")
               (:file "vocabulary-test")
               (:file "constrained-test")
               (:file "shown-stop-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :ui-backend-iup/tests :run-tests-apart)
                      (error "tests failed for ~A" (component-name c)))))
