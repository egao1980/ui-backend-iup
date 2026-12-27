(defpackage #:ui-backend-iup/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:ui #:ui-protocol)
                    (#:canvas #:canvas-protocol)
                    (#:headless #:stack-ui-headless)
                    (#:gallery #:stack-ui-gallery)
                    (#:layout #:ui-layout)
                    (#:layout-gallery #:ui-layout/gallery)
                    (#:backend #:ui-backend-iup)
                    (#:iup #:cl-stack-iup.ffi)
                    (#:fx #:rove-fixtures))
  (:documentation "The ui-backend-iup contract: cl-stack docs/capabilities/ui.md,
\"ui-backend-iup contract\". Every test opens IUP on its own thread, shows no
window (:show nil; one test uses :inactive) and closes IUP again."))
