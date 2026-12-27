;;; The contract (cl-stack docs/capabilities/ui.md, "ui-backend-iup contract"):
;;; this export list is fixed. Nothing is defined yet.

(defpackage #:ui-backend-iup
  (:use #:cl)
  (:local-nicknames (#:ui #:ui-protocol)
                    (#:canvas #:canvas-protocol)
                    (#:iup #:cl-stack-iup.ffi)
                    (#:binding #:cl-stack-iup)
                    (#:bt #:bordeaux-threads))
  (:documentation "ui-protocol backend on IUP 4 native widgets.")
  (:export
   ;; the backend
   #:iup-backend
   #:make-iup-backend
   #:iup-backend-show
   #:iup-backend-native-dialogs-p
   ;; native state by key path, for probes and tools
   #:iup-native-handle
   ;; extension points
   #:iup-control-class
   #:iup-choose-files
   #:iup-open-url
   #:iup-popup-menu
   ;; a failed IUP call
   #:iup-call-error
   #:iup-call-error-function
   #:iup-unmaskable-secret
   #:iup-unmaskable-secret-class
   #:iup-work-areas
   #:iup-wrong-thread))
