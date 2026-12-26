(in-package #:ui-backend-iup)

;;; The conditions of the backend. The protocol wraps them in
;;; UI-BACKEND-ERROR (operation, cause) with CONTINUE and ABORT-RUN; the
;;; backend adds no restart of its own.

(define-condition iup-call-error (error)
  ((c-function :initarg :function :reader iup-call-error-function
               :documentation "The C name of the call, such as \"IupCreate\".")
   (detail :initarg :detail :initform nil :reader iup-call-error-detail
           :documentation "What the call was given, for the report."))
  (:report (lambda (condition stream)
             (format stream "IUP call ~A failed~@[ (~A)~]"
                     (iup-call-error-function condition)
                     (iup-call-error-detail condition))))
  (:documentation "An IUP call failed: IupCreate returned NULL, IupMap an error code."))

(define-condition iup-unmaskable-secret (error)
  ((class :initarg :class :reader iup-unmaskable-secret-class
          :documentation "The node class, such as UI-PROTOCOL:TEXTAREA."))
  (:report (lambda (condition stream)
             (format stream "IUP has no control that hides the text of a ~(~A~), and the node is ~
                             marked :a11y (:secret t). Use a text-input or a number-input for a secret."
                     (iup-unmaskable-secret-class condition))))
  (:documentation "A secret node of a class IUP can only show in clear. It is not
shown at all."))
