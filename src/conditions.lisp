(in-package #:ui-backend-iup)

;;; The one condition of the backend. The protocol wraps it in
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
