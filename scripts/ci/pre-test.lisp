;;;; CI hook (cl-repository ci action, phase test), loaded in the process that
;;;; runs the tests, before them. Linux with no display: start Xvfb and point
;;;; DISPLAY at it. The GUI tests are never skipped. Other systems: nothing.

(in-package #:cl-user)

(defparameter *ui-backend-iup-ci-display* ":99")

(defun ui-backend-iup-ci-start-display ()
  (let ((socket (format nil "/tmp/.X11-unix/X~A"
                        (subseq *ui-backend-iup-ci-display* 1))))
    (uiop:launch-program (list "Xvfb" *ui-backend-iup-ci-display*
                               "-screen" "0" "1280x1024x24" "-nolisten" "tcp"))
    (loop repeat 50
          until (probe-file socket)
          do (sleep 0.2))
    (unless (probe-file socket)
      (error "ui-backend-iup ci: Xvfb did not start on ~A" *ui-backend-iup-ci-display*))
    (setf (uiop:getenv "DISPLAY") *ui-backend-iup-ci-display*)
    (format t "~&; ci: Xvfb on DISPLAY=~A~%" *ui-backend-iup-ci-display*)))

(when (and (uiop:os-unix-p)
           (not (uiop:os-macosx-p))
           (not (uiop:getenvp "DISPLAY")))
  (ui-backend-iup-ci-start-display))

;;; macOS: the tests can hang inside Cocoa where no Lisp interrupt is taken
;;; (ui-backend-iup#3), and the canned test workflow has no job timeout. One
;;; hung job holds the only self-hosted Mac, so the process ends itself.

(defparameter *ui-backend-iup-ci-deadline-seconds* 480)

(defun ui-backend-iup-ci-start-deadline ()
  (let ((seconds *ui-backend-iup-ci-deadline-seconds*))
    #+sbcl
    (sb-thread:make-thread
     (lambda ()
       (sleep seconds)
       (format *error-output* "~&; ci: the tests did not end within ~D seconds: exit 124~%"
               seconds)
       (finish-output *error-output*)
       (sb-ext:exit :code 124 :abort t))
     :name "ui-backend-iup ci deadline")
    (format t "~&; ci: the test process ends itself after ~D seconds~%" seconds)))

(when (uiop:os-macosx-p)
  (ui-backend-iup-ci-start-deadline))
