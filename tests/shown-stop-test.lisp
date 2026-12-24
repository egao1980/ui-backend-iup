(in-package #:ui-backend-iup/tests)

;;; shown-stop-test: UI-STOP from a second thread while the first commit of a
;;; shown run is still on the stack. Showing a dialog pumps IUP's messages, so
;;; the wake of that stop is delivered inside BACKEND-COMMIT; it must wait for
;;; the commit to return (reconcile and commit are never re-entered).
;;; Brief: "ui-backend-iup contract", Loop and threads.

(defparameter +stopped-early+ '(:counter :form :windows :unlabelled)
  "The gallery programs stopped at once.")

(defun stop-at-once (program-name)
  "RUN-UI of the gallery program PROGRAM-NAME, shown without activation, and
UI-STOP from a second thread as soon as the run is live. -> (values status
detail state): STATUS :ok when RUN-UI returned, else CALL-IN-LOOP's status or
:signalled with the condition as DETAIL; STATE the run's state afterwards."
  (let ((captured nil))
    (handler-case
        (multiple-value-bind (model result status)
            (call-in-loop (gallery:gallery-program program-name)
                          (lambda (run)
                            (setf captured run)
                            (ui:ui-stop run)
                            (wait-until (lambda () (not (ui:ui-run-live-p run)))
                                        :timeout 10))
                          :backend (make-backend :show :inactive))
          (declare (ignore model))
          (values status result (and captured (ui:ui-run-state captured))))
      (error (condition)
        (values :signalled condition (and captured (ui:ui-run-state captured)))))))

(deftest stop-during-the-first-shown-commit
  (dotimes (round 3)
    (dolist (name +stopped-early+)
      (multiple-value-bind (status detail state) (stop-at-once name)
        (ok (eq :ok status)
            (format nil "~(~A~) round ~D: RUN-UI returned (~S ~A)" name round status detail))
        (ok (eq :done state)
            (format nil "~(~A~) round ~D: the run is done (~S)" name round state))
        (ok (zerop (iup:iup-is-opened))
            (format nil "~(~A~) round ~D: IUP is closed" name round))
        ;; a failed round leaves IUP open: the next one starts clean
        (cl-stack-iup:close-iup)))))
