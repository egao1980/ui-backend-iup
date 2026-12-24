(in-package #:ui-backend-iup/tests)

;;; loop-test: a run blocked in IUP's main loop (RUN-UI on this thread) is
;;; reached from a second thread through the wake (IupPostMessage), its timers
;;; fire, and :quit, UI-STOP and closing the last window all end the loop.
;;; Brief: "ui-backend-iup contract", Loop and threads.

(deftest second-thread-reaches-the-loop
  (multiple-value-bind (model result status)
      (call-in-loop
       (small)
       (lambda (run)
         (let* ((tree (ui:ui-tree :run run))
                (act (ui:ui-act '("w" "go") :click :run run))
                (after-act (ui:ui-model run)))
           (ui:ui-send '(:name "Zed") run)
           (let* ((found (ui:ui-wait-for '(:name "log 2") :run run :timeout 10))
                  (native-value (ui:ui-call (lambda () (attr run '("w" "name") "VALUE"))
                                            :run run :wait t))
                  (on-ui-thread (ui:ui-call (lambda ()
                                              (ui:backend-ui-thread-p (ui:ui-run-backend run)))
                                            :run run :wait t)))
             (list :tree-text (ui:ui-tree-text tree)
                   :act act
                   :log-after-act (getf after-act :log)
                   :found found
                   :native-value native-value
                   :on-ui-thread on-ui-thread)))))
    (ok (eq :ok status) (format nil "the driver thread finished (~S ~A)" status result))
    (when (eq :ok status)
      (ok (search "button \"Go\"" (getf result :tree-text)) "UI-TREE read the run")
      (ok (equal '(:go) (getf result :log-after-act)) "UI-ACT returned after its batch")
      (ok (getf (getf result :act) :changed) "with the commit that changed the status text")
      (ok (equal '(("w" "status")) (getf result :found)) "UI-WAIT-FOR saw the commit of UI-SEND")
      (ok (equal "Zed" (getf result :native-value)) "the control holds the value sent")
      (ok (getf result :on-ui-thread) "UI-CALL ran on the UI thread"))
    (ok (equal '(:go (:name "Zed")) (getf model :log)) "RUN-UI returned the model")
    (ok (zerop (iup:iup-is-opened)) "and IUP is closed")))

(deftest quit-command-ends-the-loop
  (let ((captured nil))
    (multiple-value-bind (model result status seconds)
        (call-in-loop (small)
                      (lambda (run)
                        (setf captured run)
                        (ui:ui-send :quit-now run)
                        (wait-until (lambda () (not (ui:ui-run-live-p run))) :timeout 10)))
      (ok (eq :ok status) (format nil "~S ~A" status result))
      (ok result "the run ended")
      (ok (equal '(:quit-now) (getf model :log)))
      (ok (and captured (eq :done (ui:ui-run-state captured))))
      (ok (< seconds 20) "the loop returned without the timer")
      (ok (zerop (iup:iup-is-opened))))))

(deftest ui-stop-ends-the-loop
  (let ((captured nil))
    (multiple-value-bind (model result status seconds)
        (call-in-loop (small)
                      (lambda (run)
                        (setf captured run)
                        (ui:ui-stop run)
                        (wait-until (lambda () (not (ui:ui-run-live-p run))) :timeout 10)))
      (ok (eq :ok status) (format nil "~S ~A" status result))
      (ok result "the run ended")
      (ok (null (getf model :log)))
      (ok (and captured (eq :done (ui:ui-run-state captured))))
      (ok (< seconds 20))
      (ok (zerop (iup:iup-is-opened))))))

(deftest closing-the-last-window-ends-the-loop
  (let ((captured nil))
    (multiple-value-bind (model result status seconds)
        (call-in-loop (small)
                      (lambda (run)
                        (setf captured run)
                        ;; what the close box does: CLOSE_CB, on the UI thread
                        (let ((answer (ui:ui-call (lambda () (fire (native run '("w")) "CLOSE_CB"))
                                                  :run run :wait t)))
                          (list answer
                                (wait-until (lambda () (not (ui:ui-run-live-p run)))
                                            :timeout 10)))))
      (ok (eq :ok status) (format nil "~S ~A" status result))
      (when (eq :ok status)
        (ok (eql iup:+iup-ignore+ (first result)) "CLOSE_CB answers IUP_IGNORE")
        (ok (second result) "a window with no :on-close, alone: the run quit"))
      (ok (listp model))
      (ok (and captured (eq :done (ui:ui-run-state captured))))
      (ok (< seconds 20))
      (ok (zerop (iup:iup-is-opened))))))

(deftest timers-fire-in-the-loop
  (multiple-value-bind (model result status)
      (call-in-loop (make-instance 'recorder
                                   :view #'small-view
                                   :subscriptions (lambda (model)
                                                    (when (< (length (getf model :log)) 3)
                                                      (list (ui:every 0.05 :tick)))))
                    (lambda (run)
                      (ui:ui-wait-for '(:name "log 3") :run run :timeout 10)))
    (ok (eq :ok status) (format nil "~S ~A" status result))
    (ok (equal '(("w" "status")) result) "three ticks with no event-protocol loop")
    (ok (= 3 (length (getf model :log))) "and the subscription stopped when the program dropped it")
    (ok (every (lambda (m) (and (consp m) (eq :tick (first m)) (realp (second m))))
               (getf model :log))
        "each message carries the backend's clock")))

(deftest wait-for-on-the-ui-thread
  ;; a driven run: UI-WAIT-FOR drives it with BACKEND-WAIT, which pumps IUP
  (with-iup-run (run (small))
    (let ((sender (bt:make-thread (lambda ()
                                    (sleep 0.3)
                                    (ui:ui-send '(:name "Late") run))
                                  :name "ui-backend-iup test sender")))
      (unwind-protect
           (progn
             (ok (equal '(("w" "status")) (ui:ui-wait-for '(:name "log 1") :run run :timeout 10))
                 "BACKEND-WAIT returned for a message queued from another thread")
             (ok (equal "Late" (attr run '("w" "name") "VALUE"))))
        (bt:join-thread sender)))
    (let ((started (now)))
      (ok (signals (ui:ui-wait-for '(:name "never") :run run :timeout 0.3) 'ui:ui-wait-timeout))
      (ok (<= 0.25 (- (now) started) 5) "BACKEND-WAIT lets the time pass"))))

(deftest backend-wait-contract
  (with-iup-run (run (small))
    (let ((backend (ui:ui-run-backend run)))
      (flet ((wait (seconds)
               (call-with-backend-bound run (lambda () (ui:backend-wait backend run seconds)))))
        (pump run 0.1)
        (let ((started (now)))
          (ok (null (wait 0.2)) "NIL when the time passed")
          (ok (<= 0.15 (- (now) started) 3)))
        (ui:ui-send '(:name "x") run)
        (let ((started (now)))
          (ok (wait 5) "true at once when something is queued")
          (ok (< (- (now) started) 2)))))))
