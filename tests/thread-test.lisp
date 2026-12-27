(in-package #:ui-backend-iup/tests)

;;; thread-test (#21): one run after another, on one thread and on several. IUP keeps the
;;; request to end its loop for the whole process, Windows keeps the message for it with a
;;; thread: one that a run leaves behind ended the next run on that thread at once, and made
;;; one on another thread go on for ever.

(defun threads-may-differ-p ()
  "False where IUP belongs to the main thread of the process (macOS)."
  (not (ui:backend-requires-main-thread-p (make-backend))))

(defun shown-run-of-its-own ()
  "A run whose window shows, stepped by this thread and stopped outside IUP's loop."
  (with-iup-run (run (small) :backend (make-backend :show :inactive))
    (pump run)))

(defun stopped-loop-run ()
  "RUN-UI on this thread, stopped half a second after it is live -> :stopped when it ran
until then, :ended when it ended before by itself."
  (multiple-value-bind (model result status)
      (call-in-loop (small) (lambda (run)
                              (sleep 0.5)
                              (if (ui:ui-run-live-p run) :stopped :ended)))
    (declare (ignore model))
    (if (eq status :ok) result status)))

(defun on-another-thread (function &optional (seconds 20))
  "FUNCTION on a new thread -> its value, its error, or :hangs after SECONDS."
  (let* ((value :hangs)
         (thread (bt:make-thread (lambda ()
                                   (setf value (handler-case (funcall function)
                                                 (error (condition) condition))))
                                 :name "ui-backend-iup test: another thread")))
    (wait-until (lambda () (not (bt:thread-alive-p thread))) :timeout seconds)
    value))

(defun pump-from-outside (run)
  "Another thread than RUN's: give its loop time for what was sent and for what IUP makes
of it."
  (ignore-errors (ui:ui-call (lambda ()) :run run :wait t))
  (sleep 0.3))

(defun other-window-view (model)
  "The window \"one\"; the window \"two\" in its place, or none at all, when the model says so."
  (let ((key (getf model :window "one")))
    (when key
      (list (ui:window (list (ui:text key :key "text")) :key key :title "Window")))))

(deftest-parametrize a-run-outlives-its-only-window
    ((next)
     ("two")
     (nil))
  (multiple-value-bind (model result status)
      (call-in-loop (make-instance 'recorder :view 'other-window-view :fields nil)
                    (lambda (run)
                      (pump-from-outside run)
                      (ui:ui-send (list :window next) run)
                      (pump-from-outside run)
                      (ui:ui-run-live-p run))
                    :backend (make-backend :show :inactive))
    (declare (ignore model))
    (ok (eq :ok status) (format nil "~S ~A" status result))
    (ok result "the program goes on")))

(deftest a-run-after-a-shown-one-on-the-same-thread
  (shown-run-of-its-own)
  (ok (eq :stopped (stopped-loop-run)) "it runs until it is stopped"))

(deftest a-run-after-a-shown-one-on-another-thread
  (if (threads-may-differ-p)
      (progn
        (on-another-thread #'shown-run-of-its-own)
        (ok (eq :stopped (on-another-thread #'stopped-loop-run)))
        (testing "and back on this one"
          (ok (eq :stopped (stopped-loop-run)))))
      (skip "IUP belongs to the main thread")))

(deftest a-quit-that-other-code-left-behind
  (flet ((leave-one ()
           (cl-stack-iup:open-iup)
           (iup:iup-exit-loop)
           (cl-stack-iup:close-iup)))
    (leave-one)
    (ok (eq :stopped (stopped-loop-run)) "on this thread")
    (if (threads-may-differ-p)
        (progn
          (on-another-thread #'leave-one)
          (ok (eq :stopped (on-another-thread #'stopped-loop-run))
              "on a thread that has ended"))
        (skip "IUP belongs to the main thread"))))

(defun call-with-iup-elsewhere (pumping function)
  "FUNCTION while another thread has IUP open and, when PUMPING, steps its loop."
  (let* ((open nil) (stop nil)
         (thread (bt:make-thread
                  (lambda ()
                    (cl-stack-iup:open-iup)
                    (setf open t)
                    (loop until stop
                          do (when pumping
                               (cl-stack-iup:with-iup-float-traps (iup:iup-loop-step)))
                             (sleep 0.01))
                    (cl-stack-iup:close-iup))
                  :name "ui-backend-iup test: the thread that has IUP")))
    (unwind-protect
         (progn (wait-until (lambda () open))
                (funcall function (lambda () (setf stop t) (bt:join-thread thread))))
      (setf stop t)
      (bt:join-thread thread))))

(deftest-parametrize a-run-while-another-thread-has-iup-open
    ((pumping)
     (nil)
     (t))
  (if (private-desktops-p)
      (call-with-iup-elsewhere
       pumping
       (lambda (close-there)
         (testing "is refused"
           (let ((condition (on-another-thread #'stopped-loop-run)))
             (ok (typep condition 'backend:iup-wrong-thread))
             (ok (typep condition 'ui:ui-error))))
         (testing "goes on with RETRY once IUP is closed there"
           (ok (eq :stopped
                   (on-another-thread
                    (lambda ()
                      (handler-bind ((backend:iup-wrong-thread
                                       (lambda (condition)
                                         (funcall close-there)
                                         (invoke-restart
                                          (find-restart 'cl-stack-iup:retry condition)))))
                        (stopped-loop-run)))))))))
      (skip "windows and messages belong to a thread on Windows")))

(deftest a-run-where-this-thread-has-iup-open
  (cl-stack-iup:open-iup)
  (unwind-protect
       (progn
         (iup:iup-set-str-global "LOCKLOOP" "YES")
         (ok (eq :stopped (stopped-loop-run)))
         (ok (equal "YES" (iup:iup-get-global "LOCKLOOP")) "LOCKLOOP is as it was")
         (iup:iup-set-str-global "LOCKLOOP" "NO")
         (stopped-loop-run)
         (ok (equal "NO" (iup:iup-get-global "LOCKLOOP"))))
    (ok (cl-stack-iup:close-iup) "the run left it open")))
