(in-package #:ui-backend-iup)

;;; Start and stop, the loop, and the way in from other threads. Every IUP
;;; call is made on the UI thread but IupPostMessage, which BACKEND-WAKE,
;;; BACKEND-CALL and BACKEND-QUIT make under the backend's lock.

(defstruct timer element thunk)

(defun drop-old-quit ()
  "Forget a request to end the loop that nothing waits for any more. IUP makes one when the
last window goes away or IupExitLoop is called, also while no loop runs. On Windows it is a
flag of the process and a WM_QUIT for the thread. A loop that finds the message ends at
once; one on another thread cannot be ended, as IUP asks no second time while the flag is
set. A run leaves none (LOCKLOOP), other code may. The message sent here is taken by
IupFlush, which clears the flag. Inside a loop of the caller's the request may be meant for
that one and stays."
  #+(or win32 windows)
  (when (zerop (iup:iup-main-loop-level))
    (cffi:foreign-funcall "PostQuitMessage" :int 0 :void)
    (iup:iup-flush)))

(defparameter *hear-seconds* 2
  "How long a backend waits for its own message when IUP was open before it.")

(defun serves-this-thread-p (backend)
  "True when a message posted to BACKEND comes to the calling thread, its UI thread."
  (setf (backend-heard-on backend) nil)
  (post-message backend)
  (loop with deadline = (+ (now) *hear-seconds*)
        until (or (backend-heard-on backend) (>= (now) deadline))
        do (iup:iup-loop-step)
           (sleep 0.005))
  (eq (backend-heard-on backend) (backend-thread backend)))

(defun start-here (backend run)
  "Start BACKEND on the calling thread -> true; NIL, with nothing started, when IUP is open
on another one."
  (bt:with-lock-held (*started-lock*)
    (when *started*
      (error 'ui:ui-error
             :message "ui-backend-iup: an iup-backend is started in this process already; IUP serves one at a time"))
    (setf *started* backend))
  (let ((ready nil))
    (unwind-protect
         (progn
           ;; IUP-OPEN-ERROR (no display) passes as it is
           (setf (backend-opened backend) (binding:open-iup)
                 (backend-run backend) run
                 (backend-thread backend) (bt:current-thread))
           (bt:with-lock-held ((backend-lock backend))
             (setf (backend-quit-requested backend) nil
                   (backend-posts backend) '()))
           (binding:with-iup-float-traps
               (setf (backend-lock-loop backend) (iup:iup-get-global "LOCKLOOP"))
               (let ((element (create-element "user")))
                 (register-callbacks backend :message element :message)
                 (bt:with-lock-held ((backend-lock backend))
                   (setf (backend-message-element backend) element))
                 ;; the program ends its run, not IUP when the last window goes away
                 (iup:iup-set-str-global "LOCKLOOP" "YES"))
             (when (or (backend-opened backend) (serves-this-thread-p backend))
               (drop-old-quit)
               (setf ready t))))
      (unless ready
        (ui:backend-stop backend)))
    ready))

(defmethod ui:backend-start ((backend iup-backend) run)
  ;; what was made is gone when the condition is signalled: a handler may close IUP
  (loop until (start-here backend run)
        do (restart-case (error 'iup-wrong-thread)
             (binding:retry ()
               :report "Start again, once IUP is closed on the other thread.")))
  backend)

(defun root-mounts (backend)
  "The mounts no other mount holds: the top-level ones, and those whose parent
was never mounted."
  (loop for mount being the hash-values of (backend-mounts backend)
        unless (mount-parent mount) collect mount))

(defmethod ui:backend-stop ((backend iup-backend))
  ;; idempotent: a backend that is not the started one has nothing to stop
  (when (eq backend (started-backend))
    (unwind-protect
         (binding:with-iup-float-traps
           ;; the callbacks go blind first
           (let ((timers (backend-timers backend)))
             (setf (backend-timers backend) '())
             (dolist (timer timers)
               (set-attribute (timer-element timer) "RUN" "NO")
               (unregister-element backend (timer-element timer))
               (push (timer-element timer) (backend-garbage backend))))
           (setf (backend-choosers backend) '())
           (dolist (mount (root-mounts backend))
             (when (eq mount (find-mount backend (mount-handle mount)))
               (destroy-mount backend mount)))
           (collect-garbage backend)
           (let ((element (bt:with-lock-held ((backend-lock backend))
                            (shiftf (backend-message-element backend) nil))))
             (when element
               (unregister-element backend element)
               (iup:iup-destroy element)
               (iup:iup-set-str-global "LOCKLOOP" (or (backend-lock-loop backend) "NO")))))
      (unwind-protect
           (when (backend-opened backend)
             (binding:close-iup))
        (clrhash (backend-mounts backend))
        (clrhash (backend-elements backend))
        (bt:with-lock-held ((backend-lock backend))
          (setf (backend-posts backend) '()))
        (setf (backend-opened backend) nil
              (backend-run backend) nil
              (backend-thread backend) nil
              (backend-toplevels backend) '()
              (backend-garbage backend) '()
              (backend-fresh backend) '()
              (backend-arrangements backend) '()
              (backend-in-loop backend) nil
              (backend-waiting backend) 0
              (backend-busy backend) 0
              (backend-draining backend) nil
              (backend-repost backend) nil
              (backend-asking backend) nil
              (backend-dirty backend) nil)
        (bt:with-lock-held (*started-lock*)
          (setf *started* nil)))))
  nil)

;;; ---- Posting to the UI thread ----

(defun post-message (backend)
  "Any thread: ask the UI thread for one POSTMESSAGE_CB. Nothing when the
backend is not started."
  (bt:with-lock-held ((backend-lock backend))
    (let ((element (backend-message-element backend)))
      (when element
        (iup:iup-post-message element (cffi:null-pointer) 0 0d0 (cffi:null-pointer))))))

(defmethod ui:backend-wake ((backend iup-backend) run)
  (declare (ignore run))
  (post-message backend))

(defmethod ui:backend-call ((backend iup-backend) thunk)
  (bt:with-lock-held ((backend-lock backend))
    (setf (backend-posts backend) (append (backend-posts backend) (list thunk))))
  (post-message backend))

(defmethod ui:backend-quit ((backend iup-backend))
  (bt:with-lock-held ((backend-lock backend))
    (setf (backend-quit-requested backend) t))
  (post-message backend))

(defun quit-requested-p (backend)
  (bt:with-lock-held ((backend-lock backend))
    (backend-quit-requested backend)))

(defun run-posts (backend)
  "UI thread: call the thunks BACKEND-CALL queued, oldest first."
  (loop
    (let ((thunk (bt:with-lock-held ((backend-lock backend))
                   (if (backend-posts backend)
                       (pop (backend-posts backend))
                       (return)))))
      (setf (backend-woken backend) t)
      (funcall thunk))))

(defun answer-chooser (backend mount)
  "Ask IUP-CHOOSE-FILES for the chooser at MOUNT and dispatch its answer. A
node that left while the dialog was open is destroyed when the call returns."
  (let ((dialog (mount-part mount :control))
        (paths '()))
    (setf (mount-note mount :busy) t)
    (unwind-protect (setf paths (iup-choose-files backend dialog))
      (setf (mount-note mount :busy) nil)
      (when (mount-note mount :doomed)
        (iup:iup-destroy dialog)))
    (when (eq mount (find-mount backend (mount-handle mount)))
      (if paths
          (dispatch backend mount :choose paths)
          (dispatch backend mount :cancel)))))

(defun answer-choosers (backend)
  "UI thread, outside every op and batch: each waiting chooser is asked once."
  (unless (backend-asking backend)
    (setf (backend-asking backend) t)
    (unwind-protect
         (loop for handle = (pop (backend-choosers backend))
               while handle
               do (let ((mount (find-mount backend handle)))
                    (when mount
                      (answer-chooser backend mount))))
      (setf (backend-asking backend) nil))))

(defun drain (backend)
  "The body of POSTMESSAGE_CB. Under IupMainLoop: the queued calls, one
UI-RUN-STEP, then the waiting choosers. Inside BACKEND-WAIT the driver steps
the run, so only the calls and the choosers run. A message that arrives while
an op or a commit is on the stack (IupShow pumps messages), or while one is
being served (a nested loop: IupPopup), asks for another one after it: ops,
commits and steps are never re-entered."
  (cond ((plusp (backend-busy backend))
         (setf (backend-repost backend) t))
        ((plusp (backend-waiting backend))
         (run-posts backend)
         (answer-choosers backend)
         (answer-popups backend))
        ((backend-draining backend)
         (setf (backend-repost backend) t))
        (t
         (setf (backend-draining backend) t)
         (unwind-protect
              (let ((run (backend-run backend)))
                (run-posts backend)
                (when (and run (ui:ui-run-live-p run))
                  (ui:ui-run-step run))
                (settle-questions backend)
                (answer-choosers backend))
           (setf (backend-draining backend) nil)
           (when (shiftf (backend-repost backend) nil)
             (post-message backend))
           (answer-popups backend)))))

(defun on-post-message (backend subject element)
  (declare (ignore subject element))
  (setf (backend-heard-on backend) (bt:current-thread))
  ;; on another thread this can only be the message of SERVES-THIS-THREAD-P
  (when (eq (backend-heard-on backend) (backend-thread backend))
    (drain backend))
  ;; IUP_CLOSE ends IupMainLoop after this callback
  (if (and (backend-in-loop backend) (quit-requested-p backend))
      :close
      :default))

;;; ---- The loop ----

(defmethod ui:backend-run-loop ((backend iup-backend) run)
  (declare (ignore run))
  (unless (quit-requested-p backend)
    (setf (backend-in-loop backend) t)
    (unwind-protect (binding:with-iup-float-traps
                        (ask-all-anew backend)
                      (iup:iup-main-loop))
      (setf (backend-in-loop backend) nil))))

(defparameter *wait-slice* 0.005
  "Seconds BACKEND-WAIT blocks on the run's queue between two IupLoopStep calls.")

(defmethod ui:backend-wait ((backend iup-backend) run seconds)
  "Pump IUP events until something is queued for RUN (true) or SECONDS passed
(NIL). The posted messages delivered meanwhile do not step the run: the
caller does."
  (let ((deadline (+ (now) seconds)))
    (when (zerop (backend-waiting backend))
      (binding:with-iup-float-traps (settle-questions backend)))
    (setf (backend-woken backend) nil)
    (incf (backend-waiting backend))
    (unwind-protect
         (loop
           (when (or (ui:ui-run-wait run 0) (backend-woken backend))
             (return t))
           (when (>= (now) deadline)
             (return nil))
           (binding:with-iup-float-traps (iup:iup-loop-step))
           (when (or (ui:ui-run-wait run (max 0 (min *wait-slice* (- deadline (now)))))
                     (backend-woken backend))
             (return t)))
      (decf (backend-waiting backend)))))

;;; ---- Timers: an IUP timer element each ----

(defun retire-timer (backend timer)
  "Stop TIMER and take it out of the tables; its element is destroyed later,
not inside its own callback."
  (when (member timer (backend-timers backend))
    (setf (backend-timers backend) (delete timer (backend-timers backend)))
    (set-attribute (timer-element timer) "RUN" "NO")
    (unregister-element backend (timer-element timer))
    (push (timer-element timer) (backend-garbage backend))
    t))

(defmethod ui:backend-schedule ((backend iup-backend) seconds thunk)
  (binding:with-iup-float-traps
    (collect-garbage backend)
    (let* ((element (create-element "timer"))
           (timer (make-timer :element element :thunk thunk)))
      (set-attribute element "TIME" (princ-to-string (max 1 (round (* 1000 seconds)))))
      (register-callbacks backend timer element :timer)
      (push timer (backend-timers backend))
      (set-attribute element "RUN" "YES")
      timer)))

(defmethod ui:backend-cancel-scheduled ((backend iup-backend) token)
  (when (timer-p token)
    (binding:with-iup-float-traps
      (retire-timer backend token)))
  nil)

(defun on-timer (backend timer element)
  (declare (ignore element))
  (when (retire-timer backend timer)
    (funcall (timer-thunk timer))))
