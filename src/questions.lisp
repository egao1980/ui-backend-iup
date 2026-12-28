(in-package #:ui-backend-iup)

;;; What an alert asks. Another question begins at its first button, and what a person did
;;; before they could read it is no answer to it (#37).
;;;
;;; Two notes of the mount: :ASKED from the change of the question, or from an answer, to the
;;; end of the batch (:FOCUS when the focus was in the alert); :UNREAD from there until IUP's
;;; loop has nothing older left. Only the loop has input that waits, so a driven run drops none.

(defparameter *question-props* '(:text :title :kind :buttons)
  "The props of an alert that are its question. A redraw that leaves them equal sets none.")

(defun focus-in-p (mount)
  "True when a control of the dialog of MOUNT has the focus."
  (let ((element (iup:iup-get-focus)))
    (and (not (cffi:null-pointer-p element))
         (cffi:pointer-eq (iup:iup-get-dialog element) (mount-part mount :control)))))

(defun ask-anew (mount)
  "The question of the alert at MOUNT changes, or was answered."
  (unless (eq :focus (mount-note mount :asked))
    (setf (mount-note mount :asked) (if (focus-in-p mount) :focus t))))

(defun read-later (backend mount &optional (seconds 0))
  "MOUNT takes no answer before its question is on the screen, and SECONDS more: a timer comes
after the input that waits, and on GTK a posted message after the drawing."
  (let ((question (list mount)))
    (setf (mount-note mount :unread) question)
    (ui:backend-schedule
     backend seconds
     (lambda ()
       (ui:backend-call backend
                        (lambda ()
                          (when (eq question (mount-note mount :unread))
                            (setf (mount-note mount :unread) nil))))))))

(defun begin-at-first-button (mount)
  "The choice of the alert at MOUNT is its first button from now on."
  (setf (mount-note mount :begins) nil)
  (let ((button (first (element-children (mount-part mount :container)))))
    (when button
      (iup:iup-set-focus button))))

(defun on-alert-focus (backend mount element focus)
  "The dialog of MOUNT became the active one, or stopped being it. IUP gives the focus back to
the control that had it last, after this callback; for another question that is no choice."
  (declare (ignore element))
  (when (and (plusp focus) (mount-note mount :begins))
    (ui:backend-call backend
                     (lambda ()
                       (when (and (mount-note mount :begins)
                                  (eq mount (find-mount backend (mount-handle mount))))
                         (begin-at-first-button mount))))))

(defun on-alert-press (backend mount element button pressed x y status)
  "The mouse went down on a button: that is the choice, also when it woke the dialog."
  (declare (ignore backend element button pressed x y status))
  (setf (mount-note mount :begins) nil))

(defun settle-questions (backend)
  "The batch is over: each alert that asks anew begins at its first button. One without the
focus takes none: it :BEGINS there when the person comes back to it."
  (dolist (mount (backend-toplevels backend))
    (when (and (eq :alert (mount-kind mount)) (mount-attached mount))
      (let ((asked (mount-note mount :asked)))
        (when asked
          (setf (mount-note mount :asked) nil)
          (if (or (eq :focus asked) (focus-in-p mount))
              (begin-at-first-button mount)
              (setf (mount-note mount :begins) t))
          (when (backend-in-loop backend)
            (read-later backend mount)))))))

(defun ask-all-anew (backend)
  "IUP's loop begins: what is on the screen was not read either."
  (dolist (mount (backend-toplevels backend))
    (when (eq :alert (mount-kind mount))
      (ask-anew mount)))
  (settle-questions backend))

(defparameter *more-early-keys-seconds* 0.05
  "After an early answer the next one counts this much later. It is longer than IUP needs from one
waiting key to the next, and too short for a person to notice.")

(defun early-p (backend mount)
  "True while what a person does in the alert at MOUNT is about an older question, or none."
  (and (backend-in-loop backend)
       (or (mount-note mount :asked) (mount-note mount :unread))))

(defun on-alert-key (backend mount element key)
  "An early key does nothing, so the Tab key does not move the choice either. Escape is as always.
IUP on Windows does not ask here for Enter on a button: see ANSWER-QUESTION."
  (declare (ignore element))
  (if (and (early-p backend mount) (not (eql key iup:+k-esc+)))
      :ignore
      :continue))

(defun answer-question (backend mount event &rest payload)
  "A person answers the alert at MOUNT with EVENT; an answer that is too early is none."
  (cond ((not (early-p backend mount))
         (apply #'dispatch backend mount event payload)
         (ask-anew mount)
         ;; SETTLE-QUESTIONS comes after the answer, also when the program has no handler for it
         (post-message backend))
        ((mount-note mount :unread)
         ;; When a button gets Enter on Windows, IUP serves all input that waits, sleeps 150 ms and
         ;; only then calls ACTION. So of two Enters that wait the second is called first, and the
         ;; timer could come between them.
         (read-later backend mount *more-early-keys-seconds*))))
