(in-package #:ui-backend-iup/tests)

;;; question-test: an alert that asks another question begins at its first button, and a
;;; press that is older than the question is no answer to it (#37).

(defun ask-view (model)
  "A window with an alert that asks (:QUESTION MODEL). Its handlers are fresh data at each
redraw."
  (ui:window (list* (ui:text-input "field" :key "field")
                    (ui:text (str (getf model :status)) :key "status")
                    (when (getf model :question)
                      (list (ui:alert (getf model :question)
                                      :key "alert" :title "Question" :on-close '(:closed)
                                      :buttons (list (cons "No" (list :answer (getf model :number) :no))
                                                     (cons "Yes" (list :answer (getf model :number) :yes)))))))
             :key "main" :title "Main"))

(defun next-question (model message)
  "An answer or :NEXT brings the next question, the third in the words of the second.
(:SET PROP VALUE) changes the model; :SLOW takes its time first."
  (case (first message)
    ((:answer :next)
     (let ((number (1+ (getf model :number))))
       (list :number number
             :question (nth (1- number) '("Run one?" "Run it?" "Run it?" "Run four?"))
             :log (getf model :log))))
    (:set (list* (second message) (third message) model))
    (:slow (sleep 0.5) (next-question model '(:next)))
    (t model)))

(defclass asking (recorder)
  ()
  (:documentation "A RECORDER whose messages do what NEXT-QUESTION says."))

(defmethod ui:ui-init ((p asking))
  '(:number 1 :question "Run one?"))

(defmethod ui:ui-update ((p asking) model message)
  (next-question (call-next-method) message))

(defun asker ()
  (make-instance 'asking :view 'ask-view :accept nil))

(defun answers (run)
  (mapcar #'rest (remove :answer (messages run) :key #'first :test-not #'eq)))

(defun alert-button (run position)
  (let ((box (native run '("main" "alert") :container)))
    (and box (iup:iup-get-child box position))))

(defun chosen (run)
  "The title of the control with the focus, when that is a button of the alert."
  (loop for position below 2
        for button = (alert-button run position)
        when (and button (same-element-p button (iup:iup-get-focus)))
          return (str (iup:iup-get-attribute button "TITLE"))))

(defun set-focus (element)
  ;; AppKit computes with floats that trap in SBCL: a call from outside IUP's loop needs the mask
  (cl-stack-iup:with-iup-float-traps (iup:iup-set-focus element)))

(defun choose (run position)
  (set-focus (alert-button run position)))

(defun send (run &rest message)
  (ui:ui-send message run)
  (pump run))

(defun settle (run)
  "Serve RUN until the focus is where it stays: on GTK it comes to another window later."
  (loop repeat 30 do (pump run) (sleep 0.01)))

(deftest another-question-begins-at-the-first-button
  (with-iup-run (run (asker) :backend (make-backend :show t))
    (settle run)
    (ok (equal "No" (chosen run)) "the first question does")
    (dolist (words '("another question" "the same words"))
      (choose run 1)
      (ok (equal "Yes" (chosen run)))
      (send run :set :status words)
      (send run :set :status nil)
      (settle run)
      (ok (equal "Yes" (chosen run)) "what changes beside the question leaves the choice")
      (send run :next)
      (ok (equal "No" (chosen run)) words))
    (testing "an agent answers"
      (choose run 1)
      (ui:ui-act '("main" "alert") :dismiss :value "No" :run run)
      (pump run)
      (ok (equal "No" (chosen run)))
      (ok (equal '((3 :no)) (answers run))))
    (testing "the program keeps the question"
      (choose run 1)
      (fire (native run '("main" "alert")) "CLOSE_CB")
      (pump run)
      (ok (equal "No" (chosen run)) "it asks again"))))

(deftest what-is-a-window-of-its-own-can-get-the-focus
  (with-iup-run (run (asker))
    (dolist (path '(("main") ("main" "alert")))
      (ok (null (ui:backend-focus (ui:ui-run-backend run) (ui:ui-handle run path)))
          (format nil "~S" path)))))

(deftest a-question-takes-no-focus-from-another-place
  (with-iup-run (run (asker) :backend (make-backend :show t))
    (settle run)
    (let ((field (native run '("main" "field"))))
      (flet ((come-back (how back)
               (testing how
                 (choose run 1)
                 (settle run)
                 (set-focus field)
                 (settle run)
                 (send run :set :question how)
                 (settle run)
                 (ok (same-element-p field (iup:iup-get-focus)))
                 (funcall back)
                 (settle run)
                 (ok (equal "No" (chosen run)) "the choice for the old question is gone"))))
        (come-back "the program gives the alert the focus"
                   (lambda ()
                     (ui:backend-focus (ui:ui-run-backend run) (ui:ui-handle run '("main" "alert")))))
        #+windows
        (come-back "the person comes back to it"
                   (lambda ()
                     (cffi:foreign-funcall
                      "SetActiveWindow"
                      :pointer (cffi:foreign-funcall
                                "IupGetAttribute" :pointer (native run '("main" "alert"))
                                :string "WID" :pointer)
                      :pointer)))))))

(defun in-ui (run thunk)
  "The value of THUNK, called on the UI thread of RUN."
  (let ((done nil) (value nil))
    (ui:backend-call (ui:ui-run-backend run)
                     (lambda ()
                       (setf value (funcall thunk)
                             done t)))
    (wait-until (lambda () done))
    value))

(defun press-answer (run position)
  (let ((button (alert-button run position)))
    (when button (fire button "ACTION"))))

(defun wait-until-read (run)
  "Wait until the loop of RUN serves, and then as long as a question needs to be drawn."
  (in-ui run (constantly t))
  (sleep 0.3))

(deftest an-old-press-is-no-answer-to-a-new-question
  (multiple-value-bind (model result status)
      (call-in-loop
       (asker)
       (lambda (run)
         (flet ((press-twice (position)
                  (wait-until-read run)
                  (in-ui run (lambda () (press-answer run position) (press-answer run position)))
                  (sleep 0.3)
                  (answers run)))
           (list (press-twice 1)
                 (press-twice 1)
                 ;; the program is busy: the press waits for it
                 (progn (ui:ui-send '(:slow) run)
                        (sleep 0.1)
                        (in-ui run (lambda () (press-answer run 1)))
                        (sleep 0.3)
                        (answers run))
                 (press-twice 1))))
       :backend (make-backend :show t))
    (declare (ignore model))
    (ok (eq :ok status))
    (destructuring-bind (&optional first second busy last) (and (listp result) result)
      (ok (equal '((1 :yes)) first) "two presses at once answer one question")
      (ok (equal '((1 :yes) (2 :yes)) second) "also when the next one has the same words")
      (ok (equal second busy) "a press from before the question is none to it")
      (ok (equal '((1 :yes) (2 :yes) (4 :yes)) last) "and one after it is"))))

(deftest a-kept-question-can-be-answered-again
  (multiple-value-bind (model result status)
      (call-in-loop
       (asker)
       (lambda (run)
         (let ((alert (lambda () (native run '("main" "alert")))))
           (wait-until-read run)
           (in-ui run (lambda ()
                        (fire (funcall alert) "CLOSE_CB")
                        (press-answer run 1)))
           (sleep 0.3)
           (list (answers run)
                 (progn (in-ui run (lambda () (press-answer run 1)))
                        (sleep 0.3)
                        (answers run)))))
       :backend (make-backend :show t))
    (declare (ignore model))
    (ok (eq :ok status))
    (ok (equal '(() ((1 :yes))) result)
        "not before the program had the first answer, and then again")))
