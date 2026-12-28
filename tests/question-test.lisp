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

;;; ---- keys that wait (#40) ----

(defun key-down (run key)
  "K_ANY of the alert, as IUP calls it when KEY goes down in it -> its result."
  (fire-i (native run '("main" "alert")) "K_ANY" key))

(deftest a-key-from-before-the-question-does-nothing
  (multiple-value-bind (model result status)
      (call-in-loop
       (asker)
       (lambda (run)
         (flet ((keys () (mapcar (lambda (key) (key-down run key)) (list iup:+k-cr+ 32 9 iup:+k-esc+))))
           (wait-until-read run)
           (list (in-ui run #'keys)
                 (in-ui run (lambda () (press-answer run 0) (keys)))
                 (progn (wait-until-read run) (in-ui run #'keys)))))
       :backend (make-backend :show t))
    (declare (ignore model))
    (ok (eq :ok status))
    (destructuring-bind (&optional read answered next) (and (listp result) result)
      (let ((all (make-list 4 :initial-element iup:+iup-continue+)))
        (ok (equal all read) "IUP goes on with a key of a question that was drawn")
        (ok (equal (list iup:+iup-ignore+ iup:+iup-ignore+ iup:+iup-ignore+ iup:+iup-continue+)
                   answered)
            "not after the answer, but for Escape")
        (ok (equal all next) "and with one of the next question")))))

#+windows
(defun post-key (run position key)
  "KEY, a virtual key code, goes down and up in the button at POSITION: messages in the queue of
the UI thread, as a keyboard makes them."
  (let ((window (cl-stack-iup:iup-attribute-pointer (alert-button run position) "WID")))
    (loop for (message flags) in '((#x100 #x1C0001) (#x101 #xC01C0001))
          do (cffi:foreign-funcall "PostMessageW" :pointer window :uint message
                                                  :uintptr key :intptr flags :int))))

#+windows
(defun answers-to-waiting-keys (&rest presses)
  "PRESSES, (POSITION KEY) each, wait when question 2 comes; the program was busy. Once IUP is done
with them, 150 ms for an Enter, one more Enter -> the answers before it and after it."
  (nth-value
   1 (call-in-loop
      (asker)
      (lambda (run)
        (labels ((behind-the-question ()
                   (ui:backend-call (ui:ui-run-backend run)
                                    (lambda ()
                                      (if (eql 2 (getf (ui:ui-model run) :number))
                                          (loop for (position key) in presses
                                                do (post-key run position key))
                                          (behind-the-question))))))
          (wait-until-read run)
          (ui:ui-send '(:slow) run)
          (sleep 0.1)
          (behind-the-question)
          (sleep (+ 1 (* 0.16 (length presses))))
          (let ((early (answers run)))
            (in-ui run (lambda () (post-key run 0 13)))
            (sleep 0.5)
            (list early (answers run)))))
      :backend (make-backend :show t))))

;; On GTK and Cocoa nothing posts a key to a window that is not in front.
#+windows
(deftest-parametrize keys-that-wait-answer-no-question
    ((presses) :ids ("enter" "two-enters" "three-enters" "twenty-enters" "tab-and-two-enters"
                     "space" "two-spaces")
     ('((0 13)))
     ('((0 13) (0 13)))
     ('((0 13) (0 13) (0 13)))
     ((make-list 20 :initial-element '(0 13)))
     ;; the Tab key would have moved the focus to the second button
     ('((0 9) (1 13) (1 13)))
     ('((0 32)))
     ('((0 32) (0 32))))
  (ok (equal '(() ((2 :no))) (apply #'answers-to-waiting-keys presses))
      "only the key pressed after the question was drawn"))

#+windows
(deftest two-real-enters-answer-one-question
  (ok (equal '((1 :no))
             (nth-value
              1 (call-in-loop
                 (asker)
                 (lambda (run)
                   (wait-until-read run)
                   (in-ui run (lambda () (post-key run 0 13) (post-key run 0 13)))
                   (sleep 0.8)
                   (answers run))
                 :backend (make-backend :show t))))))

#+windows
(deftest a-person-who-presses-on-is-not-locked-out
  (ok (equal '((2 :no) (3 :no))
             (nth-value
              1 (call-in-loop
                 (asker)
                 (lambda (run)
                   (wait-until-read run)
                   (ui:ui-send '(:slow) run)
                   ;; the first two while the program is busy; each of the others is new input
                   (loop repeat 7
                         do (sleep 0.21)
                            (in-ui run (lambda () (when (> 4 (getf (ui:ui-model run) :number))
                                                    (post-key run 0 13)))))
                   (sleep 0.5)
                   (answers run))
                 :backend (make-backend :show t))))))
