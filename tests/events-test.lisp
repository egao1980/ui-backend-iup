(in-package #:ui-backend-iup/tests)

;;; events-test: each callback of the contract's table, called through the
;;; pointer IUP holds, becomes the protocol's event; and the echo rules.
;;; Brief: "ui-backend-iup contract", Callbacks, Echo.

(defun new-messages (run thunk)
  "Call THUNK (native events), run a batch -> the messages it added."
  (let ((before (length (messages run))))
    (funcall thunk)
    (ui:ui-run-step run)
    (nthcdr before (messages run))))

(defmacro after (run &body body)
  `(new-messages ,run (lambda () ,@body)))

(deftest buttons-and-menu-items-click
  (with-iup-run (run (sink))
    (ok (equal '(:go) (after run (click run '("w" "go")))))
    (ok (equal '(:open) (after run (click run '("w" "bar" "file" "open")))))
    (ok (equal '(:tray-quit) (after run (click run '("tray" "tray-menu" "quit")))))
    (ok (equal '() (after run (click run '("w" "disabled"))))
        "a disabled node's event is dropped")))

(deftest text-controls-change-and-submit
  (with-iup-run (run (sink))
    (ok (equal '((:name "Ada")) (after run (type-text run '("w" "form" "name") "Ada"))))
    (ok (equal '((:entered "Ada")) (after run (press-return run '("w" "form" "name"))))
        "K_ANY with 13 submits the control's value")
    (ok (equal '() (after run (fire-i (native run '("w" "form" "name")) "K_ANY" 65)))
        "another key does not")
    (ok (equal '((:notes "n")) (after run (type-text run '("w" "form" "notes") "n"))))
    (ok (equal '((:age "36")) (after run (type-text run '("w" "form" "age") "36")))
        "a number input reports the string")))

(deftest toggle-list-and-date-change
  (with-iup-run (run (sink))
    (ok (equal '((:news t)) (after run (set-toggle run '("w" "form" "news") t))))
    (ok (equal '((:news nil)) (after run (set-toggle run '("w" "form" "news") nil))))
    (ok (equal '((:size "s")) (after run (pick-item run '("w" "form" "size") 1)))
        "a list reports the option's value, not its label")
    (ok (equal '((:day "2027-01-02")) (after run (pick-date run '("w" "form" "day") "2027/01/02")))
        "a datepick reports the ISO date")))

(deftest expander-and-tabs
  (with-iup-run (run (sink))
    (ok (equal '((:open t)) (after run (flip-expander run '("w" "more") t))))
    (ok (equal '((:open nil)) (after run (flip-expander run '("w" "more") nil))))
    (ok (equal '((:tab "two")) (after run (switch-tab run '("w" "tabs") 1)))
        "tabs report the tab's name")
    (ok (same-element-p (iup:iup-get-child (native run '("w" "tabs") :container) 0)
                        (native run '("w" "tabs" "second") :outer))
        "and the program's new content is in the pane the user chose")))

(deftest table-sorts-and-activates
  (with-iup-run (run (sink))
    (let ((table (native run '("w" "table"))))
      (ok (equal '((:sort "age")) (after run (fire-i table "SORT_CB" 2)))
          "a click on an unsorted column sorts by its name")
      (ok (equal '((:sort "-age")) (after run (fire-i table "SORT_CB" 2)))
          "a second click sorts descending")
      ;; sorted by age, descending: line 1 is Cy, row index 2
      (ok (equal '((:pick 2)) (after run (fire-ii table "ENTERITEM_CB" 1 1)))
          "activating a line reports the row's index, not the line")
      (ok (equal '((:sort "name")) (after run (fire-i table "SORT_CB" 1)))))))

(deftest window-events
  (with-iup-run (run (sink))
    (let ((window (native run '("w"))))
      (ok (equal '((:resized 640 480)) (after run (fire-ii window "RESIZE_CB" 640 480))))
      (ok (equal '((:focused t)) (after run (fire-i window "FOCUS_CB" 1))))
      (ok (equal '((:focused nil)) (after run (fire-i window "FOCUS_CB" 0))))
      (ok (equal '((:dropped ("/tmp/a.txt" "/tmp/b.txt")))
                 (after run (fire-drop window '("/tmp/a.txt" "/tmp/b.txt"))))
          "the files of one drop arrive as one message")
      (let ((result nil))
        (ok (equal '(:closing) (after run (setf result (fire window "CLOSE_CB")))))
        (ok (eql iup:+iup-ignore+ result) "CLOSE_CB never lets IUP close the window")
        (ok (ui:ui-run-live-p run) "a window with :on-close stays")
        (ok (native run '("w")))))))

(deftest tray-click
  (with-iup-run (run (sink))
    (let ((tray (native run '("tray"))))
      (ok (equal '(:tray) (after run (fire-iii tray "TRAYCLICK_CB" 1 1 0)))
          "a press of button 1")
      (ok (equal '() (after run (fire-iii tray "TRAYCLICK_CB" 1 0 0))) "not its release")
      (ok (equal '() (after run (fire-iii tray "TRAYCLICK_CB" 3 1 0))) "nor another button"))))

(deftest submit-button-submits-the-form
  (with-iup-run (run (sink))
    (after run
      (type-text run '("w" "form" "name") "Ada")
      (set-toggle run '("w" "form" "news") t)
      (pick-item run '("w" "form" "size") 1))
    (ok (equal '((:save (:name "Ada" :notes "" :age "" :day "2026-12-24" :news "on" :size "s")))
               (after run (click run '("w" "form" "save"))))
        "the field plist comes from the controls, in tree order")
    ;; the same submit by key path on the headless backend
    (with-headless-run (twin (sink))
      (ui:ui-act '("w" "form" "name") :change :value "Ada" :run twin)
      (ui:ui-act '("w" "form" "news") :change :value t :run twin)
      (ui:ui-act '("w" "form" "size") :change :value "s" :run twin)
      (ui:ui-act '("w" "form") :submit :run twin)
      (ok (equal (messages twin) (messages run)) "the messages a headless agent run gets"))))

;;; ---- Echo ----

(deftest native-edit-causes-no-set
  (with-iup-run (run (sink))
    (after run (type-text run '("w" "form" "name") "Ada"))
    (ok (equal '((:name "Ada")) (messages run)) "one message for one edit")
    (ok (null (sets-of run '("w" "form" "name") :value))
        "the view took the value: no BACKEND-SET comes back")
    (ok (equal "Ada" (attr run '("w" "form" "name") "VALUE")))
    (after run (set-toggle run '("w" "form" "news") t))
    (ok (null (sets-of run '("w" "form" "news") :checked)))
    (after run (switch-tab run '("w" "tabs") 1))
    (ok (null (sets-of run '("w" "tabs") :active)))
    (after run (flip-expander run '("w" "more") t))
    (ok (null (sets-of run '("w" "more") :open)))
    (pump run 0.1)
    (ok (= 4 (length (messages run))) "and nothing echoes later")))

(deftest rejected-edit-is-put-back
  (with-iup-run (run (sink :accept nil))
    (ok (equal '((:name "Ada")) (after run (type-text run '("w" "form" "name") "Ada"))))
    (ok (equal "" (str (attr run '("w" "form" "name") "VALUE")))
        "the view kept the old value: the control shows it again")
    (after run (set-toggle run '("w" "form" "news") t))
    (ok (equal "OFF" (attr run '("w" "form" "news") "VALUE")))
    (after run (pick-item run '("w" "form" "size") 1))
    (ok (eql 2 (int-attr run '("w" "form" "size") "VALUE")))
    (after run (flip-expander run '("w" "more") t))
    (ok (equal "CLOSE" (attr run '("w" "more") "STATE")))
    (after run (switch-tab run '("w" "tabs") 1))
    (ok (eql 0 (int-attr run '("w" "tabs") "VALUEPOS")))
    (pump run 0.1)
    (ok (= 5 (length (messages run))) "putting a control back dispatches nothing")))

(deftest program-sets-dispatch-nothing
  (with-iup-run (run (sink))
    (dolist (message '((:name "Zed") (:notes "n") (:age 7) (:news t) (:size "s")
                       (:day "2027-01-02") (:open t) (:tab "two")))
      (ui:ui-send message run))
    (ui:ui-run-step run)
    (pump run 0.2)
    (ok (equal '((:name "Zed") (:notes "n") (:age 7) (:news t) (:size "s")
                 (:day "2027-01-02") (:open t) (:tab "two"))
               (messages run))
        "a BACKEND-SET that writes a control fires no change event")
    (ok (equal "Zed" (attr run '("w" "form" "name") "VALUE")))
    (ok (equal '("Zed") (sets-of run '("w" "form" "name") :value)))))
