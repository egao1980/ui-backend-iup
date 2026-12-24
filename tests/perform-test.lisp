(in-package #:ui-backend-iup/tests)

;;; perform-test: UI-ACT on IUP. BACKEND-PERFORM sets the native state first,
;;; then dispatches as the protocol does: the run gets the messages and the
;;; commit reports a headless run gets.
;;; Brief: "ui-backend-iup contract", backend-perform.

(defparameter +acts+
  '((("w" "go") :click)
    (("w" "form" "name") :change "Ada")
    (("w" "form" "notes") :change "n1")
    (("w" "form" "age") :change "36")
    (("w" "form" "day") :change "2027-01-02")
    (("w" "form" "news") :change t)
    (("w" "form" "size") :change "s")
    (("w" "more") :toggle t)
    (("w" "tabs") :select "two")
    (("w" "form" "name") :submit)
    (("w" "form") :submit)
    (("w" "table") :sort "-age")
    (("w" "table") :activate 2)
    (("w" "table") :page 2)
    (("w" "bar" "file" "open") :click)
    (("tray" "tray-menu" "quit") :click)
    (("w") :close))
  "(key-path action [value]): one of each action the sink's nodes take.")

(defun do-acts (run)
  "+ACTS+ through UI-ACT -> the list of what each returned."
  (loop for (path action value) in +acts+
        collect (ui:ui-act path action :value value :run run)))

(deftest acts-yield-the-headless-messages
  (let (twin-messages twin-reports)
    (with-headless-run (twin (sink))
      (setf twin-reports (do-acts twin)
            twin-messages (messages twin)))
    (ok (= (length +acts+) (length twin-messages)) "the twin got one message per act")
    (with-iup-run (run (sink))
      (let ((reports (do-acts run)))
        (ok (equal twin-messages (messages run)) "the same messages, in order")
        (ok (equal twin-reports reports) "and the same commit reports")
        (ok (ui:ui-run-live-p run))))))

(deftest change-sets-native-state-first
  (with-iup-run (run (sink))
    (ui:ui-act '("w" "form" "name") :change :value "Ada" :run run)
    (ok (equal "Ada" (attr run '("w" "form" "name") "VALUE")))
    (ok (null (sets-of run '("w" "form" "name") :value))
        "written by BACKEND-PERFORM, not by a BACKEND-SET of the commit")
    (ui:ui-act '("w" "form" "notes") :change :value "n1" :run run)
    (ok (equal "n1" (attr run '("w" "form" "notes") "VALUE")))
    (ui:ui-act '("w" "form" "age") :change :value "36" :run run)
    (ok (equal "36" (attr run '("w" "form" "age") "VALUE")))
    (ui:ui-act '("w" "form" "day") :change :value "2027-01-02" :run run)
    (ok (equal '(2027 1 2) (ymd (attr run '("w" "form" "day") "VALUE"))))
    (ui:ui-act '("w" "form" "news") :change :value t :run run)
    (ok (equal "ON" (attr run '("w" "form" "news") "VALUE")))
    (ok (null (sets-of run '("w" "form" "news") :checked)))
    (ui:ui-act '("w" "form" "news") :change :value nil :run run)
    (ok (equal "OFF" (attr run '("w" "form" "news") "VALUE")))
    (ui:ui-act '("w" "form" "size") :change :value "s" :run run)
    (ok (eql 1 (int-attr run '("w" "form" "size") "VALUE")))
    (ok (null (sets-of run '("w" "form" "size") :value)))
    (pump run 0.1)
    (ok (equal '((:name "Ada") (:notes "n1") (:age "36") (:day "2027-01-02") (:news t)
                 (:news nil) (:size "s"))
               (messages run))
        "one message per act: the native write fires no second event")))

(deftest toggle-and-select-set-native-state-first
  (with-iup-run (run (sink))
    (ui:ui-act '("w" "more") :toggle :value t :run run)
    (ok (equal "OPEN" (attr run '("w" "more") "STATE")))
    (ok (null (sets-of run '("w" "more") :open)))
    (ui:ui-act '("w" "tabs") :select :value "two" :run run)
    (ok (eql 1 (int-attr run '("w" "tabs") "VALUEPOS")))
    (ok (null (sets-of run '("w" "tabs") :active)))
    (ok (native run '("w" "tabs" "second")))
    (pump run 0.1)
    (ok (equal '((:open t) (:tab "two")) (messages run)))))

(deftest rejected-act-is-put-back
  (with-iup-run (run (sink :accept nil))
    (ui:ui-act '("w" "form" "name") :change :value "Ada" :run run)
    (ok (equal '((:name "Ada")) (messages run)))
    (ok (equal "" (str (attr run '("w" "form" "name") "VALUE")))
        "the program kept the old value, so the commit wrote it back")
    (ui:ui-act '("w" "tabs") :select :value "two" :run run)
    (ok (eql 0 (int-attr run '("w" "tabs") "VALUEPOS")))))

(deftest focus-act
  (with-iup-run (run (sink))
    (ok (listp (ui:ui-act '("w" "form" "name") :focus :run run))
        ":focus goes through BACKEND-FOCUS and reports a commit plist")
    (ok (null (messages run)) "it sends the program nothing")))

(deftest refusals-come-from-the-protocol
  (with-iup-run (run (sink))
    (flet ((reason (path action)
             (handler-case (progn (ui:ui-act path action :run run) :acted)
               (ui:ui-not-actionable (c) (ui:ui-error-reason c)))))
      (ok (eq :disabled (reason '("w" "disabled") :click)))
      (ok (eq :hidden (reason '("w" "hidden") :click)))
      (ok (eq :missing (reason '("w" "nope") :click)))
      (ok (eq :no-handler (reason '("w" "text") :click)))
      (ok (null (messages run))))))
