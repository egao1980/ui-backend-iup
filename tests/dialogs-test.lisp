(in-package #:ui-backend-iup/tests)

;;; dialogs-test: dialog, alert and file chooser on the gallery's :windows
;;; program. None of them runs a nested loop: each is answered by key path or
;;; by its callback, and the test returns.
;;; Brief: "ui-backend-iup contract", Dialogs without re-entry.

(defun windows-program ()
  (gallery:gallery-program :windows))

(defun status (run)
  "The status line of the :windows program, as IUP shows it."
  (attr run '("main" "status") "TITLE"))

(deftest dialog-mounts-and-closes
  (with-iup-run (run (windows-program))
    (ok (null (native run '("main" "about-dialog"))))
    (ui:ui-act '("main" "bar" "file" "about") :click :run run)
    (ok (equal "dialog" (native-class run '("main" "about-dialog"))))
    (ok (equal "About" (attr run '("main" "about-dialog") "TITLE")))
    (ok (not (same-element-p (native run '("main")) (native run '("main" "about-dialog"))))
        "an element of its own, not a child of the window's box")
    (ok (= 1 (iup:iup-get-child-count (native run '("main") :container)))
        "the window's box still holds the status text only")
    (let ((box (native run '("main" "about-dialog") :container)))
      (ok (and box (equal '("Dialog body" "Close") (child-titles box)))))
    (ok (same-element-p (iup:iup-get-attribute-handle (native run '("main" "about-dialog"))
                                                      "PARENTDIALOG")
                        (native run '("main")))
        "its parent dialog is the window")
    ;; the close box: CLOSE_CB -> :on-close; the program takes the node out
    (ok (eql iup:+iup-ignore+ (fire (native run '("main" "about-dialog")) "CLOSE_CB")))
    (ui:ui-run-step run)
    (ok (null (native run '("main" "about-dialog"))) "the dialog is gone")
    (ok (null (native run '("main" "about-dialog" "close"))))
    ;; and again through its own button
    (ui:ui-act '("main" "bar" "file" "about") :click :run run)
    (click run '("main" "about-dialog" "close"))
    (ui:ui-run-step run)
    (ok (null (native run '("main" "about-dialog"))))
    (ok (ui:ui-run-live-p run))))

(deftest alert-answered-by-key-path
  (with-iup-run (run (windows-program))
    (ui:ui-act '("tray" "tray-menu" "quit") :click :run run)
    (ok (equal "dialog" (native-class run '("main" "confirm"))) "an IUP dialog built from the node")
    (ok (equal "Quit" (attr run '("main" "confirm") "TITLE")))
    (ok (equal "label" (native-class run '("main" "confirm") :label)))
    (ok (equal "Really quit?" (attr run '("main" "confirm") "TITLE" :label)))
    (let ((buttons (native run '("main" "confirm") :container)))
      (ok (and buttons (equal '("Yes" "No") (child-titles buttons))))
      (ok (and buttons (every (lambda (b) (equal "button" (iup:iup-get-class-name b)))
                              (native-children buttons)))))
    (ok (search "answer=NIL" (status run)) "mounting it blocked nothing")
    (ui:ui-act '("main" "confirm") :dismiss :value "No" :run run)
    (ok (search "answer=NO" (status run)))
    (ok (null (native run '("main" "confirm"))) "the alert is gone")))

(deftest alert-answered-by-its-button
  (with-iup-run (run (windows-program))
    (ui:ui-act '("tray" "tray-menu" "quit") :click :run run)
    (let* ((buttons (native run '("main" "confirm") :container))
           (yes (and buttons (iup:iup-get-child buttons 0))))
      (ok yes)
      (when yes
        (fire yes "ACTION")
        (ui:ui-run-step run)))
    (ok (search "answer=YES" (status run)) "the button's ACTION is :button with its label")
    (ok (null (native run '("main" "confirm"))))
    ;; the close box of an alert is its :on-close
    (ui:ui-act '("tray" "tray-menu" "quit") :click :run run)
    (ok (eql iup:+iup-ignore+ (fire (native run '("main" "confirm")) "CLOSE_CB")))
    (ui:ui-run-step run)
    (ok (search "answer=NO" (status run)))
    (ok (null (native run '("main" "confirm"))))))

(deftest chooser-answered-by-key-path
  (with-iup-run (run (windows-program))
    (ui:ui-act '("main" "bar" "file" "open") :click :run run)
    (ok (equal "filedlg" (native-class run '("main" "chooser"))))
    (ok (equal "OPEN" (attr run '("main" "chooser") "DIALOGTYPE")))
    (ok (equal "Open" (attr run '("main" "chooser") "TITLE")))
    (ok (equal "YES" (attr run '("main" "chooser") "MULTIPLEFILES")))
    (ok (equal "Lisp|*.lisp;*.asd|" (attr run '("main" "chooser") "EXTFILTER")))
    (pump run 0.3)
    (ok (null (probe-chooser-calls (ui:ui-run-backend run)))
        "native-dialogs NIL: IUP-CHOOSE-FILES is not called")
    (ok (native run '("main" "chooser")) "the chooser waits")
    (ui:ui-act '("main" "chooser") :choose :value '("/tmp/a.lisp" "/tmp/b.asd") :run run)
    (ok (search "files=2" (status run)))
    (ok (null (native run '("main" "chooser"))) "the chooser is gone")
    ;; and cancelled
    (ui:ui-act '("main" "bar" "file" "open") :click :run run)
    (ok (native run '("main" "chooser")))
    (ui:ui-act '("main" "chooser") :cancel :run run)
    (ok (null (native run '("main" "chooser"))))
    (ok (search "files=2" (status run)) "a cancel changes nothing")))

(deftest chooser-opens-the-dialog-after-the-commit
  (let ((backend (make-backend :native-dialogs t
                               :chooser-answer '("/tmp/a.lisp" "/tmp/b.asd"))))
    (with-iup-run (run (windows-program) :backend backend)
      (ok (eq t (getf (ui:backend-capabilities backend) :native-file-dialog)))
      (ui:ui-act '("main" "bar" "file" "open") :click :run run)
      (ok (null (probe-chooser-calls backend))
          "not inside the batch that mounted the chooser")
      (ok (pump-until run (lambda () (search "files=2" (status run))) :timeout 10)
          "the answer of IUP-CHOOSE-FILES arrives as :choose")
      (ok (equal '((:depth 0 :class "filedlg")) (probe-chooser-calls backend))
          "called once, with the filedlg, outside every op and commit")
      (ok (null (native run '("main" "chooser"))) "the chooser is gone")
      (pump run 0.2)
      (ok (= 1 (length (probe-chooser-calls backend))) "and it is not asked again"))))

(deftest chooser-cancelled-in-the-dialog
  (let ((backend (make-backend :native-dialogs t :chooser-answer nil)))
    (with-iup-run (run (windows-program) :backend backend)
      (ui:ui-act '("main" "bar" "file" "open") :click :run run)
      (ok (pump-until run (lambda () (and (probe-chooser-calls backend)
                                          (null (native run '("main" "chooser")))))
                      :timeout 10)
          "NIL from IUP-CHOOSE-FILES is :cancel: the program takes the chooser out")
      (ok (search "files=0" (status run)))
      (ok (= 1 (length (probe-chooser-calls backend)))))))
