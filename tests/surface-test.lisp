(in-package #:ui-backend-iup/tests)

;;; surface-test: the class, its options, capabilities, BACKEND-SUPPORTS-P, the
;;; thread predicates, IUP-NATIVE-HANDLE, start and stop.
;;; Brief: "ui-backend-iup contract", API, Mapping, Loop and threads.

(defparameter +shown-classes+
  '(ui:window ui:stack ui:grid ui:card ui:fieldset ui:details ui:tabs ui:form ui:text
    ui:badge ui:code-block ui:kv-list ui:table ui:button ui:submit-button ui:text-input
    ui:textarea ui:number-input ui:date-input ui:checkbox ui:select-input ui:menu-bar
    ui:menu ui:menu-item ui:menu-separator ui:dialog ui:alert ui:file-chooser ui:tray
    ui:heading ui:separator ui:progress ui:image ui:icon ui:link ui:item-list ui:toolbar
    ui:status-bar ui:scroll ui:split ui:slider ui:switch ui:radio-group ui:popover
    ui:listbox ui:option ui:tree ui:tree-item ui:combobox
    canvas:stack canvas:grid canvas:card canvas:fieldset canvas:details canvas:tabs
    canvas:form canvas:badge canvas:code-block canvas:kv-list canvas:table
    canvas:submit-button canvas:text-input canvas:textarea canvas:number-input
    canvas:date-input canvas:checkbox canvas:select-input
    canvas:heading canvas:separator canvas:progress canvas:image canvas:icon canvas:link
    canvas:item-list canvas:toolbar canvas:status-bar canvas:scroll canvas:split
    canvas:slider canvas:switch canvas:radio-group)
  "Every class the mapping table names, and the canvas class of the same name.")

(defparameter +refused-classes+
  '(ui:chart canvas:chart ui:drawing-view canvas:file-input canvas:live-region
    ui:ui-node canvas:component cons)
  "Everything else.")

(deftest backend-class-and-options
  (ok (subtypep 'backend:iup-backend 'ui:ui-backend))
  (let ((b (backend:make-iup-backend)))
    (ok (typep b 'backend:iup-backend))
    (ok (eq t (backend:iup-backend-show b)) "windows are shown by default")
    (ok (backend:iup-backend-native-dialogs-p b) "and so is the OS file dialog"))
  (let ((b (backend:make-iup-backend :show nil)))
    (ok (null (backend:iup-backend-show b)))
    (ok (not (backend:iup-backend-native-dialogs-p b)) "native-dialogs follows show"))
  (let ((b (backend:make-iup-backend :show :inactive)))
    (ok (eq :inactive (backend:iup-backend-show b)))
    (ok (backend:iup-backend-native-dialogs-p b)))
  (ok (backend:iup-backend-native-dialogs-p
       (backend:make-iup-backend :show nil :native-dialogs t)))
  (ok (not (backend:iup-backend-native-dialogs-p
            (backend:make-iup-backend :show t :native-dialogs nil))))
  (let ((b (make-instance 'backend:iup-backend :show nil :native-dialogs nil)))
    (ok (null (backend:iup-backend-show b)) "the class takes the same initargs"))
  (ok (zerop (iup:iup-is-opened)) "making a backend does not open IUP"))

(deftest capabilities
  (let ((quiet (ui:backend-capabilities (backend:make-iup-backend :show nil)))
        (native (ui:backend-capabilities (backend:make-iup-backend :show nil :native-dialogs t))))
    (ok (eq t (getf quiet :multiple-windows)))
    (ok (eq t (getf quiet :tray)))
    (ok (null (getf quiet :native-file-dialog)))
    (ok (eq t (getf native :native-file-dialog)))
    (dolist (present '(:tooltip :context-menu :popover :drag-and-drop))
      (ok (eq t (getf quiet present)) (format nil "~S" present)))
    (dolist (absent '(:native-alert :raw-html :capture))
      (ok (null (getf native absent)) (format nil "no ~S" absent)))))

(deftest supports-the-mapped-classes
  (let ((b (backend:make-iup-backend :show nil)))
    (dolist (class +shown-classes+)
      (ok (ui:backend-supports-p b class) (format nil "~S is shown" class)))
    (dolist (class +refused-classes+)
      (ok (not (ui:backend-supports-p b class)) (format nil "~S is not" class)))))

(deftest control-class-is-generic
  (let ((b (backend:make-iup-backend :show nil)))
    (ok (typep #'backend:iup-control-class 'generic-function))
    (ok (equal "button" (backend:iup-control-class b (ui:button "Go"))))
    (ok (equal "label" (backend:iup-control-class b (ui:text "Hello"))))
    (ok (equal "vbox" (backend:iup-control-class b (ui:stack (list (ui:text "a"))))))
    (ok (equal "hbox" (backend:iup-control-class
                       b (ui:stack (list (ui:text "a")) :direction :horizontal))))
    (ok (equal "toggle" (backend:iup-control-class b (ui:checkbox "news"))))
    (ok (equal "dialog" (backend:iup-control-class b (ui:window (list (ui:text "a"))))))
    (ok (null (backend:iup-control-class b (ui:drawing-view))) "NIL for a node it does not show")))

(deftest thread-predicates
  (let ((b (backend:make-iup-backend :show nil)))
    (ok (eq #+darwin t #-darwin nil (ui:backend-requires-main-thread-p b))
        "the main thread is required on macOS only"))
  (with-iup-run (run (small))
    (let ((b (ui:ui-run-backend run)))
      (ok (ui:backend-ui-thread-p b) "the thread of BACKEND-START is the UI thread")
      (ok (eq (bt:current-thread) (ui:ui-run-ui-thread run)))
      (multiple-value-bind (result condition)
          (call-in-thread (lambda () (if (ui:backend-ui-thread-p b) :ui-thread :other)))
        (ok (null condition))
        (ok (eq :other result) "another thread is not")))))

(deftest start-opens-and-stop-closes-iup
  (let ((backend (make-backend)))
    (with-iup-run (run (small) :backend backend)
      (ok (plusp (iup:iup-is-opened)) "BACKEND-START opened IUP")
      (ok (eq :running (ui:ui-run-state run))))
    (ok (zerop (iup:iup-is-opened)) "BACKEND-STOP closed it")
    (ok (progn (ui:backend-stop backend) t) "a second BACKEND-STOP does nothing")
    (ok (zerop (iup:iup-is-opened)))))

(deftest one-started-backend-per-process
  (with-iup-run (run (small))
    (let* ((second (make-backend))
           (other (ui:make-ui-run (small) second :name (unique-name "second"))))
      (ok (signals (ui:ui-run-start other) 'ui:ui-error)
          "BACKEND-START while another IUP-BACKEND is started")
      (ok (not (ui:ui-run-live-p other)))
      (ok (equal "Small" (attr run '("w") "TITLE")) "the first run is untouched"))))

(deftest native-handle
  (with-iup-run (run (sink))
    (ok (cffi:pointerp (native run '("w"))))
    (ok (not (cffi:null-pointer-p (native run '("w" "go")))))
    (ok (same-element-p (native run '("w" "go"))
                        (backend:iup-native-handle run '("w" "go")))
        ":control is the default part")
    (ok (null (native run '("w" "nope"))) "NIL where no node is mounted")
    (ok (null (native run '("w" "go") :label)) "NIL for a part the node does not have")
    (ok (null (native run '("w" "go") :container)))
    (ok (same-element-p (native run '("w" "go")) (native run '("w" "go") :outer))
        "with no label the control is the outer element")
    (multiple-value-bind (result condition)
        (call-in-thread (lambda () (backend:iup-native-handle run '("w"))))
      (ok (null result))
      (ok (typep condition 'ui:ui-wrong-thread) "UI thread only")
      (ok (and (typep condition 'ui:ui-wrong-thread)
               (eq 'backend:iup-native-handle (ui:ui-error-operation condition)))))))

(deftest capture-is-refused
  (with-iup-run (run (small))
    (let ((condition (handler-case (progn (ui:ui-capture '("w") :run run) nil)
                       (ui:ui-not-actionable (c) c))))
      (ok (typep condition 'ui:ui-not-actionable))
      (ok (and condition (eq :unsupported (ui:ui-error-reason condition)))
          "no :capture capability: IUP has no screenshot call"))))
