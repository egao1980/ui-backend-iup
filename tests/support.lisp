(in-package #:ui-backend-iup/tests)

;;; ---- Where the windows go: on Windows the suite runs on a private desktop ----

(defun private-desktops-p ()
  "True where cl-stack-accesskit/desktop has its functions: Windows, SBCL."
  (fboundp 'cl-stack-accesskit.desktop:run-on-private-desktop))

(defun on-private-desktop-p ()
  (handler-case (cl-stack-accesskit.desktop:require-private-desktop)
    (cl-stack-accesskit.desktop:private-desktop-error () nil)))

(defun check-desktop ()
  "An error before a test makes an IUP window on the desktop of the person at the
machine, a REPL included. Off Windows there is nothing to check."
  (when (private-desktops-p)
    (cl-stack-accesskit.desktop:require-private-desktop)))

(defun run-tests-apart ()
  "The body of the test-op -> true when every test passed. On Windows the tests run in
a second Lisp on a private desktop, while the front of this one is watched: a window of
the run that comes there ends it."
  (if (or (not (private-desktops-p)) (on-private-desktop-p))
      (and (rove:run "ui-backend-iup/tests") t)
      (cl-stack-accesskit.desktop:private-desktop-value
       "(run-tests-apart)" :systems '("ui-backend-iup/tests") :package '#:ui-backend-iup/tests
       :timeout 1800)))

;;; Shared helpers. Brief: cl-stack docs/capabilities/ui.md, "ui-backend-iup
;;; contract". Only exported names are used: ui-protocol 0.3.0, its headless
;;; backend and gallery, ui-backend-iup, cl-stack-iup and cl-stack-iup.ffi.

;;; ---- Time ----

(defun now ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun wait-until (predicate &key (timeout 5))
  "Poll PREDICATE every 10 ms -> its true value, or NIL after TIMEOUT seconds."
  (let ((deadline (+ (now) timeout)))
    (loop
      (let ((value (funcall predicate)))
        (when value (return value)))
      (when (> (now) deadline) (return nil))
      (sleep 0.01))))

;;; ---- The watchdog: every test runs under it ----

(defparameter *watchdog-seconds* 120
  "A test that takes longer is interrupted with TEST-TIMEOUT.")

(define-condition test-timeout (error)
  ((seconds :initarg :seconds :reader test-timeout-seconds))
  (:report (lambda (c stream)
             (format stream "the test did not end within ~D seconds"
                     (test-timeout-seconds c)))))

(fx:deffixture watchdog ()
  "Interrupts the test thread after *WATCHDOG-SECONDS*; afterwards closes an
IUP a failed test left open, so the next test starts clean."
  (let* ((test-thread (bt:current-thread))
         (seconds *watchdog-seconds*)
         (done nil)
         (thread (bt:make-thread
                  (lambda ()
                    (unless (wait-until (lambda () done) :timeout seconds)
                      (bt:interrupt-thread
                       test-thread
                       (lambda () (error 'test-timeout :seconds seconds)))))
                  :name "ui-backend-iup test watchdog")))
    (fx:yield)
    (setf done t)
    (bt:join-thread thread)
    (cl-stack-iup:close-iup)))

(fx:use-fixtures :each watchdog)

;;; ---- The backend under test, with three public seams specialised ----

(defclass probe-backend (backend:iup-backend)
  ((sets :initform nil :accessor probe-sets
         :documentation "(handle prop value) of each BACKEND-SET, newest first.")
   (depth :initform 0 :accessor probe-op-depth
          :documentation "> 0 while an op or BACKEND-COMMIT is running.")
   (chooser-calls :initform nil :accessor probe-chooser-calls
                  :documentation "(:depth n :class iup-class) per IUP-CHOOSE-FILES call.")
   (opened :initform nil :accessor probe-opened
           :documentation "The addresses a link was to open, oldest first.")
   (popups :initform nil :accessor probe-popups
           :documentation "The menus that were to pop up, oldest first.")
   (chooser-answer :initarg :chooser-answer :initform nil :reader probe-chooser-answer)
   (fail-classes :initarg :fail-classes :initform nil :reader probe-fail-classes
                 :documentation "Node class names whose IUP class does not exist."))
  (:documentation "IUP-BACKEND that records its BACKEND-SET calls, answers the file
dialog itself and can make IupCreate fail for some node classes."))

(defmethod ui:backend-set :before ((b probe-backend) handle prop value node)
  (declare (ignore node))
  (push (list handle prop value) (probe-sets b)))

(macrolet ((counted (name &rest lambda-list)
             `(defmethod ,name :around ((b probe-backend) ,@lambda-list)
                (declare (ignorable ,@lambda-list))
                (incf (probe-op-depth b))
                (unwind-protect (call-next-method)
                  (decf (probe-op-depth b))))))
  (counted ui:backend-create handle node props)
  (counted ui:backend-set handle prop value node)
  (counted ui:backend-insert parent handle index)
  (counted ui:backend-remove parent handle)
  (counted ui:backend-destroy handle)
  (counted ui:backend-commit))

(defmethod backend:iup-choose-files ((b probe-backend) handle)
  (push (list :depth (probe-op-depth b) :class (iup:iup-get-class-name handle))
        (probe-chooser-calls b))
  (probe-chooser-answer b))

(defmethod backend:iup-open-url ((b probe-backend) url)
  (setf (probe-opened b) (append (probe-opened b) (list url))))

(defmethod backend:iup-popup-menu ((b probe-backend) menu x y)
  (declare (ignore x y))
  (setf (probe-popups b) (append (probe-popups b) (list menu))))

(defmethod backend:iup-control-class ((b probe-backend) node)
  (if (member (class-name (class-of node)) (probe-fail-classes b))
      "no-such-iup-class"
      (call-next-method)))

(defun make-backend (&rest initargs)
  "A PROBE-BACKEND that shows nothing and opens no OS dialog unless INITARGS say so."
  (check-desktop)
  (apply #'make-instance 'probe-backend
         (append initargs (list :show nil :native-dialogs nil))))

(defun sets-of (run key-path prop)
  "The values BACKEND-SET wrote to PROP of the node at KEY-PATH, oldest first."
  (let ((handle (ui:ui-handle run key-path)))
    (reverse (loop for (h p value) in (probe-sets (ui:ui-run-backend run))
                   when (and (eql h handle) (eq p prop))
                     collect value))))

;;; ---- Runs ----

(defvar *run-counter* 0)

(defun unique-name (prefix)
  "A run name no other test uses."
  (format nil "iup-~A-~D-~D" prefix (get-universal-time) (incf *run-counter*)))

(defun use-placeholder (condition)
  (let ((restart (find-restart 'ui:use-placeholder condition)))
    (when restart (invoke-restart restart))))

(defun call-with-iup-run (function program &key backend (access :act) (unsupported :placeholder))
  "A driven run of PROGRAM on IUP: this thread is the UI thread and no main loop
runs. FUNCTION gets the run. The run is stopped and IUP closed on every exit
path. UNSUPPORTED :placeholder answers UI-UNSUPPORTED-NODE with USE-PLACEHOLDER;
NIL leaves it to the caller."
  (let* ((backend (or backend (make-backend)))
         (run (ui:make-ui-run program backend :name (unique-name "run") :agent-access access)))
    (unwind-protect
         (flet ((body ()
                  (ui:ui-run-start run)
                  (funcall function run)))
           (if (eq unsupported :placeholder)
               (handler-bind ((ui:ui-unsupported-node #'use-placeholder))
                 (body))
               (body)))
      (when (ui:ui-run-live-p run)
        (ignore-errors (ui:ui-stop run)))
      (ignore-errors (ui:backend-stop backend)))))

(defmacro with-iup-run ((run program &rest keys) &body body)
  "BODY with RUN bound to a driven IUP run of PROGRAM (CALL-WITH-IUP-RUN's KEYS)."
  `(call-with-iup-run (lambda (,run) (declare (ignorable ,run)) ,@body) ,program ,@keys))

(defparameter +refused+ '(ui:chart canvas:chart ui:drawing-view)
  "What the IUP backend does not show: the headless twin refuses the same.")

(defun call-with-headless-run (function program &key (access :act))
  "The headless twin: PROGRAM on a HEADLESS-BACKEND that refuses +REFUSED+, with
USE-PLACEHOLDER. Stopped on every exit path."
  (handler-bind ((ui:ui-unsupported-node #'use-placeholder))
    (let ((run (headless:make-headless-ui
                program
                :backend (make-instance 'headless:headless-backend :refuse +refused+)
                :name (unique-name "headless") :agent-access access)))
      (unwind-protect (funcall function run)
        (ignore-errors (ui:ui-stop run))))))

(defmacro with-headless-run ((run program &rest keys) &body body)
  `(call-with-headless-run (lambda (,run) (declare (ignorable ,run)) ,@body) ,program ,@keys))

(defun call-with-backend-bound (run thunk)
  (let ((ui:*ui* run)
        (ui:*ui-backend* (ui:ui-run-backend run)))
    (funcall thunk)))

(defun pump (run &optional (seconds 0.05))
  "UI thread: let the run and IUP work for SECONDS (batches, then IUP events)."
  (let ((backend (ui:ui-run-backend run))
        (deadline (+ (now) seconds)))
    (loop
      (ui:ui-run-step run)
      (let ((left (- deadline (now))))
        (when (or (<= left 0) (not (ui:ui-run-live-p run)))
          (return))
        (call-with-backend-bound
         run (lambda () (ui:backend-wait backend run (min left 0.02))))))))

(defun pump-until (run predicate &key (timeout 10))
  "UI thread: PUMP until PREDICATE is true -> its value; NIL after TIMEOUT seconds
or when the run ended."
  (let ((backend (ui:ui-run-backend run))
        (deadline (+ (now) timeout)))
    (loop
      (ui:ui-run-step run)
      (let ((value (funcall predicate)))
        (when value (return value)))
      (when (or (> (now) deadline) (not (ui:ui-run-live-p run)))
        (return nil))
      (call-with-backend-bound
       run (lambda () (ui:backend-wait backend run 0.02))))))

(defun tree-text (run)
  "The tree of RUN as text, without the carets: a field nobody touched has its caret at the
start on IUP, and the headless twin tells none."
  (let ((text (ui:ui-tree-text (ui:ui-tree :run run))))
    (flet ((cut (before after)
             ;; BEFORE, digits and AFTER leave the text
             (loop with from = 0
                   for start = (search before text :start2 from)
                   while start
                   do (let* ((digits (+ start (length before)))
                             (end (or (position-if-not #'digit-char-p text :start digits)
                                      (length text)))
                             (next (min (length text) (+ end (length after)))))
                        (if (string= after (subseq text end next))
                            (setf text (concatenate 'string (subseq text 0 start)
                                                    (and (string= after ", ") "(")
                                                    (subseq text next)))
                            (setf from digits))))))
      (cut " (caret " ")")
      (cut "(caret " ", ")
      (cut ", caret " ""))
    text))

(defun call-in-thread (thunk)
  "Call THUNK on a new thread -> (values result condition)."
  (let* ((result nil)
         (condition nil)
         (thread (bt:make-thread
                  (lambda ()
                    (handler-case (setf result (funcall thunk))
                      (error (c) (setf condition c))))
                  :name "ui-backend-iup test helper")))
    (bt:join-thread thread)
    (values result condition)))

;;; ---- A run blocked in the IUP main loop ----

(defun call-in-loop (program driver &key backend (access :act) (timeout 30))
  "RUN-UI of PROGRAM on this thread (IUP's main loop). Once the run is live,
DRIVER is called with it on a second thread; when DRIVER returns the run is
stopped if it still lives. -> (values model result status seconds): MODEL what
RUN-UI returned, RESULT what DRIVER returned (the condition for :error), STATUS
:ok, :error, :not-started, or :timeout when the loop had to be ended with
BACKEND-QUIT after TIMEOUT seconds; SECONDS the time RUN-UI took."
  (let* ((backend (or backend (make-backend)))
         (name (unique-name "loop"))
         (lock (bt:make-lock "call-in-loop"))
         (returned nil) (result nil) (status nil)
         (started (now))
         (model nil))
    (flet ((returned-p () (bt:with-lock-held (lock) returned))
           (finish (r s) (bt:with-lock-held (lock) (unless status (setf result r status s)))))
      (let ((driver-thread
              (bt:make-thread
               (lambda ()
                 (let ((run (wait-until (lambda ()
                                          (or (returned-p)
                                              (let ((r (ui:find-ui-run name)))
                                                (and r (ui:ui-run-live-p r) r))))
                                        :timeout 10)))
                   (if (typep run 'ui:ui-run)
                       (unwind-protect
                            (handler-case (finish (funcall driver run) :ok)
                              (error (c) (finish c :error)))
                         (when (ui:ui-run-live-p run)
                           (ignore-errors (ui:ui-stop run))))
                       (finish nil :not-started))))
               :name "ui-backend-iup test driver"))
            (timer-thread
              (bt:make-thread
               (lambda ()
                 (unless (wait-until #'returned-p :timeout timeout)
                   (bt:with-lock-held (lock) (setf status :timeout))
                   (ignore-errors (ui:backend-quit backend))))
               :name "ui-backend-iup test loop timer")))
        (unwind-protect
             (setf model (handler-bind ((ui:ui-unsupported-node #'use-placeholder))
                           (ui:run-ui program :backend backend :name name :agent-access access)))
          (bt:with-lock-held (lock) (setf returned t))
          (unless (wait-until (lambda () (not (bt:thread-alive-p driver-thread))) :timeout 10)
            (ignore-errors (bt:destroy-thread driver-thread)))
          (bt:join-thread timer-thread))
        (values model result (bt:with-lock-held (lock) status) (- (now) started))))))

;;; ---- Native state, read through cl-stack-iup.ffi ----

(defun native (run key-path &optional (part :control))
  "The Ihandle* of PART of the node at KEY-PATH, or NIL."
  (backend:iup-native-handle run key-path :part part))

(defun attr (run key-path name &optional (part :control))
  "The IUP attribute NAME of that element: a string, NIL when unset, :no-element
when there is no such element."
  (let ((ih (native run key-path part)))
    (if ih (iup:iup-get-attribute ih name) :no-element)))

(defun int-attr (run key-path name &optional (part :control))
  (let ((ih (native run key-path part)))
    (if ih (iup:iup-get-int ih name) :no-element)))

(defun native-class (run key-path &optional (part :control))
  (let ((ih (native run key-path part)))
    (if ih (iup:iup-get-class-name ih) :no-element)))

(defun same-element-p (a b)
  (and a b (cffi:pointer-eq a b)))

(defun native-children (ih)
  (loop for i below (iup:iup-get-child-count ih)
        collect (iup:iup-get-child ih i)))

(defun child-titles (ih)
  (mapcar (lambda (child) (iup:iup-get-attribute child "TITLE")) (native-children ih)))

(defun str (x)
  (cond ((null x) "")
        ((stringp x) x)
        (t (princ-to-string x))))

(defun unix-lines (string)
  (remove #\Return string))

(defun split (string separator)
  (loop with start = 0
        for end = (position separator string :start start)
        collect (subseq string start end)
        while end
        do (setf start (1+ end))))

(defun ymd (string)
  "(year month day) of an ISO date (2026-12-24) or an IUP one (2026/12/24); NIL
for anything else."
  (and (stringp string)
       (let ((parts (split (substitute #\- #\/ string) #\-)))
         (and (= 3 (length parts))
              (every (lambda (p) (and (plusp (length p)) (every #'digit-char-p p))) parts)
              (mapcar #'parse-integer parts)))))

;;; ---- Native events: the callback IUP holds, called through its pointer ----

(defun callback (ih name)
  (let ((pointer (iup:iup-get-callback ih name)))
    (when (cffi:null-pointer-p pointer)
      (error "no ~A callback on the ~A element" name (iup:iup-get-class-name ih)))
    pointer))

(defun fire (ih name)
  "Call the callback NAME of IH as IUP does: int (*)(Ihandle*) -> its result."
  (cffi:foreign-funcall-pointer (callback ih name) () :pointer ih :int))

(defun fire-i (ih name a)
  (cffi:foreign-funcall-pointer (callback ih name) () :pointer ih :int a :int))

(defun fire-ii (ih name a b)
  (cffi:foreign-funcall-pointer (callback ih name) () :pointer ih :int a :int b :int))

(defun fire-iii (ih name a b c)
  (cffi:foreign-funcall-pointer (callback ih name) () :pointer ih :int a :int b :int c :int))

(defun fire-drop (ih files)
  "DROPFILES_CB once per file, the count running down to 0, as IUP does."
  (loop for file in files
        for left downfrom (1- (length files))
        do (cffi:foreign-funcall-pointer (callback ih "DROPFILES_CB") ()
                                         :pointer ih :string file :int left :int 0 :int 0 :int)))

(defun set-native (run key-path name value)
  (iup:iup-set-str-attribute (native run key-path) name value))

(defun type-text (run key-path text)
  "What typing does: the control holds TEXT, then VALUECHANGED_CB."
  (set-native run key-path "VALUE" text)
  (fire (native run key-path) "VALUECHANGED_CB"))

(defun press-return (run key-path)
  (fire-i (native run key-path) "K_ANY" 13))

(defun click (run key-path)
  (fire (native run key-path) "ACTION"))

(defun set-toggle (run key-path on)
  (set-native run key-path "VALUE" (if on "ON" "OFF"))
  (fire (native run key-path) "VALUECHANGED_CB"))

(defun pick-item (run key-path number)
  "Choose item NUMBER (from 1) of a list."
  (set-native run key-path "VALUE" (princ-to-string number))
  (fire (native run key-path) "VALUECHANGED_CB"))

(defun pick-date (run key-path iup-date)
  (set-native run key-path "VALUE" iup-date)
  (fire (native run key-path) "VALUECHANGED_CB"))

(defun flip-expander (run key-path open)
  (set-native run key-path "STATE" (if open "OPEN" "CLOSE"))
  (fire (native run key-path) "ACTION"))

(defun switch-tab (run key-path position)
  (let ((old (int-attr run key-path "VALUEPOS")))
    (set-native run key-path "VALUEPOS" (princ-to-string position))
    (fire-ii (native run key-path) "TABCHANGEPOS_CB" position old)))

;;; ---- A program that records its messages ----

(defclass recorder ()
  ((view :initarg :view :reader recorder-view
         :documentation "(model) -> the tree; the model is a plist.")
   (fields :initarg :fields :initform nil)
   (accept :initarg :accept :initform t
           :documentation "True: a message (:key value) sets :key in the model.")
   (subscriptions :initarg :subscriptions :initform nil))
  (:documentation "The model is a plist. :LOG holds every message, oldest first. A
message (:key value) also sets :key when ACCEPT is true. :QUIT-NOW returns the
:quit command."))

(defmethod ui:ui-init ((p recorder))
  (values (list* :log nil (copy-list (slot-value p 'fields))) nil))

(defmethod ui:ui-update ((p recorder) model message)
  (let ((model (copy-list model)))
    (setf (getf model :log) (append (getf model :log) (list message)))
    (when (and (slot-value p 'accept)
               (consp message) (keywordp (first message)) (consp (rest message)))
      (setf (getf model (first message)) (second message)))
    (values model (and (eq message :quit-now) :quit))))

(defmethod ui:ui-view ((p recorder) model)
  (funcall (recorder-view p) model))

(defmethod ui:ui-subscriptions ((p recorder) model)
  (let ((subscriptions (slot-value p 'subscriptions)))
    (and subscriptions (funcall subscriptions model))))

(defun messages (run)
  "The messages the run's RECORDER got, oldest first."
  (getf (ui:ui-model run) :log))

;;; ---- The sink: every class the backend shows ----

(defparameter +people+
  '((:name "Ada" :age 36) (:name "Bob" :age 25) (:name "Cy" :age 41)))

(defun sink-view (model)
  (list
   (ui:window
    (list (ui:menu-bar
           (list (ui:menu "File"
                          (list (ui:menu-item "Open..." :key "open" :shortcut "Ctrl+o"
                                                        :on-click :open)
                                (ui:menu-separator :key "sep")
                                (ui:menu-item "Wrap" :key "wrap" :checked t :on-click :wrap)
                                (ui:menu-item "Plain" :key "plain" :on-click :plain))
                          :key "file"))
           :key "bar")
          (ui:text "Hello" :key "text")
          (ui:badge "ok" :key "badge" :status :ok)
          (ui:button "Go" :key "go" :on-click :go)
          (ui:button "Never" :key "disabled" :on-click :never :enabled nil)
          (ui:text "ghost" :key "hidden" :visible nil)
          (ui:text (format nil "log ~D" (length (getf model :log))) :key "status")
          (ui:stack (list (ui:text "a" :key "a") (ui:text "b" :key "b"))
                    :key "row" :direction :horizontal)
          (ui:grid (list (ui:text "1" :key "1") (ui:text "2" :key "2") (ui:text "3" :key "3"))
                   :key "grid" :columns 3)
          (ui:card (list (ui:text "in card" :key "t")) :key "card" :title "Card" :footer "Foot")
          (ui:fieldset (list (ui:text "in set" :key "t")) :key "set" :legend "Legend")
          (ui:details "More" (list (ui:text "inside" :key "t"))
                      :key "more" :open (getf model :open) :on-toggle :open)
          (ui:tabs '(("one" . "One") ("two" . "Two"))
                   :key "tabs" :active (getf model :tab "one") :on-select :tab
                   :content (if (equal (getf model :tab "one") "one")
                                (ui:text "first" :key "first")
                                (ui:text "second" :key "second")))
          (ui:code-block (format nil "(a)~%(b)") :key "code")
          (ui:kv-list '(("Name" . "Ada") ("Age" . "36")) :key "kv")
          (ui:table +people+
                    (list (canvas:column "Name" :name :name "name" :sortable t)
                          (canvas:column "Age" :age :name "age" :sortable t))
                    :key "table" :sort (getf model :sort) :page (getf model :page 1)
                    :page-size 2 :on-sort :sort :on-page :page :on-activate :pick)
          (ui:form (list (ui:text-input "name" :key "name" :label "Name"
                                               :value (getf model :name)
                                               :on-change :name :on-submit :entered)
                         (ui:textarea "notes" :key "notes" :value (getf model :notes)
                                              :on-change :notes)
                         (ui:number-input "age" :key "age" :label "Age"
                                                :value (getf model :age) :on-change :age)
                         (ui:date-input "day" :key "day" :value (getf model :day "2026-12-24")
                                              :on-change :day)
                         (ui:checkbox "news" :key "news" :label "Newsletter"
                                             :checked (getf model :news) :on-change :news)
                         (ui:select-input "size" '(("s" . "Small") ("l" . "Large"))
                                          :key "size" :value (getf model :size "l")
                                          :on-change :size)
                         (ui:submit-button "Save" :key "save"))
                   :key "form" :on-submit :save))
    :key "w" :title "Sink" :on-resize :resized :on-focus :focused :on-drop :dropped
    :on-close :closing)
   (ui:tray :key "tray" :tooltip "Sink" :on-click :tray
            :menu (ui:menu "Tray" (list (ui:menu-item "Quit" :key "quit" :on-click :tray-quit))
                           :key "tray-menu"))))

(defun sink (&key (accept t))
  (make-instance 'recorder :view #'sink-view :accept accept))

(defun small-view (model)
  "One window: a text that counts the messages, a button, a text input."
  (ui:window (list (ui:text (format nil "log ~D" (length (getf model :log))) :key "status")
                   (ui:button "Go" :key "go" :on-click :go)
                   (ui:text-input "name" :key "name" :value (getf model :name) :on-change :name))
             :key "w" :title "Small"))

(defun small (&rest initargs)
  (apply #'make-instance 'recorder :view #'small-view initargs))
