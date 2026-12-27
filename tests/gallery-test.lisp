(in-package #:ui-backend-iup/tests)

;;; gallery-test: the probes. Every gallery program runs on IUP and on the
;;; headless backend, step by step through GALLERY-AGENT-SCRIPT; after each
;;; commit the native tree, read through cl-stack-iup.ffi, is compared with
;;; the headless snapshot. Brief: "ui-backend-iup contract", Probes.

;;; ---- The comparison: a headless snapshot against IUP ----

(defvar *mismatches* nil "(key-path what :expected e :found f), newest first.")

(defun expect (path what expected found)
  (unless (equal expected found)
    (push (list path what :expected expected :found found) *mismatches*)))

(defun ui-class (class)
  "The ui-protocol class a snapshot's class stands for (a canvas class of the
same name is shown the same way)."
  (or (find-symbol (symbol-name class) '#:ui-protocol) class))

(defun prop (props key)
  (cdr (assoc key props)))

(defparameter +own-elements+ '(ui:menu-bar ui:dialog ui:alert ui:file-chooser ui:popover)
  "Children that are not in the parent's container.")

(defparameter +containers+
  '(ui:window ui:stack ui:grid ui:card ui:fieldset ui:details ui:tabs ui:form ui:menu-bar
    ui:menu ui:dialog ui:popover ui:toolbar ui:status-bar ui:scroll))

(defparameter +inputs+
  '(ui:button ui:submit-button ui:text-input ui:textarea ui:number-input ui:date-input
    ui:checkbox ui:select-input ui:slider ui:switch ui:listbox ui:tree ui:combobox))

(defparameter +in-flow+
  '(ui:stack ui:grid ui:card ui:fieldset ui:details ui:tabs ui:form ui:text ui:badge
    ui:code-block ui:kv-list ui:table ui:button ui:submit-button ui:text-input ui:textarea
    ui:number-input ui:date-input ui:checkbox ui:select-input ui:heading ui:separator
    ui:progress ui:image ui:icon ui:link ui:item-list ui:toolbar ui:status-bar ui:scroll
    ui:split ui:slider ui:switch ui:radio-group ui:listbox ui:tree ui:combobox))

(defun in-flow (children &optional class)
  (remove-if (lambda (child)
               (or (member (ui-class (first child)) +own-elements+)
                   ;; a menu of a window is a context menu
                   (and (eq class 'ui:window) (eq 'ui:menu (ui-class (first child))))))
             children))

(defun expected-control-class (class props parent-class)
  (case class
    (ui:window "dialog")
    (ui:stack (if (eq (prop props :direction) :horizontal) "hbox" "vbox"))
    (ui:grid "gridbox")
    ((ui:card ui:fieldset) "frame")
    (ui:details "expander")
    (ui:tabs "tabs")
    (ui:form "vbox")
    ((ui:text ui:badge) "label")
    (ui:code-block "text")
    (ui:kv-list "gridbox")
    (ui:table "table")
    ((ui:button ui:submit-button) "button")
    ((ui:text-input ui:textarea ui:number-input) "text")
    (ui:date-input "datepick")
    (ui:checkbox "toggle")
    (ui:select-input "list")
    ((ui:heading ui:separator ui:image ui:icon) "label")
    (ui:progress "progressbar")
    (ui:link "link")
    (ui:item-list "vbox")
    (ui:toolbar (if (eq (prop props :orientation) :vertical) "vbox" "hbox"))
    (ui:status-bar "hbox")
    (ui:scroll "scrollbox")
    (ui:split "split")
    (ui:slider "val")
    (ui:switch "toggle")
    (ui:radio-group "radio")
    ((ui:listbox ui:combobox) "list")
    (ui:tree "tree")
    (ui:popover "dialog")
    (ui:menu-bar "menu")
    (ui:menu (if (member parent-class '(ui:tray ui:window)) "menu" "submenu"))
    (ui:menu-item "menuitem")
    (ui:menu-separator "menuseparator")
    ((ui:dialog ui:alert) "dialog")
    (ui:file-chooser "filedlg")
    (ui:tray "tray")))

(defun option-value (option) (if (consp option) (car option) option))
(defun option-label (option) (if (consp option) (cdr option) option))

(defun ext-filter (filters)
  "((\"Lisp\" \"*.lisp\" \"*.asd\")) -> \"Lisp|*.lisp;*.asd|\""
  (format nil "~:{~A|~@{~A~^;~}|~}" filters))

(defun probe-props (run class props path control parent-class)
  (flet ((a (name) (iup:iup-get-attribute control name))
         (n (name) (iup:iup-get-int control name)))
    (flet ((title (expected) (expect path "TITLE" (str expected) (str (a "TITLE"))))
           (value (expected) (expect path "VALUE" (str expected) (unix-lines (str (a "VALUE"))))))
      (case class
        ((ui:window ui:dialog ui:card) (when (prop props :title) (title (prop props :title))))
        (ui:fieldset (when (prop props :legend) (title (prop props :legend))))
        (ui:text (title (prop props :string)))
        (ui:badge (title (prop props :text)))
        ((ui:button ui:submit-button) (title (prop props :label)))
        (ui:details
         (title (prop props :summary))
         (expect path "STATE" (if (prop props :open) "OPEN" "CLOSE") (a "STATE")))
        (ui:tabs
         (let ((tabs (prop props :tabs)))
           (expect path "COUNT" (length tabs) (n "COUNT"))
           (loop for (nil . label) in tabs
                 for i from 0
                 for name = (format nil "TABTITLE~D" i)
                 do (expect path name label (a name)))
           (expect path "VALUEPOS"
                   (position (prop props :active) tabs :key #'car :test #'equal)
                   (n "VALUEPOS"))))
        (ui:code-block (value (prop props :text)))
        (ui:heading (title (prop props :text)))
        (ui:link (title (prop props :label)))
        (ui:image (title (prop props :alt)))
        (ui:slider (expect path "VALUE" (float (or (prop props :value) (prop props :min) 0) 1d0)
                           (iup:iup-get-double control "VALUE")))
        (ui:switch (value (if (prop props :checked) "ON" "OFF")))
        (ui:progress (expect path "MARQUEE" (null (prop props :value))
                             (equal "YES" (a "MARQUEE"))))
        (ui:kv-list
         (expect path "NUMDIV" 2 (n "NUMDIV"))
         (expect path :labels
                 (loop for (key . value) in (prop props :pairs)
                       collect (str key) collect (str value))
                 (child-titles control)))
        (ui:table
         (let ((columns (prop props :columns))
               (rows (prop props :rows)))
           (expect path "NUMCOL" (length columns) (n "NUMCOL"))
           (expect path "NUMLIN" (length rows) (n "NUMLIN"))
           (loop for column in columns
                 for c from 1
                 for name = (format nil "TITLE~D" c)
                 do (expect path name (getf column :header) (a name)))
           (loop for row in rows
                 for line from 1
                 do (loop for cell in (rest row)
                          for c from 1
                          do (expect path (list :cell line c) (str cell)
                                     (str (iup:iup-get-attribute-id2 control "" line c)))))))
        ((ui:text-input ui:textarea ui:number-input) (value (prop props :value)))
        (ui:date-input
         (when (prop props :value)
           (expect path "VALUE" (ymd (prop props :value)) (ymd (a "VALUE")))))
        (ui:checkbox
         (title (prop props :label))
         (expect path "VALUE" (case (prop props :checked) ((nil) "OFF") (:mixed "NOTDEF") (t "ON")) (a "VALUE")))
        (ui:select-input
         (let ((options (prop props :options)))
           (expect path "COUNT" (length options) (n "COUNT"))
           (loop for option in options
                 for i from 1
                 do (expect path (list :item i) (str (option-label option))
                            (str (a (princ-to-string i)))))
           (expect path "VALUE"
                   (let ((at (position (prop props :value) options
                                       :key #'option-value :test #'equal)))
                     (if at (1+ at) 0))
                   (n "VALUE"))))
        (ui:menu
         (unless (member parent-class '(ui:tray ui:window))
           (title (prop props :label))))
        (ui:menu-item
         (title (if (prop props :shortcut)
                    (format nil "~A~C~A" (prop props :label) #\Tab (prop props :shortcut))
                    (prop props :label)))
         (expect path "VALUE ON" (and (prop props :checked) t) (equal "ON" (a "VALUE"))))
        (ui:alert
         (when (prop props :title) (title (prop props :title)))
         (expect path :text (str (prop props :text)) (str (attr run path "TITLE" :label)))
         (let ((buttons (native run path :container)))
           (expect path :buttons (mapcar (lambda (b) (str (car b))) (prop props :buttons))
                   (and buttons (mapcar #'str (child-titles buttons))))))
        (ui:file-chooser
         (when (member (prop props :mode) '(:open :save))
           (expect path "DIALOGTYPE" (string-upcase (prop props :mode)) (a "DIALOGTYPE")))
         (when (prop props :title) (title (prop props :title)))
         (expect path "MULTIPLEFILES YES" (and (prop props :multiple) t)
                 (equal "YES" (a "MULTIPLEFILES")))
         (when (prop props :filters)
           (expect path "EXTFILTER" (ext-filter (prop props :filters)) (a "EXTFILTER"))))
        (ui:tray
         (when (prop props :tooltip)
           (expect path "TITLE" (prop props :tooltip) (a "TITLE"))))))))

(defun probe-children (run class children path)
  (when (member class +containers+)
    (let ((container (native run path :container))
          (flow (in-flow children class)))
      (if (null container)
          (expect path :container t nil)
          (let ((count (iup:iup-get-child-count container)))
            (expect path :child-count (length flow) count)
            (loop for child in flow
                  for i from 0
                  for outer = (native run (append path (list (second child))) :outer)
                  do (expect path (list :child i (second child)) t
                             (and (< i count)
                                  (same-element-p outer (iup:iup-get-child container i))
                                  t))))))))

(defun probe-node (run snapshot path parent-class)
  "Compare the node SNAPSHOT (class key props children) at PATH, and its subtree."
  (destructuring-bind (class key props children) snapshot
    (declare (ignore key))
    (let ((class (ui-class class))
          (control (native run path)))
      (cond ((member class '(ui:option ui:tree-item))
             ;; a line of the collection above it
             (expect path :element nil (and control t)))
            ((null control)
             (expect path :mounted t nil))
            (t
             (expect path :class (expected-control-class class props parent-class)
                     (iup:iup-get-class-name control))
             (probe-props run class props path control parent-class)
             (when (member class +inputs+)
               (expect path "ACTIVE" (if (prop props :enabled) "YES" "NO")
                       (iup:iup-get-attribute control "ACTIVE")))
             (when (member class +in-flow+)
               (expect path "FLOATING IGNORE" (not (prop props :visible))
                       (equal "IGNORE" (attr run path "FLOATING" :outer))))
             (probe-children run class children path)))
      (dolist (child children)
        (probe-node run child (append path (list (second child))) class)))))

(defun native-mismatches (iup-run headless-run)
  "What differs between IUP's native state and the headless snapshot, oldest first."
  (let ((*mismatches* nil))
    (dolist (root (headless:ui-snapshot headless-run))
      (probe-node iup-run root (list (second root)) nil))
    (expect nil :ui-tree-text (tree-text headless-run) (tree-text iup-run))
    (expect nil :quit (and (headless:ui-quit-p headless-run) t)
            (not (ui:ui-run-live-p iup-run)))
    (reverse *mismatches*)))

;;; ---- The scripts ----

(defun act (run step)
  "UI-ACT for an (:act key-path action [value]) step. A refused action (the
counter's script clicks a disabled button) is skipped, on both backends."
  (destructuring-bind (path action &optional value) (rest step)
    (handler-bind ((ui:ui-not-actionable
                     (lambda (c)
                       (let ((restart (find-restart 'ui:skip-action c)))
                         (when restart (invoke-restart restart))))))
      (ui:ui-act path action :value value :run run))))

(defun headless-step (run step)
  (ecase (first step)
    (:act (act run step))
    (:fire (destructuring-bind (path event &rest payload) (rest step)
             (apply #'headless:ui-fire run path event payload)
             (headless:ui-step run)))
    (:advance (headless:ui-advance run (second step)))))

(defun drag (run from x y to &optional (to-x 2) (to-y 2))
  "What IUP reports when a person drags from X, Y of FROM to TO-X, TO-Y of TO -> true when it
may begin."
  (let ((source (native run from))
        (target (native run to)))
    (when (= iup:+iup-default+ (fire-ii source "DRAGBEGIN_CB" x y))
      (cffi:with-foreign-string (type (attr run from "DRAGTYPES"))
        (let ((size (cffi:foreign-funcall-pointer (callback source "DRAGDATASIZE_CB") ()
                                                  :pointer source :pointer type :int)))
          (cffi:with-foreign-object (data :uint8 size)
            (cffi:foreign-funcall-pointer (callback source "DRAGDATA_CB") ()
                                          :pointer source :pointer type :pointer data :int size :int)
            (cffi:foreign-funcall-pointer (callback target "DROPDATA_CB") ()
                                          :pointer target :pointer type :pointer data :int size
                                          :int to-x :int to-y :int))))
      (fire-i source "DRAGEND_CB" 0)
      (pump run)
      t)))

(defun row-y (run path id)
  "A y in the tree at PATH where the node ID is, or NIL. GTK lays its rows out a moment later."
  (loop repeat 10
        do (loop for y from 1 below 400 by 3
                 when (= id (iup:iup-convert-xy-to-pos (native run path) 40 y))
                   do (return-from row-y y))
           (pump run 0.1)))

(defun nodes-of (run path)
  "(depth kind title) of each node of a tree."
  (loop for i from 0 below (int-attr run path "COUNT")
        collect (flet ((a (name) (attr run path (format nil "~A~D" name i))))
                  (list (parse-integer (a "DEPTH")) (a "KIND") (a "TITLE")))))

(defun drop-on-archive (run)
  "The drag of the gallery's :selection: the first file to the folder Archive."
  (let ((tree '("main" "folders")))
    (drag run '("main" "files") 4 4 tree 40
          (row-y run tree (position "Archive" (nodes-of run tree)
                                    :key #'third :test #'equal)))))

(defun iup-step (run step expected-text changes-p)
  "STEP on the IUP run. EXPECTED-TEXT: UI-TREE-TEXT of the headless twin after
the step; CHANGES-P: whether the step changed it."
  (ecase (first step)
    (:act (act run step))
    (:fire
     (destructuring-bind (path event &rest payload) (rest step)
       (if (null path)
           (apply #'ui:ui-dispatch run 0 event payload)
           (let ((window (native run path)))
             (ecase event
               (:resize (fire-ii window "RESIZE_CB" (first payload) (second payload)))
               (:focus (fire-i window "FOCUS_CB" (if (first payload) 1 0)))
               (:drop (if window
                          (fire-drop window (first payload))
                          (drop-on-archive run))))))
       (ui:ui-run-step run)))
    (:advance
     ;; real time: until the timers brought the tree where the virtual clock
     ;; brought the twin; when nothing is due, long enough to see nothing fire
     (if changes-p
         (pump-until run (lambda () (equal expected-text (tree-text run)))
                     :timeout (+ 5 (second step)))
         (pump run 1.3)))))

(defun failed-checks (run checks)
  "The gallery checks that do not hold on the headless RUN."
  (let ((roots (headless:ui-snapshot run)))
    (flet ((node-at (path)
             (let ((nodes roots) (found nil))
               (dolist (key path found)
                 (setf found (find key nodes :key #'second :test #'equal))
                 (unless found (return nil))
                 (setf nodes (fourth found))))))
      (loop for check in checks
            unless (ecase (first check)
                     (:prop (destructuring-bind (path prop value) (rest check)
                              (let ((node (node-at path)))
                                (and node (equal value (cdr (assoc prop (third node))))))))
                     (:children (destructuring-bind (path keys) (rest check)
                                  (let ((node (node-at path)))
                                    (and node (equal keys (mapcar #'second (fourth node)))))))
                     (:absent (null (node-at (second check))))
                     (:quit-p (eq (and (headless:ui-quit-p run) t) (second check))))
              collect check))))

(defun probe-program (name)
  "Run the gallery program NAME on both backends. -> (values steps-equal steps
first-mismatches): the commits (the mount, then one per step) whose native state
equalled the headless snapshot, how many there were, and the mismatches of the
first commit that differed."
  (let ((script (gallery:gallery-agent-script name))
        (equal-steps 0)
        (first-mismatches nil))
    (with-headless-run (twin (gallery:gallery-program name))
      (with-iup-run (run (gallery:gallery-program name)
                         ;; GTK knows the row at a point of a shown list only
                         :backend (make-backend :show (and (eq name :selection) :inactive)))
        (flet ((compare (label)
                 (let ((mismatches (native-mismatches run twin)))
                   (if (null mismatches)
                       (incf equal-steps)
                       (unless first-mismatches
                         (setf first-mismatches (list label mismatches)))))))
          (compare :mount)
          (dolist (step script)
            (let ((before (tree-text twin)))
              (headless-step twin step)
              (let ((after (tree-text twin)))
                (iup-step run step after (not (equal before after)))))
            (compare step))
          (let ((failed (failed-checks twin (gallery:gallery-checks name))))
            (when (and failed (not first-mismatches))
              (setf first-mismatches (list :gallery-checks-on-the-twin failed)))))))
    (values equal-steps (1+ (length script)) first-mismatches)))

(deftest gallery-names
  (ok (equal '(:counter :form :todo :browser :windows :clock :unlabelled)
             (gallery:gallery-names))
      "the programs the probes below run"))

(deftest gallery-probes
  (let ((names (gallery:gallery-names))
        (programs-equal 0)
        (steps-equal 0)
        (steps 0))
    (dolist (name names)
      (testing (format nil "gallery program ~(~A~)" name)
        (multiple-value-bind (equal-count count mismatches)
            (handler-case (probe-program name)
              (error (c)
                (values 0 (1+ (length (gallery:gallery-agent-script name)))
                        (list :error (princ-to-string c)))))
          (incf steps-equal equal-count)
          (incf steps count)
          (when (and (= equal-count count) (null mismatches))
            (incf programs-equal))
          (ok (null mismatches)
              (format nil "~(~A~): native state equals the headless snapshot after ~D of ~D commits~@[; first difference ~S~]"
                      name equal-count count mismatches)))))
    (format t "~&gallery probes: ~D of ~D programs, ~D of ~D commits equal to the headless snapshot~%"
            programs-equal (length names) steps-equal steps)
    (ok (= programs-equal (length names))
        (format nil "gallery probes: ~D of ~D programs, ~D of ~D commits"
                programs-equal (length names) steps-equal steps))))
