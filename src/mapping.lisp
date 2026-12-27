(in-package #:ui-backend-iup)

;;; The mapping as data: node class -> shape (IUP class of the control, the
;;; parts around it, the callbacks' role), prop -> attribute, and how a child
;;; sits in its parent. The regular rows are tables; a node that needs more
;;; than a row has a method on its kind.

;;; ---- Shapes ----

(defstruct (shape (:constructor make-shape
                      (kind classes control
                       &key container container-static static role labelled hideable present)))
  "One row of the mapping table."
  kind              ; the keyword the generic functions below dispatch on
  classes           ; the node classes shown this way
  control           ; IUP class of the :control, or a function of the node
  container         ; NIL: none. :CONTROL: the control. A string: a box of that IUP class in the control
  container-static  ; attributes of that box
  static            ; attributes the control always has
  role              ; the row set of *CALLBACKS* its control registers
  labelled          ; true: a LABEL prop wraps the control in a vbox with a label
  hideable          ; true: an in-flow widget; VISIBLE NIL hides it and frees its room
  present)          ; how BACKEND-COMMIT brings it up: :DIALOG, :TRAY, :CHOOSER or NIL

(defun stack-control-class (node)
  (if (eq :horizontal (cdr (assoc :direction (ui:node-props node)))) "hbox" "vbox"))

(defparameter *box-attributes* '(("MARGIN" . "8x8") ("GAP" . "6"))
  "The box of a window or a dialog.")

(defparameter *shapes*
  (list
   (make-shape :dialog '(ui:dialog) "dialog" :container "vbox"
               :container-static *box-attributes* :role :dialog :present :dialog)
   (make-shape :alert '(ui:alert) "dialog" :role :alert :present :dialog)
   (make-shape :file-chooser '(ui:file-chooser) "filedlg"
               :static '(("MULTIVALUEPATH" . "YES")) :present :chooser)
   (make-shape :tray '(ui:tray) "tray" :role :tray :present :tray)
   (make-shape :window '(ui:window) "dialog" :container "vbox"
               :container-static *box-attributes* :role :window :present :dialog)
   (make-shape :menu-bar '(ui:menu-bar) "menu" :container :control)
   (make-shape :menu-item '(ui:menu-item) "menuitem" :role :menu-item)
   (make-shape :menu-separator '(ui:menu-separator) "menuseparator")
   (make-shape :menu '(ui:menu) "submenu" :container "menu")
   (make-shape :stack '(ui:stack canvas:stack) 'stack-control-class
               :container :control :hideable t)
   (make-shape :grid '(ui:grid canvas:grid) "gridbox" :container :control :hideable t)
   (make-shape :card '(ui:card canvas:card) "frame" :container "vbox" :hideable t)
   (make-shape :fieldset '(ui:fieldset canvas:fieldset) "frame" :container "vbox" :hideable t)
   (make-shape :details '(ui:details canvas:details) "expander" :container "vbox"
               :role :expander :hideable t)
   (make-shape :tabs '(ui:tabs canvas:tabs) "tabs" :role :tabs :hideable t)
   (make-shape :form '(ui:form canvas:form) "vbox" :container :control :hideable t)
   (make-shape :text '(ui:text) "label" :hideable t)
   (make-shape :badge '(ui:badge canvas:badge) "label" :hideable t)
   (make-shape :code-block '(ui:code-block canvas:code-block) "text"
               :static '(("MULTILINE" . "YES") ("READONLY" . "YES") ("EXPAND" . "HORIZONTAL")
                         ;; GTK takes a number of lines after the map only from one given before
                         ("VISIBLELINES" . "1"))
               :role :code-block :hideable t)
   (make-shape :kv-list '(ui:kv-list canvas:kv-list) "gridbox"
               :static '(("NUMDIV" . "2")) :hideable t)
   (make-shape :table '(ui:table canvas:table) "table" :role :table :hideable t)
   (make-shape :submit-button '(ui:submit-button canvas:submit-button) "button"
               :role :submit-button :hideable t)
   (make-shape :button '(ui:button) "button" :role :button :hideable t)
   (make-shape :textarea '(ui:textarea canvas:textarea) "text"
               :static `(("MULTILINE" . "YES") ("EXPAND" . "HORIZONTAL")
                         ("VISIBLELINES" . ,(rows-text nil)))
               :role :text :labelled t :hideable t)
   (make-shape :text-input '(ui:text-input canvas:text-input) "text"
               :static '(("EXPAND" . "HORIZONTAL"))
               :role :line-text :labelled t :hideable t)
   (make-shape :number-input '(ui:number-input canvas:number-input) "text"
               :static '(("EXPAND" . "HORIZONTAL"))
               :role :line-text :labelled t :hideable t)
   (make-shape :date-input '(ui:date-input canvas:date-input) "datepick"
               :role :datepick :labelled t :hideable t)
   (make-shape :checkbox '(ui:checkbox canvas:checkbox) "toggle" :role :toggle :hideable t)
   (make-shape :select-input '(ui:select-input canvas:select-input) "list"
               :static '(("DROPDOWN" . "YES")) :role :list :labelled t :hideable t))
  "The mapping table: every node class the backend shows. BACKEND-SUPPORTS-P is
true for exactly the classes named here.")

(defparameter *leaf-shape* (make-shape :leaf '() nil :hideable t)
  "For a node no row names that a subclass maps through IUP-CONTROL-CLASS: one
element, no parts, no props.")

(defun class-shape (class-name)
  "The row that names CLASS-NAME, or NIL."
  (find class-name *shapes* :key #'shape-classes :test #'member))

(defun node-shape (node)
  "The row NODE is shown by: its own class, or the first row one of whose
classes it is an instance of. NIL when the backend does not show it."
  (or (class-shape (class-name (class-of node)))
      (find-if (lambda (shape)
                 (some (lambda (class) (typep node class)) (shape-classes shape)))
               *shapes*)))

(defparameter *code-fonts* '("SF Mono" "Menlo" "Consolas" "Liberation Mono")
  "The families a code block is shown in, best first: those the stylesheet of
canvas-protocol names. The first one that is installed is taken.")

(defun code-font (backend)
  "The family code blocks are shown in; \"Monospace\", which IUP translates for each
platform, when none of *CODE-FONTS* is installed."
  (or (backend-code-font backend)
      (setf (backend-code-font backend)
            (let ((installed (format nil "~%~A" (or (iup:iup-get-global "FONTLIST") ""))))
              (or (find-if (lambda (family)
                             (search (format nil "~%~A~%" family) installed :test #'char-equal))
                           *code-fonts*)
                  "Monospace")))))

(defun prepare-control (backend shape control)
  "What the new CONTROL of a node of SHAPE has before any prop is written."
  (loop for (name . value) in (shape-static shape)
        do (set-attribute control name value))
  (when (eq (shape-kind shape) :code-block)
    (set-attribute control "FONTFACE" (code-font backend))))

(defun mount-kind (mount)
  (shape-kind (mount-shape mount)))

(defgeneric iup-control-class (backend node)
  (:documentation "The IUP class of NODE's :control, a string; NIL for a node the
backend does not show. Specialise it on a subclass of IUP-BACKEND to map a
node class to another IUP class."))

(defmethod iup-control-class ((backend iup-backend) node)
  (let* ((shape (node-shape node))
         (control (and shape (shape-control shape))))
    (if (or (null control) (stringp control))
        control
        (funcall control node))))

(defmethod ui:backend-supports-p ((backend iup-backend) class)
  (and (class-shape (if (symbolp class) class (class-name class))) t))

;;; ---- Parts ----

(defgeneric build-parts (backend kind mount control)
  (:documentation "Make the elements a node of KIND has around its CONTROL and
set the parts of MOUNT."))

(defun add-viewport (mount)
  "Put a scrollbox in the dialog of MOUNT: what does not fit the screen is scrolled to."
  (setf (mount-part mount :viewport)
        (append-child (mount-part mount :control) (create-element "scrollbox"))))

(defmethod build-parts (backend kind mount control)
  (declare (ignore backend kind))
  (let* ((shape (mount-shape mount))
         (container (shape-container shape)))
    (setf (mount-parts mount) (list :outer control :control control))
    (cond ((eq container :control)
           (setf (mount-part mount :container) control))
          (container
           (let ((box (append-child (if (eq (shape-present shape) :dialog)
                                        (add-viewport mount)
                                        control)
                                    (create-element container))))
             (loop for (name . value) in (shape-container-static shape)
                   do (set-attribute box name value))
             (setf (mount-part mount :container) box))))))

(defmethod build-parts (backend (kind (eql :card)) mount control)
  ;; a frame holds one child: a body box, with the container and then the footer
  (declare (ignore backend))
  (let* ((body (append-child control (create-element "vbox")))
         (container (append-child body (create-element "vbox"))))
    (setf (mount-parts mount) (list :outer control :control control :container container)
          (mount-note mount :body) body)))

(defmethod build-parts (backend (kind (eql :alert)) mount control)
  (declare (ignore backend))
  (setf (mount-parts mount) (list :outer control :control control))
  (let* ((box (append-child (add-viewport mount) (create-element "vbox")))
         (label (append-child box (create-element "label")))
         (buttons (append-child box (create-element "hbox"))))
    (loop for (name . value) in *box-attributes*
          do (set-attribute box name value))
    (set-attribute buttons "GAP" "6")
    (setf (mount-part mount :label) label
          (mount-part mount :container) buttons)))

(defun wrap-label (mount text)
  "Make MOUNT a labelled input: a vbox (:outer) of a label (:label) and the
control, in the control's place."
  (let* ((control (mount-part mount :control))
         (box (create-element "vbox"))
         (label (append-child box (create-element "label")))
         (parent (iup:iup-get-parent control)))
    (set-attribute label "TITLE" (title-text text))
    (set-attribute box "MARGIN" "0x0")
    (cond ((cffi:null-pointer-p parent)
           (append-child box control))
          (t
           (insert-child parent control box)
           ;; IupReparent moves between two mapped or two unmapped elements
           (map-under parent box)
           (checked-status (iup:iup-reparent control box (cffi:null-pointer)) "IupReparent")))
    (setf (mount-part mount :outer) box
          (mount-part mount :label) label)))

;;; ---- Props -> attributes ----

(defparameter *attributes*
  ;; kind, prop, part, attribute, encoder
  '((:window :title :control "TITLE" text-of)
    (:window :resizable :control "RESIZE" yes-no)
    (:dialog :title :control "TITLE" text-of)
    (:alert :title :control "TITLE" text-of)
    (:alert :text :label "TITLE" title-text)
    (:stack :gap :control "GAP" gap-size)
    (:grid :columns :control "NUMDIV" number-text)
    (:card :title :control "TITLE" title-text)
    (:fieldset :legend :control "TITLE" title-text)
    (:details :summary :control "TITLE" title-text)
    (:details :open :control "STATE" open-close)
    (:text :string :control "TITLE" title-text)
    (:badge :text :control "TITLE" title-text)
    (:code-block :text :control "VALUE" text-of)
    (:button :label :control "TITLE" title-text)
    (:submit-button :label :control "TITLE" title-text)
    (:text-input :placeholder :control "CUEBANNER" plain-text)
    (:textarea :rows :control "VISIBLELINES" rows-text)
    (:textarea :placeholder :control "CUEBANNER" plain-text)
    (:number-input :value :control "VALUE" text-of)
    (:date-input :value :control "VALUE" iso->iup-date)
    (:checkbox :label :control "TITLE" title-text)
    (:checkbox :checked :control "VALUE" on-off)
    (:menu :label :control "TITLE" title-text)
    (:menu-item :checked :control "VALUE" on-off)
    (:file-chooser :mode :control "DIALOGTYPE" dialog-type)
    (:file-chooser :title :control "TITLE" plain-text)
    (:file-chooser :multiple :control "MULTIPLEFILES" yes-no)
    (:file-chooser :directory :control "DIRECTORY" plain-text)
    (:file-chooser :filters :control "EXTFILTER" ext-filter))
  "The regular rows: PROP of a node of KIND is ATTRIBUTE of its PART, written
as ENCODER gives it. :SKIP from the encoder writes nothing; NIL unsets.")

(defparameter *native-defaults* '((:enabled . t) (:visible . t))
  "Props a new element already agrees with: BACKEND-CREATE does not write them.")

;;; Secrets (#14, #16): a node is secret when it, or a node above it, is marked
;;; :A11Y (:SECRET T); the run says so (UI:UI-NODE-SECRECY). A one-line text control
;;; has PASSWORD, which IUP reads when it maps the element. A multi-line text, a list
;;; and a datepick have nothing like it: those nodes are refused. Every other text
;;; is written as marks (MASKED).

(defparameter *password-kinds* '(:text-input :number-input))

(defparameter *unmaskable-kinds* '(:textarea :select-input :date-input))

(defparameter *marks* "********"
  "What stands for a text of a secret node, whatever its length.")

(defun asked-secret-p (backend mount)
  (and (ui:ui-node-secrecy (backend-run backend) (mount-handle mount)) t))

(defun masked (mount prop value)
  "VALUE, of PROP of the secret node at MOUNT, as it may be shown: the very VALUE when
it tells no text. A field is left as it is: its control hides what it holds, and a
person needs its caption."
  (flet ((marks (list) (mapcar (constantly *marks*) list)))
    (cond ((or (null value) (member prop '(:a11y :active))
               (member (mount-kind mount) *password-kinds*)
               (eq (mount-kind mount) :checkbox))
           value)
          ((eq prop :directory) nil)
          ((or (stringp value) (member prop '(:text :string :label :title))) *marks*)
          ((not (listp value)) value)
          (t (case prop
               (:tabs (loop for tab in value collect (cons (tab-name tab) *marks*)))
               (:pairs (loop repeat (length value) collect (cons *marks* *marks*)))
               (:buttons (marks value))
               (:columns (loop for column in value collect (list* :header *marks* column)))
               (:rows (loop for (key . cells) in value collect (cons key (marks cells))))
               (:filters nil)
               (t value))))))

(defun shown-prop (mount prop)
  "PROP of the node at MOUNT as it may be shown."
  (let ((value (mount-prop mount prop)))
    (if (mount-secret mount) (masked mount prop value) value)))

(defun write-shown (backend mount prop value)
  "Write PROP = VALUE to the elements of MOUNT: marks for a text of a secret node."
  (write-prop backend mount (mount-kind mount) prop
              (if (mount-secret mount) (masked mount prop value) value)))

(defgeneric write-prop (backend mount kind prop value)
  (:documentation "Write PROP = VALUE of the node at MOUNT to its elements.
The default method takes the row of *ATTRIBUTES*; a prop with no row and no
method has no native side."))

(defmethod write-prop (backend mount kind prop value)
  (declare (ignore backend))
  (let ((row (find-if (lambda (row) (and (eq kind (first row)) (eq prop (second row))))
                      *attributes*)))
    (when row
      (destructuring-bind (part attribute encoder) (cddr row)
        (let ((element (mount-part mount part))
              (text (funcall encoder value)))
          (when (and element (not (eq text :skip)))
            (set-attribute element attribute text)))))))

(defun replace-text (backend mount)
  "Put a new text control in the place of MOUNT's, with PASSWORD as the node says
now: a mapped control does not change it. What the control holds stays, and its selection."
  (let* ((shape (mount-shape mount))
         (old (mount-part mount :control))
         (text (attribute old "VALUE"))
         (place (and (mapped-p old) (multiple-value-list (text-place mount))))
         (parent (iup:iup-get-parent old))
         (new (create-element (iup-control-class backend (mount-node mount)))))
    (prepare-control backend shape new)
    (set-attribute new "PASSWORD" (yes-no (mount-secret mount)))
    (register-callbacks backend mount new (shape-role shape))
    (insert-child parent old new)
    (map-under parent new)
    (when (cffi:pointer-eq old (mount-part mount :outer))
      (setf (mount-part mount :outer) new))
    (setf (mount-part mount :control) new)
    (unregister-element backend old)
    (iup:iup-destroy old)
    (write-props backend mount (mount-props mount))
    (set-attribute new "VALUE" text)
    (when (and place (mapped-p new))
      (put-caret mount (first place) (second place)))
    (setf (backend-dirty backend) t)))

(defun write-secret (backend mount)
  "MOUNT became secret, or stopped being it: write its texts again."
  (if (member (mount-kind mount) *password-kinds*)
      (let ((control (mount-part mount :control)))
        (if (mapped-p control)
            (replace-text backend mount)
            (set-attribute control "PASSWORD" (yes-no (mount-secret mount)))))
      (loop for (prop . value) in (mount-props mount)
            unless (eq value (masked mount prop value))
              do (write-shown backend mount prop value))))

(defun ask-secrecy (backend mount)
  "Ask the run whether MOUNT and each node below it is secret, itself or through a
node above it, and show those whose answer changed accordingly. A field IUP cannot
hide goes: its text is on the screen; the first one's class is signalled after all."
  (let ((refused nil))
    (labels ((ask (mount)
               (mapc #'ask (child-mounts backend mount))
               (let ((secret (asked-secret-p backend mount)))
                 (unless (eq secret (mount-secret mount))
                   (setf (mount-secret mount) secret)
                   (with-echo-mark (mount)
                     (cond ((not (member (mount-kind mount) *unmaskable-kinds*))
                            (write-secret backend mount))
                           (secret
                            (destroy-mount backend mount)
                            (setf refused (mount-node mount)))))))))
      (ask mount))
    (when refused
      (error 'iup-unmaskable-secret :class (class-name (class-of refused))))))

(defun write-props (backend mount props)
  "Write PROPS to the new elements of MOUNT, but for what they agree with already."
  (loop for (prop . value) in props
        for default = (assoc prop *native-defaults*)
        unless (and default (eql value (cdr default)))
          do (write-shown backend mount prop value)))

;;; What the view owns (:INITIAL-VALUE and its like): the new control starts at the value,
;;; and a later one changes nothing it shows.

(defun reported-props (mount)
  "((event prop initial-prop) ...) of the node at MOUNT."
  (ui:ui-reported-props (class-name (class-of (mount-node mount)))))

(defun initial-prop-p (mount prop)
  (and (find prop (reported-props mount) :key #'third) t))

(defun started-props (mount props)
  "PROPS with the initial value of what the view owns as the value itself."
  (let ((started (copy-alist props)))
    (loop for (nil prop initial) in (reported-props mount)
          for cell = (and initial (assoc initial started))
          when cell
            do (push prop (mount-note mount :owned))
               (setf started (remove prop started :key #'first)
                     (first (assoc initial started)) prop))
    started))

(defun key-path (backend mount)
  "The key path of the node at MOUNT."
  (loop with path = '()
        for above = mount then (mount-parent above)
        while above
        do (push (ui:ui-handle-key (backend-run backend) (mount-handle above)) path)
        finally (return path)))

(defun restore-owned (backend mount)
  "The node at MOUNT was built in this commit: what the display's record has of the props the
view owns wins over their initial values."
  (loop for (prop value) on (handler-case (ui:ui-node-state (key-path backend mount)
                                                            :run (backend-run backend))
                              (ui:ui-not-actionable () '()))
          by #'cddr
        when (and (member prop (mount-note mount :owned))
                  (not (eq value :redacted))
                  (not (equal value (mount-prop mount prop))))
          do (setf (mount-prop mount prop) value)
             (with-echo-mark (mount)
               (write-shown backend mount prop value))))

;;; every node

(defmethod write-prop (backend mount kind (prop (eql :enabled)) value)
  (declare (ignore backend kind))
  (set-attribute (mount-part mount :control) "ACTIVE" (yes-no value)))

(defmethod write-prop (backend mount kind (prop (eql :visible)) value)
  ;; a hidden node takes no room; a window, a menu or a tray follows SHOW instead
  (declare (ignore backend kind))
  (when (shape-hideable (mount-shape mount))
    (let ((outer (mount-part mount :outer)))
      (set-attribute outer "VISIBLE" (yes-no value))
      (set-attribute outer "FLOATING" (if value "NO" "IGNORE")))))

(defmethod write-prop (backend mount kind (prop (eql :label)) value)
  (declare (ignore backend kind))
  (if (shape-labelled (mount-shape mount))
      (let ((label (mount-part mount :label)))
        (cond (label (set-attribute label "TITLE" (title-text value)))
              (value (wrap-label mount value))))
      (call-next-method)))

(defmethod write-prop (backend mount kind (prop (eql :a11y)) value)
  ;; the accessible label reaches TIP only; a tray's TIP is its tooltip
  (declare (ignore backend kind))
  (let ((label (and (shape-hideable (mount-shape mount)) (listp value) (getf value :label))))
    (when label
      (set-attribute (mount-part mount :control) "TIP" (text-of label)))))

;;; :READ-ONLY (ui-protocol#92). A text has READONLY. A toggle, a list and a datepick
;;; have nothing like it, and an inactive one takes no focus: they keep their look,
;;; and ON-VALUE-CHANGED puts back what they held (HOLD-VALUE) and reports nothing.

(defmethod write-prop (backend mount kind (prop (eql :read-only)) value)
  (declare (ignore backend))
  (when (member kind '(:text-input :textarea :number-input))
    (set-attribute (mount-part mount :control) "READONLY" (yes-no value))))

(defun hold-value (mount)
  "Remember what the control of the read-only node at MOUNT holds, as the program has
written it."
  (when (mount-prop mount :read-only)
    (setf (mount-note mount :held) (attribute (mount-part mount :control) "VALUE"))))

(defun put-back (mount)
  "Show what HOLD-VALUE remembered."
  (let ((held (mount-note mount :held)))
    (when held
      (with-echo-mark (mount)
        (set-attribute (mount-part mount :control) "VALUE" held)))))

;;; window

(defmethod write-prop (backend mount (kind (eql :code-block)) (prop (eql :text)) value)
  (call-next-method)
  (set-attribute (mount-part mount :control) "VISIBLELINES" (code-lines value)))

;;; the texts with a caret

(defmethod write-prop (backend mount (kind (eql :text-input)) (prop (eql :value)) value)
  (declare (ignore backend))
  (write-field-text mount (text-of value)))

(defmethod write-prop (backend mount (kind (eql :textarea)) (prop (eql :value)) value)
  (declare (ignore backend))
  (write-field-text mount (text-of value)))

(defun write-window-size (mount)
  (set-attribute (mount-part mount :control) "RASTERSIZE"
                 (size-text (mount-prop mount :width) (mount-prop mount :height))))

(defun write-window-min-size (mount)
  (set-attribute (mount-part mount :control) "MINSIZE"
                 (size-text (mount-prop mount :min-width) (mount-prop mount :min-height))))

(defmethod write-prop (backend mount (kind (eql :window)) (prop (eql :width)) value)
  (declare (ignore backend value))
  (write-window-size mount))

(defmethod write-prop (backend mount (kind (eql :window)) (prop (eql :height)) value)
  (declare (ignore backend value))
  (write-window-size mount))

(defmethod write-prop (backend mount (kind (eql :window)) (prop (eql :min-width)) value)
  (declare (ignore backend value))
  (write-window-min-size mount))

(defmethod write-prop (backend mount (kind (eql :window)) (prop (eql :min-height)) value)
  (declare (ignore backend value))
  (write-window-min-size mount))

;;; card

(defmethod write-prop (backend mount (kind (eql :card)) (prop (eql :footer)) value)
  (declare (ignore backend))
  (let ((footer (mount-note mount :footer))
        (body (mount-note mount :body)))
    (cond ((and value footer)
           (set-attribute footer "TITLE" (title-text value)))
          (value
           (let ((label (create-element "label")))
             (set-attribute label "TITLE" (title-text value))
             (append-child body label)
             (map-under body label)
             (setf (mount-note mount :footer) label)))
          (footer
           (iup:iup-destroy footer)
           (setf (mount-note mount :footer) nil)))))

;;; stack: the class of a box is its direction, so a stack that turns gets a new box

(defun replace-box (backend mount class)
  "Put a new box of the IUP CLASS in the place of MOUNT's control. The elements
of the children move into it, so they keep their state."
  (let* ((old (mount-part mount :control))
         (parent (iup:iup-get-parent old))
         (box (create-element class)))
    (unless (cffi:null-pointer-p parent)
      (insert-child parent old box)
      ;; IupReparent moves between two mapped or two unmapped elements
      (map-under parent box))
    (move-content backend mount box)
    (setf (mount-part mount :control) box
          (mount-part mount :outer) box)
    (iup:iup-destroy old)
    (write-props backend mount (mount-props mount))))

(defmethod write-prop (backend mount (kind (eql :stack)) (prop (eql :direction)) value)
  (declare (ignore value))
  (let ((class (iup-control-class backend (mount-node mount))))
    (unless (string-equal class (iup:iup-get-class-name (mount-part mount :control)))
      (replace-box backend mount class))))

;;; tabs: one vbox pane per tab; the content sits in the active pane

(defun flow-children (backend mount)
  "The children of MOUNT that sit in its container, in order."
  (remove-if-not (lambda (child)
                   (and (mount-attached child) (eq :flow (mount-placement child))))
                 (child-mounts backend mount)))

(defun move-content (backend mount pane)
  "Make PANE the container of MOUNT and bring its in-flow children along."
  (let ((old (mount-part mount :container)))
    (unless (and old (cffi:pointer-eq old pane))
      (when old
        (dolist (child (flow-children backend mount))
          (checked-status (iup:iup-reparent (mount-part child :outer) pane (cffi:null-pointer))
                          "IupReparent")))
      (setf (mount-part mount :container) pane
            (backend-dirty backend) t))))

(defun activate-pane (backend mount position)
  "The pane at POSITION holds the content from now on."
  (let ((pane (nth position (mount-note mount :panes))))
    (when pane
      (move-content backend mount pane))))

(defun tab-name (tab) (if (consp tab) (car tab) tab))

(defun tab-label (tab) (if (consp tab) (cdr tab) tab))

(defmethod write-prop (backend mount (kind (eql :tabs)) (prop (eql :tabs)) value)
  (let ((tabs (mount-part mount :control))
        (panes (mount-note mount :panes)))
    (loop while (< (length panes) (length value))
          do (let ((pane (create-element "vbox")))
               (append-child tabs pane)
               (map-under tabs pane)
               (setf panes (append panes (list pane)))))
    (loop while (> (length panes) (length value))
          do (let ((pane (first (last panes))))
               (setf panes (butlast panes))
               ;; the content of a pane that goes moves to the first one
               (when (and panes (cffi:pointer-eq pane (mount-part mount :container)))
                 (move-content backend mount (first panes)))
               (iup:iup-destroy pane)))
    (setf (mount-note mount :panes) panes)
    (loop for tab in value
          for pane in panes
          for position from 0
          do (set-attribute pane "TABTITLE" (title-text (tab-label tab)))
             (set-attribute-id tabs "TABTITLE" position (title-text (tab-label tab))))
    (cond ((null panes) (setf (mount-part mount :container) nil))
          ((null (mount-part mount :container))
           (setf (mount-part mount :container) (first panes))))))

(defmethod write-prop (backend mount (kind (eql :tabs)) (prop (eql :active)) value)
  (let ((position (position value (mount-prop mount :tabs) :key #'tab-name :test #'equal)))
    (when position
      (set-attribute (mount-part mount :control) "VALUEPOS" (princ-to-string position))
      (activate-pane backend mount position))))

;;; kv-list: labels in a two-column gridbox, key then value

(defmethod write-prop (backend mount (kind (eql :kv-list)) (prop (eql :pairs)) value)
  (declare (ignore backend))
  (let ((grid (mount-part mount :control)))
    (mapc #'iup:iup-destroy (element-children grid))
    (loop for (key . text) in value
          do (dolist (cell (list key text))
               (let ((label (create-element "label")))
                 (set-attribute label "TITLE" (title-text cell))
                 (append-child grid label)
                 (map-under grid label))))))

;;; table: the rows the node holds are the rows shown

(defun write-table-rows (mount)
  (let ((table (mount-part mount :control))
        (rows (shown-prop mount :rows)))
    (set-attribute table "NUMLIN" (princ-to-string (length rows)))
    (loop for row in rows
          for line from 1
          do (loop for cell in (rest row)
                   for column from 1
                   do (iup:iup-set-str-attribute-id2 table "" line column (text-of cell))))))

(defun write-table-sort (mount)
  (let ((table (mount-part mount :control))
        (sort (shown-prop mount :sort)))
    (loop for column in (mount-prop mount :columns)
          for position from 1
          for name = (getf column :name)
          do (set-attribute-id table "SORTSIGN" position
                               (cond ((null sort) "NO")
                                     ((equal sort name) "UP")
                                     ((equal sort (concatenate 'string "-" (text-of name))) "DOWN")
                                     (t "NO"))))))

(defmethod write-prop (backend mount (kind (eql :table)) (prop (eql :columns)) value)
  (declare (ignore backend))
  (let ((table (mount-part mount :control)))
    (set-attribute table "NUMCOL" (princ-to-string (length value)))
    (loop for column in value
          for position from 1
          do (set-attribute-id table "TITLE" position (text-of (getf column :header))))
    (write-table-rows mount)
    (write-table-sort mount)))

(defmethod write-prop (backend mount (kind (eql :table)) (prop (eql :rows)) value)
  (declare (ignore backend value))
  (write-table-rows mount))

(defmethod write-prop (backend mount (kind (eql :table)) (prop (eql :sort)) value)
  (declare (ignore backend value))
  (write-table-sort mount))

;;; select-input: a dropdown list; VALUE is the item's number

(defun selected-option (mount)
  "The value of the option the list shows now; NIL for none."
  (let ((number (integer-attribute (mount-part mount :control) "VALUE")))
    (and (plusp number)
         (option-value (nth (1- number) (mount-note mount :options))))))

(defmethod write-prop (backend mount (kind (eql :select-input)) (prop (eql :options)) value)
  (declare (ignore backend))
  (let* ((list (mount-part mount :control))
         (loaded (mount-note mount :loaded))
         (wanted (if loaded (selected-option mount) (mount-prop mount :value))))
    (loop for option in value
          for number from 1
          do (set-attribute list (princ-to-string number) (text-of (option-label option))))
    (set-attribute list (princ-to-string (1+ (length value))) nil)
    (setf (mount-note mount :options) value
          (mount-note mount :loaded) t)
    (set-attribute list "VALUE" (princ-to-string (option-number wanted value)))))

(defmethod write-prop (backend mount (kind (eql :select-input)) (prop (eql :value)) value)
  (declare (ignore backend))
  (set-attribute (mount-part mount :control) "VALUE"
                 (princ-to-string (option-number value (mount-note mount :options)))))

;;; menu-item: label, a tab, then the shortcut

(defun write-menu-item-title (mount)
  (let ((shortcut (shown-prop mount :shortcut)))
    (set-attribute (mount-part mount :control) "TITLE"
                   (format nil "~A~@[~C~A~]" (title-text (shown-prop mount :label))
                           (and shortcut #\Tab) shortcut))))

(defmethod write-prop (backend mount (kind (eql :menu-item)) (prop (eql :label)) value)
  (declare (ignore backend value))
  (write-menu-item-title mount))

(defmethod write-prop (backend mount (kind (eql :menu-item)) (prop (eql :shortcut)) value)
  (declare (ignore backend value))
  (write-menu-item-title mount))

;;; alert: one button per entry of BUTTONS

(defun button-label (button) (if (consp button) (car button) button))

(defmethod write-prop (backend mount (kind (eql :alert)) (prop (eql :buttons)) value)
  (let ((box (mount-part mount :container)))
    (dolist (button (element-children box))
      (unregister-element backend button)
      (iup:iup-destroy button))
    (dolist (entry value)
      (let ((button (create-element "button")))
        (set-attribute button "TITLE" (title-text (button-label entry)))
        (append-child box button)
        (register-callbacks backend mount button :alert-button)
        (map-under box button)))))

;;; tray: TIP cannot be read back, so the tooltip is TITLE too

(defmethod write-prop (backend mount (kind (eql :tray)) (prop (eql :tooltip)) value)
  (declare (ignore backend))
  (let ((tray (mount-part mount :control)))
    (set-attribute tray "TIP" (plain-text value))
    (set-attribute tray "TITLE" (plain-text value))))

(defmethod write-prop (backend mount (kind (eql :tray)) (prop (eql :icon)) value)
  ;; only a name IUP holds an image for
  (declare (ignore backend))
  (when (and (stringp value)
             (not (cffi:null-pointer-p (iup:iup-get-handle value))))
    (set-attribute (mount-part mount :control) "IMAGE" value)))

;;; ---- How a child sits in its parent ----

(defparameter *placements*
  ;; child kind, parent kind (T: any), placement
  '((:menu-bar t :menu-bar)
    (:dialog t :dialog)
    (:alert t :dialog)
    (:file-chooser t :chooser)
    (:menu :tray :tray-menu))
  "The children that are not in the parent's container. Every other child is
:FLOW: its :outer is a child of the parent's :container, in order.")

(defparameter *covered-placements* '(:flow :menu-bar)
  "An attached child placed this way is destroyed by IUP with its parent's
element.")

(defun placement-for (parent child)
  (let ((row (find-if (lambda (row)
                        (and (eq (first row) (mount-kind child))
                             (or (eq t (second row)) (eq (second row) (mount-kind parent)))))
                      *placements*)))
    (if row (third row) :flow)))

(defgeneric place-child (backend placement parent child)
  (:documentation "Put CHILD where PLACEMENT says under PARENT (both mounts).
True when it sits there now."))

(defgeneric unplace-child (backend placement parent child)
  (:documentation "Take CHILD out of PARENT; its elements stay."))

(defun next-flow-sibling (backend parent child)
  "The first in-flow sibling after CHILD that sits in PARENT's container."
  (find-if (lambda (sibling)
             (and (mount-attached sibling) (eq :flow (mount-placement sibling))))
           (rest (member child (child-mounts backend parent)))))

(defmethod place-child (backend (placement (eql :flow)) parent child)
  (let ((container (mount-part parent :container))
        (outer (mount-part child :outer)))
    (when (and container outer)
      (let ((next (next-flow-sibling backend parent child)))
        (insert-child container (and next (mount-part next :outer)) outer))
      (map-under container outer)
      t)))

(defmethod unplace-child (backend (placement (eql :flow)) parent child)
  (declare (ignore backend parent))
  (iup:iup-detach (mount-part child :outer)))

(defmethod place-child (backend (placement (eql :menu-bar)) parent child)
  (declare (ignore backend))
  (set-handle-attribute (mount-part parent :control) "MENU" (mount-part child :control))
  t)

(defmethod unplace-child (backend (placement (eql :menu-bar)) parent child)
  (declare (ignore backend child))
  (set-handle-attribute (mount-part parent :control) "MENU" nil))

;; a dialog, an alert and a chooser are elements of their own: BACKEND-COMMIT
;; presents them, with the window above as PARENTDIALOG

(defmethod place-child (backend (placement (eql :dialog)) parent child)
  (declare (ignore backend parent child))
  t)

(defmethod unplace-child (backend (placement (eql :dialog)) parent child)
  (declare (ignore parent))
  (when (and (iup-backend-show backend) (mount-note child :presented))
    (iup:iup-hide (mount-part child :control))))

(defmethod place-child (backend (placement (eql :chooser)) parent child)
  (declare (ignore parent))
  (when (iup-backend-native-dialogs-p backend)
    (setf (backend-choosers backend)
          (append (backend-choosers backend) (list (mount-handle child)))))
  t)

(defmethod unplace-child (backend (placement (eql :chooser)) parent child)
  (declare (ignore parent))
  (setf (backend-choosers backend)
        (delete (mount-handle child) (backend-choosers backend))))

(defmethod place-child (backend (placement (eql :tray-menu)) parent child)
  ;; a tray's menu is a plain menu: the submenu made for it goes
  (let ((submenu (mount-part child :control))
        (menu (mount-part child :container))
        (tray (mount-part parent :control)))
    (unless (cffi:pointer-eq submenu menu)
      (iup:iup-detach menu)
      (unregister-element backend submenu)
      (iup:iup-destroy submenu)
      (setf (mount-parts child) (list :outer menu :control menu :container menu)))
    (set-handle-attribute tray "MENU" menu)
    ;; a tray that does not keep MENU (GTK's XEmbed tray): the backend keeps
    ;; the menu and ON-TRAY-CLICK pops it up
    (setf (mount-part parent :menu)
          (and (cffi:null-pointer-p (iup:iup-get-attribute-handle tray "MENU")) menu))
    t))

(defmethod unplace-child (backend (placement (eql :tray-menu)) parent child)
  (declare (ignore backend child))
  (setf (mount-part parent :menu) nil)
  (set-handle-attribute (mount-part parent :control) "MENU" nil))

(defmethod place-child (backend (placement (eql :toplevel)) parent child)
  (declare (ignore backend parent child))
  t)

(defmethod unplace-child (backend (placement (eql :toplevel)) parent child)
  (declare (ignore parent))
  (when (and (iup-backend-show backend)
             (eq :dialog (shape-present (mount-shape child)))
             (mount-note child :presented))
    (iup:iup-hide (mount-part child :control))))

;;; ---- Bringing a top-level element up, at commit ----

(defun owner-dialog (mount)
  "The dialog element of the nearest window or dialog above MOUNT, or NIL."
  (loop for above = (mount-parent mount) then (mount-parent above)
        while above
        when (eq :dialog (shape-present (mount-shape above)))
          return (mount-part above :control)))

(defgeneric present (backend how mount)
  (:documentation "BACKEND-COMMIT, for an attached mount whose shape has
PRESENT = HOW: bring it up the first time, keep its layout later."))

(defmethod present (backend (how (eql :dialog)) mount)
  (let ((dialog (mount-part mount :control))
        (show (iup-backend-show backend)))
    (cond ((mount-note mount :presented)
           (when (backend-dirty backend)
             (grow-dialog backend mount)))
          (t
           (let ((owner (owner-dialog mount)))
             (when owner
               (set-handle-attribute dialog "PARENTDIALOG" owner))
             (when (eq show :inactive)
               (set-attribute dialog "SHOWNOACTIVATE" "YES")
               (set-attribute dialog "SHOWNOFOCUS" "YES"))
             ;; mapped first: its size is settled before it shows
             (map-element dialog)
             (fit-new-dialog backend mount owner)
             ;; SHOW NIL maps and never shows
             (when show
               (checked-status (iup:iup-show dialog) "IupShow")
               (keep-on-screen mount (work-area-of backend dialog) t t)))
           (setf (mount-note mount :presented) t)))))

(defmethod present (backend (how (eql :tray)) mount)
  (unless (mount-note mount :presented)
    (set-attribute (mount-part mount :control) "VISIBLE" (yes-no (iup-backend-show backend)))
    (setf (mount-note mount :presented) t)))

(defmethod present (backend (how (eql :chooser)) mount)
  (declare (ignore backend))
  (unless (mount-note mount :presented)
    (let ((owner (owner-dialog mount)))
      (when owner
        (set-handle-attribute (mount-part mount :control) "PARENTDIALOG" owner)))
    (setf (mount-note mount :presented) t)))
