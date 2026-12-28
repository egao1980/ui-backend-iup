(in-package #:ui-backend-iup)

;;; Native events. One C callback per C signature; each finds its subject by
;;; the Ihandle* in the element table and takes the row of *CALLBACKS* for
;;; (role, signature). No role registers two callbacks of one signature, so
;;; the signature is enough to know which callback fired.
;;;
;;; A widget handler reads native state and calls UI-DISPATCH, which only
;;; queues: nothing here unwinds through IUP. No handler is established.

(defparameter *callbacks*
  ;; role, signature, IUP callback, handler, result
  (append
   '((:button        :ih     "ACTION"          on-click          :default)
     (:menu-item     :ih     "ACTION"          on-click          :default)
     (:submit-button :ih     "ACTION"          on-submit-click   :default)
     (:text          :ih     "VALUECHANGED_CB" on-value-changed  :default)
     (:line-text     :ih     "VALUECHANGED_CB" on-value-changed  :default)
     (:line-text     :key    "K_ANY"           on-key            :continue)
     (:toggle        :ih     "VALUECHANGED_CB" on-toggle         :default)
     (:switch        :ih     "VALUECHANGED_CB" on-switch         :default)
     (:radio         :ih     "VALUECHANGED_CB" on-radio          :default)
     (:slider        :ih     "VALUECHANGED_CB" on-slide          :default)
     (:split         :ih     "VALUECHANGED_CB" on-split          :default)
     ;; IUP itself would open the address
     (:link          :text   "ACTION"          on-link           :ignore)
     (:list          :ih     "VALUECHANGED_CB" on-value-changed  :default)
     (:listbox       :ih     "VALUECHANGED_CB" on-list-selection :default)
     (:listbox       :double-click "DBLCLICK_CB" on-list-double-click :default)
     (:listbox       :key    "K_ANY"           on-list-key       :continue)
     (:combobox      :ih     "VALUECHANGED_CB" on-combobox-change :default)
     (:combobox      :pick   "ACTION"          on-combobox-pick  :default)
     (:tree          :ih-ii  "SELECTION_CB"    on-tree-selection :default)
     (:tree          :branch-open  "BRANCHOPEN_CB"  on-branch-open  :default)
     (:tree          :branch-close "BRANCHCLOSE_CB" on-branch-close :default)
     (:tree          :execute-leaf "EXECUTELEAF_CB" on-execute-node :default)
     (:tree          :execute-branch "EXECUTEBRANCH_CB" on-execute-node :default)
     (:datepick      :ih     "VALUECHANGED_CB" on-value-changed  :default)
     (:expander      :ih     "ACTION"          on-expander       :default)
     (:tabs          :ih-ii  "TABCHANGEPOS_CB" on-tab-change     :default)
     (:table         :ih-i   "SORT_CB"         on-sort           :ignore)
     (:table         :ih-ii  "ENTERITEM_CB"    on-enter-item     :default)
     (:table         :lines  "MULTISELECTION_CB" on-table-lines  :default)
     (:table         :click  "CLICK_CB"        on-table-click    :default)
     (:window        :ih     "CLOSE_CB"        on-close          :ignore)
     (:window        :ih-ii  "RESIZE_CB"       on-resize         :default)
     (:window        :ih-i   "FOCUS_CB"        on-focus          :default)
     (:window        :drop   "DROPFILES_CB"    on-drop           :default)
     (:window        :dropped "DROPDATA_CB"    on-text-dropped   :default)
     (:window        :key    "K_ANY"           on-dialog-key     :handler)
     (:dialog        :ih     "CLOSE_CB"        on-close          :ignore)
     (:dialog        :key    "K_ANY"           on-dialog-key     :handler)
     (:popover       :ih     "CLOSE_CB"        on-close          :ignore)
     (:popover       :ih-i   "FOCUS_CB"        on-popover-focus  :default)
     (:popover       :key    "K_ANY"           on-dialog-key     :handler)
     (:alert         :ih     "CLOSE_CB"        on-alert-close    :ignore)
     (:alert         :ih-i   "FOCUS_CB"        on-alert-focus    :default)
     (:alert         :key    "K_ANY"           on-alert-key      :handler)
     (:alert-button  :ih     "ACTION"          on-alert-button   :default)
     (:alert-button  :button "BUTTON_CB"       on-alert-press    :default)
     (:tray          :ih-iii "TRAYCLICK_CB"    on-tray-click     :default)
     (:timer         :ih     "ACTION_CB"       on-timer          :default)
     (:message       :post   "POSTMESSAGE_CB"  on-post-message   :handler)
     ;; set where they are wanted: ADD-CALLBACK
     (:any           :button "BUTTON_CB"       on-button         :handler)
     (:any           :drag-begin "DRAGBEGIN_CB" on-drag-begin    :handler)
     (:any           :drag-size "DRAGDATASIZE_CB" on-drag-size   :handler)
     (:any           :drag-data "DRAGDATA_CB"  on-drag-data      :default)
     (:any           :drag-end "DRAGEND_CB"    on-drag-end       :default)
     (:any           :dropped "DROPDATA_CB"    on-node-dropped   :default))
   ;; every control the Tab key reaches
   (loop for role in '(:button :submit-button :text :line-text :toggle :list :datepick
                       :tabs :table :code-block :switch :radio :slider :listbox :combobox :tree)
         collect (list role :got-focus "GETFOCUS_CB" 'on-got-focus :default)))
  "The callback table. RESULT is what the C callback returns: IUP_DEFAULT,
IUP_IGNORE (CLOSE_CB never lets IUP close a window; SORT_CB keeps IUP from
sorting the rows itself), IUP_CONTINUE, or :HANDLER for what the handler
returns, one of those keywords or an int. A handler gets the backend, the subject, the
element and the C arguments after it. The rows of :ANY hold for every role.")

(defparameter *signatures*
  ;; signature, the C callback, what it returns for an element the table does not hold
  '((:ih     ih-callback     :ignore)
    (:got-focus got-focus-callback :default)
    (:ih-i   ih-i-callback   :default)
    (:ih-ii  ih-ii-callback  :default)
    (:ih-iii ih-iii-callback :default)
    (:drop   drop-callback   :default)
    (:post   post-callback   :default)
    (:key    key-callback    :continue)
    (:text   text-callback   :ignore)
    (:double-click double-click-callback :default)
    (:pick   pick-callback   :default)
    (:branch-open branch-open-callback :default)
    (:branch-close branch-close-callback :default)
    (:execute-leaf execute-leaf-callback :default)
    (:execute-branch execute-branch-callback :default)
    (:lines  lines-callback  :default)
    (:click  click-callback  :default)
    (:button button-callback :default)
    (:drag-begin drag-begin-callback :ignore)
    (:drag-size drag-size-callback :default)
    (:drag-data drag-data-callback :default)
    (:drag-end drag-end-callback :default)
    (:dropped dropped-callback :default))
  "One CFFI callback per C signature, and per callback where a role has two of one signature:
the signature is how NATIVE-EVENT finds the row. int (*)(Ihandle*) is CLOSE_CB's: an
element that is gone still answers IUP_IGNORE.")

(defun callback-result (result)
  (case result
    (:default iup:+iup-default+)
    (:ignore iup:+iup-ignore+)
    (:continue iup:+iup-continue+)
    (:close iup:+iup-close+)
    (t (the integer result))))

(defun role-callbacks (role)
  (remove role *callbacks* :key #'first :test-not #'eq))

(defun find-callback (role signature)
  (flet ((row-of (role)
           (find-if (lambda (row) (and (eq role (first row)) (eq signature (second row))))
                    *callbacks*)))
    (or (row-of role) (row-of :any))))

(defun register-callbacks (backend subject element role)
  "Set the callbacks of ROLE on ELEMENT and enter it in the element table."
  (when role
    (register-element backend element subject role)
    (dolist (row (role-callbacks role))
      (destructuring-bind (signature name) (subseq row 1 3)
        (iup:iup-set-callback element name
                              (cffi:get-callback (second (assoc signature *signatures*)))))))
  element)

(defun add-callback (element signature)
  "Set the callback of the row of :ANY with SIGNATURE on ELEMENT, which the element table
holds."
  (iup:iup-set-callback element (third (find-callback :any signature))
                        (cffi:get-callback (second (assoc signature *signatures*)))))

(defparameter *button-classes* '("label" "button" "list" "text" "tree" "toggle")
  "The IUP classes that tell of the mouse buttons and do not use BUTTON_CB themselves.")

(defun connect-control (backend mount)
  "Set the callbacks of the control of MOUNT."
  (let ((control (mount-part mount :control)))
    (register-callbacks backend mount control (or (shape-role (mount-shape mount)) :plain))
    (when (member (iup:iup-get-class-name control) *button-classes* :test #'string-equal)
      (add-callback control :button))))

(defun native-event (signature element &rest arguments)
  "The body of every C callback -> the int IUP gets."
  (binding:with-iup-float-traps
    (let* ((backend (started-backend))
           (entry (and backend (find-element backend element)))
           (row (and entry (find-callback (cdr entry) signature))))
      (callback-result
       (cond ((null row)
              ;; an element the table does not hold is ignored
              (third (assoc signature *signatures*)))
             ((and (mount-p (car entry)) (mount-echo (car entry)))
              ;; the backend is writing this node: its own write is not an event
              (let ((result (fifth row))) (if (eq result :handler) :default result)))
             (t
              (let ((answer (apply (fourth row) backend (car entry) element arguments))
                    (result (fifth row)))
                (if (eq result :handler) answer result))))))))

(cffi:defcallback ih-callback :int ((element :pointer))
  (native-event :ih element))

(cffi:defcallback got-focus-callback :int ((element :pointer))
  (native-event :got-focus element))

(cffi:defcallback ih-i-callback :int ((element :pointer) (a :int))
  (native-event :ih-i element a))

(cffi:defcallback ih-ii-callback :int ((element :pointer) (a :int) (b :int))
  (native-event :ih-ii element a b))

(cffi:defcallback ih-iii-callback :int ((element :pointer) (a :int) (b :int) (c :int))
  (native-event :ih-iii element a b c))

(cffi:defcallback drop-callback :int
    ((element :pointer) (file :string) (left :int) (x :int) (y :int))
  (native-event :drop element file left x y))

(cffi:defcallback post-callback :int
    ((element :pointer) (text :pointer) (number :int) (real :double) (data :pointer))
  (declare (ignore text number real data))
  (native-event :post element))

(defmacro define-event (name signature &rest arguments)
  "The C callback NAME: SIGNATURE's handler gets ARGUMENTS, each (name foreign-type)."
  `(cffi:defcallback ,name :int ((element :pointer) ,@arguments)
     (native-event ,signature element ,@(mapcar #'first arguments))))

(define-event key-callback :key (key :int))
(define-event text-callback :text (text :string))
(define-event double-click-callback :double-click (number :int) (text :pointer))
(define-event pick-callback :pick (text :pointer) (number :int) (state :int))
(define-event branch-open-callback :branch-open (id :int))
(define-event branch-close-callback :branch-close (id :int))
(define-event execute-leaf-callback :execute-leaf (id :int))
(define-event execute-branch-callback :execute-branch (id :int))
(define-event lines-callback :lines (lines :pointer) (count :int))
(define-event click-callback :click (line :int) (column :int) (status :string))
(define-event button-callback :button
  (button :int) (pressed :int) (x :int) (y :int) (status :pointer))
(define-event drag-begin-callback :drag-begin (x :int) (y :int))
(define-event drag-size-callback :drag-size (type :pointer))
(define-event drag-data-callback :drag-data (type :pointer) (data :pointer) (size :int))
(define-event drag-end-callback :drag-end (action :int))
(define-event dropped-callback :dropped
  (type :string) (data :pointer) (size :int) (x :int) (y :int))

;;; ---- Reading a control ----

(defparameter *value-readers*
  '((:text-input . text-value) (:textarea . text-value) (:number-input . text-value)
    (:date-input . date-value) (:checkbox . toggle-value) (:select-input . selected-option)
    (:slider . slider-value)
    (:radio-group . radio-value)
    (:combobox . combobox-value))
  "kind -> the function that reads the control's value as the program sees it.")

(defun text-value (mount)
  (text-of (attribute (mount-part mount :control) "VALUE")))

(defun date-value (mount)
  (iup->iso-date (attribute (mount-part mount :control) "VALUE")))

(defun toggle-value (mount)
  (equal "ON" (attribute (mount-part mount :control) "VALUE")))

(defun combobox-value (mount)
  (mount-prop mount :value))

(defun native-value (mount)
  (let ((reader (cdr (assoc (mount-kind mount) *value-readers*))))
    (and reader (funcall reader mount))))

(defgeneric field-entry (kind mount)
  (:documentation "A form field's part of the submit plist: (values value
present-p). The default reads the control; a kind with no reader is no field."))

(defmethod field-entry (kind mount)
  (if (assoc kind *value-readers*)
      (values (native-value mount) t)
      (values nil nil)))

(defmethod field-entry ((kind (eql :checkbox)) mount)
  ;; a checkbox sends its VALUE prop, and only when it is on
  (if (toggle-value mount)
      (values (mount-prop mount :value) t)
      (values nil nil)))

(defmethod field-entry ((kind (eql :switch)) mount)
  (field-entry :checkbox mount))

(defun form-fields (backend form)
  "The field plist of the form at FORM, read from the controls in tree order:
name as an upper-case keyword, then the value."
  (let ((fields '()))
    (labels ((walk (mount)
               (let ((name (mount-prop mount :name)))
                 (when name
                   (multiple-value-bind (value present) (field-entry (mount-kind mount) mount)
                     (when present
                       (push (intern (string-upcase name) :keyword) fields)
                       (push value fields)))))
               (mapc #'walk (child-mounts backend mount))))
      (mapc #'walk (child-mounts backend form)))
    (nreverse fields)))

(defun form-above (mount)
  (loop for above = (mount-parent mount) then (mount-parent above)
        while above
        when (eq :form (mount-kind above)) return above))

;;; ---- Handlers ----

(defun dispatch (backend mount event &rest payload)
  (apply #'ui:ui-dispatch (backend-run backend) (mount-handle mount) event payload))

(defun on-click (backend mount element)
  (declare (ignore element))
  (dispatch backend mount :click))

(defun on-submit-click (backend mount element)
  (declare (ignore element))
  (dispatch backend mount :click)
  (let ((form (form-above mount)))
    (when form
      (dispatch backend form :submit (form-fields backend form)))))

(defun on-value-changed (backend mount element)
  (declare (ignore element))
  (if (mount-prop mount :read-only)
      (put-back mount)
      (dispatch backend mount :change (native-value mount))))

(defun on-toggle (backend mount element)
  "A click on a checkbox. One with a third state went through IUP's order of the three: a
click ends the half state with on, and never sets it."
  (cond ((not (mount-note mount :three-state))
         (on-value-changed backend mount element))
        (t
         (let ((on (member (mount-prop mount :checked) '(nil :mixed))))
           (with-echo-mark (mount)
             (set-attribute element "VALUE" (on-off on)))
           (report backend mount :change :checked (and on t))))))

(defun on-switch (backend mount element)
  (declare (ignore element))
  (report backend mount :change :checked (toggle-value mount)))

(defun on-radio (backend mount element)
  ;; the toggle that goes off tells too
  (when (equal "ON" (attribute element "VALUE"))
    (let ((value (radio-value mount)))
      (unless (or (null value) (equal value (mount-prop mount :value)))
        (report backend mount :change :value value)))))

(defun on-slide (backend mount element)
  (declare (ignore element))
  (let ((value (slider-value mount)))
    (if (and (eql value (mount-prop mount :value)) (not (mount-prop mount :read-only)))
        nil
        (report backend mount :change :value value))))

(defun on-split (backend mount element)
  (let ((position (max 1 (min 99 (round (integer-attribute element "VALUE") 10)))))
    (unless (eql position (mount-prop mount :position))
      (report backend mount :change :position position))
    (content-changed backend mount)))

(defun on-link (backend mount element url)
  (declare (ignore element url))
  (let ((href (mount-prop mount :href)))
    (when (and (link-address-p href) (not (mount-secret mount)))
      (iup-open-url backend href))
    (dispatch backend mount :click)))

(defun on-list-selection (backend mount element)
  (declare (ignore element))
  (report-lines backend mount (mount-note mount :lines) (chosen-lines mount)))

(defun on-list-double-click (backend mount element number text)
  (declare (ignore element text))
  (when (plusp number)
    (activate-line backend mount (nth (1- number) (mount-note mount :lines)))))

(defun on-list-key (backend mount element key)
  (declare (ignore element))
  (when (eql key iup:+k-cr+)
    (let ((chosen (chosen-lines mount)))
      (when (= 1 (length chosen))
        (activate-line backend mount (first chosen))))))

(defun on-combobox-pick (backend mount element text number state)
  ;; the change of the text that follows is this choice and no typing
  (declare (ignore backend element text))
  (when (and (eql state 1) (plusp number))
    (setf (mount-note mount :picked) (nth (1- number) (mount-note mount :lines)))))

(defun on-combobox-change (backend mount element)
  (report-combobox backend mount (shiftf (mount-note mount :picked) nil)
                   (or (attribute element "VALUE") "")))

(defun on-tree-selection (backend mount element id status)
  ;; one call per node: they are read together afterwards
  (declare (ignore element id status))
  (unless (mount-note mount :reading)
    (setf (mount-note mount :reading) t)
    (later backend mount (lambda ()
                           (setf (mount-note mount :reading) nil)
                           (read-tree-selection backend mount)
                           ;; a commit in between left the marks alone
                           (mark-stale backend mount)
                           (fill-stale backend)))))

(defun node-line (mount id)
  (let ((lines (mount-note mount :lines)))
    (and lines (< -1 id (length lines)) (aref lines id))))

(defun on-branch (backend tree id open)
  "A person opened or closed the node ID of the tree at TREE. Rows that are not there yet are
asked for."
  (let* ((line (node-line tree id))
         (item (and line (line-mount line))))
    (when item
      (later backend item
             (lambda ()
               (report backend item :toggle :expanded open)
               ;; a commit in between may have turned the node back
               (mark-stale backend tree)
               (fill-stale backend)
               (when (and open (mount-prop item :expanded) (mount-prop item :on-range)
                          (null (child-mounts backend item)))
                 (let ((total (mount-prop item :total)))
                   (dispatch backend item :range 0
                             (if total (min total *range-size*) *range-size*)))))))))

(defun on-branch-open (backend mount element id)
  (declare (ignore element))
  (on-branch backend mount id t))

(defun on-branch-close (backend mount element id)
  (declare (ignore element))
  (on-branch backend mount id nil))

(defun on-execute-node (backend mount element id)
  (declare (ignore element))
  (activate-line backend mount (node-line mount id)))

(defun on-key (backend mount element key)
  (declare (ignore element))
  (when (eql key iup:+k-cr+)
    (dispatch backend mount :submit (text-value mount))))

(defun on-expander (backend mount element)
  (dispatch backend mount :toggle (equal "OPEN" (attribute element "STATE")))
  (content-changed backend mount))

(defun on-tab-change (backend mount element new old)
  (declare (ignore element old))
  (let ((tab (nth new (mount-prop mount :tabs))))
    ;; the program's content goes to the pane the user chose
    (activate-pane backend mount new)
    (when tab
      (dispatch backend mount :select (tab-name tab)))))

(defun on-sort (backend mount element position)
  (declare (ignore element))
  (let* ((column (and (plusp position) (nth (1- position) (mount-prop mount :columns))))
         (name (getf column :name)))
    (when (and name (getf column :sortable))
      (dispatch backend mount :sort
                (if (equal name (mount-prop mount :sort))
                    (concatenate 'string "-" name)
                    name)))))

(defun activate-table-line (backend mount line)
  (let ((row (and (plusp line) (nth (1- line) (mount-prop mount :rows)))))
    (when row
      (dispatch backend mount :activate (first row)))))

(defun on-enter-item (backend mount element line column)
  "A line got the focus. That opens the row of a table without a selection, and is the choice
in one that has a single row chosen."
  (declare (ignore element column))
  (case (selection-mode mount)
    (:none (activate-table-line backend mount line))
    (:single (when (plusp line)
               (report-table-lines backend mount (list line))))))

(defun on-table-lines (backend mount element lines count)
  (declare (ignore lines count))
  (report-table-lines backend mount
                      (loop for mark across (or (attribute element "SELECTEDLINES") "")
                            for number from 1
                            when (char= mark #\+) collect number)))

(defun on-table-click (backend mount element line column status)
  ;; STATUS is iup_isshift ... of iup.h: the button is at 4 to 6, a double click at 5
  (declare (ignore column))
  (flet ((status-p (at char) (and (< at (length status)) (char= char (char status at)))))
    (cond ((status-p 4 #\3)
           (open-context-menu backend mount nil
                              iup:+iup-mousepos+ iup:+iup-mousepos+))
          ((and (status-p 5 #\D) (not (eq :none (selection-mode mount))))
           (activate-table-line backend mount line)))
    element))

(defun on-close (backend mount element)
  (declare (ignore element))
  (unless (eq :none (dismissal mount))
    (dispatch backend mount :close)))

(defun on-resize (backend mount element width height)
  (declare (ignore element))
  (dispatch backend mount :resize width height))

(defun on-focus (backend mount element focus)
  (declare (ignore element))
  (dispatch backend mount :focus (plusp focus)))

(defun on-got-focus (backend mount element)
  "The Tab key reaches a control the window does not show. A click does not: scrolling
under the pointer would take the button's release away from the control."
  (declare (ignore backend))
  (unless (pointer-over-p element)
    (reveal mount)))

(defun on-drop (backend mount element file left x y)
  ;; IUP calls once per file, LEFT running down to 0: one message per drop
  (declare (ignore element x y))
  (push file (mount-note mount :drop))
  (when (zerop left)
    (let ((files (nreverse (mount-note mount :drop))))
      (setf (mount-note mount :drop) '())
      (dispatch backend mount :drop files))))

(defun on-alert-close (backend mount element)
  (declare (ignore element))
  (unless (eq :none (dismissal mount))
    (answer-question backend mount :close)))

(defun on-alert-button (backend mount element)
  (let* ((position (iup:iup-get-child-pos (mount-part mount :container) element))
         (button (and (not (minusp position)) (nth position (mount-prop mount :buttons)))))
    (when button
      (answer-question backend mount :button (button-label button)))))

(defun on-tray-click (backend mount element button pressed double)
  (declare (ignore element double))
  (when (eql pressed 1)
    (case button
      (1 (dispatch backend mount :click))
      ;; where IUP's tray keeps no MENU (GTK), the backend pops the menu up
      ;; itself; a backend that shows nothing pops nothing
      (3 (let ((menu (mount-part mount :menu)))
           (when (and menu (iup-backend-show backend))
             (iup:iup-popup menu iup:+iup-mousepos+ iup:+iup-mousepos+)))))))
