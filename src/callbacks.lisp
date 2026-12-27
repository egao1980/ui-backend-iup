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
     (:line-text     :ih-i   "K_ANY"           on-key            :continue)
     (:toggle        :ih     "VALUECHANGED_CB" on-value-changed  :default)
     (:list          :ih     "VALUECHANGED_CB" on-value-changed  :default)
     (:datepick      :ih     "VALUECHANGED_CB" on-value-changed  :default)
     (:expander      :ih     "ACTION"          on-expander       :default)
     (:tabs          :ih-ii  "TABCHANGEPOS_CB" on-tab-change     :default)
     (:table         :ih-i   "SORT_CB"         on-sort           :ignore)
     (:table         :ih-ii  "ENTERITEM_CB"    on-enter-item     :default)
     (:window        :ih     "CLOSE_CB"        on-close          :ignore)
     (:window        :ih-ii  "RESIZE_CB"       on-resize         :default)
     (:window        :ih-i   "FOCUS_CB"        on-focus          :default)
     (:window        :drop   "DROPFILES_CB"    on-drop           :default)
     (:dialog        :ih     "CLOSE_CB"        on-close          :ignore)
     (:alert         :ih     "CLOSE_CB"        on-close          :ignore)
     (:alert-button  :ih     "ACTION"          on-alert-button   :default)
     (:tray          :ih-iii "TRAYCLICK_CB"    on-tray-click     :default)
     (:timer         :ih     "ACTION_CB"       on-timer          :default)
     (:message       :post   "POSTMESSAGE_CB"  on-post-message   :handler))
   ;; every control the Tab key reaches
   (loop for role in '(:button :submit-button :text :line-text :toggle :list :datepick
                       :tabs :table :code-block)
         collect (list role :got-focus "GETFOCUS_CB" 'on-got-focus :default)))
  "The callback table. RESULT is what the C callback returns: IUP_DEFAULT,
IUP_IGNORE (CLOSE_CB never lets IUP close a window; SORT_CB keeps IUP from
sorting the rows itself), IUP_CONTINUE, or :HANDLER for what the handler
returns. A handler gets the backend, the subject, the element and the C
arguments after it.")

(defparameter *signatures*
  ;; signature, the C callback, what it returns for an element the table does not hold
  '((:ih     ih-callback     :ignore)
    (:got-focus got-focus-callback :default)
    (:ih-i   ih-i-callback   :default)
    (:ih-ii  ih-ii-callback  :default)
    (:ih-iii ih-iii-callback :default)
    (:drop   drop-callback   :default)
    (:post   post-callback   :default))
  "One CFFI callback per C signature. int (*)(Ihandle*) is CLOSE_CB's: an
element that is gone still answers IUP_IGNORE.")

(defun callback-result (result)
  (ecase result
    (:default iup:+iup-default+)
    (:ignore iup:+iup-ignore+)
    (:continue iup:+iup-continue+)
    (:close iup:+iup-close+)))

(defun role-callbacks (role)
  (remove role *callbacks* :key #'first :test-not #'eq))

(defun find-callback (role signature)
  (find-if (lambda (row) (and (eq role (first row)) (eq signature (second row))))
           *callbacks*))

(defun register-callbacks (backend subject element role)
  "Set the callbacks of ROLE on ELEMENT and enter it in the element table."
  (when role
    (register-element backend element subject role)
    (dolist (row (role-callbacks role))
      (destructuring-bind (signature name) (subseq row 1 3)
        (iup:iup-set-callback element name
                              (cffi:get-callback (second (assoc signature *signatures*)))))))
  element)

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

;;; ---- Reading a control ----

(defparameter *value-readers*
  '((:text-input . text-value) (:textarea . text-value) (:number-input . text-value)
    (:date-input . date-value) (:checkbox . toggle-value) (:select-input . selected-option))
  "kind -> the function that reads the control's value as the program sees it.")

(defun text-value (mount)
  (text-of (attribute (mount-part mount :control) "VALUE")))

(defun date-value (mount)
  (iup->iso-date (attribute (mount-part mount :control) "VALUE")))

(defun toggle-value (mount)
  (equal "ON" (attribute (mount-part mount :control) "VALUE")))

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

(defparameter *return-key* 13
  "The key code K_ANY gets for Return (iupkey.h is not bound).")

(defun on-key (backend mount element key)
  (declare (ignore element))
  (when (eql key *return-key*)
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

(defun on-enter-item (backend mount element line column)
  (declare (ignore element column))
  (let ((row (and (plusp line) (nth (1- line) (mount-prop mount :rows)))))
    (when row
      (dispatch backend mount :activate (first row)))))

(defun on-close (backend mount element)
  (declare (ignore element))
  (dispatch backend mount :close))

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

(defun on-alert-button (backend mount element)
  (let* ((position (iup:iup-get-child-pos (mount-part mount :container) element))
         (button (and (not (minusp position)) (nth position (mount-prop mount :buttons)))))
    (when button
      (dispatch backend mount :button (button-label button)))))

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
