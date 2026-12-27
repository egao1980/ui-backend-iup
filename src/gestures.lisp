(in-package :ui-backend-iup)

;;; What a person does at a node and not to its value (#5): context menus, popovers, the
;;; dismissal of both kinds of dialog, drags and drops. Contract: cl-stack
;;; docs/capabilities/ui.md, "UN contract" and "Drops: the source, and a dropped text".

;;; ---- Rows under the pointer and under the focus ----

(defun line-mount-at (mount index)
  (let ((lines (mount-note mount :lines)))
    (when (and lines (< -1 index (length lines)))
      (line-mount (elt lines index)))))

(defun row-at (mount x y)
  "The row of the listbox or the tree at MOUNT under X, Y of its control, or NIL."
  (let ((control (mount-part mount :control)))
    (case (mount-kind mount)
      ;; an item is counted from 1, a node from 0
      (:listbox (line-mount-at mount (1- (iup:iup-convert-xy-to-pos control x y))))
      (:tree (line-mount-at mount (iup:iup-convert-xy-to-pos control x y))))))

(defun row-with-focus (mount)
  (case (mount-kind mount)
    (:listbox (let ((line (first (chosen-lines mount)))) (and line (line-mount line))))
    (:tree (line-mount-at mount (integer-attribute (mount-part mount :control) "VALUE")))))

;;; ---- Context menus: a menu that is a child of the window ----

(defmethod place-child (backend (placement (eql :context-menu)) parent child)
  (declare (ignore parent))
  (plain-menu backend child)
  t)

(defmethod unplace-child (backend (placement (eql :context-menu)) parent child)
  (declare (ignore parent))
  (setf (backend-popups backend) (remove child (backend-popups backend) :key #'first)))

(defgeneric iup-popup-menu (backend menu x y)
  (:documentation "Called when a person asks for a context menu: pop MENU, an Ihandle*, up at X, Y
on the screen. The method of IUP-BACKEND does nothing where no window is shown."))

(defmethod iup-popup-menu ((backend iup-backend) menu x y)
  (when (iup-backend-show backend)
    (iup:iup-popup menu x y)))

(defun context-menu-for (backend mount)
  "-> the menu for the node at MOUNT and the node that names it: MOUNT or the nearest one above
with a :CONTEXT-MENU. NIL when there is none, or no menu of that name."
  (let* ((target (loop for above = mount then (mount-parent above)
                       while above
                       when (mount-prop above :context-menu) return above))
         (window (loop for above = target then (mount-parent above)
                       while above
                       when (eq :window (mount-kind above)) return above)))
    (when window
      (values (find-if (lambda (child)
                         (and (eq :context-menu (mount-placement child))
                              (equal (mount-prop target :context-menu)
                                     (ui:ui-handle-key (backend-run backend)
                                                       (mount-handle child)))))
                       (child-mounts backend window))
              target))))

(defun open-context-menu (backend mount row x y)
  "A person asked for the context menu of ROW, or of the node at MOUNT -> true when there is
one. The program hears of it first; the menu is up after its next step."
  (multiple-value-bind (menu target) (context-menu-for backend (or row mount))
    (when menu
      (dispatch backend menu :open (key-path backend target))
      (setf (backend-popups backend) (append (backend-popups backend) (list (list menu x y))))
      (post-message backend)
      t)))

(defun answer-popups (backend)
  "UI thread, outside every op and batch: show the context menus that were asked for."
  (loop for (menu x y) = (pop (backend-popups backend))
        while menu
        when (eq menu (find-mount backend (mount-handle menu)))
          do (iup-popup-menu backend (mount-part menu :control) x y)))

(defparameter *right-button* (char-code #\3))

(defun on-button (backend mount element button pressed x y status)
  (declare (ignore element status))
  (if (and (eql button *right-button*) (eql pressed 1)
           (open-context-menu backend mount (row-at mount x y)
                              iup:+iup-mousepos+ iup:+iup-mousepos+))
      :ignore
      :default))

;;; ---- Keys a dialog hears when the control with the focus leaves them ----

(defparameter *menu-keys* (list iup:+k-menu+ iup:+k-shift-f10+))

(defun dismissal (mount)
  "What the :DISMISS of the dialog or popover at MOUNT says; NIL for any other node."
  (let ((cell (assoc :dismiss (mount-props mount))))
    (cond (cell (cdr cell))
          ((eq :popover (mount-kind mount)) :any)
          ((eq :dialog (mount-kind mount)) :request))))

(defun screen-position (element)
  "-> x and y of ELEMENT on the screen."
  (let ((place (integers-of (or (attribute element "SCREENPOSITION") ""))))
    (values (or (first place) 0) (or (second place) 0))))

(defun open-menu-at-focus (backend)
  (let* ((element (iup:iup-get-focus))
         (mount (and (not (cffi:null-pointer-p element))
                     (car (find-element backend element)))))
    (when (mount-p mount)
      (multiple-value-bind (x y) (screen-position element)
        (multiple-value-bind (width height) (size-attribute element "RASTERSIZE")
          (open-context-menu backend mount (row-with-focus mount)
                             (+ x (floor width 4)) (+ y (floor height 2))))))))

(defun on-dialog-key (backend mount element key)
  (declare (ignore element))
  (cond ((and (eql key iup:+k-esc+) (member (dismissal mount) '(:request :any)))
         (dispatch backend mount :close)
         :ignore)
        ((and (member key *menu-keys*) (open-menu-at-focus backend))
         :ignore)
        (t :continue)))

;;; ---- Popovers: a dialog without a frame, at its anchor ----

(defun on-popover-focus (backend mount element focus)
  "A click elsewhere takes the focus away. What the popover itself opened may have it."
  (declare (ignore element))
  (when (and (zerop focus) (eq :any (dismissal mount))
             (notany (lambda (above)
                       (and (not (eq above mount)) (below-p above mount)))
                     (backend-toplevels backend)))
    (dispatch backend mount :close)))

(defun below-p (mount above)
  (loop for parent = (mount-parent mount) then (mount-parent parent)
        while parent
        thereis (eq parent above)))

(defun anchor-element (backend mount)
  "The element the popover at MOUNT belongs to -> it, and true when it is a dialog. The
sibling its :ANCHOR names, else its parent."
  (let* ((parent (mount-parent mount))
         (name (mount-prop mount :anchor))
         (sibling (and name parent
                       (find-if (lambda (child)
                                  (and (equal name (ui:ui-handle-key (backend-run backend)
                                                                     (mount-handle child)))
                                       (mount-part child :outer)))
                                (child-mounts backend parent))))
         (anchor (or sibling
                     ;; a row has no element: its collection
                     (loop for above = parent then (mount-parent above)
                           while above
                           when (mount-part above :outer) return above))))
    (when anchor
      (if (dialog-shape-p (mount-shape anchor))
          ;; what the dialog holds: its own corner is the one of its title
          (values (or (mount-part anchor :viewport) (mount-part anchor :outer)) t)
          (values (mount-part anchor :outer) nil)))))

(defun popover-place (backend mount)
  "Where the popover at MOUNT goes -> x and y: under its anchor, over it when there is no room,
and inside the work area. At the upper left of the content of a dialog."
  (multiple-value-bind (anchor dialog-p) (anchor-element backend mount)
    (multiple-value-bind (width height) (dialog-size mount)
      (destructuring-bind (left top area-width area-height)
          (work-area-of backend (or (owner-dialog mount) (mount-part mount :control)))
        (multiple-value-bind (x y) (if anchor (screen-position anchor) (values left top))
          (let ((below (if (and anchor (not dialog-p))
                           (+ y (nth-value 1 (size-attribute anchor "RASTERSIZE")))
                           y)))
            (values (max left (min x (- (+ left area-width) width)))
                    (cond ((<= (+ below height) (+ top area-height)) below)
                          ((>= (- y height) top) (- y height))
                          (t (max top (- (+ top area-height) height)))))))))))

(defmethod present (backend (how (eql :popover)) mount)
  (let* ((new (not (mount-note mount :presented)))
         (dialog (if new (map-dialog backend mount) (mount-part mount :control))))
    (when (and (not new) (backend-dirty backend))
      (grow-dialog backend mount))
    (when (and (iup-backend-show backend) (or new (backend-dirty backend)))
      (multiple-value-bind (x y) (popover-place backend mount)
        (cond (new (checked-status (iup:iup-show-xy dialog x y) "IupShowXY"))
              ((not (and (= x (integer-attribute dialog "X"))
                         (= y (integer-attribute dialog "Y"))))
               (move-dialog dialog x y)))))))

;;; ---- Drags ----
;;; The data of a drag stays in the process: IUP carries one byte of a type of our own, and
;;; the backend remembers the node.

(defparameter *drag-type* "application/x-ui-backend-iup-node")

(defun allow-drag (mount)
  (let ((control (mount-part mount :control)))
    (set-attribute control "DRAGTYPES" *drag-type*)
    (dolist (signature '(:drag-begin :drag-size :drag-data :drag-end))
      (add-callback control signature))
    (set-attribute control "DRAGSOURCE" "YES")))

(defun allow-drop (mount)
  (let ((control (mount-part mount :control)))
    (set-attribute control "DROPTYPES" *drag-type*)
    (add-callback control :dropped)
    (set-attribute control "DROPTARGET" "YES")))

(defmethod write-prop (backend mount kind (prop (eql :drag)) value)
  (declare (ignore backend kind))
  (when value (allow-drag mount)))

(defmethod write-prop (backend mount kind (prop (eql :on-drop)) value)
  (declare (ignore backend))
  (when (and value (not (eq kind :window))) (allow-drop mount)))

(defun allow-row-drags (backend mount lines)
  "The control of MOUNT takes part in drags when one of its rows does."
  (declare (ignore backend))
  (flet ((some-row (prop)
           (some (lambda (line) (and (line-mount line) (mount-prop (line-mount line) prop)))
                 lines)))
    (when (some-row :drag) (allow-drag mount))
    (when (some-row :on-drop) (allow-drop mount))))

(defun on-drag-begin (backend mount element x y)
  (declare (ignore element))
  (let ((source (find-if (lambda (source) (and source (mount-prop source :drag)))
                         (list (row-at mount x y) mount))))
    (setf (backend-dragged backend) source)
    (if source :default :ignore)))

(defun on-drag-size (backend mount element type)
  (declare (ignore backend mount element type))
  1)

(defun on-drag-data (backend mount element type data size)
  (declare (ignore backend mount element type))
  (dotimes (i size)
    (setf (cffi:mem-aref data :uint8 i) 0)))

(defun on-drag-end (backend mount element action)
  (declare (ignore mount element action))
  (setf (backend-dragged backend) nil))

(defun on-node-dropped (backend mount element type data size x y)
  "A node of this program was dropped on the node at MOUNT: on its row there when that takes
drops, else on MOUNT itself, in front of the row."
  (declare (ignore element type data size))
  (let* ((source (shiftf (backend-dragged backend) nil))
         (row (row-at mount x y))
         (on-row (and row (mount-prop row :on-drop)))
         (target (if on-row row mount)))
    (when (and source (eq source (find-mount backend (mount-handle source)))
               (mount-prop target :on-drop))
      (let ((before (and row (not on-row)
                         (eq mount (mount-parent row))
                         (ui:ui-handle-key (backend-run backend) (mount-handle row))))
            (ui:*ui-drop-source* (mount-handle source)))
        (dispatch backend target :drop (mount-prop source :drag)
                  (if before :before :on) before)))))

;;; ---- A text dropped on a window ----

(defparameter *text-types*
  #+(or win32 windows) '(("UNICODETEXT" :utf-16le 2) ("TEXT" :latin-1 1))
  #-(or win32 windows) '(("UTF8_STRING" :utf-8 1) ("text/plain;charset=utf-8" :utf-8 1)
                         ("TEXT" :utf-8 1))
  "Name of the type, how it is encoded, and the bytes a character has at least; best first.")

(defmethod write-prop (backend mount (kind (eql :window)) (prop (eql :on-drop-text)) value)
  (declare (ignore backend))
  (let ((dialog (mount-part mount :control)))
    (set-attribute dialog "DROPTYPES" (format nil "~{~A~^,~}" (mapcar #'first *text-types*)))
    (set-attribute dialog "DROPTARGET" (yes-no value))))

(defun dropped-text (type data size)
  "The text of SIZE bytes at DATA, of the type named TYPE; no more than one character over the
limit is read. NIL for another type, or bytes that are no text."
  (destructuring-bind (&optional name encoding width)
      (assoc type *text-types* :test #'string-equal)
    (when name
      (let* ((limit (1+ ui:+ui-dropped-text-limit+))
             ;; UTF-8 has up to four bytes a character
             (bytes (min size (* limit (if (eq encoding :utf-8) 4 width))))
             (text (handler-case
                       (cffi:foreign-string-to-lisp data :count (* width (floor bytes width))
                                                         :encoding encoding)
                     (error () nil))))
        (when text
          (subseq text 0 (min limit (or (position (code-char 0) text) (length text)))))))))

(defun field-under (backend mount x y)
  "The text field below MOUNT that a person can write in and that has the screen's X, Y, or NIL."
  (dolist (child (child-mounts backend mount))
    (if (and (member (mount-kind child) *caret-kinds*)
             (mount-prop child :enabled) (not (mount-prop child :read-only)))
        (let ((control (mount-part child :control)))
          (multiple-value-bind (left top) (screen-position control)
            (multiple-value-bind (width height) (size-attribute control "RASTERSIZE")
              (when (and (yes-p (attribute control "VISIBLE"))
                         (< -1 (- x left) width) (< -1 (- y top) height))
                (return child)))))
        (let ((found (and (not (dialog-shape-p (mount-shape child)))
                          (field-under backend child x y))))
          (when found (return found))))))

(defun on-text-dropped (backend mount element type data size x y)
  (let ((text (dropped-text type data size)))
    (when text
      (multiple-value-bind (left top) (screen-position element)
        (let ((field (field-under backend mount (+ left x) (+ top y))))
          (cond (field
                 (with-echo-mark (field)
                   (insert-at-caret field text))
                 (dispatch backend field :change (field-text (mount-part field :control))))
                (t (dispatch backend mount :drop-text text))))))))
