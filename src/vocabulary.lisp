(in-package :ui-backend-iup)

;;; The nodes ui-protocol 0.8.0 added that are one control each or a box (#5): headings,
;;; separators, progress, pictures, links, sliders, switches, radio groups, item lists,
;;; scroll areas and splits, and the note under a field. Contract: cl-stack
;;; docs/capabilities/ui.md, "UN contract". Lists and trees: rows.lisp.

;;; ---- Heading, separator, progress ----

(defparameter *heading-scales* '(2 3/2 5/4 1 7/8 3/4)
  "The size of a heading of level 1, 2 ... as a part of the text's.")

(defun heading-size (level)
  (let ((size (or (first (integers-of (iup:iup-get-global "DEFAULTFONTSIZE"))) 9)))
    (round (* size (or (nth (1- level) *heading-scales*) 1)))))

(defmethod write-prop (backend mount (kind (eql :heading)) (prop (eql :level)) value)
  (declare (ignore backend))
  (set-attribute (mount-part mount :control) "FONTSIZE"
                 (princ-to-string (heading-size (or value 1)))))

(defmethod creation-attributes ((kind (eql :separator)) mount)
  (list (cons "SEPARATOR" (if (eq :vertical (mount-prop mount :orientation))
                              "VERTICAL"
                              "HORIZONTAL"))))

(defmethod write-prop (backend mount (kind (eql :separator)) (prop (eql :orientation)) value)
  (declare (ignore value))
  (renew-control backend mount))

(defun real-text (value)
  "The real number VALUE as an attribute has it."
  (if (integerp value) (princ-to-string value) (format nil "~,6F" value)))

(defmethod creation-attributes ((kind (eql :progress)) mount)
  (list (cons "MARQUEE" (yes-no (null (shown-prop mount :value))))))

(defun write-progress (backend mount)
  (unless (renew-control backend mount)
    (let ((bar (mount-part mount :control))
          (value (shown-prop mount :value)))
      (set-attribute bar "MAX" (real-text (or (shown-prop mount :max) 1)))
      (when value
        (set-attribute bar "VALUE" (real-text value))))))

(defmethod write-prop (backend mount (kind (eql :progress)) (prop (eql :value)) value)
  (declare (ignore value))
  (write-progress backend mount))

(defmethod write-prop (backend mount (kind (eql :progress)) (prop (eql :max)) value)
  (declare (ignore value))
  (write-progress backend mount))

;;; ---- Pictures: a label with IMAGE, where IUP holds an image of that name ----

(defun write-picture (mount name text)
  "The picture called NAME, else TEXT, in the label of MOUNT."
  (let ((label (mount-part mount :control)))
    (set-attribute label "TITLE" (title-text text))
    (set-attribute label "IMAGE"
                   (and (stringp name)
                        (not (cffi:null-pointer-p (iup:iup-get-handle name)))
                        name))))

(defun write-image (mount)
  (write-picture mount (shown-prop mount :source) (shown-prop mount :alt)))

(defmethod write-prop (backend mount (kind (eql :image)) (prop (eql :source)) value)
  (declare (ignore backend value))
  (write-image mount))

(defmethod write-prop (backend mount (kind (eql :image)) (prop (eql :alt)) value)
  (declare (ignore backend value))
  (write-image mount))

(defun write-image-size (mount)
  (set-attribute (mount-part mount :control) "RASTERSIZE"
                 (size-text (mount-prop mount :width) (mount-prop mount :height))))

(defmethod write-prop (backend mount (kind (eql :image)) (prop (eql :width)) value)
  (declare (ignore backend value))
  (write-image-size mount))

(defmethod write-prop (backend mount (kind (eql :image)) (prop (eql :height)) value)
  (declare (ignore backend value))
  (write-image-size mount))

(defun write-icon (mount)
  (write-picture mount (shown-prop mount :name) (shown-prop mount :label)))

(defmethod write-prop (backend mount (kind (eql :icon)) (prop (eql :name)) value)
  (declare (ignore backend value))
  (write-icon mount))

(defmethod write-prop (backend mount (kind (eql :icon)) (prop (eql :label)) value)
  (declare (ignore backend value))
  (write-icon mount))

;;; ---- Links ----

(defparameter *link-schemes* '("https://" "http://" "mailto:")
  "What a link opens; an address with any other beginning is not handed to the system.")

(defun link-address-p (url)
  (and (stringp url)
       (some (lambda (scheme)
               (let ((end (mismatch scheme url :test #'char-equal)))
                 (or (null end) (= end (length scheme)))))
             *link-schemes*)))

(defgeneric iup-open-url (backend url)
  (:documentation "Called when a person clicks a link: open URL, an http, https or mailto
address. The method of IUP-BACKEND asks the system to, and does nothing where no window is
shown."))

(defmethod iup-open-url ((backend iup-backend) url)
  (when (iup-backend-show backend)
    (iup:iup-help url)))

;;; ---- Slider, switch, half-on checkbox ----

(defun slider-range (mount)
  "-> least, most and step of the slider at MOUNT."
  (values (or (mount-prop mount :min) 0)
          (or (mount-prop mount :max) 100)
          (or (mount-prop mount :step) 1)))

(defun slider-value (mount)
  "The value the slider at MOUNT shows, at one of its steps."
  (multiple-value-bind (least most step) (slider-range mount)
    (let ((raw (rational (iup:iup-get-double (mount-part mount :control) "VALUE"))))
      (max least (min most (+ least (* step (round (- raw (rational least))
                                                    (rational step)))))))))

(defmethod write-prop (backend mount (kind (eql :slider)) prop value)
  (declare (ignore backend value))
  (if (not (member prop '(:value :min :max :step)))
      (call-next-method)
      (multiple-value-bind (least most step) (slider-range mount)
        (let ((control (mount-part mount :control))
              (range (max 1/1000000 (- (rational most) (rational least)))))
          (set-attribute control "MIN" (real-text least))
          (set-attribute control "MAX" (real-text most))
          (set-attribute control "STEP" (real-text (/ (rational step) range)))
          (set-attribute control "VALUE" (real-text (or (mount-prop mount :value) least)))))))

(defmethod creation-attributes ((kind (eql :checkbox)) mount)
  ;; once it was half on it keeps the third state: a click may be what ends it
  (when (eq :mixed (mount-prop mount :checked))
    (setf (mount-note mount :three-state) t))
  (list (cons "3STATE" (yes-no (mount-note mount :three-state)))))

(defmethod write-prop (backend mount (kind (eql :checkbox)) (prop (eql :checked)) value)
  (declare (ignore value))
  (unless (renew-control backend mount)
    (call-next-method)))

;;; ---- Radio group: a radio with a box of toggles ----

(defun radio-toggles (mount)
  "The toggles of the radio group at MOUNT. The first is hidden and on when none is chosen:
an IUP radio always has one on."
  (element-children (mount-part mount :container)))

(defmethod write-prop (backend mount (kind (eql :radio-group)) (prop (eql :options)) value)
  (let ((box (mount-part mount :container))
        (old (radio-toggles mount)))
    (dolist (option (cons nil value))
      (let ((toggle (create-element "toggle")))
        (set-attribute toggle "TITLE" (title-text (and option (option-label option))))
        (unless option
          (write-hidden toggle t))
        (register-callbacks backend mount toggle :radio)
        (append-child box toggle)
        (map-under box toggle)))
    ;; last: GTK puts a new toggle in the group of the one before it
    (dolist (toggle old)
      (unregister-element backend toggle)
      (iup:iup-destroy toggle))
    (setf (mount-note mount :options) value)
    (write-prop backend mount kind :value (mount-prop mount :value))))

(defmethod write-prop (backend mount (kind (eql :radio-group)) (prop (eql :value)) value)
  (declare (ignore backend))
  (let ((toggle (nth (option-number value (mount-note mount :options)) (radio-toggles mount))))
    (when toggle
      (set-attribute toggle "VALUE" "ON"))))

(defmethod write-prop (backend mount (kind (eql :radio-group)) (prop (eql :legend)) value)
  (declare (ignore backend))
  (write-label mount value))

(defun radio-value (mount)
  "The value of the option that is on in the radio group at MOUNT, or NIL."
  (let ((number (position "ON" (radio-toggles mount)
                          :key (lambda (toggle) (attribute toggle "VALUE")) :test #'equal)))
    (and number (plusp number)
         (option-value (nth (1- number) (mount-note mount :options))))))

;;; ---- The note under a field: its error and its description ----

(defparameter *error-color* "192 0 0")

(defun told-error (backend mount)
  "The error of the field at MOUNT as text, or NIL. Of a secret field: what an agent is told."
  (let ((error (mount-prop mount :error)))
    (when (and error (mount-secret mount))
      (setf error (ui:ui-told-prop (backend-run backend) (mount-handle mount) :error error)))
    (cond ((null error) nil)
          ((eq error :redacted) *marks*)
          (t (text-of error)))))

(defun write-note (backend mount)
  "The lines under the control of MOUNT: the error, in red, and the description."
  (when (shape-hideable (mount-shape mount))
    (let* ((error (told-error backend mount))
           (lines (remove nil (list error (shown-prop mount :description))))
           (note (mount-part mount :note)))
      (when (and lines (null note))
        (setf note (create-element "label")
              (mount-part mount :note) note)
        (map-under (wrapped-box mount) (append-child (wrapped-box mount) note)))
      (when note
        (set-attribute note "TITLE" (title-text (format nil "~{~A~^~%~}" lines)))
        (set-attribute note "FGCOLOR" (and error *error-color*))
        (write-hidden note (null lines))))))

(defmethod write-prop (backend mount kind (prop (eql :error)) value)
  (declare (ignore kind value))
  (write-note backend mount))

(defmethod write-prop (backend mount kind (prop (eql :description)) value)
  (declare (ignore kind value))
  (write-note backend mount))

;;; ---- Toolbar ----

(defmethod write-prop (backend mount (kind (eql :toolbar)) (prop (eql :orientation)) value)
  (declare (ignore value))
  (let ((class (iup-control-class backend (mount-node mount))))
    (unless (string-equal class (iup:iup-get-class-name (mount-part mount :control)))
      (replace-box backend mount class))))

;;; ---- Item list: each child in a box with its mark ----

(defun number-items (backend mount)
  "Write the mark in front of each item of the list at MOUNT."
  (loop for child in (child-mounts backend mount)
        for box = (mount-note child :item-box)
        with number = 0
        when box
          do (set-attribute (first (element-children box)) "TITLE"
                            (if (mount-prop mount :ordered)
                                (format nil "~D." (incf number))
                                (string (code-char #x2022))))))

(defmethod write-prop (backend mount (kind (eql :item-list)) (prop (eql :ordered)) value)
  (declare (ignore value))
  (number-items backend mount))

(defmethod place-child (backend (placement (eql :item)) parent child)
  (let ((outer (mount-part child :outer)))
    (when outer
      (let ((list (mount-part parent :container))
            (next (find-if (lambda (sibling) (mount-note sibling :item-box))
                           (rest (member child (child-mounts backend parent)))))
            (box (create-element "hbox")))
        (append-child box (create-element "label"))
        (insert-child list (and next (mount-note next :item-box)) box)
        (map-under list box)
        (append-child box outer)
        (map-under box outer)
        (setf (mount-note child :item-box) box)
        (number-items backend parent)
        t))))

(defmethod unplace-child (backend (placement (eql :item)) parent child)
  (let ((box (shiftf (mount-note child :item-box) nil)))
    (iup:iup-detach (mount-part child :outer))
    (when box
      (iup:iup-destroy box))
    (number-items backend parent)))

;;; ---- Split: two panes ----

(defun build-pane (split)
  "A pane of SPLIT -> the box for its children. Two empty boxes make it take the room there is
both ways: IUP gives a split no more than its panes ask for."
  (flet ((box (parent class)
           (let ((box (append-child parent (create-element class))))
             (set-attribute box "MARGIN" "0x0")
             (set-attribute box "GAP" "0")
             box)))
    (let* ((pane (box split "hbox"))
           (content (box pane "vbox")))
      (append-child (box content "hbox") (create-element "fill"))
      (append-child (box pane "vbox") (create-element "fill"))
      content)))

(defmethod build-parts (backend (kind (eql :split)) mount control)
  (declare (ignore backend))
  (setf (mount-parts mount)
        (list :outer control :control control
              :first (build-pane control) :second (build-pane control))))

(defmethod creation-attributes ((kind (eql :split)) mount)
  ;; ORIENTATION is that of the bar between the panes
  (list (cons "ORIENTATION" (if (eq :vertical (mount-prop mount :direction))
                                "HORIZONTAL"
                                "VERTICAL"))))

(defun replace-split (backend mount)
  "A new split in the place of MOUNT's, with the panes' children: the way it is divided is for
life."
  (let* ((old (mount-part mount :control))
         (parent (iup:iup-get-parent old))
         (new (create-element (iup-control-class backend (mount-node mount)))))
    (prepare-control backend (mount-shape mount) new)
    (build-parts backend :split mount new)
    (write-creation-attributes mount)
    (connect-control backend mount)
    (insert-child parent old new)
    (map-under parent new)
    (arrange-panes backend mount)
    (unregister-element backend old)
    (iup:iup-destroy old)
    (setf (backend-dirty backend) t)))

(defmethod write-prop (backend mount (kind (eql :split)) (prop (eql :direction)) value)
  (declare (ignore value))
  (cond ((equal (mount-note mount :created) (creation-attributes kind mount)))
        ((mapped-p (mount-part mount :control))
         (replace-split backend mount)
         (write-props backend mount (remove :direction (mount-props mount) :key #'car)))
        (t (write-creation-attributes mount))))

(defun arrange-panes (backend split)
  "The first child of the split at SPLIT is in the first pane, every other in the second."
  (let ((children (remove :pane (child-mounts backend split)
                          :key #'mount-placement :test-not #'eq)))
    (loop for child in children
          for outer = (mount-part child :outer)
          for pane = (mount-part split :first) then (mount-part split :second)
          when (and outer (not (cffi:pointer-eq pane (iup:iup-get-parent outer))))
            do (cond ((detached-p outer)
                      (append-child pane outer)
                      (map-under pane outer))
                     (t
                      (checked-status (iup:iup-reparent outer pane (cffi:null-pointer))
                                      "IupReparent"))))))

(defmethod place-child (backend (placement (eql :pane)) parent child)
  (when (mount-part child :outer)
    (arrange-panes backend parent)
    t))

(defmethod unplace-child (backend (placement (eql :pane)) parent child)
  (declare (ignore backend parent))
  (iup:iup-detach (mount-part child :outer)))

;;; ---- Scroll: a scroll box ----

(defparameter *scroll-room* 200
  "The most pixels a scroll area asks for along the way it scrolls; it takes the room there is.")

(defparameter *scrollbar-room* 20)

(defun scroll-box-class (mount)
  (if (eq :horizontal (mount-prop mount :direction)) "hbox" "vbox"))

(defmethod build-parts (backend (kind (eql :scroll)) mount control)
  (declare (ignore backend))
  (setf (mount-parts mount)
        (list :outer control :control control
              :container (append-child control (create-element "vbox")))))

(defmethod write-prop (backend mount (kind (eql :scroll)) (prop (eql :direction)) value)
  (declare (ignore value))
  (let ((old (mount-part mount :container))
        (class (scroll-box-class mount)))
    (unless (string-equal class (iup:iup-get-class-name old))
      (let ((area (mount-part mount :control))
            (box (create-element class)))
        (insert-child area old box)
        (map-under area box)
        (move-content backend mount box)
        (iup:iup-destroy old)))))

(defun scrolls-below (backend mount)
  "The scroll areas in the dialog of MOUNT, the inner ones first."
  (loop for child in (child-mounts backend mount)
        unless (dialog-shape-p (mount-shape child))
          append (scrolls-below backend child)
          and when (eq :scroll (mount-kind child))
                collect child))

(defun size-scrolls (backend mount)
  "Ask for each scroll area in the dialog of MOUNT the room of its content, but no more than
*SCROLL-ROOM* the way it scrolls: IUP's scroll box asks for none."
  (dolist (scroll (scrolls-below backend mount))
    (iup:iup-refresh (mount-part mount :control))
    (multiple-value-bind (width height)
        (size-attribute (mount-part scroll :container) "NATURALSIZE")
      (let ((direction (mount-prop scroll :direction)))
        (set-attribute (mount-part scroll :control) "RASTERSIZE"
                       (size-text (if (eq direction :vertical)
                                      (+ width *scrollbar-room*)
                                      (min width *scroll-room*))
                                  (if (eq direction :horizontal)
                                      (+ height *scrollbar-room*)
                                      (min height *scroll-room*))))))))
