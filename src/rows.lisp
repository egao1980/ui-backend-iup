(in-package :ui-backend-iup)

;;; Collections whose rows are lines of one control (#5): a listbox and a combobox in an
;;; IupList, a tree in an IupTree, and the selection of a table. A row has a mount and no
;;; element. Whatever changes one makes the collection stale, and BACKEND-COMMIT writes the
;;; lines that differ. Rows the program has not mounted are shown as one line that says how
;;; many they are; choosing it asks the program for them (:RANGE).

(defparameter *range-size* 20
  "The most rows one :RANGE asks for.")

(defstruct (line (:constructor make-line (mount text &key (depth 0) kind owner start count)))
  "One line of a list or a tree."
  mount                                 ; the row it shows; NIL for rows that are not mounted
  text
  depth                                 ; from 0, in a tree
  kind                                  ; "LEAF" or "BRANCH", in a tree
  owner start count)                    ; not mounted: whose rows, and which to ask for

;;; ---- Stale collections ----

(defun collection-of (mount)
  "The collection the row at MOUNT is a line of, or NIL."
  (loop for above = mount then (mount-parent above)
        while above
        unless (shape-row (mount-shape above))
          return (and (member (mount-kind above) '(:listbox :tree :combobox)) above)))

(defun mark-stale (backend mount)
  (pushnew mount (backend-stale backend)))

(defun row-changed (backend row)
  (let ((collection (collection-of row)))
    (when collection
      (mark-stale backend collection))))

(defgeneric fill-collection (backend kind mount)
  (:documentation "Make the lines and the selection of the control of MOUNT, of KIND, what
its rows and props say. NIL when it has to wait for the control to be mapped."))

(defun fill-stale (backend)
  (dolist (mount (shiftf (backend-stale backend) '()))
    (when (eq mount (find-mount backend (mount-handle mount)))
      (unless (with-echo-mark (mount)
                (fill-collection backend (mount-kind mount) mount))
        (mark-stale backend mount)))))

(defmethod place-child (backend (placement (eql :row)) parent child)
  (declare (ignore child))
  (row-changed backend parent)
  t)

(defmethod unplace-child (backend (placement (eql :row)) parent child)
  (declare (ignore child))
  (row-changed backend parent))

;;; ---- Lines ----

(defun row-text (mount)
  "What the line of the row at MOUNT says: its label, and its description after a dash."
  (let ((label (text-of (shown-prop mount :label)))
        (description (shown-prop mount :description)))
    (if description
        (format nil "~A ~C ~A" label (code-char #x2014) description)
        label)))

(defun missing-line (mount start count &rest keys)
  "The line for the rows of MOUNT from START on that are not mounted, COUNT of them, or NIL
when their number is not known. START is where to ask from."
  (apply #'make-line nil
         (format nil "~C~@[ ~D more~]" (code-char #x2026) count)
         :owner mount :start start :count (if count (min count *range-size*) *range-size*)
         keys))

(defun collection-lines (backend mount row-lines &rest keys)
  "The lines of the collection at MOUNT: what ROW-LINES gives for each mounted row, and a
line before and after them for the rows that are not mounted."
  (let* ((rows (remove-if-not (lambda (child) (shape-row (mount-shape child)))
                              (child-mounts backend mount)))
         (offset (or (mount-prop mount :offset) 0))
         (indices (mount-prop mount :indices))
         (first (or (first indices) offset))
         (end (if indices (1+ (first (last indices))) (+ offset (length rows))))
         (total (mount-prop mount :total))
         ;; a number that is not known is told where it says something: in a lazy item, and
         ;; where the program answers :RANGE
         (open-ended (and (null total)
                          (or (mount-prop mount :on-range) (eq :tree-item (mount-kind mount))))))
    (append (when (plusp first)
              (let ((start (max 0 (- first *range-size*))))
                (list (let ((line (apply #'missing-line mount start first keys)))
                        (setf (line-count line) (- first start))
                        line))))
            (loop for row in rows append (funcall row-lines row))
            (cond ((and total (< end total))
                   (list (apply #'missing-line mount end (- total end) keys)))
                  (open-ended
                   (list (apply #'missing-line mount end nil keys)))))))

(defun list-lines (backend mount)
  (collection-lines backend mount (lambda (row) (list (make-line row (row-text row))))))

(defun line-key (tree line)
  "The selection key of LINE, a row: its key, or in the tree at TREE its key path from it."
  (labels ((key (mount) (ui:ui-handle-key (backend-run (started-backend)) (mount-handle mount))))
    (if (null tree)
        (key (line-mount line))
        (loop with path = '()
              for mount = (line-mount line) then (mount-parent mount)
              until (or (null mount) (eq mount tree))
              do (push (key mount) path)
              finally (return path)))))

(defun tree-or-nil (mount)
  (and (eq :tree (mount-kind mount)) mount))

;;; ---- Selection ----

(defun selection-mode (mount)
  (or (mount-prop mount :selection-mode) :none))

(defun shown-selection (mount)
  (and (not (eq :none (selection-mode mount)))
       (mount-prop mount :selected)))

(defparameter *handler-props*
  '((:change . :on-change) (:select . :on-select) (:toggle . :on-toggle) (:search . :on-search))
  "event -> the prop that holds its handler.")

(defun show-again (backend mount prop)
  "The control of MOUNT shows PROP as the program has it."
  (with-echo-mark (mount)
    (write-shown backend mount prop (mount-prop mount prop)))
  (fill-stale backend))

(defun report (backend mount event prop value)
  "A person made PROP of the node at MOUNT VALUE: tell the program. A node that is read-only,
and a program that refuses it, have the control go back."
  (let ((before (mount-prop mount prop)))
    (cond ((mount-prop mount :read-only)
           (show-again backend mount prop))
          (t
           (setf (mount-prop mount prop) value)
           (unless (or (dispatch backend mount event value)
                       (member prop (mount-note mount :owned))
                       (null (mount-prop mount (cdr (assoc event *handler-props*)))))
             (setf (mount-prop mount prop) before)
             (show-again backend mount prop))))))

(defun report-selection (backend mount keys known)
  "A person left KEYS chosen, of the KNOWN keys a line stands for. The selection keeps the
order of choosing, and what it has of rows that are not mounted."
  (let* ((before (mount-prop mount :selected))
         (now (if (eq :multiple (selection-mode mount))
                  (append (remove-if (lambda (key)
                                       (and (member key known :test #'equal)
                                            (not (member key keys :test #'equal))))
                                     before)
                          (remove-if (lambda (key) (member key before :test #'equal)) keys))
                  keys)))
    (cond ((eq :none (selection-mode mount))
           (show-again backend mount :selected))
          ((not (equal now before))
           (report backend mount :select :selected now)))))

(defun ask-for-rows (backend line)
  (let ((owner (line-owner line)))
    (when (mount-prop owner :on-range)
      (dispatch backend owner :range (line-start line) (line-count line)))))

(defun report-lines (backend mount lines chosen)
  "A person left the lines CHOSEN of LINES marked. One that stands for rows that are not
mounted asks for them; it and a row that is not enabled are not chosen."
  (let* ((tree (tree-or-nil mount))
         (rows (remove nil lines :key #'line-mount))
         (missing (find nil chosen :key #'line-mount))
         (before (mount-prop mount :selected))
         (keys (loop for line in chosen
                     when (line-mount line) collect (line-key tree line))))
    (cond (missing
           (show-again backend mount :selected)
           (ask-for-rows backend missing))
          ((loop for line in chosen
                 for key in keys
                 thereis (and (not (mount-prop (line-mount line) :enabled))
                              (not (member key before :test #'equal))))
           (show-again backend mount :selected))
          (t
           (report-selection backend mount keys
                             (loop for line in rows collect (line-key tree line)))))))

(defun activate-line (backend mount line)
  "A person opened LINE of the collection at MOUNT: a double click, or Return."
  (cond ((null line))
        ((null (line-mount line)) (ask-for-rows backend line))
        ((mount-prop (line-mount line) :enabled)
         (dispatch backend mount :activate (line-key (tree-or-nil mount) line)))))

;;; ---- Lists ----

(defun write-list-lines (mount lines)
  "The texts of LINES in the list of MOUNT; only those that differ are written."
  (let* ((list (mount-part mount :control))
         (old (mount-note mount :lines))
         (count (length lines)))
    (loop for line in lines
          for number from 1
          for before = (pop old)
          unless (and before (string= (line-text before) (line-text line)))
            do (set-attribute list (princ-to-string number) (line-text line)))
    (set-attribute list (princ-to-string (1+ count)) nil)
    (setf (mount-note mount :lines) lines)))

(defmethod creation-attributes ((kind (eql :listbox)) mount)
  (list (cons "MULTIPLE" (yes-no (eq :multiple (selection-mode mount))))))

(defmethod write-prop (backend mount (kind (eql :listbox)) prop value)
  (declare (ignore value))
  (cond ((not (member prop '(:selection-mode :selected :total :offset :indices :on-range)))
         (call-next-method))
        (t
         (when (eq prop :selection-mode)
           (renew-control backend mount))
         (mark-stale backend mount))))

(defun write-list-selection (mount lines)
  (let* ((list (mount-part mount :control))
         (selected (shown-selection mount))
         (marks (loop for line in lines
                      collect (and (line-mount line)
                                   (member (line-key nil line) selected :test #'equal)))))
    (set-attribute list "VALUE"
                   (if (eq :multiple (selection-mode mount))
                       (format nil "~{~:[-~;+~]~}" marks)
                       (princ-to-string (let ((at (position nil marks :test-not #'eq)))
                                          (if at (1+ at) 0)))))))

(defparameter *list-lines* '(3 10)
  "The least and the most lines a listbox is high.")

(defmethod fill-collection (backend (kind (eql :listbox)) mount)
  (let ((lines (list-lines backend mount)))
    (set-attribute (mount-part mount :control) "VISIBLELINES"
                   (princ-to-string (max (first *list-lines*)
                                         (min (second *list-lines*) (length lines)))))
    (write-list-lines mount lines)
    (write-list-selection mount lines)
    (allow-row-drags backend mount lines)
    t))

(defun chosen-lines (mount)
  "The lines of the list of MOUNT that are marked."
  (let ((value (or (attribute (mount-part mount :control) "VALUE") ""))
        (lines (mount-note mount :lines)))
    (if (eq :multiple (selection-mode mount))
        (loop for line in lines
              for mark across value
              when (char= mark #\+) collect line)
        (let ((number (or (parse-integer value :junk-allowed t) 0)))
          (and (plusp number) (remove nil (list (nth (1- number) lines))))))))

;;; ---- Combo box: a list with an edit box ----
;;; The text is what the person types or, once a row is chosen, the label of the value.

(defmethod write-prop (backend mount (kind (eql :combobox)) prop value)
  (case prop
    ((:total :offset :indices :on-range)
     (mark-stale backend mount))
    ((:value :text)
     ;; the newer of the two is shown
     (setf (mount-note mount :typing) (and (eq prop :text) value t))
     (mark-stale backend mount))
    (:placeholder
     (set-attribute (mount-part mount :control) "CUEBANNER" (plain-text value)))
    (t (call-next-method))))

(defun combobox-text (mount lines)
  "The text the field of the combo box at MOUNT shows."
  (let* ((value (mount-prop mount :value))
         (line (and value
                    (find-if (lambda (line)
                               (and (line-mount line) (equal value (line-key nil line))))
                             lines))))
    (cond ((mount-note mount :typing) (text-of (mount-prop mount :text)))
          ((null value) "")
          (line
           ;; kept for when the program filters the row away
           (cdr (setf (mount-note mount :value-label)
                      (cons value (text-of (shown-prop (line-mount line) :label))))))
          ((equal value (car (mount-note mount :value-label)))
           (cdr (mount-note mount :value-label)))
          (t (text-of value)))))

(defmethod fill-collection (backend (kind (eql :combobox)) mount)
  (let* ((lines (list-lines backend mount))
         (list (mount-part mount :control))
         (caret (attribute list "CARETPOS")))
    (write-list-lines mount lines)
    (let ((text (combobox-text mount lines)))
      (unless (equal text (or (attribute list "VALUE") ""))
        (set-attribute list "VALUE" text)
        (when (and (mount-note mount :typing) (mapped-p list) caret)
          (set-attribute list "CARETPOS" caret))))
    t))

(defun report-combobox (backend mount line text)
  "A person chose LINE, or typed TEXT."
  (cond ((mount-prop mount :read-only)
         (show-again backend mount :value))
        ((and line (line-mount line) (mount-prop (line-mount line) :enabled))
         (setf (mount-note mount :typing) nil)
         (report backend mount :change :value (line-key nil line))
         (mark-stale backend mount)
         (with-echo-mark (mount)
           (fill-stale backend)))
        (line
         ;; not a row, or one that is not enabled
         (mark-stale backend mount)
         (fill-stale backend)
         (unless (line-mount line)
           (ask-for-rows backend line)))
        (t
         (setf (mount-note mount :typing) t)
         (report backend mount :search :text text)
         (when (mount-prop mount :free)
           (setf (mount-prop mount :value) text)
           (dispatch backend mount :change text)))))

;;; ---- Trees ----

(defun branch-p (mount)
  "True when the tree item at MOUNT can have children."
  (or (not (eql 0 (mount-prop mount :total)))
      (plusp (length (mount-children mount)))))

(defun tree-lines (backend tree)
  (labels ((lines-of (mount depth)
             (collection-lines
              backend mount
              (lambda (row)
                (let ((branch (branch-p row)))
                  (cons (make-line row (row-text row)
                                   :depth depth :kind (if branch "BRANCH" "LEAF"))
                        (and branch (lines-of row (1+ depth))))))
              :depth depth :kind "LEAF")))
    (lines-of tree 0)))

(defun same-node-p (a b)
  (and (eq (line-mount a) (line-mount b))
       (eq (line-owner a) (line-owner b))
       (= (line-depth a) (line-depth b))
       (string= (line-kind a) (line-kind b))))

(defun kept-ends (old new)
  "-> how many nodes at the start, and how many at the end, of the vectors OLD and NEW of
lines stay in place. No node of the end is below one that changes."
  (let* ((least (min (length old) (length new)))
         (start (loop for i from 0 below least
                      while (same-node-p (aref old i) (aref new i))
                      finally (return i)))
         (end (loop for i from 1 to (- least start)
                    while (same-node-p (aref old (- (length old) i))
                                       (aref new (- (length new) i)))
                    finally (return (1- i)))))
    (flet ((least-depth (lines)
             (loop for i from start below (- (length lines) end)
                   minimize (line-depth (aref lines i)))))
      (loop while (and (plusp end)
                       (or (< start (- (length old) end)) (< start (- (length new) end)))
                       (> (line-depth (aref new (- (length new) end)))
                          (min (if (< start (- (length old) end)) (least-depth old) 1000)
                               (if (< start (- (length new) end)) (least-depth new) 1000))))
            do (decf end)))
    (values start end)))

(defun add-node (tree lines id)
  "Add the node ID, LINES[ID], to TREE, which has every node before it."
  (let* ((line (aref lines id))
         (before (and (plusp id) (aref lines (1- id))))
         (text (line-text line)))
    (flet ((add (how at)
             (set-attribute tree (format nil "~A~A~D" how (line-kind line) at) text)))
      (cond ((null before) (add "ADD" -1))
            ;; the first child of the node before
            ((> (line-depth line) (line-depth before)) (add "ADD" (1- id)))
            ;; after the last node of its depth, with what is below that
            (t (add "INSERT" (position (line-depth line) lines
                                       :key #'line-depth :end id :from-end t)))))))

(defun write-nodes (tree old new)
  "Turn the nodes OLD of TREE into NEW; both are vectors of lines."
  (multiple-value-bind (start end) (kept-ends old new)
    (loop for id from (- (length old) end 1) downto start
          do (set-attribute-id tree "DELNODE" id "SELECTED"))
    (loop for id from start below (- (length new) end)
          do (add-node tree new id))
    (flet ((write-text (id before)
             (unless (string= (line-text before) (line-text (aref new id)))
               (set-attribute-id tree "TITLE" id (line-text (aref new id))))))
      (loop for id from 0 below start
            do (write-text id (aref old id)))
      (loop for i from 1 to end
            do (write-text (- (length new) i) (aref old (- (length old) i)))))))

(defun write-tree-states (tree lines)
  (loop for line across lines
        for id from 0
        when (string= "BRANCH" (line-kind line))
          do (let ((state (if (mount-prop (line-mount line) :expanded) "EXPANDED" "COLLAPSED")))
               (unless (equal state (attribute tree (format nil "STATE~D" id)))
                 (set-attribute-id tree "STATE" id state)))))

(defun write-tree-selection (mount lines)
  (let ((tree (mount-part mount :control))
        (selected (shown-selection mount)))
    (flet ((marked-p (line)
             (and selected (line-mount line)
                  (member (line-key mount line) selected :test #'equal)))
           (mark (id on)
             (unless (eq on (yes-p (attribute tree (format nil "MARKED~D" id))))
               (set-attribute-id tree "MARKED" id (yes-no on)))))
      ;; the marks that go first: in single mode a new one takes the old one's place
      (dolist (on '(nil t))
        (loop for line across lines
              for id from 0
              when (eq on (and (marked-p line) t))
                do (mark id on))))))

(defmethod write-prop (backend mount (kind (eql :tree)) prop value)
  (cond ((not (member prop '(:selection-mode :selected :total :offset :indices :on-range)))
         (call-next-method))
        (t
         (when (eq prop :selection-mode)
           (set-attribute (mount-part mount :control) "MARKMODE"
                          (if (eq value :multiple) "MULTIPLE" "SINGLE")))
         (mark-stale backend mount))))

(defmethod fill-collection (backend (kind (eql :tree)) mount)
  ;; an IupTree takes no node before it is mapped
  (let ((tree (mount-part mount :control)))
    (when (mapped-p tree)
      (let* ((old (or (mount-note mount :lines) #()))
             (new (coerce (tree-lines backend mount) 'vector))
             (focus (let ((id (integer-attribute tree "VALUE")))
                      (and (< -1 id (length old)) (line-mount (aref old id))))))
        (write-nodes tree old new)
        (setf (mount-note mount :lines) new)
        (let ((at (and focus (position focus new :key #'line-mount))))
          (when (and at (/= at (integer-attribute tree "VALUE")))
            (set-attribute tree "VALUE" (princ-to-string at))))
        (write-tree-states tree new)
        (unless (mount-note mount :reading)
          ;; else what the person marked is still to be read
          (write-tree-selection mount new))
        (allow-row-drags backend mount new)
        t))))

(defun read-tree-selection (backend mount)
  "What the person left marked in the tree of MOUNT."
  (let ((tree (mount-part mount :control))
        (lines (mount-note mount :lines)))
    (report-lines backend mount (coerce lines 'list)
                  (loop for line across lines
                        for id from 0
                        when (yes-p (attribute tree (format nil "MARKED~D" id)))
                          collect line))))

(defun later (backend mount function)
  "Call FUNCTION once the event that is being served is over, unless MOUNT is gone by then."
  (ui:backend-call backend
                   (lambda ()
                     (when (eq mount (find-mount backend (mount-handle mount)))
                       (funcall function)))))

;;; ---- The selection of a table: lines by index ----

(defmethod creation-attributes ((kind (eql :table)) mount)
  (list (cons "SELECTIONMODE"
              (if (eq :multiple (selection-mode mount)) "MULTIPLE" "SINGLE"))))

(defmethod write-prop (backend mount (kind (eql :table)) (prop (eql :selection-mode)) value)
  (declare (ignore value))
  (renew-control backend mount)
  (mark-stale backend mount))

(defmethod write-prop (backend mount (kind (eql :table)) (prop (eql :selected)) value)
  (declare (ignore value))
  (mark-stale backend mount))

(defmethod fill-collection (backend (kind (eql :table)) mount)
  (declare (ignore backend))
  (let ((table (mount-part mount :control)))
    (when (mapped-p table)
      (let* ((selected (shown-prop mount :selected))
             (marks (loop for (key) in (mount-prop mount :rows)
                          collect (and (member key selected :test #'equal) t))))
        (case (selection-mode mount)
          (:multiple
           (set-attribute table "SELECTEDLINES" (format nil "~{~:[-~;+~]~}" marks)))
          (:single
           (loop for on in '(nil t)
                 do (loop for mark in marks
                          for number from 1
                          when (and (eq on mark)
                                    (not (eq on (yes-p (attribute
                                                        table (format nil "SELECTED~D" number))))))
                            do (set-attribute-id table "SELECTED" number (yes-no on))))))
        t))))

(defun report-table-lines (backend mount numbers)
  "A person left the lines NUMBERS, from 1, of the table at MOUNT chosen."
  (let ((keys (mapcar #'first (mount-prop mount :rows))))
    (report-selection backend mount
                      (loop for number in numbers
                            when (<= 1 number (length keys))
                              collect (nth (1- number) keys))
                      keys)))
