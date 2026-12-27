(in-package #:ui-backend-iup)

;;; ui-layout's CONSTRAINED container (brief: "UY contract", What the backends get).
;;;
;;; Its control is a backgroundbox, which takes the room its parent gives and tells when that
;;; changes (RESIZE_CB); in it a cbox holds the children at the places their rectangles say.
;;; ui-layout solves; nothing here knows a constraint.
;;;
;;; Two layouts per container. The one of natural size is as small as the constraints and the
;;; contents allow: it is the natural size the window or the scrollbox above sees. The other
;;; has the size IUP gave the container, and its rectangles are the ones shown.
;;;
;;; At commit, inside out: MEASURE-CONTENT reads the natural sizes and solves the first
;;; layout. IUP lays the dialog out. Then, outside in: PLACE-CHILDREN solves the second one,
;;; and the sizes are reported as view facts. A resize in between two commits does the last
;;; part alone.

(push (make-shape :constrained '(ui-layout:constrained) "backgroundbox"
                  :container "cbox"
                  :static '(("CANVASBOX" . "YES") ("BORDER" . "NO") ("EXPAND" . "YES"))
                  :role :constrained :hideable t)
      *shapes*)

(push '(:constrained :ih-ii "RESIZE_CB" on-container-resize :default) *callbacks*)

(defstruct (arrangement (:constructor make-arrangement (mount)))
  "What is kept for one constrained container."
  mount
  constraints      ; the inputs of the layout as last followed
  keys             ; of every child, also one the backend has no element for
  content          ; ((key :natural-width w :natural-height h) ...) of the children shown
  natural-session  ; the layout-session of natural size
  session          ; the one of the size on the screen; NIL while there is no layout
  (natural '(0 0)) ; (width height)
  size             ; (width height) the children were placed for; NIL: to be placed
  logged           ; the last report that went to the log
  facts)           ; ((name . value) ...) as reported

(defmethod print-object ((arrangement arrangement) stream)
  (print-unreadable-object (arrangement stream :type t)
    (format stream "~S" (mount-handle (arrangement-mount arrangement)))))

(defun mount-arrangement (mount)
  (mount-note mount :arrangement))

(defun constrained-mounts (backend mount)
  "The constrained containers in the flow below MOUNT, each one before those inside it."
  (loop for child in (child-mounts backend mount)
        unless (shape-present (mount-shape child))
          append (let ((below (constrained-mounts backend child)))
                   (if (eq (mount-kind child) :constrained) (cons child below) below))))

(defun child-key (backend mount)
  (ui:ui-handle-key (backend-run backend) (mount-handle mount)))

;;; ---- Natural sizes ----

(defun free-size (mount)
  "Take back the size a layout gave the elements of MOUNT."
  (dolist (element (remove-duplicates (list (mount-part mount :outer) (mount-part mount :control))
                                      :test #'cffi:pointer-eq))
    (set-attribute element "MAXSIZE" nil)
    (set-attribute element "RASTERSIZE" nil)))

(defun natural-sizes (mount children)
  "((width height) ...) of CHILDREN, the children of the container at MOUNT."
  (let ((outers (loop for child in children collect (mount-part child :outer))))
    (mapc #'free-size children)
    ;; IUP computes the sizes of an ignored element and leaves it on the screen as it is
    (let ((floating (loop for outer in outers collect (attribute outer "FLOATING"))))
      (dolist (outer outers)
        (set-attribute outer "FLOATING" "IGNORE"))
      (iup:iup-refresh-children (mount-part mount :container))
      (loop for outer in outers
            for before in floating
            do (set-attribute outer "FLOATING" before)))
    (loop for child in children
          for outer in outers
          for inner = (mount-arrangement child)
          collect (if inner
                      (arrangement-natural inner)
                      (multiple-value-list (size-attribute outer "NATURALSIZE"))))))

;;; ---- Layouts ----

(defun log-report (backend arrangement condition)
  "The report of CONDITION goes to the log once, until a layout holds again. It names keys and
numbers of the program, so a secret container's is not written out."
  (let* ((mount (arrangement-mount arrangement))
         (text (if (mount-secret mount)
                   "infeasible layout: a secret container"
                   (ui-layout:layout-report-text (ui-layout:layout-infeasible-report condition)))))
    (unless (equal text (arrangement-logged arrangement))
      (setf (arrangement-logged arrangement) text)
      (log-protocol:log-warn text :container (ui:ui-path-string (key-path backend mount))))))

(defun update-session (backend arrangement session)
  "True when SESSION holds; it keeps its last rectangles when not."
  (handler-bind ((ui-layout:layout-infeasible
                   (lambda (condition)
                     (log-report backend arrangement condition)
                     (continue condition))))
    (not (eq :infeasible (nth-value 1 (ui-layout:update-layout session))))))

(defun follow (session layout)
  "SESSION with LAYOUT from now on; a new one for no SESSION."
  (cond (session (ui-layout:layout-session-follow session layout) session)
        (t (ui-layout:make-layout-session layout))))

(defun column-size (content)
  "The size of the children one below the other."
  (loop for (nil . sizes) in content
        maximize (getf sizes :natural-width) into width
        sum (getf sizes :natural-height) into height
        finally (return (list (or width 0) height))))

(defun room-of (session)
  "The least (width height) that holds the container of SESSION and every child of it: a child
that no constraint ties to the container may be outside of it."
  (loop with (width height) = (ui-layout:layout-session-size session)
        for (nil left top wide high) in (ui-layout:layout-session-rectangles session)
        do (setf width (max width (+ left wide))
                 height (max height (+ top high)))
        finally (return (list (ceiling width) (ceiling height)))))

(defun subject-keys (constraints keys)
  "KEYS and the other children CONSTRAINTS name. The constraints were checked against every
child of the node, and one that was skipped (SKIP-NODE) never came here."
  (loop
    (handler-case (progn (ui-layout:make-layout :children keys :constraints constraints
                                                :width 0 :height 0)
                    (return keys))
      (ui-layout:layout-syntax-error (condition)
        (let ((form (ui-layout:layout-syntax-error-form condition)))
          (if (and (eq :subject (ui-layout:layout-syntax-error-reason condition))
                   (not (subsetp (rest form) keys :test #'equal)))
              (setf keys (append keys (rest form)))
              (error condition)))))))

(defun follow-inputs (backend arrangement constraints keys content)
  "CONSTRAINTS, KEYS and CONTENT are the container's from now on."
  (setf (arrangement-constraints arrangement) constraints
        (arrangement-keys arrangement) keys
        (arrangement-content arrangement) content)
  (let ((subjects (subject-keys constraints keys)))
    (flet ((layout (width height)
             (ui-layout:make-layout :children subjects :constraints constraints :content content
                                    :width width :height height)))
      (let ((session (follow (arrangement-natural-session arrangement) (layout :natural :natural))))
        (setf (arrangement-natural-session arrangement) session)
        (cond ((update-session backend arrangement session)
               (setf (arrangement-natural arrangement) (room-of session)))
              ((null (ui-layout:layout-session-size session))
               (setf (arrangement-natural arrangement) (column-size content)))))
      (destructuring-bind (width height) (arrangement-natural arrangement)
        (setf (arrangement-session arrangement)
              (follow (arrangement-session arrangement) (layout width height)))))))

(defun measure-container (backend mount)
  "Read what the layout of the container at MOUNT follows, and give its control the natural
size."
  (let* ((arrangement (or (mount-arrangement mount)
                          (let ((new (make-arrangement mount)))
                            (push new (backend-arrangements backend))
                            (setf (mount-note mount :arrangement) new))))
         (children (flow-children backend mount))
         (keys (loop for handle in (mount-children mount)
                     collect (ui:ui-handle-key (backend-run backend) handle)))
         (content (loop for child in children
                        for (width height) in (natural-sizes mount children)
                        collect (list (child-key backend child)
                                      :natural-width width :natural-height height)))
         (constraints (mount-prop mount :constraints)))
    ;; the children have their natural size now, so they are to be placed again
    (setf (arrangement-size arrangement) nil)
    (unless (and (arrangement-session arrangement)
                 (equal constraints (arrangement-constraints arrangement))
                 (equal keys (arrangement-keys arrangement))
                 (equal content (arrangement-content arrangement)))
      (follow-inputs backend arrangement constraints keys content))
    (set-attribute (mount-part mount :control) "RASTERSIZE"
                   (apply #'size-text (arrangement-natural arrangement)))))

(defmethod measure-content ((backend iup-backend) mount)
  (dolist (container (reverse (constrained-mounts backend mount)))
    (measure-container backend container)))

;;; ---- Rectangles ----

(defun place-element (element left top width height)
  (let ((size (size-text (max 1 width) (max 1 height))))
    (set-attribute element "CX" (princ-to-string left))
    (set-attribute element "CY" (princ-to-string top))
    ;; a container of IUP's is never smaller than its content but for MAXSIZE
    (set-attribute element "RASTERSIZE" size)
    (set-attribute element "MAXSIZE" size)))

(defun place-children (backend arrangement width height)
  "The container is WIDTH by HEIGHT: solve, and move the children. One that has no rectangle
yet goes below the ones before it."
  (let ((session (arrangement-session arrangement))
        (mount (arrangement-mount arrangement)))
    (setf (arrangement-size arrangement) (list width height))
    (when session
      (ui-layout:layout-resize session width height)
      (when (update-session backend arrangement session)
        (setf (arrangement-logged arrangement) nil)))
    (loop with rectangles = (and session (ui-layout:pixel-rectangles
                                          (ui-layout:layout-session-rectangles session)))
          with below = 0
          for child in (flow-children backend mount)
          for key = (child-key backend child)
          for (left top wide high) = (rest (assoc key rectangles :test #'equal))
          for natural = (rest (assoc key (arrangement-content arrangement) :test #'equal))
          do (unless left
               (setf left 0 top below
                     wide (getf natural :natural-width 1) high (getf natural :natural-height 1)))
             (place-element (mount-part child :outer) left top wide high)
             (setf below (max below (+ top high))))
    (iup:iup-refresh-children (mount-part mount :control))))

(defun place-as-shown (backend arrangement)
  "Place the children for the size IUP gave the container, unless they are."
  (let ((size (multiple-value-list
               (size-attribute (mount-part (arrangement-mount arrangement) :control)
                               "RASTERSIZE"))))
    (unless (equal size (arrangement-size arrangement))
      (apply #'place-children backend arrangement size))))

;;; ---- Facts ----

(defun size-facts (backend arrangement)
  "((name . value) ...) of the container and its children. A secret child has none."
  (let* ((mount (arrangement-mount arrangement))
         (path (key-path backend mount)))
    (flet ((fact (path what value)
             (cons (ui-layout:layout-fact-name path what) value)))
      (append (mapcar (lambda (what value) (fact path what value))
                      '(:width :height) (arrangement-size arrangement))
              (loop for child in (flow-children backend mount)
                    for (key . sizes) in (arrangement-content arrangement)
                    unless (mount-secret child)
                      append (loop for (what value) on sizes by #'cddr
                                   collect (fact (append path (list key)) what value)))))))

(defun report-facts (backend arrangement facts)
  "FACTS are the ones of the container from now on."
  (let ((before (shiftf (arrangement-facts arrangement) facts))
        (run (backend-run backend)))
    (loop for (name) in before
          unless (assoc name facts :test #'equal)
            do (ui:ui-set-view-fact run :display name nil))
    (loop for (name . value) in facts
          unless (eql value (cdr (assoc name before :test #'equal)))
            do (ui:ui-set-view-fact run :display name value))))

(defun report-sizes (backend)
  "Report what changed, and drop the containers that are gone."
  (dolist (arrangement (copy-list (backend-arrangements backend)))
    (let ((mount (arrangement-mount arrangement)))
      (cond ((not (eq mount (find-mount backend (mount-handle mount))))
             (setf (backend-arrangements backend)
                   (remove arrangement (backend-arrangements backend)))
             (report-facts backend arrangement '()))
            ((arrangement-size arrangement)
             (report-facts backend arrangement (size-facts backend arrangement)))))))

;;; ---- When ----

(defmethod present :after ((backend iup-backend) (how (eql :dialog)) mount)
  (dolist (container (constrained-mounts backend mount))
    (let ((arrangement (mount-arrangement container)))
      (when arrangement
        (place-as-shown backend arrangement)))))

(defmethod ui:backend-commit :after ((backend iup-backend))
  (with-op (backend)
    (report-sizes backend)))

(defun on-container-resize (backend mount element width height)
  (declare (ignore element))
  (let ((arrangement (mount-arrangement mount)))
    (when (and arrangement (not (equal (list width height) (arrangement-size arrangement))))
      (place-children backend arrangement width height)
      ;; IUP is in the middle of a layout: a program that chooses by the size changes the tree
      ;; after it. In a commit the commit reports.
      (when (zerop (backend-busy backend))
        (ui:backend-call backend (lambda () (report-sizes backend)))))))

(defmethod content-changed ((backend iup-backend) mount)
  (when (loop for above = (mount-parent mount) then (mount-parent above)
              while above
                thereis (eq (mount-kind above) :constrained))
    (ui:backend-call backend (lambda ()
                               (setf (backend-dirty backend) t)
                               (ui:backend-commit backend)))))
