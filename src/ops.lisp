(in-package #:ui-backend-iup)

;;; The five ops and BACKEND-COMMIT. Every op is total on handles: a handle
;;; with no mount (its create failed and the run went on with CONTINUE) makes
;;; the op do nothing, so one failed create is one error.

(defmethod ui:backend-create ((backend iup-backend) handle node props)
  (binding:with-iup-float-traps
    (let* ((shape (or (node-shape node) *leaf-shape*))
           (mount (make-mount handle node shape))
           (*journal* t)
           (*created* '())
           (finished nil))
      (unwind-protect
           (let ((control (create-element (iup-control-class backend node)))
                 (kind (shape-kind shape)))
             (loop for (name . value) in (shape-static shape)
                   do (set-attribute control name value))
             (build-parts backend kind mount control)
             (register-callbacks backend mount control (shape-role shape))
             (setf (mount-props mount) (copy-alist props))
             (loop for (prop . value) in props
                   for default = (assoc prop *native-defaults*)
                   unless (and default (eql value (cdr default)))
                     do (write-prop backend mount kind prop value))
             (setf (gethash handle (backend-mounts backend)) mount)
             (when (shape-present shape)
               (setf (backend-toplevels backend)
                     (append (backend-toplevels backend) (list mount))))
             (setf finished t)
             mount)
        (unless finished
          ;; nothing of a create that did not finish stays
          (forget-mount backend mount)
          (destroy-detached *created*))))))

(defmethod ui:backend-set ((backend iup-backend) handle prop value node)
  (let ((mount (find-mount backend handle)))
    (when mount
      (binding:with-iup-float-traps
        (setf (mount-node mount) node
              (mount-prop mount prop) value)
        (with-echo-mark (mount)
          (write-prop backend mount (mount-kind mount) prop value))
        (setf (backend-dirty backend) t)))))

(defun insert-handle (mount handle index)
  "Enter HANDLE at INDEX among the children of MOUNT."
  (let* ((children (remove handle (mount-children mount)))
         (at (max 0 (min index (length children)))))
    (setf (mount-children mount)
          (append (subseq children 0 at) (list handle) (nthcdr at children)))))

(defmethod ui:backend-insert ((backend iup-backend) parent handle index)
  (binding:with-iup-float-traps
    (let ((child (find-mount backend handle))
          (above (find-mount backend parent)))
      (when above
        (insert-handle above handle index))
      (when (and child (or above (eql parent 0)))
        ;; under handle 0 a node is a top-level element of its own
        (let ((placement (if above (placement-for above child) :toplevel)))
          (setf (mount-parent child) above
                (mount-placement child) placement
                (mount-attached child) (and (place-child backend placement above child) t))))
      (setf (backend-dirty backend) t))))

(defmethod ui:backend-remove ((backend iup-backend) parent handle)
  (binding:with-iup-float-traps
    (let ((child (find-mount backend handle))
          (above (find-mount backend parent)))
      (when above
        (setf (mount-children above) (remove handle (mount-children above))))
      (when (and child (mount-attached child))
        (unplace-child backend (mount-placement child) above child)
        (setf (mount-attached child) nil
              (mount-parent child) nil))
      (setf (backend-dirty backend) t))))

(defun covered-p (mount)
  "True when IUP destroys MOUNT's elements with its parent's."
  (and (mount-attached mount)
       (member (mount-placement mount) *covered-placements*)
       t))

(defun destroy-elements (backend mount)
  "IupDestroy what MOUNT made. An element IUP is running a dialog of waits
for that call to return."
  (declare (ignore backend))
  (let ((outer (mount-part mount :outer)))
    (when outer
      (if (mount-note mount :busy)
          (setf (mount-note mount :doomed) t)
          (iup:iup-destroy outer)))))

(defun destroy-mount (backend mount &optional (root t))
  "Forget MOUNT and its subtree and destroy their elements, children first:
a dialog goes before the window that owns it. A child that sits in its
parent's element goes with that element."
  (dolist (child (child-mounts backend mount))
    (destroy-mount backend child nil))
  (let ((covered (and (not root) (covered-p mount))))
    (when (and (not root) (not covered) (mount-attached mount))
      (unplace-child backend (mount-placement mount) (mount-parent mount) mount))
    (forget-mount backend mount)
    (unless covered
      (destroy-elements backend mount))))

(defmethod ui:backend-destroy ((backend iup-backend) handle)
  (let ((mount (find-mount backend handle)))
    (when mount
      (binding:with-iup-float-traps
        (destroy-mount backend mount)
        (setf (backend-dirty backend) t)))))

(defun collect-garbage (backend)
  "Destroy the elements that could not go inside their own callback."
  (loop for element = (pop (backend-garbage backend))
        while element
        do (iup:iup-destroy element)))

(defmethod ui:backend-commit ((backend iup-backend))
  (binding:with-iup-float-traps
    (collect-garbage backend)
    ;; oldest first: a window is up before the dialogs it owns
    (dolist (mount (copy-list (backend-toplevels backend)))
      (when (mount-attached mount)
        (present backend (shape-present (mount-shape mount)) mount)))
    (setf (backend-dirty backend) nil)
    ;; a chooser mounted in this batch is asked after it, from a posted message
    (when (backend-choosers backend)
      (post-message backend))))

(defun iup-native-handle (run key-path &key (part :control))
  "The Ihandle* of PART (:CONTROL, :OUTER, :CONTAINER or :LABEL) of the node
mounted at KEY-PATH in RUN; NIL when no node is there or it has no such part.
UI thread only."
  (ui:check-ui-thread run 'iup-native-handle)
  (let* ((handle (ui:ui-handle run key-path))
         (mount (and handle (find-mount (ui:ui-run-backend run) handle))))
    (and mount (mount-part mount part))))
