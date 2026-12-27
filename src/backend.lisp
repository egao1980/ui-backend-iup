(in-package #:ui-backend-iup)

;;; The backend object, the one-started-backend guard, and the handle table:
;;; handle -> mount, and Ihandle* address -> (subject . role) for the elements
;;; that carry callbacks. The table is the only link from an element back to
;;; its node, so a destroyed node's late callback finds nothing.

(defvar *started* nil
  "The started IUP-BACKEND of this process, or NIL. IUP serves one at a time;
the C callbacks find their backend here.")

(defvar *started-lock* (bt:make-lock "ui-backend-iup started backend"))

(defclass iup-backend (ui:ui-backend)
  ((show :initarg :show :initform t :reader iup-backend-show
         :documentation "T: windows are shown. :INACTIVE: shown without activation.
NIL: mapped and never shown.")
   (native-dialogs :initarg :native-dialogs :reader iup-backend-native-dialogs-p
                   :documentation "True: a mounted file-chooser opens the OS dialog.")
   (run :initform nil :accessor backend-run)
   (thread :initform nil :accessor backend-thread
           :documentation "The thread of BACKEND-START: the UI thread.")
   (opened :initform nil :accessor backend-opened
           :documentation "True when BACKEND-START opened IUP, so BACKEND-STOP closes it.")
   (lock :initform (bt:make-lock "ui-backend-iup") :reader backend-lock
         :documentation "Guards MESSAGE-ELEMENT, POSTS and QUIT: what other threads touch.")
   (message-element :initform nil :accessor backend-message-element
                    :documentation "The hidden element whose POSTMESSAGE_CB is the way in from other threads.")
   (posts :initform '() :accessor backend-posts
          :documentation "Thunks of BACKEND-CALL, oldest first.")
   (quit :initform nil :accessor backend-quit-requested)
   (in-loop :initform nil :accessor backend-in-loop
            :documentation "True while BACKEND-RUN-LOOP is in IupMainLoop.")
   (waiting :initform 0 :accessor backend-waiting
            :documentation "> 0 while BACKEND-WAIT pumps: the driver steps the run.")
   (busy :initform 0 :accessor backend-busy
         :documentation "> 0 while an op or BACKEND-COMMIT is on the stack: IUP calls in
there pump messages (IupShow), and a posted one must wait for the op to return.")
   (draining :initform nil :accessor backend-draining)
   (repost :initform nil :accessor backend-repost)
   (woken :initform nil :accessor backend-woken
          :documentation "True once a posted call ran; BACKEND-WAIT clears and reads it.")
   (heard-on :initform nil :accessor backend-heard-on
             :documentation "The thread the last posted message came to.")
   (lock-loop :initform nil :accessor backend-lock-loop
              :documentation "IUP's global LOCKLOOP as BACKEND-START found it.")
   (asking :initform nil :accessor backend-asking)
   (mounts :initform (make-hash-table) :reader backend-mounts
           :documentation "handle -> mount.")
   (elements :initform (make-hash-table) :reader backend-elements
             :documentation "Ihandle* address -> (subject . role).")
   (toplevels :initform '() :accessor backend-toplevels
              :documentation "Mounts BACKEND-COMMIT presents (dialogs, trays, choosers), oldest first.")
   (choosers :initform '() :accessor backend-choosers
             :documentation "Handles of file choosers that wait for IUP-CHOOSE-FILES.")
   (timers :initform '() :accessor backend-timers)
   (garbage :initform '() :accessor backend-garbage
            :documentation "Elements to destroy outside their own callback.")
   (fresh :initform '() :accessor backend-fresh
          :documentation "Mounts of this batch with a prop the view owns.")
   (stale :initform '() :accessor backend-stale
          :documentation "Mounts of collections whose lines have to be written again.")
   (popups :initform '() :accessor backend-popups
           :documentation "(menu-mount x y) of each context menu that was asked for.")
   (dragged :initform nil :accessor backend-dragged
            :documentation "The mount a person drags, while it lasts.")
   (dirty :initform nil :accessor backend-dirty
          :documentation "True when an op changed what a mapped dialog lays out.")
   (arrangements :initform '() :accessor backend-arrangements
                 :documentation "What ui-backend-iup/layout keeps, one per container.")
   (code-font :initform nil :accessor backend-code-font
              :documentation "The font family of code blocks, once one was made."))
  (:documentation "A ui-backend that shows a program in native widgets through IUP 4.
One started IUP-BACKEND per process. Making one does not open IUP."))

(defmethod initialize-instance :after ((backend iup-backend) &key)
  (unless (slot-boundp backend 'native-dialogs)
    (setf (slot-value backend 'native-dialogs) (and (iup-backend-show backend) t))))

(defun make-iup-backend (&key (show t) (native-dialogs show))
  "An IUP-BACKEND. SHOW: T windows are shown, :INACTIVE shown without
activation, NIL mapped and never shown. NATIVE-DIALOGS: true lets a mounted
file-chooser open the OS dialog."
  (make-instance 'iup-backend :show show :native-dialogs (and native-dialogs t)))

(defun started-backend ()
  (bt:with-lock-held (*started-lock*) *started*))

(defun call-with-op (backend thunk)
  "THUNK as the body of an op or of BACKEND-COMMIT, under IUP's float traps.
A POSTMESSAGE_CB that IUP delivers inside it (showing a dialog pumps messages)
is not served there: it is posted again when the outermost op returns."
  (incf (backend-busy backend))
  (unwind-protect (binding:with-iup-float-traps (funcall thunk))
    (when (and (zerop (decf (backend-busy backend)))
               ;; inside DRAIN the re-post is DRAIN's, after its step
               (not (backend-draining backend))
               (shiftf (backend-repost backend) nil))
      (post-message backend))))

(defmacro with-op ((backend) &body body)
  `(call-with-op ,backend (lambda () ,@body)))

;;; ---- Mounts ----

(defstruct (mount (:constructor make-mount (handle node shape)))
  "What the backend holds for one mounted node."
  handle
  node
  shape
  (props '())                           ; alist, as last written
  (secret nil)                          ; true when it is drawn as a secret (ASK-SECRECY)
  (parts '())                           ; plist :outer :control :container :label :viewport
  (parent nil)                          ; the parent's mount, once inserted
  (children '())                        ; child handles in protocol order, mounted or not
  (placement nil)                       ; how it sits in its parent, once inserted
  (attached nil)
  (registered '())                      ; its addresses in the element table
  (echo nil)                            ; true while the backend writes it
  (state '()))                          ; plist of what a kind keeps (:panes, :footer, ...)

(defun mount-part (mount part)
  (getf (mount-parts mount) part))

(defun (setf mount-part) (element mount part)
  (setf (getf (mount-parts mount) part) element))

(defun mount-prop (mount prop)
  (cdr (assoc prop (mount-props mount))))

(defun (setf mount-prop) (value mount prop)
  (let ((entry (assoc prop (mount-props mount))))
    (if entry
        (setf (cdr entry) value)
        (push (cons prop value) (mount-props mount)))
    value))

(defun mount-note (mount key)
  (getf (mount-state mount) key))

(defun (setf mount-note) (value mount key)
  (setf (getf (mount-state mount) key) value))

(defmacro with-echo-mark ((mount) &body body)
  "BODY with MOUNT marked as being written by the backend: a callback on its
elements returns at once."
  (let ((m (gensym "MOUNT")) (before (gensym "BEFORE")))
    `(let* ((,m ,mount) (,before (mount-echo ,m)))
       (setf (mount-echo ,m) t)
       (unwind-protect (progn ,@body)
         (setf (mount-echo ,m) ,before)))))

(defun find-mount (backend handle)
  (values (gethash handle (backend-mounts backend))))

(defun child-mounts (backend mount)
  "The mounted children of MOUNT, in protocol order."
  (loop for handle in (mount-children mount)
        for child = (find-mount backend handle)
        when child collect child))

;;; ---- Elements that carry callbacks ----

(defun register-element (backend element subject role)
  "Enter ELEMENT in the element table: its callbacks reach SUBJECT (a mount, a
timer, or a keyword) as ROLE."
  (let ((address (cffi:pointer-address element)))
    (setf (gethash address (backend-elements backend)) (cons subject role))
    (when (mount-p subject)
      (push address (mount-registered subject)))
    element))

(defun unregister-element (backend element)
  (let* ((address (cffi:pointer-address element))
         (entry (gethash address (backend-elements backend))))
    (when entry
      (remhash address (backend-elements backend))
      (when (mount-p (car entry))
        (setf (mount-registered (car entry))
              (delete address (mount-registered (car entry))))))))

(defun find-element (backend element)
  "(subject . role) of ELEMENT, or NIL when the table does not hold it."
  (values (gethash (cffi:pointer-address element) (backend-elements backend))))

(defun forget-mount (backend mount)
  "Take MOUNT out of every table. No IUP call."
  (dolist (address (mount-registered mount))
    (remhash address (backend-elements backend)))
  (setf (mount-registered mount) '())
  (remhash (mount-handle mount) (backend-mounts backend))
  (setf (backend-toplevels backend) (delete mount (backend-toplevels backend))
        (backend-choosers backend) (delete (mount-handle mount) (backend-choosers backend))))

;;; ---- What the backend can do ----

(defmethod ui:backend-capabilities ((backend iup-backend))
  (list :multiple-windows t
        :tray t
        :text-selection t
        :tooltip t
        :context-menu t
        :popover t
        :drag-and-drop t
        :native-file-dialog (and (iup-backend-native-dialogs-p backend) t)))

(defmethod ui:backend-ui-thread-p ((backend iup-backend))
  (and (backend-thread backend)
       (eq (bt:current-thread) (backend-thread backend))))

(defmethod ui:backend-requires-main-thread-p ((backend iup-backend))
  ;; AppKit serves the initial thread only
  #+darwin t
  #-darwin nil)
