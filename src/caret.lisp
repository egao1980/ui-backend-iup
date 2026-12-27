(in-package #:ui-backend-iup)

;;; The caret and the selection of a text field (#18). IUP counts characters on all three
;;; platforms, from 0: a surrogate pair is one, and so is a line end. That is an index into
;;; the Lisp string FIELD-TEXT gives.

(defparameter *caret-kinds* '(:text-input :textarea)
  "The kinds whose caret is told: what they show is their :VALUE.")

(defun field-text (control)
  "What the text CONTROL holds; a line end is one newline."
  (remove #\Return (text-of (attribute control "VALUE"))))

(defun text-range (control)
  "The start and the end of what is selected in CONTROL; the caret twice for nothing."
  (let ((range (attribute control "SELECTIONPOS"))
        (caret (or (integer-attribute control "CARETPOS") 0)))
    (destructuring-bind (&optional (start caret) (end start)) (and range (integers-of range))
      (values (min start end) (max start end)))))

(defun caret-end-known-p (control)
  "True when CARETPOS says at which end of a selection the caret is. The Win32 edit control
tells it only while it has the focus, and the Cocoa ones never: there CARETPOS is the start."
  (let ((driver (iup:iup-get-global "DRIVER")))
    (cond ((string-equal driver "GTK") t)
          ((string-equal driver "Win32") (cffi:pointer-eq control (iup:iup-get-focus))))))

(defun text-place (mount)
  "-> anchor and caret of the field at MOUNT. Where the platform does not tell the ends apart
the last selection an agent made counts while it stands, and else the caret is at the end."
  (let ((control (mount-part mount :control))
        (last (mount-note mount :selection)))
    (multiple-value-bind (start end) (text-range control)
      (cond ((= start end) (values start start))
            ((caret-end-known-p control)
             (if (eql start (integer-attribute control "CARETPOS"))
                 (values end start)
                 (values start end)))
            ((and last (= start (reduce #'min last)) (= end (reduce #'max last)))
             (values (first last) (second last)))
            (t (values start end))))))

(defun put-caret (mount anchor caret)
  "Select from ANCHOR to CARET in the field at MOUNT; a place past the end is the end."
  (let* ((control (mount-part mount :control))
         (end (length (field-text control)))
         (anchor (min anchor end))
         (caret (min caret end))
         (driver (iup:iup-get-global "DRIVER")))
    (setf (mount-note mount :selection) (list anchor caret))
    (cond ((= anchor caret)
           (set-attribute control "CARETPOS" (number-text caret)))
          ;; which end the caret goes to: the second one of an edit control and of a
          ;; GtkEntry, the first one of a GtkTextView; Cocoa takes a range in order only
          ((or (string-equal driver "Win32")
               (and (string-equal driver "GTK") (not (eq (mount-kind mount) :textarea))))
           (set-attribute control "SELECTIONPOS" (format nil "~D:~D" anchor caret)))
          ((string-equal driver "GTK")
           (set-attribute control "SELECTIONPOS" (format nil "~D:~D" caret anchor)))
          (t
           (set-attribute control "SELECTIONPOS"
                          (format nil "~D:~D" (min anchor caret) (max anchor caret)))))))

(defun write-field-text (mount text)
  "The field at MOUNT shows TEXT. The text it shows already is not written again, which would
take its undo away; the caret stays where it is in another one."
  (let ((control (mount-part mount :control)))
    (cond ((not (mapped-p control))
           (set-attribute control "VALUE" text))
          ((string/= (remove #\Return text) (field-text control))
           (multiple-value-bind (anchor caret) (text-place mount)
             (set-attribute control "VALUE" text)
             (unless (= 0 anchor caret)
               (put-caret mount anchor caret)))))))

(defun insert-at-caret (mount string)
  "STRING in place of the selection of the field at MOUNT, as a paste: one step of its undo.
The caret goes behind what the control took of it."
  (let ((control (mount-part mount :control)))
    (multiple-value-bind (start end) (text-range control)
      (let ((before (length (field-text control))))
        (set-attribute control "INSERT" string)
        (let ((place (+ end (- (length (field-text control)) before))))
          (put-caret mount (max start place) (max start place)))))))

(defmethod ui:backend-text-selection ((backend iup-backend) handle)
  (let ((mount (find-mount backend handle)))
    (when (and mount
               (member (mount-kind mount) *caret-kinds*)
               (mapped-p (mount-part mount :control)))
      (binding:with-iup-float-traps
        (multiple-value-bind (anchor caret) (text-place mount)
          (values (field-text (mount-part mount :control)) anchor caret))))))
