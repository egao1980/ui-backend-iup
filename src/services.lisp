(in-package #:ui-backend-iup)

;;; The services: the agent's side (BACKEND-PERFORM), focus, clipboard,
;;; subscriptions, and the file dialog.

(defparameter *perform-props*
  ;; action, kinds, the prop whose writer sets the native state
  '((:change (:text-input :textarea :number-input :date-input :select-input
              :slider :radio-group :combobox) :value)
    (:change (:checkbox :switch) :checked)
    (:change (:split) :position)
    (:search (:combobox) :text)
    (:toggle (:details) :open)
    (:toggle (:tree-item) :expanded)
    (:select (:tabs) :active)
    (:select (:listbox :tree :table) :selected))
  "What BACKEND-PERFORM writes natively before the protocol dispatches. Every
other action has no native state to set first.")

(defparameter *chooser-answers* '(:choose :cancel)
  "The actions that answer a file chooser: it is not asked natively after one.")

(defun perform-prop (action kind)
  (third (find-if (lambda (row) (and (eq action (first row)) (member kind (second row))))
                  *perform-props*)))

(defmethod ui:backend-perform ((backend iup-backend) handle action payload)
  "Native state first, under the echo mark, then the protocol's dispatch. What is done at the
caret has no default there: an insert is dispatched here, as the :CHANGE it is."
  (let* ((mount (find-mount backend handle))
         (prop (and mount (perform-prop action (mount-kind mount)))))
    (when prop
      (binding:with-iup-float-traps
          (setf (mount-prop mount prop) (first payload))
        (with-echo-mark (mount)
          (write-shown backend mount prop (first payload)))
        (fill-stale backend)))
    (when (member action *chooser-answers*)
      (setf (backend-choosers backend) (delete handle (backend-choosers backend))))
    (if (and mount
             (member action '(:select-text :insert-text))
             (member (mount-kind mount) *caret-kinds*))
        (binding:with-iup-float-traps
            (with-echo-mark (mount)
              (if (eq action :select-text)
                  (put-caret mount (first payload) (second payload))
                  (insert-at-caret mount (first payload))))
          (when (eq action :insert-text)
            (dispatch backend mount :change (field-text (mount-part mount :control)))))
        (multiple-value-prog1 (call-next-method)
          ;; the only thing an agent does to an alert is to answer it
          (when (and mount (eq :alert (mount-kind mount)))
            (binding:with-iup-float-traps (ask-anew mount))
            (post-message backend))))))

(defmethod ui:backend-focus ((backend iup-backend) handle)
  (let* ((row (find-mount backend handle))
         ;; a row has no element: the focus goes to its collection
         (mount (if (and row (shape-row (mount-shape row))) (collection-of row) row)))
    (when mount
      (binding:with-iup-float-traps
          (if (mount-note mount :begins)
              (begin-at-first-button mount)
              (iup:iup-set-focus (mount-part mount :control)))
        (reveal mount)))
    nil))

;;; ---- Clipboard: the IUP clipboard element, TEXT ----

(defun call-with-clipboard (function)
  (binding:with-iup-float-traps
    (let ((clipboard (create-element "clipboard")))
      (unwind-protect (funcall function clipboard)
        (iup:iup-destroy clipboard)))))

(defmethod ui:backend-clipboard-read ((backend iup-backend))
  (call-with-clipboard (lambda (clipboard) (attribute clipboard "TEXT"))))

(defmethod ui:backend-clipboard-write ((backend iup-backend) text)
  (call-with-clipboard (lambda (clipboard) (set-attribute clipboard "TEXT" (text-of text))))
  text)

;;; ---- Subscriptions ----
;;; Accepted, and nothing is delivered natively in 0.1: app events and shortcut
;;; chords reach the program through UI-DISPATCH on handle 0 only.

(defmethod ui:backend-subscribe ((backend iup-backend) subscription)
  (declare (ignore subscription))
  nil)

(defmethod ui:backend-unsubscribe ((backend iup-backend) subscription)
  (declare (ignore subscription))
  nil)

;;; ---- The file dialog ----

(defgeneric iup-choose-files (backend handle)
  (:documentation "Called for a mounted file-chooser when NATIVE-DIALOGS is true,
from a posted message, outside every op and batch: HANDLE is its filedlg, filled
from the node. -> the chosen paths, a list of strings; NIL when cancelled. The
default method runs IupPopup. A subclass may answer some other way."))

(defparameter *cancelled-status* -1
  "STATUS of a filedlg the user cancelled.")

(defmethod iup-choose-files ((backend iup-backend) handle)
  (binding:with-iup-float-traps
      (checked-status (iup:iup-popup handle iup:+iup-centerparent+ iup:+iup-centerparent+)
                      "IupPopup"))
  (unless (eql *cancelled-status* (integer-attribute handle "STATUS"))
    (let ((count (integer-attribute handle "MULTIVALUECOUNT")))
      (if (and (equal "YES" (attribute handle "MULTIPLEFILES")) (> count 1))
          ;; MULTIVALUE0 is the directory; with MULTIVALUEPATH the others are full paths
          (loop for id from 1 below count
                for path = (iup:iup-get-attribute-id handle "MULTIVALUE" id)
                when path collect path)
          (let ((path (attribute handle "VALUE")))
            (and path (list path)))))))
