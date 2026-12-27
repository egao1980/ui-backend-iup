(in-package #:ui-backend-iup)

;;; The thin layer over cl-stack-iup.ffi: checked calls, NIL as NULL, and the
;;; codecs between prop values and IUP attribute strings. It knows IUP, not
;;; the node vocabulary.

(defvar *created* nil
  "While BACKEND-CREATE runs: the elements made so far, newest first, so that
a create that does not finish leaves none behind.")

(defvar *journal* nil
  "True while *CREATED* is being kept.")

(defun checked-pointer (pointer function &optional detail)
  "POINTER, or IUP-CALL-ERROR naming the C FUNCTION when it is NULL."
  (when (or (null pointer) (cffi:null-pointer-p pointer))
    (error 'iup-call-error :function function :detail detail))
  pointer)

(defun checked-status (status function &optional detail)
  "IUP-CALL-ERROR naming the C FUNCTION unless STATUS is IUP_NOERROR."
  (unless (eql status iup:+iup-noerror+)
    (error 'iup-call-error :function function :detail detail))
  status)

(defun create-element (class)
  "IupCreate of the IUP class named CLASS."
  (let ((element (checked-pointer (iup:iup-create (or class "")) "IupCreate" class)))
    (when *journal* (push element *created*))
    element))

(defun set-attribute (element name value)
  "IupSetStrAttribute; a NIL VALUE unsets the attribute."
  (iup:iup-set-str-attribute element name (or value (cffi:null-pointer))))

(defun set-attribute-id (element name id value)
  (iup:iup-set-str-attribute-id element name id (or value (cffi:null-pointer))))

(defun attribute (element name)
  (iup:iup-get-attribute element name))

(defun integer-attribute (element name)
  (iup:iup-get-int element name))

(defun size-attribute (element name)
  "The width and the height a WIDTHxHEIGHT attribute holds, as two values."
  (values (iup:iup-get-int element name)
          (iup:iup-get-int2 element name)))

(defun set-handle-attribute (element name handle)
  "IupSetAttributeHandle; a NIL HANDLE unsets the attribute."
  (if handle
      (iup:iup-set-attribute-handle element name handle)
      (iup:iup-set-attribute element name (cffi:null-pointer))))

(defun mapped-p (element)
  (not (cffi:null-pointer-p (binding:iup-attribute-pointer element "WID"))))

(defun detached-p (element)
  (cffi:null-pointer-p (iup:iup-get-parent element)))

(defun append-child (parent child)
  (checked-pointer (iup:iup-append parent child) "IupAppend")
  child)

(defun insert-child (parent before child)
  "CHILD into PARENT before the element BEFORE; at the end when BEFORE is NIL."
  (if before
      (checked-pointer (iup:iup-insert parent before child) "IupInsert")
      (checked-pointer (iup:iup-append parent child) "IupAppend"))
  child)

(defun map-element (element)
  (checked-status (iup:iup-map element) "IupMap"))

(defun map-under (parent child)
  "Map CHILD when PARENT, which holds it, is mapped already."
  (when (mapped-p parent)
    (map-element child)))

(defun element-children (element)
  (loop for i below (iup:iup-get-child-count element)
        collect (iup:iup-get-child element i)))

(defun destroy-detached (elements)
  "IupDestroy those of ELEMENTS that sit in no other element. The others go
with the element that holds them."
  (dolist (element (remove-if-not #'detached-p elements))
    (iup:iup-destroy element)))

(defun now ()
  (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

;;; ---- Codecs ----

(defun yes-no (value) (if value "YES" "NO"))

(defun yes-p (value) "True when VALUE is IUP's YES." (equalp value "YES"))

(defun on-off (value)
  (case value ((nil) "OFF") (:mixed "NOTDEF") (t "ON")))

(defun size-text (width height)
  (and (or width height)
       (format nil "~@[~D~]x~@[~D~]" (and width (round width)) (and height (round height)))))

(defun open-close (value) (if value "OPEN" "CLOSE"))

(defun text-of (value)
  "VALUE as IUP text: \"\" for NIL, a string as it is, anything else as PRINC prints it."
  (cond ((null value) "")
        ((stringp value) value)
        (t (princ-to-string value))))

(defun title-text (value)
  "TEXT-OF with & written &&: IUP reads a single & as a mnemonic mark."
  (let ((text (text-of value)))
    (if (find #\& text)
        (with-output-to-string (out)
          (loop for char across text
                do (write-char char out)
                   (when (char= char #\&) (write-char char out))))
        text)))

(defun number-text (value)
  "An integer attribute; NIL leaves the attribute unset."
  (and value (princ-to-string value)))

(defun split-value (position)
  "The position of a split, 1 to 99, as IUP has it; none: where the panes ask for it."
  (if position (princ-to-string (* 10 position)) :skip))

(defparameter *default-rows* 3 "The rows a textarea shows when the program names none.")

(defun rows-text (value)
  (number-text (if (and (integerp value) (plusp value)) value *default-rows*)))

(defparameter *most-code-lines* 20 "A code block with more lines scrolls inside itself.")

(defun code-lines (value)
  "The lines to show of the code VALUE; a newline at its end starts none."
  (let* ((text (text-of value))
         (end (position #\Newline text :from-end t :test-not #'eql)))
    (number-text (min *most-code-lines*
                      (1+ (count #\Newline text :end (if end (1+ end) 0)))))))

(defun plain-text (value)
  "A string attribute; NIL leaves the attribute unset."
  (and value (text-of value)))

(defparameter *gaps* '((:none . "0") (:s . "4") (:m . "8") (:l . "16"))
  "canvas gap -> GAP in pixels.")

(defun gap-size (value)
  (cdr (assoc value *gaps*)))

(defun date-fields (string)
  "(year month day) of an ISO date (2026-12-24) or an IUP one (2027/1/2); NIL
when STRING is not a date."
  (when (stringp string)
    (let ((fields (loop with start = 0
                        for end = (position-if (lambda (c) (find c "-/")) string :start start)
                        collect (parse-integer string :start start :end end :junk-allowed t)
                        while end
                        do (setf start (1+ end)))))
      (and (= 3 (length fields)) (every #'integerp fields) fields))))

(defun iso->iup-date (value)
  "\"2026-12-24\" -> \"2026/12/24\"; :SKIP when VALUE is no date (a datepick
always shows one)."
  (let ((fields (date-fields value)))
    (if fields (format nil "~D/~D/~D" (first fields) (second fields) (third fields)) :skip)))

(defun iup->iso-date (value)
  "\"2027/1/2\" -> \"2027-01-02\"; NIL when VALUE is no date."
  (let ((fields (date-fields value)))
    (and fields (format nil "~4,'0D-~2,'0D-~2,'0D" (first fields) (second fields) (third fields)))))

(defparameter *dialog-types* '((:open . "OPEN") (:save . "SAVE"))
  "file-chooser mode -> DIALOGTYPE; any other mode chooses a directory.")

(defun dialog-type (mode)
  (or (cdr (assoc mode *dialog-types*)) "DIR"))

(defun ext-filter (filters)
  "((\"Lisp\" \"*.lisp\" \"*.asd\")) -> \"Lisp|*.lisp;*.asd|\"; NIL for no filters."
  (and filters (format nil "~:{~A|~@{~A~^;~}|~}" filters)))

(defun option-value (option) (if (consp option) (car option) option))

(defun option-label (option) (if (consp option) (cdr option) option))

(defun option-number (value options)
  "The IUP item number (from 1) of the option whose value is VALUE; 0 for none."
  (let ((at (position value options :key #'option-value :test #'equal)))
    (if at (1+ at) 0)))
