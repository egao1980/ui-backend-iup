(in-package #:ui-backend-iup)

;;; The size and the place of a window or a dialog. Its content sits in a scrollbox (the
;;; :VIEWPORT part): the dialog grows with the content up to the work area of the monitor
;;; it is on, and the rest is reached by scrolling. Pixels everywhere; the coordinates are
;;; those of a dialog's X and Y, whose origin is the main monitor's work area.

;;; ---- Work areas ----

(defgeneric iup-work-areas (backend)
  (:documentation "The work areas of the monitors, a list of (x y width height), the main
monitor's first: no window outgrows the one it is on. A subclass may answer smaller ones."))

(defun integers-of (text)
  "The integers in TEXT."
  (loop with start = 0
        for from = (position-if (lambda (c) (or (digit-char-p c) (char= c #\-))) text :start start)
        while from
        collect (multiple-value-bind (value end) (parse-integer text :start from :junk-allowed t)
                  (setf start (max end (1+ from)))
                  (or value 0))))

(defmethod iup-work-areas ((backend iup-backend))
  ;; IUP tells the work area of the main monitor only. Every other monitor is taken to keep
  ;; as much for a taskbar or a menu bar as the main one does.
  (let ((global (cffi:null-pointer)))
    (multiple-value-bind (width height) (size-attribute global "SCREENSIZE")
      (multiple-value-bind (full-width full-height) (size-attribute global "FULLSIZE")
        (cons (list 0 0 width height)
              (loop for (x y w h) on (integers-of (or (attribute global "MONITORSINFO") ""))
                      by #'cddddr
                    unless (or (null h) (and (zerop x) (zerop y)))
                      collect (list x y (- w (- full-width width))
                                    (- h (- full-height height)))))))))

(defun overlap (area x y width height)
  "The pixels a window shares with AREA."
  (destructuring-bind (left top area-width area-height) area
    (* (max 0 (- (min (+ x width) (+ left area-width)) (max x left)))
       (max 0 (- (min (+ y height) (+ top area-height)) (max y top))))))

(defun work-area-of (backend dialog)
  "The work area DIALOG is on: the one it covers most of, or the main monitor's."
  (let ((areas (iup-work-areas backend))
        (x (integer-attribute dialog "X"))
        (y (integer-attribute dialog "Y")))
    (multiple-value-bind (width height) (size-attribute dialog "RASTERSIZE")
      (let ((best (first areas)) (most 0))
        (dolist (area areas best)
          (let ((shared (overlap area x y width height)))
            (when (> shared most)
              (setf best area most shared))))))))

;;; ---- Size ----

(defun content-size (mount)
  "The natural width and height of what the dialog of MOUNT holds. A scrollbox has none of
its own once it has a size, so its child is asked."
  (let ((content (first (element-children (mount-part mount :viewport)))))
    (if content (size-attribute content "NATURALSIZE") (values 0 0))))

(defun note-content-size (mount)
  "Keep the natural size of the content of MOUNT -> true for the width, and for the height,
when it is more than the one kept before."
  (destructuring-bind (old-width . old-height) (or (mount-note mount :content-size) '(0 . 0))
    (multiple-value-bind (width height) (content-size mount)
      (setf (mount-note mount :content-size) (cons width height))
      (values (> width old-width) (> height old-height)))))

(defun dialog-size (mount)
  "The outer width and height of the dialog of MOUNT, as last asked for: GTK resizes a
window later, and RASTERSIZE reads the old size until then."
  (multiple-value-bind (width height)
      (size-attribute (mount-part mount :control) "RASTERSIZE")
    (destructuring-bind (&optional asked before) (mount-note mount :asked-size)
      (cond ((and asked (equal before (cons width height)))
             (values (car asked) (cdr asked)))
            (t
             (setf (mount-note mount :asked-size) '())
             (values width height))))))

(defun resize-dialog (mount width height)
  (let ((dialog (mount-part mount :control)))
    (setf (mount-note mount :asked-size)
          (list (cons width height) (multiple-value-call #'cons (size-attribute dialog "RASTERSIZE"))))
    (set-attribute dialog "RASTERSIZE" (size-text width height))
    (iup:iup-refresh dialog)))

(defun frame-size (dialog)
  "What the borders, the title and the menu bar of DIALOG add to the width and the height."
  (multiple-value-bind (width height) (size-attribute dialog "RASTERSIZE")
    (multiple-value-bind (client-width client-height) (size-attribute dialog "CLIENTSIZE")
      (values (- width client-width) (- height client-height)))))

(defun enlarge-dialog (mount area wider higher &key fresh)
  "Give the dialog of MOUNT the room its content needs, up to AREA -> true when its size
changed. WIDER, HIGHER: the directions it may grow in. FRESH: it was not shown yet, so in
these directions it may get smaller too."
  (let ((bar (integer-attribute (cffi:null-pointer) "SCROLLBARSIZE")))
    (multiple-value-bind (outer-width outer-height) (dialog-size mount)
      (multiple-value-bind (frame-width frame-height) (frame-size (mount-part mount :control))
        (multiple-value-bind (content-width content-height) (content-size mount)
          (flet ((fit (now needed frame limit)
                   (let* ((all (+ needed frame))
                          ;; a scrollbox does not scroll by less than a scrollbar's width
                          (room (if (<= all limit) all (min limit (- all bar)))))
                     (max (if fresh (min now room) now) room))))
            (destructuring-bind (limit-width limit-height) (cddr area)
              (let* ((width (if wider
                                (fit outer-width content-width frame-width limit-width)
                                outer-width))
                     (height (if higher
                                 (fit outer-height content-height frame-height limit-height)
                                 outer-height))
                     (down (< (- height frame-height) content-height))
                     (across (< (- width frame-width) content-width)))
                ;; the scrollbar of one direction takes its room from the other
                (when (and down (not across) (or wider (not fresh)))
                  (setf width (fit width (+ content-width bar) frame-width limit-width)))
                (when (and across (not down) (or higher (not fresh)))
                  (setf height (fit height (+ content-height bar) frame-height limit-height)))
                (unless (and (= width outer-width) (= height outer-height))
                  (resize-dialog mount width height)
                  t)))))))))

;;; ---- Place ----

(defun move-dialog (dialog x y)
  "Move the shown DIALOG and leave the focus and the window order as they are."
  (let* ((names '("SHOWNOACTIVATE" "SHOWNOFOCUS" "NOFLUSH"))
         (before (loop for name in names collect (attribute dialog name))))
    (dolist (name names) (set-attribute dialog name "YES"))
    (unwind-protect (checked-status (iup:iup-show-xy dialog x y) "IupShowXY")
      (loop for name in names
            for value in before
            do (set-attribute dialog name value)))))

(defun keep-on-screen (mount area across down)
  "Move the dialog of MOUNT, when it is shown, into AREA, ACROSS or DOWN or both, no
further than needed. One that is larger than AREA keeps its top left corner in it."
  (let ((dialog (mount-part mount :control)))
    (when (yes-p (attribute dialog "VISIBLE"))
      (multiple-value-bind (width height) (dialog-size mount)
        (destructuring-bind (left top area-width area-height) area
          (flet ((place (now size from room)
                   (max from (min now (- (+ from room) size)))))
            (let* ((x (integer-attribute dialog "X"))
                   (y (integer-attribute dialog "Y"))
                   (new-x (if across (place x width left area-width) x))
                   (new-y (if down (place y height top area-height) y)))
              (unless (and (= x new-x) (= y new-y))
                (move-dialog dialog new-x new-y)))))))))

;;; ---- Both, at commit ----

(defgeneric measure-content (backend mount)
  (:documentation "The dialog of MOUNT is mapped and about to be laid out: give the containers
in it that place their children themselves (ui-backend-iup/layout) their natural size.")
  (:method (backend mount)
    (declare (ignore backend mount))))

(defgeneric content-changed (backend mount)
  (:documentation "The person changed the natural size of the node at MOUNT, inside an IUP
callback. IUP lays its own containers out again; one of ui-backend-iup/layout has to follow.")
  (:method (backend mount)
    (declare (ignore backend mount))))

(defun fit-new-dialog (backend mount owner)
  "The dialog of MOUNT is mapped and not shown yet: no larger than the work area, but for a
size the program gave. OWNER: the dialog it belongs to, or NIL."
  (measure-content backend mount)
  (size-scrolls backend mount)
  (iup:iup-refresh (mount-part mount :control))
  (note-content-size mount)
  (enlarge-dialog mount
                  (if owner (work-area-of backend owner) (first (iup-work-areas backend)))
                  (null (mount-prop mount :width)) (null (mount-prop mount :height))
                  :fresh t))

(defun grow-dialog (backend mount)
  "Lay the dialog of MOUNT out again, and enlarge it when its content came to need more room
than it has, up to the work area. It never gets smaller, and a size the user or the program
chose stays while the content's natural size does not grow."
  (let ((dialog (mount-part mount :control)))
    (measure-content backend mount)
    (size-scrolls backend mount)
    (iup:iup-refresh dialog)
    ;; a maximized or minimized one keeps its state; it is looked at again afterwards
    (unless (or (yes-p (attribute dialog "MAXIMIZED")) (yes-p (attribute dialog "MINIMIZED")))
      (multiple-value-bind (wider higher) (note-content-size mount)
        (when (or wider higher)
          (multiple-value-bind (width height) (dialog-size mount)
            (let ((area (work-area-of backend dialog)))
              (when (enlarge-dialog mount area wider higher)
                (multiple-value-bind (new-width new-height) (dialog-size mount)
                  (keep-on-screen mount area (> new-width width) (> new-height height)))))))))))

;;; ---- The control with the focus ----

(defun viewport-above (mount)
  "The scrollbox MOUNT is in, or NIL."
  (loop for above = (mount-parent mount) then (mount-parent above)
        while above
        thereis (mount-part above :viewport)))

(defun place-in-content (control)
  "The x and y of CONTROL in what the scrollbox above it holds, as IUP laid it out: the
platform may move a control on the screen later than that."
  (multiple-value-bind (x y) (size-attribute control "POSITION")
    (loop for element = control then above
          for above = (iup:iup-get-parent element)
          for class = (iup:iup-get-class-name above)
          do (flet ((add (sign from name)
                      (multiple-value-bind (dx dy) (size-attribute from name)
                        (incf x (* sign dx))
                        (incf y (* sign dy)))))
               (cond ((string-equal class "scrollbox")
                      ;; its child sits at minus the scroll position
                      (add -1 element "POSITION")
                      (return (values x y)))
                     ((member class '("frame" "tabs" "backgroundbox") :test #'string-equal)
                      ;; what is in these is placed from their own corner
                      (add 1 above "POSITION")
                      (add 1 above "CLIENTOFFSET")))))))

(defun reveal (mount)
  "Scroll the control of MOUNT, with its label, into view; nothing moves when it shows."
  (let ((viewport (viewport-above mount))
        (control (mount-part mount :control))
        (label (mount-part mount :label)))
    (when (and viewport (mapped-p control)
               ;; a window or a dialog is in no scrollbox
               (not (dialog-shape-p (mount-shape mount))))
      (multiple-value-bind (x y) (place-in-content control)
        (multiple-value-bind (width height) (size-attribute control "RASTERSIZE")
          (flet ((scrolled (at from to room)
                   (cond ((or (< from at) (> (- to from) room)) from)
                         ((> to (+ at room)) (- to room))
                         (t at))))
            (let* ((top (if label (min y (nth-value 1 (place-in-content label))) y))
                   (at-x (integer-attribute viewport "POSX"))
                   (at-y (integer-attribute viewport "POSY"))
                   (new-x (scrolled at-x x (+ x width) (integer-attribute viewport "DX")))
                   (new-y (scrolled at-y top (+ y height) (integer-attribute viewport "DY"))))
              (unless (and (= new-x at-x) (= new-y at-y))
                (set-attribute viewport "SCROLLTO" (format nil "~D,~D" new-x new-y))))))))))

(defun pointer-over-p (element)
  (multiple-value-bind (x y) (size-attribute (cffi:null-pointer) "CURSORPOS")
    (multiple-value-bind (left top) (size-attribute element "SCREENPOSITION")
      (multiple-value-bind (width height) (size-attribute element "RASTERSIZE")
        (and (<= left x (+ left width -1)) (<= top y (+ top height -1)))))))
