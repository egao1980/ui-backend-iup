(in-package #:ui-backend-iup/tests)

;;; constrained-test: ui-layout's CONSTRAINED container (#6). The oracle solves the layout
;;; from the size facts the backend reported and compares it with the native positions.

(defun panes-view (model)
  "A window that holds the container C: text A, field B, and what MODEL adds."
  (destructuring-bind (&key (constraints (panes-constraints model)) (a "A") c field secret outside
                       &allow-other-keys)
      model
    (unless (getf model :gone)
      (list (ui:window
             (append
              (list (layout:constrained
                     (append (list (ui:text a :key "a")
                                   (ui:text-input "b" :key "b"))
                             (when c (list (ui:button "Cee" :key "c")))
                             (when field
                               (list (ui:text-input "f" :key "f" :label "Field"))))
                     :key "box" :constraints constraints
                     :a11y (when secret '(:secret t))))
              (when outside (list (ui:text "outside" :key "outside"))))
             :key "w" :title "Panes")))))

(defun panes-constraints (model)
  "A left of B, both at least 100 wide, B at the bottom right."
  (append
   '((:constraint a-wide (= (width "a") 130) :strength :medium) (= (left "a") 0) (= (top "a") 0) (>= (width "a") 100)
     (= (left "b") (+ (right "a") 10)) (= (right "b") (width :self))
     (>= (width "b") 100) (= (bottom "b") (height :self)) (>= (top "b") (bottom "a")))
   (when (getf model :c)
     '((= (left "c") 0) (= (top "c") (+ (bottom "a") 5)) (<= (bottom "c") (top "b"))))
   (when (getf model :field)
     '((= (left "f") 0) (= (top "f") (+ (bottom "a") 40)) (<= (bottom "f") (top "b"))))
   (when (getf model :impossible)
     '((:constraint too-wide (>= (width "a") 5000))
       (:constraint too-narrow (<= (width "a") 200))))))

(defun panes (&rest fields)
  (make-instance 'recorder :view 'panes-view :fields fields))

(defun rectangle-of (run key-path)
  "(left top width height) IUP gave the node at KEY-PATH, in its container."
  (append (split-numbers (attr run key-path "POSITION" :outer))
          (split-numbers (attr run key-path "RASTERSIZE" :outer))))

(defun split-numbers (text)
  (mapcar #'parse-integer (split (substitute #\, #\x text) #\,)))

(defun shown-rectangles (run path keys)
  (loop for key in keys collect (cons key (rectangle-of run (append path (list key))))))

(defun solved-rectangles (run path keys constraints)
  "The rectangles that follow from the size facts of the run."
  (layout:pixel-rectangles
   (layout:layout-result-rectangles
    (layout:solve-layout
     (layout:view-facts-layout constraints keys path (ui:ui-view-facts run :display))))))

(defun size-fact (run path what)
  (fourth (find (layout:layout-fact-name path what) (ui:ui-view-facts run :display)
                :key #'third :test #'equal)))

(defun size-facts (run)
  "The names of the size facts there are."
  (loop for (nil nil name) in (ui:ui-view-facts run :display)
        when (and (stringp name) (eql 0 (search "layout:" name))) collect name))

(defun resize-window (run width height)
  "What a person does at the border of the window W, which is shown: GTK gives an unshown
one no new size."
  (set-native run '("w") "RASTERSIZE" (format nil "~Dx~D" width height))
  ;; Cocoa overflows a float inside this call. A trap would unwind through its frames, and
  ;; closing the window crashes after that (#27).
  (cl-stack-iup:with-iup-float-traps (iup:iup-refresh (native run '("w"))))
  (pump run 0.2))

(defmacro with-log-lines ((lines) &body body)
  "BODY with LINES a function that answers what was logged."
  (let ((stream (gensym "STREAM")) (text (gensym "TEXT")))
    `(let* ((,stream (make-string-output-stream))
            (,text "")
            (log-protocol:*log-backend* (log-protocol:make-stream-log-backend :stream ,stream)))
       (flet ((,lines ()
                (setf ,text (concatenate 'string ,text (get-output-stream-string ,stream)))))
         ,@body))))

(defun occurrences (part text)
  (loop for start = (search part text) then (search part text :start2 (1+ start))
        while start count t))

(deftest a-constrained-container-is-supported
  (ok (ui:backend-supports-p (make-backend) 'layout:constrained)))

(deftest children-sit-where-the-constraints-say
  (with-iup-run (run (panes :c t))
    (let ((shown-rectangles (shown-rectangles run '("w" "box") '("a" "b" "c"))))
      (ok (equal shown-rectangles (solved-rectangles run '("w" "box") '("a" "b" "c")
                                       (panes-constraints '(:c t)))))
      (destructuring-bind ((ax ay aw ah) (bx by bw bh) (cx cy &rest c)) (mapcar #'rest shown-rectangles)
        (declare (ignore c))
        (ok (equal '(0 0) (list ax ay)))
        (ok (>= aw 100))
        (ok (= bx (+ aw 10)))
        (ok (>= bw 100))
        (ok (>= by ah))
        (ok (equal (list 0 (+ ah 5)) (list cx cy)))
        (ok (= (+ by bh) (size-fact run '("w" "box") :height)))))))

(deftest the-window-has-room-for-the-layout
  (with-iup-run (run (panes))
    (ok (>= (size-fact run '("w" "box") :width) 210))
    (ng (scrolls-p run :down))
    (ng (scrolls-p run :across))))

(deftest a-resize-is-solved-again
  (with-iup-run (run (panes) :backend (make-backend :show :inactive))
    (dolist (size '((700 500) (420 300) (610 333)))
      (apply #'resize-window run size)
      (ok (< (- (first size) 60) (size-fact run '("w" "box") :width) (first size))
          "the fact follows the window, larger and smaller")
      (ok (equal (shown-rectangles run '("w" "box") '("a" "b"))
                 (solved-rectangles run '("w" "box") '("a" "b") (panes-constraints '())))))))

(deftest a-window-smaller-than-the-layout-scrolls
  (with-iup-run (run (panes))
    (let ((least (size-fact run '("w" "box") :width)))
      (resize-window run 150 300)
      (ok (scrolls-p run :across))
      (ok (<= 210 (size-fact run '("w" "box") :width) least))
      (ok (<= 100 (fourth (assoc "b" (shown-rectangles run '("w" "box") '("a" "b")) :test #'equal)))))))

(deftest children-constraints-and-contents-change
  (with-iup-run (run (panes))
    (flet ((holds (keys model)
             (equal (shown-rectangles run '("w" "box") keys)
                    (solved-rectangles run '("w" "box") keys (panes-constraints model)))))
      (send-step run '(:c t))
      (ok (holds '("a" "b" "c") '(:c t)))
      (send-step run '(:c nil))
      (ok (holds '("a" "b") '()))
      (ng (size-fact run '("w" "box" "c") :natural-width) "the facts of a child go with it")
      (let ((before (size-fact run '("w" "box" "a") :natural-width)))
        (send-step run (list :a (make-string 60 :initial-element #\m)))
        (ok (> (size-fact run '("w" "box" "a") :natural-width) before))
        (ok (holds '("a" "b") '()))
        (ok (>= (third (rectangle-of run '("w" "box" "a")))
                (size-fact run '("w" "box" "a") :natural-width))
            "the window grew with it"))
      (let ((other '((= (left "a") 30) (= (top "a") 7) (= (width "a") 50) (= (height "a") 20)
                     (= (left "b") 3) (= (top "b") 40) (= (width "b") 77) (= (height "b") 25))))
        (send-step run (list :constraints other))
        (ok (equal '(("a" 30 7 50 20) ("b" 3 40 77 25)) (shown-rectangles run '("w" "box") '("a" "b"))))))))

(deftest a-label-that-comes-later-has-its-room
  (with-iup-run (run (panes :field t))
    (ok (equal (shown-rectangles run '("w" "box") '("a" "b" "f"))
               (solved-rectangles run '("w" "box") '("a" "b" "f") (panes-constraints '(:field t)))))
    (destructuring-bind (width height) (rest (rest (rectangle-of run '("w" "box" "f"))))
      (ok (<= (second (size-of run '("w" "box" "f"))) height))
      (ok (<= (first (size-of run '("w" "box" "f"))) width)))))

(deftest an-impossible-layout-keeps-the-last-one
  (with-log-lines (lines)
    (with-iup-run (run (panes))
      (let ((before (shown-rectangles run '("w" "box") '("a" "b"))))
        (send-step run '(:impossible t))
        (ok (equal before (shown-rectangles run '("w" "box") '("a" "b"))))
        (ok (search "too-wide" (lines)))
        (ok (search "too-narrow" (lines)))
        (resize-window run 500 300)
        (resize-window run 520 300)
        (send-step run '(:other 1))
        (ok (= 1 (occurrences "infeasible layout" (lines))) "one report for one conflict")
        (send-step run '(:impossible nil))
        (ok (equal (shown-rectangles run '("w" "box") '("a" "b"))
                   (solved-rectangles run '("w" "box") '("a" "b") (panes-constraints '()))))))))

(deftest a-layout-that-was-never-possible-is-a-column
  (with-iup-run (run (panes :impossible t))
    (destructuring-bind ((ax ay aw ah) (bx by bw bh))
        (mapcar #'rest (shown-rectangles run '("w" "box") '("a" "b")))
      (ok (equal '(0 0 0) (list ax ay bx)))
      (ok (>= by ah) "nothing covers anything")
      (ok (and (plusp aw) (plusp bw) (plusp bh))))
    (ng (scrolls-p run :down))))

(defun gap-view (model)
  (declare (ignore model))
  (list (ui:window
         (list (layout:constrained
                (list (ui:drawing-view :key "gone" :a11y '(:label "Plot")) (ui:text "a" :key "a"))
                :key "box"
                :constraints '((= (left "gone") 40) (= (left "a") (+ (left "gone") 2)))))
         :key "w")))

(deftest a-child-that-is-not-shown-still-has-its-place
  (handler-bind ((ui:ui-unsupported-node (lambda (condition)
                                           (declare (ignore condition))
                                           (invoke-restart 'ui:skip-node))))
    (with-iup-run (run (make-instance 'recorder :view 'gap-view) :unsupported nil)
      (ok (null (native run '("w" "box" "gone"))))
      (ok (= 42 (first (rectangle-of run '("w" "box" "a"))))))))

(defun nested-panes-view (model)
  (list (ui:window
         (list (layout:constrained
                (list (ui:text "side" :key "side")
                      (layout:constrained
                       (list (ui:text (getf model :text "in") :key "in"))
                       :key "inner"
                       :constraints '((= (left "in") 20) (= (top "in") 10)
                                      (= (right "in") (- (width :self) 20))
                                      (<= (bottom "in") (height :self)))))
                :key "outer"
                :constraints '((= (left "side") 0) (= (width "side") 80)
                               (= (left "inner") 80) (= (right "inner") (width :self))
                               (= (top "inner") 0) (= (bottom "inner") (height :self)))))
         :key "w")))

(deftest a-container-in-a-container
  (with-iup-run (run (make-instance 'recorder :view 'nested-panes-view))
    (flet ((inner-holds-p ()
             (let ((inner (rectangle-of run '("w" "outer" "inner")))
                   (in (rectangle-of run '("w" "outer" "inner" "in"))))
               (and (= 80 (first inner))
                    (= (+ 80 (third inner)) (size-fact run '("w" "outer") :width))
                    (= (third inner) (size-fact run '("w" "outer" "inner") :width))
                    (= 20 (first in)) (= (third in) (- (third inner) 40))))))
      (ok (inner-holds-p))
      (resize-window run 640 400)
      (ok (inner-holds-p))
      (send-step run (list :text (make-string 90 :initial-element #\m)))
      (ok (inner-holds-p))
      (ok (>= (third (rectangle-of run '("w" "outer" "inner" "in")))
              (size-fact run '("w" "outer" "inner" "in") :natural-width))
          "the text grew, and the window with it"))))

(deftest the-facts-go-with-the-container
  (with-iup-run (run (panes))
    (ok (= 6 (length (size-facts run))))
    (send-step run '(:gone t))
    (ng (size-facts run))))

(deftest a-secret-child-reports-no-size
  (with-log-lines (lines)
    (with-iup-run (run (panes :secret t))
      (ng (find-if (lambda (name) (search "natural" name)) (size-facts run)))
      (ok (= 0 (first (rectangle-of run '("w" "box" "a")))))
      (send-step run '(:impossible t))
      (ok (search "infeasible layout" (lines)))
      (ng (search "too-wide" (lines))))))

(defun chosen-view (model)
  (declare (ignore model))
  (list (ui:window
         (list (layout:constrained
                (list (ui:text "a" :key "a")) :key "box" :constraints '((= (left "a") 0)))
               (ui:choose (list (ui:alternative (ui:text "wide")
                                                :when `((:view-fact ?view
                                                                    ,(layout:layout-fact-name
                                                                      '("w" "box") :width)
                                                                    ?w)
                                                        (>= ?w 500))
                                                :name :wide)
                                (ui:alternative (ui:text "narrow") :name :narrow))
                          :key "which"))
         :key "w")))

(deftest a-program-can-choose-by-the-size
  (with-iup-run (run (make-instance 'recorder :view 'chosen-view) :backend (make-backend :show :inactive))
    (flet ((chosen () (attr run '("w" "which") "TITLE")))
      (ok (equal "narrow" (chosen)))
      (resize-window run 800 300)
      (ok (pump-until run (lambda () (equal "wide" (chosen)))))
      (resize-window run 300 300)
      (ok (pump-until run (lambda () (equal "narrow" (chosen))))))))

(defun tall-view (model)
  (declare (ignore model))
  (let ((keys (loop for i from 1 to 30 collect (format nil "f~D" i))))
    (list (ui:window
           (list (layout:constrained
                  (loop for key in keys collect (ui:text-input key :key key))
                  :key "box"
                  :constraints (layout:column keys :gap 5 :within :self)))
           :key "w"))))

(deftest a-focused-field-of-a-layout-is-in-view
  (with-iup-run (run (make-instance 'recorder :view 'tall-view)
                     :backend (small-screen (list +small+) :show :inactive))
    (move-window run 0 0)
    (ok (scrolls-p run :down))
    (dolist (path '(("w" "box" "f30") ("w" "box" "f1") ("w" "box" "f17")))
      (ui:backend-focus (ui:ui-run-backend run) (ui:ui-handle run path))
      (pump run)
      (ok (in-view-p run path) (third path)))))

(defun details-view (model)
  (declare (ignore model))
  (list (ui:window
         (list (layout:constrained
                (list (ui:details "More" (list (ui:textarea "t" :key "t" :rows 8)) :key "more")
                      (ui:text "below" :key "below"))
                :key "box"
                :constraints '((= (left "more") 0) (= (right "more") (width :self))
                               (= (top "more") 0) (= (top "below") (+ (bottom "more") 4))
                               (<= (bottom "below") (height :self)))))
         :key "w")))

(deftest what-a-person-opens-gets-its-room
  (with-iup-run (run (make-instance 'recorder :view 'details-view))
    (flet ((below () (second (rectangle-of run '("w" "box" "below")))))
      (let ((closed (below)))
        (flip-expander run '("w" "box" "more") t)
        (ok (pump-until run (lambda () (> (below) (+ closed 60)))))
        (ng (scrolls-p run :down) "the window grew")
        (flip-expander run '("w" "box" "more") nil)
        (ok (pump-until run (lambda () (= (below) closed))))))))

(deftest the-layout-gallery-is-laid-out
  (dolist (name (layout-gallery:gallery-names))
    (with-iup-run (run (layout-gallery:gallery-program name))
      (dolist (step (layout-gallery:gallery-agent-script name))
        (when (eq :act (first step))
          (act run step)
          (pump run)))
      (let* ((path (ecase name (:workbench '("main" "work")) (:dialog '("main" "form"))))
             (node (ui:ui-node-props path :run run))
             (keys (ecase name
                     (:workbench (remove-if-not (lambda (key) (ui:ui-handle run (append path (list key))))
                                                '("nav" "editor" "side")))
                     (:dialog '("label" "field" "ok" "cancel")))))
        (ok (equal (shown-rectangles run path keys)
                   (solved-rectangles run path keys (getf node :constraints)))
            (string name))))))
