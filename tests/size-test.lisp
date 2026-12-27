(in-package #:ui-backend-iup/tests)

;;; size-test: the lines a textarea and a code block show, fields that line up (#9),
;;; and windows that stay inside the work area of their monitor (#10).

;;; ---- #9: fields ----

(defun lines (count &optional (text "line"))
  (format nil "~{~A~^~%~}" (loop for i from 1 to count collect (format nil "~A ~D" text i))))

(defun sized-view (model)
  (list (ui:window
         (list (ui:card
                (list (ui:textarea "plain" :key "plain")
                      (ui:textarea "rows" :key "rows" :label "Rows" :rows (getf model :rows 6))
                      (ui:text-input "with" :key "with" :label "With a label")
                      (ui:text-input "without" :key "without")
                      (ui:select-input "pick" '(("a" . "A")) :key "pick" :label "Pick")
                      (ui:code-block (getf model :code (lines 4)) :key "code"
                                                                  :a11y (getf model :a11y)))
                :key "card" :title "Card"))
         :key "w" :title "Fields" :width 500)))

(defun fields-run (&rest fields)
  (make-instance 'recorder :view 'sized-view :fields fields))

(defun in-card (key) (list "w" "card" key))

(defun height-of (run key &optional (part :control)) (second (size-of run (in-card key) part)))

(defun left-of (run key)
  "Where the field at KEY begins in the card: its label, or the control without one."
  (int-attr run (in-card key) "POSITION"))

(deftest a-textarea-shows-its-rows
  (with-iup-run (run (fields-run))
    (ok (equal "3" (attr run (in-card "plain") "VISIBLELINES")) "three rows when none are given")
    (ok (equal "6" (attr run (in-card "rows") "VISIBLELINES")))
    (let ((three (height-of run "plain")) (six (height-of run "rows"))
          (one-line (height-of run "without")))
      (ok (< one-line three six))
      (send-step run '(:rows 9))
      (ok (= (- six three) (- (height-of run "rows") six)) "a change of rows shows"))))

(deftest a-code-block-shows-its-lines
  (with-iup-run (run (fields-run))
    (ok (equal "4" (attr run (in-card "code") "VISIBLELINES")))
    (ok (= (first (size-of run '("w" "card") :container "CLIENTSIZE"))
           (first (size-of run (in-card "code"))))
        "it is as wide as its container")
    (let ((four (height-of run "code")))
      (send-step run (list :code (lines 8)))
      (ok (< four (height-of run "code")) "more lines, more height")
      (send-step run (list :code (lines 20)))
      (let ((twenty (height-of run "code")))
        (send-step run (list :code (lines 5000)))
        (ok (= twenty (height-of run "code")) "a long one stops at twenty and scrolls")
        (ok (equal "5000" (attr run (in-card "code") "LINECOUNT")) "it holds all of them")))))

(deftest-parametrize lines-of-a-code-block
    ((text shown)
     ("" "1")
     ("one" "1")
     ((format nil "one~%") "1")
     ((format nil "one~%two") "2")
     ((format nil "one~%~%three~%") "3"))
  (with-iup-run (run (fields-run :code text))
    (ok (equal shown (attr run (in-card "code") "VISIBLELINES")))))

(deftest a-secret-code-block-tells-no-line-count
  (with-iup-run (run (fields-run :code (lines 12) :a11y '(:secret t)))
    (ok (equal "1" (attr run (in-card "code") "VISIBLELINES")))
    (send-step run '(:a11y nil))
    (ok (equal "12" (attr run (in-card "code") "VISIBLELINES")))
    (send-step run '(:a11y (:secret t)))
    (ok (equal "1" (attr run (in-card "code") "VISIBLELINES")))))

(defun font-families (list)
  "The families that IUP's global LIST names: one per line."
  (split (or (iup:iup-get-global list) "") #\Newline))

(defun monospace-p (run key)
  "True when the control at KEY of the card has a font whose letters are equally wide:
one IUP measured, or the platform's own monospace."
  (let ((face (attr run (in-card key) "FONTFACE")))
    (and (member face (cons "Monospace" (font-families "MONOSPACEFONTLIST"))
                 :test #'string-equal)
         t)))

(deftest a-code-block-is-monospace
  (with-iup-run (run (fields-run))
    (ok (monospace-p run "code"))
    (ok (not (monospace-p run "plain"))
        "a textarea keeps the font of the dialog")
    (ok (equal (attr run (in-card "plain") "FONTSIZE") (attr run (in-card "code") "FONTSIZE"))
        "in the size of the other text")
    (testing "a control made again for a secret has it too"
      (send-step run '(:a11y (:secret t)))
      (ok (monospace-p run "code"))
      (send-step run '(:a11y nil))
      (ok (monospace-p run "code")))))

(deftest-parametrize a-code-block-fits-its-lines-at-any-font-size
    ((percent)
     (100)
     (150)
     (200))
  ;; a larger display scale makes the font larger, as DEFAULTFONTSIZE does here
  (let ((opened (cl-stack-iup:open-iup))
        (size (iup:iup-get-global "DEFAULTFONTSIZE")))
    (unwind-protect
         (if (and (/= percent 100) (equal "GTK" (iup:iup-get-global "DRIVER")))
             ;; iupdrvTextAddBorders counts the lines of a text in the font of the GTK theme,
             ;; which a display scale enlarges and DEFAULTFONTSIZE does not
             (skip "on GTK only the theme makes the lines higher")
             (progn
               (iup:iup-set-str-global "DEFAULTFONTSIZE"
                                       (princ-to-string
                                        (round (* percent (parse-integer size)) 100)))
               (with-iup-run (run (fields-run))
                 (let ((line (second (size-of run (in-card "code") :control "CHARSIZE")))
                       (four (height-of run "code")))
                   (ok (<= (* 4 line) four) "four lines fit")
                   (send-step run (list :code (lines 9)))
                   (ok (= (* 5 line) (- (height-of run "code") four))
                       "five more need five lines more")
                   (ok (= (first (size-of run '("w" "card") :container "CLIENTSIZE"))
                          (first (size-of run (in-card "code"))))
                       "it is as wide as its container")))))
      (iup:iup-set-str-global "DEFAULTFONTSIZE" size)
      (when opened (cl-stack-iup:close-iup)))))

(deftest labelled-and-unlabelled-fields-line-up
  (with-iup-run (run (fields-run))
    (ok (= (left-of run "with") (left-of run "without") (left-of run "plain")
           (left-of run "rows") (left-of run "pick") (left-of run "code"))
        "the same left edge")
    (ok (= (first (size-of run (in-card "with"))) (first (size-of run (in-card "without")))
           (first (size-of run (in-card "rows"))))
        "and the same width")))

;;; ---- #10: windows and the work area ----

(defclass small-screen-backend (probe-backend)
  ((areas :initarg :areas))
  (:documentation "A backend whose monitors are what the test says."))

(defmethod backend:iup-work-areas ((b small-screen-backend)) (slot-value b 'areas))

(defun small-screen (areas &rest initargs)
  (check-desktop)
  (apply #'make-instance 'small-screen-backend :areas areas
         (append initargs (list :show nil :native-dialogs nil))))

(defun page-view (model)
  (list (ui:window
         (append
          (loop for i from 1 to (getf model :fields 2)
                collect (ui:text-input (format nil "f~D" i) :key (format nil "f~D" i)
                                                            :label (format nil "Field ~D" i)))
          (when (getf model :wide)
            (list (ui:text (make-string (getf model :wide) :initial-element #\m) :key "wide")))
          (when (getf model :dialog)
            (list (ui:dialog (loop for i from 1 to (getf model :dialog)
                                   collect (ui:text-input (format nil "d~D" i)
                                                          :key (format nil "d~D" i)))
                             :key "dialog" :title "Dialog"))))
         :key "w" :title "Page" :width (getf model :width) :height (getf model :height))))

(defun page (&rest fields)
  (make-instance 'recorder :view 'page-view :fields fields))

(defun edges (run &optional (path '("w")))
  "(left top right bottom) of that window, in the coordinates of the work areas."
  (destructuring-bind (width height) (size-of run path)
    (let ((left (int-attr run path "X")) (top (int-attr run path "Y")))
      (list left top (+ left width) (+ top height)))))

(defun inside-p (edges area)
  (destructuring-bind (left top right bottom) edges
    (destructuring-bind (x y width height) area
      (and (<= x left) (<= y top) (<= right (+ x width)) (<= bottom (+ y height))))))

(defun scrolls-p (run way &optional (path '("w")))
  "True when the content of that window is larger than what shows: WAY is :down or :across."
  (destructuring-bind (all shown) (if (eq way :down) '("YMAX" "DY") '("XMAX" "DX"))
    (> (int-attr run path all :viewport) (int-attr run path shown :viewport))))

(defun in-view-p (run key-path)
  "True when the whole control shows in the window's viewport."
  (flet ((box (path part)
           (let ((element (native run path part)))
             (list (iup:iup-get-int element "SCREENPOSITION")
                   (iup:iup-get-int2 element "SCREENPOSITION")))))
    (destructuring-bind ((x y) (left top)) (list (box key-path :control) (box '("w") :viewport))
      (destructuring-bind (width height) (size-of run key-path)
        ;; the position is the inside's, the size has the border too: up to 4 pixels
        (inside-p (list x y (+ x width -4) (+ y height -4))
                  (list left top (int-attr run '("w") "DX" :viewport)
                        (int-attr run '("w") "DY" :viewport)))))))

(defparameter +small+ '(0 0 500 400))

(deftest growth-stops-at-the-work-area
  (with-iup-run (run (page) :backend (small-screen (list +small+)))
    (ng (scrolls-p run :down) "content that fits does not scroll")
    (ng (scrolls-p run :across))
    (let ((width (first (size-of run '("w")))))
      (send-step run '(:fields 30))
      (ok (= 400 (second (size-of run '("w")))) "as high as the work area")
      (ok (scrolls-p run :down))
      (ng (scrolls-p run :across) "the scrollbar takes no room from the content")
      (ok (< width (first (size-of run '("w"))) 500)))
    (send-step run '(:wide 200))
    (ok (equal '(500 400) (size-of run '("w"))))
    (ok (scrolls-p run :across))
    (send-step run '(:wide nil) '(:fields 2))
    (ok (equal '(500 400) (size-of run '("w"))) "it does not shrink")
    (ng (scrolls-p run :down))
    (ng (scrolls-p run :across))))

(deftest a-window-opens-inside-the-work-area
  (with-iup-run (run (page :fields 40 :wide 300) :backend (small-screen (list +small+)))
    (ok (equal '(500 400) (size-of run '("w"))))
    (ok (scrolls-p run :down))
    (ok (scrolls-p run :across))))

(defun move-window (run x y)
  (cl-stack-iup:with-iup-float-traps (iup:iup-show-xy (native run '("w")) x y))
  (pump run))

(defun scroll-to-bottom (run)
  (cl-stack-iup:with-iup-float-traps
      (iup:iup-set-str-attribute (native run '("w") :viewport) "SCROLLTO" "BOTTOM"))
  (pump run))

(deftest what-does-not-fit-is-reached-by-scrolling
  (with-iup-run (run (page :fields 30) :backend (small-screen (list +small+) :show :inactive))
    (move-window run 0 0)
    (ok (in-view-p run '("w" "f1")))
    (ng (in-view-p run '("w" "f30")))
    (scroll-to-bottom run)
    (ok (in-view-p run '("w" "f30")) "at the end of the scrollbar")
    (ng (in-view-p run '("w" "f1")))
    (send-step run '(:fields 31))
    (ng (in-view-p run '("w" "f1")) "a commit leaves the view where it was")
    (send-step run '(:fields 2))
    (ok (in-view-p run '("w" "f1")) "and brings it back when all fits")))

(deftest-parametrize a-little-too-high-is-reached-too ((missing) (1) (8) (16) (17) (30))
  "IUP's scrollbox ignores a scroll position when less than a scrollbar's width is hidden."
  (let ((full (with-iup-run (run (page :fields 12))
                (second (size-of run '("w"))))))
    (with-iup-run (run (page :fields 12)
                       :backend (small-screen (list (list 0 0 500 (- full missing)))
                                              :show :inactive))
      (move-window run 0 0)
      (ok (<= (second (size-of run '("w"))) (- full missing)))
      (scroll-to-bottom run)
      (ok (in-view-p run '("w" "f12"))))))

(defun wheel (run key-path clicks)
  "Turn the mouse wheel over the control at KEY-PATH: the message Windows sends it."
  (let ((element (native run key-path)))
    (cl-stack-iup:with-iup-float-traps
        (cffi:foreign-funcall
         "SendMessageW" :pointer (cl-stack-iup:iup-attribute-pointer element "WID")
         :uint #x20A ; WM_MOUSEWHEEL
         :size (ash (logand (* 120 clicks) #xffff) 16)
         :size (logior (logand (1+ (iup:iup-get-int element "SCREENPOSITION")) #xffff)
                       (ash (logand (1+ (iup:iup-get-int2 element "SCREENPOSITION"))
                                    #xffff)
                            16))
         :size)))
  (pump run))

(deftest the-wheel-scrolls-the-window
  (if (private-desktops-p)
      (with-iup-run (run (page :fields 30) :backend (small-screen (list +small+) :show :inactive))
        (pump run)
        (wheel run '("w" "f1") -3)
        (let ((y (int-attr run '("w") "POSY" :viewport)))
          (ok (plusp y) "over a field")
          (wheel run '("w" "f1") 1)
          (ok (< (int-attr run '("w") "POSY" :viewport) y) "and back")))
      (skip "the wheel is turned with a Windows message")))

(defun nested-view (model)
  (declare (ignore model))
  (flet ((input (key) (ui:text-input key :key key :label key))
         (filler (key) (ui:textarea key :key key :rows 20)))
    (list (ui:window
           (list (filler "top")
                 (ui:card (list (ui:text "in a card") (input "card")) :key "c" :title "Card")
                 (filler "middle")
                 (ui:details "More" (list (input "details")) :key "d" :open t)
                 (filler "low")
                 (ui:tabs '(("one" . "One")) :active "one" :key "t" :content (input "tab"))
                 (filler "end"))
           :key "w" :title "Nested"))))

(deftest the-focused-field-is-in-view
  (with-iup-run (run (page :fields 30) :backend (small-screen (list +small+) :show :inactive))
    (move-window run 0 0)
    (flet ((focus (key)
             (fire (native run (list "w" key)) "GETFOCUS_CB")
             (pump run)))
      (focus "f30")
      (ok (in-view-p run '("w" "f30")) "the Tab key reached a field below")
      (let ((y (int-attr run '("w") "POSY" :viewport)))
        (focus "f29")
        (ok (= y (int-attr run '("w") "POSY" :viewport)) "one that shows moves nothing"))
      (focus "f1")
      (ok (in-view-p run '("w" "f1"))))
    (ui:backend-focus (ui:ui-run-backend run) (ui:ui-handle run '("w" "f20")))
    (pump run)
    (ok (in-view-p run '("w" "f20")) "the program moved the focus")))

(deftest a-focused-field-inside-a-container-is-in-view
  (with-iup-run (run (make-instance 'recorder :view 'nested-view)
                     :backend (small-screen (list +small+) :show :inactive))
    (move-window run 0 0)
    (dolist (path '(("w" "c" "card") ("w" "d" "details") ("w" "t" "tab") ("w" "c" "card")))
      (ui:backend-focus (ui:ui-run-backend run) (ui:ui-handle run path))
      (pump run)
      (ok (in-view-p run path) (format nil "~{~A~^ / ~}" path)))))

(deftest a-size-that-was-chosen-stays
  (testing "the program's"
    (with-iup-run (run (page :width 300 :height 900) :backend (small-screen (list +small+)))
      (ok (equal '(300 900) (size-of run '("w"))) "larger than the work area")
      (send-step run '(:fields 40))
      (ok (equal '(300 900) (size-of run '("w"))))
      (ok (scrolls-p run :down))))
  (testing "smaller than the content"
    (with-iup-run (run (page :fields 10 :width 300 :height 150))
      (ok (equal '(300 150) (size-of run '("w"))))
      (ok (scrolls-p run :down))))
  (testing "the user's"
    (with-iup-run (run (page) :backend (small-screen (list +small+)))
      (set-native run '("w") "RASTERSIZE" "600x700")
      (cl-stack-iup:with-iup-float-traps (iup:iup-refresh (native run '("w"))))
      (send-step run '(:fields 40))
      (ok (equal '(600 700) (size-of run '("w")))))))

(deftest a-shown-window-stays-on-its-monitor
  (with-iup-run (run (page) :backend (small-screen '((0 0 500 400) (500 0 480 600)) :show :inactive))
    (pump run)
    (ok (equal "YES" (attr run '("w") "VISIBLE")))
    (move-window run 100 300)
    (send-step run '(:fields 4))
    (ok (inside-p (edges run) '(0 0 500 400)) "growth at the lower edge moves the window up")
    (ok (= 100 (first (edges run))) "and only up")
    (move-window run 700 100)
    (send-step run '(:fields 40))
    (ok (inside-p (edges run) '(500 0 480 600)) "the monitor the window is on counts")
    (ok (= 600 (second (size-of run '("w")))))))

(deftest a-shown-window-opens-on-screen
  (with-iup-run (run (page :width 300 :height 3000) :backend (small-screen (list +small+) :show :inactive))
    (pump run)
    (ok (<= 0 (second (edges run))) "the title bar of one that is too high can be reached")))

(deftest a-dialog-stays-inside-the-work-area
  (with-iup-run (run (page :dialog 2) :backend (small-screen (list +small+)))
    (send-step run '(:dialog 40))
    (ok (= 400 (second (size-of run '("w" "dialog")))))
    (ok (scrolls-p run :down '("w" "dialog")))))

(deftest the-work-areas-of-this-machine
  (with-iup-run (run (page))
    (let ((areas (backend:iup-work-areas (ui:ui-run-backend run))))
      (flet ((pair (name) (list (iup:iup-get-int (cffi:null-pointer) name)
                                (iup:iup-get-int2 (cffi:null-pointer) name))))
        (ok (= (length areas) (iup:iup-get-int (cffi:null-pointer) "MONITORSCOUNT")))
        (ok (member (pair "SCREENSIZE") areas :key #'cddr :test #'equal)
            "the main monitor's is what IUP calls the screen")
        (ok (every (lambda (area) (and (plusp (third area)) (plusp (fourth area)))) areas))))))
