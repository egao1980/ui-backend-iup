(in-package :ui-backend-iup/tests)

;;; vocabulary-test (#5): the wider vocabulary of ui-protocol 0.8.0 in native controls. Contract:
;;; cl-stack docs/capabilities/ui.md, "UN contract". What a person does is done as IUP reports
;;; it: the native state changes, then the callback IUP holds is called.

(defun fire-text-ints (ih name text a b)
  (cffi:foreign-funcall-pointer (callback ih name) ()
                                :pointer ih :string text :int a :int b :int))

(defun press-button (ih button x y)
  "BUTTON_CB: the mouse BUTTON (1 or 3) goes down at X, Y of IH."
  (cffi:foreign-funcall-pointer (callback ih "BUTTON_CB") ()
                                :pointer ih :int (+ 48 button) :int 1 :int x :int y
                                :string "          " :int))

(defun viewer (view &rest fields)
  (make-instance 'recorder :view view :fields fields))

(defun in-window (&rest children)
  (list (ui:window children :key "w")))

(defun last-message (run)
  (first (last (messages run))))

(defun items-of (run path)
  "The texts of a list, in order."
  (loop for i from 1 to (int-attr run path "COUNT")
        collect (attr run path (princ-to-string i))))

;;; ---- the leaves ----

(defun leaves-view (model)
  (in-window (ui:heading "Title" :level 1 :key "h1")
             (ui:heading "Part" :level 4 :key "h4")
             (ui:separator :key "rule")
             (ui:progress :value (getf model :done) :max 8 :label "Done" :key "bar")
             (ui:image "no-such-name" :alt "A logo" :width 64 :height 32 :key "logo")
             (ui:icon "no-such-name" :label "Saved" :key "icon")
             (ui:link "Docs" :href (getf model :href "https://example.org/docs")
                             :on-click :docs :key "link")))

(deftest the-leaves-are-native
  (with-iup-run (run (viewer 'leaves-view :done 2))
    (ok (equal '("label" "label" "label" "progressbar" "label" "label" "link")
               (loop for key in '("h1" "h4" "rule" "bar" "logo" "icon" "link")
                     collect (native-class run (list "w" key)))))
    (ok (equal "Title" (attr run '("w" "h1") "TITLE")))
    (ok (search "Bold" (attr run '("w" "h1") "FONTSTYLE")))
    (ok (> (abs (int-attr run '("w" "h1") "FONTSIZE")) (abs (int-attr run '("w" "h4") "FONTSIZE"))))
    (ok (equal "HORIZONTAL" (attr run '("w" "rule") "SEPARATOR")))
    (ok (= 8 (int-attr run '("w" "bar") "MAX")))
    (ok (= 2 (int-attr run '("w" "bar") "VALUE")))
    (ok (equal "Done" (attr run '("w" "bar") "TITLE" :label)))
    (ok (equal "A logo" (attr run '("w" "logo") "TITLE")) "no such picture: the alternative text")
    (ok (equal "64x32" (attr run '("w" "logo") "RASTERSIZE")))
    (ok (equal "Saved" (attr run '("w" "icon") "TITLE")))))

(defun on-windows-p ()
  (equal "Win32" (iup:iup-get-global "DRIVER")))

(defun common-controls-6-p ()
  "False in a Windows process without a manifest for the common controls 6, as a plain SBCL:
its progress bar has no form for an unknown length."
  (or (not (on-windows-p))
      (equal "YES" (iup:iup-get-global "COMCTL32VER6"))))

(deftest a-progress-of-unknown-length
  (with-iup-run (run (viewer 'leaves-view))
    (ok (or (not (common-controls-6-p)) (equal "YES" (attr run '("w" "bar") "MARQUEE"))))
    (tell run '(:done 4))
    (ok (not (equal "YES" (attr run '("w" "bar") "MARQUEE"))))
    (ok (= 4 (int-attr run '("w" "bar") "VALUE")))))

(deftest a-link-is-opened-by-the-backend
  (with-iup-run (run (viewer 'leaves-view))
    (let ((link (native run '("w" "link")))
          (backend (ui:ui-run-backend run)))
      (flet ((press ()
               (cffi:foreign-funcall-pointer (callback link "ACTION") ()
                                             :pointer link :string "x" :int)))
        (ok (= iup:+iup-ignore+ (press)) "IUP itself opens nothing")
        (pump run)
        (ok (equal '("https://example.org/docs") (probe-opened backend)))
        (ok (equal :docs (last-message run)))
        (tell run '(:href "/docs"))
        (press)
        (ok (= 1 (length (probe-opened backend))) "no address but http, https and mailto")))))

;;; ---- the inputs ----

(defun tell (run message)
  "The program gets MESSAGE."
  (ui:ui-send message run)
  (pump run))

(defun inputs-view (model)
  (in-window (ui:slider "volume" :label "Volume" :value (getf model :volume 3) :min 0 :max 10 :step 2
                                 :on-change :volume :read-only (getf model :fixed) :key "volume")
             (ui:switch "dark" :label "Dark" :checked (getf model :dark) :on-change :dark :key "dark")
             (ui:radio-group "size" (getf model :sizes '(("s" . "Small") ("l" . "Large")))
                             :legend "Size" :value (getf model :size) :on-change :size :key "size")
             (ui:checkbox "all" :label "All" :checked (getf model :all :mixed) :on-change :all
                                :key "all")))

(defun radio-items (run)
  "((title on) ...) of the shown toggles of the radio group."
  (loop for toggle in (native-children (native run '("w" "size") :container))
        unless (equal "IGNORE" (iup:iup-get-attribute toggle "FLOATING"))
          collect (list (iup:iup-get-attribute toggle "TITLE")
                        (equal "ON" (iup:iup-get-attribute toggle "VALUE")))))

(defun pick-radio (run number)
  (let ((toggle (nth number (remove "IGNORE" (native-children (native run '("w" "size") :container))
                                    :key (lambda (toggle) (iup:iup-get-attribute toggle "FLOATING"))
                                    :test #'equal))))
    (iup:iup-set-str-attribute toggle "VALUE" "ON")
    (fire toggle "VALUECHANGED_CB")
    (pump run)))

(deftest a-slider-moves-by-its-step
  (with-iup-run (run (viewer 'inputs-view))
    (ok (equal "val" (native-class run '("w" "volume"))))
    (ok (= 3 (iup:iup-get-double (native run '("w" "volume")) "VALUE")))
    (flet ((move (value)
             (set-native run '("w" "volume") "VALUE" value)
             (fire (native run '("w" "volume")) "VALUECHANGED_CB")
             (pump run)))
      (move "6.7")
      (ok (eql 6 (second (last-message run))) "the nearest step, a whole number")
      (tell run '(:volume 9))
      (ok (= 9 (iup:iup-get-double (native run '("w" "volume")) "VALUE")))
      (tell run '(:fixed t))
      (move "2")
      (ok (equal '(:fixed t) (last-message run)) "read-only: no event")
      (ok (= 9 (iup:iup-get-double (native run '("w" "volume")) "VALUE")) "and it stays"))))

(deftest a-switch-and-a-checkbox-that-is-half-on
  (with-iup-run (run (viewer 'inputs-view))
    (ok (equal "toggle" (native-class run '("w" "dark"))))
    (ok (equal "YES" (attr run '("w" "dark") "SWITCH")))
    (ok (equal "Dark" (attr run '("w" "dark") "TITLE" :label)))
    (ok (equal "OFF" (attr run '("w" "dark") "VALUE")))
    (set-toggle run '("w" "dark") t)
    (pump run)
    (ok (equal '(:dark t) (last-message run)))
    (ok (equal "ON" (attr run '("w" "dark") "VALUE")))
    (tell run '(:dark nil))
    (ok (equal "OFF" (attr run '("w" "dark") "VALUE")) "the program turns it off")
    (ok (equal "NOTDEF" (attr run '("w" "all") "VALUE")))
    (set-toggle run '("w" "all") t)
    (pump run)
    (ok (equal '(:all t) (last-message run)))
    (ok (equal "ON" (attr run '("w" "all") "VALUE")))
    (tell run '(:all :mixed))
    (ok (equal "NOTDEF" (attr run '("w" "all") "VALUE")) "and back")))

(deftest a-radio-group
  (with-iup-run (run (viewer 'inputs-view))
    (ok (equal "radio" (native-class run '("w" "size"))))
    (ok (equal "Size" (attr run '("w" "size") "TITLE" :label)))
    (ok (equal '(("Small" nil) ("Large" nil)) (radio-items run)) "no value: none is on")
    (pick-radio run 1)
    (ok (equal '(:size "l") (last-message run)))
    (ok (= 1 (count :size (messages run) :key (lambda (m) (if (consp m) (first m) m))))
        "one event for the one that goes on")
    (tell run '(:size "s"))
    (ok (equal '(("Small" t) ("Large" nil)) (radio-items run)))
    (tell run '(:sizes (("m" . "Medium") ("s" . "Small") ("l" . "Large"))))
    (ok (equal '(("Medium" nil) ("Small" t) ("Large" nil)) (radio-items run)))
    (tell run '(:size nil))
    (ok (notany #'second (radio-items run)))))

(defun form-view (model)
  (declare (ignore model))
  (in-window (ui:form (list (ui:slider "volume" :value 3 :max 10 :key "volume")
                            (ui:switch "dark" :checked t :key "dark")
                            (ui:radio-group "size" '(("s" . "Small")) :value "s" :key "size")
                            (ui:combobox "fruit" (list (ui:option "Apple" :key "apple"))
                                         :value "apple" :key "fruit")
                            (ui:submit-button "Send" :key "send"))
                      :on-submit :sent :key "f")))

(deftest the-new-inputs-are-in-a-form
  (with-iup-run (run (viewer 'form-view))
    (click run '("w" "f" "send"))
    (pump run)
    (ok (equal '(:sent (:volume 3 :dark "on" :size "s" :fruit "apple")) (last-message run)))))

;;; ---- the containers ----

(defun containers-view (model)
  (in-window (ui:toolbar (list (ui:button "A" :key "a") (ui:button "B" :key "b")) :key "tools")
             (ui:item-list (loop for name in (getf model :things '("one" "two"))
                                 collect (ui:text name :key name))
                           :ordered (getf model :ordered t) :key "things")
             (ui:scroll (loop for i below 40 collect (ui:text (format nil "Line ~D" i) :key i))
                        :key "log")
             (ui:split (list (ui:text "left" :key "left") (ui:text "right" :key "right"))
                       :position (getf model :at 30) :on-change :at :key "panes")
             (ui:status-bar (list (ui:text "ready" :key "text")) :key "foot")))

(defun marks (run)
  "The mark in front of each item of the list THINGS."
  (loop for box in (native-children (native run '("w" "things") :container))
        collect (first (child-titles box))))

(deftest the-containers
  (with-iup-run (run (viewer 'containers-view))
    (ok (equal "hbox" (native-class run '("w" "tools"))))
    (ok (equal "hbox" (native-class run '("w" "foot"))))
    (ok (equal '("1." "2.") (marks run)))
    (tell run '(:things ("one" "new" "two")))
    (ok (equal '("1." "2." "3.") (marks run)))
    (ok (equal '("one" "new" "two")
               (loop for box in (native-children (native run '("w" "things") :container))
                     collect (second (child-titles box)))))
    (tell run '(:things ("two")))
    (ok (equal '("1.") (marks run)))
    (tell run '(:ordered nil))
    (ok (equal (list (string (code-char #x2022))) (marks run)))
    (ok (equal "scrollbox" (native-class run '("w" "log"))))
    (ok (< (nth-value 1 (raster-size run '("w" "log"))) 400) "a long content does not make it high")))

(defun raster-size (run path)
  (values-list (mapcar #'parse-integer (split (attr run path "RASTERSIZE") #\x))))

(defun split-view (model)
  (list (ui:window (list (ui:split (list (ui:text "left" :key "left") (ui:text "right" :key "right"))
                                   :direction (getf model :way :horizontal)
                                   :position (getf model :at 30) :on-change :at :key "panes"))
                   :width 600 :height 200 :key "w")))

(deftest a-split
  (with-iup-run (run (viewer 'split-view) :backend (make-backend :show :inactive))
    (ok (equal "split" (native-class run '("w" "panes"))))
    (ok (= 300 (int-attr run '("w" "panes") "VALUE")))
    (set-native run '("w" "panes") "VALUE" "554")
    (fire (native run '("w" "panes")) "VALUECHANGED_CB")
    (pump run)
    (ok (equal '(:at 55) (last-message run)))
    (tell run '(:at 70))
    (ok (= 700 (int-attr run '("w" "panes") "VALUE")))
    (flet ((place (key)
             (mapcar #'parse-integer (split (attr run (list "w" "panes" key) "SCREENPOSITION") #\,))))
      (ok (< (first (place "left")) (first (place "right"))))
      (tell run '(:way :vertical))
      (ok (= (first (place "left")) (first (place "right"))))
      (ok (< (second (place "left")) (second (place "right"))) "one above the other")
      (ok (= 700 (int-attr run '("w" "panes") "VALUE"))))))

(defun window-colors (ih)
  "The colors, as (r g b), that the window of IH holds (Windows)."
  (cffi:load-foreign-library "user32.dll")
  (cffi:load-foreign-library "gdi32.dll")
  (flet ((call (name) (cffi:foreign-symbol-pointer name)))
    (let* ((window (cl-stack-iup:iup-attribute-pointer ih "WID"))
           (dc (cffi:foreign-funcall-pointer (call "GetDC") () :pointer window :pointer))
           (colors '()))
      (unwind-protect
           (destructuring-bind (width height)
               (mapcar #'parse-integer (split (iup:iup-get-attribute ih "RASTERSIZE") #\x))
             (dotimes (y height colors)
               (dotimes (x width)
                 (let ((color (cffi:foreign-funcall-pointer (call "GetPixel") () :pointer dc
                                                                                 :int x :int y :uint32)))
                   (pushnew (loop for shift in '(0 -8 -16) collect (logand #xFF (ash color shift)))
                            colors :test #'equal)))))
        (cffi:foreign-funcall-pointer (call "ReleaseDC") () :pointer window :pointer dc :int)))))

(defun lists-view (model)
  (flet ((lines (key)
           (ui:listbox (loop for i below 8 collect (ui:option "AAAAAAAA" :key i)) :key key)))
    (list (ui:window (list (ui:split (list (lines "left") (lines "right"))
                                     :position (getf model :at 30) :on-change :at :key "panes"))
                     :width 600 :height 200 :key "w"))))

(deftest the-bar-of-a-split-keeps-no-old-pixels
  (with-iup-run (run (viewer 'lists-view) :backend (make-backend :show :inactive))
    (if (not (on-windows-p))
        (skip "reads the pixels of a Win32 window")
        (let* ((panes (native run '("w" "panes")))
               (bar (iup:iup-get-child panes 0))
               (color (mapcar #'parse-integer (split (attr run '("w") "BGCOLOR") #\Space))))
          (flet ((clean-p () (pump run 0.3) (equal (list color) (window-colors bar))))
            (ok (clean-p) "the bar has the color of the window")
            (tell run '(:at 60))
            (ok (clean-p) "after the program moved it")
            (set-native run '("w" "panes") "VALUE" "450")
            (fire panes "VALUECHANGED_CB")
            (ok (clean-p) "after a person moved it"))))))

;;; ---- a list box ----

(defun files-view (model)
  (in-window (ui:listbox (loop for (key label) in (getf model :files '(("a" "a.txt") ("b" "b.txt")
                                                                       ("c" "c.txt")))
                               collect (ui:option label :key key
                                                        :enabled (not (equal key (getf model :off)))))
                         :label "Files" :selection-mode (getf model :mode :multiple)
                         :total (getf model :total) :offset (getf model :offset 0)
                         :selected (getf model :picked) :on-select :picked
                         :on-activate :opened :on-range (and (getf model :lazy) :ranged) :key "files")))

(defun pick-lines (run marks)
  "The person leaves the lines marked + in MARKS chosen."
  (set-native run '("w" "files") "VALUE" marks)
  (fire (native run '("w" "files")) "VALUECHANGED_CB")
  (pump run))

(deftest a-list-box-of-many
  (with-iup-run (run (viewer 'files-view))
    (ok (equal "list" (native-class run '("w" "files"))))
    (ok (equal '("a.txt" "b.txt" "c.txt") (items-of run '("w" "files"))))
    (pick-lines run "--+")
    (ok (equal '(:picked ("c")) (last-message run)))
    (pick-lines run "+-+")
    (ok (equal '(:picked ("c" "a")) (last-message run)) "in the order of choosing")
    (tell run '(:picked ("b")))
    (ok (equal "-+-" (attr run '("w" "files") "VALUE")))
    (tell run '(:files (("n" "new.txt") ("a" "a.txt") ("b" "b.txt"))))
    (ok (equal '("new.txt" "a.txt" "b.txt") (items-of run '("w" "files"))))
    (ok (equal "--+" (attr run '("w" "files") "VALUE")) "the choice follows the row")
    (tell run '(:off "n"))
    (pick-lines run "+-+")
    (ok (equal '(:off "n") (last-message run)) "a row that is not enabled is not chosen")
    (ok (equal "--+" (attr run '("w" "files") "VALUE")))))

(deftest a-list-box-of-one-and-of-none
  (with-iup-run (run (viewer 'files-view :mode :single :picked '("b")))
    (ok (= 2 (int-attr run '("w" "files") "VALUE")))
    (pick-lines run "3")
    (ok (equal '(:picked ("c")) (last-message run)))
    (cffi:with-foreign-string (text "c.txt")
      (cffi:foreign-funcall-pointer (callback (native run '("w" "files")) "DBLCLICK_CB") ()
                                    :pointer (native run '("w" "files")) :int 3 :pointer text :int))
    (pump run)
    (ok (equal '(:opened "c") (last-message run)))
    (tell run '(:mode :none))
    (pick-lines run "1")
    (ok (equal '(:mode :none) (last-message run)) "no choice, no event")
    (ok (zerop (int-attr run '("w" "files") "VALUE")))))

(deftest a-list-box-with-more-rows-than-it-has
  (with-iup-run (run (viewer 'files-view :mode :single :total 100 :offset 10 :lazy t))
    (let ((items (items-of run '("w" "files"))))
      (ok (= 5 (length items)))
      (ok (search "10" (first items)))
      (ok (search "87" (fifth items))))
    (pick-lines run "5")
    (ok (equal '(:ranged 13 20) (last-message run)) "the rows after the shown ones are asked for")
    (pick-lines run "1")
    (ok (equal '(:ranged 0 10) (last-message run)))
    (ok (zerop (int-attr run '("w" "files") "VALUE")) "and nothing is chosen")))

;;; ---- a tree ----

(defun folders-view (model)
  (in-window
   (ui:tree (list (ui:tree-item "Inbox"
                                (and (getf model :loaded)
                                     (list (ui:tree-item "Mail 1" nil :key "mail-1")
                                           (ui:tree-item "Mail 2" nil :key "mail-2")))
                                :total (and (getf model :loaded) 2)
                                :expanded (getf model :open) :on-toggle :open :on-range :asked
                                :key "inbox")
                  (ui:tree-item (getf model :name "Archive")
                                (list (ui:tree-item "Old" nil :key "old"))
                                :initial-expanded t :key "archive"))
            :label "Folders" :selection-mode (getf model :mode :single)
            :selected (getf model :picked) :on-select :picked :on-activate :opened
            :key "folders")))

(defparameter +folders+ '("w" "folders"))

(defun mark-node (run id on)
  "The person marks the node ID of the tree, or takes the mark away."
  (set-native run +folders+ (format nil "MARKED~D" id) (if on "YES" "NO"))
  (fire-ii (native run +folders+) "SELECTION_CB" id (if on 1 0))
  (pump run 0.3))

(deftest a-tree-shows-its-branches
  (with-iup-run (run (viewer 'folders-view))
    (ok (equal "tree" (native-class run +folders+)))
    (ok (equal (list '(0 "BRANCH" "Inbox") (list 1 "LEAF" (string (code-char #x2026)))
                     '(0 "BRANCH" "Archive") '(1 "LEAF" "Old"))
               (nodes-of run +folders+))
        "a branch whose rows are not known has a line for them")
    (ok (equal "COLLAPSED" (attr run +folders+ "STATE0")))
    (ok (equal "EXPANDED" (attr run +folders+ "STATE2")) "what the program starts open")
    (fire-i (native run +folders+) "BRANCHOPEN_CB" 0)
    (pump run 0.3)
    (ok (equal '((:open t) (:asked 0 20)) (last (messages run) 2)) "it opens, and its rows are asked for")
    (tell run '(:loaded t))
    (ok (equal '((0 "BRANCH" "Inbox") (1 "LEAF" "Mail 1") (1 "LEAF" "Mail 2")
                 (0 "BRANCH" "Archive") (1 "LEAF" "Old"))
               (nodes-of run +folders+)))
    (ok (equal "EXPANDED" (attr run +folders+ "STATE0")))
    (tell run '(:name "Attic"))
    (ok (equal "Attic" (attr run +folders+ "TITLE3")))
    (fire-i (native run +folders+) "BRANCHCLOSE_CB" 3)
    (pump run 0.3)
    (tell run '(:loaded nil))
    (ok (equal "COLLAPSED" (attr run +folders+ "STATE2")) "what the person closed stays closed")
    (tell run '(:open nil))
    (ok (equal "COLLAPSED" (attr run +folders+ "STATE0")))))

(deftest a-tree-with-one-choice
  (with-iup-run (run (viewer 'folders-view :loaded t :open t))
    (ok (notany (lambda (id) (equal "YES" (attr run +folders+ (format nil "MARKED~D" id))))
                '(0 1 2 3 4))
        "none is chosen when the program names none")
    (mark-node run 1 t)
    (ok (equal '(:picked (("inbox" "mail-1"))) (last-message run)))
    (tell run '(:picked (("archive" "old"))))
    (ok (equal "YES" (attr run +folders+ "MARKED4")))
    (ok (equal "NO" (attr run +folders+ "MARKED1")))
    (fire-i (native run +folders+) "EXECUTELEAF_CB" 2)
    (pump run)
    (ok (equal '(:opened ("inbox" "mail-2")) (last-message run)))))

(deftest a-tree-with-many-choices
  (with-iup-run (run (viewer 'folders-view :loaded t :open t :mode :multiple))
    (mark-node run 4 t)
    (mark-node run 1 t)
    (ok (equal '(:picked (("archive" "old") ("inbox" "mail-1"))) (last-message run)))
    (mark-node run 4 nil)
    (ok (equal '(:picked (("inbox" "mail-1"))) (last-message run)))
    (tell run '(:loaded nil))
    (tell run '(:loaded t))
    (ok (equal "YES" (attr run +folders+ "MARKED1")) "the choice is there when its row is again")))

;;; ---- a combo box ----

(defun fruit-view (model)
  (in-window (ui:combobox "fruit"
                          (loop for name in '("apple" "apricot" "pear")
                                when (eql 0 (search (getf model :query "") name))
                                  collect (ui:option (string-capitalize name) :key name))
                          :label "Fruit" :value (getf model :fruit) :text (getf model :query)
                          :free (getf model :free)
                          :on-search :query :on-change :fruit :key "fruit")))

(defparameter +fruit+ '("w" "fruit"))

(deftest a-combo-box
  (with-iup-run (run (viewer 'fruit-view :fruit "pear"))
    (ok (equal "list" (native-class run +fruit+)))
    (ok (equal "YES" (attr run +fruit+ "EDITBOX")))
    (ok (equal "Pear" (attr run +fruit+ "VALUE")) "the label of the value")
    (type-text run +fruit+ "ap")
    (pump run)
    (ok (equal '(:query "ap") (last-message run)))
    (ok (equal '("Apple" "Apricot") (items-of run +fruit+)))
    (ok (equal "ap" (attr run +fruit+ "VALUE")) "what is typed stays")
    (fire-text-ints (native run +fruit+) "ACTION" "Apricot" 2 1)
    (type-text run +fruit+ "Apricot")
    (pump run)
    (ok (equal '(:fruit "apricot") (last-message run)))
    (tell run '(:free t))
    (type-text run +fruit+ "apx")
    (pump run)
    (ok (find '(:fruit "apx") (messages run) :test #'equal) "with :free the text is the value")))

;;; ---- a table with a selection ----

(defun people-view (model)
  (in-window (ui:table '((:name "Ada") (:name "Bob") (:name "Eve"))
                       (list (canvas:column "Name" :name))
                       :selection-mode (getf model :mode :multiple) :selected (getf model :picked)
                       :on-select :picked :on-activate :opened :key "people")))

(deftest a-table-with-a-selection
  (with-iup-run (run (viewer 'people-view :picked '(2)))
    (let ((table (native run '("w" "people"))))
      (ok (equal "--+" (attr run '("w" "people") "SELECTEDLINES")))
      (iup:iup-set-str-attribute table "SELECTEDLINES" "+-+")
      (cffi:with-foreign-object (lines :int 2)
        (cffi:foreign-funcall-pointer (callback table "MULTISELECTION_CB") ()
                                      :pointer table :pointer lines :int 2 :int))
      (pump run)
      (ok (equal '(:picked (2 0)) (last-message run)))
      (tell run '(:picked (1)))
      (ok (equal "-+-" (attr run '("w" "people") "SELECTEDLINES"))))))

;;; ---- notes, tooltips, waiting ----

(defun notes-view (model)
  (in-window (ui:text-input "code" :label (getf model :label "Code") :value "x"
                                   :description "Four letters" :error (getf model :error) :key "code")
             (ui:button "Save" :busy (getf model :busy) :tooltip (getf model :tip) :key "save"
                               :a11y '(:label "Save the file"))))

(deftest notes-below-a-field
  (with-iup-run (run (viewer 'notes-view))
    (ok (equal "Four letters" (attr run '("w" "code") "TITLE" :note)))
    (tell run '(:error "Too short"))
    (ok (search "Too short" (attr run '("w" "code") "TITLE" :note)))
    (ok (search "Four letters" (attr run '("w" "code") "TITLE" :note)))
    (tell run '(:error nil))
    (ok (equal "Four letters" (attr run '("w" "code") "TITLE" :note)))
    (ok (equal "Code" (attr run '("w" "code") "TITLE" :label)))))

(deftest tooltips-and-waiting
  (with-iup-run (run (viewer 'notes-view))
    (ok (equal "Save the file" (attr run '("w" "save") "TIP")))
    (tell run '(:tip "Ctrl+S"))
    (ok (equal "Ctrl+S" (attr run '("w" "save") "TIP")))
    (tell run '(:tip nil))
    (ok (equal "Save the file" (attr run '("w" "save") "TIP")))
    (tell run '(:busy t))
    (ok (equal "BUSY" (attr run '("w" "save") "CURSOR")))
    (tell run '(:busy nil))
    (ok (not (equal "BUSY" (attr run '("w" "save") "CURSOR"))))))

;;; ---- context menus ----

(defun menus-view (model)
  (declare (ignore model))
  (in-window (ui:stack (list (ui:button "Info" :key "info") (ui:text "plain" :key "text"))
                       :context-menu "ctx" :key "box")
             (ui:listbox (list (ui:option "One" :key "one" :context-menu "ctx")
                               (ui:option "Two" :key "two"))
                         :key "files")
             (ui:menu "Info" (list (ui:menu-item "Mute" :kind :check :checked t :on-click :mute
                                                        :key "mute"))
                      :on-open :opened :key "ctx")))

(deftest a-context-menu
  (with-iup-run (run (viewer 'menus-view))
    (let ((backend (ui:ui-run-backend run))
          (menu (native run '("w" "ctx"))))
      (ok (equal "menu" (native-class run '("w" "ctx"))) "a menu of its own, not in the window")
      (press-button (native run '("w" "box" "info")) 1 2 2)
      (pump run)
      (ok (null (probe-popups backend)) "the left button opens none")
      (press-button (native run '("w" "box" "info")) 3 2 2)
      (pump run)
      (ok (equal '(:opened ("w" "box")) (last-message run)) "the node that names the menu")
      (ok (= 1 (length (probe-popups backend))))
      (ok (same-element-p menu (first (probe-popups backend))))
      (press-button (native run '("w" "files")) 3 4 4)
      (pump run)
      (ok (equal '(:opened ("w" "files" "one")) (last-message run)) "a row has its own")
      (click run '("w" "ctx" "mute"))
      (pump run)
      (ok (equal :mute (last-message run))))))

;;; ---- popovers ----

(defun popover-view (model)
  (in-window (ui:button "More" :key "more")
             (and (getf model :open t)
                  (ui:popover (list (ui:text-input "q" :key "q"))
                              :anchor (getf model :anchor "more")
                              :dismiss (getf model :dismiss :any)
                              :on-close :closed :key "pop"))))

(deftest a-popover-is-at-its-anchor
  (with-iup-run (run (viewer 'popover-view) :backend (make-backend :show :inactive))
    (pump run 0.2)
    (flet ((place (path) (mapcar #'parse-integer (split (attr run path "SCREENPOSITION") #\,))))
      (let ((anchor (place '("w" "more")))
            (popover (place '("w" "pop"))))
        (ok (equal "dialog" (native-class run '("w" "pop"))))
        (ok (< (abs (- (first anchor) (first popover))) 20))
        (ok (<= (second anchor) (second popover) (+ (second anchor) 60)) "below it")))
    (tell run '(:open nil))
    (ok (null (native run '("w" "pop"))))))

(deftest a-popover-without-an-anchor
  (with-iup-run (run (viewer 'popover-view :anchor nil :open nil)
                     :backend (make-backend :show :inactive))
    (pump run 0.3)                      ; the window is where GTK leaves it
    (tell run '(:open t))
    (flet ((place (path part)
             (mapcar #'parse-integer (split (attr run path "SCREENPOSITION" part) #\,))))
      (ok (equal (place '("w") :viewport) (place '("w" "pop") :control))
          "at the corner of what the window holds, not over its title"))))

(deftest what-dismisses-a-popover
  (flet ((messages-with (dismiss)
           (with-iup-run (run (viewer 'popover-view :dismiss dismiss))
             (let ((popover (native run '("w" "pop"))))
               (fire-i popover "K_ANY" iup:+k-esc+)
               (pump run)
               (let ((escape (length (messages run))))
                 (fire-i popover "FOCUS_CB" 0)
                 (pump run)
                 (list escape (- (length (messages run)) escape)))))))
    (ok (equal '(1 1) (messages-with :any)))
    (ok (equal '(1 0) (messages-with :request)))
    (ok (equal '(0 0) (messages-with :none)))))

;;; ---- drag and drop ----

(defun drop-view (model)
  (declare (ignore model))
  (in-window (ui:listbox (list (ui:option "A" :key "a" :drag '(:file "a"))
                               (ui:option "B" :key "b"))
                         :key "files")
             (ui:button "Bin" :on-drop :binned :drag '(:bin) :key "bin")
             (ui:text "plain" :key "text")))

(deftest a-row-is-dropped-on-a-button
  (with-iup-run (run (viewer 'drop-view) :backend (make-backend :show :inactive))
    (pump run 0.3)
    (ok (equal "YES" (attr run '("w" "files") "DRAGSOURCE")))
    (ok (equal "YES" (attr run '("w" "bin") "DROPTARGET")))
    (ok (not (equal "YES" (attr run '("w" "text") "DRAGSOURCE"))))
    (ok (drag run '("w" "files") 4 4 '("w" "bin")))
    (ok (equal '(:binned (:file "a") :on nil) (last-message run)))
    (let ((count (length (messages run))))
      (ok (drag run '("w" "bin") 4 4 '("w" "bin")))
      (ok (= count (length (messages run))) "not on itself: the source is named to the run"))))

(defun order-view (model)
  (declare (ignore model))
  (in-window (ui:listbox (list (ui:option "A" :key "a" :drag '(:row "a"))
                               (ui:option "B" :key "b" :on-drop :onto)
                               (ui:option "C" :key "c"))
                         :on-drop :moved :key "rows")))

(deftest a-drop-in-a-list-says-where
  (with-iup-run (run (viewer 'order-view) :backend (make-backend :show :inactive))
    (pump run 0.3)
    (let ((path '("w" "rows")))
      (flet ((y (number) (loop for y from 1 below 400 by 3
                               when (= number (iup:iup-convert-xy-to-pos (native run path) 5 y))
                                 return y)))
        (ok (drag run path 5 (y 1) path 5 (y 3)))
        (ok (equal '(:moved (:row "a") :before "c") (last-message run)) "in front of a row")
        (ok (drag run path 5 (y 1) path 5 (y 2)))
        (ok (equal '(:onto (:row "a") :on nil) (last-message run)) "on a row that takes drops")
        (ng (drag run path 5 (y 3) path 5 (y 1)) "a row without a :drag stays")))))

(defun text-drop-view (model)
  (declare (ignore model))
  (list (ui:window (list (ui:text "plain" :key "text")) :on-drop-text :got :key "w")))

(defun drop-text (run text)
  "What IUP reports when a person drops TEXT of another program at the window's 1, 1."
  (let ((window (native run '("w")))
        (encoding (if (on-windows-p) :utf-16le :utf-8)))
    (cffi:with-foreign-string ((data size) text :encoding encoding)
      (cffi:with-foreign-string (type (if (on-windows-p) "UNICODETEXT" "UTF8_STRING"))
        (cffi:foreign-funcall-pointer (callback window "DROPDATA_CB") ()
                                      :pointer window :pointer type :pointer data :int size
                                      :int 1 :int 1 :int)))
    (pump run)))

(deftest a-text-dropped-on-a-window
  (with-iup-run (run (viewer 'text-drop-view))
    (ok (equal "YES" (attr run '("w") "DROPTARGET")))
    (let ((text (format nil "gr~C~C ~C" (code-char 252) (code-char 223) (code-char #x1F600))))
      (drop-text run text)
      (ok (equal (list :got text) (last-message run))))
    (drop-text run (make-string (+ 10 ui:+ui-dropped-text-limit+) :initial-element #\a))
    (ng (search "aaaa" (prin1-to-string (rest (messages run)))) "one too long is refused whole")))

;;; ---- the protocol's own programs ----

(deftest vocabulary-probes
  (dolist (name '(:vocabulary :selection))
    (testing (format nil "gallery program ~(~A~)" name)
      (multiple-value-bind (equal-count count mismatches) (probe-program name)
        (ok (= equal-count count) (format nil "~D of ~D commits" equal-count count))
        (ok (null mismatches) (format nil "~@[first difference ~S~]" mismatches))))))

;;; ---- secrets ----

(defun secret-things-view (model)
  (in-window (ui:stack (append (list (ui:heading "sesame" :key "h") (ui:progress :value 1/2 :key "p")
                                     (ui:link "sesame" :href "https://x.org/sesame" :on-click :go :key "l")
                                     (ui:image "x" :alt "sesame" :key "i")
                                     (ui:text "x" :tooltip "sesame" :key "t"))
                               (ecase (getf model :input)
                                 ((nil) '())
                                 (:slider (list (ui:slider "s" :value 1 :key "in")))
                                 (:switch (list (ui:switch "s" :checked t :key "in")))
                                 (:radio (list (ui:radio-group "s" '(("a" . "A")) :value "a" :key "in")))
                                 (:listbox (list (ui:listbox (list (ui:option "sesame" :key "a")) :key "in")))
                                 (:tree (list (ui:tree (list (ui:tree-item "sesame" nil :key "a")) :key "in")))
                                 (:combobox (list (ui:combobox "s" (list (ui:option "sesame" :key "a"))
                                                               :value "a" :key "in")))))
                       :a11y '(:secret t) :key "safe")))

(deftest the-new-nodes-keep-a-secret
  (with-iup-run (run (viewer 'secret-things-view))
    (ng (find-if (lambda (text) (search "sesame" text)) (native-texts (native run '("w")))))
    (ok (zerop (int-attr run '("w" "safe" "p") "VALUE")) "a progress tells no value")
    (ng (search "sesame" (str (attr run '("w" "safe" "t") "TIP"))))
    (ng (search "sesame" (str (attr run '("w" "safe" "l") "URL")))))
  (dolist (input '(:slider :switch :radio :listbox :tree :combobox))
    (testing (format nil "~(~A~)" input)
      (call-with-refusals (viewer 'secret-things-view :input input)
                          (lambda (run causes)
                            (declare (ignorable run))
                            (ok (funcall causes) "refused, as the other inputs IUP cannot hide")
                            (ng (native run '("w" "safe" "in"))))))))
