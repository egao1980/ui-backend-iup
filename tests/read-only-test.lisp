(in-package #:ui-backend-iup/tests)

;;; :READ-ONLY fields (ui-protocol#92): the program changes them, a person does not.

(defun read-only-view (model)
  (destructuring-bind (&key (read-only t) (name "Ada") (notes "n") (age 36) (day "2026-12-27")
                         (news t) (size "l") &allow-other-keys)
      model
    (ui:window
     (list (ui:text-input "name" :key "name" :value name :on-change :name :read-only read-only)
           (ui:textarea "notes" :key "notes" :value notes :on-change :notes :read-only read-only)
           (ui:number-input "age" :key "age" :value age :on-change :age :read-only read-only)
           (ui:date-input "day" :key "day" :value day :on-change :day :read-only read-only)
           (ui:checkbox "news" :key "news" :label "News" :checked news :on-change :news
                               :read-only read-only)
           (ui:select-input "size" '(("s" . "Small") ("l" . "Large")) :key "size" :value size
                                   :on-change :size :read-only read-only))
     :key "w" :title "Read-only")))

(defun read-only-program (&rest initargs)
  (apply #'make-instance 'recorder :view #'read-only-view initargs))

(defun program-sets (run key value)
  "The program changes its model."
  (ui:ui-send (list key value) run)
  (ui:ui-run-step run))

(deftest a-read-only-text-has-readonly
  (with-iup-run (run (read-only-program))
    (dolist (key '("name" "notes" "age"))
      (ok (equal "YES" (attr run (list "w" key) "READONLY")) key)
      (ok (not (equal "NO" (attr run (list "w" key) "ACTIVE"))) "it takes the focus"))
    (program-sets run :read-only nil)
    (dolist (key '("name" "notes" "age"))
      (ok (equal "NO" (attr run (list "w" key) "READONLY")) key))))

(deftest a-change-of-a-read-only-control-is-put-back
  (with-iup-run (run (read-only-program))
    (flet ((changes ()
             (append (after run (pick-date run '("w" "day") "2027/01/02"))
                     (after run (set-toggle run '("w" "news") nil))
                     (after run (pick-item run '("w" "size") 1)))))
      (ok (null (changes)) "no event")
      (ok (equal "2026/12/27" (attr run '("w" "day") "VALUE")))
      (ok (equal "ON" (attr run '("w" "news") "VALUE")))
      (ok (eql 2 (int-attr run '("w" "size") "VALUE")))
      (program-sets run :read-only nil)
      (ok (equal '((:day "2027-01-02") (:news nil) (:size "s")) (changes)) "editable again")
      (program-sets run :read-only t)
      (ok (null (after run (set-toggle run '("w" "news") t))))
      (ok (equal "OFF" (attr run '("w" "news") "VALUE")) "to what the person had chosen"))))

(deftest the-program-changes-a-read-only-field
  (with-iup-run (run (read-only-program))
    (loop for (key name value shown)
            in '((:name "name" "Grace" "Grace") (:notes "notes" "x" "x") (:age "age" 41 "41")
                 (:day "day" "2027-11-12" "2027/11/12") (:news "news" nil "OFF") (:size "size" "s" "1"))
          do (program-sets run key value)
             (ok (equal shown (attr run (list "w" name) "VALUE")) name))
    (after run (set-toggle run '("w" "news") t))
    (ok (equal "OFF" (attr run '("w" "news") "VALUE")) "the new value is what is put back")))
