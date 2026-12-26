(in-package #:ui-backend-iup/tests)

;;; secret-test (#14): a node marked :A11Y (:SECRET T). A text or number input is
;;; a password control of the platform; a node IUP can only show in clear is
;;; refused; the text of a node nobody types into is written as marks.

(defun native-hides-p (run key-path)
  "True when the platform's own control at KEY-PATH draws marks, asked of the
platform and not of IUP. The element must be mapped."
  (let ((control (cl-stack-iup:iup-attribute-pointer (native run key-path) "WID")))
    #+darwin (and (search "Secure" (cffi:foreign-funcall "object_getClassName"
                                                         :pointer control :string))
                  t)
    #+(or windows win32) (/= 0 (cffi:foreign-funcall "SendMessageW" :pointer control
                                                                    :uint #xD2 ; EM_GETPASSWORDCHAR
                                                                    :pointer (cffi:null-pointer)
                                                                    :pointer (cffi:null-pointer)
                                                                    :intptr))
    #-(or darwin windows win32) (= 0 (cffi:foreign-funcall "gtk_entry_get_visibility"
                                                           :pointer control :int))))

(defun fields-view (model)
  (let ((a11y (list :secret (getf model :secret))))
    (ui:window (list (ui:text-input "p" :key "p" :value (getf model :p "hunter2") :a11y a11y
                                        :on-change :p :on-submit :entered)
                     (ui:number-input "n" :key "n" :label "N" :value 4711 :a11y a11y)
                     (ui:text-input "q" :key "q" :value "plain")
                     (ui:badge "sesame" :key "b" :a11y a11y)
                     (ui:code-block "sesame" :key "c" :a11y a11y))
               :key "w" :title "Fields")))

(defun fields (secret)
  (make-instance 'recorder :view #'fields-view :fields (list :secret secret)))

(deftest a-secret-input-is-a-password-control
  (with-iup-run (run (fields t))
    (dolist (path '(("w" "p") ("w" "n")))
      (ok (equal "YES" (attr run path "PASSWORD")))
      (ok (native-hides-p run path) "the platform's control hides it"))
    (ok (not (native-hides-p run '("w" "q"))) "a field that is no secret does not")
    (type-text run '("w" "p") "swordfish")
    (press-return run '("w" "p"))
    (ui:ui-run-step run)
    (ok (equal '((:p "swordfish") (:entered "swordfish")) (messages run))
        "the program gets what is typed")
    (ok (native-hides-p run '("w" "p")))))

(deftest a-shown-text-that-is-secret-is-written-as-marks
  (with-iup-run (run (fields t))
    (ok (equal "********" (attr run '("w" "b") "TITLE")))
    (ok (equal "********" (attr run '("w" "c") "VALUE")))))

(deftest a-field-becomes-secret-and-back
  (with-iup-run (run (fields nil))
    (ok (not (native-hides-p run '("w" "p"))))
    (ok (equal "sesame" (attr run '("w" "b") "TITLE")))
    (type-text run '("w" "p") "swordfish")
    (dolist (secret '(t nil))
      (ui:ui-send (list :secret secret) run)
      (ui:ui-run-step run)
      (dolist (path '(("w" "p") ("w" "n")))
        (ok (eq secret (native-hides-p run path)) (format nil "~S secret: ~S" path secret)))
      (ok (equal "swordfish" (attr run '("w" "p") "VALUE")) "the text stays")
      (ok (same-element-p (native run '("w" "p"))
                          (iup:iup-get-child (native run '("w") :container) 0))
          "in its place")
      (ok (same-element-p (native run '("w" "n"))
                          (iup:iup-get-child (native run '("w" "n") :outer) 1))
          "under its label")
      (ok (equal (if secret "********" "sesame") (attr run '("w" "b") "TITLE"))))
    (type-text run '("w" "p") "again")
    (ui:ui-run-step run)
    (ok (equal "again" (getf (ui:ui-model run) :p)) "the new control reports typing")))

(defun call-with-refusals (program function)
  "A driven run of PROGRAM that answers UI-BACKEND-ERROR with CONTINUE. FUNCTION
gets the run and a function that gives the causes so far, oldest first."
  (let ((causes '()))
    (handler-bind ((ui:ui-backend-error (lambda (c)
                                          (push (ui:ui-error-cause c) causes)
                                          (invoke-restart (find-restart 'continue c)))))
      (with-iup-run (run program)
        (funcall function run (lambda () (reverse causes)))))))

(defun unmaskable-view (model)
  (let ((a11y (list :secret (getf model :secret))))
    (ui:window (list (ui:text "before" :key "before")
                     (ui:textarea "a" :key "a" :value "open sesame" :a11y a11y)
                     (ui:select-input "s" '(("r" . "Crimson")) :key "s" :value "r" :a11y a11y)
                     (ui:date-input "d" :key "d" :value "1999-12-31" :a11y a11y)
                     (ui:text "after" :key "after"))
               :key "w" :title "Refused")))

(defun unmaskable (secret)
  (make-instance 'recorder :view #'unmaskable-view :fields (list :secret secret)))

(defun check-refused (run causes)
  (ok (every (lambda (c) (typep c 'backend:iup-unmaskable-secret)) causes))
  (ok (equal '(ui:textarea ui:select-input ui:date-input)
             (mapcar #'backend:iup-unmaskable-secret-class causes)))
  (ok (notany (lambda (c)
                (let ((text (princ-to-string c)))
                  (or (search "sesame" text) (search "Crimson" text) (search "1999" text))))
              causes)
      "the report does not tell the secret")
  (dolist (key '("a" "s" "d"))
    (ok (null (native run (list "w" key))) (format nil "~A has no element" key)))
  (ok (equal '("before" "after") (child-titles (native run '("w") :container)))
      "its siblings stay"))

(deftest a-secret-iup-cannot-hide-is-refused
  (call-with-refusals
   (unmaskable t)
   (lambda (run causes)
     (check-refused run (funcall causes)))))

(deftest a-shown-field-that-becomes-such-a-secret-goes
  (call-with-refusals
   (unmaskable nil)
   (lambda (run causes)
     (ok (null (funcall causes)))
     (ok (equal "open sesame" (attr run '("w" "a") "VALUE")))
     (ui:ui-send '(:secret t) run)
     (ui:ui-run-step run)
     (check-refused run (funcall causes)))))
