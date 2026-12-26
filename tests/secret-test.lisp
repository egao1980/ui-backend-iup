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

;;; ---- below a secret container (#16) ----

(defun native-texts (ih)
  "Every text the element IH and those under it show; not what a password control holds."
  (flet ((value (name) (iup:iup-get-attribute ih name))
         (upto (name) (or (parse-integer (or (iup:iup-get-attribute ih name) "") :junk-allowed t)
                          0)))
    (remove nil
            (append
             (list (value "TITLE") (value "TIP") (value "CUEBANNER")
                   (and (not (equal "YES" (value "PASSWORD"))) (value "VALUE")))
             (when (equalp "tabs" (iup:iup-get-class-name ih))
               (loop for i below 3 collect (value (format nil "TABTITLE~D" i))))
             (when (equalp "table" (iup:iup-get-class-name ih))
               (loop for column from 1 to (upto "NUMCOL")
                     collect (value (format nil "TITLE~D" column))
                     append (loop for line from 1 to (upto "NUMLIN")
                                  collect (value (format nil "~D:~D" line column)))))
             (mapcan #'native-texts (native-children ih))))))

(defun vault-things (s)
  "Nodes with the text S wherever they take one, each with a run key."
  (flet ((key (name) (ui:run-key name)))
    (list (ui:text s :key (key "text"))
          (ui:badge s :key (key "badge"))
          (ui:code-block s :key (key "code"))
          (ui:kv-list (list (cons s s)) :key (key "pairs"))
          (ui:button s :on-click :go :key (key "button"))
          (ui:card (ui:text s :key "leaf") :title s :footer s :key (key "card"))
          (ui:fieldset (ui:text s :key "leaf") :legend s :key (key "fieldset"))
          (ui:details s (ui:text s :key "leaf") :open t :key (key "details"))
          (ui:tabs (list (cons "one" s) (cons "two" s)) :active "two" :on-select :tab
                                                        :key (key "tabs") :content (ui:text s :key "leaf"))
          (ui:table (list (list :c s)) (list (canvas:column s :c :name s :sortable t))
                    :sort s :on-sort :sort :key (key "table"))
          (ui:text-input "p" :label "In" :value s :on-change :p :key (key "input")))))

(defun vault-view (things)
  "A view of THINGS in the open; with :PLACE :HIDDEN two levels below a secret
container; with :UNMARKED there, the mark gone."
  (lambda (model)
    (let ((place (getf model :place)))
      (ui:window (list (ui:stack (and (null place) things) :key "open")
                       (ui:stack (ui:stack (and place things) :key "inner")
                                 :key "vault"
                                 :a11y (and (not (eq place :unmarked)) '(:secret t))))
                 :key "w" :title "Vault"))))

(defun put (run place)
  (ui:ui-send (list :place place) run)
  (ui:ui-run-step run))

(defun shown-in-clear-p (run)
  (some (lambda (text) (search "zanzibar" text)) (native-texts (native run '("w")))))

(deftest nodes-that-move-below-a-secret-container
  (flet ((path (name) (list "w" "vault" "inner" (ui:run-key name))))
    (with-iup-run (run (make-instance 'recorder :view (vault-view (vault-things "zanzibar"))))
      (ok (shown-in-clear-p run) "in the open")
      (put run :hidden)
      (ok (not (shown-in-clear-p run)))
      (ok (equal "********" (attr run (path "text") "TITLE")))
      (ok (native-hides-p run (path "input")) "a field is a password control")
      (ok (equal "In" (attr run (path "input") "TITLE" :label)) "with its caption")
      (type-text run (path "input") "swordfish")
      (ui:ui-run-step run)
      (ok (equal "swordfish" (getf (ui:ui-model run) :p)) "the program gets what is typed")
      (put run :unmarked)
      (ok (equal "zanzibar" (attr run (path "text") "TITLE")) "the mark goes")
      (ok (not (native-hides-p run (path "input"))))
      (put run :hidden)
      (ok (not (shown-in-clear-p run)) "the mark comes back, on a container")
      (ok (native-hides-p run (path "input"))))))

(deftest nodes-mounted-below-a-secret-container
  (with-iup-run (run (make-instance 'recorder :view (vault-view (vault-things "zanzibar"))
                                              :fields '(:place :hidden)))
    (ok (not (shown-in-clear-p run)))
    (ok (native-hides-p run (list "w" "vault" "inner" (ui:run-key "input"))))))

(deftest what-iup-cannot-hide-goes-below-a-secret-container
  (let ((things (list (ui:text "before" :key (ui:run-key "before"))
                      (ui:textarea "a" :key (ui:run-key "a") :value "zanzibar")
                      (ui:date-input "d" :key (ui:run-key "d") :value "1999-12-31"))))
    (dolist (steps '((nil :hidden) (:unmarked :hidden) (:hidden)))
      (call-with-refusals
       (make-instance 'recorder :view (vault-view things) :fields (list :place (first steps)))
       (lambda (run causes)
         (dolist (place (rest steps)) (put run place))
         (ok (funcall causes) (format nil "~S: refused" steps))
         (ok (every (lambda (c) (typep c 'backend:iup-unmaskable-secret)) (funcall causes)))
         (dolist (key '("a" "d"))
           (ok (null (native run (list "w" "vault" "inner" (ui:run-key key))))
               (format nil "~A has no element" key)))
         (ok (equal '("********")
                    (child-titles (native run '("w" "vault" "inner") :container)))
             "their sibling stays, with marks"))))))

(deftest the-other-texts-of-a-secret-node
  (let ((mark '(:secret t)) (s "zanzibar"))
    (with-iup-run (run (make-instance
                        'recorder
                        :view (lambda (model)
                                (declare (ignore model))
                                (list (ui:window
                                       (list (ui:menu-bar
                                              (ui:menu s (ui:menu-item s :shortcut "Ctrl+z" :key "i")
                                                       :key "m")
                                              :key "bar" :a11y mark)
                                             (ui:alert s :title s :buttons (list (cons s :b))
                                                         :key "alert" :a11y mark))
                                       :key "w" :title s :a11y mark)
                                      (ui:tray :tooltip s :key "tray" :a11y mark)))))
      (ok (equal "********" (attr run '("w") "TITLE")))
      (ok (equal "********" (attr run '("w" "bar" "m") "TITLE")))
      (ok (equal (format nil "********~C********" #\Tab) (attr run '("w" "bar" "m" "i") "TITLE")))
      (ok (notany (lambda (text) (search s text)) (native-texts (native run '("w" "alert")))))
      (ok (equal "********" (attr run '("tray") "TITLE"))))))
