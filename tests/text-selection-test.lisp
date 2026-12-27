(in-package #:ui-backend-iup/tests)

;;; text-selection-test (#18): the caret and the selection of a text field, told to an
;;; agent and set by one, on the native controls. The cases are those of ui-protocol's
;;; tests/text-selection-test.lisp.

(defparameter *clef* (string (code-char #x1D11E))
  "One character outside the BMP: two UTF-16 units, four UTF-8 bytes.")

(defun caret-view (model)
  (destructuring-bind (&key (value "ab") (enabled t) secret read-only upcase &allow-other-keys) model
    (ui:window
     (list (ui:text-input "x" :label "X" :key "x" :on-change '(:value)
                              :value (if upcase (string-upcase value) value)
                              :read-only read-only :enabled enabled
                              :a11y (and secret '(:secret t)))
           (ui:textarea "n" :label "N" :key "n" :initial-value (format nil "one~%two"))
           (ui:text-input "q" :label "Q" :key "q" :value "quiet")
           (ui:number-input "i" :label "I" :key "i" :value 12 :on-change '(:number))
           (ui:button "B" :key "b" :on-click :clicked))
     :key "w" :title "Carets")))

(defmacro with-carets ((run &rest fields) &body body)
  `(with-iup-run (,run (make-instance 'recorder :view #'caret-view :fields (list ,@fields)))
     ,@body))

(defun caret-node (run &optional (key "x"))
  (ui:ui-tree :run run :root (list "w" key)))

(defun carets (run &optional (key "x"))
  "-> (value caret selection) as an agent reads them."
  (let ((node (caret-node run key)))
    (list (getf node :value) (getf node :caret :none) (getf node :selection :none))))

(defun caret-act (run action value &optional (key "x") &rest options)
  (apply #'ui:ui-act (list "w" key) action :value value :run run options))

(defun person-selects (run key start end)
  "What a person's mouse or arrow keys do: the native control moves, and nobody is told."
  (if (= start end)
      (set-native run (list "w" key) "CARETPOS" (princ-to-string start))
      (set-native run (list "w" key) "SELECTIONPOS" (format nil "~D:~D" start end))))

(defun person-types (run key text)
  "TEXT goes in at the native caret, then VALUECHANGED_CB comes, as from the keyboard."
  (set-native run (list "w" key) "INSERT" text)
  (fire (native run (list "w" key)) "VALUECHANGED_CB"))

(defun undo (run key)
  (set-native run (list "w" key) "CLIPBOARD" "UNDO"))

(defun caret-refusal (thunk)
  "The condition THUNK signals."
  (handler-case (progn (funcall thunk) nil)
    (error (condition) condition)))

;;; ---- Reading ----

(deftest an-agent-reads-the-caret
  (with-carets (run)
    (ok (getf (ui:backend-capabilities (ui:ui-run-backend run)) :text-selection))
    (person-selects run "x" 1 1)
    (ok (equal '("ab" 1 :none) (carets run)))
    (person-selects run "x" 0 2)
    (ok (equal '(0 2) (sort (copy-list (third (carets run))) #'<)))
    (ok (equal '(:change :focus :select-text :insert-text) (getf (caret-node run) :actions)))
    (testing "a view-owned value of two lines: a line end is one character"
      (person-selects run "n" 4 4)
      (ok (equal (list (format nil "one~%two") 4 :none) (carets run "n")))
      (person-selects run "n" 7 7)
      (ok (equal (list (format nil "one~%two") 7 :none) (carets run "n"))))
    (testing "no text field"
      (dolist (key '("i" "b"))
        (ok (eq :none (second (carets run key))))
        (ok (null (ui:backend-text-selection
                   (ui:ui-run-backend run) (ui:ui-handle run (list "w" key)))))))))

;;; ---- Setting ----

(deftest an-agent-sets-the-selection
  (with-carets (run)
    (caret-act run :select-text '(0 2))
    (ok (equal '("ab" 2 (0 2)) (carets run)))
    (ok (equal "0:2" (attr run '("w" "x") "SELECTIONPOS")))
    (caret-act run :select-text '(2 0))
    (ok (equal '("ab" 0 (2 0)) (carets run)) "the anchor first, then the caret")
    (caret-act run :select-text '(1 1))
    (ok (equal '("ab" 1 :none) (carets run)))
    (person-selects run "x" 2 2)
    (ok (equal '("ab" 2 :none) (carets run)) "what a person does later counts")
    (caret-act run :select-text '(1 5) "n")
    (ok (equal (list (format nil "one~%two") 5 '(1 5)) (carets run "n")))
    (pump run)
    (ok (null (messages run)) "no event")))

;;; ---- Inserting ----

(deftest an-agent-inserts-at-the-caret
  (with-carets (run)
    (person-selects run "x" 1 1)
    (caret-act run :insert-text "--")
    (ok (equal "a--b" (attr run '("w" "x") "VALUE")))
    (ok (equal '("a--b" 3 :none) (carets run)) "the caret is behind it")
    (pump run)
    (ok (equal '((:value "a--b")) (messages run)) "one change")
    (testing "in place of the selection, whichever end the caret is at"
      (caret-act run :select-text '(3 1))
      (caret-act run :insert-text "+")
      (ok (equal '("a+b" 2 :none) (carets run))))
    (testing "nothing in place of it"
      (caret-act run :select-text '(0 2))
      (caret-act run :insert-text "")
      (ok (equal '("b" 0 :none) (carets run))))
    (testing "a view-owned value, and a line end"
      (person-selects run "n" 3 4)
      (caret-act run :insert-text "+" "n")
      (ok (equal '("one+two" 4 :none) (carets run "n")))
      (caret-act run :insert-text (format nil "~%x~%") "n")
      (ok (equal (list (format nil "one+~%x~%two") 7 :none) (carets run "n"))))))

(deftest a-letter-typed-between-the-read-and-the-act
  (with-carets (run)
    (person-selects run "x" 1 1)
    (ok (equal '("ab" 1 :none) (carets run)))
    ;; the person types; the run has not handled it yet
    (person-types run "x" "P")
    (person-selects run "x" 2 2)
    (caret-act run :insert-text "-")
    (pump run)
    (ok (equal "aP-b" (getf (ui:ui-model run) :value)) "no letter is lost")
    (ok (equal '((:value "aPb") (:value "aP-b")) (messages run)) "two edits, in order")
    (ok (equal '("aP-b" 3 :none) (carets run)))
    (testing "an agent that says what it read is told that it is old"
      (ok (typep (caret-refusal (lambda () (caret-act run :insert-text "!" "x" :saw "ab")))
                 'ui:ui-stale-change))
      (ok (equal '("aP-b" 3 :none) (carets run)) "and nothing was done"))))

;; GTK 3 has no undo, and nothing was checked on Cocoa
(deftest one-undo-takes-the-whole-insert-back
  (if (not (uiop:os-windows-p))
      (skip "checked on Windows")
      (with-carets (run :value "one two")
        (person-selects run "x" 1 5)
        (caret-act run :insert-text "several words")
        (pump run)
        (ok (equal "oseveral wordswo" (attr run '("w" "x") "VALUE")))
        (undo run "x")
        (ok (equal "one two" (attr run '("w" "x") "VALUE")))
        (testing "a multiline edit control gives back what was replaced and keeps the insert"
          (person-selects run "n" 1 5)
          (caret-act run :insert-text "several words" "n")
          (pump run)
          (undo run "n")
          (ok (equal (format nil "one~%tseveral wordswo")
                     (unix-lines (attr run '("w" "n") "VALUE"))))))))

(deftest the-program-has-the-last-word
  (with-carets (run :upcase t)
    (caret-act run :select-text '(2 2))
    (caret-act run :insert-text "c")
    (pump run)
    (ok (equal '("ABC" 3 :none) (carets run)) "the caret stays when the program changes the text")
    (caret-act run :select-text '(1 1))
    (caret-act run :insert-text "x")
    (pump run)
    (ok (equal '("AXBC" 2 :none) (carets run)))
    (ui:ui-send '(:value "z") run)
    (pump run)
    (ok (equal '("Z" 1 :none) (carets run)) "a caret is held to a shorter text")))

;;; ---- Indices ----

(deftest an-index-counts-lisp-characters
  (let ((text (concatenate 'string "a" *clef* "b")))
    (with-carets (run :value text)
      (caret-act run :select-text '(3 3))
      (ok (equal (list text 3 :none) (carets run)) "not UTF-16 units, not bytes")
      (caret-act run :select-text '(1 2))
      (ok (equal (list text 2 '(1 2)) (carets run)))
      (caret-act run :insert-text (concatenate 'string *clef* *clef*))
      (ok (equal (list (concatenate 'string "a" *clef* *clef* "b") 3 :none) (carets run)))
      (caret-act run :select-text '(0 0) "n")
      (caret-act run :insert-text (format nil "~A~%~A" *clef* *clef*) "n")
      (ok (equal (list (format nil "~A~%~Aone~%two" *clef* *clef*) 3 :none) (carets run "n")))
      (ok (typep (caret-refusal (lambda () (caret-act run :select-text '(5 5)))) 'ui:ui-error)))))

;;; ---- Refusals and secrets ----

(deftest-parametrize a-field-that-takes-no-insert
    ((fields key selects)
     :ids '("disabled" "read-only" "no-handler")
     :rows '(((:enabled nil) "x" nil) ((:read-only t) "x" t) (() "q" t)))
  (with-iup-run (run (make-instance 'recorder :view #'caret-view :fields fields))
    (let ((before (attr run (list "w" key) "VALUE")))
      (ok (caret-refusal (lambda () (caret-act run :insert-text "!" key))))
      (ok (equal before (attr run (list "w" key) "VALUE")))
      (ok (integerp (second (carets run key))) "its caret is still told")
      (if selects
          (progn (caret-act run :select-text '(0 1) key)
                 (ok (equal '(0 1) (third (carets run key)))))
          (ok (caret-refusal (lambda () (caret-act run :select-text '(0 1) key))))))))

(deftest a-secret-field-tells-no-place
  (with-carets (run :secret t :value "hunter2")
    (person-selects run "x" 2 5)
    (let ((node (caret-node run)))
      (ok (eq :none (getf node :caret :none)))
      (ok (eq :none (getf node :selection :none)))
      (ok (equal '(:change :focus :insert-text) (getf node :actions)))
      (ok (not (search "hunter" (prin1-to-string node)))))
    (ok (caret-refusal (lambda () (caret-act run :select-text '(0 1)))))
    (let ((report (caret-act run :insert-text "-")))
      (pump run)
      (ok (equal "hu-r2" (getf (ui:ui-model run) :value)) "an insert goes in")
      (ok (equal report (caret-act run :insert-text "")) "and tells nothing"))
    (testing "the mark goes"
      (ui:ui-send '(:secret nil) run)
      (pump run)
      (ok (integerp (second (carets run)))))))

(deftest a-field-that-becomes-secret-keeps-its-caret
  (with-carets (run :value "hunter2")
    (caret-act run :select-text '(3 3))
    (ui:ui-send '(:secret t) run)
    (pump run)
    (caret-act run :insert-text "-")
    (pump run)
    (ok (equal "hun-ter2" (getf (ui:ui-model run) :value)))))

;;; ---- What the view owns ----

(deftest a-field-that-owns-its-text
  (let ((path '("w" "f")))
    (with-iup-run (run (make-instance
                        'recorder
                        :fields '(:start "one" :shown t)
                        :view (lambda (model)
                                (ui:window
                                 (and (getf model :shown)
                                      (list (ui:text-input "f" :key "f" :label "F"
                                                               :initial-value (getf model :start))
                                            (ui:details "D" nil :key "d" :initial-open t)
                                            (ui:checkbox "c" :key "c" :label "C"
                                                             :initial-checked t)))
                                 :key "w"))))
      (ok (equal "one" (attr run path "VALUE")) "it starts at the value given")
      (ok (equal "OPEN" (attr run '("w" "d") "STATE")))
      (ok (equal "ON" (attr run '("w" "c") "VALUE")))
      (type-text run path "two")
      (pump run)
      (ok (null (messages run)) "no handler, no message")
      (ok (equal '(:value "two") (loop for (key value) on (ui:ui-node-state path :run run) by #'cddr
                                       when (eq key :value) append (list key value))))
      (ui:ui-send '(:start "other") run)
      (pump run)
      (ok (equal "two" (attr run path "VALUE")) "a later start changes nothing")
      (ui:ui-send '(:shown nil) run)
      (pump run)
      (ui:ui-send '(:shown t) run)
      (pump run)
      (ok (equal "two" (attr run path "VALUE")) "built again it shows what the person left"))))
