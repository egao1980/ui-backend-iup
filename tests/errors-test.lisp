(in-package #:ui-backend-iup/tests)

;;; errors-test: nodes the backend does not show (the protocol's
;;; UI-UNSUPPORTED-NODE with USE-PLACEHOLDER and SKIP-NODE) and a failed IUP
;;; call (IUP-CALL-ERROR inside UI-BACKEND-ERROR, with CONTINUE and ABORT-RUN).
;;; Brief: "ui-backend-iup contract", Mapping (last row), Conditions.

(defun unshown-view (model)
  (declare (ignore model))
  (ui:window (list (ui:text "before" :key "before")
                   (ui:drawing-view :key "plot" :a11y '(:label "Plot"))
                   (ui:chart :line :key "chart" :title "Sales"
                                   :series (list (canvas:make-series "s" '((0 . 1) (1 . 2)))))
                   (ui:text "after" :key "after"))
             :key "w" :title "Unshown"))

(defun unshown ()
  (make-instance 'recorder :view #'unshown-view))

(defun call-with-unsupported (restart-name function)
  "A driven run of UNSHOWN that answers UI-UNSUPPORTED-NODE with RESTART-NAME.
FUNCTION gets the run and the conditions signalled during the mount."
  (let ((seen '()))
    (handler-bind ((ui:ui-unsupported-node
                     (lambda (c)
                       (push c seen)
                       (let ((restart (find-restart restart-name c)))
                         (when restart (invoke-restart restart))))))
      (with-iup-run (run (unshown) :unsupported nil)
        (funcall function run (reverse seen))))))

(deftest unsupported-node-is-signalled
  (call-with-unsupported
   'ui:use-placeholder
   (lambda (run seen)
     (ok (= 2 (length seen)) "one condition per node the backend does not show")
     (ok (every (lambda (c) (typep c 'ui:ui-unsupported-node)) seen))
     (ok (equal '(ui:drawing-view ui:chart)
                (mapcar (lambda (c) (class-name (class-of (ui:ui-error-node c)))) seen)))
     (ok (every (lambda (c) (eq (ui:ui-run-backend run) (ui:ui-error-backend c))) seen)))))

(deftest use-placeholder-shows-a-label
  (call-with-unsupported
   'ui:use-placeholder
   (lambda (run seen)
     (declare (ignore seen))
     (ok (equal "label" (native-class run '("w" "plot"))))
     (ok (equal "drawing-view: Plot" (attr run '("w" "plot") "TITLE"))
         "the class name and the a11y label")
     (ok (equal "label" (native-class run '("w" "chart"))))
     (ok (equal 4 (iup:iup-get-child-count (native run '("w") :container))))
     (ok (same-element-p (iup:iup-get-child (native run '("w") :container) 1)
                         (native run '("w" "plot") :outer))
         "in the node's place"))))

(deftest skip-node-leaves-it-out
  (call-with-unsupported
   'ui:skip-node
   (lambda (run seen)
     (declare (ignore seen))
     (ok (null (native run '("w" "plot"))))
     (ok (null (native run '("w" "chart"))))
     (ok (equal '("before" "after") (child-titles (native run '("w") :container)))))))

(defun call-with-failing-create (restart-name function)
  "A driven run of SMALL on a backend whose BUTTON has no IUP class, answering
UI-BACKEND-ERROR with RESTART-NAME. FUNCTION gets the run and the conditions."
  (let ((seen '())
        (backend (make-backend :fail-classes '(ui:button))))
    (handler-bind ((ui:ui-backend-error
                     (lambda (c)
                       (push c seen)
                       (let ((restart (find-restart restart-name c)))
                         (when restart (invoke-restart restart))))))
      (with-iup-run (run (small) :backend backend)
        (funcall function run (reverse seen))))))

(deftest failed-create-is-a-backend-error
  (call-with-failing-create
   'continue
   (lambda (run seen)
     (ok (= 1 (length seen)) "one error: the later ops of the node are skipped")
     (let ((c (first seen)))
       (ok (typep c 'ui:ui-backend-error))
       (ok (and c (eq 'ui:backend-create (ui:ui-error-operation c))))
       (ok (and c (typep (ui:ui-error-cause c) 'backend:iup-call-error))
           "the cause is the backend's IUP-CALL-ERROR")
       (ok (and c (typep (ui:ui-error-cause c) 'backend:iup-call-error)
                (equal "IupCreate" (backend:iup-call-error-function (ui:ui-error-cause c))))
           "which names the C function"))
     (ok (subtypep 'backend:iup-call-error 'error))
     (ok (null (native run '("w" "go"))) "after CONTINUE the node has no element")
     (ok (equal "log 0" (attr run '("w" "status") "TITLE")) "its siblings are mounted")
     (ok (= 2 (iup:iup-get-child-count (native run '("w") :container))))
     (ui:ui-send '(:name "Zed") run)
     (ui:ui-run-step run)
     (ok (equal "log 1" (attr run '("w" "status") "TITLE")) "and the run goes on")
     (ok (equal "Zed" (attr run '("w" "name") "VALUE"))))))

(deftest abort-run-after-a-failed-create
  (call-with-failing-create
   'ui:abort-run
   (lambda (run seen)
     (ok (= 1 (length seen)))
     (ok (eq :aborted (ui:ui-run-state run)))
     (ok (not (ui:ui-run-live-p run)))))
  (ok (zerop (iup:iup-is-opened)) "BACKEND-STOP still closes IUP"))
