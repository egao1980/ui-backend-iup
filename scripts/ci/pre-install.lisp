;;;; CI hook (cl-repository ci action, phase install), loaded after the client.
;;;; Linux: libiup is the GTK 3 build, and the tests need an X display, so the
;;;; job installs the GTK 3 runtime and Xvfb. Other systems: nothing.

(in-package #:cl-user)

(defun ui-backend-iup-ci-linux-p ()
  (and (uiop:os-unix-p) (not (uiop:os-macosx-p))))

(defun ui-backend-iup-ci-run (command)
  "Run COMMAND (a list of strings), as root: through sudo when the job is not."
  (let ((root (equal "0" (uiop:run-program '("id" "-u") :output '(:string :stripped t)))))
    (format t "~&; ci: ~{~A~^ ~}~%" command)
    (uiop:run-program (if root command (cons "sudo" command))
                      :output :interactive :error-output :interactive)))

(when (ui-backend-iup-ci-linux-p)
  (ui-backend-iup-ci-run '("apt-get" "update"))
  (ui-backend-iup-ci-run '("env" "DEBIAN_FRONTEND=noninteractive"
                           "apt-get" "install" "-y" "--no-install-recommends"
                           "libgtk-3-0" "xvfb")))
