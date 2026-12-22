;;;; Only the optional atty/desktop system installs a graphical attachment.
(in-package #:atty)

(defvar *desktop-driver* nil)

(defun desktop (name)
  (unless *desktop-driver*
    (error "Build with make desktop and run dist/desktop/atty desktop."))
  (let* ((path (if *fresh-start* (start-fresh-server) (ensure-server)))
         (why (funcall *desktop-driver* path name)))
    (when (and (eq why :restarting) (server-back-p path)) (exec-successor))
    (report-exit-reason name why)))
