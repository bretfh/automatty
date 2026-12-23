;;;; Only the optional atty/desktop system installs a graphical attachment.
(in-package #:atty)

(defvar *desktop-driver* nil)
(defvar *desktop-check* nil)

(defun desktop (name)
  (unless *desktop-driver*
    (error "Build with make desktop and run dist/desktop/atty desktop."))
  (funcall *desktop-check*)
  (when (string= name "--check")
    (format t "SDL3, Cairo, Pango and built-in shaders ready.~%")
    (return-from desktop))
  ;; Codex launches commands under a synthetic non-interactive terminal.
  ;; Its automatic NO_COLOR must not outlive the launcher in a new desktop
  ;; server. Preserve the user's setting on ordinary launches.
  (when (and (equal "1" (sb-ext:posix-getenv "CODEX_CI"))
             (equal "dumb" (sb-ext:posix-getenv "TERM"))
             (equal "1" (sb-ext:posix-getenv "NO_COLOR")))
    (sb-posix:unsetenv "NO_COLOR"))
  (let* ((path (if *fresh-start* (start-fresh-server) (ensure-server)))
         (why (funcall *desktop-driver* path name)))
    (when (and (eq why :restarting) (server-back-p path)) (exec-successor))
    (report-exit-reason name why)))
