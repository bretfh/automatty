(in-package #:atty)

(defun desktop (name)
  "Use the Studio export beside this executable. Check it before starting a server."
  (let* ((me (or (executable-path) (error "Run the installed atty executable.")))
         (client (namestring (merge-pathnames "automatty-desktop" me))))
    (unless (executable-p client)
      (error "No graphical client at ~A. Install the desktop pair or run make desktop." client))
    (when (string= name "--check")
      ;; SDL's offscreen video driver requires EGL on macOS. Exercise the
      ;; chooser and native libraries there without opening a video device.
      #+darwin (pty:become client '("--check-chooser"))
      #-darwin
      (progn
        (sb-posix:setenv "SDL_VIDEO_DRIVER" "offscreen" 1)
        (sb-posix:setenv "SDL_AUDIO_DRIVER" "dummy" 1)
        (pty:become client '("--self-test"))))
    (when (and (equal "1" (sb-ext:posix-getenv "CODEX_CI"))
               (equal "dumb" (sb-ext:posix-getenv "TERM"))
               (equal "1" (sb-ext:posix-getenv "NO_COLOR")))
      (sb-posix:unsetenv "NO_COLOR"))
    (let ((path (if *fresh-start* (start-fresh-server) (ensure-server))))
      (pty:become client (list "--attach" path name)))))
