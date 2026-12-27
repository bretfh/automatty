(in-package #:automatty-desktop)

(when (equal "1" (uiop:getenv "ATTY_MAC_EXPORT"))
  ;; The launcher constructs its installation before calling START. Supply
  ;; the running image at launch time. Darwin has no /proc/self/exe.
  (defmethod initialize-instance :around
      ((app lisp-graphics/run/install:installation) &rest args &key &allow-other-keys)
    (if (getf args :executable)
        (call-next-method)
        (apply #'call-next-method app :executable sb-ext:*runtime-pathname* args)))
  ;; Studio embeds SPIR-V. Include the Metal stages so users don't need
  ;; the shader toolchain when the first window opens.
  (lisp-graphics/gpu:cache-overlay-shaders :metal t))

(defun check-chooser ()
  "Check the installed client without requiring a display or a GPU."
  (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
    (lisp-graphics/sdl:ensure-loaded)
    (assert (>= (cffi:foreign-funcall "SDL_GetVersion" :int) 3002000))
    (let ((surface (paint:make 160 48)))
      (unwind-protect
           (progn
             (paint:text surface "Automatty" 0 0 #xffffff)
             (assert (plusp (paint:extent surface "Automatty"))))
        (paint:dispose surface)))
    (ui:with-view (host (make-instance 'main) :width 900 :height 520)
      (assert (ui:bounds host "session-name"))
      (assert (ui:bounds host "attach"))))
  (write-line "PASS standalone session chooser, SDL3, Cairo and Pango"))

(defun start ()
  "Studio and direct launches show the chooser. The CLI supplies a live socket."
  (let* ((args (uiop:command-line-arguments))
         (attach (and (equal (first args) "--attach") (= 3 (length args)))))
    (when (equal args '("--check-chooser"))
      (return-from start (check-chooser)))
    (app:run (lambda ()
               (if attach
                   (make-instance 'main :path (second args) :session (third args))
                   (make-instance 'main)))
             :backend :sdl :title "Automatty" :width 1280 :height 800)))
