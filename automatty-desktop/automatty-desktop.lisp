(in-package #:automatty-desktop)

(defun start ()
  "Studio and direct launches show the chooser. The CLI supplies a live socket."
  (let* ((args (uiop:command-line-arguments))
         (attach (and (equal (first args) "--attach") (= 3 (length args)))))
    (app:run (lambda ()
               (if attach
                   (make-instance 'main :path (second args) :session (third args))
                   (make-instance 'main)))
             :backend :sdl :title "Automatty" :width 1280 :height 800)))
