;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)


(defstruct (scroll-view (:constructor %make-scroll-view)))

(atty/mode:define-mode scroll-mode (pane-mode))

(defmethod mode-of ((r scroll-view)) 'scroll-mode)

(defmethod draw-overlay ((r scroll-view) screen)
           "Only what says it is on and how to get out: what is being read is the pane."
           (let ((cols (tty:screen-width screen))
                 (rows (tty:screen-height screen))
                 (leave (car (find #'exit-scroll-mode
                                   (atty/mode:keys-in-force (atty/mode:mode-named 'scroll-mode))
                                   :key #'cdr))))
             ;; The desk has one shared footer. Leave the pane's own
             ;; search counter intact and let a prompt own the input row.
             (when (or (not +desk+) (eq r (first (watcher-overlays *client*))))
               (atty/cells:draw (atty/ui:label (format nil " reading back~@[ · ~A leaves~] " leave)
                                               :face :chip-scrolled)
                                (tty:screen-grid screen) cols rows
                                :left (max (if +desk+ +mode-chip-width+ 0) (chrome-left *client*))
                                :top (max 0 (- rows (if +desk+ 1 (1+ (chrome-bottom *client*)))))))
             (setf (tty:screen-cursor-visible screen) nil)))

(defun current-scroll-view ()
  (find-if (lambda (it) (typep it 'scroll-view)) (watcher-overlays *client*)))

(declaim (ftype (function () t) scroll-mode))
(defcommand (scroll-mode :group scrolling) ()
            "browse pane history with the keyboard. Press q to return to live output"
            (unless (current-scroll-view)
              (push-overlay *client* (%make-scroll-view))))

(defcommand (exit-scroll-mode :unlisted) ()
            (let ((r (current-scroll-view)))
              (when r (pop-overlay *client* r)))
            (search-pane (here-server) *client* nil nil nil :clear)
            (scroll-to-bottom))

(defcommand (find-in-pane :group scrolling) ()
            "search pane history as you type. Use n and N to move between matches"
            (open-palette *client* :find))

(defcommand (find-next :group scrolling) ()
            "go to the next older match"
            (search-pane (here-server) *client* nil nil nil :next))

(defcommand (find-previous :group scrolling) ()
            "go to the next newer match"
            (search-pane (here-server) *client* nil nil nil :back))

(defcommand (start-selection :group scrolling) ()
            "mark the top visible line, then scroll and press y to copy"
            (select-pane-rows *client* :start))

(defcommand (copy-lines :group scrolling) ()
            "copy the lines marked, or the screen, to the clipboard"
            (select-pane-rows *client* :copy))

(defcommand (scroll-mode-page-up :group scrolling) ()
            "browse pane history starting one page back"
            (scroll-mode)
            (scroll-page-up))

(loop :for (chord does) :in `(("Up" ,#'scroll-up) ("k" ,#'scroll-up)
                              ("Down" ,#'scroll-down) ("j" ,#'scroll-down)
                              ("PageUp" ,#'scroll-page-up) ("PageDown" ,#'scroll-page-down)
                              ("SPC" ,#'scroll-page-down)
                              ("C-u" ,#'scroll-half-page-up) ("C-d" ,#'scroll-half-page-down)
                              ("g" ,#'scroll-to-top) ("Home" ,#'scroll-to-top)
                              ("G" ,#'scroll-to-bottom) ("End" ,#'scroll-to-bottom)
                              ("q" ,#'exit-scroll-mode) ("Escape" ,#'exit-scroll-mode)
                              ("RET" ,#'exit-scroll-mode)
                              ("/" ,#'find-in-pane) ("n" ,#'find-next) ("N" ,#'find-previous)
                              ("v" ,#'start-selection) ("y" ,#'copy-lines))
      :do (atty/mode:define-key 'scroll-mode chord does))
