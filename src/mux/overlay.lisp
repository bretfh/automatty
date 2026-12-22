;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

(defgeneric overlay-laid-tree (overlay)
  (:documentation "The widget tree OVERLAY was last laid out as, for clicks."))

(defgeneric draw-overlay (thing screen)
  (:documentation "Draw THING onto SCREEN, over whatever the session put there.
This is the seam: anything that can write cells can be put on top, and nothing
else needs to know about it."))

(defgeneric overlay-ticks-p (thing)
  (:documentation "Whether THING on top says how long something has been, and
so is drawn again every second whether anything was said or not.")
  (:method (thing) (declare (ignore thing)) nil))

(defgeneric overlay-passes-keys-p (thing)
  (:documentation "Whether what is typed goes on to the pane while THING is on
top, as it would with nothing there. Something beside the panes rather than in
front of them, that only says things, need not take the keyboard away.")
  (:method (thing) (declare (ignore thing)) nil))

(defgeneric mode-of (thing)
  (:documentation "Which mode a watcher is in while THING is on top.")
  (:method (thing) (declare (ignore thing)) 'pane-mode))

(defgeneric overlay-name (thing)
  (:documentation "What THING on top is called, for its header: nil for
something that need not be said.")
  (:method (thing) (declare (ignore thing)) nil))

(declaim (ftype (function (t watcher) t) close-overlay))
(defgeneric close-overlay (thing watcher)
  (:documentation "Take THING off the top of WATCHER, the way its own close key
would.")
  (:method (thing watcher) (pop-overlay watcher thing)))

(declaim (ftype (function (t string string) t) overlay-session-renamed))
(defgeneric overlay-session-renamed (thing old new)
  (:documentation "THING, drawn on top, hears that session OLD is now NEW.")
  (:method (thing old new) (declare (ignore thing old new)) nil))

(defgeneric overlay-field (thing)
  (:method (thing) (declare (ignore thing)) nil))

(defgeneric overlay-rail-cursor (thing)
  (:method (thing) (declare (ignore thing)) nil))

(defgeneric overlay-unbound-key (thing chord watcher)
  (:documentation "What to do with a key the mode has no binding for. A prompt
puts it in what has been typed; most things ignore it.")
  (:method (thing chord watcher) (declare (ignore thing chord watcher)) nil))

(defun overlay-tree (&key title path right toolbar body status hints (close t) (keys t))
  "The whole of something on top, as one tree that fills its room."
  (apply #'atty/ui:column :align :stretch :expand 1
         (remove nil
                 (list (header-band title :path path :right right :close close)
                       toolbar
                       (atty/ui:column :align :stretch :expand 1 (or body (atty/ui:label "")))
                       status
                       (footer-band hints
                                    :right (list (and keys (hint "?" "keys" :runs "describe mode"))
                                                 (hint "Esc" "close" :runs :close)))))))

(defvar *rows* nil
  "While one frame is drawn or one key is handled, the pane rows worked out
for it, so they are worked out once.")

(declaim (ftype (function (watcher) tty:screen) overlaid-screen))
(defun overlaid-screen (watcher)
  "What WATCHER sees of SESSION with whatever it has on top drawn over it."
  (let* ((screen (watcher-session-screen watcher))
         (work (let ((had (unless (watcher-desktop watcher) (watcher-screen watcher))))
                 (if (and had (= (tty:screen-width had) (tty:screen-width screen))
                          (= (tty:screen-height had) (tty:screen-height screen)))
                     had
                     (setf (watcher-screen watcher)
                           (tty:make-screen :width (tty:screen-width screen)
                                            :height (tty:screen-height screen)))))))
    (unless (watcher-desktop watcher) (tty:screen-copy work screen))
    (let ((*client* watcher)
          (*rows* (list nil)))
      (dolist (it (reverse (watcher-overlays watcher)))
        (draw-overlay it work))
      (unless (watcher-desktop watcher) (draw-desk-navigation watcher work))
      (draw-field watcher work)
      (draw-rail-cursor watcher work)
      (if (menu-due-p watcher)
          (draw-menu watcher work)
          (setf (watcher-menu watcher) nil
                (watcher-menu-full watcher) nil))
      (unless (or (watcher-desktop watcher) (watcher-navigation watcher)) (draw-mode-chip watcher work)))
    work))

(defun draw-rail-cursor (watcher screen)
  (let* ((top (first (watcher-overlays watcher)))
         (on (and top (overlay-rail-cursor top)))
         (tree (watcher-geometry watcher))
         (row (and on tree
                   (labels ((walk (w)
                              (if (and (typep w 'rail-row) (equal on (rail-row-session w)))
                                  w
                                  (some #'walk (atty/ui:parts w)))))
                     (walk tree)))))
    (when row
      (atty/cells:draw (atty/ui:label "▶" :face :strong) (tty:screen-grid screen)
                       (1+ (atty/ui:left row)) (1+ (atty/ui:top row))
                       :left (atty/ui:left row) :top (atty/ui:top row)))))

(defun mode-word (watcher)
  (if (menu-due-p watcher)
      (values "MENU" :mode-menu)
      (case (watcher-mode watcher)
        (scroll-mode (values "SCROLL" :mode-scroll))
        ((prompt-mode entry-mode) (values "PROMPT" :mode-prompt))
        ((switchboard-mode board-type-mode) (values "BOARD" :mode-board))
        (reference-mode (values "HELP" :mode-menu))
        (navigator-mode (values "PANES" :mode-board))
        ((queue-mode queue-filter-mode review-mode) (values "QUEUE" :mode-queue))
        (t (values "PANE" :mode-pane)))))

(defun draw-mode-chip (watcher screen)
  (let ((rows (tty:screen-height screen))
        (cols (tty:screen-width screen)))
    (when (and (plusp (chrome-bottom watcher)) (> rows 2))
      (multiple-value-bind (word face) (mode-word watcher)
        (let* ((text (format nil " ~A " word))
               (y (- rows (if +desk+ 1 2)))
               (room (if (plusp (chrome-left watcher)) (chrome-left watcher) +mode-chip-width+)))
          (atty/cells:draw (atty/ui:label text :face face)
                           (tty:screen-grid screen) cols (1+ y)
                           :left (max 0 (floor (- room (length text)) 2)) :top y))))))

(defun draw-field (watcher screen)
  (let* ((top (first (watcher-overlays watcher)))
         (typed (and top (overlay-field top)))
         (cols (tty:screen-width screen))
         (rows (tty:screen-height screen))
         (left (if (plusp (chrome-left watcher)) (chrome-left watcher) +mode-chip-width+))
         (y (- rows (if +desk+ 1 2))))
    (setf (watcher-field watcher) nil)
    (when (and typed (watcher-session watcher) (plusp y) (< left cols))
      (destructuring-bind (prefix text hints) typed
        (let ((tree (atty/ui:row :spacing 0 :background-color (bar-face :bg-well)
                                 (atty/ui:label " ")
                                 (atty/ui:label (format nil " ~A " prefix) :face :brand)
                                 (atty/ui:label " ")
                                 (atty/ui:label text :face :strong)
                                 (atty/ui:gap)
                                 (or hints (atty/ui:label "")))))
          (atty/cells:draw tree (tty:screen-grid screen) cols (1+ y) :left left :top y)
          (setf (watcher-field watcher) tree
                (tty:screen-cursor-x screen) (min (1- cols) (+ left 4 (length prefix)
                                                               (atty/cells:columns-of text)))
                (tty:screen-cursor-y screen) y
                (tty:screen-cursor-visible screen) t))))))

(defun bar-shown-p (watcher)
  (or (null (watcher-session watcher)) (watcher-bar-p watcher)))

(defgeneric overlay-shows-panes-p (thing)
  (:method (thing) (declare (ignore thing)) nil))

(declaim (ftype (function (watcher t) t) push-overlay))
(defun push-overlay (watcher it)
  (push it (watcher-overlays watcher))
  (let ((server (watcher-server watcher)))
    (when (and server (overlay-shows-panes-p it))
      (dolist (s (server-sessions server))
        (mapc #'pane-poke (session-panes s)))))
  (update-mode watcher)
  (setf (watcher-behind watcher) t)
  it)

(defun pop-overlay (watcher it)
  (setf (watcher-overlays watcher) (remove it (watcher-overlays watcher)))
  (update-mode watcher)
  (setf (watcher-behind watcher) t))

(defun update-mode (watcher)
  "The mode whatever is on top asks for, or the pane's when nothing is."
  (setf (watcher-mode watcher) (mode-of (first (watcher-overlays watcher)))
        (watcher-partial-chord watcher) nil
        (watcher-pending-since watcher) nil
        (watcher-menu watcher) nil))

(defun draw-overlay-tree (tree watcher screen &key top)
  "Draw TREE over the session, under the bar unless TOP says where, on its
own ground, and hide the cursor. Answers the laid tree."
  (let* ((cols (tty:screen-width screen))
         (rows (tty:screen-height screen))
         (top (or top (chrome-top watcher rows)))
         (left (min cols (chrome-left watcher)))
         (foot (max top (- rows (chrome-bottom watcher))))
         (m (atty/cells:make-cells (tty:screen-grid screen) cols rows)))
    (atty/cells:fill-rect m left top (- cols left) (- foot top) (term:make-face :bg (bar-face :bg)))
    (atty/cells:draw tree (tty:screen-grid screen) cols foot :left left :top top)
    (setf (tty:screen-cursor-visible screen) nil)
    tree))

(defgeneric overlay-clicked (thing line col watcher)
  (:documentation "A press of the mouse at LINE, COL while THING is drawn over
the session: true when THING took it, so it goes no further.")
  (:method (thing line col watcher)
    (let* ((tree (overlay-laid-tree thing))
           (hit (and tree (button-at tree line col))))
      (and hit (handle-button thing (bar-button-runs hit) watcher)))))

(defun handle-button (thing runs watcher)
  "What every button on every surface means: :close closes THING, a name runs
that command, a function is called. Answers whether RUNS was one of those;
anything else is THING's own to make sense of."
  (cond ((eq runs :close) (close-overlay thing watcher) t)
        ((stringp runs) (run-command runs watcher) t)
        ((functionp runs) (let ((*client* watcher)) (funcall runs)) t)
        (t nil)))
