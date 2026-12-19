;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

;;; The separator owns its cells for the whole drag. No part of the
;;; neighbouring PTYs, including their scrollbars, is a resize target.
(defclass divider (atty/ui:rule)
  ((split :initarg :split :reader divider-split)
   (tiles :initarg :tiles :reader divider-tiles)
   (index :initarg :index :reader divider-index)))

(defmethod atty/ui:under ((w divider) line col)
  (when (and (<= (atty/ui:top w) line) (< line (atty/ui:bottom w))
             (<= (atty/ui:left w) col) (< col (atty/ui:right w)))
    w))

(defmethod atty/ui:measure ((w divider) m aw ah)
  (declare (ignore m ah))
  (values (if (and (atty/ui:upright w) (>= aw 90)) 3 1) 1))

(defmethod atty/ui:paint ((w divider) (m atty/cells:cells))
  (when (and (plusp (atty/ui:width w)) (plusp (atty/ui:height w)))
    (let* ((across (atty/ui:upright w))
           (x (+ (atty/ui:left w) (floor (atty/ui:width w) 2)))
           (y (+ (atty/ui:top w) (floor (atty/ui:height w) 2))))
      (atty/cells:fill-rect m (if across x (atty/ui:left w)) (atty/ui:top w)
                            (if across 1 (atty/ui:width w)) (atty/ui:height w)
                            (atty/cells:face-of w) (if across #\│ #\─))
      (atty/cells:say-at m x y (if across "↔" "↕")
                         (term:make-face :fg (bar-face :fg) :bg (bar-face :bg-active) :bold t)))))

(defun grab-divider (watcher divider x y)
  (let* ((across (atty/ui:upright divider))
         (sizes (mapcar (if across #'atty/ui:width #'atty/ui:height)
                        (divider-tiles divider))))
    (setf (watcher-held watcher)
          (list :divider divider (if across x y) sizes (watcher-layout watcher)
                (watcher-cols watcher) (watcher-rows watcher)))))

(defun move-divider (watcher held x y)
  (destructuring-bind (kind divider start sizes layout cols rows) held
    (declare (ignore kind))
    (when (and (eq layout (watcher-layout watcher)) (not (watcher-zoomed watcher))
               (= cols (watcher-cols watcher)) (= rows (watcher-rows watcher)))
      (let* ((view (watcher-view watcher))
             (split (divider-split divider))
             (across (atty/ui:upright divider))
             (index (divider-index divider))
             (pair (nthcdr index sizes))
             (total (+ (first pair) (second pair)))
             (least (min (if across 16 4) (floor total 2)))
             (value (max least (min (- total least)
                                    (+ (first pair) (- (if across x y) start)))))
             (new (copy-list sizes)))
        (when (plusp least)
          (setf (nth index new) value
                (nth (1+ index) new) (- total value)
                (view-shares view) (acons split new (remove split (view-shares view) :key #'car)))
          (view-changed watcher))))))

(defun splits-under (tree)
  (when (split-p tree)
    (cons tree (loop :for part :in (split-parts tree) :append (splits-under part)))))

(defun desk-balance ()
  (let ((view (watcher-view *client*))
        (splits (splits-under (watcher-layout *client*))))
    (setf (view-shares view) (remove-if (lambda (entry) (member (car entry) splits))
                                       (view-shares view)))
    (view-changed *client*)))

(defun desk-swap ()
  "Exchange the focused pane and the next pane in the window's layout."
  (let* ((session (watcher-session *client*))
         (window (watcher-window *client*))
         (panes (window-panes window))
         (a (watcher-focus *client*))
         (b (or (second (member a panes)) (first panes))))
    (when (and a b (not (eq a b)))
      (labels ((swap (tree)
                 (cond ((eq tree a) b) ((eq tree b) a)
                       ((split-p tree) (make-split (split-way tree) (mapcar #'swap (split-parts tree))))
                       (t tree))))
        (change-window session window
                       (lambda (w)
                         (when (eq (window-layout w) (window-layout window))
                           (setf (window-layout w) (swap (window-layout w)))))))
      (setf (watcher-focus *client*) a)
      (dolist (w (session-watchers session)) (draw-again w)))))

;;; Measure tiles at zero, so headers and footers have no influence on
;;; the ratios. Reuse the normal row/column rounding and the real pane-area.
(defclass desk-tile (atty/ui:widget) ())

(defmethod atty/ui:measure ((tile desk-tile) m aw ah)
  (declare (ignore m aw ah))
  (values 0 0))

(defmethod atty/ui:lay ((tile desk-tile) m x y width height)
  (call-next-method)
  (let ((parts (atty/ui:parts tile)))
    (if (rest parts)
        (let ((head (if (> height 1) 1 0)) (foot (if (> height 2) 1 0)))
          (atty/ui:lay (first parts) m x y width head)
          (atty/ui:lay (second parts) m x (+ y head) width (- height head foot))
          (atty/ui:lay (third parts) m x (+ y height (- foot)) width foot))
        (atty/ui:lay (first parts) m x y width height))))

(defmethod atty/ui:paint ((tile desk-tile) (m atty/cells:cells))
  (dolist (part (atty/ui:parts tile))
    (when (and (plusp (atty/ui:width part)) (plusp (atty/ui:height part)))
      (atty/ui:paint part m))))

(defmethod atty/ui:under ((tile desk-tile) line col)
  (when (and (<= (atty/ui:top tile) line) (< line (atty/ui:bottom tile))
             (<= (atty/ui:left tile) col) (< col (atty/ui:right tile)))
    (call-next-method)))

(defun desk-pane (session view pane focusp)
  (let* ((zoomed (eq pane (view-zoomed-in session view)))
         (agent (pane-agent pane))
         (state (and (pane-known-p pane) (agent:agent-state agent)))
         (asks (agent:agent-asks agent nil))
         (back (view-back view pane))
         (look (view-look view pane))
         (name (pane-display-name pane))
         (id (pane-id pane))
         (title (atty/ui:row :spacing 0
                             (atty/ui:label (if focusp " ◆ " "   ") :face :here)
                             (atty/ui:label (format nil "~D.~D  ~A " (or (nth-value 1 (window-of session pane)) 1)
                                                    (or (pane-number session pane) 1) name)
                                            :face (if focusp :strong :default))
                             (atty/ui:label (if (equal name (pane-kind pane)) ""
                                                (format nil " ~A" (pane-kind pane))) :face :quiet)))
         (review (lambda () (open-review *client* (cons (session-name session) id)))))
    (list
     (band (squeezed (bar-button (lambda () (setf (watcher-focus *client*) pane)) title :expand 1))
           (bar-button (lambda () (session-zoom-pane (session-server session) *client* (session-name session) id))
                       (atty/ui:label (if zoomed " Restore " " Zoom ") :face :key-hint))
           :ground (if focusp :bg-active :bg-dim))
     (pane-area pane :scrollbarp (view-scrollbars-p view) :focusp focusp :back back :look look)
     (cond ((or (plusp back) (look-find look))
            (band (squeezed (if (look-find look) (search-marker (look-find look)) (pane-position pane back)))
                  (live-chip pane back)))
           ((eq state :blocked)
            (band (squeezed (bar-button review
                                        (atty/ui:label (format nil " ? ~A" (or (first (getf asks :detail))
                                                                                (getf asks :subject)
                                                                                "Waiting for input"))
                                                       :face :state-blocked-strong)))
                  (bar-button review (atty/ui:label " Review → " :face :chip-blocked))))
           (t
            (band (squeezed (or (last-input-marker pane (now-ms))
                                (atty/ui:label (format nil " ~A" (or (agent:agent-doing agent nil) ""))
                                               :face :quiet)))
                  (when state
                    (atty/ui:label (format nil " ~A ~(~A~) ~A " (state-glyph state) state
                                           (format-duration (agent:agent-for agent (now-ms))))
                                   :face (state-face state)))))))))

(defun desk-layout (session view tree focus &optional (weight 1))
  (make-instance
   'desk-tile :expand weight
   :parts
   (if (split-p tree)
       (let* ((across (eq :across (split-way tree)))
              (sizes (cdr (assoc tree (view-shares view))))
              (tiles (loop :for part :in (split-parts tree)
                           :for i :from 0
                           :collect (desk-layout session view part focus (or (nth i sizes) 1)))))
         (list (apply (if across #'atty/ui:row #'atty/ui:column)
                      :align :stretch :spacing 0
                      (loop :for (tile more) :on tiles :for i :from 0
                            :collect tile
                            :when more :collect (make-instance 'divider :upright across :face :card
                                                              :background-color (bar-face :bg-dim)
                                                              :tiles tiles :split tree :index i)))))
       (desk-pane session view tree (eq focus tree)))))

(defun desk-tab (session here)
  (bar-button (lambda () (go-to *client* (session-name session)))
              (atty/ui:label (format nil " ~A~A " (if (eq session here) "◆ " "")
                                     (truncate-string (session-name session) 18))
                             :face (if (eq session here) :key :default))))

(defun desk-bar (session view)
  (let* ((server (session-server session))
         (cols (view-cols view))
         (all (if server (server-sessions server) (list session)))
         (waiting (if server (blocked-count server) 0))
         (windows (session-windows session))
         (start (max 0 (- (or (position session all) 0) (max 0 (floor (- cols 58) 22))))))
    (band
     (list (bar-button "show menu" (atty/ui:label (if (< cols 60) " λ " " λ atty ") :face :mode-board))
           (atty/ui:label (if (and server (>= cols 90))
                              (format nil " ~A │" (truncate-string (file-namestring (server-path server)) 15))
                              "") :face :quiet)
           (squeezed
            (apply #'atty/ui:row :spacing 0
                   (append (unless (rail-shown-p view)
                             (mapcar (lambda (s) (desk-tab s session)) (nthcdr start all)))
                           (list (bar-button "new session" (atty/ui:label " + " :face :quiet)))))))
     (list (when (rest windows)
             (bar-button "switch window"
                         (atty/ui:label (format nil " Window ~D/~D "
                                                (window-number session (view-shown-window session view))
                                                (length windows)) :face :key-hint)))
           (bar-button "show queue"
                       (atty/ui:label (format nil " ? ~D~A " waiting (if (< cols 60) "" " waiting"))
                                      :face (if (plusp waiting) :chip-blocked :quiet))))
     :ground :ground)))

(defun desk-footer (session view focus)
  (let ((cols (view-cols view)))
    (band
     (squeezed
      (apply #'atty/ui:row :spacing 0
             (remove nil
                     (list (hint (or (command-key 'pane-navigator) "") "Panes" :runs "pane navigator")
                           (when (and (rest (window-panes (view-shown-window session view)))
                                      (not (view-zoomed-in session view)))
                             (bar-button #'desk-swap (atty/ui:label " ⇄ Swap " :face :key-hint)))
                           (when (and (view-shares view) (not (view-zoomed-in session view)))
                             (bar-button #'desk-balance (atty/ui:label " Balance " :face :key-hint)))
                           (hint ":" (if (< cols 48) "Cmd" "Commands") :runs "commands")
                           (hint "?" "Keys" :runs "describe bindings")
                           (hint "/" "Find" :runs "find in pane")
                           (hint "@" "Windows" :runs "switch window")))))
     (when (and focus (>= cols 100))
       (atty/ui:label (format nil " ~A │ ~A " (truncate-string (pane-address-of session focus) 24)
                              (format-current-time)) :face :quiet))
     :ground :ground)))

(defun desk-tree (session view layout focus zoomed)
  (let* ((rail (rail-shown-p view))
         (body (desk-layout session view (or zoomed layout) focus))
         (foot (desk-footer session view focus)))
    (when (view-shares view)
      (let ((live (loop :for w :in (session-windows session) :append (splits-under (window-layout w)))))
        (setf (view-shares view) (remove-if-not (lambda (it) (member (car it) live)) (view-shares view)))))
    (atty/ui:column
     :align :stretch
     (session-bar session view)
     (if rail
         (atty/ui:row :align :stretch :spacing 0 :expand 1 (session-rail session view) body)
         body)
     (atty/ui:row :align :stretch :spacing 0 :background-color (bar-face :ground)
                  (atty/ui:label (make-string (if rail +rail-width+ +mode-chip-width+) :initial-element #\Space))
                  (atty/ui:column :align :stretch :expand 1 foot)))))
