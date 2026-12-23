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
  (declare (ignore w m aw ah))
  (values 1 1))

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
        (let ((head (if (> height 1) 1 0)) (foot (if (and (third parts) (> height 2)) 1 0)))
          (atty/ui:lay (first parts) m x y width head)
          (atty/ui:lay (second parts) m x (+ y head) width (- height head foot))
          (when (third parts) (atty/ui:lay (third parts) m x (+ y height (- foot)) width foot)))
        (atty/ui:lay (first parts) m x y width height))))

(defmethod atty/ui:paint ((tile desk-tile) (m atty/cells:cells))
  (dolist (part (atty/ui:parts tile))
    (when (and (plusp (atty/ui:width part)) (plusp (atty/ui:height part)))
      (atty/ui:paint part m))))

(defmethod atty/ui:under ((tile desk-tile) line col)
  (when (and (<= (atty/ui:top tile) line) (< line (atty/ui:bottom tile))
             (<= (atty/ui:left tile) col) (< col (atty/ui:right tile)))
    (call-next-method)))

(defun desk-control (label &optional (face :desk-action))
  (atty/ui:label label :face face))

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
                             (atty/ui:label (if focusp " ▎ " "   ") :face :here)
                             (atty/ui:label (format nil "~A " name)
                                            :face (if focusp :strong :default))
                             (atty/ui:label (if (equal name (pane-kind pane)) ""
                                                (format nil " ~A" (pane-kind pane))) :face :quiet)))
         (review (lambda () (open-review *client* (cons (session-name session) id)))))
    (list
     (band (squeezed (bar-button (lambda () (setf (watcher-focus *client*) pane)) title :expand 1))
           (bar-button (lambda () (session-zoom-pane (session-server session) *client* (session-name session) id))
                       (desk-control (if zoomed " Restore " " Zoom ")))
           :ground (if focusp :bg-alt :bg-well))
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
       (if (view-desktop-p view)
           ;; A single spacing row separates the native headers from the
           ;; preceding split. The desktop owns all other window furniture.
           (list (atty/ui:label "")
                 (pane-area tree :desktop t :scrollbarp nil :focusp (eq focus tree)
                                 :back (view-back view tree) :look (view-look view tree)))
           (desk-pane session view tree (eq focus tree))))))

(defun desk-window-title (window)
  (let ((first (first (window-panes window))))
    (or (window-name window) (and first (pane-name first))
        (and first (program-display-name (pane-command first))) "shell")))

(defun desk-session-item (s here width)
  ;; The name always opens the workspace. A question has a distinct target.
  (let* ((active (eq s here))
         (name (session-name s))
         (state (session-state s)))
    (make-instance 'rail-row :session name
      :runs (lambda () (unless active (go-to *client* name)))
      :parts (list
              (atty/ui:row :spacing 0
                (slot (format nil " ~A ~A" (if active "●" "›") name) (- width 3)
                      :face (if active :ws-active :strong))
                (slot (if state (state-glyph state) "") 3 :face (state-face state)
                      :background (and active (bar-face :accent))))))))

(defun desk-window-item (session window shown width)
  (let ((active (same-window-p window shown)))
    (bar-button
     (lambda ()
       (let ((live (window-now session window)))
         (when (and live (eq session (watcher-session *client*)))
           (setf (watcher-window *client*) live))))
     (slot (format nil " ~A ~A" (if active "›" " ") (desk-window-title window))
           width :face (if active :ws-active :default)))))

(defun desk-agent-line (s pane width detail)
  (let* ((name (session-name s)) (id (pane-id pane))
         (state (agent:agent-state (pane-agent pane)))
         (waiting (eq state :blocked)))
    (bar-button
     (if waiting
         (lambda () (open-review *client* (cons name id)))
         (lambda () (focus-pane (session-server s) *client* name id)))
     (if detail
         (slot (format nil "   ~A · ~A" name (if waiting "review" (if state (string-downcase state) "unknown")))
               width :face :quiet)
         (slot (format nil " ~A ~A" (state-glyph state) (pane-display-name pane)) width
               :face (if waiting :state-blocked-strong (state-face state)))))))

(defun desk-sidebar-content (session view width height)
  "Page through one sequence of rows. Only build controls inside the viewport."
  (let* ((server (session-server session))
         (all (if server (server-sessions server) (list session)))
         (windows (session-windows session))
         (shown (view-shown-window session view))
         (agents (loop for s in all append
                       (loop for p in (session-panes s) when (pane-known-p p)
                             collect (cons s p))))
         (ranked (stable-sort agents #'< :key
                   (lambda (pair)
                     (or (position (agent:agent-state (pane-agent (cdr pair))) +state-severity+) 4))))
         (ns (length all)) (nw (length windows)) (na (length ranked))
         (room (- height 2))
         (total (+ 2 ns nw (if ranked (1+ (* 2 na)) 0)))
         (limit (max 0 (- total room)))
         (cols (if (plusp limit) (1- width) width))
         (offset (view-sidebar-offset view))
         (target (cond ((eq offset :window) (+ ns 2 (or (position shown windows) 0)))
                       ((null offset) (1+ (or (position session all) 0)))))
         (start (min limit (if target (max 0 (- target (floor room 2))) offset)))
         (stop (+ start room))
         (rows nil))
    (setf (view-sidebar-offset view) start)
    (labels ((heading (index text count command)
               (when (<= start index (1- stop))
                 (push (bar-button command (slot (format nil " ~A  ~D" text count) cols
                                                 :face :strong :background (bar-face :bg-dim)))
                       rows)))
             (items (first list render)
               (when (< first stop)
                 (loop for item in (nthcdr (max 0 (- start first)) list)
                       repeat (- stop (max start first))
                       do (push (funcall render item) rows)))))
      (heading 0 "SESSIONS" ns "switch session")
      (items 1 all (lambda (s) (desk-session-item s session cols)))
      (heading (1+ ns) "WINDOWS" nw "switch window")
      (items (+ 2 ns) windows (lambda (w) (desk-window-item session w shown cols)))
      (when ranked
        (heading (+ 2 ns nw) "AGENTS" na "pane navigator")
        ;; Either line of a two-line agent can be at the viewport edge.
        (let* ((first (+ 3 ns nw)) (skip (max 0 (floor (- start first) 2))))
          (loop for (s . p) in (nthcdr skip ranked) for line from (+ first (* 2 skip)) by 2
                while (< line stop)
                when (>= line start) do (push (desk-agent-line s p cols nil) rows)
                when (< (1+ line) stop) do (push (desk-agent-line s p cols t) rows)))))
    (atty/ui:column :align :stretch :background-color (bar-face :ground)
      (atty/ui:row :align :stretch :spacing 0 :expand 1
        (apply #'atty/ui:column :align :stretch :min-width cols (nreverse rows))
        (when (plusp limit) (rail start room total :runs :sidebar :thumb-face :here)))
      (bar-button "new session" (slot " + New session" width :face :desk-action))
      (bar-button "switchboard" (slot "   All windows" width :face :desk-action)))))

;; A sidebar never contributes its contents' natural size to the PTY layout.
;; Wait for the actual allocation, including any user-supplied menu bar.
(defclass desk-sidebar (atty/ui:widget)
  ((session :initarg :session :reader sidebar-session)
   (view :initarg :view :reader sidebar-view)))

(defmethod atty/ui:measure ((w desk-sidebar) m aw ah)
  (declare (ignore w m aw ah))
  (values (rail-columns) 0))

(defmethod atty/ui:lay ((w desk-sidebar) m x y width height)
  (call-next-method)
  (setf (atty/ui:parts w) nil)
  (when (>= height 6)
    (let ((body (desk-sidebar-content (sidebar-session w) (sidebar-view w) width height)))
      (setf (atty/ui:parts w) (list body))
      (atty/ui:restyle body)
      (atty/ui:lay body m x y width height))))

;; These are entry points into the ordinary command map. The dropdown
;; resolves the current key chords when it draws, including user bindings.
(defparameter +desk-menus+
  '(("Menu" ("Search commands" commands) ("All windows" switchboard)
            ("Preview panes" pane-navigator) ("Review queue" show-queue)
            ("Toggle sidebar" toggle-rail) ("User guide" browse-help) ("Keyboard shortcuts" describe-bindings)
            ("Detach session" detach))
    ("Session" ("New session" new-session) ("Switch session" switch-session)
               ("Rename session" rename-session) ("Attached clients" clients)
               ("Detach session" detach))
    ("Window" ("New window" new-window) ("All windows" switchboard)
              ("Switch window" switch-window) ("Rename window" rename-window)
              ("Next window" next-window) ("Previous window" previous-window))
    ("Pane" ("Split right" split-right) ("Split below" split-below)
            ("Preview panes" pane-navigator) ("Zoom or restore" zoom-pane)
            ("Rename pane" rename-pane) ("Find in history" find-in-pane))
    ("Agents" ("Review queue" show-queue) ("Go to oldest waiting" goto-blocked-pane)
              ("Inspect pane" explain-pane))
    ("Servers" ("All servers" browse-servers) ("Waiting across servers" server-attention))
    ("Help" ("User guide" browse-help) ("Keyboard shortcuts" describe-bindings) ("Search commands" commands)
            ("Prefix guide" show-menu))))

(defclass desk-menu-tab (bar-button)
  ((index :initarg :index :reader desk-tab-index)))

(defun desk-tabs (cols)
  (cond ((< cols 30) '(" Menu "))
        ((< cols 88) '(" λ Menu ▾ "))
        (t (cons " λ Menu ▾ " (loop for (name) in (rest +desk-menus+)
                                     collect (format nil " ~A " name))))))

(defun desk-toggle-text (view)
  (when (desk-sidebar-fits-p view)
    (if (rail-shown-p view) " ◂ Sidebar " " ▸ Sidebar ")))

(defun desk-tab (text index)
  (make-instance 'desk-menu-tab :index index
                 :runs (lambda () (open-dropdown index))
                 :parts (list (desk-control text (if (zerop index) :mode-prompt :desk-tab)))))

(defun desk-bar (session view)
  (let* ((server (session-server session))
         (cols (view-cols view))
         (tabs (desk-tabs cols))
         (toggle (desk-toggle-text view))
         (waiting (if server (blocked-count server) 0))
         (host (if server (file-namestring (server-path server)) (server-name)))
         (window (view-shown-window session view))
         (review (cond ((zerop waiting) " Review ")
                       ((< cols 40) (format nil " ▲ ~D " waiting))
                       (t (format nil " ▲ ~D waiting " waiting))))
         (space (- cols (length toggle) (reduce #'+ tabs :key #'length) (length review)))
         (room (max 2 (min 22 (floor (- space 10) (if (>= space 34) 3 2))))))
    (band
     (loop for text in tabs for index from 0 collect (desk-tab text index)
           when (and toggle (zerop index))
             collect (bar-button "toggle rail" (desk-control toggle)))
     (list (when (>= space 34)
             (atty/ui:label (format nil " ~A " (fit-columns host room)) :face :quiet))
           (when (>= space 7)
             (bar-button "switch session"
                         (desk-control (format nil " ~A " (fit-columns (session-name session) room)) :desk-tab)))
           (when (and window (>= space 15))
             (bar-button "switch window"
                         (desk-control (format nil " ~A " (fit-columns (desk-window-title window) room)) :desk-tab)))
           (bar-button "show queue"
                       (desk-control review (if (plusp waiting) :chip-blocked :desk-action))))
     :ground :bg-active)))

(defun desk-view-p (mode)
  (member mode '(navigator-mode switchboard-mode review-mode reference-mode)))

(defun leave-desk-views (watcher)
  ;; Review may have been opened from a preview. A view tab replaces
  ;; both, whereas Escape returns one level.
  (loop while (desk-view-p (watcher-mode watcher))
        do (close-overlay (first (watcher-overlays watcher)) watcher)))

(defun desk-destination (command)
  (lambda ()
    (leave-desk-views *client*)
    (when command (run-command command *client*))))

(defun desk-footer (watcher)
  (let* ((mode (watcher-mode watcher))
         (cols (watcher-cols watcher))
         (home (eq mode 'pane-mode))
         (split (and home (watcher-window watcher) (not (watcher-zoomed watcher))
                     (rest (window-panes (watcher-window watcher))))))
    (flet ((action (label command)
             (bar-button command (desk-control label))))
      (when (eq mode 'dropdown-mode)
        (return-from desk-footer
          (band (list (action " ‹ " "dropdown left")
                      (action " › " "dropdown right")
                      (when (>= cols 30) (action " ↑ " "dropdown previous"))
                      (when (>= cols 30) (action " ↓ " "dropdown next"))
                      (when (>= cols 25) (action " ↵ Run " "dropdown open")))
                (action " Esc Close " "dropdown close") :ground :ground)))
      (band
       (if home
           (list (action " Preview " "pane navigator")
                 (when (>= cols 48) (action " Find " "find in pane"))
                 (when (>= cols 62) (action " Split → " "split right"))
                 (when (>= cols 75) (action " Split ↓ " "split below"))
                 (when (and split (>= cols 90)) (action " Swap " #'desk-swap))
                 (when (and split (view-shares (watcher-view watcher)) (>= cols 102))
                   (action " Balance " #'desk-balance))
                 (when (and (>= cols 76) (not (rail-shown-p (watcher-view watcher))))
                   (action " All windows " "switchboard")))
           (list (action " ‹ Terminal " (desk-destination nil))
                 (when (>= cols 54)
                   (atty/ui:label (case mode (reference-mode " User guide ") (review-mode " Review ") (navigator-mode " Preview ")
                                          (otherwise " All windows ")) :face :strong))))
       (list (when (>= cols 42)
               (hint ":" "Commands" :runs (desk-destination "commands")))
             (when (>= cols 25) (hint "?" "Keys" :runs "describe mode")))
       :ground :ground))))

(defun draw-desk-navigation (watcher screen)
  ;; The session can be reused across several changes of mode. Hit-test
  ;; the very same row we drew, and retire it when a text field takes over.
  (let ((rows (tty:screen-height screen)))
    (setf (watcher-navigation watcher) nil)
    (when (and +desk+ (watcher-session watcher) (> rows 2)
               (not (menu-due-p watcher))
               (or (desk-view-p (watcher-mode watcher))
                   (member (watcher-mode watcher) '(pane-mode dropdown-mode))))
      (let ((tree (desk-footer watcher)))
        (atty/cells:draw tree (tty:screen-grid screen) (tty:screen-width screen) rows :top (1- rows))
        (setf (watcher-navigation watcher) tree)))))

(defun desk-tree (session view layout focus zoomed)
  (let* ((rail (rail-shown-p view))
         (body (desk-layout session view (or zoomed layout) focus)))
    (when (view-shares view)
      (let ((live (loop :for w :in (session-windows session) :append (splits-under (window-layout w)))))
        (setf (view-shares view) (remove-if-not (lambda (it) (member (car it) live)) (view-shares view)))))
    (atty/ui:column
     :align :stretch
     (session-bar session view)
     (if rail
         (atty/ui:row :align :stretch :spacing 0 :expand 1 (make-instance 'desk-sidebar :session session :view view) body)
         body)
     (atty/ui:label " " :background-color (bar-face :ground)))))
