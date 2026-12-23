(in-package #:atty/desktop)

(defun section-row (key y count width)
  (let* ((sessions (eq key :sessions)) (title (if sessions "Sessions" "Agents"))
         (closed (member key (desk-folded *desk*))))
    (button :section title (list :fold key) 7 y (- width (if sessions 38 8))
            :key key :height 30 :caption "" :base +rail+)
    (icon (if closed :right :down) 13 (+ y 7) +muted+)
    (label title 36 (+ y 5) 92 +ink+ 14 "Sans Bold")
    (let ((x (- width (if sessions 68 34))))
      (label count x (+ y 6) 31 +muted+ 12 +mono+))
    (when sessions
      (button :new-session "New session" '(:run "new session" nil) (- width 30) (+ y 1) 28
              :height 27 :caption "" :glyph :add :base +rail+))))

(defun session-row (session y active width)
  (let* ((name (getf session :name)) (count (getf session :windows))
         (open (and active (not (desk-hide-panes *desk*)))))
    (button :session name (if active '(:toggle-panes) (list :go name))
            7 y (- width 8) :key name :height 32 :radius 4 :caption "" :active active :selected +bar+ :base +rail+)
    (icon (if open :down :right) 20 (+ y 8) +muted+)
    (icon :folder 44 (+ y 8) (if active +accent+ +muted+))
    (short-label name 69 (+ y 7) (- width 119) +ink+ 13 (if active "Sans Bold" "Sans"))
    (if active
        (button :rename "Rename session" '(:run "rename session" nil) (- width 31) (+ y 2)
                28 :key "session" :caption "" :glyph :edit :color +muted+ :base +rail+)
        (label count (- width 23) (+ y 8) 22 +muted+ 12 +mono+))
    (when (eq (getf session :state) :blocked)
      (circle (- width 40) (+ y 16) 3.5 +amber+))))

(defun pane-row (pane y width)
  ;; The tree navigates the current window. Agent state and review stay
  ;; in the roster even when this window, tab or tree changes.
  (let ((name (getf pane :name)) (focus (getf pane :focus)))
    (box 28 y 1 31 +edge+)
    (button :pane name (list :desktop-focus (getf pane :id)) 36 y (- width 37)
            :key (getf pane :id) :height 30 :active focus :caption "" :base +rail+)
    (icon :terminal 46 (+ y 7) (if focus +accent+ +muted+))
    (short-label name 70 (+ y 6) (- width (if focus 106 82)) (if focus +ink+ +muted+))
    (when focus
      (button :rename "Rename pane" '(:run "rename pane" nil) (- width 31) (1+ y) 28
              :caption "" :glyph :edit :color +accent+ :base +selected+))))

(defun agent-row (agent y width)
  (let* ((name (getf agent :name)) (session (getf agent :session))
         (id (getf agent :id)) (key (format nil "~A/~A" session id))
         (state (getf agent :state)) (color (state-color state))
         (blocked (eq state :blocked))
         (status (state-name state))
         (action-x (- width (if blocked 71 (+ 12 (p:extent *surface* status 12)))))
         (current (and (equal session (model :session))
                       (getf (find id (model :panes) :key (lambda (pane) (getf pane :id))) :focus))))
    (button :agent name (list :desktop-agent session id :visit)
            7 y (- (if blocked action-x width) 8) :key key :height 49 :caption ""
            :active current :base +rail+)
    (when current (box 7 (+ y 6) 3 37 +accent+ 2))
    (circle 23 (+ y 15) 4 color)
    (short-label name 36 (+ y 5) (- action-x 41) +ink+ 13 "Sans Bold")
    (short-label (or (getf agent :subject)
                     (format nil "~A  ·  ~A" (program-name (getf agent :kind)) session))
                 36 (+ y 25) (- (if blocked action-x width) 42) +muted+ 12)
    (if blocked
        (button :agent-review name (list :desktop-agent session id :review)
                action-x (+ y 10) 68 :key key :caption "Review" :face "Sans Bold"
                :color +amber+ :base #x493422 :size 12)
        (label status action-x (+ y 6) (- width action-x) color 12))))

(defun sidebar-offset (key)
  (if (eq key :agents) (desk-agent-scroll *desk*) (desk-scroll *desk*)))

(defun (setf sidebar-offset) (value key)
  (if (eq key :agents)
      (setf (desk-agent-scroll *desk*) value)
      (setf (desk-scroll *desk*) value)))

(defun sidebar-list (key rows start bottom step)
  "Both headings stay outside their viewports. Only whole rows are hit targets."
  (let* ((height (- bottom start)) (count (length rows)) (side (side)))
    (multiple-value-bind (offset n maximum)
        (a:visible-range count height step (sidebar-offset key))
      (setf (sidebar-offset key) offset)
      (let ((width (- side (if (plusp maximum) 16 8))))
    (loop for (role . item) in (nthcdr offset rows) repeat n
          for y from start by step
          do (ecase role
               (:session (session-row item y (equal (getf item :name) (model :session)) width))
               (:pane (pane-row item y width))
               (:agent (agent-row item y width))))
    (when (and (plusp maximum) (plusp n))
      (let* ((thumb (max 18 (floor (* height n) count)))
             (travel (- height thumb)))
        (put (a:control :id (control-id :scrollbar key) :style :scrollbar
                         :role :scrollbar :pointer (when *inert* :none) :title (if (eq key :agents) "Agents" "Sessions")
                         :w 10 :h height :drag :drag :arg (list :scroll key start travel maximum thumb)
                         :painter (constantly nil)) (- side 14) start)
        (box (- side 11) start 3 height +edge+ 2)
        (box (- side 12) (+ start (round (* offset travel) maximum)) 5 thumb +muted+ 2)))))))

(defun session-rows ()
  (loop for session in (model :sessions)
        collect (cons :session session)
        when (and (not (desk-hide-panes *desk*))
                  (equal (getf session :name) (model :session)))
          append (loop for pane in (model :panes) collect (cons :pane pane))))

(defun sidebar ()
  (let* ((side (side)) (start (+ +top+ 52)) (bottom (- *height* +foot+ 6))
         (agents (model :agents)) (folded (desk-folded *desk*))
         (space (- bottom start 72))
         (capacity (if (member :sessions folded) space (max 51 (min (- space 33) (or (desk-agent-height *desk*) (floor space 2))))))
         (agent-height (cond ((member :agents folded) 0)
                             ((null agents) 27)
                             (t (* 51 (min (length agents) (floor capacity 51))))))
         (divider (+ start 34 agent-height)))
    (box 0 +top+ side (- *height* +top+ +foot+) +rail+)
    (box (1- side) +top+ 1 (- *height* +top+ +foot+) +edge+)
    (button :board "Switchboard" (action :board) 10 (+ +top+ 9) (- side 21) :height 34
            :glyph :board :base +bar+ :color +accent+ :left t :face "Sans Bold")
    (icon :right (- side 38) (+ +top+ 18) +muted+)
    (section-row :agents start (length agents) (- side 8))
    (when (plusp agent-height)
      (if agents
          (sidebar-list :agents (loop for a in agents collect (cons :agent a))
                        (+ start 32) (- divider 2) 51)
          (label "No agents detected" 36 (+ start 34) (- side 44) +muted+ 12)))
    (setf (desk-agent-bottom *desk*) divider)
    (when (and agents (not folded))
      (handle-grip "section-height" :section-height "Resize agent list" '(:section-height)
                   10 (- divider 3) (- side 20) 7 nil))
    (section-row :sessions (+ divider 6) (length (model :sessions)) (- side 8))
    (unless (member :sessions folded)
      (sidebar-list :sessions (session-rows) (+ divider 38) bottom 33))
    (handle-grip "sidebar-width" :resize "Drag to resize sidebar" '(:resize)
                 (- side 4) +top+ 7 (- *height* +top+ +foot+) t)))
