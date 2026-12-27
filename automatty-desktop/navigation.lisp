(in-package #:automatty-desktop)

(defclass section (ui:component) ())
(defclass navigation (section) ())
(defclass stage (section) ())
(defclass welcome (section) ())

(defmethod ui:handle-action ((self section) verb event)
  (when (core:parent self) (ui:handle-action (core:parent self) verb event)))

(defmethod ui:handle-action :around ((self navigation) verb event)
  ;; The rail stays mounted under floating tools. Keyboard traversal must
  ;; never launch a program or change the session behind the tool.
  (unless (and (core:parent self) (panel (core:parent self)))
    (call-next-method)))

(defmethod ui:view ((self welcome))
  (ui:column
   (list (ui:column
          (list (ui:row
                 (list (icon :terminal :accent)
                       (ui:label "Automatty" :class "title" :width :grow)
                       (ui:label (atty/protocol:server-name) :class "hint"))
                 :align :center :height 32 :gap 8)
                (ui:label "Resume a session or name a new one" :height 22)
                (ui:text-field (if (core:parent self) (session (core:parent self)) "work") :id "session-name" :on-commit :attach :width :grow)
                (let ((message (and (core:parent self) (failure (core:parent self)))))
                  (when message (ui:label message :class "attention" :width :grow)))
                (ui:button "Open session" :id "attach" :on-activate :attach :class "primary" :width :grow :height 40)
                (ui:label "Your session keeps running when you close this window." :height 32 :class "hint" :width :grow))
          :class "card" :width (min 420 (max 1 (- (ui:size self) 24))) :height 268 :gap 8))
   :height :grow :class "desk" :stylesheet (client-styles self) :align :center :justify :center))

(defun data (self key) (when (core:parent self) (field (core:parent self) key)))

(defun visible-rail-width (self)
  (let* ((width (ui:size self))
         (preferred (min (rail-width self) 460 (floor width 2))))
    (cond ((<= width 450) 0)
          ((eq (rail self) :open) preferred)
          ((eq (rail self) :auto)
           (lisp-graphics/ui/runtime:rail-width
            width preferred 198 (+ 24 (* 88 (round (* (font-size self) .602))))))
          (t 0))))

(defun show-rail-p (self) (plusp (visible-rail-width self)))

(defmethod core:render :before ((self main) host)
  ;; A narrower window can fold the rail. Only an explicit click reopens it.
  (when (and (model self) (null (panel self)) (null (page self)) (plusp (ui:size self)))
    (when (and (eq (rail self) :auto) (not (show-rail-p self)))
      (setf (rail self) :closed))
    (when (and (show-rail-p self) (not (equal "workspace/divider" (ui:pressed self))))
      (setf (ui:control-state host "workspace") (visible-rail-width self)))))

(defmethod ui:handle-action ((self main) (verb (eql :toggle-rail)) event)
  (declare (ignore event))
  (setf (rail self) (cond ((show-rail-p self) :closed)
                          ((>= (ui:size self) (+ 222 (* 88 (round (* (font-size self) .602))))) :auto)
                          (t :open))
        (refocus self) t))

(defmethod ui:handle-action ((self main) (verb (eql :resize-rail)) event)
  (setf (rail self) :open
        (rail-width self) (min 460 (floor (ui:size self) 2) (round (ui:event-value event)))
        (ui:control-state (ui:host self) "workspace") (rail-width self)
        (refocus self) t))

(defun agent-name (kind)
  (cond ((string-equal kind "claude-code") "Claude Code")
        ((string-equal kind "codex") "Codex")
        (kind (string-capitalize (string kind)))
        (t "Agent")))

(defun state-label (state)
  (case state (:blocked "Waiting") ((nil) "Shell") (t (string-capitalize (string state)))))

(defun short-title (name)
  (subseq name 0 (search " --" name)))

(defmethod ui:handle-action ((self main) (verb (eql :fold)) event)
  (let ((key (ui:event-value event)))
    (setf (folded self) (if (member key (folded self))
                            (remove key (folded self)) (cons key (folded self)))
          (refocus self) t)))

(defun collapsed (self key)
  (and (core:parent self) (member key (folded (core:parent self)))))

(defun group-heading (self key title)
  (ui:button
   (ui:row (list (icon (if (collapsed self key) :right :down))
                 (ui:label title :class "section" :width :grow)
                 (ui:label (princ-to-string (length (data self key))) :class "hint"))
           :align :center :gap 7 :height :grow)
   :id (format nil "fold/~(~A~)" key) :accessible-name title :class "nav group"
   :on-activate :fold :value key :height 30 :width :grow))

(defun agent-row (self agent)
  (let* ((name (short-title (getf agent :name))) (session (getf agent :session))
         (id (getf agent :id)) (state (getf agent :state))
         (asking (eq state :blocked))
         (active (and (equal session (data self :session))
                      (getf (find id (data self :panes) :key (lambda (p) (getf p :id))) :focus))))
    (ui:row
     (list
      (ui:button
       (ui:row
        (list (icon :dot (case state (:blocked :warn) ((:idle :working) :live) (t :subtle)))
              (ui:column
               (list (ui:row
                      (list (ui:label name :width :grow :class "subhead")
                            (unless asking (ui:label (state-label state) :class "hint")))
                      :height 22 :gap 6)
                     (ui:label (or (getf agent :subject)
                                   (format nil "~A  ·  ~A" (agent-name (getf agent :kind)) session))
                               :height 20 :class "hint" :width :grow))
               :height :grow :width :grow :justify :center))
        :height :grow :align :center :gap 6)
       :accessible-name (format nil "~A in ~A" name session) :class (if active "nav agent current" "nav agent")
       :id (format nil "agent/~A/~A" session id) :height 49 :width :grow
       :on-activate :send :value (list :desktop-agent session id :visit))
      (when asking
        (ui:button "Review" :class "action urgent" :id (format nil "ask/~A/~A" session id)
                   :on-activate :send :value (list :desktop-agent session id :review) :width 66)))
     :height 51 :align :center)))

(defun agents (self)
  (unless (collapsed self :agents)
    (let ((rows (coerce (data self :agents) 'vector)))
      (if (plusp (length rows))
          (ui:list-view "agents" (length rows) 51 (lambda (i) (agent-row self (aref rows i)))
                        :height :grow)
          (ui:button "+ Launch agent" :id "launch" :on-activate :launch :width :grow :class "nav accent" :height 26)))))

(defun session-row (self entry)
  (let* ((name (getf entry :name)) (here (equal name (data self :session))))
    (ui:row
     (list
      (ui:button
       (ui:row
        (list (icon (if (and here (not (collapsed self :panes))) :down :right))
              (icon :folder (if here :accent :subtle))
              (ui:label name :width :grow :class (if here "subhead" "hint"))
              (when (some (lambda (agent) (and (equal name (getf agent :session))
                                               (eq :blocked (getf agent :state))))
                          (data self :agents))
                (icon :dot :warn)))
        :align :center :height :grow :gap 7)
       :accessible-name name :id (format nil "session/~A" name)
       :class "nav" :height 31 :width :grow
       :on-activate (if here :fold :send) :value (if here :panes (list :go name)))
      (when here (icon-button "rename-session" :edit "Rename session" :send
                              :value '(:run "rename session" nil))))
     :height 32 :class (when here "session") :align :center)))

(defun pane-row (pane)
  (let ((id (getf pane :id)) (name (short-title (getf pane :name))) (focused (getf pane :focus)))
    (ui:row
     (list
      (ui:box nil :width 21)
      (ui:row
       (list
        (ui:row
         (list
          (ui:button (ui:row (list (icon :terminal (if focused :accent :subtle))
                                   (ui:label name :width :grow :class (unless focused "muted")))
                             :align :center :gap 8 :height :grow)
                     :accessible-name name :id (format nil "pane/~A" id) :height 30 :width :grow
                     :class "nav" :on-activate :send :value (list :desktop-focus id))
          (when focused
            (icon-button "rename-pane" :edit "Rename pane" :send :tone :accent
                         :value '(:run "rename pane" nil))))
         :height 30 :width :grow :class (when focused "branch") :align :center))
       :height 33 :width :grow :class "tree" :align :center))
     :height 33 :width :grow :align :center)))

(defun sessions (self)
  (unless (collapsed self :sessions)
    (let ((rows (coerce
                 (loop for entry in (data self :sessions)
                       collect entry
                       when (and (equal (getf entry :name) (data self :session))
                                 (not (collapsed self :panes)))
                         append (copy-list (data self :panes))) 'vector)))
      (ui:list-view "sessions" (length rows) 33
        (lambda (i) (let ((entry (aref rows i)))
                      (if (getf entry :windows) (session-row self entry) (pane-row entry))))))))

(defun agents-group (self)
  (ui:column
   (list
    (group-heading self :agents "Agents")
    (agents self))
   :gap 1 :width :grow :height (cond ((collapsed self :agents) 30)
                                    ((null (data self :agents)) 61)
                                    (t :grow))))

(defun sessions-group (self)
  (ui:column
   (list
    (ui:row (list (group-heading self :sessions "Sessions")
                  (icon-button "new-session" :add "New session" :send
                               :value '(:run "new session" nil)))
            :height 30 :align :center)
    (sessions self))
   :gap 4 :width :grow :height (cond ((collapsed self :sessions) 30)
                                    (t :grow))))

(defmethod ui:view ((self navigation))
  (ui:column
   (list
    (ui:button (ui:row (list (icon :board :accent)
                             (ui:label "Switchboard" :class "subhead accent" :width :grow)
                             (icon :right))
                       :height :grow :align :center :gap 8)
               :accessible-name "Switchboard" :id "board" :on-activate :send
               :height 34 :class "action board" :width :grow :value '(:desktop-action :board))
    (let ((count (length (data self :agents))))
      (if (and (plusp count) (not (collapsed self :agents)))
          (ui:split :id "groups" :direction :column :minimum 86
                    :start (min (+ 35 (* count 51)) (max 86 (floor (- (nth-value 1 (ui:size self)) 190) 2)))
                    :sides (list (agents-group self)
                                 ;; Keep the same divider and reserve the vacated
                                 ;; space below the header when the list folds.
                                 (ui:column (list (sessions-group self)
                                                  (when (collapsed self :sessions)
                                                    (ui:label "" :height :grow)))
                                            :width :grow :height :grow))
                    :height :grow :width :grow)
          (ui:column (list (agents-group self) (sessions-group self)
                           (when (and (collapsed self :sessions)
                                      (or (zerop count) (collapsed self :agents)))
                             (ui:label "" :height :grow)))
                     :height :grow :gap 5))))
   :class "desk rail" :stylesheet (client-styles self) :gap 8 :height :grow :width :grow))

(defun history-tools (self)
  (let ((panel (data self :panel)))
    (ui:row
     (list (ui:label (if (plusp (getf panel :total 0))
                         (format nil "~A    ~D of ~D" (getf panel :query)
                                 (1+ (getf panel :selected)) (getf panel :total))
                         "Scrollback")
                     :width :grow)
           (ui:menu "history-options" "Selection"
                    (list (list "Mark top line" :send (tool panel :mark))
                          (list "Copy lines" :send (tool panel :copy)))
                    :class "action" :width 106)
           (ui:button "Older" :id "older" :class "action" :width 72
                      :on-activate :send :value (tool panel (if (plusp (getf panel :total 0)) :older :page-up) 1))
           (ui:button "Newer" :id "newer" :class "action" :width 72
                      :on-activate :send :value (tool panel (if (plusp (getf panel :total 0)) :newer :page-down) 1))
           (ui:button "Live output" :id "live" :class "primary" :width 116
                      :on-activate :send :value (tool panel :close)))
     :height 44 :class "shelf" :align :center :gap 6)))

(defmethod ui:handle-action ((self stage) (verb (eql :window)) event)
  (let ((parent (core:parent self)))
    (when parent
      (setf (refocus parent) t)
      (send parent (list :desktop-window (ui:event-value event))))))

(defun tab-id (session id) (format nil "window/~A/~A" session id))

(defmethod ui:handle-action ((self stage) (verb (eql :move-window)) event)
  (destructuring-bind (session target) (ui:event-subject event)
    (let ((source (find (ui:event-value event) (data self :windows) :test #'equal
                        :key (lambda (w) (tab-id session (getf w :id))))))
      (when (and source (equal session (data self :session)))
        (send (core:parent self) (list :desktop-move-window session (getf source :id) target))))))

(defun tab-width (window)
  (+ (if (getf window :selected) 52 0)
     (min 162 (max 94 (+ 48 (* 8 (length (short-title (getf window :name)))))))))

(defun window-tab (self window number)
  (let ((id (getf window :id)) (here (getf window :selected))
        (name (short-title (getf window :name))) (locked (not (null (data self :panel)))))
    (ui:row
     (list
      (ui:button
       (ui:row (list (ui:label (princ-to-string number) :class (if here "accent" "hint") :width 16)
                     (ui:label name :class (if here "subhead" "hint") :width :grow))
               :height :grow :align :center :gap 4 :padding 0)
       :id (tab-id (data self :session) id) :accessible-name name
       :class "tool tab-name" :height 32 :width :grow :on-activate :window :value id
       :disabled locked :on-drop (unless locked :move-window) :subject (list (data self :session) id))
      (when (and here (not locked)) (icon-button "rename-window" :edit "Rename window" :send
                              :value '(:run "rename window" nil)))
      (when (and here (not locked)) (icon-button "close-window" :close "Close window" :send
                              :value '(:run "close window" nil))))
     :class (if here "tab selected" "tab") :width (tab-width window) :height 36 :align :center)))

(defun find-width (self)
  (if (show-rail-p self) (max 232 (+ 5 (visible-rail-width self))) 238))

(defun stage-width (self)
  (let ((parent (core:parent self)))
    (- (ui:size self) (cond ((not parent) 0)
                            ((and (member (getf (panel parent) :kind) '(:find :history))
                                  (> (ui:size parent) 660)) (find-width parent))
                            (t (visible-rail-width parent))))))

(defun tab-range (self width)
  (let* ((windows (field self :windows))
         (selected (or (position-if (lambda (w) (getf w :selected)) windows) 0))
         (space (- width 44))
         (more (or (> (reduce #'+ windows :key #'tab-width) space)
                   (and (< width 420) (rest windows))))
         (available (- space (if more 92 0)))
         (start (cond ((not more) 0)
                      ((tab-start self) (min (1- (length windows)) (tab-start self)))
                      ((< width 420) selected)
                      (t (loop with room = available
                               for i from selected downto 0
                               while (>= (decf room (tab-width (nth i windows))) 0)
                               minimize i into left finally (return (or left selected))))))
         (count (loop with room = available for w in (nthcdr start windows)
                      while (>= (decf room (tab-width w)) 0) count t)))
    (values start (if (and more (< width 420)) (min count 1) count) more)))

(defun scroll-tabs (self x y delta)
  "Scroll the strip independently of the active PTY."
  (let ((add (ui:bounds self "new-window")) (grid (ui:bounds self "grid")))
    (when (and add grid (not (unavailable self))
               (<= (first grid) x (+ (first add) (third add)))
               (<= (second add) y (+ (second add) (fourth add))))
      (multiple-value-bind (start count more)
          (tab-range self (- (ui:size self) (visible-rail-width self)))
        (when (and more (plusp count))
          (let ((steps (lisp-graphics/ui/runtime:wheel-steps (ui:host self) :tabs delta)))
            (unless (zerop steps)
              (setf (tab-start self)
                    (max 0 (min (- (length (field self :windows)) count) (- start steps))))
              (ui:invalidate self)))
          t)))))

(defmethod ui:handle-action ((self stage) (verb (eql :page-tabs)) event)
  (let ((parent (core:parent self)))
    (multiple-value-bind (start count) (tab-range parent (stage-width self))
      (setf (tab-start parent) (max 0 (min (- (length (data self :windows)) count)
                                           (+ start (ui:event-value event))))
            (refocus parent) t))))

(defun tabs (self)
  (let ((windows (data self :windows)) (parent (core:parent self)))
    (when (and parent windows)
      (multiple-value-bind (start count more) (tab-range parent (stage-width self))
        (let ((span (loop for w in (nthcdr start windows) repeat count sum (tab-width w))))
          (ui:row
           (list
            (when (and more (plusp count))
              (ui:button "‹" :accessible-name "Earlier tabs" :id "earlier-tabs"
                         :width 26 :class "action" :on-activate :page-tabs :value -1
                         :disabled (or (zerop start) (not (null (data self :panel))))))
            (when (plusp count)
              (ui:row (loop for window in (nthcdr start windows) repeat count for i from (1+ start)
                            collect (window-tab self window i))
                      :width span :height 36))
            (when (and more (plusp count))
              (ui:button "›" :accessible-name "Later tabs" :id "later-tabs"
                         :width 26 :class "action" :on-activate :page-tabs :value 1
                         :disabled (or (>= (+ start count) (length windows)) (not (null (data self :panel))))))
            (when more
              (ui:button (if (plusp count) "•••" "Windows") :id "window-list"
                         :accessible-name "All windows" :disabled (not (null (data self :panel)))
                         :width (if (plusp count) 40 91) :class "action"
                         :on-activate :send :value '(:run "switch window" nil))))
           :width (if (zerop count) 91 (+ span (if more 92 0)))
           :height 36 :align :center))))))

(defmethod ui:handle-action ((self main) (verb (eql :pane-command)) event)
  (destructuring-bind (id command) (ui:event-value event)
    (when (and (not (unavailable self)) (find id (field self :panes) :key (lambda (p) (getf p :id))))
      (setf (refocus self) t)
      (send self (list :desktop-focus id))
      (send self (list :run command nil)))))

(defun pane-action (id mark label verb value wide)
  (if wide
      (ui:button (caption mark label) :id id :accessible-name label :class "tool"
                 :on-activate verb :value value :width 112 :height 26)
      (icon-button id mark label verb :value value :height 26)))

(defun pane-head (self pane width)
  (let* ((id (getf pane :id)) (name (short-title (getf pane :name)))
         (here (getf pane :focus)) (zoom (data self :zoomed))
         (state (getf pane :state)) (locked (not (null (data self :panel))))
         (wide (and here (>= width 840)))
         (tools (and (not locked) (> width 180))))
    (ui:row
     (list
      (ui:button
       (ui:row
        (list (icon :terminal (if here :accent :subtle))
              (ui:label name :class (if here "subhead" "subhead muted")
                        :width (min (max 45 (+ 6 (* 8 (length name)))) (max 44 (floor width 3))))
              (when (and state (> width 490) (getf pane :kind))
                (ui:label (agent-name (getf pane :kind)) :class "hint"))
              (when (and here (not state) (not (getf pane :private)) (> width 530)
                         (getf pane :directory))
                (ui:row (list (icon :folder) (ui:label (getf pane :directory) :class "focus-path" :width :grow))
                        :gap 8 :align :center :width :grow :height :grow))
              (ui:label "" :width :grow)
              (when (and state (> width 400) (or locked (not (eq state :blocked))))
                (icon :dot (case state (:blocked :warn) (:working :live) (t :subtle))))
              (when (and state (> width 400) (or locked (not (eq state :blocked))))
                (ui:label (state-label state) :class (case state (:blocked "attention")
                                                              (:working "active") (t "hint"))))
              (when (getf pane :private) (ui:label "Private" :class "attention")))
        :align :center :gap 8 :height :grow)
       :id (format nil "header/~D" id) :accessible-name name :class "tool"
       :on-activate :send :value (if locked (tool (data self :panel) :focus id) (list :desktop-focus id))
       :disabled (and locked (not (member (getf (data self :panel) :kind) '(:find :help :commands)))) :height 26 :width :grow)
      (when (and (eq state :blocked) (not locked) (> width 280))
        (ui:button "Review" :class "action urgent" :id (format nil "review/~D" id)
                   :width 78 :height 26 :on-activate :send
                   :value (list :desktop-agent (data self :session) id :review)))
      (when (and tools (not zoom))
        (pane-action (format nil "split-right/~D" id) :split "Split right" :pane-command
                     (list id "split right") wide))
      (when (and tools (not zoom))
        (pane-action (format nil "split-below/~D" id) :below "Split below" :pane-command
                     (list id "split below") wide))
      (when (and (not locked) (> width 81) (or zoom (rest (data self :panes))))
        (pane-action (if here "zoom" (format nil "zoom/~A" id)) :zoom
                     (if zoom "Restore" "Zoom") :send (list :desktop-zoom id) wide)))
     :height :grow :align :center :gap 2)))

(defun pane-headers (self)
  "Position each header in its reserved row and the adjoining gutter."
  (let ((screen (and (core:parent self) (screen (core:parent self)))))
    (when screen
      (flet ((percent (n total) (format nil "~,5F%" (/ (* 100 n) (max 1 total)))))
        (loop with cols = (tty:screen-width screen) with rows = (tty:screen-height screen)
              for pane in (data self :panes)
              for left = (getf pane :x) for top = (1- (getf pane :y)) for width = (getf pane :w)
              when (and (plusp width) (>= top 0))
              collect
              (ui:box (pane-head self pane (* width (/ (stage-width self) cols)))
                      :class (if (getf pane :focus) "pane-head selected" "pane-head")
                      :style (list :left (percent left cols) :top (percent top rows)
                                   :right (percent (- cols left width) cols))
                      :height 28 :width :grow))))))

(defun pane-dividers (self)
  (let* ((parent (core:parent self)) (screen (and parent (screen parent))))
    (when (and screen (not (unavailable parent)) (not (data self :zoomed)))
      (flet ((pct (n total) (format nil "~,5F%" (/ (* 100 n) (max 1 total)))))
        (loop with cols = (tty:screen-width screen) with rows = (tty:screen-height screen)
              for pane in (data self :panes)
              for left = (getf pane :x) for top = (getf pane :y)
              when (plusp left)
                collect (gutter :attachment parent :id (format nil "column-grip/~D" (getf pane :id))
                                :title "Resize columns" :class "column-grip"
                                :style (list :top (pct top rows) :left (pct (1- left) cols)
                                             :width (pct 1 cols) :height (pct (getf pane :h) rows)))
              when (> top 1)
                collect (gutter :attachment parent :id (format nil "row-grip/~D" (getf pane :id))
                                :title "Resize rows" :class "row-grip"
                                :style (list :left (pct left cols) :top (pct (- top 2) rows)
                                             :width (pct (getf pane :w) cols)
                                             :height (pct 0.5 rows))))))))

(defmethod ui:view ((self stage))
  (ui:column
   (list
    (ui:row
     (list (tabs self)
           (icon-button "new-window" :add "New window" :send
                        :disabled (not (null (data self :panel))) :value '(:desktop-action :window) :width 40 :tone :text)
           (ui:label "" :width :grow))
     :height 37 :align :center :class "tabstrip")
    (when (and (eq (getf (data self :panel) :kind) :history) (<= (ui:size self) 660))
      (history-tools self))
    (ui:column
     (list
      (ui:box
       (list
        (ui:column
         (list (ui:box nil :height 14)
             (terminal :attachment (core:parent self) :id "grid" :title "Terminal"
                       :class "grid" :height :grow :width :grow))
       :height :grow :style '(:padding "0 5px"))
      (ui:box (pane-headers self) :width :grow :height :grow
              :style '(:position "absolute" :top 0 :bottom 14 :left 0 :right 0))
      (ui:box (pane-dividers self) :width :grow :height :grow
              :style '(:position "absolute" :top 14 :bottom 0 :left 0 :right 0)))
       :height :grow :width :grow :style '(:flex-direction "column")))
     :height :grow :width :grow))
   :class "desk" :stylesheet (client-styles self) :width :grow :height :grow))

(defclass launcher (section) ())
(defclass directory-view (section) ())

(defmethod ui:handle-action ((self main) (verb (eql :dismiss)) event)
  (declare (ignore event))
  (setf (page self) nil (failure self) nil (program self) "" (refocus self) t))

(defmethod ui:handle-action ((self main) (verb (eql :clear-error)) event)
  (declare (ignore event))
  (setf (failure self) nil (refocus self) t))

(defmethod ui:handle-action ((self main) (verb (eql :launch)) event)
  (setf (page self) :launch (program self) (or (ui:event-value event) "") (refocus self) t))

(defmethod ui:handle-action ((self main) (verb (eql :start-program)) event)
  (let ((command (string-trim " " (or (ui:event-value event) (program self))))
        (control (ui:event-id event)))
    (when (and (eq :launch (page self)) (plusp (length command)))
      (send self (list :run (cond ((equal control "launch-right") "split right")
                                  ((equal control "launch-below") "split below")
                                  (t "new window"))
                       (list "--" command)))
      (ui:handle-action self :dismiss event))))

(defun presets (self)
  ;; Readers identify executables. A preset fills the field and never runs it.
  (let ((names (loop for name in (and (core:parent self) (field (core:parent self) :programs))
                     when (and (stringp name) (plusp (length name))
                               (every (lambda (c) (or (alphanumericp c) (find c "-_"))) name))
                       collect name)))
    (when names
      (ui:row
       (loop for name in (subseq names 0 (min (length names) (if (> (ui:size self) 550) 6 3)))
             collect (ui:button name :id (format nil "preset/~A" name)
                                :on-activate :launch :value name :class "action" :width :grow))
       :gap 5 :height 32))))

(defmethod ui:view ((self launcher))
  (ui:column
   (list
    (ui:column
     (list (ui:label "Launch agent" :class "title" :height 32)
           (presets self)
           (ui:label "Command to run in the current directory" :class "hint" :height 18)
           (ui:text-field (if (core:parent self) (program (core:parent self)) "") :id "program" :on-commit :start-program :width :grow)
           (ui:row
            (list (ui:button "Cancel" :id "cancel-launch" :on-activate :dismiss :height 34 :width 80 :class "nav")
                  (ui:button "Split right" :id "launch-right" :on-activate :start-program :height 34 :width 104 :class "action")
                  (ui:button "Split below" :id "launch-below" :on-activate :start-program :height 34 :width 106 :class "action")
                  (ui:button "New window" :id "launch-window" :on-activate :start-program
                             :class "primary" :height 36 :width 140))
            :gap 8 :height 36))
     :width (min 700 (ui:size self)) :class "card" :gap 12))
   :class "desk" :stylesheet (client-styles self) :width :grow :height :grow :justify :center :align :center))

(defun browse-servers (self mode)
  (unless (profiles-loaded self) (setf (links self) (atty/protocol:server-endpoints nil)))
  (setf (page self) mode (poll-at self) 0 (failure self) nil))

(defmethod ui:handle-action ((self main) (verb (eql :servers)) event)
  (declare (ignore event))
  (browse-servers self :servers))

(defmethod ui:handle-action ((self main) (verb (eql :attention)) event)
  (declare (ignore event))
  (setf (page self) (if (eq :attention (page self)) :servers :attention)))

(defun profile-path () (merge-pathnames "servers.sexp" (atty/protocol:config-dir)))

(defmethod ui:handle-action ((self main) (verb (eql :profiles)) event)
  (declare (ignore event))
  (handler-case
      (let ((links (atty/protocol:server-endpoints (list "--file" (profile-path)))))
        (when (some #'atty/protocol:endpoint-host links)
          (let ((dir (format nil "~A.links-~D-~D" (atty/protocol:socket-directory)
                             (sb-posix:getpid) (atty/protocol:now-ms))))
            (sb-posix:mkdir dir #o700)
            (setf (forward-dir self) dir)
            (loop for link in links for i from 0 when (atty/protocol:endpoint-host link)
                  do (setf (atty/protocol:endpoint-path link) (format nil "~A/~D" dir i)))))
        (setf (links self) links (profiles-loaded self) t (poll-at self) 0))
    (error (e) (setf (failure self) (princ-to-string e)))))

(defmethod ui:handle-action ((self main) (verb (eql :visit)) event)
  (destructuring-bind (link pane) (ui:event-value event)
    (handler-case
        (connect self (atty/protocol:endpoint-path link) pane (eq :attention (page self)))
      (error (e) (setf (failure self) (princ-to-string e))))))

(defun server-pane (row)
  (destructuring-bind (link pane) row
    (let* ((name (atty/protocol:endpoint-name link))
           (ready (atty/protocol:endpoint-ready-p link))
           (state (if ready (getf pane :state) (atty/protocol:endpoint-status link))))
      (ui:button
       (ui:row
        (list (ui:label name :class "accent" :width 140)
              (ui:label (or (getf pane :session) "") :width 114)
              (ui:label (or (getf pane :name) (getf pane :says) "No panes") :width :grow)
              (ui:label (state-label state) :class (if (eq state :blocked) "attention" "hint")))
        :height :grow :align :center :gap 8)
       :accessible-name (format nil "~A ~A" name (getf pane :name))
       :id (format nil "visit/~A/~A/~A" name (getf pane :session) (getf pane :id))
       :class "nav" :height 42 :width :grow :on-activate :visit :value row
       :disabled (not (and ready (getf pane :generation)))))))

(defun server-list (self)
  (let* ((parent (core:parent self))
         (rows (and parent (atty/protocol:server-rows (links parent))))
         (waiting (and parent (eq (page parent) :attention)))
         (items (coerce (if waiting (atty/protocol:attention-rows rows) rows) 'vector)))
    (if (plusp (length items))
        (ui:list-view "directory" (length items) 46 (lambda (i) (server-pane (aref items i))))
        (ui:label (if waiting "No panes waiting for review" "No servers found") :class "hint"))))

(defmethod ui:view ((self directory-view))
  (ui:column
   (list (ui:row (list (when (and (core:parent self) (not (profiles-loaded (core:parent self))) (probe-file (profile-path)))
                         (ui:button "Connect servers.sexp" :id "profiles" :on-activate :profiles :height 34 :width 178 :class "action"))
                       (ui:button (if (and (core:parent self) (eq :attention (page (core:parent self)))) "All panes" "Waiting") :id "attention" :on-activate :attention :height 34 :width 98 :class "action")
                       (ui:button "Back" :id "directory-back" :on-activate :dismiss
                                :class "action" :width 78)
                       (ui:label "Servers" :class "title" :width :grow))
                 :class "shelf" :height 52 :gap 12 :align :center)
         (server-list self))
   :class "desk" :stylesheet (client-styles self) :height :grow :width :grow))

(defun control-target (self id)
  "Resolve a control using live server identities, including session names containing slashes."
  (when (and (stringp id) (not (unavailable self)))
    (let ((name (field self :session)))
      (dolist (window (field self :windows))
        (let ((key (getf window :id)))
          (when (equal id (tab-id name key))
            (return-from control-target (list name :window key)))))
      (dolist (pane (field self :panes))
        (let ((key (getf pane :id)))
          (when (or (equal id (format nil "header/~A" key))
                    (equal id (format nil "pane/~A" key)))
            (return-from control-target (list name :pane key)))))
      (dolist (session (field self :sessions))
        (when (equal id (format nil "session/~A" (getf session :name)))
          (return-from control-target (list (getf session :name) :session nil))))
      (loop for agent in (field self :agents)
            for session = (getf agent :session) for key = (getf agent :id)
            when (equal id (format nil "agent/~A/~A" session key))
              return (list session :pane key)))))

(defun clear-preview (self)
  (when (hover self)
    (incf (peek-id self))
    (setf (hover self) nil (preview self) nil (peek-at self) nil)
    (ui:invalidate self)))

(defmethod ui:handle-action ((self main) (verb (eql :previews)) event)
  (declare (ignore event))
  (clear-preview self)
  (setf (previews self) (not (previews self)) (refocus self) t))

(defun track-preview (self x y)
  (let ((id (and (previews self) (not (ui:pressed self)) (not (ui:dialog-open-p self))
                 (ui:control-at self x y))))
    (unless (equal id (car (hover self)))
      (clear-preview self)
      (let ((target (control-target self id)))
        (when (and target
                   (not (and (eq (second target) :pane)
                             (equal (first target) (field self :session))
                             (getf (find (third target) (field self :panes)
                                         :key (lambda (p) (getf p :id))) :focus)))
                   (not (and (eq (second target) :window)
                             (getf (find (third target) (field self :windows)
                                         :key (lambda (w) (getf w :id))) :selected))))
          (setf (hover self) (cons id target) (peek-at self) (+ 480 (atty/protocol:now-ms))))))))

(defun advance-preview (self)
  (let ((id (first (hover self))) (now (atty/protocol:now-ms)))
    (cond ((or (unavailable self) (ui:dialog-open-p self)) (clear-preview self))
          ((>= now (peek-at self))
           (if (and (equal id (multiple-value-call #'ui:control-at self (ui:pointer self)))
                    (equal (rest (hover self)) (control-target self id)))
               (progn
                 (setf (peek-at self) (+ now 1000))
                 (send self (list* :desktop-peek (incf (peek-id self)) (rest (hover self)))))
               (clear-preview self))))))

(defmethod ui:decorate ((self main))
  (let* ((data (preview self)) (anchor (and data (ui:bounds self (first (hover self))))))
    (when anchor
      (destructuring-bind (x y w h) anchor
        (declare (ignore w))
        (multiple-value-bind (width height) (ui:size self)
          (let* ((span (min 468 (- width 24))) (lines (getf data :lines))
                 (tall (+ 54 (* 18 (length lines))))
                 (left (min (- width span 8) (max x (if (show-rail-p self) (+ 6 (visible-rail-width self)) 8))))
                 (top (max 6 (if (> (+ y h tall 8) height) (- y tall 4) (+ y h 4)))))
            (ui:paint-view
             (ui:column
              (cons (ui:label (format nil "~A   /   ~A" (getf data :session) (short-title (getf data :name)))
                             :class "accent subhead" :height 26 :width :grow)
                   (loop for line in lines collect (ui:label line :height 18 :width :grow :class "mono")))
              :class "desk peek" :stylesheet (client-styles self) :width :grow :height :grow)
             left top span tall)
            t))))))

(defun context-menu (self x y)
  "Only handle right clicks on the chrome. PTY applications keep their own mouse events."
  (let* ((target (control-target self (ui:control-at self x y)))
         (actions (case (second target)
                    (:pane '(("Pane details" "explain pane") ("Rename pane" "rename pane")
                             ("Split right" "split right") ("Split below" "split below")
                             ("Zoom or restore" "zoom pane")))
                    (:window '(("Go to window" nil) ("Rename window" "rename window")
                               ("New window" "new window"))))))
    (when actions
      (clear-preview self)
      (ui:dialog self
                 (ui:column
                  (loop for (name command) in actions for i from 0
                        collect (ui:button name :id (format nil "context/~A" i)
                                           :class "nav" :width :grow :height 32
                                           :on-activate :context
                                           :disabled (and (field self :zoomed)
                                                          (member command '("split right" "split below") :test #'equal))
                                           :value (list target command)))
                  :class "desk rail" :stylesheet (client-styles self) :width :grow :height :grow)
                 :id "context" :width 206 :height (+ 24 (* 32 (length actions))) :x x :y y)
      t)))

(defmethod ui:handle-action ((self main) (verb (eql :context)) event)
  (ui:close-dialog self)
  (setf (refocus self) t)
  (destructuring-bind ((session kind id) command) (ui:event-value event)
    (when (and (not (unavailable self)) (equal session (field self :session))
               (find id (field self (if (eq kind :window) :windows :panes))
                     :key (lambda (it) (getf it :id))))
      (send self (list (if (eq kind :window) :desktop-window :desktop-focus) id))
      (cond ((equal command "zoom pane") (send self (list :desktop-zoom id)))
            (command (send self (list :run command nil)))))))
