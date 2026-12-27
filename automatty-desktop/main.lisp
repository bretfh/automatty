(in-package #:automatty-desktop)


;; Original desktop symbols, rendered as Studio controls at the host's scale.
(ui:defwidget (symbol-mark ui:control) (mark) (tone))

(defun paint-icon (surface name x y color)
  "A 16 point symbol, drawn at the surface scale."
  (flet ((stroke (&rest points)
           (loop for (a b c d) on points by #'cddr while d
                 do (paint:line surface (+ x a) (+ y b) (+ x c) (+ y d) color 1.5)))
         (outline (dx dy w h &optional (radius 2))
           (paint:rect surface (+ x dx) (+ y dy) w h color radius 1.5)))
    (case name
      (:dot (paint:circle surface (+ x 8) (+ y 8) 3.5 color))
      (:sidebar (outline 1 2 14 12) (stroke 6 2 6 14))
      (:board (dolist (dx '(1 9)) (dolist (dy '(1 9)) (outline dx dy 6 6 1))))
      (:terminal (stroke 2 3 7 8 2 13) (stroke 8 13 15 13))
      (:below (outline 1 2 14 12) (stroke 1 8 15 8))
      (:close (stroke 3 3 13 13) (stroke 3 13 13 3))
      (:down (stroke 3 6 8 11 13 6))
      (:right (stroke 6 3 11 8 6 13))
      (:exit (stroke 8 2 2 2 2 14 8 14) (stroke 6 8 15 8) (stroke 11 4 15 8 11 12))
      (:edit (stroke 2 14 3 10 12 1 15 4 6 13 2 14) (stroke 10 3 13 6))
      (:split (outline 1 2 14 12) (stroke 8 2 8 14))
      (:add (stroke 8 2 8 14) (stroke 2 8 14 8))
      (:review (outline 1 2 14 11 3) (stroke 4 13 4 16 8 13) (stroke 5 7 11 7))
      (:folder (stroke 1 4 1 14 15 14 15 5 8 5 6 3 1 3 1 5))
      (:search (outline 1 1 10 10 5) (stroke 10 10 15 15))
      (:help (outline 1 1 14 14 7) (stroke 8 7 8 12) (paint:circle surface (+ x 8) (+ y 4.5) 1 color))
      (:zoom (stroke 1 6 1 2 5 2) (stroke 11 2 15 2 15 6)
             (stroke 1 10 1 14 5 14) (stroke 11 14 15 14 15 10))
      (:server (outline 1 2 14 5 1) (outline 1 10 14 5 1)
               (stroke 3 4.5 5 4.5) (stroke 3 12.5 5 12.5)))))

(defmethod ui:paint-content ((node symbol-mark) host surface placed visible)
  (declare (ignore host visible))
  (multiple-value-bind (x y w h) (ui:content-box placed)
    (paint-icon surface (symbol-mark-mark node)
                (+ x (floor (- w 16) 2)) (+ y (floor (- h 16) 2))
                (ui:ink (symbol-mark-tone node)))))

(defun icon (mark &optional (tone :subtle))
  (symbol-mark :mark mark :tone tone :height 16 :width 16))

(defun icon-button (id mark name action &key value (width 30) (height 28)
                                             (class "tool") (tone :subtle) disabled)
  (ui:button (ui:row (list (icon mark tone)) :align :center :justify :center :height :grow)
             :accessible-name name :id id :class class :on-activate action :value value
             :width width :height height :disabled disabled))

(defun caption (mark text &optional (tone :text))
  (ui:row (list (icon mark tone) (ui:label text))
          :align :center :justify :center :gap 8 :height :grow))

(defparameter *styles*
  (ui:stylesheet
   '(".desk" :--base "#0e1219" :--panel "#151b24" :--bar "#202b39" :--raised "#283443"
     :--text "#edf2f9" :--subtle "#a3b1c4" :--edge "#334050" :--hover "#2a3849"
     :--press "#394f67" :--accent "#74dfd1" :--accent-bg "#183b42" :--warn "#ffbf70"
     :--live "#69dbb0" :--dark "#0e1922" :--outline "#74dfd1" :--sand "#49351e"
     :background-color :base :color :text :font-size 13)
   '(".welcome .toolbar, .welcome .footer" :display "none")
   '(".toolbar" :background-color :bar :padding "0 8px" :border-bottom-width 1 :border-color :edge)
   '(".rail" :background-color :panel :padding "9px 6px 8px 7px")
   '(".section" :font-size 14 :font-weight "bold" :color :text)
   '(".subhead" :font-size 13 :font-weight "bold")
   '(".muted" :color :subtle)
   '(".hint" :color :subtle :font-size 12 :font-weight "normal")
   '(".title" :font-size 18 :font-weight "bold")
   '(".mono, .focus-path, .key" :font-family "DejaVu Sans Mono" :font-size 13)
   '(".focus-path" :font-size 12 :color :subtle)
   '(".key" :font-size 11 :background-color :raised :border-radius 4 :text-align "center")
   '(".quiet, .action, .primary, .nav, .tool, .tab, .palette, .ticket, .choice" :border-width 0
     :border-radius 0 :text-align "center" :background-color :panel :color :text :font-size 13)
   '(".choice, .primary, .palette" :border-radius 3)
   '(".quiet" :background-color :bar)
   '(".tool" :background-color "transparent" :text-align "left" :padding 0)
   '(".quiet" :padding "0 5px")
   '(".palette, .action.board" :text-align "left")
   '(".peek" :background-color :bar :border-radius 7 :border-color :edge :border-width 1 :padding 12)
   '(".peek .mono" :font-size 12)
   '(".tab" :background-color :panel :border-right-width 1 :border-color :edge :border-radius 0)
   '(".tab.selected" :background-color :bar :border-bottom-width 3 :border-bottom-color :accent)
   '(".palette" :background-color :base :border-width 1 :border-color :edge :color :subtle :padding "0 8px" :text-align "left")
   '(".palette:hover" :border-color :accent)
   '(".action" :background-color :raised)
   '(".nav, .choice, .ticket" :text-align "left" :padding "0 10px")
   '(".current" :background-color :accent-bg :color :accent :font-weight "bold")
   '(".quiet:hover, .nav:hover, .tool:hover, .tab:hover, .action:hover, .choice:hover, .ticket:hover"
      :background-color :hover :color :text)
   '("button:disabled" :color :subtle :background-color :bar)
   '(".quiet:active, .action:active, .nav:active, .tool:active" :background-color :press)
   '(".primary" :background-color "#285cc0" :color "#ffffff" :font-weight "bold")
   '(".primary:hover" :background-color "#346dd2")
   '(".primary:active" :background-color "#20499b")
   '("button:focus-visible" :outline-width 2 :outline-color :accent :outline-offset -2)
   '(".shelf" :background-color :panel :padding "0 10px")
   '(".tabstrip" :background-color :panel :border-bottom-width 1 :border-color :edge)
   '(".footer" :background-color :bar :padding "0 10px" :border-top-width 1 :border-color :edge)
   '(".card" :background-color :panel :border-radius 10 :padding 24)
   '(".transcript" :overflow "scroll" :flex-direction "column" :padding 14)
   '(".queue" :background-color :panel :border-right-width 1 :border-color :edge :padding "10px 11px")
   '(".review-body" :flex-direction "row" :background-color :bar)
   '(".review-detail" :background-color :bar :padding "0 16px 14px")
   '(".review-head" :border-bottom-width 1 :border-color :edge)
   '(".source-pane" :padding "4px 12px" :background-color :base :border-radius 5)
   '(".ticket" :border-radius 5 :padding "0 11px")
   '(".ticket.picked" :background-color :accent-bg :border-left-width 3 :border-left-color :warn :padding-left 8)
   '(".choice" :border-width 1 :border-color "#3a4b60" :background-color :raised)
   '(".choice.current" :background-color :hover :border-color :hover :color :accent)
   '(".choice:hover" :background-color :press)
   '(".request" :font-size 15)
   '(".request-label" :font-size 11 :font-weight "bold" :color :warn)
   '(".copy" :white-space "pre-wrap" :font-size 15)
   '(".compose" :background-color :panel :padding 12 :overflow "scroll" :flex-direction "column")
   '(".check" :background-color :base :border-color :edge :border-width 1 :border-radius 2 :padding 0 :text-align "center")
   '(".check:hover" :border-color :accent :background-color :hover)
   '(".check.current" :background-color :accent-bg :border-color :accent)
   '(".search-row" :font-family "DejaVu Sans Mono" :font-size 12)
   '(".action" :padding "0 10px")
   '(".search-dock" :background-color :bar :padding "8px 12px 12px" :border-right-width 1 :border-color :edge)
   '(".search-dock .nav" :padding "0 4px")
   '(".search-dock .action" :padding 0)
   '(".field" :background-color :base :border-radius 4 :border-color :edge :border-width 1 :padding "0 4px 0 8px")
   '(".field.editing" :border-color :accent)
   '(".field .query" :border-width 0 :background-color :base :padding "0 4px")
   '(".field .tool:disabled" :background-color :base)
   '(".query" :border-radius 2 :border-width 1 :border-color :edge :background-color :base)
   '(".query:focus" :border-color :accent)
   '(".details" :overflow "scroll" :flex-direction "column" :padding 16 :gap 8)
   '(".urgent" :background-color :sand :color :warn :font-weight "bold")
   '(".urgent:hover" :background-color "#58402b" :color :warn)
   '(".urgent:disabled" :background-color :raised :color :subtle)
   '(".pane-head" :position "absolute" :background-color :panel :padding "0 6px")
   '(".pane-head.selected" :background-color :accent-bg :border-left-width 3 :border-left-color :accent)
   '(".tree" :padding-left 7 :border-left-width 1 :border-color :edge)
   '(".nav" :background-color "transparent")
   '(".group" :padding "0 6px")
   '(".group:hover, .nav:hover" :background-color :hover)
   '(".nav.current, .branch" :background-color :accent-bg :color :text)
   '(".agent.current" :border-left-width 3 :border-left-color :accent :padding-left 3)
   '(".agent" :padding "0 10px 0 6px")
   '(".session" :background-color :bar)
   '(".branch, .session, .agent, .action, .board" :border-radius 5)
   '(".action" :border-color "#3a4b60" :border-width 1)
   '(".action.board" :background-color :bar :padding "0 12px" :border-width 0)
   '(".board:hover" :background-color :hover)
   '(".toolbar .selected-tool" :background-color :accent-bg :color :accent)
   '(".toolbar .brand" :font-size 14 :font-weight "bold" :color :accent :padding 0)
   '(".toolbar .action" :font-weight "bold" :padding "0 3px")
   '(".toolbar .action.urgent:disabled" :background-color :sand :color :warn)
   '(".tab-name" :padding "0 10px")
   '(".server-name" :text-align "left" :font-size 12)
   '(".primary:disabled" :background-color "#284570" :color :subtle)
   '(".servers" :border-right-width 1 :border-color :edge :padding 0)
   '(".flyout" :overflow "scroll" :flex-direction "column" :background-color :bar
     :border-color :edge :border-width 1 :padding 5 :border-radius 6)
   '(".active" :color :live)
   '(".attention" :color :warn)
   '(".accent, .brand" :color :accent)
   '(".column-grip" :position "absolute" :cursor "ew-resize")
   '(".row-grip" :position "absolute" :cursor "ns-resize")
   '(".row-grip:hover, .column-grip:hover" :background-color :accent)
   '(".veil" :position "absolute" :left 0 :right 0 :top 0 :bottom 0
     :background-color "rgba(5,8,12,0.56)")
   '(".sheet" :background-color :bar :border-radius 7 :padding "10px 15px 12px"
     :border-width 1 :border-color "#444e5b")
   '(".sheet .title" :font-size 16)
   '(".sheet .details" :background-color :panel :border-radius 4)
   '(".sheet .nav.current" :background-color :hover :color :accent :font-weight "normal")
   '(".sheet .nav:hover" :background-color :press)
   '(".sheet .results" :padding 0)
   '(".table-head" :border-bottom-width 1 :border-color :edge :padding "0 10px 0 43px")
   '(".legend" :color :subtle :font-size 11 :font-weight "bold")
   '(".grid" :cursor "text" :background-color :base)))

(defparameter *blue-styles*
  (ui:stylesheet *styles*
                 '(".desk" :--accent "#9fc4ff" :--outline "#9fc4ff" :--accent-bg "#233e60")))

(defun client-styles (self)
  (let ((root (if (typep self 'main) self (core:parent self))))
    (if (and (typep root 'main) (blue-p root)) *blue-styles* *styles*)))

(defmethod initialize-instance :after ((self main) &key)
  (dolist (class '(navigation stage welcome review launcher directory-view))
    (ui:attach self (make-instance class))))

(defun part (self class)
  (ui:embed (find class (core:children self) :key #'type-of)))

(defun pane-workspace (self)
  (if (show-rail-p self)
      (ui:split :id "workspace" :minimum 198 :start (visible-rail-width self)
                :on-change :resize-rail :width :grow :height :grow
                :sides (list (part self 'navigation) (part self 'stage)))
      (part self 'stage)))

(defun workspace (self)
  (cond ((reconnect-until self)
         (ui:column (list (ui:label "Reconnecting…" :class "title" :height 30)
                          (ui:label (session self) :class "hint" :height 20))
                    :height :grow :align :center :justify :center))
        ((null (wire self)) (part self 'welcome))
        ((null (model self)) (ui:label "Connecting…" :height :grow))
        ((and (member (getf (panel self) :kind) '(:find :history)) (> (ui:size self) 660))
         (ui:row (list (find-dock self) (part self 'stage)) :height :grow))
        ((eq (getf (panel self) :kind) :review) (review-workspace self))
        ((and (panel self) (not (eq (getf (panel self) :kind) :history)))
         (ui:column (list (pane-workspace self) (tool-overlay self))
                    :width :grow :height :grow))
        ((eq (page self) :launch) (part self 'launcher))
        ((page self) (part self 'directory-view))
        (t (pane-workspace self))))

(defun unavailable (self)
  (or (not (null (page self))) (null (model self)) (not (null (panel self)))))

(defun tool-enabled-p (self)
  (or (not (unavailable self))
      (member (getf (panel self) :kind) '(:commands :help :find))))

(defun tool-switch (self kind)
  (let ((panel (panel self)))
    (if panel
        (tool panel (if (eq kind (getf panel :kind)) :close kind))
        (list :desktop-action kind))))

(defun icon-hint (self)
  "Use the button's accessible name for its status line hint."
  (let* ((host (ui:host self))
         (id (lisp-graphics/ui/runtime:app-hover host))
         (entry (and id (lisp-graphics/ui/runtime:target host id))))
    (when entry
      (let ((info (ui:control-info entry)))
        (when (and (eq (getf info :role) :button) (<= (third (getf info :bounds)) 40))
          (getf info :title))))))

(defun menu-actions (self menu)
  (ecase menu
    (:workspace
     `(("New session" :send (:run "new session" nil))
       ("New window" :send (:desktop-action :window))
       ("Launch agent…" :launch)
       ("Browse panes" :send (:run "pane navigator" nil))
       ("Switchboard" :send (:desktop-action :board))
       ("Inspect active pane" :send (:run "explain pane" nil))
       ("Servers…" :servers)
       ("Sessions and windows    ›" :menu :sessions)
       ("Pane    ›" :menu :pane)
       ("View    ›" :menu :view)
       (,(if (previews self) "Disable hover previews" "Enable hover previews") :previews)
       (,(if (show-rail-p self) "Hide sidebar" "Show sidebar") :toggle-rail)
       ("Detach" :detach)))
    (:sessions
     '(("Rename session" :send (:run "rename session" nil))
       ("Switch session" :send (:run "switch session" nil))
       ("Connected clients" :send (:run "clients" nil))
       ("Rename window" :send (:run "rename window" nil))
       ("Previous window" :send (:run "previous window" nil))
       ("Next window" :send (:run "next window" nil))
       ("Close window…" :send (:run "close window" nil))
       ("Reload init.lisp" :send (:run "reload init" nil))))
    (:pane '(("Split right" :send (:desktop-action :split))
             ("Split below" :send (:run "split below" nil))
             ("Next pane" :send (:run "next pane" nil))
             ("Zoom or restore" :send (:run "zoom pane" nil))
             ("Rename pane" :send (:run "rename pane" nil))
             ("Close pane…" :send (:desktop-action :close-pane))
             ("Browse panes" :send (:run "pane navigator" nil))
             ("Inspect pane" :send (:run "explain pane" nil))
             ("Toggle privacy" :send (:run "toggle pane privacy" nil))
             ("Secret access" :send (:run "secret access" nil))
             ("Lock vault" :send (:run "lock vault" nil))))
    (:view '(("Find" :send (:desktop-action :find))
             ("Scrollback" :send (:run "scroll mode" nil))
             ("Copy visible lines" :send (:run "copy lines" nil))
             ("Show or hide sidebar" :toggle-rail nil)
             ("Larger type" :font 1) ("Smaller type" :font -1) ("Reset type" :font 0)))))

(defmethod ui:handle-action ((self main) (verb (eql :menu)) event)
  (let* ((menu (ui:event-value event)) (id (format nil "~(~A~)-menu" menu))
         (items (menu-actions self menu)))
    (ui:dialog self
               (ui:box
                (append
                 (unless (eq menu :workspace)
                   (list (ui:button "‹  Automatty" :class "nav accent" :id "menu-back"
                                    :width :grow :height 30 :on-activate :menu :value :workspace)))
                 (loop for (label action value) in items for i from 0
                       collect (ui:button label :id (format nil "~A/~D" id i) :class "nav"
                                          :width :grow :height 30 :on-activate action :value value)))
                :class "desk flyout" :stylesheet (client-styles self) :width :grow :height :grow)
               :id id :width 234 :height (min (- (nth-value 1 (ui:size self)) 52)
                                               (+ 12 (* 30 (+ (length items) (if (eq menu :workspace) 0 1)))))
               :x 42 :y 43)))

(defmethod ui:handle-action :around ((self main) verb event)
  (when (and (ui:dialog-open-p self) (not (eq verb :context)))
    (ui:close-dialog self)
    (setf (refocus self) t))
  (call-next-method))

(defun toolbar-tool (self id title mark action)
  (if (>= (ui:size self) 840)
      (ui:button (caption mark title) :accessible-name title :id id
                 :class (if (eq action (getf (panel self) :kind)) "quiet selected-tool" "quiet")
                 :width 78 :height 30 :on-activate :send :disabled (not (tool-enabled-p self))
                 :value (tool-switch self action))
      (icon-button id mark title :send :tone :text :width 34
                   :disabled (not (tool-enabled-p self)) :value (tool-switch self action))))

(defun command-width (self)
  (min 414 (floor (ui:size self) 3)))

(defun review-count (self)
  (or (field self :waiting) 0))

(defun review-caption (self)
  (let ((pending (review-count self)))
    (if (plusp pending)
        (caption :review (format nil "Review ~D" pending) :warn)
        (caption :review "Review"))))

(defmethod ui:view ((self main))
  (ui:column
   (list
    (ui:row
     (list
      (ui:row
       (list
        (icon-button "sidebar" :sidebar "Toggle sidebar" :toggle-rail :tone :text
                     :disabled (unavailable self))
        (ui:button (if (< (ui:size self) 480) "Menu"
                       (ui:row (list (ui:label "Automatty") (icon :down :accent))
                               :height :grow :align :center :justify :center :gap 3))
                   :accessible-name "Automatty" :id "workspace-menu" :class "brand quiet"
                   :width (if (< (ui:size self) 480) 60 116) :height 30 :disabled (unavailable self)
                   :on-activate :menu :value :workspace)
        (when (and (show-rail-p self) (>= (ui:size self) 840)) (ui:label "/" :class "hint" :width 16))
        (when (and (show-rail-p self) (>= (ui:size self) 840)) (ui:label (or (field self :session) "") :width :grow))
        (when (and (not (show-rail-p self)) (>= (ui:size self) 880))
          (ui:button (caption :board "Switchboard") :accessible-name "Switchboard" :id "board"
                     :class "quiet" :width 126 :on-activate :send :disabled (unavailable self)
                     :value '(:desktop-action :board))))
       :width (if (> (ui:size self) 680) (- (floor (- (ui:size self) (command-width self)) 2) 8) :grow)
       :height :grow :gap 6 :align :center)
      (if (> (ui:size self) 680)
          (ui:button (ui:row (list (icon :terminal) (ui:label "Commands" :width :grow)
                                   (ui:label "Ctrl Shift P" :class "key" :width 92 :height 20))
                             :align :center :height :grow :gap 8)
                     :accessible-name "Commands" :id "commands"
                     :class (if (eq (getf (panel self) :kind) :commands) "palette selected-tool" "palette") :height 30
                     :on-activate :send :disabled (not (tool-enabled-p self))
                     :value (tool-switch self :commands) :width (command-width self))
          (icon-button "commands" :terminal "Commands" :send :tone :text
                       :disabled (not (tool-enabled-p self)) :value (tool-switch self :commands)))
      (ui:row
       (list (toolbar-tool self "find" "Find" :search :find)
             (toolbar-tool self "help" "Help" :help :help)
             (ui:button (review-caption self)
                        :accessible-name "Review" :id "review" :on-activate :send
                        :class (if (plusp (review-count self)) "action urgent" "action")
                        :disabled (unavailable self) :value '(:desktop-action :review)
                        :width (if (>= (review-count self) 10) 108 100) :height 30))
       :width (if (> (ui:size self) 680) :grow 178) :height :grow :align :center :justify :end :gap (if (>= (ui:size self) 840) 4 2)))
     :class "toolbar" :height 44 :align :center)
    (when (and (wire self) (failure self))
      (ui:button (failure self) :id "notice" :on-activate :clear-error
                 :class "nav attention" :width :grow :height 34))
    (workspace self)
    (ui:row
     (list (ui:button (ui:row (list (icon :dot (if (wire self) :live :subtle))
                                          (ui:label (or (field self :server) "Local") :class "mono server-name" :width :grow))
                                    :height :grow :align :center :gap 5)
                      :accessible-name "Servers" :id "servers" :on-activate :servers
                      :disabled (unavailable self) :class "quiet servers" :height 22 :width 112)
           (let ((focus (find-if (lambda (p) (getf p :focus)) (field self :panes))))
             (ui:label (cond ((getf focus :private) "Private pane")
                             ((icon-hint self))
                             (t (format nil "~A   /   ~A      ~A" (or (field self :session) "")
                                        (or (getf focus :name) "") (or (getf focus :directory) ""))))
                       :class (if (getf focus :private) "attention" "focus-path") :width :grow))
           (when (and (screen self) (> (ui:size self) 760))
             (let ((pane (find-if (lambda (p) (getf p :focus)) (field self :panes))))
               (when pane (ui:label (format nil "~D × ~D" (getf pane :w) (getf pane :h)) :class "focus-path"))))
           (when (and (wire self) (> (ui:size self) 500))
             (if (panel self)
                 (ui:button "Back to panes" :id "return-panes" :class "quiet accent"
                            :on-activate :send :value (tool (panel self) :close) :height 24 :width 117)
                 (ui:button (caption :exit "Detach") :accessible-name "Detach" :id "detach"
                            :on-activate :detach :class "quiet" :width 88 :height 24))))
     :class "footer" :height 26 :align :center :gap 12))
   :class (if (model self) "desk" "desk welcome")
   :stylesheet (client-styles self) :width :grow :height :grow))

(defmethod ui:handle-action ((self main) (verb (eql :detach)) event)
  (declare (ignore event))
  (ui:quit self))
