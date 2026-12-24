;;;; Read-only help. CLI queries and attached clients use one index.
(in-package #:atty)

(defparameter +guide-topics+
  '((:kind :topic :name "review" :title "Review a request"
     :description "A hidden job needs an answer. Review lists the oldest first. Use / to filter or r to read. In Desk, choose an answer and press Enter or click Send."
     :example "atty agent list --blocked --json"
     :related ("show-queue" "explain-pane" "server-attention"))
    (:kind :topic :name "workspace" :title "Organize your work"
     :description "A session holds windows. Split a window to see two panes at once. Sidebar jumps directly to a session or window. Preview lets you look at a pane before opening it. All windows shows the layout of the whole server. Reopening a named workspace returns to the existing session."
     :example "atty workspace ops deploy"
     :related ("split-right" "pane-navigator" "switchboard"))
    (:kind :topic :name "persistence" :title "Leave and come back"
     :description "Detach to leave jobs running. A live restart can pass open terminals to the next build. After a full stop or reboot, Automatty opens new processes under the saved output. Check the restore policy before repeating a deployment."
     :example "atty attach deploy"
     :related ("detach" "save" "restore-command" "restore-programs"))
    (:kind :topic :name "servers" :title "Visit another server"
     :description "Open the server directory to choose a running pane. Waiting collects questions from connected servers. For short requests, choose an option and check the server name. Enter sends it and Escape cancels. Open a pane for more context. Ctrl-b d returns to Servers. Press q to go back to your original pane or exit a standalone directory."
     :example "atty servers --waiting"
     :related ("browse-servers" "server-attention" "persistence"))
    (:kind :topic :name "updates" :title "Check for updates"
     :description "Compare the local build with the latest published release. A background check only posts a notice. Update each host separately and use atty version to compare its client and server."
     :example "atty update --check --json"
     :related ("check-for-updates" "persistence" "servers"))
    (:kind :topic :name "settings" :title "Customize Automatty"
     :description "Run atty setup to create your first init file. Edit init.lisp to change settings, then reload it on the server. Select a setting in this guide to compare its value with the default."
     :example "atty help init"
     :related ("theme" "prefix" "desk" "reload-init"))
    #-miser
    (:kind :topic :name "secret" :title "Share a secret between panes"
     :description "Panes start with temporary storage. Use add or update NAME with hidden input, a pipe or -- PROGRAM. Use list, request NAME, get NAME or remove NAME. From an outside terminal use status, unlock [DB], lock, requests, approve ID, deny ID, grant NAME PANE [once|15m|pane], revoke NAME PANE or audit."
     :example "atty secret get staging/token | docker login registry.example.org -u deploy --password-stdin"
     :related ("secret-access" "explain-pane" "workspace"))))

(defun reference-entries (&key live)
  "Use the registry in this process. Include current setting values only for attached clients."
  (append
   +guide-topics+
   (loop for (name key group) in (keys-help-rows)
         collect (list :kind :command :name (substitute #\- #\Space name)
                       :group (string-downcase (symbol-name group))
                       :key key :description (or (command-doc name) "User command without a description.")))
   (loop for (name value default doc) in (encode-settings)
         collect (list* :kind :setting :name (string-downcase (symbol-name name))
                        :default (or default value) :description doc
                        (when live (list :current value))))))

(defun reference-matches (query entries)
  "Prefer exact names. Search names, descriptions and key chords for everything else."
  (let ((name (substitute #\- #\Space (string-left-trim ":" query))))
    (or (and (zerop (length query)) entries)
        (loop for row in entries when (string-equal name (getf row :name)) collect row)
        ;; Shift is significant in a binding. C-b c and C-b C do different things.
        (loop for row in entries when (equal query (getf row :key)) collect row)
        (loop for row in entries
              when (or (search name (getf row :name) :test #'char-equal)
                       (some (lambda (field)
                               (search query (or (getf row field) "") :test #'char-equal))
                             '(:title :description :group :key :example)))
                collect row))))

(defstruct guide entries matches (query "") (index 0) (start 0) history (scroll 0) (limit 0) (page 1) laid)
(atty/mode:define-mode reference-mode ())
(defmethod mode-of ((g guide)) 'reference-mode)
(defmethod overlay-name ((g guide)) "User guide")
(defmethod overlay-laid-tree ((g guide)) (guide-laid g))

(defun current-guide ()
  (first (watcher-overlays *client*)))

(defun guide-title (row)
  (or (getf row :title)
      (if (eq (getf row :kind) :setting)
          (format nil ":~A" (getf row :name))
          (string-capitalize (substitute #\Space #\- (getf row :name)) :end 1))))

(defun guide-value (row field)
  (let ((value (getf row field)))
    (if (member (getf row :name) '("desk" "check-for-updates" "bar-by-default"
                                    "rail-by-default" "scrollbars-by-default" "gui-option-is-meta")
                :test #'equal)
        (if (equal "NIL" value) "Off" "On")
        value)))

(defun guide-links (row)
  (or (getf row :related)
      (loop for topic in +guide-topics+
            when (member (getf row :name) (getf topic :related) :test #'equal)
              collect (getf topic :name))))

(defun guide-query-set (g query &optional (index 0) (scroll 0) (start 0))
  (setf (guide-query g) query
        (guide-matches g) (reference-matches query (guide-entries g))
        (guide-index g) index (guide-start g) start (guide-scroll g) scroll (guide-laid g) nil))

(defun guide-index-width (width)
  "Keep both columns in an 80-column Desk even with its 22-cell rail."
  (cond ((>= width 70) 29)
        ((>= width 56) 23)))

(defun guide-select (g index)
  "Preview another result without changing the search or moving the list."
  (setf (guide-index g) index (guide-scroll g) 0 (guide-laid g) nil))

(defun guide-open (g name)
  "Read a result or follow a link. A link outside the search opens in the
full index. Back restores the original search, selection and scroll positions."
  (flet ((locate (rows)
           (position name rows :key (lambda (row) (getf row :name)) :test #'equal)))
    (let ((index (locate (guide-matches g)))
          (target (locate (guide-entries g))))
      (when target
        (push (list (guide-query g) (guide-index g) (guide-scroll g) (guide-start g))
              (guide-history g))
        (if index (guide-select g index) (guide-query-set g "" target))))))

(defun guide-backward (g)
  (when (guide-history g) (apply #'guide-query-set g (pop (guide-history g)))))

(defun guide-search (g query)
  (setf (guide-history g) nil)
  (guide-query-set g query))

(defmethod overlay-unbound-key ((g guide) chord watcher)
  (let* ((text (atty/mode:self-inserting chord))
         (n (and text (digit-char-p (char text 0))))
         (row (nth (guide-index g) (guide-matches g)))
         (link (and n (plusp n) row (nth (1- n) (guide-links row)))))
    (cond ((and link (or (guide-history g)
                         (and (guide-index-width (- (watcher-cols watcher) (chrome-left watcher)))
                              (not (search (format nil "~A " (prefix-string)) (guide-query g)
                                           :test #'char-equal)))))
           (guide-open g link))
          (text (guide-search g (concatenate 'string (if (guide-history g) "" (guide-query g)) text)))))
  t)

(defun guide-step (g delta)
  (setf (guide-laid g) nil)
  (if (guide-history g)
      (setf (guide-scroll g) (max 0 (min (guide-limit g) (+ (guide-scroll g) delta))))
      (guide-select g (max 0 (min (1- (length (guide-matches g))) (+ (guide-index g) delta))))))

(defun guide-wheel (delta)
  (let* ((g (current-guide))
         (left (chrome-left *client*))
         (index-width (guide-index-width (- (watcher-cols *client*) left))))
    (cond ((or (not index-width) (null *mouse-position*)) (guide-step g delta))
          ((< (car *mouse-position*) (+ left index-width))
           (setf (guide-history g) nil)
           (guide-step g delta))
          (t (setf (guide-scroll g) (max 0 (min (guide-limit g) (+ (guide-scroll g) delta)))
                   (guide-laid g) nil)))))

(defun guide-lines (text width)
  "Wrap a reference paragraph at word boundaries, splitting long tokens by cell width."
  (loop with start = 0 while (< start (length text))
        for stop = (loop with used = 0 with space = nil
                         for i from start below (length text) for ch = (char text i)
                         do (incf used (term:char-display-width ch))
                            (when (char= ch #\Space) (setf space i))
                            (when (> used width)
                              (return (if (and space (> space start)) space (max (1+ start) i))))
                         finally (return (length text)))
        collect (subseq text start stop)
        do (setf start (or (position-if-not (lambda (c) (char= #\Space c)) text :start stop)
                           (length text)))))

(defun guide-link (g name number width)
  (let* ((target (find name (guide-entries g) :key (lambda (it) (getf it :name)) :test #'equal))
         (text (format nil "  ~D  ›  ~A~@[    ~A~]" number (if target (guide-title target) name) (getf target :key))))
    (bar-button (lambda () (guide-open g name))
                (slot text width :face :strong-accent :background (bar-face :bg)))))

(defun guide-article (g row width height)
  (let* ((space (max 1 (min 72 (- width 4))))
         (links (guide-links row))
         (lines nil))
    (flet ((paragraph (text face)
             (dolist (line (guide-lines (substitute #\Space #\Newline text) space))
               (push (slot (format nil "  ~A" line) width :face face :background (bar-face :bg)) lines)))
           (gap () (push (atty/ui:label "") lines)))
      (paragraph (guide-title row) :strong-accent)
      (when (eq (getf row :kind) :command)
        (paragraph (format nil "~A~@[    ~A~]" (getf row :name) (getf row :key)) :key-hint))
      (when (getf row :current)
        (paragraph (format nil "On this server    ~A" (guide-value row :current)) :strong)
        (paragraph (format nil "Default           ~A" (guide-value row :default)) :quiet))
      (gap)
      (paragraph (getf row :description) :default)
      (when (getf row :example)
        (gap)
        (paragraph "EXAMPLE" :quiet)
        (paragraph (getf row :example) :strong))
      (when links
        (gap)
        (paragraph (if (< space 38) "RELATED · click or type 1–9" "RELATED   ·   click or press a number") :quiet)
        (loop for name in links for n from 1 do (push (guide-link g name n width) lines))))
    (setf (guide-limit g) (max 0 (- (length lines) height))
          (guide-scroll g) (min (guide-limit g) (guide-scroll g)))
    (apply #'atty/ui:column :align :stretch :expand 1
           (subseq (reverse lines) (guide-scroll g) (min (length lines) (+ height (guide-scroll g)))))))

(defun guide-item (g row i width wide)
  (let* ((selected (= (guide-index g) i))
         (name (getf row :name))
         (key (getf row :key))
         (label (format nil "~A ~A" (if selected "›" " ") (guide-title row)))
         (room (- width (length key) 1)))
    (bar-button (lambda ()
                  (setf (guide-history g) nil)
                  (guide-select g i)
                  (unless wide (guide-open g name)))
                (slot (if (and key (> room (length label)))
                          (format nil "~vA~A" room label key) label)
                      width :face (if selected :ws-active :default)
                      :background (bar-face (if selected :accent :bg-dim))))))

(defun guide-index-tree (g width height wide)
  "Scroll headings with entries. Keep the selected entry visible after a resize."
  (let ((items nil) (previous nil) (selected 0))
    (loop for row in (guide-matches g) for i from 0
          for section = (or (getf row :group)
                            (if (eq :topic (getf row :kind)) "Start here" "Settings"))
          do (unless (equal section previous)
               (push (string-upcase section) items)
               (setf previous section))
             (when (= i (guide-index g)) (setf selected (length items)))
             (push (cons i row) items))
    (let ((start (max 0 (min (max (guide-start g) (1+ (- selected height)))
                             selected (- (length items) height)))))
      (setf (guide-start g) start)
      (apply #'atty/ui:column :align :stretch :background-color (bar-face :bg-dim)
             (loop for item in (nthcdr start (nreverse items)) repeat height
                   collect (if (stringp item)
                               (slot (format nil "  ~A" item) width :face :quiet
                                     :background (bar-face :bg-alt))
                               (guide-item g (cdr item) (car item) width wide)))))))

(defun guide-body (g width height)
  (let ((row (nth (guide-index g) (guide-matches g)))
        (index-width (guide-index-width width)))
    (cond ((not row) (atty/ui:label "  No matches. Press Ctrl+U to clear." :face :quiet))
          ((not index-width)
           (if (guide-history g) (guide-article g row width height)
               (guide-index-tree g width height nil)))
          (t (atty/ui:row :spacing 0 :align :stretch :expand 1
                          (guide-index-tree g index-width height t)
                          (atty/ui:rule :upright t :face :card)
                          (guide-article g row (- width index-width 1) height))))))

(defmethod draw-overlay ((g guide) screen)
  (let* ((rows (tty:screen-height screen))
         (width (max 1 (- (tty:screen-width screen) (chrome-left *client*))))
         (height (max 1 (- rows (chrome-top *client* rows) (chrome-bottom *client*) 2)))
         (reading (guide-history g))
         (amount (length (guide-matches g)))
         (body (guide-body g width height)))
    (setf (guide-page g) height
          (guide-laid g)
          (draw-overlay-tree
           (overlay-tree
            :title "User guide" :keys nil
            :path (atty/ui:label (cond (reading "Reading")
                                       ((and (equal "" (guide-query g)) (< width 70)) "Type to search")
                                       ((equal "" (guide-query g)) "Type to search commands and settings")
                                       (t (guide-query g))) :face :key-hint)
            :right (when (and (>= width 44) (or (not reading) (plusp (guide-limit g))))
                     (atty/ui:label (if reading
                                        (format nil "~D / ~D" (1+ (guide-scroll g)) (1+ (guide-limit g)))
                                        (format nil "~D / ~D" (if (plusp amount) (1+ (guide-index g)) 0) amount))
                                    :face :quiet))
            :body body
            :hints (atty/ui:row :spacing 0
                                (if reading (hint "←" "Back" :runs "guide back")
                                    (hint "↵" "Read" :runs "guide read"))
                                (when (or (not reading) (plusp (guide-limit g)))
                                  (hint "↑" "Up" :runs "guide up"))
                                (when (or (not reading) (plusp (guide-limit g)))
                                  (hint "↓" "Down" :runs "guide down"))
                                (hint "C-u" "Clear" :runs "guide clear")))
           *client* screen))))

(defcommand (guide-up :unlisted) () (guide-step (current-guide) -1))
(defcommand (guide-down :unlisted) () (guide-step (current-guide) 1))
(defcommand (guide-page-up :unlisted) () (guide-step (current-guide) (- (guide-page (current-guide)))))
(defcommand (guide-page-down :unlisted) () (guide-step (current-guide) (guide-page (current-guide))))
(defcommand (guide-wheel-up :unlisted) () (guide-wheel -1))
(defcommand (guide-wheel-down :unlisted) () (guide-wheel 1))
(defcommand (guide-clear :unlisted) () (guide-search (current-guide) ""))
(defcommand (guide-back :unlisted) () (guide-backward (current-guide)))
(defcommand (guide-delete :unlisted) ()
  (let* ((g (current-guide)) (query (guide-query g)))
    (if (guide-history g) (guide-backward g)
        (guide-search g (subseq query 0 (max 0 (1- (length query))))))))
(defcommand (guide-read :unlisted) ()
  (let* ((g (current-guide)) (row (nth (guide-index g) (guide-matches g))))
    (when (and row (not (guide-history g))) (guide-open g (getf row :name)))))
(defcommand (guide-click :unlisted) () (desk-overlay-click (current-guide)))
(defcommand (guide-close :unlisted) () (pop-overlay *client* (current-guide)))

(atty/mode:define-key 'reference-mode "Up" #'guide-up)
(atty/mode:define-key 'reference-mode "Down" #'guide-down)
(atty/mode:define-key 'reference-mode "PageUp" #'guide-page-up)
(atty/mode:define-key 'reference-mode "PageDown" #'guide-page-down)
(atty/mode:define-key 'reference-mode "wheel-up" #'guide-wheel-up)
(atty/mode:define-key 'reference-mode "wheel-down" #'guide-wheel-down)
(atty/mode:define-key 'reference-mode "mouse-1" #'guide-click)
(atty/mode:define-key 'reference-mode "mouse-1-up" #'queue-ignore)
(atty/mode:define-key 'reference-mode "RET" #'guide-read)
(atty/mode:define-key 'reference-mode "Left" #'guide-back)
(atty/mode:define-key 'reference-mode "DEL" #'guide-delete)
(atty/mode:define-key 'reference-mode "C-u" #'guide-clear)
(atty/mode:define-key 'reference-mode "Escape" #'guide-close)
(atty/mode:define-key 'reference-mode "C-g" #'guide-close)

(defcommand (browse-help :group asking) ()
  "browse actions, live shortcuts and server settings without running a command"
  (unless (eq (watcher-mode *client*) 'reference-mode)
    (let ((entries (reference-entries :live t)))
      (push-overlay *client* (make-guide :entries entries :matches entries)))))
