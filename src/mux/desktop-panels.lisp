;;;; Presentation data for the graphical attachment. The same guide, prompt,
;;;; review and scroll objects handle terminal keys and desktop clicks.
(in-package #:atty)

(defun prepare-desktop-panel (watcher)
  (let ((top (first (watcher-overlays watcher))))
    (cond
      ((menu-due-p watcher) (overlaid-screen watcher))
      (t
       (setf (watcher-menu watcher) nil (watcher-field watcher) nil)
       (when (typep top 'review)
         ;; The desktop has its own layout. Bound the structured ticket
         ;; here, then require the client to fit every line in pixels.
         (let ((row (review-sync top (queue-rows top watcher))))
           (setf (review-visible top)
                 (and row (review-options-that-fit row (watcher-cols watcher) (watcher-rows watcher))
                      (review-display row)))))))))

(defun desktop-navigator (nav watcher)
  (let* ((keys (navigator-entries nav watcher))
         (index (position (navigator-cursor nav) keys :test #'equal)))
    (when (and keys (null index))
      (navigator-select nav (first keys))
      (setf index 0))
    (list :kind :navigator :title "Browse panes" :selected (or index -1)
          :items (loop for key in keys
                       collect (if (stringp key)
                                   (list :session key :name key
                                         :folded (and (member key (navigator-folded nav) :test #'equal) t))
                                   (let ((row (pane-row-of watcher (car key) (cdr key))))
                                     (list :session (car key) :id (cdr key) :state (row-state row)
                                           :name (row-name row))))))))

(defun desktop-inspector (drawer watcher)
  (let* ((row (if (drawer-target drawer)
                  (find (drawer-target drawer) (pane-rows-of watcher) :key #'row-key :test #'equal)
                  (focused-row watcher)))
         (state (and (getf row :known) (getf row :state))))
    (list :kind :inspector :title "Pane inspector" :state state
          :session (getf row :session) :id (getf row :id)
          :path (and row (row-path row)))))

(defun inspector-content (watcher drawer)
  (let* ((panel (desktop-inspector drawer watcher))
         (key (and (getf panel :id) (row-key panel))))
    (multiple-value-bind (explained info log) (drawer-context watcher key)
      (let ((matched (find-if #'fourth (third explained))))
        (list :title (or (getf panel :path) "Pane closed")
              :key (format nil "~:(~A~)  ·  ~A" (or (getf panel :state) :shell)
                           (or (getf info :reader) "No agent reader"))
              :text (format nil "~A~%~A~%PID ~A~@[  ·  ~{~D × ~D~}~]~%~A~@[~%Secret access~%~{~A~%~}~]"
                            (or (first (getf info :programs)) (getf info :command) "")
                            (or (getf info :directory) "") (or (getf info :pid) "—")
                            (getf info :size) (or (drawer-resources drawer (getf info :pid)) "")
                            (getf info :access))
              :example (when matched
                         (format nil "State matched by ~A  /  ~A~%~{~A~%~}"
                                 (first matched) (second matched) (seen-lines (fifth matched))))
              :activity (when log
                          (with-output-to-string (out)
                            (format out "Recent input~%")
                            (loop for (nil actor verb nil outcome clock) in log
                                  do (format out "~A   ~A   ~(~A~)~A~%" (format-clock-hms clock)
                                             (log-actor-text watcher actor) verb
                                             (if (eq outcome :refused) "  refused" ""))))))))))

(defun desktop-guide (g)
  (let* ((matches (guide-matches g)) (row (nth (guide-index g) matches)))
    (list :kind :help :title "Help" :query (guide-query g) :selected (guide-index g)
          :back (and (guide-history g) t)
          :items (loop for r in matches collect (list :name (guide-title r) :key (getf r :key)))
          :detail (when row
                    (list :title (guide-title row) :text (getf row :description)
                          :example (getf row :example) :key (getf row :key)
                          :current (guide-value row :current) :default (guide-value row :default)
                          :links (guide-links row))))))

(defun desktop-prompt (p)
  (let* ((kind (prompt-kind p))
         (items (prompt-showing p))
         (index (prompt-index p)))
    (if (eql kind #\/)
        (let ((found (watcher-found *client*)))
          (list :kind :find :query (prompt-query p) :total (getf found :n 0)
                :from (getf found :from 0) :selected (+ (getf found :from 0) index)
                :items (loop for (row start end text) in items for i from 0
                             collect (list :id i :line (1+ row) :name text :start start :end end))))
        (list :kind (if (eql kind #\:) :commands :picker)
              :title (string-capitalize (prompt-title p)) :query (prompt-query p)
              :selected index :free (and (prompt-free p) t)
              :alternate (and (prompt-alt p) t)
              :items (loop for it in items
                           collect (if (eql kind #\:)
                                       (list :name it :key (command-key (find-symbol
                                                (string-upcase (substitute #\- #\Space it)) :atty)))
                                       (list :name (item-text (funcall (prompt-text p) it)))))
              :detail (when (and (eql kind #\:) (nth index items))
                        (let ((name (nth index items)))
                          (list :title name :text (command-doc name))))))))

(defun desktop-board (b watcher)
  "Project the switchboard cursor and filtered rows into a flat pane list."
  (let* ((typing (board-composing b))
         (rows (if typing (board-targets b watcher) (board-rows b watcher)))
         (sessions (board-sessions b watcher))
         (ordered (stable-sort (copy-list rows) #'<
                               :key (lambda (r) (or (position (getf r :session) sessions :test #'equal)
                                                    (length sessions)))))
         (selected (position (cursor-key b watcher) ordered :test #'equal :key #'row-key)))
    (list :kind :board :title (if typing "Prompt panes" "Switchboard")
          :query (or typing (board-query b)) :selected (or selected (and ordered 0) -1)
          :filtering (board-filtering b) :composing (and typing t)
          :sort (board-sort b)
          :items (loop for row in ordered
                       collect (list :session (getf row :session) :window (getf row :window)
                                     :group (or (getf row :window-name) (getf row :window))
                                     :name (row-name row) :id (getf row :id)
                                     :state (row-state row)
                                     :picked (and (member (row-key row) (board-picked b) :test #'equal) t))))))

(defun desktop-board-action (b watcher action item)
  (cond
    ((eq action :clear) (switchboard-cancel-typing))
    ((board-composing b)
     (when (eq action :accept) (switchboard-typed)))
    ((eq action :filter) (switchboard-filter))
    ((eq action :sort) (switchboard-sort))
    ((eq action :waiting) (switchboard-next-blocked))
    ((and item (member action '(:choose :open :pick :review :compose :explain :name
                                :rename :new-window :close-pane)))
     (when (board-filtering b) (switchboard-typed))
     (board-goto b watcher (getf item :session) (getf item :window) (getf item :id))
     (case action
       (:open (switchboard-goto))
       (:pick (switchboard-select))
       (:explain (switchboard-explain))
       (:name (switchboard-name))
       (:rename (switchboard-rename))
       (:new-window (switchboard-new-window))
       (:close-pane (switchboard-close-pane))
       (:review (when (eq (getf item :state) :blocked) (open-review watcher (row-key item))))
       (:compose (switchboard-prompt))))))

(defun desktop-inbox (q watcher)
  ;; Keep the ticket identities separate from preview output and elapsed
  ;; time. A redraw within a pane must not invalidate a click on its ticket.
  (let* ((rows (queue-rows q watcher))
         (current (review-sync q rows)))
    (list :kind :review :title "Review queue" :selected (queue-index q)
          :query (queue-query q) :filtering (queue-filtering q)
          :sort (queue-order q) :every (queue-every q)
          :path (and current (row-path current))
          :items (loop for row in rows
                       collect (list :name (row-name row) :session (getf row :session)
                                     :id (getf row :id) :turn (getf row :turn)
                                     :window (or (getf row :window-name) (getf row :window))
                                     :kind (getf row :kind)
                                     :subject (or (first (review-details row)) "Inspect this pane"))))))

(defun desktop-request-context (watcher)
  "The requesting pane may be in a different session from the attached shell."
  (let ((top (first (watcher-overlays watcher))))
    (when (drawer-p top) (return-from desktop-request-context (inspector-content watcher top)))
    (when (or (navigator-p top) (typep top 'board))
      (let* ((row (if (navigator-p top) (navigator-row top watcher) (board-row top watcher)))
             (screen (and row (pane-screen-of watcher (row-key row) 96))))
        (return-from desktop-request-context
          (list :path (and row (row-path row))
                :lines (when screen
                         (loop for y below (tty:screen-height screen)
                               collect (string-right-trim " " (term:row-text (tty:screen-row screen y))))))))))
  (let ((q (current-queue)))
    (when (typep q 'review)
      (let* ((rows (queue-rows q watcher))
             (row (review-sync q rows))
             ;; A wrapped edit can start well above the 16-line board preview.
             ;; Keep the transfer bounded even for a very tall remote pane.
             (screen (and row (pane-screen-of watcher (row-key row) 96))))
        (list :ages (loop for r in rows collect (format-duration (row-duration r (now-ms))))
              :lines (when screen
                       (loop for y below (tty:screen-height screen)
                             collect (string-right-trim " " (term:row-text (tty:screen-row screen y))))))))))

(defun desktop-inbox-action (q watcher action item)
  (case action
    (:sort (queue-sort))
    (:scope (queue-all-sessions))
    (:filter (review-filter))
    (:clear (queue-clear-filter))
    (:accept (when (queue-filtering q) (queue-accept-filter)))
    (:open (review-open))
    (:choose
     (when item
       (let ((row (find (row-key item) (queue-rows q watcher) :test #'equal :key #'row-key)))
         (when row
           (when (queue-filtering q) (queue-accept-filter))
           (review-pick q row)))))))

(defun desktop-panel-data (watcher top)
  (cond
    ((watcher-menu watcher)
     (list :kind :shortcuts :title "Shortcuts"
           :items (loop for group in (menu-groups watcher)
                        append (loop for (key name) in (rest group)
                                     collect (list :name name :key key)))))
    ((typep top 'board) (desktop-board top watcher))
    ((typep top 'guide) (desktop-guide top))
    ((typep top 'prompt) (desktop-prompt top))
    ((typep top 'scroll-view)
     ;; The prompt remembers its last query across panes. Scrollback
     ;; belongs to the pane we are reading now.
     (let* ((pane (watcher-focus watcher))
            (find (and pane (look-find (watcher-look watcher pane)))))
       (list :kind :history :query (getf find :query)
             :total (length (getf find :hits)) :selected (or (getf find :at) 0))))
    ((typep top 'note) (list :kind :note :title (note-title top) :lines (note-lines top)))
    ((typep top 'entry)
     (list :kind :entry :title (entry-of-what top) :query (entry-of-text top)
           :swap (entry-of-swap-label top)))
    ((typep top 'confirm)
     (list :kind :confirm :title "Confirm" :lines (list (confirm-of-question top))
           :yes (confirm-of-yes-label top) :no (confirm-of-no-label top)))
    ((typep top 'dropdown)
     (list :kind :dropdown :title (first (dropdown-group top)) :selected (dropdown-index top)
           :items (loop for (name cmd) in (rest (dropdown-group top))
                        collect (list :name name :key (command-key cmd)))))
    ((typep top 'review) (desktop-inbox top watcher))
    ((navigator-p top) (desktop-navigator top watcher))
    ((drawer-p top) (desktop-inspector top watcher))
    (top (list :kind :note :title (or (overlay-name top) "Workspace")
               :lines '("This extension needs a terminal attachment.")))))

(defun desktop-panel-identity (data)
  "Activity can change while the pointer is down. Only a blocked transition
changes the actions available on a navigation row."
  (if (member (getf data :kind) '(:navigator :board))
      (let ((identity (copy-list data)))
        (setf (getf identity :items)
              (loop for item in (getf data :items)
                    for key = (copy-list item)
                    do (unless (eq (getf key :state) :blocked) (remf key :state))
                    collect key))
        identity)
      data))

(defun desktop-panel (watcher)
  "A click belongs to the panel and list that were presented. Reopening
the same search also invalidates outstanding clicks."
  (let* ((top (first (watcher-overlays watcher)))
         (data (desktop-panel-data watcher top))
         (key (and data (cons top (desktop-panel-identity data)))))
    (unless (equal key (watcher-desktop-panel-key watcher))
      (incf (watcher-desktop-panel-version watcher))
      (setf (watcher-desktop-panel-key watcher) key))
    (when data (list* :serial (watcher-desktop-panel-version watcher) data))))

(defun desktop-edit (top watcher text)
  "Replace the active field as text. Never interpret a paste as commands or answers."
  (when (and (stringp text) (every (lambda (ch) (>= (char-code ch) 32)) text))
    (typecase top
      (guide (guide-query-set top text))
      (prompt (setf (prompt-query top) text) (prompt-typed top watcher))
      (entry (setf (entry-of-text top) text))
      (board (cond ((board-composing top) (setf (board-composing top) text))
                   ((board-filtering top) (setf (board-query top) text))))
      (review (when (queue-filtering top)
                (setf (queue-query top) text (queue-index top) 0))))))

(defun desktop-panel-action (watcher serial action index)
  (let* ((*client* watcher)
         (top (first (watcher-overlays watcher)))
         (panel (desktop-panel watcher))
         (items (getf panel :items))
         (item (and (typep index '(integer 0 *)) (< index (length items)) (nth index items))))
    (when (and panel (eql serial (getf panel :serial)))
      (setf (watcher-behind watcher) t)
      (cond
        ((watcher-menu watcher)
         (when (or (eq action :close) (and item (eq action :choose)))
           (close-menu watcher)
           (when item (run-command (getf item :name) watcher))))
        ((eq action :edit) (desktop-edit top watcher index))
        ((eq action :close)
         (if (typep top 'scroll-view) (exit-scroll-mode) (close-overlay top watcher)))
        ((and (eq action :focus) (member (getf panel :kind) '(:help :commands :find)))
         (let ((target (find index (views-in (watcher-geometry watcher))
                             :key (lambda (v) (pane-id (view-pane v))))))
           (when target
             (close-overlay top watcher)
             (when (desktop-ready-p watcher)
               (setf (watcher-focus watcher) (view-pane target))))))
        ((and (member action '(:help :commands :find))
              (member (getf panel :kind) '(:help :commands :find)))
         (close-overlay top watcher)
         (ecase action
           (:help (browse-help))
           (:commands (commands))
           (:find (find-in-pane))))
        ((navigator-p top)
         (case action
           (:choose (when item
                      (if (getf item :id)
                          (navigator-select top (row-key item))
                          (navigator-toggle top (getf item :session)))))
           (:open (navigator-open))
           (:review (navigator-review))
           (:board (navigator-board))))
        ((drawer-p top)
         (when (and (eq action :review) (eq :blocked (getf panel :state)))
           (drawer-close watcher)
           (open-review watcher (row-key panel))))
        ((typep top 'board) (desktop-board-action top watcher action item))
        ((typep top 'guide)
         (case action
           (:choose (when item (guide-select top index)))
           (:back (guide-backward top))
           (:clear (guide-clear))
           (:link (when (typep index '(integer 0 99))
                    (let ((link (nth index (getf (getf panel :detail) :links))))
                      (when link (guide-open top link)))))))
        ((and (typep top 'scroll-view) (member action '(:page-up :page-down :mark :copy)))
         (case action
           (:page-up (scroll-page-up))
           (:page-down (scroll-page-down))
           (:mark (start-selection))
           (:copy (copy-lines))))
        ((and (member (getf panel :kind) '(:find :history)) (member action '(:older :newer)))
         (loop repeat (if (typep index '(integer 1 16)) index 1)
               do (search-pane (here-server) watcher nil nil nil (if (eq action :older) :next :back))))
        ((typep top 'prompt)
         (case action
           (:choose (when item (prompt-moved top index)))
           (:accept (when (or (prompt-free top) (prompt-chosen top)) (prompt-accept)))
           (:alternate (prompt-accept-alternate))
           (:clear (prompt-clear))
           (:tab (prompt-descend))))
        ((typep top 'dropdown)
         (case action
           (:choose (when item (dropdown-choose top (nth index (rest (dropdown-group top))))))
           (:previous (dropdown-select-tab top (1- (dropdown-tab top))))
           (:next (dropdown-select-tab top (1+ (dropdown-tab top))))))
        ((typep top 'entry)
         (case action (:accept (entry-accept)) (:swap (entry-toggle-kind))))
        ((and (typep top 'confirm) (eq action :accept)) (confirm-yes))
        ((typep top 'review) (desktop-inbox-action top watcher action item))))))

(define-message-handler (:desktop-panel :session) (serial action index)
  (when (watcher-desktop watcher)
    (let ((*client* watcher) (*rows* (or *rows* (list nil))))
      (call-guarded #'desktop-panel-action "desktop panel" watcher serial action index))))
