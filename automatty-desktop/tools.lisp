(in-package #:automatty-desktop)

(defun editing-p (panel)
  (or (member (getf panel :kind) '(:help :commands :entry :picker :find))
      (getf panel :composing) (getf panel :filtering)))

(defun update-query (self)
  "Send one edit per panel version. A newer draft supersedes unsent typing."
  (let* ((panel (panel self)) (serial (getf panel :serial)) (text (draft self)))
    (when (and text (editing-p panel) (not (equal text (getf panel :query)))
               (not (eql serial (submitted self))))
      (setf (submitted self) serial)
      (send self (tool panel :edit text)))))

(defmethod core:handle-event :after ((self main) event)
  (when (and (member (first event) '(:key :text)) (equal (ui:focused self) "program"))
    (setf (program self) (ui:editing self)))
  (when (and (member (first event) '(:key :text)) (equal (ui:focused self) "session-name"))
    (setf (session self) (ui:editing self)))
  (when (and (member (first event) '(:text :key)) (equal (ui:focused self) "query"))
    (let ((value (ui:editing self)))
      (when (every (lambda (c) (>= (char-code c) 32)) value)
        (unless (equal (pending-enter self) value) (setf (pending-enter self) nil))
        (setf (draft self) value)
        (update-query self)))))

(defun selected-index (panel)
  (- (or (getf panel :selected) -1) (or (getf panel :from) 0)))

(defun result-height (panel)
  (case (getf panel :kind) ((:board :navigator) 34) (t 31)))

(defun sync-selection (self old)
  (let* ((panel (panel self)) (index (selected-index panel))
         (row (first (getf panel :items))))
    (when (and (member (getf panel :kind) '(:board :navigator :review))
               (not (equal (getf panel :selected) (getf old :selected))))
      (ui:scroll-to self "output" :end))
    (when (and row (or (/= index (selected-index old))
                       (not (equal (getf panel :query) (getf old :query)))))
      (ui:scroll-to self "results"
                    (if (eq (getf panel :kind) :review)
                        (* 56 (max 0 index))
                        (* (max 0 (- index 2)) (result-height panel))))
      (ui:scroll-to self "article" 0))
    (when (and (getf panel :composing)
               (not (equal (getf old :query) (getf panel :query))))
      (ui:scroll-to self "message" :end))
    (when (and (pending-enter self) (equal (pending-enter self) (getf panel :query)))
      (setf (pending-enter self) nil)
      (send self (tool panel :accept)))))

(defun submit-query (self text)
  (let ((panel (panel self)))
    (when (editing-p panel)
      (cond ((getf panel :composing)
             ;; Keep a new or changing recipient list out of an in-flight submit.
             (when (and (plusp (length text)) (equal text (getf panel :query)))
               (send self (tool panel :accept))))
            ((equal text (getf panel :query)) (send self (tool panel :accept)))
            ((and (or (getf panel :filtering) (member (getf panel :kind) '(:commands :entry :picker :find)))
                  (equal text (draft self)))
             (setf (pending-enter self) text))))))

(defmethod ui:handle-action ((self main) (verb (eql :submit)) event)
  (submit-query self (ui:event-value event)))

(defun covered-control-p (self x y)
  "The toolbar, footer and exposed Help/Commands pane headers remain usable."
  (let ((rect (ui:bounds self "sheet")))
    (and rect (<= 44 y (- (nth-value 1 (ui:size self)) 27))
         (destructuring-bind (left top width height) rect
           (not (and (<= left x (+ left width)) (<= top y (+ top height)))))
         (not (and (member (getf (panel self) :kind) '(:help :commands))
                   (uiop:string-prefix-p "header/" (or (ui:control-at self x y) "")))))))

(defmethod core:handle-event :around ((self main) event)
  (let* ((key (and (eq (first event) :key) (second event)))
         (panel (panel self)) (kind (getf panel :kind)))
    (case (first event)
      (:move (track-preview self (second event) (third event)))
      ((:leave :down :wheel :key :text :blur) (clear-preview self)))
    (cond
      ((and panel (member (first event) '(:down :wheel))
            (not (ui:dialog-open-p self)) (covered-control-p self (second event) (third event))) t)
      ((and (eq (first event) :wheel) (eq kind :find)
            (not (ui:dialog-open-p self)) (not (draft self)))
       (let ((steps (lisp-graphics/ui/runtime:wheel-steps (ui:host self) :find (fourth event))))
         (unless (or (zerop steps) (zerop (getf panel :total 0)))
           (send self (tool panel (if (plusp steps) :older :newer) (min 16 (abs steps))))))
       t)
      ((and (eq (first event) :wheel) (not (ui:dialog-open-p self))
            (apply #'scroll-tabs self (rest event))) t)
      ((and (eq (first event) :down) (eql (fourth event) 3)
            (not (unavailable self)) (not (ui:dialog-open-p self)) (context-menu self (second event) (third event))) t)
      ((and (eq kind :shortcuts) (eq :text (first event)))
       (input self (second event)) t)
      ((or (not key) (ui:dialog-open-p self)) (call-next-method))
      ((and (eq kind :shortcuts) (/= key 41))
       (input self (key-sequence key (or (third event) 0) (fourth event))) t)
      ((and (page self) (= key 41))
       (ui:handle-action self :dismiss nil) (ui:invalidate self) t)
      ((and panel (= key 41))
       (setf (pending-enter self) nil)
       (send self (tool panel (if (or (getf panel :composing) (getf panel :filtering))
                                  :clear :close))) t)
      ((and (eq kind :find) (member key '(81 82 75 78)))
       (unless (or (draft self) (zerop (getf panel :total 0)))
         (send self (tool panel (if (member key '(82 75)) :older :newer)
                          (if (member key '(75 78)) 6 1))))
       t)
      ((and (member kind '(:commands :entry :picker :help :board :navigator :review))
            (not (getf panel :composing)) (member key '(81 82 75 78)))
       (let ((next (+ (selected-index panel) (case key (81 1) (82 -1) (75 -6) (78 6)))))
         (when (and (null (draft self)) (getf panel :items))
           (send self (tool panel :choose (max 0 (min next (1- (length (getf panel :items)))))))))
       t)
      ((and (member key '(40 88)) (member kind '(:board :navigator))
            (not (editing-p panel)) (not (ui:focused self)))
       (send self (tool panel :open (selected-index panel))) t)
      (t (call-next-method)))))

(defun board-columns (&optional item)
  (let ((state (getf item :state)))
    (ui:row
     (list (ui:label (if item (getf item :name) "PANE")
                     :class (if item "subhead" "legend") :width :grow)
           (ui:label (if item (format nil "~A  /  ~A" (getf item :session) (getf item :group))
                         "SESSION / WINDOW")
                     :class (if item "hint" "legend") :width :grow)
           (ui:label (cond ((null item) "STATE") ((eq state :blocked) "Review") (t (state-label state)))
                     :class (if item (case state (:blocked "attention") (:working "active") (t "hint"))
                                "legend") :width 88))
     :gap 8 :height :grow :width :grow :align :center)))

(defun result-caption (panel item)
  (let ((name (getf item :name)) (key (getf item :key)))
    (case (getf panel :kind)
      (:navigator
       (ui:row (list (if (getf item :id) (icon :terminal)
                         (icon (if (getf item :folded) :right :down) :accent))
                     (ui:label name :width :grow :class (if (getf item :id) "hint" "accent subhead")))
               :height :grow :gap 6 :align :center :style (when (getf item :id) '(:padding-left 16))))
      (:find
       (ui:row (list (ui:label (princ-to-string (getf item :line)) :class "hint" :width 44)
                     (ui:label (string-left-trim " " name) :class "search-row" :width :grow))
               :height :grow :gap 4 :align :center))
      (:board
       (if (or (getf panel :composing) (getf panel :compact))
           (ui:column (list (ui:label name :class "subhead" :width :grow :height 16)
                            (ui:label (format nil "~A / ~A" (getf item :session) (getf item :group))
                                      :class "hint" :width :grow :height 15))
                      :height :grow :width :grow)
           (board-columns item)))
      (t (if key
             (ui:row (list (ui:label name :width :grow)
                           (ui:label key :class "accent"))
                     :align :center :height :grow :gap 6)
             name)))))

(defun result-row (panel item index)
  (let* ((name (getf item :name))
         (row (ui:button (result-caption panel item)
                         :class (if (= index (selected-index panel)) "nav current" "nav")
                         :accessible-name name :height (- (result-height panel) 2) :width :grow
                         :id (format nil "result/~D/~D" (getf panel :serial) index)
                         :disabled (getf panel :composing)
                         :on-activate :send :value (tool panel :choose index))))
    (if (and (eq :board (getf panel :kind)) (not (getf panel :composing)))
        (let ((picked (getf item :picked)))
          (ui:row
           (list (ui:button (if picked "✓" "") :id (format nil "mark/~D/~D" (getf panel :serial) index)
                            :accessible-name (format nil "~A ~A" (if picked "Unmark" "Mark") name)
                            :on-activate :send :value (tool panel :pick index)
                            :height 25 :width 27 :class (if picked "check current" "check"))
                 row)
           :height 34 :align :center :gap 5))
        row)))

(defun results (panel &optional (width :grow))
  (let ((items (coerce (getf panel :items) 'vector)))
    (ui:column
     (list
      (if (plusp (length items))
          (ui:list-view "results" (length items) (result-height panel)
                        (lambda (i) (result-row panel (aref items i) i)))
          (ui:label "No matches" :class "hint")))
     :class "results" :height :grow :width width)))

(defun article (self)
  (let* ((panel (panel self))
         (detail (or (getf panel :detail) (field self :context))))
    (ui:box
     (remove nil
       (append
        (list (when (getf detail :title)
                (ui:label (getf detail :title) :class "title" :height 38 :width :grow)))
        (loop for k in '(:key :text :example :activity :current :default)
              for value = (getf detail k)
              when value collect (ui:label (case k (:current (format nil "Current   ~A" value))
                                                (:default (format nil "Default   ~A" value))
                                                (t (princ-to-string value))) :width :grow :height nil
                                           :class (if (member k '(:key :example)) "mono accent" "copy")))
        (loop for line in (getf panel :lines)
              collect (ui:label line :width :grow :class "copy" :height nil))
        (loop for name in (getf detail :links) for i from 0
              collect (ui:button name :id (format nil "link/~D/~D" (getf panel :serial) i)
                                 :class "action accent" :width :grow :on-activate :send
                                 :value (tool panel :link i)))))
     :id "article" :class "details" :width :grow :height :grow)))

(defun tool-actions (panel)
  (let* ((kind (getf panel :kind)) (index (getf panel :selected))
         (item (when (and index (>= index 0)) (nth index (getf panel :items)))))
    (flet ((button (label action &optional index)
             (ui:button label :id (format nil "tool/~(~A~)/~D" action (getf panel :serial))
                        :class (if (member action '(:open :accept :review)) "primary" "action")
                        :on-activate :send :value (tool panel action index))))
      (ui:row
       (case kind
         (:confirm (list (button (or (getf panel :yes) "Confirm") :accept)))
         (:entry (list (when (getf panel :swap) (button (getf panel :swap) :swap))
                       (button "Save" :accept)))
         ((:commands :picker :find)
          (list (ui:label "↑ ↓   Select          Enter   Choose          Esc   Close" :class "hint" :width :grow)
                (when (or (getf panel :items) (getf panel :free))
                  (button (if (eq kind :commands) "Run command" "Choose") :accept))
                (when (getf panel :alternate) (button "Alternate" :alternate))))
         (:help (list (ui:label "↑ ↓   Select topic          Esc   Close" :class "hint" :width :grow)
                      (when (getf panel :back) (button "Previous topic" :back))))
         ((:navigator :inspector) (list (when (getf item :id) (button "Open pane" :open))
                                        (when (eq (or (getf item :state) (getf panel :state)) :blocked)
                                          (button "Review" :review))))
         (:dropdown (list (button "Previous" :previous) (button "Next" :next))))
       :height 36 :gap 6 :align :center :justify :end))))

(defmethod ui:handle-action ((self main) (verb (eql :erase-query)) event)
  (declare (ignore event))
  (setf (pending-enter self) nil (draft self) "" (refocus self) t)
  (ui:focus self nil)
  (update-query self))

(defun edit-field (self)
  (let* ((panel (panel self)) (text (or (draft self) (getf panel :query) ""))
         (searching (not (or (eq :entry (getf panel :kind)) (getf panel :composing)))))
    (ui:row
     (list (when searching (icon :search))
           (ui:text-field text :id "query" :on-commit :submit :width :grow :height 32 :class "query")
           (when searching
             (icon-button "erase-query" :close "Clear field" :erase-query
                          :disabled (zerop (length text)))))
     :class (when searching (if (equal (ui:focused self) "query") "field editing" "field")) :height 34 :align :center :width :grow :gap 4)))

(defun entry-view (self panel)
  (ui:column
   (list (ui:label (getf panel :title) :class "title" :height 32 :width :grow)
         (if (eq (getf panel :kind) :entry)
             (edit-field self)
             (ui:box (ui:label (first (getf panel :lines)) :class "copy" :width :grow :height nil)
                     :height :grow :width :grow :class "details"))
         (ui:row
          (list (ui:button (or (getf panel :no) "Cancel") :id "back" :on-activate :send :class "action"
                           :width 92 :value (tool panel :close))
                (ui:label "" :width :grow)
                (tool-actions panel))
          :height 36 :align :center))
   :height :grow :gap 14 :justify :center))

(defun prompt-editor (self panel)
  "Keep the recipients fixed while the author checks the whole message."
  (let ((message (or (draft self) (getf panel :query) ""))
        (targets (getf panel :items))
        (compact (< (nth-value 1 (ui:size self)) 460))
        (long (> (lisp-graphics/ui/metrics:measure
                  (lisp-graphics/ui/runtime:app-surface (ui:host self)) (or (draft self) (getf panel :query) "")
                  :size 15 :face "Sans")
                 (- (min 950 (ui:size self)) 208))))
    (ui:column
     (list
      (ui:row (list (ui:label (format nil "Prompt ~D pane~:P" (length targets))
                              :class "title" :width :grow)
                    (ui:button "Cancel" :id "back" :class "action" :on-activate :send
                               :value (tool panel :clear)))
              :height 36 :align :center)
      (ui:row
       (list (results panel (min 310 (floor (ui:size self) 3)))
             (if long
                 (ui:box (ui:label message :class "copy" :width :grow :height nil)
                         :id "message" :class "compose" :height :grow :width :grow)
                 (let ((context (field self :context)))
                   (ui:column
                    (list (ui:label (or (getf context :path) "Pane output")
                                    :height 28 :class "accent" :width :grow)
                          (transcript (getf context :lines)))
                    :height :grow :width :grow))))
       :height :grow :gap 8)
      (ui:row (list (edit-field self)
                    (ui:button "Send prompt" :id (format nil "tool/accept/~D" (getf panel :serial))
                               :disabled (or (null targets) (zerop (length message))
                                             (not (equal message (getf panel :query))))
                               :class "primary" :on-activate :send :width 128
                               :value (tool panel :accept)))
              :height 36 :align :center :gap 10))
     :height :grow :gap 8 :padding (if compact 6 16))))

(defun panel-title (panel)
  (ui:row (list (ui:label (getf panel :title) :class "title" :width :grow)
                (icon-button "back" :close "Close" :send :tone :text :value (tool panel :close)))
          :height 32 :align :center))

(defun filter-field (self title)
  (let* ((panel (panel self)) (query (getf panel :query)))
    (if (getf panel :filtering)
        (edit-field self)
        (ui:button (ui:row (list (icon :search)
                                 (ui:label (if (plusp (length query)) query title) :width :grow))
                           :height :grow :align :center :gap 7)
                   :accessible-name title :id "filter-panes" :class "palette"
                   :height 34 :width :grow :on-activate :send :value (tool panel :filter)))))

(defun panel-button (panel label action &key index (class "action") (width 112))
  (ui:button label :id (format nil "tool/~(~A~)/~D" action (getf panel :serial))
             :class class :width width :height 30 :on-activate :send :value (tool panel action index)))

(defun board-footer (panel compact)
  (let* ((index (selected-index panel)) (items (getf panel :items))
         (item (when (>= index 0) (nth index items)))
         (n (count-if (lambda (it) (getf it :picked)) items))
         (asking (and (zerop n) (eq (getf item :state) :blocked))))
    (ui:row
     (list (ui:label (cond (compact "") ((plusp n) (format nil "~D selected" n))
                           (t (format nil "~D pane~:P" (length items)))) :class "hint" :width :grow)
           (when (and item (not (getf panel :filtering)))
             (ui:menu "board-actions" (if compact "•••" "Actions")
                      (list* (list "Toggle output" :preview-output nil)
                             (loop for (label action) in
                                   '(("Pane details" :explain) ("Rename window or pane" :name)
                                     ("Rename session" :rename) ("New window here" :new-window)
                                     ("Oldest request" :waiting) ("Close pane…" :close-pane))
                                   collect (list label :send (tool panel action index))))
                      :class "action" :width (if compact 42 86) :height 30))
           (cond ((getf panel :filtering) (panel-button panel "Clear" :clear))
                 (item (panel-button panel "Open pane" :open :index index :width 106)))
           (cond ((getf panel :filtering) (panel-button panel "Done" :accept :class "primary"))
                 (item (panel-button panel (cond (asking "Review")
                                                 ((plusp n) (format nil "Prompt ~D" n))
                                                 (t "Prompt"))
                                     (if asking :review :compose)
                                     :index index :class "primary" :width (if compact 104 130)))))
     :height 32 :gap 9 :align :center)))

(defmethod ui:handle-action ((self main) (verb (eql :preview-output)) event)
  (declare (ignore event))
  (setf (board-preview self) (not (board-preview self)))
  (ui:scroll-to self "output" :end))

(defun output-preview (self)
  (let ((context (field self :context)))
    (ui:column (list (ui:label (or (getf context :path) "Select a pane to preview it")
                               :class "accent" :height 30 :width :grow)
                     (transcript (getf context :lines)))
               :class "source-pane" :width :grow :height :grow)))

(defun board-view (self panel)
  (let* ((compact (< (ui:size self) 610))
         (preview (and (board-preview self) (not compact)))
         (table (if (or compact preview) (list* :compact t panel) panel)))
    (ui:column
     (list (panel-title panel)
           (ui:row (list (filter-field self "Filter panes")
                         (panel-button panel (case (getf panel :sort)
                                               (:asking "Sort · Asking") (:name "Sort · Name")
                                               (t "Sort · Created")) :sort :width 118))
                   :height 34 :align :center :gap 10)
           (unless (getf table :compact)
             (ui:box (board-columns) :class "table-head" :height 25 :width :grow))
           (if preview
               (ui:row (list (results table 310) (output-preview self)) :gap 10 :height :grow)
               (results table))
           (board-footer panel compact))
     :height :grow :gap 8)))

(defun tool-view (self)
  (let* ((panel (panel self)) (kind (getf panel :kind)))
    (case kind
      (:board (if (getf panel :composing) (prompt-editor self panel) (board-view self panel)))
      ((:confirm :entry) (entry-view self panel))
      (t
       (ui:column
        (list (panel-title panel)
              (when (editing-p panel) (edit-field self))
              (case kind
                ((:help :commands :navigator)
                 (ui:row (list (results panel (min 358 (floor (* .39 (ui:size self)))))
                               (if (eq kind :navigator) (output-preview self) (article self)))
                         :gap 10 :height :grow))
                ((:inspector :note) (article self))
                (t (results panel)))
              (unless (and (eq kind :help) (not (getf panel :back))) (tool-actions panel)))
        :height :grow :gap 10)))))

(defun tool-overlay (self)
  "Keep the live terminal at its current dimensions while a tool is open."
  (let* ((panel (panel self)) (kind (getf panel :kind))
         (space (- (nth-value 1 (ui:size self)) 70 (if (failure self) 34 0)))
         (top (if (>= space 490) 82 8))
         (width (case kind (:board 950) ((:confirm :entry) 584) (t 870)))
         (height (case kind
                   (:board (if (or (board-preview self) (getf panel :composing)) 520
                               (min 564 (+ 180 (* 34 (max 2 (length (getf panel :items))))))))
                   (:entry 188) (:confirm 226) (:commands 400) (t 590))))
    (ui:column
     (list (ui:box nil :height top)
           (ui:box (tool-view self) :class "sheet" :id "sheet" :style '(:flex-direction "column")
                   :width (min width (- (ui:size self) 24)) :height (min height (- space top 8))))
     :class "veil" :align :center :width :grow :height :grow)))

(defun find-dock (self)
  "Search and scrollback share the same dock and leave the live output visible."
  (let* ((panel (panel self)) (total (getf panel :total 0)) (empty (zerop total))
         (searching (eq (getf panel :kind) :find)))
    (ui:column
     (list
      (ui:row (list (ui:label (if searching "Find in pane" "Scrollback") :class "section" :width :grow)
                    (icon-button "back" :close "Close" :send :class "action" :value (tool panel :close)))
              :height 34 :align :center)
      (if searching (edit-field self)
          (ui:label (or (getf panel :query) "") :class "hint" :width :grow))
      (ui:row
       (list (ui:label (if (and (not searching) empty) "Page"
                           (format nil "~D of ~D" (if empty 0 (1+ (getf panel :selected))) total))
                       :class "hint" :width :grow)
             (ui:button "↑" :id "older" :accessible-name "Older" :class "action" :width 32
                        :height 28 :disabled (and searching empty) :on-activate :send
                        :value (tool panel (if empty :page-up :older) 1))
             (ui:button "↓" :id "newer" :accessible-name "Newer" :class "action" :width 32
                        :height 28 :disabled (and searching empty) :on-activate :send
                        :value (tool panel (if empty :page-down :newer) 1)))
       :height 34 :gap 5 :align :center)
      (unless searching
        (ui:menu "history-options" "Selection"
                 (list (list "Mark top line" :send (tool panel :mark))
                       (list "Copy lines" :send (tool panel :copy)))
                 :class "action" :width :grow))
      (if searching (results panel) (ui:label "" :height :grow))
      (if searching
          (ui:button "Keep match" :id "keep-match" :class "primary" :width :grow :height 30
                     :disabled empty :on-activate :send :value (tool panel :accept))
          (ui:button "Live output" :id "live" :class "primary" :width :grow :height 30
                     :on-activate :send :value (tool panel :close))))
     :height :grow :width (find-width self)
     :gap 7 :class "search-dock")))
