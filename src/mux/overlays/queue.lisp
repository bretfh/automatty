;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)


(defclass screen-view (atty/ui:widget)
  ((screen :initarg :screen :reader view-screen)
   ;; An explicit origin shows a top-aligned viewport. Queue cards keep
   ;; their bottom-aligned tail of the latest output.
   (origin :initarg :origin :initform nil :reader screen-origin)))

(defun screen-view (screen &rest props)
  (apply #'make-instance 'screen-view :screen screen :expand 1 props))

(defmethod atty/ui:measure ((w screen-view) m aw ah)
           (declare (ignore m aw ah))
           (values 0 0))

(defmethod atty/ui:paint ((w screen-view) (m atty/cells:cells))
  (let* ((screen (view-screen w))
         (origin (screen-origin w))
         (x (or (car origin) 0))
         (y (or (cdr origin) (max 0 (- (tty:screen-height screen) (atty/ui:height w)))))
         (rows (min (atty/ui:height w) (- (tty:screen-height screen) y)))
         (into (+ (atty/ui:top w) (if origin 0 (- (atty/ui:height w) rows))))
         (cols (min (atty/ui:width w) (- (tty:screen-width screen) x)
                    (- (atty/cells:cells-cols m) (atty/ui:left w)))))
    (dotimes (i rows)
      (when (and (<= 0 (+ into i)) (< (+ into i) (atty/cells:cells-rows m)) (plusp cols))
        (let* ((src (tty:screen-row screen (+ y i)))
               (dst (svref (atty/cells:cells-grid m) (+ into i)))
               ;; A wide glyph in the last column would overwrite the edge.
               (n (if (= 2 (term:char-display-width (term:row-char src (+ x cols -1))))
                      (1- cols) cols)))
          (term:copy-span dst src (atty/ui:left w) x n))))
    (when origin
      (ground-blanks m (atty/ui:left w) into cols rows (pane-ground nil)))))

;;; What the queue reads about the panes.

(defun row-duration (row now)
  "How long ROW's pane has been what it is, now: what the server said, and the
time since it said it."
  (let ((for (getf row :for)))
    (and for (+ for (max 0 (- now (getf row :heard-at)))))))

(defun row-address (row)
  "A pane's address as a person says it: session:window.pane, or session:id
from a server that has no windows."
  (if (and (getf row :window) (getf row :at))
      (format nil "~A:~D.~D" (getf row :session) (getf row :window) (1+ (getf row :at)))
    (format nil "~A:~D" (getf row :session) (getf row :id))))

(defun row-path (row)
  "Where a pane is, as the queue and the drawer say it: session › window › pane."
  (let ((window (getf row :window))
        (wname (getf row :window-name))
        (pane (or (getf row :name) (getf row :says) (getf row :id))))
    (if window
        (format nil "~A › ~D~@[ ~A~] › ~A" (getf row :session) window
                (and wname (plusp (length wname)) wname) pane)
      (format nil "~A › ~A" (getf row :session) pane))))

(defun row-text (row)
  "What a filter is matched against: everything a person might type to mean it."
  (format nil "~A ~A ~A ~(~A~) ~@[~A~]" (row-address row) (getf row :says)
          (getf row :kind) (getf row :state)
          (getf (getf row :asks) :subject)))

(defun queue-search-text (row)
  "Include the pane path and the request details when filtering questions."
  (format nil "~A ~A ~{~A~^ ~}" (row-text row) (row-path row) (getf (getf row :asks) :detail)))

(defun log-actor-text (watcher actor)
  "WHO from a log, as this watcher would say it: ◆ here, ⌨ ttys051, ⌁ todo:1.2,
$ cli."
  (format-actor actor watcher))

;;; The queue.

(defstruct (queue (:constructor %make-queue))
           (index 0 :type fixnum)
           (query "" :type string)
           (filtering nil)
           (order :oldest)                       ; :oldest or :name
           (every t)                             ; every session, or this one
           (showing-recent t)                    ; whether what was answered lately is shown
           (laid nil))

(defun queue-rows (q watcher)
  "Every pane that is asking something, the one waiting longest first or by
name as the sort says, in every session or this one, and only those the
filter matches."
  (let* ((now (now-ms))
         (blocked (remove-if-not (lambda (r) (and (getf r :known) (eq :blocked (getf r :state))
                                                  (or (queue-every q)
                                                      (equal (getf r :session) (watcher-session-name watcher)))))
                                 (pane-rows-of watcher)))
         (sorted (if (eq :name (queue-order q))
                     (sort blocked #'string< :key #'row-path)
                   (sort blocked #'> :key (lambda (r) (or (row-duration r now) 0))))))
    (if (plusp (length (queue-query q)))
        (matches (queue-query q) sorted #'queue-search-text)
      sorted)))

(defun queue-chosen (q watcher)
  (nth (queue-index q) (queue-rows q watcher)))

(defun option-labels (row options selected)
  "The answers as key caps: a click on one is that answer to ROW's pane."
  (declare (ignore selected))
  (loop :for (n text) :in options
        :append (list (keycap n text :runs (list :answer (getf row :session) (getf row :id) n (getf row :question-id)))
                      (atty/ui:label " "))))

(defun queue-item (watcher row now i selected)
  "One question as three rows with a gutter: where it is, how long it has
waited, who else is looking at it and what it asks; the detail; the answers.
The whole of it is a button that picks it."
  (let* ((asks (getf row :asks))
         (looking (other-clients-at watcher (getf row :session) (getf row :window))))
    (bar-button (list :pick i)
                (atty/ui:column :align :stretch
                                (gutter-row (if selected "▶" "")
                                            (atty/ui:row :spacing 0
                                                         (atty/ui:label (row-path row) :face :strong)
                                                         (atty/ui:label (format nil "  ~A" (or (getf row :kind) "")) :face :quiet)
                                                         (atty/ui:label (format nil "   ▲ ~A" (format-duration (row-duration row now)))
                                                                        :face :state-blocked-strong)
                                                         (atty/ui:label (format nil "   ~A" (or (getf asks :subject) "asking something")) :face :strong)
                                                         (atty/ui:label (if looking
                                                                            (format nil "   ⌨ ~{~A~^, ~} looking"
                                                                                    (mapcar (lambda (c) (format-tty (second c) (first c))) looking))
                                                                          "")
                                                                        :face :client))
                                            :selected selected)
                                (gutter-row "" (atty/ui:label (format nil "  ~A" (or (first (getf asks :detail)) (getf asks :question) "")))
                                            :selected selected)
                                (gutter-row "" (apply #'atty/ui:row :spacing 0 (atty/ui:label " ")
                                                      (option-labels row (getf asks :options) selected))
                                            :selected selected)
                                (atty/ui:label "")))))

(defun recent-line (watcher entry)
  (destructuring-bind (session id age actor verb summary outcome &optional clock) entry
                      (declare (ignore clock))
                      (gutter-row (atty/ui:label (if (eq outcome t) "✓ " "✗ ") :face (if (eq outcome t) :state-idle :error))
                                  (atty/ui:row :spacing 0
                                               (atty/ui:label (format nil "~24A" (or (let ((row (pane-row-of watcher session id)))
                                                                                       (and row (row-path row)))
                                                                                     (format nil "~A:~D" session id)))
                                                              :face :quiet)
                                               (atty/ui:label (format nil "~(~A~) ~A" verb (truncate-string (or summary "") 30)))
                                               (atty/ui:label (if (eq outcome t) "   " "   refused   ") :face :error)
                                               (actor-label actor watcher :pad 18)
                                               (atty/ui:label (format nil "  ~A ago" (format-duration age)) :face :quiet)))))

(defun queue-preview (watcher row)
  (let ((screen (and row (pane-screen-of watcher (row-key row)))))
    (atty/ui:column :align :stretch :expand 1
                    (band (list (atty/ui:label (if row (format nil " ~A" (row-path row)) "") :face :quiet)
                                (atty/ui:label (if row " · as it is now" "") :face :quiet))
                          nil)
                    (if screen
                        (screen-view screen)
                      (atty/ui:label (if row " waiting for its screen" "") :face :quiet)))))

(defun nothing-waiting (watcher)
  "The whole of needs you when nothing does: one card in the middle, and the
last thing answered, when there was one."
  (let ((last (first (recent-of watcher))))
    (atty/ui:center
     (card (atty/ui:label " ○ nothing needs you " :face :state-idle) nil
           (list (atty/ui:label "")
                 (atty/ui:label (if last
                                    (destructuring-bind (session id age actor verb summary &rest more) last
                                                        (declare (ignore actor more))
                                                        (format nil "  last answered ~A ago: ~A, ~(~A~) ~A  "
                                                                (format-duration age)
                                                                (let ((row (pane-row-of watcher session id)))
                                                                  (if row (row-path row) (format nil "~A:~D" session id)))
                                                                verb (truncate-string (or summary "") 30)))
                                  "  nothing has been asked lately  ")
                                :face :quiet)
                 (atty/ui:label ""))))))

(defparameter +question-rows+ 4 "How many rows one question takes on the list.")

(defun queue-window (q watcher rows)
  "Which questions fit: the first shown and how many, the chosen one among them."
  (let* ((recent (if (and (queue-showing-recent q) (recent-of watcher))
                     (1+ (length (recent-of watcher)))
                   0))
         (room (max +question-rows+ (- (watcher-rows watcher) (chrome-top watcher (watcher-rows watcher))
                                       (chrome-bottom watcher) 5 recent)))
         (most (max 1 (floor room +question-rows+)))
         (from (max 0 (min (- (length rows) most) (- (queue-index q) (floor most 2))))))
    (values from most)))

(defun queue-tree (q watcher)
  (let* ((now (now-ms))
         (rows (queue-rows q watcher))
         (chosen (nth (queue-index q) rows))
         (oldest (and rows (row-duration (first rows) now))))
    (overlay-tree
     :title "needs you"
     :path (atty/ui:label (format nil "~D waiting~@[ · oldest ~A~]" (length rows) (and oldest (format-duration oldest)))
                          :face :quiet)
     :toolbar (toolbar (selector "sort" (if (eq :name (queue-order q)) "by name" "oldest first") :runs '(:sort) :key "s")
                       (toggle "every session" (queue-every q) :runs '(:toggle :every) :key "a")
                       (toggle "answered lately" (queue-showing-recent q) :runs '(:toggle :lately) :key "l")
                       :right
                       (keycap "↵" "go" :runs "queue goto")
                       (keycap "e" "why" :runs "queue explain")
                       (keycap "r" "read" :runs "queue read")
                       (keycap "p" "prompt" :runs "queue prompt"))
     :body (if (and (null rows) (not (and (queue-showing-recent q) (recent-of watcher))))
               (nothing-waiting watcher)
             (multiple-value-bind (from most) (queue-window q watcher rows)
                                  (apply #'atty/ui:row
                                         :align :stretch :expand 1 :spacing 0
                                         (remove nil
                                                 (list
                                                  (apply #'atty/ui:column :align :stretch :expand 3
                                                         (append
                                                          (list (atty/ui:label ""))
                                                          (if rows
                                                              (loop :for row :in (subseq rows from (min (length rows) (+ from most)))
                                                                    :for i :from from
                                                                    :collect (queue-item watcher row now i (= i (queue-index q))))
                                                            (list (atty/ui:label "   nothing needs you" :face :quiet)
                                                                  (atty/ui:label "")))
                                                          (when (and (queue-showing-recent q) (recent-of watcher))
                                                            (cons (section "answered lately")
                                                                  (mapcar (lambda (e) (recent-line watcher e)) (recent-of watcher))))
                                                          (list (atty/ui:gap :expand 1))))
                                                  ;; a rail only when there is more than fits, and
                                                  ;; the preview only when there is something to show
                                                  (and (> (length rows) most) (rail from most (length rows)))
                                                  (and chosen (atty/ui:rule :upright t :face :card))
                                                  (and chosen (queue-preview watcher chosen)))))))
     :hints (hints 'queue-mode "↑↓" "choose" "1-9" "answer in place"
                   'queue-goto "go there" 'queue-explain "why it thinks so" 'queue-read "read"
                   'queue-prompt "prompt instead" 'queue-filter "filter"))))

(defmethod overlay-field ((q queue))
           (when (queue-filtering q)
             (list "filter" (queue-query q)
                   (atty/ui:row :spacing 0 (hint "↵" "keep" :runs "queue accept filter")
                                (hint "Esc" "clear" :runs "queue clear filter")))))

(defmethod draw-overlay ((q queue) screen)
           (let ((watcher *client*))
             (setf (queue-index q) (max 0 (min (queue-index q)
                                               (1- (length (queue-rows q watcher))))))
             (setf (queue-laid q) (draw-overlay-tree (queue-tree q watcher) watcher screen))))

(defmethod overlay-laid-tree ((q queue)) (queue-laid q))

(atty/mode:define-mode queue-mode ())

;;; Typing a filter is its own mode, so every letter is the filter's while it is
;;; being typed rather than the command it would be otherwise.
(atty/mode:define-mode queue-filter-mode ())

(defmethod mode-of ((q queue))
           (if (queue-filtering q) 'queue-filter-mode 'queue-mode))

(defmethod overlay-ticks-p ((q queue)) t)
(defmethod overlay-shows-panes-p ((q queue)) t)
(defmethod overlay-name ((q queue)) "needs you")
(defmethod close-overlay ((q queue) watcher) (close-queue q watcher))

(defun current-queue ()
  (let ((it (first (watcher-overlays *client*))))
    (when (typep it 'queue) it)))

(defmethod overlay-unbound-key ((q queue) chord watcher)
           "A digit answers the one picked with that number. While filtering, what is
typed is the filter."
           (let ((said (atty/mode:self-inserting chord)))
             (when said
               (cond
                ((queue-filtering q)
                 (setf (queue-query q) (concatenate 'string (queue-query q) said)
                       (queue-index q) 0
                       (watcher-behind watcher) t))
                ((and (= 1 (length said)) (digit-char-p (char said 0))
                      (plusp (digit-char-p (char said 0))))
                 (let ((*client* watcher))
                   (queue-answer (digit-char-p (char said 0))))))
               t)))

(defun queue-answer (n)
  (let* ((q (current-queue))
         (row (and q (queue-chosen q *client*))))
    (when row
      (answer-pane (here-server) *client* (getf row :session) (getf row :id) n nil (getf row :question-id)))))

(defun close-queue (q watcher)
  (pop-overlay watcher q))

(defcommand (queue-next :unlisted) ()
            (let ((q (current-queue)))
              (when q (setf (queue-index q) (1+ (queue-index q))))))

(defcommand (queue-previous :unlisted) ()
            (let ((q (current-queue)))
              (when q (setf (queue-index q) (max 0 (1- (queue-index q)))))))

(defcommand (queue-goto :unlisted) ()
            (let* ((q (current-queue))
                   (row (and q (queue-chosen q *client*))))
              (when q
                (close-queue q *client*)
                (when row
                  (focus-pane (here-server) *client* (getf row :session) (getf row :id))))))

(defcommand (queue-read :unlisted) ()
            (let* ((q (current-queue))
                   (row (and q (queue-chosen q *client*))))
              (when row
                (show-pane-text (here-server) *client* (getf row :session) (getf row :id)))))

(defcommand (queue-prompt :unlisted) ()
            (let* ((q (current-queue))
                   (row (and q (queue-chosen q *client*))))
              (when row
                (let ((session (getf row :session))
                      (id (getf row :id)))
                  (open-prompt *client* (format nil "prompt ~A:~D" session id)
                               (list "it is asking something; a prompt is refused until it is answered")
                               :free t
                               :chose (lambda (typed w)
                                        (when (plusp (length typed))
                                          (prompt-named w session id typed))))))))

(defcommand (queue-filter :unlisted) ()
            (let ((q (current-queue)))
              (when q
                (setf (queue-filtering q) t)
                (update-mode *client*))))

(defcommand (queue-delete-backward :unlisted) ()
            (let ((q (current-queue)))
              (when (and q (queue-filtering q))
                (let ((s (queue-query q)))
                  (setf (queue-query q) (subseq s 0 (max 0 (1- (length s)))))))))

(defcommand (queue-explain :unlisted) ()
            "go to the one picked and open the drawer on it"
            (queue-goto)
            (explain-pane))

(defcommand (queue-sort :unlisted) ()
            "the questions oldest first, or by where they are"
            (let ((q (current-queue)))
              (when q (setf (queue-order q) (if (eq :name (queue-order q)) :oldest :name)))))

(defcommand (queue-all-sessions :unlisted) ()
            "every session's questions, or this one's"
            (let ((q (current-queue)))
              (when q (setf (queue-every q) (not (queue-every q)) (queue-index q) 0))))

(defcommand (queue-recent :unlisted) ()
            "what was answered lately shown under the questions, or not"
            (let ((q (current-queue)))
              (when q (setf (queue-showing-recent q) (not (queue-showing-recent q))))))

(defcommand (queue-click :unlisted) ()
            "a click on a question picks it; on an answer, answers; on a control, does
what it says"
            (let* ((q (current-queue))
                   (hit (and q (queue-laid q) *mouse-position*
                             (button-at (queue-laid q) (cdr *mouse-position*) (car *mouse-position*)))))
              (when hit
                (let ((runs (bar-button-runs hit)))
                  (case (and (consp runs) (first runs))
                        (:pick (setf (queue-index q) (second runs) (watcher-behind *client*) t))
                        (:answer (destructuring-bind (session id n &optional question) (rest runs)
                                   (answer-pane (here-server) *client* session id n nil question)))
                        (:sort (queue-sort))
                        (:toggle (ecase (second runs) (:every (queue-all-sessions)) (:lately (queue-recent))))
                        (:filter (queue-filter))
                        (t (handle-button q runs *client*)))))))

(defcommand (queue-ignore :unlisted) () nil)

(defcommand (queue-close :unlisted) ()
            (let ((q (current-queue)))
              (when q (close-queue q *client*))))

(defcommand (queue-accept-filter :unlisted) ()
            (let ((q (current-queue)))
              (when q
                (setf (queue-filtering q) nil)
                (update-mode *client*))))

(defcommand (queue-clear-filter :unlisted) ()
            (let ((q (current-queue)))
              (when q
                (setf (queue-filtering q) nil
                      (queue-query q) "")
                (update-mode *client*))))

(atty/mode:define-key 'queue-mode "Down"   #'queue-next)
(atty/mode:define-key 'queue-mode "C-n"    #'queue-next)
(atty/mode:define-key 'queue-mode "Up"     #'queue-previous)
(atty/mode:define-key 'queue-mode "C-p"    #'queue-previous)
(atty/mode:define-key 'queue-mode "RET"    #'queue-goto)
(atty/mode:define-key 'queue-mode "r"      #'queue-read)
(atty/mode:define-key 'queue-mode "p"      #'queue-prompt)
(atty/mode:define-key 'queue-mode "/"      #'queue-filter)
(atty/mode:define-key 'queue-mode "Escape" #'queue-close)
(atty/mode:define-key 'queue-mode "C-g"    #'queue-close)
(atty/mode:define-key 'queue-mode "e"      #'queue-explain)
(atty/mode:define-key 'queue-mode "s"      #'queue-sort)
(atty/mode:define-key 'queue-mode "a"      #'queue-all-sessions)
(atty/mode:define-key 'queue-mode "l"      #'queue-recent)
(atty/mode:define-key 'queue-mode "?"      "describe mode")
(atty/mode:define-key 'queue-mode "mouse-1" #'queue-click)
(atty/mode:define-key 'queue-mode "mouse-1-up" #'queue-ignore)
(atty/mode:define-key 'queue-mode "wheel-up"   #'queue-previous)
(atty/mode:define-key 'queue-mode "wheel-down" #'queue-next)
(atty/mode:define-key 'queue-filter-mode "mouse-1" #'field-click)

(atty/mode:define-key 'queue-filter-mode "RET"    #'queue-accept-filter)
(atty/mode:define-key 'queue-filter-mode "DEL"    #'queue-delete-backward)
(atty/mode:define-key 'queue-filter-mode "Escape" #'queue-clear-filter)
(atty/mode:define-key 'queue-filter-mode "C-g"    #'queue-clear-filter)

(defcommand (show-queue :group agents) ()
            "review unanswered questions on this server, oldest first"
            (if (or +desk+ (watcher-desktop *client*)) (open-review *client*) (push-overlay *client* (%make-queue))))
