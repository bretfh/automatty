;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

;;; Keep the queue's ordering, filters and agent verbs. In the desk a
;;; choice belongs to one observed question, never to a row number.
(defstruct (review (:include queue (showing-recent nil)))
  key staged visible)

(atty/mode:define-mode review-mode ())
(defmethod mode-of ((q review)) (if (queue-filtering q) 'queue-filter-mode 'review-mode))
(defmethod overlay-name ((q review)) "Review queue")

(defun review-token (row)
  (when row (list (row-key row) (getf row :turn) (getf row :asks) (getf row :question-id))))

(defun review-sync (q rows)
  (let* ((index (or (position (review-key q) rows :key #'row-key :test #'equal)
                    (max 0 (min (queue-index q) (1- (length rows))))))
         (row (nth index rows)))
    (setf (queue-index q) index (review-key q) (and row (row-key row)))
    (unless (equal (car (review-staged q)) (review-token row))
      (setf (review-staged q) nil))
    row))

(defun open-review (watcher &optional key)
  (let ((q (make-review :key key)))
    (review-sync q (queue-rows q watcher))
    (push-overlay watcher q)))

(defun review-pick (q row)
  (setf (review-key q) (and row (row-key row))
        (review-staged q) nil)
  (review-sync q (queue-rows q *client*)))

(defun review-step (delta)
  (let* ((q (current-queue)) (rows (queue-rows q *client*)))
    (review-sync q rows)
    (review-pick q (nth (max 0 (min (1- (length rows)) (+ delta (queue-index q)))) rows))))

(defun endpoint-text (text)
  (remove-if (lambda (c) (or (< (char-code c) 32) (<= 127 (char-code c) 159))) text))

(defun review-details (pane)
  (let ((asks (getf pane :asks)))
    (append (remove-duplicates (remove nil (list (getf asks :subject) (getf asks :question)))
                               :test #'equal)
            (getf asks :detail))))

(defun review-line-fits-p (text space)
  ;; Keep the conservative source-length check as well as the rendered width.
  (and (<= (length text) space) (<= (atty/cells:columns-of text) space)
       (equal text (endpoint-text text))))

(defun review-display (row)
  (list (review-token row) (watcher-cols *client*) (watcher-rows *client*)))

(defun review-stage (q row n)
  (when (and row (equal (review-visible q) (review-display row)) (assoc n (getf (getf row :asks) :options))
             (equal (review-key q) (row-key row)))
    (setf (review-staged q) (cons (review-token row) n))))

(defmethod overlay-unbound-key ((q review) chord watcher)
  (if (queue-filtering q)
      (call-next-method)
      (let ((said (atty/mode:self-inserting chord)))
        (when (and said (= 1 (length said)) (digit-char-p (char said 0)))
          (review-stage q (review-sync q (queue-rows q watcher)) (digit-char-p (char said 0)))
          t))))

(defcommand (review-send :unlisted) ()
  (let* ((q (current-queue))
         (row (review-sync q (queue-rows q *client*)))
         (choice (shiftf (review-staged q) nil)))
    (when (and choice row (equal (review-visible q) (review-display row)))
      (answer-pane (here-server) *client* (getf row :session) (getf row :id)
                   (cdr choice) nil (rest (car choice))))))

(defcommand (review-open :unlisted) ()
  (let* ((q (current-queue)) (row (review-sync q (queue-rows q *client*))))
    (when row
      (queue-close)
      (leave-desk-views *client*)
      (focus-pane (here-server) *client* (getf row :session) (getf row :id)))))

(defcommand (review-next :unlisted) () (review-step 1))
(defcommand (review-click :unlisted) () (desk-overlay-click (current-queue)))
(defcommand (review-previous :unlisted) () (review-step -1))
(defcommand (review-filter :unlisted) ()
  (setf (review-staged (current-queue)) nil)
  (queue-filter))

(defun review-option (q row option width)
  (destructuring-bind (n text) option
    (let ((selected (eql n (cdr (review-staged q)))))
      (bar-button (lambda () (review-stage q row n))
                  (slot (format nil "   ~A   ~D   ~A" (if selected "●" "○") n text) width
                        :face (if selected :ws-active :default))))))

(defun review-options-that-fit (row width height)
  "Never offer a decision without the complete question and all its choices."
  (let* ((asks (getf row :asks))
         (lines (review-details row))
         (choices (getf asks :options)))
    (and (not (getf asks :inspect-pane))
         (<= (+ 5 (length choices) (length lines)) height)
         (review-line-fits-p (row-path row) (- width 2))
         (every (lambda (line) (review-line-fits-p line (- width 2))) lines)
         (loop for (n label) in choices
               always (review-line-fits-p (format nil "   ○   ~D   ~A" n label) width))
         choices)))

(defun review-controls (q row width height)
  (let* ((asks (getf row :asks))
         (choices (getf asks :options))
         (lines (review-details row))
         (options (review-options-that-fit row width height))
         (choice (and options (review-staged q)))
         (room (max 0 (- height 5 (length options)))))
    ;; Only the complete, currently drawn request can arm a digit or a click.
    (when options (setf (review-visible q) (review-display row)))
    (apply #'atty/ui:column :align :stretch :background-color (bar-face :bg)
           (append
            (list (atty/ui:label " ")
                  (slot (format nil "  ~A" (row-path row)) width :face :strong-accent))
            (loop for line in lines repeat room
                  collect (slot (format nil "  ~A" line) width :face :strong))
            (list (atty/ui:label " "))
            (if options
                (loop for option in options collect (review-option q row option width))
                (list (bar-button "review open" (slot (cond ((getf asks :inspect-pane) "  o Open pane to inspect edit")
                                                             (choices "  o Open pane · request clipped")
                                                             (t "  o Open pane to respond"))
                                                       width :face :key-hint))))
            (list (atty/ui:label " ")
                  (cond (choice
                         (bar-button (lambda ()
                                       (when (equal choice (review-staged q)) (review-send)))
                                     (slot (format nil "  ↵ Send ~D · ~A" (cdr choice)
                                                   (second (assoc (cdr choice) options)))
                                           width :face :chip-blocked)))
                        (options (slot "  Select an answer to enable Send" width :face :quiet))
                        (t (atty/ui:label ""))))))))

(defun review-ticket (q row width active)
  (let* ((asks (getf row :asks))
         (subject (or (first (getf asks :detail)) (getf asks :subject)
                      (getf asks :question) "Open pane to respond"))
         (age (format-duration (row-duration row (now-ms)))))
    (bar-button
     (lambda () (review-pick q row))
     (atty/ui:column :align :stretch :spacing 0
       (slot (format nil " ~A ~A" (if active "▶" " ") (row-path row)) width
             :face (if active :ws-active :strong))
       (slot (format nil "   ~A" subject) width :face (if active :ws-active :default))
       (slot (format nil "   ~A  ·  ~A" (or (getf row :kind) "agent") age) width
             :face (if active :ws-active :quiet))))))

(defun review-inbox (q rows width height)
  (let* ((room (max 1 (floor (1- height) 3)))
         (first (* room (floor (queue-index q) room))))
    (apply #'atty/ui:column :align :stretch :spacing 0 :background-color (bar-face :bg-well)
           (slot (format nil "  ~D waiting · ~A" (length rows)
                         (if (eq (queue-order q) :name) "by name" "oldest first"))
                 width :face :strong-accent)
           (loop for row in (nthcdr first rows) repeat room for i from first
                 collect (review-ticket q row width (= i (queue-index q)))))))

(defun review-workspace (q watcher rows row width height)
  "The list selects a pane. Its live screen and staged decision share the right side."
  (let* ((rail (min 38 (floor width 3)))
         (right (- width rail 1))
         (asks (getf row :asks))
         (controls (min (- height 5)
                        (+ 5 (length (getf asks :options)) (length (review-details row))))))
    (atty/ui:row :spacing 0 :align :stretch :expand 1
      (review-inbox q rows rail height)
      (atty/ui:rule :upright t :face :card)
      (atty/ui:column :spacing 0 :align :stretch :expand 1
        (queue-preview watcher row)
        (atty/ui:rule :face :card)
        (review-controls q row right controls)))))

(defun review-wide-p (row width height)
  (and row (>= width 94) (>= height (+ 14 (length (getf (getf row :asks) :options))))))

(defun review-tree (q watcher width height)
  (let* ((rows (queue-rows q watcher))
         (row (review-sync q rows))
         (many (rest rows))
         (count (length rows))
         (body (- height 2)))
    (overlay-tree
     :title "Review queue"
     :path (when row
             (atty/ui:label (format nil "~D of ~D  ·  ~A"
                                    (1+ (queue-index q)) count
                                    (format-duration (row-duration row (now-ms))))
                            :face :quiet))
     :right (when row (keycap "o" "Open pane" :runs "review open"))
     :body (cond ((not row)
                  (atty/ui:center
                   (if (plusp (length (queue-query q)))
                       (bar-button "queue clear filter" (atty/ui:label " No matches · Clear filter " :face :key-hint))
                       (bar-button :close (atty/ui:label " ✓  nothing needs you   ·   Back to terminal "
                                                         :face :state-idle)))))
                 ((or (< body (+ 6 (length (getf (getf row :asks) :options)))) (< width 30))
                  (atty/ui:center (keycap "o" "Open pane" :runs "review open")))
                 ((review-wide-p row width height)
                  (review-workspace q watcher rows row width body))
                 (t (review-controls q row width body)))
     :keys nil
     :hints (atty/ui:row :spacing 0
                         (when many (hint "↑" "Prev" :runs "review previous"))
                         (when many (hint "↓" "Next" :runs "review next"))
                         (when (and many (> width 75)) (hint "s" "Sort" :runs "queue sort"))
                         (when row (hint "r" "Read" :runs "queue read"))
                         (when (or many (plusp (length (queue-query q))))
                           (hint "/" "Filter" :runs "review filter"))
                         (when (or many (not (queue-every q)))
                           (hint "a" (if (queue-every q) "All" "Here") :runs "queue all sessions"))))))

(defmethod draw-overlay ((q review) screen)
  ;; Keep the working terminal in place. This is an overlay on a copy of
  ;; its cells, so opening or dismissing a question cannot resize the PTY.
  (let* ((rows (tty:screen-height screen))
         (cols (tty:screen-width screen))
         (top (chrome-top *client* rows))
         (left (min cols (chrome-left *client*)))
         (height (max 0 (- rows top (chrome-bottom *client*))))
         (width (max 0 (- cols left)))
         (row (review-sync q (queue-rows q *client*)))
         (asks (getf row :asks))
         (w (min width 72))
         (h (min height (if row (+ 9 (length (getf asks :options)) (length (review-details row))) 8)))
         (x (+ left (floor (- width w) 2)))
         (y (+ top (floor (- height h) 2))))
    (setf (review-visible q) nil)
    (if (or (review-wide-p row width height) (< w 34) (< h 8))
        (setf (queue-laid q) (draw-overlay-tree (review-tree q *client* width height) *client* screen))
        (let ((tree (atty/ui:framed (review-tree q *client* (- w 2) (- h 2)) :face :card-cursor))
              (grid (tty:screen-grid screen)))
          ;; Change the copied frame's face pointers only. Keep the live
          ;; rows and their shared terminal attributes untouched.
          (let ((muted (term:make-face :fg (bar-face :border) :bg (bar-face :bg-well))))
            (loop for line from top below (+ top height)
                  do (fill (term:row-faces (svref grid line)) muted :start left)))
          (atty/cells:fill-rect (atty/cells:make-cells grid cols rows) x y w h
                                (term:make-face :bg (bar-face :bg)))
          (atty/cells:draw tree grid (+ x w) (+ y h) :left x :top y)
          (setf (tty:screen-cursor-visible screen) nil
                (queue-laid q) tree)))
    (unless (review-visible q) (setf (review-staged q) nil))))

(atty/mode:define-key 'review-mode "Down" #'review-next)
(atty/mode:define-key 'review-mode "Up" #'review-previous)
(atty/mode:define-key 'review-mode "wheel-up" #'review-previous)
(atty/mode:define-key 'review-mode "wheel-down" #'review-next)
(atty/mode:define-key 'review-mode "RET" #'review-send)
(atty/mode:define-key 'review-mode "o" #'review-open)
(atty/mode:define-key 'review-mode "r" #'queue-read)
(atty/mode:define-key 'review-mode "p" #'queue-prompt)
(atty/mode:define-key 'review-mode "/" #'review-filter)
(atty/mode:define-key 'review-mode "s" #'queue-sort)
(atty/mode:define-key 'review-mode "a" #'queue-all-sessions)
(atty/mode:define-key 'review-mode "Escape" #'queue-close)
(atty/mode:define-key 'review-mode "C-g" #'queue-close)
(atty/mode:define-key 'review-mode "?" "describe mode")
(atty/mode:define-key 'review-mode "mouse-1" #'review-click)
(atty/mode:define-key 'review-mode "mouse-1-up" #'queue-ignore)

(defun desktop-review (watcher)
  "Give the desktop the same complete request the review queue can show.
Keep the turn, question identity and pane key on the server."
  (let* ((*client* watcher)
         (q (current-queue))
         (rows (and (typep q 'review) (eq (watcher-mode watcher) 'review-mode)
                    (queue-rows q watcher)))
         (row (when rows (review-sync q rows)))
         (ticket (and row (equal (review-visible q) (review-display row))
                      (list q (review-visible q) (cdr (review-staged q)) (row-path row)))))
    (unless (equal ticket (watcher-desktop-ticket watcher))
      (incf (watcher-desktop-serial watcher))
      (setf (watcher-desktop-ticket watcher) ticket))
    (when ticket
      (list :serial (watcher-desktop-serial watcher)
            :path (row-path row) :lines (review-details row)
            :position (1+ (queue-index q)) :total (length rows)
            :selected (cdr (review-staged q))
            :choices (loop for (id label) in (getf (getf row :asks) :options)
                           collect (list :id id :label label))))))

(define-message-handler (:desktop-review :session) (serial action)
  ;; A click may arrive after the request changed, even on the same pane.
  (let ((*client* watcher))
    (when (and (watcher-desktop watcher) (desktop-review watcher)
               (eql serial (watcher-desktop-serial watcher)))
      (let ((q (current-queue)))
        (case action
          (:open (review-open))
          (:close (queue-close))
          (:next (review-next))
          (:previous (review-previous))
          (:send (review-send))
          (otherwise
           (when (integerp action)
             (review-stage q (review-sync q (queue-rows q watcher)) action))))))))
