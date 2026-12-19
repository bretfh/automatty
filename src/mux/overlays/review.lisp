;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

;;; Keep the queue's ordering, filters and agent verbs. In the desk a
;;; choice belongs to one observed question, never to a row number.
(defstruct (review (:include queue (showing-recent nil)))
  key staged)

(atty/mode:define-mode review-mode ())
(defmethod mode-of ((q review)) (if (queue-filtering q) 'queue-filter-mode 'review-mode))
(defmethod overlay-name ((q review)) "Review queue")

(defun review-token (row)
  (when row (list (row-key row) (getf row :turn) (getf row :asks))))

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

(defun review-stage (q row n)
  (when (and row (assoc n (getf (getf row :asks) :options))
             (equal (review-key q) (row-key row)))
    (setf (review-staged q) (cons (review-token row) n))))

(defmethod overlay-unbound-key ((q review) chord watcher)
  (if (queue-filtering q)
      (call-next-method)
      (let ((said (atty/mode:self-inserting chord)))
        (when (and said (= 1 (length said)) (digit-char-p (char said 0)))
          (review-stage q (queue-chosen q watcher) (digit-char-p (char said 0)))
          t))))

(defcommand (review-send :unlisted) ()
  (let* ((q (current-queue))
         (row (review-sync q (queue-rows q *client*)))
         (choice (shiftf (review-staged q) nil)))
    (when (and choice row)
      (answer-pane (here-server) *client* (getf row :session) (getf row :id)
                   (cdr choice) nil (rest (car choice))))))

(defcommand (review-open :unlisted) ()
  (let* ((q (current-queue)) (row (review-sync q (queue-rows q *client*))))
    (when row
      (queue-close)
      (when (current-navigator) (navigator-close))
      (focus-pane (here-server) *client* (getf row :session) (getf row :id)))))

(defcommand (review-next :unlisted) () (review-step 1))
(defcommand (review-click :unlisted) () (desk-overlay-click (current-queue)))
(defcommand (review-previous :unlisted) () (review-step -1))
(defcommand (review-filter :unlisted) ()
  (setf (review-staged (current-queue)) nil)
  (queue-filter))

(defun review-ticket (q row width)
  (let ((selected (equal (row-key row) (review-key q))))
    (bar-button
     (lambda () (review-pick q row))
     (atty/ui:column :align :stretch :background-color (bar-face (if selected :bg-active :bg-dim))
                     (slot (format nil " ~A ~A" (if selected "◆" " ") (row-path row))
                           width :face (if selected :strong :quiet))
                     (slot (format nil "   ~A  ~A" (format-duration (row-duration row (now-ms)))
                                   (or (getf (getf row :asks) :subject) "Waiting for input"))
                           width :face (if selected :state-blocked-strong :default))))))

(defun review-tickets (q rows width)
  (let* ((count (min (length rows) (max 1 (floor width 33))))
         (start (max 0 (min (- (length rows) count) (- (queue-index q) (floor count 2))))))
    (apply #'atty/ui:row :spacing 1
           (loop :for row :in (nthcdr start rows) :repeat count
                 :collect (review-ticket q row (floor (- width (1- count)) count))))))

(defun review-option (q row option width)
  (destructuring-bind (n text) option
    (let ((selected (eql n (cdr (review-staged q)))))
      (bar-button (lambda () (review-stage q row n))
                  (slot (format nil " ~A  ~D  ~A" (if selected "●" "○") n text) width
                        :face (if selected :key :default))))))

(defun review-controls (q row width height)
  (let* ((asks (getf row :asks))
         (options (getf asks :options))
         (choice (review-staged q))
         (room (max 0 (- height 5 (length options))))
         (detail (or (getf asks :detail) (list (or (getf asks :question) "")))))
    (apply #'atty/ui:column :align :stretch :background-color (bar-face :bg-dim)
           (append
            (list (band (squeezed (atty/ui:label (format nil " ~A" (row-address row)) :face :quiet))
                        (keycap "o" "Open" :runs "review open"))
                  (slot (format nil " ? ~A" (or (getf asks :subject) "Waiting for input"))
                        width :face :state-blocked-strong))
            (loop :for line :in detail :repeat room
                  :collect (slot (format nil "   ~A" line) width :face :strong))
            (list (atty/ui:label ""))
            (if options
                (loop :for option :in options :collect (review-option q row option width))
                (list (slot " Open pane to respond directly" width :face :quiet)))
            (list (atty/ui:gap)
                  (cond (choice
                         (bar-button (lambda ()
                                       (when (equal choice (review-staged q)) (review-send)))
                                     (slot (format nil " ↵ Send ~D · ~A" (cdr choice)
                                                   (second (assoc (cdr choice) options)))
                                           width :face :chip-blocked)))
                        (options (slot " Choose an answer to enable Send" width :face :quiet))
                        (t (atty/ui:label ""))))))))

(defun review-tree (q watcher width height)
  (let* ((rows (queue-rows q watcher))
         (row (review-sync q rows))
         (side (if (< width 70) width (min 54 (floor width 2))))
         (body-height (- height 4)))
    (overlay-tree
     :title "Review queue"
     :path (atty/ui:label (format nil "~D waiting · ~A · ~A" (length rows)
                                 (if (eq (queue-order q) :oldest) "oldest first" "by name")
                                 (if (queue-every q) "all sessions" "this session")) :face :quiet)
     :toolbar (when row (review-tickets q rows width))
     :body (cond ((not row) (nothing-waiting watcher))
                 ((or (< body-height (+ 5 (length (getf (getf row :asks) :options))))
                      (< width 26))
                  (atty/ui:center (keycap "o" "Open pane" :runs "review open")))
                 ((= side width) (review-controls q row side body-height))
                 (t (atty/ui:row :align :stretch :expand 1 :spacing 0
                                 (queue-preview watcher row)
                                 (atty/ui:rule :upright t :face :card)
                                 (review-controls q row side body-height))))
     :keys (not +desk+)
     :hints (atty/ui:row :spacing 0
                         (when (rest rows)
                           (atty/ui:row :spacing 0
                                        (hint "↑" "Previous" :runs "review previous")
                                        (hint "↓" "Next" :runs "review next")))
                         (hints 'review-mode 'review-filter "Filter" 'queue-all-sessions "Scope")
                         (when (rest rows) (hints 'review-mode 'queue-sort "Sort"))
                         (when row (hints 'review-mode 'queue-read "Read"))))))

(defmethod draw-overlay ((q review) screen)
  (let* ((rows (tty:screen-height screen))
         (width (- (tty:screen-width screen) (chrome-left *client*)))
         (height (- rows (chrome-top *client* rows) (chrome-bottom *client*))))
    (setf (queue-laid q) (draw-overlay-tree (review-tree q *client* width height) *client* screen))))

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
