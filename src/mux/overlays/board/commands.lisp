;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

(atty/mode:define-mode switchboard-mode ())

(atty/mode:define-mode board-type-mode ()
  (:documentation "Typing a filter or a prompt: every letter is what is typed."))

(defmethod mode-of ((b board))
  (cond ((or (board-filtering b) (board-composing b)) 'board-type-mode)
        (t 'switchboard-mode)))

(defun current-board ()
  (let ((it (first (watcher-overlays *client*))))
    (when (typep it 'board) it)))

(defmethod overlay-unbound-key ((b board) chord watcher)
  (let ((said (atty/mode:self-inserting chord)))
    (when said
      (cond
        ((board-composing b)
         (setf (board-composing b) (concatenate 'string (board-composing b) said)))
        ((board-filtering b)
         (setf (board-query b) (concatenate 'string (board-query b) said)))
        ((and (= 1 (length said)) (digit-char-p (char said 0))
              (plusp (digit-char-p (char said 0))))
         (let ((*client* watcher)
               (row (board-row b watcher)))
           (when (and row (getf row :asks))
             (answer-pane (watcher-server watcher) watcher (getf row :session) (getf row :id)
                          (digit-char-p (char said 0)) nil (getf row :question-id))))))
      (setf (watcher-behind watcher) t)
      t)))

(defun board-goto (b watcher session n &optional id)
  "The cursor onto window N of SESSION, on pane ID or its first; the view
follows it when it is drawn."
  (let* ((windows (windows-of watcher session))
         (window (or (find n windows :key #'first) (first windows))))
    (when window
      (let ((id (or (and id (member id (panes-in-tree (third window))) id)
                    (first (panes-in-tree (third window))))))
        (setf (board-cursor b) (list session (first window) id))))
    (setf (board-following b) t
          (watcher-behind watcher) t)))

(defcommand (switchboard-left :unlisted) ()
  (let* ((b (current-board)) (place (and b (board-place b *client*))))
    (when place (board-goto b *client* (first place) (max 1 (1- (second place)))))))

(defcommand (switchboard-right :unlisted) ()
  (let* ((b (current-board)) (place (and b (board-place b *client*))))
    (when place (board-goto b *client* (first place) (1+ (second place))))))

(defcommand (switchboard-first-window :unlisted) ()
  (let* ((b (current-board)) (place (and b (board-place b *client*))))
    (when place (board-goto b *client* (first place) 1))))

(defcommand (switchboard-last-window :unlisted) ()
  (let* ((b (current-board)) (place (and b (board-place b *client*))))
    (when place (board-goto b *client* (first place) (length (windows-of *client* (first place)))))))

(defun switchboard-session-by (by)
  (let* ((b (current-board)) (place (and b (board-place b *client*))))
    (when place
      (let* ((sessions (board-sessions b *client*))
             (at (position (first place) sessions :test #'equal))
             (to (max 0 (min (1- (length sessions)) (+ (or at 0) by)))))
        (board-goto b *client* (nth to sessions) (second place))))))

(defcommand (switchboard-up :unlisted) () (switchboard-session-by -1))

(defcommand (switchboard-down :unlisted) () (switchboard-session-by 1))

(defcommand (switchboard-next-pane :unlisted) ()
  (let* ((b (current-board)) (place (and b (board-place b *client*))))
    (when place
      (let* ((window (find (second place) (windows-of *client* (first place)) :key #'first))
             (ids (and window (panes-in-tree (third window))))
             (at (position (third place) ids)))
        (when ids
          (board-goto b *client* (first place) (second place)
                       (nth (mod (1+ (or at -1)) (length ids)) ids)))))))

(defcommand (switchboard-select :unlisted) ()
  "pick the cursor's pane, for a prompt to several at once"
  (let* ((b (current-board)) (key (and b (cursor-key b *client*))))
    (when key
      (setf (board-picked b)
            (if (member key (board-picked b) :test #'equal)
                (remove key (board-picked b) :test #'equal)
                (cons key (board-picked b)))))))

(defun close-board (b watcher)
  (pop-overlay watcher b))

(defcommand (switchboard-goto :unlisted) ()
  "go to the cursor's pane"
  (let* ((b (current-board)) (row (and b (board-row b *client*))))
    (when b
      (close-board b *client*)
      (when row (focus-pane (here-server) *client* (getf row :session) (getf row :id))))))

(defun board-zoom-to (b watcher level)
  (when +desk+ (setf (board-live b) (eq level :one)))
  (setf (board-zoom b) level
        (board-scroll-y b) 0
        (board-following b) t
        (watcher-behind watcher) t))

(defcommand (switchboard-zoom-in :unlisted) ()
  "closer: the sessions as rows of windows, then the windows themselves, then one session"
  (let ((b (current-board)))
    (when b (board-zoom-to b *client* (ecase (board-zoom b) (:overview :cards) ((:cards :one) :one))))))

(defcommand (switchboard-zoom-out :unlisted) ()
  "further: one session to every session's windows, then to a row of windows each"
  (let ((b (current-board)))
    (when b (board-zoom-to b *client* (ecase (board-zoom b) (:one :cards) ((:cards :overview) :overview))))))

(defcommand (switchboard-toggle-side :unlisted) ()
  "the side pane off or on"
  (let ((b (current-board)))
    (when b (setf (board-side b) (not (board-side b)) (watcher-behind *client*) t))))

(defcommand (switchboard-sort :unlisted) ()
  "the sessions asking first, by name, or as made"
  (let ((b (current-board)))
    (when b (setf (board-sort b) (ecase (board-sort b) (:asking :name) (:name :order) (:order :asking))
                  (watcher-behind *client*) t))))

(defcommand (switchboard-fold-quiet :unlisted) ()
  "lanes with nothing doing folded to their header, or not"
  (let ((b (current-board)))
    (when b (setf (board-fold-quiet b) (not (board-fold-quiet b)) (watcher-behind *client*) t))))

(defcommand (switchboard-toggle-live :unlisted) ()
  "windows showing their panes' last rows, or what each says it is doing"
  (let ((b (current-board)))
    (when b (setf (board-live b) (not (board-live b)) (watcher-behind *client*) t))))

(defcommand (switchboard-fold :unlisted) ()
  "fold the cursor's session to its header and foot, or unfold it"
  (let* ((b (current-board)) (place (and b (board-place b *client*))))
    (when place
      (setf (board-folded b) (if (member (first place) (board-folded b) :test #'equal)
                                 (remove (first place) (board-folded b) :test #'equal)
                                 (cons (first place) (board-folded b)))
            (watcher-behind *client*) t))))

(defcommand (switchboard-new-window :unlisted) ()
  "another window in the cursor's session"
  (let* ((b (current-board)) (place (and b (board-place b *client*))))
    (when place
      (let ((session (session-named (here-server) (first place))))
        (when session (add-window-in session))))))

(defcommand (switchboard-new-session :unlisted) ()
  "another session"
  (when (current-board) (open-session (here-server) *client*)))

(defcommand (switchboard-clients :unlisted) ()
  (let ((b (current-board)))
    (when b (close-board b *client*))
    (run-command "clients" *client*)))

(defcommand (switchboard-prompt :unlisted) ()
  "prompt the picked panes, or the cursor's, from here"
  (let ((b (current-board)))
    (when (and b (board-targets b *client*))
      (setf (board-composing b) "")
      (update-mode *client*))))

(defcommand (switchboard-read :unlisted) ()
  "read the cursor's pane whole"
  (let* ((b (current-board)) (row (and b (board-row b *client*))))
    (when row (show-pane-text (here-server) *client* (getf row :session) (getf row :id)))))

(defcommand (switchboard-name :unlisted) ()
  "name the cursor's window; TAB names its pane instead"
  (let* ((b (current-board)) (place (and b (board-place b *client*))))
    (when place
      (let* ((session (session-named (here-server) (first place)))
             (window (and session (session-nth-window session (second place)))))
        (when window (prompt-window-name *client* session window))))))

(defcommand (switchboard-rename :unlisted) ()
  "name the cursor's session"
  (let* ((b (current-board)) (place (and b (board-place b *client*))))
    (when place (prompt-session-name *client* (first place)))))

(defmethod overlay-session-renamed ((b board) old new)
  "The cursor, the lane slid, the folds and where it opened follow the name."
  (flet ((renamed (name) (if (equal name old) new name)))
    (when (board-cursor b) (setf (first (board-cursor b)) (renamed (first (board-cursor b)))))
    (setf (board-starting b) (renamed (board-starting b))
          (board-folded b) (mapcar #'renamed (board-folded b))
          (board-picked b) (mapcar (lambda (k) (cons (renamed (car k)) (cdr k))) (board-picked b)))
    (let ((slid (gethash old (board-offsets b))))
      (when slid
        (remhash old (board-offsets b))
        (setf (gethash new (board-offsets b)) slid)))))

(defcommand (switchboard-next-blocked :unlisted) ()
  "the cursor to whatever has been asking longest, in any session"
  (let* ((b (current-board))
         (asking (and b (remove-if-not (lambda (r) (getf r :asks)) (board-rows b *client*))))
         (oldest (first (sort (copy-list asking) #'> :key (lambda (r) (or (getf r :for) 0))))))
    (when oldest
      (board-goto b *client* (getf oldest :session) (getf oldest :window) (getf oldest :id)))))

(defcommand (switchboard-explain :unlisted) ()
  "why the cursor's pane is what it is, and who typed into it"
  (let* ((b (current-board)) (row (and b (board-row b *client*))))
    (when row (open-drawer *client* (row-key row)))))

(defcommand (switchboard-close-pane :unlisted) ()
  "close the cursor's pane, after a yes"
  (let* ((b (current-board)) (row (and b (board-row b *client*))))
    (when row
      (let ((session (getf row :session)) (id (getf row :id)))
        (confirm *client* (format nil "close ~A and what runs in it?" (row-path row))
                 :yes (lambda (c)
                        (close-pane-named (watcher-server c) session id)))))))

(defcommand (switchboard-filter :unlisted) ()
  "narrow the board to what matches"
  (let ((b (current-board)))
    (when b
      (setf (board-filtering b) t)
      (update-mode *client*))))

(defcommand (switchboard-close :unlisted) ()
  (let ((b (current-board)))
    (when b (close-board b *client*))))

(defcommand (switchboard-typed :unlisted) ()
  ;; RET while typing: a prompt goes to its targets, a filter is kept
  (let ((b (current-board)))
    (when b
      (cond
        ((board-composing b)
         (let ((text (board-composing b)))
           (when (plusp (length text))
             (dolist (row (board-targets b *client*))
               (prompt-named *client* (getf row :session) (getf row :id) text :when-idle t)))
           (setf (board-composing b) nil
                 (board-picked b) nil)))
        (t (setf (board-filtering b) nil)))
      (update-mode *client*))))

(defcommand (switchboard-cancel-typing :unlisted) ()
  ;; Esc while typing: the prompt or the filter is dropped
  (let ((b (current-board)))
    (when b
      (if (board-composing b)
          (setf (board-composing b) nil)
          (setf (board-filtering b) nil (board-query b) ""))
      (update-mode *client*))))

(defcommand (switchboard-delete-backward :unlisted) ()
  (let ((b (current-board)))
    (when b
      (flet ((less (s) (subseq s 0 (max 0 (1- (length s))))))
        (if (board-composing b)
            (setf (board-composing b) (less (board-composing b)))
            (setf (board-query b) (less (board-query b))))))))

(defun rail-clicked (r pos &key (step 3))
  "Where a rail R is after a click at POS along it: an arrow steps, the track
pages, the thumb stays where it is to be dragged; never past either end."
  (let ((most (max 0 (- (rail-total-of r) (rail-extent-of r)))))
    (min most
         (case (rail-part r pos)
           (:up (max 0 (- (rail-at-of r) step)))
           (:down (+ (rail-at-of r) step))
           (:above (max 0 (- (rail-at-of r) (rail-extent-of r))))
           (:below (+ (rail-at-of r) (rail-extent-of r)))
           (t (rail-at-of r))))))

(defun board-hit (b col line)
  "What is under a click at COL, LINE: (:runs form) for a button, (:rail-h
session at) or (:rail-v at) for a rail, with the rail and how far along its
thumb was taken hold of when it was the thumb, else nil."
  (dolist (region (board-regions b))
    (case (first region)
      (:side nil)
      (:tree
       (let ((hit (button-at (second region) line col)))
         (when hit (return (list :runs (bar-button-runs hit))))))
      (:sheet
       (destructuring-bind (tree left top x0 y0 width height) (rest region)
         (when (and (<= left col) (< col (+ left width)) (<= top line) (< line (+ top height)))
           (let ((hit (button-at tree (+ y0 (- line top)) (+ x0 (- col left)))))
             (when hit (return (list :runs (bar-button-runs hit))))))))
      (:rail-h
       (destructuring-bind (r session left line-at width) (rest region)
         (when (and (= line line-at) (<= left col) (< col (+ left width)))
           (return (list :rail-h session (rail-clicked r col :step 4)
                         (and (eq :thumb (rail-part r col)) (list r (rail-grabbed r col))))))))
      (:rail-v
       (destructuring-bind (r col-at top height) (rest region)
         (when (and (= col col-at) (<= top line) (< line (+ top height)))
           (return (list :rail-v (rail-clicked r line)
                         (and (eq :thumb (rail-part r line)) (list r (rail-grabbed r line)))))))))))

(defun rail-grabbed (r pos)
  "How far along the thumb of R the cell at POS is."
  (multiple-value-bind (from track) (rail-track r)
    (let ((top (rail-thumb track (rail-extent-of r) (rail-total-of r) (rail-at-of r))))
      (max 0 (- pos from top)))))

(defun board-handle-button (b runs watcher)
  "What a button on the board means."
  ;; Only board-specific actions carry a list of arguments. Shared controls
  ;; send command names, callbacks or :close, just like other overlays.
  (unless (consp runs)
    (return-from board-handle-button (handle-button b runs watcher)))
  (destructuring-bind (what &rest it) runs
    (case what
      (:cursor
       (destructuring-bind (session &optional n) it
         (let ((place (board-place b watcher)))
           (if (and place (equal session (first place)) (or (null n) (eql n (second place))))
               (let ((*client* watcher)) (switchboard-goto))
               (board-goto b watcher session (or n 1))))))
      (:option (answer-pane (watcher-server watcher) watcher (car (first it)) (cdr (first it)) (second it) nil (third it)))
      (:go (close-board b watcher) (go-to watcher (first it)))
      (:zoom (board-zoom-to b watcher (first it)))
      (:side (setf (board-side b) (not (board-side b)) (watcher-behind watcher) t))
      (:sort (let ((*client* watcher)) (switchboard-sort)))
      (:toggle (let ((*client* watcher))
                 (ecase (first it) (:fold-quiet (switchboard-fold-quiet)) (:live (switchboard-toggle-live)))))
      (:filter (let ((*client* watcher)) (switchboard-filter)))
      (:new-window (let ((session (session-named (watcher-server watcher) (first it))))
                     (when session (add-window-in session))))
      (t nil))))

(defcommand (switchboard-click :unlisted) ()
  "a click on a card or a row puts the cursor there, and on the cursor goes
there; on an answer, answers; on a control, does what it says; on a rail,
slides"
  (let* ((b (current-board))
         (hit (and b *mouse-position* (not (desk-chrome-click))
                   (board-hit b (car *mouse-position*) (cdr *mouse-position*)))))
    (setf (board-held b) nil)
    (when hit
      (ecase (first hit)
        (:runs (board-handle-button b (second hit) *client*))
        (:rail-h (setf (gethash (second hit) (board-offsets b)) (max 0 (third hit))
                       (board-held b) (and (fourth hit) (list* :rail-h (second hit) (fourth hit)))
                       (board-following b) nil (watcher-behind *client*) t))
        (:rail-v (setf (board-scroll-y b) (max 0 (second hit))
                       (board-held b) (and (third hit) (cons :rail-v (third hit)))
                       (board-following b) nil (watcher-behind *client*) t))))))

(defcommand (switchboard-drag :unlisted) ()
  "a thumb taken hold of goes where the pointer goes"
  (let* ((b (current-board)) (held (and b (board-held b))))
    (when (and held *mouse-position*)
      (ecase (first held)
        (:rail-h (destructuring-bind (session r grabbed) (rest held)
                   (setf (gethash session (board-offsets b)) (rail-at r (car *mouse-position*) grabbed))))
        (:rail-v (destructuring-bind (r grabbed) (rest held)
                   (setf (board-scroll-y b) (rail-at r (cdr *mouse-position*) grabbed)))))
      (setf (board-following b) nil (watcher-behind *client*) t))))

(defcommand (switchboard-release :unlisted) ()
  (let ((b (current-board))) (when b (setf (board-held b) nil))))

(defcommand (switchboard-ignore :unlisted) () nil)

(defun board-scroll (b watcher dy)
  (setf (board-scroll-y b) (max 0 (+ (board-scroll-y b) dy))
        (board-following b) nil
        (watcher-behind watcher) t))

(defun lane-at-line (b watcher line)
  "The session whose lane is on screen row LINE, or nil."
  (let ((sessions (board-sessions b watcher)))
    (loop :for (s . top) :in (lane-tops b watcher sessions)
          :for y := (+ (board-area-top b) (- top (board-scroll-y b)))
          :when (and (<= y line) (< line (+ y (lane-height b watcher s))))
            :return s)))

(defun board-slide (b watcher dx)
  "Slide the lane under the pointer, or the cursor's when the pointer is on none."
  (let ((session (or (and *mouse-position* (lane-at-line b watcher (cdr *mouse-position*)))
                     (first (board-place b watcher)))))
    (when session
      (setf (gethash session (board-offsets b))
            (max 0 (+ (gethash session (board-offsets b) 0) dx))
            (board-following b) nil
            (watcher-behind watcher) t))))

(defun pointer-on-side-p (b)
  "Whether the pointer is over the side pane."
  (let ((side (find :side (board-regions b) :key #'first)))
    (and side *mouse-position*
         (destructuring-bind (left top width height) (rest side)
           (and (<= left (car *mouse-position*)) (< (car *mouse-position*) (+ left width))
                (<= top (cdr *mouse-position*)) (< (cdr *mouse-position*) (+ top height)))))))

(defun board-wheel (b watcher dy)
  "The wheel over the side pane scrolls the activity log; anywhere else, the lanes."
  (if (pointer-on-side-p b)
      (setf (board-log-scroll-y b) (max 0 (+ (board-log-scroll-y b) dy))
            (watcher-behind watcher) t)
      (board-scroll b watcher dy)))

(defcommand (switchboard-wheel-up :unlisted) ()
  (let ((b (current-board))) (when b (board-wheel b *client* -3))))

(defcommand (switchboard-wheel-down :unlisted) ()
  (let ((b (current-board))) (when b (board-wheel b *client* 3))))

(defcommand (switchboard-wheel-left :unlisted) ()
  (let ((b (current-board))) (when b (board-slide b *client* -4))))

(defcommand (switchboard-wheel-right :unlisted) ()
  (let ((b (current-board))) (when b (board-slide b *client* 4))))

(defcommand (switchboard-page-up :unlisted) ()
  (let ((b (current-board))) (when b (board-scroll b *client* (- (board-height *client*))))))

(defcommand (switchboard-page-down :unlisted) ()
  (let ((b (current-board))) (when b (board-scroll b *client* (board-height *client*)))))

(atty/mode:define-key 'switchboard-mode "Left"   #'switchboard-left)

(atty/mode:define-key 'switchboard-mode "Right"  #'switchboard-right)

(atty/mode:define-key 'switchboard-mode "Up"     #'switchboard-up)

(atty/mode:define-key 'switchboard-mode "Down"   #'switchboard-down)

(atty/mode:define-key 'switchboard-mode "Home"   #'switchboard-first-window)

(atty/mode:define-key 'switchboard-mode "End"    #'switchboard-last-window)

(atty/mode:define-key 'switchboard-mode "TAB"    #'switchboard-fold)

(atty/mode:define-key 'switchboard-mode "o"      #'switchboard-next-pane)

(atty/mode:define-key 'switchboard-mode "SPC"    #'switchboard-select)

(atty/mode:define-key 'switchboard-mode "RET"    #'switchboard-goto)

(atty/mode:define-key 'switchboard-mode "+"      #'switchboard-zoom-in)

(atty/mode:define-key 'switchboard-mode "="      #'switchboard-zoom-in)

(atty/mode:define-key 'switchboard-mode "-"      #'switchboard-zoom-out)

(atty/mode:define-key 'switchboard-mode "\\"     #'switchboard-toggle-side)

(atty/mode:define-key 'switchboard-mode "c"      #'switchboard-new-window)

(atty/mode:define-key 'switchboard-mode "C"      #'switchboard-new-session)

(atty/mode:define-key 'switchboard-mode "p"      #'switchboard-prompt)

(atty/mode:define-key 'switchboard-mode "n"      #'switchboard-next-blocked)

(atty/mode:define-key 'switchboard-mode "r"      #'switchboard-rename)

(atty/mode:define-key 'switchboard-mode ","      #'switchboard-name)

(atty/mode:define-key 'switchboard-mode "e"      #'switchboard-explain)

(atty/mode:define-key 'switchboard-mode "x"      #'switchboard-close-pane)

(atty/mode:define-key 'switchboard-mode "s"      #'switchboard-sort)

(atty/mode:define-key 'switchboard-mode "f"      #'switchboard-fold-quiet)

(atty/mode:define-key 'switchboard-mode "l"      #'switchboard-toggle-live)

(atty/mode:define-key 'switchboard-mode "/"      #'switchboard-filter)

(atty/mode:define-key 'switchboard-mode "?"      "describe mode")

(atty/mode:define-key 'switchboard-mode "Escape" #'switchboard-close)

(atty/mode:define-key 'switchboard-mode "C-g"    #'switchboard-close)

(atty/mode:define-key 'switchboard-mode "mouse-1" #'switchboard-click)

(atty/mode:define-key 'switchboard-mode "mouse-1-up" #'switchboard-release)

(atty/mode:define-key 'switchboard-mode "mouse-1-drag" #'switchboard-drag)

(atty/mode:define-key 'switchboard-mode "wheel-left"  #'switchboard-wheel-left)

(atty/mode:define-key 'switchboard-mode "wheel-right" #'switchboard-wheel-right)

(atty/mode:define-key 'switchboard-mode "PageUp" #'switchboard-page-up)

(atty/mode:define-key 'switchboard-mode "PageDown" #'switchboard-page-down)

(atty/mode:define-key 'switchboard-mode "wheel-up"   #'switchboard-wheel-up)

(atty/mode:define-key 'switchboard-mode "wheel-down" #'switchboard-wheel-down)

(atty/mode:define-key 'switchboard-mode "S-wheel-up"   #'switchboard-wheel-left)

(atty/mode:define-key 'switchboard-mode "S-wheel-down" #'switchboard-wheel-right)

(atty/mode:define-key 'board-type-mode "mouse-1" #'field-click)

(atty/mode:define-key 'board-type-mode "RET"    #'switchboard-typed)

(atty/mode:define-key 'board-type-mode "DEL"    #'switchboard-delete-backward)

(atty/mode:define-key 'board-type-mode "Escape" #'switchboard-cancel-typing)

(atty/mode:define-key 'board-type-mode "C-g"    #'switchboard-cancel-typing)

(defun open-board (watcher &key (session (watcher-session-name watcher)))
  "Put the switchboard over WATCHER's session, the cursor on where it is
looking once there are rows."
  (push-overlay watcher (%make-board :starting session :side (not +desk+) :live (not +desk+))))

(defcommand (switchboard :group sessions) ()
  "browse sessions, windows, panes and attached clients on this server"
  (open-board *client*))
