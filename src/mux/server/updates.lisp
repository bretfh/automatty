;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

;;; What the server says about every pane in every session, beyond the one
;;; screen a terminal is looking at.

(defun encode-log-entry (entry now)
  "A log ENTRY as it goes out: how long ago by the millisecond clock, which the
two ends do not share, and the time of day it was, which is shown as it is
and never worked out again from the age."
  (and entry
       (destructuring-bind (ms actor verb summary outcome clock) entry
         (list (max 0 (- now ms)) actor verb summary outcome clock))))

(defparameter +history-span+ (* 20 60 1000)
  "How far back a pane's history goes out with it: what a strip of its last
while is drawn from.")

(defun pane-activity (pane)
  "One line of what PANE is doing: what its agent says, or else, for a program
nobody recognised, what is running in front, or the last thing on its screen."
  (let ((agent (pane-agent pane)))
    (or (agent:agent-doing agent nil)
        (let ((front (first (pane-programs pane))))
          (and front (not (member (program-name front) +shells+ :test #'string=))
               front))
        (let ((lines (agent:agent-lines agent)))
          (and lines (string-trim " " (first (last lines))))))))

(defun pane-driver (pane)
  "The pane whose agent verbs last acted on PANE, as its address, when the last
thing that acted on it was one."
  (let ((newest (find :keys (pane-log pane) :key #'third :test-not #'eq)))
    (and newest (eq :pane (first (second newest))) (second (second newest)))))

(defun pane-row (session pane now watcher order window number at)
  "What a client is told about PANE of SESSION, as a plist; :focus is whether
it has WATCHER's keys."
  (let* ((agent (pane-agent pane))
         (server (session-server session))
         (question (agent:agent-question agent))
         (row
           (list :session (session-name session)
                 :generation (and server (server-generation server))
                 :id (pane-id pane)
                 :origin (pane-origin pane)
                 :restore-action (pane-restore-action pane)
                 :order order :window number :window-name (window-name window) :at at
                 :name (pane-name pane)
                 :says (pane-display-name pane)
                 :command (program-display-name (pane-command pane))
                 :kind (pane-kind pane)
                 :state (agent:agent-state agent)
                 :known (agent:agent-known-p agent)
                 :state-source (case (first (agent:agent-reason agent))
                                 (:signalled :signal)
                                 (:screen :reader)
                                 ((:ambiguous :unrecognized) :unrecognized)
                                 (t (if (agent:agent-reader agent) :settling :activity)))
                 :identity-source (agent:agent-identity-source agent)
                 :version (agent:agent-version agent)
                 :verified (agent:agent-verified agent)
                 :turn (agent:agent-turn agent)
                 :for (agent:agent-for agent now)
                 :since-clock (agent:agent-since-clock agent)
                 :can-review (and question (cdr question) (not (getf (cdr question) :inspect-pane))
                                  (agent:agent-reader agent) t)
                 :question-id (car question)
                 :asks (if question (cdr question) (agent:agent-asks agent nil))
                 :doing (when (getf (pane-privacy pane) :agent-access t) (pane-activity pane))
                 :history (loop :for (ms state) :in (agent:agent-history agent)
                                :for age := (- now ms)
                                :collect (list age state)
                                :until (> age +history-span+))
                 :title (pane-title pane)
                 :focus (and watcher (eq session (watcher-session watcher)) (eq pane (watcher-focus watcher)))
                 :queued #+miser (first (pane-pending-prompt pane))
                         #-miser (pane-description-text pane (first (pane-pending-prompt pane)))
                 :driven-by (pane-driver pane)
                 :drives nil
                 :last-input (encode-log-entry (first (pane-log pane)) now))))
    #-miser (when (pane-incident pane) (mark-exposure pane row now (and server (server-vault server))))
    row))

(defun all-panes (server)
  (loop :for s :in (server-sessions server)
        :append (mapcar (lambda (p) (cons s p)) (session-panes s))))

(defun pane-rows (server now &optional watcher)
  "Walk the layout once. Only build the address index when a pane has a driver."
  (let ((rows (loop for session in (server-sessions server) for order from 0
                    append (loop for w in (session-windows session) for n from 1
                                 append (loop for p in (window-panes w) for at from 0
                                              collect (pane-row session p now watcher order w n at))))))
    #-miser (mark-vault-requests server rows now)
    (when (some (lambda (row) (getf row :driven-by)) rows)
      (let ((index (make-hash-table :test 'equal)))
        (dolist (row rows)
          (let ((name (getf row :session)) (id (getf row :id)))
            (setf (gethash (row-address row) index) row
                  (gethash (format nil "~A:~D" name id) index) row
                  (gethash (format nil ":~D" id) index) row)))
        (dolist (row (reverse rows))
          (let ((driver (gethash (getf row :driven-by) index)))
            (when driver (push (row-address row) (getf driver :drives)))))))
    rows))

(defun all-watchers (server)
  (append (server-pending-watchers server)
          (loop :for s :in (server-sessions server) :append (session-watchers s))))

(defun blank-row-p (term y)
  (zerop (length (string-right-trim " " (term:term-dump-row-string term y)))))

(defun screen-last-rows (screen n)
  (let* ((w (tty:screen-width screen))
         (h (tty:screen-height screen))
         (bottom (or (loop :for y :from (1- h) :downto 0
                           :unless (every (lambda (ch) (char= ch #\Space))
                                          (term:row-chars (tty:screen-row screen y)))
                             :return y)
                     0))
         (top (max 0 (- bottom (1- (max 1 n)))))
         (count (1+ (- bottom top)))
         (into (tty:make-screen :width w :height count)))
    (dotimes (i count into)
      (let ((from (tty:screen-row screen (+ top i)))
            (row (tty:screen-row into i)))
        (term:copy-span row from 0 0 w)))))

(defun pane-last-rows (pane n)
  "The last N rows of PANE's screen that have anything on them, as a screen."
  (with-term (term pane)
   (let* ((w (term:term-width term))
         (h (term:term-height term))
         (bottom (or (loop :for y :from (1- h) :downto 0
                           :unless (blank-row-p term y) :return y)
                     0))
         (top (max 0 (- bottom (1- (max 1 n)))))
         (count (1+ (- bottom top)))
         (screen (tty:make-screen :width w :height count)))
    (dotimes (i count screen)
      (let ((from (term:term-grid-row term (+ top i)))
            (into (tty:screen-row screen i)))
        (term:copy-span into from 0 0 w))))))

;;; Finding in a pane's history, and copying lines out of it. Rows are numbered
;;; from the oldest kept, so a hit has one address however far the pane is
;;; scrolled; the screen's own rows follow the scrollback's.

(defun encode-pulses (server)
  "Every pane's pulse: its session, its id and its cells, oldest first."
  (loop :for (session . pane) :in (all-panes server)
        :collect (list (session-name session) (pane-id pane)
                       (mapcar (lambda (cell) (list (car cell) (cdr cell))) (pane-pulse-now pane (now-ms))))))

(defun encode-events (server n now)
  "The last N things that happened anywhere on the server, newest first:
how long ago, the time of day, what kind of thing, which pane and the window
it is in, who did it when somebody did, and what it was."
  (let ((all (loop :for (session . pane) :in (all-panes server)
                   :for window := (nth-value 1 (window-of session pane))
                   :append (loop :for (ms clock kind actor text) :in (pane-events pane)
                                 :collect (list (max 0 (- now ms)) clock kind
                                                (session-name session) (pane-id pane) window
                                                actor text)))))
    (let ((sorted (sort all #'< :key #'first)))
      (subseq sorted 0 (min n (length sorted))))))

(defun recent-answers (server n now)
  "The last N answers anybody gave any pane, and prompts refused because a pane
was asking something, newest first: what somebody glancing at the queue wants
to know was just done for them, or by whom."
  (let ((all (loop :for (session . pane) :in (all-panes server)
                   :append (loop :for entry :in (pane-log pane)
                                 :when (or (eq :answer (third entry))
                                           (and (eq :prompt (third entry))
                                                (eq :refused (fifth entry))))
                                   :collect (list* (session-name session) (pane-id pane)
                                                   (encode-log-entry entry now))))))
    (let ((sorted (sort all #'< :key #'third)))
      (subseq sorted 0 (min n (length sorted))))))

(defun faint-p (face)
  "Whether FACE is one a program draws what it is only suggesting in: faint, or
the grey of the eight bright colours' black."
  (and face (or (term:face-faint face) (eql 8 (term:face-fg face)) (eql 90 (term:face-fg face)))))

(defun plain-row (row)
  (string-right-trim " " (term:row-text row :hide-face #'faint-p)))

(defun plain-lines (term n)
  "The last N lines of TERM with what is only suggested, drawn faint, left out:
the greyed suggestion in a prompt box is not something anybody typed."
  (let* ((screen (loop :for y :below (term:term-height term)
                       :collect (plain-row (term:term-grid-row term y))))
         (screen (subseq screen 0 (1+ (or (position-if (lambda (l) (plusp (length l)))
                                                       screen :from-end t)
                                          -1))))
         (above (max 0 (- n (length screen))))
         (size (term:term-scrollback-size term)))
    (append (loop :for i :from (max 0 (- size above)) :below size
                  :collect (plain-row (term:term-scrollback-row term i)))
            (last screen (min n (length screen))))))

(defun pane-info (pane)
  "What PANE is running and how it was started: what its kind was decided from."
  (let* ((agent (pane-agent pane))
         (reader (agent:agent-reader agent)))
    (list :kind (pane-kind pane)
          :programs (pane-programs pane)
          :group (pane-group pane)
          :command #+miser (pane-command pane) #-miser (pane-description-text pane (pane-command pane))
          :directory (pane-directory pane)
          :pid (and (plusp (pane-pid pane)) (pane-pid pane))
          :size (list (pane-width pane) (pane-height pane))
          :version (agent:agent-version agent)
          :reader (and reader (agent:reader-name reader)))))

(defun encode-history (agent now)
  (mapcar (lambda (it) (list (max 0 (- now (first it))) (second it)))
          (agent:agent-history agent)))
