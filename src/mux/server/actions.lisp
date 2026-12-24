;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)


(defparameter +action-timeout+ 5000)
(defparameter +action-settle+ 400)

(defun same-dialog-p (before after)
  "Selection and spinner movement can change without a new question."
  (and before after
       (every (lambda (key) (equal (getf before key) (getf after key)))
              '(:screen :question :subject :options :details :text))))

(defun action-confirmed-p (action before after)
  "Require an expected transition to a recognized screen. A blank redraw,
a title update or moving the highlight is insufficient."
  (let ((state (getf after :means)))
    (when (and (eq state :blocked) (eq (getf after :widget) :title))
      (return-from action-confirmed-p nil))
    (case action
      (:submit (or (eq state :working)
                   (and (eq state :blocked) (not (same-dialog-p before after)))))
      (:interrupt (eq state :idle))
      (t (or (and (member state '(:working :idle))
                  (not (eq state (getf before :means))))
             (and (eq state :blocked) (not (same-dialog-p before after))))))))

(defun start-submission (server pane text)
  "Called on the owner. Serialize submissions through the delayed Enter."
  (cond
    ((pane-enter-pending pane) :busy)
    ((not (and (pane-running pane) (pane-started pane)
               (pane-send pane text :utf-8))) :gone)
    (t
     (setf (pane-enter-pending pane) t)
     (agent:agent-prompted (pane-agent pane) (now-ms))
     (pane-look-soon pane)
     (schedule-task server +enter-delay+
                    (lambda ()
                      (on-pane pane
                               (lambda ()
                                 (when (and (pane-running pane) (pane-started pane))
                                   (pane-send pane (string #\Return)))
                                 (setf (pane-enter-pending pane) nil))
                               :wait nil)))
     t)))

(defun act-on-pane (server watcher name id action argument &optional expected)
  (let* ((pane (find-pane server name id))
         (agent (and pane #-miser (pane-allows pane :agent-access) (pane-agent pane)))
         (reader (and agent (agent:agent-reader agent)))
         (question-id (and agent (agent:agent-question-id agent)))
         (before (and reader (with-term (term pane) (agent:observe reader term))))
         (turn (and agent (agent:agent-turn agent)))
         (deadline (+ (now-ms) +action-timeout+)))
    (labels ((reply (outcome &rest detail)
               (send-message watcher (list* :agent-acted name id action outcome detail)))
             (check ()
               (let ((after (with-term (term pane) (agent:observe reader term))))
                 (cond ((not (eq pane (find-pane server name id))) (reply :gone))
                       ((or (not (eq reader (agent:agent-reader agent)))
                            (/= turn (agent:agent-turn agent))) (reply :failed))
                       ((action-confirmed-p action before after) (reply :done (getf after :screen)))
                       ((>= (now-ms) deadline) (reply :failed))
                       (t (schedule-task server 100 #'check)))))
             (attempt ()
               (let ((still (and agent (agent:agent-still-since agent))))
                 (cond
                   ((or (null pane) (not (eq pane (find-pane server name id)))) (reply :gone))
                   ((and expected (not (equal expected question-id))) (reply :stale))
                   ((null reader) (reply :no-reader))
                   ((and still (not (eq action :interrupt)) (< (- (now-ms) still) +action-settle+)
                         (< (now-ms) deadline))
                    (schedule-task server 100 #'attempt))
                   (t
                    (multiple-value-bind (status seen)
                        (with-term (term pane)
                          (let* ((seen (agent:observe reader term))
                                 (keys (and seen (agent:action-keys reader seen action argument))))
                            (values
                             (cond
                               ((or (not (eq reader (agent:agent-reader agent)))
                                    (/= turn (agent:agent-turn agent))
                                    (not (equal question-id (agent:agent-question-id agent)))
                                    (and expected
                                         (not (same-dialog-p (agent:agent-reason agent) seen)))
                                    (and question-id (equal question-id (agent:agent-answered agent)))
                                    (and (or before seen) (not (same-dialog-p before seen)))) :stale)
                               ((not keys) :not-offered)
                               ((eq action :submit) (start-submission server pane (first keys)))
                               ((pane-enter-pending pane) :busy)
                               ((pane-send pane (first keys) :utf-8)
                                (when question-id (setf (agent:agent-answered agent) question-id))
                                t)
                               (t :gone))
                             seen)))
                      (case status
                        ((t) (setf turn (agent:agent-turn agent)
                                   deadline (+ (now-ms) +action-timeout+))
                             (schedule-task server (+ 100 (if (eq action :submit) +enter-delay+ 0))
                                            #'check))
                        (:not-offered (reply status (and seen (agent:offered reader seen))
                                             (getf seen :screen)))
                        (t (reply status)))))))))
      (attempt))))

(defun agent-row (session pane)
  (let ((agent (pane-agent pane)))
    (list (session-name session) (pane-id pane)
          (pane-kind pane) (agent:agent-state agent)
          (agent:agent-reason agent) (agent:agent-turn agent))))

(defun agent-rows (server &optional session)
  (loop :for s :in (if session (list session) (server-sessions server))
        :append (mapcar (lambda (p) (agent-row s p)) (session-panes s))))

(defun answer-pane (server watcher name id n &optional caller-pane expected)
  "Answer only the question that is still on screen. Returns t, :stale,
:gone, :not-blocked or :no-such-option."
  #-miser
  (when (vault-question-id expected)
    (return-from answer-pane
      (if (and watcher (watcher-interactive watcher) (vault-control-client-p server watcher))
          (decide-vault-request server id (vault-question-id expected) n) :stale)))
  (let* ((pane (find-pane server name id))
         (agent (and pane (pane-agent pane)))
         (asks nil)
         (outcome
           (if (or (null pane) #-miser (not (pane-allows pane :agent-access))) :gone
               (with-term (term pane)
                 (setf asks (agent:agent-asks agent nil))
                 (let* ((reader (agent:agent-reader agent))
                        (id (agent:agent-question-id agent))
                        (seen (and reader (agent:observe reader term)))
                        (keys (and seen (agent:action-keys reader seen :choose n))))
                   (cond
                     ((not (eq :blocked (agent:agent-state agent))) :not-blocked)
                     ((or (and id (equal id (agent:agent-answered agent)))
                          (and expected
                               (not (equal expected (if (stringp expected) id
                                                        (list (agent:agent-turn agent) asks id)))))
                          (pane-enter-pending pane)
                          (and reader (or (not (eq :blocked (getf seen :means)))
                                          (not (same-dialog-p (agent:agent-reason agent) seen))
                                          (not (equal asks (agent:asks-of seen))))))
                      :stale)
                     ((or (not (plusp n)) (and reader (null keys))
                          (and asks (not (assoc n (getf asks :options))))) :no-such-option)
                     ;; Only a program explicitly signalling blocked without a
                     ;; reader uses the raw numeric protocol.
                     ((pane-send pane (if reader (first keys) (princ-to-string n)) :utf-8)
                      (setf (agent:agent-answered agent) id)
                      t)
                     (t :gone)))))))
    (when pane
      (pane-push-log pane (now-ms) (actor-of watcher caller-pane) :answer
                     (let ((option (assoc n (getf asks :options))))
                       (if option (format nil "~D ~A" n (second option)) (princ-to-string n)))
                     (if (eq outcome t) t :refused)))
    (unless (eq outcome t)
      (show-note watcher "not answered"
                 (format nil "~A:~D was not answered ~D: ~(~A~)." name id n
                         (case outcome
                           (:not-blocked "it is not asking anything now")
                           (:stale "the question changed")
                           (:no-such-option "it has no such answer")
                           (:gone "it is gone")
                           (t outcome)))))
    (send-message watcher (list :answered name id n outcome))
    outcome))

(defun focus-pane (server watcher name id)
  "Put WATCHER on the session called NAME, when it is not there already, with
pane ID in focus."
  (when (watcher-elsewhere-p watcher)
    (return-from focus-pane
      (on-watcher watcher (lambda () (focus-pane server watcher name id)))))
  (let* ((session (session-named server name))
         (pane (and session (find id (session-panes session) :key #'pane-id))))
    (when pane
      (unless (eq session (watcher-session watcher))
        (join-session server watcher session))
      (setf (watcher-focus watcher) pane))
    (send-message watcher (list :focused name id (and pane t)))))

(defun oldest-blocked-pane (server)
  "The pane that has been blocked longest in any session, with its session, or
nil when nothing is."
  (let ((now (now-ms))
        (best nil) (best-for -1))
    (dolist (it (all-panes server) (and best (values (cdr best) (car best))))
      (let* ((agent (pane-agent (cdr it)))
             (for (or (agent:agent-for agent now) 0)))
        (when (and (eq :blocked (agent:agent-state agent)) (> for best-for))
          (setf best it best-for for))))))

(defun focus-oldest-blocked (server watcher)
  (multiple-value-bind (pane session) (oldest-blocked-pane server)
                       (if pane
                           (focus-pane server watcher (session-name session) (pane-id pane))
                         (show-note watcher "atty" "nothing needs you" :face :accent))))

(defun session-zoom-pane (server watcher &optional name id)
  "Give the pane NAME:ID, or the focused one, the whole of what WATCHER shows;
or give it back when it already has it."
  (when name (focus-pane server watcher name id))
  (let ((pane (watcher-focus watcher)))
    (when pane
      (setf (watcher-zoomed watcher)
            (if (eq pane (watcher-zoomed watcher)) nil pane)))))

(defun pane-row-count (pane)
  "How many rows PANE has all told: what is kept behind the screen and the screen."
  (+ (pane-history pane) (pane-height pane)))

(defun pane-row-text (pane a &optional (start 0) end)
  "Text in a range of screen columns. Include the full glyph when
a selection starts on the right half of a wide character."
  (with-term (term pane)
    (let* ((kept (pane-history pane))
           (row (cond ((< a 0) nil)
                      ((< a kept) (term:term-scrollback-row term a))
                      ((< (- a kept) (term:term-height term))
                       (term:term-grid-row term (- a kept))))))
      (if (null row) ""
          (let* ((width (term:row-width row))
                 (from (max 0 (min start width)))
                 (to (min width (or end width))))
            (when (and (< 0 from width) (char= (term:row-char row from) #\Space)
                       (= 2 (term:char-display-width (term:row-char row (1- from)))))
              (decf from))
            (let ((wrap (and (null end) (term:row-continued row))))
              (values (term:row-text row :start from :end (max from (or wrap to))) wrap)))))))

(defun copy-pane-range (pane first last &optional (start 0) end)
  "Preserve typed spaces across soft wraps. Insert newlines only at hard breaks."
  #-miser (unless (pane-allows pane :clipboard) (return-from copy-pane-range ""))
  (with-output-to-string (out)
    (loop for i from first to last do
      (multiple-value-bind (text continued)
          (pane-row-text pane i (if (= i first) start 0) (when (= i last) end))
        (if (and continued (< i last))
            (write-string text out)
            (progn (write-string (string-right-trim " " text) out)
                   (when (< i last) (terpri out))))))))

(defun scroll-to-row (watcher pane a)
  "Scroll PANE for WATCHER so row A is on the screen, near the middle."
  (let ((height (pane-height pane)))
    (scroll-to watcher pane (- (pane-history pane) a (- (floor height 2))))))

(defun search-span (row text start end)
  "The grid needs columns. The result list needs string indices.
Expand both to whole glyphs when a query matches just part of one."
  (loop with first and left and x = 0
        for i = 0 then next while (< i (length text))
        for next = (term:glyph-end text i)
        do (when (and (null first) (> next start)) (setf first i left x))
           (incf x (term:char-display-width (char text i)))
           (when (>= next end) (return (list row left x first next)))))

(defun search-hits (pane query)
  "First match on each row, oldest first."
  (when (plusp (length query))
    (on-pane pane (lambda ()
                    (loop for a below (pane-row-count pane)
                          for text = (pane-row-text pane a)
                          for at = (search query text :test #'char-equal)
                          when at collect (search-span a text at (+ at (length query))))))))

(defun search-pane (server watcher name id query way)
  "Find QUERY in the pane called NAME:ID, or the focus's when they are nil, for
WATCHER. :HERE is a new query, found from the newest hit; :NEXT is the next
older hit, :BACK the next newer; :CLEAR forgets it. The pane scrolls to the hit
and the watcher is told how many there are and which this is."
  (let ((pane (or (and name (find-pane server name id))
                  (watcher-focus watcher))))
    (when pane
      (let* ((look (watcher-look watcher pane))
             (find (look-find look)))
        (flet ((at (n) (list :query (getf find :query) :hits (getf find :hits) :at n)))
          (ecase (if (consp way) (first way) way)
            (:clear (setf (look-find look) nil (look-selecting look) nil))
            ((:here :resume)
             ;; A result index is local to the displayed slice. Reopen by
             ;; row in this pane, even if the slice or the focus changed.
             (let* ((old (and (eq way :resume) (equal query (getf find :query))
                              (getf find :at) (nth (getf find :at) (getf find :hits))))
                    (hits (and (plusp (length query)) (search-hits pane query)))
                    (at (and old (position (first old) hits :key #'first))))
               (setf (look-find look)
                     (cond (hits (list :query query :hits hits :at (or at (1- (length hits)))))
                           ((plusp (length query)) (list :query query :hits nil :at nil))))))
            ((:next :back)
             (when (and find (getf find :hits))
               (let* ((n (length (getf find :hits)))
                      (to (+ (getf find :at) (if (eq way :next) -1 1))))
                 (setf (look-find look) (at (mod to n))))))
            (:row
             ;; (:row n): the hit on row n, when there is one
             (let ((to (and find (position (second way) (getf find :hits) :key #'first))))
               (when to (setf (look-find look) (at to)))))))
        (setf (watcher-behind watcher) t)
        (let* ((find (look-find look))
               (hits (getf find :hits))
               (at (getf find :at))
               (hit (and at (nth at hits))))
          (when hit (scroll-to-row watcher pane (first hit)))
          ;; the hits nearest the one gone to go out with their text, for a
          ;; list of them: the nearest two hundred, and which of those it is
          ;; a clear is not a find: nothing is said back for one
          (unless (eq way :clear)
            (let* ((n (length hits))
                   (from (max 0 (- (or at 0) 100)))
                   (to (min n (+ (or at 0) 100)))
                   (said (on-pane pane
                                  (lambda ()
                                    (loop :for h :in (subseq hits from to)
                                          :collect (list (first h) (fourth h) (fifth h)
                                                         (string-right-trim " " (pane-row-text pane (first h)))))))))
              (found-in-pane watcher n said (and at (- at from)) from))))))))

(defun select-pane-rows (watcher what)
  "Lines out of the pane with WATCHER's focus. :START marks the top row shown
as one end of a selection; :COPY sends the lines from that mark to the other
end of what is shown now, or the screen when nothing was marked."
  (let ((pane (watcher-focus watcher)))
    #-miser (when (and pane (not (pane-allows pane :clipboard)))
              (return-from select-pane-rows (show-note watcher "Private pane" "Copy is disabled.")))
    (when pane
      (let ((look (watcher-look watcher pane))
            (top (top-row watcher pane))
            (height (pane-height pane)))
        (ecase (if (consp what) (first what) what)
          (:line
           ;; (:line row): that one row, as it is
           (copied watcher (string-right-trim " " (pane-row-text pane (second what)))))
          (:start (setf (look-selecting look) top))
          (:copy
           (let* ((mark (or (look-selecting look) top))
                  (from (min mark top))
                  (to (+ (max mark top) height)))
             (copied watcher
                     (on-pane pane
                       (lambda () (copy-pane-range pane from (1- (min to (pane-row-count pane)))))))
             (setf (look-selecting look) nil))))
        (setf (watcher-behind watcher) t)))))

(defun copied (watcher text)
  "TEXT to the clipboard of WATCHER's terminal, and a note saying so."
  (send-message watcher (list :copied text))
  (show-note watcher "copied" (format nil "~D line~:P" (1+ (count #\Newline text))) :face :accent))

(defun show-pane-text (server watcher name id)
  "What a pane holds, the end of it, for somebody to read in a note."
  (let ((pane (find-pane server name id)))
    (show-note watcher (format nil "~A:~D" name id)
               (format nil "~{~A~%~}"
                       (last (and pane #-miser (pane-allows pane :capture) (with-term (term pane) (agent:last-lines term 500)))
                             (max 1 (- (watcher-rows watcher) 3))))
               :face :accent)))

(defun prompt-pane (server pane text actor)
  "Check the screen and accept the text in one pane job. Only a successful
write or queue insertion earns an Enter. Keep successive submissions apart."
  #-miser (unless (pane-allows pane :agent-access) (return-from prompt-pane :blocked))
  (let ((result
          (with-term (term pane)
            (let ((agent (pane-agent pane)))
              (cond
                ((not (and (pane-started pane) (pane-running pane))) :gone)
                ((pane-enter-pending pane) :busy)
                ((or (eq :blocked (agent:agent-state agent))
                     (agent:screen-blocked-p term)) :blocked)
                (t
                 ;; Some readers need typed single lines. Paste multiline
                 ;; work so a newline doesn't submit the first line early.
                 (let* ((paste (and (term:term-bracketed-paste term)
                                    (or (find #\Newline text) (find #\Return text)
                                        (and (agent:agent-reader agent)
                                             (not (agent:agent-submits-typed-p agent))))))
                        (input (if paste
                                   (concatenate 'string (string #\Escape) "[200~"
                                                text (string #\Escape) "[201~")
                                   text)))
                   (start-submission server pane input))))))))
    (pane-push-log pane (now-ms) actor :prompt (summarize-text #+miser text #-miser (protected-text pane text))
                   (if (eq result t) t :refused))
    result))

(defun prompt-when-idle (server pane text actor)
  "Prompt PANE now when it is idle, and otherwise when it next is: :queued. A
pane that is asking something is refused as a prompt to it now would be."
  #-miser (unless (pane-allows pane :agent-access) (return-from prompt-when-idle :blocked))
  (case (agent:agent-state (pane-agent pane))
        (:blocked (prompt-pane server pane text actor))
        (:working (on-pane pane (lambda () (setf (pane-pending-prompt pane) (list text actor)))) :queued)
        (t (prompt-pane server pane text actor))))

(defun send-pending-prompt (server pane)
  "PANE has gone idle: what was queued for it goes now."
  (when (eq :idle (agent:agent-state (pane-agent pane)))
    (let ((queued (on-pane pane (lambda () (shiftf (pane-pending-prompt pane) nil)))))
      (when queued
        (prompt-pane server pane (first queued) (second queued))))))

(defun spawn-pane (server name command directory pane-name &optional window)
  "A pane running COMMAND in the session called NAME, beside the pane the
command line was run in when that is there, else beside the focus of whoever
was there last, or the first pane of that session when there is no such session
yet. WINDOW puts it in that window of the session instead, by number, or in a
new window when it is :new. Nobody is shown it who was not already. Answers the
pane."
  (let* ((session (session-named server name))
         (caller (and session *caller*
                      (multiple-value-bind (pane there) (pane-by-address server *caller*)
                        (and (eq there session) pane))))
         (pane (cond
                 ((null session)
                  (first (session-panes (add-session server command :name name :directory directory))))
                 ((eq window :new)
                  (let* ((like (or caller (first (session-panes session))))
                         (it (make-pane command :rows (pane-height like) :cols (pane-width like)
                                                :directory (or directory (pane-directory like)))))
                    (session-add-window session it)
                    it))
                 (t
                  (let* ((w (if (integerp window)
                                (or (session-nth-window session window)
                                    (error "~A has no window ~D" name window))
                                (or (and caller (window-of session caller))
                                    (view-shown-window session (seed-for session nil)))))
                         (beside (or (and caller (member caller (window-panes w)) caller)
                                     (and (not (integerp window))
                                          (view-focus-in session (seed-for session nil) w))
                                     (car (last (window-panes w)))))
                         (it (make-pane command :rows (pane-height beside) :cols (pane-width beside)
                                                :directory (or directory (pane-directory beside)))))
                    (or (session-split session beside :across it)
                        (error "~A changed under the pane being made" name)))))))
    (when pane-name (on-pane pane (lambda () (setf (pane-name pane) pane-name))))
    pane))

(defun go-to (watcher name &optional n)
  "WATCHER onto the session called NAME, showing its window N when there is one."
  (when (watcher-elsewhere-p watcher)
    (return-from go-to
      (on-watcher watcher (lambda () (go-to watcher name n)))))
  (let* ((server (watcher-server watcher))
         (session (and server (session-named server name))))
    (when session
      (unless (eq session (watcher-session watcher))
        (join-session server watcher session))
      (when n (watcher-select-window watcher n)))
    session))

(defun name-pane (server name id pane-name)
  (let ((pane (find-pane server name id)))
    (when pane
      (on-pane pane (lambda ()
                      (setf (pane-name pane) (and (stringp pane-name)
                                                   (plusp (length (string-trim " " pane-name)))
                                                   (string-trim " " pane-name))
                            (pane-touched pane) (now-ms))))
      (dolist (w (session-watchers (session-named server name)))
        (draw-again w)))
    pane))

(defun prompt-named (watcher name id text &key when-idle)
  "TEXT as new work for the pane NAME:ID, now or once it is idle; a note to
WATCHER when it could not be."
  (let* ((server (watcher-server watcher))
         (pane (find-pane server name id))
         (said (cond ((null pane) :gone)
                     (when-idle (prompt-when-idle server pane text (actor-of watcher)))
                     (t (prompt-pane server pane text (actor-of watcher))))))
    (unless (member said '(t :queued))
      (show-note watcher "not prompted"
                 (format nil "~A:~D ~A" name id
                         (case said
                           (:blocked "is asking something. Answer it first.")
                           (:busy "is still submitting the previous prompt.")
                           (t "is gone.")))))
    said))

(defun close-pane-named (server name id)
  (let* ((session (session-named server name))
         (pane (and session (find id (session-panes session) :key #'pane-id))))
    (when pane (session-close-pane session pane))))
