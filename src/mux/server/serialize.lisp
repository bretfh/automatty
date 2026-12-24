;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

;;; What the server holds, on disk: the tree of sessions, windows and panes in
;;; one file, and what each pane holds, screen and scrollback with their faces,
;;; in a file of its own. Written while the server runs and read when one
;;; starts, so a reboot, a crash or a newer build does not lose anybody's
;;; panes. The programs in them cannot be kept, only what they showed and where
;;; they were; those are started again.

(defparameter +state-version+ 1)

(defvar *state-home* nil
  "Where state is kept, when not $XDG_STATE_HOME or ~/.local/state. Bound by
the tests so they never touch anybody's real state.")

(defun state-home ()
  (let ((env (sb-ext:posix-getenv "XDG_STATE_HOME")))
    (uiop:ensure-directory-pathname
     (or *state-home*
         (and env (plusp (length env)) env)
         (merge-pathnames ".local/state/" (user-homedir-pathname))))))

(defun state-dir (&optional (name (server-name)))
  "Where the server called NAME keeps its state, made if it is not there and
shut to everybody else: a saved screen is somebody's shell history."
  (let ((dir (ensure-directories-exist
              (merge-pathnames (format nil "atty/~A/panes/" (server-file-name name "a server"))
                               (state-home)))))
    (ignore-errors (sb-posix:chmod (namestring (merge-pathnames "../" dir)) #o700))
    (uiop:ensure-directory-pathname (merge-pathnames "../" dir))))

(defun server-state-dir (server)
  (state-dir (file-namestring (server-path server))))

(defun tree-file (dir) (merge-pathnames "tree.sexp" dir))

(defun handoff-file (dir) (merge-pathnames "handoff.sexp" dir))

(defun pid-file (dir) (merge-pathnames "pid.sexp" dir))

(defun pane-file (dir id) (merge-pathnames (format nil "panes/~D.sexp" id) dir))

(defun pane-files (dir)
  "Every pane file in DIR with the id it is for."
  (loop :for path :in (directory (merge-pathnames "panes/*.sexp" dir))
        :for id := (parse-integer (pathname-name path) :junk-allowed t)
        :when id :collect (cons id path)))

;;; Files are written whole and renamed into place, so whatever is there is
;;; always a whole file: a crash halfway through a write leaves the last one.

(defun write-form-atomically (path form)
  "Write FORM to PATH through a file beside it, so PATH is never half written.
Answers whether it was written; what went wrong is said to the log."
  (let* ((path (namestring path))
         (tmp (format nil "~A.tmp-~D" path (sb-posix:getpid))))
    (handler-case
        (progn
          (with-open-file (out tmp :direction :output :if-exists :supersede
                                   :external-format :utf-8)
            (sb-posix:chmod tmp #o600)
            (with-standard-io-syntax
              (let ((*print-readably* nil) (*print-pretty* nil))
                (prin1 form out)
                (terpri out)))
            (finish-output out)
            (sb-posix:fsync (sb-sys:fd-stream-fd out)))
          (sb-posix:rename tmp path)
          t)
      (error (e)
        (ignore-errors (delete-file tmp))
        (format *error-output* "~&atty: ~A was not written: ~A~%" path e)
        nil))))

(defun read-state-file (path tag)
  "What is in the state file at PATH, which should begin (TAG version ...).
Answers the form and one of :ok, :missing, :truncated or :wrong-version. A
version this build does not know is moved aside, never deleted: a newer build
may know it."
  (let ((path (namestring path)))
    (if (not (probe-file path))
        (values nil :missing)
        (let ((form (let ((names (names-package)))
                      (unwind-protect
                           (handler-case
                               (with-open-file (in path :external-format :utf-8)
                                 (with-standard-io-syntax
                                   (let ((*read-eval* nil)
                                         (*package* names))
                                     (let ((value (read in)))
                                       (if (eq in (read in nil in)) value :truncated)))))
                             (error () :truncated))
                        (delete-package names)))))
          (cond
            ((eq form :truncated) (values nil :truncated))
            ((or (not (consp form)) (not (consp (cdr form))) (not (integerp (second form))))
             (values nil :truncated))
            ((and (eq (first form) tag) (eql (second form) +state-version+))
             (values form :ok))
            (t
             (ignore-errors
              (sb-posix:rename path (format nil "~A.unread-~A" path
                                            (if (consp form) (second form) "what"))))
             (values nil :wrong-version)))))))

;;; A row as data: its width and the runs of one face in it, with the faces
;;; said once per file. Rows in the scrollback are as wide as the pane was when
;;; they went off its screen, so each says its own width.

(defun face-index (face faces table)
  "Which entry of TABLE FACE is, put there if it is not yet. Nought is no face."
  (if (or (null face) (term:face-default-p face))
      0
      (let ((said (encode-face face)))
        (or (gethash said faces)
            (progn (vector-push-extend said table)
                   (setf (gethash said faces) (1- (fill-pointer table))))))))

(defun encode-row (row faces table)
  "ROW as (width spans), a span being (face-index . text). What is blank in no
face at the end is left off."
  (let* ((width (term:row-width row))
         (end (loop :for x :from (1- width) :downto 0
                    :unless (and (char= #\Space (term:row-char row x))
                                 (zerop (face-index (term:row-face row x) faces table)))
                      :return (1+ x)
                    :finally (return 0)))
         (spans nil)
         (from 0))
    (loop :for x :from 1 :to end
          :do (when (or (= x end)
                        (/= (face-index (term:row-face row x) faces table)
                            (face-index (term:row-face row from) faces table)))
                (push (cons (face-index (term:row-face row from) faces table)
                            (subseq (term:row-chars row) from x))
                      spans)
                (setf from x)))
    (list width (nreverse spans))))

(defun encode-scrollback (term n faces table)
  "Copy saved spans directly from the ring without expanding a temporary grid row."
  (let ((spans nil))
    (multiple-value-bind (width tails continued)
        (term:map-scrollback-spans term n
          (lambda (face text) (push (cons (face-index face faces table) text) spans)))
      (values (list width (nreverse spans)) tails continued))))

(defun decode-row (said seen)
  "A fresh row from what ENCODE-ROW answered, SEEN being the faces as objects."
  (destructuring-bind (width spans) said
    (let ((row (term:make-row width))
          (x 0))
      (dolist (span spans row)
        (let ((face (svref seen (car span)))
              (text (cdr span)))
          (replace (term:row-chars row) text :start1 x)
          (when face
            (fill (term:row-faces row) face :start x :end (min width (+ x (length text)))))
          (incf x (length text)))))))

;;; A pane as data, and back.

(defun last-shown-row (term)
  "The last row of TERM's main screen with anything on it, or -1."
  (let ((grid (if (term:term-in-alt-screen term) (term:term-main-grid term) nil)))
    (loop :for y :from (1- (term:term-height term)) :downto 0
          :for row := (if grid (aref grid y) (term:term-grid-row term y))
          :unless (every (lambda (ch) (char= ch #\Space)) (term:row-chars row))
            :return y
          :finally (return -1))))

(defun main-row (term y)
  (if (term:term-in-alt-screen term)
      (aref (term:term-main-grid term) y)
      (term:term-grid-row term y)))

(defun last-row-on (term)
  "The last row of what TERM shows with anything on it, or -1."
  (loop :for y :from (1- (term:term-height term)) :downto 0
        :unless (every (lambda (ch) (char= ch #\Space))
                       (term:row-chars (term:term-grid-row term y)))
          :return y
        :finally (return -1)))

(defun relative-ages (entries now)
  "ENTRIES, each beginning with a moment on the monotonic clock, with that
moment said as how long ago it was: the clock means nothing to another process."
  (mapcar (lambda (entry) (cons (max 0 (- now (first entry))) (rest entry))) entries))

(defun moments (entries now)
  (mapcar (lambda (entry) (cons (- now (first entry)) (rest entry))) entries))

(defun decode-saved-rows (rows seen tails &optional wraps)
  (loop for said in rows
        for row = (decode-row said seen)
        for i from 0
        when (and tails (= i (caar tails)))
          do (term:restore-tails row (cdr (pop tails)) 0 (term:row-width row))
        when (and wraps (= i (caar wraps)))
          do (let ((end (cdr (pop wraps))))
               (when (typep end '(integer 1 *))
                 (setf (term:row-continued row) (min end (term:row-width row)))))
        collect row))

(defun encode-pane (pane now)
  "PANE as it goes to disk: what it ran and where, what it was called, its
log, and every row it holds, oldest first, with the faces said once."
  (with-term (term pane)
    (if (getf (pane-privacy pane) :persist-output t)
        (encode-pane-output pane term now)
        ;; Keep the layout, but no launch arguments, queued input, screen,
        ;; program state, environment or grants. Restore into a clean shell.
        (list :atty-pane +state-version+ :id (pane-id pane)
              :saved (get-universal-time) :name (pane-name pane)
              :command (default-shell) :privacy (pane-privacy pane)
              :rows (term:term-height term) :cols (term:term-width term)
              :faces #(nil)))))

(defun encode-pane-output (pane term now)
  (let* ((agent (pane-agent pane))
         (replay (safe-to-replay-p pane (pane-command pane)))
         (faces (make-hash-table :test 'equal))
         (table (make-array 8 :adjustable t :fill-pointer 1 :initial-element nil))
         (kept (term:term-scrollback-size term))
         (from (max 0 (- kept +saved-scrollback+)))
         ;; Keep (width spans) readable by older daemons during rollback.
         ;; Store only rows that have extra code points, indexed per grid.
         (behind-wraps nil) (screen-wraps nil)
         (behind-tails nil) (screen-tails nil) (over-tails nil)
         (behind (loop for i from from below kept
                       collect (multiple-value-bind (row tails continued) (encode-scrollback term i faces table)
                                 (when continued (push (cons (- i from) continued) behind-wraps))
                                 (when tails (push (cons (- i from) tails) behind-tails))
                                 row)))
         (shown (loop for y from 0 to (last-shown-row term)
                      for row = (main-row term y)
                      when (term:row-continued row) do (push (cons y (term:row-continued row)) screen-wraps)
                      when (term:row-tails row) do (push (cons y (term:row-tails row)) screen-tails)
                      collect (encode-row row faces table)))
         ;; a full-screen program's screen is what was in front of somebody
         ;; when the server stopped, and the main screen is what was under it
         (in-front (or (pane-cover pane) (and (term:term-in-alt-screen term) term)))
         (over (and in-front
                    (loop for y from 0 to (last-row-on in-front)
                          for row = (term:term-grid-row in-front y)
                          when (term:row-tails row) do (push (cons y (term:row-tails row)) over-tails)
                          collect (encode-row row faces table)))))
    (list :atty-pane +state-version+
          :id (pane-id pane)
          :saved (get-universal-time)
          :privacy (pane-privacy pane)
          :command (if replay (pane-command pane) (default-shell))
          :directory (pane-directory pane)
          :here (pane-here pane)
          :front (when (safe-to-replay-p pane (or (pane-front pane) (pane-kept-front pane)))
                   (if (pane-front pane)
                     (front-with-session (list* :alt (and in-front t)
                                                (pane-front pane)))
                     (pane-kept-front pane)))
          :name (pane-name pane)
          :named (pane-title pane)
          :env (remove-if-not (lambda (entry) (safe-to-replay-p pane entry)) (pane-env pane))
          :secret-role (and replay (pane-secret-role pane))
          :rows (term:term-height term)
          :cols (term:term-width term)
          :alt-screen (and in-front t)
          :programs (pane-programs pane)
          :title (term:term-title term)
          :queued (when (safe-to-replay-p pane (pane-pending-prompt pane)) (pane-pending-prompt pane))
          :told (and (agent::agent-told agent) (agent:agent-heard agent))
          :since-clock (agent:agent-since-clock agent)
          :states (relative-ages (agent:agent-history agent) now)
          :log (relative-ages (pane-log pane) now)
          :faces (coerce table 'simple-vector)
          :behind behind
          :screen shown
          :over over
          :behind-wraps (nreverse behind-wraps)
          :screen-wraps (nreverse screen-wraps)
          :behind-tails (nreverse behind-tails)
          :screen-tails (nreverse screen-tails)
          :over-tails (nreverse over-tails)
          :modes (encode-modes (term:term-modes term)))))

(defun encode-modes (modes)
  (loop :for (key value) :on modes :by #'cddr
        :collect key
        :collect (if (typep value 'term:face) (list :face (encode-face value)) value)))

(defun decode-modes (modes)
  (loop :for (key value) :on modes :by #'cddr
        :collect key
        :collect (if (and (consp value) (eq :face (first value))) (decode-face (second value)) value)))

(defvar *adopted* (make-hash-table)
  "Pane ids to (fd pid): the programs a server that handed over left running.")

(defun fill-rows (term rows)
  (loop :for row :in rows
        :for y :from 0 :below (term:term-height term)
        :do (let ((into (term:term-grid-row term y))
                  (n (min (term:row-width row) (term:term-width term))))
              (term:copy-span into row 0 0 n))))

(defun adopt-pane (form now fd pid)
  "The pane FORM saved, around the program still running on FD as PID: its
screen and its terminal's modes as they were, and nothing started."
  (when (getf (cddr form) :isolated)
    (error "Cannot adopt a pane that required the retired sandbox."))
  (destructuring-bind (&key id command directory here name label named env rows cols programs
                            queued told since-clock states log faces behind screen over behind-wraps screen-wraps behind-tails screen-tails over-tails
                            alt-screen modes &allow-other-keys)
      (nthcdr 2 form)
    (let* ((pane (make-pane command :id id :rows rows :cols cols :directory directory))
           (term (pane-term pane))
           (seen (map 'simple-vector #'decode-face faces)))
      (push-rows-to-scrollback term (decode-saved-rows behind seen behind-tails behind-wraps))
      (fill-rows term (decode-saved-rows screen seen screen-tails screen-wraps))
      (when alt-screen
        (term:term-enter-alt-screen term)
        (fill-rows term (decode-saved-rows over seen over-tails)))
      (when modes (setf (term:term-modes term) (decode-modes modes)))
      (setf (pane-origin pane) :live-handoff
            (pane-fd pane) (pty:nonblocking fd)
            (pane-pid pane) pid
            (pane-here pane) here
            (pane-name pane) (or name label)
            (pane-title pane) named
            (pane-env pane) env
            (pane-secret-role pane) (getf (cddr form) :secret-role)
            (pane-programs pane) programs
            (pane-pending-prompt pane) queued
            (pane-log pane) (moments log now)
            (pane-log-count pane) (length log))
      (let ((agent (pane-agent pane)))
        (when told (agent:agent-hear agent told))
        (setf (agent:agent-history agent) (moments states now)
              (agent::agent-historied agent) (length states)
              (agent:agent-since-clock agent) since-clock)
        (agent:agent-become agent :title named :command command :programs programs))
      #-miser (when (getf (cddr form) :privacy)
                (configure-pane-privacy pane (getf (cddr form) :privacy)))
      pane)))

(defun shell-command-p (command)
  (member (program-name command) +shells+ :test #'string=))

(defun restore-command (form)
  "What a pane brought back from FORM runs, by +RESTORE-COMMAND+."
  (let ((command (getf (nthcdr 2 form) :command))
        (policy +restore-command+))
    (cond ((eq policy :same) command)
          ((functionp policy) (or (funcall policy form) (default-shell)))
          ((and command (shell-command-p command)) command)
          (t (default-shell)))))

(defun resume-command (command &optional kind)
  "What picks up the work of a pane that ran COMMAND, or the agent KIND, when
something is known to."
  (cdr (or (assoc (program-name command) +resume-commands+ :test #'string=)
           (and kind (assoc kind +resume-commands+ :test #'string=)))))

(defun shell-quote (word)
  (if (and (plusp (length word))
           (every (lambda (c) (or (alphanumericp c) (find c "-_./=:,+@%^"))) word))
      word
      (format nil "'~A'" (with-output-to-string (s)
                           (loop :for c :across word
                                 :do (if (char= c #\') (write-string "'\\''" s) (write-char c s)))))))

(defun claude-home ()
  (let ((env (sb-ext:posix-getenv "CLAUDE_CONFIG_DIR")))
    (uiop:ensure-directory-pathname
     (if (and env (plusp (length env))) env (merge-pathnames ".claude/" (user-homedir-pathname))))))

(defun claude-session (pid)
  (let* ((text (ignore-errors
                (uiop:read-file-string (merge-pathnames (format nil "sessions/~D.json" pid)
                                                        (claude-home)))))
         (key "\"sessionId\":\"")
         (at (and text (search key text)))
         (from (and at (+ at (length key))))
         (to (and from (position #\" text :start from))))
    (and to (subseq text from to))))

(defun codex-sessions ()
  (let ((home (sb-ext:posix-getenv "CODEX_HOME")))
    (merge-pathnames "sessions/"
                     (if (and home (plusp (length home)))
                         (uiop:ensure-directory-pathname home)
                         (merge-pathnames ".codex/" (user-homedir-pathname))))))

(defparameter +rollout-name+
  (ppcre:create-scanner "^rollout-[0-9T-]+-([0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12})\\.jsonl$"))

(defun rollout-session (file)
  (when file
    (ppcre:register-groups-bind (id) (+rollout-name+ (file-namestring file))
      (let ((root (ignore-errors (truename (codex-sessions))))
            (actual (ignore-errors (truename file))))
        (and root actual (equal (namestring actual) (namestring file))
             (eql 0 (search (namestring root) (namestring actual))) id)))))

(defun codex-rollout (pid)
  "Only accept one rollout held open by this foreground process. File
timestamps and working directories cannot distinguish concurrent agents."
  (ignore-errors
    (let ((found nil))
      (dolist (fd (directory (format nil "/proc/~D/fd/*" pid) :resolve-symlinks nil) found)
        (let ((path (ignore-errors (truename fd))))
          (when (rollout-session path)
            (when (and found (not (equal found (namestring path))))
              (return nil))
            (setf found (namestring path))))))))

(defun front-with-session (front)
  (let* ((pid (getf front :pid))
         (name (and pid (program-name (first (getf front :words))))))
    (cond ((equal name "claude")
           (let ((session (claude-session pid)))
             (if session (list* :session session front) front)))
          ((equal name "codex")
           (let ((file (codex-rollout pid)))
             (if file (list* :rollout file front) front)))
          (t front))))

(defun without-resuming (words)
  (loop :with skip := nil
        :for word :in words
        :if skip :do (setf skip nil)
        :else :if (member word '("-r" "--resume") :test #'string=)
                :do (setf skip t)
        :else :unless (or (member word '("-c" "--continue") :test #'string=)
                          (and (> (length word) 9) (string= "--resume=" word :end2 9)))
                :collect word))

(defun claude-conversation-p (session)
  (and (directory (merge-pathnames (format nil "projects/*/~A.jsonl" session) (claude-home))) t))

(defun session-command (front)
  (destructuring-bind (&key words session &allow-other-keys) front
    (when (string= "claude" (program-name (first words)))
      (let ((action (cond ((null session) :resume)
                          ((claude-conversation-p session) :resume-session)
                          (t :relaunch))))
        (values (format nil "~{~A~^ ~}~A"
                        (mapcar #'shell-quote (without-resuming words))
                        (case action
                          (:resume " --continue")
                          (:resume-session (format nil " --resume ~A" (shell-quote session)))
                          (t "")))
                action)))))

(defun front-of (form)
  "What was in front of the shell in the pane FORM saved: its words and where
it ran. A pane that ran something else, saved before that was looked at, had
that in front."
  (destructuring-bind (&key command (front nil saw-front) programs &allow-other-keys) (nthcdr 2 form)
    (or front
        (and (not saw-front)
         (let ((line (find-if (lambda (line) (and (plusp (length (program-name line)))
                                                 (not (shell-command-p line))))
                             programs)))
          (and line (list :words (split-words line)))))
        (and command (not (shell-command-p command))
             ;; A pane launch command is shell source, not one executable name.
             ;; Keep it distinct from a captured argv, which must be quoted.
             (list :words (list command) :shell-line command)))))

(defun split-words (line)
  (loop :with at := 0
        :for start := (position #\Space line :start at :test-not #'char=)
        :while start
        :collect (let ((stop (or (position #\Space line :start start) (length line))))
                   (prog1 (subseq line start stop) (setf at stop)))))

(defun retyped-command (form kind here)
  "What a restored shell is given to type, from what was in front of it in the
pane FORM saved, and whether it is entered. Nil when nothing was."
  (let ((front (front-of form))
        (policy +restore-programs+))
    (when front
      (if (functionp policy)
          (funcall policy form)
          (destructuring-bind (&key words directory shell-line &allow-other-keys) front
            (let* ((line (format nil "~{~A~^ ~}" words))
                   (specific (unless (and shell-line (find #\Space shell-line))
                               (multiple-value-list (session-command front))))
                   (policy-command (resume-command line kind))
                   (marker (and policy-command (search "{session}" policy-command)))
                   (id (and (equal (program-name line) "codex")
                            (rollout-session (getf front :rollout))))
                   (resume (cond ((first specific))
                                 (marker (when id
                                           (concatenate 'string (subseq policy-command 0 marker) id
                                                        (subseq policy-command (+ marker 9)))))
                                 (policy-command)
                                 ((and id (equal words '("codex")))
                                  (format nil "codex resume ~A" id))))
                   (text (format nil "~@[cd ~A; ~]~A"
                                 (and directory (not (equal directory here)) (probe-file directory)
                                      (shell-quote directory))
                                 (or resume
                                     (and shell-line (every #'graphic-char-p shell-line) shell-line)
                                     (format nil "~{~A~^ ~}" (mapcar #'shell-quote words))))))
              (let ((enter (unless (and marker (not resume))
                              (case policy
                             (:all t)
                             (:typed nil)
                             (t (or (and resume t)
                                    (and (if (member :alt front) (getf front :alt)
                                             (getf (nthcdr 2 form) :alt-screen)) t)))))))
                (values text enter
                        (cond ((not enter) :staged)
                              ((second specific))
                              ((and resume id (or marker (not policy-command))) :resume-session)
                              (resume :resume)
                              (t :relaunch))))))))))

(defun restore-rule-text (saved command directory same &optional typed entered)
  "What the rule under a restored pane says: when, and when its program is not
what ran there, what did, where, and what brings it back."
  (format nil "restored ~A~@[ · was: ~A~]~@[ in ~A~]~@[ · ~A picks it up~]~@[ · ~A~]"
          (format-day-time (or saved (get-universal-time)))
          (and (not same) (not typed) command)
          (and (not same) (not typed) directory (abbreviate-directory directory))
          (and (not same) (not typed) (resume-command command))
          (and typed (format nil (if entered "~A started again" "~A is typed, Enter runs it")
                             typed))))

(defun divider-row (width text)
  "A row of rule with TEXT set into it, drawn faint: what says where what was
brought back ends and what the program started since begins."
  (let ((row (term:make-row width))
        (face (term:make-face :faint t))
        (said (format nil " ~A " text)))
    (dotimes (x width)
      (setf (term:row-char row x) #\─
            (term:row-face row x) face))
    (loop :for ch :across said
          :for x :from 2 :below width
          :do (setf (term:row-char row x) ch))
    row))

(defun push-rows-to-scrollback (term rows)
  (dolist (row rows) (term:push-scrollback term row)))

(defun write-rows-to-term (term rows)
  "ROWS onto TERM's screen from the cursor down, one a line, the cursor left at
the start of the line after the last: as though the program had written them.
What goes off the top goes behind, the way it would have."
  (dolist (row rows)
    (let ((into (term:term-grid-row term (term:term-cursor-y term)))
          (n (min (term:row-width row) (term:term-width term))))
      (term:copy-span into row 0 0 n)
      (setf (term:term-cursor-x term) 0)
      (term:term-line-feed term))))

(defun decode-pane (form now)
  "A pane from what ENCODE-PANE wrote, with everything it held behind a screen
its program starts afresh on. Answers the pane and a note when anything about
it could not be as it was."
  ;; Never silently relaunch a formerly confined command on the host.
  (when (getf (cddr form) :isolated)
    (error "Cannot restore a pane that required the retired sandbox."))
  (let ((kept (gethash (getf (nthcdr 2 form) :id) *adopted*)))
    (when kept
      (remhash (getf (nthcdr 2 form) :id) *adopted*)
      (return-from decode-pane (adopt-pane form now (first kept) (second kept)))))
  (destructuring-bind (&key id saved command directory here name label named env rows cols
                            programs title queued told since-clock states log
                            faces behind screen over behind-wraps screen-wraps behind-tails screen-tails over-tails &allow-other-keys)
      (nthcdr 2 form)
    (let* ((runs (restore-command form))
           (same (equal runs command))
           (start (find-if (lambda (d) (and d (probe-file d))) (list here directory)))
           (note (and (or here directory) (null start)
                      (format nil "pane ~D was in ~A, which is gone; it starts at home"
                              id (or here directory))))
           (pane (make-pane runs :id id :rows rows :cols cols :directory start))
           (term (pane-term pane))
           (seen (map 'simple-vector #'decode-face faces))
           (agent (pane-agent pane)))
      (when told (agent:agent-hear agent told))
      (setf (agent:agent-history agent) (moments states now)
            (agent::agent-historied agent) (length states)
            (agent:agent-since-clock agent) since-clock)
      (agent:agent-become agent :title (or title named) :command command
                                :programs programs)
      (multiple-value-bind (typed entered action)
          (and (shell-command-p runs)
               (retyped-command form (and (agent:agent-reader agent) (agent:agent-kind agent))
                                start))
        (let ((main (decode-saved-rows screen seen screen-tails screen-wraps))
              (cover-rows (decode-saved-rows over seen over-tails))
              (rule (divider-row cols (restore-rule-text saved command directory same typed entered))))
          ;; what was behind the screen goes behind it; what was on it goes on
          ;; it with the rule under it. A full-screen program started again
          ;; has its screen put back in front, as it was, until it draws its
          ;; own; one that is not has it written under the rest, since it was
          ;; what was in front
          (push-rows-to-scrollback term (decode-saved-rows behind seen behind-tails behind-wraps))
          (if (and typed entered over)
              (progn
                (write-rows-to-term term (append main (list rule)))
                (let ((cover (term:make-term :width cols :height rows :max-scrollback 0)))
                  (fill-rows cover cover-rows)
                  (setf (term:term-cursor-visible cover) nil
                        (pane-cover pane) cover
                        (pane-covered pane) t)))
              (write-rows-to-term term (append main cover-rows (list rule)))))
        (setf (pane-origin pane) :disk
              (pane-restore-action pane) (or action (and typed (if entered :relaunch :staged))
                                             (if (shell-command-p runs) :shell :relaunch))
              (pane-here pane) start
              (pane-typed pane) (and typed (list typed entered))
              (pane-kept-front pane) (and typed (front-of form))
              (pane-name pane) (or name label)
              (pane-title pane) named
              (pane-env pane) env
              (pane-secret-role pane) (getf (cddr form) :secret-role)
              (pane-programs pane) programs
              (pane-pending-prompt pane) (and (or same entered) queued)
              (pane-log pane) (moments log now)
              (pane-log-count pane) (length log))
        (unless (or same typed)
          (pane-push-log pane now '(:atty) :restored (format nil "was: ~A" command))))
      #-miser (when (getf (cddr form) :privacy)
                (configure-pane-privacy pane (getf (cddr form) :privacy)))
      (values pane note))))

(defun make-empty-pane (id rows cols why)
  "A pane standing in for one whose file could not be read."
  (let ((pane (make-pane (default-shell) :id id :rows rows :cols cols)))
    (write-rows-to-term (pane-term pane)
               (list (divider-row cols (format nil "restored; what it held is ~A" why))))
    pane))

;;; The tree as data, and back.

(defun encode-window (window)
  (list :name (window-name window)
        :layout (encode-layout (window-layout window))))

(defun encode-view (session view)
  (let ((shown (view-shown-window session view)))
    (list :window (or (and shown (window-number session shown)) 1)
          :spots (loop :for w :in (session-windows session)
                       :for n :from 1
                       :for spot := (view-spot view w)
                       :when spot
                         :collect (list n (and (car spot) (pane-id (car spot)))
                                        (and (cdr spot) (pane-id (cdr spot)))))
          :bar (view-bar-p view) :rail (view-rail-p view)
          :scrollbars (view-scrollbars-p view) :search-kind (view-field-kind view))))

(defun encode-session (session)
  (let ((seeds (session-seeds session)))
    (dolist (w (session-watchers session))
      (when (watcher-interactive w)
        (setf seeds (kept-seed (watcher-tty w) (watcher-view w) seeds))))
    (list :name (session-name session)
          :windows (mapcar #'encode-window (session-windows session))
          :views (mapcar (lambda (it) (list* :tty (car it) (encode-view session (cdr it)))) seeds))))

(defun encode-tree (server)
  "The server's sessions, windows and panes as they go to disk: without when,
so what it was last written as can be compared to what it is now."
  (list* :atty-state +state-version+
         :server (file-namestring (server-path server))
         :panes-made *panes-made*
         :sessions (mapcar #'encode-session (server-sessions server))
         (when (server-vault-database server)
           (list :secret-database (server-vault-database server)))))

(defun decode-layout (said panes)
  "A layout from what ENCODE-LAYOUT wrote, with PANES the panes by id. A pane
that is not there is left out, and a split left with one part is that part."
  (cond ((integerp said) (gethash said panes))
        ((consp said)
         (let ((parts (remove nil (mapcar (lambda (part) (decode-layout part panes))
                                          (rest said)))))
           (cond ((null parts) nil)
                 ((null (rest parts)) (first parts))
                 (t (make-split (first said) parts)))))
        (t nil)))

(defun decode-window (form panes)
  (destructuring-bind (&key name label layout &allow-other-keys) form
    (let ((layout (decode-layout layout panes)))
      (when layout
        (%make-window :name (or name label) :layout layout)))))

(defun decode-view (form windows)
  (destructuring-bind (&key window spots (bar t) (rail t) (scrollbars t) search-kind &allow-other-keys) form
    (let ((view (make-view :bar-p bar :rail-p rail :scrollbars-p scrollbars
                           :field-kind (or search-kind 0)))
          (shown (or (and (integerp window) (nth (1- window) windows)) (first windows))))
      (when shown
        (setf (view-window view) (window-id shown)
              (view-at view) (position shown windows)
              (view-spots view)
              (loop :for (n focus zoomed) :in spots
                    :for w := (and (integerp n) (nth (1- n) windows))
                    :when w
                      :collect (let ((in (window-panes w)))
                                 (list* (window-id w) (find focus in :key #'pane-id)
                                        (find zoomed in :key #'pane-id))))))
      view)))

(defun decode-session (server form panes)
  (destructuring-bind (&key name windows views bar (rail t) scrollbars search-kind window
                       &allow-other-keys)
      form
    (let* ((pairs (loop :for w :in windows
                        :for made := (decode-window w panes)
                        :when made :collect (cons made w)))
           (kept (mapcar #'car pairs)))
      (when kept
        (%make-session :name name :socket (server-path server) :server server
                       :windows kept
                       :seeds (if views
                                  (mapcar (lambda (v) (cons (getf v :tty) (decode-view v kept))) views)
                                  (list (cons nil (decode-view
                                                   (list :window window :bar bar :rail rail
                                                         :scrollbars scrollbars :search-kind search-kind
                                                         :spots (loop :for (nil . w) :in pairs
                                                                      :for n :from 1
                                                                      :collect (list n (getf w :focus)
                                                                                     (getf w :zoomed))))
                                                   kept)))))))))

(defun tree-pane-ids (tree)
  "Every pane id the saved TREE names, in the order the layouts name them."
  (let ((ids nil))
    (labels ((walk (said)
               (cond ((integerp said) (pushnew said ids))
                     ((consp said) (mapc #'walk (rest said))))))
      (dolist (session (getf (nthcdr 2 tree) :sessions))
        (dolist (window (getf session :windows))
          (walk (getf window :layout)))))
    (nreverse ids)))

;;; Saving: the tree when it has changed, each pane when it has been quiet a
;;; moment or has gone unsaved long enough, and everything when the server
;;; stops.

;;; Starting afresh, and what was saved when nothing is running.
