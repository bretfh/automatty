;;;; Client-side directory. Only the foreground client owns SSH processes.
(in-package #:atty)

(defstruct endpoint name path host remote process worker
  (due 0) seen panes invalidated (status :checking) paused)

(defun stop-forward (link)
  (let ((p (shiftf (endpoint-process link) nil)))
    (when p
      (when (sb-ext:process-alive-p p) (sb-ext:process-kill p 15))
      (sb-ext:process-wait p)
      (sb-ext:process-close p))
    ;; SSH leaves its socket behind. Only touch the private forwarding directory.
    (when (and (endpoint-host link) (endpoint-path link))
      (ignore-errors (delete-file (endpoint-path link))))))

(defun start-forward (link)
  (stop-forward link)
  (setf (endpoint-process link)
        (sb-ext:run-program
         "ssh" (list "-NT" "-S" "none" "-o" "BatchMode=yes" "-o" "ExitOnForwardFailure=yes"
                     "-o" "ConnectTimeout=5" "-o" "ServerAliveInterval=10"
                     "-o" "ServerAliveCountMax=2" "-L"
                     (format nil "~A:~A" (endpoint-path link) (endpoint-remote link))
                     "--" (endpoint-host link))
         :search t :wait nil :input nil :output nil :error nil)))

(defun endpoint-arguments (file)
  "A list of endpoint declarations, read as data. No shell or init evaluation."
  (with-open-file (in file :external-format :utf-8)
    (with-standard-io-syntax
      (let* ((*read-eval* nil)
             (specs (read in)))
        (unless (eq :eof (read in nil :eof)) (error "Expected one list in ~A" file))
        (loop for spec in specs
              unless (and (consp spec)
                          (case (car spec) (:ssh (= 4 (length spec))) (:socket (= 3 (length spec))))
                          (every #'stringp (cdr spec)))
                do (error "Invalid endpoint in ~A" file)
              append (cons (if (eq (car spec) :ssh) "--ssh" "--socket") (cdr spec)))))))

(defun server-endpoints (args)
  (let ((links nil))
    (labels ((add (name path &optional host remote)
               (when (or (zerop (length name)) (find name links :key #'endpoint-name :test #'equal))
                 (error "Empty or duplicate server name ~S" name))
               (push (make-endpoint :name name :path path :host host :remote remote) links)))
      (dolist (path (inventory-paths)) (add (file-namestring path) (namestring path)))
      (loop while args for flag = (pop args)
            for name = (pop args) for target = (unless (equal flag "--file") (pop args))
            do (cond
                 ((and name (equal flag "--file"))
                  (setf args (append (endpoint-arguments name) args)))
                 ((and target (equal flag "--socket") (eql 0 (position #\/ target)))
                  (add name target))
                 ((and target (equal flag "--ssh") (plusp (length target))
                       (not (char= #\- (char target 0)))
                       (first args) (eql 0 (position #\/ (first args)))
                       (not (find #\: (first args))))
                  (add name nil target (pop args)))
                 (t (error "Use --socket NAME /path or --ssh NAME HOST /remote/path")))))
    (nreverse links)))

(defun fetch-endpoint (path)
  (find :panes (request path '((:panes)) :patience 2
                         :done (lambda (f) (eq :panes (first f)))) :key #'first))

(defun endpoint-ready-p (link)
  (and (eq :online (endpoint-status link)) (not (endpoint-paused link))
       (< (- (now-ms) (endpoint-seen link)) 4000)))

(defun refresh-endpoints (links)
  ;; Each completed request becomes visible independently. A slow remote
  ;; never holds a snapshot of another server behind its deadline.
  (let ((now (now-ms)))
    (dolist (link links)
      (let ((thread (endpoint-worker link)))
        (when (and thread (not (sb-thread:thread-alive-p thread)))
          (let ((reply (ignore-errors (sb-thread:join-thread thread))))
            (setf (endpoint-worker link) nil)
            (unless (or (shiftf (endpoint-invalidated link) nil) (endpoint-paused link))
              (setf (endpoint-due link) (+ now (if reply 1000 2000))
                    (endpoint-status link) (if reply :online :offline))
              (when reply
                (setf (endpoint-panes link) (second reply) (endpoint-seen link) now)))))))
    (loop with room = (- 4 (count-if #'endpoint-worker links))
          for link in (sort (copy-list links) #'< :key #'endpoint-due)
          while (plusp room)
          when (and (not (endpoint-paused link)) (not (endpoint-worker link))
                    (<= (endpoint-due link) now))
          do (let ((path (endpoint-path link)))
               (cond ((and (endpoint-host link)
                           (not (and (endpoint-process link)
                                     (sb-ext:process-alive-p (endpoint-process link)))))
                      (setf (endpoint-due link) (+ now 3000)
                            (endpoint-status link) :offline)
                      (when (ignore-errors (start-forward link))
                        (setf (endpoint-due link) (+ now 400)
                              (endpoint-status link) :connecting)))
                     (t (decf room)
                        (setf (endpoint-worker link)
                              (sb-thread:make-thread (lambda () (fetch-endpoint path))
                                                     :name "atty server status"))))))))

(defun server-rows (links)
  (loop for link in links append
        (loop for pane in (or (endpoint-panes link) '(nil))
              collect (list link pane))))

(defun server-row-key (row)
  (let ((pane (second row)))
    (list (endpoint-name (first row)) (getf pane :generation) (getf pane :session) (getf pane :id))))

(defun endpoint-text (text)
  (remove-if (lambda (c) (or (< (char-code c) 32) (<= 127 (char-code c) 159))) text))

(defun attention-rows (rows)
  (stable-sort (loop for row in rows
                     when (and (endpoint-ready-p (first row))
                               (eq :blocked (getf (second row) :state)))
                       collect row)
               #'> :key (lambda (row) (or (getf (second row) :for) 0))))

(defun server-question (pane)
  (let ((asks (getf pane :asks)))
    (or (getf asks :subject) (getf asks :question) (first (getf asks :detail))
        "Open the terminal to review")))

(defun server-row-widget (row active width &optional waiting)
  (destructuring-bind (link pane) row
    (let* ((seen (endpoint-seen link))
           (age (and seen (floor (- (now-ms) seen) 1000)))
           (status (cond ((endpoint-paused link) :paused)
                         ((endpoint-ready-p link) (or (getf pane :state) :empty))
                         (seen :stale)
                         (t (endpoint-status link))))
           (title (if pane (if waiting (server-question pane) (or (getf pane :name) (getf pane :says) ""))
                      (or (endpoint-host link) (endpoint-path link))))
           (state (format nil "~A ~(~10A~)" (case status
                                               (:working "◐") (:blocked "▲") (:idle "●") (t "·"))
                          status)))
      (flet ((cell (text face) (atty/ui:label (endpoint-text text)
                                              :face (if active :ws-active face))))
        (bar-button
         (server-row-key row)
         (atty/ui:row :spacing 0
                      (cell (format nil " ~A ~13A" (if active "›" " ")
                                    (truncate-string (endpoint-name link) 12)) :strong)
                      (cell state (state-face status))
                      (cell (format nil "~5@A   " (cond (waiting (format-duration (or (getf pane :for) 0))) (age (format nil "~Ds" age)) (t "—"))) :quiet)
                      (cell (format nil "~22A" (if pane (truncate-string (row-address pane) 21) ""))
                            :strong)
                      (cell (format nil "~VA" (max 1 (- width 58)) (truncate-string title (max 1 (- width 59))))
                            :default)))))))

(defun server-detail (row width)
  ;; This is a preview. The client never sends an answer to a cached row.
  (let* ((pane (second row))
         (line (format nil "  ~A  /  ~A   ·   ~A"
                       (endpoint-name (first row)) (or (getf pane :name) (getf pane :says) "")
                       (or (getf (getf pane :asks) :question) (server-question pane)))))
    (atty/ui:column :align :stretch :spacing 0 :background-color (bar-face :bg-dim)
      (slot (endpoint-text line) width :face :strong)
      (slot (endpoint-text
             (format nil "  ~A"
                     (or (and (getf (getf pane :asks) :options)
                              (format nil "~{~A~^     ~}"
                                      (loop for (n label) in (getf (getf pane :asks) :options)
                                            collect (format nil "~D  ~A" n label))))
                         "Open the live pane for details"))) width :face :key-hint))))

(defun servers-tree (rows selected height width changed waiting queued links profiles message)
  (let* ((current (nth selected rows))
         (missing (count-if-not #'endpoint-ready-p links))
         (preview (and current waiting (>= height 10)))
         (room (max 1 (- height (if preview 5 3))))
         (start (* room (floor selected room))))
    (flet ((button (id label &optional (face :key-hint))
             (bar-button id (atty/ui:label label :face face))))
      (apply #'atty/ui:column :align :stretch :spacing 0 :background-color (bar-face :bg)
             (append
              (list (band (list (button :all " λ servers " (if waiting :strong :mode-prompt))
                                (button :waiting (format nil " ▲ ~D waiting " (length queued))
                                        (if waiting :chip-blocked :strong))
                                (when (> width 60)
                                  (atty/ui:label
                                   (format nil "   ~D / ~D online" (- (length links) missing) (length links))
                                   :face (if (plusp missing) :state-blocked-strong :here))))
                          (button :quit " q Quit " :strong) :ground :bg-active)
                    (atty/ui:label
                     (cond (message message)
                           (changed " Selection changed. Enter to confirm the new row.")
                           (waiting "   Server       State        Wait   Session / pane        Question")
                           (t "   Server       State        Seen   Session / pane        Name")) :face :quiet))
              (if rows
                  (loop for row in (nthcdr start rows) for i from start repeat room
                        collect (server-row-widget row (= i selected) width waiting))
                  (list (atty/ui:label
                         (cond ((not waiting) " No servers found. Press r to scan again.")
                               ((plusp missing) " No known requests. Some servers are unavailable.")
                               (t " No waiting panes on connected servers."))
                         :face :quiet)))
              (list (atty/ui:gap))
              (when preview (list (server-detail current width)))
              (list (band (list (and current (endpoint-ready-p (first current)) (getf (second current) :generation)
                                     (button :enter (if waiting " Enter Review " " Enter Attach ") :ws-active))
                                (button :toggle (if waiting " w All panes " " w Waiting "))
                                (when (and profiles (> width 64)) (button :profiles " f Connect file "))
                                (when (> width 47) (button :refresh " r Refresh "))
                                (when (and current (not waiting))
                                  (button :pause (if (endpoint-paused (first current)) " d Connect " " d Pause "))))
                          (when (and (> width 68) current)
                            (atty/ui:label (format nil " ↑↓ ~D / ~D " (1+ selected) (length rows))
                                           :face :quiet)))))))))

(defun choose-server (links poll waiting profiles message)
  (let ((pending "") (selection nil) (pressed nil) (was nil) (changed nil))
    (loop until tty:*asked-to-stop* do
      (refresh-endpoints links)
      (multiple-value-bind (height width) (terminal-size tty:+stdin+)
        (let* ((all (server-rows links))
               (queued (attention-rows all))
               (rows (if waiting queued all))
               (exact (position selection rows :key #'server-row-key :test #'equal))
               (index (or exact (position (first selection) rows :test #'equal
                                          :key (lambda (row) (endpoint-name (first row)))) 0))
               (tree (servers-tree rows index height width
                                   (or changed (and selection (second selection) (not exact) (setf changed t)))
                                   waiting queued links profiles message)))
          (setf was (nth-value 1 (draw-client-tree tree width height was)))
          (labels ((select (i)
                     (when rows (setf changed nil selection (server-row-key (nth (mod i (length rows)) rows)))))
                   (act (action)
                     (setf message nil)
                     (let* ((i (or (position selection rows :key #'server-row-key :test #'equal) index))
                            (row (nth i rows)) (link (first row)))
                       (case action
                         ((:escape :quit #\q #\Q) (return-from choose-server nil))
                         ((:profiles #\f)
                          (when profiles (return-from choose-server (values :profiles waiting links))))
                         ((:toggle :all :waiting #\w)
                          (setf waiting (case action (:all nil) (:waiting t) (t (not waiting)))
                                selection nil changed nil pressed nil)
                          (return-from choose-server (values :toggle waiting links)))
                         ((:down :tab #\j) (select (1+ i)))
                         ((:up #\k) (select (1- i)))
                         ((:refresh #\r)
                          (dolist (item links) (setf (endpoint-due item) 0))
                          (dolist (path (inventory-paths))
                            (unless (find (file-namestring path) links :test #'equal :key #'endpoint-name)
                              (setf links (append links (list (make-endpoint :name (file-namestring path)
                                                                           :path (namestring path))))))))
                         ((:pause #\d)
                          (when link
                            (setf (endpoint-invalidated link) (not (null (endpoint-worker link)))
                                  (endpoint-paused link) (not (endpoint-paused link))
                                  (endpoint-due link) 0 (endpoint-status link) :checking)
                            (when (endpoint-host link) (stop-forward link))))
                         (:enter
                          (if changed
                              (setf changed nil)
                              (when (and row (endpoint-ready-p link) (getf (second row) :generation))
                                (return-from choose-server (values row waiting links)))))
                         (otherwise
                          (when (and (consp action) (find action rows :test #'equal :key #'server-row-key))
                            (setf changed nil selection action)
                            (act :enter))))))
                   (handle (event)
                     (cond ((and (characterp event) (= 3 (char-code event))) (act :quit))
                           ((atom event) (act event))
                           ((eq (car event) :mouse)
                            (let ((e (cdr event)))
                              (cond ((getf e :wheel) (act (getf e :wheel)))
                                    ((and (eq :left (getf e :button)) (not (getf e :drag)))
                                     (let* ((b (button-at tree (getf e :y) (getf e :x)))
                                            (id (and b (bar-button-runs b))))
                                       (if (getf e :release)
                                           (when (equal id (shiftf pressed nil)) (act id))
                                           (setf pressed id)))))))
                           (t (act (car event))))))
            (when rows (setf selection (server-row-key (nth index rows))))
            (setf pending (client-events poll pending 180 #'handle))
            (unless pending (return))))))))

(defun servers-command (args)
  (when (member "--help" args :test #'equal)
    (format t "atty servers [--waiting] [--file FILE] [--socket NAME /path] [--ssh NAME HOST /remote/socket] ...~%")
    (format t "Press f to connect entries in your atty/servers.sexp config file.~%")
    (format t "Use arrows or the wheel, w to toggle waiting, Enter to open, d to pause/resume, r to rescan, q to leave.~%")
    (return-from servers-command))
  (unless (and (tty:terminal-p tty:+stdin+) (tty:terminal-p tty:+stdout+))
    (error "servers needs a terminal. Use atty agent list --all-servers --json for scripts."))
  (let* ((waiting (equal "--waiting" (first args)))
         (links (server-endpoints (if waiting (rest args) args)))
         (profiles (and (not (member "--file" args :test #'equal))
                        (probe-file (merge-pathnames "servers.sexp" (config-dir)))))
         (message nil)
         (theme (atty/ui:active))
         (poll (tty:make-waiting 2))
         (dir nil))
    (unwind-protect
         (progn
           (setf (atty/ui:active) :harbor)
           (loop
             (when (and (not dir) (some #'endpoint-host links))
               (let ((path (format nil "~A.links-~D" (socket-directory) (sb-posix:getpid))))
                 (sb-posix:mkdir path #o700)
                 (setf dir path)))
             (loop for link in links for i from 0
                   when (and (endpoint-host link) (null (endpoint-path link)))
                     do (setf (endpoint-path link) (format nil "~A/~D" dir i)))
             (multiple-value-bind (row mode latest)
                 (tty:with-host (tty:+stdin+ :to tty:+stdout+)
                   (choose-server links poll waiting profiles (shiftf message nil)))
               (unless row (return))
               (setf waiting mode links latest)
               (when (eq row :profiles)
                 (handler-case
                     (let ((extra (server-endpoints (list "--file" profiles))))
                       (setf links (append links
                                           (remove-if (lambda (item)
                                                        (find (endpoint-name item) links
                                                              :test #'equal :key #'endpoint-name))
                                                      extra))
                             profiles nil))
                   (error () (setf message " Cannot load servers.sexp. Check names, paths and syntax."))))
               (unless (member row '(:toggle :profiles))
                 (let* ((link (first row)) (pane (second row))
                        (*server-name* (endpoint-name link)))
                   (setf (endpoint-due link) 0 (endpoint-status link) :checking
                         (endpoint-invalidated link) (not (null (endpoint-worker link))))
                   (handler-case
                       (case (attach (endpoint-path link) :name (getf pane :session)
                                     :visit (list* (getf pane :generation) (getf pane :id)
                                                   (when waiting (list t))))
                         (:asked-to-stop (return))
                         (:attention (setf waiting t))
                         (:servers (setf waiting nil)))
                     (error () (setf (endpoint-status link) :offline))))))))
      (setf (atty/ui:active) theme)
      (tty:free-waiting poll)
      (dolist (link links) (when (endpoint-host link) (ignore-errors (stop-forward link))))
      (when dir (ignore-errors (sb-posix:rmdir dir))))))
