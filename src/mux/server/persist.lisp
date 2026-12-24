;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

(defun restore-panes (server dir tree now)
  "Every pane the saved TREE names, by id, from its own file; one whose file
is missing or unreadable comes back empty, and the server's notes say so."
  (let ((panes (make-hash-table)))
    (dolist (id (tree-pane-ids tree) panes)
      (multiple-value-bind (form status) (read-state-file (pane-file dir id) :atty-pane)
        (case status
          (:ok
           (multiple-value-bind (pane note) (decode-pane form now)
             (setf (gethash id panes) pane)
             (when note (push (list note :warning) (server-notes server)))))
          (t
           (setf (gethash id panes)
                 (make-empty-pane id 24 80
                                  (if (eq status :missing) "not on disk" "unreadable")))
           (push (list (format nil "pane ~D came back empty: its file ~A" id
                               (if (eq status :missing) "was not there" "could not be read"))
                       :warning)
                 (server-notes server))))))))

(defun restore-state (server &optional (dir (server-state-dir server)))
  "Bring back what the server called by DIR's name held when it was last
saved. Answers the sessions, and puts what could not be as it was in the
server's notes for whoever attaches first."
  (flet ((note (control &rest args)
           (push (list (apply #'format nil control args) :warning) (server-notes server))
           nil))
    (multiple-value-bind (tree status) (read-state-file (tree-file dir) :atty-state)
      (case status
        (:missing nil)
        (:truncated (note "~A could not be read; nothing was brought back" (tree-file dir)))
        (:wrong-version (note "~A was written by another build and was moved aside" (tree-file dir)))
        (t
         (let* ((now (now-ms))
                (panes (restore-panes server dir tree now))
                (sessions (loop :for form :in (getf (nthcdr 2 tree) :sessions)
                                :for session := (decode-session server form panes)
                                :when session :collect session)))
           #-miser
           (let ((path (getf (cddr tree) :secret-database)))
             (when (and (stringp path) (uiop:absolute-pathname-p path)
                        (server-vault server) (ad-hoc-p (server-vault server)))
               ;; A password, an access grant or an unlock never survives a restart.
               (setf (server-vault-database server) path
                     (server-vault server) (make-instance 'keepass-vault :database path :ad-hoc t))))
           (setf *panes-made* (max *panes-made* (or (getf (nthcdr 2 tree) :panes-made) 0)
                                  (reduce #'max (tree-pane-ids tree) :initial-value 0)))
           (dolist (session sessions)
             (dolist (pane (session-panes session))
               (session-start-pane session pane)))
           (sb-ext:atomic-update (server-sessions server) (lambda (all) (append all sessions)))
           (setf (server-had-sessions server) (or (server-had-sessions server) (and sessions t))
                 (server-tree-saved server) (encode-tree server))
           (dolist (session sessions)
             (dolist (pane (session-panes session))
               (run-hook 'pane-started session pane)))
           (run-hook 'server-restored server sessions)
           sessions))))))

(defstruct pending-save thread pane tree at)

(defun finish-periodic-save (server &key wait)
  "The checkpoint lock protects the writer slot. Explicit saves must
join the older writer before touching any of the same files."
  (let* ((job (server-pending-save server))
         (thread (and job (pending-save-thread job))))
    (when thread
      (when (and (not wait) (sb-thread:thread-alive-p thread))
        (return-from finish-periodic-save nil))
      (let ((ok (sb-thread:join-thread thread :default nil))
            (pane (pending-save-pane job)))
        (setf (server-pending-save server) nil)
        (when pane
          (if ok (setf (pane-saved-at pane) (pending-save-at job))
              (setf (pane-save-soon pane) t)))
        (when (and ok (pending-save-tree job))
          (setf (server-tree-saved server) (pending-save-tree job)))))
    t))

(defun write-saved-tree (dir tree)
  "Prune only after publishing this exact layout. Never inspect live panes here."
  (when (write-form-atomically (tree-file dir)
                               (list* :atty-state +state-version+
                                      :saved (get-universal-time)
                                      (cddr tree)))
    (let ((live (tree-pane-ids tree)))
      (loop :for (id . path) :in (pane-files dir)
            :unless (member id live) :do (ignore-errors (delete-file path))))
    t))

(defun save-tree (server &optional (dir (server-state-dir server)) force)
  "Write the tree if changed or forced. Return true only after a successful write."
  (sb-thread:with-recursive-lock ((server-save-lock server))
    (finish-periodic-save server :wait t)
    (let ((tree (encode-tree server)))
      (when (or force (not (equal tree (server-tree-saved server))))
        (run-hook 'server-saving server)
        (when (write-saved-tree dir tree)
          (setf (server-tree-saved server) tree)
          t)))))

(defun save-pane (server pane now &optional (dir (server-state-dir server)))
  (sb-thread:with-recursive-lock ((server-save-lock server))
    (finish-periodic-save server :wait t)
    (setf (pane-save-soon pane) nil)
    (when (write-form-atomically (pane-file dir (pane-id pane)) (encode-pane pane now))
      (setf (pane-saved-at pane) now)
      t)))

(defun pane-changed-at (pane)
  (max (pane-moved-at pane) (pane-touched pane)))

(defun save-due-p (pane now)
  "Whether PANE has changed since it was saved and has either been quiet for
+SAVE-QUIET-AFTER+ or gone unsaved for +SAVE-AT-MOST-EVERY+."
  (let ((changed (pane-changed-at pane)))
    (and (> changed (pane-saved-at pane))
         (or (pane-save-soon pane)
             (>= (- now changed) +save-quiet-after+)
             (>= (- now (pane-saved-at pane)) +save-at-most-every+)))))

(defun next-pane-to-save (server now)
  (let ((due (loop :for session :in (server-sessions server)
                   :append (remove-if-not (lambda (p) (save-due-p p now))
                                          (session-panes session)))))
    (when due
      (or (find-if #'pane-save-soon due)
          (reduce (lambda (a b) (if (<= (pane-saved-at a) (pane-saved-at b)) a b))
                  due)))))

(defun save-due (server now &optional (dir (server-state-dir server)))
  "Synchronously save the changed tree and one due pane."
  (sb-thread:with-recursive-lock ((server-save-lock server))
    (save-tree server dir)
    (let ((pane (next-pane-to-save server now)))
      (when pane (save-pane server pane now dir)))))

(defun periodic-save (server now &optional (write-pane #'write-form-atomically))
  "Snapshot at most one pane on its owner. Keep at most one write in
flight per server, even if the disk stalls for many timer ticks."
  (sb-thread:with-recursive-lock ((server-save-lock server) :wait-p nil)
    (when (finish-periodic-save server)
      (let* ((current (encode-tree server))
             (tree (unless (equal current (server-tree-saved server)) current))
             (pane (next-pane-to-save server now)))
        (when (or pane tree)
          (when tree (run-hook 'server-saving server))
          (let* ((dir (server-state-dir server))
                 (path (and pane (pane-file dir (pane-id pane))))
                 (form (and pane (encode-pane pane now)))
                 (thread
                   (sb-thread:make-thread
                    (lambda ()
                      (handler-case
                          (and (or (not form) (funcall write-pane path form))
                               (or (not tree) (write-saved-tree dir tree)))
                        (error (e)
                          (format *error-output* "~&atty: periodic save failed: ~A~%" e)
                          nil)))
                    :name "writing Automatty state")))
            (when pane (setf (pane-save-soon pane) nil))
            (setf (server-pending-save server)
                  (make-pending-save :thread thread :pane pane :tree tree :at now))))))))

(defun save-all (server &optional (dir (server-state-dir server)))
  "The tree and every pane, now. The tree is written whether or not it changed,
so when it says it was saved is when everything was."
  (sb-thread:with-recursive-lock ((server-save-lock server))
    (let ((now (now-ms)) (complete t))
      (dolist (session (server-sessions server))
        (dolist (pane (session-panes session))
          (unless (save-pane server pane now dir)
            (setf complete nil))))
      ;; Do not publish a new tree or prune the previous files after a failed write.
      (and complete (save-tree server dir t)))))

(defun checkpoint-ready-p (server)
  "Leave the live sessions alone if we cannot save them before a requested exit."
  (or (not (server-saving server))
      (handler-case (save-all server)
        (error (e) (format *error-output* "~&atty: save failed: ~A~%" e) nil))))

(defparameter +save-tick+ 1000
  "Milliseconds between looks at what is owed a save, while anything is.")

(declaim (ftype (function (server) boolean) saves-owed-p))
(defun saves-owed-p (server)
  (and (server-saving server)
       (or (not (null (server-pending-save server)))
           (loop :for session :in (server-sessions server)
                 :thereis (loop :for pane :in (session-panes session)
                                :thereis (> (pane-changed-at pane) (pane-saved-at pane)))))))

(defun pane-touch (pane)
  "PANE changed in something other than its screen: its name, its log."
  (setf (pane-touched pane) (now-ms)))

(defun move-state-aside (&optional (name (server-name)))
  "Put the state of the server called NAME out of the way, so it starts with
nothing. Answers where it went, or nil when there was none."
  (let* ((dir (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "atty/~A/" (server-file-name name "a server")) (state-home))))
         (aside (merge-pathnames
                 (format nil "atty/~A.fresh-~A/" (server-file-name name "a server")
                         (multiple-value-bind (s m h day month year) (get-decoded-time)
                           (format nil "~D~2,'0D~2,'0DT~2,'0D~2,'0D~2,'0D" year month day h m s)))
                 (state-home))))
    (when (probe-file dir)
      (sb-posix:rename (string-right-trim "/" (namestring dir))
                       (string-right-trim "/" (namestring aside)))
      aside)))

(defun delete-saved-session (session-name &optional (name (server-name)))
  "Take the session called SESSION-NAME out of what was saved for the server
called NAME, its panes' files with it. Answers whether it was there."
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "atty/~A/" (server-file-name name "a server")) (state-home)))))
    (multiple-value-bind (tree status) (read-state-file (tree-file dir) :atty-state)
      (when (eq status :ok)
        (let* ((sessions (getf (nthcdr 2 tree) :sessions))
               (gone (find session-name sessions :key (lambda (s) (getf s :name)) :test #'equal)))
          (when gone
            (let ((ids nil))
              (labels ((walk (said)
                         (cond ((integerp said) (pushnew said ids))
                               ((consp said) (mapc #'walk (rest said))))))
                (dolist (w (getf gone :windows)) (walk (getf w :layout))))
              (dolist (id ids) (ignore-errors (delete-file (pane-file dir id)))))
            (let ((left (remove gone sessions)))
              (if left
                  (write-form-atomically (tree-file dir)
                                         (list* :atty-state +state-version+
                                                :saved (get-universal-time)
                                                (let ((rest (copy-list (cddr tree))))
                                                  (setf (getf rest :sessions) left)
                                                  (remf rest :saved)
                                                  rest)))
                  (ignore-errors (delete-file (tree-file dir)))))
            t))))))

(defun saved-sessions (&optional (name (server-name)))
  "What was saved for the server called NAME: (name windows panes saved-at)
rows, or nothing."
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "atty/~A/" (server-file-name name "a server")) (state-home)))))
    (multiple-value-bind (tree status) (read-state-file (tree-file dir) :atty-state)
      (when (eq status :ok)
        (loop :for session :in (getf (nthcdr 2 tree) :sessions)
              :collect (list (getf session :name)
                             (length (getf session :windows))
                             (length (let ((ids nil))
                                       (labels ((walk (said)
                                                  (cond ((integerp said) (pushnew said ids))
                                                        ((consp said) (mapc #'walk (rest said))))))
                                         (dolist (w (getf session :windows))
                                           (walk (getf w :layout))))
                                       ids))
                             (getf (nthcdr 2 tree) :saved)))))))
