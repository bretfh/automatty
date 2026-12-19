;;;; Named starter layouts. Create once, then use the ordinary session.
(in-package #:atty)

(defparameter +workspace-layouts+
  '(("minimal" ("terminal" "shell"))
    ("dev" ("build" "editor" "tests") ("run" "server"))
    ("ops" ("services" "console" "logs") ("checks" "metrics" "probes"))
    ("agents" ("pair" "author" "reviewer") ("verify" "tests"))))

(defun workspace-form (kind name)
  (let ((layout (assoc kind +workspace-layouts+ :test #'equal)))
    (unless layout (error "Unknown template. Choose dev, ops, agents or minimal."))
    (list :session name :windows
          (loop for (title . roles) in (cdr layout)
                for panes = (loop for role in roles collect (list :pane nil :name role))
                collect (list :window title :layout
                              (if (cdr panes) (list :columns :parts panes) (first panes)))))))

(defcommand (create-workspace :unlisted) (kind name)
  (let ((server (here-server)) (form (workspace-form kind name)) (directory *caller-directory*))
    (on-server server
               (lambda ()
                 (unless (session-named server name)
                   (make-declared-session server form directory nil))))))

(defun workspace-command (args)
  (let ((kind (first args)) (name (or (second args) (first args))))
    (cond ((or (null kind) (equal kind "--help"))
           (format t "atty workspace <template> [name]~%New panes start shells. Existing sessions resume unchanged.~%")
           (dolist (entry +workspace-layouts+)
             (format t "  ~10A ~{~A~^  /  ~}~%" (first entry) (mapcar #'first (rest entry)))))
          (t
           (when (or (cddr args) (zerop (length name))) (error "Expected a template and optional session name"))
           (workspace-form kind name)
           (let ((path (ensure-server)))
             (ran (run-in-server "create workspace" (list kind name)))
             (report-exit-reason name (attach-through-restarts path :name name)))))))
