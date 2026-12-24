;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

;;; The agent commands: what the panes' UI does, run by name from a command
;;; line, so a program in a pane can do for another what a person does at the
;;; keyboard. Each says what it has to say, and that is what is printed.

(defun pane-at-address (server address)
  "The pane ADDRESS names, by numbers or by names, and its session. A pane named
alone is looked for in the caller's session first."
  (multiple-value-bind (name id window n) (parse-pane-address address)
    (let* ((here (and *caller*
                      (let ((s (nth-value 1 (pane-by-address server *caller*))))
                        (and s (session-name s)))))
           (found (loop :for session :in (server-sessions server)
                        :append (loop :for w :in (session-windows session)
                                      :for k :from 1
                                      :append (loop :for p :in (window-panes w)
                                                    :for i :from 1
                                                    :when (address-fits-p name id window n
                                                                          (session-name session) k (window-name w)
                                                                          i (pane-name p) (pane-id p))
                                                      :collect (cons p session)))))
           (it (one-fitting address found
                            (lambda (f) (equal here (session-name (cdr f))))
                            (lambda (f) (pane-address-of (cdr f) (car f))))))
      (and it (values (car it) (cdr it))))))

(defun address-pane (address &optional (capability :agent-access))
  (declare (ignorable capability))
  (unless address (error "which pane? <session>:<window>.<pane>, as atty agent list says"))
  (multiple-value-bind (pane session) (pane-at-address (here-server) address)
    (unless pane (error "there is no pane called ~A running" address))
    #-miser (unless (pane-allows pane capability) (error "Private pane."))
    (values pane session)))

(defcommand (agent-list :unlisted) (&rest args)
  "every pane, what it is and what it is doing: [--blocked] [--session <name>] [--json]"
  (print-agent-list (pane-rows (here-server) (now-ms)) args))

(defun print-agent-list (rows args &key qualified)
  "One renderer for the server command and client-side inventory."
  (let* ((rows (if (flag-p args "--blocked")
                   (remove-if-not (lambda (r) (eq :blocked (getf r :state))) rows)
                   rows))
         (rows (let ((only (option-value args "--session")))
                 (if only (remove-if-not (lambda (r) (equal only (getf r :session))) rows) rows))))
    (cond
      ((and (flag-p args "--json") (null rows))
       (format t "[]~%"))
      ((flag-p args "--json")
       (to-json (mapcar (lambda (r)
                          (list :address (row-address r)
                                :server (or (getf r :server) (file-namestring (server-path (here-server))))
                                :generation (getf r :generation)
                                :origin (getf r :origin) :restore-action (getf r :restore-action)
                                :known (if (getf r :known) t :json-false)
                                :identity-source (getf r :identity-source)
                                :state-source (getf r :state-source)
                                :version (getf r :version)
                                :verified (if (getf r :verified) t :json-false)
                                :turn (getf r :turn)
                                :question-id (getf r :question-id)
                                :session (getf r :session) :id (getf r :id)
                                :window (getf r :window) :window-name (getf r :window-name)
                                :name (getf r :name) :says (getf r :says) :kind (getf r :kind)
                                :state (getf r :state) :for-ms (getf r :for)
                                :asks (let ((asks (getf r :asks)))
                                        (and asks
                                             (list :subject (getf asks :subject)
                                                   :question (getf asks :question)
                                                   :detail (getf asks :detail)
                                                   :inspect-pane (if (getf asks :inspect-pane) t :json-false)
                                                   :chosen (getf asks :chosen)
                                                   :options (mapcar (lambda (o)
                                                                      (list :n (first o)
                                                                            :text (second o)))
                                                                    (getf asks :options)))))
                                :doing (getf r :doing)
                                :driven-by (getf r :driven-by)
                                :queued (getf r :queued)))
                        rows)
                *standard-output*)
       (terpri))
      ((null rows) (format t "~&nothing is running~%"))
      (t
       (let* ((addresses (loop :for r :in rows :collect
                                (if qualified
                                    (format nil "~A  ~A" (getf r :server) (row-address r))
                                    (row-address r))))
              (names (mapcar (lambda (r) (or (getf r :name) "-")) rows))
              (wa (reduce #'max addresses :key #'length))
              (wn (reduce #'max names :key #'length))
              (wk (reduce #'max rows :key (lambda (r) (length (getf r :kind))))))
         (loop :for r :in rows
               :for address :in addresses
               :for name :in names
               :do (format t "~&~vA  ~vA  ~vA  ~(~7A~)  ~4A~@[  ~A~]~%"
                           wa address wn name wk (getf r :kind)
                           (if (getf r :known) (getf r :state) "-")
                           (if (getf r :known) (format-duration (getf r :for)) "")
                           (getf (getf r :asks) :subject))))))))

(defcommand (agent-spawn :unlisted) (&rest args)
  "a new pane: <session> [--name <name>] [--directory <dir>] [--window <n> | --new-window] -- <command>"
  (let* ((dashes (member "--" args :test #'string=))
         (before (ldiff args dashes))
         (session (first (positional-args before "--name" "--directory" "--cwd" "--window")))
         (command (format nil "~{~A~^ ~}" (or (rest dashes) (rest (positional-args before "--name" "--directory" "--cwd" "--window")))))
         (window (cond ((flag-p before "--new-window") :new)
                       ((option-value before "--window")
                        (or (parse-integer (option-value before "--window") :junk-allowed t)
                            (error "--window wants a number, as atty agent list says them"))))))
    (unless session
      (error "atty agent spawn <session> [--name <name>] [--directory <dir>] [--window <n> | --new-window] -- <command>"))
    (let* ((server (here-server))
           (pane (spawn-pane server session
                             (if (plusp (length command)) command (default-shell))
                             (or (declared-directory *caller-directory*
                                                     (or (option-value before "--directory")
                                                         (option-value before "--cwd")))
                                 *caller-directory*)
                             (option-value before "--name")
                             window)))
      (when (pane-failed pane) (error "~A" (pane-failed pane)))
      (format t "~&~A~%" (pane-address-of (session-named server session) pane)))))

(defcommand (agent-name :unlisted) (&rest args)
  "what to call a pane: <pane> <name>, or from inside a pane <name>"
  (apply #'rename-pane args))

(defcommand (agent-answer :unlisted) (address n &optional flag question-id)
  "answer N to what the pane is asking; exits 3, having typed nothing, when it is not asking"
  (unless (or (and (null flag) (null question-id))
              (and (equal flag "--question") (stringp question-id) (plusp (length question-id))))
    (error "atty agent answer <pane> <n> [--question <id>]"))
  (let ((n (parse-integer (princ-to-string n))))
    (multiple-value-bind (pane session) (address-pane address)
      (case (answer-pane (here-server) *client* (session-name session) (pane-id pane) n *caller* question-id)
        ((t) (format t "~&answered ~D~%" n))
        (:stale (refuse 3 "stale or already answered question, nothing was typed"))
        (t (refuse 3 "nothing was typed"))))))

(defun caller-actor (actor)
  (case (first actor)
    (:pane (second actor))
    (:client (or (third actor) (format nil "client ~D" (second actor))))
    (:atty "atty")
    (t "the command line")))

(defcommand (agent-log :unlisted) (address &optional n)
  "who typed into the pane, newest first"
  (read-log address n))

(defcommand (agent-read :unlisted) (&rest args)
  "what is on the pane's screen: <pane> [<lines>] [--plain]"
  (let ((address (first (positional-args args))))
    (apply #'read-pane address (remove address args :count 1 :test #'equal))))

(defcommand (agent-explain :unlisted) (address)
  "which rule says what the pane is doing"
  (let ((pane (address-pane address)))
    (multiple-value-bind (seen rows) (with-term (term pane) (agent:agent-explain (pane-agent pane) term))
      (format t "~&~(~A~); the screen says ~(~A~)~%" (agent:agent-state (pane-agent pane)) seen)
      (let ((agent (pane-agent pane)))
        (format t "  identity ~A via ~(~A~), version ~A (~A)~%"
                (pane-kind pane) (or (agent:agent-identity-source agent) :unmatched)
                (or (agent:agent-version agent) "unknown")
                (cond ((agent:agent-verified agent) "exact reader")
                      ((agent:agent-reader agent) "unverified reader")
                      (t "no reader"))))
      (dolist (row rows)
        (destructuring-bind (id widget means won found) row
          (format t "~&~A ~(~12A~) ~(~13A~) ~(~A~)~%" (if won "*" " ") id widget means)
          (when won
            (loop :for (key value) :on (cddr (cddr (cddr found))) :by #'cddr
                  :when value
                    :do (format t "~&        ~(~A~) ~S~%" key value))))))))

(defcommand (agent-trace :unlisted) (address)
  "every look at the pane: ms, moved, what it said, state"
  (let* ((pane (address-pane address))
         (rows (reverse (agent:agent-trace (pane-agent pane))))
         (first-ms (or (first (first rows)) 0)))
    (dolist (row rows)
      (destructuring-bind (ms moved said state) row
        (format t "~&~8D ~A ~(~A~) ~(~A~)~%"
                (- ms first-ms) (if moved "+" " ")
                (if (consp said) (format nil "~A:~A" (first said) (second said)) said)
                state)))))

(defcommand (agent-snapshot :unlisted) (address &optional flag)
  "Export layout and colors. Only --no-redact includes the title and screen text."
  (unless (member flag '(nil "--redact" "--no-redact") :test #'equal)
    (error "Expected --redact or --no-redact"))
  (agent:write-snapshot (with-term (term (address-pane address :capture))
                          (agent:snapshot term :redact (not (equal flag "--no-redact"))))
                        *standard-output*))

(defcommand (agent-say :unlisted) (address keys)
  "raw keys into the pane, \\r for enter"
  (multiple-value-bind (pane) (address-pane address)
    (let ((text (unescape keys)))
      (pane-push-log pane (now-ms) (actor-of *client* *caller*) :say (summarize-text #+miser text #-miser (protected-text pane text)))
      (pane-write pane text :utf-8))))

(defcommand (agent-signal :unlisted) (state)
  "from inside a pane: what its program is doing, working, blocked or idle"
  (unless *caller* (error "atty agent signal <working|blocked|idle> is said from inside a pane"))
  (multiple-value-bind (pane session) (address-pane *caller*)
    (pane-push-log pane (now-ms) (actor-of *client* *caller*) :signal (parse-state state))
    (pane-hear pane (parse-state state))
    (let ((ms (now-ms)))
      (session-observe session (monotonic-ns)
                       (and (on-pane pane (lambda () (look-at-agent pane ms))) (list pane))))))

(defcommand (agent-observe :unlisted) (address)
  "what the pane's screen shows, and what can be done"
  (let* ((pane (address-pane address))
         (agent (pane-agent pane))
         (reader (agent:agent-reader agent))
         (seen (and reader (with-term (term pane) (agent:observe reader term))))
         (kind (agent:agent-kind agent)))
    (format t "~&~A~@[ ~A~]~:[, with no reader of its own for this version~;~]  ~(~A~)~%"
            kind (agent:agent-version agent)
            (or (agent:agent-verified agent) (string= "agent" kind))
            (agent:agent-state agent))
    (cond
      ((string= "agent" kind))
      ((null seen) (format t "~&the screen is nothing its reader knows~%"))
      (t
       (format t "~&screen  ~(~A~), which means ~(~A~)~%" (getf seen :screen) (getf seen :means))
       (when (getf seen :question) (format t "~&asks    ~A~%" (getf seen :question)))
       (dolist (line (or (getf seen :context) (getf seen :subject))) (format t "~&about   ~A~%" line))
       (loop :for option :in (getf seen :options)
             :for n :from 1
             :do (format t "~&  ~:[ ~;>~] ~D. ~A~%" (eql (1- n) (getf seen :selected)) n option))
       (when (eq :prompt-input (getf seen :widget))
         (format t "~&typed   ~S~:[~; (a suggestion, not typed)~]~%"
                 (getf seen :text) (getf seen :ghost)))
       (when (getf seen :label)
         (format t "~&doing   ~A~@[ for ~Ds~]~%" (getf seen :label) (getf seen :seconds)))
       (let ((offered (agent:offered reader seen)))
         (when offered
           (format t "~&can     ~{~(~A~)~^, ~}~%" offered)))))))
