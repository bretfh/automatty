(in-package #:atty/test)

(def-suite agent :in all)
(in-suite agent)

(defparameter +probe+
  '(probe :programs ("probe")
          :version (:exec-path "probe/([0-9.]+)/")
          :versions ("1.0")
          :scenario ((:idle) (:asking :do (:submit "go")))
          :screens ((:asking :widget :choice :question "(?i)proceed\\?" :means :blocked
                     :choose :digits
                     :actions (:approve (:option "^Yes$") :deny (:option "^No$")))
                    (:working :widget :spinner :means :working)
                    (:idle :widget :prompt-input :means :idle))))

(defmacro with-probe (&body body)
  `(let ((agent:*readers* nil))
     (agent:register-reader +probe+)
     ,@body))

(defun screen-of (lines &key (width 60) (height 12))
  (let ((term (term:make-term :width width :height height)))
    (dolist (line lines term)
      (say term (format nil "~A~C~C" line #\Return #\Newline)))))

(defun redrawn (term lines)
  (say term (csi "2J") (csi "H"))
  (dolist (line lines term)
    (say term (format nil "~A~C~C" line #\Return #\Newline))))

(defparameter +probe-idle+ '("probe 1.0" "" "────────────" "> " "────────────" "  ? for help"))
(defparameter +probe-working+ '("* thinking… (3s)" "────────────" "> " "────────────"))
(defparameter +probe-asking+ '("────────────" " Proceed?" " > 1. Yes" "   2. No" " esc to cancel"))

(defun probe-agent ()
  (agent:make-agent :programs '("probe") :paths '("/opt/probe/1.0/bin/probe")))

(test a-program-nobody-knows-is-working-while-it-prints-and-idle-once-quiet
  (with-probe
    (let ((a (agent:make-agent :command "cat"))
          (term (term:make-term :width 40 :height 5)))
      (is (equal "agent" (agent:agent-kind a)))
      (is-true (agent:agent-look a term 0 t))
      (is (eq :working (agent:agent-state a)))
      (is-false (agent:agent-look a term 100 nil))
      (is-false (agent:agent-look a term 400 nil))
      (is (eq :working (agent:agent-state a)) "it went idle before the hold was up")
      (is-true (agent:agent-look a term (+ 100 agent:+hold+) nil))
      (is (eq :idle (agent:agent-state a))))))

(test a-program-that-was-never-working-is-idle-at-once
  (with-probe
    (let ((a (agent:make-agent :command "cat")))
      (is-true (agent:agent-look a (term:make-term :width 40 :height 5) 0 nil))
      (is (eq :idle (agent:agent-state a))))))

(test what-a-hook-says-is-published-at-once-and-stands-until-the-screen-moves
  (with-probe
    (let ((a (agent:make-agent :command "cat"))
          (term (term:make-term :width 40 :height 5)))
      (agent:agent-hear a :blocked)
      (is-true (agent:agent-look a term 0 nil))
      (is (eq :blocked (agent:agent-state a)))
      (agent:agent-look a term 5000 nil)
      (is (eq :blocked (agent:agent-state a)) "the screen stood still and the hook's word was dropped")
      (is-true (agent:agent-look a term 6000 t))
      (is (null (agent:agent-heard a)))
      (is (eq :working (agent:agent-state a))))))

(test what-the-screen-shows-beats-what-a-hook-says
  (with-probe
    (let ((a (probe-agent))
          (term (screen-of +probe-idle+)))
      (agent:agent-hear a :blocked)
      (agent:agent-look a term 0 t)
      (is (eq :idle (agent:agent-state a)) "a hook's word overrode a prompt box on screen"))))

(test a-hook-fills-in-where-a-known-agents-screen-says-nothing
  (with-probe
    (let ((a (probe-agent))
          (term (screen-of '("nothing the reader knows"))))
      (agent:agent-look a term 0 t)
      (is (eq :unknown (agent:agent-state a)))
      (agent:agent-hear a :working)
      (agent:agent-look a term 10 nil)
      (is (eq :working (agent:agent-state a))))))

(test a-screen-nothing-has-touched-is-not-read-again-whatever-it-says
  (with-probe
    (let ((a (probe-agent))
          (term (screen-of +probe-asking+)))
      (agent:agent-look a term 0 t)
      (is (eq :blocked (agent:agent-state a)))
      (redrawn term +probe-idle+)
      (agent:agent-look a term 100 nil)
      (is (eq :blocked (agent:agent-state a)) "a screen nothing had touched was read again")
      (agent:agent-look a term 200 t)
      (is (eq :idle (agent:agent-state a))))))

(test the-last-lines-reach-back-into-what-scrolled-off
  (let ((term (term:make-term :width 20 :height 3)))
    (say term (format nil "a~C~Cb~C~Cc~C~Cd~C~Ce~C~C"
                      #\Return #\Newline #\Return #\Newline #\Return #\Newline
                      #\Return #\Newline #\Return #\Newline))
    (is (equal '("d" "e") (agent:last-lines term 2)))
    (is (equal '("b" "c" "d" "e") (agent:last-lines term 4)))
    (is (equal '("a" "b" "c" "d" "e") (agent:last-lines term 40)))))

(test a-prompt-box-is-what-sits-between-the-last-two-rules
  (let ((term (screen-of '("top" "────" "❯ hello" "────" "foot"))))
    (flet ((prompt () (agent:prompt-input term (agent:screen-lines term))))
      (is (equal "hello" (getf (prompt) :text)))
      (is-false (getf (prompt) :draft))
      (say term (csi "3;3H"))
      (is-false (getf (prompt) :draft))
      (say term (csi "3;8H"))
      (is (getf (prompt) :draft))
      (say term (csi "?25l"))
      (is-false (getf (prompt) :draft))))
  (let ((term (screen-of '("top" "────" "just text" "────" "foot"))))
    (is (null (agent:prompt-input term (agent:screen-lines term))))))

(test a-program-is-known-by-what-is-running-not-by-what-started-it
  (with-probe
    (is (equal "agent" (agent:agent-kind (agent:make-agent :command "cd /x && exec probe"))))
    (is (equal "probe" (agent:agent-kind (agent:make-agent :command "cd /x && exec probe"
                                                           :programs '("probe --fast")))))
    (is (equal "probe" (agent:agent-kind (agent:make-agent :command "sh"
                                                           :programs '("sh -c cd /x && probe" "probe")))))
    (is (equal "agent" (agent:agent-kind (agent:make-agent :programs '("prober")))))))

(test a-title-change-does-not-lose-what-is-still-running
  (with-probe
    (let ((a (agent:make-agent :programs '("probe"))))
      (agent:agent-become a :title "busy with something" :programs '("probe"))
      (is (equal "probe" (agent:agent-kind a)))
      (agent:agent-become a :title "zsh" :programs '("-zsh"))
      (is (equal "agent" (agent:agent-kind a)) "it outlived the program it was named for"))))

(test the-reader-for-the-exact-version-is-verified-and-any-other-is-the-nearest
  (with-probe
    (agent:register-reader '(probe :from "1.0" :versions ("2.0")))
    (let ((exact (agent:make-agent :programs '("probe") :paths '("/opt/probe/2.0/bin/probe")))
          (between (agent:make-agent :programs '("probe") :paths '("/opt/probe/1.5/bin/probe")))
          (older (agent:make-agent :programs '("probe") :paths '("/opt/probe/0.9/bin/probe"))))
      (is-true (agent:agent-verified exact))
      (is (equal "2.0" (agent:agent-version exact)))
      (is-false (agent:agent-verified between))
      (is (equal '("1.0") (agent::reader-versions (agent::agent-reader between))))
      (is-false (agent:agent-verified older))
      (is (equal '("1.0") (agent::reader-versions (agent::agent-reader older)))))))

(test a-reader-that-inherits-replaces-only-what-it-redefines
  (with-probe
    (let ((child (agent:register-reader
                  '(probe :from "1.0" :versions ("1.1")
                          :screens ((:working :widget :footer :match "busy" :means :working))))))
      (is (equal '(:asking :working :idle)
                 (mapcar #'agent::entry-id (agent::reader-screens child))))
      (is (eq :footer (agent::entry-widget (second (agent::reader-screens child)))))
      (is (equal '("probe") (agent::reader-programs child))))))

(test blocked-says-what-it-is-asking-and-what-it-offers
  (with-probe
    (let ((a (probe-agent))
          (term (screen-of +probe-asking+)))
      (agent:agent-look a term 0 t)
      (is (eq :blocked (agent:agent-state a)))
      (let ((reason (agent:agent-reason a)))
        (is (equal "Proceed?" (getf reason :question)))
        (is (equal '("Yes" "No") (getf reason :options)))
        (is (eql 0 (getf reason :selected)))))))

(test answers-are-keys-the-reader-knows-for-that-screen
  (with-probe
    (let* ((reader (agent:reader-named "probe"))
           (asking (agent:observe reader (screen-of +probe-asking+)))
           (idle (agent:observe reader (screen-of +probe-idle+)))
           (working (agent:observe reader (screen-of +probe-working+))))
      (is (equal '("1") (agent:action-keys reader asking :approve)))
      (is (equal '("2") (agent:action-keys reader asking :deny)))
      (is (equal '("2") (agent:action-keys reader asking :choose 2)))
      (is (null (agent:action-keys reader asking :choose 3)))
      (is (null (agent:action-keys reader asking :submit "hi")))
      (is (equal (list "hi" (string #\Return)) (agent:action-keys reader idle :submit "hi")))
      (is (null (agent:action-keys reader idle :approve)))
      (is (equal (list (string #\Escape)) (agent:action-keys reader working :interrupt))))))

(test a-choice-without-digits-is-reached-by-moving-to-it
  (with-probe
    (let* ((reader (agent:register-reader
                    '(probe :from "1.0" :versions ("1.2")
                            :screens ((:asking :widget :choice :question "(?i)proceed\\?"
                                       :means :blocked
                                       :actions (:approve (:option "^Yes$") :deny (:option "^No$")))))))
           (asking (agent:observe reader (screen-of +probe-asking+))))
      (is (equal (list (format nil "~C[B~C" #\Escape #\Return)) (agent:action-keys reader asking :deny)))
      (is (equal (list (string #\Return)) (agent:action-keys reader asking :approve))))))

(test a-prompt-is-working-until-its-turn-has-begun-and-ended
  (with-probe
    (let ((a (probe-agent))
          (term (screen-of +probe-idle+)))
      (agent:agent-look a term 0 t)
      (is (eq :idle (agent:agent-state a)))
      (agent:agent-prompted a 100)
      (is (equal '((:turn 1 :began)) (agent:agent-take-events a)))
      (agent:agent-look a term 200 nil)
      (is (eq :working (agent:agent-state a)) "the prompt was taken for the turn being over")
      (redrawn term +probe-working+)
      (agent:agent-look a term 2000 t)
      (is (eq :working (agent:agent-state a)))
      (is (null (agent:agent-prompted-at a)) "the turn began and it was still held")
      (redrawn term +probe-idle+)
      (agent:agent-look a term 3000 t)
      (is (eq :idle (agent:agent-state a)))
      (is (null (agent:agent-take-events a)) "it ended the turn before idle had held")
      (agent:agent-look a term (+ 3000 agent:+hold+) nil)
      (is (equal '((:turn 1 :ended)) (agent:agent-take-events a))))))

(test a-turn-somebody-starts-by-typing-is-a-turn-too
  (with-probe
    (let ((a (probe-agent))
          (term (screen-of +probe-idle+)))
      (agent:agent-look a term 0 t)
      (redrawn term +probe-working+)
      (agent:agent-look a term 100 t)
      (is (equal '((:turn 1 :began)) (agent:agent-take-events a)))
      (is (eql 1 (agent:agent-turn a))))))

(test a-prompt-that-never-starts-a-turn-is-let-go-after-a-while
  (with-probe
    (let ((a (probe-agent))
          (term (screen-of +probe-idle+)))
      (agent:agent-look a term 0 t)
      (agent:agent-prompted a 0)
      (agent:agent-look a term 10 nil)
      (is (eq :working (agent:agent-state a)))
      (agent:agent-look a term (1+ agent:+turn-patience+) nil)
      (is (eq :idle (agent:agent-state a))))))

(test a-screen-the-reader-cannot-read-is-unknown-once-it-is-still
  (with-probe
    (let ((a (probe-agent))
          (term (screen-of '("something the reader has never seen"))))
      (agent:agent-look a term 0 t)
      (is (eq :unknown (agent:agent-state a)))
      (is (null (agent:agent-reason a)) "it gave up before the screen had settled")
      (agent:agent-look a term (+ 100 agent::+still+) nil)
      (is (eq :unknown (agent:agent-state a)))
      (is (eq :unrecognized (first (agent:agent-reason a))))
      (is (equal "1.0" (getf (rest (agent:agent-reason a)) :version))))))

(test a-dialog-is-blocking-whatever-the-pane-is-taken-for
  (with-probe
    (is-true (agent:screen-blocked-p (screen-of +probe-asking+)))
    (is-false (agent:screen-blocked-p (screen-of +probe-idle+)))))

(test a-reader-read-from-text-is-data-and-nothing-in-it-runs
  (with-probe
    (is (typep (with-input-from-string
                   (s "(other :programs (\"other\") :versions (\"1\") :screens ((:idle :widget :prompt-input :means :idle)))")
                 (agent:register-reader (agent:read-reader s)))
               'agent:reader))
    (signals reader-error
      (with-input-from-string (s "(other :programs #.(error \"ran\") :screens ())")
        (agent:read-reader s)))))

(test a-reader-that-is-not-one-says-why
  (with-probe
    (dolist (form '((other :programs ("p") :screens ((:x :widget :telepathy :means :idle)))
                    (other :programs ("p") :screens ((:x :widget :spinner :means :sleepy)))
                    (other :programs ("p") :screens ((:x :widget :footer :means :idle)))
                    (other :programs ("p") :screens ((:x :widget :choice :question "(" :means :blocked)))
                    (other :programs "p" :screens ((:x :widget :spinner :means :working)))
                    (other :programs ("p") :screens ((:x :widget :choice :means :blocked
                                                       :actions (:approve (:run "rm")))))
                    (other :programs ("p") :colour :red :screens ((:x :widget :spinner :means :working)))
                    (other :programs ("p") :scenario ((:x :do (:dance))) :screens ((:x :widget :spinner :means :working)))
                    (other :from "9.9" :versions ("10.0"))
                    (other :programs ("p"))))
      (signals agent:bad-reader (agent:register-reader form)))
    (is (null (agent:reader-named "other")))))

(test keys-in-a-scenario-are-named-the-way-people-write-them
  (is (equal (string (code-char 15)) (agent:press-keys "C-o")))
  (is (equal (format nil "~C[B~C" #\Escape #\Return) (agent:press-keys "Down RET")))
  (is (equal "x" (agent:press-keys "x"))))

(test a-snapshot-gives-back-the-screen-it-was-taken-of
  (let ((term (term:make-term :width 30 :height 4)))
    (say term (osc "0;a title") (csi "7m") "chosen" (csi "0m") " plain"
         (format nil "~C~C" #\Return #\Newline) (csi "38;2;10;20;30m") "coloured é👩‍💻")
    (let* ((text (with-output-to-string (s) (agent:write-snapshot (agent:snapshot term) s)))
           (back (agent:snapshot-term (with-input-from-string (s text) (agent:read-snapshot s)))))
      (is (equal (term:term-dump-to-string term) (term:term-dump-to-string back)))
      (is (equal (agent:last-lines term 2) (agent:last-lines back 2)))
      (is (equal "a title" (term:term-title back)))
      (is-true (term:face-inverse (term:row-face (term:term-grid-row back 0) 0)))
      (is (equal '(10 20 30) (term:face-fg (term:row-face (term:term-grid-row back 1) 0)))))))

(test reader-texts-load-in-version-order-and-the-bad-ones-are-refused
  (with-probe
    (multiple-value-bind (loaded refused)
        (agent:register-reader-texts
         (list "(other :from \"1.0\" :versions (\"1.1\"))"
               "(other :programs (\"other\") :versions (\"1.0\") :screens ((:idle :widget :prompt-input :means :idle)))"
               "(broken :programs #.(error \"ran\") :screens ())"
               "(broken :programs (\"b\") :screens ((:x :widget :telepathy :means :idle)))"
               "17" "(other :versions 1)" "(unfinished :programs ("))
      (is (equal '("other 1.0" "other 1.1") loaded))
      (is (= 5 (length refused)) "~S" refused)
      (is (null (agent:reader-named "broken"))))))

(test a-choice-inside-a-box-is-read-inside-the-box
  (let* ((term (screen-of (list "a banner line above everything"
                                "and a question? that is not the one asked"
                                " ╭──────────────────────────────╮"
                                " │                              │"
                                " │ Keep going with this?        │"
                                " │                              │"
                                " │ ● 1. Keep going              │"
                                " │   2. Stop here               │"
                                " │                              │"
                                " ╰──────────────────────────────╯")))
         (it (agent:choice term (agent:screen-lines term))))
    (is (equal "Keep going with this?" (getf it :question)))
    (is (equal '("Keep going" "Stop here") (getf it :options)))
    (is (eql 0 (getf it :selected)))
    (is (null (getf it :subject)) "~S" (getf it :subject))
    (is (null (getf it :hint)) "~S" (getf it :hint))))

(test an-agent-knows-since-when-it-has-been-what-it-is
  (with-probe
    (let ((a (agent:make-agent :command "cat"))
          (term (term:make-term :width 40 :height 5)))
      (is (null (agent:agent-since a)) "it knew a time before it had been anything")
      (agent:agent-look a term 100 t)
      (is (eql 100 (agent:agent-since a)))
      (agent:agent-look a term 300 t)
      (is (eql 100 (agent:agent-since a)) "working again moved when it began working")
      (agent:agent-look a term (+ 400 agent:+hold+) nil)
      (agent:agent-look a term (+ 1200 agent:+hold+) nil)
      (is (eq :idle (agent:agent-state a)))
      (is (eql 2 (length (agent:agent-history a))) "~S" (agent:agent-history a))
      (is (eq :idle (second (first (agent:agent-history a)))))
      (is (eql (agent:agent-since a) (first (first (agent:agent-history a)))))
      (is (eql 500 (agent:agent-for a (+ (agent:agent-since a) 500)))))))

(test an-agents-history-is-kept-to-a-length
  (with-probe
    (let ((a (agent:make-agent :command "cat"))
          (term (term:make-term :width 40 :height 5)))
      (dotimes (i (* 3 agent:+history-length+))
        (agent:agent-hear a (if (evenp i) :blocked :working))
        (agent:agent-look a term (* 10 i) nil))
      (is (<= (length (agent:agent-history a)) agent:+history-length+)))))

(defun asks-of-lines (lines)
  (let ((term (screen-of (cons "────────────" lines) :width 100 :height 30)))
    (agent:asks-of (agent:choice term (agent:screen-lines term)))))

(defparameter +bash-dialog+
  '(" Bash command"
    ""
    "   python3.13 -m pytest tests/ -q"
    "   Run the test suite after the store change"
    ""
    " Do you want to proceed?"
    " ❯ 1. Yes"
    "   2. Yes, and don't ask again for python3.13 -m pytest commands in ~/x"
    "   3. No, and tell Claude what to do differently (esc)"
    ""
    " Esc to cancel · Tab to amend · ctrl+e to explain"))

(test what-a-permission-dialog-asks-is-read-off-it
  (let ((asks (asks-of-lines +bash-dialog+)))
    (is (equal "Bash command" (getf asks :subject)))
    (is (equal '("python3.13 -m pytest tests/ -q" "Run the test suite after the store change")
               (getf asks :detail)))
    (is (equal "Do you want to proceed?" (getf asks :question)))
    (is (equal '(1 2 3) (mapcar #'first (getf asks :options))))
    (is (equal "Yes" (second (first (getf asks :options)))))
    (is (eql 1 (getf asks :chosen)))))

(test a-change-to-a-filename-alone-invalidates-an-approval
  (let* ((a (agent:make-agent :programs '("claude")))
         (term (term:make-term :width 100 :height 20))
         (old nil))
    (loop for command in '("cat cafe.txt" "cat café.txt" "cat cafè.txt" "cat cafe.txt"
                           "cat      first.txt" "cat      other.txt"
                           "cat 中.txt" "cat 👩‍💻.txt" "cat 👩‍🔧.txt")
          for now from 100 by 20 do
      (redrawn term (substitute command (third +bash-dialog+) +bash-dialog+))
      (agent:agent-look a term now t)
      (let* ((seen (agent:observe (agent:agent-reader a) term))
             (id (agent:agent-question-id a)))
        (is-true id)
        (is (equal command (first (getf (agent:agent-asks a nil) :detail))))
        (is (equal (agent:agent-asks a nil) (agent:asks-of seen)))
        (is-false (equal old id))
        (agent:agent-look a term (+ now 10) t)
        (is (equal id (agent:agent-question-id a)))
        (setf old id)))))

(test what-a-fetch-a-trust-and-an-mcp-dialog-ask-is-read-the-same-way
  (let ((fetch (asks-of-lines
                '(" Fetch" "" "   the agent wants to fetch content from docs.python.org" ""
                  " Do you want to allow it to fetch this content?"
                  " ❯ 1. Yes" "   2. Yes, and don't ask again for docs.python.org"
                  "   3. No, and say what to do differently (esc)")))
        (trust (asks-of-lines
                '(" Accessing workspace:" "" " /somewhere/new-thing" ""
                  " Do you trust the files in this folder?" ""
                  " ❯ 1. Yes, proceed" "   2. No, exit" ""
                  " Enter to confirm · Esc to cancel")))
        (mcp (asks-of-lines
              '(" MCP server \"docs\" requests your input" "" " Which index should be searched?"
                " ❯ 1. Accept" "   2. Decline" "   3. Cancel"))))
    (is (equal "Fetch" (getf fetch :subject)))
    (is (eql 3 (length (getf fetch :options))))
    (is (equal "Do you trust the files in this folder?" (getf trust :question)))
    (is (equal '((1 "Yes, proceed") (2 "No, exit")) (getf trust :options)))
    (is (equal "Which index should be searched?" (getf mcp :question)))
    (is (equal "Accept" (second (first (getf mcp :options)))))))

(test a-tip-above-the-command-is-not-what-is-asked-about
  (let ((asks (asks-of-lines
               '(" Bash command" ""
                 "   Tip: auto mode handles these prompts for you — choose \"switch to auto mode\""
                 "   below" ""
                 "   python3 -c 'print(6*7)'"
                 "   Run Python to print 6 times 7" ""
                 " This command requires approval" ""
                 " Do you want to proceed?"
                 " ❯ 1. Yes"
                 "   2. Yes, and don't ask again for: python3 *"
                 "   3. Yes, and switch to auto mode"
                 "   4. No"))))
    (is (equal "python3 -c 'print(6*7)'" (first (getf asks :detail)))
        "the tip was taken for the command: ~S" (getf asks :detail))
    (is (eql 4 (length (getf asks :options))))))

(test lines-with-no-question-ask-nothing
  (is (null (asks-of-lines '("❯ " "  ? for shortcuts"))))
  (is (null (asks-of-lines '(" 1. first step" " 2. second step")))))

(test a-blocked-claude-code-says-what-it-asks-on-the-screen-it-really-drew
  (multiple-value-bind (expect octets)
      (agent:load-corpus (asdf:system-relative-pathname :atty "readers/claude-code/2.1.278/"))
    (let* ((said (nthcdr 2 expect))
           (step (find :permission (getf said :steps) :key (lambda (s) (getf s :screen))))
           (term (term:make-term :width (getf said :width) :height (getf said :height)))
           (a (agent:make-agent :programs '("claude")
                                :paths '("/x/claude/versions/2.1.278"))))
      (say term (term:decode-utf-8 (term:make-decoder)
                                   (map 'string #'code-char (subseq octets 0 (getf step :at)))))
      (agent:agent-look a term 0 t)
      (is (eq :blocked (agent:agent-state a)))
      (let ((asks (agent:agent-asks a term)))
        (is (equal "Bash command" (getf asks :subject)) "~S" asks)
        (is (not (agent::starts (first (getf asks :detail)) "Tip:")) "~S" asks)
        (is (equal "Do you want to proceed?" (getf asks :question)))
        (is (eql 4 (length (getf asks :options))))
        (is (eql 1 (getf asks :chosen)))))))

(test a-pane-is-called-by-what-it-holds
  (let ((pane (mux:make-pane "/bin/zsh")))
    (is (equal "shell" (mux::pane-kind pane)))
    (setf (mux::pane-programs pane) '("-zsh"))
    (is (equal "shell" (mux::pane-kind pane)) "a login shell was not a shell")
    (setf (mux::pane-programs pane) '("make FOREIGN=1 test"))
    (is (equal "make" (mux::pane-kind pane)))
    (setf (mux::pane-programs pane) '("/opt/homebrew/bin/atty agent wait todo:2 idle"))
    (is (equal "atty" (mux::pane-kind pane)))
    (agent:agent-become (mux:pane-agent pane) :title "✳ Claude Code")
    (is (equal "claude-code" (mux::pane-kind pane)))))

(test the-live-job-wins-over-a-title-or-the-launch-command
  (let ((a (agent:make-agent :title "Claude Code" :command "claude"
                             :programs '("sh" "codex") :paths '("/opt/codex-0.177.1/sh" "/bin/codex"))))
    (is (equal "codex" (agent:agent-kind a)))
    (is-false (agent:agent-verified a))
    (is (eq :foreground (agent:agent-identity-source a)))
    (agent:agent-hear a :blocked)
    (agent:agent-become a :programs '("bash") :title "Claude Code" :command "claude" :job-changed t)
    (is-false (agent:agent-known-p a))
    (is-false (agent:agent-heard a))
    (agent:agent-become a :programs '("codex" "claude"))
    (agent:agent-look a (screen-of '("› prompt" "? for shortcuts")) 42 t)
    (is (eq :ambiguous (agent:agent-identity-source a)))
    (is (eq :unknown (agent:agent-state a))))
  (let ((a (agent:make-agent :programs '("claude")
                             :paths '("/gnu/store/abc-claude-code-2.1.346/libexec/claude-code/claude"))))
    (is (equal "2.1.346" (agent:agent-version a)))
    (is-false (agent:agent-verified a))))

(test codex-compact-prompt-needs-its-own-footer
  (let ((reader (agent:reader-named "codex")))
    (flet ((seen (&rest lines) (getf (agent:observe reader (screen-of lines)) :means)))
      (is (eq :idle (seen "› Ask Codex to do anything" "" "  GPT high · /tmp" "  ← for agents · ? for shortcuts")))
      (is (eq :working (seen "• Working (1s • esc to interrupt)" "› " "? for shortcuts")))
      (is (eq :idle (seen "› Ask Codex to do anything" "  ← for agents · ? for shortcuts    ⚠ 1 warning · f2 to view")))
      (is (eq :idle (seen "› Ask Codex to do anything" "" "  GPT-6.3-Astra high · /tmp ·"
                          "  Write parcel GET smoke checklist" "  ← for agents    ⚠ 1 warning · f2 to view")))
      (is-false (seen "› quoted prompt" "  ← for agents and more"))
      (is (eq :working
              (seen "• Starting MCP servers (2/4): docs, builds (0s • esc to interrupt)"
                    "› Ask Codex to do anything" "  ← for agents · ? for shortcuts")))
      (is (eq :working
              (seen "• Starting MCP servers (2/4): 文档, builds (0s • esc to interrupt)"
                    "› Ask Codex to do anything" "  ← for agents · ? for shortcuts")))
      (is (eq :idle (seen "• Starting MCP servers (2/4): docs" "esc to interrupt"
                          "› Ask Codex to do anything" "  ← for agents · ? for shortcuts")))
      (is (eq :idle (seen "• Starting MCP servers (2/4): docs, builds"
                          "› Ask Codex to do anything" "  ← for agents · ? for shortcuts")))
      (is (eq :idle (seen "› Review the diff" "  gpt-6 default · ~/automatty" "  tab to queue message")))
      (is (eq :working (seen "• Working (5s • esc to interrupt)" "› another draft" "  tab to queue message")))
      (is-false (seen "› quoted prompt" "? for shortcuts in the manual"))
      (is-false (seen "tab to queue message"))
      (is-false (seen "› quoted prompt"))
      (is-false (seen "hello" "? for shortcuts"))
      (is-false (seen "› prompt" "? for shortcuts" "transcript continues")))))

(test codex-draft-is-visible-but-never-offers-input
  (let* ((reader (agent:reader-named "codex"))
         (term (screen-of '("› Add GET /health" "  and test it." "" "  GPT-6.2-Sol default · ~/parcels"))))
    (is-false (agent:observe reader term) "a transcript alone is insufficient")
    (say term (csi "2;15H"))
    (let ((seen (agent:observe reader term)))
      (is (eq :draft (getf seen :widget)))
      (is (eq :unknown (getf seen :means)))
      (is (null (getf seen :text)))
      (is (null (agent::offered reader seen))))
    (say term (csi "?25l"))
    (is-false (agent:observe reader term))))

(test codex-folder-access-needs-a-person-at-the-pane
  (let* ((reader (agent:reader-named "codex"))
         (term (screen-of '("Folder access" "Trust this folder?"
                            "› 1. Trust and continue" "  2. Back to Agent Command Center"
                            "  enter continue · esc back · ^c quit")))
         (seen (agent:observe reader term)))
    (is (eq :blocked (getf seen :means)))
    (is-false (agent:offered reader seen))
    (is-false (agent:asks-of seen))))

(test codex-draft-with-thread-title-and-warning
  (let ((reader (agent:reader-named "codex")))
    (dolist (tail '(("  GPT-6.3-Astra high · /tmp" "    ⚠ 1 warning · f2 to view")
                    ("  gpt-6.3-astra high · /tmp · Write GET /" "  parcels/1042 checklist"
                     "    ⚠ 1 warning · f2 to view")
                    ("  GPT-6.3-Astra high · /tmp ·" "  Write parcel GET smoke checklist"
                     "    ⚠ 1 warning · f2 to view")))
      (let ((term (screen-of (list* "› Draft" "  second line" "" tail))))
        (say term (csi "2;14H"))
        (let ((seen (agent:observe reader term)))
          (is (eq :draft (getf seen :widget)))
          (is-false (getf seen :text))
          (is-false (agent:offered reader seen)))
        (say term (csi "7;1H") "transcript continues" (csi "2;14H"))
        (is-false (agent:observe reader term))))))

(test codex-can-finish-before-a-working-spinner-appears
  (let* ((agent (agent:make-agent :programs '("codex")))
         (prompt '("› Ask Codex to do anything" "  ← for agents · ? for shortcuts"))
         (term (screen-of prompt :width 100)))
    (agent:agent-look agent term 0 t)
    (agent:agent-prompted agent 100)
    (redrawn term '("› test" "  tab to queue message"))
    (agent:agent-look agent term 200 t)
    (is (eq :working (agent:agent-state agent)))
    (is-true (agent:agent-prompted-at agent))
    (redrawn term (list* "› test" "• Starting MCP servers (2/4): docs, builds (0s • esc to interrupt)" prompt))
    (agent:agent-look agent term 300 t)
    (is (eq :working (agent:agent-state agent)))
    (is-false (agent:agent-prompted-at agent))
    (redrawn term (list* "› test" "• Test complete." "Worked for 1s • 19:20" prompt))
    (agent:agent-look agent term 1100 t)
    (is (eq :idle (agent:agent-state agent)))
    (agent:agent-look agent term (+ 1100 agent:+hold+) nil)
    (is (equal '((:turn 1 :began) (:turn 1 :ended)) (agent:agent-take-events agent)))))

(test identical-questions-in-one-turn-have-distinct-occurrences
  (with-probe
    (let ((a (agent:make-agent :command "probe")))
      (agent:agent-look a (screen-of +probe-asking+) 1 t)
      (let ((id (agent:agent-question-id a)))
        (is-true id)
        (agent:agent-look a (screen-of +probe-asking+) 2 t)
        (is (equal id (agent:agent-question-id a)))
        (agent:agent-look a (screen-of +probe-idle+) 3 t)
        (is-false (agent:agent-question-id a))
        (agent:agent-look a (screen-of +probe-asking+) 4 t)
        (is-true (agent:agent-question-id a))
        (is-false (equal id (agent:agent-question-id a)))))))

(test a-script-reader-requires-the-package-path
  (let* ((path "/gnu/store/example-qwen-code-0.14.5/share/qwen-code/cli.js")
         (a (agent:make-agent :programs (list path) :paths (list path))))
    (is (equal "qwen" (agent:agent-kind a)))
    (is-true (agent:agent-verified a))
    (dolist (other '("/tmp/cli.js" "/tmp/notqwen-code/cli.js" "echo /share/qwen-code/cli.js"))
      (is-false (agent:agent-known-p (agent:make-agent :programs (list other)))))))

(test provisional-readers-only-report-the-tested-cues
  (dolist (sample '(("opencode" "  esc to interrupt" :working)
                    ("opencode" "  ┃  △ Permission required" :blocked)
                    ("qwen" "  │ Allow execution of: 'touch'?     │" :blocked)
                    ("gemini" "│ Allow execution of [Shell]?   │" :blocked)
                    ("cursor-agent" "   Press any key to log in..." :blocked)
                    ("opencode" " ⬝⬝⬝⬝■■■■  esc interrupt    tab agents  ctrl+p commands" :working)
                    ("opencode" " /tmp/my project     tab agents  ctrl+p commands" :idle)
                    ("gemini" " ⠙ Thinking... (esc to cancel, 4s)    ? for shortcuts" :working)
                    ("gemini" "│ Enter Gemini API Key    │" :blocked)
                    ("gemini" "  Thinking (esc to cancel)" :working)
                    ("gemini" "> Type your message or @path/to/file" :idle)
                    ("qwen" "  ✕ [API Error: Connection error.] (Press Ctrl+Y to retry)" :blocked)))
    (destructuring-bind (name line state) sample
      (let* ((a (agent:make-agent :programs (list name)))
             (reader (agent:agent-reader a)))
        (is (equal name (agent:agent-kind a)))
        (is-false (agent:agent-verified a))
        (is (eq state (getf (agent::observe reader (screen-of (list line))) :means)))
        (is-false (agent::observe reader (screen-of '("ordinary output"))))))))

(defparameter +codex-command+
  '("  Would you like to run the following command?"
    "  Environment: local"
    "  Reason: May I print this?"
    "  $ printf check"
    "› 1. Yes, proceed (y)"
    "  2. No, and tell Codex what to do differently (esc)"
    "  Press enter to confirm or esc to cancel"))

(defun codex-menu (lines)
  (let ((term (screen-of lines :width 100 :height 24)))
    (say term (csi "?25l") (osc "0;[ ! ] Action Required | test | work"))
    term))

(test codex-approval-uses-the-command-and-the-whole-menu
  (let* ((reader (agent:reader-named "codex"))
         (term (codex-menu (append '("prior output?" "  1. Something else") +codex-command+)))
         (seen (agent:observe reader term))
         (asks (agent:asks-of seen)))
    (is (eq :permission (getf seen :screen)))
    (is (equal "Would you like to run the following command?" (getf asks :question)))
    (is (equal '("$ printf check" "Environment: local" "Reason: May I print this?")
               (getf asks :detail)))
    (is (eql 1 (getf asks :chosen)))
    (is (equal '("1") (agent:action-keys reader seen :approve)))
    (is (equal '("2") (agent:action-keys reader seen :deny)))
    (is-false (member :approve-always (agent:offered reader seen)))
    (is-false (agent:action-keys reader seen :approve-always))
    (is-false (agent:action-keys reader seen :choose 3))
    (say term (csi "?2026h"))
    (is-false (agent:asks-of (agent:observe reader term)))
    (say term (csi "?2026l") (csi "?25h"))
    (is-false (agent:asks-of (agent:observe reader term)))
    (say term (csi "?25l") (osc "0;Ordinary transcript"))
    (is-false (agent:observe reader term))))

(test codex-declines-to-guess-from-a-partial-or-quoted-menu
  (let ((reader (agent:reader-named "codex")))
    (dolist (lines (list (rest +codex-command+)
                         (remove (fourth +codex-command+) +codex-command+)
                         (butlast +codex-command+)
                         (append +codex-command+ '("another message"))
                         (substitute "  1. Yes, proceed (y)" (fifth +codex-command+) +codex-command+)
                         (substitute "› 2. No, and tell Codex what to do differently (esc)"
                                     (sixth +codex-command+) +codex-command+)
                         (substitute "› 1. Yes, proceed (y)      unknown scope"
                                     (fifth +codex-command+) +codex-command+)
                         (substitute "  2. A new, unknown option" (sixth +codex-command+) +codex-command+)))
      (is-false (agent:offered reader (agent:observe reader (codex-menu lines)))))
    (let ((term (codex-menu (butlast +codex-command+))))
      (say term (osc "0;[ ! ] Action Required | test | work"))
      (let ((seen (agent:observe reader term)))
        (is (eq :blocked (getf seen :means)))
        (is-false (agent:offered reader seen))
        (is-false (agent:asks-of seen))))))

(test codex-choice-movement-preserves-the-claim-but-a-new-command-invalidates-it
  (let* ((a (agent:make-agent :programs '("codex")))
         (moved (append (subseq +codex-command+ 0 4)
                        '("  1. Yes, proceed (y)"
                          "› 2. No, and tell Codex what to do differently (esc)")
                        (last +codex-command+))))
    (agent:agent-look a (codex-menu +codex-command+) 10 t)
    (let ((id (agent:agent-question-id a)))
      (is-true id)
      (agent:agent-look a (codex-menu moved) 20 t)
      (is (equal id (agent:agent-question-id a)))
      (is (eql 2 (getf (agent:agent-asks a nil) :chosen)))
      (agent:agent-look a (codex-menu (substitute "  $ printf changed" (fourth moved) moved)) 30 t)
      (is-true (agent:agent-question-id a))
      (is-false (equal id (agent:agent-question-id a))))))

(test codex-file-review-needs-a-visible-change-and-destination
  (let* ((lines '("• Added note.txt (+1 -0)" "    1 +hello" "    + Show details"
                  "Would you like to make the following edits?"
                  "  Description: Apply proposed file edits" "  Destination: /tmp/note.txt"
                  "› 1. Yes, proceed (y)"
                  "  2. Yes, and don't ask again for these files (a)"
                  "  3. No, and tell Codex what to do differently (esc)"
                  "  Press enter to confirm or esc to cancel"))
         (reader (agent:reader-named "codex"))
         (seen (agent:observe reader (codex-menu lines))))
    (is (eq :edit (getf seen :screen)))
    (let* ((multi (append '("• Edited 2 files (+2 -0)" "  └ other.txt (+1 -0)" "    1 +world"
                            "  └ note.txt (+1 -0)" "    1 +hello" "    + Show details")
                          (subseq lines 3 6) '("  Destination: /tmp/other.txt") (nthcdr 6 lines)))
           (both (agent:observe reader (codex-menu multi))))
      (is (eq :edit (getf both :screen)))
      (dolist (missing '("    1 +hello" "    1 +world" "  Destination: /tmp/other.txt" "  └ other.txt (+1 -0)"))
        (is-false (agent:asks-of (agent:observe reader (codex-menu (remove missing multi :test #'equal))))))
      (is-false (mux::same-dialog-p both (agent:observe reader
                            (codex-menu (substitute "    1 +new" (third multi) multi))))))
    (is (equal '("3") (agent:action-keys reader seen :deny)))
    (is (equal '("2") (agent:action-keys reader seen :approve-always)))
    (is-false (agent:asks-of (agent:observe reader (codex-menu (rest lines)))))
    (is-false (agent:asks-of (agent:observe reader (codex-menu (remove (second lines) lines)))))
    (is-false (mux::same-dialog-p seen (agent:observe reader
                                 (codex-menu (list* "• Edited main.py (+1 -0)" "  1 +run()" lines)))))
    (is-false (agent:asks-of (agent:observe reader (codex-menu (remove (sixth lines) lines)))))
    (is-false (mux::same-dialog-p seen (agent:observe reader
                                 (codex-menu (substitute "    1 +different" (second lines) lines)))))))
