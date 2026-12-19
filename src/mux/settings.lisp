;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

;;; What can be set from outside: each a variable with a default, a name it is
;;; asked for by, and a line saying what it is. The line is what `atty help
;;; init' prints, so what is settable and what the docs say are one list.

(defvar *init-error* nil
  "Why the init file did not load, or nil when it did or there is none.")

(defvar *version* "unknown"
  "Which build this is: what git describe said when it was made, set by
build.lisp. A tag makes it a version; without one it is a commit.")

(defvar *settings* nil
  "Every setting in the order it was defined: (key symbol default doc check).")

(defun setting-key (symbol)
  "+WHEEL-ROWS+ is asked for as :wheel-rows."
  (intern (string-trim "+*" (symbol-name symbol)) :keyword))

(defmacro defsetting (name default doc &key check)
  "A DEFPARAMETER that can be set by name with CONFIGURE. CHECK, given a value
somebody offered, answers the value to keep or signals why not."
  `(progn
     (defparameter ,name ,default ,doc)
     (let ((entry (list (setting-key ',name) ',name ,default ,doc ,check)))
       (setf *settings* (append (remove (first entry) *settings* :key #'first)
                                (list entry))))
     ',name))

(defun setting-entry (key)
  (or (find key *settings* :key #'first)
      (error "there is no setting called ~S; there are ~{~(~S~)~^, ~}"
             key (mapcar #'first *settings*))))

(defun setting (key)
  "What the setting called KEY is now."
  (symbol-value (second (setting-entry key))))

(defun (setf setting) (value key)
  (let* ((entry (setting-entry key))
         (check (fifth entry))
         (kept (if check (funcall check value) value)))
    (setf (symbol-value (second entry)) kept)
    (let ((after (getf (symbol-plist (second entry)) 'after-setting)))
      (when after (funcall after kept)))
    kept))

(defun configure (&rest plist)
  "(configure :wheel-rows 6 :prefix \"C-a\"): set each setting named to what
follows it. A name nothing is called is an error naming what there is, so a
slip in an init file says so rather than doing nothing."
  (loop :for (key value) :on plist :by #'cddr
        :do (setf (setting key) value))
  plist)

(defun settings ()
  "Every setting: (key value default doc)."
  (loop :for (key symbol default doc) :in *settings*
        :collect (list key (symbol-value symbol) default doc)))

(defun after-setting (symbol does)
  "Run DOES with the new value whenever SYMBOL is set through CONFIGURE."
  (setf (getf (symbol-plist symbol) 'after-setting) does))

(defun check-number (least)
  (lambda (value)
    (unless (and (integerp value) (>= value least))
      (error "~S is not a whole number of at least ~D" value least))
    value))

(defun check-boolean (value) (and value t))

(defun check-prefix (value)
  "The prefix as a character: given as one, or as a chord like \"C-a\"."
  (etypecase value
    (character value)
    (string
     (let ((key (atty/mode:parse-key value)))
       (cond ((and (atty/mode:key-ctrl key) (not (atty/mode:key-meta key))
                   (not (atty/mode:key-super key))
                   (= 1 (length (atty/mode:key-sym key)))
                   (alpha-char-p (char (atty/mode:key-sym key) 0)))
              (code-char (- (char-code (char-downcase (char (atty/mode:key-sym key) 0))) 96)))
             ((and (not (atty/mode:key-ctrl key)) (= 1 (length (atty/mode:key-sym key))))
              (char (atty/mode:key-sym key) 0))
             (t (error "~S is not a key the prefix can be: one character, or C- and a letter"
                       value)))))))

;;; The settings themselves. The ones about a thing are next to it; these are
;;; the ones that are about atty as a whole.

(defsetting +prefix+ (code-char 2)
  "The key that says the next one is for atty rather than for the pane; C-b."
  :check #'check-prefix)

(defsetting +wheel-rows+ 3
  "How many rows one notch of the wheel scrolls."
  :check (check-number 1))

(defsetting +hold-after+ 350
  "Milliseconds an arrow or the track of a scrollbar is held before it repeats."
  :check (check-number 0))

(defsetting +hold-every+ 50
  "Milliseconds between repeats once a held arrow or track does."
  :check (check-number 1))

(defsetting +scrollbars-by-default+ t
  "Whether a terminal shows panes with scrollbars when it first attaches; toggle scrollbars changes it for that terminal."
  :check #'check-boolean)

(defsetting +bar-by-default+ t
  "Whether a terminal shows the bar when it first attaches; C-b t changes it for that terminal."
  :check #'check-boolean)

(defsetting +desk+ nil
  "Use the split desk, pane navigator and staged review queue on this server."
  :check #'check-boolean)

(defsetting +rail-by-default+ t
  "Whether a terminal shows the rail of sessions down the left when it first attaches; C-b T changes it for that terminal."
  :check #'check-boolean)

(defsetting +rail-width+ 14
  "How many columns the rail of sessions takes."
  :check (check-number 8))

(defsetting +max-scrollback+ 10000
  "How many rows behind its screen a pane keeps."
  :check (check-number 0))

(defsetting +scrollback-budget+ 2000000
  "How many rows behind their screens all panes together keep; past it, panes nobody is looking at give up their oldest."
  :check (check-number 0))

(defsetting +log-length+ 256
  "How many entries a pane's log of who typed into it keeps."
  :check (check-number 2))

(defsetting +restore-command+ :shell
  "What a pane brought back from disk runs: :shell restarts a shell and stands a
shell in for anything else; :same restarts whatever it ran; a function is given
the saved pane and answers a command."
  :check (lambda (value)
           (unless (or (member value '(:shell :same)) (functionp value))
             (error "~S is not :shell, :same or a function" value))
           value))

(defsetting +restore-programs+ :full-screen
  "What a restored shell does with the program that was in front of it:
:full-screen starts again one that had the whole screen, or that a resume
command picks up, and types any other at the prompt for Enter to run; :all
starts every one again; :typed starts none; a function is given the saved pane
and answers the command and whether to enter it."
  :check (lambda (value)
           (unless (or (member value '(:full-screen :all :typed)) (functionp value))
             (error "~S is not :full-screen, :all, :typed or a function" value))
           value))

(defsetting +resume-commands+ '(("claude" . "claude --continue"))
  "For a program a restored shell stands in for, the command that picks its
work up again, said on the rule under what it showed: (\"claude\" . \"claude
--continue\") means a pane that ran claude comes back saying so."
  :check (lambda (value)
           (unless (and (listp value)
                        (every (lambda (pair) (and (consp pair) (stringp (car pair))
                                                   (stringp (cdr pair))))
                               value))
             (error "~S is not a list of (\"program\" . \"command\")" value))
           value))

(defsetting +check-for-updates+ t
  "Whether the server asks, once a day, whether a newer release is out, and
says so to the next client to attach. Nil never reaches the network for it."
  :check (lambda (value) (and value t)))

(defsetting +saved-scrollback+ 10000
  "How many rows of a pane's scrollback are saved to disk."
  :check (check-number 0))

(defsetting +save-quiet-after+ 5000
  "Milliseconds a pane has to be quiet before what it holds is saved."
  :check (check-number 0))

(defsetting +save-at-most-every+ 60000
  "Milliseconds between saves of a pane that never goes quiet."
  :check (check-number 1000))

;;; The theme is a setting that is not a variable of atty's: it is the ui's.

(defun check-theme (value)
  (let ((name (intern (string-upcase (string value)) :keyword)))
    (unless (member name (atty/ui:themes))
      (error "there is no theme called ~S; there are ~{~(~S~)~^, ~}" value (atty/ui:themes)))
    name))

(defsetting +theme+ :ef-dream
  "Which theme the frames, the bar and the overlays are coloured by."
  :check #'check-theme)

(after-setting '+theme+ (lambda (name) (setf (atty/ui:active) name)))

(defun check-string (value)
  (if (stringp value) value (error "~S is not a string" value)))

(defun check-palette (value)
  (unless (and (listp value) (= 16 (length value)) (every #'atty/ui:unhex value))
    (error "the palette is sixteen colours like \"#ff6f6f\"; ~S is not" value))
  value)

(defsetting +gui-font+ ""
  "The font atty gui draws with, by name, such as \"Menlo\"; empty is the system's monospaced font."
  :check #'check-string)

(defsetting +gui-font-size+ 13
  "How big atty gui draws, in points; ⌘= and ⌘- change it for that window."
  :check (check-number 6))

(defsetting +gui-palette+
  '("#232025" "#ff6f6f" "#51b04f" "#c0b24f" "#57b0ff" "#ffaacf" "#6fb3c0" "#efd5c5"
    "#5b595e" "#f3a0a0" "#a9c99f" "#deb07a" "#80aadf" "#e3b0c0" "#8fcfd0" "#ffffff")
  "The sixteen colours atty gui shows a program's colours 0 to 15 in."
  :check #'check-palette)

(defsetting +gui-option-is-meta+ t
  "Whether ⌥ in atty gui is meta, sending escape before the key, rather than typing the character it makes."
  :check #'check-boolean)

;;; Hooks: lists of functions run when something happens. One that comes
;;; apart is shown, or said to the log when nobody is looking, and the rest
;;; still run: a slip in somebody's init is not a reason for atty to stop.

(defvar *hooks* nil "Every hook: (name symbol doc).")

(defmacro defhook (name doc)
  (let ((symbol (intern (format nil "*~A-HOOK*" (symbol-name name)))))
    `(progn
       (defvar ,symbol nil ,doc)
       (setf *hooks* (append (remove ',name *hooks* :key #'first)
                             (list (list ',name ',symbol ,doc))))
       ',symbol)))

(defun hook-symbol (name)
  (or (second (find name *hooks* :key #'first :test #'string=))
      (error "there is no hook called ~(~A~); there are ~{~(~A~)~^, ~}"
             name (mapcar #'first *hooks*))))

(defun add-hook (name does)
  "Run DOES when NAME happens, after whatever was already there."
  (let ((symbol (hook-symbol name)))
    (unless (member does (symbol-value symbol))
      (setf (symbol-value symbol) (append (symbol-value symbol) (list does))))
    does))

(defun remove-hook (name does)
  (let ((symbol (hook-symbol name)))
    (setf (symbol-value symbol) (remove does (symbol-value symbol)))
    does))

(defun run-hook (name &rest args)
  "Run everything on the hook called NAME with ARGS. Answers how many ran."
  (let ((ran 0)
        (client (and (boundp '*client*) (symbol-value '*client*))))
    (dolist (does (symbol-value (hook-symbol name)) ran)
      (handler-case (progn (apply does args) (incf ran))
        (error (e)
          (if client
              (show-error client (format nil "the ~(~A~) hook" name) e)
              (format *error-output* "~&atty: the ~(~A~) hook came apart: ~A~%" name e)))))))

(defhook session-made "A session was made: (session).")
(defhook window-made "A window was made: (session window).")
(defhook pane-started "A pane's program was started: (session pane).")
(defhook pane-ended "A pane was closed: (session pane).")
(defhook client-attached "This client is attached and has been greeted: (client).")
(defhook client-detached "This client has left: (client).")
(defhook server-saving "The server is about to save its state to disk: (server).")
(defhook server-restored "The server brought its sessions back from disk: (server sessions).")
