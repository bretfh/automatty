;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

;;; Setup runs in the client, before connecting to a server or loading a
;;; user's code. Values only come from these choices. Preview and save use
;;; the same string, including when the terminal is too small for a demo.

(defparameter +setup-options+
  '(("Layout" :desk ("Desk" t) ("Classic" nil))
    ("Theme" :theme ("Dream" :ef-dream) ("Harbor" :harbor) ("Paper" :paper))
    ("Prefix" :prefix ("C-b" "C-b") ("C-a" "C-a"))
    ("Wheel" :wheel-rows ("1 row" 1) ("3 rows" 3) ("6 rows" 6))
    ("Scrollbars" :scrollbars-by-default ("On" t) ("Off" nil))
    ("Config" nil ("Lisp" nil) ("Moonli + Lisp" t))))

(defstruct setup
  (values (list t :harbor "C-b" 3 t nil))
  (row 0)
  pressed
  (review nil))

(defun setup-code (setup &optional moonli)
  (with-output-to-string (out)
    (write-string (if moonli "configure(" "(configure") out)
    (loop for (nil key) in +setup-options+
          for (value . more) on (butlast (setup-values setup))
          do (format out "~%  ~(~S~)~A " key (if moonli "," ""))
             (cond ((and moonli (integerp value)) (format out "parse-integer(\"~D\")" value))
                   ((stringp value) (prin1 value out))
                   (t (format out "~(~S~)" value)))
             (when (and moonli more) (write-char #\, out)))
    (format out ")~%")))

(defun write-setup (file code)
  (ensure-directories-exist file)
  ;; Main treats a closed terminal as a normal exit. A disk write failure
  ;; must still be reported.
  (handler-case
      (with-open-file (out file :direction :output :if-exists nil :if-does-not-exist :create)
        (unless out (error "~A already exists. Your file is unchanged." file))
        (write-string code out))
    (stream-error (e) (error "Could not write ~A. ~A" file e))))

(defun setup-guidance (setup)
  (case (setup-row setup)
    (0 (if (first (setup-values setup))
           "Desk shows sessions and agents beside your terminal."
           "Classic lists sessions along the left."))
    (1 "The colors here match your new workspace.")
    (2 (format nil "Press ~A then ? to see your shortcuts." (third (setup-values setup))))
    (3 "Rows to scroll with one wheel step.")
    (4 "Show a scroll handle beside each pane.")
    (5 "Moonli saves source alongside init.lisp.")))

(defun setup-source-file (file)
  (make-pathname :type "moonli" :defaults file))

(defun setup-save (setup file)
  "Always create a loadable init. Never replace either existing file."
  (when (sixth (setup-values setup))
    (write-setup (setup-source-file file) (setup-code setup t)))
  (write-setup file (setup-code setup)))

(defun setup-option (setup index option)
  (let ((active (= (setup-row setup) index))
        (value (nth index (setup-values setup))))
    (apply #'atty/ui:row :spacing 1
           (atty/ui:label (format nil " ~A ~11A" (if active "›" " ") (first option))
                          :face (if active :strong-accent :default))
           (loop for (label choice) in (cddr option)
                 collect (bar-button (list index choice)
                                     (atty/ui:label (format nil " ~A " label)
                                                    :face (if (equal choice value) :mode-board :key)))))))

(defun setup-preview (setup)
  (let ((values (setup-values setup)))
    (atty/ui:column :align :stretch :spacing 0
                    (band (atty/ui:label (if (first values) " Desk   Preview  Find   Split" " ◆ Classic   Session rail")
                                         :face :here)
                          (atty/ui:label (format nil " ~A ?  Keys " (third values)) :face :key-hint))
                    (band (list (atty/ui:label "   ● idle   " :face :state-idle)
                                (atty/ui:label " ◐ working   " :face :state-working)
                                (atty/ui:label " ▲ waiting " :face :chip-blocked))
                          (when (fifth values) (atty/ui:label "┃" :face :scroll-thumb))
                          :ground :bg-well))))

(defun setup-tree (setup file exists cols rows)
  (let* ((review (setup-review setup))
         (width (min cols 68))
         (inside (- width 2))
         (moonli (sixth (setup-values setup)))
         (title (cond ((not review) "Make yourself at home")
                      (moonli "Check your Moonli settings")
                      (t "Check your init.lisp")))
         (action (cond ((not review) "Review →") (exists "Print snippet")
                       (moonli "Create both files") (t "Create init.lisp"))))
    (atty/ui:center
     :background-color (bar-face :ground)
     (if (or (< rows 17) (< cols 48))
         (atty/ui:label "Resize to 48 × 17 or press q to exit." :face :strong)
         (fixed
          (atty/ui:framed
           (atty/ui:column
            :spacing 0 :align :stretch :background-color (bar-face :bg)
            (band (list (atty/ui:label " λ automatty " :face :mode-board)
                        (atty/ui:label (format nil "  ~A" title) :face :strong))
                  (atty/ui:label (if review " 2 / 2 " " 1 / 2 ") :face :quiet))
            (atty/ui:label " ")
            (if review
                (atty/ui:column
                 :align :stretch :spacing 0
                 (atty/ui:label (truncate-string (format nil "  ~A" (if moonli (setup-source-file file) file)) inside) :face :here)
                 (atty/ui:label " ")
                 (apply #'atty/ui:column :align :stretch :spacing 0 :background-color (bar-face :bg-well)
                        (loop for line in (uiop:split-string (setup-code setup moonli) :separator '(#\Newline))
                              unless (zerop (length line))
                              collect (atty/ui:label (format nil "   ~A" line) :face :strong)))
                 (atty/ui:label " ")
                 (atty/ui:label (cond (exists "  File exists. Print to copy your changes.")
                                      (moonli "  Also writes init.lisp for Automatty to load.")
                                      (t "  Applies when you start a new server."))
                                :face (if exists :warning :quiet)))
                (atty/ui:column
                 :align :stretch :spacing 0
                 (atty/ui:label "  Click a choice or use ↑ ↓ and ← →." :face :quiet)
                 (atty/ui:label " ")
                 (apply #'atty/ui:column :align :stretch :spacing 0
                        (loop for option in +setup-options+ for i from 0 collect (setup-option setup i option)))
                 (atty/ui:label (format nil "  ~A" (setup-guidance setup)) :face :here)
                 (atty/ui:label "  Preview" :face :quiet)
                 (setup-preview setup)))
            (atty/ui:gap)
            (band (list (bar-button :quit (atty/ui:label " q Cancel " :face :quiet))
                        (when review (bar-button :back (atty/ui:label " ← Back " :face :key-hint))))
                  (bar-button :enter (atty/ui:label (format nil " ↵ ~A " action) :face :mode-board))))
           :line :rounded :face :card)
          width (min 20 rows))))))

(defun setup-step (setup action)
  (let* ((index (setup-row setup))
         (values (setup-values setup))
         (options (cddr (nth index +setup-options+))))
    (cond ((eq :quit action) :quit)
          ((eq :enter action)
           (if (setup-review setup) :finish (setf (setup-review setup) t)))
          ((setup-review setup)
           (when (member action '(:back :left :escape)) (setf (setup-review setup) nil)))
          ((eq action :escape) :quit)
          ((consp action)
           (setf (setup-row setup) (first action)
                 (nth (first action) values) (second action)))
          ((member action '(:up :down :tab))
           (setf (setup-row setup) (mod (+ index (if (eq action :up) -1 1)) (length values))))
          ((member action '(:right :left))
           (let ((i (position (nth index values) options :key #'second :test #'equal)))
             (setf (nth index values)
                   (second (nth (mod (+ i (if (eq action :left) -1 1)) (length options)) options))))))))

(defun setup-action (setup event tree)
  (cond ((and (characterp event) (member (char-code event) '(3 113 81))) :quit)
        ((eql event #\Space) :right)
        ((atom event) nil)
        ((eq (first event) :mouse)
         (let ((e (rest event)))
           ;; Consume the release before leaving raw mode. A drag off the
           ;; button cancels, including on Create.
           (when (and (eq (getf e :button) :left) (not (getf e :drag)))
             (let* ((button (button-at tree (getf e :y) (getf e :x)))
                    (action (and button (bar-button-runs button))))
               (if (getf e :release)
                   (when (equal action (shiftf (setup-pressed setup) nil)) action)
                   (progn (setf (setup-pressed setup) action) nil))))))
        (t (first event))))

(defun draw-client-tree (tree cols rows was)
  (let ((screen (tty:make-screen :width cols :height rows)))
    (setf (tty:screen-cursor-visible screen) nil)
    (atty/cells:draw tree (tty:screen-grid screen) cols rows)
    (let ((runs (if (and was (= cols (tty:screen-width was)) (= rows (tty:screen-height was)))
                    (tty:screen-diff was screen)
                    (loop for y below rows collect (tty:make-run y 0 cols)))))
      (when runs
        (pty:pty-write-string tty:+stdout+
                              (with-output-to-string (s)
                                (tty:encode-frame screen runs s :takes (tty:takes-of))) :utf-8)))
    (values tree screen)))

(defun draw-setup (setup file exists was)
  (multiple-value-bind (rows cols) (terminal-size tty:+stdin+)
    (let ((theme (second (setup-values setup))))
      (unless (eq theme (atty/ui:active)) (setf (atty/ui:active) theme))
      (draw-client-tree (setup-tree setup file (or exists (and (sixth (setup-values setup))
                                                           (probe-file (setup-source-file file)))) cols rows) cols rows was))))

(defun client-events (poll pending timeout handle)
  "Dispatch full events and retain unfinished escape sequences across reads."
  (tty:waiting-clear poll)
  (let ((keys (tty:waiting-add poll tty:+stdin+))
        (wake (tty:waiting-add poll (tty:wake-fd))))
    (tty:wait-on poll (if (plusp (length pending)) 50 timeout))
    (when (tty:readable-p (tty:waiting-back poll wake)) (tty:drain-wake))
    (when (tty:gone-p (tty:waiting-back poll keys)) (return-from client-events nil))
    (let ((more (tty:readable-p (tty:waiting-back poll keys))))
      (when more
        (let ((chunk (pty:pty-read-string tty:+stdin+ 4096)))
          (unless chunk (return-from client-events nil))
          (setf pending (concatenate 'string pending chunk))))
      (loop while (plusp (length pending)) do
        (multiple-value-bind (event used)
            (tty:escape-sequence-to-key-event pending 0 (length pending) more)
          (when (zerop used)
            (when (or (not more) (> (length pending) 64)) (setf pending ""))
            (return))
          (setf pending (subseq pending used))
          (funcall handle event)))))
  pending)

(defun setup-loop (setup file exists poll)
  (let ((tree nil) (screen nil) (pending "") (redraw t))
    (loop until tty:*asked-to-stop* do
      (when (or redraw tty:*resized*)
        (setf tty:*resized* nil redraw nil)
        (multiple-value-setq (tree screen) (draw-setup setup file exists screen)))
      (setf pending
            (client-events poll pending -1
              (lambda (event)
                (let ((action (setup-action setup event tree)))
                  (when (and action (or (member action '(:quit :escape))
                                        (and (>= (tty:screen-width screen) 48)
                                             (>= (tty:screen-height screen) 17))))
                    (case (setup-step setup action)
                      (:quit (return-from setup-loop nil))
                      (:finish (return-from setup-loop t)))
                    (setf redraw t))))))
      (unless pending (return)))))

(defun setup-command (args)
  (let ((setup (make-setup)))
    (cond ((or (equal args '("--print")) (equal args '("--print-moonli")))
           (write-string (setup-code setup (equal (first args) "--print-moonli"))))
          (args (error "usage: atty setup [--print | --print-moonli]"))
          (t
           (unless (and (tty:terminal-p tty:+stdin+) (tty:terminal-p tty:+stdout+))
             (error "setup needs a terminal. Use atty setup --print for a sample."))
           (let* ((file (user-init-file))
                  (exists (probe-file file))
                  (theme (atty/ui:active))
                  (poll (tty:make-waiting 2)))
             (when (unwind-protect
                       (tty:with-host (tty:+stdin+ :to tty:+stdout+)
                         (setup-loop setup file exists poll))
                     (tty:free-waiting poll)
                     (setf (atty/ui:active) theme))
               (if (or exists (probe-file file)
                       (and (sixth (setup-values setup)) (probe-file (setup-source-file file))))
                   (progn (format t "~&Existing settings unchanged. Copy what you want from these settings.~%")
                          (write-string (setup-code setup (sixth (setup-values setup)))))
                   (progn (setup-save setup file)
                          (when (sixth (setup-values setup))
                            (format t "~&Created ~A. After editing, convert it again with tools/moonli-init.lisp.~%"
                                    (setup-source-file file)))
                          (format t "~&Created ~A~%Run atty to get started. Restart an existing server to use these defaults.~%" file)))))))))
