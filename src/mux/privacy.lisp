;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

(defclass output-protection ()
  ((values :initform nil :accessor guarded-values)
   (previous-policy :initform nil :accessor previous-policy)
   (provisional :initform nil :accessor provisional-cells)
   (context :initform "" :accessor output-context)
   (key-block :initform nil :accessor inside-private-key-p)
   (scrollback :initarg :scrollback :reader normal-scrollback)))

(defun guard-issued-value (pane name value)
  "Publish an immutable list before replying to the process. Keep older
values covered through rotation. Never put this list in the saved pane."
  (let ((guard (pane-protection pane)))
    (unless (assoc value (guarded-values guard) :test #'equal)
      (push (cons (copy-seq value) name) (guarded-values guard)))))

(defgeneric secret-ranges (detector text report)
  (:documentation "Call REPORT with the start and exclusive end of each sensitive span in TEXT."))

(defclass secret-pattern ()
  ((scanner :initarg :scanner :reader secret-scanner)))

(defmethod secret-ranges ((detector secret-pattern) text report)
  (cl-ppcre:do-matches (start end (secret-scanner detector) text)
    (funcall report start end)))

(defun secret-pattern (pattern)
  (make-instance 'secret-pattern :scanner (cl-ppcre:create-scanner pattern)))

(defparameter *secret-detectors*
  (list (secret-pattern
         (format nil "~{~A~^|~}"
                 '("\\b(?:AKIA|ASIA)[A-Z0-9]{16}"
                   "\\b(?:gh[pousr]_|github_pat_)[a-zA-Z0-9_]{8,}"
                   "\\beyJ[\\w-]{6,}\\.eyJ[\\w-]+\\.[\\w-]+"
                   "(?i:\\bbearer[ \\t]+[a-z0-9._~+/=-]+)"
                   "(?i:\\b(?:aws_secret_access_key|aws_session_token|password|api[_-]?key|access_token)[ \\t]*[:=][ \\t]*[\"']?[^\\s\"']+)"
                   "(?i:\\b(?:postgres(?:ql)?|mysql|redis|mongodb(?:\\+srv)?)://[^\\s/@:]+:[^\\s/@]+@)")))))

(defun add-secret-detector (detector)
  "Register a regular expression or an object implementing SECRET-RANGES."
  (let ((instance (if (stringp detector) (secret-pattern detector) detector)))
    (unless (compute-applicable-methods #'secret-ranges (list instance "" #'identity))
      (error "Expected a regular expression or a SECRET-RANGES detector."))
    (pushnew instance *secret-detectors*)
    instance))

(defparameter +private-pane+
  '(:scrollback nil :agent-access nil :capture nil :clipboard nil :persist-output nil))

(defun check-pane-privacy (options)
  (unless (or (eq options t)
              (and (listp options) (evenp (length options))
                   (loop for (key value) on options by #'cddr
                         always (and (member key +private-pane+) key (typep value 'boolean)))))
    (error "Pane privacy takes T or a list of capabilities and booleans."))
  (if (eq options t) +private-pane+ options))

(defun pane-allows (pane capability)
  (getf (pane-privacy pane) capability t))

(defun configure-pane-privacy (pane options)
  "Change policy on the pane thread. Never publish a private frame on exit."
  (let* ((term (pane-term pane))
         (guard (pane-protection pane))
         (old (pane-privacy pane)))
    (setf (pane-privacy pane) (check-pane-privacy options))
    (when (and old (not (equal old (pane-privacy pane))) (not (eq options t)))
      (dotimes (y (term:term-height term))
        (term:blank-span (term:term-grid-row term y) 0 (term:term-width term)))
      (loop for row across (or (term:term-main-grid term) #())
            do (term:blank-span row 0 (term:row-width row)))
      (setf (output-context guard) "" (provisional-cells guard) nil
            (pane-shown pane) nil (pane-cover pane) nil (pane-covered pane) nil))
    (when (or old (not (pane-allows pane :scrollback)))
      (term:term-trim-scrollback term 0))
    (setf (term:term-max-scrollback term)
          (if (pane-allows pane :scrollback) (normal-scrollback guard) 0)
          (pane-touched pane) (now-ms) (pane-save-soon pane) t)
    (when (or old (not (pane-allows pane :agent-access)))
      (setf (pane-agent pane) (agent:make-agent :command (if (pane-allows pane :agent-access)
                                                            (pane-command pane) "sh"))
            (pane-programs pane) nil (pane-paths pane) nil
            (pane-front pane) nil (pane-kept-front pane) nil
            (pane-pending-prompt pane) nil
            (pane-events pane) nil (pane-events-count pane) 0
            (pane-log pane) nil (pane-log-count pane) 0
            (pane-title pane) nil (term:term-title term) ""))
    (pane-privacy pane)))

(defun toggle-private-mode (pane)
  (let ((guard (pane-protection pane)))
    (cond ((equal (pane-privacy pane) +private-pane+)
           (configure-pane-privacy pane (shiftf (previous-policy guard) nil))
           nil)
          (t (setf (previous-policy guard) (pane-privacy pane))
             (configure-pane-privacy pane t)
             t))))

(defvar *exposures* 0)

(defun note-exposure (pane name)
  ;; A Review item contains only a ticket, a clock and an optional alias.
  (when (or (null (pane-incident pane)) (and name (not (third (pane-incident pane)))))
    (setf (pane-incident pane)
          (list (format nil "vault-leak-~D-~D" (pane-id pane) (next-number '*exposures*))
                (now-ms) name))
    (when (pane-woken pane) (pane-tell pane))))

(defun map-sensitive-spans (pane text report)
  (dolist (entry (guarded-values (pane-protection pane)))
    (loop with needle = (car entry)
          for from = 0 then (1+ at)
          for at = (search needle text :start2 from)
          while at do (funcall report at (+ at (length needle)) (cdr entry))))
  (dolist (detector *secret-detectors*)
    (handler-case
        (secret-ranges detector text
                       (lambda (start end) (funcall report start end nil)))
      ;; A broken extension must not expose the text or kill a PTY reader.
      (error () (funcall report 0 (length text) nil)))))

(defun protected-text (pane text)
  "Metadata is independent of the printable PTY stream."
  (when text
    (let (copy)
      (map-sensitive-spans pane text
        (lambda (start end name)
          (declare (ignore name))
          (unless copy (setf copy (copy-seq text)))
          (fill copy #\• :start start :end end)))
      (or copy text))))

(defun pane-description-text (pane text)
  (and (pane-allows pane :agent-access) (protected-text pane text)))

(defun span-columns (text start end)
  (loop for i = start then (term:glyph-end text i)
        while (< i end) sum (term:char-display-width (char text i))))

(defun restore-provisional-cells (guard)
  ;; Only the pane thread sees the unmasked cells while it decides whether
  ;; the next run completes the match. Never save these in a snapshot.
  (loop for (row x ch tail) in (shiftf (provisional-cells guard) nil)
        when (char= #\• (term:row-char row x))
          do (setf (term:row-char row x) ch)
             (when tail (push (cons x tail) (term:row-tails row)))))

(defun mask-previous-columns (term columns &optional provisional)
  "Complete a match split across writes, SGR changes and soft wraps."
  (loop for y downfrom (term:term-cursor-y term) to 0
        for row = (term:term-grid-row term y)
        for end = (+ (term:term-cursor-x term) (if (term:term-wrap-pending term) 1 0))
          then (term:row-continued row)
        while (and end (plusp columns))
        do (loop for x downfrom (1- end) to (max 0 (- end columns))
                 do (when provisional
                      (push (list row x (term:row-char row x) (term:row-tail row x))
                            (provisional-cells provisional)))
                    (setf (term:row-char row x) #\•))
           (decf columns end)))

(defun protect-incomplete-value (term guard)
  "Conceal the longest suffix that could still become a broker value."
  (let* ((text (output-context guard)) (end (length text)) (from end))
    (loop for (value) in (guarded-values guard)
          do (loop for at = (max 0 (1+ (- end (length value)))) then (1+ start)
                   for start = (and (< at from) (position (char value 0) text :start at :end from))
                   while start
                   when (string= text value :start1 start :end2 (- end start))
                     do (setf from start) (return)))
    (when (< from end)
      (mask-previous-columns term (span-columns text from end) guard))))

(defun protected-run (pane term run)
  (let* ((guard (pane-protection pane))
         (prior (output-context guard))
         (offset (length prior))
         (text (if (zerop offset) run (concatenate 'string prior run)))
         (end (length text))
         (keep (loop with limit = 512 for (value) in (guarded-values guard)
                     do (setf limit (max limit (length value))) finally (return limit)))
         (mask nil))
    (restore-provisional-cells guard)
    (labels ((cover (start stop name)
               (when (> stop offset)
                 (note-exposure pane name)
                 (when (< start offset)
                   (mask-previous-columns term (span-columns text start offset)))
                 (unless mask (setf mask (make-array (length run) :element-type 'bit :initial-element 0)))
                 (fill mask 1 :start (max 0 (- start offset)) :end (- stop offset)))))
      (map-sensitive-spans pane text #'cover)
      (when (or (inside-private-key-p guard)
                (and (search "-----" text) (cl-ppcre:scan "-----BEGIN [A-Z ]*PRIVATE KEY-----" text)))
        (cover 0 end nil)
        (setf (inside-private-key-p guard)
              (not (cl-ppcre:scan "-----END [A-Z ]*PRIVATE KEY-----" text))))
      (setf (output-context guard) (if (<= end keep) text (subseq text (- end keep))))
      (if (null mask) run
          (with-output-to-string (out)
            (loop for i from 0 below (length run) by 1
                  for ch = (char run i)
                  do (if (zerop (bit mask i))
                         (write-char ch out)
                         (progn
                           (dotimes (n (term:char-display-width ch)) (write-char #\• out))
                           (setf i (1- (term:glyph-end run i)))))))))))

(defun protect-edited-row (pane term)
  ;; A cursor movement can complete a match without printing it in order.
  (let ((row (term:term-grid-row term (term:term-cursor-y term))))
    (map-sensitive-spans pane (term:row-chars row)
      (lambda (start end name)
        (note-exposure pane name)
        (loop for x from start below end do (setf (term:row-char row x) #\•))))))

(defun protect-pane (pane)
  (let* ((term (pane-term pane))
         (guard (make-instance 'output-protection :scrollback (term:term-max-scrollback term))))
    (setf (pane-protection pane) guard
          (term:term-output-filter term)
          (lambda (term channel text)
            (case channel
              (:text (protected-run pane term text))
              (:after-write
               (protect-edited-row pane term)
               (when (guarded-values guard) (protect-incomplete-value term guard)))
              (:break
               (restore-provisional-cells guard)
               (setf (output-context guard) ""))
              (52 (when (pane-allows pane :clipboard) text))
              ((0 2 7 8) (pane-description-text pane text))
              (otherwise text))))))
