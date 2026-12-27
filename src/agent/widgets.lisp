;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty/agent)

(defparameter +markers+ "❯›>▸▶►●➤→")

(defparameter +blank+ (list #\Space (code-char #xA0)))

(defparameter +braille+
  (format nil "~C-~C" (code-char #x2800) (code-char #x28FF)))

(defparameter +spinner-scanner+
  (ppcre:create-scanner
   (format nil "^\\s*[*·✢✳✶✻✽◐◑◒◓~A]\\s+(\\S[^…]*?)…(?:\\s*\\((?:(\\d+)m\\s*)?(\\d+)s)?"
           +braille+)))

(defparameter +glyph-spinner-scanner+
  (ppcre:create-scanner
   (format nil "^\\s*[◐◑◒◓~A]+\\s+([A-Za-z][^…]*?)\\s*(?:\\((?:(\\d+)m\\s*)?(\\d+)s|$)" +braille+)))

(defparameter +numbered-scanner+
  (ppcre:create-scanner "^(\\s*)(?:([❯›>▸▶►●➤→])\\s*)?(\\d+)\\.\\s+(\\S.*)$"))

(defparameter +marked-scanner+
  (ppcre:create-scanner "^(\\s*)([❯›>▸▶►●➤→])\\s+(\\S.*)$"))

(defun indent-of (line)
  (or (position #\Space line :test-not #'char=) (length line)))

(defun blank-p (line)
  (zerop (length (string-trim +blank+ line))))

(defun matches (regex text)
  (and regex text (ppcre:scan regex text) t))

(defun rule-rows (lines)
  (loop :for line :in lines
        :for y :from 0
        :when (rule-row-p line) :collect y))

(defun prompt-input (term lines)
  (let* ((rules (rule-rows lines))
         (bottom (first (last rules)))
         (top (first (last rules 2))))
    (when (and top bottom (< top bottom) (> (- bottom top) 1)
               (<= (count-if-not #'blank-p (nthcdr (1+ bottom) lines)) 3))
      (let* ((body (subseq lines (1+ top) bottom))
             (first-line (find-if-not #'blank-p body))
             (said (and first-line (string-left-trim +blank+ first-line))))
        (when (and said (find (char said 0) +markers+))
          (let* ((y (+ 1 top (position first-line body)))
                 (from (1+ (position (char said 0) first-line)))
                 (text (string-trim +blank+ (format nil "~{~A~^ ~}"
                                                (cons (subseq first-line from)
                                                      (mapcar (lambda (l) (string-trim +blank+ l))
                                                              (rest (member first-line body))))))))
            (let ((ghost (and (plusp (length text)) (ghost-row-p term y from)))
                  (cursor (term:term-cursor-y term)))
              (list :widget :prompt-input :text text :ghost ghost
                    :draft (and (plusp (length text)) (not ghost)
                                (term:term-cursor-visible term)
                                (not (term:term-synchronized-output term))
                                (<= y cursor (1- bottom))
                                (or (> cursor y) (> (term:term-cursor-x term) (1+ from))))))))))))

(defun compact-prompt (lines hint)
  "A bare prompt followed by a reader-specific status footer. Only inspect
the bottom of the screen, where a quoted transcript cannot match by itself."
  (let* ((last (position-if-not #'blank-p lines :from-end t))
         (start (and last (max 0 (- last 4)))))
    (when (and last (matches hint (nth last lines)))
      (loop :for y :downfrom (1- last) :to start
            :for line := (string-left-trim +blank+ (nth y lines))
            :when (and (plusp (length line)) (char= (char line 0) #\›)
                       (or (= 1 (length line)) (member (char line 1) +blank+)))
              :return (list :widget :prompt-input :text (string-trim +blank+ (subseq line 1)))))))

(defun compact-draft (term lines hint count)
  "Recognize a live editor above its status line without retaining the draft."
  (let ((end (position-if-not #'blank-p lines :from-end t))
        (cursor (term:term-cursor-y term)))
    (when (and end (< cursor end) (term:term-cursor-visible term)
               (not (term:term-synchronized-output term))
               (loop for start from end downto (max (1+ cursor) (1+ (- end count)))
                     thereis (matches hint (if (= start end) (nth end lines)
                                              (format nil "~{~A~^~%~}" (subseq lines start (1+ end)))))))
      (loop for y downfrom cursor to (max 0 (- end 12))
            for line = (nth y lines)
            when (and (uiop:string-prefix-p "› " line)
                      (not (blank-p (subseq line 2)))
                      (or (< y cursor) (> (term:term-cursor-x term) 2)))
              return (list :widget :draft)
            unless (or (blank-p line) (uiop:string-prefix-p "  " line)) return nil))))

(defun ghost-row-p (term y from)
  (let ((row (term:term-grid-row term y)))
    (loop :with seen := nil
          :for x :from from :below (term:term-width term)
          :for ch := (term:row-char row x)
          :for face := (term:row-face row x)
          :unless (member ch +blank+)
            :do (setf seen t)
                (unless (and face (or (term:face-faint face) (grey-p (term:face-fg face))))
                  (return nil))
          :finally (return seen))))

(defun grey-p (color)
  (and (consp color)
       (= (first color) (second color) (third color))
       (< (first color) 160)))

(defun spinner (lines &key (count 12))
  (loop :for line :in (bottom-non-empty lines count)
        :do (dolist (scanner (list +spinner-scanner+ +glyph-spinner-scanner+))
              (ppcre:register-groups-bind (label minutes seconds) (scanner line)
                (return-from spinner
                  (list :widget :spinner
                        :label (string-trim +blank+ label)
                        :seconds (and seconds
                                      (+ (* 60 (if minutes (parse-integer minutes) 0))
                                         (parse-integer seconds)))))))))

(defun full-row-p (term y)
  "Check the last cell on screen. A joined glyph may span several characters."
  (let ((row (term:term-grid-row term y))
        (last (1- (term:term-width term))))
    (or (char/= #\Space (term:row-char row last))
        (and (plusp last) (= 2 (term:char-display-width (term:row-char row (1- last))))))))

(defun footer (lines &key match (count 3) progress-term)
  (loop with bottom = (bottom-non-empty lines count)
        for (line next) on bottom
        for y from (- (length lines) (length bottom))
        for found = (cond ((matches match line) line)
                          ;; A long progress message can split even inside
                          ;; a word. Require a full row and the entire match.
                          ((and progress-term next (full-row-p progress-term y)
                                (not (blank-p next)))
                           (let ((joined (concatenate 'string line next)))
                             (and (matches match joined) joined))))
        when found return (list :widget :footer :line (string-trim +blank+ found))))

(defun title (term &key match)
  (let ((said (term:term-title term)))
    (when (matches match said)
      (list :widget :title :text said))))

;; An option can include scope after a long gap. Match actions against
;; the whole label so an unfamiliar suffix cannot become a known choice.
(defun numbered-options (lines)
  (let ((found nil))
    (loop :for line :in lines
          :for y :from 0
          :do (ppcre:register-groups-bind (indent marker number label)
                  (+numbered-scanner+ line)
                (push (list :y y :number (parse-integer number) :marker (and marker t)
                            :label (string-trim +blank+ label) :column (length indent))
                      found)))
    (let ((run nil))
      (dolist (option found)
        (cond ((null run) (push option run))
              ((= (getf option :number) (1- (getf (first run) :number))) (push option run))
              ((= 1 (getf (first run) :number)) (return))
              (t (setf run (list option)))))
      (when (and (>= (length run) 2) (= 1 (getf (first run) :number)))
        run))))

(defun marked-options (lines)
  (loop :for line :in lines
        :for y :from 0
        :for found := (multiple-value-bind (start end starts) (ppcre:scan +marked-scanner+ line)
                        (declare (ignore end))
                        (and start
                             (list :y y :marker t
                                   :label (string-trim +blank+ (subseq line (aref starts 2)))
                                   :column (aref starts 2))))
        :with best := nil
        :when found
          :do (let ((group (list found)))
                (flet ((sibling (at)
                         (let ((other (and (<= 0 at (1- (length lines))) (nth at lines))))
                           (and other (not (blank-p other))
                                (= (indent-of other) (getf found :column))
                                (list :y at :marker nil
                                      :label (string-trim +blank+ other)
                                      :column (getf found :column))))))
                  (loop :for at :downfrom (1- y)
                        :for other := (sibling at)
                        :while other :do (push other group))
                  (loop :for at :from (1+ y)
                        :for other := (sibling at)
                        :while other :do (setf group (append group (list other)))))
                (when (>= (length group) 2)
                  (setf best group)))
        :finally (return best)))

(defun option-details (lines options)
  (loop :for (option next) :on options
        :collect (let ((from (1+ (getf option :y)))
                       (to (if next (getf next :y) (length lines))))
                   (loop :for y :from from :below to
                         :for line := (nth y lines)
                         :while (and (> (indent-of line) (getf option :column))
                                     (not (rule-row-p line)))
                         :collect (string-trim +blank+ line)))))

(defun border-p (line)
  (let ((said (string-trim +blank+ line)))
    (and (plusp (length said)) (find (char said 0) "╭╰"))))

(defun unframed (lines)
  (let ((frame (framed lines)))
    (if (null frame)
        (values lines nil)
        (values (loop :for line :in lines
                      :for y :from 0
                      :collect (let ((left (position #\│ line))
                                     (right (position #\│ line :from-end t)))
                                 (if (and (< (getf frame :top) y (getf frame :bottom))
                                          left right (< left right))
                                     (let ((copy (copy-seq line)))
                                       (setf (char copy left) #\Space
                                             (char copy right) #\Space)
                                       copy)
                                     line)))
                frame))))

(defun choice (term lines)
  (multiple-value-bind (lines frame) (unframed lines)
    (choice-in term lines frame)))

(defun choice-in (term lines frame)
  (let ((options (or (numbered-options lines) (marked-options lines))))
    (when options
      (let* ((first-y (getf (first options) :y))
             (last-y (getf (first (last options)) :y))
             (inside (and frame (< (getf frame :top) first-y (getf frame :bottom))))
             (start (if inside
                        (1+ (getf frame :top))
                        (let ((rule (position-if #'rule-row-p lines :end first-y :from-end t)))
                          (if rule (1+ rule) 0))))
             ;; A long run of spaces can separate a command and its arguments.
             (above (loop :for y :from start :below first-y
                          :for line := (nth y lines)
                          :unless (blank-p line) :collect (string-trim +blank+ line)))
             (question (find-if (lambda (l) (find #\? l)) above :from-end t))
             (selected (or (position-if (lambda (o) (getf o :marker)) options)
                           (position-if (lambda (o) (row-inverse-p term (getf o :y)
                                                                   (getf o :column)))
                                        options)))
             (hint (find-if (lambda (l) (not (or (blank-p l) (border-p l))))
                            (nthcdr (1+ last-y) lines)))
             (paragraphs (let ((out nil) (now nil))
                           (loop :for y :from start :below first-y
                                 :for line := (string-trim +blank+ (nth y lines))
                                 :do (if (zerop (length line))
                                         (when now (push (nreverse now) out) (setf now nil))
                                         (push line now)))
                           (when now (push (nreverse now) out))
                           (nreverse out))))
        (list :widget :choice
              :question question
              :subject (if question (subseq above 0 (position question above :from-end t)) above)
              :text (format nil "~{~A~^~%~}" above)
              :paragraphs paragraphs
              :options (mapcar (lambda (o) (getf o :label)) options)
              :details (option-details lines options)
              :selected selected
              :numbered (and (getf (first options) :number) t)
              :hint (and hint (string-trim +blank+ hint)))))))

(defun framed (lines)
  (let* ((top (position-if (lambda (l) (let ((s (string-trim +blank+ l)))
                                         (and (plusp (length s)) (char= (char s 0) #\╭))))
                           lines :from-end t))
         (bottom (and top (position-if (lambda (l) (let ((s (string-trim +blank+ l)))
                                                     (and (plusp (length s)) (char= (char s 0) #\╰))))
                                       lines :start top))))
    (when bottom
      (let ((left (position #\╭ (nth top lines))))
        (list :widget :framed :top top :bottom bottom :left left
              :lines (loop :for y :from (1+ top) :below bottom
                           :collect (string-trim " │" (nth y lines))))))))

(defun said (lines marker)
  (let ((line (find-if (lambda (l)
                         (let ((s (string-trim +blank+ l)))
                           (and (> (length s) (length marker))
                                (string= marker s :end2 (length marker)))))
                       (above-prompt-box lines) :from-end t)))
    (and line (string-trim (append +blank+ (coerce marker 'list)) line))))

(defun confirmation-labels (body options end)
  "A label can wrap. Keep even a long scope such as an allowed command prefix."
  (loop for (option next) on options
        for from = (1+ (getf option :y))
        for to = (if next (getf next :y) end)
        for rest = (loop for line in (subseq body from to)
                         unless (blank-p line) collect (string-trim +blank+ line))
        collect (format nil "~{~A~^ ~}" (cons (getf option :label) rest))))

(defparameter +changed-line-scanner+ (ppcre:create-scanner "^\\d+\\s+[+-]"))

(defparameter +file-count-scanner+ (ppcre:create-scanner "^• Edited (\\d+) files "))

(defun visible-edit-p (excerpt destinations)
  "Require a visible change for each destination. A folded file can have
a heading and a Show details hint without a single changed line."
  (when excerpt
    (let ((count nil) (files 0) (changed nil))
      (ppcre:register-groups-bind (number) (+file-count-scanner+ (first excerpt))
        (setf count (parse-integer number)))
      (dolist (line excerpt)
        (cond ((starts line "└ ")
               (when (and (plusp files) (not changed)) (return-from visible-edit-p nil))
               (incf files)
               (setf changed nil))
              ((matches +changed-line-scanner+ line) (setf changed t))))
      (and changed (if count (= destinations count files) (and (= destinations 1) (zerop files)))))))

(defun confirmation-context (above start kind)
  "Keep the displayed operation first. Bind edit decisions to the visible
diff as well as the destination, even when the filename stays the same."
  (when start
    (let* ((body (nthcdr (1+ start) above))
           (prefix (ecase kind (:permission "$ ") (:edit "Destination: ")))
           (at (position-if (lambda (line) (and (starts line prefix) (> (length line) (length prefix))))
                            body))
           (diff (and (eq kind :edit)
                      (position-if (lambda (line) (starts line "• Added " "• Edited " "• Deleted "))
                                   above :end start)))
           (excerpt (and diff (subseq above diff start))))
      (when (and at (or (eq kind :permission)
                        (visible-edit-p excerpt (count-if (lambda (line) (starts line prefix)) body))))
        (append (nthcdr at body) (subseq body 0 at) excerpt)))))

(defun confirmation-choice (lines question footer actions kind)
  "Read a numbered confirmation from its heading down to the last visible
hint. Require a single selection and a known meaning for every option."
  (let* ((end (position-if-not #'blank-p lines :from-end t))
         (hint (and end (string-trim +blank+ (nth end lines)))))
    (unless (matches footer hint) (return-from confirmation-choice nil))
    (let* ((body (subseq lines 0 end))
           (options (numbered-options body))
           (selected (position-if (lambda (o) (getf o :marker)) options)))
      (unless (and selected (= 1 (count-if (lambda (o) (getf o :marker)) options)))
        (return-from confirmation-choice nil))
      (let* ((above (loop for line in body repeat (getf (first options) :y)
                          unless (blank-p line) collect (string-trim +blank+ line)))
             (start (position-if (lambda (line) (matches question line)) above :from-end t))
             (header (and start (nthcdr start above)))
             (context (confirmation-context above start kind))
             (labels (confirmation-labels body options end))
             (meanings
               (loop for label in labels
                     collect (loop for (name kind pattern) in actions
                                   when (and (eq kind :option) (matches pattern label))
                                     return name))))
        ;; Missing, duplicated, reordered or unfamiliar options require
        ;; opening the pane. Never infer an answer from its position alone.
        (when (and context
                   (member meanings '((:approve :deny) (:approve :approve-always :deny))
                           :test #'equal))
          (list :widget :choice :question (first header)
                :context context
                :text (format nil "~{~A~^~%~}" (cons (first header) context))
                :options labels :numbered t :selected selected :hint hint))))))
