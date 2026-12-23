;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:term)

(declaim (optimize (speed 3) (safety 1)))

(defvar *dec-line-drawing-table* (make-hash-table :test 'eql))

(macrolet ((def-chars (&rest pairs)
             `(progn
                ,@(loop for (from to) on pairs by #'cddr
                        collect `(setf (gethash ,from *dec-line-drawing-table*)
                                       ,to)))))
  (def-chars
    #\+ #\→  #\, #\←  #\- #\↑  #\. #\↓  #\0 #\█
    #\` #\◆  #\a #\▒  #\b #\␉  #\c #\␌  #\d #\␍
    #\e #\␊  #\f #\°  #\g #\±  #\h #\░  #\i #\#
    #\j #\┘  #\k #\┐  #\l #\┌  #\m #\└  #\n #\┼
    #\o #\⎺  #\p #\⎻  #\q #\─  #\r #\⎼  #\s #\⎽
    #\t #\├  #\u #\┤  #\v #\┴  #\w #\┬  #\x #\│
    #\y #\≤  #\z #\≥  #\{ #\π  #\| #\≠  #\} #\£
    #\~ #\•))

(declaim (inline char-display-width))
(defun char-display-width (ch)
  (let ((code (char-code ch)))
    (cond ((< code 32) 0)
          ((= code #x7F) 0)
          ;; nothing below the first combining mark is anything but one column,
          ;; and that is every character most output is made of
          ((< code #x0300) 1)
          ((or (and (<= #x0300 code) (<= code #x036F))
               (and (<= #x0483 code) (<= code #x0489))
               (and (<= #x0591 code) (<= code #x05C7))
               (and (<= #x064B code) (<= code #x065F))
               (and (<= #x200B code) (<= code #x200F))
               (= code #x2060)
               (and (<= #x20D0 code) (<= code #x20FF))
               (and (<= #xFE00 code) (<= code #xFE0F))
               (and (<= #xFE20 code) (<= code #xFE2F))
               (= code #xFEFF))
           0)
          ((or (and (<= #x1100 code) (<= code #x115F))
               (and (<= #x2E80 code) (<= code #x2FFF))
               (and (<= #x3000 code) (<= code #x9FFF))
               (and (<= #xA000 code) (<= code #xA4CF))
               (and (<= #xAC00 code) (<= code #xD7A3))
               (and (<= #xF900 code) (<= code #xFAFF))
               (and (<= #xFF01 code) (<= code #xFF60))
               (and (<= #x1F000 code) (<= code #x1FAFF))
               (and (<= #x20000 code) (<= code #x2FFFD))
               (and (<= #x30000 code) (<= code #x3FFFD)))
           2)
          (t 1))))

(declaim (inline translate-charset))
(defun translate-charset (ch charset)
  (case charset
    (:dec-line-drawing
     (or (gethash ch *dec-line-drawing-table*) ch))
    (:uk (if (char= ch #\#) #\£ ch))
    (:dec-supplemental
     ;; the 96-character DEC Supplemental set sits where ISO Latin-1's
     ;; supplement does: each 7-bit code an eighth-bit set away from it.
     (let ((code (char-code ch)))
       (if (<= #x20 code #x7E) (code-char (+ code #x80)) ch)))
    (t ch)))

(declaim (inline current-charset-mapping))
(defun current-charset-mapping (term)
  (case (term-active-charset term)
    (:g0 (term-g0 term))
    (:g1 (term-g1 term))
    (:g2 (term-g2 term))
    (:g3 (term-g3 term))
    (t :us-ascii)))

(defconstant +max-tail+ 32)

(defun combining-code-p (code)
  (and (>= code #x300) (not (member code '(#x200B #x200E #x200F #x2060 #xFEFF)))))

(defun restore-tails (row tails start end)
  "Replace suffixes in a span. A peer may only supply printable emoji
and combining characters, never arbitrary terminal input."
  (clear-tails row start end)
  (loop for (x . suffix) in tails
        do (unless (and (integerp x) (<= start x) (< x end)
                        (stringp suffix) (<= 1 (length suffix) +max-tail+)
                        (not (row-tail row x))
                        (every (lambda (ch)
                                 (let ((code (char-code ch)))
                                   (or (<= #x1F000 code #x1FAFF)
                                       (and (zerop (char-display-width ch)) (combining-code-p code)))))
                               suffix))
             (error "Invalid terminal cell suffix at column ~S" x))
           (push (cons x suffix) (row-tails row))))

(defun joins-emoji-p (base previous code)
  (and (<= #x1F000 base #x1FAFF) (<= #x1F000 code #x1FAFF)
       (or (<= #x1F3FB code #x1F3FF) (eql previous #x200D))))

(defun glyph-end (text start)
  "Index after a display glyph beginning at START. Use the same bounded
suffix rules as streaming PTY writes when measuring labels or highlights."
  (let ((base (char-code (char text start))))
    (loop for i from (1+ start) below (min (length text) (+ start 1 +max-tail+))
          for ch = (char text i) for code = (char-code ch)
          while (and (>= code #x300) (/= base 32)
                     (or (and (zerop (char-display-width ch)) (combining-code-p code))
                         (joins-emoji-p base (char-code (char text (1- i))) code)))
          finally (return i))))

(defun extend-glyph (term ch width)
  "Consume a combining mark or the next emoji of a joined sequence.
A pending wrap still belongs to the last column of the current row."
  (let* ((code (char-code ch))
         (zero (zerop width))
         (emoji (<= #x1F000 code #x1FAFF)))
    (when (or zero emoji)
      (when (and zero (not (combining-code-p code)))
        (return-from extend-glyph t))
      (let* ((row (term-grid-row term (term-cursor-y term)))
             (x (- (term-cursor-x term) (if (term-wrap-pending term) 0 1))))
        (when (and (plusp x) (char= #\Space (row-char row x))
                   (= 2 (char-display-width (row-char row (1- x)))))
          (decf x))
        (when (or (minusp x) (char= #\Space (row-char row x)))
          (return-from extend-glyph zero))
        (let ((tail (row-tail row x)))
          (when (or zero
                    (joins-emoji-p (char-code (row-char row x))
                                   (and tail (char-code (char tail (1- (length tail))))) code))
            (when (< (length tail) +max-tail+)
              (clear-tails row x (1+ x))
              (push (cons x (concatenate 'string tail (string ch))) (row-tails row)))
            t))))))

(defun term-write (term str &optional (start 0) (end (length str)))
  (if (typep str '(simple-array character (*)))
      (%term-write term str start end)
      (%term-write term (coerce str '(simple-array character (*))) start end)))

(defun %term-write (term str start end)
  (declare (type (simple-array character (*)) str) (type fixnum start end))
  (let* ((w (term-width term))
         (grid (the simple-vector (term-grid term)))
         (charset (current-charset-mapping term))
         (plainp (eq charset :us-ascii))
         (face (intern-face term)))
    (declare (type fixnum w))
    (do ((idx start (1+ idx)))
        ((>= idx end))
      (let* ((raw-ch (char str idx))
             (code (char-code raw-ch))
             ;; the overwhelming majority of what a program writes: plain
             ;; ascii under no charset, one column, nothing to translate. It
             ;; is worth knowing that without asking two functions.
             (plain (and plainp (< 31 code 127)))
             (ch (if plain raw-ch (translate-charset raw-ch charset)))
             (cw (if plain 1 (char-display-width ch))))
        (declare (type fixnum code cw))
        (unless (and (not plain) (extend-glyph term ch cw))
          (setf (term-last-char term) ch)
          ;; the wrap comes first. An insert shifts the row the cursor is on,
          ;; and a character with a wrap pending belongs to the next row, not
          ;; this one -- and term-insert-char clears the flag, so doing it the
          ;; other way round means the wrap never happens at all.
          (when (term-wrap-pending term)
            (setf (term-wrap-pending term) nil)
            (when (term-auto-margin term)
              (setf (row-continued (svref grid (term-cursor-y term))) w
                    (term-cursor-x term) 0)
              (if (= (term-cursor-y term) (term-scroll-bottom term))
                  (term-scroll-up term 1)
                  (incf (term-cursor-y term)))))
          (when (term-insert-mode term)
            (term-insert-char term cw))
          (let ((x (term-cursor-x term))
                (y (term-cursor-y term))
                (row (the row (svref grid (term-cursor-y term)))))
            (when (and (> w 1) (= cw 2) (>= (1+ x) w))
              (setf (row-continued row) x
                    (row-char row x) #\Space
                    (row-face row x) face)
              (setf (term-cursor-x term) 0)
              (if (= y (term-scroll-bottom term))
                  (term-scroll-up term 1)
                  (incf (term-cursor-y term)))
              (setf x (term-cursor-x term)
                    y (term-cursor-y term)
                    row (the row (svref grid y))))
            (setf (row-char row x) ch
                  (row-face row x) face)
            (when (= cw 2)
              (when (< (1+ x) w)
                (setf (row-char row (1+ x)) #\Space
                      (row-face row (1+ x)) face)))
            (let ((next (+ x cw)))
              (declare (type fixnum next))
              (if (>= next w)
                  (setf (term-cursor-x term) (1- w)
                        (term-wrap-pending term) t)
                  (setf (term-cursor-x term) next)))))))))
