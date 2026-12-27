(in-package #:atty/test)

(def-suite wire :in all)
(in-suite wire)

(defmacro with-wires ((sender reader) &body body)
  (let ((in (gensym "IN")) (out (gensym "OUT")))
    `(multiple-value-bind (,in ,out) (sb-posix:pipe)
       (let ((,sender (mux:make-wire ,out))
             (,reader (mux:make-wire ,in)))
         (unwind-protect (progn ,@body)
           (mux:wire-close ,sender)
           (mux:wire-close ,reader))))))

(defun message-bytes (form)
  (let* ((text (with-standard-io-syntax
                 (let ((*package* (find-package '#:atty)))
                   (prin1-to-string form))))
         (bytes (sb-ext:string-to-octets text :external-format :utf-8)))
    (concatenate 'string (format nil "~D~C" (length bytes) #\Newline)
                 (map 'string #'code-char bytes))))

(defun message-bytes-of-text (text)
  (let ((bytes (sb-ext:string-to-octets text :external-format :utf-8)))
    (concatenate 'string (format nil "~D~C" (length bytes) #\Newline)
                 (map 'string #'code-char bytes))))

(defun taken (reader)
  (mux:wire-receive reader)
  (mux:wire-read-message reader))

(test a-message-written-and-read-back-is-the-same-message
  (with-wires (sender reader)
    (let ((said '(:attach 24 80 (:rgb :blink))))
      (mux:wire-send sender said)
      (is (mux:wire-flush sender))
      (is (equal said (taken reader)))
      (is (null (mux:wire-read-message reader))))))

(test two-messages-in-one-read-are-two-messages
  (with-wires (sender reader)
    (mux:wire-send sender '(:keys "abc"))
    (mux:wire-send sender '(:resize 40 120))
    (mux:wire-flush sender)
    (is (equal '(:keys "abc") (taken reader)))
    (is (equal '(:resize 40 120) (mux:wire-read-message reader)))
    (is (null (mux:wire-read-message reader)))))

(test a-message-delivered-a-byte-at-a-time-is-one-message
  (with-wires (sender reader)
    (let ((bytes (message-bytes '(:cursor 3 4 t :block))))
      (dotimes (i (1- (length bytes)))
        (pty:pty-write-string (mux:wire-fd sender) (string (char bytes i)))
        (mux:wire-receive reader)
        (is (null (mux:wire-read-message reader))
            "a message said itself before all of it had arrived"))
      (pty:pty-write-string (mux:wire-fd sender)
                            (string (char bytes (1- (length bytes)))))
      (is (equal '(:cursor 3 4 t :block) (taken reader))))))

(test growing-a-partly-read-frame-keeps-the-prefix
  (with-wires (sender reader)
    (let* ((payload (make-string 9200 :initial-element #\x))
           (bytes (message-bytes (list :keys payload))))
      (loop for start from 0 below (length bytes) by 3000
            for end = (min (+ start 3000) (length bytes))
            do (pty:pty-write-string (mux:wire-fd sender) (subseq bytes start end))
               (mux:wire-receive reader)
               (if (< end (length bytes))
                   (is (null (mux:wire-read-message reader)))
                   (is (equal (list :keys payload) (mux:wire-read-message reader))))))))

(test a-message-may-not-evaluate-anything
  (with-wires (sender reader)
    (pty:pty-write-string (mux:wire-fd sender)
                          (message-bytes-of-text "(:keys #.(quit))"))
    (signals error (taken reader))))

(test a-message-that-lies-about-its-length-is-refused
  (with-wires (sender reader)
    (pty:pty-write-string (mux:wire-fd sender)
                          (format nil "nine~C(:keys \"x\")" #\Newline))
    (signals error (taken reader))))

(test a-frame-that-went-across-the-wire-is-the-same-screen
  (let* ((pane (term:make-term :width 20 :height 3))
         (screen (tty:make-screen :width 20 :height 3))
         (was (tty:make-screen :width 20 :height 3))
         (there (tty:make-screen :width 20 :height 3)))
    (say pane (csi "1;31m") "red" (csi "0m") " plain "
         (csi "38;2;10;200;30m") "green" (csi "0m")
         (esc "[2;1H") (format nil "~C~C" (code-char #x6F22) (code-char #x5B57)))
    (blit screen pane)
    (multiple-value-bind (said faces)
        (mux:encode-runs screen (tty:screen-diff was screen))
      (let ((form (with-standard-io-syntax
                    (let ((*package* (find-package '#:atty)))
                      (read-from-string (prin1-to-string (list said faces)))))))
        (mux:decode-runs-into-screen there (first form) (second form))))
    (dotimes (y 3)
      (dotimes (x 20)
        (is (char= (char-at screen x y) (char-at there x y))
            "~D,~D is ~S here and ~S there" x y
            (char-at screen x y) (char-at there x y))
        (is (term:face-equal (face-on screen x y) (face-on there x y))
            "~D,~D wears a different face there" x y)))))

(test what-came-off-the-wire-drawn-is-what-was-put-on-it
  (let* ((pane (term:make-term :width 20 :height 3))
         (screen (tty:make-screen :width 20 :height 3))
         (was (tty:make-screen :width 20 :height 3))
         (there (tty:make-screen :width 20 :height 3))
         (host (host there)))
    (say pane (csi "4:3;58;5;9m") "curly" (csi "0m") (esc "[2;1H") (csi "7m") "flipped")
    (blit screen pane)
    (multiple-value-bind (said faces)
        (mux:encode-runs screen (tty:screen-diff was screen))
      (let ((runs (mux:decode-runs-into-screen there said faces)))
        (say host (with-output-to-string (s)
                    (tty:encode-frame there runs s)))))
    (is (null (difference there host)) "~A" (difference there host))))

(test what-a-peer-names-is-not-named-in-this-image
  (let ((form (with-wires (sender reader)
                (let ((*read-eval* nil)
                      (*package* (atty/protocol::message-package reader)))
                  (read-from-string "(:keys a-name-nobody-here-uses nil t)")))))
    (is (eq :keys (first form)))
    (is (null (find-symbol "A-NAME-NOBODY-HERE-USES" '#:atty))
        "a name off the wire was interned where the program's own names live")
    (is (null (third form)) "nil off the wire did not read as nil")
    (is (eq t (fourth form)) "t off the wire did not read as t")))

(test the-package-a-peer-names-things-in-is-thrown-away-when-it-fills
  (with-wires (sender wire)
    (let ((was (atty/protocol::message-package wire)))
      (dotimes (i (1+ atty/protocol::+max-interned-names+))
        (intern (format nil "MADE-UP-~D" i) was))
      (is-true (atty/protocol::too-many-names-p was))
      (setf (atty/protocol::wire-reads wire) 1023)
      (is (not (eq was (atty/protocol::message-package wire)))
          "a package full of made-up names was kept"))))

(test each-wire-reads-in-a-package-of-its-own
  (with-wires (one two)
    (is (not (eq (atty/protocol::message-package one) (atty/protocol::message-package two)))
        "two wires read what their peers name in one package")
    (let ((had (atty/protocol::message-package one)))
      (mux:wire-close one)
      (is (null (package-name had)) "a closed wire's package was kept"))))

(test a-message-that-arrives-with-the-end-is-still-read
  ;; An exact read followed by EOF. A nonblocking pipe need not accept
  ;; a full 64 KiB in one write. Use one 4 KiB read (four digits, LF,
  ;; two quotes and the payload). The growth test covers larger frames.
  (with-wires (sender reader)
    (let* ((atty/protocol::+read-chunk-size+ 4096)
           (said (make-string (- atty/protocol::+read-chunk-size+ 7) :initial-element #\a)))
      (mux:wire-send sender said)
      (is (= atty/protocol::+read-chunk-size+ (atty/protocol::wire-pending sender)))
      (is-true (mux:wire-flush sender))
      (mux:wire-close sender)
      (is-true (mux:wire-receive reader) "what came with the end was thrown away")
      (is (equal said (mux:wire-read-message reader)))
      (is (null (mux:wire-receive reader)) "the end after it was not said"))))

(test a-length-that-never-ends-is-refused
  (with-wires (sender reader)
    (pty:pty-write-string (mux:wire-fd sender) (make-string 40 :initial-element #\7))
    (mux:wire-receive reader)
    (signals error (mux:wire-read-message reader))))

(test specialized-strings-use-portable-string-syntax
  (with-wires (sender reader)
    (let ((value (coerce "g1" 'simple-base-string)))
      (mux:wire-send sender (list :visit value))
      (is (mux:wire-flush sender))
      (mux:wire-receive reader)
      (is (search "(:VISIT \"g1\")"
                  (sb-ext:octets-to-string (atty/protocol::wire-in reader) :end (atty/protocol::wire-have reader))))
      (is (equal (list :visit value) (mux:wire-read-message reader))))))

(test a-change-to-only-a-combining-mark-crosses-the-wire
  (let* ((pane (term:make-term :width 12 :height 2))
         (shadow (tty:make-screen :width 12 :height 2))
         (there (tty:make-screen :width 12 :height 2))
         (host (host there))
         (screen nil))
    (dolist (text '("é👩‍💻" "ë👩‍💻" "e👩‍💻" "e👩"))
      (say pane (csi "H") text)
      (setf screen (tty:snapshot-screen pane screen))
      (multiple-value-bind (said faces)
          (mux:encode-runs screen (tty:screen-diff shadow screen))
        (is-true said)
        (let ((runs (mux:decode-runs-into-screen there said faces)))
          (say host (with-output-to-string (s) (tty:encode-frame there runs s)))))
      (is (equal text (string-right-trim " " (term:row-text (term:term-grid-row host 0)))))
      (is (null (tty:screen-diff shadow screen))))))

(test a-cell-suffix-cannot-inject-control-bytes
  (let ((row (term:make-row 5)))
    (signals error (term:restore-tails row (list (cons 0 (esc "[2J"))) 0 5))
    (signals error (term:restore-tails row '((3 . "́")) 0 3))))
