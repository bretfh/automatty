(in-package #:atty/test)

(def-suite pty :in all)
(in-suite pty)

#+linux
(test linux-process-stat-delimiters-and-short-reads
  (let* ((bytes (sb-ext:string-to-octets (format nil "21 (a)~%β b)) S 123 456 78 9")))
         (end (length bytes)))
    (is (equal '(456 123) (multiple-value-list (pty::stat-groups bytes end))))
    (is (null (pty::stat-groups bytes (- end 5))))
    (is (null (pty::stat-groups bytes 1)))
    (is (eql (sb-posix:getpgrp) (pty::group-of (sb-posix:getpid))))
    (is (member (sb-posix:getpid) (gethash (sb-posix:getpgrp) (pty::scan-groups))))))

(defmacro with-pty ((fd pid command &rest args) &body body)
  `(multiple-value-bind (,fd ,pid) (pty:spawn-pty-process ,command ,@args)
     (unwind-protect (progn ,@body)
       (ignore-errors (pty:pty-close ,fd))
       (ignore-errors (pty:pty-reap ,pid)))))

(defun soak (term fd &key (seconds 5))
  "Read until the program has nothing more to say, or until SECONDS is up. Not
until the first quiet moment: a program that is asleep has not finished."
  (let ((deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second))))
    (loop :while (< (get-internal-real-time) deadline)
          :do (when (pty:pty-wait fd 100)
                (let ((said (pty:pty-read-string fd 8192)))
                  (if said
                      (term:term-process-output term said)
                      (return)))))
    term))

(defun until-said (term fd wanted &key (seconds 5))
  (let ((deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second))))
    (loop :until (search wanted (term:term-dump-to-string term))
          :do (when (> (get-internal-real-time) deadline) (return nil))
             (when (pty:pty-wait fd 100)
               (let ((said (pty:pty-read-string fd 8192)))
                 (if said
                     (term:term-process-output term said)
                     (return (search wanted (term:term-dump-to-string term))))))
          :finally (return t))))

(defun screen (term) (term:term-dump-to-string term))

(test a-program-on-a-pty-says-what-it-printed
  (let ((term (term:make-term :width 40 :height 10)))
    (with-pty (fd pid "printf 'from-the-pty\\n'" :rows 10 :cols 40)
      (is (plusp fd))
      (is (plusp pid))
      (is-true (until-said term fd "from-the-pty")))))

(test what-a-program-coloured-is-a-face-on-the-grid
  (let ((term (term:make-term :width 40 :height 10)))
    (with-pty (fd pid "printf '\\033[31mred\\033[0m\\n'" :rows 10 :cols 40)
      (until-said term fd "red")
      (let ((x (search "red" (term:term-dump-row-string term 0))))
        (is-true x)
        (when x
          (is (eql 1 (term:face-fg (face-at term x 0)))))))))

(test a-program-is-told-how-big-its-terminal-is
  (let ((term (term:make-term :width 77 :height 11)))
    (with-pty (fd pid "stty size" :rows 11 :cols 77)
      (is-true (until-said term fd "11 77")))))

(test a-program-starts-in-the-directory-it-was-given
  (let ((term (term:make-term :width 60 :height 10))
        (dir (namestring (truename (uiop:temporary-directory)))))
    (with-pty (fd pid "pwd -P" :rows 10 :cols 60 :directory dir)
      (is-true (until-said term fd (string-right-trim "/" dir))
               "it started somewhere else: ~S" (screen term)))))

(test a-directory-with-a-quote-in-it-is-still-the-directory
  (is (equal "'it'\\''s'" (pty::sh-quoted "it's"))))

(test what-is-written-to-a-pty-the-program-reads
  (let ((term (term:make-term :width 40 :height 10)))
    (with-pty (fd pid "read line; printf 'heard %s\\n' \"$line\"")
      (pty:pty-write-string fd (format nil "spoken~C" #\Newline))
      (is-true (until-said term fd "heard spoken")))))

(test a-pty-that-is-done-with-is-reaped
  (multiple-value-bind (fd pid) (pty:spawn-pty-process "sleep 30")
    (is (plusp pid))
    (pty:pty-close fd)
    (is (integerp (pty:pty-reap pid)))
    (is (null (pty:pty-reap pid)))))

;;; What separates a terminal from a pipe that answers isatty. Each of these is
;;; also what says whether this system's numbers up in pty.lisp are the right
;;; ones: get POSIX_SPAWN_SETSID wrong and every one of them fails at once.

(test the-child-is-a-session-of-its-own-on-this-terminal
  (let ((term (term:make-term :width 80 :height 10)))
    (with-pty (fd pid "ps -o pid=,pgid=,tpgid= -p $$" :rows 10 :cols 80)
      (soak term fd :seconds 3)
      (let* ((line (string-trim " " (term:term-dump-row-string term 0)))
             (numbers (with-input-from-string (s line)
                        (list (read s nil) (read s nil) (read s nil)))))
        (is (integerp (first numbers)) "ps said: ~S" line)
        (is (every (lambda (n) (eql n (first numbers))) numbers)
            "pid, group and the terminal's foreground group are one, so it leads its own session on this terminal: ~S"
            line)))))

(test the-child-can-open-its-controlling-terminal
  (let ((term (term:make-term :width 40 :height 10)))
    (with-pty (fd pid "echo opened > /dev/tty 2>/dev/null || echo no-dev-tty")
      (soak term fd :seconds 3)
      (is (search "opened" (screen term)))
      (is (not (search "no-dev-tty" (screen term)))))))

(test a-resize-reaches-the-program-as-a-signal
  (let ((term (term:make-term :width 80 :height 24)))
    (with-pty (fd pid "trap 'echo GOT-WINCH; stty size' WINCH; sleep 1; echo done"
                   :rows 24 :cols 80)
      (sleep 0.3)
      (pty:pty-set-size fd 40 100)
      (term:term-resize term 100 40)
      (soak term fd :seconds 4)
      (is (search "GOT-WINCH" (screen term)))
      (is (search "40 100" (screen term))))))

(test an-interrupt-character-becomes-a-signal
  (let ((term (term:make-term :width 80 :height 24)))
    (with-pty (fd pid "trap 'echo GOT-SIGINT' INT; sleep 1; echo done")
      (sleep 0.3)
      (pty:pty-write-string fd (string (code-char 3)))
      (soak term fd :seconds 4)
      (is (search "GOT-SIGINT" (screen term))))))

(test a-write-is-finished-however-many-goes-it-takes
  ;; -echo, or the line discipline says it back as well and every z is two
  (let ((term (term:make-term :width 80 :height 24))
        (said (make-string 1000 :initial-element #\z)))
    (with-pty (fd pid "stty -echo; cat")
      (sleep 0.3)
      (is (= 1000 (pty:pty-write-string fd said)))
      (pty:pty-write-string fd (format nil "~C" #\Newline))
      (soak term fd :seconds 3)
      (is (= 1000 (count #\z (screen term)))))))

(test what-is-typed-is-counted-in-bytes-not-characters
  (with-pty (fd pid "cat > /dev/null")
    (is (= 1 (pty:pty-write-string fd (string (code-char #xE9))))
        "a character is a byte unless the caller says otherwise")
    (is (= 2 (pty:pty-write-string fd (string (code-char #xE9)) :utf-8)))
    (is (= 3 (pty:pty-write-string fd (string (code-char #x3042)) :utf-8)))))

(test what-was-read-from-one-terminal-written-to-another-is-the-same-bytes
  (let ((term (term:make-term :width 40 :height 4)))
    (with-pty (fd pid "printf '\\342\\224\\234\\342\\224\\200\\342\\224\\200 tree\\n'")
      (is-true (until-said term fd "tree"))
      (is (equal "├── tree" (term:decode-utf-8 (term:make-decoder) (row term 0))))
      (with-pty (again other "cat")
        (let ((said (term:term-dump-row-string term 0)))
          (pty:pty-write-string again (string-right-trim " " said))
          (pty:pty-write-string again (string #\Return))
          (let ((back (term:make-term :width 40 :height 4)))
            (until-said back again "tree")
            (is (equal (string-right-trim " " said)
                       (row back 0))
                "the bytes came back different: ~S then ~S"
                (string-right-trim " " said) (row back 0))))))))

(test reading-a-terminal-that-is-gone-is-a-fault-not-an-end
  (multiple-value-bind (fd pid) (pty:spawn-pty-process "sleep 5")
    (pty:pty-close fd)
    (signals error (pty:pty-read-string fd 64))
    (pty:pty-reap pid)))

(test a-terminal-of-a-size-nobody-can-have-says-so
  (with-pty (fd pid "sleep 1")
    (signals error (pty:pty-set-size -1 24 80))))

(test a-program-that-ignores-being-asked-is-not-waited-on-forever
  (multiple-value-bind (fd pid)
      (pty:spawn-pty-process "trap '' TERM HUP; sleep 60")
    (unwind-protect
         (let ((then (get-internal-real-time)))
           (pty:pty-close fd)
           (pty:pty-reap pid 1/4)
           (let ((took (/ (- (get-internal-real-time) then)
                          internal-time-units-per-second)))
             (is (< took 5) "reaping took ~,1F seconds" took)))
      (ignore-errors (pty:pty-kill pid 9)))
    (is (null (pty:pty-reap pid 1/4)) "it is still there")))

(test reaping-a-program-that-has-already-gone-is-not-a-fault
  (multiple-value-bind (fd pid) (pty:spawn-pty-process "true")
    (pty:pty-close fd)
    (pty:pty-reap pid)
    (is (null (pty:pty-reap pid 1/4)))))

(defun running-lines (fd wanted)
  (let ((lines nil))
    (loop :repeat 60
          :do (setf lines (pty:group-command-lines (pty:pty-foreground fd)))
          :until (member wanted lines :test #'string=)
          :do (sleep 0.05))
    lines))

(test the-foreground-group-says-what-a-shell-became
  (with-pty (fd pid "cd / && exec sleep 5")
    (let ((lines (running-lines fd "sleep 5")))
      (is (member "sleep 5" lines :test #'string=) "~S" lines))))

(test the-foreground-group-says-what-a-shell-is-running
  (with-pty (fd pid "cd / && sleep 5; true")
    (let ((lines (running-lines fd "sleep 5")))
      (is (member "sleep 5" lines :test #'string=) "~S" lines))))

(test a-program-holds-no-other-panes-terminal
  (with-pty (first-fd first-pid "sleep 5")
    (let ((term (term:make-term :width 80 :height 5)))
      (with-pty (fd pid (format nil "if (true >&~D) 2>/dev/null; then echo held-it; else echo not-held; fi" first-fd))
        (is-true (until-said term fd "-held"))
        (is (search "not-held" (screen term))
            "the second program holds the first one's terminal, fd ~D: ~S" first-fd (screen term))))))

(test a-program-whose-terminal-is-closed-goes-though-other-programs-are-running
  (multiple-value-bind (fd pid) (pty:spawn-pty-process "sleep 100")
    (with-pty (other-fd other-pid "sleep 100")
      (sleep 0.2)
      (pty:pty-close fd)
      (is-true (loop repeat 200
                     thereis (not (zerop (sb-posix:waitpid pid sb-posix:wnohang)))
                     do (sleep 0.01))
               "the program went on after its terminal was closed")
      (ignore-errors (pty:pty-reap pid 1)))))

(test wrapper-target-is-an-operand-not-an-arbitrary-argument
  (let ((loader "/gnu/store/glibc/lib/ld-linux-x86-64.so.2"))
    (is (equal "/pkg/claude"
               (pty::process-target (list loader "--library-path" "/libs"
                                         "--argv0" "alias" "/pkg/claude" "codex") loader)))
    (is-false (pty::process-target (list loader "--unknown" "/pkg/claude") loader))
    (is-false (pty::process-target '("bash" "-c" "codex") "/bin/bash"))
    (is-false (pty::process-target '("cat" "/bin/codex") "/bin/cat"))
    (is (equal "/bin/codex" (pty::process-target '("node" "/bin/codex") "/bin/node")))))

(test only-a-node-child-relaunching-the-same-command-is-folded
  (let* ((parent '(:pid 10 :words ("node" "/lib/qwen-code/cli.js") :path "/lib/qwen-code/cli.js"))
         (child (list* :pid 11 :parent 10 (cddr parent))))
    (is-true (pty::node-relaunch-p child parent))
    (is-false (pty::node-relaunch-p (list* :parent 9 child) parent))
    (is-false (pty::node-relaunch-p (list* :words '("node" "/lib/qwen-code/cli.js" "-m" "x") child)
                                    parent))))
