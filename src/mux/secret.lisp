;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-
;;;; Only the local client talks to KeePassXC. The server has no vault protocol.
(in-package #:atty)

(defun vault-path (name)
  (let ((value (sb-ext:posix-getenv name)))
    (unless (and (plusp (length value)) (char= #\/ (char value 0)))
      (error "Set ~A to an absolute path." name))
    value))

(defun vault-status (process)
  (sb-ext:process-wait process)
  (case (sb-ext:process-status process)
    (:exited (sb-ext:process-exit-code process))
    (:signaled (+ 128 (sb-ext:process-exit-code process)))
    (t 1)))

(defun send-vault-line (bytes n command)
  "Give the child a pipe. Passing a string as RUN-PROGRAM input can spool it to disk."
  (let ((child (sb-ext:run-program (first command) (rest command) :search t
                                   :input :stream :output t :error t :wait nil)))
    (unwind-protect
         (progn
           (with-open-stream (in (sb-ext:process-input child))
             (write-sequence bytes in :end n))
           (fill bytes 0)
           (vault-status child))
      (sb-ext:process-close child))))

(defun pipe-vault-line (input command &optional lookup)
  "Check the complete result before starting a consumer or changing an entry."
  (let ((bytes (make-array 65538 :element-type '(unsigned-byte 8))))
    (unwind-protect
         (handler-case
             (let ((n (read-sequence bytes input)))
               (when (= n (length bytes))
                 (error "KeePass entry exceeds 64 KiB."))
               (when (and lookup (not (zerop (vault-status lookup))))
                 (error "KeePass lookup failed. The command did not run."))
               (when (and (plusp n) (= 10 (aref bytes (1- n)))) (decf n))
               (unless (and (plusp n) (<= n 65536)
                            (not (find 10 bytes :end n))
                            (not (find 13 bytes :end n))
                            (not (find 0 bytes :end n)))
                 (error "Expected a nonempty, single-line password."))
               (setf (aref bytes n) 10)
               (send-vault-line bytes (1+ n) command))
           (stream-error () (error "Could not transfer the KeePass entry.")))
      (fill bytes 0))))

(defun vault-run (lookup command)
  (let ((source (sb-ext:run-program "keepassxc-cli" lookup :search t
                                    :input t :output :stream :error t :wait nil)))
    (unwind-protect
         (pipe-vault-line (sb-ext:process-output source) command source)
      (sb-ext:process-close source))))

(defun secret-command (args)
  (let* ((op (first args)) (name (second args)) (run (equal op "run"))
         (key (when (sb-ext:posix-getenv "ATTY_KEEPASS_KEY_FILE")
                (vault-path "ATTY_KEEPASS_KEY_FILE"))))
    (unless (and (plusp (length name))
                 (not (char= #\- (char name 0)))
                 (every #'graphic-char-p name)
                 (if run (and (equal (third args) "--") (fourth args))
                     (and (member op '("add" "edit") :test #'equal) (null (cddr args)))))
      (error "Use atty secret add NAME, edit NAME or run NAME -- PROGRAM [ARG ...]."))
    (let* ((db (vault-path "ATTY_KEEPASS_DB"))
           (options (when key (list "--no-password" "-k" key)))
           (entry (list db name)))
      (unless (or key (tty:terminal-p tty:+stdin+))
        (error "Unlock the database in a terminal, or configure a dedicated key-file database."))
      (cond
        (run (vault-run (append '("show" "-s" "-a" "Password") options entry) (cdddr args)))
        ((tty:terminal-p tty:+stdin+)
         ;; Let KeePassXC manage terminal echo for both of its prompts.
         (let ((process (sb-ext:run-program
                         "keepassxc-cli" (append (list op "-p") options entry)
                         :search t :input t :output t :error t :wait nil)))
           (unwind-protect (vault-status process) (sb-ext:process-close process))))
        (t
         (with-open-stream (input (sb-sys:make-fd-stream (sb-posix:dup tty:+stdin+)
                                                         :input t :element-type '(unsigned-byte 8)))
           (pipe-vault-line input (append (list "keepassxc-cli" op "-p") options entry))))))))
