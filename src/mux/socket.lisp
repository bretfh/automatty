;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

(defvar *fresh-start* nil
  "Whether --fresh was said: the server starts with nothing, what it had on
disk put aside.")

(defun log-path (&optional (name (server-name)))
  (namestring (merge-pathnames (format nil "~A.log" (server-file-name name "a server"))
                               (socket-directory))))

(defun socket-listening-p (path)
  (and (socket-present-p path)
       (handler-case
           (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
             (unwind-protect (progn (sb-bsd-sockets:socket-connect socket path) t)
               (ignore-errors (sb-bsd-sockets:socket-close socket))))
         (error () nil))))

(defun other-servers ()
  "Every other socket here that answers, as (name path legacyp). A legacy one is
a server from before one server held every session: it holds the one session its
name is, and says so by not saying it is the other kind."
  (loop :for path :in (mapcar #'namestring (directory (merge-pathnames "*" (socket-directory))))
        :for name := (file-namestring path)
        ;; by name, not by path: the directory listing answers the path with
        ;; every link resolved (/private/tmp on a mac), which is not how it
        ;; was spelt when it was made
        :for here := (and (not (search ".log" name))
                          (string/= name (file-namestring (server-socket-path)))
                          (probe-socket path 1))
        :when here
          :collect (list name path (not (member :one-server here)))))

(defun server-agent-rows ()
  "Every pane in every session of this server, each row led by the server's
path."
  (let* ((path (server-socket-path))
         (said (request path '((:agents))
                      :done (lambda (form) (eq :agents (first form))))))
    (mapcar (lambda (row) (cons path row))
            (second (find :agents said :key #'first)))))

(defun server-pane-id (address)
  "The numeric part of :ID, independent of session and window names."
  (and (stringp address) (> (length address) 1) (char= #\: (char address 0))
       (every #'digit-char-p (subseq address 1))
       (parse-integer address :start 1)))

(defun caller-pane ()
  "Prefer a server-local id to the inherited position. Never carry one
server's identity into an explicit invocation on another server."
  (let ((socket (sb-ext:posix-getenv "ATTY_SOCKET"))
        (id (sb-ext:posix-getenv "ATTY_PANE_ID"))
        (pane (sb-ext:posix-getenv "ATTY_PANE")))
    (when (or (null socket) (equal socket "") (equal socket (server-socket-path)))
      (cond ((and id (plusp (length id)) (every #'digit-char-p id))
             (concatenate 'string ":" id))
            ((and pane (plusp (length pane))) pane)))))

(defvar *successor* nil
  "Where the server said its next one would be, when it said it was
restarting: what a client becomes to match it.")
