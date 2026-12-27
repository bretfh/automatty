;;;; Runtime bindings for the standalone Miser application. These nicknames
;;;; are private to its saved world. No SBCL core or process is involved.
(defpackage #:atty/miser-threads
  (:nicknames #:sb-thread)
  (:use #:miser-thread))
(export (loop for s being the external-symbols of :miser-thread collect s) :sb-thread)

(defpackage #:atty/miser-mop (:nicknames #:sb-mop)
  (:import-from #:miser-mop #:class-precedence-list)
  (:export #:class-precedence-list))
(defpackage #:atty/miser-debug (:use #:cl) (:nicknames #:sb-debug)
  (:export #:print-backtrace))
(in-package #:atty/miser-debug)
(defun print-backtrace (&rest args) (apply #'miser-ext:backtrace args))

(defpackage #:atty/miser-ext (:use #:cl) (:nicknames #:sb-ext)
  (:import-from #:miser-thread #:atomic-incf)
  (:import-from #:miser-ext #:gc #:get-bytes-consed #:with-locked-hash-table)
  (:import-from #:miser-sys #:get-time-of-day #:process-exit-code
                #:process-alive-p #:process-kill #:process-wait #:process-close)
  (:export #:gc #:get-bytes-consed #:atomic-incf #:atomic-push #:atomic-update #:compare-and-swap
           #:with-locked-hash-table #:posix-environ #:posix-getenv
           #:process-alive-p #:process-kill #:process-wait #:process-close
           #:quit #:get-time-of-day #:run-program #:process-exit-code
           #:string-to-octets #:octets-to-string #:*runtime-pathname*
           #:*core-pathname* #:*posix-argv*))
(in-package #:atty/miser-ext)
(defvar *runtime-pathname* nil)
(defvar *core-pathname* nil)
(defvar *posix-argv* nil)
(defun posix-getenv (key) (miser-sys:getenv key))
(defun posix-environ () (miser-sys:environment))
(defun quit (&key (unix-status 0) recklessly-p)
  (miser-sys:exit :code unix-status :abort recklessly-p))
(defun run-program (program args &rest keys)
  (apply #'miser-sys:run-program (cons program args) keys))

(defun string-to-octets (s &key external-format)
  (if (eq external-format :latin-1)
      (map '(simple-array (unsigned-byte 8) (*)) #'char-code s)
      (miser-internal/compiler/tape:utf-8-encode s)))
(defun octets-to-string (v &key (start 0) (end (length v)) external-format)
  (if (eq external-format :latin-1)
      (map 'string #'code-char (subseq v start end))
      (miser-internal/compiler/load:utf-8-decode v start end)))

;; Miser has native CAS on structures and conses. Only the agent event slot
;; is a CLOS slot; all writers of that slot take the same lock here.
(defvar *event-lock* (sb-thread:make-mutex))
(defmacro compare-and-swap (place old new)
  (if (eq (car place) 'slot-value)
      (list 'sb-thread:with-mutex '(*event-lock*)
            (list 'prog1 place (list 'when (list 'eq place old) (list 'setf place new))))
      (list 'miser-thread:compare-and-swap place old new)))

(defmacro atomic-update (place fn)
  (let ((was (gensym)) (next (gensym)))
    (list 'loop 'for was '= place 'for next '= (list 'funcall fn was)
          'when (list 'eq was (list 'compare-and-swap place was next)) 'return next)))
(defmacro atomic-push (thing place)
  (let ((item (gensym)) (was (gensym)))
    (list 'let (list (list item thing))
          (list 'atomic-update place (list 'lambda (list was) (list 'cons item was))))))

;; The standalone build reads the serial ASDF component lists without
;; booting a system registry. Supply only the file helpers used by atty.
(defpackage #:atty/miser-files (:nicknames #:uiop) (:use #:cl)
  (:import-from #:miser-sys #:getenv)
  (:export #:getenv #:ensure-directory-pathname #:pathname-directory-pathname
           #:read-file-string #:split-string #:string-prefix-p #:delete-directory-tree #:run-program))
(in-package #:atty/miser-files)
(defun string-prefix-p (prefix text)
  (and (<= (length prefix) (length text))
       (string= prefix text :end2 (length prefix))))
(defun ensure-directory-pathname (path)
  (let ((s (namestring path)))
    (pathname (if (or (zerop (length s)) (char= #\/ (char s (1- (length s)))))
                  s (concatenate 'string s "/")))))
(defun pathname-directory-pathname (p)
  (make-pathname :name nil :type nil :version nil :defaults p))
(defun read-file-string (file &key (external-format :utf-8))
  (with-open-file (s file :external-format external-format)
    (with-output-to-string (out)
      (loop for c = (read-char s nil) while c do (write-char c out)))))
(defun split-string (text &key separator)
  (loop for start = 0 then (1+ end)
        for end = (position-if (lambda (c) (find c separator)) text :start start)
        collect (subseq text start end) while end))
(defun run-program (command &rest keys)
  (let ((proc (apply #'miser-sys:run-program command keys)))
    (unless (zerop (miser-sys:process-exit-code proc)) (error "Command failed"))
    proc))
