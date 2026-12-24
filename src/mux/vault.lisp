;;;; A vault is owned by a server, never by the pane which asks for a value.
(in-package #:atty)

(defclass secret-reference ()
  ((name :initarg :name :reader reference-name)
   (path :initarg :path :reader reference-path)
   (owner :initarg :owner :initform nil :reader reference-owner)))

(defclass access-policy ()
  ((command :initarg :command :reader policy-command)
   (rules :initarg :rules :reader policy-rules)))

(defclass access-grant ()
  ((scope :initarg :scope :reader grant-scope)
   (until :initarg :until :initform nil :reader grant-until)))

(defclass access-request ()
  ((ticket :initarg :ticket :reader request-ticket)
   (pane :initarg :pane :reader request-pane-id)
   (pid :initarg :pid :reader request-pid)
   (name :initarg :name :reader request-name)
   (since :initarg :since :reader request-since)))

(defclass secret-vault ()
  ;; Grants, tickets and audit contain metadata only. Reload creates a new policy.
  ((ad-hoc :initarg :ad-hoc :initform nil :reader ad-hoc-p)
   (references :initform (make-hash-table :test 'equal) :reader vault-references)
   (roles :initform (make-hash-table :test 'equal) :reader vault-roles)
   (grants :initform (make-hash-table :test 'equal) :reader vault-grants)
   (pending :initform nil :accessor vault-pending)
   (history :initform nil :accessor vault-history)
   (serial :initform 0 :accessor vault-serial)
   (epoch :initform (format nil "~16,'0X" (random (ash 1 64) (make-random-state t))) :reader vault-epoch)
   (entries :initarg :entries :initform nil :reader vault-entries)
   (lock :initform (sb-thread:make-mutex :name "vault storage") :reader vault-lock)))

(defclass keepass-vault (secret-vault)
  ((database :initarg :database :reader vault-database)
   (key-file :initarg :key-file :initform nil :reader vault-key-file)
   (password :initform nil :accessor vault-password)))

(defclass memory-vault (secret-vault)
  ((values :initform (make-hash-table :test 'equal) :reader vault-values)))

(defgeneric store-secret (vault name value &key update))
(defgeneric retrieve-secret (vault name))
(defgeneric remove-secret (vault name))
(defgeneric list-secrets (vault))

(defun secret-name-p (name)
  (and (stringp name) (<= 1 (length name) 128)
       (not (member (char name 0) '(#\- #\/)))
       (not (char= #\/ (char name (1- (length name)))))
       (not (search "//" name)) (not (search ".." name))
       (every (lambda (c) (or (and (standard-char-p c) (alphanumericp c))
                              (find c "/_-."))) name)))

(defun valid-secret-line (value)
  (unless (and (stringp value) (plusp (length value))
               (not (find-if (lambda (c) (member c '(#\Null #\Return #\Newline))) value))
               (<= (length (sb-ext:string-to-octets value :external-format :utf-8)) 65536))
    (error "Expected one nonempty UTF-8 line up to 64 KiB."))
  value)

(defmethod initialize-instance :after ((vault secret-vault) &key)
  (loop for (name path) in (vault-entries vault)
        do (setf (gethash name (vault-references vault))
                 (make-instance 'secret-reference :name name :path path))))

(defun vault-entry (vault name)
  (unless (secret-name-p name) (error "Invalid secret name."))
  (let ((ref (gethash name (vault-references vault))))
    (cond (ref (reference-path ref))
          ((vault-entries vault) (error "Unknown secret."))
          (t name))))

(defgeneric vault-locked-p (vault))
(defmethod vault-locked-p ((vault secret-vault)) nil)
(defmethod vault-locked-p ((vault keepass-vault))
  (not (or (vault-key-file vault) (vault-password vault))))

(defun forget-password (vault)
  (when (and (typep vault 'keepass-vault) (vault-password vault))
    (fill (shiftf (vault-password vault) nil) #\Null)))

(defun unlock-keepass (vault password)
  "Validate on an anonymous pipe before changing the live vault."
  (when (vault-key-file vault) (error "This database uses a key file."))
  (let ((process (sb-ext:run-program "keepassxc-cli"
                                     (list "db-info" "-q" (vault-database vault))
                                     :search t :wait nil :input :stream :output nil :error nil
                                     :external-format :utf-8)))
    (unwind-protect
         (progn
           (with-open-stream (in (sb-ext:process-input process))
             (write-line (valid-secret-line password) in))
           (unless (zerop (vault-status process)) (error "Could not unlock database."))
           (forget-password vault)
           (setf (vault-password vault) (copy-seq password)))
      (sb-ext:process-close process))))

(defmethod list-secrets ((vault memory-vault))
  (loop for name being the hash-keys of (vault-values vault) collect name))

(defmethod retrieve-secret ((vault memory-vault) name)
  (or (gethash name (vault-values vault)) (error "No such secret.")))

(defmethod store-secret ((vault memory-vault) name value &key update)
  (unless (eq (not (null update)) (nth-value 1 (gethash name (vault-values vault))))
    (error "Use add for a new entry and update for an existing one."))
  (setf (gethash name (vault-values vault)) (valid-secret-line value))
  t)

(defmethod remove-secret ((vault memory-vault) name)
  (or (remhash name (vault-values vault)) (error "No such secret.")))

(defun vault-status (process)
  (sb-ext:process-wait process)
  (case (sb-ext:process-status process)
    (:exited (sb-ext:process-exit-code process))
    (:signaled (+ 128 (sb-ext:process-exit-code process)))
    (t 1)))

(defun read-vault-output (process)
  "Never release a partial value if the producer fails or writes several lines."
  (let ((buf (make-array 65538 :element-type '(unsigned-byte 8))))
    (unwind-protect
         (let ((n (read-sequence buf (sb-ext:process-output process))))
           (when (= n (length buf)) (error "Secret exceeds 64 KiB."))
           (unless (zerop (vault-status process)) (error "Secret lookup or producer failed."))
           (when (and (plusp n) (= 10 (aref buf (1- n)))) (decf n))
           (valid-secret-line (sb-ext:octets-to-string buf :end n :external-format :utf-8)))
      (fill buf 0))))

(defun absolute-entry (name)
  ;; KeePassXC falls back to a recursive title search for bare names. That
  ;; includes the recycle bin and entries in groups outside the policy.
  (if (char= #\/ (char name 0)) name (concatenate 'string "/" name)))

(defun keepass-call (vault action name &optional value)
  "Pass values on anonymous pipes. Do not spool a string to a temporary file."
  (let* ((key (vault-key-file vault))
         (password (vault-password vault))
         (readp (equal action "show"))
         (args (append (list action) (cond (key (list "-q" "--no-password" "-k" key))
                                            (password '("-q")))
                       (cond (readp '("-s" "-a" "Password")) (value '("-p")))
                       (list (vault-database vault) (absolute-entry (vault-entry vault name)))))
         (p (sb-ext:run-program "keepassxc-cli" args :search t :wait nil
                                :input (cond ((or password value) :stream) (key nil) (t t))
                                :output (when readp :stream) :error (not (or password key))
                                :external-format :utf-8)))
    (unwind-protect
         (progn
           (when (or password value)
             (with-open-stream (input (sb-ext:process-input p))
               (when password (write-line password input))
               (when value (write-line (valid-secret-line value) input))))
           (cond (readp (read-vault-output p))
                 ((zerop (vault-status p)) t)
                 (t (error "KeePassXC could not complete ~A." action))))
      (sb-ext:process-close p))))

(defmethod list-secrets ((vault keepass-vault))
  ;; The catalogue is intentional. Never enumerate unrelated database entries.
  (loop for ref being the hash-values of (vault-references vault)
        collect (reference-name ref)))

(defmethod retrieve-secret ((vault keepass-vault) name)
  (keepass-call vault "show" name))
(defmethod store-secret ((vault keepass-vault) name value &key update)
  (keepass-call vault (if update "edit" "add") name value))
(defmethod remove-secret ((vault keepass-vault) name)
  (keepass-call vault "rm" name))
