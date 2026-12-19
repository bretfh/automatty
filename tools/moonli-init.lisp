;;;; Convert trusted Moonli source into an ordinary Automatty init file.
;;;; sbcl --no-userinit --script tools/moonli-init.lisp my.moonli [init.lisp]
(require :asdf)

(let ((*standard-output* *error-output*))
  (asdf:load-system :moonli))

(defun moonli-init (input)
  ;; Read all the source before creating a file. Moonli's string-to-string
  ;; helper accepts a partial parse, which could silently drop settings.
  (let ((*package* (find-package :cl-user)))
    (multiple-value-bind (body pos complete)
        (moonli:read-moonli-from-string (uiop:read-file-string input))
      (unless complete (error "Incomplete Moonli input at character ~D" pos))
      (with-output-to-string (out)
        (dolist (form (rest body))
          (write form :stream out :case :downcase :pretty t)
          (terpri out))))))

(let ((args (uiop:command-line-arguments)))
  (unless (<= 1 (length args) 2)
    (error "usage: sbcl --script tools/moonli-init.lisp source.moonli [new-file.lisp]"))
  (let ((code (moonli-init (first args))))
    (if (second args)
        (progn
          (ensure-directories-exist (second args))
          (with-open-file (file (second args) :direction :output :if-exists :error)
            (write-string code file)))
        (write-string code))))
