;;;; Run in the project root with the libffi VM built by make miser-atty.
(in-package #:cl-user)
(dolist (file '("ext/miser-thread" "threads/threads" "ext/miser-ffi" "ext/ffi"))
  (load (format nil "~A/src/~A.lisp" (miser-sys:getenv "MISER_ROOT") file)))
#-miser-ffi-full (error "A libffi-enabled Miser VM is required")
(dolist (file '("packages" "specials" "util" "errors" "charset" "charmap" "chartest"
                "lexer" "parser" "regex-class" "regex-class-util" "convert" "optimize"
                "closures" "repetition-closures" "scanner" "api"))
  (load (format nil "~A/~A.lisp" (miser-sys:getenv "PPCRE") file)))
(load "src/miser/runtime.lisp")
(load "src/miser/ffi.lisp")
(load "src/miser/posix.lisp")

(export (intern "SYMBOL-CALL" :uiop) :uiop)
(defpackage #:asdf (:export #:defsystem #:test-op))
(defun load-serial (base parts)
  (loop for (kind name . options) in parts
        for path = (concatenate 'string base name)
        unless (or (member name '("elsewhere" "gui") :test #'string=)
                   (equal (getf options :if-feature) '(:not :miser)))
        do (ecase kind
             (:module (load-serial (concatenate 'string path "/") (getf options :components)))
             (:file (format t "~&Loading ~A~%" path)
                    (load (concatenate 'string path ".lisp"))))))

(dolist (file '("libatty.asd" "atty.asd" "automatty.asd"))
  (with-open-file (in file)
    (loop for form = (read in nil) while form
          for name = (string (second form))
          for options = (cddr form)
          when (and (getf options :pathname)
                    (not (member name '("ATTY/OBJC" "ATTY/DESKTOP" "LIBATTY/TEST" "ATTY/TEST") :test #'string=)))
          do (load-serial (getf options :pathname) (getf options :components)))))

(defun start-atty ()
  (let ((exe (miser-sys:executable-pathname)))
    (setf sb-ext:*runtime-pathname* exe
          sb-ext:*core-pathname* exe
          sb-ext:*posix-argv* (cons (namestring exe) (miser-sys:program-arguments)))
    (atty:main)))
(setf atty:*version* (miser-sys:getenv "ATTY_VERSION"))
(miser-exe:save-executable (miser-sys:getenv "ATTY_OUT") :toplevel 'start-atty :level 0)
