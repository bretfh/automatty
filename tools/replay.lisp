;;;; Render a raw PTY capture without a running server.
(in-package #:cl-user)

(defun replay-file (file &optional (columns 80) (rows 24))
  (let ((term (term:make-term :width columns :height rows))
        (decoder (term:make-decoder))
        (buffer (make-array 4096 :element-type '(unsigned-byte 8))))
    (with-open-file (in file :element-type '(unsigned-byte 8))
      (loop for n = (read-sequence buffer in)
            until (zerop n)
            do (term:term-process-output
                term (term:decode-utf-8 decoder (map 'string #'code-char (subseq buffer 0 n))))))
    (dotimes (i rows)
      (write-line (string-right-trim " " (term:term-dump-row-string term i))))))

(defun replay-main ()
  (destructuring-bind (file &optional (width "80") (height "24"))
      (miser-sys:program-arguments)
    (replay-file file (parse-integer width) (parse-integer height))))

(miser-exe:save-executable (miser-sys:getenv "REPLAY") :toplevel 'replay-main :level 1)
