;;;; The bare VM has no ASDF or FiveAM. Run the same test bodies on load
;;;; and stop at the first failed assertion, naming its test and form.
(in-package #:libatty/test)

(defvar *test-count* 0)
(defvar *check-count* 0)
(defvar *test-name* nil)

(defmacro def-suite (&rest args) (declare (ignore args)) nil)
(defmacro in-suite (name) (declare (ignore name)) nil)

(defmacro test (name &body body)
  `(let ((*test-name* ',name))
     (incf *test-count*)
     ,@body))

(defmacro is (form &optional (message "") &rest args)
  `(progn
     (incf *check-count*)
     (unless ,form
       (error "~A failed ~S. ~?" *test-name* ',form ,message (list ,@args)))))

(defmacro is-true (&rest args) `(is ,@args))

(defun run-them ()
  (assert (plusp *check-count*))
  (format t "~&Passed ~D checks in ~D libatty tests.~%" *check-count* *test-count*))
