;;;; Only run on a disposable macOS CI runner. This replaces the general pasteboard.
(in-package #:atty)

#+(and darwin arm64)
(progn
  (assert (equal "true" (sb-ext:posix-getenv "GITHUB_ACTIONS")))
  (objc:start)
  (let ((pool (objc:id (objc:class-named "NSAutoreleasePool") "new")))
    (unwind-protect
         (gui-message (%make-gui) (list :copied "ATTY-COPY é 中 👩‍💻"))
      (objc:send :void pool "drain"))))
