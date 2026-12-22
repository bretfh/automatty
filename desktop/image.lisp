(require :asdf)
(asdf:load-system :atty/desktop)
;; Resolve native libraries only when the GUI runs. A server never opens SDL.
(push (truename (merge-pathnames "lib/" (uiop:ensure-directory-pathname (uiop:getenv "GUIX_ENVIRONMENT"))))
      cffi:*foreign-library-directories*)
(load "build.lisp")
