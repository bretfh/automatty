(require :asdf)
(asdf:load-system :atty/desktop)
(when (uiop:getenv "ATTY_GLSLANG")
  (setf lge2/gpu::*compiler* (uiop:getenv "ATTY_GLSLANG")))
#+darwin
(let ((prefix #+arm64 "/opt/homebrew/" #-arm64 "/usr/local/"))
  (dolist (dir '("lib/" "opt/sdl3/lib/" "opt/cairo/lib/" "opt/pango/lib/"))
    (pushnew (merge-pathnames dir prefix) cffi:*foreign-library-directories* :test #'equal)))
#-darwin
(unless (uiop:getenv "ATTY_FOREIGN_DESKTOP")
  (let ((profile (uiop:ensure-directory-pathname (uiop:getenv "GUIX_ENVIRONMENT"))))
    ;; Save each runtime library's own directory, avoiding a dependency on
    ;; the build profile, compiler and ASDF registry.
    (dolist (library '("lib/libSDL3.so.0" "lib/libpangocairo-1.0.so.0" "lib/libcairo.so.2"))
      (pushnew (uiop:pathname-directory-pathname (truename (merge-pathnames library profile)))
               cffi:*foreign-library-directories* :test #'equal))))
(lge2/gpu:cache-overlay-shaders :metal #+darwin t #-darwin nil)
(load "build.lisp")
