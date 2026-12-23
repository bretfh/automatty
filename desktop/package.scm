;; Wrap the exact tested SBCL image in a Guix package. Store references in
;; an SBCL core can be compressed, so retain the runtime closure explicitly.
(use-modules (guix packages) (guix gexp) (guix build-system trivial)
             (gnu packages) ((guix licenses) #:prefix license:))

(package
  (name "atty-desktop")
  (version (or (getenv "ATTY_VERSION") "local"))
  (source (local-file "../dist/desktop/atty" "atty-desktop-image"))
  (build-system trivial-build-system)
  (inputs (map specification->package
               '("sbcl" "sdl3" "cairo" "pango" "vulkan-loader" "font-dejavu")))
  (arguments
   (list
    #:builder
    #~(begin
        (mkdir #$output)
        (mkdir (string-append #$output "/bin"))
        (let ((exe (string-append #$output "/bin/atty")))
          (copy-file (assoc-ref %build-inputs "source") exe)
          (chmod exe #o755))
        (call-with-output-file (string-append #$output "/runtime")
          (lambda (port)
            (for-each (lambda (input)
                        (unless (string=? (car input) "source")
                          (display (cdr input) port)
                          (newline port)))
                      %build-inputs))))))
  (home-page "https://github.com/bretfh/automatty")
  (synopsis "Automatty with its optional graphical attachment")
  (description "The locally built Automatty desktop executable and its SDL runtime.")
  (license license:gpl3+))
