(in-package #:atty/test)

(def-suite release :in all)
(in-suite release)

(test the-server-says-which-build-it-is-when-knocked
  (with-stepped-server (server path)
    (let ((wire (wire-to path)))
      (say-to wire (list :knock))
      (let ((heard (heard-from server wire :here)))
        (is (equal mux:*version* (fourth heard)) "~S" heard))
      (mux:wire-close wire))))

(test restart-recognizes-a-successor-after-the-socket-gap
  ;; Simulate a client resuming only after the new server is accepting
  ;; connections. The pathname never disappears while this client polls.
  (with-server (path)
    (let ((current (sixth (mux:probe-socket path))))
      (is (stringp current))
      (is-false (mux::server-back-p path current 0))
      (is-true (mux::server-back-p path "previous-generation" 0))
      (is-true (mux::server-back-p path nil 0)))))

(test the-platform-is-said-the-way-uname-says-it
  (let ((said (mux::platform-name)))
    (is (member said '("darwin-arm64" "darwin-x86_64" "linux-x86_64" "linux-aarch64")
                :test #'string=)
        "~S" said)))

(test the-tag-is-read-out-of-what-github-says
  (is (equal "v0.1.0" (mux::parse-tag "{\"url\": \"x\", \"tag_name\": \"v0.1.0\", \"name\": \"v0.1.0\"}")))
  (is (equal "v0.2.0" (mux::parse-tag (format nil "{~%  \"tag_name\":\"v0.2.0\"~%}"))))
  (is (null (mux::parse-tag "{\"message\": \"Not Found\"}"))))

(test the-sum-for-a-file-is-found-in-sha256sums-in-either-spelling
  (let ((sums (format nil "aaaa  atty-v1-linux-x86_64.tar.gz~%bbbb *atty-v1-darwin-arm64.tar.gz~%")))
    (is (equal "aaaa" (mux::listed-sha256 sums "atty-v1-linux-x86_64.tar.gz")))
    (is (equal "bbbb" (mux::listed-sha256 sums "atty-v1-darwin-arm64.tar.gz")))
    (is (null (mux::listed-sha256 sums "atty-v2-darwin-arm64.tar.gz")))))

(test who-owns-the-program-says-who-updates-it
  (is (eq :guix (mux::file-owner "/gnu/store/abc-atty-0.1.0/bin/atty")))
  (is (eq :nix (mux::file-owner "/nix/store/abc-atty-0.1.0/bin/atty")))
  (is (eq :brew (mux::file-owner "/opt/homebrew/Cellar/atty/0.1.0/bin/atty")))
  (is (eq :distro (mux::file-owner "/usr/bin/atty-there-is-no-such")))
  (is (eq :somebody (mux::file-owner "/atty-nobody-can-write-here")))
  (let ((mine (format nil "~Aatty-owned-~D" (uiop:temporary-directory) (sb-posix:getpid))))
    (with-open-file (s mine :direction :output :if-exists :supersede) (write-string "x" s))
    (unwind-protect
         (multiple-value-bind (owner how) (mux::file-owner mine)
           (is (eq :atty owner))
           (is (equal "atty update" how)))
      (delete-file mine))))

(defun fake-release (dir tag text &optional client)
  "A release at DIR, as ATTY_RELEASES_URL=file://DIR serves it: latest says
TAG, and the tarball for this platform holds an atty that is TEXT."
  (let* ((asset (mux::release-asset tag))
         (down (format nil "~Adownload/~A/" dir tag))
         (unpacked (format nil "~Aunpacked/" dir)))
    (ensure-directories-exist down)
    (ensure-directories-exist unpacked)
    (with-open-file (s (format nil "~Alatest" dir) :direction :output :if-exists :supersede)
      (format s "{\"tag_name\": ~S}" tag))
    (with-open-file (s (format nil "~Aatty" unpacked) :direction :output :if-exists :supersede)
      (write-string text s))
    (when client
      (with-open-file (s (merge-pathnames "automatty-desktop" unpacked)
                         :direction :output :if-exists :supersede)
        (write-string client s)))
    (sb-ext:run-program "tar" (append (list "czf" (format nil "~A~A" down asset) "-C" unpacked "atty")
                                     (when client '("automatty-desktop")))
                        :search t :output nil)
    (with-open-file (s (format nil "~ASHA256SUMS" down) :direction :output :if-exists :supersede)
      (format s "~A  ~A~%" (mux::sha256-of (format nil "~A~A" down asset)) asset))
    down))

(test a-release-is-fetched-checked-and-put-in-place-in-one-move
  (let* ((dir (format nil "~Aatty-release-~D/" (uiop:temporary-directory) (sb-posix:getpid)))
         (me (format nil "~Ame" dir))
         (down (fake-release dir "v9.9.9" "the new one")))
    (with-open-file (s me :direction :output :if-exists :supersede) (write-string "the old one" s))
    (sb-posix:setenv "ATTY_RELEASES_URL" (format nil "file://~A" (string-right-trim "/" dir)) 1)
    (unwind-protect
         (progn
           (is (equal "v9.9.9" (mux::latest-release)))
           (mux::install-release "v9.9.9" me)
           (is (equal "the new one" (uiop:read-file-string me)))
           (is (null (directory (format nil "~Ame.update-*" dir))) "the workshop was left behind")
           ;; a tarball that is not what the sums say leaves the old one alone
           (with-open-file (s (format nil "~ASHA256SUMS" down) :direction :output :if-exists :supersede)
             (format s "0000  ~A~%" (mux::release-asset "v9.9.9")))
           (signals error (mux::install-release "v9.9.9" me))
           (is (equal "the new one" (uiop:read-file-string me)))
           (is (null (directory (format nil "~Ame.update-*" dir)))))
      (sb-posix:unsetenv "ATTY_RELEASES_URL")
      (uiop:delete-directory-tree (pathname dir) :validate t))))

(test graphical-updates-keep-the-pair-together
  (let* ((dir (format nil "~Aatty-pair-~D/" (uiop:temporary-directory) (sb-posix:getpid)))
         (me (namestring (merge-pathnames "atty" dir)))
         (desktop (merge-pathnames "automatty-desktop" dir)))
    (fake-release dir "v9.0.0" "first" "first client")
    (sb-posix:setenv "ATTY_RELEASES_URL" (format nil "file://~A" (string-right-trim "/" dir)) 1)
    (unwind-protect
         (progn
           (mux::install-release "v9.0.0" me)
           (is (equal "first client" (uiop:read-file-string desktop)))
           (is-true (mux::executable-p (namestring desktop)))
           (fake-release dir "v9.1.0" "second" "second client")
           ;; A directory cannot be replaced by an executable.
           (signals error (mux::install-programs (merge-pathnames "unpacked/" dir)
                                                (merge-pathnames "download" dir)))
           (is (equal "first client" (uiop:read-file-string desktop)))
           (mux::install-release "v9.1.0" me)
           (is (equal "second" (uiop:read-file-string me)))
           (is (equal "second client" (uiop:read-file-string desktop)))
           (fake-release dir "v9.2.0" "missing client")
           (signals error (mux::install-release "v9.2.0" me))
           (is (equal "second" (uiop:read-file-string me)))
           (is (equal "second client" (uiop:read-file-string desktop))))
      (sb-posix:unsetenv "ATTY_RELEASES_URL")
      (uiop:delete-directory-tree (pathname dir) :validate t))))

(test only-newer-releases-are-offered
  (is (eq :available (mux::release-status "v0.1.9" "v0.1.10")))
  (is (eq :available (mux::release-status "v0.1.7-6-g89e4e48-dirty" "v0.2.0")))
  (is (eq :ahead (mux::release-status "v0.1.7-6-g89e4e48-dirty" "v0.1.7")))
  (is (eq :ahead (mux::release-status "v1.0.0" "v0.99.0")))
  (is (eq :current (mux::release-status "0.1.7" "v0.1.7")))
  (is (eq :unknown (mux::release-status "unknown" "v0.1.7")))
  (dolist (tag '(nil "" "v1" "v1..3" "v1.2." "v1.2.3-rc1" "v1.2.3/extra"))
    (is (eq :invalid (mux::release-status "v0.1.7" tag)))))

(test a-long-lived-server-announces-each-new-release
  (with-stepped-server (server path)
    (let ((mux:*version* "v0.1.7") (mux::+check-for-updates+ t)
          (count (length (mux::server-notes server))))
      (dolist (tag '("v0.1.6" "v0.1.7" "v0.1.8" "v0.1.8" "v0.1.9"))
        (mux::note-release server tag))
      (is (= (+ 2 count) (length (mux::server-notes server))))
      (let ((mux::+check-for-updates+ nil))
        (mux::note-release server "v0.2.0"))
      (is (equal "v0.1.9" (mux::server-release-noted server))))))
