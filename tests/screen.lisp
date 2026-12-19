(in-package #:atty/test)

(def-suite screen :in all)
(in-suite screen)

(defun put (screen x y char &optional face)
  (let ((row (tty:screen-row screen y)))
    (setf (term:row-char row x) char
          (term:row-face row x) face)
    screen))

(test two-screens-the-same-differ-nowhere
  (let ((was (tty:make-screen :width 8 :height 2))
        (now (tty:make-screen :width 8 :height 2)))
    (is (null (tty:screen-diff was now)))))

(test one-cell-that-moved-is-one-run-of-one
  (let ((was (tty:make-screen :width 8 :height 2))
        (now (tty:make-screen :width 8 :height 2)))
    (put now 3 1 #\x)
    (is (equal '((1 3 4)) (laid-out (tty:screen-diff was now))))))

(test a-row-that-all-moved-is-one-run
  (let ((was (tty:make-screen :width 8 :height 1))
        (now (tty:make-screen :width 8 :height 1)))
    (dotimes (x 8) (put now x 0 #\x))
    (is (equal '((0 0 8)) (laid-out (tty:screen-diff was now))))))

(test two-changes-near-each-other-are-one-run-and-far-apart-are-two
  (let ((was (tty:make-screen :width 40 :height 1))
        (now (tty:make-screen :width 40 :height 1)))
    (put now 0 0 #\a) (put now 3 0 #\b)
    (is (equal '((0 0 4)) (laid-out (tty:screen-diff was now)))))
  (let ((was (tty:make-screen :width 40 :height 1))
        (now (tty:make-screen :width 40 :height 1)))
    (put now 0 0 #\a) (put now 30 0 #\b)
    (is (equal '((0 0 1) (0 30 31)) (laid-out (tty:screen-diff was now))))))

(test the-gap-says-how-far-apart-is-far
  (let ((was (tty:make-screen :width 40 :height 1))
        (now (tty:make-screen :width 40 :height 1)))
    (put now 0 0 #\a) (put now 3 0 #\b)
    (is (equal '((0 0 1) (0 3 4)) (laid-out (tty:screen-diff was now 1))))))

(test a-diff-leaves-nothing-to-say-the-second-time
  (let ((was (tty:make-screen :width 8 :height 2))
        (now (tty:make-screen :width 8 :height 2)))
    (put now 3 1 #\x)
    (is (= 1 (length (tty:screen-diff was now))))
    (is (null (tty:screen-diff was now)))))

(test a-run-takes-in-the-left-half-of-a-wide-character
  (let ((was (tty:make-screen :width 8 :height 1))
        (now (tty:make-screen :width 8 :height 1))
        (term (term:make-term :width 8 :height 1)))
    (say term (format nil "  ~C" (code-char #x6F22)))
    (blit now term)
    (tty:screen-diff was now)
    (put now 3 0 #\x)
    (is (equal '((0 2 4)) (laid-out (tty:screen-diff was now)))
        "the run starts at the character, not at its right half")))

(test a-screen-taken-from-a-term-is-the-term
  (let ((term (term:make-term :width 8 :height 2))
        (screen (tty:make-screen :width 8 :height 2)))
    (say term (csi "31m") "hi" (csi "0m") (esc "[2;1H") "there")
    (blit screen term)
    (dotimes (y 2)
      (dotimes (x 8)
        (let ((row (term:term-grid-row term y)))
          (is (char= (char-at screen x y) (term:row-char row x)))
          (is (term:face-equal (face-on screen x y) (term:row-face row x))))))))

(test a-screen-does-not-share-its-cells-with-the-term-it-came-from
  (let ((term (term:make-term :width 8 :height 1))
        (screen (tty:make-screen :width 8 :height 1)))
    (say term "first")
    (blit screen term)
    (say term (esc "[1;1H") "later")
    (is (equal "first" (shown screen 0))
        "the pane wrote on itself and the screen followed it")))

(test a-pane-smaller-than-the-screen-is-blank-where-it-is-not
  (let ((term (term:make-term :width 3 :height 1))
        (screen (tty:make-screen :width 8 :height 2)))
    (say term "abc")
    (blit screen term :top 1 :left 2)
    (is (equal "" (shown screen 0)))
    (is (equal "  abc" (shown screen 1)))))

(test a-pane-larger-than-the-screen-is-clipped-not-wrapped
  (let ((term (term:make-term :width 20 :height 4))
        (screen (tty:make-screen :width 6 :height 2)))
    (say term "abcdefghij" (esc "[4;1H") "zzz")
    (blit screen term)
    (is (equal "abcdef" (shown screen 0)))
    (is (equal "" (shown screen 1)))))

(test only-unchanged-published-rows-are-shared
  (let* ((term (term:make-term :width 12 :height 3))
         (old (tty:snapshot-screen term nil)))
    (term:term-process-output term "Hi")
    (setf (term:row-face (term:term-grid-row term 1) 3) (term:make-face :bold t))
    (let ((new (tty:snapshot-screen term old)))
      (is (not (eq (tty:screen-row old 0) (tty:screen-row new 0))))
      (is (not (eq (tty:screen-row old 1) (tty:screen-row new 1))))
      (is (eq (tty:screen-row old 2) (tty:screen-row new 2)))
      (is (char= #\Space (term:row-char (tty:screen-row old 0) 0)))
      (is (null (term:row-face (tty:screen-row old 1) 3)))
      (is (= 2 (tty:screen-cursor-x new)))
      (term:term-resize term 20 4)
      (let ((wide (tty:snapshot-screen term new)))
        (is (= 20 (term:row-width (tty:screen-row wide 2))))
        (is (= 4 (tty:screen-height wide)))))))
