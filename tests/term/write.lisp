(in-package #:libatty/test)

(def-suite write :in emulator)
(in-suite write)

(test what-was-written-is-where-the-cursor-was
  (let ((term (term:make-term :width 20 :height 3)))
    (say term "hello")
    (is (equal "hello" (row term 0)))
    (is (equal '(5 0) (cursor term)))))

(test a-line-that-runs-out-of-width-carries-on-below
  (let ((term (term:make-term :width 5 :height 3)))
    (say term "abcdefgh")
    (is (equal "abcde" (row term 0)))
    (is (equal "fgh" (row term 1)))
    (is (equal '(3 1) (cursor term)))))

(test with-no-auto-margin-the-last-column-is-written-over
  (let ((term (term:make-term :width 5 :height 3)))
    (say term (csi "?7l") "abcdefgh")
    (is (equal "abcdh" (row term 0)))
    (is (equal "" (row term 1)))))

(test a-wide-character-takes-two-columns
  (let ((term (term:make-term :width 10 :height 2)))
    (say term "a漢b")
    (is (eql #\a (at term 0 0)))
    (is (eql #\漢 (at term 1 0)))
    (is (eql #\Space (at term 2 0)))
    (is (eql #\b (at term 3 0)))
    (is (equal '(4 0) (cursor term)))))

(test a-wide-character-will-not-be-split-across-the-margin
  (let ((term (term:make-term :width 4 :height 3)))
    (say term "abc漢")
    (is (eql #\Space (at term 3 0)))
    (is (eql #\漢 (at term 0 1)))
    (is (equal '(2 1) (cursor term)))))

(test a-combining-mark-takes-no-column
  (let ((term (term:make-term :width 10 :height 2)))
    (say term (format nil "e~Ax" (code-char #x301)))
    (is (eql #\e (at term 0 0)))
    (is (eql #\x (at term 1 0)))))

(test insert-mode-pushes-what-is-there-rightwards
  (let ((term (term:make-term :width 10 :height 2)))
    (say term "abcd" (csi "H") (csi "4h") "XY")
    (is (equal "XYabcd" (row term 0)))))

(test the-line-drawing-charset-is-a-charset-not-a-font
  (let ((term (term:make-term :width 10 :height 2)))
    (say term (esc "(0") "qx" (esc "(B") "q")
    (is (eql #\─ (at term 0 0)))
    (is (eql #\│ (at term 1 0)))
    (is (eql #\q (at term 2 0)))))

(test shift-out-draws-from-g1
  (let ((term (term:make-term :width 10 :height 2)))
    (say term (esc ")0") (format nil "~C" (code-char 14)) "q"
         (format nil "~C" (code-char 15)) "q")
    (is (eql #\─ (at term 0 0)))
    (is (eql #\q (at term 1 0)))))

(test the-uk-charset-only-changes-the-hash
  (let ((term (term:make-term :width 10 :height 2)))
    (say term (esc "(A") "#q" (esc "(B"))
    (is (eql #\£ (at term 0 0)))
    (is (eql #\q (at term 1 0)))))

(test dec-supplemental-is-a-96-character-set-not-a-94-one
  (let ((term (term:make-term :width 10 :height 2)))
    (say term (esc "-A") (format nil "~C" (code-char 14)) (string (code-char #x41))
         (format nil "~C" (code-char 15)))
    (is (eql (code-char (+ #x41 #x80)) (at term 0 0)))))

(test a-charset-selector-does-not-leak-into-the-grid
  (let ((term (term:make-term :width 10 :height 2)))
    (say term (esc "%G") "after")
    (is (equal "after" (row term 0))
        "the byte after ESC %% was written as text: ~S" (row term 0))))

(test a-tab-lands-on-the-next-stop
  (let ((term (term:make-term :width 40 :height 2)))
    (say term (format nil "a~Cb~Cc" #\Tab #\Tab))
    (is (eql #\a (at term 0 0)))
    (is (eql #\b (at term 8 0)))
    (is (eql #\c (at term 16 0)))))

(test a-return-with-no-line-feed-writes-over-what-was-said
  (let ((term (term:make-term :width 10 :height 2)))
    (say term "abcdef" (format nil "~C" #\Return) "XY")
    (is (equal "XYcdef" (row term 0)))))

(test output-split-anywhere-is-the-same-output
  (let ((whole (term:make-term :width 20 :height 3))
        (piecemeal (term:make-term :width 20 :height 3))
        (said (format nil "one~C[31mtwo~C[0m~C[2;3Hthree"
                      #\Escape #\Escape #\Escape)))
    (say whole said)
    (loop :for i :below (length said)
          :do (say piecemeal (string (char said i))))
    (is (equal (rows whole) (rows piecemeal)))
    (is (equal (cursor whole) (cursor piecemeal)))))

(test the-cursor-waits-on-the-last-column-rather-than-past-it
  (let ((term (term:make-term :width 8 :height 2)))
    (say term "abcdefgh")
    (is (equal '(7 0) (cursor term)) "the cursor went past the last column")
    (is (term::term-wrap-pending term))
    (is (equal "abcdefgh" (row term 0)))
    (say term "i")
    (is (equal '(1 1) (cursor term)) "the next character did not wrap")
    (is (equal "i" (row term 1)))
    (is (null (term::term-wrap-pending term)))))

(test a-backspace-at-the-right-margin-moves-one-column
  (let ((term (term:make-term :width 8 :height 2)))
    (say term "abcdefgh")
    (term:term-cursor-left term 1)
    (is (equal '(6 0) (cursor term))
        "backspacing from the last column landed on the column it was already on")
    (say term "X")
    (is (equal "abcdefXh" (row term 0)))))

(test erasing-from-the-right-margin-erases-the-last-column
  (let ((term (term:make-term :width 8 :height 2)))
    (say term "abcdefgh" (csi "K"))
    (is (equal "abcdefg" (row term 0))
        "the last column survived an erase that should have taken it")))

(test a-wide-character-that-does-not-fit-waits-rather-than-splitting
  (let ((term (term:make-term :width 4 :height 2)))
    (say term "abc" (format nil "~C" (code-char #x6F22)))
    (is (equal "abc" (row term 0)))
    (is (eql (code-char #x6F22) (at term 0 1)))
    (is (equal '(2 1) (cursor term)))))

(test nothing-wraps-when-the-margin-is-off
  (let ((term (term:make-term :width 4 :height 2)))
    (say term (csi "?7l") "abcd")
    (is (equal '(3 0) (cursor term)))
    (say term "XY")
    (is (equal "abcY" (row term 0)) "it wrapped with the margin off")
    (is (equal "" (row term 1)))))

(test insert-mode-still-wraps-at-the-margin
  (let ((term (term:make-term :width 10 :height 3)))
    (say term (csi "4h") "abcdefghijklmno")
    (is (equal "abcdefghij" (row term 0))
        "the first row is not full: ~S" (row term 0))
    (is (equal "klmno" (row term 1))
        "insert mode never left the first row: ~S" (row term 1))
    (is (equal '(5 1) (cursor term)))))

(test insert-mode-inserts-into-the-row-the-wrap-moved-to
  (let ((term (term:make-term :width 5 :height 3)))
    (say term (csi "2;1H") "zz" (csi "1;1H"))
    (say term (csi "4h") "abcde" "X")
    (is (equal "abcde" (row term 0)) "~S" (row term 0))
    (is (equal "Xzz" (row term 1))
        "the character was inserted into the row it wrapped off: ~S"
        (row term 1))))

(test glyphs-survive-separate-writes-and-a-pending-wrap
  (let* ((term (term:make-term :width 6 :height 2))
         (text "é👩🏽‍💻🏳️‍🌈á"))
    (loop for ch across text do (say term (string ch)))
    (is (equal text (term:row-text (term:term-grid-row term 0))))
    (is (equal '(5 0) (cursor term)))
    (say term "!")
    (is (equal '(1 1) (cursor term)))
    (term:term-resize term 9 2)
    (is (equal (concatenate 'string text "!") (string-right-trim " " (term:row-text (term:term-grid-row term 0)))))
    (term:term-resize term 6 2)
    (say term (format nil "~C~C" #\Return #\Newline))
    (is (equal text (string-right-trim " " (term:row-text (term:term-scrollback-row term 0)))))))

(test overwrite-move-and-erase-clear-the-right-marks
  (let* ((term (term:make-term :width 5 :height 2))
         (row (term:term-grid-row term 0)))
    (say term "aéö")
    (term:move-span row 1 2 2)
    (is (equal "aééö " (term:row-text row)))
    (term:blank-span row 1 3)
    (is (equal "a  ö " (term:row-text row)))
    (say term "o")
    (is (equal "a  o " (term:row-text row)))
    (say term (make-string 1000 :initial-element (code-char #x301)))
    (is (= 32 (length (term:row-tail row 3))))
    (term:clear-row row)
    (is (null (term:row-tails row)))))
