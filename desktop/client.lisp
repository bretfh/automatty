(in-package #:atty/desktop)

(defun send (message)
  (when message (atty::wire-send (desk-wire *desk*) message)))

(defun keys (text)
  ;; Enter and digits in Review must belong to the ticket actually painted.
  ;; A paste must never act as a sequence of answers.
  (when (and (eq (panel :kind) :review) (not (panel :filtering)))
    (unless (= (length text) 1) (return-from keys))
    (let* ((ch (char text 0)) (id (digit-char-p ch)))
      (when (or id (char= ch #\Return))
        (let ((action (or id :send)))
          (return-from keys
            (send (loop for control in (desk-controls *desk*)
                        for event = (getf control :event)
                        when (and (eq :desktop-review (first event)) (eql action (third event)))
                          return event)))))))
  (send (list :keys (sb-ext:octets-to-string
                     (sb-ext:string-to-octets text :external-format :utf-8)
                     :external-format :latin-1))))

(defun draw (app left top width height)
  (declare (ignore left top))
  (let ((*surface* (a:app-surface app)) (*width* width) (*height* height) *panes*)
    (setf (desk-controls *desk*) nil (desk-article-top *desk*) nil)
    (let* ((font (desk-font *desk*))
           (size (list :resize (1+ (floor (- height 125) (+ font 5)))
                       (floor (- width (side) 18) (max 1 (round (* font .602)))))))
      (unless (equal size (desk-size *desk*)) (send (setf (desk-size *desk*) size))))
    (when (and (desk-screen *desk*) (model :panes))
      (toolbar)
      (case (panel :kind)
        (:review (review-card) (dock))
        (:layer
         (when (desk-layer *desk*)
           (draw-cells (desk-layer *desk*) 0 0 (cols) (rows) 9 50 (- width 9) (- height 36))))
        (t (mapc #'draw-pane (model :panes))
           (cond ((panel) (dock)) ((plusp (side)) (sidebar)))))
      (when (desk-trace *desk*)
        (let ((data (copy-list (desk-model *desk*))))
          (when *panes* (setf (getf data :panes) (nreverse *panes*)))
          (atty::to-json
           (append (list :frame (a:app-frame app) :width width :height height :rows (rows)
                         :scroll (desk-scroll *desk*) :article-offset (desk-article-offset *desk*)
                         :controls
                         (loop for it in (desk-controls *desk*) collect (butlast it 2))) data)
           *standard-output*)
          (terpri) (finish-output))))))

(defun receive (msg)
  (setf (desk-dirty *desk*) t)
  (case (first msg)
    (:hello
     (setf (desk-screen *desk*) (tty:make-screen :width (fourth msg) :height (third msg))
           (desk-layer *desk*) nil (desk-cursor *desk*) nil))
    (:layer
     (when (or (fourth msg) (null (desk-layer *desk*)))
       (setf (desk-layer *desk*) (tty:make-screen :width (cols) :height (rows))))
     (atty::decode-runs-into-screen (desk-layer *desk*) (second msg) (third msg)))
    (:frame (atty::decode-runs-into-screen (desk-screen *desk*) (second msg) (third msg)))
    (:cursor (setf (desk-cursor *desk*) (rest msg)))
    (:workspace
     (let ((previous (panel)) (old-tabs (model :windows)))
       (setf (desk-model *desk*) (second msg))
       (unless (equal old-tabs (model :windows))
         (setf (desk-tabs *desk*) (or (position-if (lambda (tab) (getf tab :selected))
                                                  (model :windows)) 0)))
       (unless (equal previous (panel))
         (setf (desk-article-offset *desk*) 0)
         (setf (desk-offset *desk*) (max 0 (- (or (panel :selected) 0)
                                              (or (panel :from) 0) 1))))))
    (:copied (setf (sdl:clipboard) (second msg)))
    (:focus-reporting (setf (desk-reports *desk*) (second msg)))
    (:bracketed-paste (setf (desk-bracketed *desk*) (second msg)))))

(defun invoke (event)
  (case (first event)
    (:sidebar (setf (desk-sidebar *desk*) (cond ((plusp (side)) :closed) ((>= *width* 840) :auto) (t :open))))
    (:tabs (incf (desk-tabs *desk*) (second event)))
    (t (send event))))

(defun paste ()
  (let ((text (sdl:clipboard)))
    (keys (if (desk-bracketed *desk*) (format nil "~C[200~~~A~C[201~~" #\Esc text #\Esc) text))))

(defun key (scan mods code)
  (let* ((ctrl (logtest #xc0 mods)) (shift (logtest 3 mods)) (alt (logtest #x300 mods))
         (modifier (+ 1 (if shift 1 0) (if alt 2 0) (if ctrl 4 0))))
    (cond
      ((and ctrl (member scan '(45 46 39)))
       (setf (desk-font *desk*) (case scan (39 15) (45 (max 10 (1- (desk-font *desk*))))
                                      (46 (min 30 (1+ (desk-font *desk*)))))))
      ((and (or (and ctrl shift) (logtest #xc00 mods)) (member scan '(23 9 25)))
       (case scan (23 (send (action :window))) (9 (send (action :find))) (25 (paste))))
      ((and ctrl (<= 97 code 122)) (keys (string (code-char (- code 96)))))
      ((and ctrl (= code 32)) (keys (string (code-char 0))))
      ((member scan '(40 88)) (keys (string #\Return)))
      ((= scan 41) (keys (string #\Escape)))
      ((= scan 42) (keys (string #\Rubout)))
      ((= scan 43) (keys (if shift (format nil "~C[Z" #\Esc) (string #\Tab))))
      ((member scan '(74 77 79 80 81 82))
       (keys (format nil "~C[~A~A" #\Esc (if (= 1 modifier) "" (format nil "1;~D" modifier))
                     (case scan (74 "H") (77 "F") (79 "C") (80 "D") (81 "B") (82 "A")))))
      ((member scan '(73 75 76 78))
       (keys (format nil "~C[~D~~" #\Esc (case scan (73 2) (75 5) (76 3) (78 6))))))))

(defun mouse (x y button &optional up)
  (let ((layer (eq (panel :kind) :layer)))
    (when (and (desk-screen *desk*) (or layer (null (panel)) (eq :history (panel :kind))))
      (let ((col (if layer (floor (* (- x 9) (cols)) (- *width* 18))
                     (floor (- x (px 0)) (step-x))))
            (line (if layer (floor (* (- y 50) (rows)) (- *height* 86))
                      (1+ (floor (- y 82) (step-y))))))
        (when (or up (and (<= 0 col (1- (cols))) (<= 0 line (1- (rows)))))
          (keys (format nil "~C[<~D;~D;~D~C" #\Esc button (1+ (clamp col (1- (cols))))
                        (1+ (clamp line (1- (rows)))) (if up #\m #\M)))
          t)))))

(defun wheel (x y delta)
  (let ((steps (max 1 (min 16 (truncate (abs delta))))) (up (plusp delta)))
    (cond ((member (panel :kind) '(:find :history)) (send (tool (if up :older :newer) steps)))
          ((and (< x (drawer)) (desk-article-top *desk*) (>= y (desk-article-top *desk*)))
           (setf (desk-article-offset *desk*)
                 (clamp (+ (desk-article-offset *desk*) (* steps (if up -48 48)))
                        (desk-article-limit *desk*))))
          ((and (< x (drawer)) (not (eq (panel :kind) :layer)))
           (let ((amount (* steps (if up -3 3))))
             (if (panel) (incf (desk-offset *desk*) amount) (incf (desk-scroll *desk*) amount))))
          (t (loop repeat steps do (mouse x y (if up 64 65)))))))

(defun input (event)
  (destructuring-bind (type &optional x y v repeat) event
    (declare (ignore repeat))
    (unless (eq type :move) (setf (desk-dirty *desk*) t))
    (case type
      (:move
       (unless (eq (hit x y) (hit (desk-mx *desk*) (desk-my *desk*)))
         (setf (desk-dirty *desk*) t))
       (setf (desk-mx *desk*) x (desk-my *desk*) y)
       (when (desk-drag *desk*) (mouse x y (+ 32 (desk-drag *desk*)))))
      (:down
       (let ((target (hit x y)))
         (cond (target (when (= v 1) (setf (desk-pressed *desk*) (getf target :event))))
               ((and (< x (drawer)) (not (eq (panel :kind) :layer))) nil)
               ((mouse x y (1- v)) (setf (desk-drag *desk*) (1- v))))))
      (:up
       (let ((event (shiftf (desk-pressed *desk*) nil)))
         (when (and (= v 1) event (equal event (getf (hit x y) :event))) (invoke event))
         (when (desk-drag *desk*) (mouse x y (shiftf (desk-drag *desk*) nil) t))))
      (:wheel (wheel x y v))
      (:key (key x y v))
      (:text (setf (desk-composition *desk*) "") (keys x))
      (:composition (setf (desk-composition *desk*) x))
      (:refresh (setf (desk-article-offset *desk*) 0 (desk-pressed *desk*) nil
                      (desk-controls *desk*) nil))
      ((:blur :activate)
       (when (eq type :blur) (setf (desk-pressed *desk*) nil (desk-drag *desk*) nil))
       (when (desk-reports *desk*) (keys (format nil "~C[~A" #\Esc (if (eq type :blur) "O" "I"))))))))

(defun attach (app name)
  (let ((wire (desk-wire *desk*)))
    (send (list :open name (atty::default-shell) (atty::cwd) 32 120 t nil))
    (sdl:ime (a:app-window app) 0 0 1 20)
    (loop while (atty::wire-open wire) do
      (atty::wire-flush wire)
      (unless (atty::wire-receive wire) (return :server-gone))
      (loop for msg = (atty::wire-read-message wire) while msg
            do (when (eq (first msg) :bye)
                 (when (eq (second msg) :restarting) (setf atty::*successor* (third msg)))
                 (return-from attach (second msg)))
               (receive msg))
      (let ((*width* (a:app-width app)) (*height* (a:app-height app)))
        (loop for event = (sdl:next-event (if (desk-dirty *desk*) 0 14)) then (sdl:next-event)
              while event repeat 128
              do (when (eq (first event) :quit) (return-from attach :detached))
                 (input event)))
      (when (desk-dirty *desk*) (setf (desk-dirty *desk*) nil) (a:frame app)))))

(defun run (path name)
  (atty::call-with-wire
   path
   (lambda (wire)
     ;; Negotiate on this connection before sending :open. A terminal-only
     ;; server must never acquire a new shell from a failed GUI launch.
     (unless (member '(:desktop-ready 2)
                     (atty::wire-request wire '((:desktop)) #'identity 2) :test #'equal)
       (error "Server ~A did not confirm desktop support. Use a new server name, e.g. atty -L desktop-v2 desktop work."
              (atty::server-name)))
     (let ((*desk* (make-desk :wire wire :trace (equal (uiop:getenv "ATTY_DESKTOP_TRACE") "1"))))
       (a:with-app (app (a:make-app :title "Automatty" :width 1360 :height 800 :minimum '(540 320)
                          :view (lambda (app)
                                  (declare (ignore app))
                                  (a:control :id "workspace" :role :viewport :w :grow :h :grow
                                             :painter #'draw))))
         (unwind-protect (attach app name)
           (ignore-errors (send '(:detach)) (atty::wire-flush wire))))))))

(setf atty::*desktop-driver* #'run)
