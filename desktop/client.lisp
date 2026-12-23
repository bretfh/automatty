(in-package #:atty/desktop)

(defun send (message)
  (when message
    ;; Backends that sample SDL user events on a timer can add a full
    ;; 10 ms wait. Limit that wait only while expecting an input echo.
    (when (eq (car message) :desktop-input)
      (setf (desk-input-deadline *desk*) (+ (get-internal-real-time)
                                             (ceiling internal-time-units-per-second 40))))
    (atty::wire-send (desk-wire *desk*) message)
    (atty::wire-flush (desk-wire *desk*))))

(defun keys (text)
  ;; Enter and digits in Review must belong to the ticket actually painted.
  ;; A paste must never act as a sequence of answers.
  (when (and (eq (panel :kind) :review) (not (panel :filtering)))
    (unless (= (length text) 1) (return-from keys))
    (let* ((ch (char text 0)) (id (digit-char-p ch)))
      (when (or id (char= ch #\Return))
        (let ((action (or id :send)))
          (return-from keys
            (send (loop for control in (a:app-controls *app*)
                        for event = (w:widget-arg (a:entry-node control))
                        when (and (eq :desktop-review (first event)) (eql action (third event)))
                          return event)))))))
  (send (list :desktop-input text)))

(defun mark-cursor ()
  (let ((row (first (desk-cursor *desk*))) (dirty (desk-dirty-rows *desk*)))
    (when (and row dirty (<= 0 row) (< row (length dirty))) (setf (sbit dirty row) 1))))

(defun receive (msg)
  (a:invalidate *app*)
  (case (first msg)
    (:hello
     (setf (desk-screen *desk*) (tty:make-screen :width (fourth msg) :height (third msg))
           (desk-dirty-rows *desk*) (make-array (third msg) :element-type 'bit :initial-element 1)
           (desk-cursor *desk*) nil))
    (:frame
     (atty::decode-runs-into-screen (desk-screen *desk*) (second msg) (third msg))
     (dolist (run (second msg)) (setf (sbit (desk-dirty-rows *desk*) (first run)) 1)))
    (:cursor (mark-cursor) (setf (desk-cursor *desk*) (rest msg)) (mark-cursor))
    (:workspace
     (let ((previous (panel)) (old-tabs (model :windows)) (session (model :session)))
       (setf (desk-model *desk*) (second msg))
       (unless (equal session (model :session))
         (let ((index (position (model :session) (model :sessions)
                                :test #'equal :key (lambda (s) (getf s :name)))))
           (setf (desk-scroll *desk*) (or index 0)
                 (desk-hide-panes *desk*) nil)))
       (unless (and (equal session (model :session)) (equal old-tabs (model :windows)))
         (setf (desk-reveal-tab *desk*) t))
       (unless (equal previous (panel))
         (unless (and (eq (getf previous :kind) (panel :kind))
                      (equal (getf previous :query) (panel :query)))
           (setf (desk-offset *desk*) 0))
         (setf (desk-article-offset *desk*) 0 (desk-reveal *desk*) t))))
    (:desktop-peek
     (when (eql (second msg) (desk-preview-id *desk*))
       (setf (desk-preview *desk*) (third msg))))
    (:copied (setf (sdl:clipboard) (second msg)))
    (:focus-reporting (setf (desk-reports *desk*) (second msg)))
    (:bracketed-paste (setf (desk-bracketed *desk*) (second msg)))))

(defun invoke (event)
  (case (first event)
    (:sidebar (setf (desk-sidebar *desk*) (cond ((plusp (side)) :closed)
                                   ((>= *width* (+ 222 (* 88 (round (* (desk-font *desk*) .602))))) :auto)
                                   (t :open))))
    (:menu (workspace-menu *app*))
    (:previews (setf (desk-previews *desk*) (not (desk-previews *desk*))))
    (:window-command
     (send (list :desktop-window (second event)))
     (send (list :run (third event) nil)))
    (:pane-command
     (send (list :desktop-focus (second event)))
     (send (list :run (third event) nil)))
    (:tabs (incf (desk-tabs *desk*) (second event)))
    (:split
     (send (list :desktop-focus (second event)))
     (send (if (eq (third event) :below) '(:run "split below" nil) (action :split))))
    (:toggle-panes (setf (desk-hide-panes *desk*) (not (desk-hide-panes *desk*))))
    (:fold (let ((key (second event)))
             (if (member key (desk-folded *desk*))
                 (setf (desk-folded *desk*) (remove key (desk-folded *desk*)))
                 (push key (desk-folded *desk*)))))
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
      ((and (or (and ctrl shift) (logtest #xc00 mods)) (member scan '(23 9 25 19)))
       (case scan (23 (send (action :window))) (9 (send (action :find))) (25 (paste)) (19 (send (action :commands)))))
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
  (when (and (desk-screen *desk*) (or (null (panel)) (eq :history (panel :kind))))
    (let ((col (floor (- x (px 0)) (step-x)))
          (line (1+ (floor (- y +content+) (step-y)))))
      (when (or up (and (<= 0 col (1- (cols))) (<= 0 line (1- (rows)))))
        (keys (format nil "~C[<~D;~D;~D~C" #\Esc (if (desk-shift *desk*) (logior 4 button) button) (1+ (clamp col (1- (cols))))
                      (1+ (clamp line (1- (rows)))) (if up #\m #\M)))
        t))))

(defun wheel (x y delta)
  (let* ((region (cond ((inside (desk-article-bounds *desk*) x y) :article)
                       ((panel) (panel :kind))
                       ((< x (side)) (if (< y (desk-agent-bottom *desk*)) :agents :sessions))
                       (t (a:id (a:inspect-at *app* x y)))))
         (ticks (a:wheel-steps *app* region delta))
         (steps (min 16 (abs ticks))) (up (plusp ticks)))
    (when (zerop steps) (return-from wheel))
    (cond ((and (not (panel)) (>= x (side)) (<= +top+ y) (< y (+ +top+ +tabs+)))
           (incf (desk-tabs *desk*) (if up (- steps) steps)))
          ((member (panel :kind) '(:find :history)) (send (tool (if up :older :newer) steps)))
          ((inside (desk-article-bounds *desk*) x y)
           (setf (desk-article-offset *desk*)
                 (clamp (+ (desk-article-offset *desk*) (* steps (if up -48 48)
                                                         (if (or (eq (panel :kind) :review)
                                                                 (panel :composing)) -1 1)))
                        (desk-article-limit *desk*))))
          ((panel)
           (incf (desk-offset *desk*) (* steps (if up -3 3))))
          ((and (< x (side)) (not (panel)))
           (let ((key (if (< y (desk-agent-bottom *desk*)) :agents :sessions)))
             (when (and (<= (+ +top+ 52) y (- *height* +foot+))
                        (not (member key (desk-folded *desk*))))
               (incf (sidebar-offset key) (* steps (if up -1 1) (if (eq key :agents) 1 3))))))
          (t (loop repeat steps do (mouse x y (if up 64 65)))))))

(defun drag-sidebar (y)
  (destructuring-bind (key anchor travel maximum) (desk-scroll-drag *desk*)
    (let ((index (clamp (round (* (- y anchor) maximum) travel) maximum)))
      (unless (= index (sidebar-offset key))
        (setf (sidebar-offset key) index)))))

(defun grab-sidebar (event y)
  (destructuring-bind (key start travel maximum thumb) (rest event)
    (let* ((dy (- y start (round (* (sidebar-offset key) travel) maximum)))
           (anchor (+ start (if (<= 0 dy thumb) dy (floor thumb 2)))))
      (setf (desk-scroll-drag *desk*) (list key anchor travel maximum))
      (drag-sidebar y))))

(defmacro with-workspace (app &body body)
  `(let* ((*app* ,app) (*desk* (attachment (a:app-scene *app*)))
          (*width* (a:app-width *app*)) (*height* (a:app-height *app*))
          (*surface* (a:app-surface *app*))
          (+accent+ (a:ink *app* :accent)) (+selected+ (a:ink *app* :accent-bg)))
     ,@body))

(defun discard-raster (desk)
  (when (desk-raster desk) (p:dispose (shiftf (desk-raster desk) nil)))
  (setf (desk-raster-key desk) nil))

(defun listen-for-output (desk)
  "One outstanding SDL notification at most. Only the UI thread touches wire buffers."
  (let ((fd (atty::wire-fd (desk-wire desk)))
        (ack (sb-thread:make-semaphore)))
    (multiple-value-bind (stop signal) (sb-posix:pipe)
      (setf (desk-stop-fd desk) signal (desk-acknowledged desk) ack
            (desk-listener desk)
            (sb-thread:make-thread
             (lambda ()
               (let ((poll (tty:make-waiting 2)))
                 (unwind-protect
                      (progn
                        (tty:waiting-add poll stop)
                        (tty:waiting-add poll fd)
                        (loop when (plusp (or (tty:wait-on poll -1) 0))
                              do (when (plusp (tty:waiting-back poll 0)) (return))
                                 (if (sdl:wake)
                                     (sb-thread:wait-on-semaphore ack)
                                     (sleep .005))))
                   (tty:free-waiting poll)
                   (sb-posix:close stop))))
             :name "Automatty socket notifications")))))

(defmethod core:enter ((scene workspace) (app a:application))
  ;; LGE has successfully opened the window and GPU before it mounts us.
  (let ((desk (attachment scene)))
    (when (desk-wire desk)
      (listen-for-output desk)
      (atty::wire-send (desk-wire desk)
                       (list :open (desk-session desk) (atty::default-shell) (atty::cwd) 32 120 t nil)))))

(defmethod core:leave :before ((scene workspace) (app a:application))
  (let ((desk (attachment scene)))
    (when (desk-listener desk)
      (sb-posix:close (shiftf (desk-stop-fd desk) nil))
      (sb-thread:signal-semaphore (desk-acknowledged desk))
      (sb-thread:join-thread (shiftf (desk-listener desk) nil)))
    (discard-raster desk)))

(defun prepare-raster ()
  "One backing surface per attachment, independent of tab and scrollback count."
  ;; The cursor lives in the cached terminal surface. Invalidate it even
  ;; when the shell produces no bytes while the window loses or gains focus.
  (let ((active (and (desk-window-focused *desk*) (not (panel)) (not (a:app-overlay *app*)))))
    (unless (eq active (desk-cursor-active *desk*))
      (mark-cursor)
      (setf (desk-cursor-active *desk*) active)))
  (let* ((scale (p:scale *surface*))
         (key (list *width* *height* scale (side) (desk-font *desk*) (cols) (rows)
                    (model :palette)
                    (loop for pane in (model :panes)
                          collect (loop for k in '(:id :x :y :w :h) collect (getf pane k))))))
    (unless (equal key (desk-raster-key *desk*))
      (discard-raster *desk*)
      (setf (desk-raster *desk*) (p:make (ceiling (* *width* scale)) (ceiling (* *height* scale)) scale)
            (desk-raster-key *desk*) key)
      (fill (desk-dirty-rows *desk*) 1))))

(defmethod l:paint ((node terminal-view) (app a:application) placed bounds)
  (declare (ignore bounds))
  (let ((pane (terminal-view-pane node)) (scale (p:scale *surface*)))
    (destructuring-bind (left top width height) (l:rectangle placed)
      (let ((*surface* (desk-raster *desk*)))
        (draw-cells (desk-screen *desk*) (getf pane :x) (getf pane :y)
                    (getf pane :w) (getf pane :h) left top (+ left width) (+ top height)))
      ;; The host clips every widget to its visible rectangle.
      (p:image *surface* (p:pixels (desk-raster *desk*)) 0 0
               (ceiling (* *width* scale)) (ceiling (* *height* scale)) (/ scale)))))

(defmethod a:view ((scene command-bar) app) (layout (toolbar)))
(defmethod a:view ((scene navigation) app)
  (let ((*inert* (panel)))
    (layout (when (and (plusp (side)) (not (member (panel :kind) '(:review :find :history))))
              (sidebar)))))
(defmethod a:view ((scene pane-area) app)
  (layout
    (let ((*inert* (panel))) (tab-strip))
    (mapc #'draw-pane (model :panes))))
(defmethod a:view ((scene status-bar) app) (layout (status-line)))

(w:defwidget panel-input)
(defmethod a:widget-role ((node panel-input)) :input)
(defmethod a:accepts-text-p ((node panel-input)) t)
(defun peek-target (entry)
  (when (and entry (not (or (panel) (a:app-overlay *app*) (a:app-active *app*))))
    (let ((event (w:widget-arg (a:entry-node entry))))
      (case (car event)
        (:desktop-window
         (unless (getf (find (second event) (model :windows) :key (lambda (w) (getf w :id))) :selected)
           (list (model :session) :window (second event))))
        (:go (list (second event) :session nil))
        (:desktop-agent (list (second event) :pane (third event)))
        (:desktop-focus (list (model :session) :pane (second event)))))))

(defun update-hover (app now)
  (let* ((entry (unless (desk-hover-suppressed *desk*) (a:target app (a:app-hover app))))
         (target (and (desk-previews *desk*) (peek-target entry)))
         (key (and entry (list (a:id entry) target (desk-hint *desk*) (a:bounds entry)))))
    (unless (equal key (desk-hover-key *desk*))
      (setf (desk-hover-key *desk*) key (desk-preview *desk*) nil
            (desk-preview-id *desk*) nil
            (desk-hover-at *desk*) (when (and key (or target (desk-hint *desk*)))
                                     (+ now (round (* .48 internal-time-units-per-second)))))
      (a:invalidate app))
    (when (and (desk-hover-at *desk*) (>= now (desk-hover-at *desk*)))
      (setf (desk-hover-at *desk*) nil)
      (cond (target
             (let ((serial (incf (desk-preview-sequence *desk*))))
               (setf (desk-preview-id *desk*) serial
                     (desk-hover-at *desk*) (+ now internal-time-units-per-second))
               (send (list* :desktop-peek serial target))))
            (t (a:invalidate app))))))

(defun hover-card (app)
  ;; The embedded views are built before the new frame has hit targets.
  (let* ((anchor (fourth (desk-hover-key *desk*)))
         (preview (desk-preview *desk*))
         (hint (and (null (desk-hover-at *desk*)) (desk-hint *desk*))))
    (when (and anchor (not (or (a:app-overlay app) (a:app-active app)))
               (equal (first (desk-hover-key *desk*)) (a:app-hover app))
               (or preview hint))
      (destructuring-bind (x y w h) anchor
        (declare (ignore w))
        (let* ((lines (getf preview :lines))
               (title (if preview (format nil "~A  /  ~A" (getf preview :session) (getf preview :name)) hint))
               (width (if preview (min 462 (- *width* 32)) (+ 24 (p:extent *surface* title 12 "Sans Bold"))))
               (height (+ 34 (* 19 (length lines))))
               (left (max 6 (min (- *width* width 8) (if (< x (side)) (+ (side) 5) x))))
               (top (max 6 (min (- *height* height +foot+ 5)
                                (if (> (+ y h height 6) (- *height* +foot+))
                                    (- y height 4) (+ y h 5))))))
          (when preview (setf (desk-preview-bounds *desk*) (list left top width height)))
          (box left top width height +edge+ 7)
          (box (1+ left) (1+ top) (- width 2) (- height 2) +bar+ 6)
          (short-label title (+ left 12) (+ top 8) (- width 24) +accent+ 12 "Sans Bold")
          (loop for line in lines for y from (+ top 29) by 19 do
            (short-label line (+ left 12) y (- width 24) +ink+ 12 +mono+)))))))

(defmethod a:view ((scene tools-panel) app)
  (layout
    (unless (panel) (hover-card app))
    (when (panel)
      (let ((*scope* (string-downcase (panel :kind))))
        ;; Panel queries are edited by the same server modes as terminal input.
        (let ((top (if (and (member (panel :kind) '(:help :commands :find))
                            (>= *height* 560)) +content+ +top+)))
          (put (panel-input :id "panel-input" :w *width* :h (- *height* top +foot+)) 0 top))
        (dock)))))

(defmethod a:view ((scene workspace) app)
  ;; The host can replace its surface during presentation on a resize.
  (setf *surface* (a:app-surface app) *width* (a:app-width app) *height* (a:app-height app)
        (desk-article-bounds *desk*) nil (desk-preview-bounds *desk*) nil)
  (let* ((font (desk-font *desk*))
         (size (list :resize (1+ (floor (grid-height) (+ font 5)))
                     (floor (grid-width) (max 1 (round (* font .602)))))))
    (unless (equal size (desk-size *desk*)) (send (setf (desk-size *desk*) size))))
  (layout
    (when (and (desk-screen *desk*) (model :panes))
      (prepare-raster)
      (dolist (part (core:children scene))
        (put (a:embed part :w *width* :h *height*) 0 0)))))

(defun control-role (entry)
  (when entry (or (a::control-style (a:entry-node entry)) (a:role entry))))

(defun trace-frame (app)
  (let ((data (copy-list (desk-model *desk*))))
    (when *panes* (setf (getf data :panes) (nreverse *panes*)))
    (atty::to-json
     (append (list :frame (a:app-frame app) :width *width* :height *height* :rows (rows)
                   :window-focused (desk-window-focused *desk*)
                   :cursor (desk-cursor *desk*)
                   :preview (getf (desk-preview *desk*) :name)
                   :preview-bounds (desk-preview-bounds *desk*)
                   :uploaded (lge2/gpu:device-uploaded (a:app-device app))
                   :scroll (desk-scroll *desk*) :agent-scroll (desk-agent-scroll *desk*)
                   :article-offset (desk-article-offset *desk*) :keyboard (a:app-focus app)
                   :controls
                   (loop for entry in (a:app-controls app)
                         for (x y w h) = (a:bounds entry)
                         collect (list :id (a:id entry) :role (control-role entry)
                                       :name (or (a::control-title (a:entry-node entry)) "")
                                       :bounds (list x y (+ x w) (+ y h))
                                       :enabled (if (a:enabled entry) t :json-false)))) data)
     *standard-output*)
    (terpri) (finish-output)))

(defun restore-input (app)
  (let ((pane (find-if (lambda (p) (getf p :focus)) (model :panes))))
    (a:focus app (a:target app (cond ((panel) "panel-input") (pane (terminal-id pane)))))))

(defmethod core:render :around ((scene workspace) (app a:application))
  (with-workspace app
    (let (*panes*)
      (call-next-method)
      (when (and (desk-screen *desk*) (model :panes))
        (when *panes* (fill (desk-dirty-rows *desk*) 0))
        (when (and (or (desk-window-focused *desk*) (sdl:offscreen-p))
                   (not (a:app-active app)) (not (a:app-overlay app)))
          (restore-input app))
        (when (desk-trace *desk*) (trace-frame app))))))

(defun keyboard-input (event)
  (case (first event)
    (:key (let ((font (desk-font *desk*)))
            (key (second event) (third event) (or (fourth event) 0))
            (if (= font (desk-font *desk*)) :deferred t)))
    (:text (keys (second event))
           (cond ((plusp (length (desk-composition *desk*)))
                  (mark-cursor) (setf (desk-composition *desk*) "") t)
                 (t :deferred)))
    (:composition (mark-cursor) (setf (desk-composition *desk*) (second event)) t)))

(defmethod l:deliver ((node terminal-view) (scene pane-area) placed event)
  (case (first event)
    ((:key :text :composition) (keyboard-input event))
    (:down
     (destructuring-bind (kind x y button) event
       (declare (ignore kind))
       (when (mouse x y (1- button)) (setf (desk-drag *desk*) (1- button))))
     t)
    (:move (when (desk-drag *desk*)
             (mouse (second event) (third event) (+ 32 (desk-drag *desk*))) t))
    (:up (when (desk-drag *desk*)
           (mouse (second event) (third event) (shiftf (desk-drag *desk*) nil) t) t))))

(defmethod l:deliver ((node panel-input) (scene tools-panel) placed event)
  (case (first event)
    ((:key :text :composition) (keyboard-input event))))

(defun grip-input (action event)
  (destructuring-bind (kind x y) event
    (case (first action)
      (:resize (setf (desk-sidebar *desk*) :open (desk-rail-width *desk*) (max 198 (min 460 (floor *width* 2) (round x)))))
      (:section-height (setf (desk-agent-height *desk*) (max 51 (- y +top+ 86))))
      (:scroll (case kind
                 (:down (grab-sidebar action y))
                 (otherwise (when (desk-scroll-drag *desk*) (drag-sidebar y))
                            (when (eq kind :up) (setf (desk-scroll-drag *desk*) nil)))))
      (:divider
       (case kind
         (:down (when (mouse (+ (px (second action)) 2) (+ (py (third action)) 2) 0)
                  (setf (desk-drag *desk*) 0)))
         (:move (when (desk-drag *desk*) (mouse x y 32)))
         (:up (when (desk-drag *desk*) (mouse x y (shiftf (desk-drag *desk*) nil) t))))))))

(defmethod a:action ((scene workspace-part) app verb argument)
  (case verb
    (:invoke (invoke argument))
    (:drag (grip-input (desk-pending *desk*) argument))
    (:move-tab
     (let* ((source (a:target app argument))
            (destination (a:inspect-at app (a:app-mx app) (a:app-my app))))
       (when (and (eq :tab (control-role source)) (eq :tab (control-role destination)))
         (send (list :desktop-move-window (model :session)
                     (second (w:widget-arg (a:entry-node source)))
                     (second (w:widget-arg (a:entry-node destination))))))))))

(defun cancel-pointer (app)
  (setf (desk-pending *desk*) nil (desk-drag *desk*) nil (desk-scroll-drag *desk*) nil
        (a:app-active app) nil))

(defmethod core:handle-event :around ((scene workspace) event)
  (with-workspace (core:context scene)
    ;; A click can move another tab under the stationary pointer. Wait for
    ;; a new hover before covering live terminal output with a preview.
    (case (first event)
      (:move (setf (desk-hover-suppressed *desk*) nil))
      ((:key :text :composition :down :wheel :refresh :blur)
       (setf (desk-hover-suppressed *desk*) t (desk-hint *desk*) nil)
       (update-hover *app* (get-internal-real-time))))
    (case (first event)
      ((:key :key-up) (setf (desk-shift *desk*) (logtest 3 (third event))))
      (:wake (setf (desk-wake-pending *desk*) t))
      (:wheel (unless (a:app-overlay *app*) (apply #'wheel (rest event)) (a:invalidate *app*)))
      (:refresh (cancel-pointer *app*) (setf (desk-reveal *desk*) t
                                             (desk-article-offset *desk*) 0))
      ((:blur :activate)
       (setf (desk-window-focused *desk*) (eq (first event) :activate))
       (when (eq (first event) :blur)
         (cancel-pointer *app*) (mark-cursor) (setf (desk-shift *desk*) nil (desk-composition *desk*) ""))
       (when (desk-reports *desk*)
         (keys (format nil "~C[~A" #\Esc (if (eq (first event) :blur) "O" "I")))))
      (:down
       (let ((entry (a:inspect-at *app* (second event) (third event))))
         (when (and (eql (fourth event) 3) (not (panel)) (not (a:app-overlay *app*))
                    (member (control-role entry) '(:focus :pane :tab)))
           ;; Terminal content retains right-click mouse reporting.
           (if (eq (control-role entry) :tab)
               (tab-menu *app* entry)
               (pane-menu *app* entry (second event) (third event)))
           (return-from core:handle-event t))
         (setf (desk-pending *desk*) (when entry (w:widget-arg (a:entry-node entry))))))
      (:up
       ;; A new request can occupy the same row between press and release.
       (let ((held (a:target *app* (a:app-active *app*))))
         (when (and (eq (a:role held) :button)
                    (not (equal (desk-pending *desk*) (w:widget-arg (a:entry-node held)))))
           (cancel-pointer *app*)))))
    (unless (eq (first event) :wheel) (call-next-method))
    (when (member (first event) '(:move :leave :blur))
      (let ((entry (a:target *app* (a:app-hover *app*))))
        (setf (desk-hint *desk*)
              (and (member (control-role entry)
                           '(:split-right :split-below :close-tab :zoom :new :new-session :rename :keys
                             :search :board :divider :resize :section-height :collapse :expand))
                   (a::control-title (a:entry-node entry))))))
    t))

(defmethod core:next-wakeup ((scene workspace))
  (let* ((desk (attachment scene)) (wire (desk-wire desk)))
    (cond ((or (desk-backlog desk) (desk-wake-pending desk)) 0)
          ((< (get-internal-real-time) (desk-input-deadline desk)) .001)
          ((and wire (plusp (atty::wire-pending wire))) .002)
          (t .1))))

(defmethod core:advance :after ((scene workspace) seconds)
  (declare (ignore seconds))
  (let ((desk (attachment scene)))
    (when (and (shiftf (desk-wake-pending desk) nil) (desk-acknowledged desk))
      (sb-thread:signal-semaphore (desk-acknowledged desk)))))

(defmethod core:advance ((scene workspace) seconds)
  (declare (ignore seconds))
  (with-workspace (core:context scene)
    (let ((wire (desk-wire *desk*)))
      (update-hover *app* (get-internal-real-time))
      (flet ((finish (reason)
               (setf (desk-result *desk*) reason (a:app-quit *app*) t)))
        (when wire
          (atty::wire-flush wire)
          (unless (and (atty::wire-open wire) (or (desk-backlog *desk*) (atty::wire-receive wire)))
            (return-from core:advance (finish :server-gone)))
          (setf (desk-backlog *desk*) nil)
          (loop repeat 128 for msg = (atty::wire-read-message wire)
                unless msg do (return)
                do (when (eq (first msg) :bye)
                     (when (eq (second msg) :restarting) (setf atty::*successor* (third msg)))
                     (return (finish (second msg))))
                   (receive msg)
                finally (setf (desk-backlog *desk*) t)))))))

(defun make-workspace (desk)
  (let ((scene (make-instance 'workspace :desk desk)))
    (dolist (class '(command-bar pane-area navigation tools-panel status-bar))
      (core:attach scene (make-instance class)))
    (a:make-app :title "Automatty" :width 1360 :height 800 :minimum '(540 320)
                :theme (desktop-theme) :scene scene)))

(defun call-with-client (path name function)
  (atty::call-with-wire
   path
   (lambda (wire)
     (unless (member '(:desktop-ready 3)
                     (atty::wire-request wire '((:desktop)) #'identity 2) :test #'equal)
       (error "Server ~A did not confirm desktop support. Use a new server name, e.g. atty -L desktop-v3 desktop work."
              (atty::server-name)))
     (let* ((desk (make-desk :wire wire :session name :trace (equal (uiop:getenv "ATTY_DESKTOP_TRACE") "1")))
            (app (make-workspace desk)))
       (unwind-protect
            (progn (funcall function app)
                   (or (desk-result desk) :detached))
         (ignore-errors (atty::wire-send wire '(:detach)) (atty::wire-flush wire)))))))

(defun run (path name)
  (call-with-client path name #'a:run))

(defun check-desktop ()
  "Exercise the installed libraries without opening a window or starting a server."
  ;; CoreText may raise floating-point flags while measuring text. Use the
  ;; same native arithmetic environment here as LGE uses in WITH-APP.
  (handler-case
      (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
        (unless (cffi:foreign-library-loaded-p 'sdl::sdl3)
          (cffi:load-foreign-library 'sdl::sdl3))
        (assert (>= (cffi:foreign-funcall "SDL_GetVersion" :int) 3002000))
        (let ((surface (p:make 160 48)))
          (unwind-protect
               (progn
                 (p:text surface "Automatty" 0 0 #xffffff)
                 (assert (plusp (p:extent surface "Automatty"))))
            (p:dispose surface)))
        (loop for source in (list lge2/gpu::*quad-vertex* lge2/gpu::*quad-fragment*)
              for stage from 0
              for key = (list source stage #+darwin t #-darwin nil)
              unless (plusp (length (gethash key lge2/gpu::*builtins*)))
                do (error "Missing desktop shader for stage ~D" stage)))
    (cffi:load-foreign-library-error (e)
      (error "~A~%~A" e #+darwin "Run brew install sdl3 cairo pango."
                        #-darwin "Install SDL3, Cairo and Pango to use the desktop."))))

(setf atty::*desktop-check* #'check-desktop
      atty::*desktop-driver* #'run)
