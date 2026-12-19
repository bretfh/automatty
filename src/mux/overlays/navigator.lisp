;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

;;; Previewing never changes the underlying session, focus or PTY size.
;;; A cursor is a pane key, or the name of a folded/session heading.
(defstruct navigator cursor folded laid)

(atty/mode:define-mode navigator-mode ())
(defmethod mode-of ((nav navigator)) 'navigator-mode)
(defmethod overlay-name ((nav navigator)) "Panes")
(defmethod overlay-ticks-p ((nav navigator)) t)
(defmethod overlay-shows-panes-p ((nav navigator)) t)
(defmethod overlay-laid-tree ((nav navigator)) (navigator-laid nav))

(defun navigator-entries (nav watcher)
  (loop :with last := nil
        :for row :in (pane-rows-of watcher)
        :for name := (getf row :session)
        :unless (equal name last) :collect (setf last name)
        :unless (member name (navigator-folded nav) :test #'equal)
          :collect (row-key row)))

(defun navigator-row (nav watcher)
  (let ((key (navigator-cursor nav)))
    (when (consp key) (pane-row-of watcher (car key) (cdr key)))))

(defun navigator-toggle (nav name)
  (setf (navigator-cursor nav) name
        (navigator-folded nav)
        (if (member name (navigator-folded nav) :test #'equal)
            (remove name (navigator-folded nav) :test #'equal)
            (cons name (navigator-folded nav)))))

(defun navigator-item (nav watcher key width)
  (let ((selected (equal key (navigator-cursor nav))))
    (if (stringp key)
        (gutter-row (if (member key (navigator-folded nav) :test #'equal) "▸" "▾")
                    (squeezed (atty/ui:label key :face :strong))
                    :selected selected :runs (lambda () (navigator-toggle nav key)))
        (let* ((row (pane-row-of watcher (car key) (cdr key)))
               (state (and (getf row :known) (getf row :state)))
               (title (format nil "~A.~D ~A" (or (getf row :window) 1)
                              (1+ (or (getf row :at) 0)) (row-name row))))
          (gutter-row (if selected "▶" "")
                      (squeezed
                       (atty/ui:row :spacing 0
                                    (atty/ui:label (format nil "~A " (state-glyph state)) :face (state-face state))
                                    (slot title (- width (if (>= width 30) 15 6))
                                          :face (if selected :strong :default))
                                    (if (>= width 30)
                                        (spark (last (pane-cells watcher (car key) (cdr key)) 8))
                                        (atty/ui:label ""))))
                      :selected selected :runs (lambda () (setf (navigator-cursor nav) key)))))))

(defun navigator-preview (nav watcher row)
  (let* ((pane (and row (row-pane watcher row)))
         (+pane-screen-rows+ (max 1 (- (watcher-rows watcher) (chrome-bottom watcher)
                                       (chrome-top watcher (watcher-rows watcher)) 4)))
         (screen (and pane (pane-screen-of watcher (row-key row)))))
    (atty/ui:column
     :align :stretch :expand 1
     (band (squeezed
            (atty/ui:label (if row (format nil " ~A  ~A" (row-address row) (row-name row))
                               (format nil " ~A" (or (navigator-cursor nav) ""))) :face :strong))
           (when row (keycap "↵" "Open" :runs "navigator open")))
     (if screen (screen-view screen) (atty/ui:gap))
     (band (squeezed (atty/ui:label
                      (cond ((not row) " Enter to fold or expand")
                            ((getf row :known)
                             (format nil " ~A · ~(~A~)  ~A" (getf row :kind) (getf row :state)
                                     (or (getf row :doing) "")))
                            (t (format nil " ~A" (getf row :command))))
                      :face (if (getf row :known) (state-face (getf row :state)) :quiet)))
           (when (eq :blocked (getf row :state))
             (keycap "N" "Review" :runs "navigator review" :face :chip-blocked))))))

(defmethod draw-overlay ((nav navigator) screen)
  (let* ((watcher *client*)
         (entries (navigator-entries nav watcher))
         (at (or (position (navigator-cursor nav) entries :test #'equal) 0))
         (rows (tty:screen-height screen))
         (cols (- (tty:screen-width screen) (chrome-left watcher)))
         (width (min 36 (max 16 (floor cols 3))))
         (count (max 1 (- rows (chrome-top watcher rows) (chrome-bottom watcher) 2)))
         (start (max 0 (min (- (length entries) count) (- at (floor count 2))))))
    (setf (navigator-cursor nav) (nth at entries))
    (let* ((row (navigator-row nav watcher))
           (rail (apply #'atty/ui:column :align :stretch :min-width width
                        :background-color (bar-face :bg-dim)
                        (loop :for key :in (nthcdr start entries) :repeat count
                              :collect (navigator-item nav watcher key width)))))
      (setf (navigator-laid nav)
            (draw-overlay-tree
             (overlay-tree
              :title "Switch pane" :path (atty/ui:label (if row (row-path row) "Sessions") :face :quiet)
              :right (keycap "w" "All windows" :runs "navigator board")
              :body (atty/ui:row :align :stretch :expand 1 :spacing 0
                                 rail (atty/ui:rule :upright t :face :card)
                                 (navigator-preview nav watcher row))
              :keys (not +desk+)
              :hints (atty/ui:row :spacing 0
                                  (hint "↑" "Previous" :runs "navigator previous")
                                  (hint "↓" "Next" :runs "navigator next")
                                  (hints 'navigator-mode 'navigator-open (if row "Open" "Fold/unfold")
                                         'navigator-review "Review")))
             watcher screen)))))

(defun current-navigator ()
  (let ((top (first (watcher-overlays *client*))))
    (and (navigator-p top) top)))

(defun navigator-step (delta)
  (let* ((nav (current-navigator))
         (entries (navigator-entries nav *client*))
         (at (or (position (navigator-cursor nav) entries :test #'equal) 0)))
    (setf (navigator-cursor nav) (nth (max 0 (min (1- (length entries)) (+ at delta))) entries))))

(defcommand (navigator-next :unlisted) () (navigator-step 1))
(defcommand (navigator-previous :unlisted) () (navigator-step -1))
(defcommand (navigator-close :unlisted) () (pop-overlay *client* (current-navigator)))
(defun desk-chrome-click ()
  "Only exposed desk controls are live over a full-screen view. Never
forward a click in a preview to the terminal underneath."
  (let ((x (car *mouse-position*)) (y (cdr *mouse-position*)))
    (when (and +desk+ (watcher-session *client*) (desk-view-p (watcher-mode *client*)))
      (cond ((= y (1- (watcher-rows *client*)))
             (when (watcher-navigation *client*) (handle-click *client* x y))
             t)
            ((or (< y (chrome-top *client* (watcher-rows *client*)))
                 (< x (chrome-left *client*)))
             (when (typep (region-at *client* x y) 'bar-button)
               (unless (typep (region-at *client* x y) 'desk-menu-tab)
                 (leave-desk-views *client*))
               (handle-click *client* x y))
             t)))))

(defun desk-overlay-click (top)
  (unless (desk-chrome-click)
    (overlay-clicked top (cdr *mouse-position*) (car *mouse-position*) *client*)))

(defcommand (navigator-click :unlisted) ()
  (desk-overlay-click (current-navigator)))
(defcommand (navigator-open :unlisted) ()
  (let* ((nav (current-navigator)) (key (navigator-cursor nav)))
    (cond ((stringp key) (navigator-toggle nav key))
          ((navigator-row nav *client*)
           (navigator-close)
           (focus-pane (here-server) *client* (car key) (cdr key))))))
(defcommand (navigator-review :unlisted) ()
  (let* ((nav (current-navigator)) (row (navigator-row nav *client*)))
    (open-review *client* (when (eq (getf row :state) :blocked) (row-key row)))))
(defcommand (navigator-board :unlisted) ()
  (navigator-close)
  (open-board *client*))

(atty/mode:define-key 'navigator-mode "Down" #'navigator-next)
(atty/mode:define-key 'navigator-mode "Up" #'navigator-previous)
(atty/mode:define-key 'navigator-mode "wheel-up" #'navigator-previous)
(atty/mode:define-key 'navigator-mode "wheel-down" #'navigator-next)
(atty/mode:define-key 'navigator-mode "RET" #'navigator-open)
(atty/mode:define-key 'navigator-mode "Escape" #'navigator-close)
(atty/mode:define-key 'navigator-mode "C-g" #'navigator-close)
(atty/mode:define-key 'navigator-mode "w" #'navigator-board)
(atty/mode:define-key 'navigator-mode "N" #'navigator-review)
(atty/mode:define-key 'navigator-mode "?" "describe mode")
(atty/mode:define-key 'navigator-mode "mouse-1" #'navigator-click)
(atty/mode:define-key 'navigator-mode "mouse-1-up" #'queue-ignore)

(defcommand (pane-navigator :group sessions) ()
  "preview panes across sessions and open the selected pane"
  (let ((pane (watcher-focus *client*)))
    (push-overlay *client* (make-navigator :cursor (when pane (cons (watcher-session-name *client*)
                                                                   (pane-id pane)))))))
