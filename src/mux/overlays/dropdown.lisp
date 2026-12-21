;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

;;; The bar is shared by a view. The open menu and its selection belong
;;; to just one attached client, like the Review it may be covering.
(defstruct dropdown (tab 0) (index 0) laid)

(atty/mode:define-mode dropdown-mode ())
(defmethod mode-of ((menu dropdown)) 'dropdown-mode)
(defmethod overlay-laid-tree ((menu dropdown)) (dropdown-laid menu))

(defun open-dropdown (tab)
  (push-overlay *client* (make-dropdown :tab tab)))

(defcommand (menu-bar :group asking) ()
  "open the Desk menu bar, or the prefix guide in Classic"
  (if +desk+ (open-dropdown 0) (show-menu)))

(defun current-dropdown ()
  (first (watcher-overlays *client*)))

(defun dropdown-group (menu)
  (nth (dropdown-tab menu) +desk-menus+))

(defun dropdown-select-tab (menu tab)
  (setf (dropdown-tab menu) (mod tab (length +desk-menus+))
        (dropdown-index menu) 0
        (dropdown-laid menu) nil))

(defun dropdown-step (delta)
  (let ((menu (current-dropdown)))
    (setf (dropdown-index menu)
          (mod (+ (dropdown-index menu) delta) (length (rest (dropdown-group menu)))))))

(defun dropdown-choose (menu item)
  ;; Resolve by command, never by the row number of a previous menu.
  (let ((name (command-name-of (symbol-function (second item)))))
    (pop-overlay *client* menu)
    ;; Reading help over a staged review must leave its selection intact.
    (unless (eq (second item) 'browse-help) (leave-desk-views *client*))
    (run-command name *client*)))

(defun dropdown-row (menu item width active)
  (let* ((hint (command-key (second item)))
         (key (if (and hint (>= width (+ (length hint) (length (first item)) 5))) hint ""))
         (label (format nil "  ~A" (first item)))
         (size (max 1 (- width (length key) 2))))
    (bar-button (lambda () (dropdown-choose menu item))
                (slot (format nil "~vA~A  " size (truncate-string label size) key) width
                      :face (if active :ws-active :default)
                      :background (bar-face (if active :accent :bg-dim))))))

(defun dropdown-heading (menu width)
  (let ((index (dropdown-tab menu)))
    (flet ((arrow (text delta)
             (bar-button (lambda () (dropdown-select-tab menu (+ index delta)))
                         (atty/ui:label text :face :strong-accent))))
      (band (list (arrow " ‹ " -1)
                  (slot (if (zerop index) "Quick actions" (first (dropdown-group menu)))
                        (- width 6) :face :strong))
            (arrow " › " 1) :ground :bg-alt))))

(defmethod draw-overlay ((menu dropdown) screen)
  (let* ((cols (tty:screen-width screen))
         (rows (tty:screen-height screen))
         (tabs (desk-tabs cols))
         (tab (if (nth (dropdown-tab menu) tabs) (dropdown-tab menu) 0))
         (width (min 34 cols))
         (anchor (+ (reduce #'+ tabs :key #'length :end tab :initial-value 0)
                    (if (plusp tab) (length (desk-toggle-text (watcher-view *client*))) 0)))
         (left (min anchor (- cols width)))
         (top (chrome-top *client* rows))
         (available (- rows top (chrome-bottom *client*)))
         (heading (and (>= width 12) (>= available 2)))
         (room (max 0 (- available (if heading 1 0))))
         (items (rest (dropdown-group menu)))
         (cursor (dropdown-index menu))
         (start (max 0 (1+ (- cursor room))))
         (grid (tty:screen-grid screen)))
    (setf (tty:screen-cursor-visible screen) nil
          (dropdown-laid menu) nil)
    (when (and (plusp top) (eq *bar* #'default-bar))
      (atty/cells:draw (atty/ui:label (nth tab tabs) :face :ws-active) grid cols 1 :left anchor))
    (when (and (plusp room) (plusp width))
      (let* ((entries (loop for item in (nthcdr start items) for i from start repeat room
                            collect (dropdown-row menu item width (= i cursor))))
             (tree (apply #'atty/ui:column :spacing 0 :align :stretch
                          (if heading (cons (dropdown-heading menu width) entries) entries))))
        (atty/cells:draw tree grid (+ left width) (+ top (length entries) (if heading 1 0))
                         :top top :left left)
        (setf (dropdown-laid menu) tree)))))

(defcommand (dropdown-close :unlisted) ()
  (pop-overlay *client* (current-dropdown)))

(defcommand (dropdown-click :unlisted) ()
  (let* ((menu (current-dropdown))
         (x (car *mouse-position*)) (y (cdr *mouse-position*))
         (hit (and (zerop y) (region-at *client* x y))))
    (cond ((and (watcher-navigation *client*)
                (= y (1- (watcher-rows *client*))))
           (let ((button (button-at (watcher-navigation *client*) y x)))
             (if button (handle-button menu (bar-button-runs button) *client*)
                 (dropdown-close))))
          ((and (typep hit 'bar-button) (equal (bar-button-runs hit) "toggle rail"))
           (dropdown-close)
           (handle-click *client* x y))
          ((and (typep hit 'desk-menu-tab) (/= (desk-tab-index hit) (dropdown-tab menu)))
           (dropdown-select-tab menu (desk-tab-index hit)))
          ((overlay-clicked menu y x *client*))
          (t (dropdown-close)))))

(defcommand (dropdown-open :unlisted) ()
  (let ((menu (current-dropdown)))
    ;; Several key events can arrive before the first paint.
    (when (> (watcher-rows *client*) 2)
      (dropdown-choose menu (nth (dropdown-index menu) (rest (dropdown-group menu)))))))

(defcommand (dropdown-next :unlisted) () (dropdown-step 1))
(defcommand (dropdown-previous :unlisted) () (dropdown-step -1))
(defcommand (dropdown-left :unlisted) ()
  (let ((menu (current-dropdown))) (dropdown-select-tab menu (1- (dropdown-tab menu)))))
(defcommand (dropdown-right :unlisted) ()
  (let ((menu (current-dropdown))) (dropdown-select-tab menu (1+ (dropdown-tab menu)))))

(atty/mode:define-key 'dropdown-mode "Left" #'dropdown-left)
(atty/mode:define-key 'dropdown-mode "Right" #'dropdown-right)
(atty/mode:define-key 'dropdown-mode "TAB" #'dropdown-right)
(atty/mode:define-key 'dropdown-mode "Up" #'dropdown-previous)
(atty/mode:define-key 'dropdown-mode "Down" #'dropdown-next)
(atty/mode:define-key 'dropdown-mode "wheel-up" #'dropdown-previous)
(atty/mode:define-key 'dropdown-mode "wheel-down" #'dropdown-next)
(atty/mode:define-key 'dropdown-mode "RET" #'dropdown-open)
(atty/mode:define-key 'dropdown-mode "Escape" #'dropdown-close)
(atty/mode:define-key 'dropdown-mode "C-g" #'dropdown-close)
(atty/mode:define-key 'dropdown-mode "mouse-1" #'dropdown-click)
(atty/mode:define-key 'dropdown-mode "mouse-1-up" #'queue-ignore)
