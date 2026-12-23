(in-package #:atty/desktop)

(defun menu-item (id label event)
  (a:button (concatenate 'string "menu/" id) label :choose :style :menu-item
            :arg event :disabled (not event)))

(defun workspace-menu (app)
  (a:menu app "menu"
          (list (menu-item "new-session" "New session" '(:run "new session" nil))
                (menu-item "new-window" "New window" (action :window))
                (menu-item "panes" "Browse panes" '(:run "pane navigator" nil))
                (menu-item "board" "Switchboard" (action :board))
                (menu-item "inspect" "Inspect active pane" '(:run "explain pane" nil))
                (menu-item "previews" (if (desk-previews *desk*) "Disable hover previews" "Enable hover previews") '(:previews))
                (menu-item "sidebar" (if (plusp (side)) "Hide sidebar" "Show sidebar") '(:sidebar))
                (menu-item "detach" "Detach" '(:run "detach" nil)))))

(defun tab-menu (app item)
  (let ((id (second (w:widget-arg (a:entry-node item)))))
    (a:menu app (a:id item)
            (list (menu-item "focus" "Go to window" (list :desktop-window id))
                  (menu-item "rename" "Rename window" (list :window-command id "rename window"))
                  (menu-item "new-window" "New window" (action :window))))))

(defun pane-menu (app item x y)
  (let* ((event (w:widget-arg (a:entry-node item)))
         (pane (second event))
         (choices
           (list (menu-item "inspect" "Inspect pane" (list :pane-command pane "explain pane"))
                 (menu-item "rename" "Rename pane" (list :pane-command pane "rename pane"))
                 (menu-item "right" "Split right" (unless (model :zoomed) (list :split pane :right)))
                 (menu-item "below" "Split below" (unless (model :zoomed) (list :split pane :below)))
                 (menu-item "zoom" (if (model :zoomed) "Restore" "Zoom") (list :desktop-zoom pane)))))
    (a:dialog app "pane-menu"
              (lambda (host)
                (declare (ignore host))
                (a:column choices :pad 8 :gap 4 :bg :panel :w :grow :h :grow))
              214 (+ 12 (* 38 (length choices))) (round x) (round y))))

(declaim (ftype function invoke))
(defmethod a:action ((scene workspace) app (verb (eql :choose)) event)
  (a:dialog app nil nil 0 0)
  (unless (model :overlay) (invoke event)))
