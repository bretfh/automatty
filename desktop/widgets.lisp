(defpackage #:atty/desktop
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui) (#:a #:lisp-graphics/ui/runtime) (#:win #:lisp-graphics/window/host) (#:core #:lisp-graphics/core)
                    (#:w #:lisp-graphics/ui/widget) (#:l #:lisp-graphics/ui/layout) (#:p #:lisp-graphics/paint) (#:sdl #:lisp-graphics/sdl)
                    (#:tty #:atty/tty) (#:term #:libatty)))
(in-package #:atty/desktop)

(defun desktop-rgb (value &optional palette)
  (when value
    (let ((rgb (cond ((listp value) value)
                     ((stringp value) (atty/ui:unhex value))
                     ((< value 16) (atty/ui:unhex (nth value (or palette atty::+gui-palette+))))
                     ((< value 232)
                      (let ((v (- value 16)))
                        (loop for n in (list (floor v 36) (mod (floor v 6) 6) (mod v 6))
                              collect (if (zerop n) 0 (+ 55 (* n 40))))))
                     (t (make-list 3 :initial-element (+ 8 (* 10 (- value 232))))))))
      (when rgb (logior (ash (first rgb) 16) (ash (second rgb) 8) (third rgb))))))


;; Each attachment owns its screen, UI state and coordinate transforms.
;; The server owns the sessions, history, tools and all decisions.
(defstruct desk
  wire session screen cursor model bracketed reports window-focused cursor-active
  hover-key hover-at hover-suppressed preview preview-bounds preview-id (preview-sequence 0) (previews t) shift
  folded hide-panes scroll-drag (rail-width 244) agent-height
  (font 15) (sidebar :auto) (scroll 0) (agent-scroll 0) (agent-bottom 0)
  (offset 0) (tabs 0) tab-capacity reveal-tab
  drag size pending result hint
  raster raster-key dirty-rows (painted-rows 0) (input-deadline 0) backlog listener stop-fd acknowledged wake-pending
  reveal article-bounds (article-offset 0) (article-limit 0)
  (composition "") trace)

(defvar *desk*)
(defvar *surface*)
(defvar *width*)
(defvar *height*)
(defvar *panes*)
(defparameter +ink+ #xedf2f9)
(defparameter +muted+ #xa3b1c4)
(defparameter +accent+ #x74dfd1)
(defparameter +mint+ #x69dbb0)
(defparameter +amber+ #xffbf70)
(defparameter +paper+ #x0e1219)
(defparameter +rail+ #x151b24)
(defparameter +edge+ #x334050)
(defparameter +raised+ #x283443)
(defparameter +selected+ #x183b42)
(defparameter +bar+ #x202b39)
(defparameter +primary+ #x285cc0)
(defun desktop-theme ()
  (let ((blue (string-equal "blue" (uiop:getenv "ATTY_DESKTOP_THEME"))))
    (a:theme :dark :base +paper+ :panel +rail+ :raised +raised+ :text +ink+
             :subtle +muted+ :bar +bar+ :edge +edge+
             :accent (if blue #x9fc4ff +accent+) :accent-bg (if blue #x233e60 +selected+)
             :hover #x2a3849 :press #x394f67 :warn +amber+)))

(defconstant +top+ 44)
(defconstant +tabs+ 36)
(defconstant +content+ 116)
(defconstant +foot+ 26)
(defconstant +bottom+ 32)
(defparameter +mono+ "Maple Mono NF, JetBrains Mono, DejaVu Sans Mono")

(defun model (key) (getf (desk-model *desk*) key))
(defun panel (&optional key) (if key (getf (model :panel) key) (model :panel)))
(defun tool (verb &optional index)
  (list :desktop-panel (panel :serial) verb index))
(defun action (verb)
  (cond ((not (model :overlay)) (list :desktop-action verb))
        ((and (member (panel :kind) '(:help :commands :find))
              (member verb '(:help :commands :find)))
         (tool (if (eq verb (panel :kind)) :close verb)))))

(defun side ()
  (let ((preferred (min (desk-rail-width *desk*) 460 (floor *width* 2))))
    (case (desk-sidebar *desk*)
      (:open preferred)
      (:auto
       ;; Keep room for a pair of usable shells. Once folded, opening the
       ;; rail is explicit so enlarging the window can never cost columns.
       (let* ((cell (round (* (desk-font *desk*) .602)))
              (space (a:rail-width *width* preferred 198 (+ 24 (* 88 cell)))))
         (when (and (zerop space) (plusp *width*) (not (model :overlay))) (setf (desk-sidebar *desk*) :closed))
         space))
      (otherwise 0))))
(defun cols () (tty:screen-width (desk-screen *desk*)))
(defun rows () (tty:screen-height (desk-screen *desk*)))
(defun grid-width () (- *width* (side) 24))
(defun grid-height () (- *height* +content+ +bottom+))
(defun step-x () (/ (grid-width) (cols)))
(defun step-y () (/ (grid-height) (max 1 (1- (rows)))))
(defun px (x) (+ (side) 12 (round (* x (step-x)))))
(defun py (y) (+ +content+ (round (* (1- y) (step-y)))))
(defun inside (bounds x y)
  (and bounds (destructuring-bind (l top r b) bounds (and (<= l x) (< x r) (<= top y) (< y b)))))
(defun paint-box (x y w h color &optional (radius 0))
  (p:rect *surface* x y w h color radius))

(defun paint-label (text x y width &optional (color +ink+) (size 13) (face "Sans"))
  (when (and text (plusp width))
    (p:with-clip (*surface* x y width (+ size 6))
      (p:text *surface* (princ-to-string text) x y color :size size :face face))))

(defun paint-icon (name x y color)
  "A 16 point symbol, drawn at the surface scale."
  (flet ((stroke (&rest points)
           (loop for (a b c d) on points by #'cddr while d
                 do (p:line *surface* (+ x a) (+ y b) (+ x c) (+ y d) color 1.5)))
         (outline (dx dy w h &optional (radius 2))
           (p:rect *surface* (+ x dx) (+ y dy) w h color radius 1.5)))
    (case name
      (:sidebar (outline 1 2 14 12) (stroke 6 2 6 14))
      (:board (dolist (dx '(1 9)) (dolist (dy '(1 9)) (outline dx dy 6 6 1))))
      (:terminal (stroke 2 3 7 8 2 13) (stroke 8 13 15 13))
      (:below (outline 1 2 14 12) (stroke 1 8 15 8))
      (:close (stroke 3 3 13 13) (stroke 3 13 13 3))
      (:down (stroke 3 6 8 11 13 6))
      (:right (stroke 6 3 11 8 6 13))
      (:exit (stroke 8 2 2 2 2 14 8 14) (stroke 6 8 15 8) (stroke 11 4 15 8 11 12))
      (:edit (stroke 2 14 3 10 12 1 15 4 6 13 2 14) (stroke 10 3 13 6))
      (:split (outline 1 2 14 12) (stroke 8 2 8 14))
      (:add (stroke 8 2 8 14) (stroke 2 8 14 8))
      (:review (outline 1 2 14 11 3) (stroke 4 13 4 16 8 13) (stroke 5 7 11 7))
      (:folder (stroke 1 4 1 14 15 14 15 5 8 5 6 3 1 3 1 5))
      (:search (outline 1 1 10 10 5) (stroke 10 10 15 15))
      (:help (outline 1 1 14 14 7) (stroke 8 7 8 12) (p:circle *surface* (+ x 8) (+ y 4.5) 1 color))
      (:zoom (stroke 1 6 1 2 5 2) (stroke 11 2 15 2 15 6)
             (stroke 1 10 1 14 5 14) (stroke 11 14 15 14 15 10))
      (:server (outline 1 2 14 5 1) (outline 1 10 14 5 1)
               (stroke 3 4.5 5 4.5) (stroke 3 12.5 5 12.5)))))

;; Server split coordinates are in terminal cells. Resolve the resulting
;; pixel placements once, through LGE, for painting, capture and input.
(defclass workspace (a:ui-scene)
  ((desk :initarg :desk :reader attachment)))
(defmethod a:incremental-p ((scene workspace)) t)
(defclass workspace-part (a:ui-scene) ())
(defclass navigation (workspace-part) ())
(defclass pane-area (workspace-part) ())
(defclass command-bar (workspace-part) ())
(defclass tools-panel (workspace-part) ())
(defclass status-bar (workspace-part) ())

(defvar *app*)
(defvar *scope* nil)
(defvar *origins*)
(defvar *nodes*)
(defvar *art*)
(defvar *inert* nil)

(w:defwidget desktop-layout origins)
(defmethod l:arrange-children ((node desktop-layout) placed x y width height)
  (declare (ignore width height))
  (loop for child in (l:placed-children placed)
        for (dx . dy) in (desktop-layout-origins node)
        do (l:place-child child (+ x dx) (+ y dy) (l:placed-w child) (l:placed-h child))))

(defun place (node x y)
  (push node *nodes*)
  (push (cons x y) *origins*))

;; Consecutive decorative marks share one non-interactive paint operation.
;; Text measurements happen while composing. Painting happens in tree order.
(defun flush-art ()
  (when *art*
    (let ((marks (nreverse (shiftf *art* nil))))
      (place (a:control :w *width* :h *height* :pointer :none
                        :painter (lambda (&rest args)
                                   (declare (ignore args))
                                   (loop for (fn . arguments) in marks do (apply fn arguments))))
             0 0))))

(defun put (node x y)
  (flush-art)
  (place node x y))

(defmacro layout (&body forms)
  `(let (*origins* *nodes* *art*)
     ,@forms
     (flush-art)
     (desktop-layout :origins (nreverse *origins*) :children (nreverse *nodes*)
                     :w *width* :h *height*)))

(defun box (&rest args) (push (cons #'paint-box args) *art*))
(defun label (&rest args) (push (cons #'paint-label args) *art*))
(defun icon (&rest args) (push (cons #'paint-icon args) *art*))
(defun rect (&rest args) (push (list* #'p:rect *surface* args) *art*))
(defun circle (&rest args) (push (list* #'p:circle *surface* args) *art*))
(defun prose (&rest args) (push (list* #'p:text *surface* args) *art*))
(defun clipped (x y width height fn)
  (flush-art)
  (let ((*art* nil))
    (funcall fn)
    (when *art*
      (let ((marks (nreverse *art*)))
        (place (a:control :w width :h height :pointer :none
                          :painter (lambda (&rest args)
                                     (declare (ignore args))
                                     (loop for (fn . arguments) in marks do (apply fn arguments))))
               x y)))))

(defun control-id (role &optional key)
  (format nil "~@[~A/~]~(~A~)~@[/~A~]" *scope* role key))

(defun button (role name event x y width &key (height 28) (caption name) active left key
                                            (color +ink+) (base +raised+) (size 13) glyph
                                            (radius 5) (face "Sans") (selected +selected+))
  (when (and (plusp width) (plusp height) (<= 0 x (- *width* width)) (<= 0 y (- *height* height)))
    (let* ((id (control-id role key))
           (text (princ-to-string caption))
           (glyph-width (if glyph (if (zerop (length text)) 16 24) 0))
           (padding (if left 10 (max 4 (floor (- width glyph-width (p:extent *surface* text size face)) 2))))
           (ink (cond ((not event) #x82909f) (active +accent+) (t color))))
      (put
       (a:control
        :id id :title name :style role :role :button :w width :h height
        :pointer (when *inert* :none) :disabled (null event) :on :invoke :arg event
        :drop (when (eq role :tab) :move-tab)
        :painter
        (lambda (app x y w h)
          (let ((hover (and event (equal id (a:app-hover app)))))
            (paint-box x y w h (cond ((and hover (equal id (a:app-active app))) (a:ink app :press))
                                     (hover (if (eql base +primary+) #x3975dc (a:ink app :hover)))
                                     (active selected) (t base)) radius)
            (when (and event (not active) (not hover) (eql base +raised+))
              (p:rect *surface* (+ x .5) (+ y .5) (1- w) (1- h) #x39495c radius 1))
            (when (or (and event (equal id (a:app-focus app)))
                      (and hover (eq role :tab) (a:app-active app)))
              (p:rect *surface* (1+ x) (1+ y) (- w 2) (- h 2) +accent+ radius 1))
            (when glyph (paint-icon glyph (+ x padding) (+ y (floor (- h 16) 2)) ink))
            (when (plusp (length text))
              (paint-label text (+ x padding glyph-width) (+ y (floor (- h size 4) 2))
                           (- w padding glyph-width 4) ink size face)))))
       x y))))

(w:defwidget terminal-view pane)
(defmethod a:pointer-shape ((scene workspace-part) node)
  (case (a:widget-role node)
    (:separator (if (> (w:widget-w node) (w:widget-h node)) :ns-resize :ew-resize))
    ((:terminal :input) :text)
    (:scrollbar :pointer)
    (otherwise (call-next-method))))
(defmethod a:widget-role ((node terminal-view)) :terminal)
(defmethod a:accepts-text-p ((node terminal-view)) t)
(defun terminal-id (pane) (format nil "terminal/~A" (getf pane :id)))
(defun terminal (pane x y width height)
  (put (terminal-view :id (terminal-id pane) :pane pane :w width :h height
                      :pointer (when (panel) :none)) x y))

(defun handle-grip (id role title action x y width height vertical)
  (put (a:control :id id :style role :role :separator :title title :pointer (when *inert* :none)
                  :w width :h height :arg action :drag :drag
                  :painter
                  (lambda (app x y w h)
                    (let* ((hot (or (equal id (a:app-hover app)) (equal id (a:app-active app))))
                           (size (if hot 3 1)) (color (if hot +accent+ +edge+)))
                      (if vertical
                          (paint-box (+ x (floor (- w size) 2)) y size h color 2)
                          (paint-box x (+ y (floor (- h size) 2)) w size color 2)))))
       x y))

(defun divider (x y w h vertical col row)
  (handle-grip (control-id :divider (if vertical "x" "y")) :divider "Drag to resize panes"
               (list :divider col row) x y w h vertical))
