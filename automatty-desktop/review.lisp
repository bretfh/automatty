(in-package #:automatty-desktop)

(defun queue-width (width)
  (min 310 (max 218 (floor width 4))))

(defun decision-width (width)
  (floor (- width (queue-width width) 52) 2))

(defun ticket-fits-p (self ticket)
  "Only present a decision when the entire request and every answer fit.
The server also checks the ticket identity and the available cell rectangle."
  (let* ((options (getf ticket :choices))
         (lines (cons (getf ticket :path) (getf ticket :lines)))
         (font (lisp-graphics/ui/runtime:app-surface (ui:host self))))
    (multiple-value-bind (width height) (ui:size self)
      (flet ((fits (line)
               (and (stringp line) (not (find #\Newline line))
                    (< (lisp-graphics/ui/metrics:measure font line :size 16 :face "Sans Bold")
                       (- (decision-width width) 56)))))
        (and options (>= width 900) (>= height 500)
             ;; Keep the compact window in read-only mode. On taller
             ;; displays, allow for every line, option and the submit row.
             (<= (+ 44 26 52 26                 ; toolbar, footer, path and insets
                    (if (and (core:parent self) (failure (core:parent self))) 34 0)
                    26 32 (* 4 10)              ; label, submit and gaps
                    (* 26 (length (getf ticket :lines)))
                    (* 38 (length options)))
                 height)
             (every #'fits lines)
             (every (lambda (it) (fits (getf it :label))) options))))))

(defun ticket-button (ticket choice)
  (let* ((id (getf choice :id)) (serial (getf ticket :serial))
         (selected (eql id (getf ticket :selected))))
    (ui:button (ui:row (list (ui:label (if selected "◉" "○") :width 20 :class "accent")
                             (ui:label (getf choice :label) :width :grow))
                       :height :grow :gap 6 :align :center)
               :accessible-name (getf choice :label) :class (if selected "choice current" "choice")
               :id (format nil "answer/~D/~D" serial id)
               :on-activate :send :value (list :desktop-review serial id)
               :width :grow :height 33)))

(defun transcript (lines)
  (ui:box (loop for line in lines collect
                (ui:label line :class "mono" :height 20 :width :grow))
          :class "transcript" :id "output" :width :grow :height :grow))

(defclass review (section) ()
  (:documentation "The selected request. Only the server supplies possible answers."))

(defun request-lines (ticket)
  (ui:column
   (loop for line in (getf ticket :lines)
         collect (ui:label line :class "request" :height 26 :width :grow))))

(defun send-answer (self)
  (let* ((ticket (data self :review)) (serial (getf ticket :serial)))
    (ui:button "Send answer" :class "primary" :width 128 :height 32
               :id (format nil "send/~D" serial) :disabled (null (getf ticket :selected))
               :on-activate :send :value (list :desktop-review serial :send))))

(defun request-decision (self)
  (let* ((ticket (data self :review))
         (complete (ticket-fits-p self ticket)))
    (ui:column
     (list (ui:label "REQUEST" :class "request-label" :height 24)
           (when complete (request-lines ticket))
           (when complete
             (ui:column (mapcar (lambda (choice) (ticket-button ticket choice))
                                (getf ticket :choices)) :gap 5))
           (ui:row
            (list (ui:button (if complete "Open pane" "Open pane to review the full request")
                             :class "action" :id (if complete "open-request" "review-full")
                             :width (if complete 112 :grow) :height 32 :on-activate :send
                             :value (tool (data self :panel) :open))
                  (when complete (ui:label "" :width :grow))
                  (when complete (send-answer self)))
            :height 32 :align :center))
     :gap 10 :width (decision-width (ui:size self)) :height :grow)))

(defmethod ui:view ((self review))
  (ui:column
   (list (ui:column
          (list (ui:label "PANE OUTPUT" :class "legend" :height 25)
                (transcript (getf (data self :context) :lines)))
          :width :grow :height :grow :class "source-pane")
         (request-decision self))
   :class "desk review-body" :stylesheet (client-styles self) :gap 20 :width :grow :height :grow))

(defun review-view (self)
  (let* ((panel (panel self)) (path (getf panel :path)))
    (ui:column
     (list
      (ui:row
       (list (ui:label (or path "Review") :class "section" :width :grow)
             (ui:button "Esc  Back" :id "back" :class "action" :height 28 :width 86
                        :on-activate :send :value (tool panel :close)))
       :height 51 :class "review-head" :align :center)
      (cond
        ((null path)
         (ui:column
          (list (ui:label (if (plusp (length (getf panel :query)))
                              "No matching requests" "No requests waiting")
                          :class "title" :height 40)
                (ui:button "Return to workspace" :id "return" :on-activate :send
                           :class "primary" :width 202 :value (tool panel :close)))
          :height :grow :align :center :justify :center :gap 12))
        ((or (< (ui:size self) 900) (< (nth-value 1 (ui:size self)) 430))
         (ui:column
          (list (ui:button "Open pane to review" :id "review-full" :on-activate :send
                           :value (tool panel :open) :class "action" :width :grow)
                (transcript (getf (field self :context) :lines)))
          :height :grow))
        (t (part self 'review))))
     :height :grow :width :grow :class "review-detail" :gap 12)))

(defun ticket-row (self item index)
  (let* ((panel (panel self)) (active (= index (getf panel :selected)))
         (subject (getf item :subject))
         (age (nth index (getf (field self :context) :ages))))
    (ui:button
     (ui:column
      (list (ui:row
             (list (ui:label (format nil "~A / ~A" (getf item :session) (getf item :name))
                             :class "hint" :width :grow)
                   (ui:label (or age "") :class "attention"))
             :height 19 :align :center)
            (ui:label subject :class "subhead" :width :grow :height 23))
      :justify :center :height :grow :width :grow)
     :id (format nil "result/~D/~D" (getf panel :serial) index)
     :class (if active "ticket picked" "ticket") :accessible-name subject
     :on-activate :send :value (tool panel :choose index) :width :grow :height 52)))

(defun request-queue (self compact)
  (let* ((panel (panel self)) (items (coerce (getf panel :items) 'vector))
         (count (length items)) (filtering (getf panel :filtering)))
    (ui:column
     (list
      (unless compact
        (ui:row (list (ui:label "Review queue" :class "title")
                      (ui:label (princ-to-string count) :class "attention"))
                :height 34 :gap 20 :align :center))
      (filter-field self "Filter requests")
      (ui:row
       (if filtering
           (list (panel-button panel "Done" :accept :width :grow)
                 (panel-button panel "Clear" :clear :width :grow))
           (list (panel-button panel (if (eq (getf panel :sort) :name) "Sort · Name" "Sort · Oldest")
                               :sort :width :grow)
                 (panel-button panel (if (getf panel :every) "All sessions" "This session")
                               :scope :width 110)))
       :height 30 :align :center :gap 7)
      (when (plusp count)
        (ui:list-view "results" count 56 (lambda (i) (ticket-row self (aref items i) i)) :height :grow)))
     :width (if compact :grow (queue-width (ui:size self)))
     :height (if compact (if (plusp count) 160 92) :grow) :gap 8 :class "queue")))

(defun review-workspace (self)
  (if (< (ui:size self) 670)
      (ui:column (list (request-queue self t) (review-view self)) :height :grow)
      (ui:row (list (request-queue self nil) (review-view self)) :height :grow)))
