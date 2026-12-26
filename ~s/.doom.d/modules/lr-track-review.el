;;; lr-track-review.el --- Time check-in and fast switching -*- lexical-binding: t; -*-

;;; Code:

(require 'lr-track-day)
(require 'transient)

(defcustom lr-track-snooze-seconds 900
  "Seconds to quiet the reminder after pressing z."
  :type 'number :group 'lr-track)

(defcustom lr-track-return-minutes 15
  "Ask about time outside Emacs on return after this many minutes.
Set to nil to disable return questions.  Focus never changes a clock."
  :type '(choice (const :tag "Off" nil) (integer :tag "Minutes"))
  :group 'lr-track)

(defcustom lr-track-review-minutes 30
  "Minutes before the regular running clock reminder becomes visible."
  :type 'integer :group 'lr-track)

(defvar lr-track--away-since nil)
(defvar lr-track--back-at nil)
(defvar lr-track--return-timer nil)
(defvar lr-track--prompt-timer nil)
(defvar lr-track--deferred-prompt nil)
(defvar lr-track--return-review nil
  "Unanswered time on the current clock or open gap.")

(defvar lr-track--summary nil)
(defvar lr-track--header "")
(defvar lr-track--badge "")
(defvar lr-track--modeline-cache "")
(defvar lr-track--modeline-form '(:eval (lr-track--modeline-string)))
(defvar lr-track--checkin-pulse-timer nil)
(defvar lr-track--menu nil)
(defvar lr-track--expiry nil)
(defvar doom-leader-map)
(declare-function evil-define-minor-mode-key "ext:evil")
(declare-function evil-normalize-keymaps "ext:evil")
(declare-function org-agenda-redo "org-agenda" (&optional all))
(defconst lr-track--agenda-buffer "*Org Agenda(f)*")
(defvar-local lr-track--agenda-dirty nil)

(defun lr-track--heading-limit (m)
  "Seconds of the TRACK_MAX on or above the heading at marker M, else 10 h."
  (or (ignore-errors
        (with-current-buffer (marker-buffer m)
          (save-excursion
            (save-restriction
              (widen)
              (goto-char m)
              (lr-track--parse-max (org-entry-get (point) "TRACK_MAX" t))))))
      lr-track--clock-default-max))


(defun lr-track--reason (start now confirmed limit)
  "Return the most useful reason to review START at NOW."
  (let ((day (lr-track--day-start now))
        (last (max start (or confirmed start))))
    (cond ((< last day) 'overnight)
          ((and (>= (- now start) limit) (< (- last start) limit)) 'limit)
          ((>= (- now last) (* 60 lr-track-review-minutes)) 'stale))))

(defun lr-track--gap-due-p (row)
  "Keep an explicitly unfinished gap visible even below ten minutes."
  (and row (or (equal (plist-get row :from) (plist-get lr-track--state :remainder))
               (>= (- (plist-get row :to) (plist-get row :from)) 600))))

(defun lr-track--clock-id ()
  "Match the specific running heading and start across a menu or picker."
  (when (lr-track--clocking-p)
    (list (copy-marker org-clock-hd-marker) (float-time org-clock-start-time)
          (lr-track--clock-task))))

(defun lr-track--check-id (id)
  (when (lr-track--clocking-p) (lr-track--sync-running-start))
  (unless (equal id (lr-track--clock-id))
    (user-error "Clock changed. Open the menu again")))

(defun lr-track--restart ()
  "Return a saved clock only if it still needs review."
  (let ((saved (plist-get lr-track--state :running))
        (since (plist-get lr-track--state :review-since)))
    (and (not (lr-track--clocking-p)) saved
         (or (not since) (> (plist-get saved :at) since)
             (>= (or (plist-get saved :start) 0) since))
         saved)))

(defun lr-track--boundary ()
  "Earliest minute to consider after the last clock or a fresh start."
  (let ((end (or (plist-get (lr-track--restart) :at) lr-track--last-clock-end))
        (since (plist-get lr-track--state :review-since)))
    (if end (max (lr-track--ask-minute end) (or since 0)) since)))

(defun lr-track--cache-gaps (now id gaps)
  "Keep unfinished time bounded even after another quick switch."
  (let* ((first (plist-get (seq-find #'lr-track--gap-due-p gaps) :from))
         (old (plist-get lr-track--state :remainder))
         (rest (and old (seq-some (lambda (r) (= old (plist-get r :from))) gaps) old)))
    (setq lr-track--summary (list :at now :gaps gaps :id id))
    (unless (and (equal first (plist-get lr-track--state :pending-from)) (equal old rest))
      (lr-track--state-put :pending-from first :remainder rest))))

(defun lr-track--recovery-review (saved row now)
  "Offer the unconfirmed tail of ROW together with the empty time after it.
Do not infer time worked after the last save.  Stop at any other clock."
  (let* ((end (plist-get row :to))
         (start (plist-get row :from))
         (floor (max start (or (plist-get lr-track--state :review-since) 0)
                     (lr-track--ask-minute (or (plist-get lr-track--state :confirmed) 0))))
         (pending (plist-get lr-track--state :review-from))
         (from (max floor (min end (or pending floor))))
         (to now))
    (when (and (< from now) (<= from end now)
               (or (plist-get row :open) (< from end)))
      (dolist (other (lr-track-day-records from now))
        (unless (and (= (plist-get other :from) start)
                     (= (plist-get other :pos) (marker-position (plist-get row :pos)))
                     (file-equal-p (plist-get other :file) (plist-get saved :file)))
          (setq to (min to (plist-get other :from)))))
      (when (and (< from to) (<= end to))
        (list :from from :to to :id nil :recovery row :saved saved)))))

(defun lr-track--reconcile-interruption (now)
  "Recheck the saved heading before proposing an interrupted interval."
  (when (plist-get lr-track--return-review :recovery)
    (setq lr-track--return-review nil))
  (when-let* ((saved (lr-track--restart))
              (row (lr-track--interrupted-line saved)))
    (let ((end (plist-get row :to)))
      (unless (= end (plist-get saved :at))
        (setq saved (plist-put (copy-sequence saved) :at end))
        (lr-track--state-put :running saved))
      (setq lr-track--return-review (lr-track--recovery-review saved row now)))))

(defun lr-track--scan ()
  "Find actual holes back to the earliest pending stop, including today."
  (let* ((now (lr-track--ask-minute (float-time)))
         (day (lr-track--day-start now))
         (_ (lr-track--reconcile-interruption now))
         (boundary (lr-track--boundary))
         (base (max (or (plist-get lr-track--state :review-since) 0)
                    (min day (or (plist-get lr-track--state :pending-from) day)
                         (or boundary day))))
         (rows (and (< base now)
                    (lr-track-day-partition (lr-track-day-records base now) base now)))
         (gaps (seq-filter (lambda (r) (eq (plist-get r :kind) 'gap)) rows)))
    ;; A same-minute cancellation need not leave a clock line.  Keep the
    ;; actual stop as the dividing point for the next question.
    (when (and boundary (not (lr-track--clocking-p))
               (or (lr-track--restart)
                   (>= (or (plist-get lr-track--state :pending-from) boundary) boundary)))
      (setq gaps
            (cl-loop for gap in gaps
                     for a = (plist-get gap :from) for b = (plist-get gap :to)
                     if (< a boundary b)
                     append (list (list :kind 'gap :from a :to boundary :before-stop t)
                                  (list :kind 'gap :from boundary :to b))
                     else collect gap)))
    (lr-track--cache-gaps now (lr-track--clock-id) gaps)))

(defun lr-track--gaps (now id)
  "Advance the cached open gap to NOW without reading files on a tick."
  (let* ((scanned (plist-get lr-track--summary :at))
         (gaps (plist-get lr-track--summary :gaps))
         (end (lr-track--boundary))
         (last (car (last gaps)))
         (from (cond ((and scanned (not (plist-get lr-track--summary :id))
                           (equal scanned (plist-get last :to)))
                      (setq gaps (butlast gaps))
                      (plist-get last :from))
                     ((and end (or (null scanned) (>= end scanned))) end)))
         (to (if id (lr-track--ask-minute (cadr id)) now)))
    (if (and from (< from to))
        (append gaps (list (list :kind 'gap :from from :to to)))
      gaps)))

(defun lr-track--context ()
  "Summarize the clock and the next useful decision without opening files."
  (let* ((now (lr-track--ask-minute (float-time)))
         (day (lr-track--day-start now))
         (id (lr-track--clock-id))
         (start (and id (lr-track--ask-minute (cadr id))))
         (since (plist-get lr-track--state :review-since))
         (review (and (equal id (plist-get lr-track--return-review :id))
                      lr-track--return-review))
         (restart (lr-track--restart))
         (reason (and id (lr-track--reason (max start (or since 0)) now
                                           (plist-get lr-track--state :confirmed)
                                           (lr-track--heading-limit (car id)))))
         (gaps (lr-track--gaps now id))
         (due (seq-filter #'lr-track--gap-due-p gaps))
         (gap (or (and restart (seq-find (lambda (r) (= (plist-get r :to) now)) gaps))
                  (seq-find (lambda (r) (not (plist-get r :before-stop))) due)
                  (car due) (car (last gaps))))
         (missing (cl-loop for r in gaps sum
                           (max 0 (- (plist-get r :to) (max day (plist-get r :from))))))
         (quiet (plist-get lr-track--state :snooze)))
    (list :now now :id id :reason reason :restart restart :gap gap :count (length gaps)
          :return review :missing missing :due (or review reason restart due)
          :quiet (and quiet (> quiet (float-time)) quiet)
          :title (cond
                  (id (format "%s   since %s   %s%s"
                              (lr-track--ask-name (truncate-string-to-width (or (nth 2 id) "Clock") 36 nil nil "..."))
                              (if (< start day) (lr-track--date-time start) (lr-track--ts-hm start))
                              (lr-track--ask-dur (- now start))
                              (pcase reason ('limit "   Past limit") ('overnight "   Overnight")
                                     ('stale "   Check duration") (_ ""))))
                  (restart (format "%s   last saved %s   No clock running"
                                   (or (plist-get restart :task) "Last clock")
                                   (lr-track--date-time (plist-get restart :at))))
                  ((and since (equal since (lr-track--boundary)))
                   (format "No clock running   Reviewing from %s" (lr-track--date-time since)))
                  ((lr-track--boundary)
                   (format "Stopped %s   %s ago" (lr-track--ts-hm (lr-track--boundary))
                           (lr-track--ask-dur (- now (lr-track--boundary)))))
                  (t "No clock running")))))

(defun lr-track--stop-checkin-pulse ()
  (when (timerp lr-track--checkin-pulse-timer) (cancel-timer lr-track--checkin-pulse-timer))
  (setq lr-track--checkin-pulse-timer nil))

(defun lr-track--pulse-checkin ()
  "Only redraw the short warning.  Never scan Org from a pulse."
  (if (and lr-track-mode lr-track--checkin-pulse-timer)
      (progn
        (setq lr-track--modeline-cache
              (propertize lr-track--badge 'face
                          (if (eq (get-text-property 0 'face lr-track--modeline-cache)
                                  'lr-track-checkin-alert)
                              'lr-track-checkin-alert-dim 'lr-track-checkin-alert)))
        (force-mode-line-update t))
    (lr-track--stop-checkin-pulse)))

(defun lr-track--modeline-string () lr-track--modeline-cache)

(defun lr-track--refresh ()
  (let* ((ctx (lr-track--context)) (gap (plist-get ctx :gap))
         (quiet (plist-get ctx :quiet))
         (unsaved (and (plist-get ctx :id) (marker-buffer org-clock-marker)
                       (buffer-local-value 'lr-track--clock-save-error (marker-buffer org-clock-marker))))
         (urgent (or unsaved lr-track--state-error (and (plist-get ctx :due) (not quiet))))
         (reason (pcase (plist-get ctx :reason)
                   ((guard unsaved) "Clock unsaved")
                   ((guard lr-track--state-error) "Reminder state unsaved")
                   ((guard (plist-get ctx :return)) "Review away time")
                   ('overnight "Overnight") ('limit "Past limit")
                   ('stale "Review clock")
                   (_ (cond ((plist-get ctx :restart) "Clock interrupted")
                            (gap (concat (lr-track--ask-dur (- (plist-get gap :to)
                                                             (plist-get gap :from))) " unlogged"))
                            (t "Start clock"))))))
    (setq lr-track--header
          (format "  %s    %s unlogged %s    y Time"
                  (plist-get ctx :title) (lr-track--ask-dur (plist-get ctx :missing))
                  (let ((since (plist-get lr-track--state :review-since)))
                    (if (and since (> since (lr-track--day-start (plist-get ctx :now))))
                        (concat "since " (lr-track--ts-hm since)) "today"))))
    (if urgent
        (progn
          (setq lr-track--badge (format " ! %s   SPC d j " reason)
                lr-track--modeline-cache (propertize lr-track--badge 'face 'lr-track-checkin-alert))
          (unless lr-track--checkin-pulse-timer
            (setq lr-track--checkin-pulse-timer (run-with-timer 0.8 0.8 #'lr-track--pulse-checkin))))
      (lr-track--stop-checkin-pulse)
      (setq lr-track--modeline-cache
            (cond (quiet (format " Time muted to %s " (lr-track--ts-hm quiet)))
                  ((not (plist-get ctx :id)) " No clock   SPC d i ")
                  (t ""))))
    (force-mode-line-update t)))

(defun lr-track--remember-start ()
  "Freeze open gaps at clock-in.  No file discovery on the switch path."
  (let* ((id (lr-track--clock-id)) (now (lr-track--ask-minute (float-time))))
    (lr-track--cache-gaps now id (lr-track--gaps now id))))

(defun lr-track--after-edit (kind)
  "Full reconciliation is reserved for corrections, stops and undo."
  (lr-track--agenda-changed)
  (lr-track--cancel-prompt)
  (let ((review lr-track--return-review))
    (setq lr-track--return-review nil)
    (when lr-track-mode
      (condition-case err
          (progn
            (if (eq kind 'start) (lr-track--remember-start) (lr-track--scan))
            ;; An edit elsewhere must not dismiss this clock or an intact gap.
            (when (and review (not (plist-get review :recovery))
                       (not lr-track--return-review)
                       (equal (plist-get review :id) (lr-track--clock-id))
                       (or (plist-get review :id)
                           (seq-some (lambda (r)
                                       (<= (plist-get r :from) (plist-get review :from)
                                           (plist-get review :to) (plist-get r :to)))
                                     (plist-get lr-track--summary :gaps))))
              (setq lr-track--return-review review))
            (lr-track--refresh))
        (error (lr-track--log 'review err))))))

(defun lr-track--resume (ctx)
  "Resume a saved task only across a still empty, explicitly named gap."
  (let* ((running (plist-get ctx :restart))
         (file (plist-get running :file)) (path (plist-get running :olp))
         (from (lr-track--ask-minute (plist-get running :at)))
         (now (lr-track--ask-minute (float-time)))
         (marker (and path file (file-readable-p file)
                      (ignore-errors (org-find-olp (cons file path)))))
         (target (and marker (lr-track--target marker))))
    (unless (and target (equal running (plist-get lr-track--state :running)))
      (user-error "Saved task changed. Press SPC d i to choose it again"))
    (when (> from now) (user-error "Saved clock is in the future. Check SPC d v"))
    (when (< from now) (lr-track--validate-gap from now))
    (lr-track--check-id nil)
    (lr-track--execute-plan
     (list (list :start target from "resumed" "resumed from saved end"))
     (format "Resumed %s from %s" (plist-get target :name) (lr-track--date-time from)))))

(defun lr-track--switch (target id)
  "Start TARGET at the time of the choice, provided ID still matches."
  (lr-track--check-id id)
  (let* ((checked (lr-track--target-checked target t))
         (now (lr-track--ask-minute (float-time)))
         (name (plist-get checked :name)))
    (when (and id (equal (car id) (plist-get checked :marker)))
      (user-error "%s is already running" name))
    (when (and id (< now (lr-track--ask-minute (cadr id))))
      (user-error "The running clock starts in the future. Check its timestamp"))
    (lr-track--execute-plan
     (append (and id (list (list :end-at now)))
             (list (list :start checked now "now" "started now")))
     (format "Started %s at %s" name (lr-track--ts-hm now)))))

(defun lr-track-clock-in ()
  "Search tasks and activities.  Leave any earlier gap for later."
  (interactive)
  (let* ((id (lr-track--clock-id))
         (target (let ((org-clock-history (remove (car id) org-clock-history)))
                   (lr-track--choose (if id "Switch now   Task or new activity  "
                                       "Start now   Task or new activity  ")))))
    (when target (lr-track--switch target id))))

(defun lr-track-back ()
  "Return to the previous distinct task immediately."
  (interactive)
  (let* ((id (lr-track--clock-id)) (target (car (lr-track--recent (car id)))))
    (if target (lr-track--switch target id) (lr-track-clock-in))))

(defun lr-track-stop (&optional earlier)
  "Stop now, or with EARLIER choose a previous end on the time scale."
  (interactive "P")
  (let* ((id (or (lr-track--clock-id) (user-error "No clock running")))
         (start (lr-track--ask-minute (cadr id)))
         (now (lr-track--ask-minute (float-time)))
         (end (if earlier
                  (and (< start now)
                       (lr-track--read-clock-end start (nth 2 id) "keep running"))
                now)))
    (when end
      (lr-track--check-id id)
      (setq end (lr-track--ask-minute end))
      (when (< end start) (user-error "The clock starts in the future"))
      (lr-track--execute-plan (list (list :end-at end))
                              (if (= start end) "Stopped within a minute. No time added"
                                (format "Stopped %s at %s" (nth 2 id) (lr-track--ts-hm end))))
      (when lr-track-mode (lr-track--open 'stopped)))))

;;;; Returning to Emacs

(defun lr-track--focus-state ()
  "Return t if any Emacs frame has focus, nil for a known loss, else unknown."
  (let ((state 'unknown))
    (catch 'focused
      (dolist (frame (frame-list))
        (pcase (frame-focus-state frame)
          ('t (throw 'focused t))
          ('nil (unless (frame-parent frame) (setq state nil)))))
      state)))

(defun lr-track--cancel-return-timer ()
  (when (timerp lr-track--return-timer)
    (cancel-timer lr-track--return-timer))
  (setq lr-track--return-timer nil))

(defun lr-track--reset-return ()
  (lr-track--cancel-return-timer)
  (setq lr-track--away-since nil lr-track--back-at nil lr-track--return-review nil))

(defun lr-track--focus-change ()
  "Remember only the current departure and return.  Never prompt in a focus hook."
  (when (and lr-track-mode lr-track--deferred-prompt (not lr-track--prompt-timer)
             (eq (lr-track--focus-state) t))
    (setq lr-track--prompt-timer
          (run-with-timer 1 nil #'lr-track--prompt lr-track--deferred-prompt)))
  (if (not (and lr-track-mode lr-track-return-minutes))
      (progn (lr-track--cancel-return-timer)
             (setq lr-track--away-since nil lr-track--back-at nil))
    (pcase (lr-track--focus-state)
      ('nil
       ;; A pass through Emacs on the way to another app is still one absence.
       (lr-track--cancel-return-timer)
       (setq lr-track--back-at nil)
       (unless lr-track--away-since (setq lr-track--away-since (float-time))))
      ('t
       (when (and lr-track--away-since (not lr-track--back-at))
         (setq lr-track--back-at (float-time)
               lr-track--return-timer (run-with-timer 0.8 nil #'lr-track--show-return)))))))

(defun lr-track--clock-floor (id)
  "First minute on ID still available after a fresh start."
  (lr-track--ask-minute (max (cadr id) (or (plist-get lr-track--state :review-since) 0))))

(defun lr-track--review-range (id from to)
  (when (< from to)
    (list :from from :to to :id id :target (and id (lr-track--target (car id))))))

(defun lr-track--unconfirmed (id)
  "First minute after the last explicit confirmation on clock ID."
  (max (lr-track--clock-floor id)
       (lr-track--ask-minute (or (plist-get lr-track--state :confirmed) 0))))

(defun lr-track--overdue-before-leaving-p (id left)
  "Was ID already overdue before this trip began?"
  (>= (- left (lr-track--unconfirmed id)) (* 60 lr-track-review-minutes)))

(defun lr-track--prepare-return (left back)
  "Carry unresolved minutes forward.  LEFT and BACK only suggest a range.
A due clock needs review from its last confirmation.  An open gap extends
back to its actual start.  Never span a separate recorded interval."
  (or (and (lr-track--restart)
           (lr-track--reconcile-interruption (lr-track--ask-minute back)))
      (lr-track--prepare-range left back)))

(defun lr-track--prepare-range (left back)
  "Build a review for a live clock or a gap ending at BACK."
  (let* ((id (lr-track--clock-id))
         (to (lr-track--ask-minute back))
         (old (or (and (equal id (plist-get lr-track--return-review :id))
                       (plist-get lr-track--return-review :from))
                  (and id (plist-get lr-track--state :review-from))))
         (floor (if id (lr-track--unconfirmed id)
                  (or (plist-get lr-track--state :review-since) 0)))
         (due (and id (lr-track--overdue-before-leaving-p id left)))
         (last (unless id (car (last (lr-track--gaps to nil)))))
         (open (and last (= to (plist-get last :to)) (plist-get last :from)))
         (from (lr-track--ask-minute
                (max floor (cond (open open) (old old) (due floor) (t left)))))
         (pending (plist-get lr-track--state :pending-from)))
    (when (< from to)
      ;; Retain the oldest gap across the day boundary and a restart.
      (when (and (not id) (or (not pending) (< from pending)))
        (lr-track--state-put :pending-from from))
      (when (and id (not (equal from (plist-get lr-track--state :review-from))))
        (lr-track--state-put :review-from from :running (lr-track--running-info)))
      (setq lr-track--return-review (lr-track--review-range id from to)))))

(defun lr-track--return-due-p ()
  (and lr-track-return-minutes lr-track--away-since lr-track--back-at
       (>= (float-time) (or (plist-get lr-track--state :snooze) 0))
       (let ((away (- lr-track--back-at lr-track--away-since)))
         (or (>= away (* 60 lr-track-return-minutes))
             ;; A short trip can revisit a question that was already due.
             (and (>= away 60)
                  (let ((id (lr-track--clock-id)))
                    (or (and lr-track--return-review
                             (equal id (plist-get lr-track--return-review :id)))
                        (if id (lr-track--overdue-before-leaving-p id lr-track--away-since)
                          (seq-some #'lr-track--gap-due-p
                                    (lr-track--gaps (lr-track--ask-minute lr-track--away-since)
                                                    nil))))))))))

(defun lr-track--take-return ()
  "Consume a settled return once, including when the agenda opens first."
  (when (and lr-track--away-since lr-track--back-at)
    (let ((left lr-track--away-since) (back lr-track--back-at)
          (due (lr-track--return-due-p)))
      (lr-track--cancel-return-timer)
      (setq lr-track--away-since nil lr-track--back-at nil)
      (when due (lr-track--prepare-return left back)))))

(defun lr-track--return-busy-p ()
  "Do not interrupt a minibuffer, key sequence, draft or another menu."
  (or (active-minibuffer-window) transient--prefix transient--exitp
      (and (not noninteractive)
           (or (> (length (this-command-keys-vector)) 0)
               (not (eq (current-buffer) (window-buffer (selected-window))))
               overriding-terminal-local-map))
      executing-kbd-macro defining-kbd-macro prefix-arg current-prefix-arg
      (bound-and-true-p isearch-mode) (lr-track--clock-stood-in-p)
      (derived-mode-p 'lr-track-paint-mode)
      (input-pending-p)))

(defun lr-track--show-return ()
  "Show one check-in on a settled return.  Defer while Emacs is busy."
  (lr-track--cancel-return-timer)
  (when (and lr-track-mode lr-track--away-since lr-track--back-at)
    (condition-case err
        (cond
         ((not (eq (lr-track--focus-state) t)) (setq lr-track--back-at nil))
         ;; Replace our own stale popup when the user left it unanswered.
         ((and (lr-track--return-due-p) transient--prefix
               (eq (oref transient--prefix command) 'lr-track-menu)
               (not (active-minibuffer-window)) (not (input-pending-p)))
          (lr-track--dismiss)
          (lr-track--show-return))
         ((and (lr-track--return-due-p) (lr-track--return-busy-p))
          (setq lr-track--return-timer (run-with-timer 1 nil #'lr-track--show-return)))
         ((lr-track--take-return) (lr-track--open-now 'return)))
      (error (lr-track--log 'return err)))))

(defun lr-track--check-return (review)
  "Reject a stale question or a change made during selection."
  (unless (and review (eq review lr-track--return-review))
    (user-error "This interval changed. Open the time menu again"))
  (lr-track--check-id (plist-get review :id)))

(defun lr-track--confirm (&optional through)
  "Acknowledge the current clock THROUGH a chosen minute or the present."
  (lr-track--cancel-prompt)
  (setq lr-track--return-review nil)
  (lr-track--state-put :confirmed (or through (float-time)) :review-from nil)
  (lr-track--refresh)
  (lr-track--ask-say "Clock kept running")
  t)

(defun lr-track--check-recovery (review now)
  "Recheck both the original clock and all other records before an answer."
  (lr-track--check-return review)
  (let* ((saved (plist-get review :saved))
         (row (and saved (lr-track--interrupted-line saved)))
         (fresh (and row (equal row (plist-get review :recovery))
                     (equal saved (lr-track--restart))
                     (lr-track--recovery-review saved row now))))
    (unless (and fresh (= (plist-get review :from) (plist-get fresh :from))
                 (<= (plist-get review :to) (plist-get fresh :to)))
      (user-error "Saved interval changed. Check SPC d v"))
    row))

(defun lr-track--keep-saved (review)
  "Accept only the displayed saved clock.  Leave later time unanswered."
  (let* ((now (lr-track--ask-minute (float-time)))
         (row (lr-track--check-recovery review now))
         (end (plist-get row :to)))
    (when (plist-get row :open) (user-error "The saved clock has no end"))
    (setq lr-track--return-review nil)
    (lr-track--state-put :confirmed end :review-from nil)
    (lr-track--scan)
    (lr-track--refresh)
    (when (< end now)
      (lr-track--cancel-prompt)
      (setq lr-track--prompt-timer (run-with-timer 0.2 nil #'lr-track--prompt 'followup)))))

(defun lr-track--answer-return (review segments after)
  "Assign REVIEW to SEGMENTS as one reversible edit.
AFTER is `continue' to keep the final choice running, or `resume' to
restore the clock that was running at return, if any.  With `duration'
accept a prefix and keep the rest pending."
  (lr-track--check-return review)
  (let* ((id (plist-get review :id))
         (recovery (plist-get review :recovery))
         (from (plist-get review :from)) (to (plist-get review :to))
         (now (lr-track--ask-minute (float-time)))
         (cursor from)
         (current (plist-get review :target))
         (last (car (last segments)))
         (next (if (eq after 'continue) (nth 2 last) current))
         resume-at (end from))
    (unless (and (<= to now) (or (not id) (and current (lr-track--target-checked current))))
      (user-error "Clock or time changed. Check the day first"))
    (pcase-dolist (`(,a ,b ,target) segments)
      (unless (and (= a cursor) (< a b) (<= b to))
        (user-error "The interval changed. Reopen the time menu"))
      (lr-track--target-checked target t)
      (setq cursor b))
    (unless (and segments (or (= cursor to) (eq after 'duration)))
      (user-error "Label the entire interval first"))
    (setq resume-at cursor)
    (if recovery
        (lr-track--check-recovery review now)
      (when (seq-some (lambda (r) (not (and id (plist-get r :running))))
                      (lr-track-day-records from (if next now to)))
        (user-error "Another clock covers this interval. Check SPC d v")))
    (lr-track--check-return review)
    ;; Keep an unchanged leading or trailing segment on its existing clock.
    (when (and current (equal (plist-get (nth 2 (car segments)) :marker) (car id)))
      (setq end (cadar segments) segments (cdr segments)))
    (if (null segments)
        (lr-track--confirm cursor)
      (when (and next (or (eq after 'continue)
                          (equal (plist-get (nth 2 last) :marker) (car id))))
        (setq resume-at (car last) segments (butlast segments)))
      (let ((ops (append (when recovery
                           (list (list :recover (plist-get recovery :target) recovery from cursor)))
                         (and id (list (list :end-at end)))
                         (lr-track--segment-ops segments)
                         (and next (list (list :start next resume-at "since"
                                               (format "started at %s" (lr-track--ts-hm resume-at))))))))
        (lr-track--execute-plan
         ops (format "Logged %s%s" (lr-track--range from cursor)
                     (if next (concat "   Running " (plist-get next :name)) "")))
        (when next
          (lr-track--state-put :confirmed (if (eq after 'continue) (float-time) cursor)))))
    (when (< cursor to)
      (cond ((lr-track--clocking-p) (lr-track--state-put :review-from cursor))
            ((not (lr-track--restart)) (lr-track--keep-remainder cursor to))))
    (if (and recovery (< cursor (plist-get recovery :to)))
        (when lr-track--return-review
          (setf (plist-get lr-track--return-review :to)
                (min to (plist-get lr-track--return-review :to))))
      (setq lr-track--return-review (lr-track--review-range (lr-track--clock-id) cursor to)))
    (lr-track--refresh)
    t))

(defun lr-track--keep-remainder (from to)
  "Keep even a few unfinished minutes due through restart and rollover."
  (when (< (- to from) 600)
    (let ((first (or (plist-get lr-track--state :pending-from) from)))
      (lr-track--state-put :remainder from :pending-from (min first from))
      (lr-track--refresh))))

(defun lr-track--duration (range &optional time-first)
  "Assign RANGE one activity at a time, keeping each accepted duration.
With TIME-FIRST, pick a length on the timeline before choosing the task.
A gap never changes the active clock.  On a running clock, resume it at
the chosen boundary and leave any remaining time ready for review."
  (let ((cursor (plist-get range :from)) (to (plist-get range :to))
        (gap (eq (plist-get range :kind) 'gap))
        (id (lr-track--clock-id)) done)
    (unwind-protect
        (catch 'finish
          (lr-track--tl-begin cursor to)
          (while (< cursor to)
            (unless gap (lr-track--check-return range))
            (let* ((ordered (reverse done))
                   (left (lr-track--ask-dur (- to cursor)))
                   (until
                    (when time-first
                      (lr-track--read-until cursor to ordered
                                            (concat "From " (lr-track--ts-hm cursor))
                                            (min to (+ cursor 1800)) nil 'amount)))
                   (target
                    (if until
                        (lr-track--choose
                         (format "Log %s%s   Activity  " (lr-track--range cursor until)
                                 (if (and id (not gap)) " then resume" "")))
                      (lr-track--tl-update cursor ordered nil)
                      (lr-track--choose
                       (format "%s left from %s   Activity  " left (lr-track--ts-hm cursor))))))
              (unless target (throw 'finish nil))
              (let* ((name (plist-get target :name))
                     (end (lr-track--ask-minute
                           (or until (lr-track--read-until cursor to ordered name to
                                                           (concat "save " left) t))))
                     (segments (list (list cursor end target))))
                (lr-track--check-id id)
                (if gap
                    (lr-track--log-segments segments)
                  (lr-track--answer-return range segments 'duration)
                  (setq range lr-track--return-review id (lr-track--clock-id)))
                (when (and gap (< end to)) (lr-track--keep-remainder end to))
                (push (list name cursor end) done)
                (setq cursor end))))
          t)
      (lr-track--tl-end))))

(defun lr-track--log-whole-return (review)
  "Explicitly assign the entire displayed interval and resume any live clock."
  (lr-track--check-return review)
  (let* ((from (plist-get review :from)) (to (plist-get review :to))
         (target (lr-track--choose
                  (format "Log %s%s   Task or new activity  " (lr-track--range from to)
                          (if-let* ((current (plist-get review :target)))
                              (concat " then resume " (lr-track--short-name current)) "")))))
    (when target (lr-track--answer-return review (list (list from to target)) 'resume))))

(defun lr-track--other-gap (ctx)
  "Return the first gap separate from the current question."
  (let ((gap (plist-get ctx :gap)) (r (plist-get ctx :return)))
    (and gap r (<= (plist-get gap :to) (plist-get r :from)) gap)))

(defun lr-track--menu-title ()
  (if-let* ((review (plist-get lr-track--menu :return)))
      (concat (propertize (if (plist-get review :recovery)
                              "Review interrupted clock   " "What were you doing?   ") 'face 'warning)
              (lr-track--range (plist-get review :from) (plist-get review :to))
              "\n" (plist-get lr-track--menu :title)
              (when-let* ((gap (lr-track--other-gap lr-track--menu)))
                (concat "\nUnlogged   " (lr-track--range (plist-get gap :from) (plist-get gap :to)))))
    (lr-track--regular-title)))

(defun lr-track--regular-title ()
  (let ((gap (plist-get lr-track--menu :gap)))
    (concat (plist-get lr-track--menu :title)
            (when (and (not (plist-get lr-track--menu :id)) (not gap)) "   What next?")
            (when gap
              (concat "\n" (propertize
                            (format "Unlogged   %s%s"
                                    (lr-track--range (plist-get gap :from) (plist-get gap :to))
                                    (if (> (plist-get lr-track--menu :count) 1)
                                        (format "    %d gaps" (plist-get lr-track--menu :count)) ""))
                            'face 'warning))))))

(defun lr-track--return-actions (ctx)
  "Offer the displayed interval with the same keys in both menus."
  (let ((id (plist-get ctx :id)))
    (list '("d" "Activity then duration..." duration)
          (list "l" (cond (id "Log all then resume...")
                          ((plist-get (plist-get ctx :return) :recovery) "Replace all as one...")
                          (t "Log all as one...")) 'log-return)
          (if id '("y" "Keep running" confirm) '("i" "Start now..." start))
          '("s" "Split time..." split-return))))

(defun lr-track--actions (ctx)
  "Prefix automatic answers with C-c so typing never edits a clock."
  (let* ((auto (plist-get ctx :auto)) (id (plist-get ctx :id))
         (review (plist-get ctx :return)) (gap (plist-get ctx :gap))
         (prev (plist-get ctx :prev)) (restart (plist-get ctx :restart))
         (reason (plist-get ctx :reason))
         (recovery (plist-get review :recovery))
         (clock-first (and id reason (not review)))
         (start (list "i" (if id "Switch now" "Start now") 'start))
         (log '("l" "Log whole gap" fill)) (split '("s" "Split gap" split))
         (earlier '("e" "Stop earlier..." earlier)) (confirm '("y" "Keep running" confirm))
         (day '("v" "View day" day))
         (quiet (list "z" (concat "Quiet " (lr-track--ask-dur lr-track-snooze-seconds)) 'quiet))
         (answers (and review
                       (append (lr-track--return-actions ctx)
                               (when (and recovery (not (plist-get recovery :open)))
                                 (list (list "k" (format "Keep saved through %s"
                                                         (lr-track--ts-hm (plist-get recovery :to)))
                                             'keep-saved))))))
         (first (and (numberp (cadr id)) (lr-track--clock-floor id)))
         (duration (when (not review)
                     (cond ((and gap (not clock-first)) '("d" "Activity then duration..." duration))
                           ((and first (< (lr-track--unconfirmed id) (plist-get ctx :now)))
                            (list "d" (format "Duration from %s..."
                                              (lr-track--ts-hm (lr-track--unconfirmed id)))
                                  'clock-duration)))))
         (amount (and (or review duration)
                      (list "a" "Duration then activity..."
                            (if (or review (and gap (not clock-first))) 'amount 'clock-amount))))
         (whole (and first (< first (or (plist-get review :from)
                                         (and (not gap) (lr-track--unconfirmed id))
                                         (plist-get ctx :now)))
                     (list "w" (format "Full clock from %s (%s)..."
                                       (lr-track--ts-hm first)
                                       (lr-track--ask-dur (- (plist-get ctx :now) first)))
                           'whole-clock)))
         (other (and (or (and clock-first gap) (lr-track--other-gap ctx))
                     '("o" "Earlier gap..." earlier-gap))))
    (if auto
        (append
         (mapcar (lambda (a) (cons (concat "C-c " (car a)) (cdr a)))
                 (append (and amount (list amount))
                         (or answers (list start (cond (reason earlier) (gap log) (t day))
                                           (cond (reason confirm) (gap split) (t quiet))))
                         (delq nil (list duration whole other))))
         (list (if (eq auto 'agenda) '("y" "Time menu" more)
                 '("C-c j" "More   SPC d j" more))))
      (append
       (and amount (list amount))
       answers
       (delq nil
             (list (and (or id (not review)) start)
                   (and prev (list "b" (concat (if id "Back to " "Start ")
                                               (lr-track--short-name prev 20)) 'back))
                   (and (or (not review) (and recovery (not (plist-get recovery :open))))
                        restart (plist-get restart :olp) gap
                        (= (plist-get gap :from) (lr-track--ask-minute (plist-get restart :at)))
                        (= (plist-get gap :to) (plist-get ctx :now))
                        (<= (plist-get restart :at) (plist-get ctx :now))
                        (list "r" (format "Resume from %s"
                                          (lr-track--ts-hm (plist-get restart :at))) 'resume))
                   (and id '("x" "Stop now" stop))
                   (and id (< (lr-track--ask-minute (cadr id)) (plist-get ctx :now)) earlier)
                   (and (not review) reason confirm)
                   duration whole other
                   (and (not review) gap log)
                   (and (not review) gap split)
                   day
                   (and lr-track--undo-stack '("u" "Undo last edit" undo))
                   (and (plist-get ctx :due) quiet)
                   '("q" "Close" close)))))))

(defun lr-track--suffixes (items)
  (transient-parse-suffixes
   'lr-track-menu
   (mapcar (lambda (a) (list (car a) (cadr a) 'lr-track--dispatch)) items)))

(defun lr-track--left (_)
  (lr-track--suffixes
   (seq-filter (lambda (a) (memq (nth 2 a) '(start back resume stop earlier confirm)))
               (plist-get lr-track--menu :actions))))

(defun lr-track--right (_)
  (lr-track--suffixes
   (seq-remove (lambda (a) (memq (nth 2 a) '(start back resume stop earlier confirm)))
               (plist-get lr-track--menu :actions))))

(defconst lr-track--arabic-ctrl-c (event-convert-list '(control #x624))
  "Physical C-c when the keyboard sends the Arabic PC letter with Control.")

(defun lr-track--aliases (_)
  "Support Arabic PC letters whether Control produces a Latin or Arabic prefix."
  (let (keys)
    (dolist (a (plist-get lr-track--menu :actions))
      (let* ((key (car a)) (prefix (substring key 0 -1)))
        (dolist (pair lr-track--pc)
          (when (= (aref key (length prefix)) (car pair))
            (push (list (concat prefix (string (cdr pair))) "") keys)
            (when (equal prefix "C-c ")
              (push (list (key-description (vector lr-track--arabic-ctrl-c (cdr pair))) "")
                    keys))))))
    (unless (plist-get lr-track--menu :auto)
      (push '("RET" "") keys))
    (lr-track--suffixes keys)))

(transient-define-prefix lr-track-menu ()
  "Time"
  :transient-non-suffix 'leave
  :transient-switch-frame 'leave
  [:description lr-track--menu-title
   ["Now" :class transient-column :setup-children lr-track--left]
   ["Review" :class transient-column :setup-children lr-track--right]]
  [:class transient-column :hide (lambda () t) :setup-children lr-track--aliases])

(defun lr-track--dispatch ()
  "Use the frozen choice, or pass through when the originating window changed."
  (interactive)
  (let* ((ctx lr-track--menu) (id (plist-get ctx :id)) (gap (plist-get ctx :gap))
         (review (plist-get ctx :return))
         (key (if (mouse-event-p last-command-event)
                  (oref (transient-suffix-object) key)
                (concat (when (length= (this-single-command-keys) 2) "C-c ")
                        (key-description (vector (lr-track--latin last-command-event))))))
         (action (nth 2 (assoc key (plist-get ctx :actions)))))
    (if (or (not (eq (selected-window) (plist-get ctx :window)))
            (not (eq (current-buffer) (plist-get ctx :buffer))))
        (setq unread-command-events (cons last-command-event unread-command-events))
      (unless (memq action '(nil close more day quiet))
        (lr-track--check-id id))
      (pcase action
        ('start (lr-track-clock-in))
        ('keep-saved (lr-track--keep-saved review))
        ('resume (when (plist-get review :recovery)
                   (lr-track--check-recovery review (lr-track--ask-minute (float-time))))
                 (lr-track--resume ctx))
        ('back (lr-track--switch (plist-get ctx :prev) id))
        ('stop (lr-track-stop))
        ('earlier (lr-track-stop t))
        ('confirm (when review (lr-track--check-return review))
                  (lr-track--confirm))
        ((or 'duration 'amount) (lr-track--duration (or review gap) (eq action 'amount)))
        ('earlier-gap (lr-track--duration gap))
        ((or 'whole-clock 'clock-duration 'clock-amount)
         (when review (lr-track--check-return review))
         (let* ((start (if (eq action 'whole-clock) (lr-track--clock-floor id)
                         (lr-track--unconfirmed id)))
                (clock (lr-track--review-range id start (plist-get ctx :now))))
           (unless clock (user-error "Clock changed. Open the menu again"))
           (setq lr-track--return-review clock)
           (unwind-protect
               (lr-track--duration clock (eq action 'clock-amount))
             (when (eq clock lr-track--return-review)
               (setq lr-track--return-review review)))))
        ('log-return (lr-track--log-whole-return review))
        ('split-return
         (lr-track--check-return review)
         (lr-track-paint (plist-get review :from) (plist-get review :to)
                         (lambda (segments) (lr-track--answer-return review segments 'resume))))
        ('fill (lr-track--fill gap))
        ('split (lr-track-paint (plist-get gap :from) (plist-get gap :to)))
        ('day (lr-track-day))
        ('more (lr-track-checkin))
        ('quiet (lr-track--state-put :snooze (+ (float-time) lr-track-snooze-seconds))
                (lr-track--refresh))
        ('undo (lr-track-undo))))))

(defun lr-track--cleanup (&optional dismiss)
  "Cancel menu expiry.  An unrelated command can leave a question unanswered."
  (remove-hook 'transient-exit-hook #'lr-track--cleanup)
  (when (timerp lr-track--expiry)
    (cancel-timer lr-track--expiry)
    (setq lr-track--expiry nil)
    (unless (or dismiss (memq this-command '(lr-track--dispatch transient-quit-one
                                              transient-quit-all keyboard-quit)))
      (lr-track--retry-missed))))

(defun lr-track--dismiss ()
  (lr-track--cleanup t)
  (when (and transient--prefix (eq (oref transient--prefix command) 'lr-track-menu))
    (transient--emergency-exit)))

(defun lr-track-start-fresh ()
  "Clear earlier reminders and start counting from the current minute.
Keep Org history, the running clock and the undo stack intact."
  (interactive)
  (let ((now (lr-track--ask-minute (float-time))))
    (lr-track--dismiss)
    (lr-track--reset-return)
    (lr-track--cancel-prompt)
    (lr-track--state-put :review-since now :pending-from nil :remainder nil :snooze nil :review-from nil
                         :running (lr-track--running-info))
    (lr-track--cache-gaps now (lr-track--clock-id) nil)
    (lr-track--refresh)
    (unless (equal now (plist-get (lr-track--read-state) :review-since))
      (user-error "Reminders cleared for this session only. Could not save the cutoff"))
    (lr-track--ask-say (format "Reviewing time from %s" (lr-track--date-time now)))))

(defun lr-track--cancel-prompt ()
  (when (timerp lr-track--prompt-timer) (cancel-timer lr-track--prompt-timer))
  (setq lr-track--prompt-timer nil lr-track--deferred-prompt nil))

(defun lr-track--prompt (trigger)
  "Show one deferred question when Emacs is available."
  (lr-track--cancel-prompt)
  (when lr-track-mode
    (condition-case err
        (cond
         ((and transient--prefix (eq (oref transient--prefix command) 'lr-track-menu)))
         ((eq (lr-track--focus-state) nil)
          ;; Let the focus hook wake the question, even after a brief absence.
          (setq lr-track--deferred-prompt trigger))
         ((lr-track--return-busy-p)
          (setq lr-track--prompt-timer (run-with-timer 2 nil #'lr-track--prompt trigger)))
         (t (lr-track--open-now trigger)))
      (error (lr-track--log trigger err)))))

(defun lr-track--expire ()
  "Close without answering, even when the next visit is hours later."
  (lr-track--dismiss)
  (lr-track--retry-missed))

(defun lr-track--retry-missed ()
  "Try once more after a missed automatic question."
  (let ((auto (plist-get lr-track--menu :auto)))
    (when (and lr-track-mode auto (not (eq auto 'retry))
               (plist-get (lr-track--context) :due))
      (lr-track--cancel-prompt)
      (setq lr-track--prompt-timer
            (run-with-timer lr-track-snooze-seconds nil #'lr-track--prompt 'retry)))))

(defun lr-track--open-now (&optional trigger)
  "Open one nonblocking menu.  TRIGGER indicates an automatic question."
  (unless (or transient--prefix (active-minibuffer-window) executing-kbd-macro
              defining-kbd-macro (and trigger (or current-prefix-arg prefix-arg
                                                (input-pending-p))))
    (when (and (not lr-track--return-review) (lr-track--clocking-p)
               (plist-get lr-track--state :review-from))
      (lr-track--prepare-range (plist-get lr-track--state :review-from) (float-time)))
    (when (memq trigger '(nil agenda retry))
      (unless (lr-track--take-return)
        (when-let* ((r lr-track--return-review)
                    ((equal (lr-track--clock-id) (plist-get r :id)))
                    ((< (plist-get r :to) (lr-track--ask-minute (float-time)))))
          (lr-track--prepare-return (plist-get r :from) (float-time)))))
    (unless (or (memq trigger '(stopped return))
                (and lr-track--return-review (not (eq trigger 'startup)))
                (and lr-track--summary (not trigger)
                     (equal (lr-track--clock-id) (plist-get lr-track--summary :id))
                     (< 0 (- (float-time) (plist-get lr-track--summary :at)) 60)))
      (lr-track--scan))
    (lr-track--refresh)
    (let ((ctx (lr-track--context)))
      (when (or (not trigger)
                (and (not (input-pending-p)) (not (plist-get ctx :quiet))
                     (or (eq trigger 'stopped) (plist-get ctx :due)
                         (and (eq trigger 'startup) (not (plist-get ctx :id))
                              (>= (- (plist-get ctx :now)
                                     (or (plist-get lr-track--state :review-since) 0))
                                  600)))))
        (lr-track--cancel-prompt)
        (setq lr-track--menu
              (append ctx (list :auto trigger :window (selected-window) :buffer (current-buffer)
                                :prev (unless (or trigger (plist-get ctx :return))
                                        (car (lr-track--recent (car (plist-get ctx :id))))))))
        (setq lr-track--menu (plist-put lr-track--menu :actions (lr-track--actions lr-track--menu)))
        ;; Keep shared Transient commands out of this one menu.  In
        ;; particular C-x, C-s, question mark and arrow keys pass through.
        (let ((transient-show-menu t)
              (transient-enable-menu-navigation t)
              (transient-popup-navigation-map (make-sparse-keymap))
              (transient-select-menu-window nil)
              (transient-map (define-keymap "C-g" #'transient-quit-one)))
          (lr-track-menu)
          ;; Pass unrelated C-c commands through without a Transient prefix update.
          (dolist (prefix (list "C-c" (key-description (vector lr-track--arabic-ctrl-c))))
            (keymap-unset transient--redisplay-map prefix t))
          (dolist (key (list transient-common-command-prefix "C-z" "C-q"))
            (keymap-unset transient--transient-map key t)
            (keymap-unset transient--redisplay-map key t)))
        (add-hook 'transient-exit-hook #'lr-track--cleanup)
        (setq lr-track--expiry (run-with-timer 120 nil #'lr-track--expire))))))

(defun lr-track--open (&optional trigger)
  "Wait for an outgoing Transient to finish removing its hooks."
  (if (not (bound-and-true-p transient--exitp))
      (lr-track--open-now trigger)
    (let ((origin (selected-window)) (buf (current-buffer)))
      (letrec ((show (lambda ()
                       (remove-hook 'transient-post-exit-hook show)
                       (when (and (eq origin (selected-window)) (eq buf (current-buffer)))
                         (lr-track--open-now trigger)))))
        (add-hook 'transient-post-exit-hook show)))))

(defun lr-track-checkin ()
  "Open the time menu.  An unrelated command leaves and runs normally."
  (interactive)
  (lr-track--open))

(defun lr-track-status ()
  (interactive)
  (lr-track--refresh)
  (lr-track--ask-say (string-trim lr-track--header)))

(defun lr-track-doctor ()
  (interactive)
  (message "Tracking %s   %s   %d undo steps   %s"
           (if lr-track-mode "on" "off")
           (if (memq lr-track--timer timer-list) "timer running" "timer inactive")
           (length lr-track--undo-stack)
           (cond (lr-track--state-error "Reminder state unsaved")
                 ((seq-some (lambda (p) (> (cdr p) 0)) lr-track--phase-failures)
                  "Check *lr-track-log*")
                 (t "OK"))))

(defvar lr-track-agenda-mode-map
  (let ((map (make-sparse-keymap)))
    (lr-track--bind map "y" #'lr-track-checkin)
    map))

(define-minor-mode lr-track-agenda-mode
  "The sticky agenda's Time shortcut."
  :lighter nil
  (when (fboundp 'evil-define-minor-mode-key)
    (evil-define-minor-mode-key '(motion normal) 'lr-track-agenda-mode
      "y" #'lr-track-checkin (vector #x63a) #'lr-track-checkin)
    (when (bound-and-true-p evil-local-mode) (evil-normalize-keymaps))))

(defun lr-track--agenda-files (&rest _)
  "Keep plain activity clocks in the agenda when Vulpea rebuilds its project list."
  (let ((file (lr-track--time-file)))
    (when (and (listp org-agenda-files) (file-regular-p file) (file-readable-p file)
               (not (seq-some (lambda (path)
                                (lr-track--label-file-p (expand-file-name path org-directory)))
                              org-agenda-files)))
      (push file org-agenda-files))))

(defun lr-track--agenda-changed ()
  "Refresh once after an agenda command or on the next visit."
  (when-let* ((buffer (get-buffer lr-track--agenda-buffer)))
    (with-current-buffer buffer
      (setq lr-track--agenda-dirty t)
      (when (eq buffer (window-buffer (selected-window)))
        (add-hook 'post-command-hook #'lr-track--agenda-refresh nil t)))))

(defun lr-track--agenda-refresh ()
  "Refresh stale clock rows without discarding marks or pending agenda undo."
  (remove-hook 'post-command-hook #'lr-track--agenda-refresh t)
  (when (and lr-track-mode lr-track--agenda-dirty (derived-mode-p 'org-agenda-mode)
             (bound-and-true-p org-agenda-show-log)
             (not (or (bound-and-true-p org-agenda-bulk-marked-entries)
                      (bound-and-true-p org-agenda-undo-list)
                      (bound-and-true-p org-agenda-pending-undo-list)
                      (bound-and-true-p org-agenda-restrict))))
    (condition-case err
        (progn
          (org-agenda-redo t)
          (lr-track--agenda-install)
          (setq lr-track--agenda-dirty nil))
      (error (lr-track--log 'agenda-refresh err)))))

(defun lr-track--agenda-install ()
  (when-let* ((buffer (get-buffer lr-track--agenda-buffer)))
    (with-current-buffer buffer
      (unless lr-track-agenda-mode (lr-track-agenda-mode 1))
      (setq-local header-line-format '(:eval lr-track--header)))))

(defun lr-track--agenda-open (&rest _)
  (when lr-track-mode
    (when (equal (buffer-name) lr-track--agenda-buffer)
      (lr-track--agenda-refresh))
    (lr-track--agenda-install)
    (when (equal (buffer-name) lr-track--agenda-buffer)
      (condition-case err (lr-track--open 'agenda)
        (error (lr-track--log 'agenda err))))))

(defun lr-track--manual-stop ()
  "Wait until Org finishes, in case this is a switch or a clock resolution."
  (remove-hook 'post-command-hook #'lr-track--manual-stop)
  (when (and lr-track-mode (not (lr-track--clocking-p)))
    (lr-track--after-edit 'stop)
    (lr-track--open 'stopped)))

(defun lr-track--native-out ()
  (unless (or lr-track--internal (lr-track--clock-stood-in-p))
    (add-hook 'post-command-hook #'lr-track--manual-stop)))

(defun lr-track--native-in ()
  (unless (or lr-track--internal (lr-track--clock-stood-in-p))
    (lr-track--agenda-changed)
    (lr-track--cancel-prompt)
    (setq lr-track--return-review nil)
    (condition-case err
        (progn (lr-track--remember-start) (lr-track--refresh))
      (error (lr-track--log 'clock-in err)))))

(defun lr-track-install-keys ()
  "Add Arabic PC aliases for tracker keys without replacing the context prefix."
  (when (bound-and-true-p doom-leader-map)
    (when-let* ((agenda (lookup-key doom-leader-map "oa"))
                ((commandp agenda)))
      (define-key doom-leader-map (vector #x62e #x634) agenda))
    (dolist (key '(?j ?i ?b ?x ?v ?u ?s ?k ?t))
      (let ((cmd (lookup-key doom-leader-map (vector ?d key))))
        (when (commandp cmd)
          (dolist (pair lr-track--pc)
            (when (= key (car pair))
              (define-key doom-leader-map (vector #x64a (cdr pair)) cmd))))))))

(defun lr-track--install-return ()
  (add-function :after after-focus-change-function #'lr-track--focus-change)
  (lr-track--focus-change))

(defun lr-track--install ()
  (lr-track--install-return)
  (advice-add 'vulpea-agenda-files-update :after #'lr-track--agenda-files)
  (lr-track--agenda-files)
  (lr-track--agenda-changed)
  (add-hook 'org-clock-out-hook #'lr-track--native-out 80)
  (add-hook 'org-clock-in-hook #'lr-track--native-in 80)
  (add-hook 'org-clock-cancel-hook #'lr-track--agenda-changed 80)
  (add-hook 'org-agenda-finalize-hook #'lr-track--agenda-install)
  (advice-add 'salih/org-agenda-no-full-f :after #'lr-track--agenda-open)
  (unless (member lr-track--modeline-form global-mode-string)
    (setq global-mode-string (append (or global-mode-string '("")) (list lr-track--modeline-form))))
  (lr-track-install-keys)
  (lr-track--agenda-install)
  (lr-track--refresh))

(defun lr-track--startup ()
  (lr-track--install)
  (lr-track--prompt 'startup))

(defun lr-track--uninstall ()
  (advice-remove 'vulpea-agenda-files-update #'lr-track--agenda-files)
  (remove-function after-focus-change-function #'lr-track--focus-change)
  (lr-track--reset-return)
  (lr-track--cancel-prompt)
  (lr-track--dismiss)
  (lr-track--stop-checkin-pulse)
  (remove-hook 'post-command-hook #'lr-track--manual-stop)
  (remove-hook 'org-clock-out-hook #'lr-track--native-out)
  (remove-hook 'org-clock-in-hook #'lr-track--native-in)
  (remove-hook 'org-clock-cancel-hook #'lr-track--agenda-changed)
  (remove-hook 'org-agenda-finalize-hook #'lr-track--agenda-install)
  (advice-remove 'salih/org-agenda-no-full-f #'lr-track--agenda-open)
  (setq global-mode-string (delete lr-track--modeline-form global-mode-string))
  (when-let* ((buffer (get-buffer lr-track--agenda-buffer)))
    (with-current-buffer buffer
      (remove-hook 'post-command-hook #'lr-track--agenda-refresh t)
      (when lr-track-agenda-mode
        (lr-track-agenda-mode -1)
        (kill-local-variable 'header-line-format)))))

(add-hook 'lr-track-refresh-hook #'lr-track--refresh)
(add-hook 'lr-track-after-edit-hook #'lr-track--after-edit)
(add-hook 'lr-track-enable-hook #'lr-track--startup)
(add-hook 'lr-track-disable-hook #'lr-track--uninstall)

(provide 'lr-track-review)
;;; lr-track-review.el ends here
