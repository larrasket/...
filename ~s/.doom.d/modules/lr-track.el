;;; lr-track.el --- deterministic time tracking on org clocks -*- lexical-binding: t; -*-

;;; Commentary:
;; Org owns the running clock.  A tick can only advance its end, by the
;; wall clock.  Selection and correction are explicit user commands.
;; Only operational state lives outside Org.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'org-clock)
(require 'lr-org-log)

(defgroup lr-track nil
  "Deterministic time tracking on org clocks."
  :group 'org)

(defcustom lr-track-live-clock-line t
  "Keep the running clock's line on disk reading its start to now.
The first full minute closes the stamp.  A crash before that tick can leave
the initial open stamp for review.  Later ticks advance only its end.
Org keeps running until your own clock-out, at now or at the time you give.
With nil the line stays open until you clock out, as in plain Org."
  :type 'boolean)

(defcustom lr-track-autosave-clock t
  "Save the clocked org file after its line is advanced.
At most once per `lr-track-autosave-interval', and once more when Emacs is
killed.  The save goes through `lr-track--save-buffer', which neutralises this
config's three before-save rewriters and saves only that one buffer,
silently.  nil leaves saving to you."
  :type 'boolean)

(defcustom lr-track-autosave-interval 60.0
  "Seconds between two autosaves of the clocked buffer.
Kill-emacs saves at once."
  :type 'number)

(defcustom lr-track-interval 60.0
  "Seconds between two ticks."
  :type 'number)

(defvar lr-track--internal nil
  "Non-nil around lr-track's own clock-ins and clock-outs.
Suppress follow-up prompts during a switch or undo.")

(defvar lr-track--last-clock-end nil
  "The last stop: the float time the most recent clock line ended at.
Set when any clock is clocked out and when a closed line is written, persisted
in state.eld as :last-stop, and read back at enable.  Never moves backwards
except when an undo restores it.")

(defvar lr-track--generation 0 "Monotonic token; a stale timer no-ops when its generation differs.")

(defvar lr-track--timer nil "The single tick timer.")

(defvar lr-track--phase-failures nil "Alist (PHASE . consecutive-failures).")

(defvar lr-track--state nil "In-memory reminder state.")
(defvar lr-track--state-error nil "Last failure to save reminder state.")
(defvar-local lr-track--clock-save-error nil "A live clock advance did not reach disk.")

(defvar-local lr-track--autosaved-at nil
  "`float-time' this buffer was last autosaved by `lr-track--maybe-autosave'.")

(defun lr-track--clocking-p ()
  (and (fboundp 'org-clocking-p) (ignore-errors (org-clocking-p))))

(defun lr-track--clock-task ()
  "Plain (unpropertized) title of the currently clocked task, or nil."
  (when (and (lr-track--clocking-p) (boundp 'org-clock-current-task) org-clock-current-task)
    (substring-no-properties org-clock-current-task)))

(defmacro lr-track--with-pristine-org-globals (&rest body)
  "Run BODY with this config's mutated org-clock globals bound to safe values."
  (declare (indent 0) (debug t))
  `(let ((org-clock-into-drawer (lr-org-log-drawer 'clock))
         (org-log-into-drawer (lr-org-log-drawer 'tracker))
         (org-clock-out-switch-to-state nil)
         (org-clock-rounding-minutes 0)
         (org-clock-idle-time nil)
         (org-log-note-clock-out nil))
     ,@body))

(defun lr-track--advance-clock-line (end-float)
  "Extend the running line to END-FLOAT if the displayed minute changed.
Keep the start stamp and Org marker intact for subsequent clock operations."
  (when (and lr-track-live-clock-line
             (lr-track--clocking-p)
             (numberp end-float)
             (markerp org-clock-marker)
             (marker-buffer org-clock-marker))
    (let ((start (and (boundp 'org-clock-start-time)
                      org-clock-start-time
                      (float-time org-clock-start-time))))
      (when (and start (> end-float start))
        (with-current-buffer (marker-buffer org-clock-marker)
          (unless buffer-read-only
            (save-excursion
              (save-restriction
                (widen)
                (let* ((start-stamp (format-time-string
                                     (org-time-stamp-format t t)
                                     (seconds-to-time start)))
                       (end-stamp (format-time-string
                                   (org-time-stamp-format t t)
                                   (seconds-to-time end-float)))
                       ;; Duration from the STAMPS (minute resolution), exactly as
                       ;; `org-clock-out' computes it, so the line is always
                       ;; internally consistent.  Deliberately NOT
                       ;; `org-clock-update-time-maybe': that goes through
                       ;; `org-timestamp-change', which deletes and reinserts BOTH
                       ;; stamps and so destroys point sitting inside them.
                       (secs (max 0 (round (- (org-time-string-to-seconds end-stamp)
                                              (org-time-string-to-seconds start-stamp)))))
                       (new-tail (format "--%s => %2d:%02d" end-stamp
                                         (floor secs 3600) (floor (mod secs 3600) 60))))
                  (when (lr-track--goto-running-line start-stamp)
                    (let ((current-end (lr-track--clock-line-end)))
                      ;; Only ever move FORWARD.
                      (when (or (null current-end) (> end-float current-end))
                        (when (looking-at
                               (concat "^[ \t]*CLOCK: " (regexp-quote start-stamp)
                                       "\\(.*\\)$"))
                          (let ((tail-beg (match-beginning 1))
                                (old-tail (match-string 1)))
                            ;; Skip an identical rewrite (ticks within the same
                            ;; MINUTE), and never write a zero-length interval --
                            ;; the float guard above does not stop a same-minute
                            ;; end stamp.  Both would dirty the buffer and push
                            ;; undo entries for no change at all.
                            (unless (or (equal old-tail new-tail)
                                        (equal end-stamp start-stamp)
                                        ;; Never edit a buffer whose file
                                        ;; changed on disk since it was read:
                                        ;; the first change would ask whether
                                        ;; to edit it anyway, and the save
                                        ;; whether to overwrite the disk, from
                                        ;; a timer.  The line waits.
                                        (and (not (lr-track--buffer-current-p
                                                   (current-buffer)))
                                             (progn (setq lr-track--clock-save-error t)
                                                    (lr-track--log 'advance-stale (buffer-name))
                                                    t)))
                              (let ((inhibit-field-text-motion t))
                                ;; Keep indentation and the start stamp intact.
                                (delete-region tail-beg (line-end-position))
                                (goto-char tail-beg)
                                (insert new-tail)
                                ;; Cancel needs the marker just past the stamp.
                                (move-marker org-clock-marker tail-beg
                                             (buffer-base-buffer))
                                (condition-case err
                                    (lr-track--maybe-autosave (current-buffer) nil)
                                  (error (setq lr-track--clock-save-error t)
                                         (lr-track--log 'autosave err)))
                                t))))))))))))))))

(defun lr-track--clock-line-end ()
  "Float time of the end stamp on the clock line at point, or nil when open.
Point must already be at the beginning of the line."
  (save-excursion
    (when (looking-at "^[ \t]*CLOCK: \\[[^]\n]*\\]--\\(\\[[^]\n]*\\]\\)")
      (ignore-errors
        (float-time (org-time-string-to-time (match-string 1)))))))

(defun lr-track--running-line-end ()
  "Float time of the end stamp on the running clock's line, or nil while open.
The line is found the way `lr-track--advance-clock-line' finds it: by its start
stamp, inside the clocked entry only."
  (when (and (lr-track--clocking-p)
             (boundp 'org-clock-start-time) org-clock-start-time
             (markerp org-clock-marker) (marker-buffer org-clock-marker))
    (with-current-buffer (marker-buffer org-clock-marker)
      (save-excursion
        (save-restriction
          (widen)
          (when (lr-track--goto-running-line
                 (format-time-string (org-time-stamp-format t t)
                                     org-clock-start-time))
            (lr-track--clock-line-end)))))))

(defun lr-track--goto-running-line (start-stamp)
  "Move point to the start of the running clock's line and return non-nil.
START-STAMP is that line's start stamp.  The line at `org-clock-marker' wins
when it carries the stamp: that is the line org runs, even when an answer
wrote a closed line with the same start into the same entry.  Otherwise the
first line with the stamp inside the clocked ENTRY (`org-end-of-subtree'
would span children, and a descendant with the same start stamp would get
its real record rewritten).  nil, point unspecified, when there is none.
Call it in the clocked buffer, widened."
  (let ((re (concat "^[ \t]*CLOCK: " (regexp-quote start-stamp))))
    (or (and (markerp org-clock-marker)
             (eq (marker-buffer org-clock-marker) (current-buffer))
             (progn (goto-char org-clock-marker)
                    (beginning-of-line)
                    (looking-at re)))
        (let ((hd (and (markerp org-clock-hd-marker)
                       (eq (marker-buffer org-clock-hd-marker) (current-buffer))
                       org-clock-hd-marker)))
          (when (or hd (and (markerp org-clock-marker)
                            (eq (marker-buffer org-clock-marker)
                                (current-buffer))))
            (goto-char (or hd org-clock-marker))
            (beginning-of-line)
            (when (re-search-forward
                   re (save-excursion
                        (or (ignore-errors (org-entry-end-position)) (point-max)))
                   t)
              (beginning-of-line)
              t))))))

(defun lr-track--buffer-current-p (buffer)
  "Non-nil unless BUFFER visits a file that changed on disk since it was read.
A timer must never edit or save such a buffer: Emacs would ask, on the first
change, whether to edit it anyway, and on the save whether to overwrite."
  (with-current-buffer buffer
    (or (not buffer-file-name)
        (verify-visited-file-modtime buffer))))

(defun lr-track--maybe-autosave (buffer &optional force)
  "Save BUFFER, the clocked one, when FORCE or when a save is due.
Due means its last autosave was `lr-track-autosave-interval' or more ago, or
never happened.  Kill-emacs passes FORCE.  Nothing at all when
`lr-track-autosave-clock' is nil.  Non-nil when a save was made or due."
  (when (and lr-track-autosave-clock (buffer-live-p buffer))
    (let ((now (float-time))
          (last (buffer-local-value 'lr-track--autosaved-at buffer)))
      (when (or force
                (not (numberp last))
                (>= (- now last) lr-track-autosave-interval)
                (< now last))           ; the wall clock stepped back
        (with-current-buffer buffer (setq lr-track--autosaved-at now))
        (lr-track--save-buffer buffer)
        (with-current-buffer buffer
          (setq lr-track--clock-save-error (buffer-modified-p)))
        t))))

(defun lr-track--clock-stood-in-p ()
  "Non-nil while org stands another clock in for the running one.
`org-with-clock' let-binds `org-clock-marker' and the start time to a
dangling line (`org-resolve-clocks', `org-clock-clock-out'): whatever reads
the clock globals then reads that line, not the clock org runs."
  (and (boundp 'org-clock-marker)
       (not (eq org-clock-marker (default-toplevel-value 'org-clock-marker)))))

(defun lr-track--autoout (at-float cause)
  "Close the running clock at AT-FLOAT (float seconds) for CAUSE.
Returns (:action clock-out|cancel|failed :at :elapsed-s :line-removed) or nil.
NEVER signals, NEVER saves the buffer, and can never write a 0:00 (deletable)
or inverted interval.  See the module commentary for why each guard exists."
  (require 'org-clock)
  (when (lr-track--clocking-p)
    (condition-case err
        (let* ((start (float-time org-clock-start-time))
               (target at-float))
          (cond
           ;; an explicit empty interval is cancelled, never inverted
           ((and (numberp at-float) (<= at-float start))
            (lr-track--with-pristine-org-globals (org-clock-cancel))
            (list :action 'cancel :cause cause :at at-float :elapsed-s 0.0 :line-removed t))
           (t
            (let ((removed nil))
              (lr-track--with-pristine-org-globals
                (let ((org-clock-out-removed-last-clock nil)
                      (lr-track--internal t))
                  (org-clock-out nil t (seconds-to-time target))
                  (setq removed org-clock-out-removed-last-clock)))
              ;; post-condition: fail-quietly may have silently aborted
              (if (lr-track--clocking-p)
                  (list :action 'failed :cause cause :at target
                        :elapsed-s (- target start) :line-removed nil)
                (list :action 'clock-out :cause cause :at target
                      :elapsed-s (- target start) :line-removed removed))))))
      (error (lr-track--log 'autoout err)
             (list :action 'failed :cause cause :line-removed nil)))))

(defconst lr-track--clock-default-max 36000.0
  "Default clock limit in seconds when no TRACK_MAX is set.")

(defun lr-track--parse-max (s)
  "Seconds for a TRACK_MAX string S in H:MM, like \"10:00\"; nil if not one."
  (when (and (stringp s)
             (string-match "\\`[ \t]*\\([0-9]+\\):\\([0-5][0-9]\\)[ \t]*\\'" s))
    (let ((secs (+ (* 3600.0 (string-to-number (match-string 1 s)))
                   (* 60.0 (string-to-number (match-string 2 s))))))
      (and (> secs 0) secs))))

(defun lr-track--cache-dir ()
  (expand-file-name "lr-track/" (or (bound-and-true-p doom-data-dir) user-emacs-directory)))

(defun lr-track--state-file () (expand-file-name "state.eld" (lr-track--cache-dir)))

(defun lr-track--read-state ()
  "Ignore invalid reminder metadata.  The underlying clocks live in Org."
  (let ((f (lr-track--state-file)))
    (when (file-exists-p f)
      (condition-case err
          (with-temp-buffer
            (insert-file-contents f)
            (let ((state (read (current-buffer))))
              (unless (and (proper-list-p state) (cl-evenp (length state))
                           (cl-loop for (key _) on state by #'cddr always (keywordp key)))
                (error "Invalid tracker state"))
              (dolist (key '(:last-stop :confirmed :snooze :pending-from :remainder
                             :review-since :review-from))
                (unless (numberp (plist-get state key))
                  (when (plist-get state key) (setq state (plist-put state key nil)))))
              (when-let* ((clock (plist-get state :running)))
                (unless (and (proper-list-p clock) (numberp (plist-get clock :at))
                             (or (null (plist-get clock :start)) (numberp (plist-get clock :start)))
                             (or (null (plist-get clock :file)) (stringp (plist-get clock :file)))
                             (proper-list-p (plist-get clock :olp))
                             (seq-every-p #'stringp (plist-get clock :olp)))
                  (setq state (plist-put state :running nil))))
              state))
        (error (lr-track--log 'read-state err) nil)))))

(defun lr-track--write-state (plist)
  "Replace state atomically.  A failed write stays visible until retried."
  (let (tmp)
    (condition-case err
        (unwind-protect
            (progn
              (make-directory (lr-track--cache-dir) t)
              (setq tmp (make-temp-file (expand-file-name "st" (lr-track--cache-dir))))
              (with-temp-file tmp
                (let ((print-length nil) (print-level nil)) (prin1 plist (current-buffer))))
              (rename-file tmp (lr-track--state-file) t)
              (setq tmp nil lr-track--state-error nil))
          (when tmp (ignore-errors (delete-file tmp))))
      (error (lr-track--log 'save-state err)
             (setq lr-track--state-error err)))))

(defun lr-track--state-put (&rest kvs)
  "Update the in-memory state with KVS (a plist) and flush it to disk."
  (while kvs (setq lr-track--state (plist-put lr-track--state (pop kvs) (pop kvs))))
  (lr-track--write-state lr-track--state))

(defun lr-track--save-buffer (buffer)
  "Save BUFFER, skipping stale, protected and fileless buffers.
Neutralize all three rewriters even on buffer-local save hooks."
  (with-current-buffer buffer
    (when (and (buffer-modified-p)
               (or (lr-track--buffer-current-p buffer)
                   (progn (lr-track--log 'save-stale (buffer-name)) nil))
               ;; no file: `save-buffer' would ask for one
               (or buffer-file-name
                   (progn (lr-track--log 'save-no-file (buffer-name)) nil))
               (or (file-writable-p buffer-file-name)
                   (progn (lr-track--log 'save-write-protected (buffer-name))
                          nil)))
      (let* ((names (seq-filter #'fboundp '(toc-org-insert-toc
                                            vulpea-project-update-tag
                                            org-roam-link-replace-all)))
             (saved (mapcar (lambda (n) (cons n (symbol-function n))) names)))
        (unwind-protect
            (progn (dolist (n names) (fset n #'ignore))
                   (let ((save-silently t) (inhibit-message t))
                     (save-buffer)
                     (unless (buffer-modified-p) (lr-track--remember-saved-clock))))
          (dolist (p saved) (fset (car p) (cdr p))))))))

(defun lr-track--ts (time) (format-time-string (org-time-stamp-format t t) time))

(defun lr-track--ts-hm (x) (format-time-string "%H:%M" (if (numberp x) (seconds-to-time x) x)))

(defun lr-track--fmt-dur (mins)
  "Compact human duration for MINS minutes: \"0m\", \"40m\", \"2h\", \"1h15m\"."
  (let* ((m (max 0 (round mins))) (h (/ m 60)) (r (% m 60)))
    (cond ((= m 0) "0m")
          ((= h 0) (format "%dm" r))
          ((= r 0) (format "%dh" h))
          (t (format "%dh%dm" h r)))))

(defun lr-track--clock-minutes (start end)
  "Return elapsed minutes between the Org timestamps for START and END."
  (- (floor end 60) (floor start 60)))

(defun lr-track--closed-clock-line (start end)
  "Format a closed Org CLOCK line for START and END."
  (let ((minutes (lr-track--clock-minutes start end)))
    (format "CLOCK: %s--%s => %2d:%02d\n"
            (lr-track--ts (seconds-to-time start))
            (lr-track--ts (seconds-to-time end))
            (/ minutes 60) (% minutes 60))))

(defun lr-track--clock-task-from (task since)
  "Clock into TASK (LABEL . MARKER) at SINCE, or at the current time if nil."
  (require 'org-clock)
  (let ((marker (cdr task))
        (org-clock-in-resume nil)
        (org-clock-continuously nil)
        (org-clock-leftover-time nil)
        (org-clock-auto-clock-resolution nil))
    (unless (and (markerp marker) (marker-buffer marker))
      (user-error "Task moved or was closed. Pick it again"))
    (org-with-point-at marker
      ;; CLOCK_INTO_DRAWER=t would send clocks to the notes drawer.
      (cl-letf (((symbol-function 'org-clock-into-drawer)
                 (lambda () (lr-org-log-drawer 'clock))))
        (org-clock-in nil (and since (seconds-to-time since))))
      (org-clocking-p))))

(defun lr-track--schedule (interval)
  "Arm a single tick for this generation after INTERVAL seconds."
  (when (timerp lr-track--timer) (cancel-timer lr-track--timer))
  (let ((gen lr-track--generation))
    (setq lr-track--timer (run-with-timer interval nil #'lr-track--tick gen))))

(defvar lr-track--log-buffer " *lr-track-log*")

(defun lr-track--log (tag payload)
  "Record an operational error to an in-memory buffer (never `display-warning',
which is invisible here, and never org)."
  (ignore-errors
    (with-current-buffer (get-buffer-create lr-track--log-buffer)
      (goto-char (point-max))
      (insert (format-time-string "[%H:%M:%S] ") (format "%s: %S\n" tag payload))
      (when (> (count-lines (point-min) (point-max)) 500)
        (goto-char (point-min)) (forward-line 100) (delete-region (point-min) (point))))))

(defun lr-track--sync-running-start ()
  "When you move the running line's start (S-up or S-down on its stamp), make
`org-clock-start-time' follow it.  Org's `org-clock-update-time-maybe' does
this for an open line only, and the live line is closed in form.  Only the
line at `org-clock-marker' is read, only when the marker sits past its start
stamp, and never inside org's own clock resolution.  Never signals."
  (condition-case err
      (when (and (lr-track--clocking-p)
                 (not (lr-track--clock-stood-in-p))
                 (boundp 'org-clock-start-time) org-clock-start-time
                 (markerp org-clock-marker)
                 (buffer-live-p (marker-buffer org-clock-marker)))
        (let ((stamp
               (with-current-buffer (marker-buffer org-clock-marker)
                 (save-excursion
                   (save-restriction
                     (widen)
                     (goto-char org-clock-marker)
                     (let ((m (point)))
                       (beginning-of-line)
                       (and (looking-at "[ \t]*CLOCK: \\(\\[[^]\n]*\\]\\)")
                            (>= m (match-end 1))
                            (match-string-no-properties 1))))))))
          (when stamp
            (let ((new (float-time (org-time-string-to-time stamp)))
                  (old (float-time org-clock-start-time)))
              (unless (= (floor new 60) (floor old 60))
                (setq org-clock-start-time (seconds-to-time new))
                (lr-track--log 'start-moved (list :from old :to new))
                t)))))
    (error (lr-track--log 'sync-start err) nil)))

;;;; the last stop and the running clock (state.eld)

(defun lr-track--set-last-stop (at &optional exact)
  "Make AT the last stop, persisted.  It only moves forward, unless EXACT
\(an undo putting back what was there before)."
  (when (or exact
            (and (numberp at)
                 (or (null lr-track--last-clock-end)
                     (> at lr-track--last-clock-end))))
    (setq lr-track--last-clock-end at)
    (lr-track--state-put :last-stop at)))

(defvar-local lr-track--saved-clock-boundary nil
  "The running clock's (START . END) last successfully saved in this buffer.")

(defun lr-track--remember-saved-clock ()
  "Remember only a successfully saved running clock's boundary."
  (when (and (lr-track--clocking-p) (markerp org-clock-marker)
             (eq (current-buffer) (marker-buffer org-clock-marker)))
    (setq lr-track--clock-save-error nil
          lr-track--saved-clock-boundary
          (cons (float-time org-clock-start-time)
                (or (lr-track--running-line-end) (float-time org-clock-start-time))))))

(defun lr-track--saved-running-end ()
  "The boundary on disk, excluding advances still only in memory."
  (with-current-buffer (marker-buffer org-clock-marker)
    (let ((start (float-time org-clock-start-time)))
      (cond ((not (buffer-modified-p)) (or (lr-track--running-line-end) start))
            ((equal (car lr-track--saved-clock-boundary) start)
             (cdr lr-track--saved-clock-boundary))
            (t start)))))

(defun lr-track--running-info ()
  "The running clock as (:task S :file F :start F :at F), or nil.
:olp is its outline path, to find it again; :at is where its line ends on
disk (the live line), or now when it is open."
  (when (and (lr-track--clocking-p)
             (not (lr-track--clock-stood-in-p))
             (markerp org-clock-marker)
             (buffer-live-p (marker-buffer org-clock-marker))
             (boundp 'org-clock-start-time) org-clock-start-time)
    (list :task (lr-track--clock-task)
          :file (buffer-file-name (or (buffer-base-buffer (marker-buffer org-clock-marker))
                                      (marker-buffer org-clock-marker)))
          :olp (ignore-errors
                 (org-with-point-at org-clock-hd-marker (org-get-outline-path t)))
          :start (float-time org-clock-start-time)
          :at (lr-track--saved-running-end))))

(defun lr-track--on-clock-in ()
  "`org-clock-in-hook': the new clock is the running one, unconfirmed."
  (condition-case err
      (unless (lr-track--clock-stood-in-p)
        (lr-track--state-put :running (lr-track--running-info) :confirmed nil :review-from nil))
    (error (lr-track--log 'clock-in-hook err))))

(defun lr-track--on-clock-out ()
  "`org-clock-out-hook': the last stop is where the clock ended; nothing runs."
  (condition-case err
      (unless (lr-track--clock-stood-in-p)
        (let ((out (and (boundp 'org-clock-out-time) org-clock-out-time
                        (float-time org-clock-out-time))))
          (lr-track--state-put :running nil :confirmed nil :review-from nil)
          (when out (lr-track--set-last-stop out))))
    (error (lr-track--log 'clock-out-hook err))))

(defun lr-track--on-clock-cancel ()
  "`org-clock-cancel-hook': the cancelled clock never ran."
  (condition-case err
      (unless (lr-track--clock-stood-in-p)
        (lr-track--state-put :running nil :confirmed nil :review-from nil))
    (error (lr-track--log 'clock-cancel-hook err))))

(defun lr-track--on-kill-emacs ()
  "`kill-emacs-hook': bring the running line to now, save it, remember it."
  (condition-case err
      (when (lr-track--clocking-p)
        (lr-track--tick-live-clock)
        (when (and (markerp org-clock-marker) (marker-buffer org-clock-marker))
          (lr-track--maybe-autosave (marker-buffer org-clock-marker) t))
        (lr-track--state-put :running (lr-track--running-info)))
    (error (lr-track--log 'kill-emacs err))))

;;;; the tick

(defconst lr-track--phases '(live-clock heartbeat header)
  "What one tick does, in order; each phase is contained by `lr-track--run-phase'.")

(defun lr-track--tick-live-clock ()
  "Tick phase: the running clock's line reads its start to now.
Forward only, a same-minute no-op, never the dangling line org stands in while
it resolves one, and nothing about this laptop is read."
  (when (and lr-track-live-clock-line
             (lr-track--clocking-p)
             (not (lr-track--clock-stood-in-p)))
    (lr-track--sync-running-start)
    (lr-track--advance-clock-line (float-time))))

(defun lr-track--tick-heartbeat ()
  "Tick phase: remember the running clock (state.eld :running)."
  (let ((info (lr-track--running-info)))
    (cond (info (lr-track--state-put :running info))
          (lr-track--state-error (lr-track--write-state lr-track--state)))))

(defun lr-track--tick-header ()
  "Update the visible status without scanning any files."
  (run-hooks 'lr-track-refresh-hook))

(defvar lr-track-refresh-hook nil)
(defvar lr-track-enable-hook nil)
(defvar lr-track-disable-hook nil)

(defun lr-track--run-phase (phase)
  "Isolate failures in PHASE from the remaining tick work."
  (condition-case e
      (progn
        (pcase phase
          ('live-clock (lr-track--tick-live-clock))
          ('heartbeat (lr-track--tick-heartbeat))
          ('header (lr-track--tick-header)))
        (setf (alist-get phase lr-track--phase-failures) 0)
        nil)
    (error
     (lr-track--log (intern (format "phase-%s" phase)) e)
     (cl-incf (alist-get phase lr-track--phase-failures 0)))))

(defun lr-track--tick (generation)
  "Run one tick, then arm the next, but only for the live GENERATION."
  (when (= generation lr-track--generation)
    (dolist (phase lr-track--phases)
      (lr-track--run-phase phase))
    (when (bound-and-true-p lr-track-mode)
      (lr-track--schedule lr-track-interval))))

;;;; the mode

(defun lr-track--enable ()
  "Start: read state.eld, install the clock hooks, arm the tick."
  (lr-track--teardown)
  (setq lr-track--state (lr-track--read-state)
        lr-track--last-clock-end (or (plist-get lr-track--state :last-stop)
                                     (and org-clock-out-time (float-time org-clock-out-time))))
  (add-hook 'org-clock-in-hook #'lr-track--on-clock-in)
  (add-hook 'org-clock-out-hook #'lr-track--on-clock-out)
  (add-hook 'org-clock-cancel-hook #'lr-track--on-clock-cancel)
  (add-hook 'kill-emacs-hook #'lr-track--on-kill-emacs)
  (add-hook 'after-save-hook #'lr-track--remember-saved-clock)
  (when (boundp 'doom-before-reload-hook)
    (add-hook 'doom-before-reload-hook #'lr-track--teardown))
  (cl-incf lr-track--generation)
  (lr-track--schedule lr-track-interval)
  (run-hooks 'lr-track-enable-hook))

(defun lr-track--teardown ()
  "Stop: cancel the tick and remove the hooks.  Never touches a clock."
  (cl-incf lr-track--generation)
  (when (timerp lr-track--timer) (cancel-timer lr-track--timer))
  (setq lr-track--timer nil)
  (run-hooks 'lr-track-disable-hook)
  (remove-hook 'org-clock-in-hook #'lr-track--on-clock-in)
  (remove-hook 'org-clock-out-hook #'lr-track--on-clock-out)
  (remove-hook 'org-clock-cancel-hook #'lr-track--on-clock-cancel)
  (remove-hook 'kill-emacs-hook #'lr-track--on-kill-emacs)
  (remove-hook 'after-save-hook #'lr-track--remember-saved-clock)
  (when (boundp 'doom-before-reload-hook)
    (remove-hook 'doom-before-reload-hook #'lr-track--teardown)))

;;;###autoload
(define-minor-mode lr-track-mode
  "Deterministic time tracking on org clocks (see lr-track.el's commentary)."
  :global t
  :group 'lr-track
  (if lr-track-mode (lr-track--enable) (lr-track--teardown)))


(defcustom lr-track-time-file "~/roam/main/time.org"
  "Plain Org headings for new activities.  Existing tasks stay in place."
  :type 'file)

(defun lr-track--label-file-p (file)
  (and file (equal (file-name-nondirectory file) (file-name-nondirectory lr-track-time-file))
       (equal (file-truename file) (file-truename lr-track-time-file))))

(defvar lr-track--task-cache nil
  "Task snapshots for closed Org files, keyed by file name.")

(defvar org-roam-directory)

(cl-defstruct lr-track--task
  heading file tags location line text revision recent)

(defun lr-track--task-root-files (root visited)
  "Find Org files below ROOT, using VISITED to avoid recursive symlink cycles."
  (let* ((rg (and (not (file-remote-p root)) (executable-find "rg")))
         (result
          (when rg
            (with-temp-buffer
              (let* ((default-directory root)
                     (coding-system-for-read
                      (or file-name-coding-system default-file-name-coding-system))
                     (status
                      (ignore-error file-error
                        (process-file rg nil '(t nil) nil "--no-config" "--files" "--null"
                                      "--no-ignore" "--hidden" "--follow"
                                      "--glob" "*.org" "--" root))))
                ;; A broken link or a cycle can give status 2 alongside valid paths.
                (when (or (memq status '(0 1))
                          (and (eq status 2) (> (buffer-size) 0)))
                  (cons t (split-string (buffer-string) "\0" t))))))))
    (if result
        (cdr result)
      (directory-files-recursively
       root "\\.org\\'" nil
       (lambda (dir)
         (let ((dir (file-truename dir)))
           (when (and (not (gethash dir visited)) (file-readable-p dir))
             (puthash dir t visited))))
       t))))

(defun lr-track--task-file-truename (file directories)
  "Resolve FILE using a scan-local cache of canonical DIRECTORIES."
  (if (or (eq system-type 'windows-nt) (find-file-name-handler file 'file-truename))
      (file-truename file)
    (let* ((directory (file-name-directory file))
           (canonical (or (gethash directory directories)
                          (puthash directory (file-truename directory) directories)))
           (path (concat canonical (file-name-nondirectory file))))
      (if (file-symlink-p path) (file-truename path) path))))

(defun lr-track--source-path (file)
  "Use the same local path for an Org file and its configured mirror.
Keep distinct files separate when an abbreviation has no local target."
  (let ((local (expand-file-name (abbreviate-file-name file))))
    (if (or (equal local file) (file-readable-p local)) local file)))

(defun lr-track--task-files ()
  "List closed-file search sources independently of the Roam project index."
  (let ((visited (make-hash-table :test #'equal))
        (directories (make-hash-table :test #'equal))
        (files (copy-sequence (org-agenda-files t))))
    (when (and (file-readable-p lr-track-time-file)
               (file-regular-p lr-track-time-file))
      (push (expand-file-name lr-track-time-file) files))
    (dolist (root (list org-directory (bound-and-true-p org-roam-directory)))
      (when (and root (file-readable-p root) (file-directory-p root))
        (let ((root (file-truename root)))
          (unless (gethash root visited)
            (puthash root t visited)
            (setq files (nconc files (lr-track--task-root-files root visited)))))))
    (delete-dups
     (delq nil
           (mapcar (lambda (file)
                     (when-let* ((path (ignore-error file-error
                                        (lr-track--source-path (lr-track--task-file-truename file directories))))
                                 ((not (string-match-p "\\.\\(?:gpg\\|age\\)\\'" (downcase path)))))
                       path))
                   files)))))

(defun lr-track--format-candidate (heading file tags width)
  "A citar-style completion string: HEADING left aligned to WIDTH, then the FILE
and TAGS dimmed on the right.  It is all one string, so completion (vertico or
orderless) can filter by task text, file name, or tag."
  (concat heading
          (make-string (max 2 (- width (string-width heading))) ?\s)
          (propertize (file-name-nondirectory (or file "?")) 'face 'completions-annotations)
          (if (and tags (> (length tags) 0)) (concat "  " (propertize tags 'face 'org-tag)) "")))

(defun lr-track--task-at-point (file revision &optional recent)
  "Describe the Org heading at point in FILE, as of REVISION.
REVISION is a disk snapshot, or nil for a live buffer."
  (let ((heading (string-trim (org-get-heading t t t t))))
    (unless (string-empty-p heading)
      (make-lr-track--task
       :heading (substring-no-properties heading) :file file
       :tags (substring-no-properties (org-make-tag-string (org-get-tags)))
       :location (if revision (point) (cons (point-marker) (copy-marker (line-end-position))))
       :line (line-number-at-pos)
       :text (buffer-substring-no-properties (point) (line-end-position))
       :revision revision :recent recent))))

(defun lr-track--scan-tasks (file &optional revision)
  "Return unfinished Org headings in the current buffer for FILE and REVISION."
  (org-with-wide-buffer
   (goto-char (point-min))
   (let ((case-fold-search nil) tasks)
     (let ((re (if (lr-track--label-file-p file) "^\\* " org-not-done-heading-regexp)))
       (while (and re (re-search-forward re nil t))
         (save-excursion
           (beginning-of-line)
           (when-let* ((task (lr-track--task-at-point file revision)))
             (push task tasks)))))
     (nreverse tasks))))

(defun lr-track--task-file-revision (file)
  "Return a revision signature for FILE, or nil if it is unavailable."
  (when-let* ((attributes (file-attributes file))
              ((string-prefix-p "-" (file-attribute-modes attributes))))
    (list (file-attribute-modification-time attributes)
          (file-attribute-status-change-time attributes)
          (file-attribute-size attributes)
          (file-attribute-file-identifier attributes))))

(defun lr-track--task-prefilter ()
  "Return a regexp that closed files with possible TODO entries must match."
  (unless org-todo-setup-filter-hook
    (with-temp-buffer
      (let ((org-inhibit-startup t)) (delay-mode-hooks (org-mode)))
      (concat org-not-done-heading-regexp "\\|"
              (org-make-options-regexp '("TODO" "SEQ_TODO" "TYP_TODO" "SETUPFILE"))))))

(defun lr-track--closed-file-tasks (file prefilter)
  "Return tasks from FILE using a scratch buffer and its current disk revision."
  (condition-case err
      (when-let* ((revision (lr-track--task-file-revision file)))
        (let ((key (cons revision (default-value 'org-todo-keywords)))
              (entry (gethash file lr-track--task-cache)))
          (if (equal key (car entry))
              (cdr entry)
            (let* ((cacheable t)
                   (tasks
                    (with-temp-buffer
                      (setq default-directory (file-name-directory file))
                      (insert-file-contents file)
                      (let ((case-fold-search t))
                        (when (or (null prefilter) (lr-track--label-file-p file) (re-search-forward prefilter nil t))
                          (goto-char (point-min))
                          ;; The setup file can change independently of this file.
                          (setq cacheable (not (re-search-forward (org-make-options-regexp '("SETUPFILE")) nil t)))
                          (let ((org-inhibit-startup t)) (delay-mode-hooks (org-mode)))
                          (lr-track--scan-tasks file revision))))))
              (when (equal revision (lr-track--task-file-revision file))
                (when cacheable (puthash file (cons key tasks) lr-track--task-cache))
                tasks)))))
    (error (lr-track--log 'task-file err) nil)))

(defun lr-track--collect-tasks ()
  "Collect recent headings and unfinished tasks from the configured Org sources."
  (require 'org)
  (unless (hash-table-p lr-track--task-cache)
    (setq lr-track--task-cache (make-hash-table :test #'equal)))
  (let ((seen (make-hash-table :test #'equal))
        (open (make-hash-table :test #'equal))
        (prefilter (lr-track--task-prefilter))
        out)
    (cl-flet ((add (task)
                (when task
                  (let* ((location (lr-track--task-location task))
                         (key (cons (lr-track--task-file task)
                                    (if (consp location) (marker-position (car location)) location))))
                    (unless (gethash key seen)
                      (puthash key t seen)
                      (push task out))))))
      (dolist (m (and (boundp 'org-clock-history) org-clock-history))
        (when (and (markerp m) (marker-buffer m))
          (org-with-point-at m
            (when (and buffer-file-name (derived-mode-p 'org-mode) (org-back-to-heading-or-point-min t))
              (add (lr-track--task-at-point (lr-track--source-path buffer-file-truename) nil t))))))
      (dolist (buffer (buffer-list))
        (with-current-buffer (or (buffer-base-buffer buffer) buffer)
          (when-let* ((path buffer-file-truename) ((derived-mode-p 'org-mode))
                      (file (lr-track--source-path path))
                      ((not (gethash file open))))
            (puthash file t open)
            (dolist (task (lr-track--scan-tasks file))
              (add task)))))
      (dolist (file (lr-track--task-files))
        (unless (gethash file open)
          (dolist (task (lr-track--closed-file-tasks file prefilter))
            (add task)))))
    (nreverse out)))

(defun lr-track--task-candidates ()
  "Return an alist of (DISPLAY . (HEADING . TASK)) for the task picker."
  (let ((tasks (lr-track--collect-tasks))
        (width 20) (counts (make-hash-table :test #'equal)) candidates)
    (dolist (task tasks)
      (setq width (min 60 (max width (string-width (lr-track--task-heading task))))))
    (dolist (task tasks)
      (let ((display (lr-track--format-candidate (lr-track--task-heading task)
                                                 (lr-track--task-file task)
                                                 (lr-track--task-tags task) width)))
        (puthash display (1+ (gethash display counts 0)) counts)
        (push (cons display (cons (lr-track--task-heading task) task)) candidates)))
    (dolist (candidate candidates)
      (when (> (gethash (car candidate) counts) 1)
        (let ((task (cddr candidate)))
          (setcar candidate
                  (format "%s  %s:%d" (car candidate)
                          (abbreviate-file-name (or (lr-track--task-file task) "?"))
                          (lr-track--task-line task))))))
    (nreverse candidates)))

(defun lr-track--task-marker (task)
  "Resolve TASK to a live heading, rejecting a stale selection."
  (let* ((file (lr-track--task-file task))
         (location (lr-track--task-location task))
         (revision (lr-track--task-revision task))
         marker)
    (if revision
        (when (equal revision (lr-track--task-file-revision file))
          ;; Capture the position before find-file hooks can insert file tags.
          (let* ((org-mode-hook
                   (cons (lambda ()
                           (when (and buffer-file-truename (equal (lr-track--source-path buffer-file-truename) file)
                                      (<= location (point-max)))
                             (setq marker (copy-marker location t))))
                         org-mode-hook))
                 (buffer (find-file-noselect file)))
            (with-current-buffer buffer
              (cond ((not (and (verify-visited-file-modtime buffer)
                               (equal revision (lr-track--task-file-revision file))))
                     (setq marker nil))
                    ((and (null marker) (not (buffer-modified-p)))
                     (setq marker (copy-marker location)))))))
      (when (and (marker-buffer (car location))
                 (< (marker-position (car location)) (marker-position (cdr location))))
        (setq marker (car location))))
    (unless (and marker
                 (org-with-point-at marker
                   (and (derived-mode-p 'org-mode) (org-at-heading-p)
                        (equal (lr-track--task-text task)
                               (buffer-substring-no-properties (point) (line-end-position))))))
      (user-error "Task changed during selection. Search again."))
    marker))

(defvar lr-track--history nil)
(defvar vertico-sort-function)

(defun lr-track--pick-task (prompt &optional _plain actions)
  "Read any recent heading, open TODO, activity, or one of ACTIONS.
Return (NAME . MARKER) or (NAME . KEYWORD).  A new label stays a draft."
  (let* ((candidates (lr-track--task-candidates))
         (vertico-sort-function nil)
         (choice (completing-read
                  (concat prompt (when (bound-and-true-p vertico-mode) "[M-RET new]  "))
                  (append (mapcar #'car candidates) (mapcar #'car actions))
                  nil nil nil 'lr-track--history))
         (hit (cdr (assoc choice candidates)))
         (name (string-trim choice)))
    (cond (hit (cons (car hit) (lr-track--task-marker (cdr hit))))
          ((assoc choice actions))
          ((string-empty-p name) nil)
          ((string-match-p "[\n\r]" name) (user-error "Use a single line"))
          ((y-or-n-p (format "Use new activity \"%s\" in %s? "
                             name (file-name-nondirectory lr-track-time-file)))
           (cons name :new)))))

(defcustom lr-track-timeline t
  "Show a visual time range while choosing an end."
  :type 'boolean)

(defcustom lr-track-timeline-ascii nil
  "When non-nil, draw the backfill timeline with ASCII glyphs even when the unicode
block characters are displayable.  (It already falls back to ASCII automatically
when a glyph cannot be shown.)"
  :type 'boolean)

;; The gauge glyphs live as integer codepoints so this source file stays pure ASCII;
;; they are turned into characters only at render time.  Density ramp full > dark >
;; medium > light encodes done > preview > empty even with every face stripped.
(defconst lr-track--tl-glyphs
  '((:fill . #x2588) (:fill2 . #x2593) (:preview . #x2592) (:empty . #x2591)
    (:hour . #x2503) (:half . #x2502))
  "Unicode codepoints for the range and tick marks.")
(defconst lr-track--tl-ascii
  '((:fill . ?#) (:fill2 . ?%) (:preview . ?=) (:empty . ?.) (:hour . ?|) (:half . ?:))
  "Pure-ASCII fallback glyphs, same keys as `lr-track--tl-glyphs'.")

(defface lr-track-backfill-fill '((t :inherit success))
  "Committed (already logged) time in the backfill gauge." :group 'lr-track)
(defface lr-track-backfill-fill-alt
  '((((class color) (min-colors 88)) :foreground "turquoise")
    (((class color)) :foreground "cyan")
    (t :inherit success))
  "Alternate committed segment, so two adjacent logged runs never merge." :group 'lr-track)
(defface lr-track-backfill-preview '((t :inherit warning :weight bold))
  "The tentative segment you are typing at the until-when prompt." :group 'lr-track)
(defface lr-track-backfill-empty '((t :inherit shadow))
  "Unfilled time still to account for in the backfill gauge." :group 'lr-track)
(defface lr-track-backfill-cursor '((t :inherit (bold warning)))
  "The cursor and tentative-end carets in the backfill gauge." :group 'lr-track)
(defface lr-track-backfill-tick-hour '((t :weight bold))
  "Hour tick and its label on the gauge axis." :group 'lr-track)
(defface lr-track-backfill-tick-half '((t :inherit shadow))
  "Half-hour tick and its label on the gauge axis." :group 'lr-track)
(defface lr-track-backfill-task '((t :inherit warning :weight bold))
  "Selected task in the range preview."
  :group 'lr-track)
(defface lr-track-backfill-invalid '((t :inherit error))
  "Shown when the typed until-when does not parse or is out of range." :group 'lr-track)

(defface lr-track-checkin-alert
  '((((class color)) :background "#ff4655" :foreground "#100003" :weight bold)
    (t :inverse-video t :weight bold))
  "Bright phase of the pending check-in badge." :group 'lr-track)
(defface lr-track-checkin-alert-dim
  '((((class color)) :background "#800019" :foreground "#ffffff" :weight bold)
    (t :weight bold))
  "Dark phase of the pending check-in badge." :group 'lr-track)

(defun lr-track--date-time (time)
  "Display TIME with its local date and minute."
  (format-time-string "%a %b %d %H:%M" (seconds-to-time time)))

(defun lr-track--day-time (time hour minute &optional day-offset)
  "Return HOUR:MINUTE on TIME's local date shifted by DAY-OFFSET days."
  (pcase-let ((`(,_ ,_ ,_ ,day ,month ,year . ,_) (decode-time (seconds-to-time time))))
    (float-time (encode-time (list 0 minute hour (+ day (or day-offset 0)) month year)))))

(defun lr-track--ascii-digits (text)
  "Convert Arabic-Indic and Eastern Arabic-Indic digits in TEXT."
  (mapconcat (lambda (ch)
               (char-to-string
                (cond ((<= #x660 ch #x669) (+ ?0 (- ch #x660)))
                      ((<= #x6f0 ch #x6f9) (+ ?0 (- ch #x6f0)))
                      (t ch))))
             text))

(defun lr-track--parse-date-time (input)
  "Parse YYYY-MM-DD HH:MM as a valid local minute, or return nil."
  (let ((s (lr-track--ascii-digits (string-trim input))))
    (when (string-match
           "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)[ T]\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\)\\'" s)
      (let* ((parts (mapcar (lambda (i) (string-to-number (match-string i s))) '(1 2 3 4 5)))
             (time (pcase-let ((`(,year ,month ,day ,hour ,minute) parts))
                     (float-time (encode-time (list 0 minute hour day month year))))))
        (when (equal (replace-regexp-in-string "T" " " s)
                     (format-time-string "%Y-%m-%d %H:%M" (seconds-to-time time)))
          time)))))

(defun lr-track--parse-clock (s)
  "Parse S as a wall-clock time (needs a colon or an am/pm suffix) into (H . MM),
or nil.  Bare numbers are NOT clock times here, they are durations."
  (let (h mm ap)
    (cond
     ((string-match "\\`\\([0-9]\\{1,2\\}\\):\\([0-9]\\{2\\}\\)\\s-*\\(am\\|pm\\)?\\'" s)
      (setq h (string-to-number (match-string 1 s))
            mm (string-to-number (match-string 2 s))
            ap (match-string 3 s)))
     ((string-match "\\`\\([0-9]\\{1,2\\}\\)\\s-*\\(am\\|pm\\)\\'" s)
      (setq h (string-to-number (match-string 1 s)) mm 0 ap (match-string 2 s))))
    (when (and h (or (null ap) (<= 1 h 12)))
      (when ap
        (setq h (cond ((and (equal ap "pm") (< h 12)) (+ h 12))
                      ((and (equal ap "am") (= h 12)) 0)
                      (t h))))
      (when (and (<= 0 h 23) (<= 0 mm 59)) (cons h mm)))))

(defun lr-track--clock-on-day (h mm cursor now)
  "Return the next local H:MM after CURSOR in the window ending at NOW."
  (let ((time (lr-track--day-time cursor h mm)))
    (when (<= time cursor)
      (setq time (lr-track--day-time cursor h mm 1)))
    (and (> time cursor) (<= time (+ now 90.0)) (min time now))))

(defun lr-track--duration-minutes (s)
  "Return minutes for a duration like 90m, 1h30, 1.5h or 2:15, or nil."
  (let ((s (replace-regexp-in-string "[+ \t]" "" s)))
    (cond
     ;; H:MM written as a duration (2:15 = 135m); clock times are routed away earlier
     ((string-match "\\`\\([0-9]+\\):\\([0-9]\\{2\\}\\)\\'" s)
      (+ (* 60.0 (string-to-number (match-string 1 s))) (string-to-number (match-string 2 s))))
     ;; NhMM / NhMMm / N.Nh: hours with optional trailing minutes
     ((string-match "\\`\\([0-9]*\\.?[0-9]+\\)h\\([0-9]*\\)m?\\'" s)
      (+ (* 60.0 (string-to-number (match-string 1 s)))
         (if (> (length (match-string 2 s)) 0) (string-to-number (match-string 2 s)) 0)))
     ;; Nm
     ((string-match "\\`\\([0-9]+\\)m\\'" s) (float (string-to-number (match-string 1 s))))
     ;; bare number = minutes
     ((string-match "\\`[0-9]*\\.?[0-9]+\\'" s) (float (string-to-number s)))
     (t nil))))

(defvar lr-track--picking-duration nil
  "Use exact minute durations when assigning part of a review.")

(defun lr-track--parse-when (input cursor now)
  "Parse INPUT as a dated time, next local clock time, or duration from CURSOR.
For example, use \"2026-12-05 15:30\", \"3:30pm\", \"90m\", or \"now\" for NOW."
  (let* ((s (downcase (lr-track--ascii-digits (string-trim input))))
         (date (lr-track--parse-date-time (upcase s)))
         (hm (lr-track--parse-clock s)))
    (cond
     ((string-empty-p s) nil)
     ((or (member s '("now" "n")) (and lr-track--picking-duration (equal s "all"))) now)
     (date (and (< cursor date) (<= date now) date))
     (hm (lr-track--clock-on-day (car hm) (cdr hm) cursor now))
     (t (when-let* ((mins (lr-track--duration-minutes s))
                    ((> mins 0))
                    (end (+ cursor (* 60.0 mins))))
          (if lr-track--picking-duration
              (and (= mins (floor mins)) (<= end now) end)
            (min now end)))))))

;;;; arrow-key scrubbing (pure core)
;;
;; The arrows author the SAME minibuffer string you could type, so preview,
;; parsing and commit are all unchanged.  The one deliberate choice: an arrow
;; writes a DURATION token ("<N>m", or the literal "now"), NEVER a clock stamp.
;; `lr-track--parse-when' turns "<N>m" into (min now (+ cursor (* 60 N))) with
;; N>0, so a scrubbed value is in (CURSOR, NOW] by construction -- it never
;; reaches `lr-track--clock-on-day', so there is no day-rollover to get wrong
;; and no >24h ambiguity.  An out-of-range end cannot be AUTHORED.

(defconst lr-track--scrub-ladder '(1 2 5 10 15 30 60 120)
  "Step sizes (minutes).  Every element two rungs up is an integer multiple of
the one below (1|5, 2|10, 5|15, 10|30, 15|60, 30|120), so the coarse grid nests
on the fine grid and a coarse landing is always a fine landing.")

(defun lr-track--scrub-steps (cursor now)
  "Return (FINE . COARSE) step minutes for the REMAINING span (CURSOR, NOW].
Choose fine steps from the time that remains, and scale multi-day jumps
by rounding to hours.  Coarse landings also land on the fine grid."
  (let ((minutes (max 1.0 (/ (- now cursor) 60.0))))
    (if (> minutes (* 40 60))
        (let ((fine (* 60 (ceiling (/ minutes (* 40 60))))))
          (cons fine (* 4 fine)))
      (let* ((last (1- (length lr-track--scrub-ladder)))
             (index (cl-position-if (lambda (step) (<= (/ minutes step) 40))
                                    lr-track--scrub-ladder)))
        (cons (nth index lr-track--scrub-ladder)
              (nth (min last (+ index 2)) lr-track--scrub-ladder))))))

(defun lr-track--scrub-target (d0 step dir m minfloor)
  "The next STEP multiple strictly past duration D0 in DIR (+1/-1), clamped to
[MINFLOOR, M].  Below the floor snaps UP to the floor (never to 0); past M
parks at M."
  (let* ((d0 (float d0))                 ; retain fractional minutes
         (d (if (> dir 0)
                (* step (1+ (floor (/ d0 step))))
              (* step (1- (ceiling (/ d0 step)))))))
    (max minfloor (min m (float d)))))

(defun lr-track--scrub-string (contents kind cursor now &optional default)
  "Given the current minibuffer CONTENTS, return the new minibuffer string after
a scrub key KIND (`fine-' `fine+' `coarse-' `coarse+' `home' `end') in the
window (CURSOR, NOW].  Start from DEFAULT or NOW when the input is empty.

Pure: no minibuffer, no side effects.  Result is always exactly one canonical
token -- \"<N>m\" with N>=1, or \"now\" -- so it round-trips through
`lr-track--parse-when' back into (CURSOR, NOW]."
  (let* ((m (max 1.0 (/ (- now cursor) 60.0)))
         (st (lr-track--scrub-steps cursor now))
         (fine (car st)) (coarse (cdr st))
         (minf (min (float fine) m))
         (s (string-trim (or contents "")))
         (base (or (lr-track--parse-when s cursor now) default now))
         (d0 (max 0.0 (min m (/ (- base cursor) 60.0)))))
    (if (eq kind 'end)
        "now"
      (let ((d1 (pcase kind
                  ('home    minf)
                  ('fine-   (lr-track--scrub-target d0 fine   -1 m minf))
                  ('fine+   (lr-track--scrub-target d0 fine   +1 m minf))
                  ('coarse- (lr-track--scrub-target d0 coarse -1 m minf))
                  ('coarse+ (lr-track--scrub-target d0 coarse +1 m minf))
                  (_        d0))))
        (format "%dm" (max 1 (round d1)))))))

;;;; backfill timeline gauge
;;
;; A bottom side window that visualizes the untracked stretch while you answer
;; "until when".  It shows the whole window [gap-start .. now], the runs you have
;; already logged, the cursor (where the next segment starts), the time left, and
;; a LIVE preview of the tentative segment as you type (repainted from a buffer
;; local post-command-hook in the minibuffer).  The answer is still read by the
;; ordinary `read-string', so point never leaves the minibuffer.  Everything here
;; is display-only: only a parse that satisfies (> tm cursor) ever logs anything.

(defvar lr-track--tl-buffer-name " *lr-track backfill*")
(defvar lr-track--tl-model nil
  "Plist for the active gauge: :start :now :cursor :segments :label :width :ascii.
:segments is a list of (LABEL START END) oldest first.  nil when no gauge is up.")
(defvar lr-track--tl-last-sig nil "Debounce token: the last preview state painted.")

(defun lr-track--tl-glyph (key ascii)
  "Character for glyph KEY, from the ASCII set when ASCII, else the unicode set."
  (cdr (assq key (if ascii lr-track--tl-ascii lr-track--tl-glyphs))))

(defun lr-track--tl-use-ascii ()
  "Whether to draw the gauge in ASCII (toggle on, or a glyph is not displayable)."
  (or lr-track-timeline-ascii
      (not (cl-every (lambda (c) (char-displayable-p (cdr c))) lr-track--tl-glyphs))))

(defun lr-track--tl-col (tm start total width)
  "Column (0..WIDTH) for absolute time TM in the window [START, START+TOTAL]."
  (if (<= total 0) 0
    (max 0 (min width (round (* (/ (- tm start) (float total)) width))))))

(defun lr-track--tl-width (win)
  "Bar width: the side window body minus a margin, clamped to keep it one line."
  (max 24 (min 48 (- (if (window-live-p win) (window-body-width win) 62) 2))))

(defun lr-track--tl-window () (get-buffer-window lr-track--tl-buffer-name t))

;; --- rows ---------------------------------------------------------------

(defun lr-track--tl-bar (model preview-end)
  "The proportional bar row: filled runs, an optional PREVIEW-END run, remaining."
  (let* ((start (plist-get model :start)) (now (plist-get model :now))
         (cursor (plist-get model :cursor)) (segs (plist-get model :segments))
         (w (plist-get model :width)) (ascii (plist-get model :ascii))
         (total (- now start))
         (cur-col (lr-track--tl-col cursor start total w))
         (cells (make-vector w nil)))
    (dotimes (i w) (aset cells i (cons (lr-track--tl-glyph :empty ascii) 'lr-track-backfill-empty)))
    ;; filled segments as boundary columns B[0..n] tiling [0, cur-col) exactly, then a
    ;; 1-column floor so a tiny segment never vanishes (it borrows a column from the
    ;; run before it), applied backward and then re-clamped monotone.
    (let* ((n (length segs)) (b (make-vector (1+ n) 0)))
      (aset b n cur-col)
      (cl-loop for i from 1 below n
               do (aset b i (min cur-col (max (aref b (1- i))
                                              (lr-track--tl-col (nth 2 (nth (1- i) segs)) start total w)))))
      (cl-loop for i from n downto 1
               for seg = (nth (1- i) segs)
               when (and (> (nth 2 seg) (nth 1 seg)) (< (- (aref b i) (aref b (1- i))) 1))
               do (aset b (1- i) (max 0 (1- (aref b i)))))
      (cl-loop for i from 1 to n do (aset b i (max (aref b i) (aref b (1- i)))))
      (cl-loop for i from 0 below n
               for evenp = (cl-evenp i)
               for ch = (lr-track--tl-glyph (if evenp :fill :fill2) ascii)
               for face = (if evenp 'lr-track-backfill-fill 'lr-track-backfill-fill-alt)
               do (cl-loop for c from (aref b i) below (aref b (1+ i))
                           do (aset cells c (cons ch face)))))
    (when (and preview-end (> preview-end cursor))
      (let ((pcol (min w (max cur-col (lr-track--tl-col preview-end start total w))))
            (ch (lr-track--tl-glyph :preview ascii)))
        (cl-loop for i from cur-col below pcol do (aset cells i (cons ch 'lr-track-backfill-preview)))))
    (cl-loop for cell across cells
             concat (propertize (char-to-string (car cell)) 'face (cdr cell)))))

(defun lr-track--tl-caret-row (model preview-end)
  "Show the cursor and preview end with their times."
  (let* ((start (plist-get model :start)) (now (plist-get model :now))
         (cursor (plist-get model :cursor)) (w (plist-get model :width))
         (total (- now start)) (len (+ w 12)) (vec (make-vector len ?\s)) (spans nil))
    (cl-flet ((place (tm)
                (let ((col (min (1- len) (lr-track--tl-col tm start total w)))
                      (lbl (lr-track--ts-hm tm)))
                  (aset vec col ?^)
                  (cl-loop for i from 0 below (length lbl)
                           when (< (+ col 2 i) len) do (aset vec (+ col 2 i) (aref lbl i)))
                  (push (cons col (min len (+ col 2 (length lbl)))) spans))))
      (place cursor)
      (when (and preview-end (> preview-end cursor)) (place preview-end)))
    (let ((row (concat vec)))
      (dolist (sp spans) (put-text-property (car sp) (cdr sp) 'face 'lr-track-backfill-cursor row))
      (string-trim-right row))))

(defun lr-track--tl-header (model preview-end invalid)
  "Header row: the window, total, and a live logged / typing / left readout."
  (let* ((start (plist-get model :start)) (now (plist-get model :now))
         (cursor (plist-get model :cursor))
         (previewing (and preview-end (> preview-end cursor)))
         (left (if previewing (- now preview-end) (- now cursor))))
    (concat
     (format "Time range   %s to %s\n %s assigned" (lr-track--date-time start) (lr-track--date-time now)
             (lr-track--fmt-dur (/ (- cursor start) 60.0)))
     (cond (previewing (concat ", " (propertize (concat "proposed " (lr-track--fmt-dur (/ (- preview-end cursor) 60.0)))
                                                'face 'lr-track-backfill-preview)))
           (invalid (concat ", " (propertize "invalid end time" 'face 'lr-track-backfill-invalid)))
           (t ""))
     "   "
     (propertize (concat "left " (lr-track--fmt-dur (/ left 60.0)))
                 'face (if previewing 'lr-track-backfill-preview 'lr-track-backfill-empty)))))

(defun lr-track--tl-tick-step (total w)
  "Minutes between axis ticks so adjacent labels never collide (need >= 6 columns)."
  (let ((per-col (/ total (float w))))
    (or (seq-find (lambda (m) (>= (/ (* m 60.0) per-col) 6.0)) '(30 60 120 180 360)) 360)))

(defun lr-track--tl-ticks (start now step-min)
  "List of (TIME . HOURP) axis ticks at STEP-MIN spacing within [START, NOW]."
  (let* ((res nil) (d (decode-time (seconds-to-time start))))
    (setf (nth 0 d) 0)
    (let* ((mod (+ (* 60 (nth 2 d)) (nth 1 d)))
           (rem (% mod step-min))
           (bump (if (zerop rem) 0 (- step-min rem)))
           (t0 (+ (float-time (encode-time d)) (* bump 60))))
      (while (<= t0 (+ now 1))
        (when (>= t0 start)
          (push (cons t0 (zerop (nth 1 (decode-time (seconds-to-time t0))))) res))
        (setq t0 (+ t0 (* step-min 60)))))
    (nreverse res)))

(defun lr-track--tl-day-ticks (start end width)
  "Return midnight ticks spaced to fit a multi-day axis of WIDTH columns."
  (let ((stride (max 1 (ceiling (/ (- end start) (* 86400.0 (/ width 6))))))
        (offset (if (= start (lr-track--day-time start 0 0)) 0 1))
        ticks)
    (let ((time (lr-track--day-time start 0 0 offset)))
      (while (<= time end)
        (push (cons time t) ticks)
        (cl-incf offset stride)
        (setq time (lr-track--day-time start 0 0 offset))))
    (nreverse ticks)))

(defun lr-track--tl-axis (model)
  "The two axis rows (labels, ticks), or nil when the window is too narrow."
  (let* ((start (plist-get model :start)) (now (plist-get model :now))
         (w (plist-get model :width)) (ascii (plist-get model :ascii)) (total (- now start)))
    (when (>= w 40)
      (let* ((days (>= total 86400.0))
             (ticks (if days (lr-track--tl-day-ticks start now w)
                      (lr-track--tl-ticks start now (lr-track--tl-tick-step total w))))
             (lvec (make-vector w ?\s)) (tvec (make-vector w ?\s)) (ls nil) (ts nil))
        (dolist (tk ticks)
          (let* ((tm (car tk)) (hourp (cdr tk))
                 (col (min (1- w) (lr-track--tl-col tm start total w)))
                 (lbl (if days (format-time-string "%m-%d" (seconds-to-time tm))
                        (lr-track--ts-hm tm)))
                 (lstart (max 0 (min (- w (length lbl)) col))))
            (aset tvec col (lr-track--tl-glyph (if hourp :hour :half) ascii))
            (push (list col hourp) ts)
            (when (cl-loop for i from lstart below (+ lstart (length lbl))
                           always (eq (aref lvec i) ?\s))
              (dotimes (i (length lbl)) (aset lvec (+ lstart i) (aref lbl i)))
              (push (list lstart (+ lstart (length lbl)) hourp) ls))))
        (let ((lrow (concat lvec)) (trow (concat tvec)))
          (dolist (sp ts) (put-text-property (car sp) (1+ (car sp))
                                             'face (if (cadr sp) 'lr-track-backfill-tick-hour 'lr-track-backfill-tick-half) trow))
          (dolist (sp ls) (put-text-property (nth 0 sp) (nth 1 sp)
                                             'face (if (nth 2 sp) 'lr-track-backfill-tick-hour 'lr-track-backfill-tick-half) lrow))
          (list (string-trim-right lrow) (string-trim-right trow)))))))

(defun lr-track--tl-legend (model)
  "The done-legend row listing each logged segment in bar order, oldest first."
  (let ((segs (plist-get model :segments)))
    (if (null segs) (propertize "done: nothing yet" 'face 'shadow)
      (let* ((parts (mapcar (lambda (seg)
                              (format "%s %s to %s %s" (nth 0 seg)
                                      (lr-track--date-time (nth 1 seg)) (lr-track--date-time (nth 2 seg))
                                      (lr-track--fmt-dur (/ (- (nth 2 seg) (nth 1 seg)) 60.0))))
                            segs))
             (maxw (max 20 (- (plist-get model :width) 0)))
             (dropped 0))
        (while (and (> (length parts) 1)
                    (> (length (string-join parts ", ")) (* 2 maxw)))
          (setq parts (cdr parts) dropped (1+ dropped)))
        (concat (propertize "done: " 'face 'shadow)
                (when (> dropped 0) (propertize (format "(+%d more) " dropped) 'face 'shadow))
                (string-join parts ", "))))))

(defun lr-track--tl-nowline (model preview-end invalid)
  "Show the current selection and the local dates of its proposed range."
  (let ((label (plist-get model :label)) (cursor (plist-get model :cursor)))
    (concat
     (propertize "now: " 'face 'shadow)
     (cond
      ((and preview-end (> preview-end cursor))
       (format "%s to %s (%s)" (lr-track--date-time cursor) (lr-track--date-time preview-end)
               (lr-track--fmt-dur (/ (- preview-end cursor) 60.0))))
      (invalid (propertize "that time is not in range" 'face 'lr-track-backfill-invalid))
      (label (format "from %s, until when?" (lr-track--date-time cursor)))
      (t (format "pick what you were doing from %s onward" (lr-track--date-time cursor))))
     (when label (concat "  " (propertize label 'face 'lr-track-backfill-task))))))

(defun lr-track--tl-footer (model)
  "Scrub help row for the until-when prompt: the LIVE fine/coarse step sizes and
the keys.  Kept plain ASCII and arrow-free on purpose (the whole file is)."
  (let* ((cursor (plist-get model :cursor)) (now (plist-get model :now))
         (st (lr-track--scrub-steps cursor now)))
    (propertize
     (format "Left/Right %s   Up/Down %s   Home shortest   End range end"
             (lr-track--fmt-dur (car st)) (lr-track--fmt-dur (cdr st)))
     'face 'shadow)))

;; --- window + render ----------------------------------------------------

(defun lr-track--tl-render (model preview-end invalid)
  "Display MODEL with optional PREVIEW-END and INVALID flag."
  (let ((buf (get-buffer lr-track--tl-buffer-name)))
    (when (buffer-live-p buf)
      (let* ((axis (lr-track--tl-axis model))
             (rows (delq nil (list (lr-track--tl-header model preview-end invalid)
                                   (nth 0 axis) (nth 1 axis)
                                   (lr-track--tl-bar model preview-end)
                                   (lr-track--tl-caret-row model preview-end)
                                   (lr-track--tl-legend model)
                                   (lr-track--tl-nowline model preview-end invalid)
                                   ;; scrub help only on the until-when prompt
                                   (and (plist-get model :label)
                                        (lr-track--tl-footer model))))))
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert " " (string-join rows "\n ") "\n"))
          (goto-char (point-min)))
        (let ((win (lr-track--tl-window)))
          (when (window-live-p win) (ignore-errors (fit-window-to-buffer win 10 4))))))))

(defun lr-track--tl-show ()
  "Create and display the gauge side window (nil if it cannot be shown).
Mark new windows in a dedicated slot for deletion on exit."
  (with-demoted-errors "lr-track timeline: %S"
    (let ((buf (get-buffer-create lr-track--tl-buffer-name)))
      (with-current-buffer buf
        (setq buffer-read-only t truncate-lines t mode-line-format nil)
        (setq-local cursor-type nil))
      (let* ((before (window-list nil 'no-minibuf))
             (win (or (ignore-errors
                        (display-buffer-in-side-window
                         buf '((side . bottom) (slot . -100) (window-height . 9)
                               (window-parameters . ((no-other-window . t) (no-delete-other-windows . t))))))
                      (ignore-errors (display-buffer-at-bottom buf '((window-height . 9)))))))
        (when (and (window-live-p win) (not (memq win before)))
          (set-window-parameter win 'lr-track-gauge t)))   ; mark it as OURS to delete
      buf)))

(defun lr-track--tl-begin (start now)
  "Open the gauge for the window [START, NOW].  No-op when the gauge is disabled."
  (when lr-track-timeline
    (let ((buf (lr-track--tl-show)))
      (when (and buf (lr-track--tl-window))
        (setq lr-track--tl-model
              (list :start start :now now :cursor start :segments nil :label nil
                    :width (lr-track--tl-width (lr-track--tl-window))
                    :ascii (lr-track--tl-use-ascii))
              lr-track--tl-last-sig nil)
        (lr-track--tl-render lr-track--tl-model nil nil)))))

(defun lr-track--tl-update (cursor segments label &optional default)
  "Advance the gauge to CURSOR with SEGMENTS and preview LABEL through DEFAULT."
  (when lr-track--tl-model
    (setf (plist-get lr-track--tl-model :cursor) cursor
          (plist-get lr-track--tl-model :segments) segments
          (plist-get lr-track--tl-model :label) label
          (plist-get lr-track--tl-model :default) default
          (plist-get lr-track--tl-model :width) (lr-track--tl-width (lr-track--tl-window))
          lr-track--tl-last-sig nil)
    (lr-track--tl-render lr-track--tl-model default nil)))

(defun lr-track--tl-end ()
  "Restore any reused window and delete only a window created for the gauge."
  (let ((win (lr-track--tl-window)))
    (when (window-live-p win)
      (if (window-parameter win 'lr-track-gauge)
          (ignore-errors (delete-window win))
        (ignore-errors (quit-restore-window win 'bury)))))
  (when (get-buffer lr-track--tl-buffer-name) (kill-buffer lr-track--tl-buffer-name))
  (setq lr-track--tl-model nil lr-track--tl-last-sig nil))

(defun lr-track--tl-post-command ()
  "Buffer-local minibuffer hook: reparse the input and repaint the live preview."
  (when (and lr-track--tl-model (minibufferp) (buffer-live-p (get-buffer lr-track--tl-buffer-name)))
    (with-demoted-errors "lr-track timeline: %S"
      (let* ((s (string-trim (minibuffer-contents)))
             (empty (string-empty-p s))
             (cursor (plist-get lr-track--tl-model :cursor))
             (now (plist-get lr-track--tl-model :now))
             (tm (if empty (plist-get lr-track--tl-model :default)
                   (lr-track--parse-when s cursor now)))
             (valid (and (numberp tm) (> (lr-track--clock-minutes cursor tm) 0)))
             (invalid (and (not empty) (not valid)))
             (sig (cond (valid tm) (invalid 'invalid) (t 'idle))))
        (unless (equal sig lr-track--tl-last-sig)
          (setq lr-track--tl-last-sig sig)
          (lr-track--tl-render lr-track--tl-model (and valid tm) invalid))))))

;;;; the until-when prompt (with the live gauge)

(defvar lr-track--scrub-range nil "Start, end and default for the active time prompt.")

(defun lr-track--scrub (kind)
  "Rewrite the minibuffer with the scrubbed end for KIND.  Thin wrapper over the
pure `lr-track--scrub-string'; the existing post-command hook repaints."
  (when (and lr-track--scrub-range (minibufferp))
    (let ((new (apply #'lr-track--scrub-string (minibuffer-contents) kind lr-track--scrub-range)))
      (delete-minibuffer-contents)
      (insert new))))

(defconst lr-track--scrub-map
  (let ((km (make-sparse-keymap)))
    ;; right/up = later, left/down = earlier; home = shortest, end = now.
    ;; Installed via a COMPOSED map (never by mutating the shared
    ;; `minibuffer-local-map'), so nothing leaks into later minibuffers.
    ;;
    ;; These reach `lr-track--scrub' because this config leaves evil OUT of the
    ;; minibuffer: `evil-want-minibuffer' and `evil-collection-setup-minibuffer'
    ;; are both nil, so `evil-initialize' skips `evil-local-mode' here
    ;; (evil-core.el) and there is no `evil-motion-state-map' to shadow the
    ;; arrows.  It is NOT the key encoding that saves us -- evil DOES bind the
    ;; arrow EVENTS in motion state (evil-maps.el).  If evil-in-the-minibuffer
    ;; is ever enabled, ESC into normal/motion state would revert these to evil
    ;; motions (insert state still falls through to scrub, and typing always
    ;; works, so there is no data risk -- only dead scrub keys until you type).
    (dolist (b '(([left]  fine-)  ([right] fine+)
                 ([down]  coarse-)([up]    coarse+)
                 ([home]  home)   ([end]   end)))
      (let ((kind (cadr b)))
        (define-key km (car b) (lambda () (interactive) (lr-track--scrub kind)))))
    km)
  "Minibuffer overlay for the until-when prompt.  Composed OVER the live map, so
RET, C-g, self-insert, C-a/C-e/C-k and history (M-p/M-n) all fall through.")

(defun lr-track--read-until (cursor now &optional segments label default action duration)
  "Read an end in (CURSOR, NOW] for LABEL after completed SEGMENTS.
Empty input returns DEFAULT.  ACTION describes the empty-input action.
With DURATION, emphasize the amount and save each accepted selection."
  (let* ((label (or label "activity"))
         (action (or action (if default (format "use %s" (lr-track--date-time default))
                              "keep clock running")))
         (prompt
          (cond ((eq duration 'amount)
                 (format "How long from %s?  [%s]  Arrows, 1h15 or all   %s left  "
                         (lr-track--ts-hm cursor) (lr-track--fmt-dur (/ (- default cursor) 60.0))
                         (lr-track--fmt-dur (/ (- now cursor) 60.0))))
                (duration
                 (format "%s   How long?  Arrows, 30m or 2h   Blank to %s  "
                         (truncate-string-to-width label 24) action))
                (t
                 (format "End %s  %s to %s   Arrows or time   Blank to %s  "
                         (truncate-string-to-width label 24) (lr-track--ts-hm cursor)
                         (lr-track--ts-hm now) action))))
         (lr-track--picking-duration duration)
         (lr-track--scrub-range (list cursor now default)))
    (lr-track--tl-update cursor segments label default)
    (catch 'ok
      (while t
        (let ((s (string-trim
                  (minibuffer-with-setup-hook
                      (lambda ()
                        (when lr-track--tl-model
                          (add-hook 'post-command-hook #'lr-track--tl-post-command nil t))
                        (use-local-map
                         (make-composed-keymap lr-track--scrub-map (current-local-map))))
                    (read-string prompt)))))
          (if (string-empty-p s) (throw 'ok default)
            (let ((tm (lr-track--parse-when s cursor now)))
              (if (and (numberp tm) (> (lr-track--clock-minutes cursor tm) 0))
                  (throw 'ok tm)
                (if duration
                    (message "Choose 1m to %s or type all."
                             (lr-track--fmt-dur (/ (- now cursor) 60.0)))
                  (message "Enter a time in range, e.g. %s or 40m."
                           (format-time-string "%Y-%m-%d %H:%M" (seconds-to-time now))))
                (sit-for 1.3)))))))))

(defun lr-track--read-clock-end (start task action)
  "Use the timeline to select an end for TASK, with ACTION on empty input."
  (let ((now (float-time)))
    (unwind-protect
        (progn
          (lr-track--tl-begin start now)
          (lr-track--read-until start now nil task nil action))
      (lr-track--tl-end))))


(provide 'lr-track)
;;; lr-track.el ends here
