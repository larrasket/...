;;; lr-track.el --- World-class attention tracking + accountability coach -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; A background coach that watches what you are actually doing and keeps your
;; clock honest.  Every tick it senses:
;;
;;   - system idle       (macOS HID, via ioreg -r)   : at the machine?
;;   - Emacs idle        (current-idle-time)          : in Emacs?
;;   - frame focus                                    : Emacs frontmost?
;;   - a wall-clock gap between ticks                 : did it sleep?
;;
;; and classifies you into one of: engaged / reading / elsewhere / away / slept.
;; "elsewhere" = at the machine but not in Emacs; "away" = not at the machine;
;; "slept" = the laptop was asleep.  The distinction between elsewhere and away
;; is the whole point of reading HID idle separately from Emacs idle.
;;
;; WHAT IT GIVES YOU
;;   - a modeline badge of your current state + minutes in it
;;   - `lr-track-status' (SPC d s): a plain-language read of what you are doing
;;   - an ORG activity log (`lr-track-activity-file'): each engaged / elsewhere /
;;     away / asleep episode is a native CLOCK line under a per-state heading, so
;;     `org-clock-report' / a clocktable answers "how engaged was I this week?"
;;   - TRUSTWORTHY CLOCKS: if you go away or the machine sleeps while a clock is
;;     running, the clock is auto-closed at the moment you actually left (idle
;;     time subtracted), never at "now"; a clock running past 4h is capped.
;;   - NUDGES (accountability coach): if you are clocked into one task but have
;;     been out of Emacs for a while, it tells you, escalating modeline to
;;     banner, with a daily interruption budget so it never spams you.
;;
;; WHERE STATE LIVES.  Facts about your work are org: the activity episodes are
;; CLOCK lines in `lr-track-activity-file'; your task time is your real task
;; clocks.  Everything else (the probe cache, the current-state, the nudge
;; budget) is in-memory only and is *meant* to be recomputed each session, so
;; this module writes NO sidecar file at all.
;;
;; The CLOCK-mutating code (auto clock-out) carries the exact defenses that make
;; the previous sidecar prototype's clock honest: a 60s floor and whole-interval
;; cancel so a close can never round to 0:00 and get DELETED by
;; `org-clock-out-remove-zero-time-clocks'; float-only clamping; a close time
;; that is never "now"; a post-condition check so a silent abort is reported as
;; failed; and it never saves the buffer (a save would run this config's three
;; before-save rewriters and push into iCloud).

;;; Code:

(require 'cl-lib)
(require 'seq)

;; Soft deps: read live, never required at load, so enabling the mode never
;; forces org to load at startup.
(declare-function org-clocking-p "org-clock" ())
(declare-function org-clock-out "org-clock" (&optional switch-to-state fail-quietly at-time))
(declare-function org-clock-cancel "org-clock" ())
(declare-function org-log-beginning "org" (&optional create))
(declare-function org-back-to-heading "org" (&optional invisible-ok))
;; used by the live clock line (`lr-track--advance-clock-line')
(declare-function org-clock-update-time-maybe "org-clock" ())
(declare-function org-end-of-subtree "org" (&optional invisible-ok to-heading))
(declare-function org-entry-end-position "org" ())
(declare-function org-time-string-to-seconds "org" (s))
(declare-function org-time-string-to-time "org" (s))
(defvar org-clock-hd-marker)
(defvar org-clock-start-time)
(defvar org-clock-out-time)
(defvar org-clock-current-task)
(defvar org-clock-in-resume)
(defvar org-clock-continuously)
(defvar org-clock-leftover-time)
(defvar org-clock-auto-clock-resolution)
(defvar org-clock-out-remove-zero-time-clocks)
(defvar org-clock-out-removed-last-clock)
(defvar org-log-into-drawer)
(defvar org-clock-idle-time)
(defvar org-clock-out-switch-to-state)
(defvar org-clock-rounding-minutes)
(defvar org-log-note-clock-out)

(defgroup lr-track nil
  "Attention tracking and accountability coaching."
  :group 'org :prefix "lr-track-")

;;;; thresholds

(defcustom lr-track-activity-file "~/roam/main/activity.org"
  "Org file where engaged/elsewhere/away/asleep episodes accrue as CLOCK lines."
  :type 'file)

(defcustom lr-track-away-seconds 600.0
  "System (HID) idle seconds at/above which you count as `away' from the machine."
  :type 'number)

(defcustom lr-track-elsewhere-emacs-idle 180.0
  "Emacs idle seconds at/above which, with low system idle, you are `elsewhere'."
  :type 'number)

(defcustom lr-track-elsewhere-sys-idle 120.0
  "System idle must be below this for `elsewhere' (you are at the machine)."
  :type 'number)

(defcustom lr-track-engaged-emacs-idle 60.0
  "Emacs idle below this counts as `engaged'."
  :type 'number)

(defcustom lr-track-slept-tick-multiple 3.0
  "A wall-clock gap larger than this many tick intervals means the machine slept."
  :type 'number)

(defcustom lr-track-autoout-floor-seconds 60.0
  "Minimum length of an auto-closed clock interval.
Load-bearing: `org-clock-out-remove-zero-time-clocks' is t and `org-clock-out'
writes minute resolution, so a sub-minute close rounds to 0:00 and DELETES the
CLOCK line.  This floor makes that unreachable."
  :type 'number)

(defcustom lr-track-max-clock-seconds 14400.0
  "A running clock longer than this (4h) is auto-capped (D1b ceiling)."
  :type 'number)

(defcustom lr-track-auto-clock-out nil
  "When non-nil, auto-close the clock on away/slept/4h-ceiling (idle subtracted).
Default nil: the clock is closed ONLY by you (explicitly, or via the check-in when
you say where you were).  The coach still NOTIFIES about away/slept/4h and the
check-in still asks on return, but it NEVER touches the CLOCK line on its own.
Set this non-nil to opt back into automatic clock surgery.

You almost certainly want `lr-track-live-clock-line' instead: it removes the
REASON for clock surgery rather than automating it."
  :type 'boolean)

(defcustom lr-track-live-clock-line t
  "Keep the running clock's CLOCK line CLOSED at all times.

org writes `CLOCK: [start]' and leaves it open until something closes it.
Forget once -- or lose the session -- and that line is a claim with no end.
That is how 299 intervals here came to hold 48.9% of all clocked hours.

With this on, the tick advances the line's TRAILING stamp while you are actually
working, so it always reads `CLOCK: [start]--[last-active] =>  H:MM'.  Stop
working and it just stops growing, at the last moment you were really there.

The point is what it does NOT do.  It never closes the clock, never rewrites a
stamp backwards, never asks you anything, and never saves the buffer.  There is
simply no dangling line left to forget, so no surgery is needed to fix one --
which is why this is the answer to \"shit should be explicit\" rather than a
violation of it.  You still clock out yourself, and an explicit clock-out
extends the line to the real end time (verified against org, not assumed).

nil restores plain org behaviour."
  :type 'boolean)

(defcustom lr-track-autosave-clock t
  "Save the clocked org file after the live clock line is advanced.

Without this the advanced line lives only in the buffer until your next manual
save, so a crash loses it and the on-disk line is stale -- which undercuts the
whole point of `lr-track-live-clock-line'.  With it on, every advance (about
once a minute while you work, since same-minute ticks are no-ops) is flushed to
disk.

The save goes through `lr-track--save-buffer', which NEUTRALISES this config's
three before-save rewriters (toc-org-insert-toc, vulpea-project-update-tag,
org-roam-link-replace-all): it is a clean write of the clock advance, never a
reformat, and never runs an org-roam reindex on a timer.  Only the one clocked
buffer is ever saved; no other buffer is touched.

This deliberately reverses the usual \"never save an org buffer from a timer\"
stance.  That is safe here because only this machine writes `~/roam' (no iCloud
merge to lose) and the write is a neutralised flush.  nil restores the
save-only-by-you behaviour."
  :type 'boolean)

(defcustom lr-track-away-nudge-seconds 0.0
  "Seconds after you're detected AWAY (machine idle) before the coach checks in.
0 = check in as soon as you cross the away threshold (already ~10 min idle)."
  :type 'number)

(defcustom lr-track-away-close-seconds 300.0
  "Seconds you must stay AWAY before the clock is auto-closed (when
`lr-track-auto-clock-out'), closing at when you actually left."
  :type 'number)

(defcustom lr-track-elsewhere-checkin-seconds nil
  "If set, banner-check-in while clocked but OUTSIDE Emacs this long.
Use `lr-track-checkin-on-return' to show the reminder inside Emacs.
A number enables the separate banner."
  :type '(choice (const :tag "Disabled" nil) number))

(defcustom lr-track-checkin-on-return t
  "Ask for a check-in when you come back to Emacs after an absence.
Use SPC d j if you leave the check-in pending."
  :type 'boolean)

(defcustom lr-track-checkin-after-seconds 180.0
  "Minimum seconds out of Emacs (unfocused) before a return triggers the check-in."
  :type 'number)

(defcustom lr-track-checkin-cooldown 300.0
  "Minimum seconds between new return check-in reminders."
  :type 'number)

(defcustom lr-track-checkin-on-startup t
  "Ask for a check-in at startup.
Use SPC d j if you leave the check-in pending."
  :type 'boolean)

(defcustom lr-track-log-activity nil
  "When non-nil, log raw attention episodes (engaged/elsewhere/away/asleep) as
CLOCK lines in `lr-track-activity-file'.  OFF by default: time belongs on your
real tasks (via the check-in), not dumped into a synthetic activity file."
  :type 'boolean)

(defcustom lr-track-snooze-seconds 900.0
  "How long `lr-track-resolve's snooze silences nudges AND auto-close."
  :type 'number)

(defcustom lr-track-interval-clocked 30.0 "Tick seconds while a clock runs." :type 'number)
(defcustom lr-track-interval-idle 120.0 "Tick seconds while no clock runs." :type 'number)
(defcustom lr-track-degraded-interval 300.0 "Backoff tick seconds after repeated phase failures." :type 'number)

(defcustom lr-track-daily-banner-budget 14
  "Maximum coach banners per day (modeline nudges are free and uncounted)."
  :type 'integer)

(defcustom lr-track-category-cooldown 300.0
  "Minimum seconds between banners of the same category."
  :type 'number)

(defcustom lr-track-timeline t
  "When non-nil, the backfill check-in shows a live timeline gauge in a side window
so you can SEE the untracked stretch, what is already filled, where the cursor is,
how much time is left, and a preview of the segment as you type \"until when\"."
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
  "Unicode codepoints for the backfill gauge (FULL/DARK/MEDIUM/LIGHT block, heavy/light bar).")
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
  "The task name this prompt is filling (the one word that answers what am I filling)."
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

;; probe cache tuning
(defconst lr-track--ioreg-args '("-r" "-c" "IOHIDSystem" "-d" "1" "-w" "0")
  "ioreg args for the HID idle probe.  `-r' is MANDATORY: without it ioreg prints
only the registry root and HIDIdleTime never appears, so `away' silently becomes
unreachable and no clock is ever auto-closed.  Do not \"tidy\" this list.")
(defconst lr-track--hid-idle-max-seconds 2592000.0 "30-day sanity bound on parsed HID idle.")
(defvar lr-track--sense-respawn-seconds 25.0 "Do not re-probe if the cached HID sample is younger than this.")
(defvar lr-track--sense-stale-seconds 60.0
  "A cached HID sample older than this reads as `unknown'.
Deliberately > respawn AND > the clocked tick interval: the probe is async, so
each tick classifies on the PREVIOUS tick's sample; a single threshold would
collapse every classification to unknown.")
(defvar lr-track--sense-timeout-seconds 5.0 "Watchdog: kill a probe that has not exited within this.")
(defvar lr-track--sense-max-failures 3 "Consecutive probe failures before the probe is deemed unhealthy.")

;;;; module state

(defvar lr-track--interval lr-track-interval-idle "Current tick interval (seconds).")
(defvar lr-track--last-tick nil "`float-time' the current interval was armed at.")
(defvar lr-track--generation 0 "Monotonic token; a stale timer no-ops when its generation differs.")
(defvar lr-track--timer nil "The single tick timer.")

(defvar lr-track--sys-idle-value 'unknown "Last HID idle sample (float seconds) or `unknown'.")
(defvar lr-track--sys-idle-stamp nil "`float-time' the HID sample was captured.")
(defvar lr-track--sys-idle-process nil "The one in-flight probe, or nil.")
(defvar lr-track--sys-idle-watchdog nil "Watchdog timer for the in-flight probe.")
(defvar lr-track--sense-failures 0 "Consecutive probe failures.")

(defvar lr-track--focused-p t "Non-nil when some frame has focus; defaults t (a shrug counts as focused).")
(defvar lr-track--unfocused-since nil "Float time Emacs last lost focus, for the return check-in.")
(defvar lr-track--last-checkin 0.0 "Float time of the last return check-in reminder.")
(defvar lr-track--pending-checkin-context nil "Context of the pending check-in reminder.")
(defvar lr-track--checkin-since nil "Earliest known start time for the pending check-in.")
(defvar lr-track--checkin-until nil "Upper bound of a pending review when a new clock has started.")
(defvar lr-track--checkin-timer nil "Timer for the next automatic check-in attempt.")
(defvar lr-track--checkin-auto-armed nil "Whether the pending reminder can still open automatically.")
(defvar lr-track--automatic-checkin nil "Non-nil when a timer opened the check-in.")
(defvar lr-track--automatic-checkin-frame nil "Frame reading the automatic review choice, if any.")

(defvar lr-track--tick-attention '(:state unknown) "This tick's raw classification.")
(defvar lr-track--last-state nil "Previous tick's raw state (for hysteresis).")
(defvar lr-track--stable-state 'unknown "Confirmed (2-tick) state, or a transient class.")
(defvar lr-track--stable-since nil "`float-time' the stable state began.")
(defvar lr-track--last-engaged nil "`float-time' of the last engaged/reading tick.")

(defvar lr-track--episode nil "Current activity episode: (:state SYM :start FLOAT).")
(defvar lr-track--incidents nil "Alist of active coach incidents: (KEY :since FLOAT :level N).")
(defvar lr-track--budget-day nil "Day index the banner budget was last reset for.")
(defvar lr-track--budget-spent 0 "Banners delivered today.")
(defvar lr-track--cooldowns nil "Alist (CATEGORY . last-float).")
(defvar lr-track--modeline-cache "" "Current tracker badge for the mode line.")
(defvar lr-track--checkin-pulse-timer nil "Redraw timer for a pending check-in.")
(defvar lr-track--phase-failures nil "Alist (PHASE . consecutive-failures).")

(defconst lr-track--phases '(sense live-clock heartbeat activity nudge modeline)
  "Ordered tick phases; order is behavioral.
`live-clock' runs straight after `sense' so the clock line is advanced from the
state this tick just measured, and BEFORE `nudge', so a nudge that reads the
clock sees the line already up to date.")
(defconst lr-track--phase-failure-limit 3 "Consecutive failures before a phase is disabled + tick backs off.")
(defvar lr-track--modeline-form '(:eval (lr-track--modeline-string)) "Literal appended to `global-mode-string'.")

(defvar lr-track--state nil "In-memory mirror of the heartbeat sidecar plist.")
(defvar lr-track--state-prev nil "Sidecar plist as read at enable (for crash recovery).")
(defvar lr-track--recovered nil "Non-nil once startup crash recovery has run this session.")

;;;; sensing

(defun lr-track--parse-hid-idle (output)
  "Parse HIDIdleTime (nanoseconds) out of ioreg OUTPUT; return seconds or `unknown'.
Every failure mode returns `unknown', NEVER 0 (0 means input-now and would make
`away' permanently unreachable) and NEVER a wild value."
  (if (not (stringp output))
      'unknown
    (if (not (string-match
              "^[ \t]*\"HIDIdleTime\"[ \t]*=[ \t]*\\([0-9]+\\)[ \t]*$" output))
        'unknown
      (let ((secs (/ (string-to-number (match-string 1 output)) 1e9)))
        (if (and (>= secs 0.0) (< secs lr-track--hid-idle-max-seconds)) secs 'unknown)))))

(defun lr-track-emacs-idle-seconds ()
  "Seconds since Emacs last read input.
Must be (float-time (or (current-idle-time) 0)); (car (current-idle-time)) is 0
even at real idle because the seconds live in the low-order slot."
  (float-time (or (current-idle-time) 0)))

(defun lr-track--focus-change (&rest _)
  "Recompute `lr-track--focused-p' (`unknown' counts as focused) and, when Emacs
regains focus after a real absence, queue a return check-in reminder."
  (let ((was lr-track--focused-p))
    (setq lr-track--focused-p
          (and (seq-some (lambda (f) (memq (frame-focus-state f) '(t unknown))) (frame-list)) t))
    (cond
     ((and was (not lr-track--focused-p))          ; just left Emacs
      (setq lr-track--unfocused-since (float-time)))
     ((and (not was) lr-track--focused-p)           ; just came back to Emacs
      (when (and lr-track-checkin-on-return
                 lr-track--unfocused-since
                 (>= (- (float-time) lr-track--unfocused-since) lr-track-checkin-after-seconds))
        (lr-track--trigger-checkin 'return lr-track--unfocused-since))
      (setq lr-track--unfocused-since nil)))
    (if lr-track--focused-p
        (lr-track--schedule-automatic-checkin)
      (lr-track--cancel-checkin-timer))
    (when (and lr-track--automatic-checkin-frame
               (not (and (frame-live-p lr-track--automatic-checkin-frame)
                         (memq (frame-focus-state lr-track--automatic-checkin-frame) '(t unknown)))))
      (lr-track--drop-automatic-checkin-choice))))

(defun lr-track-sense-healthy-p ()
  (< lr-track--sense-failures lr-track--sense-max-failures))

(defun lr-track--sys-idle-age ()
  (if lr-track--sys-idle-stamp (- (float-time) lr-track--sys-idle-stamp) 1.0e+INF))

(defun lr-track--sense-note-success (seconds)
  (setq lr-track--sys-idle-value seconds
        lr-track--sys-idle-stamp (float-time)
        lr-track--sense-failures 0)
  seconds)

(defun lr-track--sense-note-failure (_reason)
  (setq lr-track--sys-idle-value 'unknown
        lr-track--sys-idle-stamp (float-time)
        lr-track--sense-failures (1+ lr-track--sense-failures))
  nil)

(defun lr-track--sys-idle-watchdog-fire ()
  "Kill a probe that overran.  Clears the slot BEFORE `delete-process' (which runs
the sentinel synchronously) so one timeout is not counted twice."
  (let ((proc lr-track--sys-idle-process))
    (setq lr-track--sys-idle-process nil
          lr-track--sys-idle-watchdog nil)
    (when (process-live-p proc) (delete-process proc))
    (lr-track--sense-note-failure 'timeout)))

(defun lr-track--sys-idle-sentinel (proc _event)
  (when (memq (process-status proc) '(exit signal))
    ;; only the owner of the slot may write the cache
    (when (eq proc lr-track--sys-idle-process)
      (setq lr-track--sys-idle-process nil)
      (when (timerp lr-track--sys-idle-watchdog)
        (cancel-timer lr-track--sys-idle-watchdog)
        (setq lr-track--sys-idle-watchdog nil))
      (let* ((buf (process-get proc 'lr-track-buf))
             (out (and (buffer-live-p buf)
                       (with-current-buffer buf (buffer-string))))
             (parsed (lr-track--parse-hid-idle out)))
        (when (buffer-live-p buf) (kill-buffer buf))
        (if (eq parsed 'unknown) (lr-track--sense-note-failure 'parse)
          (lr-track--sense-note-success parsed))))))

(defun lr-track--sys-idle-probe ()
  "Spawn one async HID idle probe if the slot is free and ioreg exists."
  (when (and (eq system-type 'darwin) (executable-find "ioreg")
             (not (process-live-p lr-track--sys-idle-process)))
    (condition-case err
        (let* ((buf (generate-new-buffer " *lr-track-ioreg*" t))
               (proc (make-process
                      :name "lr-track-ioreg" :buffer buf :noquery t
                      :connection-type 'pipe
                      :command (cons "ioreg" lr-track--ioreg-args)
                      :sentinel #'lr-track--sys-idle-sentinel)))
          (process-put proc 'lr-track-buf buf)
          (setq lr-track--sys-idle-process proc
                lr-track--sys-idle-watchdog
                (run-with-timer lr-track--sense-timeout-seconds nil
                                #'lr-track--sys-idle-watchdog-fire)))
      (error (lr-track--sense-note-failure 'spawn) (lr-track--log 'probe err)))))

(defun lr-track-system-idle-seconds ()
  "Return the cached HID idle sample (float) or `unknown'; kick an async refresh.
NON-BLOCKING by contract, a wedged ioreg must never freeze Emacs."
  (let ((age (lr-track--sys-idle-age)))
    (when (>= age lr-track--sense-respawn-seconds) (lr-track--sys-idle-probe))
    (if (< age lr-track--sense-stale-seconds) lr-track--sys-idle-value 'unknown)))

(defun lr-track-sense-cleanup ()
  "Tear down the probe without counting a failure (a deliberate teardown is not one)."
  (when (timerp lr-track--sys-idle-watchdog) (cancel-timer lr-track--sys-idle-watchdog))
  (when (process-live-p lr-track--sys-idle-process) (delete-process lr-track--sys-idle-process))
  (setq lr-track--sys-idle-watchdog nil lr-track--sys-idle-process nil))

;;;; classifier

(defun lr-track--reading-mode-p (mode)
  (memq mode '(pdf-view-mode nov-mode doc-view-mode)))

(defun lr-track--classify (e s gap focused mode interval)
  "PURE classifier.  E=Emacs idle, S=system idle (num or `unknown'), GAP=now-last,
FOCUSED bool, MODE major-mode symbol, INTERVAL current tick seconds.
Returns a plist with :state, :gap, :outside.  Rule order is load-bearing."
  ;; Step 0: structural clamp, a one-tick-old S can exceed a fresh E; without
  ;; this, `away' fires while you are actively typing and a clock is closed at
  ;; now-700s.  Never let S exceed E.
  (when (and (numberp s) (numberp e)) (setq s (min s e)))
  (let ((outside (if (numberp s) (max 0.0 (- e s)) nil)))
    (cond
     ((and (numberp gap) (< gap 0))
      (list :state 'unknown :cause 'clock-step :gap gap :outside nil))
     ((and (numberp gap) (> gap (* lr-track-slept-tick-multiple interval)))
      (list :state 'slept :gap gap :outside nil))
     ((not (numberp s))                 ; S unknown: E-only, away bar raised
      (cond
       ((>= e 1800.0) (list :state 'away :gap gap :outside nil))
       ((< e lr-track-engaged-emacs-idle) (list :state 'engaged :gap gap :outside nil))
       ((and (>= e 900.0) (lr-track--reading-mode-p mode) focused)
        (list :state 'reading :gap gap :outside nil))
       (focused (list :state 'engaged :gap gap :outside nil))   ; focused = present
       (t (list :state 'unknown :gap gap :outside nil))))
     ((>= s lr-track-away-seconds) (list :state 'away :gap gap :outside outside))
     ;; recent Emacs input means engaged, focus irrelevant
     ((< e lr-track-engaged-emacs-idle) (list :state 'engaged :gap gap :outside outside))
     ;; at the machine, idle in Emacs, and NOT looking at Emacs means elsewhere
     ((and (not focused) (>= e lr-track-elsewhere-emacs-idle) (< s lr-track-elsewhere-sys-idle))
      (list :state 'elsewhere :gap gap :outside outside))
     ((and (>= e 900.0) (lr-track--reading-mode-p mode) focused)
      (list :state 'reading :gap gap :outside outside))
     ;; at the machine, focused on Emacs, just paused means engaged (present)
     (focused (list :state 'engaged :gap gap :outside outside))
     (t (list :state 'unknown :gap gap :outside outside)))))

(defun lr-track--probe-worthwhile-p ()
  "Only spend a subprocess when it can change a decision."
  (and (lr-track--clocking-p)
       (or (>= (lr-track-emacs-idle-seconds) 60.0)
           (not lr-track--focused-p)
           (let ((s lr-track--sys-idle-value))
             (and (numberp s) (>= s lr-track-away-seconds))))))

(defun lr-track-attention-state ()
  "Gather signals and classify.  Returns the classifier plist."
  (let* ((e (lr-track-emacs-idle-seconds))
         (s (if (lr-track--probe-worthwhile-p)
                (lr-track-system-idle-seconds)
              ;; not worthwhile: treat as fully present at machine (0 sys idle)
              0.0))
         (now (float-time))
         (gap (if lr-track--last-tick (- now lr-track--last-tick) 0.0))
         (mode (buffer-local-value 'major-mode (window-buffer (selected-window)))))
    (lr-track--classify e s gap lr-track--focused-p mode lr-track--interval)))

;;;; org: clock

(defun lr-track--clocking-p ()
  (and (fboundp 'org-clocking-p) (ignore-errors (org-clocking-p))))

(defun lr-track--clock-task ()
  "Plain (unpropertized) title of the currently clocked task, or nil."
  (when (and (lr-track--clocking-p) (boundp 'org-clock-current-task) org-clock-current-task)
    (substring-no-properties org-clock-current-task)))

(defun lr-track--clock-elapsed ()
  "Seconds the current clock has been running, or nil."
  (when (and (lr-track--clocking-p) (boundp 'org-clock-start-time) org-clock-start-time)
    (- (float-time) (float-time org-clock-start-time))))

(defmacro lr-track--with-pristine-org-globals (&rest body)
  "Run BODY with this config's mutated org-clock globals bound to safe values."
  (declare (indent 0) (debug t))
  `(let ((org-log-into-drawer "LOGBOOK")
         (org-clock-out-switch-to-state nil)
         (org-clock-rounding-minutes 0)
         (org-clock-idle-time nil)
         (org-log-note-clock-out nil))
     ,@body))

(defconst lr-track--clock-line-re
  "^[ \t]*CLOCK: \\(\\[[^]\n]*\\]\\)\\(?:--\\[[^]\n]*\\]\\)?.*$"
  "The running clock's line, whether still open or already closed by us.
Group 1 is the START stamp, which is the only part we ever preserve verbatim.")

(defun lr-track--advance-clock-line (end-float)
  "Rewrite the running clock's CLOCK line so it ends at END-FLOAT.  Return t if
the line changed.

This is the whole live-clock mechanism.  It does exactly one thing: move the
trailing stamp of the line org is already maintaining, forward, in the buffer.

What it deliberately does NOT do:
  - close the clock (`org-clocking-p' stays t, `org-clock-marker' stays valid);
  - move a stamp BACKWARDS (a late tick, an NTP step back, or a stale caller
    must never shorten an interval that is already recorded);
  - write an inverted or zero-length interval (END-FLOAT at or before the start
    leaves the line untouched);
  - save the buffer.  This config runs three rewriters on `before-save-hook'
    and the tree is iCloud-synced; a 30-second save loop would run all three
    every tick.  The line is left dirty for the owner's own save, exactly as
    org's own clock-in already does.

Verified against real org before this was written: rewriting the line in place
keeps the clock live, is idempotent across ticks, and a later explicit
`org-clock-out' EXTENDS the line to the real end rather than keeping our stamp."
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
                ;; Locate the line by its START STAMP under the clocked heading,
                ;; NOT by `org-clock-marker''s position.  Rewriting the line moves
                ;; that marker, so anchoring on it made the SECOND tick replace at
                ;; the wrong position and clobber the heading (observed:
                ;; `CLOCK: ...:LOGBOOK: =>  0:10' with the heading gone).  The
                ;; start stamp is stable and unique within the ENTRY.
                (let* ((hd (and (markerp org-clock-hd-marker)
                                (marker-buffer org-clock-hd-marker)
                                (eq (marker-buffer org-clock-hd-marker)
                                    (current-buffer))
                                org-clock-hd-marker))
                       (start-stamp (format-time-string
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
                                         (floor secs 3600) (floor (mod secs 3600) 60)))
                       bound)
                  (if hd (goto-char hd) (goto-char org-clock-marker))
                  (beginning-of-line)
                  ;; This ENTRY only.  `org-end-of-subtree' spans CHILDREN, and a
                  ;; descendant carrying the same start stamp would then get its
                  ;; real historical record rewritten.
                  (setq bound (save-excursion
                                (or (ignore-errors (org-entry-end-position))
                                    (point-max))))
                  (when (re-search-forward
                         (concat "^[ \t]*CLOCK: " (regexp-quote start-stamp)
                                 "\\(?:--\\[[^]\n]*\\]\\)?.*$")
                         bound t)
                    (beginning-of-line)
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
                                        (equal end-stamp start-stamp))
                              (let ((inhibit-field-text-motion t))
                                ;; Rewrite only the TAIL after the start stamp.
                                ;; Whole-line `replace-match' destroyed leading
                                ;; indentation (life.org has 475 indented CLOCK
                                ;; lines), clobbered any text being typed on the
                                ;; line, and dragged point to column 0.
                                (delete-region tail-beg (line-end-position))
                                (goto-char tail-beg)
                                (insert new-tail)
                                ;; Put org's marker back where org itself keeps it
                                ;; (right after the START stamp).  Without this the
                                ;; marker collapses to column 0 and
                                ;; `org-clock-cancel' SILENTLY FAILS, leaving a
                                ;; fabricated, plausible, closed interval behind --
                                ;; the banned clock surgery by another route.
                                (move-marker org-clock-marker tail-beg
                                             (buffer-base-buffer))
                                ;; Flush the advance to disk so a crash never
                                ;; loses it and the on-disk line stays current.
                                ;; `lr-track--save-buffer' neutralises the three
                                ;; before-save rewriters, so this is a clean
                                ;; write, not a reformat, and touches only this
                                ;; one buffer.  Only reached on a REAL advance
                                ;; (same-minute ticks never get here), so it is
                                ;; naturally ~once a minute.
                                (when lr-track-autosave-clock
                                  (lr-track--save-buffer (current-buffer)))
                                t))))))))))))))))

(defun lr-track--clock-line-end ()
  "Float time of the end stamp on the clock line at point, or nil when open.
Point must already be at the beginning of the line."
  (save-excursion
    (when (looking-at "^[ \t]*CLOCK: \\[[^]\n]*\\]--\\(\\[[^]\n]*\\]\\)")
      (ignore-errors
        (float-time (org-time-string-to-time (match-string 1)))))))

(defun lr-track--tick-live-clock ()
  "Tick phase: advance the live clock line while the owner is actually working.

Advances for `engaged' and `reading'; deliberately does NOTHING for `away',
`elsewhere', `slept' or `unknown'.  That asymmetry is the entire safety story:
walk away and the line simply stops growing at your last real activity, with no
clock surgery, no prompt and nothing to undo."
  (when (and lr-track-live-clock-line
             (memq lr-track--stable-state '(engaged reading)))
    (lr-track--advance-clock-line (float-time))))

(defun lr-track--autoout (at-float cause)
  "Close the running clock at AT-FLOAT (float seconds) for CAUSE.
Returns (:action clock-out|cancel|failed :at :elapsed-s :line-removed) or nil.
NEVER signals, NEVER saves the buffer, and can never write a 0:00 (deletable)
or inverted interval.  See the module commentary for why each guard exists."
  (require 'org-clock)
  (when (lr-track--clocking-p)
    (condition-case err
        (let* ((start (float-time org-clock-start-time))
               (target (max (or (and (numberp at-float) at-float) 0.0)
                            (+ start lr-track-autoout-floor-seconds))))
          (cond
           ;; whole interval was idle, so cancel (remove the line), never invert
           ((and (numberp at-float) (<= at-float start))
            (lr-track--with-pristine-org-globals (org-clock-cancel))
            (list :action 'cancel :cause cause :at at-float :elapsed-s 0.0 :line-removed t))
           (t
            (let ((removed nil))
              (lr-track--with-pristine-org-globals
                (let ((org-clock-out-removed-last-clock nil))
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

;;;; sidecar: heartbeat + crash

;; The ONE machine-local file (outside ~/roam): a heartbeat + running-clock
;; pointer, so a clock a crashed/killed session left OPEN on disk can be closed
;; at the last known-alive moment on the next start, instead of silently
;; accruing hours.  It holds no fact about your work, only operational
;; scaffolding that is fine to lose.

(declare-function org-find-open-clocks "org-clock" (file))
(declare-function org-clock-clock-out "org-clock" (clock &optional fail-quietly at-time))
(declare-function org-clock-clock-cancel "org-clock" (&optional clock))
(declare-function org-is-active-clock "org-clock" (clock))
(declare-function org-clocking-buffer "org-clock" ())

(defun lr-track--cache-dir ()
  (expand-file-name "lr-track/" (or (bound-and-true-p doom-data-dir) user-emacs-directory)))
(defun lr-track--state-file () (expand-file-name "state.eld" (lr-track--cache-dir)))

(defun lr-track--read-state ()
  (let ((f (lr-track--state-file)))
    (when (file-exists-p f)
      (ignore-errors (with-temp-buffer (insert-file-contents f) (read (current-buffer)))))))

(defun lr-track--write-state (plist)
  (ignore-errors
    (make-directory (lr-track--cache-dir) t)
    (let ((tmp (make-temp-file (expand-file-name "st" (lr-track--cache-dir)))))
      (with-temp-file tmp (let ((print-length nil) (print-level nil)) (prin1 plist (current-buffer))))
      (rename-file tmp (lr-track--state-file) t))))

(defun lr-track--state-put (&rest kvs)
  "Update the in-memory state with KVS (a plist) and flush it to disk."
  (while kvs (setq lr-track--state (plist-put lr-track--state (pop kvs) (pop kvs))))
  (lr-track--write-state lr-track--state))

(defun lr-track--clock-file ()
  (when (and (fboundp 'org-clocking-buffer) (org-clocking-buffer))
    (buffer-file-name (org-clocking-buffer))))

(defun lr-track--tick-heartbeat ()
  "Stamp a heartbeat every tick (so a restart knows how long Emacs was off) and,
while clocked, the running-clock pointer (for crash recovery)."
  (if (lr-track--clocking-p)
      (lr-track--state-put
       :heartbeat (float-time) :pid (emacs-pid)
       :clock (list :file (lr-track--clock-file)
                    :task (lr-track--clock-task)
                    :started (and (boundp 'org-clock-start-time) org-clock-start-time
                                  (float-time org-clock-start-time))))
    (lr-track--state-put :heartbeat (float-time) :clock nil)))

(defun lr-track--recover-prompt (task at)
  "Startup-safe: never steal input; time out to `?n' (leave alone) after 60s."
  (if (or noninteractive (active-minibuffer-window) executing-kbd-macro
          defining-kbd-macro (> (recursion-depth) 0))
      ?n
    (condition-case nil
        (with-timeout (60 ?n)
          (read-char-choice
           (format "lr-track: a clock was left running on \"%s\", close at %s? [y]es [e]dit-time [n]o: "
                   (or task "a task") (lr-track--ts at))
           '(?y ?e ?n)))
      (quit ?n))))

(defun lr-track--recover-close (clock at)
  "Close CLOCK (a (MARKER . START) cons) at time AT with the CLOCK-safety defenses.
Return `closed', `removed', or `cancel'."
  (let* ((start (float-time (cdr clock)))
         (at-float (float-time at))
         (target (max at-float (+ start lr-track-autoout-floor-seconds))))
    (if (<= at-float start)
        (progn (lr-track--with-pristine-org-globals (org-clock-clock-cancel clock)) 'cancel)
      (let ((removed nil))
        (lr-track--with-pristine-org-globals
          (let ((org-clock-out-removed-last-clock nil))
            (org-clock-clock-out clock nil (seconds-to-time target))
            (setq removed org-clock-out-removed-last-clock)))
        (if removed 'removed 'closed)))))

(defun lr-track--recover-file (file task hb-float)
  "Close any clock a crashed session left OPEN in FILE, at HB-FLOAT (last heartbeat).
Returns the list of outcomes.  Opened buffers do not get the save-time rewriters
\(org-mode-hook bound nil); the closed buffer is saved via `lr-track--save-buffer'."
  (require 'org-clock)
  (let ((at (seconds-to-time hb-float))
        (org-mode-hook nil)
        (outcomes nil))
    (dolist (clock (org-find-open-clocks file))
      (unless (and (fboundp 'org-is-active-clock) (org-is-active-clock clock))
        (let ((outcome (pcase (lr-track--recover-prompt task at)
                         (?e (let ((picked (lr-track--read-clock-end
                                            (float-time (cdr clock)) task "leave clock open")))
                               (if picked (lr-track--recover-close clock (seconds-to-time picked)) 'left)))
                         (?y (lr-track--recover-close clock at))
                         (_ 'left))))
          (push outcome outcomes)
          (unless (eq outcome 'left)
            (let ((buf (marker-buffer (car clock))))
              (when (buffer-live-p buf)
                (lr-track--save-buffer buf)
                (display-buffer buf)))))))
    (nreverse outcomes)))

(defun lr-track--recover ()
  "Once per session, close any clock a crashed previous session left open."
  (unless lr-track--recovered
    (setq lr-track--recovered t)
    (let* ((prev lr-track--state-prev)
           (clean (plist-get prev :clean))
           (clock (plist-get prev :clock))
           (hb (plist-get prev :heartbeat)))
      (when (and prev (not clean) clock hb)
        (let ((file (plist-get clock :file)) (task (plist-get clock :task)))
          (when (and file (file-exists-p file))
            (require 'org)
            (condition-case e (lr-track--recover-file file task hb)
              (error (lr-track--log 'recover e)))))))))

;;;; org: activity log

(defun lr-track--activity-file () (expand-file-name lr-track-activity-file))

(defconst lr-track--activity-seed "\
#+title: Activity
#+filetags: :activity:
#+STARTUP: overview

# Managed by lr-track.el; plain org.  Each engaged/elsewhere/away/asleep episode
# is a CLOCK line under its state heading, so C-c C-x C-r here totals how your
# attention actually went, per day/week.

* Engaged
* Elsewhere
* Away
* Asleep
")

(defun lr-track--activity-buffer ()
  (let ((file (lr-track--activity-file)))
    (unless (file-exists-p file)
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert lr-track--activity-seed)))
    (find-file-noselect file)))

(defun lr-track--save-buffer (buffer)
  "Save BUFFER with this config's three before-save rewriters neutralised.
A bare `let'-bind of the buffer-local hook cannot suppress them; only overriding
the symbol-functions reaches an installed buffer-local entry."
  (with-current-buffer buffer
    (when (buffer-modified-p)
      (let* ((names (seq-filter #'fboundp '(toc-org-insert-toc
                                            vulpea-project-update-tag
                                            org-roam-link-replace-all)))
             (saved (mapcar (lambda (n) (cons n (symbol-function n))) names)))
        (unwind-protect
            (progn (dolist (n names) (fset n #'ignore)) (save-buffer))
          (dolist (p saved) (fset (car p) (cdr p))))))))

(defun lr-track--ts (time) (format-time-string (org-time-stamp-format t t) time))
(defun lr-track--ts-hm (x) (format-time-string "%H:%M" (if (numberp x) (seconds-to-time x) x)))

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

(defun lr-track--confirm-clock-overlap (start end)
  "Ask before adding a clock that overlaps START to END in the current file."
  (require 'org-clock)
  (let ((org-clock-file-total-minutes 0)
        (org-clock-report-include-clocking-task nil))
    (org-with-wide-buffer
     (org-clock-sum (* 60 (floor start 60)) (* 60 (floor end 60))))
    (or (zerop org-clock-file-total-minutes)
        (y-or-n-p (format "%s already clocked in this file. Log over it? "
                          (lr-track--fmt-dur org-clock-file-total-minutes))))))

(defun lr-track--fmt-dur (mins)
  "Compact human duration for MINS minutes: \"0m\", \"40m\", \"2h\", \"1h15m\"."
  (let* ((m (max 0 (round mins))) (h (/ m 60)) (r (% m 60)))
    (cond ((= m 0) "0m")
          ((= h 0) (format "%dm" r))
          ((= r 0) (format "%dh" h))
          (t (format "%dh%dm" h r)))))

(defun lr-track--activity-log (state start-float end-float &optional confirm-overlap)
  "Append a CLOCK line for the STATE episode START..END under its heading.
With CONFIRM-OVERLAP, ask before logging over an existing clock in the file.
Automatic episodes must last at least a minute."
  (require 'org)
  (when (and start-float end-float
             (if confirm-overlap (> (lr-track--clock-minutes start-float end-float) 0)
               (>= (- end-float start-float) 60.0)))
    (let ((heading (capitalize (symbol-name state)))
          (buf (lr-track--activity-buffer)))
      (with-current-buffer buf
        (when (or (not confirm-overlap) (lr-track--confirm-clock-overlap start-float end-float))
          (org-with-wide-buffer
           (goto-char (point-min))
           (when (re-search-forward (format "^\\* %s[ \t]*$" (regexp-quote heading)) nil t)
             (let ((org-log-into-drawer "LOGBOOK"))
               (goto-char (org-log-beginning t))
               (insert (lr-track--closed-clock-line start-float end-float)))
             (lr-track--save-buffer buf)
             t)))))))

;;;; nudge core

(defun lr-track--day-index ()
  "Integer day index honoring `org-extend-today-until' (read live, never cached)."
  (let ((cut (or (and (boundp 'org-extend-today-until) org-extend-today-until) 0)))
    (floor (/ (- (float-time) (* cut 3600)) 86400))))

(defun lr-track--budget-reset-if-needed ()
  (let ((d (lr-track--day-index)))
    (unless (equal d lr-track--budget-day)
      (setq lr-track--budget-day d lr-track--budget-spent 0 lr-track--cooldowns nil))))

(defun lr-track--may-interrupt-p (category)
  "PURE predicate: may a banner in CATEGORY fire now?  Consumes nothing."
  (lr-track--budget-reset-if-needed)
  (and (< lr-track--budget-spent lr-track-daily-banner-budget)
       (let ((last (cdr (assq category lr-track--cooldowns))))
         (or (null last) (>= (- (float-time) last) lr-track-category-cooldown)))))

(defun lr-track--charge (category)
  (setq lr-track--budget-spent (1+ lr-track--budget-spent))
  (setf (alist-get category lr-track--cooldowns) (float-time)))

(defun lr-track-notify (level category msg)
  "Deliver a nudge.  LEVEL <=1 is modeline-only (the modeline already reflects
the condition, so this is a no-op); LEVEL >=2 is a macOS banner, gated by the
daily budget + per-category cooldown and charged only when actually delivered."
  (when (>= level 2)
    (when (lr-track--may-interrupt-p category)
      (lr-track--charge category)
      (run-with-timer
       0 nil
       (lambda ()
         (condition-case e
             (if (require 'alert nil t)
                 (alert msg :title "lr-track coach" :style 'osx-notifier)
               (message "lr-track: %s" msg))
           (error (lr-track--log 'notify e))))))))

;;;; detectors

(defun lr-track--incident (key) (assoc key lr-track--incidents))
(defun lr-track--incident-open (key)
  (or (lr-track--incident key)
      (car (push (list key :since (float-time) :level 0) lr-track--incidents))))
(defun lr-track--incident-close (key)
  (setq lr-track--incidents (assq-delete-all key lr-track--incidents)))

(defvar lr-track--away-pending nil "When set (a float), an away stretch awaits your decision on return.")
(defvar lr-track--snooze-until nil "Float time until which nudges AND auto-close are paused.")
(defvar lr-track--last-close nil "Most recent auto-close, for review: (:task :marker :at).")
(defvar lr-track--resolving nil "Non-nil while a check-in prompt is up (reentrancy guard).")

(defun lr-track--snoozed-p () (and lr-track--snooze-until (< (float-time) lr-track--snooze-until)))

;; DESIGN: HID (are you at the machine?) is the source of truth for presence,
;; NEVER Emacs focus.  You often work outside Emacs, so "elsewhere" (at the
;; machine, not in Emacs) is PRESUMED WORKING, it is never treated as a
;; distraction.  The clock is only defended when you've actually left the
;; machine (away) or it slept.  "elsewhere" earns only a gentle, occasional
;; "still on it?" check-in, because Emacs genuinely cannot see your other apps.

(defun lr-track--close-running-clock (state)
  "Auto-close the running clock because you are away/slept.  Close at WHEN YOU
LEFT (away: now minus system idle; slept: now minus gap), never at now.  Notifies."
  (let* ((now (float-time))
         (att lr-track--tick-attention)
         (task (or (lr-track--clock-task) "your task"))
         (marker (and (boundp 'org-clock-hd-marker) (markerp org-clock-hd-marker)
                      (marker-buffer org-clock-hd-marker) (copy-marker org-clock-hd-marker)))
         (at (pcase state
               ('slept (let ((g (plist-get att :gap))) (and (numberp g) (- now g))))
               ('away  (let ((s (lr-track-system-idle-seconds))) (and (numberp s) (- now s)))))))
    (when at
      (let ((res (lr-track--autoout at (if (eq state 'slept) 'auto_slept 'auto_idle))))
        (when (and res (memq (plist-get res :action) '(clock-out cancel)))
          (setq lr-track--last-close (list :task task :marker marker :at (plist-get res :at))))
        (when res
          (lr-track-notify
           2 'clock
           (pcase (plist-get res :action)
             ('clock-out (format "Auto-closed \"%s\", you were %s. Stopped at %s."
                                 task state (lr-track--ts (seconds-to-time (plist-get res :at)))))
             ('cancel    (format "Auto-closed \"%s\", whole interval idle; CLOCK line removed." task))
             (_          (format "Auto-close of \"%s\" failed (%s); clock left as-is." task state)))))
        res))))

(defun lr-track--check-away ()
  "Coach the clock when you've LEFT THE MACHINE (away) or it slept.
Away escalates: a one-time check-in banner, then an auto-close (if enabled)
after you stay away, closing at when you left."
  (when (lr-track--clocking-p)
    (pcase lr-track--stable-state
      ('slept
       (if lr-track-auto-clock-out
           (progn (lr-track--close-running-clock 'slept)   ; records the gap in `lr-track--last-close'
                  (lr-track--incident-close 'away))
         ;; keeping the clock running: remember when sleep began, so the return
         ;; check-in can attribute the whole gap to this same task or split it out
         (let ((g (plist-get lr-track--tick-attention :gap)))
           (when (numberp g) (setq lr-track--away-pending (- (float-time) g))))))
      ('away
       (let* ((inc (lr-track--incident-open 'away))
              (age (- (float-time) (plist-get (cdr inc) :since)))
              (level (plist-get (cdr inc) :level)))
         (setq lr-track--away-pending (plist-get (cdr inc) :since))  ; offer a decision on return
         (unless (plist-get (cdr inc) :keep)                         ; "keep" from resolve pauses this
           (cond
            ;; sustained away, so auto-close at when you left
            ((and lr-track-auto-clock-out (>= age lr-track-away-close-seconds))
             (lr-track--close-running-clock 'away)
             (lr-track--incident-close 'away))
            ;; otherwise a one-time check-in banner
            ((and (< level 2) (>= age lr-track-away-nudge-seconds))
             (setf (plist-get (cdr inc) :level) 2)
             (lr-track-notify 2 'away
                              (format "Clocked into \"%s\" but away from your machine. Still on it? (SPC d j)"
                                      (or (lr-track--clock-task) "a task"))))))))
      (_ (lr-track--incident-close 'away)))))

(defun lr-track--check-ceiling ()
  "A clock running past the 4h ceiling is capped at your last-active moment."
  (when (lr-track--clocking-p)
    (let ((elapsed (lr-track--clock-elapsed)))
      (when (and elapsed (> elapsed lr-track-max-clock-seconds))
        (let* ((inc (lr-track--incident-open 'ceiling))
               (at (or lr-track--last-engaged
                       (+ (float-time org-clock-start-time) lr-track-autoout-floor-seconds))))
          (when lr-track-auto-clock-out (lr-track--autoout at 'auto_ceiling))
          (unless (eq (plist-get (cdr inc) :level) 1)
            (setf (plist-get (cdr inc) :level) 1)
            (lr-track-notify 2 'ceiling
                             (if lr-track-auto-clock-out
                                 "Clock ran past 4h, capped at your last active moment."
                               "Clock has been running over 4h. Is it still real?")))
          (unless (lr-track--clocking-p) (lr-track--incident-close 'ceiling)))))))

(defun lr-track--check-elsewhere ()
  "Gently check in when you're clocked but working OUTSIDE Emacs for a while.
Emacs cannot see your other apps, so this NEVER accuses, it only asks, and it
re-arms so you get at most one check-in per `lr-track-elsewhere-checkin-seconds'."
  (if (and lr-track-elsewhere-checkin-seconds
           (lr-track--clocking-p) (eq lr-track--stable-state 'elsewhere))
      (let* ((inc (lr-track--incident-open 'elsewhere))
             (age (- (float-time) (plist-get (cdr inc) :since))))
        (when (>= age lr-track-elsewhere-checkin-seconds)
          (setf (plist-get (cdr inc) :since) (float-time))   ; re-arm, don't nag every tick
          (lr-track-notify 2 'elsewhere
                           (format "Still on \"%s\"? You've been working outside Emacs a while."
                                   (or (lr-track--clock-task) "your task")))))
    (lr-track--incident-close 'elsewhere)))

(defun lr-track--maybe-remind-on-return ()
  "Queue a check-in reminder for an away stretch or a clock the coach auto-closed."
  (when (and lr-track-checkin-on-return
             (memq lr-track--stable-state '(engaged reading))
             (or lr-track--away-pending lr-track--last-close))
    (lr-track--trigger-checkin
     'return (or lr-track--away-pending (plist-get lr-track--last-close :at)))))

(defun lr-track--nudge-check ()
  "Run detectors, each contained.  Snooze pauses everything; no clock clears all."
  (cond
   ((not (lr-track--clocking-p))
    (setq lr-track--incidents nil lr-track--away-pending nil)
    (lr-track--maybe-remind-on-return))
   ((lr-track--snoozed-p) nil)          ; you asked for quiet, no nudges, no auto-close
   (t
    (dolist (fn '(lr-track--check-away lr-track--check-ceiling lr-track--check-elsewhere))
      (condition-case e (funcall fn) (error (lr-track--log 'nudge (cons fn e)))))
    (lr-track--maybe-remind-on-return))))

;;;; check-in (the coach)

(defun lr-track--cancel-checkin-timer ()
  "Cancel the automatic check-in timer, leaving the reminder armed."
  (when (timerp lr-track--checkin-timer)
    (cancel-timer lr-track--checkin-timer))
  (setq lr-track--checkin-timer nil))

(defun lr-track--disarm-automatic-checkin ()
  "Stop automatic attempts for the pending reminder."
  (setq lr-track--checkin-auto-armed nil)
  (lr-track--cancel-checkin-timer))

(defun lr-track--schedule-automatic-checkin ()
  "Schedule a pending check-in after Emacs has held focus briefly."
  (when (and lr-track--checkin-auto-armed lr-track--focused-p
             (not (or noninteractive lr-track--checkin-timer)))
    ;; A regular delay starts here even when Emacs was already idle before focus.
    (setq lr-track--checkin-timer (run-at-time 1.5 nil #'lr-track--maybe-ask-checkin))))

(defun lr-track--maybe-ask-checkin ()
  "Open the pending check-in once when its frame and keyboard are available."
  (setq lr-track--checkin-timer nil)
  (let ((context lr-track--pending-checkin-context))
    (when (and lr-track--checkin-auto-armed lr-track--focused-p
               (memq (frame-focus-state (selected-frame)) '(t unknown))
               (pcase context
                 ('startup lr-track-checkin-on-startup)
                 ('return lr-track-checkin-on-return)))
      (let ((idle (current-idle-time)))
        (if (or (not lr-track--recovered) lr-track--resolving
                (active-minibuffer-window) (> (recursion-depth) 0)
                executing-kbd-macro defining-kbd-macro overriding-terminal-local-map
                (input-pending-p) (not idle) (< (float-time idle) 1.0))
            (lr-track--schedule-automatic-checkin)
          (lr-track--disarm-automatic-checkin)
          (let ((lr-track--automatic-checkin t))
            (condition-case err
                (lr-track-checkin context)
              (quit nil)
              (error (lr-track--log 'checkin err)))))))))

(defun lr-track--drop-automatic-checkin-choice ()
  "Dismiss an automatic review choice as soon as its frame loses focus."
  (when lr-track--automatic-checkin-frame
    (setq lr-track--automatic-checkin-frame nil)
    (push 'lr-track--checkin-choice-dropped unread-command-events)))

(defun lr-track--read-checkin-choice (prompt choices)
  "Read the first check-in choice from CHOICES with PROMPT.
Automatic check-ins show Meta shortcuts so ordinary typing stays in the
buffer.  Other keys dismiss the question and are returned to the command loop."
  (if (not lr-track--automatic-checkin)
      (read-multiple-choice prompt choices)
    (let* ((labels (mapconcat (lambda (choice) (format "M-%c %s" (car choice) (cadr choice)))
                              choices "  "))
           (lr-track--automatic-checkin-frame (selected-frame))
           (key (unwind-protect
                    (condition-case nil
                        (with-timeout (15 nil) (read-key (format "%s %s" prompt labels) t))
                      (quit nil))
                  (setq unread-command-events
                        (remq 'lr-track--checkin-choice-dropped unread-command-events)))))
      (cond
       ((memq key '(nil lr-track--checkin-choice-dropped)) nil)
       ((and lr-track--automatic-checkin-frame
             (integerp key) (equal (event-modifiers key) '(meta))
             (assq (event-basic-type key) choices)))
       (t (push (cons t key) unread-command-events) nil)))))

(defun lr-track--trigger-checkin (context since)
  "Show a check-in reminder for CONTEXT (`return' or `startup') starting at SINCE.
Keep the earliest start until the reminder is opened."
  (cond
   (lr-track--resolving nil)
   ((or lr-track--checkin-until (eq lr-track--pending-checkin-context 'review))
    (setq lr-track--away-pending nil))
   (lr-track--pending-checkin-context
    (when (and since (or (not lr-track--checkin-since) (< since lr-track--checkin-since)))
      (setq lr-track--pending-checkin-context context
            lr-track--checkin-since since))
    (setq lr-track--away-pending nil))
   ((or (eq context 'startup)
        (and (not (lr-track--snoozed-p))
             (>= (- (float-time) lr-track--last-checkin) lr-track-checkin-cooldown)))
    (when (eq context 'return)
      (setq lr-track--last-checkin (float-time)))
    (setq lr-track--pending-checkin-context context
          lr-track--checkin-since since
          lr-track--checkin-auto-armed t
          lr-track--away-pending nil)
    (lr-track--modeline-refresh)
    (force-mode-line-update t)
    (lr-track--schedule-automatic-checkin))))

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

(defun lr-track--task-files ()
  "List closed-file search sources independently of the Roam project index."
  (let ((visited (make-hash-table :test #'equal))
        (directories (make-hash-table :test #'equal))
        (files (org-agenda-files t)))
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
                                        (lr-track--task-file-truename file directories)))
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
     (when org-not-done-keywords
       (while (re-search-forward org-not-done-heading-regexp nil t)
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
                        (when (or (null prefilter) (re-search-forward prefilter nil t))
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
            (when (and (derived-mode-p 'org-mode) (org-back-to-heading-or-point-min t))
              (add (lr-track--task-at-point buffer-file-truename nil t))))))
      (dolist (buffer (buffer-list))
        (with-current-buffer (or (buffer-base-buffer buffer) buffer)
          (when (and buffer-file-truename (derived-mode-p 'org-mode)
                     (not (gethash buffer-file-truename open)))
            (puthash buffer-file-truename t open)
            (dolist (task (lr-track--scan-tasks buffer-file-truename))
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
                           (when (and (equal buffer-file-truename file) (<= location (point-max)))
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

(defun lr-track--create-task (text)
  "Create a `* TODO TEXT' in the todo file and return its marker."
  (require 'org-clock)
  (let ((file (expand-file-name
               (or (and (boundp '+org-capture-todo-file) +org-capture-todo-file)
                   (and (boundp 'org-default-notes-file) org-default-notes-file)
                   "~/roam/main/life.org"))))
    (with-current-buffer (find-file-noselect file)
      (org-with-wide-buffer
       (goto-char (point-max)) (unless (bolp) (insert "\n"))
       (let ((pt (point))) (insert "* TODO " text "\n") (copy-marker pt))))))

(defconst lr-track--checkin-specials
  '(("asleep" . :asleep) ("away / break" . :away))
  "Non-work picks in the check-in that log to activity.org, not a task file.")

(defun lr-track--special-kw (text)
  "Map free text like \"sleep\"/\"away\" to a :asleep/:away keyword, else nil."
  (pcase (downcase (string-trim text))
    ((or "sleep" "asleep" "slept" "sleeping" "nap") :asleep)
    ((or "away" "afk" "break" "out") :away)
    (_ nil)))

(defun lr-track--pick-task (prompt &optional no-specials extra-specials)
  "Prompt for a recent task or an unfinished Org heading.
Return (LABEL . TARGET), where TARGET is a marker or an action keyword.
NO-SPECIALS suppresses the default sleep and break actions.  EXTRA-SPECIALS
is an alist of (LABEL . ACTION) to offer even when NO-SPECIALS is non-nil."
  (let* ((cands (lr-track--task-candidates))
         (specials (append extra-specials (unless no-specials lr-track--checkin-specials)))
         (recent-p (lambda (candidate) (lr-track--task-recent (cddr candidate))))
         (all (append (mapcar #'car (seq-take-while recent-p cands))
                      (mapcar #'car specials)
                      (mapcar #'car (seq-drop-while recent-p cands))))
         (pick (string-trim (completing-read prompt all nil nil))))
    (when (> (length pick) 0)
      (let ((sp (or (cdr (assoc pick specials)) (unless no-specials (lr-track--special-kw pick))))
            (hit (cdr (assoc pick cands))))
        (cond
         (sp (cons pick sp))
         (hit (cons (car hit) (lr-track--task-marker (cdr hit))))
         ((y-or-n-p (format "No matching task. Create a new TODO \"%s\"? " pick))
          (cons pick (lr-track--create-task pick)))
         (t nil))))))

;;;###autoload
(defun lr-track-clock-in ()
  "Clock into a recent task or unfinished heading in your Org files.
Search by title, file name, or tag.  An unmatched name offers to create a TODO."
  (interactive)
  (require 'org-clock)
  (lr-track--pick-and-clock))

(defun lr-track--gap-start ()
  "Return a suggested start for reviewing a gap, if one is pending."
  (if (eq lr-track--pending-checkin-context 'review) lr-track--checkin-since
    (or (plist-get lr-track--last-close :at) lr-track--checkin-since)))

(defun lr-track--bound-pending-review (at)
  "Keep an earlier pending review separate from a new clock starting at AT."
  (when-let* ((since (lr-track--gap-start))
              ((> (lr-track--clock-minutes since at) 0)))
    (setq lr-track--checkin-since since
          lr-track--pending-checkin-context 'review
          lr-track--checkin-until (min at (or lr-track--checkin-until at)))))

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
      (when (or (null since) (lr-track--confirm-clock-overlap since (float-time)))
        (org-clock-in nil (and since (seconds-to-time since)))
        (org-clocking-p)))))

(defun lr-track--log-task-interval (task start-float end-float)
  "Log a completed interval START..END for TASK (LABEL . TARGET).  A marker TARGET
gets a CLOCK line in its LOGBOOK; a :asleep/:away keyword logs to activity.org -
its one legitimate use, since sleep/away time has no task home."
  (require 'org)
  (let ((target (cdr task)))
    (when (cond
           ((memq target '(:asleep :away))
            (lr-track--activity-log (if (eq target :asleep) 'asleep 'away) start-float end-float t))
           ((and (markerp target) (marker-buffer target))
            (with-current-buffer (marker-buffer target)
              (when (lr-track--confirm-clock-overlap start-float end-float)
                (org-with-wide-buffer
                 (goto-char target)
                 (let ((org-log-into-drawer "LOGBOOK"))
                   (goto-char (org-log-beginning t))
                   (insert (lr-track--closed-clock-line start-float end-float))))
                t)))
           (t (user-error "Task moved or was closed. Pick it again")))
      (message "Logged %s from %s to %s (%s)." (car task)
               (lr-track--date-time start-float) (lr-track--date-time end-float)
               (lr-track--fmt-dur (lr-track--clock-minutes start-float end-float)))
      t)))

(defun lr-track--pick-and-clock ()
  "Pick a task and start a clock now."
  (when-let* ((task (lr-track--pick-task "What are you working on? " t)))
    (lr-track--clock-task-from task nil)))

(defun lr-track--checkin-clocked (_context)
  "Offer review of an earlier gap or of the running clock."
  (let* ((task (or (lr-track--clock-task) "your task"))
         (start (float-time org-clock-start-time))
         (original-marker (and (markerp org-clock-hd-marker) (copy-marker org-clock-hd-marker)))
         (gap (progn (lr-track--bound-pending-review start) lr-track--checkin-until))
         (choice (car (lr-track--read-checkin-choice
                       (if gap (format "Clocked into %s. Review time from %s to %s? "
                                       task (lr-track--date-time lr-track--checkin-since) (lr-track--date-time gap))
                         (format "Review %s, running since %s? " task (lr-track--date-time start)))
                       `((?r "review" ,(if gap "use the timeline for the earlier gap"
                                         "choose an end on the timeline or keep clocking"))
                         (?y "keep running" "leave this clock running")
                         (?s "switch now" "pick a task, then end this clock and start the next")
                         (?o "stop now" "clock out at the current time")
                         (?z "later" "leave the check-in pending")))))
         (end (and (eq choice ?r) (null gap) (lr-track--read-clock-end start task "keep clock running"))))
    (when (or end (eq choice ?o))
      (unless (and (org-clocking-p) (equal org-clock-hd-marker original-marker)
                   (= start (float-time org-clock-start-time)))
        (user-error "The running clock changed. Open review again")))
    (pcase choice
      ((or ?y (and ?r (guard (not (or gap end)))))
       (let ((inc (or (lr-track--incident 'away) (lr-track--incident-open 'away))))
         (setf (plist-get (cdr inc) :keep) t))
       (null gap))
      (?r (if gap
              (lr-track--backfill-pending lr-track--checkin-since gap)
            (org-clock-out nil nil (seconds-to-time end))
            (unless (org-clocking-p) (lr-track--backfill-pending end))))
      (?s (and (lr-track--pick-and-clock) (null gap)))
      (?o (org-clock-out) (not (or gap (org-clocking-p))))
      (?z (setq lr-track--snooze-until (+ (float-time) lr-track-snooze-seconds))
          nil)
      (_ nil))))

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

(defun lr-track--parse-when (input cursor now)
  "Parse INPUT as a dated time, next local clock time, or duration from CURSOR.
For example, use \"2026-12-05 15:30\", \"3:30pm\", \"90m\", or \"now\" for NOW."
  (let* ((s (downcase (lr-track--ascii-digits (string-trim input))))
         (date (lr-track--parse-date-time (upcase s)))
         (hm (lr-track--parse-clock s)))
    (cond
     ((string-empty-p s) nil)
     ((member s '("now" "n")) now)
     (date (and (< cursor date) (<= date now) date))
     (hm (lr-track--clock-on-day (car hm) (cdr hm) cursor now))
     (t (let ((mins (lr-track--duration-minutes s)))
          (and mins (> mins 0) (min now (+ cursor (* 60.0 mins)))))))))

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
  (let* ((d0 (float d0))                 ; never integer-divide (43/5 -> 8, not 8.6)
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
  "The caret row: a ^ under the cursor time, plus (typing) one under the preview end."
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
     (format "Backfill %s to %s\n %s reviewed" (lr-track--date-time start) (lr-track--date-time now)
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
  "Repaint the gauge buffer from MODEL, with an optional PREVIEW-END and INVALID flag."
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
Uses a dedicated slot so it never reuses a Doom popup's bottom side window, and
marks ONLY a window it actually creates (`lr-track-gauge'), so teardown can never
delete a pre-existing side window it merely happened to land in."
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
  "Tear down the gauge.  Delete ONLY a window this module created; if we ever landed
in a foreign window, restore its previous buffer instead of deleting it."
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

(defun lr-track--read-until (cursor now &optional segments label default action)
  "Read an end in (CURSOR, NOW] for LABEL after completed SEGMENTS.
Empty input returns DEFAULT.  ACTION describes the empty-input action."
  (let* ((label (or label "activity"))
         (action (or action (if default (format "use %s" (lr-track--date-time default))
                              "keep clock running")))
         (prompt (format "End %s from %s (latest %s). Arrows or type. RET confirms. Blank RET to %s. "
                         label (lr-track--date-time cursor) (lr-track--date-time now) action))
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
                (message "Enter a time in range, e.g. %s or 40m."
                         (format-time-string "%Y-%m-%d %H:%M" (seconds-to-time now)))
                (sit-for 1.3)))))))))

(defun lr-track--read-clock-end (start task action)
  "Use the timeline to select an end for TASK, with ACTION on empty input."
  (let ((now (float-time)))
    (unwind-protect
        (progn
          (lr-track--tl-begin start now)
          (lr-track--read-until start now nil task nil action))
      (lr-track--tl-end))))

(defun lr-track--backfill (since &optional until progress)
  "Review SINCE through UNTIL (or now), one confirmed segment at a time.
Without UNTIL, an ongoing task can start a running clock.  Call PROGRESS
with the next unreviewed time after logging or skipping each segment."
  (let ((cursor since) (now (or until (float-time))) segments)
    (unwind-protect
        (progn
          (lr-track--tl-begin since now)
          (catch 'finish
            (while (> (lr-track--clock-minutes cursor now) 0)
              (let* ((ordered (reverse segments))
                     (task (progn
                             (lr-track--tl-update cursor ordered nil)
                             (lr-track--pick-task
                              (format "Activity from %s (search, or Skip time): "
                                      (lr-track--date-time cursor))
                              nil '(("Skip time" . :skip)))))
                     (target (cdr task)))
                (unless task (throw 'finish nil))
                (let* ((skip (eq target :skip))
                       (default (cond (skip (min now (lr-track--day-time cursor 0 0 1)))
                                      ((or until (keywordp target)) now)))
                       (action (cond (skip (format "skip to %s" (lr-track--date-time default)))
                                     (default (format "log to %s" (lr-track--date-time default)))
                                     (t (format "clock in from %s" (lr-track--date-time cursor)))))
                       (end (lr-track--read-until cursor now ordered (car task) default action)))
                  (cond
                   ((null end)
                    (when (lr-track--clock-task-from task cursor) (throw 'finish t)))
                   ((or skip (lr-track--log-task-interval task cursor end))
                    (push (list (if skip "Skipped" (car task)) cursor end) segments)
                    (setq cursor end)
                    (when progress (funcall progress cursor)))))))
            t))
      (lr-track--tl-end))))

(defun lr-track--backfill-pending (since &optional until)
  "Review from SINCE through UNTIL or now, preserving interrupted progress."
  (setq lr-track--checkin-since since
        lr-track--checkin-until until
        lr-track--pending-checkin-context 'review
        lr-track--last-close nil)
  (lr-track--modeline-refresh)
  (lr-track--backfill since until (lambda (cursor) (setq lr-track--checkin-since cursor))))

(defun lr-track--checkin-idle (_context)
  "Offer review even when there is no pending reminder."
  (let* ((now (float-time))
         (limit (or lr-track--checkin-until now))
         (known (or (lr-track--gap-start)
                    (and (bound-and-true-p org-clock-out-time) (float-time org-clock-out-time))))
         (since (if (and known (<= known limit)) known (- limit 3600.0))))
    (pcase (car (lr-track--read-checkin-choice
                 (if lr-track--checkin-until
                     (format "Review time from %s to %s? " (lr-track--date-time since) (lr-track--date-time limit))
                   (format "Review time from %s? " (lr-track--date-time since)))
                 '((?r "review" "choose an activity and use the clock picker")
                   (?n "clock in now" "pick a task starting now")
                   (?d "dismiss" "clear this reminder")
                   (?z "later" "leave the check-in pending"))))
      (?r (if (> (lr-track--clock-minutes since limit) 0)
              (if lr-track--checkin-until (lr-track--backfill-pending since limit)
                (lr-track--backfill-pending since))
            (message "Less than a minute to review.") nil))
      (?n (when (lr-track--pick-and-clock)
            (lr-track--bound-pending-review (float-time org-clock-start-time))
            (null lr-track--checkin-until)))
      (?d t))))

;;;###autoload
(defun lr-track-checkin (&optional context)
  "Offer to review the current clock or recent time."
  (interactive)
  (require 'org-clock)
  (lr-track--disarm-automatic-checkin)
  (let ((lr-track--resolving t))
    (when (if (lr-track--clocking-p)
              (lr-track--checkin-clocked context)
            (lr-track--checkin-idle (or context lr-track--pending-checkin-context)))
      (setq lr-track--away-pending nil
            lr-track--last-close nil
            lr-track--checkin-since nil
            lr-track--checkin-until nil
            lr-track--pending-checkin-context nil)
      (lr-track--modeline-refresh)
      (force-mode-line-update t))))

;;;###autoload
(defalias 'lr-track-backfill #'lr-track-checkin)

;;;; modeline

(defconst lr-track--checkin-badge
  (propertize " ! CHECK-IN PENDING  SPC d j " 'face 'lr-track-checkin-alert))
(defconst lr-track--checkin-badge-dim
  (propertize lr-track--checkin-badge 'face 'lr-track-checkin-alert-dim))

(defun lr-track--stop-checkin-pulse ()
  "Stop flashing without changing the check-in itself."
  (when lr-track--checkin-pulse-timer
    (cancel-timer lr-track--checkin-pulse-timer)
    (setq lr-track--checkin-pulse-timer nil)))

(defun lr-track--pulse-checkin ()
  "Alternate the badge colors while keeping the shortcut readable."
  (if (and (bound-and-true-p lr-track-mode) lr-track--pending-checkin-context)
      (progn
        (setq lr-track--modeline-cache
              (if (eq lr-track--modeline-cache lr-track--checkin-badge)
                  lr-track--checkin-badge-dim
                lr-track--checkin-badge))
        (force-mode-line-update t))
    (lr-track--stop-checkin-pulse)))

(defun lr-track--modeline-string () lr-track--modeline-cache)

(defun lr-track--state-glyph (state)
  (pcase state
    ((or 'engaged 'reading) "*")
    ('elsewhere "+")
    ('away "o")
    ('slept "z")
    (_ "-")))

(defun lr-track--modeline-refresh ()
  "Refresh the modeline with a pending reminder or the current clock warning."
  (if (and (bound-and-true-p lr-track-mode) lr-track--pending-checkin-context)
      (unless lr-track--checkin-pulse-timer
        (setq lr-track--checkin-pulse-timer
              (run-with-timer 0.65 0.65 #'lr-track--pulse-checkin)))
    (lr-track--stop-checkin-pulse))
  (setq lr-track--modeline-cache
        (if lr-track--pending-checkin-context
            (if (eq lr-track--modeline-cache lr-track--checkin-badge-dim)
                lr-track--checkin-badge-dim
              lr-track--checkin-badge)
          (let* ((since lr-track--stable-since)
                 (mins (and since (max 0 (floor (/ (- (float-time) since) 60.0)))))
                 (ago (if (and mins (> mins 0)) (format " %dm" mins) ""))
                 (clocked (lr-track--clocking-p)))
            (pcase lr-track--stable-state
              ('away  (if clocked (format " o away%s " ago) ""))
              ('slept (if clocked " z slept " ""))
              (_      ""))))))

;;;; tick engine

(defun lr-track--next-interval ()
  (if (lr-track--clocking-p) lr-track-interval-clocked lr-track-interval-idle))

(defun lr-track--schedule (interval)
  "Arm the next tick.  Single choke point: stamps `lr-track--last-tick' to now at
the same moment it sets the interval, so gap is always measured from here."
  (setq lr-track--interval interval
        lr-track--last-tick (float-time))
  (when (timerp lr-track--timer) (cancel-timer lr-track--timer))
  (let ((gen lr-track--generation))
    (setq lr-track--timer (run-with-timer interval nil #'lr-track--tick gen))))

(defun lr-track--transient-p (att)
  (or (eq (plist-get att :state) 'slept) (eq (plist-get att :cause) 'clock-step)))

(defun lr-track--tick-sense ()
  (let ((att (lr-track-attention-state)))
    (setq lr-track--tick-attention att)
    (let ((state (plist-get att :state)))
      (cond
       ((lr-track--transient-p att)
        ;; transient classes prove themselves in one tick; bypass hysteresis
        (setq lr-track--stable-state state
              lr-track--stable-since (float-time)
              lr-track--last-state state))
       ((eq state lr-track--last-state)
        (unless (eq lr-track--stable-state state)
          (setq lr-track--stable-state state lr-track--stable-since (float-time))))
       (t (setq lr-track--last-state state)))
      (when (memq state '(engaged reading))
        (setq lr-track--last-engaged (float-time))))))

(defun lr-track--tick-activity ()
  (if (not lr-track-log-activity)
      (setq lr-track--episode nil)
    (let* ((now (float-time))
           (new (pcase lr-track--stable-state
                  ((or 'engaged 'reading) 'engaged)
                  ('elsewhere 'elsewhere) ('away 'away) ('slept 'asleep)
                  (_ nil))))
      (when (and new (not (eq new (plist-get lr-track--episode :state))))
        (when (plist-get lr-track--episode :state)
          (lr-track--activity-log (plist-get lr-track--episode :state)
                                  (plist-get lr-track--episode :start) now))
        (setq lr-track--episode (list :state new :start now))))))

(defun lr-track--run-phase (phase)
  "Run PHASE contained.  Return non-nil ONLY when it has failed past the limit
\(i.e. the tick should back off); a successful phase returns nil."
  (condition-case e
      (progn
        (pcase phase
          ('sense (lr-track--tick-sense))
          ('live-clock (lr-track--tick-live-clock))
          ('heartbeat (lr-track--tick-heartbeat))
          ('activity (lr-track--tick-activity))
          ('nudge (lr-track--nudge-check))
          ('modeline (lr-track--modeline-refresh)))
        (setf (alist-get phase lr-track--phase-failures) 0)
        nil)                            ; success means not degraded
    (error
     (lr-track--log (intern (format "phase-%s" phase)) e)
     (let ((n (1+ (or (alist-get phase lr-track--phase-failures) 0))))
       (setf (alist-get phase lr-track--phase-failures) n)
       (>= n lr-track--phase-failure-limit)))))

(defun lr-track--tick (generation)
  "Run one tick, then reschedule, but only if this is the live generation."
  (when (= generation lr-track--generation)
    (let ((degraded nil))
      (setq lr-track--tick-attention '(:state unknown))
      (dolist (phase lr-track--phases)
        (when (lr-track--run-phase phase) (setq degraded t)))
      (when (bound-and-true-p lr-track-mode)
        (lr-track--schedule
         (if degraded lr-track-degraded-interval
           (condition-case _ (lr-track--next-interval) (error lr-track-degraded-interval))))))))

;;;; logging (mem)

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

;;;; status

;;;###autoload
(defun lr-track-status ()
  "Show, in plain language, what the coach thinks you are doing right now."
  (interactive)
  (let* ((state lr-track--stable-state)
         (e (lr-track-emacs-idle-seconds))
         (s (lr-track-system-idle-seconds))
         (task (lr-track--clock-task))
         (elapsed (lr-track--clock-elapsed))
         (since lr-track--stable-since))
    (with-current-buffer (get-buffer-create "*lr-track*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Right now\n\n" 'face 'bold))
        (insert (format "  state        %s%s\n" (lr-track--state-glyph state)
                        (concat " " (symbol-name state))))
        (when since (insert (format "  in state     %d min\n" (max 0 (floor (/ (- (float-time) since) 60.0))))))
        (insert (format "  at machine   %s (system idle %s)\n"
                        (if (and (numberp s) (< s lr-track-away-seconds)) "yes" "no/unknown")
                        (if (numberp s) (format "%ds" (round s)) "unknown")))
        (insert (format "  in Emacs     %s (Emacs idle %ds, %s)\n"
                        (if (< e lr-track-engaged-emacs-idle) "yes" "no")
                        (round e) (if lr-track--focused-p "focused" "unfocused")))
        (if task
            (insert (format "  clocked into %s%s\n" task
                            (if elapsed (format "  (%d min)" (round (/ elapsed 60.0))) "")))
          (insert "  clocked into (nothing)\n"))
        (cond
         ((and task (eq state 'away))
          (insert (propertize "\n  ! clocked but away from your machine.\n" 'face 'warning)))
         ((and task (eq state 'elsewhere))
          (insert "\n  | working outside Emacs, presumed on-task.\n")))
        (insert (format "\n  probe %s | banners today %d/%d\n"
                        (if (lr-track-sense-healthy-p) "healthy" "DEGRADED")
                        lr-track--budget-spent lr-track-daily-banner-budget))
        (insert (format "\n  Activity log: %s  (C-c C-x C-r for a clocktable)\n"
                        (abbreviate-file-name (lr-track--activity-file)))))
      (goto-char (point-min))
      (view-mode 1)
      (display-buffer (current-buffer)))))

;;;###autoload
(defun lr-track-doctor ()
  "Live self-check of the sensing seams."
  (interactive)
  (lr-track--sys-idle-probe)
  (sit-for 0.3)
  (message "lr-track: mode=%s ioreg=%s hid=%s emacs-idle=%.0fs focus=%s clocking=%s"
           (if (bound-and-true-p lr-track-mode) "on" "off")
           (if (executable-find "ioreg") "found" "MISSING")
           (let ((s lr-track--sys-idle-value)) (if (numberp s) (format "%.0fs" s) s))
           (lr-track-emacs-idle-seconds)
           lr-track--focused-p (lr-track--clocking-p)))

;;;; the mode

(defun lr-track--flush-episode ()
  "Write the in-progress activity episode so nothing is lost on mode-off."
  (when (and lr-track-log-activity (plist-get lr-track--episode :state))
    (ignore-errors
      (lr-track--activity-log (plist-get lr-track--episode :state)
                              (plist-get lr-track--episode :start) (float-time)))
    (setq lr-track--episode nil)))

(defun lr-track--on-kill-emacs ()
  "On a clean Emacs exit, mark the session clean (so next start won't recover)
and flush the in-progress episode.  Narrow, never blocks or signals."
  (ignore-errors (lr-track--state-put :clean t :heartbeat (float-time)))
  (lr-track--flush-episode))

(defun lr-track--reap-timers ()
  "Cancel any timer whose function name starts with lr-track (belt + braces)."
  (lr-track--stop-checkin-pulse)
  (dolist (tm (append timer-list timer-idle-list))
    (let ((fn (timer--function tm)))
      (when (and (symbolp fn) (string-prefix-p "lr-track" (symbol-name fn)))
        (ignore-errors (cancel-timer tm))))))

(defun lr-track--install-seams ()
  (add-function :after after-focus-change-function #'lr-track--focus-change)
  (unless (member lr-track--modeline-form global-mode-string)
    (setq global-mode-string (append (or global-mode-string '("")) (list lr-track--modeline-form))))
  (add-hook 'kill-emacs-hook #'lr-track--on-kill-emacs)
  (when (boundp 'doom-before-reload-hook)
    (add-hook 'doom-before-reload-hook #'lr-track--teardown)))

(defun lr-track--remove-seams ()
  (remove-function after-focus-change-function #'lr-track--focus-change)
  (setq global-mode-string (delete lr-track--modeline-form global-mode-string))
  (remove-hook 'kill-emacs-hook #'lr-track--on-kill-emacs)
  (when (boundp 'doom-before-reload-hook)
    (remove-hook 'doom-before-reload-hook #'lr-track--teardown)))

(defun lr-track--recover-on-startup ()
  "Run crash recovery before the automatic review can read input."
  (let ((lr-track--resolving t))
    (ignore-errors (lr-track--recover))))

(defun lr-track--enable ()
  (setq lr-track--generation (1+ lr-track--generation)
        lr-track--pending-checkin-context nil
        lr-track--checkin-since nil
        lr-track--checkin-until nil)
  (lr-track--disarm-automatic-checkin)
  (lr-track--reap-timers)
  (lr-track--focus-change)
  ;; crash detection: snapshot the previous session's state, then arm ours
  ;; (:clean nil means "this session has not exited cleanly yet").
  (setq lr-track--state-prev (lr-track--read-state)
        lr-track--recovered nil
        lr-track--state (list :clean nil :pid (emacs-pid)
                              :session-id (format "%d-%d" (emacs-pid) (floor (float-time)))
                              :heartbeat (float-time) :clock nil))
  (lr-track--write-state lr-track--state)
  (lr-track--install-seams)
  (setq lr-track--stable-state 'unknown lr-track--stable-since (float-time)
        lr-track--last-state nil lr-track--episode nil lr-track--incidents nil
        lr-track--away-pending nil lr-track--snooze-until nil lr-track--last-close nil)
  ;; close any clock a crashed session left open, after the first frame is up
  (run-with-idle-timer 5 nil #'lr-track--recover-on-startup)
  (when lr-track-checkin-on-startup
    (let ((prev-hb (plist-get lr-track--state-prev :heartbeat)))
      (lr-track--trigger-checkin 'startup (and (numberp prev-hb) prev-hb))))
  (lr-track--schedule 5.0))

(defun lr-track--teardown ()
  (setq lr-track--generation (1+ lr-track--generation))
  (when (timerp lr-track--timer) (cancel-timer lr-track--timer) (setq lr-track--timer nil))
  (lr-track--disarm-automatic-checkin)
  (lr-track--drop-automatic-checkin-choice)
  (lr-track--reap-timers)
  (lr-track--remove-seams)
  (lr-track-sense-cleanup)
  (lr-track--flush-episode)
  ;; deliberate disable is not a crash: drop the clock pointer so a later crash
  ;; (while the mode is off) can't trigger recovery of a stale clock.
  (when lr-track--state (ignore-errors (lr-track--state-put :clock nil)))
  (setq lr-track--modeline-cache "" lr-track--focused-p t
        lr-track--unfocused-since nil lr-track--pending-checkin-context nil
        lr-track--checkin-since nil lr-track--checkin-until nil))

;;;###autoload
(define-minor-mode lr-track-mode
  "Background attention tracking + accountability coach."
  :global t :group 'lr-track
  (if lr-track-mode (lr-track--enable) (lr-track--teardown)))

(provide 'lr-track)
;;; lr-track.el ends here
