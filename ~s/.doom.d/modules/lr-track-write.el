;;; lr-track-write.el --- Explicit clock edits and undo -*- lexical-binding: t; -*-

;;; Code:

(require 'lr-track)


(defconst lr-track--undo-max 10
  "Undo records kept; the oldest beyond this can no longer be undone.")
(defvar lr-track--undo-stack nil
  "Undo records, newest first, at most `lr-track--undo-max'.")

(defun lr-track--ask-say (text)
  "Echo TEXT without logging it in *Messages*."
  (let ((message-log-max nil))
    (message "%s" text)))

(defun lr-track--ask-minute (f)
  "Float time F floored to the minute, the resolution of a CLOCK stamp."
  (* 60.0 (floor f 60)))

(defun lr-track--ask-dur (secs)
  "SECS as a compact duration: 25m, 2h, 1h12m."
  (lr-track--fmt-dur (/ (max 0.0 secs) 60.0)))

(defun lr-track--ask-name (s)
  "Keep the hint next to a right-to-left task name in reading order."
  (bidi-string-mark-left-to-right s))

(defun lr-track--note-line (tag text)
  "The note line for TAG and TEXT, without indentation."
  (format "- lr %s: %s" tag text))

(defun lr-track--time-file ()
  "`lr-track-time-file', expanded."
  (expand-file-name lr-track-time-file))

(defun lr-track--time-buffer (file)
  "Visit FILE without displaying it, preserving unsaved edits."
  (let ((buf (find-buffer-visiting file)))
    (cond
     ((null buf)
      (let ((enable-local-variables :safe)
            (enable-dir-local-variables nil)
            (large-file-warning-threshold nil))
        (find-file-noselect file t)))
     ((or (verify-visited-file-modtime buf) (buffer-modified-p buf)) buf)
     (t (with-current-buffer buf (revert-buffer t t t))
        buf))))


(defun lr-track--target (marker)
  "Snapshot the heading at MARKER for a later, checked selection."
  (org-with-point-at marker
    (when (and buffer-file-name (org-at-heading-p))
      (list :name (substring-no-properties (org-get-heading t t t t))
            :file buffer-file-name :marker (copy-marker (point) t)
            :heading (buffer-substring-no-properties (point) (line-end-position))))))

(defun lr-track--choose (prompt)
  "Search all tasks for PROMPT.  Keep a new activity in memory until commit."
  (when-let* ((pick (lr-track--pick-task prompt)))
    (if (eq (cdr pick) :new)
        (list :new t :name (car pick) :file (lr-track--time-file))
      (or (lr-track--target (cdr pick))
          (user-error "Choose a heading saved in an Org file")))))

(defun lr-track--check-buffer (buf)
  (unless (and (buffer-live-p buf)
               (with-current-buffer buf
                 (and (derived-mode-p 'org-mode)
                      (not buffer-read-only) buffer-file-name
                      (file-writable-p buffer-file-name)
                      (verify-visited-file-modtime buf))))
    (user-error "Clock file closed, read-only or changed on disk. Check it first")))

(defun lr-track--target-checked (target &optional allow-new)
  "Resolve TARGET again before a write.  ALLOW-NEW permits a draft."
  (let* ((name (plist-get target :name))
         (new (plist-get target :new))
         (m (plist-get target :marker))
         (buf (if new (lr-track--time-buffer (plist-get target :file))
                (and (markerp m) (marker-buffer m)))))
    (lr-track--check-buffer buf)
    (unless (and (stringp name) (not (string-blank-p name))
                 (not (string-match-p "[\n\r]" name)))
      (user-error "Choose a single-line activity"))
    (with-current-buffer buf
      (org-with-wide-buffer
       (if new
           (let ((case-fold-search nil))
             (goto-char (point-min))
             (when (re-search-forward (concat "^\\* " (regexp-quote name) "$") nil t)
               (setq m (copy-marker (line-beginning-position) t))))
         (goto-char m)
         (unless (and (org-at-heading-p)
                      (equal (plist-get target :heading)
                             (buffer-substring-no-properties (point) (line-end-position))))
           (user-error "The heading changed. Choose it again")))))
    (unless (or m (and new allow-new))
      (user-error "Task disappeared. Choose it again"))
    (plist-put (copy-sequence target) :marker m)))

(defun lr-track--op-create-label (target)
  "Append TARGET's heading and return a marker at the start of the addition."
  (let* ((resolved (lr-track--target-checked target t))
         (buf (lr-track--time-buffer (plist-get target :file))))
    (unless (plist-get resolved :marker)
      (with-current-buffer buf
        (save-restriction
          (widen)
          (goto-char (point-max))
          (prog1 (point-marker)
            (unless (bolp) (insert "\n"))
            (insert "\n* " (plist-get target :name) "\n")))))))

(defun lr-track--entry-region (pos)
  "(BEG . END) of the entry whose heading is at or above POS: its heading
line to the next heading of any level."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (unless (looking-at "\\*+ ")
      (re-search-backward "^\\*+ " nil 'move))
    (let ((beg (point)))
      (end-of-line)
      (cons beg (if (re-search-forward "^\\*+ " nil t)
                    (match-beginning 0)
                  (point-max))))))

(defun lr-track--ask-in-start-minute-p (at start)
  "Non-nil when AT reads as START's minute or earlier, as a CLOCK stamp does.
A line from START ending there is 0:00 (org removes it), so it is cancelled,
never extended into the next minute."
  (< at (+ (lr-track--ask-minute start) 60.0)))

(defun lr-track--insert-log (hd purpose text &optional note)
  "Write TEXT to HD's drawer for PURPOSE.  Return its undo reference.
When restoring NOTE after a same-minute switch, reuse the reference held by
the original clock-in so its own undo can still find the right list item."
  (org-with-point-at hd
    (let ((size (buffer-size)))
      (goto-char (lr-org-log-position purpose))
      (let* ((created (/= size (buffer-size)))
             (start (point))
             (indent (save-excursion
                       (forward-line -1)
                       (if (looking-at "[ \t]+") (match-string-no-properties 0) "")))
             (line (concat indent (string-remove-suffix "\n" text))))
        (insert-and-inherit line "\n")
        (let ((ref (or note (list :pos nil :line nil :created nil :purpose purpose))))
          (setf (plist-get ref :pos) (copy-marker start t)
                (plist-get ref :line) line
                (plist-get ref :created) created)
          ref)))))

(defun lr-track--log-intact-p (ref hd)
  "Check REF's exact line and its drawer under HD before deletion."
  (when-let* ((pos (plist-get ref :pos))
              ((marker-buffer pos))
              ((eq (marker-buffer pos) (marker-buffer hd))))
    (org-with-point-at pos
      (and (bolp)
           (equal (plist-get ref :line)
                  (buffer-substring-no-properties (point) (line-end-position)))
           (let* ((drawer (org-element-lineage (org-element-at-point) '(drawer) t))
                  (name (and drawer (org-element-property :drawer-name drawer))))
             (and name (equal (upcase name) (lr-org-log-drawer (plist-get ref :purpose)))))
           (progn (org-back-to-heading t) (= (point) hd))))))

(defun lr-track--remove-log (ref)
  "Remove a verified REF in the current buffer or its undo preview."
  (save-excursion
    (goto-char (marker-position (plist-get ref :pos)))
    (delete-region (point) (line-beginning-position 2))
    (when (plist-get ref :created)
      (org-remove-empty-drawer-at (point)))))

(defun lr-track--running-note ()
  "Find the current clock's own intact note, never a nearby lookalike."
  (cl-loop for record in lr-track--undo-stack
           thereis (cl-loop for action in (plist-get record :actions)
                            when (and (eq (plist-get action :type) 'cancel)
                                      (lr-track--undo-cancel-ok action))
                            return (plist-get action :note))))

(defun lr-track--ask-clock-in (name marker from note)
  "Clock into NAME at MARKER from FROM and add NOTE to its STATS drawer.
Return (UNDO-ACTION . BUFFER)."
  (when (lr-track--clocking-p)
    (error "%s is still running" (lr-track--clock-task)))
  (lr-track--clock-task-from (cons name marker) from)
  (unless (and (lr-track--clocking-p)
               (markerp org-clock-marker) (marker-buffer org-clock-marker)
               (= (float-time org-clock-start-time) from))
    (error "Clocking into %s did not take" name))
  (let ((buf (marker-buffer org-clock-marker))
        (stamp (lr-track--ts (seconds-to-time from))))
    (org-with-point-at org-clock-marker
      (beginning-of-line)
      (unless (looking-at (concat "[ \t]*CLOCK: " (regexp-quote stamp)))
        (error "The running line of %s is not where org keeps it" name)))
    (cons (list :type 'cancel :buffer buf :start from :stamp stamp
                :note (lr-track--insert-log org-clock-hd-marker 'tracker note)
                :hd (copy-marker org-clock-hd-marker) :name name)
          buf)))

(defun lr-track--op-start (n from tag text)
  "Run (:start N :from FROM :tag TAG :text TEXT); return (ACTION . BUFFER)."
  (let ((stream (lr-track--target-checked n)))
    (lr-track--ask-clock-in (plist-get stream :name) (plist-get stream :marker)
                            from (lr-track--note-line tag text))))

(defun lr-track--last-in-drawer-p (marker)
  "Whether the line at MARKER sits at the end of a drawer."
  (org-with-point-at marker
    (forward-line 1)
    (looking-at-p "[ \t]*:END:[ \t]*$")))

(defun lr-track--op-end-at (at)
  "End the running clock at AT and return (ACTION . BUFFER).
Cancel a zero-minute clock together with its own unedited STATS note."
  (unless (lr-track--clocking-p) (error "No clock runs to end"))
  (lr-track--sync-running-start)
  (let* ((buf (marker-buffer org-clock-marker))
         (hd (copy-marker org-clock-hd-marker))
         (heading (org-with-point-at hd
                    (buffer-substring-no-properties (point) (line-end-position))))
         (name (or (lr-track--clock-task) "the task"))
         (start (float-time org-clock-start-time))
         (stamp (lr-track--ts org-clock-start-time))
         (end (lr-track--running-line-end))
         (bol (with-current-buffer buf
                (save-excursion
                  (save-restriction
                    (widen)
                    (goto-char org-clock-marker)
                    ;; New entries for the same task can be inserted above
                    ;; this clock when a return review splits its interval.
                    (copy-marker (line-beginning-position) t)))))
         (empty (lr-track--ask-in-start-minute-p at start))
         (note (and empty (lr-track--running-note)))
         ;; A later backfill may have pushed the running pair to the bottom.
         (clock-last (and empty (lr-track--last-in-drawer-p bol)))
         (note-last (and note (lr-track--last-in-drawer-p (plist-get note :pos))))
         (r (lr-track--autoout (if empty (min at start) at) 'answer))
         (line nil))
    (when (or (not r) (eq (plist-get r :action) 'failed) (lr-track--clocking-p))
      (set-marker bol nil)
      (error "Could not end %s at %s" name (lr-track--ts-hm at)))
    (when note
      (org-with-point-at hd (lr-track--remove-log note)))
    (when (and (eq (plist-get r :action) 'clock-out)
               (not (plist-get r :line-removed)))
      (with-current-buffer buf
        (save-excursion
          (save-restriction
            (widen)
            (goto-char bol)
            (when (looking-at (concat "[ \t]*CLOCK: " (regexp-quote stamp) "--.*$"))
              (setq line (match-string-no-properties 0)))))))
    (lr-track--set-last-stop (plist-get r :at) t)
    (unless line (set-marker bol nil))
    (cons (list :type 'reopen :hd hd :heading heading :name name :start start :end end
                :bol (and line bol) :line line
                :note note :clock-last clock-last :note-last note-last
                :ended-at (plist-get r :at))
          buf)))


(defun lr-track--op-log (target from to tag text)
  "Insert a closed interval into LOGBOOK and its note into STATS."
  (unless (> (lr-track--clock-minutes from to) 0)
    (user-error "Choose a range of at least one minute"))
  (let ((hd (plist-get (lr-track--target-checked target) :marker)))
    (mapcar (lambda (ref)
              (list :type 'log :buffer (marker-buffer hd) :hd (copy-marker hd) :ref ref))
            (list (lr-track--insert-log hd 'clock (lr-track--closed-clock-line from to))
                  (lr-track--insert-log hd 'tracker (lr-track--note-line tag text))))))

(defun lr-track--save-touched (buffers)
  "Save each touched file and surface any failure to the user."
  (let (failure)
    (dolist (b (delete-dups (delq nil (flatten-tree buffers))))
      (when (buffer-live-p b)
        (condition-case err
            (progn
              (lr-track--save-buffer b)
              (when (buffer-modified-p b)
                (setq failure (list 'error (format "%s is still unsaved" (buffer-name b))))))
          (error (setq failure err)))))
    failure))

(defmacro lr-track--with-answer-globals (&rest body)
  "Run BODY as an answer writes: pristine org globals, no clock resolution,
no TODO state change, lr-track's own clock-outs, and quiet inner messages.
`org-clock-in-resume' is nil: with it (Doom sets it) a clock-in takes over an
open line left in the entry, rewrites its start and undo then deletes it."
  (declare (indent 0) (debug t))
  `(lr-track--with-pristine-org-globals
     (let ((org-clock-auto-clock-resolution nil)
           (org-clock-in-resume nil)
           (org-clock-in-switch-to-state nil)
           (org-clock-leftover-time nil)
           (lr-track--internal t)
           (inhibit-message t)
           (message-log-max nil))
       ,@body)))

(defun lr-track--push-undo (record)
  "Push RECORD on the undo stack, dropping (and freeing) the oldest past 10."
  (push record lr-track--undo-stack)
  (when (> (length lr-track--undo-stack) lr-track--undo-max)
    (dolist (old (nthcdr lr-track--undo-max lr-track--undo-stack))
      (lr-track--undo-release old))
    (setq lr-track--undo-stack (seq-take lr-track--undo-stack lr-track--undo-max))))


(defun lr-track--interrupted-line (saved)
  "Find one exact clock under SAVED's original heading, never a child."
  (let ((file (plist-get saved :file)) (path (plist-get saved :olp))
        (start (plist-get saved :start)))
    (when (and start (stringp file) (not (file-remote-p file))
               (file-readable-p file) path (proper-list-p path))
      (let* ((buf (lr-track--time-buffer file))
             (hd (with-current-buffer buf (ignore-errors (org-find-olp path t))))
             (target (and hd (lr-track--target hd)))
             (stamp (lr-track--ts (seconds-to-time start)))
             (re (concat "^[ \t]*CLOCK: " (regexp-quote stamp)))
             matches)
        (when target
          (org-with-point-at hd
            (let ((limit (org-entry-end-position)))
              (while (re-search-forward re limit t)
                (push (line-beginning-position) matches)))
            (when (length= matches 1)
              (goto-char (car matches))
              (let* ((text (buffer-substring-no-properties (point) (line-end-position)))
                     (end (lr-track--clock-line-end))
                     (from (lr-track--ask-minute start)))
                (when (and (or (not end) (> end from))
                           (equal (string-trim-left text)
                                  (if end (string-trim-right (lr-track--closed-clock-line from end))
                                    (concat "CLOCK: " stamp))))
                  (list :target target :pos (copy-marker (point) t) :text text
                        :from from :to (or end from) :open (not end)))))))))))

(defun lr-track--trim-interrupted (target row from to)
  "Replace only the answered part of ROW.  Keep both untouched sides."
  (let ((hd (plist-get (lr-track--target-checked target) :marker))
        (pos (plist-get row :pos)) (start (plist-get row :from)))
    (unless (and (<= start from (plist-get row :to)) (< from to)
                 (equal (lr-track--undo-line-at pos) (plist-get row :text))
                 (org-with-point-at pos (org-back-to-heading t) (= (point) hd)))
      (user-error "Saved clock changed. Reopen the time menu"))
    (org-with-point-at pos
      (let* ((beg (point)) (end (line-beginning-position 2))
             (old (buffer-substring-no-properties beg end))
             (indent (substring old 0 (string-match "CLOCK:" old)))
             (new (concat (when (< start from)
                            (concat indent (lr-track--closed-clock-line start from)))
                          (when (< to (plist-get row :to))
                            (concat indent (lr-track--closed-clock-line to (plist-get row :to)))))))
        (delete-region beg end)
        (insert new)
        ;; Keep both boundaries around the restored tail across nested undos.
        (list :type 'replace :buffer (current-buffer) :beg (copy-marker beg)
              :end (copy-marker (point) t) :old old :new new)))))

(defun lr-track--edit-records (ops)
  "Group a set of closed intervals and new headings into one reversible edit."
  (let (buffers changes actions appended success)
    (dolist (op ops)
      (let* ((target (lr-track--target-checked (cadr op) t))
             (marker (plist-get target :marker))
             (buf (if marker (marker-buffer marker)
                    (lr-track--time-buffer (plist-get target :file)))))
        (unless (memq buf buffers)
          (push buf buffers)
          (setq changes (nconc (prepare-change-group buf) changes)))))
    (unwind-protect
        (progn
          (activate-change-group changes)
          (dolist (op ops)
            (pcase (car op)
              (:recover (push (apply #'lr-track--trim-interrupted (cdr op)) actions))
              (:create-label
               (when-let* ((beg (lr-track--op-create-label (cadr op)))
                           (buf (marker-buffer beg)))
                 (unless (assq buf appended) (push (cons buf beg) appended))))
              (:log
               ;; Undo each insertion separately.  A running clock can tick
               ;; between the two drawers without invalidating either edit.
               (dolist (a (apply #'lr-track--op-log (cdr op)))
                 (let ((beg (alist-get (plist-get a :buffer) appended)))
                   (unless (and beg (>= (plist-get a :hd) beg))
                     (push a actions)))))))
          ;; New headings and their contents are one exact-text addition.
          (dolist (pair appended)
            (org-with-point-at (cdr pair)
              (push (list :type 'replace :buffer (car pair) :beg (cdr pair)
                          :end (copy-marker (point-max)) :old ""
                          :new (buffer-substring-no-properties (point) (point-max)))
                    actions)))
          (setq success t))
      (if success (accept-change-group changes) (cancel-change-group changes)))
    ;; The caller pushes each action onto the undo stack.  Feed it the
    ;; creation order so a drawer's first entry is the last one removed.
    (nreverse actions)))

(defun lr-track--execute-plan (ops message)
  "Apply checked OPS and keep one undo record.  Show MESSAGE after success."
  (let ((last-end lr-track--last-clock-end)
        (before (copy-sequence lr-track--state))
        (recovery (assq :recover ops))
        actions touched labels logs err)
    (when (assq :end-at ops)
      (unless (lr-track--clocking-p) (user-error "Clock already stopped"))
      (lr-track--check-buffer (marker-buffer org-clock-marker))
      (org-with-point-at org-clock-marker
        (unless (and (save-excursion
                       (beginning-of-line)
                       (looking-at (concat "[ \t]*CLOCK: "
                                           (regexp-quote (lr-track--ts org-clock-start-time)))))
                     (>= (point) (match-end 0)))
          (user-error "The running line moved. Check the Org clock first"))))
    (dolist (op ops)
      (when (memq (car op) '(:start :log :recover))
        (let ((target (lr-track--target-checked (cadr op) t)))
          (unless (plist-get target :marker)
            (cl-pushnew (list :create-label target) labels :test #'equal)))
        (when (eq :log (car op)) (push op logs))))
    (lr-track--with-answer-globals
      (condition-case e
          (progn
            (when-let* ((stop (assq :end-at ops))
                        (result (lr-track--op-end-at (cadr stop))))
              (push (car result) actions)
              (push (cdr result) touched))
            (when (or recovery labels logs)
              (let ((patches (lr-track--edit-records
                              (append (nreverse labels) (nreverse logs)
                                      (and recovery (list recovery))))))
                (dolist (a patches)
                  (push a actions)
                  (push (plist-get a :buffer) touched)))
              (dolist (op ops)
                (when (eq (car op) :log) (lr-track--set-last-stop (nth 3 op)))))
            (when-let* ((start (assq :start ops))
                        (result (apply #'lr-track--op-start (cdr start))))
              (push (car result) actions)
              (push (cdr result) touched)))
        ((error quit) (setq err e))))
    (when actions
      (when (and (assq :start ops) (lr-track--clocking-p))
        (condition-case e (lr-track--tick-live-clock)
          (error (setq err e))))
      (setq err (or (lr-track--save-touched touched) err))
      (when (or recovery (assq :start ops) (assq :end-at ops))
        (let* ((cursor (nth 4 recovery))
               (tail (and cursor (< cursor (plist-get (nth 2 recovery) :to))
                          (plist-put (copy-sequence (plist-get before :running)) :start cursor))))
          (lr-track--state-put :running (or tail (lr-track--running-info)) :confirmed nil
                               :review-from (and tail cursor) :snooze nil)))
      (when (and (not recovery) (not (lr-track--clocking-p)) (plist-get lr-track--state :running)
                 (seq-some (lambda (op)
                             (and (eq (car op) :log)
                                  (= (nth 2 op) (lr-track--ask-minute
                                                 (plist-get (plist-get lr-track--state :running) :at)))))
                           ops))
        (lr-track--state-put :running nil :confirmed nil :review-from nil))
      (lr-track--push-undo
       (list :actions actions :before before :label message :recovery (and recovery t)
             :restored-restart (and (not (plist-get lr-track--state :running))
                                    (plist-get before :running))
             :last-end-before last-end :last-end-after lr-track--last-clock-end))
      (run-hook-with-args
       'lr-track-after-edit-hook
       (if (and (not err) (assq :start ops) (not (assq :log ops))
                (= (nth 2 (assq :start ops)) (lr-track--ask-minute (float-time)))
                (or (assq :end-at ops) (not (plist-get before :running))))
           'start 'edit)))
    (when err
      (if actions
          (user-error "%s. Partial change, SPC d u to undo" (error-message-string err))
        (signal (car err) (cdr err))))
    (lr-track--ask-say (concat message "    SPC d u undo"))
    t))

(defvar lr-track-after-edit-hook nil)

(defun lr-track--undo-release (record)
  "Free the markers RECORD holds."
  (dolist (a (plist-get record :actions))
    (dolist (k '(:beg :end :hd :bol))
      (let ((m (plist-get a k)))
        (when (markerp m) (set-marker m nil))))))

(defun lr-track--undo-line-at (bol)
  "The text of the line starting at marker BOL, or nil when it is gone."
  (when (and (markerp bol) (buffer-live-p (marker-buffer bol)))
    (with-current-buffer (marker-buffer bol)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char bol)
          (and (bolp)
               (buffer-substring-no-properties (point) (line-end-position))))))))

(defun lr-track--undo-cancel-ok (a)
  "Non-nil when cancel action A still finds its running line and note."
  (and (lr-track--clocking-p)
       (markerp org-clock-marker)
       (eq (marker-buffer org-clock-marker) (plist-get a :buffer))
       (equal (plist-get a :hd) org-clock-hd-marker)
       (= (float-time org-clock-start-time) (plist-get a :start))
       (org-with-point-at org-clock-marker
         (beginning-of-line)
         (looking-at-p (concat "[ \t]*CLOCK: " (regexp-quote (plist-get a :stamp))
                               "\\(?:--\\[[^]\n]+\\] => +[0-9]+:[0-9][0-9]\\)?[ \t]*$")))
       (lr-track--log-intact-p (plist-get a :note) (plist-get a :hd))))

(defun lr-track--undo-replacement-text (action cancels)
  "Text ACTION will replace after this undo cancels its running clock.
Preview cancellation in a temporary Org buffer when the clock was inserted
inside a newly created heading's patch.  Real buffers remain untouched."
  (let* ((buf (plist-get action :buffer))
         (beg (plist-get action :beg)) (end (plist-get action :end))
         (text (with-current-buffer buf (buffer-substring-no-properties beg end)))
         (cancel (seq-find (lambda (c) (and (eq (plist-get c :buffer) buf)
                                           (lr-track--undo-cancel-ok c))) cancels)))
    (if (or (equal text (plist-get action :new)) (not cancel)) text
      (let ((source (with-current-buffer buf
                      (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
            (clock-pos (marker-position org-clock-marker))
            (a (marker-position beg)) (b (marker-position end)))
        (with-temp-buffer
          (insert source)
          (delay-mode-hooks (org-mode))
          (let ((left (copy-marker a t)) (right (copy-marker b))
                (clock (copy-marker clock-pos)))
            (lr-track--remove-log (plist-get cancel :note))
            (goto-char clock)
            (delete-region (line-beginning-position) (line-beginning-position 2))
            (org-remove-empty-drawer-at (point))
            (buffer-substring-no-properties left right)))))))

(defun lr-track--undo-refusal (record)
  "Why RECORD cannot be undone as it stands, or nil when it can."
  (let ((cancels (seq-filter (lambda (a) (eq (plist-get a :type) 'cancel))
                             (plist-get record :actions))))
    (catch 'why
      (dolist (a (plist-get record :actions))
        (lr-track--check-buffer (or (plist-get a :buffer)
                                    (marker-buffer (plist-get a :hd))))
        (pcase (plist-get a :type)
          ('log
           (unless (lr-track--log-intact-p (plist-get a :ref) (plist-get a :hd))
             (throw 'why "the clock or note it wrote changed")))
          ('replace
           (let ((b (plist-get a :beg)) (e (plist-get a :end)))
             (unless (and (buffer-live-p (plist-get a :buffer))
                          (markerp b) (marker-buffer b) (markerp e) (marker-buffer e)
                          (<= b e)
                          (equal (plist-get a :new)
                                 (with-current-buffer (plist-get a :buffer)
                                   (save-restriction
                                     (widen)
                                     (lr-track--undo-replacement-text a cancels)))))
               (throw 'why "the lines it wrote were changed since"))))
          ('cancel
           (unless (lr-track--undo-cancel-ok a)
             (throw 'why (format "%s from %s is no longer the running clock as written"
                                 (plist-get a :name)
                                 (lr-track--ts-hm (plist-get a :start))))))
          ('reopen
           (unless (and (markerp (plist-get a :hd)) (marker-buffer (plist-get a :hd)))
             (throw 'why (format "%s is gone" (plist-get a :name))))
           (unless (equal (lr-track--undo-line-at (plist-get a :hd)) (plist-get a :heading))
             (throw 'why "the original heading changed"))
           (when (and (plist-get a :line)
                      (not (equal (plist-get a :line)
                                  (lr-track--undo-line-at (plist-get a :bol)))))
             (throw 'why (format "the ended line of %s was changed since"
                                 (plist-get a :name))))
           (when (and (lr-track--clocking-p)
                      (not (seq-some (lambda (c)
                                       (= (plist-get c :start)
                                          (float-time org-clock-start-time)))
                                     cancels)))
             (throw 'why (format "another clock runs (%s)" (lr-track--clock-task)))))))
      nil)))

(defconst lr-track--open-clock-re
  "^[ \t]*CLOCK: \\[[^]\n]*\\][ \t]*$"
  "A CLOCK line with a start and no end: the shape org resumes.")

(defun lr-track--undo-reopen-in-place (a)
  "Run reopen action A's line again where it stands; non-nil when it runs.
Its closed line, still at A's :bol as written, goes back to its open form,
CLOCK: [START], and org resumes that very line (`org-clock-in-resume'): it
keeps its place in the LOGBOOK and leaves STATS alone, so write then undo
gives the bytes back.  nil, with nothing changed, when there is no such
line, or when another open line in the entry is the one org would resume."
  (let ((bol (plist-get a :bol))
        (line (plist-get a :line))
        (hd (plist-get a :hd)))
    (when (and (markerp bol) (buffer-live-p (marker-buffer bol))
               (markerp hd) (eq (marker-buffer hd) (marker-buffer bol))
               (stringp line)
               (string-match "\\`[ \t]*CLOCK: \\[[^]\n]*\\]" line))
      (let ((open (match-string 0 line))
            (ready nil))
        (with-current-buffer (marker-buffer bol)
          (save-excursion
            (save-restriction
              (widen)
              (let ((region (lr-track--entry-region hd)))
                (goto-char (car region))
                (when (and (<= (car region) bol (cdr region))
                           (not (re-search-forward lr-track--open-clock-re
                                                   (cdr region) t)))
                  (goto-char bol)
                  (when (looking-at (concat (regexp-quote line) "$"))
                    (delete-region (+ (point) (length open)) (line-end-position))
                    (setq ready t)))))))
        (when ready
          (let ((org-clock-in-resume t))
            (with-current-buffer (marker-buffer hd)
              (save-excursion
                (save-restriction
                  (widen)
                  (goto-char hd)
                  (org-clock-in)))))
          (unless (and (lr-track--clocking-p)
                       (eq (marker-buffer org-clock-marker) (marker-buffer bol))
                       (= (marker-position bol)
                          (with-current-buffer (marker-buffer bol)
                            (save-excursion
                              (save-restriction
                                (widen)
                                (goto-char org-clock-marker)
                                (line-beginning-position))))))
            (error "%s did not resume its own line" (plist-get a :name)))
          ;; the stamp holds the minute; the clock keeps its own start
          (setq org-clock-start-time (seconds-to-time (plist-get a :start)))
          t)))))

(defun lr-track--undo-apply (a)
  "Apply undo action A; return the buffers it touched."
  (pcase (plist-get a :type)
    ('log
     (org-with-point-at (plist-get a :hd)
       (lr-track--remove-log (plist-get a :ref)))
     (list (plist-get a :buffer)))
    ('replace
     (org-with-point-at (plist-get a :beg)
       (delete-region (point) (plist-get a :end))
       (insert (plist-get a :old)))
     (list (plist-get a :buffer)))
    ('cancel
     (org-with-point-at (plist-get a :hd)
       (lr-track--remove-log (plist-get a :note)))
     (org-clock-cancel)
     (list (plist-get a :buffer)))
    ('reopen
     (let ((bol (plist-get a :bol))
           (start (plist-get a :start)))
       (unless (lr-track--undo-reopen-in-place a)
         (when (and (plist-get a :line) (markerp bol))
           (with-current-buffer (marker-buffer bol)
             (save-excursion
               (save-restriction
                 (widen)
                 (goto-char bol)
                 (delete-region (point) (min (point-max) (1+ (line-end-position))))))))
         (let ((org-log-states-order-reversed (if (plist-get a :clock-last) nil
                                                org-log-states-order-reversed)))
           (lr-track--clock-task-from (cons (plist-get a :name) (plist-get a :hd)) start)))
       (unless (and (lr-track--clocking-p) (= (float-time org-clock-start-time) start))
         (error "%s did not start again" (plist-get a :name)))
       (when-let* ((note (plist-get a :note)))
         (let ((org-log-states-order-reversed (if (plist-get a :note-last) nil
                                                org-log-states-order-reversed)))
           (lr-track--insert-log org-clock-hd-marker 'tracker
                                 (string-trim-left (plist-get note :line)) note)))
       (let ((end (plist-get a :end)))
         (when (and (numberp end) (> end start))
           (lr-track--advance-clock-line end)))
       (list (marker-buffer org-clock-marker))))))

(defun lr-track-undo ()
  "Undo the last tracker write by exact text.
A line it wrote is removed, a clock it started is cancelled, a clock it ended
runs again from its own start.  Refuse if the affected text has changed."
  (interactive)
  (let ((rec (car lr-track--undo-stack)))
    (if (null rec)
        (lr-track--ask-say "Nothing to undo: no tracker write left this session.")
      (let ((why (lr-track--undo-refusal rec)))
        (if why
            (lr-track--ask-say (format "Cannot undo because %s." why))
          (pop lr-track--undo-stack)
          (let ((touched nil) (err nil))
            (lr-track--with-answer-globals
              (condition-case e
                  (dolist (a (plist-get rec :actions))
                    (push (lr-track--undo-apply a) touched))
                (error (setq err e))))
            (setq err (or (lr-track--save-touched touched) err))
            (lr-track--undo-release rec)
            (when (and (not err)
                       (equal lr-track--last-clock-end (plist-get rec :last-end-after)))
              (lr-track--set-last-stop (plist-get rec :last-end-before) t))
            (when (or (seq-some (lambda (a) (memq (plist-get a :type) '(cancel reopen)))
                                (plist-get rec :actions))
                      (and (not (lr-track--clocking-p))
                           (or (plist-get rec :recovery)
                               (and (not (plist-get lr-track--state :running))
                                    (plist-get rec :restored-restart)))))
              (lr-track--state-put :running (or (lr-track--running-info)
                                                (plist-get (plist-get rec :before) :running))
                                   :confirmed (plist-get (plist-get rec :before) :confirmed)
                                   :review-from (plist-get (plist-get rec :before) :review-from)))
            (run-hook-with-args 'lr-track-after-edit-hook 'undo)
            (if err
                (progn (lr-track--log 'undo err)
                       (lr-track--ask-say (format "Undo stopped: %s."
                                                  (error-message-string err))))

              (lr-track--ask-say (format "Undone: %s." (plist-get rec :label))))))))))

(provide 'lr-track-write)
;;; lr-track-write.el ends here
