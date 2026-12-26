;;; lr-track-day.el --- Timeline and gap editor -*- lexical-binding: t; -*-

;;; Code:

(require 'lr-track-write)
(require 'tabulated-list)
(declare-function +popup-buffer "ext:popup")
(declare-function evil-set-initial-state "ext:evil")

(defconst lr-track-day-start-hour 5)
(defvar lr-track--day-index (make-hash-table :test #'equal))
(defvar-local lr-track--view-day nil)
(defvar-local lr-track--paint-slots nil)
(defvar-local lr-track--paint-cursor 0)
(defvar-local lr-track--paint-from nil)
(defvar-local lr-track--paint-to nil)
(defvar-local lr-track--paint-step 30)
(defvar-local lr-track--paint-choices nil)
(defvar-local lr-track--paint-origin nil)
(defvar-local lr-track--paint-day nil)
(defvar-local lr-track--paint-save nil)

(defconst lr-track--pc
  '((?d . #x64a) (?j . #x62a) (?k . #x646) (?y . #x63a) (?i . #x647)
    (?b . #xfefb) (?b . #x644) (?x . #x621) (?q . #x636) (?t . #x641) (?f . #x628)
    (?w . #x635) (?p . #x62d) (?u . #x639) (?v . #x631) (?e . #x62b) (?z . #x626)
    (?s . #x633) (?l . #x645) (?r . #x642) (?a . #x634) (?o . #x62e)
    (?\[ . #x62c) (?\] . #x62f) (?. . #x632)))

(defun lr-track--latin (key)
  (or (car (rassq key lr-track--pc))
      (and (characterp key) (aref (lr-track--ascii-digits (string key)) 0))
      key))

(defun lr-track--bind (map key command)
  (define-key map (kbd key) command)
  (when-let* ((char (and (= (length key) 1) (alist-get (aref key 0) lr-track--pc))))
    (define-key map (vector char) command)))

(defun lr-track--recent (&optional skip)
  "Use Org history in order, ignoring dead and duplicate markers and SKIP."
  (let (seen out)
    (dolist (m org-clock-history)
      (when (and (markerp m) (marker-buffer m)
                 (not (equal m skip)) (not (member m seen)))
        (when-let* ((target (ignore-errors (lr-track--target m))))
          (push m seen)
          (push target out))))
    (nreverse out)))

(defun lr-track--short-name (target &optional width)
  (let* ((m (plist-get target :marker))
         (name (plist-get target :name))
         (size (or width 22))
         (text (if (and m (marker-buffer m))
                   (org-with-point-at m (or (car (last (org-get-outline-path))) ""))
                 "")))
    (lr-track--ask-name (truncate-string-to-width
                         (if (string-empty-p text) name (concat name " / " text))
                         size nil nil "..."))))

(defun lr-track--range (from to)
  (let* ((today (lr-track--day-time (float-time) 0 0))
         (dated (or (/= (lr-track--day-time from 0 0) today)
                    (/= (lr-track--day-time to 0 0) today)))
         (show (if dated #'lr-track--date-time #'lr-track--ts-hm)))
    (format "%s to %s  (%s)" (funcall show from) (funcall show to)
            (lr-track--ask-dur (- to from)))))

(defun lr-track--day-start (now)
  "Float time of the latest 05:00 (`lr-track-day-start-hour') at or before NOW."
  (let* ((d (decode-time (seconds-to-time now)))
         (at (lambda (day)
               (float-time (encode-time
                            (list 0 0 lr-track-day-start-hour day
                                  (decoded-time-month d) (decoded-time-year d)
                                  nil -1 nil)))))
         (today (funcall at (decoded-time-day d))))
    (if (<= today now) today (funcall at (1- (decoded-time-day d))))))

(defun lr-track--day-parse (file)
  "Read FILE's clock lines from the current buffer, without changing it."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let (records)
        (while (re-search-forward
                "^[ \t]*CLOCK: \\(\\[[^]\n]+\\]\\)\\(?:--\\(\\[[^]\n]+\\]\\)\\)?[^\n]*" nil t)
          (let* ((pos (match-beginning 0))
                 (from (ignore-errors (save-match-data (float-time (org-time-string-to-time (match-string 1))))))
                 (to (and (match-string 2)
                          (ignore-errors (save-match-data (float-time (org-time-string-to-time (match-string 2)))))))
                 (text (match-string-no-properties 0))
                 (task (save-excursion
                         (goto-char pos)
                         (if (re-search-backward "^\\*+ +\\(.*\\)$" nil t)
                             (replace-regexp-in-string "\\`\\(?:TODO\\|DONE\\|KILL\\) +" ""
                                                       (match-string-no-properties 1))
                           "Clock"))))
            (when from
              (push (list :file file :pos pos :from from :to to :task task :text text)
                    records))))
        (nreverse records)))))


(defun lr-track--day-file-records (file buf)
  "Read clocks once for each revision of FILE.  Prefer unsaved edits in BUF."
  (let* ((stamp (if buf (cons buf (buffer-chars-modified-tick buf))
                  (lr-track--task-file-revision file)))
         (cache (gethash file lr-track--day-index)))
    (if (equal stamp (car cache)) (cdr cache)
      (let ((records
             (if buf (with-current-buffer buf (lr-track--day-parse file))
               (with-temp-buffer
                 (insert-file-contents file)
                 (lr-track--day-parse file)))))
        (puthash file (cons stamp records) lr-track--day-index)
        records))))

(defun lr-track--sources ()
  "Return canonical paths paired with their live Org buffers, if any."
  (let ((files (make-hash-table :test #'equal)) out)
    (dolist (file (lr-track--task-files))
      (unless (file-remote-p file) (puthash file nil files)))
    (dolist (b (buffer-list))
      (with-current-buffer (or (buffer-base-buffer b) b)
        (when (and buffer-file-truename (derived-mode-p 'org-mode)
                   (not (file-remote-p buffer-file-truename)))
          (puthash (lr-track--source-path buffer-file-truename) (current-buffer) files))))
    (maphash (lambda (file buf) (push (cons file buf) out)) files)
    out))

(defun lr-track-day-records (from to)
  "All clocks intersecting FROM to TO, including the live clock up to now."
  (let* ((live (and (lr-track--clocking-p) (markerp org-clock-marker)
                    (marker-buffer org-clock-marker)))
         (live-file (and live (buffer-file-name live)
                         (lr-track--source-path (file-truename (buffer-file-name live)))))
         (live-pos (and live (with-current-buffer live
                              (save-excursion (save-restriction
                                                (widen) (goto-char org-clock-marker)
                                                (line-beginning-position))))))
         records)
    (pcase-dolist (`(,file . ,buf) (lr-track--sources))
      (dolist (source (lr-track--day-file-records file buf))
        (let* ((r source)
               (running (and (equal file live-file) (eql (plist-get r :pos) live-pos)))
               (end (if running (lr-track--ask-minute (float-time)) (plist-get r :to))))
          (when (and end (< (plist-get r :from) to) (> end from))
            (setq r (plist-put (copy-sequence r) :to end))
            (when running (setq r (plist-put r :running t)))
            (push r records)))))
    (sort records (lambda (a b) (< (plist-get a :from) (plist-get b :from))))))

(defun lr-track-day-partition (records from to)
  "Partition FROM to TO into logged, overlap and gap rows from RECORDS."
  (let ((edges (list from to)) rows)
    (dolist (r records)
      (when (and (< (plist-get r :from) to) (> (plist-get r :to) from))
        (push (max from (plist-get r :from)) edges)
        (push (min to (plist-get r :to)) edges)))
    (setq edges (sort (delete-dups edges) #'<))
    (while (cdr edges)
      (let* ((a (pop edges)) (b (car edges))
             (rs (seq-filter (lambda (r) (and (< (plist-get r :from) b)
                                              (> (plist-get r :to) a))) records)))
        (when (< a b)
          (push (list :from a :to b :records rs
                      :kind (cond ((null rs) 'gap) ((cdr rs) 'overlap) (t 'logged))) rows))))
    (nreverse rows)))

(defun lr-track--day-next (day delta)
  "DAY's 05:00 shifted by DELTA calendar days, preserving daylight changes."
  (let ((d (decode-time (seconds-to-time day))))
    (float-time (encode-time 0 0 lr-track-day-start-hour
                             (+ (decoded-time-day d) delta)
                             (decoded-time-month d) (decoded-time-year d)))))

(defun lr-track-paint-slots (from to minutes)
  "Split FROM to TO into MINUTES-long slots with unset labels."
  (unless (and (< from to) (memq minutes '(1 5 15 30 60)))
    (user-error "Choose a positive interval and 1, 5, 15, 30 or 60 minute slots"))
  (when (> (/ (- to from) (* minutes 60)) 1500)
    (user-error "Use larger slots or split one day at a time with SPC d v"))
  (let (slots)
    (while (< from to)
      (let ((end (min to (+ from (* minutes 60)))))
        (push (list from end nil) slots)
        (setq from end)))
    (nreverse slots)))

(defun lr-track-paint-segments (slots)
  "Merge labelled SLOTS, refusing any unset slot."
  (let (segments)
    (dolist (s slots)
      (unless (nth 2 s) (user-error "Label every slot before RET"))
      (if (and segments (equal (nth 2 (car segments)) (nth 2 s))
               (= (nth 1 (car segments)) (car s)))
          (setf (nth 1 (car segments)) (nth 1 s))
        (push (copy-sequence s) segments)))
    (nreverse segments)))


(defun lr-track--validate-gap (from to)
  "Refuse stale previews and overlaps, including edits in other Org files."
  (unless (and (< from to) (<= to (lr-track--ask-minute (float-time))))
    (user-error "Time range changed. Refresh the day"))
  (when (lr-track-day-records from to)
    (user-error "Another clock covers this time. Refresh the day before saving")))

(defun lr-track--segment-ops (segments)
  "Build the closed clock operations for SEGMENTS."
  (cl-loop for (a b label) in segments
           collect (list :log label a b "gap"
                         (format "assigned %s to %s" (lr-track--ts-hm a)
                                 (lr-track--ts-hm b)))))

(defun lr-track--log-segments (segments)
  "Record contiguous SEGMENTS with one undo, leaving the current clock alone."
  (let* ((from (caar segments)) (to (cadar (last segments)))
         (ops (lr-track--segment-ops segments)))
    (lr-track--validate-gap from to)
    (lr-track--execute-plan ops (format "Logged %s  %s"
                                        (lr-track--range from to)
                                        (if (= 1 (length ops))
                                            (plist-get (nth 2 (car segments)) :name)
                                          (format "%d blocks" (length ops)))))))

(defun lr-track--fill (row)
  "Choose a task for exactly the displayed interval ROW."
  (let* ((from (plist-get row :from)) (to (plist-get row :to))
         (target (lr-track--choose (format "Log %s   Task or new activity  "
                                           (lr-track--range from to)))))
    (when target (lr-track--log-segments (list (list from to target))))))

(defun lr-track--view-popup (buffer)
  "Select BUFFER in a normal Doom popup, with an Emacs fallback."
  (if-let* ((win (and (fboundp '+popup-buffer)
                      (+popup-buffer buffer '((side . bottom) (size . 0.45)
                                              (select . t) (quit . t) (ttl . nil)
                                              (modeline . t))))))
      (select-window win)
    (pop-to-buffer buffer '((display-buffer-reuse-window display-buffer-at-bottom)
                           (window-height . 0.45)))))

(defun lr-track--table-goto (id)
  "Move to the native table row with ID."
  (goto-char (point-min))
  (while (and (not (equal (tabulated-list-get-id) id)) (not (eobp)))
    (forward-line 1)))

(defun lr-track--paint-current-row ()
  "Make the row at point the current painting slot."
  (let ((id (tabulated-list-get-id)))
    (unless (integerp id) (user-error "Move to a time row first"))
    (setq lr-track--paint-cursor id)))


(defun lr-track--palette ()
  "Keep shortcuts stable.  Disambiguate names that would look identical."
  (let ((names (mapcar (lambda (target) (lr-track--short-name target 16))
                       lr-track--paint-choices)))
    (mapconcat
     #'identity
     (cl-loop for target in lr-track--paint-choices for name in names for n from 1
              for marker = (plist-get target :marker)
              collect (concat (propertize (number-to-string n) 'face 'help-key-binding)
                              " " name
                              (when (> (cl-count name names :test #'equal) 1)
                                (if (and marker (marker-buffer marker))
                                    (org-with-point-at marker
                                      (format " %s:%d" (file-name-base buffer-file-name)
                                              (line-number-at-pos)))
                                  " (new)"))))
     "   ")))

(defun lr-track--row-time (time)
  (format-time-string "%d %b %H:%M" (seconds-to-time time)))

(defun lr-track--paint-render ()
  "Keep the active row and the number of unassigned minutes visible."
  (let ((left 0))
    (setq tabulated-list-entries
          (cl-loop for (from to target) in lr-track--paint-slots for i from 0
                   unless target do (cl-incf left (- to from))
                   collect (list i (vector (lr-track--row-time from)
                                           (lr-track--ts-hm to)
                                           (lr-track--ask-dur (- to from))
                                           (if target (plist-get target :name)
                                             (propertize "Unassigned" 'face 'warning))))))
    (setq header-line-format
          (list (propertize (if (zerop left)
                                (if lr-track--paint-save " RET save   Keep current clock "
                                  " Ready   RET save all ")
                              (format " %s left   " (lr-track--ask-dur left)))
                            'face (if (zerop left) 'success 'warning))
                (if (< (window-width) 100)
                    "t task  . repeat  f rest  DEL back  +/- size  q quit"
                  "t choose task   . repeat   f fill rest   DEL back   +/- size   q cancel"))
          mode-line-format (list "  " (if lr-track--paint-choices (lr-track--palette)
                                         "Choose a task with t to give it a number")))
    (tabulated-list-print)
    (lr-track--table-goto lr-track--paint-cursor)
    (force-mode-line-update)))

(defun lr-track-paint-digit ()
  "Apply a numbered shortcut from the visible palette."
  (interactive)
  (let* ((n (- (lr-track--latin last-command-event) ?1))
         (target (and (>= n 0) (nth n lr-track--paint-choices))))
    (unless target (user-error "Press t to choose a task"))
    (lr-track-paint-label target)))

(defun lr-track-paint-label (target)
  (lr-track--paint-current-row)
  (setf (nth 2 (nth lr-track--paint-cursor lr-track--paint-slots)) target)
  (unless (member target lr-track--paint-choices)
    (when (< (length lr-track--paint-choices) 9)
      (setq lr-track--paint-choices (append lr-track--paint-choices (list target)))))
  (setq lr-track--paint-cursor (min (1- (length lr-track--paint-slots))
                                   (1+ lr-track--paint-cursor)))
  (lr-track--paint-render))

(defun lr-track-paint-select ()
  (interactive)
  (lr-track--paint-current-row)
  (when-let* ((target (lr-track--choose "Label row   Task or new activity  ")))
    (lr-track-paint-label target)))

(defun lr-track-paint-fill ()
  "Extend the preceding label over remaining blank rows only."
  (interactive)
  (lr-track--paint-current-row)
  (let ((label (nth 2 (nth (max 0 (1- lr-track--paint-cursor)) lr-track--paint-slots))))
    (unless label (user-error "Choose a task with t first"))
    (dolist (slot (nthcdr lr-track--paint-cursor lr-track--paint-slots))
      (unless (nth 2 slot) (setf (nth 2 slot) label)))
    (lr-track--paint-render)))

(defun lr-track-paint-repeat ()
  "Repeat the previous slot's label and advance."
  (interactive)
  (lr-track--paint-current-row)
  (let ((n (and (> lr-track--paint-cursor 0)
                (nth 2 (nth (1- lr-track--paint-cursor) lr-track--paint-slots)))))
    (unless n (user-error "No labelled slot above"))
    (lr-track-paint-label n)))

(defun lr-track-paint-back ()
  "Move back one slot and erase its label."
  (interactive)
  (lr-track--paint-current-row)
  (unless (nth 2 (nth lr-track--paint-cursor lr-track--paint-slots))
    (setq lr-track--paint-cursor (max 0 (1- lr-track--paint-cursor))))
  (setf (nth 2 (nth lr-track--paint-cursor lr-track--paint-slots)) nil)
  (lr-track--paint-render))

(defun lr-track-paint-finer () (interactive) (lr-track-paint-resize -1))
(defun lr-track-paint-coarser () (interactive) (lr-track-paint-resize 1))
(defun lr-track-paint-resize (direction)
  "Resize slots by DIRECTION, retaining only unambiguous labels."
  (lr-track--paint-current-row)
  (let* ((steps '(1 5 15 30 60)) (index (cl-position lr-track--paint-step steps))
         (size (nth (max 0 (min (1- (length steps)) (+ index direction))) steps))
         (old lr-track--paint-slots)
         (at (car (nth (min lr-track--paint-cursor (1- (length old))) old)))
         (slots (lr-track-paint-slots lr-track--paint-from lr-track--paint-to size)))
    (let ((remaining old) (cursor 0))
      (cl-loop for s in slots for i from 0 do
               (while (and remaining (<= (cadar remaining) (car s)))
                 (pop remaining))
               (let ((label (nth 2 (car remaining))))
                 (cl-loop for row in remaining while (< (car row) (cadr s))
                          unless (equal label (nth 2 row))
                          do (user-error "That size would merge different assignments"))
                 (setf (nth 2 s) label))
               (when (<= (car s) at (1- (cadr s))) (setq cursor i)))
      (setq lr-track--paint-slots slots lr-track--paint-step size
            lr-track--paint-cursor cursor))
    (lr-track--paint-render)))


(defun lr-track-paint-cancel ()
  "Discard this draft without changing any clocks."
  (interactive)
  (let ((origin lr-track--paint-origin) (day lr-track--paint-day)
        (from lr-track--paint-from))
    (quit-window t)
    (when-let* ((win (and (buffer-live-p origin) (get-buffer-window origin))))
      (select-window win))
    ;; Doom may have reused the day window or discarded its buffer.
    (when day (lr-track-day day from))))

(defun lr-track-paint-commit ()
  (interactive)
  (when (funcall (or lr-track--paint-save #'lr-track--log-segments)
                 (lr-track-paint-segments lr-track--paint-slots))
    (lr-track-paint-cancel)))

(defvar lr-track-paint-mode-map
  (let ((map (make-sparse-keymap)))
    (dotimes (n 9)
      (dolist (zero '(?0 #x660 #x6f0))
        (define-key map (vector (+ zero 1 n)) #'lr-track-paint-digit)))
    (dolist (pair '(("t" . lr-track-paint-select) ("TAB" . lr-track-paint-select)
                    ("." . lr-track-paint-repeat) ("f" . lr-track-paint-fill)
                    ("DEL" . lr-track-paint-back) ("<backspace>" . lr-track-paint-back)
                    ("RET" . lr-track-paint-commit) ("q" . lr-track-paint-cancel)
                    ("C-g" . lr-track-paint-cancel) ("<escape>" . lr-track-paint-cancel)
                    ("-" . lr-track-paint-finer) ("+" . lr-track-paint-coarser)
                    ("=" . lr-track-paint-coarser)
                    ("j" . next-line) ("k" . previous-line)))
      (lr-track--bind map (car pair) (cdr pair)))
    map))

(define-derived-mode lr-track-paint-mode tabulated-list-mode "Split gap"
  "Label time in a draft.  Only RET commits the result."
  (setq-local tabulated-list-format [("From" 14 nil) ("To" 7 nil)
                                     ("Time" 8 nil) ("Task" 50 nil)])
  (hl-line-mode 1))

(defun lr-track-paint (from to &optional save)
  "Draft a split of FROM to TO.  Call SAVE with segments only on RET."
  (let* ((origin (current-buffer))
         (day (and (derived-mode-p 'lr-track-day-mode) lr-track--view-day))
         (duration (- to from))
         (step (cond ((<= duration 600) 1) ((<= duration 1800) 5)
                     ((<= duration 3600) 15) ((> duration 43200) 60) (t 30)))
         (slots (lr-track-paint-slots from to step)))
    (lr-track--view-popup (generate-new-buffer (if save "*Split away time*" "*Split gap*")))
    (lr-track-paint-mode)
    (setq lr-track--paint-from from lr-track--paint-to to lr-track--paint-save save
          lr-track--paint-origin origin lr-track--paint-day day lr-track--paint-slots slots
          lr-track--paint-choices (seq-take (lr-track--recent) 4)
          lr-track--paint-step step)
    (lr-track--paint-render)))

(defun lr-track--day-row ()
  (or (tabulated-list-get-id) (user-error "Choose a row")))

(defun lr-track--day-gap ()
  (let ((row (lr-track--day-row)))
    (unless (eq 'gap (plist-get row :kind)) (user-error "Choose an unlogged row"))
    row))

(defun lr-track-day-paint ()
  (interactive)
  (let ((row (lr-track--day-gap)))
    (lr-track-paint (plist-get row :from) (plist-get row :to))))

(defun lr-track-day-fill ()
  (interactive)
  (let ((gap (lr-track--day-gap)))
    (when (lr-track--fill gap) (lr-track-day lr-track--view-day (plist-get gap :from)))))

(defun lr-track-day-open ()
  "Fill a gap or visit the exact Org clock."
  (interactive)
  (let* ((row (lr-track--day-row)) (records (plist-get row :records)))
    (if (null records) (lr-track-day-fill)
      (let* ((choices (cl-loop for r in records for n from 1
                               collect (cons (format "%d  %s  %s" n (plist-get r :task)
                                                      (file-name-nondirectory (plist-get r :file))) r)))
             (r (if (cdr records) (cdr (assoc (completing-read "Open clock  " choices nil t) choices))
                  (car records))))
        (find-file-other-window (plist-get r :file))
        (widen)
        (goto-char (plist-get r :pos))
        (unless (looking-at (regexp-quote (car (split-string (plist-get r :text) "\n"))))
          (user-error "Clock moved. Refresh the day"))
        (org-fold-show-context 'agenda)))))

(defun lr-track-day-undo () (interactive) (lr-track-undo) (lr-track-day-refresh))
(defun lr-track-day-previous () (interactive) (lr-track-day (lr-track--day-next lr-track--view-day -1)))
(defun lr-track-day-next () (interactive) (lr-track-day (lr-track--day-next lr-track--view-day 1)))
(defun lr-track-day-refresh () (interactive) (lr-track-day lr-track--view-day))

(defvar lr-track-day-mode-map
  (let ((map (make-sparse-keymap)))
    (dolist (binding '(("RET" . lr-track-day-open) ("f" . lr-track-day-fill)
                       ("p" . lr-track-day-paint) ("[" . lr-track-day-previous)
                       ("]" . lr-track-day-next) ("g" . lr-track-day-refresh)
                       ("u" . lr-track-day-undo) ("q" . quit-window)
                       ("C-g" . quit-window) ("j" . next-line) ("k" . previous-line)))
      (lr-track--bind map (car binding) (cdr binding)))
    map))

(define-derived-mode lr-track-day-mode tabulated-list-mode "Time"
  "Review each day from 05:00 to 05:00."
  (setq-local tabulated-list-format [("From" 7 nil) ("To" 7 nil)
                                     ("Duration" 9 nil) ("Activity" 50 nil)])
  (hl-line-mode 1))

(defun lr-track--day-rows (day end since)
  "Keep historical gaps accessible without counting them as pending.
Split a gap or overlap crossing SINCE so a quick fill touches only its row."
  (when (< day end)
    (let ((records (lr-track-day-records day end)))
      (cl-loop for row in (lr-track-day-partition records day end)
               if (and (not (eq (plist-get row :kind) 'logged))
                       (< (plist-get row :from) since (plist-get row :to)))
               append (list (plist-put (copy-sequence row) :to since)
                            (plist-put (copy-sequence row) :from since))
               else collect row))))

(defun lr-track-day (&optional day from)
  "Show DAY.  Select the interval at FROM or the first gap."
  (interactive)
  (let* ((now (lr-track--ask-minute (float-time)))
         (day (or day (lr-track--day-start now)))
         (end (min now (lr-track--day-next day 1)))
         (since (or (plist-get lr-track--state :review-since) 0))
         (rows (lr-track--day-rows day end since))
         (gap 0) (overlap 0) first-gap)
    (when (> day now) (user-error "Already at today"))
    (dolist (r rows)
      (when (> (plist-get r :to) since)
        (pcase (plist-get r :kind)
          ('gap (unless first-gap (setq first-gap r))
                (cl-incf gap (- (plist-get r :to) (plist-get r :from))))
          ('overlap (cl-incf overlap (- (plist-get r :to) (plist-get r :from)))))))
    (unless (derived-mode-p 'lr-track-day-mode)
      (lr-track--view-popup (get-buffer-create "*Time day*"))
      (lr-track-day-mode))
    (setq lr-track--view-day day
          header-line-format
          (list (format " %s   " (format-time-string "%a %d %b" (seconds-to-time day)))
                (cond ((<= end since) (propertize "History" 'face 'shadow))
                      ((zerop gap) (propertize "No pending gaps" 'face 'success))
                      (t (propertize (format "%s unlogged" (lr-track--ask-dur gap))
                                     'face 'warning)))
                (if (> overlap 0) (propertize (format "   %s overlap" (lr-track--ask-dur overlap))
                                              'face 'error) "")
                (if (< (window-width) 100)
                    "   [ ] day  RET open/fill  p split  u undo  q quit"
                  "    [ ] day   RET fill/open   p split   g refresh   u undo   q close"))
          tabulated-list-entries
          (cl-loop for r in rows
                   for from = (plist-get r :from) for to = (plist-get r :to)
                   for records = (plist-get r :records)
                   for label = (mapconcat (lambda (rec) (plist-get rec :task)) records " + ")
                   collect (list r (vector (lr-track--ts-hm from) (lr-track--ts-hm to)
                                           (lr-track--ask-dur (- to from))
                                           (cond ((not records)
                                                  (propertize "Unlogged" 'face
                                                              (if (<= to since) 'shadow 'warning)))
                                                 ((cdr records)
                                                  (propertize label 'face
                                                              (if (<= to since) 'shadow 'error)))
                                                 ((plist-get (car records) :running)
                                                  (propertize (concat label "   running") 'face 'success))
                                                 (t label))))))
    (tabulated-list-print)
    (lr-track--table-goto
     (or (and from (seq-find (lambda (r) (<= (plist-get r :from) from
                                              (1- (plist-get r :to)))) rows))
         first-gap (and (> since day) (car (last rows))) (car rows)))))

(with-eval-after-load 'evil
  (evil-set-initial-state 'lr-track-paint-mode 'emacs)
  (evil-set-initial-state 'lr-track-day-mode 'emacs))

(provide 'lr-track-day)
;;; lr-track-day.el ends here
