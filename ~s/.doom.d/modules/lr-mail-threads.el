;;; lr-mail-threads.el --- Compact folded mu4e conversations -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'mu4e-thread)
(require 'mu4e-headers)
(require 'json)
(require 'seq)
(require 'subr-x)

(defface salih/thread-name
  '((t :family "Helvetica Neue" :weight bold :height 1.0 :inherit default))
  "Participants in a folded conversation." :group 'mu4e-faces)
(defface salih/thread-subject
  '((((background dark)) :foreground "#ebebf0" :family "Helvetica Neue" :height 0.9)
    (t :foreground "#222226" :family "Helvetica Neue" :height 0.9))
  "Subject of a folded conversation." :group 'mu4e-faces)
(defface salih/thread-count
  '((((background dark)) :foreground "#47a6ff" :weight semi-bold :inherit salih/thread-subject)
    (t :foreground "#0065bf" :weight semi-bold :inherit salih/thread-subject))
  "Conversation count and unread indicator." :group 'mu4e-faces)
(defface salih/thread-detail
  '((((background dark)) :foreground "#a8a8af" :inherit salih/thread-subject)
    (t :foreground "#60646c" :inherit salih/thread-subject))
  "Date and message preview." :group 'mu4e-faces)
(defface salih/thread-divider
  '((((background dark)) :height 0.6 :strike-through "#37373a")
    (t :height 0.6 :strike-through "#dedee2"))
  "Separator between folded conversations." :group 'mu4e-faces)

(defconst salih/thread-preview-script
  (expand-file-name "lr-mail-preview.py" (file-name-directory load-file-name)))
(defvar-local salih/thread-preview-timer nil)
(defvar-local salih/thread-refresh-id nil)

(defun salih/thread-text (text)
  (string-trim (replace-regexp-in-string
                (rx (+ (any space cntrl "\u2028\u2029"))) " " (or text ""))))

(defun salih/thread-people (contacts)
  "Use full names for one sender and first names for conversations."
  (let ((names (mapcar (lambda (c)
                         (let ((name (salih/thread-text (mu4e-contact-name c))))
                           (if (string-empty-p name) (mu4e-contact-email c) name)))
                       contacts)))
    (cond ((null names) "(Unknown sender)")
          ((null (cdr names)) (car names))
          (t (concat (string-join
                      (mapcar (lambda (name) (car (split-string name "[ @]")))
                              (seq-take names 3)) " & ")
                     (if (> (length names) 3) (format " +%d" (- (length names) 3)) ""))))))

(defun salih/thread-time (date)
  (let ((days (- (time-to-days (current-time)) (time-to-days date))))
    (cond ((zerop days) (format-time-string "%-I:%M %p" date))
          ((= days 1) "Yesterday")
          (t (format-time-string "%d/%m/%Y" date)))))

(defun salih/thread-fit (text width)
  "Fit styled TEXT into WIDTH pixels without wrapping."
  (if (<= (string-pixel-width text) width) text
    (let ((lo 0) (hi (length text))
          (dots (propertize "…" 'face (get-text-property 0 'face text))))
      (while (> (- hi lo) 1)
        (let ((mid (/ (+ hi lo) 2)))
          (if (<= (string-pixel-width (concat (substring text 0 mid) dots)) width)
              (setq lo mid) (setq hi mid))))
      (concat (substring text 0 lo) dots))))

(defun salih/thread-row (width left right)
  "Keep RIGHT aligned even for proportional fonts and non-Latin text."
  (let* ((room (- width (string-pixel-width right)))
         (label (salih/thread-fit left (- room 12)))
         (padding (max 1 (/ (- room (string-pixel-width label)) (frame-char-width)))))
    (concat label (make-string padding ?\s) right)))

(defun salih/thread-expand-click (event)
  "Expand the conversation clicked in its summary."
  (interactive "e")
  (let* ((pos (event-start event))
         (string (car (posn-string pos)))
         (root (and string (get-text-property 0 'salih-root string))))
    (when (and root (overlay-buffer root))
      (select-window (posn-window pos))
      (goto-char (overlay-start root))
      (mu4e-thread-unfold))))

(defvar salih/thread-mouse-map
  (let ((map (make-sparse-keymap)))
    (define-key map [down-mouse-1] #'ignore)
    (define-key map [mouse-1] #'salih/thread-expand-click)
    map))

(defun salih/thread-render (fold &optional window)
  "Render the root and folded replies without changing any message text."
  (let* ((root (overlay-get fold 'salih-root))
         (win (or window (get-buffer-window (current-buffer) t)))
         (width (max 100 (- (window-body-width win t)
                            (* (frame-char-width) (+ mu4e--mark-fringe-len 3)))))
         (indent (make-string mu4e--mark-fringe-len ?\s))
         (preview (overlay-get fold 'salih-preview))
         (divider (propertize " " 'face 'salih/thread-divider)))
    (when (and root (overlay-buffer root))
      (overlay-put root 'display
                   (salih/thread-row width (overlay-get fold 'salih-names)
                                     (overlay-get fold 'salih-date)))
      (let ((line (salih/thread-row width (overlay-get fold 'salih-subject)
                                    (overlay-get fold 'salih-count)))
            (rule-width (/ (+ width (string-pixel-width indent))
                           (max 1 (string-pixel-width divider)))))
        (overlay-put
         fold 'display
         (propertize
          (concat indent line "\n"
                  (unless (string-empty-p (or preview ""))
                    (concat indent (salih/thread-fit
                                    (propertize preview 'face 'salih/thread-detail) width) "\n"))
                  (propertize (concat (make-string rule-width ?\s) "\n")
                              'face 'salih/thread-divider))
          'salih-root root 'keymap salih/thread-mouse-map 'pointer 'hand
          'help-echo "Click or press Tab to expand"))))))

(defun salih/thread-preview-batch ()
  "Read just the latest local message per fold in one background process."
  (setq salih/thread-preview-timer nil)
  (let ((buffer (current-buffer))
        (folds (seq-filter (lambda (o) (and (overlay-get o 'salih-path)
                                            (not (overlay-get o 'salih-preview))))
                           (overlays-in (point-min) (point-max)))))
    (when (and folds (executable-find "python3") (file-readable-p salih/thread-preview-script))
      (dolist (fold folds) (overlay-put fold 'salih-preview ""))
      (let* ((output (generate-new-buffer " *mu4e snippets*"))
             (proc (make-process
                    :name "mu4e snippets" :buffer output :noquery t :connection-type 'pipe
                    :coding 'utf-8-unix :command (list "python3" "-I" salih/thread-preview-script)
                    :sentinel
                    (lambda (process _event)
                      (unwind-protect
                          (when (and (buffer-live-p buffer)
                                     (eq (process-status process) 'exit)
                                     (zerop (process-exit-status process)))
                            (with-current-buffer buffer
                              (cl-mapc
                               (lambda (fold text)
                                 (when (eq buffer (overlay-buffer fold))
                                   (overlay-put fold 'salih-preview (salih/thread-text text))
                                   (salih/thread-render fold)))
                               folds (with-current-buffer output
                                       (goto-char (point-min))
                                       (json-parse-buffer :array-type 'list)))))
                        (kill-buffer output))))))
        (process-send-string proc (json-serialize
                                   (vconcat (mapcar (lambda (o) (overlay-get o 'salih-path)) folds))))
        (process-send-eof proc)))))

(defun salih/thread-decorate (fold)
  "Summarize messages covered by FOLD, including the visible root."
  (save-excursion
    (goto-char (overlay-start fold))
    (forward-line -1)
    (let* ((start (point))
           (subject (salih/thread-text (plist-get (get-text-property start 'msg) :subject)))
           (count 0) (unread 0) contacts latest attached)
      (while (< (point) (overlay-end fold))
        (let* ((msg (get-text-property (point) 'msg))
               (flags (plist-get msg :flags))
               (from (car (plist-get msg :from))))
          (when msg
            (cl-incf count)
            (when (memq 'unread flags) (cl-incf unread))
            (when (memq 'attach flags) (setq attached t))
            (when from (push from contacts))
            (when (or (null latest) (time-less-p (plist-get latest :date) (plist-get msg :date)))
              (setq latest msg))))
        (forward-line 1))
      (goto-char start)
      ;; Leave the docid and mark columns untouched for mu4e navigation.
      (when (search-forward mu4e~headers-docid-post (line-end-position) t)
        (let* ((root (make-overlay (+ (point) mu4e--mark-fringe-len) (line-end-position) nil t))
               (people (cl-delete-duplicates contacts :test #'equal :key #'mu4e-contact-email))
               (path (plist-get latest :path)))
          (overlay-put root 'evaporate t)
          (overlay-put fold 'keymap salih/thread-mouse-map)
          (overlay-put root 'salih-thread-heading t)
          (overlay-put fold 'salih-root root)
          (overlay-put fold 'salih-names
                       (concat (when (> unread 0) (propertize "● " 'face 'salih/thread-count))
                               (propertize (salih/thread-people (nreverse people)) 'face 'salih/thread-name)))
          (overlay-put fold 'salih-date
                       (propertize (salih/thread-time (plist-get latest :date)) 'face 'salih/thread-detail))
          (overlay-put fold 'salih-subject
                       (propertize (if (string-empty-p subject) "(No subject)" subject)
                                   'face 'salih/thread-subject))
          (overlay-put fold 'salih-count
                       (concat (when attached (propertize "📎 " 'face 'salih/thread-detail))
                               (propertize
                                (format "%s%d  ❯"
                                        (if (> unread 0) (format "%d unread  ·  " unread) "")
                                        count)
                                'face 'salih/thread-count)))
          (salih/thread-render fold)
          (when (and path (file-name-absolute-p path) (not (file-remote-p path))
                     (not (memq 'encrypted (plist-get latest :flags))))
            (overlay-put fold 'salih-path path)
            (unless salih/thread-preview-timer
              (setq salih/thread-preview-timer
                    (run-at-time 0.05 nil
                                 (lambda (buffer)
                                   (when (buffer-live-p buffer)
                                     (with-current-buffer buffer (salih/thread-preview-batch))))
                                 (current-buffer))))))))))

(defun salih/thread-after-fold (&rest _)
  (when-let* ((fold (mu4e-thread-is-folded)))
    (unless (overlay-get fold 'salih-root)
      (salih/thread-decorate fold))))

(defun salih/thread-before-unfold (&rest _)
  (when-let* ((fold (mu4e-thread-is-folded))
              (root (overlay-get fold 'salih-root)))
    (delete-overlay root)))

(defun salih/thread-before-unfold-all ()
  (remove-overlays (point-min) (point-max) 'salih-thread-heading t))

;; mu4e replaces a whole header line when its flags change. Unfold before
;; deletion so the replacement cannot be swallowed by the replies' overlay.
(defun salih/thread-before-remove (docid &rest _)
  (when-let* ((buf (mu4e-get-headers-buffer)))
    (with-current-buffer buf
      (setq salih/thread-refresh-id nil)
      (when mu4e-thread-mode
        (save-excursion
          (when (and (mu4e~headers-goto-docid docid) (mu4e-thread-is-folded))
            (mu4e-thread-goto-root)
            (setq salih/thread-refresh-id (mu4e~headers-docid-at-point))
            (mu4e-thread-unfold t)))))))

(defun salih/thread-after-change ()
  (when salih/thread-refresh-id
    (save-excursion
      (when (and (mu4e~headers-goto-docid salih/thread-refresh-id)
                 (not (mu4e-thread-is-folded)))
        (mu4e-thread-fold t)))
    (setq salih/thread-refresh-id nil)))

(defun salih/thread-resize (window)
  (with-current-buffer (window-buffer window)
    (dolist (o (overlays-in (point-min) (point-max)))
      (when (overlay-get o 'salih-root) (salih/thread-render o window)))))

(defun salih/thread-setup ()
  (add-hook 'window-size-change-functions #'salih/thread-resize nil t)
  (add-hook 'mu4e-message-changed-hook #'salih/thread-after-change nil t))

(advice-add 'mu4e-thread-fold :after #'salih/thread-after-fold)
(advice-add 'mu4e-thread-unfold :before #'salih/thread-before-unfold)
(advice-add 'mu4e-thread-unfold-all :before #'salih/thread-before-unfold-all)
(advice-add 'mu4e~headers-remove-header :before #'salih/thread-before-remove)
(add-hook 'mu4e-headers-mode-hook #'salih/thread-setup)

(provide 'lr-mail-threads)
;;; lr-mail-threads.el ends here
