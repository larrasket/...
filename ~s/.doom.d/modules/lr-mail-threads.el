;;; lr-mail-threads.el --- Compact folded mu4e reply counts -*- lexical-binding: t; -*-

(require 'mu4e-thread)
(require 'mu4e-headers)

(defface salih/thread-replies
  '((((background dark)) :foreground "#58b0ff")
    (t :foreground "#0065bf"))
  "Inline reply count on a folded conversation."
  :group 'mu4e-faces)

(defun salih/thread-fold-info (count unread)
  "Show COUNT hidden replies and UNREAD at the right edge of a header."
  (concat (when (> unread 0)
            (propertize (format "%d unread  ·  " unread) 'face 'mu4e-unread-face))
          (propertize (format "%d ❯" count) 'face 'salih/thread-replies)))

(defun salih/thread-position-count (fold window)
  "Fit the reply count to WINDOW without changing the underlying header."
  (save-excursion
    (goto-char (overlay-start fold))
    (forward-line -1)
    (let* ((beg (point))
           (end (line-end-position))
           (label (overlay-get fold 'salih-label))
           (count (overlay-get label 'salih-count))
           (cell (frame-char-width (window-frame window)))
           (right (- (window-body-width window t) (string-pixel-width count) cell))
           (text (buffer-substring beg end))
           (width (string-pixel-width text)))
      ;; Cover the last character (or the clipped subject tail) with a
      ;; display string. Unlike before-string it inherits the row highlight.
      (when (< beg end)
        (let ((start (1- end)) (tail (substring text -1)))
          (when (> width (- right cell))
            (let ((lo 0) (hi (length text)))
              (while (> (- hi lo) 1)
                (let ((mid (/ (+ hi lo) 2)))
                  (if (<= (string-pixel-width (substring text 0 mid)) (- right (* 2 cell)))
                      (setq lo mid)
                    (setq hi mid))))
              (setq start (+ beg lo) tail "…"
                    width (+ (string-pixel-width (substring text 0 lo)) (string-pixel-width tail)))))
          (move-overlay label start end)
          (overlay-put label 'display
                       (concat tail (make-string (max 1 (/ (- right width) cell)) ?\s)
                               count)))))))

(defun salih/thread-inline-count (&rest _)
  "Hide replies in one step and position the count on the parent row."
  (when-let* ((fold (mu4e-thread-is-folded))
              ((not (overlay-get fold 'salih-label))))
    (let* ((pos (1- (overlay-start fold)))
           (label (make-overlay pos pos nil t t)))
      (overlay-put label 'salih-thread-label t)
      (overlay-put label 'salih-count (overlay-get fold 'display))
      (overlay-put fold 'salih-label label)
      ;; An empty display string makes backward line movement land inside
      ;; the fold, causing mu4e to recurse once per hidden message.
      (overlay-put fold 'display nil)
      (overlay-put fold 'invisible t)
      (salih/thread-position-count fold (or (get-buffer-window (current-buffer) t)
                                            (selected-window))))))

(defun salih/thread-resize (window)
  "Reposition counts when the headers window changes width."
  (with-current-buffer (window-buffer window)
    (dolist (o (overlays-in (point-min) (point-max)))
      (when (overlay-get o 'salih-label)
        (salih/thread-position-count o window)))))

(defun salih/thread-clear-count (&rest _)
  (when-let* ((fold (mu4e-thread-is-folded))
              (label (overlay-get fold 'salih-label)))
    (delete-overlay label)))

(defun salih/thread-clear-counts ()
  (remove-overlays (point-min) (point-max) 'salih-thread-label t))

(defun salih/thread-visible-column (&rest _)
  "Start navigation outside the invisible docid at the start of a row.
With a zero goal column Emacs can skip the first row after a fold."
  (when (and (eq major-mode 'mu4e-headers-mode) mu4e-thread-mode
             (zerop (current-column)) (mu4e~headers-docid-at-point))
    (move-to-column mu4e--mark-fringe-len)))

(defvar-local salih/thread-refresh-id nil)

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

(defun salih/thread-setup ()
  (setq-local line-move-ignore-invisible t)
  (add-hook 'window-size-change-functions #'salih/thread-resize nil t)
  (add-hook 'mu4e-message-changed-hook #'salih/thread-after-change nil t))

(advice-add 'mu4e-thread-fold-info :override #'salih/thread-fold-info)
(advice-add 'mu4e-thread-fold :after #'salih/thread-inline-count)
(advice-add 'mu4e-thread-unfold :before #'salih/thread-clear-count)
(advice-add 'mu4e-thread-unfold-all :before #'salih/thread-clear-counts)
(advice-add 'mu4e~headers-move :before #'salih/thread-visible-column)
(advice-add 'mu4e~headers-remove-header :before #'salih/thread-before-remove)
(add-hook 'mu4e-headers-mode-hook #'salih/thread-setup)

(provide 'lr-mail-threads)
;;; lr-mail-threads.el ends here
