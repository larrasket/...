;;; lr-mail-threads.el --- Compact folded mu4e reply counts -*- lexical-binding: t; -*-

(require 'mu4e-thread)
(require 'mu4e-headers)

(defface salih/thread-replies
  '((((background dark)) :foreground "#58b0ff")
    (t :foreground "#0065bf"))
  "Inline reply count on a folded conversation."
  :group 'mu4e-faces)

(defun salih/thread-fold-info (count unread)
  "Label COUNT hidden replies, including UNREAD unread replies."
  (concat (propertize (format "▸ %d %s" count (if (= count 1) "reply" "replies"))
                      'face 'salih/thread-replies)
          (when (> unread 0)
            (propertize (format " · %d unread" unread) 'face 'mu4e-unread-face))
          "  "))

(defun salih/thread-inline-count (&rest _)
  "Show the fold label before the subject, even when the subject is long."
  (when-let* ((fold (mu4e-thread-is-folded))
              ((not (overlay-get fold 'salih-label))))
    (save-excursion
      (goto-char (overlay-start fold))
      (forward-line -1)
      ;; The final column is the unpadded subject. Keep mu4e's docid,
      ;; mark area, native columns and fold boundaries unchanged.
      (let* ((msg (get-text-property (point) 'msg))
             (subject (truncate-string-to-width (or (plist-get msg :subject) "") 600))
             (end (line-end-position))
             (start (- end (length subject)))
             (pos (if (and (>= start (point))
                           (equal subject (buffer-substring-no-properties start end)))
                      start end))
             (label (make-overlay pos pos nil t t)))
        (overlay-put label 'salih-thread-label t)
        (overlay-put label 'before-string (overlay-get fold 'display))
        (overlay-put fold 'salih-label label)
        (overlay-put fold 'display "")))))

(defun salih/thread-clear-count (&rest _)
  (when-let* ((fold (mu4e-thread-is-folded))
              (label (overlay-get fold 'salih-label)))
    (delete-overlay label)))

(defun salih/thread-clear-counts ()
  (remove-overlays (point-min) (point-max) 'salih-thread-label t))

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
  (add-hook 'mu4e-message-changed-hook #'salih/thread-after-change nil t))

(advice-add 'mu4e-thread-fold-info :override #'salih/thread-fold-info)
(advice-add 'mu4e-thread-fold :after #'salih/thread-inline-count)
(advice-add 'mu4e-thread-unfold :before #'salih/thread-clear-count)
(advice-add 'mu4e-thread-unfold-all :before #'salih/thread-clear-counts)
(advice-add 'mu4e~headers-remove-header :before #'salih/thread-before-remove)
(add-hook 'mu4e-headers-mode-hook #'salih/thread-setup)

(provide 'lr-mail-threads)
;;; lr-mail-threads.el ends here
