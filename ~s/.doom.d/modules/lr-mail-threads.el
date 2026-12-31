;;; lr-mail-threads.el --- Compact folded mu4e reply counts -*- lexical-binding: t; -*-

(require 'mu4e-thread)
(require 'mu4e-headers)

(defun salih/thread-fold-info (count unread)
  "Label COUNT hidden replies, including UNREAD unread replies."
  (concat mu4e--mark-fringe
          (propertize (format "▸ %d %s" count (if (= count 1) "reply" "replies"))
                      'face 'mu4e-special-header-value-face)
          (when (> unread 0)
            (propertize (format " · %d unread" unread) 'face 'mu4e-unread-face))
          "\n"))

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
(advice-add 'mu4e~headers-remove-header :before #'salih/thread-before-remove)
(add-hook 'mu4e-headers-mode-hook #'salih/thread-setup)

(provide 'lr-mail-threads)
;;; lr-mail-threads.el ends here
