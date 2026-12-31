;;; lr-mail-compose.el --- Message mode helpers for mu4e -*- lexical-binding: t; -*-

(require 'mml)
(require 'sendmail)
(defvar evil-state)
(defvar mu4e-compose-mode-map)
(declare-function evil-define-key* "evil-core")
(declare-function evil-visual-block "evil-commands")

(defun salih/mail-check-separator ()
  "Stop before mu4e saves for delivery if the header boundary is damaged."
  (save-excursion
    (save-restriction
      (widen)
      ;; Use the same header parser mu4e uses when saving the draft.
      (rfc822-goto-eoh)
      (unless (looking-at-p (concat (regexp-quote mail-header-separator) "\n"))
        (user-error "Check mail header line %d. Expected %s after the headers"
                    (line-number-at-pos) mail-header-separator)))))

(defun salih/mail-compose-setup ()
  (add-hook 'message-send-hook #'salih/mail-check-separator -90 t))

(add-hook 'mu4e-compose-mode-hook #'salih/mail-compose-setup)

(defun salih/mail-clipboard-png ()
  "Return PNG bytes from the macOS clipboard, or nil for non-images."
  (when-let* ((program (executable-find "pngpaste")))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((coding-system-for-read 'binary))
        (when (and (eq 0 (call-process program nil (list (current-buffer) nil) nil "-"))
                   (progn (goto-char (point-min)) (looking-at-p "\x89PNG\r\n\x1a\n")))
          (buffer-string))))))

(defun salih/mail-paste ()
  "Use Message's file attachment command for images, or the usual C-v."
  (interactive)
  (if-let* ((data (salih/mail-clipboard-png)))
      (let* ((coding-system-for-write 'no-conversion)
             (file (make-temp-file "clipboard-" nil ".png" data))
             (mml-attach-file-at-the-end t))
        (mml-attach-file file "image/png" nil "attachment"))
    (call-interactively (if (eq (bound-and-true-p evil-state) 'normal)
                            #'evil-visual-block
                          #'yank))))

(with-eval-after-load 'mu4e-compose
  (define-key mu4e-compose-mode-map (kbd "C-v") #'salih/mail-paste)
  (with-eval-after-load 'evil
    (evil-define-key* '(normal insert) mu4e-compose-mode-map (kbd "C-v") #'salih/mail-paste)))

(provide 'lr-mail-compose)
;;; lr-mail-compose.el ends here
