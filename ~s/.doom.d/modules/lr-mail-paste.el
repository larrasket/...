;;; lr-mail-paste.el --- Clipboard attachments in mu4e -*- lexical-binding: t; -*-

(defvar evil-state)
(defvar mu4e-compose-mode-map)
(declare-function evil-define-key* "evil-core")
(declare-function evil-visual-block "evil-commands")

(defun salih/mail-clipboard-png ()
  "Return PNG bytes from the macOS clipboard, or nil for non-images."
  (when-let* ((program (executable-find "pngpaste")))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((coding-system-for-read 'binary))
        (when (and (eq 0 (call-process program nil (list (current-buffer) nil) nil "-"))
                   (progn (goto-char (point-min)) (looking-at-p "\x89PNG\r\n\x1a\n")))
          (buffer-string))))))

(defconst salih/mail-png-tag
  "<#part type=\"image/png\" filename=\"%s\" nofile=yes disposition=attachment data-encoding=base64 raw=t>")

(defun salih/mail-show-png (start end filename data)
  "Show the attachment between START and END without changing its MIME data."
  (let ((preview (and (display-images-p)
                      (ignore-errors (create-image data 'png t :scale 1
                                                   :max-width 420 :max-height 200))))
        (overlay (make-overlay start end)))
    (overlay-put overlay 'evaporate t)
    (overlay-put overlay 'help-echo filename)
    (overlay-put overlay 'display (or preview (format "[Attachment: %s]" filename)))))

(defun salih/mail-restore-pngs ()
  "Restore previews of embedded clipboard attachments in reopened drafts."
  (save-excursion
    (goto-char (point-min))
    (let ((pattern (concat "^" (format salih/mail-png-tag "\\(clipboard-[0-9-]+\\.png\\)") "\n")))
      (while (re-search-forward pattern nil t)
        (let ((start (match-beginning 0)) (name (match-string-no-properties 1))
              (data-start (point)))
          (when (re-search-forward "^<#/part>$" nil t)
            (when-let* ((data (ignore-errors
                                (base64-decode-string
                                 (buffer-substring-no-properties data-start (match-beginning 0))))))
              (salih/mail-show-png start (point) name data))))))))

(defun salih/mail-paste ()
  "Attach a clipboard image, otherwise keep the usual C-v action."
  (interactive)
  (if-let* ((data (salih/mail-clipboard-png)))
      (let ((name (format-time-string "clipboard-%Y%m%d-%H%M%S-%6N.png")))
        ;; Keep the bytes in the draft itself, including across autosaves.
        (save-excursion
          (goto-char (point-max))
          (insert "\n")
          (let ((start (point)))
            (insert (format salih/mail-png-tag name) "\n" (base64-encode-string data) "\n<#/part>")
            (salih/mail-show-png start (point) name data)
            (insert "\n")))
        (message "Attached %s" name))
    (call-interactively (if (eq (bound-and-true-p evil-state) 'normal)
                            #'evil-visual-block
                          #'yank))))

(add-hook 'mu4e-compose-mode-hook #'salih/mail-restore-pngs)
(with-eval-after-load 'mu4e-compose
  (define-key mu4e-compose-mode-map (kbd "C-v") #'salih/mail-paste)
  (with-eval-after-load 'evil
    (evil-define-key* '(normal insert) mu4e-compose-mode-map (kbd "C-v") #'salih/mail-paste)))

(provide 'lr-mail-paste)
;;; lr-mail-paste.el ends here
