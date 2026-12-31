;;; lr-email.el --- mu4e configuration -*- lexical-binding: t; -*-

;;; Mu4e (fully deferred)
(after! mu4e
  (require 'lr-mail-threads)
  (require 'lr-mail-compose)
  (setq mu4e-get-mail-command "mbsync --config ~/.config/isyncrc icloud"
        mu4e-update-interval 300
        mu4e-headers-visible-lines 10
        mu4e-thread-fold-unread t
        mu4e-thread-fold-single-children nil
        mu4e-modeline-show-global nil
        mu4e-compose-signature (format "Regards\n%s" user-first-name)
        mu4e-headers-fields '((:human-date   . 12)
                               (:flags        . 6)
                               (:mailing-list . 10)
                               (:from         . 22)
                               (:subject      . nil)))

  ;; mu4e enables thread mode once the search results are ready.  Keep a
  ;; directly targeted reply visible when jumping to a specific message.
  (defun salih/mu4e-fold-threads ()
    (when mu4e-thread-mode
      (mu4e-thread-fold-all)
      (when (mu4e-thread-message-folded-p)
        (mu4e-thread-unfold))))
  (add-hook 'mu4e-thread-mode-hook #'salih/mu4e-fold-threads)

  ;; Folders
  (setq mu4e-drafts-folder "/icloud/Drafts"
        mu4e-refile-folder "/icloud/Archive"
        mu4e-sent-folder   "/icloud/Sent Messages"
        mu4e-trash-folder  "/icloud/Deleted Messages")

  ;; Use the same smtp.mail.me.com auth-source entry as mbsync's PassCmd.
  (setq message-send-mail-function #'smtpmail-send-it
        smtpmail-smtp-server user-stmp-server
        smtpmail-smtp-service user-stmp-port
        smtpmail-stream-type 'starttls)

  ;; Keep the rule destinations separate from the unfiltered Inbox.
  ;; The default image search also uses p, so move it before defining Personal.
  (mu4e-bookmark-define "mime:image/*" "Messages with images" ?P)
  (dolist (folder '(("Archive" . ?r) ("Gmail" . ?g) ("Old" . ?o)
                    ("Burner" . ?b) ("Git" . ?G) ("Automated" . ?a)
                    ("INBOX" . ?i) ("Personal" . ?p)))
    (mu4e-bookmark-define (concat "maildir:/icloud/" (car folder))
                          (car folder) (cdr folder)))

  ;; Unbind conflicting key
  (define-key mu4e-view-mode-map (kbd "M-<down>") nil)

  ;; Helper functions
  (defun salih/mu4e-go-to-url ()
    (interactive)
    (let ((browse-url-browser-function 'salih/open-url-in-chrome-cross-platform))
      (call-interactively #'mu4e-view-go-to-url)))

  (defun salih/mu4e-view-and-copy-html ()
    "View message as HTML."
    (interactive)
    (mu4e-action-view-in-browser (mu4e-message-at-point)))

  (defun salih/mu4e-org-store-and-capture ()
    "Store link to current message and capture."
    (interactive)
    (call-interactively 'org-store-link)
    (org-capture nil "f"))

  ;; Disable visual line in headers
  (add-hook! 'mu4e-headers-mode-hook (visual-line-mode -1)))

(provide 'lr-email)
