;;; lr-mail-lists.el --- Local mu4e recipient lists -*- lexical-binding: t; -*-

(require 'subr-x)
(defvar doom-user-dir)
(defvar +mu4e-personal-addresses)
(declare-function mu4e-compose-new "mu4e-compose")
(declare-function mu4e "mu4e")
(declare-function mu4e-server-properties "mu4e-server")
(declare-function message-goto-body "message")
(declare-function message-goto-subject "message")
(declare-function message-narrow-to-headers "message")
(declare-function message-field-value "message")

(defvar salih/mail-list-directory (expand-file-name "mail-lists/" doom-user-dir)
  "Directory of private recipient lists, one mailbox per line.")

(defun salih/mail-list-members (file)
  "Read FILE afresh, rejecting malformed or duplicate recipients."
  (unless (file-readable-p file)
    (user-error "Create your recipient list in %s first" file))
  (with-temp-buffer
    (insert-file-contents file)
    (let (addresses members)
      (dolist (line (string-lines (buffer-string)))
        (setq line (string-trim line))
        (unless (or (string-empty-p line) (string-prefix-p "#" line))
          ;; Limit entries to one plain address or Name <address>.  Never
          ;; pass arbitrary headers or extra comma-separated recipients.
          (let ((address
                 (downcase
                  (if (string-match
                       (rx bos (+ (any alnum " .'-")) blank "<" (group (+ (not (any "<>")))) ">" eos)
                       line)
                      (match-string 1 line)
                    line))))
            (unless (string-match-p
                     (rx bos (+ (any alnum "_%+-")) (* "." (+ (any alnum "_%+-")))
                         "@" (+ (+ (any alnum "-")) ".") (+ alpha) eos)
                     address)
              (user-error "Invalid mailbox in %s: %s" file line))
            (when (member address addresses)
              (user-error "Duplicate recipient %s" address))
            (push address addresses)
            (push line members))))
      (or (nreverse members) (user-error "Empty recipient list: %s" file)))))

(defun salih/mail-list-rows (members)
  "Put MEMBERS on separate lines if they still match the draft's To field."
  (save-excursion
    (save-restriction
      (message-narrow-to-headers)
      (goto-char (point-min))
      (when (and (equal members
                        (split-string (or (message-field-value "To") "")
                                      "," nil "[ \t\n]+"))
                 (re-search-forward "^To:[^\n]*\\(?:\n[ \t]+[^\n]*\\)*" nil t))
        ;; Keep the header itself out of the first recipient's deletion range.
        (replace-match (concat "To: \n    " (string-join members ",\n    ")) t t)))))

(defun salih/mail-finish-list-rows ()
  "Unfold the first To row and clean up a comma left by deleting the last."
  (save-excursion
    (save-restriction
      (message-narrow-to-headers)
      (goto-char (point-min))
      (when (re-search-forward "^To:[ \t]*\n[ \t]+" nil t)
        (replace-match "To: " t t)
        (end-of-line)
        (while (looking-at "\n[ \t]")
          (forward-line)
          (end-of-line))
        (skip-chars-backward " \t")
        (when (eq (char-before) ?,) (delete-char -1))))))

(defun salih/mail-list-setup ()
  ;; Also handle drafts reopened after deleting recipients.
  (add-hook 'message-send-hook #'salih/mail-finish-list-rows nil t))

(add-hook 'mu4e-compose-mode-hook #'salih/mail-list-setup)

(defun salih/mail-broadcast (file)
  "Compose to FILE's members.  Intellectuals uses To, other lists use Bcc."
  (interactive (list (read-file-name "Recipient list: " salih/mail-list-directory nil t)))
  (let ((members (salih/mail-list-members file)))
    (require 'mu4e)
    ;; When a share launches Emacs, the first mu server handshake is async.
    ;; The draft path needs the root Maildir from that handshake.
    (mu4e t)
    (with-timeout (10 (user-error "Timed out waiting for the mu4e Maildir"))
      (while (not (plist-get (mu4e-server-properties) :root-maildir))
        (accept-process-output nil 0.05)))
    (let* ((visible (file-equal-p file (expand-file-name "intellectuals.txt" salih/mail-list-directory)))
           (addresses (string-join members ", "))
           (draft (mu4e-compose-new (and visible addresses) nil
                                    (unless visible `((Bcc . ,addresses))))))
      (with-current-buffer draft
        (when visible (salih/mail-list-rows members))
        (message-goto-subject))
      (message "%s: %d %s recipients" (file-name-base file) (length members)
               (if visible "To" "Bcc"))
      draft)))

(defun salih/edit-intellectuals ()
  "Edit the private Intellectuals list.  Save to update the next draft."
  (interactive)
  (make-directory salih/mail-list-directory t)
  (find-file (expand-file-name "intellectuals.txt" salih/mail-list-directory)))

(defun salih/mail-intellectuals ()
  "Compose to Intellectuals or open the member file for first-time setup."
  (interactive)
  (let ((file (expand-file-name "intellectuals.txt" salih/mail-list-directory)))
    (if (file-exists-p file)
        (salih/mail-broadcast file)
      (salih/edit-intellectuals))))

(defun salih/share-to-intellectuals (url &optional title)
  "Compose to Intellectuals with TITLE as the subject and URL below a note."
  (unless (string-match-p (rx bos (or "https://" "http://")
                              (+ (not (any space cntrl))) eos)
                          url)
    (user-error "Share one web link"))
  ;; Don't block emacsclient at Doom's From prompt. The From header
  ;; remains editable and ordinary compose commands keep their prompts.
  (let* ((user-mail-address (default-value 'user-mail-address))
         (+mu4e-personal-addresses (list user-mail-address))
         ;; A page title must never introduce a second mail header.
         (subject (string-trim
                   (replace-regexp-in-string
                    (rx (+ (any space cntrl "\u2028\u2029"))) " " (or title ""))))
         (draft (salih/mail-intellectuals)))
    (with-current-buffer draft
      (when (derived-mode-p 'mu4e-compose-mode)
        (message-goto-subject)
        (insert subject)
        (message-goto-body)
        (save-excursion (insert "\n\n" url "\n"))
        (when (string-empty-p subject) (message-goto-subject))
        (when (bound-and-true-p evil-local-mode)
          (evil-insert-state))))
    (when (display-graphic-p)
      (select-frame-set-input-focus (selected-frame)))
    t))

(provide 'lr-mail-lists)
;;; lr-mail-lists.el ends here
