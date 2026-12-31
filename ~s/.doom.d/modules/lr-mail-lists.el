;;; lr-mail-lists.el --- Private mu4e broadcasts -*- lexical-binding: t; -*-

(require 'subr-x)
(defvar doom-user-dir)
(declare-function mu4e-compose-new "mu4e-compose")
(declare-function message-goto-subject "message")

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

(defun salih/mail-broadcast (file)
  "Open one unsent mu4e draft with the members of FILE in Bcc."
  (interactive (list (read-file-name "Recipient list: " salih/mail-list-directory nil t)))
  (let ((members (salih/mail-list-members file)))
    (require 'mu4e)
    (let ((draft (mu4e-compose-new nil nil `((Bcc . ,(string-join members ", "))))))
      (with-current-buffer draft (message-goto-subject))
      (message "%s: %d Bcc recipients" (file-name-base file) (length members))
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

(provide 'lr-mail-lists)
;;; lr-mail-lists.el ends here
