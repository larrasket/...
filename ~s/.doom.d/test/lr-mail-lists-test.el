;;; lr-mail-lists-test.el --- Offline broadcast checks -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'message)
(require 'mm-decode)
(require 'smtpmail)
(unless (locate-library "mu4e")
  (add-to-list 'load-path "/opt/homebrew/share/emacs/site-lisp/mu/mu4e"))
(require 'mu4e)

(defvar doom-user-dir (expand-file-name "../" (file-name-directory load-file-name)))
(load (expand-file-name "../modules/lr-mail-lists.el" (file-name-directory load-file-name)))

(ert-deftest salih-mail-list-rejects-invalid-or-duplicate-members ()
  (let ((file (make-temp-file "mail-list")))
    (unwind-protect
        (dolist (text '("# nobody\n" "missing@example" "Alice <a@example.org"
                        "a@example.org, b@example.org" "a@example.org\nCc: b@example.org"
                        "Alice <a@example.org>\nA@example.org"))
          (with-temp-file file (insert text))
          (should-error (salih/mail-list-members file) :type 'user-error))
      (delete-file file))))

(ert-deftest salih-mail-list-composes-one-visible-intellectuals-draft ()
  (let* ((salih/mail-list-directory (make-temp-file "mail-lists" t))
         (file (expand-file-name "intellectuals.txt" salih/mail-list-directory))
         (calls 0))
    (unwind-protect
        (with-temp-buffer
          (with-temp-file file (insert "old@example.org"))
          (should (equal (salih/mail-list-members file) '("old@example.org")))
          (with-temp-file file
            (insert "# first group\n\nAda Test <ada@example.org>\n sam@example.org \n"))
          (cl-letf (((symbol-function 'mu4e) #'ignore)
                    ((symbol-function 'mu4e-server-properties)
                     (lambda () '(:root-maildir "/example")))
                    ((symbol-function 'mu4e-compose-new)
                     (lambda (to subject headers)
                       (cl-incf calls)
                       (should-not (or subject headers))
                       (should (equal to "Ada Test <ada@example.org>, sam@example.org"))
                       (insert "To: " to "\nSubject: \n" mail-header-separator "\n")
                       (current-buffer))))
            (salih/mail-intellectuals))
          (should (= calls 1))
          (should (equal (sort (smtpmail-deduce-address-list
                                (current-buffer) (point-min) (point-max)) #'string<)
                         '("ada@example.org" "sam@example.org")))
          (smtpmail-do-bcc (point-max-marker))
          (should (string-search "sam@example.org" (message-field-value "To")))
          (should-not (message-field-value "Bcc")))
      (delete-file file)
      (delete-directory salih/mail-list-directory))))

(ert-deftest salih-mail-list-other-lists-stay-private ()
  (let* ((salih/mail-list-directory (make-temp-file "mail-lists" t))
         (file (expand-file-name "other.txt" salih/mail-list-directory)))
    (unwind-protect
        (with-temp-buffer
          (with-temp-file file (insert "sam@example.org"))
          (cl-letf (((symbol-function 'mu4e) #'ignore)
                    ((symbol-function 'mu4e-server-properties)
                     (lambda () '(:root-maildir "/example")))
                    ((symbol-function 'mu4e-compose-new)
                     (lambda (to _subject headers)
                       (should-not to)
                       (should (equal headers '((Bcc . "sam@example.org"))))
                       (insert "Subject: \n" mail-header-separator "\n")
                       (current-buffer))))
            (salih/mail-broadcast file)))
      (delete-file file)
      (delete-directory salih/mail-list-directory))))

(ert-deftest salih-share-intellectuals-uses-single-line-title-and-focuses-note ()
  (with-temp-buffer
    (insert "To: friend@example.org\nSubject: \n" mail-header-separator "\n")
    (setq major-mode 'mu4e-compose-mode)
    (cl-letf (((symbol-function 'salih/mail-intellectuals) #'current-buffer)
              ((symbol-function 'select-frame-set-input-focus) #'ignore))
      (salih/share-to-intellectuals "https://example.org/" "  عنوان & café\r\nBcc: other\u2028 test\t"))
    (should (equal (message-field-value "Subject") "عنوان & café Bcc: other test"))
    (should-not (message-field-value "Bcc"))
    (should (= (point) (save-excursion (message-goto-body) (point))))
    (should (looking-at-p "\n\nhttps://example.org/"))))

(ert-deftest salih-share-intellectuals-inserts-link-before-signature ()
  (with-temp-buffer
    (let ((url "https://example.org/watch?v=1&time=10#clip"))
      (insert "Subject: \nTo: friend@example.org\n" mail-header-separator "\n-- \nSignature")
      (setq major-mode 'mu4e-compose-mode)
      (cl-letf (((symbol-function 'salih/mail-intellectuals) #'current-buffer)
                ((symbol-function 'select-frame-set-input-focus) #'ignore))
        (salih/share-to-intellectuals url))
      (should (looking-back "^Subject: *" (line-beginning-position)))
      (message-goto-body)
      (should (equal (buffer-substring (point) (point-max))
                     (concat "\n\n" url "\n-- \nSignature"))))))

(ert-deftest salih-share-intellectuals-rejects-non-web-and-multiline-input ()
  (cl-letf (((symbol-function 'salih/mail-intellectuals)
             (lambda () (ert-fail "Unexpected draft"))))
    (dolist (url '("file:///private/test" "javascript:test()" "https://example.org/\nBcc: other"))
      (should-error (salih/share-to-intellectuals url) :type 'user-error))))

(ert-deftest salih-mail-list-delete-one-draft-row ()
  (let ((members '("ada@example.org" "sam@example.org" "max@example.org")))
    (dolist (removed members)
      (with-temp-buffer
        (insert "To: " (string-join members ", ") "\nSubject: Hello\n"
                mail-header-separator "\nNote\n")
        (salih/mail-list-setup)
        (salih/mail-list-rows members)
        (goto-char (point-min))
        (should (re-search-forward (concat "^    " (regexp-quote removed) ",?$") nil t))
        (delete-region (line-beginning-position) (line-beginning-position 2))
        (message-fix-before-sending)
        (let ((message-send-hook (remq t message-send-hook)))
          (run-hooks 'message-send-hook))
        (should (equal (message-field-value "Subject") "Hello"))
        (should-not (string-suffix-p "," (message-field-value "To")))
        (should (string-suffix-p "Note\n" (buffer-string)))
        (should (equal (sort (smtpmail-deduce-address-list
                              (current-buffer) (point-min) (point-max)) #'string<)
                       (sort (remove removed members) #'string<)))))))

(load (expand-file-name "../modules/lr-mail-paste.el" (file-name-directory load-file-name)))

(ert-deftest salih-mail-attach-clipboard-png-in-draft ()
  (let ((png (base64-decode-string
              "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII=")))
    (with-temp-buffer
      (insert "Hello")
      (cl-letf (((symbol-function 'salih/mail-clipboard-png) (lambda () png)))
        (call-interactively #'salih/mail-paste))
      (should (= (point) 6))
      (should (string-prefix-p "Hello\n<#part " (buffer-string)))
      (let ((draft (buffer-substring-no-properties (point-min) (point-max))))
        (with-temp-buffer
          (insert draft)
          (salih/mail-restore-pngs)
          (should (get-char-property 7 'display))
          (should (equal draft (buffer-string)))
          (let ((mime (mml-generate-mime)))
            (erase-buffer)
            (insert mime)
            (let* ((parts (mm-dissect-buffer t))
                   (attachment (nth 2 parts)))
              (unwind-protect
                  (progn
                    (should (equal (mm-handle-media-type attachment) "image/png"))
                    (should (equal (car (mm-handle-disposition attachment)) "attachment"))
                    (should (string-match-p "clipboard-[0-9-]+\\.png"
                                            (mm-handle-filename attachment)))
                    (should (equal png (mm-get-part attachment))))
                (mm-destroy-parts parts)))))))))

(ert-deftest salih-mail-paste-falls-back-to-text ()
  (with-temp-buffer
    (let ((kill-ring '("sample")) (interprogram-paste-function nil))
      (cl-letf (((symbol-function 'salih/mail-clipboard-png) #'ignore))
        (call-interactively #'salih/mail-paste))
      (should (equal (buffer-string) "sample")))))
