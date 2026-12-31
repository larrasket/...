;;; lr-mail-lists-test.el --- Offline broadcast checks -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'message)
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

(ert-deftest salih-mail-list-composes-one-bcc-draft-from-latest-members ()
  (let* ((salih/mail-list-directory (make-temp-file "mail-lists" t))
         (file (expand-file-name "intellectuals.txt" salih/mail-list-directory))
         (calls 0))
    (unwind-protect
        (with-temp-buffer
          (with-temp-file file (insert "old@example.org"))
          (should (equal (salih/mail-list-members file) '("old@example.org")))
          (with-temp-file file
            (insert "# first group\n\nAda Test <ada@example.org>\n sam@example.org \n"))
          (cl-letf (((symbol-function 'mu4e-compose-new)
                     (lambda (to subject headers)
                       (cl-incf calls)
                       (should-not (or to subject))
                       (should (equal (mapcar #'car headers) '(Bcc)))
                       (insert "To: \nSubject: \nBcc: " (cdr (assq 'Bcc headers))
                               "\n" mail-header-separator "\n")
                       (current-buffer))))
            (salih/mail-intellectuals))
          (should (= calls 1))
          (should (equal (sort (smtpmail-deduce-address-list
                                (current-buffer) (point-min) (point-max)) #'string<)
                         '("ada@example.org" "sam@example.org")))
          (smtpmail-do-bcc (point-max-marker))
          (should-not (string-search "@example.org" (buffer-string))))
      (delete-file file)
      (delete-directory salih/mail-list-directory))))
