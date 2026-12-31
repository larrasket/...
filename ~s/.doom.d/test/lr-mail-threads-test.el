;;; lr-mail-threads-test.el --- Offline thread display checks -*- lexical-binding: t; -*-

(require 'ert)
(unless (locate-library "mu4e")
  (add-to-list 'load-path "/opt/homebrew/share/emacs/site-lisp/mu/mu4e"))
(require 'mu4e)
(load (expand-file-name "../modules/lr-mail-threads.el" (file-name-directory load-file-name)))

(defun salih/test-thread-buffer ()
  "Create two conversations with out-of-order dates and one unread message."
  (setq-local mu4e--mark-map (make-hash-table)
              mu4e-thread-mode t mu4e-thread-fold-unread t)
  (dotimes (i 6)
    (let* ((id (1+ i))
           (name (if (= i 1) "Sam Lee" "Ada Test"))
           (msg (list :docid id :date (seconds-to-time (if (= i 1) 1800000000 1700000000))
                      :from (list (list :name name :email (concat name "@example.org")))
                      :subject (if (= i 0) "Notes" "") :meta (list :root (= 0 (% i 3)))
                      :flags (if (= i 1) '(attach unread) '(seen)))))
      (insert (propertize (concat (mu4e~headers-docid-cookie id) "  Example\n") 'msg msg))))
  (insert "End of results")
  (goto-char (point-min))
  (salih/thread-setup)
  (mu4e-thread-fold-all))

(ert-deftest salih/thread-summary-counts-root-and-uses-latest-date ()
  (with-temp-buffer
    (salih/test-thread-buffer)
    (let* ((fold (mu4e-thread-is-folded))
           (heading (overlay-get fold 'salih-root)))
      (should (string-match-p "Ada & Sam" (overlay-get heading 'display)))
      (should (equal (overlay-get fold 'salih-date)
                     (salih/thread-time (seconds-to-time 1800000000))))
      (should (string-match-p "Notes.*📎.*1 unread.*3" (overlay-get fold 'display)))
      (should-not (mu4e-thread-message-folded-p))
      (mu4e-thread-fold-toggle)
      (should-not (overlay-buffer heading))
      (should-not (mu4e-thread-is-folded))
      (mu4e-thread-fold-toggle)
      (should (overlay-get (mu4e-thread-is-folded) 'salih-root)))
    (mu4e-thread-goto-next)
    (should (string-match-p "(No subject)" (overlay-get (mu4e-thread-is-folded) 'display)))
    (mu4e-thread-fold-toggle-all)
    (should-not (overlays-in (point-min) (point-max)))))

(ert-deftest salih/thread-refresh-keeps-the-root-visible ()
  (with-temp-buffer
    (salih/test-thread-buffer)
    (let ((buf (current-buffer)) (header (buffer-substring (point-min) (line-beginning-position 2))))
      (cl-letf (((symbol-function 'mu4e-get-headers-buffer) (lambda (&rest _) buf)))
        (mu4e~headers-remove-header 1)
        (goto-char (point-min))
        (insert header)
        (run-hooks 'mu4e-message-changed-hook)
        (goto-char (point-min))
        (should-not (mu4e-thread-message-folded-p))
        (should (overlay-get (mu4e-thread-is-folded) 'salih-root))
        (should (= (overlay-start (mu4e-thread-is-folded)) (line-beginning-position 2)))))))

(ert-deftest salih/thread-local-plain-and-html-previews ()
  (skip-unless (executable-find "python3"))
  (let ((plain (make-temp-file "thread-plain"))
        (html (make-temp-file "thread-html")))
    (unwind-protect
        (progn
          (with-temp-file plain
            (insert "Content-Type: text/plain; charset=UTF-8\n\nأهلاً\n> previous reply"))
          (with-temp-file html
            (insert "Content-Type: text/html; charset=UTF-8\n\n<style>p{}</style>"
                    "<p>News &amp; notes</p><blockquote>old</blockquote>"))
          (with-temp-buffer
            (insert (json-serialize (vector plain html (concat plain ".missing"))))
            (should (zerop (call-process-region (point-min) (point-max) "python3" t t nil
                                                "-I" salih/thread-preview-script)))
            (goto-char (point-min))
            (should (equal (json-parse-buffer) ["أهلاً" "News & notes" ""]))))
      (delete-file plain)
      (delete-file html))))
