;;; lr-mail-threads-test.el --- Offline thread display checks -*- lexical-binding: t; -*-

(require 'ert)
(unless (locate-library "mu4e")
  (add-to-list 'load-path "/opt/homebrew/share/emacs/site-lisp/mu/mu4e"))
(require 'mu4e)
(load (expand-file-name "../modules/lr-mail-threads.el" (file-name-directory load-file-name)))

(defun salih/test-thread-buffer ()
  "Make two threads, one with an unread reply and one with an unread root."
  (setq-local mu4e--mark-map (make-hash-table)
              mu4e-thread-mode t
              mu4e-thread-fold-unread t
              mu4e-thread-fold-single-children nil)
  (dotimes (i 6)
    (let* ((id (1+ i))
           (subject (if (= id 1) (make-string 250 ?x) ""))
           (msg (list :subject subject :docid id :meta (list :root (zerop (% i 3)))
                      :flags (if (memq id '(2 4)) '(unread) '(seen)))))
      (insert (propertize (concat (mu4e~headers-docid-cookie id) "  Example  " subject "\n") 'msg msg))))
  (insert "End of results")
  (goto-char (point-min))
  (salih/thread-setup))

(defun salih/test-inline-label ()
  (let* ((fold (mu4e-thread-is-folded))
         (label (overlay-get fold 'salih-label)))
    (should (overlay-get fold 'invisible))
    (should-not (overlay-get fold 'display))
    (should-not (overlay-get label 'before-string))
    (should (= (overlay-end label) (line-end-position)))
    (should (string-suffix-p (overlay-get label 'salih-count) (overlay-get label 'display)))
    (overlay-get label 'salih-count)))

(ert-deftest salih/thread-long-fold-skips-in-both-directions ()
  ;; Replacing the hidden lines with an empty display string used to
  ;; recurse through every reply when moving back up to the root.
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer) t)
      (setq-local major-mode 'mu4e-headers-mode
                  mu4e--mark-map (make-hash-table)
                  mu4e-thread-mode t
                  mu4e-headers-open-after-move nil
                  truncate-lines t)
      (salih/thread-setup)
      (dotimes (i 2002)
        (let* ((id (1+ i))
               (msg (list :docid id :meta (list :root (memq id '(1 2002))))))
          (insert (propertize (concat (mu4e~headers-docid-cookie id) "  Example\n") 'msg msg))))
      (insert "End of results")
      (goto-char (point-min))
      (mu4e-thread-fold-all)
      (let ((max-lisp-eval-depth 300))
        (cl-letf (((symbol-function 'mu4e~headers-highlight) #'ignore))
          (should (= (mu4e-headers-next) 2002))
          (should (= (mu4e-headers-prev) 1))
          (should (= (line-number-at-pos) 1)))))))

(ert-deftest salih/thread-count-only-shows-hidden-replies ()
  (with-temp-buffer
    (salih/test-thread-buffer)
    (let ((header (buffer-substring (point) (line-beginning-position 2))))
      (mu4e-thread-fold-all)
      (should (equal-including-properties header
                                          (buffer-substring (point) (line-beginning-position 2))))
      (should (equal (salih/test-inline-label)
                     "1 unread  ·  2 ❯"))
      (mu4e-thread-goto-next)
      (should (equal (salih/test-inline-label)
                     "2 ❯")))))

(ert-deftest salih/thread-native-toggles-leave-no-extra-overlays ()
  (with-temp-buffer
    (salih/test-thread-buffer)
    (mu4e-thread-fold-all)
    (should (= 4 (length (overlays-in (point-min) (point-max)))))
    (should-not (overlay-get (mu4e-thread-is-folded) 'keymap))
    (mu4e-thread-fold-toggle)
    (should-not (mu4e-thread-is-folded))
    (should-not (overlays-in (point) (line-beginning-position 2)))
    (mu4e-thread-fold-toggle)
    (should (mu4e-thread-is-folded))
    (mu4e-thread-fold-toggle-all)
    (should-not (overlays-in (point-min) (point-max)))))

(ert-deftest salih/thread-count-respects-partial-folds ()
  (with-temp-buffer
    (salih/test-thread-buffer)
    (puthash 3 'flag mu4e--mark-map)
    (mu4e-thread-fold)
    (should-not (mu4e-thread-is-folded))
    (setq-local mu4e-thread-fold-single-children t)
    (mu4e-thread-fold)
    (should (equal (salih/test-inline-label)
                   "1 unread  ·  1 ❯"))
    (forward-line 2)
    (should-not (mu4e-thread-message-folded-p))))

(ert-deftest salih/thread-refresh-keeps-the-root-visible ()
  (with-temp-buffer
    (salih/test-thread-buffer)
    (mu4e-thread-fold-all)
    (let ((buf (current-buffer)) (header (buffer-substring (point-min) (line-beginning-position 2))))
      (cl-letf (((symbol-function 'mu4e-get-headers-buffer) (lambda (&rest _) buf)))
        (mu4e~headers-remove-header 1)
        (goto-char (point-min))
        (insert header)
        (run-hooks 'mu4e-message-changed-hook)
        (goto-char (point-min))
        (should-not (mu4e-thread-message-folded-p))
        (should (equal (salih/test-inline-label)
                       "1 unread  ·  2 ❯"))
        (should (= (overlay-start (mu4e-thread-is-folded)) (line-beginning-position 2)))))))
