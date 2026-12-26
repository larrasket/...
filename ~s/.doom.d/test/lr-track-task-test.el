;;; lr-track-task-test.el --- tests for the tracker task picker -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'org)
(require 'org-clock)

;; `emacs -Q' has no Doom.
(defmacro add-hook! (&rest _) nil)
(defmacro after! (&rest body) `(progn ,@body))
(defmacro defadvice! (&rest _) nil)
(add-to-list 'load-path (expand-file-name "../modules" (file-name-directory load-file-name)))
(require 'lr-track)

(defvar org-roam-directory)

(defmacro lr-track-task-test--with-files (&rest body)
  "Evaluate BODY with a temporary Org directory, Roam directory and agenda."
  (declare (indent 0))
  `(let* ((root (make-temp-file "lr-track-task-test-" t))
          (org-directory (expand-file-name "org/" root))
          (lr-track-time-file (expand-file-name "time.org" root))
          (org-roam-directory (expand-file-name "roam/" root))
          (org-agenda-files nil)
          (org-clock-history nil)
          (lr-track--task-cache nil))
     (unwind-protect
         (progn ,@body)
       (dolist (buffer (buffer-list))
         (when-let* ((file (buffer-file-name buffer))
                     ((file-in-directory-p file root)))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory root t))))

(defun lr-track-task-test--write (name directory contents)
  (let ((file (expand-file-name name directory)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert contents))
    file))

(defun lr-track-task-test--headings ()
  (mapcar #'cadr (lr-track--task-candidates)))

(ert-deftest lr-track-task-test-replaces-cache-from-older-tracker-on-reload ()
  (lr-track-task-test--with-files
    (setq lr-track--task-cache (cons (float-time) '(("Stale" "Stale"))))
    (lr-track-task-test--write "tasks.org" org-directory "* TODO Current\n")
    (should (equal (lr-track-task-test--headings) '("Current")))))

(ert-deftest lr-track-task-test-searches-org-roam-and-agenda-without-visiting ()
  (lr-track-task-test--with-files
    (let* ((exec-path nil)
           (org-file (lr-track-task-test--write "nested/t.org" org-directory
                                                "* TODO Untagged task\n* DONE Finished\n"))
           (outside (lr-track-task-test--write "n.org" (expand-file-name "elsewhere/" root)
                                               "#+TODO: NEXT | PASS\n* NEXT Roam task\n"))
           (roam-file (expand-file-name "linked/" org-roam-directory))
           (agenda-dir (expand-file-name "agenda/" root))
           (agenda-file (lr-track-task-test--write "day.org" agenda-dir "* TODO Agenda task\n"))
           (org-agenda-files (list agenda-dir)))
      (make-directory org-roam-directory t)
      (make-symbolic-link (file-name-directory outside) (directory-file-name roam-file))
      (should (equal (sort (lr-track-task-test--headings) #'string<)
                     '("Agenda task" "Roam task" "Untagged task")))
      (dolist (file (list org-file outside agenda-file))
        (should-not (find-buffer-visiting file))))))

(ert-deftest lr-track-task-test-uses-fast-discovery-for-symlinked-and-hidden-files ()
  (skip-unless (executable-find "rg"))
  (lr-track-task-test--with-files
    (let ((target (lr-track-task-test--write "note\nname.org" (expand-file-name "outside/" root)
                                            "* TODO Under a symlink\n")))
      (make-directory org-directory t)
      (make-symbolic-link (file-name-directory target) (expand-file-name ".linked" org-directory))
      (lr-track-task-test--write ".ignore" org-directory "*.org\n")
      (cl-letf (((symbol-function 'directory-files-recursively)
                 (lambda (&rest _) (ert-fail "Local discovery unexpectedly used the Lisp fallback"))))
        (should (equal (lr-track-task-test--headings) '("Under a symlink")))))))

(ert-deftest lr-track-task-test-matches-discovered-paths-to-open-buffers ()
  (skip-unless (and (executable-find "rg") (coding-system-p 'utf-8-hfs-unix)))
  (lr-track-task-test--with-files
    (let* ((file-name-coding-system 'utf-8-hfs-unix)
           (target (lr-track-task-test--write (concat "caf" (string #xe9) ".org") org-directory "* TODO Only once\n")))
      (make-symbolic-link target (expand-file-name "alias.org" org-directory))
      (find-file-noselect target)
      (should (equal (lr-track-task-test--headings) '("Only once"))))))

(ert-deftest lr-track-task-test-distinguishes-same-title-and-preserves-history ()
  (lr-track-task-test--with-files
    (let* ((file (lr-track-task-test--write "tasks.org" org-directory
                                           "* TODO Same\n* TODO Same\n* DONE Recent\n"))
           (buffer (find-file-noselect file))
           (org-agenda-files (list file))
           (org-clock-history (list (with-current-buffer buffer
                                      (goto-char (point-max))
                                      (forward-line -1)
                                      (point-marker)))))
      (should (equal (lr-track-task-test--headings) '("Recent" "Same" "Same")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt candidates &rest _)
                   (should-not (equal (nth 1 candidates) (nth 2 candidates)))
                   (nth 2 candidates))))
        (let ((task (lr-track--pick-task "Task: " t)))
          (should (equal (car task) "Same"))
          (with-current-buffer (marker-buffer (cdr task))
            (should (= (line-number-at-pos (cdr task) t) 2))))))))

(ert-deftest lr-track-task-test-sees-unsaved-edits-on-the-next-search ()
  (lr-track-task-test--with-files
    (let* ((file (lr-track-task-test--write "tasks.org" org-directory "* TODO Before\n"))
           (org-agenda-files (list file)))
      (should (equal (lr-track-task-test--headings) '("Before")))
      (with-current-buffer (find-file-noselect file)
        (erase-buffer)
        (insert "* TODO After\n"))
      (should (equal (lr-track-task-test--headings) '("After"))))))

(ert-deftest lr-track-task-test-rejects-a-closed-file-changed-during-selection ()
  (lr-track-task-test--with-files
    (let ((file (lr-track-task-test--write "tasks.org" org-directory "* TODO Before\n")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt candidates &rest _)
                   (should (= (length candidates) 1))
                   (with-temp-file file
                     (insert "* TODO A different heading with a different length\n"))
                   (car candidates))))
        (should-error (lr-track--pick-task "Task: " t) :type 'user-error))
      (should (equal (lr-track-task-test--headings)
                     '("A different heading with a different length"))))))

(ert-deftest lr-track-task-test-offers-a-caller-supplied-action ()
  (lr-track-task-test--with-files
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt candidates &rest _) (car candidates))))
      (should (equal (lr-track--pick-task "Task: " t '(("Skip this gap" . :skip)))
                     '("Skip this gap" . :skip))))))

(ert-deftest lr-track-task-test-selects-a-closed-heading-after-a-file-hook-inserts-tags ()
  (lr-track-task-test--with-files
    (let* ((file (lr-track-task-test--write "tasks.org" org-directory
                                           "* TODO First\n* TODO Second\n"))
           (find-file-hook (cons (lambda () (goto-char (point-min))
                                   (insert "#+FILETAGS: :project:\n"))
                                 find-file-hook)))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt candidates &rest _) (cadr candidates))))
        (let ((task (lr-track--pick-task "Task: " t)))
          (should (equal (car task) "Second"))
          (with-current-buffer (marker-buffer (cdr task))
            (should (file-equal-p buffer-file-name file))
            (should (= (line-number-at-pos (cdr task) t) 3))))))))

(ert-deftest lr-track-task-test-skips-closed-encrypted-files ()
  (lr-track-task-test--with-files
    (let* ((file-name-handler-alist nil)
           (encrypted (lr-track-task-test--write "secret.org.gpg" org-directory
                                                 "* TODO Secret\n"))
           (org-agenda-files (list encrypted)))
      (should-not (lr-track-task-test--headings))
      (should-not (find-buffer-visiting encrypted)))))
