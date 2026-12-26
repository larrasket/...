;;; lr-org-performance.el --- Reduce repeated Org scans -*- lexical-binding: t; -*-

(require 'cl-lib)

(defvar salih/org-agenda-prefilter nil
  "Check for possible matches before running the four-day agenda scanners.")
(defvar org-agenda-include-inactive-timestamps)

(defun salih/org-agenda-possible-types (date types)
  "Keep every type in TYPES that could occur on DATE in this Org buffer.
Only rule out missing syntax.  Let Org handle all repeaters, ranges,
overdue items, diary expressions, visibility, and actual date matching."
  (save-match-data
    (save-excursion
      (save-restriction
        (widen)
        (let ((case-fold-search t))
          (cl-remove-if-not
           (lambda (type)
             (goto-char (point-min))
             (pcase type
               ((or :scheduled :scheduled*) (search-forward org-scheduled-string nil t))
               ((or :deadline :deadline*) (search-forward org-deadline-string nil t))
               (:timestamp (or org-agenda-include-inactive-timestamps
                               (re-search-forward "<[0-9%]" nil t)))
               (:sexp (search-forward "%%(" nil t))
               (:closed (search-forward (format "[%04d-%02d-%02d"
                                                (nth 2 date) (car date) (nth 1 date))
                                        nil t))
               (_ t)))
           types))))))

(defun salih/org-agenda-scan-day (fn file date &rest types)
  "Skip impossible scans only in the custom timeline, using live buffer text."
  (if-let* ((salih/org-agenda-prefilter)
            (types)
            (buffer (get-file-buffer file))
            ((with-current-buffer buffer (derived-mode-p 'org-mode))))
      (when-let* ((possible (with-current-buffer buffer
                              (salih/org-agenda-possible-types date types))))
        (apply fn file date possible))
    (apply fn file date types)))

(advice-add 'org-agenda-get-day-entries :around #'salih/org-agenda-scan-day)

;;; Cache just the most recent default picker, never filtered queries.
(defvar salih/org-roam-picker-cache nil)

(defun salih/org-roam-db-version ()
  "Identify the connection and changes from both this and other processes."
  (when-let* ((version (car (org-roam-db-query
                             "SELECT total_changes(), data_version FROM pragma_data_version"))))
    (cons (org-roam-db) version)))

(defun salih/org-roam-candidates (fn &optional filter sort)
  "Reuse the formatted default node list until the index or layout changes."
  (if-let* (((not (or filter sort)))
            ((stringp org-roam-node-display-template))
            (version (ignore-errors (salih/org-roam-db-version))))
      (let ((key (list version org-roam-directory org-roam-node-display-template
                       org-roam-node-template-prefixes org-roam-node-default-sort
                       (if (and (bound-and-true-p vertico-mode) (not (minibufferp)))
                           (1- (frame-width))
                         (window-width))
                       (bound-and-true-p org-eldoc-breadcrumb-separator)
                       (bound-and-true-p org-archive-tag)
                       (bound-and-true-p org-attach-auto-tag)
                       (bound-and-true-p org-num-skip-tags))))
        (unless (equal key (car salih/org-roam-picker-cache))
          (setq salih/org-roam-picker-cache (cons key (funcall fn nil nil))))
        (copy-sequence (cdr salih/org-roam-picker-cache)))
    (funcall fn filter sort)))

(with-eval-after-load 'org-roam
  ;; Doom fixes Vertico width by temporarily advising the formatter.
  ;; Install that same override once per list instead of once per node.
  (when (and (fboundp 'org-roam--format-nodes-using-template)
             (advice-member-p #'+org--roam-fix-completion-width-for-vertico-a
                              'org-roam-node-read--to-candidate))
    (advice-remove 'org-roam-node-read--to-candidate
                   #'+org--roam-fix-completion-width-for-vertico-a)
    (advice-add 'org-roam--format-nodes-using-template :around
                #'+org--roam-fix-completion-width-for-vertico-a))
  (advice-add 'org-roam-node-read--completions :around #'salih/org-roam-candidates))

(provide 'lr-org-performance)
;;; lr-org-performance.el ends here
