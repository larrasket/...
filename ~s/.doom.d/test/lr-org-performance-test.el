;;; lr-org-performance-test.el --- Org scan and picker regressions -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-agenda)
(require 'lr-org-performance)

(ert-deftest lr-org-prefilter-keeps-repeats-diary-and-unknown-types ()
  (with-temp-buffer
    (insert "* Older\nSCHEDULED: <2023-02-03 Fri +1y> DEADLINE: <2023-02-04 Sat>\n"
            "%%(diary-anniversary 2 3 2023) Birthday\n* Visible\n")
    (narrow-to-region (- (point-max) 10) (point-max))
    (let ((types '(:scheduled :scheduled* :deadline :deadline* :timestamp :sexp :todo :other))
          (start (point-min)))
      (should (equal (salih/org-agenda-possible-types '(2 3 2024) types) types))
      (should (= start (point-min)))
      (should (= (point) (point-max))))))

(ert-deftest lr-org-prefilter-checks-log-date-and-inactive-setting ()
  (with-temp-buffer
    (insert "* Done\nCLOSED: [2024-02-03 Sat]\n")
    (let ((org-agenda-include-inactive-timestamps nil)
          (types '(:timestamp :closed :scheduled :deadline :sexp)))
      (should (equal (salih/org-agenda-possible-types '(2 3 2024) types) '(:closed)))
      (should-not (salih/org-agenda-possible-types '(2 4 2024) types))
      (setq org-agenda-include-inactive-timestamps t)
      (should (equal (salih/org-agenda-possible-types '(2 4 2024) types) '(:timestamp))))))

(ert-deftest lr-org-prefilter-uses-live-text-only-when-enabled ()
  (with-temp-buffer
    (let* ((file (expand-file-name "synthetic-agenda.org" temporary-file-directory))
           (buffer-file-name file)
           (date '(2 3 2024))
           (salih/org-agenda-prefilter t))
      (should (equal (salih/org-agenda-scan-day #'list file date :deadline)
                     (list file date :deadline))) ; non-Org
      (let ((major-mode 'org-mode))
        (should-not (salih/org-agenda-scan-day #'list file date :deadline))
        (should (equal (salih/org-agenda-scan-day #'list file date :scheduled :deadline :todo)
                       (list file date :todo)))
        (insert "* New\nSCHEDULED: <2024-02-03 Sat>\n")
        (should (equal (salih/org-agenda-scan-day #'list file date :scheduled :deadline)
                       (list file date :scheduled)))
        (should (equal (salih/org-agenda-scan-day #'list file date) (list file date)))
        (let ((salih/org-agenda-prefilter nil))
          (should (equal (salih/org-agenda-scan-day #'list file date :deadline)
                         (list file date :deadline))))))))

;; Keep the picker tests independent of Doom, org-roam and the user's database.
(defvar org-roam-directory)
(defvar org-roam-node-display-template)
(defvar org-roam-node-template-prefixes)
(defvar org-roam-node-default-sort)

(defmacro lr-org-test--with-picker (&rest body)
  (declare (indent 0))
  `(let* ((salih/org-roam-picker-cache nil)
          (org-roam-directory "/synthetic/")
          (org-roam-node-display-template "${title}")
          (org-roam-node-template-prefixes nil)
          (org-roam-node-default-sort nil)
          (connection 'first) (version '(0 1)) (calls 0)
          (fetch (lambda (filter sort) (list (cl-incf calls) filter sort))))
     (cl-letf (((symbol-function 'org-roam-db) (lambda () connection))
               ((symbol-function 'org-roam-db-query) (lambda (_) (list version))))
       ,@body)))

(ert-deftest lr-org-picker-invalidates-on-writes-reconnect-and-layout ()
  (lr-org-test--with-picker
    (let ((first (salih/org-roam-candidates fetch)))
      (setcar first 'changed)
      (should (equal (salih/org-roam-candidates fetch) '(1 nil nil))))
    (setq version '(1 1)) ; local write
    (should (= 2 (car (salih/org-roam-candidates fetch))))
    (setq version '(1 2)) ; external write
    (should (= 3 (car (salih/org-roam-candidates fetch))))
    (setq connection 'second)
    (should (= 4 (car (salih/org-roam-candidates fetch))))
    (setq org-roam-node-display-template "${title} ${tags}")
    (should (= 5 (car (salih/org-roam-candidates fetch))))))

(ert-deftest lr-org-picker-bypasses-filter-sort-dynamic-template-and-db-errors ()
  (lr-org-test--with-picker
    (let ((default (salih/org-roam-candidates fetch)))
      (should (equal (salih/org-roam-candidates fetch #'ignore) '(2 ignore nil)))
      (should (equal (salih/org-roam-candidates fetch nil #'identity) '(3 nil identity)))
      (let ((org-roam-node-display-template #'ignore))
        (should (= 4 (car (salih/org-roam-candidates fetch)))))
      (cl-letf (((symbol-function 'org-roam-db-query) (lambda (_) (error "Unavailable"))))
        (should (= 5 (car (salih/org-roam-candidates fetch)))))
      (should (equal default (salih/org-roam-candidates fetch))))))

;;; lr-org-performance-test.el ends here
