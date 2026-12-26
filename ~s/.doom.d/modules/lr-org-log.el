;;; lr-org-log.el --- Shared Org log routing -*- lexical-binding: t; -*-

;;; Code:

(require 'org)
(require 'cl-lib)

(defvar org-clock-into-drawer)

(defun lr-org-log-drawer (purpose)
  "Return the drawer for PURPOSE.  Manual notes stay inline."
  (pcase purpose
    ('note nil)
    ('clock "LOGBOOK")
    ('tracker "STATS")
    (_ org-log-into-drawer)))

(setq org-clock-into-drawer (lr-org-log-drawer 'clock)
      org-log-into-drawer (lr-org-log-drawer 'tracker))

(define-advice org-store-log-note (:around (fn &rest args) salih/route-log-note)
  "Keep manual notes inline while automatic logs use the configured drawer."
  (let ((org-log-into-drawer (lr-org-log-drawer org-log-note-purpose)))
    (apply fn args)))

(defun lr-org-log-position (purpose)
  "Find or create the drawer for a tracker entry of PURPOSE at point.
Use Org's insertion order and drawer handling.  Scope the routing override
to this lookup so an inherited LOG_INTO_DRAWER cannot mix notes and clocks."
  (let ((drawer (lr-org-log-drawer purpose)))
    (cl-letf (((symbol-function 'org-log-into-drawer) (lambda () drawer)))
      (org-log-beginning t))))

(provide 'lr-org-log)
;;; lr-org-log.el ends here
