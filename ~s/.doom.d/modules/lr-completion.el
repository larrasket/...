;;; lr-completion.el --- Corfu, Vertico, Consult -*- lexical-binding: t; -*-

(require 'lr-org-typing)

;;; Text-mode completion
;; jinx owns spelling here, so keep the Emacs 30 ispell capf out of
;; `completion-at-point-functions'.  Doom only disables it AFTER it first
;; errors; turning it off up front stops corfu from ever invoking a slow or
;; erroring ispell subprocess in org/text/markdown buffers.
(setq text-mode-ispell-word-completion nil)

;;; Corfu
(after! corfu
  (setf (alist-get 'border-width          corfu--frame-parameters) 3
        (alist-get 'internal-border-width  corfu--frame-parameters) 2
        (alist-get 'child-frame-border-width corfu--frame-parameters) 2)
  (setq kind-icon-blend-background t
        kind-icon-default-face     'corfu-default
        global-corfu-minibuffer    nil
        corfu-preselect            'directory
        corfu-auto-delay           0.3
        corfu-min-width            30
        corfu-max-width            80))

;;; Consult
(after! consult
  (setq consult-preview-excluded-buffers t))

;;; Consult-org-roam: narrow with "r" in consult-buffer to list all roam nodes
;; Consult collects even hidden sources on every invocation.  Fetch only
;; the columns needed here, and resolve the selected node by its ID.
(defun salih/consult-roam-query ()
  (let ((seen (make-hash-table :test #'equal)))
    (mapcar
     (pcase-lambda (`(,title ,id ,file))
       (let ((label (if (gethash title seen) (format "%s · %s" title id) title)))
         (puthash title t seen)
         (cons label (cons id file))))
     (org-roam-db-query
      "SELECT title, id, file FROM nodes
       UNION ALL SELECT a.alias, n.id, n.file FROM aliases a
       JOIN nodes n ON n.id = a.node_id"))))

(defvar salih/consult-roam-cache nil)

(defun salih/consult-roam-items ()
  (when (featurep 'org-roam)
    (let ((version (ignore-errors (salih/org-roam-db-version))))
      (unless (and version (equal version (car salih/consult-roam-cache)))
        (setq salih/consult-roam-cache (cons version (salih/consult-roam-query))))
      (cdr salih/consult-roam-cache))))

(defvar salih/consult-org-roam-node-source
  `(:name     "Roam"
    :narrow   ?r
    :hidden   t
    :category org-roam-node
    :items    salih/consult-roam-items
    :annotate ,(lambda (item)
                 (file-relative-name (cdr item) org-roam-directory))
    :action   ,(lambda (item)
                 (when-let* ((node (org-roam-node-from-id (car item))))
                   (org-roam-node-visit node)))))

(after! consult
  (add-to-list 'consult-buffer-sources 'salih/consult-org-roam-node-source 'append))

;;; Vertico multiform
(after! vertico-multiform
  (add-to-list 'vertico-multiform-categories
               '(jinx (vertico-grid-annotate . 25)))
  (vertico-multiform-mode 1))

(provide 'lr-completion)
