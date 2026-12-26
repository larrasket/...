;;; lr-org-typing.el --- Keep Org typing lightweight -*- lexical-binding: t; -*-

(defvar flycheck-global-modes)
(declare-function flycheck-mode "flycheck" (&optional arg))

(defun salih/org-typing--load-provider (function feature)
  "Resolve an installed completion FUNCTION before Corfu's interruptible timer.
An Emacs 31 session can repeatedly fail loading native code even when the
same library loads normally after a restart.  Retry that specific failure
using the installed bytecode, without changing global compilation settings."
  (when (autoloadp (symbol-function function))
    (condition-case err
        (require feature)
      (setting-constant
       (unless (equal err '(setting-constant nil))
         (signal (car err) (cdr err)))
       (let ((load-no-native t))
         (require feature))))))

;; Doom adds both providers to ordinary prose buffers.  Wait until the
;; corresponding modes are available so we don't start Yasnippet early.
(with-eval-after-load 'corfu
  (salih/org-typing--load-provider 'cape-elisp-block 'cape)
  (with-eval-after-load 'yasnippet
    (salih/org-typing--load-provider 'yasnippet-capf 'yasnippet-capf)))

(defun salih/org-typing-setup ()
  "Configure the current Org buffer, including one already open on reload."
  ;; lr-prog disables live org-lint.  Avoid starting an idle checker with
  ;; nothing to run.  Manual org-lint and explicit checker choices still work.
  (when (and (eq major-mode 'org-mode) (not (bound-and-true-p flycheck-checker)))
    (setq-local flycheck-global-modes nil)
    (when (and (bound-and-true-p global-flycheck-mode)
               (bound-and-true-p flycheck-mode))
      (flycheck-mode -1))))

(add-hook 'org-mode-hook #'salih/org-typing-setup 50)

(provide 'lr-org-typing)
;;; lr-org-typing.el ends here
