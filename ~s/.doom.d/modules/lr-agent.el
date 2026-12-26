;;; lr-agent.el --- Claude Code and Codex in Emacs -*- lexical-binding: t; -*-
;;
;; agent-shell drives Claude Code from an Emacs comint buffer through the
;; Agent Client Protocol (ACP).  It spawns the Homebrew-installed
;; `claude-agent-acp' bridge, which has a `#!/usr/bin/env node' shebang and in
;; turn talks to Claude Code using the same login/subscription as the `claude'
;; CLI.
;;
;; Emacs.app launches from Finder/Dock, so it does NOT inherit the shell PATH:
;; /opt/homebrew/bin is absent from `exec-path' (this is also why
;; `magit-git-executable' is hardcoded in config.el).  Without a fix the bridge
;; can't be found, and even when found its `env node' shebang would fail.  We
;; prepend Homebrew's bin to both `exec-path' (so Emacs finds the bridge) and
;; the PATH env var (so the spawned bridge finds `node' and `claude').

(let ((brew-bin "/opt/homebrew/bin"))
  (add-to-list 'exec-path brew-bin)
  (let ((path (or (getenv "PATH") "")))
    (unless (member brew-bin (split-string path path-separator))
      (setenv "PATH" (concat brew-bin path-separator path)))))

(use-package agent-shell
  :defer t
  :commands (agent-shell agent-shell-anthropic-start-claude-code)
  :init
  ;; SPC o c -> start a Claude Code session in the current project.
  ;; Bind it as a plain "o c" key-sequence, NOT via (:prefix ("o" . "open") ...):
  ;; that prefix form recreates the whole SPC o keymap, wiping the o-bindings
  ;; other modules (lr-editor's agenda keys) already put there.
  (map! :leader
        :desc "Claude Code (agent-shell)" "o c"
        #'agent-shell-anthropic-start-claude-code)
  :config
  ;; Authenticate with the Claude Code login/subscription (same credentials as
  ;; the `claude' CLI), not a separate ANTHROPIC_API_KEY.
  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t))
  ;; Launch the ACP bridge by absolute path - belt-and-suspenders alongside the
  ;; exec-path fix above, in case exec-path is ever reset.
  (setq agent-shell-anthropic-claude-acp-command
        '("/opt/homebrew/bin/claude-agent-acp")))

;; Keep the local build usable before the next Doom sync.
(let ((dir (expand-file-name "codex-sidebar/" doom-local-dir)))
  (when (file-directory-p dir)
    (add-to-list 'load-path dir t)))

(defun salih/codex-terminal-setup ()
  "Use Escape for Evil normal state only in Codex Ghostel buffers."
  (when (and (derived-mode-p 'ghostel-mode) (bound-and-true-p evil-ghostel-mode))
    ;; C-c C-r can still switch Escape routing for the current terminal.
    (evil-ghostel-toggle-send-escape 3)))

(use-package codex-sidebar
  :commands (codex-sidebar-open codex-sidebar-toggle codex-sidebar-search)
  :init
  ;; Command is Meta here. Keep M-k as kill-sentence when editing text.
  (when (eq system-type 'darwin)
    (map! :n "M-k" #'codex-sidebar-search))
  (map! :leader
        :desc "Codex threads" "o C" #'codex-sidebar-toggle
        :desc "Find Codex thread" "o /" #'codex-sidebar-search)
  :config
  (setq codex-sidebar-executable "/opt/homebrew/bin/codex"
        codex-sidebar-terminal-backend 'ghostel
        codex-sidebar-notify-function #'codex-sidebar-notify
        codex-sidebar-notification-details t
        codex-sidebar-notification-app (expand-file-name "~/Applications/Codex Sidebar.app")
        codex-sidebar-state-file (expand-file-name "codex-sidebar-state.eld" doom-data-dir)
        codex-sidebar-project-open-hook nil)
  ;; Keep SSH destinations outside the shared Doom configuration.
  (load (expand-file-name "codex-sidebar-remotes.el" doom-local-dir) t t t)
  (when (eq system-type 'darwin)
    (let ((helper (expand-file-name "codex-sidebar/codex-sidebar-caps-lock" doom-local-dir)))
      (when (file-executable-p helper)
        (setq codex-sidebar-caps-lock-program helper)
        (codex-sidebar-caps-lock-mode 1))))
  ;; Command sends Meta on this Mac.  Let Doom's workspace keys win
  ;; over Ghostel's Meta handling while C-c 1…9 stay on chat tabs.
  (dotimes (digit 10)
    (let* ((key (kbd (format "M-%d" digit)))
           (command (global-key-binding key)))
      (when (and (symbolp command)
                 (string-prefix-p "+workspace/switch-to-" (symbol-name command)))
        (define-key codex-sidebar-terminal-mode-map key command))))

  (add-hook 'codex-sidebar-terminal-hook #'salih/codex-terminal-setup)
  (add-hook 'codex-sidebar-mode-hook #'hl-line-mode))

(provide 'lr-agent)
;;; lr-agent.el ends here
