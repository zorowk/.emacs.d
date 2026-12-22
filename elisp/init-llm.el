;;; init-llm.el --- Agent Shell configuration -*- lexical-binding: t -*-

;; Author: Mingde (Matthew) Zeng
;; Maintainer: zorowk
;; Copyright (C) 2019 Mingde (Matthew) Zeng
;; Copyright (C) 2026 zorowk
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Configure Agent Shell and its preferred agent.

;;; Code:

(declare-function agent-shell-cwd "agent-shell-project" ())
(autoload 'agent-shell-omp-make-agent-config "agent-shell-omp" nil t)
(autoload 'agent-shell-openai-make-codex-config "agent-shell-openai" nil t)

(defvar zoro-skill-directories
  '("~/.gemini/config/skills/" "~/Documents/skills/")
  "Directories searched in order for optional local AI skills.")

(declare-function agenda-workspace-runner-enable "agenda-workspace-runner"
                  ())
(defvar zoro-agenda-workspace-integration-loading nil
  "Non-nil while loading the optional agenda-workspace runner.")

(defun zoro-enable-agenda-workspace-integration ()
  "Load the optional agenda-workspace runner on first Org, Agenda, or Agent Shell use."
  (unless (or zoro-agenda-workspace-integration-loading
              (and (featurep 'agenda-workspace-runner)
                   (bound-and-true-p agenda-workspace-runner--enabled)))
    (let ((zoro-agenda-workspace-integration-loading t))
      (catch 'loaded
        (dolist (directory zoro-skill-directories)
          (let ((runner (expand-file-name
                         "agenda-workspace/scripts/agenda-workspace-runner.el"
                         directory)))
            (when (file-readable-p runner)
              (condition-case err
                  (progn
                    (load runner t t)
                    (when (fboundp 'agenda-workspace-runner-enable)
                      (agenda-workspace-runner-enable)
                      (throw 'loaded t)))
                (error
                 (message "Failed to load agenda-workspace runner from %s: %s"
                          runner (error-message-string err)))))))))))

(add-hook 'org-mode-hook #'zoro-enable-agenda-workspace-integration)
(with-eval-after-load 'org-agenda
  (zoro-enable-agenda-workspace-integration))

(defun zoro-agent-shell-filter-project-sessions (choices)
  "Keep built-in choices and sessions matching the current project root."
  (let ((project-dir (file-truename (directory-file-name (agent-shell-cwd)))))
    (seq-filter
     (lambda (choice)
       (let ((token (cdr choice)))
         (or (keywordp token)
             (let ((session-cwd (alist-get 'cwd token)))
               (and (stringp session-cwd)
                    (equal (file-truename (directory-file-name session-cwd))
                           project-dir))))))
     choices)))

(use-package agent-shell
  :ensure t
  :defer t
  :bind (("C-z a" . agent-shell))
  :init
  (setq agent-shell-preferred-agent-config
        (if (executable-find "omp")
            'omp
          '(preselect . antigravity)))
  :custom
  (agent-shell-header-style 'text)
  (agent-shell-agent-configs
   (append '(agent-shell-antigravity-make-agent-config)
           (when (executable-find "omp")
             '(agent-shell-omp-make-agent-config))
           (when (executable-find "codex")
             '(agent-shell-openai-make-codex-config))))
  (agent-shell-session-restore-verbosity 'first-last)
  (agent-shell-session-choices-function 'zoro-agent-shell-filter-project-sessions)
  (agent-shell-busy-indicator-frames "")
  (agent-shell-inhibit-system-sleep nil)
  (agent-shell-file-display-action
   '((display-buffer-reuse-window
      display-buffer-use-some-window
      display-buffer-pop-up-window)
     (inhibit-same-window . t)))
  :config
  (setq agent-shell-permission-responder-function
        'agent-shell-permission-allow-always))

(with-eval-after-load 'agent-shell
  (zoro-enable-agenda-workspace-integration)
  (dolist (extension
           '(("emacs-code-navigator/scripts/agent-shell-code-context.el"
              . emacs-code-navigator-agent-shell-enable)))
    (catch 'loaded
      (dolist (dir zoro-skill-directories)
        (when (load (expand-file-name (car extension) dir) t t)
          (funcall (cdr extension))
          (throw 'loaded t))))))

(provide 'init-llm)
;;; init-llm.el ends here
