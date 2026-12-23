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

(defvar zoro-skill-directories
  '("~/.gemini/config/skills/" "~/Documents/skills/")
  "Directories searched in order for optional local AI skills.")

(declare-function skill-emacs-enable "skill-emacs" (directories))

(when-let* ((entry (locate-file "common/scripts/skill-emacs.el" zoro-skill-directories)))
  (condition-case err
      (progn
        (require 'skill-emacs entry)
        (skill-emacs-enable zoro-skill-directories))
    (error (message "Cannot enable local skills: %s" (error-message-string err)))))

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
  (setq agent-shell-preferred-agent-config '(preselect . omp))
  :custom
  (agent-shell-header-style 'text)
  (agent-shell-agent-configs
   '(agent-shell-omp-make-agent-config
     agent-shell-openai-make-codex-config
     agent-shell-antigravity-make-agent-config))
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

(provide 'init-llm)
;;; init-llm.el ends here
