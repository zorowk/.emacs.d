;;; integration-tests.el --- Package and configuration integration tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Verify the ownership boundaries between completion packages and audit the
;; package declarations against the packages activated by the full init.

;;; Code:

(require 'test-helper)

(ert-deftest zoro-integration-editing-keys ()
  (dolist (binding '(("C-a" . crux-move-beginning-of-line)
                     ("C-k" . crux-smart-kill-line)
                     ("C--" . negative-argument)
                     ("C-x C-r" . crux-sudo-edit)
                     ("C-x C-l" . downcase-region)
                     ("C-c r" . crux-rename-file-and-buffer)
                     ("C-z d" . zoro-open-dashboard)))
    (should (eq (keymap-lookup global-map (car binding)) (cdr binding)))))

(ert-deftest zoro-integration-capture-targets-are-agenda-files ()
  (require 'org-capture)
  (dolist (entry '(("t" "gtd.org" "Personal")
                   ("w" "gtd.org" "Deepin")
                   ("n" "notes.org" "Quick notes")))
    (let* ((target (nth 3 (assoc (car entry) org-capture-templates)))
           (file (org-capture-expand-file (nth 1 target))))
      (should (equal file (expand-file-name (nth 1 entry) zoro-org-directory)))
      (should (member file org-agenda-files))
      (should (equal (nth 2 target) (nth 2 entry))))))

(ert-deftest zoro-integration-all-init-modules-load ()
  (dolist (feature '(init-const init-package init-ui init-core init-files
                     init-development init-search init-edit init-shell
                     init-dired init-buffer init-theme init-dashboard
                     init-complete init-templates init-gnuplot init-latex init-org init-hyperbole
                     init-reader init-erc init-llm init-gnus))
    (should (featurep feature))))

(ert-deftest zoro-integration-package-declarations-have-explicit-origin ()
  (dolist (form (zoro-test-use-package-forms))
    (should (or (memq :ensure (cddr form))
                (memq :vc (cddr form))))))

(ert-deftest zoro-integration-third-party-packages-are-installed ()
  (dolist (form (zoro-test-use-package-forms))
    (when (or (eq (plist-get (cddr form) :ensure) t)
              (memq :vc (cddr form)))
      (should (package-installed-p (cadr form))))))

(ert-deftest zoro-integration-builtins-are-not-replaced-by-archives ()
  (should-not package-install-upgrade-built-in)
  (dolist (form (zoro-test-use-package-forms))
    (when (and (null (plist-get (cddr form) :ensure))
               (not (memq :vc (cddr form))))
      (let ((package (cadr form)))
        (should (zoro-test-bundled-library-p package))))))

(ert-deftest zoro-integration-crux-is-pinned-to-melpa ()
  (should (equal (alist-get 'crux package-pinned-packages) "melpa")))

(ert-deftest zoro-integration-completion-roles-are-explicit ()
  (should (equal completion-styles '(orderless basic)))
  (dolist (category '(buffer project-file xref-location symbol-help))
    (should-not (assq category completion-category-defaults)))
  (should (equal (alist-get 'file completion-category-overrides)
                 '((styles partial-completion))))
  (should (equal (alist-get 'eglot-capf completion-category-overrides)
                 '((styles orderless basic))))
  (should (eq tab-always-indent 'complete))
  (should-not text-mode-ispell-word-completion))

(ert-deftest zoro-integration-corfu-yields-vertico-minibuffers ()
  (require 'corfu)
  (should (memq 'corfu-history savehist-additional-variables))
  (should-not corfu-preview-current)
  (should (equal corfu-popupinfo-delay '(1.0 . 0.5)))
  (should (functionp global-corfu-minibuffer))
  (let ((vertico--input t))
    (should-not (funcall global-corfu-minibuffer)))
  (let ((vertico--input nil)
        (mct--active nil))
    (should (funcall global-corfu-minibuffer))))

(ert-deftest zoro-integration-eglot-can-fall-through-to-cape ()
  (require 'eglot)
  (require 'cape)
  (should (memq #'cape-file
                (default-value 'completion-at-point-functions)))
  (should (advice-member-p #'cape-wrap-nonexclusive
                           #'eglot-completion-at-point)))

(ert-deftest zoro-integration-has-one-popup-completion-frontend ()
  (should-not (featurep 'company))
  (should-not (featurep 'auto-complete))
  (should-not (bound-and-true-p fido-mode))
  (should-not (bound-and-true-p fido-vertical-mode))
  (should-not (bound-and-true-p icomplete-mode)))

(ert-deftest zoro-integration-eglot-preserves-global-dabbrev-binding ()
  (require 'eglot)
  (should (eq (lookup-key global-map (kbd "M-/")) #'dabbrev-completion))
  (should-not (lookup-key eglot-mode-map (kbd "M-/")))
  (should (eq (lookup-key eglot-mode-map (kbd "C-c l i"))
              #'eglot-find-implementation)))

(ert-deftest zoro-integration-denote-search-key-has-single-declaration ()
  (with-temp-buffer
    (insert-file-contents (expand-file-name "elisp/init-org.el" zoro-test-root))
    (goto-char (point-min))
    (let ((count 0))
      (while (search-forward "\"C-c n g\"" nil t)
        (setq count (1+ count)))
      (should (= count 1)))))

(ert-deftest zoro-integration-crux-avoids-legacy-advice-and-duplicate-key ()
  (with-temp-buffer
    (insert-file-contents (expand-file-name "elisp/init-edit.el" zoro-test-root))
    (goto-char (point-min))
    (should-not (search-forward "crux-with-region-" nil t))
    (goto-char (point-min))
    (let ((count 0))
      (while (search-forward "crux-eval-and-replace" nil t)
        (setq count (1+ count)))
      (should (= count 1)))))

(ert-deftest zoro-integration-crux-uses-package-archive ()
  (let ((form (seq-find (lambda (candidate)
                          (eq (cadr candidate) 'crux))
                        (zoro-test-use-package-forms))))
    (should form)
    (should (eq (plist-get (cddr form) :ensure) t))
    (should-not (memq :vc (cddr form)))))

(ert-deftest zoro-integration-hyperbole-preserves-org-editing ()
  ;; HyWiki initialization must not open an Org buffer or trigger Org hooks.
  (let* ((org-mode-calls 0)
         (org-mode-hook (cons (lambda () (cl-incf org-mode-calls))
                              org-mode-hook)))
    (require 'hyperbole)
    (should (zerop org-mode-calls)))
  (should (eq hsys-org-enable-smart-keys 'buttons))
  (should hyperbole-mode)
  (should-not hywiki-mode)
  (should-not hywiki--org-heading-regexp)
  (should-not (memq #'hywiki-kill-buffer-hook kill-buffer-hook))
  (with-temp-buffer
    (org-mode)
    (insert "* Existing heading")
    (let (org-fallback-called)
      (cl-letf (((symbol-function 'org-meta-return)
                 (lambda (&rest _args)
                   (interactive)
                   (setq org-fallback-called t))))
        (call-interactively (key-binding (kbd "M-RET"))))
      (should org-fallback-called))))

(ert-deftest zoro-integration-hyperbole-and-search-avoid-key-collisions ()
  (require 'hyperbole)
  (require 'vertico)
  (require 'consult)
  (require 'org)
  (require 'magit)
  (should (eq (lookup-key hyperbole-mode-map (kbd "C-<return>")) #'hkey-either))
  (should (eq (lookup-key hyperbole-mode-map (kbd "C-RET")) #'hkey-either))
  (should-not (lookup-key hyperbole-mode-map (kbd "M-RET")))
  (should-not (lookup-key hyperbole-mode-map (kbd "M-<return>")))
  (should-not (lookup-key hyperbole-mode-map (kbd "C-c RET")))
  (should-not (lookup-key hyperbole-mode-map (kbd "C-c .")))
  (should-not (lookup-key hyperbole-mode-map (kbd "C-c /")))
  (with-temp-buffer
    (org-mode)
    (should (eq (key-binding (kbd "M-RET")) #'org-meta-return))
    (should (eq (key-binding (kbd "C-c .")) #'org-timestamp))
    (should (eq (key-binding (kbd "C-c /")) #'org-sparse-tree)))
  (with-temp-buffer
    (emacs-lisp-mode)
    (should (eq (key-binding (kbd "C-c RET")) #'crux-smart-open-line)))
  (with-temp-buffer
    (magit-status-mode)
    (should (eq (key-binding (kbd "M-RET")) #'magit-diff-visit-file-other-window)))
  (should (eq (lookup-key vertico-map (kbd "M-RET")) #'vertico-exit-input))
  (should (eq (lookup-key vertico-map (kbd "TAB")) #'vertico-insert))
  (should-not (lookup-key vertico-map (kbd "?")))
  (should (eq (lookup-key vertico-map (kbd "RET")) #'vertico-directory-enter))
  (should (eq (key-binding (kbd "C-x b")) #'consult-buffer))
  (should (eq (key-binding (kbd "C-x p b")) #'consult-project-buffer))
  (should (eq (key-binding (kbd "M-g g")) #'consult-goto-line))
  (should (eq (key-binding (kbd "M-g M-g")) #'consult-goto-line))
  (should (eq (key-binding (kbd "M-g i")) #'consult-imenu))
  (should (eq (key-binding (kbd "M-y")) #'consult-yank-pop))
  (should (bound-and-true-p editorconfig-mode))
  (should-not (memq #'editorconfig-mode prog-mode-hook)))

(ert-deftest zoro-integration-hyperbole-data-stays-in-emacs-directory ()
  (should (equal hbmap:dir-user
                 (expand-file-name "hyperbole/" user-emacs-directory)))
  (should (equal hbmap:dir-filename
                 (expand-file-name "HBMAP" hbmap:dir-user))))

(ert-deftest zoro-integration-org-and-agent-shell-without-agenda-facade ()
  (require 'hyperbole)
  (require 'org-agenda)
  (require 'agent-shell)
  (with-temp-buffer
    (org-mode)
    (should (eq (key-binding (kbd "C-z a")) #'agent-shell)))
  (with-temp-buffer
    (org-agenda-mode)
    (should (eq (key-binding (kbd "C-z a")) #'agent-shell)))
  (should (eq agent-shell-dot-subdir-function #'agent-shell--dot-subdir-in-repo))
  (dolist (feature '(agent-shell-org-tasks emacs-gtd-assistant emacs-gtd-project
                     agenda-workspace))
    (should-not (featurep feature))))

(ert-deftest zoro-integration-agenda-workspace-runner-wiring ()
  (skip-unless (zoro-test-skill-file-readable-p
                "agenda-workspace/scripts/agenda-workspace-runner.el"))
  (require 'org-agenda)
  (should (featurep 'agenda-workspace-runner))
  (should (memq #'agenda-workspace-runner-sync-state org-after-todo-state-change-hook))
  (should (= 1 (seq-count
                (lambda (construct)
                  (equal construct (list :eval '(agenda-workspace-runner-mode-line))))
                global-mode-string)))
  (with-temp-buffer
    (org-agenda-mode)
    (should (eq (key-binding (kbd "K")) #'agenda-workspace-runner-cancel-at-point))
    (should (eq (key-binding (kbd "W"))
                #'agenda-workspace-runner-start-at-point))
    (should (eq (key-binding (kbd "C-c C-j"))
                #'agenda-workspace-runner-open-session))
    (should (eq (key-binding (kbd "C-c C-r"))
                #'agenda-workspace-runner-answer-at-point))
    (should (eq (key-binding (kbd "C-z a")) #'agent-shell))))

(ert-deftest zoro-integration-org-agenda-workspace-state-machine ()
  (require 'org)
  (should (equal org-todo-keywords
                 '((sequence "TODO(t)" "WORKING(w)" "DECIDING(x)"
                             "REVIEW(r)" "|" "DONE(d)" "CANCELLED(c@/!)"))))
  (with-temp-buffer
    (org-mode)
    (should (equal org-todo-keywords-1
                   '("TODO" "WORKING" "DECIDING" "REVIEW"
                     "DONE" "CANCELLED"))))
  (should (equal org-clock-in-switch-to-state "WORKING"))
  (dolist (state '("TODO" "WORKING" "DECIDING" "REVIEW" "DONE" "CANCELLED"))
    (should (assoc state org-todo-keyword-faces))))

(ert-deftest zoro-integration-agent-code-context ()
  (skip-unless (zoro-test-skill-file-readable-p
                "emacs-code-navigator/scripts/agent-shell-code-context.el"))
  (require 'agent-shell)
  (should (memq #'emacs-code-navigator-agent-shell-context agent-shell-context-sources)))

(ert-deftest zoro-integration-recentf-excludes-internal-dirs-only ()
  (require 'recentf)
  (should-not (seq-some (lambda (re) (string-match-p re "/tmp/project/src/cache.c"))
                        recentf-exclude))
  (should-not (seq-some (lambda (re) (string-match-p re "/tmp/project/url_parser.py"))
                        recentf-exclude))
  (should (seq-some (lambda (re) (string-match-p re "/home/zoro/.cache/foo"))
                    recentf-exclude))
  (should (seq-some (lambda (re) (string-match-p re "/home/zoro/.emacs.d/url/cookies"))
                    recentf-exclude)))

(ert-deftest zoro-integration-selected-packages-and-popper-ownership ()
  (should-not (package--removable-packages))
  (should-not (member "\\*Dictionary\\*" popper-reference-buffers))
  (should-not (memq 'dictionary-mode popper-reference-buffers)))

(provide 'integration-tests)
;;; integration-tests.el ends here
