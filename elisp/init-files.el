;;; init-files.el --- File persistence and save behavior -*- lexical-binding: t -*-

;; Author: Mingde (Matthew) Zeng
;; Maintainer: zorowk
;; Copyright (C) 2019 Mingde (Matthew) Zeng
;; Copyright (C) 2026 zorowk
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Configure file history, backups, locking, file modes, and save hooks.

;;; Code:

;; Emacs 32 owns the standard Markdown associations and grammar fallback.
;; Extend that same dispatch to less common suffixes.
(dolist (suffix '("mkd" "mdown" "mkdn" "mdwn" "Rmd"))
  (add-to-list 'auto-mode-alist
               (cons (concat "\\." suffix "\\'")
                     #'markdown-ts-mode-maybe)))

(use-package recentf
  :ensure nil
  :commands recentf-open-files
  :hook (after-init . recentf-mode)
  :custom
  (recentf-auto-cleanup "05:00am")
  (recentf-autosave-interval 300)
  (recentf-show-messages nil)
  (recentf-max-saved-items 200)
  (recentf-exclude `(,(regexp-quote
                       (file-name-as-directory
                        (expand-file-name package-user-dir)))
                     "/\\.cache/"
                     "/\\.cask/"
                     "/\\.elfeed/"
                     "/elfeed/"
                     "/eln-cache/"
                     "/bookmarks\\(\\.eld\\)?\\'"
                     "/ido\\.last\\'"
                     "/persp-confs/"
                     "/recentf\\(\\.eld\\)?\\'"
                     "/url/"
                     "/COMMIT_EDITMSG\\'")))

(use-package autorevert
  :ensure nil
  :hook (after-init . global-auto-revert-mode)
  :custom
  (global-auto-revert-non-file-buffers t)
  (auto-revert-verbose nil)
  (auto-revert-interval 3))

(setopt save-place-autosave-interval 300)
(save-place-mode 1)

;; Keep recovery files across reboots without cluttering source directories.
(let ((backup-directory (expand-file-name ".backup/" user-emacs-directory))
      (auto-save-directory (expand-file-name ".auto-save/" user-emacs-directory)))
  (make-directory backup-directory t)
  (make-directory auto-save-directory t)
  (setq backup-directory-alist `((".*" . ,backup-directory))
        auto-save-file-name-transforms `((".*" ,auto-save-directory t))
        backup-by-copying t))
(setopt remote-file-name-inhibit-locks t
        remote-file-name-inhibit-auto-save-visited t)

(setq require-final-newline t
      large-file-warning-threshold 100000000)

(dolist (entry '(("\\.in\\'" . text-mode)
                 ("\\.out\\'" . text-mode)
                 ("\\.args\\'" . text-mode)
                 ("\\.bb\\'" . shell-script-mode)
                 ("\\.bbclass\\'" . shell-script-mode)))
  (add-to-list 'auto-mode-alist entry))

(add-hook 'after-save-hook
          #'executable-make-buffer-file-executable-if-script-p)

(defun zoro-recenter-after-restoring-place ()
  "Recenter after restoring point in a displayed file buffer."
  (when buffer-file-name
    (ignore-errors (recenter))))

(add-hook 'save-place-after-find-file-hook
          #'zoro-recenter-after-restoring-place)

(provide 'init-files)
;;; init-files.el ends here
