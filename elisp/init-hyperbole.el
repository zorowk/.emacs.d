;;; init-hyperbole.el --- Configure Hyperbole implicit links -*- lexical-binding: t -*-

;; Author: zorowk
;; Copyright (C) 2026 zorowk
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Enable implicit links and keep button data with this Emacs configuration.

;;; Code:

(declare-function hkey-either "hmouse-drv" (&optional arg))
(declare-function hywiki-init "hywiki" ())
(defvar hyperbole-mode-map)

(use-package hyperbole
  :ensure t
  :defer 2
  :bind (("C-z h" . hyperbole))
  :init
  ;; Hyperbole requires hywiki.el even when its mode is disabled.  Suppress
  ;; its separate initialization, which opens a temporary Org buffer and
  ;; scans the wiki directory, while retaining Hyperbole's other features.
  (advice-add 'hywiki-init :override #'ignore)
  ;; Link recognition also probes HyWiki while its mode is off.  These
  ;; page helpers create `hywiki-directory' even for a failed lookup.
  ;; Disable them before Hyperbole loads since HyWiki is unused here.
  (dolist (function '(hywiki-get-existing-page-file
                      hywiki-get-page-file
                      hywiki-get-page-files))
    (advice-add function :override #'ignore))
  (setq hsys-org-enable-smart-keys 'buttons
        hywiki-default-mode nil
        hbmap:dir-user (expand-file-name "hyperbole/" user-emacs-directory)
        hbmap:dir-filename (expand-file-name "HBMAP" hbmap:dir-user))
  :config
  (remove-hook 'after-init-hook #'hywiki-init)
  (hywiki-mode 0)
  (hyperbole-mode 1)
  ;; Keep Hyperbole's minor-mode map from shadowing Vertico, Magit, Org, and Crux.
  (dolist (key '("M-RET" "M-<return>" "ESC RET" "ESC <return>"
                 "C-c RET" "C-c ." "C-c /"))
    (keymap-unset hyperbole-mode-map key t))
  (keymap-set hyperbole-mode-map "C-<return>" #'hkey-either)
  (keymap-set hyperbole-mode-map "C-RET" #'hkey-either))

(provide 'init-hyperbole)
;;; init-hyperbole.el ends here
