;;; init-latex.el --- LaTeX editing tools -*- lexical-binding: t -*-

;; Author: Mingde (Matthew) Zeng
;; Maintainer: zorowk
;; Copyright (C) 2019 Mingde (Matthew) Zeng
;; Copyright (C) 2026 zorowk
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Configure AUCTeX, RefTeX, PDF synchronization, and CDLaTeX.

;;; Code:

(use-package auctex
  :ensure t
  :defer t
  :custom
  (TeX-auto-save t)
  (TeX-parse-self t)
  (TeX-master nil)
  (TeX-PDF-mode t)
  (TeX-source-correlate-method 'synctex)
  (TeX-source-correlate-start-server t)
  :config
  (add-hook 'TeX-after-compilation-finished-functions
            #'TeX-revert-document-buffer))

(use-package reftex
  :ensure nil
  :custom (reftex-plug-into-AUCTeX t)
  :hook (LaTeX-mode . turn-on-reftex)
  :config (reftex-isearch-minor-mode 1))

(use-package cdlatex
  :ensure t
  :defer t
  :hook (org-mode . org-cdlatex-mode))

(provide 'init-latex)
;;; init-latex.el ends here
