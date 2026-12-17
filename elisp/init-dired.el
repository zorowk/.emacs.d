;;; init-dired.el --- Directory editor configuration -*- lexical-binding: t -*-

;; Author: Mingde (Matthew) Zeng
;; Maintainer: zorowk
;; Copyright (C) 2019 Mingde (Matthew) Zeng
;; Copyright (C) 2026 zorowk
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Configure built-in Dired navigation and file operations.

;;; Code:

(use-package dired
  :ensure nil
  :bind
  (("C-x C-j" . dired-jump))
  :custom
  (dired-listing-switches
   (if (eq system-type 'gnu/linux)
       "-lah --group-directories-first"
     "-lah"))
  ;; Keep long names readable and movement on file lines.
  (dired-filename-display-length 'window)
  (dired-movement-style 'bounded-files)
  ;; Search file names when point is on one, otherwise search all text.
  (dired-isearch-filenames 'dwim)
  ;; Offer to create missing destination directories when copying or moving.
  (dired-create-destination-dirs 'ask)
  (dired-create-destination-dirs-on-trailing-dirsep t)
  ;; Copy directories recursively.
  (dired-recursive-copies 'always)
  ;; Allow dragging files from Dired to other graphical applications.
  (dired-mouse-drag-files t)
  ;; Quickly copy/move file in Dired
  (dired-dwim-target t)
  ;; Reuse directory buffers while preserving Dired when opening a file.
  (dired-kill-when-opening-new-dired-buffer t)
  ;; Move files to trash when deleting
  (delete-by-moving-to-trash t))

(provide 'init-dired)
;;; init-dired.el ends here
