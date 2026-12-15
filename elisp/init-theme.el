;;; init-theme.el --- Visual interface helpers -*- lexical-binding: t -*-

;; Author: Mingde (Matthew) Zeng
;; Maintainer: zorowk
;; Copyright (C) 2019 Mingde (Matthew) Zeng
;; Copyright (C) 2026 zorowk
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Configure padding, visual feedback, popup windows, and reading width.

;;; Code:

;; SpaciousPadding
(use-package spacious-padding
  :ensure t
  :config
  (setopt spacious-padding-widths
          '( :internal-border-width 15
             :header-line-width 4
             :mode-line-width 4
             :tab-width 4
             :right-divider-width 12
             :scroll-bar-width 0))

  ;; Keep frame hairlines quiet and neutral instead of using alert colors.
  (setopt spacious-padding-subtle-frame-lines
          '( :mode-line-active spacious-padding-line-active
             :mode-line-inactive spacious-padding-line-inactive
             :header-line-active spacious-padding-line-active
             :header-line-inactive spacious-padding-line-inactive))
  (spacious-padding-mode))

(setq-default line-spacing '(0.10 . 0.15))

;; Pulsar
(use-package pulsar
  :ensure t
  :config
  (setq pulsar-delay 0.055)
  (setq pulsar-iterations 4)
  (setq pulsar-face 'pulsar-generic)
  (setq pulsar-region-face 'pulsar-generic)
  (setq pulsar-highlight-face 'pulsar-generic)
  (unless noninteractive
    (pulsar-global-mode 1)))

(defconst zoro-popper-hidden-buffers
  '("^\\*Warnings\\*$"
    "^\\*Compile-Log\\*$"
    "^\\*Async-native-compile-log\\*$"
    "^\\*Messages\\*$"
    "\\*Detached Shell Command\\*")
  "Popup buffer patterns hidden by default in Popper.")

(defconst zoro-popper-passive-buffers
  '("^\\*eldoc\\*$"
    "^\\*TeX errors\\*$"
    "\\*Shell Command Output\\*"
    "\\*Async Shell Command\\*"
    "[Oo]utput\\*"
    TeX-special-mode
    messages-buffer-mode
    compilation-mode)
  "Background popup buffer patterns shown without stealing focus.")

(use-package popper
  :ensure t
  :demand t
  :bind (("C-`"   . popper-toggle)
         ("M-`"   . popper-cycle)
         ("C-M-`" . popper-toggle-type))
  :init
  (setq popper-reference-buffers
        (append
         ;; Background diagnostics and output: show without selecting.
         (mapcar (lambda (pattern) (cons pattern 'hide))
                 zoro-popper-hidden-buffers)
         zoro-popper-passive-buffers
         ;; Interactive results, help, debuggers and REPLs: select on display.
         '("^\\*Backtrace\\*"
           "^\\*Apropos"
           "^\\*Occur\\*"
           "^\\*xref\\*"
           "^\\*Flymake diagnostics"
           "^\\*Embark Collect \\(Live\\|Completions\\)\\*"
           "^Calc:"
           "^\\*ielm\\*"
           "^\\*TeX Help\\*"
           "\\*Completions\\*"
           help-mode
           inferior-python-mode)))
  (setq popper-group-function #'popper-group-by-directory)
  (setq popper-window-height 0.33)
  :config
  (unless noninteractive
    (popper-mode 1)
    (popper-echo-mode 1))
  ;; Keep background output from taking focus or redirecting process filters.
  ;; Interactive popups retain Popper's default selecting display action.
  (add-to-list 'display-buffer-alist
               `((or . ,(mapcar (lambda (entry)
                                  (if (symbolp entry)
                                      `(derived-mode . ,entry)
                                    entry))
                                (append zoro-popper-hidden-buffers
                                        zoro-popper-passive-buffers)))
                 (popper-display-popup-at-bottom))))


(use-package olivetti
  :ensure t
  :hook
  ((nov-mode
    . (lambda ()
        (visual-line-mode 1)
        (setq-local olivetti-body-width 80)
        (setq-local line-spacing 0.2)
        (olivetti-mode 1)))
   ((eww-mode elfeed-show-mode)
    . (lambda ()
        (setq-local olivetti-body-width 82)
        (setq-local line-spacing 0.15)
        (olivetti-mode 1)))
   ((Info-mode elpher-mode)
    . (lambda ()
        (setq-local olivetti-body-width 72)
        (olivetti-mode 1)))))

(provide 'init-theme)
;;; init-theme.el ends here
