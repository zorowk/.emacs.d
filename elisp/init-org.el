;;; init-org.el --- Org and Denote workflows -*- lexical-binding: t -*-

;; Author: Mingde (Matthew) Zeng
;; Maintainer: zorowk
;; Copyright (C) 2019 Mingde (Matthew) Zeng
;; Copyright (C) 2026 zorowk
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Configure Org workflows, export, capture, Babel, and Denote notes.

;;; Code:

(require 'init-const)

(defvar org-latex-packages-alist)
(defvar org-latex-src-block-backend)

(defun zoro-org-decide-line-range (file begin end)
  "Return an Org :lines range in FILE delimited by BEGIN and END.

BEGIN and END are optional regexps.  The matching delimiter lines are
excluded: Org treats the first line as inclusive and the second as exclusive.
An omitted delimiter produces an open range such as `-20' or `10-'."
  (let ((first-line "")
        (last-line ""))
    (save-match-data
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (when begin
          (re-search-forward begin)
          (setq first-line
                (1+ (line-number-at-pos (match-beginning 0)))))
        (when end
          (re-search-forward end)
          (setq last-line
                (line-number-at-pos (match-beginning 0))))
        (format "%s-%s" first-line last-line)))))

(defun zoro-org-update-include-ranges ()
  "Update :lines on #+INCLUDE directives carrying :range-* markers.

The nonstandard :range-begin and :range-end parameters contain regexps matched
against the included file.  They are converted to the numeric range understood
by Org before the current buffer is saved."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward
            "^\\s-*#\\+INCLUDE: *\"\\([^\"]+\\)\".*:range-\\(begin\\|end\\)"
            nil t)
      (let* ((file (expand-file-name (match-string-no-properties 1)))
             lines begin end)
        (forward-line 0)
        (when (looking-at "^.*:range-begin *\"\\([^\"]+\\)\"")
          (setq begin (match-string-no-properties 1)))
        (when (looking-at "^.*:range-end *\"\\([^\"]+\\)\"")
          (setq end (match-string-no-properties 1)))
        (setq lines (zoro-org-decide-line-range file begin end))
        (when lines
          (if (looking-at ".*:lines *\"\\([-0-9]+\\)\"")
              (replace-match lines :fixedcase :literal nil 1)
            (goto-char (line-end-position))
            (insert " :lines \"" lines "\"")))))))

(defun zoro-org-enable-include-range-updates ()
  "Update marked Org INCLUDE ranges whenever this buffer is saved."
  (add-hook 'before-save-hook #'zoro-org-update-include-ranges nil t))

(defun zoro-org-export-toggle-syntax-highlight ()
  "Toggle Org LaTeX syntax highlighting between `minted' and `listings' locally."
  (interactive)
  (let ((minted-entry '("newfloat" "minted")))
    (if (eq org-latex-src-block-backend 'minted)
        (progn
          (setq-local org-latex-src-block-backend 'listings)
          (setq-local org-latex-packages-alist
                      (remove minted-entry org-latex-packages-alist))
          (message "Org LaTeX syntax highlighting: listings"))
      (setq-local org-latex-src-block-backend 'minted)
      (setq-local org-latex-packages-alist
                  (if (member minted-entry org-latex-packages-alist)
                      org-latex-packages-alist
                    (cons minted-entry org-latex-packages-alist)))
      (message "Org LaTeX syntax highlighting: minted"))))

(defun zoro-org-table-insert-vertical-hline ()
  "Insert a LaTeX table alignment attribute with vertical rules."
  (interactive)
  (insert "#+attr_latex: :align |c|c|c|"))

;; Native Calendar and Diary
(require 'calendar)
(calendar-set-date-style 'iso)
(setq diary-file (expand-file-name "diary" zoro-org-directory)
      diary-comment-start ";;"
      calendar-mark-diary-entries-flag t
      org-agenda-include-diary t)
(add-to-list 'auto-mode-alist '("\\.diary\\'" . diary-mode))

(defun zoro-diary-newline ()
  "Continue an event list, or return to column zero on an empty line."
  (interactive)
  (if (and (eolp) (save-excursion (back-to-indentation) (eolp)))
      (progn (delete-horizontal-space) (newline))
    (newline)
    (when (save-excursion
            (forward-line -1)
            (looking-at-p (rx (or blank (seq (= 4 digit) (any "-/") (+ digit)
                                             (any "-/") (+ digit) (* blank) eol)))))
      (indent-to 4))))

(with-eval-after-load 'diary-lib
  (keymap-set diary-mode-map "RET" #'zoro-diary-newline))

(declare-function zoro-align-to "init-ui" (position))
(defvar org-agenda-prefix-format)
(defvar org-agenda-time-grid)
(defvar org-tag-group-re)

(defun zoro-org-agenda-align-columns ()
  "Align states, titles and tags on marked daily agenda rows."
  (save-excursion
    (save-match-data
      (with-silent-modifications
        (goto-char (point-min))
        (while (text-property-search-forward 'zoro-agenda-gap)
          (let* ((gap (1- (point)))
                 (state (org-get-at-bol 'todo-state))
                 (category (org-get-at-bol 'org-category))
                 (stop (text-property-any (pos-bol) gap 'zoro-category-end t)))
            (when (and stop (stringp category) (>= (- stop (length category)) (pos-bol)))
              (add-face-text-property (- stop (length category)) stop 'shadow))
            (if (and (stringp state) (looking-at (concat (regexp-quote state) "\\([ \t]+\\)")))
                (put-text-property (match-beginning 1) (match-end 1)
                                   'display '(space :align-to 48))
              (put-text-property gap (point) 'display '(space :align-to 48)))
            (when (re-search-forward org-tag-group-re (pos-eol) t)
              (add-face-text-property (match-beginning 1) (match-end 1) 'shadow)
              (goto-char (match-beginning 1))
              (let ((tags (point)))
                (skip-chars-backward " \t" (1+ gap))
                (put-text-property (point) tags 'display '(space :align-to 72))))
            (forward-line 1)))))))

(with-eval-after-load 'org-agenda
  ;; Drop the filler after single times, keeping the grid lines.
  (setq org-agenda-time-grid (copy-sequence org-agenda-time-grid))
  (setf (nth 2 org-agenda-time-grid) "")
  ;; Keep the normal prefix in terminals and in non-calendar views.
  (when (and (display-graphic-p) (listp org-agenda-prefix-format))
    (setf (alist-get 'agenda org-agenda-prefix-format)
          (concat " %i %c" (propertize (zoro-align-to 16) 'zoro-category-end t)
                  "%?t%s"
                  (propertize (zoro-align-to 32) 'zoro-agenda-gap t)))
    (add-hook 'org-agenda-finalize-hook #'zoro-org-agenda-align-columns)))

(use-package org
  :ensure nil
  :defer t
  :bind (("C-c C-l" . org-store-link)
         ("C-c C-i" . org-insert-link)
         ("C-c a" . org-agenda)
         ("C-c c" . org-capture))
  :hook (org-mode . zoro-org-enable-include-range-updates)
  :init
  (setq org-directory zoro-org-directory)
  :custom
  (org-log-done 'time)
  (calendar-latitude 30.5928) ;; Used by `sunrise-sunset' and `org-agenda'.
  (calendar-longitude 114.3052)
  (org-export-backends (quote (ascii html icalendar latex md odt)))
  (org-use-speed-commands t)
  (org-latex-listings-options '(("breaklines" "true")))
  (org-latex-src-block-backend 'listings)
  (org-hide-leading-stars t)
  (org-fontify-whole-heading-line t)
  (org-deadline-warning-days 7)
  (org-agenda-window-setup 'other-window)
  (org-habit-graph-column 80)
  (org-duration-format 'h:mm) ;; show hours at max, not days
  (org-agenda-compact-blocks t)
  (org-agenda-span 'day)
  (org-agenda-start-day "-0d")
  (org-agenda-start-on-weekday nil)
  (org-latex-pdf-process
    (let
      ((cmd (concat "%latex -shell-escape -interaction nonstopmode"
            " -output-directory %o %f")))
      (list cmd
        "cd %o; if test -r %b.idx; then makeindex %b.idx; fi"
        "cd %o; bibtex %b"
        cmd
        cmd)))
  ;; Let Org remove only compilation artifacts, retaining source and logs.
  (org-latex-remove-logfiles t)
  (org-latex-logfiles-extensions
   '("aux" "bcf" "fdb_latexmk" "fls" "figlist" "idx" "nav" "out"
     "ptc" "run.xml" "snm" "toc" "vrb" "xdv"))
  (org-latex-compiler "lualatex")
  (org-preview-latex-default-process 'xelatex)
  :config
  (add-to-list 'org-latex-packages-alist '("" "listings"))
  (require 'org-tempo)

  ;; config stuck project
  (setq org-stuck-projects
        '("TODO={.+}/-DONE" nil nil "SCHEDULED:\\|DEADLINE:"))

  (setq org-todo-keywords
        (quote ((sequence "TODO(t)" "WORKING(w)" "DECIDING(x)" "REVIEW(r)" "|"
                          "DONE(d)" "CANCELLED(c@/!)"))))

  ;; Make agenda-workspace states visible at a glance in the agenda.
  (setq org-todo-keyword-faces
        '(("TODO" . org-todo)
          ("WORKING" . font-lock-keyword-face)
          ("DECIDING" . warning)
          ("REVIEW" . font-lock-function-name-face)
          ("DONE" . org-done)
          ("CANCELLED" . shadow)))

  ;; Change task state to WORKING when clocking in
  (setq org-clock-in-switch-to-state "WORKING")
  ;; Save clock data and notes in the LOGBOOK drawer
  (setq org-clock-into-drawer t)
  (setq org-log-into-drawer t)
  ;; Remove clock entries with a 0:00 duration.
  (setq org-clock-out-remove-zero-time-clocks t)
  (setq org-tags-match-list-sublevels nil)

  (org-babel-do-load-languages
   'org-babel-load-languages
   '((dot . t)
     (shell . t)
     (latex . t)
     (python . t)
     (R . t)
     (emacs-lisp . t)
     (maxima . t)
     (gnuplot . t)))

  ;; Define agenda and capture targets.
  (setq org-agenda-dir zoro-org-directory)
  (setq org-agenda-file-note (expand-file-name "notes.org" org-agenda-dir))
  (setq org-agenda-file-gtd (expand-file-name "gtd.org" org-agenda-dir))
  (setq org-default-notes-file (expand-file-name "gtd.org" org-agenda-dir))
  (setq org-agenda-files (list org-agenda-file-gtd org-agenda-file-note))

  ;; `%i' inserts the active region into a capture template.
  (setq org-capture-templates
        '(("t" "Todo" entry (file+headline org-agenda-file-gtd "Personal")
           "* TODO [#B] %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n  %i\n"
           :empty-lines 1)
          ("n" "Notes" entry (file+headline org-agenda-file-note "Quick notes")
           "* %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n  %i\n"
           :empty-lines 1)
          ;; Set :DIR: to an existing local directory for agenda-workspace.
          ;; Leave :WORKFLOW: blank for a single stage. Optional :AGENT: omp, codex, or antigravity.
          ;; :WORKFLOW: analyze   Read-only analysis by Codex
          ;; :WORKFLOW: plan      Codex analyzes, then OMP implements
          ;; :WORKFLOW: verify    OMP implements, then Codex performs a read-only review
          ("w" "Work" entry (file+headline org-agenda-file-gtd "Deepin")
           "* TODO [#A] %?\n:PROPERTIES:\n:CREATED: %U\n:DIR:\n:WORKFLOW:\n:END:\n# WORKFLOW: [analyze|plan|verify]\n# TAG: [TASK|BUG]\n  %i\n"
           :empty-lines 1))))

;;; Optional agenda-workspace integration

(defvar org-agenda-mode-map)

(with-eval-after-load 'agenda-workspace-runner
  (with-eval-after-load 'org-agenda
    (keymap-set org-agenda-mode-map "W" #'agenda-workspace-runner-start-at-point)
    (keymap-set org-agenda-mode-map "C-c C-j" #'agenda-workspace-runner-open-session)
    (keymap-set org-agenda-mode-map "C-c C-r" #'agenda-workspace-runner-answer-at-point)
    (keymap-set org-agenda-mode-map "K" #'agenda-workspace-runner-cancel-at-point))
  (add-hook 'org-after-todo-state-change-hook #'agenda-workspace-runner-sync-state))

(use-package valign
  :ensure t
  :hook (org-mode . valign-mode))

(use-package denote
  :ensure t
  :defer t
  :hook
  (;; If you use plain text files (.txt), then you want to make the
   ;; Denote links clickable (Org mode and Markdown mode render links
   ;; as buttons right away and provide commands to open them)
   (text-mode . denote-fontify-links-mode)
   ;; Apply colours to Denote names in Dired.  This applies to all
   ;; directories.  Check `denote-dired-directories' for the specific
   ;; directories you may prefer instead.  Then, instead of
   ;; `denote-dired-mode', use `denote-dired-mode-in-directories'.
   (dired-mode . denote-dired-mode))
  :bind
  ;; Denote DOES NOT define any key bindings.  This is for the user to
  ;; decide.  For example:
  ( :map global-map
    ("C-c n n" . denote)
    ("C-c n d" . denote-dired)
    ;; If you intend to use Denote with a variety of file types, it is
    ;; easier to bind the link-related commands to the `global-map', as
    ;; shown here.  Otherwise follow the same pattern for `org-mode-map',
    ;; `markdown-mode-map', and/or `text-mode-map'.
    ("C-c n l" . denote-link)
    ("C-c n L" . denote-add-links)
    ("C-c n b" . denote-backlinks)
    ("C-c n q c" . denote-query-contents-link) ; create link that triggers a grep
    ("C-c n q f" . denote-query-filenames-link) ; create link that triggers a dired
    ;; Note that `denote-rename-file' can work from any context, not just
    ;; Dired bufffers.  That is why we bind it here to the `global-map'.
    ("C-c n r" . denote-rename-file)
    ("C-c n R" . denote-rename-file-using-front-matter)

    ;; Key bindings specifically for Dired.
    :map dired-mode-map
    ("C-c C-d C-i" . denote-dired-link-marked-notes)
    ("C-c C-d C-r" . denote-dired-rename-files)
    ("C-c C-d C-k" . denote-dired-rename-marked-files-with-keywords)
    ("C-c C-d C-R" . denote-dired-rename-marked-files-using-front-matter))

  :init
  ;; Set the directory before other integrations can load Denote.
  (setq denote-directory zoro-denote-directory)
  :config
  (setq denote-known-keywords '("deepin" "book" "math" "blog"))

  ;; Pick dates, where relevant, with Org's advanced interface:
  (setq denote-date-prompt-use-org-read-date t)

  ;; Automatically rename Denote buffers using the `denote-rename-buffer-format'.
  (denote-rename-buffer-mode 1))

(use-package denote-journal
  :ensure t
  :commands
  (denote-journal-new-entry
   denote-journal-new-or-existing-entry
   denote-journal-link-or-create-entry)
  :hook
  (calendar-mode . denote-journal-calendar-mode)
  :bind
  (("C-c n j" . denote-journal-new-or-existing-entry))
  :config
  ;; Use the "journal" subdirectory of the `denote-directory'.  Set this
  ;; to nil to use the `denote-directory' instead.
  (setq denote-journal-directory
        (expand-file-name "journal" denote-directory))
  ;; Read the doc string of `denote-journal-title-format'.
  (setq denote-journal-title-format
        'day-date-month-year))

(use-package consult-denote
  :ensure t
  :bind
  (("C-c n f" . consult-denote-find)
   ("C-c n g" . consult-denote-grep))
  :config
  (consult-denote-mode 1))

;; Keep Org tables monospaced, especially when prose uses a variable-pitch face.
(with-eval-after-load 'org
  (set-face-attribute 'org-table nil :inherit 'fixed-pitch))

(provide 'init-org)
;;; init-org.el ends here
