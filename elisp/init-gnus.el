;;; init-gnus.el --- Mail and news reader configuration -*- lexical-binding: t -*-

;; Author: WenHao Peng
;; Copyright (C) 2026 WenHao Peng
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Configure Gnus accounts, message sending, summaries, and authentication.

;;; Code:

(require 'init-const)

(defvar eldoc-echo-area-use-multiline-p)
(defvar eldoc-idle-delay)
(defvar shr-max-width)
(defvar shr-use-fonts)

(declare-function eldoc-add-command "eldoc" (&rest cmds))
(declare-function gnus-article-add-buttons "gnus-art" ())
(declare-function gnus-agent-expire "gnus-agent" (&optional articles group force))
(declare-function gnus-data-find "gnus-sum" (article))
(declare-function gnus-data-pos "gnus-sum" (data))
(declare-function gnus-gather-threads-by-references "gnus-sum" (threads))
(declare-function gnus-id-to-thread "gnus-sum" (id))
(declare-function gnus-summary-article-header "gnus-sum" (&optional article))
(declare-function gnus-summary-from-or-to-or-newsgroups "gnus-sum" (header gnus-tmp-from))
(declare-function gnus-summary-hide-thread "gnus-sum" ())
(declare-function gnus-summary-show-thread "gnus-sum" ())
(declare-function gnus-summary-thread-level "gnus-sum" (&optional number))
(declare-function gnus-summary-top-thread "gnus-sum" ())
(declare-function mail-header-from "nnheader" (header))
(declare-function mail-header-number "nnheader" (header))
(declare-function mail-header-references "nnheader" (header))
(declare-function mail-header-subject "nnheader" (header))

(defun zoro-gnus-summary-eldoc-subject (&rest _)
  "Return reply target, parent offset, and full subject for ElDoc."
  (when-let* (((not (eobp)))
              (header (gnus-summary-article-header))
              ((vectorp header))
              (subject (mail-header-subject header))
              ((stringp subject))
              ((not (string-empty-p subject))))
    (let* ((refs (mail-header-references header))
           (parent-id (and (stringp refs) (car (last (split-string refs)))))
           (thread (and parent-id (gnus-id-to-thread parent-id)))
           (parent (and (consp thread) (vectorp (car thread)) (car thread)))
           (parent-author
            (and parent
                 (gnus-summary-from-or-to-or-newsgroups
                  parent (or (mail-header-from parent) ""))))
           (parent-pos
            (and parent
                 (when-let* ((article (mail-header-number parent))
                             ((numberp article))
                             (data (gnus-data-find article))
                             (pos (gnus-data-pos data))
                             ((integer-or-marker-p pos))
                             ((<= (point-min) pos (point-max))))
                   pos)))
           (delta (and parent-pos
                       (- (line-number-at-pos) (line-number-at-pos parent-pos))))
           (offset (cond ((and delta (> delta 0)) (format "  ↑%d" delta))
                         ((and delta (< delta 0)) (format "  ↓%d" (- delta)))
                         (t ""))))
      (if (and parent-author (not (string-empty-p parent-author)))
          (concat (propertize "↩ " 'face 'shadow)
                  parent-author
                  (propertize offset 'face 'shadow)
                  "   "
                  subject)
        subject))))

(defun zoro-gnus-summary-setup ()
  "Keep summary viewports fixed horizontally and show ElDoc reply context."
  (setq-local auto-hscroll-mode nil)
  (setq-local eldoc-idle-delay 0.15)
  (setq-local eldoc-echo-area-use-multiline-p t)
  (add-hook 'eldoc-documentation-functions
            #'zoro-gnus-summary-eldoc-subject nil t)
  (eldoc-mode 1))

(defun zoro-gnus-summary-toggle-thread ()
  "Toggle visibility of the thread at point in a Gnus summary buffer.
When called on a leaf inside an expanded thread, collapse from the
thread root so TAB behaves consistently anywhere in a thread."
  (interactive)
  (unless (gnus-summary-show-thread)
    (gnus-summary-hide-thread)
    (when (and (not (eq (get-char-property (line-end-position) 'invisible)
                        'gnus-sum))
               (> (gnus-summary-thread-level) 0))
      (gnus-summary-top-thread)
      (gnus-summary-hide-thread))))

(defun zoro-gnus-article-setup ()
  "Apply quiet book-page typography locally inside Gnus article buffers."
  (setq-local fill-column 74)
  (setq-local left-margin-width 2)
  (setq-local line-spacing 0.15)
  (setq-local shr-max-width 74)
  (setq-local shr-use-fonts nil))

;; Topic mode lives in its own library, rather than gnus.el.
(use-package gnus-topic
  :ensure nil
  :hook (gnus-group-mode . gnus-topic-mode))

(use-package gnus-sum
  :ensure nil
  :hook (gnus-summary-mode . zoro-gnus-summary-setup)
  :bind (:map gnus-summary-mode-map
              ("TAB" . zoro-gnus-summary-toggle-thread)
              ("<tab>" . zoro-gnus-summary-toggle-thread)
              ("S-RET" . gnus-summary-scroll-down)
              ("<S-return>" . gnus-summary-scroll-down))
  :config
  (with-eval-after-load 'eldoc
    (eldoc-add-command
     'gnus-summary-next-page
     'gnus-summary-prev-page
     'gnus-summary-next-article
     'gnus-summary-prev-article
     'gnus-summary-next-unread-article
     'gnus-summary-prev-unread-article
     'gnus-summary-next-unread-subject
     'gnus-summary-prev-unread-subject
     'gnus-summary-next-same-subject
     'gnus-summary-prev-same-subject
     'gnus-summary-next-thread
     'gnus-summary-prev-thread
     'gnus-summary-refer-parent-article
     'gnus-summary-goto-last-article
     'gnus-summary-pop-article
     'gnus-summary-up-thread
     'gnus-summary-down-thread
     'gnus-summary-top-thread
     'zoro-gnus-summary-toggle-thread)))

(use-package gnus
  :ensure nil
  :defer t
  :commands gnus
  ;; Gnus configuration
  ;; (info "(gnus) Don't Panic")
  :bind (("C-z g" . gnus))
  :hook
  (;; Calm typography and bounded reading width in Article buffers.
   (gnus-article-mode . zoro-gnus-article-setup)
   ;; Display a `fill-column' indicator in Message mode.
   (message-mode . display-fill-column-indicator-mode)
   ;; Enable Flyspell for on-the-fly spell checking.
   (message-mode . flyspell-mode))
  :init
  (use-package auth-source-xoauth2-plugin
    :ensure t
    :defer t
    :commands auth-source-xoauth2-plugin-mode)
  (with-eval-after-load 'auth-source
    (add-to-list 'auth-sources zoro-auth-source-file))
  ;; Tell Emacs we'd like to use Gnus and its Message integration
  ;; for reading and writing mail.
  (setq mail-user-agent 'gnus-user-agent)
  (setq read-mail-command #'gnus)
  ;; Consolidate various Gnus files inside a gnus directory in the
  ;; `user-emacs-directory'.
  (setq gnus-home-directory (expand-file-name "gnus/" user-emacs-directory))
  (setq gnus-directory (expand-file-name "gnus/news/" user-emacs-directory))
  ;; Cache NNTP articles as they are read, without bulk downloading groups.
  (setq gnus-agent-auto-agentize-methods '(nntp)
        gnus-agent-expire-days 180
        gnus-agent-expire-unagentized-dirs nil)
  ;; Expire ordinary read copies on exit; keep unread and marked articles.
  (add-hook 'gnus-exit-gnus-hook #'gnus-agent-expire)
  ;; don't bother with .newsrc, use .newsrc.eld instead
  (setq gnus-save-newsrc-file nil)
  (setq gnus-read-newsrc-file nil)
  ;; Don't prompt for confirmation when exiting Gnus.
  (setq gnus-interactive-exit nil)
  (setq gnus-select-method '(nnnil ""))

  ;; Tufte-inspired hierarchy: high-signal tabular Group/Summary lists with
  ;; muted structural scaffolding, collapsed threads by default, and a quiet
  ;; reading page in Article buffers.
  (setq gnus-face-1 'shadow)
  (setq gnus-unread-mark ?\s)
  (setq gnus-dormant-mark ?D)
  (setq gnus-thread-hide-subtree t)
  (setq gnus-refer-thread-use-search t)
  (setq gnus-summary-thread-gathering-function
        #'gnus-gather-threads-by-references)
  (setq gnus-sum-thread-tree-root "")
  (setq gnus-sum-thread-tree-false-root "○ ")
  (setq gnus-sum-thread-tree-single-indent "")
  ;; Flatten linear reply chains (`indent' "") and only indent active
  ;; sibling branches (`vertical' "  ") so deep threads stay on-screen.
  (setq gnus-sum-thread-tree-indent "")
  (setq gnus-sum-thread-tree-vertical "  ")
  (setq gnus-sum-thread-tree-leaf-with-other "↳ ")
  (setq gnus-sum-thread-tree-single-leaf "↳ ")
  (setq gnus-summary-same-subject "")
  (setq gnus-summary-line-format
        "%U%R %1{%-5&user-date;%} %1{%3t%}  %1{%B%}%-16,16f  %s\n")
  (setq gnus-user-date-format-alist
   '(((gnus-seconds-today) . "%H:%M")
     ((gnus-seconds-year) . "%m-%d")
     (t . "%y-%m")))
  (setq gnus-group-line-format "%p%P%5y  %(%G%)\n")
  (setq gnus-topic-line-format "%i%(%{%n%}%)  %1{%A%}%v\n")

  ;; Configure mail and news sources.
  (setq gnus-secondary-select-methods
   `((nntp "news.gmane.io"
         (nntp-open-connection-function nntp-open-network-stream)
         (nntp-stream ssl)
         (nntp-port-number 119))
     (nntp "news.eternal-september.org"
           (nntp-open-connection-function nntp-open-tls-stream)
           (nntp-stream ssl)
           (nntp-port-number 563)
           ;; required because news.eternal-september.org also accepts
           ;; connections without authentication but will then just show
           ;; 'internal' groups
           (nntp-authinfo-force t)
           ;; for debugging puposes
           (nntp-record-commands nil))
     (nnrss "")
     (nnimap
      "Gmail"
      (nnimap-stream ssl)
      (nnimap-address "imap.gmail.com")
      (nnimap-server-port 993) ; imaps
      (nnimap-authenticator xoauth2)
      (nnimap-user ,user-mail-address)
      (nnimap-native-utf8 t)
      (nnimap-mailbox-list ("INBOX" "[Gmail]/Sent Mail" "[Gmail]/All Mail" "[Gmail]/Trash" "[Gmail]/Spam"))
      (nnimap-expunge-on-delete t)
      ;; Archive messages into yearly Archive folders upon pressing
      ;; 'E' (for Expire) in the summary buffer.
      (nnmail-expiry-wait immediate)
      (nnmail-expiry-target nnmail-fancy-expiry-target)
      (nnmail-fancy-expiry-targets
       (("from" ".*" "nnimap+Gmail:Archive.%Y"))))))
  ;; `init-file-debug' corresponds to launching emacs with --debug-init
  (setq nnimap-record-commands init-file-debug)
  ;; Gmail saves SMTP submissions in Sent Mail; do not append another copy.
  (setq gnus-message-archive-group nil)
  ;; Display the following message headers in Article buffers,
  ;; in the given order.
  (setq gnus-sorted-header-list
   '("^From:"
     "^X-RT-Originator"
     "^Newsgroups:"
     "^Subject:"
     "^Date:"
     "^Envelope-To:"
     "^Followup-To:"
     "^Reply-To:"
     "^Organization:"
     "^Summary:"
     "^Abstract:"
     "^Keywords:"
     "^To:"
     "^[BGF]?Cc:"
     "^Posted-To:"
     "^Mail-Copies-To:"
     "^Mail-Followup-To:"
     "^Apparently-To:"
     "^Resent-From:"
     "^User-Agent:"
     "^X-detected-operating-system:"
     "^X-Spam_action:"
     "^X-Spam_bar:"
     "^Message-ID:"
     ;; "^References:"
     "^List-Id:"
     "^Gnus-Warning:"))
  ;; Fine-tune sorting of summaries: newest threads/articles first.
  ;; See: (info "(gnus) Sorting the Summary Buffer")
  (setq gnus-thread-sort-functions
   '(gnus-thread-sort-by-number
     gnus-thread-sort-by-subject
     gnus-thread-sort-by-most-recent-date))
  (setq gnus-article-sort-functions
   '(gnus-article-sort-by-number
     (not gnus-article-sort-by-date)))
  ;;;; Message and sending mail

  ;; Automatically mark Gcc (sent) messages as read.
  (setq gnus-gcc-mark-as-read t)
  ;; Select the Gmail identity and SMTP server.  See: (info "(gnus) Posting Styles")
  (setq gnus-posting-styles
   `(("nnimap\\+Gmail:.*"
      (address ,user-mail-address)
      ("X-Message-SMTP-Method" "smtp smtp.gmail.com 465"))))

  ;; Ask for confirmation when sending a message.
  (setq message-confirm-send t)
  ;; Wrap messages at 70 characters when pressing M-q or when
  ;; auto-fill-mode is enabled.
  (setq message-fill-column 70)
  ;; Forward messages (C-c C-f) as a proper MIME part.
  (setq message-forward-as-mime t)
  ;; Send mail using Emacs's built-in smtpmail library.
  (setq message-send-mail-function #'smtpmail-send-it
        smtpmail-smtp-server "smtp.gmail.com"
        smtpmail-smtp-service 465
        smtpmail-smtp-user user-mail-address
        smtpmail-stream-type 'tls)
  :config
  (custom-set-faces
   '(gnus-summary-selected ((t (:inherit highlight :extend t))))
   '(gnus-summary-normal-unread ((t (:inherit default :weight bold))))
   '(gnus-summary-normal-read ((t (:inherit shadow))))
   '(gnus-summary-normal-ancient ((t (:inherit shadow))))
   '(gnus-summary-low-unread
     ((t (:inherit font-lock-comment-face :weight bold))))
   '(gnus-summary-low-read ((t (:inherit shadow))))
   '(gnus-summary-high-unread
     ((t (:inherit font-lock-keyword-face :weight bold))))
   '(gnus-summary-high-read ((t (:inherit font-lock-keyword-face))))
   '(gnus-summary-normal-ticked ((t (:inherit warning :weight bold))))
   '(gnus-summary-high-ticked ((t (:inherit warning :weight bold))))
   '(gnus-summary-low-ticked ((t (:inherit warning))))
   '(gnus-summary-cancelled ((t (:inherit error :strike-through t))))
   '(gnus-header-name ((t (:inherit shadow))))
   '(gnus-header-content ((t (:inherit default))))
   '(gnus-header-from ((t (:inherit default))))
   '(gnus-header-subject ((t (:inherit default :weight bold))))
   '(gnus-header-newsgroups ((t (:inherit shadow))))
   '(gnus-cite-1 ((t (:inherit shadow))))
   '(gnus-signature ((t (:inherit shadow)))))
  (setq gnus-visible-headers
        (mapconcat #'identity
                   '("^From:" "^Subject:" "^Date:" "^Newsgroups:" "^To:" "^Cc:")
                   "\\|"))
  (setq gnus-treat-date 'head
        gnus-article-date-headers '(local)
        gnus-treat-hide-citation-maybe t
        gnus-treat-strip-multiple-blank-lines t
        gnus-treat-strip-trailing-blank-lines t)
  (add-hook 'gnus-article-prepare-hook #'gnus-article-add-buttons)
  (auth-source-xoauth2-plugin-mode t))

(provide 'init-gnus)
;;; init-gnus.el ends here
