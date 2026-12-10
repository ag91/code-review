;;; code-review.el --- Perform code review from Github, Gitlab, and Bitbucket Cloud -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2021 Wanderson Ferreira
;;
;; Author: Wanderson Ferreira <https://github.com/wandersoncferreira>
;; Maintainer: Andrea <andrea-dev@hotmail.com>
;; Created: October 14, 2021
;; Version: 0.0.7
;; Keywords: git, tools, vc
;; Homepage: https://github.com/wandersoncferreira/code-review
;; Package-Requires: ((emacs "28.1") (closql "2.3") (magit "3.0.0") (transient "0.3.7") (a "1.0.0") (ghub "5.0.0") (uuidgen "1.2") (deferred "0.5.1") (markdown-mode "2.4") (forge "0.3.0") (emojify "1.2") (s "1.13.1"))

;; This file is not part of GNU Emacs

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; For a full copy of the GNU General Public License
;; see <http://www.gnu.org/licenses/>.
;;
;;; Commentary:
;;
;; Review Pull Request in Emacs using a modern interface based on Magit Section
;; and Transient.  Currently supports Github, Gitlab, and Bitbucket Cloud.
;;

;;; Code:

(require 'closql)
(require 'magit-section)
(require 'code-review-github)
(require 'code-review-gitlab)
(require 'code-review-section)
(require 'code-review-comment)
(require 'code-review-utils)
(require 'code-review-db)
(require 'code-review-interfaces)
(require 'code-review-faces)
(require 'code-review-actions)
(require 'code-review-folding)
(require 'code-review-browse)
(require 'code-review-criteria-regression)
(require 'code-review-criteria-brief)
(require 'code-review-criteria-grill)
(require 'code-review-agents-shell)
(require 'code-review-dossier)
(require 'code-review-local)
(require 'code-review-budget)
(require 'code-review-budget-focus)
(require 's)

(defgroup code-review nil
  "Code Review tool for VC forges."
  :group 'tools
  :link '(custom-group-link 'code-review-github)
  :link '(custom-group-link 'code-review-gitlab))

(defcustom code-review-headers-hook
  '(code-review-section-insert-header-title
    code-review-section-insert-url
    code-review-section-insert-files-summary
    code-review-section-insert-author
    code-review-section-insert-title
    code-review-section-insert-budget
    code-review-section-insert-state
    code-review-section-insert-ref
    code-review-section-insert-milestone
    code-review-section-insert-labels
    code-review-section-insert-project
    code-review-section-insert-is-draft
    code-review-section-insert-assignee
    code-review-section-insert-suggested-reviewers
    code-review-section-insert-reviewers
    code-review-repo-insert-header)
  "Hook run to insert headers into the code review buffer."
  :group 'code-review
  :type 'hook)

(defcustom code-review-sections-hook
  '(code-review-section-insert-headers
    code-review-section-insert-commits
    code-review-section-insert-pr-description
    code-review-section-insert-feedback-heading
    code-review-section-insert-top-level-comments
    code-review-section-insert-criteria
    code-review-section-insert-analysis
    code-review-section-insert-review-order)
  "Hook run to insert sections into a code review buffer."
  :group 'code-review
  :type 'hook)

(defcustom code-review-sections-commit-hook
  '(code-review-section-insert-headers)
  "Hook run to insert sections into a code review commit buffer."
  :group 'code-review
  :type 'hook)

(defun code-review-auth-source-debug ()
  "Do not warn on auth source search because it messes with progress reporter."
  (setq-local auth-source-debug (lambda (&rest _))))

(defcustom code-review-auth-login-marker
  'code-review
  "Symbol for looking up the github, gitlab and bitbucket login
data in auth-sources (e.g. ~/.authinfo.gpg). By default, it is
set to 'code-review, but if you have already configured the
logins for magit forge, you can use these by setting this option
to 'forge."
  :group 'code-review
  :type 'symbol)

;;; Entrypoint

;;;###autoload
(defun code-review-forge-pr-at-point ()
  "Review the forge pull request at point.
OUTDATED."
  (interactive)
  (let ((code-review-section-full-refresh? t)
        (pr-alist (code-review-utils--alist-forge-at-point)))
    (code-review-auth-source-debug)
    (code-review-utils-build-obj pr-alist)
    (code-review--build-buffer)))

(defun code-review--valid-pr-url-p (cand)
  "Return CAND when it parses as a PR URL, nil otherwise.
`code-review-utils-pr-from-url' returns NIL for a non-URL (it
does not signal) — the RESULT is the verdict, never the absence
of an error."
  (and (stringp cand)
       (code-review-utils-pr-from-url cand)
       cand))

(defun code-review--read-pr-url ()
  "Read a pull request URL for `code-review-start'.
The kill ring and the window-system selection come first (each
validated by `code-review--valid-pr-url-p'), then the
minibuffer.  A typed URL that does not parse signals `user-error'
— the old interactive spec validated a typo'd variable (a void
`urk'), caught the void-variable, and returned the error MESSAGE
STRING as the URL, so every manually entered address failed far
away with \"Could not identify the PR ...\"."
  (or (code-review--valid-pr-url-p (car kill-ring))
      (code-review--valid-pr-url-p (ignore-errors (gui-get-selection)))
      (let ((url (read-string "URL to review: ")))
        (or (code-review--valid-pr-url-p url)
            (user-error "Not a valid pull request URL: %s" url)))))

;;;###autoload
(defun code-review-start (url)
  "Start review given PR URL."
  (interactive (list (code-review--read-pr-url)))
  (let ((code-review-section-full-refresh? t))
    (code-review-auth-source-debug)
    (code-review-utils-build-obj-from-url url)
    ;; global flag (NOT let-bound: the render is async, a let would
    ;; unwind before the deferred chain reaches it); consumed by
    ;; --trigger-hooks after the render, which runs
    ;; `code-review-start-hook' once with the PR buffer current
    (setq code-review--from-start? t)
    (code-review--build-buffer)))

;;; Commit buffer

(define-minor-mode code-review-commit-minor-mode
  "Code Review Commit."
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "b") 'code-review-commit-buffer-back)
            (define-key map (kbd "q") 'code-review-commit-buffer-back)
            map))

;;; Transient

(transient-define-prefix code-review-transient-local ()
  "Code Review (local diff): the local outcomes, phase 25b.
There is no forge to submit to: the exits are dispatching the
pending comments to the agent session and finishing the review."
  [["Local review"
    ("c" "Complete: book the budget, then magit-status"
     code-review-local-finish)
    ("a" "Agent: send pending comments to the AI session (draft-not-push)"
     code-review-local-comments-send)
    ("A" "Write agent-only comment (C-c C-a)" code-review-comment-add-agent)
    ("S" "Send agent comments: dispatch to the session, then clear"
     code-review-agent-comments-send)
    ("s" "Log spent minutes manually" code-review-budget-log-minutes)]
   ["Buffer"
    ("w" "Open repo in Dired" code-review-repo-open-worktree)
    ("d" "Popup: what the reviewed diff is"
     code-review-popup-pr-description)
    ("N" "Focus: hide auto-flagged noise files"
     code-review-toggle-focus-mode)
    ("G" "Full reload" code-review-reload)
    ("q" "Quit" transient-quit-one)]])

(defun code-review-transient-dispatch ()
  "Open the transient for the CURRENT review's kind.
Forge PRs get `code-review-transient-api'; local diffs get
`code-review-transient-local' (the forge submits all user-error
there)."
  (interactive)
  (if (code-review-db-local-pr-p)
      (code-review-transient-local)
    (code-review-transient-api)))

(transient-define-prefix code-review-transient-api ()
  "Code Review."
  [["Review"
    ("a" "Approve" code-review-submit-approve)
    ("r" "Request Changes" code-review-submit-request-changes)
    ("c" "Comment" code-review-submit-comments)
    ("C" "Close" code-review-close-pr)
    ("o" "Reopen" code-review-reopen-pr)
    ("d" "Draft <-> Ready for review" code-review-toggle-pr-draft)
    ("R" "Resolve/unresolve thread at point" code-review-threads-toggle-resolved)
    ("C-c C-s" "Save Unfinished Review" code-review-save-unfinished-review)
    ("C-c C-r" "Open Unfinished Review" code-review-open-unfinished-review)]
   ["Merge"
    ("m m" "Merge" code-review-merge-merge)
    ("m r" "Merge Rebase" code-review-merge-rebase)
    ("m s" "Merge Squash" code-review-merge-squash)]]
  ["Fast track"
   ("l" "LGTM - Approved" code-review-submit-lgtm)
   ("p" "Submit Replies" code-review-submit-only-replies)
   ("s c" "Single Comment, immediately sent" code-review-submit-single-top-level-comment)
   ("s C" "Single Diff Comment, immediately sent" code-review-submit-single-diff-comment-at-point)]
  ["Agent session"
   ("A" "Write agent-only comment (C-c C-a; never submitted to the forge)"
    code-review-comment-add-agent)
   ("S" "Send agent comments: dispatch to the session, then clear"
    code-review-agent-comments-send)]
  ["Setters"
   ("s f" "Feedback" code-review-set-feedback)
   ("s r" "Reviewers" code-review-request-reviews)
   ("s y" "Yourself as Assignee" code-review-set-yourself-assignee)
   ("s a" "Assignee" code-review-set-assignee)
   ("s m" "Milestone" code-review-set-milestone)
   ("s l" "Labels" code-review-set-label)
   ("s t" "Title" code-review-set-title)
   ("s d" "Description" code-review-set-description)]
  ["Buffer"
   ("w" "Open worktree in Dired" code-review-repo-open-worktree)
   ("B" "Review budget: the risk-ranked queue of open PRs (phase 25)"
    code-review-budget-queue)
   ("d" "Popup: PR description (toggle; refer to the intent while reviewing)"
    code-review-popup-pr-description)
   ("C-c C-d" "Next delicate hunk (cycle: risk-ranked hunks, hottest first)"
    code-review-next-delicate-hunk)
   ("C-c C-h" "Hunk dossier: insert the on-demand change context of this hunk"
    code-review-dossier-hunk)
   ("T" "Test: run the tests mapped to this hunk/file (C-u: fake-fix check at base)"
    code-review-testimpact-run-tests)
   ("N" "Focus: hide auto-flagged noise files (lockfiles, docs, whitespace-only)"
    code-review-toggle-focus-mode)
   ("v" "Mark file/hunk viewed (C-u: unmark)" code-review-viewed-toggle)
   ("C-c v" "Hide/show viewed files" code-review-toggle-hide-viewed-files)
   ("D" "Difftastic: zoom into the file's real changes (C-u: whole PR)"
    code-review-difftastic-file)
   ("V" "View: whole diff ignoring whitespace (view-only)"
    code-review-view-wdiff)
   ("u" "Copy PR URL (C-u: browse)" code-review-kill-pr-url)
   ("e" "Export comments: numbered list to the kill ring (C-u: open threads only)"
    code-review-kill-comments)
   ("G" "Full reload" code-review-reload)
   ("q" "Quit" transient-quit-one)])

(defvar code-review-mode-map
  (let ((map (copy-keymap magit-section-mode-map)))
    (suppress-keymap map t)
    (define-key map (kbd "r") 'code-review-transient-dispatch)
    (define-key map (kbd "RET") 'code-review-comment-add-or-edit)
    ;; agent-only comment: never submitted to the forge, dispatchable
    ;; with code-review-agent-comments-send (C-c C-a on a pending
    ;; comment toggles its agent flag)
    (define-key map (kbd "C-c C-a") 'code-review-comment-add-agent)
    ;; Use a robust worktree file visit that ignores inline review lines
    (define-key map (kbd "C-<return>") 'code-review-visit-worktree-file)
    (define-key map (kbd "C-RET") 'code-review-visit-worktree-file)
    ;; Remap Magit's visit command to our robust one in this buffer
    (define-key map [remap magit-diff-visit-worktree-file] 'code-review-visit-worktree-file)
    (define-key map (kbd "C-c RET") 'code-review-submit-single-diff-comment-at-point)
    (define-key map (kbd "C-c C-s") 'code-review-comment-code-suggestion)
    ;; hunk navigation: get to the code fast, skip comments
    (define-key map (kbd "C-c C-n") 'code-review-next-hunk)
    (define-key map (kbd "C-c C-p") 'code-review-previous-hunk)
    ;; phase 15: cycle the delicate hunks (hottest first)
    (define-key map (kbd "C-c C-d") 'code-review-next-delicate-hunk)
    ;; phase 16: on-demand change context of the hunk at point
    (define-key map (kbd "C-c C-h") 'code-review-dossier-hunk)
    ;; phase 17: run the tests mapped to the hunk/file at point
    (define-key map (kbd "T") 'code-review-testimpact-run-tests)
    ;; phase 27: ship the explored regression draft (stacked PR the
    ;; contributor decides on); the checklist row at point wins
    (define-key map (kbd "C-c C-g") 'code-review-criteria-request-regression)
    ;; phase 27 station 4: the grill (AFTER verdicts) and the
    ;; review-by-execution probe (HEAD/BASE via the T substrate)
    (define-key map (kbd "g") 'code-review-criteria-grill)
    (define-key map (kbd "C-c C-p") 'code-review-criteria-probe-run)
    (define-key map (kbd "G") 'code-review-reload)
    ;; Repository context: xref and worktree access from the diff
    (define-key map (kbd "M-.") 'code-review-xref-find-definitions)
    (define-key map (kbd "M-?") 'code-review-xref-find-references)
    (define-key map (kbd "w") 'code-review-repo-open-worktree)
    ;; phase 13 slice 2: mark the file/hunk at point viewed
    ;; (C-u unmarks); GitHub PRs mirror the file state to the
    ;; forge's Viewed checkbox
    (define-key map (kbd "v") 'code-review-viewed-toggle)
    (define-key map (kbd "C-c v") 'code-review-toggle-hide-viewed-files)
    ;; Review threads
    (define-key map (kbd "R") 'code-review-threads-toggle-resolved)
    ;; Noise reduction: focus mode, difftastic drill-down, -w view
    (define-key map (kbd "N") 'code-review-toggle-focus-mode)
    (define-key map (kbd "D") 'code-review-difftastic-file)
    (define-key map (kbd "V") 'code-review-view-wdiff)
    ;; Refer to the PR's intent without leaving the review: popup,
    ;; toggle-style (d again dismisses it)
    (define-key map (kbd "d") 'code-review-popup-pr-description)
    ;; Global section folding by level (phase 9): like magit's own
    ;; C-c +/- but with the code-review buffer layout in mind
    (define-key map (kbd "C-c C-+") 'code-review-fold-more)
    (define-key map (kbd "C-c C--") 'code-review-fold-less)
    ;; Fold the whole FILE at point: a reviewed file collapses to
    ;; its heading from anywhere inside it.  <backtab> is the
    ;; portable Shift+TAB (magit's own binding for it, here
    ;; overridden); S-<tab> is bound too so a GUI S-TAB cannot be
    ;; translated away from it.
    (define-key map (kbd "S-<tab>") 'code-review-fold-file-at-point)
    (define-key map (kbd "<backtab>") 'code-review-fold-file-at-point)
    (set-keymap-parent map magit-section-mode-map)
    map))

(define-derived-mode code-review-mode magit-section-mode "Code Review"
  "Code Review mode."
  ;; Ensure line-number cache used by position calculators stays fresh
  (add-hook 'after-change-functions #'code-review--after-change nil t)
  ;; Avoid gray overlays that obscure diff colors: disable Magit's
  ;; section highlighting for this buffer.
  (when (boundp 'magit-section-highlight-current)
    (setq-local magit-section-highlight-current nil))
  (when (boundp 'magit-section-highlight-selection)
    (setq-local magit-section-highlight-selection nil))
  ;; If the user has global-hl-line enabled, it can also gray the
  ;; current line and hide green/red diff backgrounds; disable it here.
  (when (bound-and-true-p hl-line-mode)
    (hl-line-mode -1))
  ;; Phase 9: eldoc shows the current context (file, hunk line, side)
  ;; at point.  Registered as a local `eldoc-documentation-functions'
  ;; entry; only actually reports when `eldoc-mode' is on.
  (add-hook 'eldoc-documentation-functions #'code-review-eldoc-context nil t)
  ;; the reviewed/total files beacon in the modeline (:eval lighter —
  ;; no update plumbing; see `code-review-viewed--progress-lighter')
  (code-review-progress-mode 1))

(defvar code-review--from-start? nil
  "Non-nil while a `code-review-start'-initiated render is in flight.
Set by `code-review-start', consumed once by --trigger-hooks after
that render finishes (global on purpose: the render is async, a
let-binding would unwind before the deferred chain reads it).")

(defcustom code-review-start-hook nil
  "Hook run ONCE after `code-review-start' finishes building the buffer.
Runs with the review buffer current and the PR row in the db, so
functions can read `(code-review-db-get-pullreq)' for `url' and
`title'.  Unlike `code-review-post-hook' this does NOT fire on
plain refreshes of the buffer."
  :group 'code-review
  :type 'hook)

;; Run after a Code Review buffer is fully rendered
(defcustom code-review-post-hook
  '(code-review--post-default-setup
    code-review-browse--after-render)
  "Hook run after the Code Review buffer is fully loaded and rendered."
  :group 'code-review
  :type 'hook)

(defun code-review--post-default-setup ()
  "Default post-setup for Code Review buffers.
Remaps Magit's visit command and binds C-<return> to our robust visitor.
Also installs a safety advice so any call to `magit-diff-visit-worktree-file'
inside Code Review buffers is redirected."
  (when (derived-mode-p 'code-review-mode)
    (let ((map (current-local-map)))
      (when map
        (define-key map (kbd "C-<return>") #'code-review-visit-worktree-file)
        (define-key map (kbd "C-RET") #'code-review-visit-worktree-file)
        (define-key map [remap magit-diff-visit-worktree-file] #'code-review-visit-worktree-file)))
    ))

(defun code-review-kill-pr-url (jump?)
  "Kill (or browse if JUMP?) pr at point."
  (interactive "P")
  (when (code-review-db-local-pr-p)
    (user-error "Local review has no URL"))
  (with-slots (url) (code-review-db-get-pullreq)
    (when jump?
      (browse-url url))
    (kill-new url)))

(provide 'code-review)
;;; code-review.el ends here
