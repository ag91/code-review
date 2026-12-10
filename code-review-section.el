;;; code-review-section.el --- UI -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2021 Wanderson Ferreira
;;
;; Author: Wanderson Ferreira <https://github.com/wandersoncferreira>
;; Maintainer: Wanderson Ferreira <wand@hey.com>
;; Version: 0.0.7
;; Homepage: https://github.com/wandersoncferreira/code-review
;;
;; This file is not part of GNU Emacs.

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

;;; Commentary:
;;
;;  Code to build the UI.
;;
;;; Code:

(require 'emojify)
(require 'deferred)
(require 'magit-section)
(require 'magit-diff)
(require 'cl-lib)
(require 'shr)

(require 'code-review-faces)
(require 'code-review-db)
(require 'code-review-utils)
(require 'code-review-repo)
(require 'code-review-diff)
(require 'code-review-analysis)
(require 'code-review-history)
(require 'code-review-hunkhighlight)
(require 'code-review-reactions)

(declare-function code-review--diff--classify-diff "code-review-diff")
(declare-function code-review--maybe-reorder-diff "code-review-diff")
(declare-function code-review-diff--strip-path "code-review-diff")
(declare-function code-review-browse--reveal "code-review-browse")

(require 'code-review-interfaces)
(require 'code-review-github)
(require 'code-review-gitlab)
(require 'code-review-bitbucket)
(require 'code-review-viewed)

;;; The stage-timing macro MUST be defined before its first use below
;;; (~line 370): byte-compile evaluates defmacros only as it reaches
;;; them, so a compile session that has not loaded a previous GOOD
;;; build of this file compiles every use as a raw function call and
;;; every render dies with (invalid-function code-review--stage-time).
;;; This is exactly what a from-scratch `package-vc-rebuild' does —
;;; the order-safe Makefile only worked because a good .elc already
;;; existed for `require' to load.  Keep the defmacro FIRST.

(defmacro code-review--stage-time (stage &rest body)
  "Run BODY, logging its wall-clock seconds as STAGE when `code-review-stage-timing?'.
The log entry lands in `code-review-log-file' via `code-review-utils--log'."
  (declare (indent 1))
  (let ((beg (make-symbol "beg")))
    `(let ((,beg (and code-review-stage-timing? (float-time))))
       (unwind-protect
           (progn ,@body)
         (when ,beg
           (code-review-utils--log
            "stage-timing"
            (format "%s: %.3fs" ,stage (- (float-time) ,beg))))))))

;;; Part files (phase 15c split): required here so every
;;; `code-review-section' require site sees all of it.
(require 'code-review-section-shared)
(require 'code-review-section-header)
(require 'code-review-section-analysis)
(require 'code-review-section-criteria)
(require 'code-review-section-comment)
(require 'code-review-render)
(require 'code-review-lazy)
(require 'code-review-section-wash)
;; the render's default folds (the defcustoms + the fold walkers
;; --fold-and-mark calls below live there)
(require 'code-review-folding)


(defcustom code-review-buffer-name "*Code Review*"
  "Fallback name of the code review main buffer.
Buffers are normally named after the reviewed PR
\(see `code-review-pr-buffer-name') so that several reviews can
stay open at once."
  :group 'code-review
  :type 'string)

;; Phase 13, slice 1: infer "new since last review" from the db's
;; own snapshots.  `code-review-section--new-since-last-review' is
;; the render-time value: an alist ((files . PATHS) (commits .
;; SHAS)) computed by `--internal-build' BEFORE it overwrites the
;; stored snapshot, persisted inside the raw-infos blob (no new
;; table), and re-derived from there on every render.
(defvar code-review-section--new-since-last-review nil)
;; bound t by every `--internal-build' around its render: the only
;; renders that follow a FETCH (a full refresh re-folded the
;; reviewed files even in a long-lived buffer)
(defvar code-review-section--just-refetched nil)
;; phase 13 slice 2: the explicit read tracking (the `v' marks),
;; re-read from the db's `reviewed' table on every render: a hash
;; path -> plist (:file :hunks :all-hunks), see
;; `code-review-viewed--index'
(defvar-local code-review-section--viewed nil)
(put 'code-review-section--viewed 'permanent-local t)

(defvar-local code-review-review-buffer-pr-id nil
  "Database id of the pull request displayed in this review buffer.")
(put 'code-review-review-buffer-pr-id 'permanent-local t)

(defvar-local code-review-comment-review-buffer nil
  "Review buffer a comment buffer was opened for.")
(put 'code-review-comment-review-buffer 'permanent-local t)

(defun code-review-local--buffer-name-hint (args)
  "Compact buffer-name hint for a LOCAL review's diff ARGS.
Empty for the classic args (HEAD, --cached) so existing local
review buffer names stay unchanged; \"@ REV\" for a commit review
(7-char short form when REV is a full sha), \"@ A..B\" for a range
review (each full-sha side shortened, the first-parent \"^\"
dropped: \"OLD^..NEW\" shows as \"OLD..NEW\"), \"@ ARGS\"
otherwise."
  (cond
   ((or (not args)
        (member args '("HEAD" "--cached")))
    "")
   ;; REV^..REV / REV^!: the commit-review args, same REV both sides
   ((string-match "\\`\\(.+\\)\\^\\.\\.\\1\\'" args)
    (format " @ %s"
            (substring args (match-beginning 1)
                       (min (match-end 1) (+ (match-beginning 1) 7)))))
   ((string-match "\\`\\(.+\\)\\^!\\'" args)
    (format " @ %s"
            (substring args (match-beginning 1)
                       (min (match-end 1) (+ (match-beginning 1) 7)))))
   ;; a range: OLD^..NEW (log-region review) or any other A..B.
   ;; Bind both sides BEFORE the side-shrinking matches: the global
   ;; match data is clobbered by any nested string-match.
   ((string-match "\\`\\(.+\\)\\.\\.\\(.+\\)\\'" args)
    (let* ((a (match-string 1 args))
           (b (match-string 2 args))
           (shrink (lambda (side)
                     (if (string-match
                          "\\`\\([0-9a-f]\\{7\\}\\)[0-9a-f]*\\'" side)
                         (match-string 1 side)
                       side))))
      (when (string-suffix-p "^" a)
        (setq a (substring a 0 -1)))
      (format " @ %s..%s" (funcall shrink a) (funcall shrink b))))
   (t (format " @ %s" args))))

(defun code-review-pr-buffer-name (&optional pr)
  "Return the review buffer name for PR (defaults to the DB current pullreq).
Falls back to `code-review-buffer-name' when the PR cannot be
determined."
  (let ((pr (or pr (ignore-errors (code-review-db-get-pullreq)))))
    (if (and pr
             (slot-boundp pr 'owner)
             (slot-boundp pr 'repo)
             (slot-boundp pr 'number))
        (if (equal (oref pr state) "LOCAL")
            (format "*Code Review: local: %s%s*"
                    (replace-regexp-in-string "%2F" "/" (oref pr repo))
                    (code-review-local--buffer-name-hint
                     (and (slot-boundp pr 'base-ref-name)
                          (oref pr base-ref-name))))
          (format "*Code Review: %s/%s#%s*"
                  (oref pr owner)
                  (replace-regexp-in-string "%2F" "/" (oref pr repo))
                  (oref pr number)))
      code-review-buffer-name)))

(defun code-review-review-buffer ()
  "Return the review buffer for the PR being acted on, or nil.
Prefer the current buffer when it already is a review buffer, then
the review buffer recorded in a comment buffer, then the buffer
named after the DB's current pullreq."
  (cond ((and (bound-and-true-p code-review-review-buffer-pr-id)
              (buffer-live-p (current-buffer)))
         (current-buffer))
        ((and (bound-and-true-p code-review-comment-review-buffer)
              (buffer-live-p code-review-comment-review-buffer))
         code-review-comment-review-buffer)
        (t (get-buffer (code-review-pr-buffer-name)))))

(defun code-review--sync-db-pullreq ()
  "Make the DB current pullreq match the PR shown in this buffer."
  (when (and code-review-review-buffer-pr-id
             (not (equal code-review-db--pullreq-id
                         code-review-review-buffer-pr-id)))
    (setq code-review-db--pullreq-id code-review-review-buffer-pr-id)))

(defcustom code-review-commit-buffer-name "*Code Review Commit*"
  "Name of the code review commit buffer."
  :group 'code-review
  :type 'string)

(defcustom code-review-new-buffer-window-strategy
  #'switch-to-buffer-other-window
  "Function used after create a new Code Review buffer."
  :group 'code-review
  :type 'function)

;; fix unbound symbols
(defvar magit-root-section)
(defvar code-review-comment-commit-buffer?)
(defvar code-review-comment-cursor-pos)
;; defined in code-review.el (defcustom); always loaded before any
;; render runs, declared here to keep the byte-compiler quiet
(defvar code-review-post-hook)
(defvar code-review-start-hook)
(defvar code-review--from-start?)


(declare-function code-review-promote-comment-to-new-issue "code-review")
(declare-function code-review-utils--visit-binary-file-at-remote "code-review-utils")
(declare-function code-review-utils--visit-binary-file-at-point "code-review-utils")
(declare-function code-review-toggle-resolved "code-review-interfaces"
  (obj thread-id resolve? callback))

;;; * build buffer

(defclass code-review--root-section (magit-section)
  ((body :initform nil)))

(defun code-review-section--setup-worktree ()
  "Bind `code-review-repo-worktree' and `default-directory' for the
render.  Local repository context: worktree checked out at PR
head; for a local diff review the repository itself is the
worktree — the row's host (where `code-review-review-local-diff'
was called) ALWAYS wins over a stale permanent-local value
(2026-11-19, cross-checkout buffer reuse after 094271c)."
  (if (code-review-db-local-pr-p)
      (when code-review-repo-enable
        ;; 094271c unified the local buffer name AND the db key
        ;; across checkouts of the same repo ("local: code-review",
        ;; "local/code-review#0"): a buffer reused from a previous
        ;; local review of ANOTHER checkout still carries ITS
        ;; permanent-local `code-review-repo-worktree', and the old
        ;; nil-guard kept it — the review rendered (and jumped into)
        ;; that checkout's PR worktree.  The LOCAL row's host IS
        ;; where `code-review-review-local-diff' was called from: it
        ;; ALWAYS wins.  A re-render of the same row re-sets the
        ;; same value; only the stale case changes behavior.
        (let ((root (let ((pr (code-review-db-get-pullreq)))
                      (and pr (slot-boundp pr 'host) (oref pr host)))))
          (setq code-review-repo-worktree
                (or (and root (file-name-as-directory root))
                    (magit-toplevel)))))
    (when (and code-review-repo-enable
               (or (not code-review-repo-worktree)
                   code-review-section-full-refresh?))
      ;; the refresh's network fetches (PR head + base refs) run
      ;; 3.4s measured on big-oss and are pure waste when the
      ;; worktree already sits at the (freshly fetched) head oid
      (if (code-review-repo--worktree-current?)
          nil
        (condition-case err
            (code-review-repo-setup (code-review-db-get-pullreq))
          (error (message "code-review: repo setup failed: %s"
                          (error-message-string err)))))))
  (when code-review-repo-worktree
    (setq default-directory
          (file-name-as-directory code-review-repo-worktree))))

(defun code-review-section--commit-shas (infos)
  "Return the abbreviated commit oids of the raw-infos ALIST INFOS."
  (let-alist infos
    (mapcar (lambda (n) (a-get-in n (list 'commit 'abbreviatedOid)))
            .commits.nodes)))

(defun code-review-section--compute-new-since-last-review (new-diff new-infos)
  "Compare the freshly fetched NEW-DIFF/NEW-INFOS against the db's
previous snapshot.  Must run BEFORE this build overwrites the
stored raw-diff/raw-infos: the snapshot IS \"what the reviewer
last saw\".  Returns the `new-since-last-review' alist or nil."
  (let ((old-diff (code-review-db--pullreq-raw-diff))
        (old-infos (code-review-db--pullreq-raw-infos)))
    (when (and (stringp new-diff)
               (or (stringp old-diff) old-infos))
      (code-review-diff--new-since-last-review
       old-diff new-diff
       (code-review-section--commit-shas old-infos)
       (code-review-section--commit-shas new-infos)))))

(defun code-review-section--insert-pr-text (&optional commit-focus?)
  "Insert the (reordered) raw PR diff text into the review buffer.
Phase 14 heat is computed (or loaded) before the wash: a cold
cache kicks the async harvest and stays nil here.
COMMIT-FOCUS? excludes PR-scoped read tracking."
  (save-excursion
    (code-review-history-prepare
     (code-review-db--pullreq-raw-diff)
     code-review-repo-worktree)
    (setq code-review-section--file-classifications
          (code-review--diff--classify-diff
           (code-review-db--pullreq-raw-diff)))
    ;; Phase 13: NEW is an additional badge, not a replacement
    ;; classification.  New files still sort first.
    (code-review-diff--mark-new-files
     code-review-section--file-classifications
     (a-get code-review-section--new-since-last-review 'files))
    ;; phase 13 slice 2: the explicit read tracking (the `v' marks)
    ;; flags the viewed files for the [VIEWED] tag and drives the
    ;; viewed-count in the "Files changed" heading
    (setq code-review-section--viewed
          (unless commit-focus? (code-review-viewed--index)))
    (code-review-diff--mark-viewed-files
     code-review-section--file-classifications
     code-review-section--viewed)
    (erase-buffer)
    (let ((code-review-hide-viewed-files
           (and (not commit-focus?) code-review-hide-viewed-files)))
      (insert (code-review-section--specs-first
               (code-review-viewed--filter-diff
                (code-review--maybe-reorder-diff
                 (code-review-db--pullreq-raw-diff)
                 code-review-section--file-classifications)
                code-review-section--file-classifications))))
    (insert ?\n)))

(defun code-review-section--render-diff-tree (commit-focus? &optional fresh-render?)
  "Render the section tree over the inserted diff text: the header
sections (via `code-review-sections-hook', or
`code-review-sections-commit-hook' with COMMIT-FOCUS?) and the
washed diff under the files-report container."
  (magit-insert-section section (code-review--root-section)
    (magit-insert-section (code-review)
      (code-review--stage-time "sections-hook"
        (magit-run-section-hook (if commit-focus?
                                    'code-review-sections-commit-hook
                                  'code-review-sections-hook))))
    ;; phase 24 stage 1: the criteria files of the diff wash ABOVE
    ;; "Files changed" (specs are first-class review artifacts)
    (code-review--stage-time "wash-specs"
      (code-review-section--wash-specs))
    (magit-insert-section (code-review-files-report-section)
      (code-review--stage-time "insert-files-changed"
        (code-review-section-insert-files-changed))
      (magit-insert-section (code-review-files-chnged)
        (save-restriction
          (narrow-to-region (point) (point-max))
          (code-review--stage-time "diff-wash-hook"
            (run-hooks 'magit-diff-wash-diffs-hook))
          ;; phase 30 + 31: the per-block wash runs through the
          ;; deferred queue (one file per tick, Emacs processes input
          ;; between blocks).  A cheap structural precheck keeps the
          ;; malformed-diff rollback semantics of the old sync loop.
          (code-review--stage-time "lazy-wash-precheck"
            (code-review-lazy--precheck))
          (if code-review-lazy-enabled
              (code-review-lazy--schedule commit-focus? fresh-render?)
            (code-review--stage-time "lazy-wash-files"
              (progn
                (code-review-lazy--wash-all)
                (unless (eobp)
                  (error "Code review stopped before the end of the diff"))))))))))

(defun code-review-section--fold-and-mark (fresh-render? &optional commit-focus?)
  "Fold bot-authored comment threads (AI chatter) and add the
fringe markers on diff lines carrying a thread.  The fold runs
only on a FRESH render (FRESH-RENDER? non-nil): on re-render magit
inherits each section's previous visibility, and re-folding would
clobber sections the user deliberately expanded.  The fringe
markers are needed on EVERY render (erasing the buffer kills the
overlays), and are cheap enough (one section-tree walk) to always
be worth it."
  (when (and code-review-collapse-bot-comments
             fresh-render?)
    (code-review--collapse-bot-comments magit-root-section))
  ;; phase 13: fold the already-reviewed files after a fetch (or on
  ;; a buffer's first render).  NEW files keep their classification's
  ;; default folds, rather than forcing documentation open.
  ;; The `--just-refetched' flag covers G in a long-lived buffer,
  ;; where FRESH-RENDER? is nil.  Nothing new -> fold nothing (the
  ;; heading's "no new changes" line carries the signal instead).
  ;; Explicit viewed marks and commit-focus exclusions live in
  ;; the read-tracking visibility helper below.
  (when (and (not commit-focus?)
             code-review-fold-reviewed-files
             (or fresh-render? code-review-section--just-refetched)
             magit-root-section)
    (when (a-get code-review-section--new-since-last-review 'files)
        (code-review-section--fold-reviewed-files
         magit-root-section
         (a-get code-review-section--new-since-last-review 'files))))
  ;; hunks start folded: the buffer opens as a list of the affected
  ;; files, one TAB away from the diffs.  On a fresh render or right
  ;; after a fetch everything folds; a plain re-render keeps the
  ;; inherited visibility (the fold helper re-applies only the folded
  ;; hunks' overlay — `hidden' alone conceals nothing outside a
  ;; `magit-refresh-buffer' pass).
  (when (and code-review-fold-hunks-by-default magit-root-section)
    (code-review-section--fold-hunks
     magit-root-section
     (not (or fresh-render? code-review-section--just-refetched))))
  (unless commit-focus?
    (code-review-viewed--apply-visibility
     magit-root-section
     (and code-review-fold-reviewed-files
          (or fresh-render? code-review-section--just-refetched))))
  (when code-review-comment-fringe-markers
    (code-review--mark-comment-lines)))

(defun code-review-section--activate-review-buffer (buff-name window ws
                                                    commit-focus?)
  "Display BUFF-NAME (restoring WINDOW's start WS) and set up its hooks.
The mode is initialized BEFORE rendering, never after painting the diff."
  (if window
      (progn
        (pop-to-buffer buff-name)
        (set-window-start window ws))
    (progn
      (funcall code-review-new-buffer-window-strategy buff-name)
      (goto-char (point-min))))
  ;; per-PR review buffers: remember which PR this buffer
  ;; shows, and make commands issued here act on that PR.
  (setq code-review-review-buffer-pr-id code-review-db--pullreq-id)
  (add-hook 'post-command-hook #'code-review--sync-db-pullreq nil t)
  ;; sticky file name while reading deep inside a hunk
  (setq header-line-format nil)
  (add-hook 'post-command-hook #'code-review--update-header-line
            nil t)
  (add-hook 'window-scroll-functions #'code-review--update-header-line
            nil t)
  (when commit-focus?
    (code-review-commit-minor-mode 1))
  (code-review-section-insert-header-title))

(defun code-review--trigger-hooks (buff-name &optional commit-focus? msg)
  "Trigger magit section hooks and draw BUFF-NAME.
Run code review commit buffer hook when COMMIT-FOCUS? is non-nil.
If you want to display a minibuffer MSG in the end."
  (code-review--stage-time "grouped-comments"
    (setq code-review-section-grouped-comments
          (code-review-utils-make-group
           (code-review-db--pullreq-raw-comments))
          code-review-section-hold-written-comment-count nil
          code-review-section-hold-written-comment-ids nil))
  ;; phase 13: re-derive the new-since-last-review value from the
  ;; persisted infos on every render.  Local reviews carry no
  ;; infos blob: their internal-build stashed the value directly.
  ;; COMMIT-FOCUS buffers are excluded AND cleared: the value is
  ;; PR-scoped (the whole PR's new files), meaningless for a
  ;; single-commit diff, and a stale value from the last PR render
  ;; would leak its NEW tag/reorder/fold into the commit buffer.
  (if commit-focus?
      (setq code-review-section--new-since-last-review nil
            ;; phase 35: the weighted-progress delicacy entries are
            ;; PR-scoped too — a stale value from the last PR render
            ;; would weight the commit buffer's beacon
            code-review-viewed--delicacy-cache nil)
    (code-review--stage-time "rederive-new-since"
      (when-let* ((infos (code-review-db--pullreq-raw-infos)))
        (setq code-review-section--new-since-last-review
              (a-get infos 'new-since-last-review)))))
  (with-current-buffer (get-buffer-create buff-name)
    (code-review--stage-time "mode-body"
      (unless (derived-mode-p 'code-review-mode)
        (code-review-mode)))
    (code-review--stage-time "setup-worktree"
      (code-review-section--setup-worktree))
    (let* ((window (get-buffer-window buff-name))
           (ws (window-start window))
           (inhibit-read-only t)
           ;; before the render replaces it: t when this buffer
           ;; has never been rendered before
           (fresh-render? (not magit-root-section)))
      ;; remember where point should rest after the lazy drain: the
      ;; submit flows' cursor wins, then where the user was, then the
      ;; top (fresh render).  setq — the deferred drain reads this
      ;; buffer-local long after this let unwinds
      (setq code-review-lazy--pre-render-point
            (or code-review-comment-cursor-pos
                (if window (window-point window) (point))))
      (code-review-render--call
       (lambda ()
         (code-review--stage-time "insert-pr-text"
           (code-review-section--insert-pr-text commit-focus?))
         (code-review--stage-time "render-diff-tree"
           (code-review-section--render-diff-tree commit-focus? fresh-render?))
         (code-review--stage-time "fold-and-mark"
           (code-review-section--fold-and-mark fresh-render? commit-focus?)))
       )
      (code-review--stage-time "activate-review-buffer"
        (code-review-section--activate-review-buffer
         buff-name window ws commit-focus?))
      (when code-review-comment-cursor-pos
        (goto-char code-review-comment-cursor-pos))
      (when msg
        (message nil)
        (message msg))
      ;; Run post hook after everything is rendered and mode is active;
      ;; per-member timing names the expensive one (1.7s observed)
      (dolist (post-fn (delq nil (if (functionp code-review-post-hook)
                                     (list code-review-post-hook)
                                   (copy-sequence code-review-post-hook))))
        (code-review--stage-time
            (format "post-hook:%s" post-fn)
          (funcall post-fn)))
      ;; one-shot: only renders initiated by `code-review-start' run
      ;; `code-review-start-hook' (with this PR buffer current and the
      ;; row fetched — url/title ready); refreshes never fire it
      (when code-review--from-start?
        (setq code-review--from-start? nil)
        (run-hooks 'code-review-start-hook)))))

(cl-defmethod code-review--auth-token-set? ((_github code-review-github-repo) res)
  "Check if the RES has a message for auth token not set for GITHUB."
  (string-prefix-p "Required Github token" (-first-item (a-get res 'error))))

(cl-defmethod code-review--auth-token-set? ((_gitlab code-review-gitlab-repo) res)
  "Check if the RES has a message for auth token not set for GITLAB."
  (string-prefix-p "Required Gitlab token" (-first-item (a-get res 'error))))

(cl-defmethod code-review--auth-token-set? ((_bitbucket code-review-bitbucket-repo) res)
  "Check if the RES has a message for auth token not set for BITBUCKET."
  (string-prefix-p "Required Bitbucket token" (-first-item (a-get res 'error))))

(cl-defmethod code-review--auth-token-set? (obj res)
  "Default catch all unknown values passed to this function as OBJ and RES."
  (code-review-utils--log
   "code-review--auth-token-set?"
   (string-join (list
                 (prin1-to-string obj)
                 (prin1-to-string res))
                " <->"))
  (error "Unknown backend obj created.  Look at `code-review-log-file' and report the bug upstream"))

(cl-defmethod code-review--internal-build ((obj code-review-github-repo) progress res &optional buff-name msg)
  "Helper function to build process for GITHUB based on the fetched RES informing PROGRESS."
  ;; This runs in a timer: the db's current pullreq may have been
  ;; switched to another buffer's PR meanwhile, so re-assert it.
  (setq code-review-db--pullreq-id (oref obj id))
  (let* ((errors-complete-query (alist-get 'errors (-second-item res)))
         (raw-infos-complete (a-get-in (cdr (-second-item res)) (list 'repository 'pullRequest)))
         (raw-infos-fallback (a-get-in (cdr (-third-item res)) (list 'repository 'pullRequest)))
         (raw-infos
          (if (not raw-infos-complete)
              raw-infos-fallback
            raw-infos-complete)))

    (when errors-complete-query
      (code-review-utils--log "code-review--internal-build"
                              (format "Data returned by GraphQL API: \n %s" (prin1-to-string res)))
      (message "GraphQL Github data contains errors. See `code-review-log-file' for details."))

    ;; verify must have value!
    (let-alist raw-infos
      (when (not .headRefOid)
        (code-review-utils--log "code-review--internal-build"
                                "Commit SHA not returned by GraphQL Github API. See `code-review-log-file' for details")
        (code-review-utils--log "code-review--internal-build"
                                (format "Data returned by GraphQL API: \n %s" (prin1-to-string res)))
        (error "Missing required data")))

    ;; The stages run as a deferred CHAIN (one stage per timer tick):
    ;; a single callback here froze Emacs from progress ~80% to the
    ;; end of the render on megabyte PRs — the reporter could never
    ;; repaint.  Results thread through the mutable let bindings.
    (let (new-diff fixed-infos news)
      (deferred:$
        (deferred:next
          (lambda ()
            (progress-reporter-update progress 3)
            (code-review--stage-time "clean-diff-prefixes"
              (setq new-diff (code-review-utils--clean-diff-prefixes
                              (a-get (-first-item res) 'message))))
            (code-review--stage-time "fix-infos"
              (setq fixed-infos (code-review-github-fix-infos raw-infos)))
            ;; phase 13: compare against the PREVIOUS snapshot before
            ;; this fetch overwrites it
            (code-review--stage-time "new-since-last-review"
              (setq news (code-review-section--compute-new-since-last-review
                          new-diff fixed-infos)))))
        (deferred:nextc it
          (lambda (_)
            ;; 1. save raw diff data
            (code-review--stage-time "db raw-diff write"
              (code-review-db--pullreq-raw-diff-update new-diff))))
        (deferred:nextc it
          (lambda (_)
            (progress-reporter-update progress 4)
            ;; 1.1 save raw info data e.g. data from GraphQL API
            (code-review--stage-time "db raw-infos write"
              (code-review-db--pullreq-raw-infos-update
               (if news
                   ;; `a' has no a-cons: plain cons of the (KEY . VALUE) pair
                   (cons (cons 'new-since-last-review news) fixed-infos)
                 fixed-infos)))
            ;; phase 13 slice 2: the read tracking.  Expire the marks the
            ;; new diff invalidated (hunk keys gone, changed files), then
            ;; let GitHub's Viewed state (fetched in the infos) win for
            ;; the file-level rows.
            (code-review--stage-time "viewed expire/seed"
              (code-review-viewed--expire (a-get news 'files))
              (code-review-viewed--seed-github))))
        (deferred:nextc it
          (lambda (_)
            ;; 1.2 trigger renders
            (progress-reporter-update progress 5)
            (code-review--stage-time "render"
              (let ((code-review-section--just-refetched t))
                (code-review--trigger-hooks buff-name nil msg)))
            (progress-reporter-done progress)))
        (deferred:error it #'code-review--report-build-error)))))

(cl-defmethod code-review--internal-build ((obj code-review-gitlab-repo) progress res &optional buff-name msg)
  "Helper function to build process for GITLAB based on the fetched RES informing PROGRESS."
  ;; This runs in a timer: the db's current pullreq may have been
  ;; switched to another buffer's PR meanwhile, so re-assert it.
  (setq code-review-db--pullreq-id (oref obj id))

  (when-let (err (a-get (-second-item res) 'errors))
    (code-review-utils--log
     "code-review--internal-build"
     (format "Data returned by GraphQL API: \n%s" (prin1-to-string err))))

  ;; 1. save raw diff data — stages run as a deferred chain (see the
  ;; github method: one stage per tick so the reporter repaints).
  (let (new-diff fixed-infos news)
    (deferred:$
      (deferred:next
        (lambda ()
          (progress-reporter-update progress 3)
          (code-review--stage-time "gitlab fix-diff"
            (setq new-diff (code-review-gitlab-fix-diff
                            (a-get (-first-item res) 'changes))))
          (code-review--stage-time "fix-infos"
            (setq fixed-infos (code-review-gitlab-fix-infos
                               (code-review-github-fix-infos
                                (a-get-in (-second-item res) (list 'data 'repository 'pullRequest))))))
          (code-review--stage-time "new-since-last-review"
            (setq news (code-review-section--compute-new-since-last-review
                        new-diff fixed-infos)))))
      (deferred:nextc it
        (lambda (_)
          (code-review--stage-time "db raw-diff write"
            (code-review-db--pullreq-raw-diff-update new-diff))))
      (deferred:nextc it
        (lambda (_)
          ;; 1.1. compute position line numbers to diff line numbers
          (progress-reporter-update progress 4)
          (code-review--stage-time "pos->diff-line-numbers"
            (code-review-gitlab-pos-line-number->diff-line-number
             (a-get (-first-item res) 'changes)))))
      (deferred:nextc it
        (lambda (_)
          ;; 1.2. save raw info data e.g. data from GraphQL API
          (progress-reporter-update progress 5)
          (code-review--stage-time "db raw-infos write"
            (code-review-db--pullreq-raw-infos-update
             (if news
                 ;; `a' has no a-cons: plain cons of the (KEY . VALUE) pair
                 (cons (cons 'new-since-last-review news) fixed-infos)
               fixed-infos)))
          ;; phase 13 slice 2: expire the read-tracking marks the new diff
          ;; invalidated (GitLab has no Viewed API: the state is local)
          (code-review--stage-time "viewed expire"
            (code-review-viewed--expire (a-get news 'files)))))
      (deferred:nextc it
        (lambda (_)
          ;; 1.3. trigger renders
          (progress-reporter-update progress 6)
          (code-review--stage-time "render"
            (let ((code-review-section--just-refetched t))
              (code-review--trigger-hooks buff-name nil msg)))
          (progress-reporter-done progress)))
      (deferred:error it #'code-review--report-build-error))))

(cl-defmethod code-review--internal-build ((obj code-review-bitbucket-repo) progress res &optional buff-name msg)
  "Helper function to build process for BITBUCKET based on the fetched RES informing PROGRESS."
  ;; This runs in a timer: the db's current pullreq may have been
  ;; switched to another buffer's PR meanwhile, so re-assert it.
  (setq code-review-db--pullreq-id (oref obj id))
  (prin1 (format "RESULT:%s\n" (-second-item res)))
  (let* ((raw-infos (let-alist (-second-item res)
                      `((title . ,.title)
                        (author . ((login . ,.author.nickname)
                                   (url . ,(format "https://%s/%s"
                                                   code-review-bitbucket-base-url
                                                   .author.nickname))))
                        (number . ,.id)
                        (state . ,.state)
                        (bodyHTML . ,.rendered.description.html)
                        (headRef (target (oid . ,.source.commit.hash)))
                        (baseRefName . ,.destination.branch.name)
                        (headRefName . ,.source.branch.name)
                        (comments (nodes . ,.comments.nodes))
                        (commits . ,.commits)
                        (reviews (nodes . ,.reviews.nodes))))))

    ;; 1. save raw diff data — deferred chain (see the github method).
    (let (new-diff fixed-infos news)
      (deferred:$
        (deferred:next
          (lambda ()
            (progress-reporter-update progress 3)
            (code-review--stage-time "clean-diff-prefixes"
              (setq new-diff (code-review-utils--clean-diff-prefixes
                              (a-get (-first-item res) 'message))))
            (code-review--stage-time "fix-diff-comments"
              (setq fixed-infos (code-review-bitbucket--fix-diff-comments raw-infos)))
            ;; phase 13: compare against the PREVIOUS snapshot before
            ;; this fetch overwrites it
            (code-review--stage-time "new-since-last-review"
              (setq news (code-review-section--compute-new-since-last-review
                          new-diff fixed-infos)))))
        (deferred:nextc it
          (lambda (_)
            (code-review--stage-time "db raw-diff write"
              (code-review-db--pullreq-raw-diff-update new-diff))))
        (deferred:nextc it
          (lambda (_)
            ;; 1.1. compute position line numbers to diff line numbers
            (progress-reporter-update progress 4)
            (code-review--stage-time "pos->diff-line-numbers"
              (code-review-bitbucket-pos-line-number->diff-line-number
               (a-get (-first-item res) 'message)))))
        (deferred:nextc it
          (lambda (_)
            ;; 1.2 save raw info data e.g. data from GraphQL API
            (code-review--stage-time "db raw-infos write"
              (code-review-db--pullreq-raw-infos-update
               (if news
                   ;; `a' has no a-cons: plain cons of the (KEY . VALUE) pair
                   (cons (cons 'new-since-last-review news) fixed-infos)
                 fixed-infos)))
            ;; phase 13 slice 2: expire the read-tracking marks the new
            ;; diff invalidated (Bitbucket has no Viewed API: local only)
            (code-review--stage-time "viewed expire"
              (code-review-viewed--expire (a-get news 'files)))))
        (deferred:nextc it
          (lambda (_)
            ;; 1.3. trigger renders
            (progress-reporter-update progress 5)
            (code-review--stage-time "render"
              (let ((code-review-section--just-refetched t))
                (code-review--trigger-hooks buff-name nil msg)))
            (progress-reporter-done progress)))
        (deferred:error it #'code-review--report-build-error)))))

(defcustom code-review-log-raw-request-responses nil
  "Log the Raw request responses from your VC provider."
  :type 'string
  :group 'code-review)

(defcustom code-review-stage-timing? nil
  "Non-nil means every refresh stage logs its wall-clock seconds to `code-review-log-file'.
Turn it on to find which stage of a large PR's fetch/render blocks
Emacs (the 80%-freeze investigation, 2026-11-05)."
  :type 'boolean
  :group 'code-review)

(defun code-review--report-build-error (err)
  "Log a build-chain ERR and message the user; shared by every build chain."
  (code-review-utils--log
   "code-review--build-buffer"
   (prin1-to-string err))
  (if (and (sequencep err)
           (stringp (-second-item err))
           (string-prefix-p "BUG: Unknown extended header:" (-second-item err)))
      (message "Your PR might have diffs too large. Currently not supported.")
    (message "Got an error from your VC provider. Check `code-review-log-file'.")))

(defun code-review--build-buffer (&optional buf-name commit-focus? msg)
  "Build BUF-NAME set COMMIT-FOCUS? mode to use commit list of hooks.
If you want to provide a MSG for the end of the process.
BUF-NAME defaults to the per-PR buffer name."
  (let ((buff-name (or buf-name (code-review-pr-buffer-name))))
    (if (not code-review-section-full-refresh?)
        (code-review--trigger-hooks buff-name commit-focus? msg)
      (let ((obj (code-review-db-get-pullreq))
            (progress (make-progress-reporter "Fetch diff PR..." 1 6)))
        (progress-reporter-update progress 1)
        (deferred:$
         (deferred:parallel
          (lambda () (code-review-diff-deferred obj))
          (lambda () (code-review-infos-deferred obj))
          (lambda () (code-review-infos-deferred obj t)))
         (deferred:nextc it
                         (lambda (x)
                           (when code-review-log-raw-request-responses
                             (code-review-utils--log
                              "code-review--build-buffer: [DIFF]"
                              (prin1-to-string (-first-item x)))
                             (code-review-utils--log
                              "code-review--build-buffer: [INFOS_main]"
                              (prin1-to-string (-second-item x)))
                             (code-review-utils--log
                              "code-review--build-buffer: [INFOS_fallback]"
                              (prin1-to-string (-third-item x))))

                           (progress-reporter-update progress 2)
                           (if (code-review--auth-token-set? obj x)
                               (progn
                                 (progress-reporter-done progress)
                                 (message "Required %s token. Look at the README for how to setup your Personal Access Token"
                                          (cond
                                           ((code-review-github-repo-p obj)
                                            "Github")
                                           ((code-review-gitlab-repo-p obj)
                                            "Gitlab")
                                           (t "Unknown"))))
                             (code-review--internal-build obj progress x buff-name msg))))
         (deferred:error it #'code-review--report-build-error))))))

;;; * commit buffer
;;; Rebuild commit buffer focusing on a single commit's diff.
(defun code-review-section--build-commit-buffer (buff-name)
  "Build commit buffer review given by BUFF-NAME.
Fetches the commit diff using the backend and renders the buffer
with commit-focused hooks and keybindings."
  (let* ((obj (code-review-db-get-pullreq))
         (progress (make-progress-reporter "Fetch commit diff..." 1 3)))
    (progress-reporter-update progress 1)
    (deferred:$
     (code-review-commit-diff-deferred obj)
     (deferred:nextc it
                     (lambda (res)
                       ;; Save raw diff data into DB and render using commit hooks
                       (progress-reporter-update progress 2)
                       (code-review-db--pullreq-raw-diff-update
                        (code-review-utils--clean-diff-prefixes
                         (a-get res 'message)))
                       (progress-reporter-update progress 3)
                       (code-review--trigger-hooks buff-name t)
                       (progress-reporter-done progress)))
     (deferred:error it
                     (lambda (err)
                       (code-review-utils--log
                        "code-review-section--build-commit-buffer"
                        (prin1-to-string err))
                       (message "Got an error while fetching commit diff. See `code-review-log-file'."))))))






;;; Patch line helpers (skip review UI lines inside hunks)

(defun code-review--section-in-review-subsection-p (&optional section)
  "Return non-nil when SECTION (or current section) is inside a review UI subsection.
Detects comment/reply/local/reactions/outdated comment sections which render
non-patch lines inside hunks."
  (let ((cur (or section (magit-current-section)))
        found)
    (while (and cur (not found))
      (setq found (or (and (fboundp 'code-review-code-comment-section-p)
                           (code-review-code-comment-section-p cur))
                      (and (fboundp 'code-review-reply-comment-section-p)
                           (code-review-reply-comment-section-p cur))
                      (and (fboundp 'code-review-local-comment-section-p)
                           (code-review-local-comment-section-p cur))
                      (and (fboundp 'code-review-reactions-section-p)
                           (code-review-reactions-section-p cur))
                      (and (fboundp 'code-review-outdated-comment-section-p)
                           (code-review-outdated-comment-section-p cur))))
      (setq cur (and (slot-boundp cur 'parent) (oref cur parent))))
    found))

(defun code-review--patch-line-p ()
  "Return non-nil if point is on a patch line inside a Magit hunk.
Skips lines that belong to code-review comment UI subsections."
  (and (magit-hunk-section-p (magit-current-section))
       (not (code-review--section-in-review-subsection-p))
       (let ((c (char-after (line-beginning-position))))
         (or (eq c ?\s) (eq c ?+) (eq c ?-)))))

(defun code-review--hunk-content-start (hunk)
  "Return buffer position of first content line for HUNK (line after header)."
  (save-excursion
    (goto-char (marker-position (oref hunk start)))
    (forward-line 1)
    (line-beginning-position)))

(defun code-review--nearest-patch-line-in-hunk (hunk &optional pos)
  "Find nearest patch line position (BOL) within HUNK from POS (default point).
Prefers previous patch line; if none, uses next patch line; returns nil if none."
  (let ((here (or pos (point)))
        prev next)
    (save-excursion
      ;; Search backward within hunk bounds
      (goto-char here)
      (while (and (>= (point) (marker-position (oref hunk start)))
                  (not prev))
        (when (code-review--patch-line-p)
          (setq prev (line-beginning-position)))
        (forward-line -1))
      ;; Search forward within hunk bounds
      (goto-char here)
      (while (and (< (point) (marker-position (oref hunk end)))
                  (not next))
        (when (code-review--patch-line-p)
          (setq next (line-beginning-position)))
        (forward-line 1)))
    (or prev next)))

(defun code-review--count-patch-advances (hunk start-pos end-pos)
  "Count old/new advances across patch lines from START-POS up to END-POS in HUNK.
Returns cons (OLD . NEW) where OLD counts lines with ' ' or '-', and NEW counts
lines with ' ' or '+'. END-POS is exclusive. Review UI lines are ignored."
  (let ((old 0) (new 0))
    (save-excursion
      (goto-char start-pos)
      (while (< (point) end-pos)
        (when (code-review--patch-line-p)
          (pcase (char-after (line-beginning-position))
            (?\s (setq old (1+ old) new (1+ new)))
            (?+  (setq new (1+ new)))
            (?-  (setq old (1+ old)))))
        (forward-line 1)))
    (cons old new)))








(declare-function difftastic-git-diff-range "difftastic"
                  (&optional rev-or-range args files))

;;; In-place updates (no full re-render)
;;
;; Submitting a review or a single comment changes exactly ONE kind of
;; thing on screen: the "by YOU" local comment sections become sent
;; comments.  A full `code-review--build-buffer' re-fetches and
;; re-washes everything for that; these helpers edit the live buffer
;; surgically instead (the 2026-10-29 heading-surgery rules: never
;; rewrite a whole heading span, carry the neighbor's properties).

(defun code-review-section--find-section (buf pred)
  "The first magit-section in BUF matching PRED, or nil."
  (let (found)
    (with-current-buffer buf
      (magit-map-sections
       (lambda (s)
         (when (and (not found) (funcall pred s))
           (setq found s)))))
    found))

(defun code-review-section--by-you-heading-regexp ()
  "The heading text a local or reply comment section renders with."
  "\\(Comment\\|Reply\\) by YOU: ")

(defun code-review-section--mark-comment-sent-in-place (buff-name section)
  "Rewrite SECTION's \"by YOU\" heading to the sent style, in place.
SECTION lives in BUFF-NAME; its heading text is replaced with the
\"just now\" style a freshly submitted comment carries, keeping the
neighbor's text properties.  Returns non-nil when edited."
  (let ((start (and (buffer-live-p (get-buffer buff-name))
                    (ignore-errors (oref section start)))))
    (when (and start
               (memq (oref section type)
                     '(code-review-local-comment-section
                       code-review-reply-comment-section))
               ;; AGENT comments were never sent: leave their
               ;; [AGENT] heading untouched (only local-comment
               ;; sections even HAVE the agent? slot)
               (not (and (code-review-local-comment-section-p
                          (oref section value))
                         (oref (oref section value) agent?))))
      (let ((inhibit-read-only t))
        (save-excursion
          (with-current-buffer buff-name
            (goto-char start)
            (let* ((lend (line-end-position))
                   (reply? (eq (oref section type)
                               'code-review-reply-comment-section))
                   (hit (re-search-forward
                         (code-review-section--by-you-heading-regexp)
                         lend t)))
              (when hit
                ;; marker-safe surgery: insert the new text AFTER the
                ;; old span first, then delete the old span -- a plain
                ;; delete-then-insert would drag the section's
                ;; insertion-type-t start marker PAST the new text
                ;; (the 2026-10-29 heading gotcha)
                (let* ((beg (match-beginning 0))
                       (end (match-end 0))
                       (props (text-properties-at beg)))
                  (goto-char end)
                  (insert (apply #'propertize
                                 (if reply? "Reply, just now: " "You, just now: ")
                                 props))
                  (delete-region beg end)))
              hit)))))))

(defun code-review-section--mark-local-comments-sent (buff-name)
  "Mark EVERY pending local/reply comment section in BUFF-NAME sent.
The in-place equivalent of the full re-render a review submission
used to trigger.  Walks SECTIONS (never raw text — a comment body
quoting \"Comment by YOU\" must not be touched).  Returns the
number of headings rewritten."
  (let ((sent 0))
    (when (get-buffer buff-name)
      (with-current-buffer buff-name
        (magit-map-sections
         (lambda (s)
           (when (code-review-section--mark-comment-sent-in-place
                  buff-name s)
             (setq sent (1+ sent))))))
      sent)))

(provide 'code-review-section)
;;; code-review-section.el ends here
