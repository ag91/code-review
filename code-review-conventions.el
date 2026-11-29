;;; code-review-conventions.el --- Repository conventions and their primitives -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Andrea <andrea-dev@hotmail.com>
;;
;; This file is part of code-review.
;;
;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the Free Software Foundation; either version 3,
;; or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; For a full copy of the GNU General Public License
;; see <http://www.gnu.org/licenses/>.

;;; Commentary:

;;  ONE concern: the repository CONVENTIONS this mode reads and
;;  writes, plus the small git/parse primitives that reading them
;;  needs.
;;
;;  Virality: `code-review-install-conventions' appends a
;;  CONVENTIONS block (idempotent, sentinel-marked) to the
;;  repository's AGENTS.md — every AI agent working in the repo
;;  reads it before touching anything, so agents author criteria
;;  blocks and test tags THEMSELVES, correctly formatted, with
;;  zero new tooling on their side.  A version bump REPLACES an
;;  older block in place, so two generations never coexist.
;;
;;  The shared primitives below are the low level of the criteria
;;  stack (`code-review-criteria*.el'): one bounded `git' runner,
;;  the repository resolver for interactive commands, and the two
;;  parsers (comma/newline value lists, YAML-shaped front matter).
;;  Every one of them is bounded and never signals into a render.
;;
;;  HISTORY: this file is what remains of `code-review-registry.el'
;;  (the phase 22 incident registry).  The incident machinery was
;;  DELETED on 2026-11-28 — the write side was never used once and
;;  its read side had no data to read; see the "Rethinking the
;;  incident flow" section of Improvements.org for the benefit
;;  analysis, the measurement and the candidate shape (an incident
;;  as a regression test, not as a registry entry).  The primitive
;;  names keep the `code-review-conventions--' prefix; the old
;;  `code-review-registry--' names are gone.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'code-review-utils)

;; Buffer-side glue talks to the repo layer without requiring it
;; (dependency order: this file stays below it).
(defvar code-review-repo-worktree)         ; code-review-repo.el

(defcustom code-review-conventions-max-file-bytes 262144
  "Byte cap for a file the conventions installer rewrites.
A larger AGENTS.md/CONTRIBUTING.md is left alone (`skipped') —
the installer never reads an unbounded file."
  :type 'natnum
  :group 'code-review)

(defconst code-review-conventions--sentinel
  "<!-- code-review-conventions v4 -->"
  "Sentinel marking an installed conventions block (idempotency).
v4: the incident-registry section is gone (the phase 22 registry
was deleted); the criteria model is unchanged from v3 — the EARS
sentence is the FIRST LINE of the test's own description (the
docstring), the `;;; req-' block carries the machine keys only.
v2 described the sentence-in-comment-block shape; v1 the
spec-file shape.  The installer REPLACES an older version's block
in place (a bump must not leave two generations behind).")

;;; The shared primitives (bounded git, repo resolution, parsing)

(defun code-review-conventions--git (repo &rest args)
  "Run git ARGS in REPO and return its stdout, or nil on failure.
One bounded subprocess; stderr is discarded on purpose (a failed
call reads as no data, never as a signal)."
  (with-temp-buffer
    (let ((code (apply #'call-process "git" nil (list (current-buffer) nil)
                      nil
                      (append (list "-C" (expand-file-name repo)) args))))
      (and (zerop code)
           (string-trim-right
            (buffer-substring-no-properties (point-min) (point-max)))))))

(defun code-review-conventions--repo-dir ()
  "The repository directory for interactive commands.
The review buffer's worktree when in one, else the repository
root of `default-directory' (magit's resolver, feature-detected),
else nil."
  (or (bound-and-true-p code-review-repo-worktree)
      (let ((root (and (fboundp 'magit-toplevel) (magit-toplevel))))
        (and root (file-directory-p root) root))))

(defun code-review-conventions--split-values (value)
  "Split a VALUE into its items.
Comma- or newline-separated, surrounding [...] stripped, items
trimmed, empties dropped.  nil for a nil/blank value.  Pure."
  (let* ((v (and value (string-trim value)))
         (v (if (and v (> (length v) 1)
                      (string-prefix-p "[" v) (string-suffix-p "]" v))
                (substring v 1 -1)
              v)))
    (and v (not (string-empty-p v))
         (delete "" (mapcar #'string-trim (split-string v "[,\n]+"))))))

(defun code-review-conventions--first-value (value)
  "The first item of VALUE (see `--split-values'), or nil."
  (car (code-review-conventions--split-values value)))

(defun code-review-conventions--fm-key (key)
  "Front-matter KEY string to plist keyword."
  (pcase key
    ("id" :id) ("title" :title) ("date" :date)
    ("invariant" :invariant) ("req" :invariant)
    ("tests" :tests) ("paths" :paths) ("pr" :pr)
    (_ (intern (concat ":" key)))))

(defun code-review-conventions--parse-front-matter (text)
  "Front-matter plist of TEXT.
YAML-shaped: `---' delimited `key: value' lines, values may be
[comma-separated] lists.  nil when TEXT has no closed front
matter.  Pure."
  (when (and text (string-prefix-p "---\n" text))
    (let ((plist nil)
          (closed nil))
      (dolist (line (cdr (split-string text "\n")))
        (cond
         (closed nil)
         ((string= line "---") (setq closed t))
         ((string-match "\\`\\([a-z-]+\\):[ \t]*\\(.*\\)[ \t]*\\'" line)
          (setq plist (plist-put plist
                                (code-review-conventions--fm-key
                                 (match-string 1 line))
                                (match-string 2 line))))))
      (and closed plist plist))))

;;; The conventions installer (virality)

(defun code-review-conventions-text ()
  "The conventions block appended to AGENTS.md/CONTRIBUTING.md.
Factual for what exists today (the definition-in-test criteria
model).  Pure."
  (concat
   code-review-conventions--sentinel "\n"
   "\n"
   "## Code review conventions\n"
   "\n"
   "### Criteria (requirements)\n"
   "\n"
   "- The EARS DEFINITION is the FIRST LINE of the test's own\n"
   "  DESCRIPTION: the docstring of the primary guard test in\n"
   "  ERT (`WHEN ... THE SYSTEM SHALL ...`) — a `C-h f` bonus,\n"
   "  readable with zero tooling; a standardized comment block\n"
   "  above the test carries the MACHINE KEYS only: `covers:`\n"
   "  (paths), `covers-fn:` (functions), `enforcement:`\n"
   "  (test|runtime|convention), and an optional `incident: <id>`\n"
   "  tag naming the entry in YOUR incident tracker when the\n"
   "  requirement exists because of one.\n"
   "- Every requirement binds to its guard tests: the req id\n"
   "  appears in the ERT test name (`file/req-<id>-description`)\n"
   "  and in the `;;; req-<id>:` block header above the primary\n"
   "  test.\n"
   "- The id is stable and date-numbered (`YYYY-MM-DD-NNN`);\n"
   "  local tool state (priorities, notes) lives in the untracked\n"
   "  `specs/index.md`, never in test source.\n"
   "- A criterion states a USER-VISIBLE SYSTEM OUTCOME, never an\n"
   "  interface detail — no keybindings, command names, section\n"
   "  shapes or faces in a criterion (those are documentation;\n"
   "  the WHEN names what the user does or the state of the\n"
   "  world, the SHALL names what the system does about it).\n"
   "  Editing the definition (the EARS docstring or the block)\n"
   "  IS editing the requirement: review diffs that touch `;;;\n"
   "  req-` blocks or EARS docstrings as SPEC CHANGES.\n"
   "\n"
   "### If you are an AI agent working in this repository\n"
   "\n"
   "- Author req blocks in tests and test tags yourself, in the\n"
   "  formats above, as part of the change.\n"
   "- A fix for a production incident leaves a REGRESSION TEST\n"
   "  behind, with the incident tracker's id in its `incident:`\n"
   "  tag — the test is the durable artifact, not a document.\n"
   "<!-- end code-review-conventions v4 -->\n"))

(defun code-review-conventions--install-into (file)
  "Install the conventions block into FILE (idempotent).
A file carrying the CURRENT sentinel is left alone (`present');
a file carrying an OLDER version's block is UPDATED in place
(the stale block is replaced — a version bump must not leave two
generations of the text behind); otherwise the block is
appended.  Return `installed', `updated', `present' or
`skipped' (byte cap)."
  (let ((size (or (file-attribute-size (file-attributes file)) 0)))
    (if (>= size code-review-conventions-max-file-bytes)
        'skipped
      (with-temp-file file
        (when (file-exists-p file)
          (insert-file-contents file))
        (cond
         ;; current version: nothing to do
         ((string-match-p
           (regexp-quote code-review-conventions--sentinel)
           (buffer-string))
          'present)
         ;; an OLDER conventions block: replace it in place
         ((progn
            (goto-char (point-min))
            (re-search-forward
             "<!-- code-review-conventions[[:space:]]" nil t))
          (let ((beg (match-beginning 0))
                (end (progn
                       (re-search-forward
                        "<!-- end code-review-conventions[^>]*-->"
                        nil t)
                       (match-end 0))))
            ;; drop the stale block plus ONE blank line after it
            (when (eq (char-after end) ?\n)
              (setq end (1+ end)))
            (delete-region beg end)
            (goto-char beg)
            (unless (or (zerop (buffer-size)) (eq (char-before) ?\n))
              (insert "\n"))
            (insert "\n" (code-review-conventions-text)))
          'updated)
         ;; fresh install: append
         (t
          (goto-char (point-max))
          (unless (or (zerop (buffer-size)) (eq (char-before) ?\n))
            (insert "\n"))
          (insert "\n" (code-review-conventions-text))
          'installed))))))

;;;###autoload
(defun code-review-install-conventions (&optional arg)
  "Install the code-review conventions block into AGENTS.md.
Idempotent (sentinel-marked — run it twice, nothing happens).
With ARG non-nil, also install into CONTRIBUTING.md.  Uses the
review buffer's worktree when in one, else the repository of
`default-directory'."
  (interactive "P")
  (let ((repo (code-review-conventions--repo-dir)))
    (unless repo (user-error "No repository here (worktree or repo root)"))
    (dolist (name (if arg '("AGENTS.md" "CONTRIBUTING.md") '("AGENTS.md")))
      (let ((file (expand-file-name name repo)))
        (message "code-review: conventions %s in %s"
                 (code-review-conventions--install-into file) file)))))

(provide 'code-review-conventions)
;;; code-review-conventions.el ends here
