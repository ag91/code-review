;;; code-review-conventions-test.el --- ERT tests for the conventions installer -*- lexical-binding: t; -*-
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

;;  The conventions installer (virality) and the shared primitives
;;  the criteria stack reads repository conventions with.
;;
;;  HISTORY: these tests were part of `code-review-registry-test.el'
;;  (the phase 22 incident registry).  The incident machinery was
;;  deleted — see Improvements.org, "Rethinking the incident flow" —
;;  and the surviving primitives moved to
;;  `code-review-conventions.el'.  The retired req ids of
;;  2026-10-01 are 001..007 (trailers, generation, cache, keyword
;;  detection, incident heat, dead-code exemption) and
;;  req-2026-10-12-004 (local-only entry submission); only
;;  req-2026-10-01-008 (the installer) survives, re-covered here.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'code-review-conventions)

;;; The shared primitives

(ert-deftest code-review-conventions/split-values ()
  "Comma- and newline-separated values split, brackets strip,
blanks drop."
  (should (equal (code-review-conventions--split-values " a.py, b.py ")
                 '("a.py" "b.py")))
  (should (equal (code-review-conventions--split-values "[x, y]") '("x" "y")))
  (should (equal (code-review-conventions--split-values "a.py\nb.py")
                 '("a.py" "b.py")))
  (should (null (code-review-conventions--split-values "   ")))
  (should (null (code-review-conventions--split-values nil)))
  (should (equal (code-review-conventions--first-value "a, b") "a")))

(ert-deftest code-review-conventions/parse-front-matter ()
  "A closed `---' block parses to a plist; an unclosed or absent
one parses to nil."
  (let ((fm (code-review-conventions--parse-front-matter
             "---
id: 2026-047
title: Export race
tests: [a, b]
paths: [src/x.py]
---
body text
")))
    (should (equal (plist-get fm :id) "2026-047"))
    (should (equal (plist-get fm :title) "Export race"))
    (should (equal (plist-get fm :tests) "[a, b]")))
  ;; unclosed front matter: nil
  (should-not (code-review-conventions--parse-front-matter
               "---
id: 2026-047
"))
  ;; no front matter at all: nil
  (should-not (code-review-conventions--parse-front-matter "# plain")))

;;; The installer

;;; req-2026-10-01-008: conventions-install-idempotent
;; covers: code-review-conventions.el
;; covers-fn: code-review-conventions--install-into
;; enforcement: test
(ert-deftest code-review-conventions/req-2026-10-01-008-conventions-idempotent ()
  "WHEN the conventions block is installed into a file a second time THE
SYSTEM SHALL leave the file unchanged."
  (let* ((dir (make-temp-file "cr-conventions-" t))
         (file (expand-file-name "AGENTS.md" dir)))
    (with-temp-file file (insert "# Project\n\nSome rules.\n"))
    (should (eq (code-review-conventions--install-into file) 'installed))
    ;; second install: present, nothing appended
    (should (eq (code-review-conventions--install-into file) 'present))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (should (= 1 (how-many (regexp-quote
                              code-review-conventions--sentinel)
                             (point-min) (point-max))))
      (goto-char (point-min))
      (should (= 1 (how-many "^# Project" (point-min) (point-max))))
      ;; the block documents the criteria vocabulary an agent authors
      (goto-char (point-min))
      (should (search-forward "covers-fn:" nil t))
      ;; and it is fenced: one start sentinel, one end sentinel
      (goto-char (point-min))
      (should (= 1 (how-many "^<!-- end code-review-conventions"
                             (point-min) (point-max)))))))

(ert-deftest code-review-conventions/install-replaces-an-older-version ()
  "A version bump replaces the stale block in place: one sentinel,
no leftover text from the older generation, the surrounding file
untouched."
  (let* ((dir (make-temp-file "cr-conventions-bump-" t))
         (file (expand-file-name "AGENTS.md" dir))
         (old (concat "# Project\n\nSome rules.\n\n"
                      "<!-- code-review-conventions v3 -->\n\n"
                      "## Code review conventions\n\n"
                      "### Incident registry (STALE GENERATION)\n\n"
                      "- Commit trailers are the source of truth.\n"
                      "<!-- end code-review-conventions v3 -->\n\n"
                      "## Trailing notes\n")))
    (with-temp-file file (insert old))
    (should (eq (code-review-conventions--install-into file) 'updated))
    ;; and it is idempotent afterwards
    (should (eq (code-review-conventions--install-into file) 'present))
    (with-temp-buffer
      (insert-file-contents file)
      (let ((text (buffer-substring-no-properties
                   (point-min) (point-max))))
        (should (= 1 (cl-count-if
                      (lambda (line)
                        (string-prefix-p "<!-- code-review-conventions" line))
                      (split-string text "\n"))))
        ;; the stale generation is gone, both generations' text with it
        (should-not (string-match-p "STALE GENERATION" text))
        (should-not (string-match-p "source of truth" text))
        ;; the file's own content survives on both sides
        (should (string-match-p "^# Project" text))
        (should (string-match-p "^## Trailing notes" text))
        ;; the current block is installed
        (should (string-match-p
                 (regexp-quote code-review-conventions--sentinel) text))))))

(ert-deftest code-review-conventions/install-skips-an-oversized-file ()
  "A file over the byte cap is left alone (`skipped'): the
installer never rewrites an unbounded file."
  (let* ((dir (make-temp-file "cr-conventions-cap-" t))
         (file (expand-file-name "AGENTS.md" dir))
         (code-review-conventions-max-file-bytes 64))
    (with-temp-file file (insert (make-string 4096 ?x)))
    (should (eq (code-review-conventions--install-into file) 'skipped))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (should (= (buffer-size) 4096))
      (should-not (search-forward "code-review-conventions" nil t)))))

(ert-deftest code-review-conventions/text-carries-no-incident-registry ()
  "The installed block describes the criteria model only: the
deleted phase 22 registry (trailers, generated incidents/) is not
reinstalled into anybody's AGENTS.md."
  (let ((text (code-review-conventions-text))
        ;; case-sensitive on purpose: the block legitimately mentions
        ;; the lowercase `incident:' KEY of a req block
        (case-fold-search nil))
    (should (string-match-p "### Criteria (requirements)" text))
    (should-not (string-match-p "Incident:" text))
    (should-not (string-match-p "### Incident" text))
    (should-not (string-match-p "incidents/" text))
    (should-not (string-match-p "code-review-registry" text))
    (should-not (string-match-p "trailers are the source of truth" text))
    ;; the surviving incident hook is the req block's `incident:' KEY
    (should (string-match-p "`incident: <id>`" text))
    ;; start and end sentinels agree on the version
    (should (string-match-p
             (regexp-quote code-review-conventions--sentinel) text))
    (should (string-match-p
             (concat "<!-- end "
                     (regexp-quote
                      (string-trim code-review-conventions--sentinel
                                   "<!-- " " -->"))
                     " -->")
             text))))
