;;; code-review-actions-test.el --- ERT tests for interactive actions -*- lexical-binding: t; -*-

;; Phase 6 (PR lifecycle): the local-review read-only guards must
;; fire before any DB or network access.

(require 'ert)
(require 'code-review-actions)
(require 'code-review-comment)
(require 'code-review-db)
(require 'code-review-test-helpers)

(ert-deftest code-review-actions-test/local-review-lifecycle-guards ()
  "Reopen, draft toggle and remote comment edit refuse local reviews."
  (let ((orig (symbol-function 'code-review-db-local-pr-p)))
    (unwind-protect
        (progn
          (fset 'code-review-db-local-pr-p (lambda () t))
          (should-error (code-review-reopen-pr) :type 'user-error)
          (should-error (code-review-toggle-pr-draft) :type 'user-error)
          (should-error (code-review-edit-remote-comment-at-point) :type 'user-error))
      (fset 'code-review-db-local-pr-p orig))))

(ert-deftest code-review-actions-test/kill-comments-numbered-list ()
  "Comments become a numbered list, oldest first, with inline context."
  (let* ((alice (a-alist 'author (a-alist 'login "alice")
                         'body "top-level one\nsecond line"
                         'createdAt "2026-09-23T10:00:00Z"))
         (inline (a-alist 'body "inline note"
                         'bodyHTML "<p>i</p>"
                         'path "models/marts/_marts.yml"
                         'line 42
                         'outdated t
                         'createdAt "2026-09-23T11:30:00Z"))
         (resolved-note (a-alist 'body "this one is resolved"
                                 'bodyHTML "<p>r</p>"
                                 'path "models/marts/_marts.yml"
                                 'line 7
                                 'threadId "T_1"
                                 'isResolved t
                                 'createdAt "2026-09-23T12:00:00Z"))
         (bob (a-alist 'author (a-alist 'login "bob")
                       'body ""
                       'bodyHTML ""
                       'createdAt "2026-09-23T11:00:00Z"
                       'comments (a-alist 'nodes (list inline resolved-note))))
         (carol (a-alist 'author (a-alist 'login "carol")
                         'body "review summary"
                         'bodyHTML "<p>s</p>"
                         'createdAt "2026-09-24T09:00:00Z"
                         'comments (a-alist 'nodes nil)))
         (infos (a-alist 'title "Backfill orders"
                         'comments (a-alist 'nodes (list alice))
                         'reviews (a-alist 'nodes (list bob carol))))
         (reviews (a-get-in infos '(reviews nodes)))
         (res (code-review-comments--numbered-list infos reviews))
         (text (car res))
         (open-res (code-review-comments--numbered-list infos reviews t))
         (open-text (car open-res)))
    ;; top-level + 2 inline + review summary; empty-bodied review
    ;; summaries are excluded (same filter as the conversation wash)
    (should (equal (cdr res) 4))
    ;; oldest first: alice, bob (inline), bob (resolved), carol
    (should (string-match-p "\\`1\\. alice (" text))
    (should (string-match-p
             "2\\. bob (.*) on models/marts/_marts\\.yml:42 \\[outdated\\]:\n   inline note"
             text))
    (should (string-match-p
             "3\\. bob (.*) on models/marts/_marts\\.yml:7:\n   this one is resolved"
             text))
    (should (string-match-p "4\\. carol (" text))
    ;; multiline body lines indent under the entry
    (should (string-match-p "1\\. alice (.*:\n   top-level one\n   second line" text))
    ;; open-only (C-u): resolved threads are skipped, everything
    ;; that is not a thread (top-level, summaries) stays
    (should (equal (cdr open-res) 3))
    (should-not (string-match-p "this one is resolved" open-text))
    (should (string-match-p "\\`1\\. alice (" open-text))
    (should (string-match-p "3\\. carol (" open-text))
    ;; raw-comments nil falls back to the reviews in raw-infos
    (should (equal (cdr (code-review-comments--numbered-list infos nil))
                   4))
    ;; no comments at all
    (should-not (code-review-comments--numbered-list
                 (a-alist 'comments (a-alist 'nodes nil)
                          'reviews (a-alist 'nodes nil))
                 nil))))

(ert-deftest code-review-actions-test/pr-description-insert ()
  "The popup content renders the PR title plus the body: plain
text inserted, HTML rendered, empty bodies get the fallback."
  (require 'code-review-local)
  (let ((pr (code-review-github-repo
             :owner "foo" :repo "bar" :number 1)))
    (oset pr state "OPEN")
    ;; plain text body
    (oset pr title "Fix orders backfill")
    (oset pr raw-infos (a-alist 'bodyText "The backfill was wrong."))
    (with-temp-buffer
      (code-review-pr-description-insert pr)
      (should (string-match-p "Fix orders backfill" (buffer-string)))
      (should (string-match-p "The backfill was wrong." (buffer-string))))
    ;; empty body: fallback message
    (oset pr raw-infos (a-alist 'bodyText "" 'bodyHTML ""))
    (with-temp-buffer
      (code-review-pr-description-insert pr)
      (should (string-match-p "No description provided."
                              (buffer-string))))
    ;; HTML body: rendered, not inserted raw (shr wraps at
    ;; code-review-fill-column, so allow line breaks)
    (oset pr raw-infos (a-alist 'bodyHTML "<p>Rendered from html</p>"))
    (with-temp-buffer
      (code-review-pr-description-insert pr)
      (should (string-match-p "Rendered[[:space:]\n]*from" (buffer-string)))
      (should-not (string-match-p "<p>" (buffer-string))))
    ;; local review: no forge description, the title is the intent
    (let ((local (code-review-local-diff
                  :owner "local" :repo "myrepo" :number 0 :url nil)))
      (oset local state "LOCAL")
      (oset local title "Commit 5dc7268 (add orders)")
      (with-temp-buffer
        (code-review-pr-description-insert local)
        (should (string-match-p "Commit 5dc7268" (buffer-string)))
        (should (string-match-p "Local review: no forge description"
                                (buffer-string)))))))

(ert-deftest code-review-actions-test/popup-pr-description ()
  "The popup command renders the current PR's description and a
RECREATE refreshes the content for a new PR; with no PR at all
it user-errors instead of exploding."
  (code-review-test--with-db
    ;; no PR yet: friendly error, no signal
    (should-error (code-review-popup-pr-description)
                  :type 'user-error)
    ;; create a PR: popup shows its title and description
    (let ((pr (code-review-github-repo
               :owner "foo" :repo "bar" :number 1)))
      (oset pr state "OPEN")
      (oset pr title "Fix orders backfill")
      (oset pr raw-infos (a-alist 'bodyText "The backfill was wrong."))
      (code-review-db--pullreq-create pr))
    (code-review-popup-pr-description)
    (should (string-match-p
             "Fix orders backfill"
             (with-current-buffer code-review-pr-description-buffer-name
               (buffer-string))))
    (should (string-match-p
             "The backfill was wrong."
             (with-current-buffer code-review-pr-description-buffer-name
               (buffer-string))))
    ;; a new current PR: recreate (dismiss first, however it is
    ;; displayed) refreshes the content for it
    (let ((pr2 (code-review-github-repo
                :owner "foo" :repo "bar" :number 2)))
      (oset pr2 state "OPEN")
      (oset pr2 title "Second PR")
      (oset pr2 raw-infos (a-alist 'bodyText "Other intent."))
      (code-review-db--pullreq-create pr2))
    (let ((win (get-buffer-window code-review-pr-description-buffer-name)))
      (when win (quit-window nil win)))
    (code-review-popup-pr-description)
    (should (string-match-p
             "Other intent."
             (with-current-buffer code-review-pr-description-buffer-name
               (buffer-string))))
    (should-not (string-match-p
                 "The backfill was wrong."
                 (with-current-buffer code-review-pr-description-buffer-name
                   (buffer-string))))
    ;; toggle: with the popup's window visible the command DISMISSES it
    (let ((win (get-buffer-window code-review-pr-description-buffer-name)))
      (when win
        (code-review-popup-pr-description)
        (should-not (get-buffer-window
                     code-review-pr-description-buffer-name))
        ;; and a further call recreates it, content intact
        (code-review-popup-pr-description)
        (should (string-match-p
                 "Other intent."
                 (with-current-buffer code-review-pr-description-buffer-name
                   (buffer-string))))))
    (kill-buffer code-review-pr-description-buffer-name)))

;; covers-fn: code-review-finish-hook
(ert-deftest code-review-actions-test/finish-hook-fires-with-verdict ()
  "A successful verdict submission runs `code-review-finish-hook'
once, with `code-review--finish-verdict' bound; reply-only
submissions never fire it."
  (code-review-test--with-db
    (code-review-db--pullreq-create
     (code-review-github-repo :owner "o" :repo "r" :number "1"))
    (let* ((pr (code-review-db-get-pullreq))
           (buff-name (code-review-pr-buffer-name pr))
           (buf (get-buffer-create buff-name))
           (runs nil)
           (orig-send (symbol-function 'code-review-send-review))
           (orig-replies (symbol-function 'code-review-send-replies))
           (hook-fn (lambda ()
                      (push code-review--finish-verdict runs))))
      (with-current-buffer buf
        (magit-section-mode)
        ;; mark-local-comments-sent walks sections from the root: a
        ;; bare magit buffer has NO root section and the walk dies on
        ;; (oref nil children)
        (let ((inhibit-read-only t))
          (magit-insert-section (code-review--root-section)
            (insert "fake"))))
      (fset 'code-review-send-review
            (lambda (_obj callback) (funcall callback)))
      (fset 'code-review-send-replies
            (lambda (_obj callback) (funcall callback)))
      (add-hook 'code-review-finish-hook hook-fn)
      (unwind-protect
          (progn
            ;; verdict submission: hook fires once with the verdict
            (code-review--submit "APPROVE" "looks good")
            (should (equal runs (list "APPROVE")))
            ;; reply-only submission: NO hook run
            (code-review--submit "APPROVE" nil t)
            (should (equal runs (list "APPROVE"))))
        (remove-hook 'code-review-finish-hook hook-fn)
        (fset 'code-review-send-review orig-send)
        (fset 'code-review-send-replies orig-replies)
        (kill-buffer buf)))))

;; covers-fn: code-review-toggle-agent-comment
(ert-deftest code-review-actions-test/toggle-agent-comment ()
  "`code-review-db--toggle-agent-comment' flips the node's agent?
flag and persists it; an unknown id returns nil without touching
anything."
  (code-review-test--with-db
    (code-review-db--pullreq-create
     (code-review-github-repo :owner "o" :repo "r" :number "1"))
    (code-review-db--pullreq-raw-comments-update
     `((author (login . "me"))
       (state . "LOCAL COMMENT")
       (comments (nodes ((internal-id . "id-1")
                         (bodyText . "finding")
                         (path . "a.py")
                         (local? . t))))))
    (should (eq (code-review-db--toggle-agent-comment "id-1") t))
    (should (a-get
             (car (a-get-in (car (code-review-db--pullreq-raw-comments))
                            '(comments nodes)))
             'agent?))
    (should-not (code-review-db--toggle-agent-comment "id-1"))
    (should-not (a-get
                 (car (a-get-in (car (code-review-db--pullreq-raw-comments))
                                '(comments nodes)))
                 'agent?))
    (should-not (code-review-db--toggle-agent-comment "missing"))))

;; covers-fn: code-review-section-delete-comment
(ert-deftest code-review-actions-test/delete-pending-comment-on-local-review ()
  "C-c C-k deletes a pending local comment on a LOCAL review — a
pure local operation, no forge guard (the phase-6 read-only
guard wrongly refused it: pending comments are the local write
path since phase 25b)."
  (let ((repo (make-temp-file "cr-del-" t)))
    (code-review-test--with-db
      (let* ((obj (code-review-local-diff
                   :owner "local" :repo "cr-del"
                   :number 0 :url nil)))
        (oset obj host repo)
        (oset obj state "LOCAL")
        (oset obj title "Delete test")
        ;; mirror the real entrypoint's row fields: the re-render
        ;; after the delete reads them (ref header, diff args...)
        (oset obj base-ref-name "HEAD")
        (oset obj head-ref-name "working tree")
        ;; the re-render after the delete reads the row's diff
        (oset obj raw-diff
              (concat "diff --git a/lib.py b/lib.py\n"
                      "index 1111111..2222222 100644\n"
                      "--- a/lib.py\n+++ b/lib.py\n"
                      "@@ -1 +1,2 @@\n def one():\n+    return 1\n"))
        (code-review-db--pullreq-create obj)
        (should (code-review-db-local-pr-p))
        (code-review-db--pullreq-raw-comments-update
         `((author (login . "me"))
           (state . "LOCAL COMMENT")
           (comments (nodes ((internal-id . "id-del")
                             (bodyText . "finding")
                             (path . "a.py")
                             (local? . t))))))
        (should (code-review-db--pullreq-raw-comments))
        ;; drive the real command against a minimal review buffer
        (let* ((pr (code-review-db-get-pullreq))
               (buf (get-buffer-create (code-review-pr-buffer-name pr)))
               (target (code-review-local-comment-section
                        :internalId "id-del" :path "a.py"
                        :msg "finding" :line-type "UNCHANGED")))
          (with-current-buffer buf
            (magit-section-mode)
            (let ((inhibit-read-only t))
              (magit-insert-section (code-review--root-section)
                (magit-insert-section (code-review-local-comment-section target)
                  (insert "finding"))))
            ;; point must be ON the comment: the command reads the
            ;; section at point (after the inserts point sits at eob)
            (goto-char (point-min))
            (code-review-section-delete-comment))
          ;; the delete's rebuild drains asynchronously: never let it
          ;; outlive the db reset (the sentinel-re-render lesson)
          (let ((deadline (+ (float-time) 5)))
            (while (and deferred:queue (< (float-time) deadline))
              (sit-for 0.05)))
          (kill-buffer buf)
          (should-not (code-review-db--pullreq-raw-comments)))))))

;; covers-fn: code-review--submit (agent exclusion)
(ert-deftest code-review-actions-test/submit-skips-agent-comments ()
  "The submit collector never picks up AGENT-flagged comments:
they ride to the agent session, not to GitHub."
  (code-review-test--with-db
    (code-review-db--pullreq-create
     (code-review-github-repo :owner "o" :repo "r" :number "1"))
    (let* ((pr (code-review-db-get-pullreq))
           (buff-name (code-review-pr-buffer-name pr))
           (buf (get-buffer-create buff-name))
           (captured nil)
           (orig-send (symbol-function 'code-review-send-review))
           (orig-replies (symbol-function 'code-review-send-replies))
           (normal (code-review-local-comment-section
                    :internalId "id-normal" :path "a.py"
                    :position 3 :msg "ordinary finding"
                    :line-type "UNCHANGED"))
           (agent (code-review-local-comment-section
                   :internalId "id-agent" :path "b.py"
                   :position 5 :msg "agent finding"
                   :line-type "UNCHANGED"
                   :agent? t)))
      (with-current-buffer buf
        (magit-section-mode)
        (let ((inhibit-read-only t))
          (magit-insert-section (code-review--root-section)
            (magit-insert-section (code-review-local-comment-section normal)
              (insert "ordinary finding"))
            (magit-insert-section (code-review-local-comment-section agent)
              (insert "agent finding")))))
      (fset 'code-review-send-review
            (lambda (review-obj _callback) (setq captured review-obj)))
      (fset 'code-review-send-replies #'ignore)
      (unwind-protect
          (progn
            (code-review--submit "COMMENT" "note")
            (should captured)
            (let ((collected (oref captured local-comments)))
              (should (= 1 (length collected)))
              (should (equal (oref (-first-item collected) internal-id)
                             "id-normal"))))
        (fset 'code-review-send-review orig-send)
        (fset 'code-review-send-replies orig-replies)
        (kill-buffer buf)))))

;;; code-review-actions-test.el ends here
