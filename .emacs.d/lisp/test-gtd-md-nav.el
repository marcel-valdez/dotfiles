;;; test-gtd-md-nav.el --- ERT tests for gtd-md-nav.el -*- lexical-binding: t; -*-
;; Governing: SPEC-0002, REQ-0005

;;; Commentary:
;; Headless batch ERT tests verifying `gtd-md-nav.el' opt-in gating, drift-healed
;; resolution, career-level false-positive rejection, `eldoc' formatting,
;; unsaved-buffer jump fallback, `markdown-follow-link-functions', `xref'
;; definitions/references, and configurable `gtd.org' buffer activation.

;;; Code:

(require 'ert)
(require 'json)
(require 'gtd-md-nav)

(defun test-gtd-md-nav--write-fixture (dir &optional enabled)
  "Create a temporary GTD workspace in DIR with sidecar index and sample docs."
  (let* ((gtd-dir (expand-file-name ".gtd" dir))
         (ledger (expand-file-name "gtd.org" dir))
         (daily (expand-file-name "DAILY_SCHEDULE.md" dir))
         (cfg (expand-file-name "config.toml" dir))
         (idx (expand-file-name "task_index.json" gtd-dir)))
    (make-directory gtd-dir t)
    (with-temp-file ledger
      (insert "* Projects :WORK:\n"
              "\n\n\n"
              "** DOING [#0] Refactor API Router :CURRENT:\n"
              "   DEADLINE: <2026-12-04 Fri>\n"
              "   :PROPERTIES:\n"
              "   :ID: refactor-api-router\n"
              "   :END:\n"
              "   - [ ] Run integration test suite\n"
              "*** TODO Follow-up docs :NEXT:\n"))
    (with-temp-file daily
      (insert "# Daily Plan\n\n"
              "1. Refactor API Router ([L2](gtd.org#L2))\n"
              "- Maintain L5 SWE baseline and L6 Impact\n"
              "- Legacy ref L2\n"))
    (when enabled
      (with-temp-file cfg
        (insert "[task_index]\nenabled = true\n"
                "[emacs]\nenabled = true\neldoc_multiline = true\n")))
    (with-temp-file idx
      (insert
       (json-encode
        `((schema_version . 1)
          (ledger_filename . "gtd.org")
          (tasks
           . ((projects-root
               . ((org_id . "projects-root")
                  (line . 1)
                  (title . "Projects")
                  (raw_heading . "* Projects :WORK:")
                  (state . "")
                  (ancestors . [])
                  (children_ids . ["refactor-api-router"])))
              (refactor-api-router
               . ((org_id . "refactor-api-router")
                  (line . 5)
                  (title . "Refactor API Router")
                  (raw_heading . "** DOING [#0] Refactor API Router :CURRENT:")
                  (state . "DOING")
                  (priority . "0")
                  (deadline . "2026-12-04")
                  (ancestors . ["Projects"])
                  (parent_id . "projects-root")
                  (children_ids . ["followup-docs"])
                  (dod_remaining . ["Run integration test suite"])
                  (dod_total . 2)
                  (latest_logbook . "State \"DOING\" from \"TODO\"")
                  (refs . ["PR #42"])
                  (ai_summary . "Consolidate middleware + integration tests.")))
              (followup-docs
               . ((org_id . "followup-docs")
                  (line . 11)
                  (title . "Follow-up docs")
                  (raw_heading . "*** TODO Follow-up docs :NEXT:")
                  (state . "TODO")
                  (ancestors . ["Projects" "Refactor API Router"])
                  (parent_id . "refactor-api-router")
                  (children_ids . [])))))
          (line_map . ((L1 . "projects-root")
                       (L5 . "refactor-api-router")
                       (L11 . "followup-docs")))
          (doc_refs . ((DAILY_SCHEDULE.md . ((L2 . "refactor-api-router")))))
          (doc_mentions
           . ((refactor-api-router
               . [((doc . "DAILY_SCHEDULE.md")
                   (line . 3)
                   (text . "1. Refactor API Router ([L2](gtd.org#L2))"))])))))))
    (list :root dir :ledger ledger :daily daily)))

;; Governing: SPEC-0002, REQ-0002, REQ-0005
(ert-deftest test-gtd-md-nav-inert-when-not-opted-in ()
  "Verify `gtd-md-nav-opted-in-p' returns nil when no opt-in config exists."
  (let* ((tmp (make-temp-file "gtd-nav-off-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (unwind-protect
        (let ((fix (test-gtd-md-nav--write-fixture tmp nil)))
          (should-not (gtd-md-nav-opted-in-p (plist-get fix :daily)))
          (should-not (gtd-md-nav-opted-in-p (plist-get fix :ledger))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005
(ert-deftest test-gtd-md-nav-drift-healed-eldoc-and-false-positives ()
  "Verify shifted L2 -> live L5 hover card and zero hover on L5 SWE / L6 Impact."
  (let* ((tmp (make-temp-file "gtd-nav-eldoc-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp))
         (gtd-md-nav--index-cache (make-hash-table :test 'equal)))
    (unwind-protect
        (let ((fix (test-gtd-md-nav--write-fixture tmp t)))
          (with-current-buffer (find-file-noselect (plist-get fix :daily))
            (unwind-protect
                (progn
                  (gtd-md-nav-mode 1)
                  ;; Cursor on standard Markdown link `[L2](gtd.org#L2)` -> live L5.
                  (goto-char (point-min))
                  (search-forward "[L2](gtd.org#L2)")
                  (backward-char 4)
                  (let ((captured nil))
                    (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                    (should captured)
                    (should (string-match-p "gtd\\.org:L5" captured))
                    (should (string-match-p "DOING #0 | DL 2026-12-04" captured))
                    (should (string-match-p "Consolidate middleware \\+ integration tests\\." captured))
                    (should (string-match-p "Remaining DoD: 1/2" captured)))
                  ;; Cursor on `L5` in `L5 SWE` -> nil (zero false hover).
                  (goto-char (point-min))
                  (search-forward "L5 SWE")
                  (goto-char (match-beginning 0))
                  (let ((captured nil))
                    (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                    (should-not captured))
                  ;; Cursor on `L6` in `L6 Impact` -> nil.
                  (goto-char (point-min))
                  (search-forward "L6 Impact")
                  (goto-char (match-beginning 0))
                  (let ((captured nil))
                    (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                    (should-not captured)))
              (kill-buffer (current-buffer)))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005
(ert-deftest test-gtd-md-nav-xref-definitions-references-and-unsaved-fallback ()
  "Verify xref definitions, references (parent/child/mentions), and unsaved buffer drift."
  (let* ((tmp (make-temp-file "gtd-nav-xref-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp))
         (gtd-md-nav--index-cache (make-hash-table :test 'equal)))
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-fixture tmp t))
               (ledger-buf (find-file-noselect (plist-get fix :ledger)))
               (daily-buf (find-file-noselect (plist-get fix :daily))))
          (unwind-protect
              (progn
                ;; Simulate 5 unsaved lines inserted at top of gtd.org (L5 -> L10).
                (with-current-buffer ledger-buf
                  (goto-char (point-min))
                  (insert "\n\n\n\n\n"))
                (with-current-buffer daily-buf
                  (gtd-md-nav-mode 1)
                  (goto-char (point-min))
                  (search-forward "[L2](gtd.org#L2)")
                  (backward-char 4)
                  (let* ((id (xref-backend-identifier-at-point 'gtd-md-nav))
                         (defs (xref-backend-definitions 'gtd-md-nav id))
                         (refs (xref-backend-references 'gtd-md-nav id)))
                    (should (equal id "refactor-api-router"))
                    (should (= (length defs) 1))
                    (should (= (xref-file-location-line
                                (xref-item-location (car defs)))
                               10))
                    ;; References: TASK + PARENT + CHILD + MENTION = 4 items.
                    (should (= (length refs) 4))
                    ;; Test markdown-follow-link-functions hook lands on line 10.
                    (should (gtd-md-nav-follow-link "gtd.org#L2"))
                    (should (equal (buffer-file-name) (plist-get fix :ledger)))
                    (should (= (line-number-at-pos (point)) 10)))))
            (when (buffer-live-p ledger-buf)
              (with-current-buffer ledger-buf (set-buffer-modified-p nil))
              (kill-buffer ledger-buf))
            (when (buffer-live-p daily-buf)
              (kill-buffer daily-buf))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005
(ert-deftest test-gtd-md-nav-activates-on-configurable-ledger-file ()
  "Verify `gtd-md-nav-maybe-enable' activates on `gtd.org' and resolves heading refs."
  (let* ((tmp (make-temp-file "gtd-nav-org-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp))
         (gtd-md-nav--index-cache (make-hash-table :test 'equal)))
    (unwind-protect
        (let ((fix (test-gtd-md-nav--write-fixture tmp t)))
          (with-current-buffer (find-file-noselect (plist-get fix :ledger))
            (unwind-protect
                (progn
                  (gtd-md-nav-maybe-enable)
                  (should gtd-md-nav-mode)
                  (goto-char (point-min))
                  (search-forward "Refactor API Router")
                  (should (equal (xref-backend-identifier-at-point 'gtd-md-nav)
                                 "refactor-api-router"))
                  (should (= (length (xref-backend-references 'gtd-md-nav "refactor-api-router"))
                             4)))
              (kill-buffer (current-buffer)))))
      (delete-directory tmp t))))

(provide 'test-gtd-md-nav)
;;; test-gtd-md-nav.el ends here
