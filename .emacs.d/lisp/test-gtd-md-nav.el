;;; test-gtd-md-nav.el --- ERT tests for gtd-md-nav.el -*- lexical-binding: t; -*-
;; Governing: SPEC-0002, REQ-0002, REQ-0005, REQ-0007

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

;;; External Reference Fixtures & Tests (SPEC-0002, REQ-0005, REQ-0007)

(defun test-gtd-md-nav--write-ext-fixture (dir &optional ext-enabled extra-toml)
  "Create workspace in DIR with external refs and optional EXT-ENABLED."
  (let* ((gtd-dir (expand-file-name ".gtd" dir))
         (ledger (expand-file-name "gtd.org" dir))
         (daily (expand-file-name "DAILY_SCHEDULE.md" dir))
         (other (expand-file-name "NOTES.md" dir))
         (cfg (expand-file-name "config.toml" dir))
         (idx (expand-file-name "task_index.json" gtd-dir))
         (ext-cache (expand-file-name "external_cache.json" gtd-dir))
         (mock-cli (expand-file-name "mock_task_index.py" dir))
         (log-file (expand-file-name "mock_invocations.jsonl" dir)))
    (make-directory gtd-dir t)
    (with-temp-file ledger
      (insert "* Projects :WORK:\n"
              "\n\n\n"
              "** DOING [#0] Refactor API Router cl/123 :CURRENT:\n"
              "   DEADLINE: <2026-12-04 Fri>\n"
              "   :PROPERTIES:\n"
              "   :ID: refactor-api-router\n"
              "   :END:\n"
              "   - [ ] Run integration test suite\n"
              "*** TODO Follow-up docs :NEXT:\n"
              "    - Doc: https://docs.google.com/document/d/1LocalOrgDocId123456/edit\n"
              "    - Comment: doco.local1\n"
              "*** TODO Long Doco Ref :NEXT:\n"
              "    - Ref: doco.A1b2C3d4E5f6G7h8I9j0\n"
              "    - Sheet: 01234567890123456789 1RealBareDriveId2345\n"))
    (with-temp-file daily
      (insert "# Daily Plan\n\n"
              "1. Refactor API Router ([L2](gtd.org#L2))\n"
              "- Padded ([L2]( gtd.org#L2 )) and [[ gtd.org#L2][L2]]\n"
              "- Fix [L5 cleanup](https://critique.corp.google.com/cl/123)\n"
              "- Ignore [L5 foo](https://example.com) and [L5](go/bar)\n"
              "- Org links [[https://b.corp.google.com/issues/456][Bug 456]] and [[https://critique.corp.google.com/cl/789]]\n"
              "- Org non-ext [[go/bar][L5 org]] and [[https://example.com][L5 ex]]\n"
              "- Disco https://docs.google.com/document/d/1ParentDocId/edit?disco=doco.abc#heading=h.1\n"
              "- Bare URL https://critique.corp.google.com/cl/987 and https://example.com/cl/987\n"
              "- Bare doco.abc and bare cl/123 and bare b/456\n"
              "- Ignore /tmp/b/123 and https://b/hotlists/999\n"
              "- Maintain L5 SWE baseline\n"))
    (with-temp-file other
      (insert "# Notes\n\n"
              "- Another mention of cl/123\n"))
    (with-temp-file cfg
      (insert "[task_index]\nenabled = true\n"
              "[emacs]\nenabled = true\neldoc_multiline = true\n"
              "[external_refs]\n"
              (format "enabled = %s\n" (if ext-enabled "true" "false"))
              (or extra-toml "")))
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
                  (title . "Refactor API Router cl/123")
                  (raw_heading . "** DOING [#0] Refactor API Router cl/123 :CURRENT:")
                  (state . "DOING")
                  (priority . "0")
                  (deadline . "2026-12-04")
                  (ancestors . ["Projects"])
                  (parent_id . "projects-root")
                  (children_ids . ["followup-docs"])
                  (dod_remaining . ["Run integration test suite"])
                  (dod_total . 2)
                  (latest_logbook . "State \"DOING\" from \"TODO\"")
                  (refs . ["cl/123"])
                  (ai_summary . "Consolidate middleware + integration tests.")))
              (followup-docs
               . ((org_id . "followup-docs")
                  (line . 11)
                  (title . "Follow-up docs")
                  (raw_heading . "*** TODO Follow-up docs :NEXT:")
                  (state . "TODO")
                  (ancestors . ["Projects" "Refactor API Router cl/123"])
                  (parent_id . "refactor-api-router")
                  (children_ids . [])))))
          (line_map . ((L1 . "projects-root")
                       (L5 . "refactor-api-router")
                       (L11 . "followup-docs")))
          (doc_refs . ((DAILY_SCHEDULE.md . ((L2 . "refactor-api-router")
                                             (L5 . "refactor-api-router")))))
          (doc_mentions
           . ((refactor-api-router
               . [((doc . "DAILY_SCHEDULE.md")
                   (line . 3)
                   (text . "1. Refactor API Router ([L2](gtd.org#L2))"))])))
          (doco_parents . ((doco.abc . "1ParentDocId")))))))
    (with-temp-file mock-cli
      (insert "#!/usr/bin/env python3\n"
              "import argparse, json, os, sys, time\n"
              "from pathlib import Path\n"
              "p = argparse.ArgumentParser()\n"
              "p.add_argument('--gtd-home', required=True)\n"
              "sub = p.add_subparsers(dest='cmd', required=True)\n"
              "r = sub.add_parser('refresh-ext')\n"
              "r.add_argument('--ref', required=True)\n"
              "r.add_argument('--parent-doc', default=None)\n"
              "r.add_argument('--force', action='store_true')\n"
              "r.add_argument('--json', action='store_true')\n"
              "args = p.parse_args()\n"
              "gtd_home = Path(args.gtd_home)\n"
              "delay_file = gtd_home / 'mock_delay.txt'\n"
              "if delay_file.is_file():\n"
              "    time.sleep(float(delay_file.read_text().strip()))\n"
              "log_path = gtd_home / 'mock_invocations.jsonl'\n"
              "with log_path.open('a', encoding='utf-8') as fh:\n"
              "    fh.write(json.dumps({'argv': sys.argv[1:], 'ref': args.ref, 'parent_doc': args.parent_doc, 'force': args.force}) + '\\n')\n"
              "cache_path = gtd_home / '.gtd' / 'external_cache.json'\n"
              "cache = {'schema_version': 1, 'updated_at_epoch': time.time(), 'entries': {}}\n"
              "if cache_path.is_file():\n"
              "    try:\n"
              "        cache = json.loads(cache_path.read_text(encoding='utf-8'))\n"
              "    except Exception:\n"
              "        pass\n"
              "now = time.time()\n"
              "entries = cache.setdefault('entries', {})\n"
              "entries[args.ref] = {\n"
              "    'ref': args.ref,\n"
              "    'kind': 'cl' if args.ref.startswith('cl/') else ('bug' if args.ref.startswith('b/') else ('doco' if args.ref.startswith('doco.') else 'doc')),\n"
              "    'url': f'https://critique.corp.google.com/{args.ref}' if args.ref.startswith('cl/') else '',\n"
              "    'parent_id': args.parent_doc,\n"
              "    'title': f'Mock Title for {args.ref}' + (' [forced]' if args.force else ''),\n"
              "    'status': 'ACTIVE',\n"
              "    'turn_state': 'YOUR_TURN',\n"
              "    'turn_summary': 'Needs your review',\n"
              "    'summary_lines': ['Line 1 summary', 'Line 2 summary'],\n"
              "    'detail_lines': ['Detail A', 'Detail B'],\n"
              "    'fetched_at_epoch': now,\n"
              "    'expires_at_epoch': now + 3600,\n"
              "    'stale_error': None,\n"
              "    'stale_error_at_epoch': None,\n"
              "    'permanent_error': None,\n"
              "}\n"
              "cache['updated_at_epoch'] = now\n"
              "cache_path.parent.mkdir(parents=True, exist_ok=True)\n"
              "cache_path.write_text(json.dumps(cache, indent=2), encoding='utf-8')\n"
              "print(json.dumps({'ok': True, 'ref': args.ref}))\n"))
    (set-file-modes mock-cli #o755)
    (list :root dir :ledger ledger :daily daily :other other :cfg cfg
          :ext-cache ext-cache :mock-cli mock-cli :log-file log-file)))

(defun test-gtd-md-nav--reset-ext-state ()
  "Clear global external ref caches and inflight/debounce tables."
  (setq gtd-md-nav--index-cache (make-hash-table :test 'equal)
        gtd-md-nav--ext-cache-cache (make-hash-table :test 'equal)
        gtd-md-nav--ext-inflight (make-hash-table :test 'equal)
        gtd-md-nav--ext-last-completed (make-hash-table :test 'equal)))

(defun test-gtd-md-nav--wait-until (pred &optional timeout-secs)
  "Pump Emacs process output until PRED returns non-nil or TIMEOUT-SECS elapses."
  (let ((deadline (+ (float-time) (or timeout-secs 5.0))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall pred)))

;; Governing: SPEC-0002, REQ-0002, REQ-0005
(ert-deftest test-gtd-md-nav-parse-toml-external-refs ()
  "Verify `[external_refs]' TOML keys parse cleanly with expected defaults."
  (let* ((tmp (make-temp-file "gtd-nav-toml-" t))
         (cfg-path (expand-file-name "config.toml" tmp)))
    (unwind-protect
        (progn
          (with-temp-file cfg-path
            (insert "[task_index]\nenabled = true\n"
                    "[emacs]\nenabled = true\n"
                    "[external_refs]\n"
                    "enabled = true\n"
                    "cache_path = \".gtd/custom_ext.json\"\n"
                    "provider_command = [\n"
                    "  \"python3\",\n"
                    "  \"mock.py\",\n"
                    "]\n"
                    "ttl_seconds = 1800\n"
                    "error_backoff_seconds = 60\n"
                    "debounce_seconds = 5\n"))
          (let ((parsed (gtd-md-nav--parse-toml-file cfg-path)))
            (should (eq (plist-get parsed :ext-enabled) t))
            (should (equal (plist-get parsed :ext-cache-path) ".gtd/custom_ext.json"))
            (should (equal (plist-get parsed :ext-ttl-seconds) 1800))
            (should (equal (plist-get parsed :ext-error-backoff-seconds) 60))
            (should (equal (plist-get parsed :ext-debounce-seconds) 5)))
          ;; When [emacs] and [task_index] are enabled but [external_refs] omits enabled -> nil.
          (with-temp-file cfg-path
            (insert "[task_index]\nenabled = true\n"
                    "[emacs]\nenabled = true\n"
                    "[external_refs]\n"
                    "ttl_seconds = 900\n"))
          (let ((parsed (gtd-md-nav--parse-toml-file cfg-path)))
            (should (eq (plist-get parsed :emacs-enabled) t))
            (should-not (plist-get parsed :ext-enabled))
            (should (equal (plist-get parsed :ext-ttl-seconds) 900))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-load-external-cache-safe-and-invalidates ()
  "Verify `gtd-md-nav--load-external-cache' handles missing/corrupt JSON and invalidates."
  (let* ((tmp (make-temp-file "gtd-nav-cache-" t))
         (gtd-md-nav--ext-cache-cache (make-hash-table :test 'equal))
         (cache-rel ".gtd/external_cache.json")
         (cache-abs (expand-file-name cache-rel tmp)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory cache-abs) t)
          ;; Missing file -> nil.
          (should-not (gtd-md-nav--load-external-cache tmp cache-rel))
          ;; Corrupt JSON -> nil without erroring.
          (with-temp-file cache-abs (insert "{not valid json"))
          (should-not (gtd-md-nav--load-external-cache tmp cache-rel))
          ;; Valid JSON -> parsed hash table.
          (with-temp-file cache-abs
            (insert (json-encode `((schema_version . 1)
                                   (entries . ((cl/123 . ((title . "First")))))))))
          (let ((c1 (gtd-md-nav--load-external-cache tmp cache-rel)))
            (should (hash-table-p c1))
            (should (equal (gethash "title" (gethash "cl/123" (gethash "entries" c1)))
                           "First")))
          ;; Change size/content -> invalidates cached entry.
          (with-temp-file cache-abs
            (insert (json-encode `((schema_version . 1)
                                   (entries . ((cl/123 . ((title . "Second Longer Title")))))))))
          (let ((c2 (gtd-md-nav--load-external-cache tmp cache-rel)))
            (should (equal (gethash "title" (gethash "cl/123" (gethash "entries" c2)))
                           "Second Longer Title"))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-find-task-index-command-precedence ()
  "Verify CLI locator precedence across custom var, scripts/, bin/, and PATH."
  (let* ((tmp (make-temp-file "gtd-nav-cli-" t))
         (scripts-dir (expand-file-name "scripts" tmp))
         (bin-dir (expand-file-name "bin" tmp))
         (scripts-py (expand-file-name "gtd_task_index.py" scripts-dir))
         (bin-py (expand-file-name "gtd_task_index.py" bin-dir)))
    (unwind-protect
        (progn
          (make-directory scripts-dir t)
          (make-directory bin-dir t)
          (let ((gtd-md-nav-task-index-command "/custom/cli"))
            (should (equal (gtd-md-nav--find-task-index-command tmp)
                           '("/custom/cli"))))
          (let ((gtd-md-nav-task-index-command '("python3" "-P" "/custom/a.py")))
            (should (equal (gtd-md-nav--find-task-index-command tmp)
                           '("python3" "-P" "/custom/a.py"))))
          (let ((gtd-md-nav-task-index-command nil))
            (cl-letf (((symbol-function 'executable-find)
                       (lambda (cmd)
                         (when (string= cmd "gtd-task-index")
                           "/usr/local/bin/gtd-task-index"))))
              (should (equal (gtd-md-nav--find-task-index-command tmp)
                             '("/usr/local/bin/gtd-task-index"))))
            (with-temp-file bin-py (insert "# bin\n"))
            (should (equal (gtd-md-nav--find-task-index-command tmp)
                           (list "python3" "-P" (expand-file-name bin-py))))
            (with-temp-file scripts-py (insert "# scripts\n"))
            (should (equal (gtd-md-nav--find-task-index-command tmp)
                           (list "python3" "-P" (expand-file-name scripts-py))))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-ext-disabled-inert ()
  "Verify external ref hover/refresh stays inert when `[external_refs].enabled = false'."
  (let* ((tmp (make-temp-file "gtd-nav-ext-off-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp))
         (spawned nil))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp nil))
               (gtd-md-nav-task-index-command (list "python3" "-P" (plist-get fix :mock-cli))))
          (cl-letf (((symbol-function 'make-process)
                     (lambda (&rest _) (setq spawned t) nil)))
            (with-current-buffer (find-file-noselect (plist-get fix :daily))
              (unwind-protect
                  (progn
                    (gtd-md-nav-mode 1)
                    ;; Bare cl/123 -> nil, zero spawn.
                    (goto-char (point-min))
                    (search-forward "bare cl/123")
                    (backward-char 2)
                    (let ((captured nil))
                      (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                      (should-not captured))
                    ;; [L5 cleanup](https://critique.corp.google.com/cl/123) -> nil (must not match L5).
                    (goto-char (point-min))
                    (search-forward "[L5 cleanup]")
                    (goto-char (+ (match-beginning 0) 2))
                    (let ((captured nil))
                      (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                      (should-not captured))
                    (should-not spawned))
                (kill-buffer (current-buffer))))
            ;; In gtd.org, disabled external_refs keeps Org heading task hover working.
            (with-current-buffer (find-file-noselect (plist-get fix :ledger))
              (unwind-protect
                  (progn
                    (gtd-md-nav-mode 1)
                    (goto-char (point-min))
                    (search-forward "cl/123")
                    (backward-char 2)
                    (let ((captured nil))
                      (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                      (should captured)
                      (should (string-match-p "Refactor API Router" captured)))
                    (should-not spawned))
                (kill-buffer (current-buffer))))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-precedence-markdown-and-org ()
  "Verify exact at-point precedence across Markdown links, Org links, URLs, tokens, and gtd.org."
  (let* ((tmp (make-temp-file "gtd-nav-prec-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let ((fix (test-gtd-md-nav--write-ext-fixture tmp t)))
          (with-current-buffer (find-file-noselect (plist-get fix :daily))
            (unwind-protect
                (progn
                  (gtd-md-nav-mode 1)
                  ;; 1. Explicit [L2](gtd.org#L2) and whitespace-padded variants -> GTD task.
                  (goto-char (point-min))
                  (search-forward "[L2](gtd.org#L2)")
                  (backward-char 4)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'task))
                    (should (equal (plist-get res :ref) "refactor-api-router")))
                  (goto-char (point-min))
                  (search-forward "[L2]( gtd.org#L2 )")
                  (backward-char 5)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'task))
                    (should (equal (plist-get res :ref) "refactor-api-router")))
                  (goto-char (point-min))
                  (search-forward "[[ gtd.org#L2][L2]]")
                  (backward-char 6)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'task))
                    (should (equal (plist-get res :ref) "refactor-api-router")))
                  ;; 2a. [L5 cleanup](https://critique.corp.google.com/cl/123) on L5 -> CL.
                  (goto-char (point-min))
                  (search-forward "[L5 cleanup]")
                  (goto-char (+ (match-beginning 0) 2))
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'ext))
                    (should (equal (plist-get res :ref) "cl/123")))
                  ;; 2b. [L5 foo](https://example.com) on L5 -> nil (no L5 fallback!).
                  (goto-char (point-min))
                  (search-forward "[L5 foo]")
                  (goto-char (+ (match-beginning 0) 2))
                  (should-not (gtd-md-nav--thing-at-point))
                  ;; 2c. [L5](go/bar) on L5 -> nil.
                  (goto-char (point-min))
                  (search-forward "[L5](go/bar)")
                  (goto-char (+ (match-beginning 0) 2))
                  (should-not (gtd-md-nav--thing-at-point))
                  ;; 3a. Org [[url][label]] and [[url]].
                  (goto-char (point-min))
                  (search-forward "Bug 456")
                  (backward-char 3)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'ext))
                    (should (equal (plist-get res :ref) "b/456")))
                  (goto-char (point-min))
                  (search-forward "cl/789")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'ext))
                    (should (equal (plist-get res :ref) "cl/789")))
                  ;; 3b. Org [[go/bar][L5 org]] and [[https://example.com][L5 ex]] -> nil.
                  (goto-char (point-min))
                  (search-forward "L5 org")
                  (goto-char (match-beginning 0))
                  (should-not (gtd-md-nav--thing-at-point))
                  (goto-char (point-min))
                  (search-forward "L5 ex")
                  (goto-char (match-beginning 0))
                  (should-not (gtd-md-nav--thing-at-point))
                  ;; 4a. ?disco=doco.abc and bare URLs.
                  (goto-char (point-min))
                  (search-forward "disco=doco.abc")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'ext))
                    (should (equal (plist-get res :ref) "doco.abc"))
                    (should (equal (plist-get res :parent-id) "1ParentDocId")))
                  (goto-char (point-min))
                  (search-forward "https://critique.corp.google.com/cl/987")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'ext))
                    (should (equal (plist-get res :ref) "cl/987")))
                  (goto-char (point-min))
                  (search-forward "https://example.com/cl/987")
                  (backward-char 2)
                  (should-not (gtd-md-nav--thing-at-point))
                  ;; 4b. Bare doco.abc -> doco_parents lookup from task_index.json.
                  (goto-char (point-min))
                  (search-forward "Bare doco.abc")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'ext))
                    (should (equal (plist-get res :ref) "doco.abc"))
                    (should (equal (plist-get res :parent-id) "1ParentDocId")))
                  ;; 4c. Ignore /tmp/b/123 and https://b/hotlists/999.
                  (goto-char (point-min))
                  (search-forward "/tmp/b/123")
                  (backward-char 2)
                  (should-not (gtd-md-nav--thing-at-point))
                  (goto-char (point-min))
                  (search-forward "hotlists/999")
                  (backward-char 2)
                  (should-not (gtd-md-nav--thing-at-point)))
              (kill-buffer (current-buffer))))
          ;; In gtd.org: external token vs Org heading + block doco parent fallback.
          (with-current-buffer (find-file-noselect (plist-get fix :ledger))
            (unwind-protect
                (progn
                  (gtd-md-nav-mode 1)
                  (goto-char (point-min))
                  (search-forward "cl/123")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'ext))
                    (should (equal (plist-get res :ref) "cl/123")))
                  (goto-char (point-min))
                  (search-forward "Refactor API Router")
                  (goto-char (match-beginning 0))
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'task))
                    (should (equal (plist-get res :ref) "refactor-api-router")))
                  ;; doco.local1 absent from task_index.json resolves from enclosing Org block!
                  (goto-char (point-min))
                  (search-forward "doco.local1")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'ext))
                    (should (equal (plist-get res :ref) "doco.local1"))
                    (should (equal (plist-get res :parent-id) "1LocalOrgDocId123456")))
                  ;; doco.<20+char> must NOT match itself as parent-id; resolves real Drive ID!
                  (goto-char (point-min))
                  (search-forward "doco.A1b2C3d4E5f6G7h8I9j0")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'ext))
                    (should (equal (plist-get res :ref) "doco.A1b2C3d4E5f6G7h8I9j0"))
                    (should (equal (plist-get res :parent-id) "1RealBareDriveId2345"))))
              (kill-buffer (current-buffer)))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005
(ert-deftest test-gtd-md-nav-follow-link-and-xref-task-only ()
  "Verify `gtd-md-nav-follow-link' and `xref' remain strictly task-ledger-only."
  (let* ((tmp (make-temp-file "gtd-nav-xref-ext-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let ((fix (test-gtd-md-nav--write-ext-fixture tmp t)))
          (with-current-buffer (find-file-noselect (plist-get fix :daily))
            (unwind-protect
                (progn
                  (gtd-md-nav-mode 1)
                  (should-not (gtd-md-nav-follow-link "https://critique.corp.google.com/cl/123"))
                  (should-not (gtd-md-nav-follow-link "https://docs.google.com/document/d/1AbC/edit"))
                  (should-not (gtd-md-nav-follow-link "go/bar"))
                  (goto-char (point-min))
                  (search-forward "[L5 cleanup]")
                  (goto-char (+ (match-beginning 0) 2))
                  (should-not (xref-backend-identifier-at-point 'gtd-md-nav))
                  (goto-char (point-min))
                  (search-forward "Bare doco.abc")
                  (backward-char 2)
                  (should-not (xref-backend-identifier-at-point 'gtd-md-nav))
                  (goto-char (point-min))
                  (search-forward "[L2](gtd.org#L2)")
                  (backward-char 4)
                  (should (equal (xref-backend-identifier-at-point 'gtd-md-nav)
                                 "refactor-api-router")))
              (kill-buffer (current-buffer))))
          (with-current-buffer (find-file-noselect (plist-get fix :ledger))
            (unwind-protect
                (progn
                  (gtd-md-nav-mode 1)
                  (goto-char (point-min))
                  (search-forward "cl/123")
                  (backward-char 2)
                  (should-not (xref-backend-identifier-at-point 'gtd-md-nav)))
              (kill-buffer (current-buffer)))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-eldoc-states-and-mock-refresh ()
  "Verify `eldoc' cold miss, fresh hit, stale hit, `permanent_error', and `stale_error' backoff."
  (let* ((tmp (make-temp-file "gtd-nav-states-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp t))
               (gtd-md-nav-task-index-command (list "python3" "-P" (plist-get fix :mock-cli)))
               (now (float-time)))
          (with-current-buffer (find-file-noselect (plist-get fix :daily))
            (unwind-protect
                (progn
                  (gtd-md-nav-mode 1)
                  ;; 1. Cold miss on cl/123 -> "Loading cl/123..." + async refresh.
                  (goto-char (point-min))
                  (search-forward "bare cl/123")
                  (backward-char 2)
                  (let ((captured nil))
                    (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                    (should (equal captured "Loading cl/123...")))
                  (should (test-gtd-md-nav--wait-until
                           (lambda ()
                             (zerop (hash-table-count gtd-md-nav--ext-inflight)))))
                  (should (file-regular-p (plist-get fix :ext-cache)))
                  ;; 2. Fresh hit -> <= 5-line card, ZERO process spawn.
                  (let ((spawn-count 0))
                    (cl-letf (((symbol-function 'make-process)
                               (lambda (&rest _) (cl-incf spawn-count) nil)))
                      (let ((captured nil))
                        (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                        (should captured)
                        (should (string-match-p "Mock Title for cl/123" captured))
                        (should (<= (length (split-string captured "\n")) 5))
                        (should (= spawn-count 0)))))
                  ;; 3. Active permanent_error -> [ERR ...] <ref>: <msg>, capped lines, ZERO spawn.
                  (with-temp-file (plist-get fix :ext-cache)
                    (insert (json-encode
                             `((schema_version . 1)
                               (entries
                                . ((cl/123
                                    . ((ref . "cl/123")
                                       (kind . "cl")
                                       (title . "")
                                       (expires_at_epoch . ,(+ now 3600))
                                       (permanent_error
                                        . ((kind . "NOT_FOUND")
                                           (reason . "not_found")
                                           (message . "CL 123 does not exist\nL2\nL3\nL4\nL5\nL6")))))))))))
                  (remhash (expand-file-name (plist-get fix :ext-cache))
                           gtd-md-nav--ext-cache-cache)
                  (let ((spawn-count 0))
                    (cl-letf (((symbol-function 'make-process)
                               (lambda (&rest _) (cl-incf spawn-count) nil)))
                      (let ((captured nil))
                        (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                        (should captured)
                        (should (string-match-p "\\[ERR not_found\\] cl/123" captured))
                        (should (string-match-p "CL 123 does not exist" captured))
                        (should (<= (length (split-string captured "\n")) 5))
                        (should (= spawn-count 0)))))
                  ;; 4. Active backed-off stale_error -> [ERR <reason>] <ref> (C-c d to retry) + preserved title, ZERO spawn.
                  (with-temp-file (plist-get fix :ext-cache)
                    (insert (json-encode
                             `((schema_version . 1)
                               (entries
                                . ((cl/123
                                    . ((ref . "cl/123")
                                       (kind . "cl")
                                       (title . "Preserved CL Title")
                                       (status . "ACTIVE")
                                       (fetched_at_epoch . ,(- now 4000))
                                       (expires_at_epoch . ,(+ now 120))
                                       (stale_error_at_epoch . ,now)
                                       (stale_error
                                        . ((kind . "TRANSIENT")
                                           (reason . "rpc_timeout")
                                           (message . "Deadline exceeded")))))))))))
                  (remhash (expand-file-name (plist-get fix :ext-cache))
                           gtd-md-nav--ext-cache-cache)
                  (let ((spawn-count 0))
                    (cl-letf (((symbol-function 'make-process)
                               (lambda (&rest _) (cl-incf spawn-count) nil)))
                      (let ((captured nil))
                        (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                        (should captured)
                        (should (string-match-p "\\[ERR rpc_timeout\\] cl/123 (C-c d to retry)" captured))
                        (should (string-match-p "Preserved CL Title" captured))
                        (should (= spawn-count 0)))))
                  ;; 5. Stale hit (expired TTL with prior display fields) -> [stale, refreshing...] + triggers refresh.
                  (clrhash gtd-md-nav--ext-last-completed)
                  (with-temp-file (plist-get fix :ext-cache)
                    (insert (json-encode
                             `((schema_version . 1)
                               (entries
                                . ((cl/123
                                    . ((ref . "cl/123")
                                       (kind . "cl")
                                       (title . "Stale CL Title")
                                       (status . "ACTIVE")
                                       (fetched_at_epoch . ,(- now 4000))
                                       (expires_at_epoch . ,(- now 10))))))))))
                  (remhash (expand-file-name (plist-get fix :ext-cache))
                           gtd-md-nav--ext-cache-cache)
                  (let ((captured nil))
                    (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                    (should captured)
                    (should (string-match-p "Stale CL Title" captured))
                    (should (string-match-p "\\[stale, refreshing\\.\\.\\.\\]" captured)))
                  (should (test-gtd-md-nav--wait-until
                           (lambda ()
                             (zerop (hash-table-count gtd-md-nav--ext-inflight)))))
                  ;; 6. Bare doco.abc triggers refresh with --parent-doc 1ParentDocId.
                  (goto-char (point-min))
                  (search-forward "Bare doco.abc")
                  (backward-char 2)
                  (let ((captured nil))
                    (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                    (should (equal captured "Loading doco.abc...")))
                  (should (test-gtd-md-nav--wait-until
                           (lambda ()
                             (zerop (hash-table-count gtd-md-nav--ext-inflight)))))
                  (let* ((log-lines (with-temp-buffer
                                      (insert-file-contents (plist-get fix :log-file))
                                      (split-string (buffer-string) "\n" t)))
                         (last-entry (json-parse-string (car (last log-lines))
                                                        :object-type 'hash-table)))
                    (should (equal (gethash "ref" last-entry) "doco.abc"))
                    (should (equal (gethash "parent_doc" last-entry) "1ParentDocId"))))
              (kill-buffer (current-buffer)))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-show-details-nonblocking-and-debounce ()
  "Verify `C-c d' never blocks with `popup-tip' on external refs, preserves context, auto-refreshes, and debounces."
  (let* ((tmp (make-temp-file "gtd-nav-details-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp t))
               (gtd-md-nav-task-index-command (list "python3" "-P" (plist-get fix :mock-cli)))
               (popup-called nil)
               (daily-buf (find-file-noselect (plist-get fix :daily)))
               (other-buf (find-file-noselect (plist-get fix :other))))
          (unwind-protect
              (progn
                ;; Slow down mock script slightly so inflight gating is deterministic.
                (with-temp-file (expand-file-name "mock_delay.txt" tmp) (insert "0.15\n"))
                (cl-letf (((symbol-function 'popup-tip)
                           (lambda (str &rest _) (setq popup-called str) t)))
                  (let ((noninteractive nil))
                    ;; GTD task still uses popup-tip when noninteractive is nil.
                    (with-current-buffer daily-buf
                      (gtd-md-nav-mode 1)
                      (goto-char (point-min))
                      (search-forward "[L2](gtd.org#L2)")
                      (backward-char 4)
                      (gtd-md-nav-show-details)
                      (should popup-called)
                      (should (string-match-p "Refactor API Router" popup-called)))
                    ;; External ref NEVER calls popup-tip; renders *GTD Task Details* in special-mode.
                    (setq popup-called nil)
                    (with-current-buffer daily-buf
                      (goto-char (point-min))
                      (search-forward "bare cl/123")
                      (backward-char 2)
                      (gtd-md-nav-show-details)
                      (should-not popup-called)
                      (let ((dbuf (get-buffer "*GTD Task Details*")))
                        (should (buffer-live-p dbuf))
                        (with-current-buffer dbuf
                          (should (derived-mode-p 'special-mode))
                          (should gtd-md-nav--details-context)
                          (should (string-match-p "Loading cl/123\\.\\.\\." (buffer-string)))))
                      ;; Repeat C-c d while inflight -> dropped!
                      (gtd-md-nav-show-details))
                    (should (test-gtd-md-nav--wait-until
                             (lambda ()
                               (zerop (hash-table-count gtd-md-nav--ext-inflight)))))
                    ;; Sentinel auto-refreshed *GTD Task Details* and preserved context.
                    (with-current-buffer (get-buffer "*GTD Task Details*")
                      (should (derived-mode-p 'special-mode))
                      (should gtd-md-nav--details-context)
                      (should (string-match-p "Mock Title for cl/123 \\[forced\\]" (buffer-string))))
                    ;; Repeat C-c d inside 10s debounce (from other buffer + with C-u) -> dropped!
                    (with-current-buffer other-buf
                      (gtd-md-nav-mode 1)
                      (goto-char (point-min))
                      (search-forward "cl/123")
                      (backward-char 2)
                      (let ((current-prefix-arg '(4)))
                        (gtd-md-nav-show-details)))
                    (should (= (hash-table-count gtd-md-nav--ext-inflight) 0))))
                ;; Exactly 1 invocation logged across all 3 C-c d presses!
                (let ((lines (with-temp-buffer
                               (insert-file-contents (plist-get fix :log-file))
                               (split-string (buffer-string) "\n" t))))
                  (should (= (length lines) 1))
                  (let ((entry (json-parse-string (car lines) :object-type 'hash-table)))
                    (should (equal (gethash "ref" entry) "cl/123"))
                    (should (eq (gethash "force" entry) t)))))
            (when (buffer-live-p (get-buffer "*GTD Task Details*"))
              (kill-buffer "*GTD Task Details*"))
            (when (buffer-live-p daily-buf) (kill-buffer daily-buf))
            (when (buffer-live-p other-buf) (kill-buffer other-buf))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-sentinel-eldoc-refresh-and-no-eldoc-buffer ()
  "Verify sentinel resets `eldoc--last-request-state' and refreshes echo area only when cursor stays put."
  (let* ((tmp (make-temp-file "gtd-nav-sentinel-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp t))
               (gtd-md-nav-task-index-command (list "python3" "-P" (plist-get fix :mock-cli)))
               (daily-buf (find-file-noselect (plist-get fix :daily)))
               (other-buf (find-file-noselect (plist-get fix :other)))
               (eldoc-calls nil)
               (saw-no-in-buffer nil)
               (saw-reset-state nil)
               (displayed-msg nil))
          (unwind-protect
              (save-window-excursion
                (with-temp-file (expand-file-name "mock_delay.txt" tmp) (insert "0.10\n"))
                (switch-to-buffer daily-buf)
                (gtd-md-nav-mode 1)
                (goto-char (point-min))
                (search-forward "bare cl/123")
                (backward-char 2)
                ;; Case 1: Origin buffer active & cursor stays on cl/123.
                (let ((last-command 'forward-char)
                      (this-command nil)
                      (orig-print (symbol-function 'eldoc-print-current-symbol-info)))
                  (setq eldoc--last-request-state '(stale-state))
                  (cl-letf (((symbol-function 'eldoc-print-current-symbol-info)
                             (lambda (&optional interactive)
                               (push interactive eldoc-calls)
                               (setq saw-reset-state (null eldoc--last-request-state))
                               (setq saw-no-in-buffer
                                     (not (memq 'eldoc-display-in-buffer
                                                eldoc-display-functions)))
                               (funcall orig-print interactive)))
                            ((symbol-function 'eldoc--message)
                             (lambda (&optional str) (setq displayed-msg str))))
                    (let ((captured nil))
                      (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                      (should (equal captured "Loading cl/123...")))
                    (should (test-gtd-md-nav--wait-until
                             (lambda ()
                               (zerop (hash-table-count gtd-md-nav--ext-inflight)))))
                    (should (equal eldoc-calls '(nil)))
                    (should saw-reset-state)
                    (should saw-no-in-buffer)
                    (should displayed-msg)
                    (should (string-match-p "Mock Title for cl/123" displayed-msg))
                    (should-not (get-buffer "*eldoc*"))
                    (should-not (get-buffer-window "*eldoc*" t))))
                ;; Case 2: Cursor moves to another ref before sentinel finishes -> no eldoc refresh.
                (setq eldoc-calls nil)
                (clrhash gtd-md-nav--ext-last-completed)
                (goto-char (point-min))
                (search-forward "bare b/456")
                (backward-char 2)
                (let ((last-command 'forward-char)
                      (this-command nil)
                      (orig-print (symbol-function 'eldoc-print-current-symbol-info)))
                  (cl-letf (((symbol-function 'eldoc-print-current-symbol-info)
                             (lambda (&optional interactive)
                               (push interactive eldoc-calls)
                               (funcall orig-print interactive))))
                    (gtd-md-nav-eldoc-fn (lambda (_s) nil))
                    ;; Move cursor away to plain prose before sentinel completes.
                    (goto-char (point-min))
                    (should (test-gtd-md-nav--wait-until
                             (lambda ()
                               (zerop (hash-table-count gtd-md-nav--ext-inflight)))))
                    (should-not eldoc-calls)))
                ;; Case 3: Active window switches away -> no eldoc refresh.
                (setq eldoc-calls nil)
                (clrhash gtd-md-nav--ext-last-completed)
                (goto-char (point-min))
                (search-forward "Bare doco.abc")
                (backward-char 2)
                (let ((last-command 'forward-char)
                      (this-command nil)
                      (orig-print (symbol-function 'eldoc-print-current-symbol-info)))
                  (cl-letf (((symbol-function 'eldoc-print-current-symbol-info)
                             (lambda (&optional interactive)
                               (push interactive eldoc-calls)
                               (funcall orig-print interactive))))
                    (gtd-md-nav-eldoc-fn (lambda (_s) nil))
                    (switch-to-buffer other-buf)
                    (should (test-gtd-md-nav--wait-until
                             (lambda ()
                               (zerop (hash-table-count gtd-md-nav--ext-inflight)))))
                    (should-not eldoc-calls))))
            (when (buffer-live-p (get-buffer "*eldoc*"))
              (kill-buffer "*eldoc*"))
            (when (buffer-live-p daily-buf) (kill-buffer daily-buf))
            (when (buffer-live-p other-buf) (kill-buffer other-buf))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-missing-command-no-error-or-buffer-leak ()
  "Verify nonexistent CLI command does not throw or leak ` *gtd-md-nav-ext*' buffers."
  (let* ((tmp (make-temp-file "gtd-nav-nocmd-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp t))
               (gtd-md-nav-task-index-command "/nonexistent/gtd-task-index-bin")
               (daily-buf (find-file-noselect (plist-get fix :daily))))
          (unwind-protect
              (with-current-buffer daily-buf
                (gtd-md-nav-mode 1)
                (goto-char (point-min))
                (search-forward "bare cl/123")
                (backward-char 2)
                (let ((captured nil))
                  (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                  (should (equal captured "Loading cl/123...")))
                (gtd-md-nav-show-details)
                (should (= (hash-table-count gtd-md-nav--ext-inflight) 0))
                (should-not (cl-some (lambda (b)
                                       (string-prefix-p " *gtd-md-nav-ext*"
                                                        (buffer-name b)))
                                     (buffer-list))))
            (when (buffer-live-p (get-buffer "*GTD Task Details*"))
              (kill-buffer "*GTD Task Details*"))
            (when (buffer-live-p daily-buf) (kill-buffer daily-buf))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-sentinel-nonzero-exit-no-loop-and-surfaces-details-error ()
  "Verify `debounce_seconds = 0' + non-zero exit triggers at most 1 spawn and updates `*GTD Task Details*'."
  (let* ((tmp (make-temp-file "gtd-nav-errloop-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture
                     tmp t "debounce_seconds = 0\n"))
               (fail-cli (expand-file-name "fail_cli.py" tmp))
               (gtd-md-nav-task-index-command (list "python3" "-P" fail-cli))
               (daily-buf (find-file-noselect (plist-get fix :daily)))
               (count-file (expand-file-name "fail_spawns.txt" tmp))
               (mode-file (expand-file-name "fail_exit.txt" tmp)))
          (with-temp-file mode-file (insert "2\n"))
          (with-temp-file fail-cli
            (insert "#!/usr/bin/env python3\n"
                    "import json, sys\n"
                    "from pathlib import Path\n"
                    "gtd_home = Path(sys.argv[sys.argv.index('--gtd-home') + 1])\n"
                    "with (gtd_home / 'fail_spawns.txt').open('a', encoding='utf-8') as fh:\n"
                    "    fh.write('spawn\\n')\n"
                    "code = int((gtd_home / 'fail_exit.txt').read_text().strip())\n"
                    "print(json.dumps({'ok': False, 'error': 'Simulated refresh-ext boom'}))\n"
                    "sys.exit(code)\n"))
          (set-file-modes fail-cli #o755)
          (unwind-protect
              (save-window-excursion
                (switch-to-buffer daily-buf)
                (gtd-md-nav-mode 1)
                (goto-char (point-min))
                (search-forward "bare cl/123")
                (backward-char 2)
                ;; 1. Eldoc trigger with exit 2 and debounce_seconds = 0 -> 1 spawn, no loop.
                (let ((captured nil))
                  (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                  (should (equal captured "Loading cl/123...")))
                (should (test-gtd-md-nav--wait-until
                         (lambda ()
                           (zerop (hash-table-count gtd-md-nav--ext-inflight)))))
                (accept-process-output nil 0.05)
                (should (= (length (with-temp-buffer
                                     (insert-file-contents count-file)
                                     (split-string (buffer-string) "\n" t)))
                           1))
                (should-not (cl-some (lambda (b)
                                       (string-prefix-p " *gtd-md-nav-ext*"
                                                        (buffer-name b)))
                                     (buffer-list)))
                ;; 2. C-c d trigger with exit 2 -> 1 spawn, replaces "Loading ..." with error.
                (let ((noninteractive t))
                  (gtd-md-nav-show-details))
                (should (test-gtd-md-nav--wait-until
                         (lambda ()
                           (zerop (hash-table-count gtd-md-nav--ext-inflight)))))
                (accept-process-output nil 0.05)
                (should (= (length (with-temp-buffer
                                     (insert-file-contents count-file)
                                     (split-string (buffer-string) "\n" t)))
                           2))
                (let ((dbuf (get-buffer "*GTD Task Details*")))
                  (should (buffer-live-p dbuf))
                  (with-current-buffer dbuf
                    (should-not (string-match-p "Loading cl/123\\.\\.\\." (buffer-string)))
                    (should (string-match-p "Simulated refresh-ext boom" (buffer-string)))))
                ;; 3. Even on exit 0 with no cache write, sentinel eldoc refresh must not re-spawn.
                (with-temp-file mode-file (insert "0\n"))
                (let ((last-command 'forward-char)
                      (this-command nil)
                      (eldoc-calls 0)
                      (orig-print (symbol-function 'eldoc-print-current-symbol-info)))
                  (cl-letf (((symbol-function 'eldoc-print-current-symbol-info)
                             (lambda (&optional interactive)
                               (cl-incf eldoc-calls)
                               (funcall orig-print interactive)))
                            ((symbol-function 'eldoc--message)
                             (lambda (&optional _str) nil)))
                    (gtd-md-nav-eldoc-fn (lambda (_s) nil))
                    (should (test-gtd-md-nav--wait-until
                             (lambda ()
                               (zerop (hash-table-count gtd-md-nav--ext-inflight)))))
                    (accept-process-output nil 0.05)
                    (should (= eldoc-calls 1))
                    (should (= (length (with-temp-buffer
                                         (insert-file-contents count-file)
                                         (split-string (buffer-string) "\n" t)))
                               3))))
                (should-not (cl-some (lambda (b)
                                       (string-prefix-p " *gtd-md-nav-ext*"
                                                        (buffer-name b)))
                                     (buffer-list))))
            (when (buffer-live-p (get-buffer "*GTD Task Details*"))
              (kill-buffer "*GTD Task Details*"))
            (when (buffer-live-p daily-buf) (kill-buffer daily-buf))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-rejects-leading-dash-drive-ids ()
  "Verify Drive/Docs URL and bare-ID extractors reject leading `-' IDs."
  (should-not (gtd-md-nav--parse-google-url
               "https://docs.google.com/document/d/-evil123456789012345/edit"))
  (should-not (gtd-md-nav--parse-google-url
               "https://drive.google.com/file/d/-evil123456789012345/view"))
  (should-not (gtd-md-nav--parse-google-url
               "https://drive.google.com/open?id=-evil123456789012345"))
  (should-not (gtd-md-nav--valid-bare-drive-id-p "-evilBareDriveId123456789"))
  (should-not (gtd-md-nav--extract-doc-id-from-line
               "- Ref: -evilBareDriveId123456789 doco.abc123")))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-details-deduplicates-url-line ()
  "Verify `*GTD Task Details*' does not duplicate `URL: ...' from `detail_lines'."
  (let* ((tmp (make-temp-file "gtd-nav-dedup-url-" t))
         (cache-rel ".gtd/external_cache.json")
         (cache-abs (expand-file-name cache-rel tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (progn
          (make-directory (file-name-directory cache-abs) t)
          (with-temp-file cache-abs
            (insert (json-encode
                     `((schema_version . 1)
                       (entries
                        . ((cl/123
                            . ((ref . "cl/123")
                               (kind . "cl")
                               (url . "https://critique.corp.google.com/cl/123")
                               (title . "Dedup URL CL")
                               (status . "ACTIVE")
                               (turn_state . "INFO")
                               (turn_summary . "LGTM")
                               (summary_lines . ["Summary 1"])
                               (detail_lines . ["Reviewer: alice"
                                                "URL: https://critique.corp.google.com/cl/123"])))))))))
          (let* ((rendered (gtd-md-nav--format-ext-details-card
                            tmp
                            (list :kind 'ext :ext-kind "cl" :ref "cl/123"
                                  :url "https://critique.corp.google.com/cl/123")
                            cache-rel))
                 (url-lines (cl-remove-if-not
                             (lambda (l) (string-prefix-p "URL: " l))
                             (split-string rendered "\n" t))))
            (should (= (length url-lines) 1))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0003, REQ-0005
(ert-deftest test-gtd-md-nav-org-same-line-doc-id-beats-earlier-block-doc ()
  "Verify unsaved `gtd.org' same-line Docs/Drive ID takes precedence over earlier block lines."
  (let* ((tmp (make-temp-file "gtd-nav-sameline-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp t))
               (ledger-buf (find-file-noselect (plist-get fix :ledger))))
          (unwind-protect
              (with-current-buffer ledger-buf
                (gtd-md-nav-mode 1)
                (goto-char (point-max))
                (insert "\n* TODO Unsaved Doc Block\n"
                        "  - Earlier: https://docs.google.com/document/d/1EarlierBlockDoc12345/edit\n"
                        "  - SameLine: https://docs.google.com/document/d/2SameLineDocId12345678/edit doco.sameline1\n")
                (search-backward "doco.sameline1")
                (forward-char 2)
                (let ((res (gtd-md-nav--thing-at-point)))
                  (should (eq (plist-get res :kind) 'ext))
                  (should (equal (plist-get res :ref) "doco.sameline1"))
                  (should (equal (plist-get res :parent-id) "2SameLineDocId12345678"))))
            (when (buffer-live-p ledger-buf)
              (with-current-buffer ledger-buf (set-buffer-modified-p nil))
              (kill-buffer ledger-buf))))
      (delete-directory tmp t))))

(provide 'test-gtd-md-nav)
;;; test-gtd-md-nav.el ends here
