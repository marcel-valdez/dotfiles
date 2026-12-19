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

(defvar org-open-at-point-functions)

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
          (doco_parents . ((doco.abc . "1ParentDocId")))
          (external_ref_mentions
           . ((cl/123
               . ((tasks . ["refactor-api-router"])
                  (doc_mentions
                   . [((doc . "DAILY_SCHEDULE.md")
                       (line . 9)
                       (text . "- Bare doco.abc and bare cl/123 and bare b/456"))])))))))))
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
                  (let ((ext-id (xref-backend-identifier-at-point 'gtd-md-nav)))
                    (should (equal ext-id "ext:cl/123"))
                    (should-not (xref-backend-definitions 'gtd-md-nav ext-id))
                    (let ((ext-refs (xref-backend-references 'gtd-md-nav ext-id)))
                      (should (= (length ext-refs) 2))
                      (should (cl-some (lambda (it)
                                         (string-match-p "^TASK \\[DOING\\]"
                                                         (xref-item-summary it)))
                                       ext-refs))
                      (should (cl-some (lambda (it)
                                         (string-match-p "^MENTION "
                                                         (xref-item-summary it)))
                                       ext-refs))))
                  (goto-char (point-min))
                  (search-forward "Bare doco.abc")
                  (backward-char 2)
                  (should (equal (xref-backend-identifier-at-point 'gtd-md-nav)
                                 "ext:doco.abc"))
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
                  (should (equal (xref-backend-identifier-at-point 'gtd-md-nav)
                                 "ext:cl/123")))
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

;;; Jetski Conversation Reference Tests (SPEC-0002, REQ-0005, REQ-0007)

;; Governing: SPEC-0002, REQ-0005
;; Checks: docs/openspec/specs/markdown_readability_and_emacs_nav/spec.md#req-0005
(ert-deftest gtd-md-nav-test-conv-inline-variants-and-precedence ()
  "Verify inline `conv:' variant detection, UUID non-splitting, and at-point precedence."
  (let* ((tmp (make-temp-file "gtd-nav-conv-inline-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp t))
               (daily (plist-get fix :daily))
               (uuid1 "11111111-2222-3333-4444-555555555555")
               (uuid2 "22222222-3333-4444-5555-666666666666"))
          (with-temp-file daily
            (insert "# Daily Plan\n\n"
                    (format "1. Variants CONV=a1b2c3d4 CONV:\"%s\" CONVERSATION_ID=%s conversation_id: B2C3D4E5 #conv:c3d4e5f6.\n"
                            uuid1 uuid2)
                    "2. Two refs: CONV=aaaa1111 and #conv:bbbb2222 on one line.\n"
                    "3. Mixed: [L2](gtd.org#L2) with cl/456 and CONV=dddd4444.\n"
                    "4. Invalid: MY_CONV=eeee5555 CONV=1234abcd5678 #conv:1234567 CONV=a1b2c3d4-zzzz bare a1b2c3d4.\n"
                    "5. Link precedence: [See CONV=eeee5555](gtd.org#L2).\n"))
          (with-current-buffer (find-file-noselect daily)
            (unwind-protect
                (progn
                  (gtd-md-nav-mode 1)
                  ;; Inline variants on line 1.
                  (goto-char (point-min))
                  (search-forward "CONV=a1b2c3d4")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'ext))
                    (should (equal (plist-get res :ext-kind) "conv"))
                    (should (equal (plist-get res :ref) "conv:a1b2c3d4")))
                  ;; Quoted full UUID checked near start and near end: never splits to 8-hex!
                  (goto-char (point-min))
                  (search-forward (format "CONV:\"%s\"" uuid1))
                  (goto-char (+ (match-beginning 0) 8))
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (equal (plist-get res :ext-kind) "conv"))
                    (should (equal (plist-get res :ref) (concat "conv:" uuid1))))
                  (goto-char (point-min))
                  (search-forward (format "CONV:\"%s\"" uuid1))
                  (backward-char 3)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (equal (plist-get res :ext-kind) "conv"))
                    (should (equal (plist-get res :ref) (concat "conv:" uuid1))))
                  ;; CONVERSATION_ID=<uuid>
                  (goto-char (point-min))
                  (search-forward (format "CONVERSATION_ID=%s" uuid2))
                  (backward-char 4)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (equal (plist-get res :ref) (concat "conv:" uuid2))))
                  ;; conversation_id: B2C3D4E5 (case-insensitive & lowercased)
                  (goto-char (point-min))
                  (search-forward "conversation_id: B2C3D4E5")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (equal (plist-get res :ref) "conv:b2c3d4e5")))
                  ;; #conv:c3d4e5f6
                  (goto-char (point-min))
                  (search-forward "#conv:c3d4e5f6")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (equal (plist-get res :ref) "conv:c3d4e5f6")))
                  ;; Two refs on one line -> picks exact token under point.
                  (goto-char (point-min))
                  (search-forward "CONV=aaaa1111")
                  (backward-char 2)
                  (should (equal (plist-get (gtd-md-nav--thing-at-point) :ref)
                                 "conv:aaaa1111"))
                  (search-forward "#conv:bbbb2222")
                  (backward-char 2)
                  (should (equal (plist-get (gtd-md-nav--thing-at-point) :ref)
                                 "conv:bbbb2222"))
                  ;; Alongside [L2](gtd.org#L2) and cl/456.
                  (goto-char (point-min))
                  (search-forward "[L2](gtd.org#L2)")
                  (backward-char 4)
                  (should (eq (plist-get (gtd-md-nav--thing-at-point) :kind) 'task))
                  (search-forward "cl/456")
                  (backward-char 2)
                  (should (equal (plist-get (gtd-md-nav--thing-at-point) :ref) "cl/456"))
                  (search-forward "CONV=dddd4444")
                  (backward-char 2)
                  (should (equal (plist-get (gtd-md-nav--thing-at-point) :ref)
                                 "conv:dddd4444"))
                  ;; Invalid tokens yield nil.
                  (dolist (bad '("MY_CONV=eeee5555" "1234abcd5678" "#conv:1234567"
                                 "a1b2c3d4-zzzz" "bare a1b2c3d4"))
                    (goto-char (point-min))
                    (search-forward bad)
                    (backward-char 2)
                    (should-not (gtd-md-nav--thing-at-point)))
                  ;; Explicit ledger link [See CONV=eeee5555](gtd.org#L2) -> task beats conv.
                  (goto-char (point-min))
                  (search-forward "See CONV=eeee5555")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'task))
                    (should (equal (plist-get res :ref) "refactor-api-router"))))
              (kill-buffer (current-buffer)))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005
;; Checks: docs/openspec/specs/markdown_readability_and_emacs_nav/spec.md#req-0005
(ert-deftest gtd-md-nav-test-conv-org-drawer-multi-token-at-point ()
  "Verify Org `:PROPERTIES:' drawer multi-token conv resolution and heading reset."
  (let* ((tmp (make-temp-file "gtd-nav-conv-drawer-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp t))
               (ledger (plist-get fix :ledger))
               (daily (plist-get fix :daily))
               (uuid1 "11111111-2222-3333-4444-555555555555")
               (uuid2 "22222222-3333-4444-5555-666666666666")
               (uuid3 "33333333-4444-5555-6666-777777777777"))
          (with-temp-file ledger
            (insert "* Projects :WORK:\n"
                    "** DOING [#0] Refactor API Router :CURRENT:\n"
                    "   :PROPERTIES:\n"
                    "   :ID: refactor-api-router\n"
                    "   :CONV: a1b2c3d4\n"
                    (format "   :CONVERSATION_ID: %s\n" uuid1)
                    (format "   :CONVERSATIONS: B2C3D4E5, %s; c3d4e5f6  d4e5f6a7\n" uuid2)
                    (format "   :JETSKI_CONVERSATION_ID: %s\n" uuid3)
                    "   :OTHER_KEY: CONV=cafe1234\n"
                    "   :END:\n"
                    "   - Outside drawer :CONVERSATIONS: e5f6a7b8\n"
                    "* TODO Unclosed Drawer Task\n"
                    "  :PROPERTIES:\n"
                    "  :CONV: f1e2d3c4\n"
                    "* TODO Crossed Org Heading\n"
                    "  :CONVERSATIONS: 9999aaaa\n"
                    "  :PROPERTIES:\n"
                    "  :ID: second-unclosed\n"
                    "# Markdown Heading\n"
                    "  :CONVERSATIONS: 8888bbbb\n"))
          (with-current-buffer (find-file-noselect ledger)
            (unwind-protect
                (progn
                  (org-mode)
                  (gtd-md-nav-mode 1)
                  ;; :CONV: inside drawer.
                  (goto-char (point-min))
                  (search-forward ":CONV: a1b2c3d4")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'ext))
                    (should (equal (plist-get res :ext-kind) "conv"))
                    (should (equal (plist-get res :ref) "conv:a1b2c3d4")))
                  ;; :CONVERSATION_ID: inside drawer.
                  (goto-char (point-min))
                  (search-forward (format ":CONVERSATION_ID: %s" uuid1))
                  (backward-char 3)
                  (should (equal (plist-get (gtd-md-nav--thing-at-point) :ref)
                                 (concat "conv:" uuid1)))
                  ;; :CONVERSATIONS: comma/semicolon/space multi-token picks exact token at point.
                  (goto-char (point-min))
                  (search-forward ":CONVERSATIONS: B2C3D4E5")
                  (backward-char 2)
                  (should (equal (plist-get (gtd-md-nav--thing-at-point) :ref)
                                 "conv:b2c3d4e5"))
                  (search-forward uuid2)
                  (backward-char 3)
                  (should (equal (plist-get (gtd-md-nav--thing-at-point) :ref)
                                 (concat "conv:" uuid2)))
                  (search-forward "c3d4e5f6")
                  (backward-char 2)
                  (should (equal (plist-get (gtd-md-nav--thing-at-point) :ref)
                                 "conv:c3d4e5f6"))
                  (search-forward "d4e5f6a7")
                  (backward-char 2)
                  (should (equal (plist-get (gtd-md-nav--thing-at-point) :ref)
                                 "conv:d4e5f6a7"))
                  ;; :JETSKI_CONVERSATION_ID: inside drawer.
                  (goto-char (point-min))
                  (search-forward (format ":JETSKI_CONVERSATION_ID: %s" uuid3))
                  (backward-char 3)
                  (should (equal (plist-get (gtd-md-nav--thing-at-point) :ref)
                                 (concat "conv:" uuid3)))
                  ;; :OTHER_KEY: inside drawer does not resolve as conv.
                  (goto-char (point-min))
                  (search-forward "CONV=cafe1234")
                  (backward-char 2)
                  (should-not (equal (plist-get (gtd-md-nav--thing-at-point) :ext-kind)
                                     "conv"))
                  ;; Outside drawer :CONVERSATIONS: rejected as conv.
                  (goto-char (point-min))
                  (search-forward "e5f6a7b8")
                  (backward-char 2)
                  (should-not (equal (plist-get (gtd-md-nav--thing-at-point) :ext-kind)
                                     "conv"))
                  ;; Inside unclosed drawer before heading -> matched.
                  (goto-char (point-min))
                  (search-forward ":CONV: f1e2d3c4")
                  (backward-char 2)
                  (should (equal (plist-get (gtd-md-nav--thing-at-point) :ref)
                                 "conv:f1e2d3c4"))
                  ;; Crossed `* ...' heading resets unclosed drawer -> rejected.
                  (goto-char (point-min))
                  (search-forward "9999aaaa")
                  (backward-char 2)
                  (should-not (equal (plist-get (gtd-md-nav--thing-at-point) :ext-kind)
                                     "conv"))
                  ;; Crossed `# ...' heading resets unclosed drawer -> rejected.
                  (goto-char (point-min))
                  (search-forward "8888bbbb")
                  (backward-char 2)
                  (should-not (equal (plist-get (gtd-md-nav--thing-at-point) :ext-kind)
                                     "conv")))
              (kill-buffer (current-buffer))))
          ;; In Markdown buffer, outside-drawer and heading-crossed :CONVERSATIONS: yield nil.
          (with-temp-file daily
            (insert "# Plan\n"
                    ":CONVERSATIONS: a1b2c3d4\n"
                    ":PROPERTIES:\n"
                    "# Subheading\n"
                    ":CONVERSATIONS: b2c3d4e5\n"))
          (with-current-buffer (find-file-noselect daily)
            (unwind-protect
                (progn
                  (gtd-md-nav-mode 1)
                  (goto-char (point-min))
                  (search-forward "a1b2c3d4")
                  (backward-char 2)
                  (should-not (gtd-md-nav--thing-at-point))
                  (search-forward "b2c3d4e5")
                  (backward-char 2)
                  (should-not (gtd-md-nav--thing-at-point)))
              (kill-buffer (current-buffer)))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005
;; Checks: docs/openspec/specs/markdown_readability_and_emacs_nav/spec.md#req-0005
(ert-deftest gtd-md-nav-test-conv-skips-org-literal-and-markdown-fences-and-urls ()
  "Verify Org literal blocks, char/length-matched Markdown fences, and Jetski URLs return nil."
  (let* ((tmp (make-temp-file "gtd-nav-conv-skip-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp))
         (uuid3 "33333333-4444-5555-6666-777777777777")
         (uuid4 "44444444-5555-6666-7777-888888888888"))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp t))
               (daily (plist-get fix :daily)))
          (with-temp-file daily
            (insert "# Daily Plan\n\n"
                    "#+BEGIN_SRC bash\n"
                    "CONV=dead0001\n"
                    "#+END_SRC\n"
                    "#+BEGIN_QUOTE\n"
                    "#conv:dead0002\n"
                    "#+END_QUOTE\n"
                    "#+BEGIN_VERSE\n"
                    "CONVERSATION_ID=dead0003\n"
                    "#+END_VERSE\n"
                    "````markdown\n"
                    "```\n"
                    "~~~\n"
                    "CONV=cafe0001\n"
                    "````\n"
                    "~~~~text\n"
                    "~~~\n"
                    "````\n"
                    "#conv:cafe0002\n"
                    "~~~~\n"
                    (format "- Host URL: https://jetski.corp.google.com/box/host/c/%s\n" uuid3)
                    (format "- Direct URL: https://jetski.corp.google.com/c/%s\n" uuid4)
                    "- Query URL: https://example.com/?CONV=a1b2c3d4\n"
                    "- File URL: file:///tmp/CONV=dead0004/log\n"
                    (format "- Wrapped link: [CONV=a1b2c3d4](https://jetski.corp.google.com/box/h/c/%s)\n" uuid3)
                    "- Paren link: [CONV=b2c3d4e5](https://example.com/p_(1))\n"
                    (format "- Org wrapped: [[https://jetski.corp.google.com/box/h/c/%s][CONV=c3d4e5f6]]\n" uuid3)
                    "- Post-block resumption: CONV=abcd1234.\n"))
          (with-current-buffer (find-file-noselect daily)
            (unwind-protect
                (progn
                  (gtd-md-nav-mode 1)
                  (dolist (skip-tok '("CONV=dead0001" "#conv:dead0002"
                                      "CONVERSATION_ID=dead0003"
                                      "CONV=cafe0001" "#conv:cafe0002"
                                      "jetski.corp.google.com/box/host/c/"
                                      "jetski.corp.google.com/c/"
                                      "example.com/?CONV=a1b2c3d4"
                                      "file:///tmp/CONV=dead0004/log"
                                      "[CONV=a1b2c3d4]"
                                      "[CONV=b2c3d4e5]"
                                      "CONV=c3d4e5f6"))
                    (goto-char (point-min))
                    (search-forward skip-tok)
                    (backward-char 2)
                    (should-not (gtd-md-nav--thing-at-point)))
                  ;; Post-block resumption works outside fences and literal blocks.
                  (goto-char (point-min))
                  (search-forward "CONV=abcd1234")
                  (backward-char 2)
                  (let ((res (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get res :kind) 'ext))
                    (should (equal (plist-get res :ext-kind) "conv"))
                    (should (equal (plist-get res :ref) "conv:abcd1234"))))
              (kill-buffer (current-buffer))))
          ;; Also verify Org literal blocks inside gtd.org return nil (no task fallback).
          (let ((ledger (plist-get fix :ledger)))
            (with-temp-file ledger
              (insert "* TODO Literal Block Host\n"
                      "#+BEGIN_SRC bash\n"
                      "CONV=dead1111\n"
                      "#+END_SRC\n"
                      "#+BEGIN_QUOTE\n"
                      "#conv:dead2222\n"
                      "#+END_QUOTE\n"
                      "#+BEGIN_VERSE\n"
                      "CONVERSATION_ID=dead3333\n"
                      "#+END_VERSE\n"
                      "#+begin_src python\n"
                      "#+END_QUOTE\n"
                      "CONV=dead5555\n"
                      "#+end_src\n"
                      "- After block CONV=beef4444.\n"))
            (with-current-buffer (find-file-noselect ledger)
              (unwind-protect
                  (progn
                    (org-mode)
                    (gtd-md-nav-mode 1)
                    (dolist (skip-tok '("CONV=dead1111" "#conv:dead2222"
                                        "CONVERSATION_ID=dead3333"
                                        "CONV=dead5555"))
                      (goto-char (point-min))
                      (search-forward skip-tok)
                      (backward-char 2)
                      (should-not (gtd-md-nav--thing-at-point)))
                    (goto-char (point-min))
                    (search-forward "CONV=beef4444")
                    (backward-char 2)
                    (should (equal (plist-get (gtd-md-nav--thing-at-point) :ref)
                                   "conv:beef4444")))
                (kill-buffer (current-buffer))))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
;; Checks: docs/openspec/specs/markdown_readability_and_emacs_nav/spec.md#req-0007
(ert-deftest gtd-md-nav-test-conv-eldoc-and-details-formatting ()
  "Verify 5-line `conv:' eldoc cards, `*GTD Task Details*' fields, clickable URLs, and errors."
  (let* ((tmp (make-temp-file "gtd-nav-conv-fmt-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp))
         (now (float-time))
         (uuid1 "11111111-2222-3333-4444-555555555555")
         (uuid2 "22222222-3333-4444-5555-666666666666")
         (sample-url (format "https://example.org/box/host/c/%s" uuid1)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp t))
               (daily (plist-get fix :daily))
               (ext-cache (plist-get fix :ext-cache)))
          (with-temp-file daily
            (insert "# Daily Plan\n\n"
                    "- Portable conv CONV=a1b2c3d4\n"
                    "- URL conv CONV=b2c3d4e5\n"
                    "- Missing conv CONV=deadbeef\n"
                    "- Ambiguous conv CONV=cafe1234\n"))
          (with-temp-file ext-cache
            (insert
             (json-encode
              `((schema_version . 1)
                (entries
                 . ((conv:a1b2c3d4
                     . ((ref . ,(concat "conv:" uuid1))
                        (kind . "conv")
                        (url . "")
                        (title . "Portable Jetski Session")
                        (status . "NEEDS_YOU")
                        (turn_state . "YOUR_TURN")
                        (turn_summary . "Waiting for you: Approve migration?")
                        (summary_lines
                         . ["WS: agentic-gtd | Model: gemini-3-pro"
                            "Steps: 14 | CL: cl/123 | Last: 2m ago"
                            "Prompt: Run integration checks"
                            "Overflow line should be clipped"])
                        (detail_lines
                         . [,(format "Conversation ID: %s" uuid1)
                            "Residency: live (port 41234)"
                            "Role: Primary"
                            "Workspace: /work/repo"
                            "Branch: main"
                            "Model: gemini-3-pro"
                            "Created: 2026-12-15 10:00Z"
                            "Modified: 2026-12-16 09:00Z"
                            "Last Input: 2026-12-16 08:55Z"
                            "Waiting Prompt: Approve migration?"
                            "Last Prompt: Run integration checks"
                            "Last Reply: Ready for approval."
                            ,(format "Resume Command: jetski-cli --conversation=%s" uuid1)])
                        (fetched_at_epoch . ,now)
                        (expires_at_epoch . ,(+ now 30))))
                    (conv:b2c3d4e5
                     . ((ref . ,(concat "conv:" uuid2))
                        (kind . "conv")
                        (url . ,sample-url)
                        (title . "URL Jetski Session")
                        (status . "IDLE")
                        (turn_state . "DONE")
                        (turn_summary . "")
                        (summary_lines
                         . ["WS: repo | Model: gemini-3-flash"
                            "Steps: 8 | Last: 5m ago"
                            "Prompt: Summarize diff"
                            "Extra line 4"
                            "Overflow line 5"])
                        (detail_lines
                         . [,(format "Conversation ID: %s" uuid2)
                            ,(format "Web URL: %s" sample-url)
                            ,(format "URL: %s" sample-url)
                            ,(format "Resume Command: jetski-cli --conversation=%s" uuid2)])
                        (fetched_at_epoch . ,now)
                        (expires_at_epoch . ,(+ now 30))))
                    (conv:deadbeef
                     . ((ref . "conv:deadbeef")
                        (kind . "conv")
                        (url . "")
                        (title . "")
                        (fetched_at_epoch . nil)
                        (expires_at_epoch . ,(+ now 30))
                        (permanent_error
                         . ((kind . "NOT_FOUND")
                            (reason . "NOT_FOUND")
                            (message . "Conversation conv:deadbeef not found")))))
                    (conv:cafe1234
                     . ((ref . "conv:cafe1234")
                        (kind . "conv")
                        (url . "")
                        (title . "")
                        (status . "")
                        (turn_summary . "")
                        (summary_lines . [])
                        (detail_lines
                         . ["Error: Prefix conv:cafe1234 matches 2 conversations: 1111 (Alpha), 2222 (Beta)"
                            "Candidate: 1111 (Alpha)"
                            "Candidate: 2222 (Beta)"])
                        (details
                         . ((conversation_id . "")
                            (candidates
                             . [((conversation_id . "1111") (title . "Alpha"))
                                ((conversation_id . "2222") (title . "Beta"))])))
                        (fetched_at_epoch . nil)
                        (expires_at_epoch . ,(+ now 120))
                        (stale_error_at_epoch . ,now)
                        (stale_error
                         . ((kind . "AMBIGUOUS_REF")
                            (reason . "AMBIGUOUS_REF")
                            (message . "Prefix conv:cafe1234 matches 2 conversations: 1111 (Alpha), 2222 (Beta)")))))))))))
          (with-current-buffer (find-file-noselect daily)
            (unwind-protect
                (progn
                  (gtd-md-nav-mode 1)
                  ;; 1. Eldoc 5-line card with turn_summary and summary_lines.
                  (goto-char (point-min))
                  (search-forward "CONV=a1b2c3d4")
                  (backward-char 2)
                  (let ((captured nil))
                    (cl-letf (((symbol-function 'make-process)
                               (lambda (&rest _) (error "Should not spawn on fresh cache"))))
                      (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s))))
                    (should captured)
                    (should (string-match-p "Portable Jetski Session" captured))
                    (should (string-match-p "Waiting for you: Approve migration\\?" captured))
                    (should-not (string-match-p "Overflow" captured))
                    (should (<= (length (split-string captured "\n" t)) 5)))
                  ;; 2. Details buffer for portable conv (no URL line, all 13 labels).
                  (cl-letf (((symbol-function 'make-process)
                             (lambda (&rest _) nil)))
                    (gtd-md-nav-show-details))
                  (with-current-buffer (get-buffer "*GTD Task Details*")
                    (let ((txt (buffer-string)))
                      (dolist (label '("Conversation ID:" "Residency:" "Role:"
                                       "Workspace:" "Branch:" "Model:"
                                       "Created:" "Modified:" "Last Input:"
                                       "Waiting Prompt:" "Last Prompt:"
                                       "Last Reply:" "Resume Command:"))
                        (should (string-match-p (regexp-quote label) txt)))
                      (should-not (string-match-p "^\\(?:Web \\)?URL:" txt))
                      (goto-char (point-min))
                      (should-not (next-button (point-min)))))
                  ;; 3. Eldoc <= 5 lines when turn_summary is empty & details clickable URL without duplicate Web URL:.
                  (goto-char (point-min))
                  (search-forward "CONV=b2c3d4e5")
                  (backward-char 2)
                  (let ((captured nil))
                    (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                    (should captured)
                    (should-not (string-match-p "Overflow" captured))
                    (should (<= (length (split-string captured "\n" t)) 5)))
                  (cl-letf (((symbol-function 'make-process)
                             (lambda (&rest _) nil)))
                    (gtd-md-nav-show-details))
                  (with-current-buffer (get-buffer "*GTD Task Details*")
                    (let* ((txt (buffer-string))
                           (url-lines (cl-remove-if-not
                                       (lambda (l)
                                         (string-match-p "^\\(?:Web \\)?URL:" l))
                                       (split-string txt "\n" t)))
                           (browsed nil))
                      (should (= (length url-lines) 1))
                      (should (string= (car url-lines) (concat "URL: " sample-url)))
                      (should-not (string-match-p "Web URL:" txt))
                      (goto-char (point-min))
                      (search-forward sample-url)
                      (goto-char (match-beginning 0))
                      (should (button-at (point)))
                      (cl-letf (((symbol-function 'browse-url)
                                 (lambda (u &rest _) (setq browsed u))))
                        (push-button))
                      (should (equal browsed sample-url))))
                  ;; 4. NOT_FOUND in eldoc and *GTD Task Details*.
                  (goto-char (point-min))
                  (search-forward "CONV=deadbeef")
                  (backward-char 2)
                  (let ((captured nil))
                    (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                    (should (string-match-p "\\[ERR NOT_FOUND\\] conv:deadbeef" captured)))
                  (cl-letf (((symbol-function 'make-process)
                             (lambda (&rest _) nil)))
                    (gtd-md-nav-show-details))
                  (with-current-buffer (get-buffer "*GTD Task Details*")
                    (should (string-match-p "\\[ERR NOT_FOUND\\] conv:deadbeef"
                                            (buffer-string))))
                  ;; 5. AMBIGUOUS_REF in eldoc (backed off & expired) and *GTD Task Details*.
                  (goto-char (point-min))
                  (search-forward "CONV=cafe1234")
                  (backward-char 2)
                  (let ((captured nil))
                    (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                    (should (string-match-p "\\[ERR AMBIGUOUS_REF\\] conv:cafe1234" captured))
                    (should (string-match-p "1111 (Alpha)" captured))
                    (should-not (string-match-p "\\[CONV\\] conv:cafe1234" captured)))
                  (cl-letf (((symbol-function 'make-process)
                             (lambda (&rest _) nil)))
                    (gtd-md-nav-show-details))
                  (with-current-buffer (get-buffer "*GTD Task Details*")
                    (let ((txt (buffer-string)))
                      (should (string-match-p "\\[ERR AMBIGUOUS_REF\\] conv:cafe1234" txt))
                      (should (string-match-p "Error: Prefix conv:cafe1234" txt))
                      (should (string-match-p "Candidate: 1111 (Alpha)" txt))
                      (should-not (string-match-p "\\[CONV\\] conv:cafe1234" txt))))
                  ;; 6. Expired AMBIGUOUS_REF backoff returns Loading..., not [stale, refreshing...].
                  (let ((captured nil))
                    (cl-letf (((symbol-function 'float-time)
                               (lambda () (+ now 200)))
                              ((symbol-function 'make-process)
                               (lambda (&rest _) nil)))
                      (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s))))
                    (should (equal captured "Loading conv:cafe1234..."))
                    (should-not (string-match-p "\\[stale, refreshing\\.\\.\\.\\]" captured))))
              (when (buffer-live-p (get-buffer "*GTD Task Details*"))
                (kill-buffer "*GTD Task Details*"))
              (kill-buffer (current-buffer)))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
;; Verifies: docs/openspec/specs/markdown_readability_and_emacs_nav/spec.md#req-0005 EmacsNav.follow_at_point/requires[1]
;; Verifies: docs/openspec/specs/markdown_readability_and_emacs_nav/spec.md#req-0005 EmacsNav.follow_at_point/provides[1]
;; Verifies: docs/openspec/specs/markdown_readability_and_emacs_nav/spec.md#req-0005 EmacsNav.follow_at_point/provides[2]
;; Verifies: docs/openspec/specs/markdown_readability_and_emacs_nav/spec.md#req-0005 EmacsNav.follow_at_point/provides[3]
;; Checks: docs/openspec/specs/markdown_readability_and_emacs_nav/spec.md#req-0007
(ert-deftest gtd-md-nav-test-conv-open-at-point-async-and-fallback ()
  "Verify provider discovery, async `--open' flags, `no_tmux' kill-ring, and single-dispatch fallback."
  (let* ((tmp (make-temp-file "gtd-nav-conv-open-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp t))
               (daily (plist-get fix :daily))
               (ledger (plist-get fix :ledger))
               (scripts-dir (expand-file-name "scripts" tmp))
               (bin-dir (expand-file-name "bin" tmp))
               (scripts-py (expand-file-name "gtd_jetski_ext_provider.py" scripts-dir))
               (bin-py (expand-file-name "gtd_jetski_ext_provider.py" bin-dir))
               (uuid1 "11111111-2222-3333-4444-555555555555"))
          ;; 1. Verify workspace command discovery precedence.
          (make-directory scripts-dir t)
          (make-directory bin-dir t)
          (let ((gtd-md-nav-conv-open-command "/custom/jetski-open"))
            (should (equal (gtd-md-nav--conv-open-command-for-workspace tmp)
                           '("/custom/jetski-open"))))
          (let ((gtd-md-nav-conv-open-command nil))
            (cl-letf (((symbol-function 'executable-find)
                       (lambda (cmd)
                         (when (string= cmd "gtd-jetski-ext-provider")
                           "/usr/local/bin/gtd-jetski-ext-provider"))))
              (should (equal (gtd-md-nav--conv-open-command-for-workspace tmp)
                             '("/usr/local/bin/gtd-jetski-ext-provider"))))
            (with-temp-file bin-py (insert "# bin\n"))
            (should (equal (gtd-md-nav--conv-open-command-for-workspace tmp)
                           (list "python3" "-P" (expand-file-name bin-py))))
            (with-temp-file scripts-py (insert "# scripts\n"))
            (should (equal (gtd-md-nav--conv-open-command-for-workspace tmp)
                           (list "python3" "-P" (expand-file-name scripts-py)))))
          ;; Verify C-c C-o binding in gtd-md-nav-mode-map.
          (should (eq (lookup-key gtd-md-nav-mode-map (kbd "C-c C-o"))
                      #'gtd-md-nav-follow-at-point))
          ;; 2. Async make-process flags + focused/popup/no_tmux/error sentinel behavior.
          (with-temp-file daily
            (insert "# Daily Plan\n\n"
                    "- Open conv CONV=a1b2c3d4\n"
                    (format "- Wrapped conv link [CONV=a1b2c3d4](https://jetski.corp.google.com/box/h/c/%s)\n"
                            uuid1)
                    "- Task link [L2](gtd.org#L2)\n"))
          (with-current-buffer (find-file-noselect daily)
            (unwind-protect
                (progn
                  (setq major-mode 'markdown-mode)
                  (gtd-md-nav-mode 1)
                  (goto-char (point-min))
                  (search-forward "CONV=a1b2c3d4")
                  (backward-char 2)
                  (let ((gtd-md-nav-conv-open-command nil)
                        (gtd-md-nav-tmux-popup-width "80%")
                        (gtd-md-nav-tmux-popup-height "75%")
                        (gtd-md-nav-jetski-cli-program "custom-jetski-cli")
                        (captured-cmd nil)
                        (captured-sentinel nil)
                        (captured-buf nil)
                        (captured-err-buf nil)
                        (fake-proc 'mock-proc)
                        (messages nil)
                        (browsed nil))
                    (cl-letf (((symbol-function 'frame-parameter)
                               (lambda (_f param)
                                 (when (eq param 'tty) "/dev/pts/42")))
                              ((symbol-function 'make-process)
                               (lambda (&rest plist)
                                 (setq captured-cmd (plist-get plist :command)
                                       captured-sentinel (plist-get plist :sentinel)
                                       captured-buf (plist-get plist :buffer)
                                       captured-err-buf (plist-get plist :stderr))
                                 fake-proc))
                              ((symbol-function 'process-status)
                               (lambda (_p) 'exit))
                              ((symbol-function 'process-exit-status)
                               (lambda (_p) 0))
                              ((symbol-function 'browse-url)
                               (lambda (u &rest _) (push u browsed)))
                              ((symbol-function 'message)
                               (lambda (fmt &rest args)
                                 (push (apply #'format fmt args) messages))))
                      (gtd-md-nav-follow-at-point)
                      (should (bufferp captured-err-buf))
                      (should (string-prefix-p " *gtd-md-nav-conv-open-stderr*"
                                               (buffer-name captured-err-buf)))
                      (should (equal captured-cmd
                                     (list "python3" "-P" (expand-file-name scripts-py)
                                           "--open" "a1b2c3d4"
                                           "--client-tty" "/dev/pts/42"
                                           "--default-dir" (directory-file-name (expand-file-name tmp))
                                           "--popup-width" "80%"
                                           "--popup-height" "75%"
                                           "--jetski-cli" "custom-jetski-cli"
                                           "--json")))
                      ;; Sentinel: focused status.
                      (with-current-buffer captured-buf
                        (erase-buffer)
                        (insert (json-encode `((ok . t) (status . "focused")
                                               (conversation_id . ,uuid1)
                                               (session_name . "work")
                                               (pane_id . "%12")
                                               (resume_command . ,(format "custom-jetski-cli --conversation=%s" uuid1))
                                               (message . "Focused pane %12 in work")))))
                      (funcall captured-sentinel fake-proc "finished\n")
                      (should-not (buffer-live-p captured-buf))
                      (should-not (buffer-live-p captured-err-buf))
                      (should (cl-some (lambda (m) (string-match-p "Focused pane %12 in work" m))
                                       messages))
                      (should-not browsed))
                    ;; Sentinel: no_tmux on empty tty copies resume_command via kill-new, zero browse-url.
                    (setq messages nil browsed nil)
                    (let ((kill-ring nil)
                          (resume (format "custom-jetski-cli --conversation=%s" uuid1)))
                      (cl-letf (((symbol-function 'frame-parameter)
                                 (lambda (_f _p) nil))
                                ((symbol-function 'make-process)
                                 (lambda (&rest plist)
                                   (setq captured-cmd (plist-get plist :command)
                                         captured-sentinel (plist-get plist :sentinel)
                                         captured-buf (plist-get plist :buffer)
                                         captured-err-buf (plist-get plist :stderr))
                                   fake-proc))
                                ((symbol-function 'process-status)
                                 (lambda (_p) 'exit))
                                ((symbol-function 'process-exit-status)
                                 (lambda (_p) 0))
                                ((symbol-function 'browse-url)
                                 (lambda (u &rest _) (push u browsed)))
                                ((symbol-function 'message)
                                 (lambda (fmt &rest args)
                                   (push (apply #'format fmt args) messages))))
                        (gtd-md-nav-follow-at-point)
                        (should (equal (nth (1+ (cl-position "--client-tty" captured-cmd :test #'equal))
                                            captured-cmd)
                                       ""))
                        (with-current-buffer captured-buf
                          (erase-buffer)
                          (insert (json-encode `((ok . t) (status . "no_tmux")
                                                 (conversation_id . ,uuid1)
                                                 (session_name . "")
                                                 (pane_id . "")
                                                 (resume_command . ,resume)
                                                 (message . ,(format "Outside tmux; run: %s" resume))))))
                        (funcall captured-sentinel fake-proc "finished\n")
                        (should-not (buffer-live-p captured-buf))
                        (should-not (buffer-live-p captured-err-buf))
                        (should (equal (car kill-ring) resume))
                        (should (cl-some (lambda (m) (string-match-p (regexp-quote resume) m))
                                         messages))
                        (should-not browsed)))
                    ;; Sentinel: popup and error/ambiguous/not_found statuses.
                    (dolist (case `(("popup" t "Opened popup on /dev/pts/42")
                                    ("not_found" nil "Conversation a1b2c3d4 not found")
                                    ("ambiguous" nil "Prefix a1b2c3d4 matches 2 conversations")))
                      (setq messages nil browsed nil)
                      (let ((kill-ring nil))
                        (cl-letf (((symbol-function 'make-process)
                                   (lambda (&rest plist)
                                     (setq captured-sentinel (plist-get plist :sentinel)
                                           captured-buf (plist-get plist :buffer)
                                           captured-err-buf (plist-get plist :stderr))
                                     fake-proc))
                                  ((symbol-function 'process-status)
                                   (lambda (_p) 'exit))
                                  ((symbol-function 'process-exit-status)
                                   (lambda (_p) 0))
                                  ((symbol-function 'browse-url)
                                   (lambda (u &rest _) (push u browsed)))
                                  ((symbol-function 'message)
                                   (lambda (fmt &rest args)
                                     (push (apply #'format fmt args) messages))))
                          (gtd-md-nav-follow-at-point)
                          (with-current-buffer captured-buf
                            (erase-buffer)
                            (insert (json-encode `((ok . ,(if (nth 1 case) t :false))
                                                   (status . ,(nth 0 case))
                                                   (conversation_id . "")
                                                   (session_name . "")
                                                   (pane_id . "")
                                                   (resume_command . "")
                                                   (message . ,(nth 2 case))))))
                          (funcall captured-sentinel fake-proc "finished\n")
                          (should-not (buffer-live-p captured-buf))
                          (should-not (buffer-live-p captured-err-buf))
                          (should (cl-some (lambda (m) (string-match-p (regexp-quote (nth 2 case)) m))
                                           messages))
                          (should-not kill-ring)
                          (should-not browsed))))
                    ;; Non-zero exit with stderr content -> includes first stderr line and cleans up stderr buffer.
                    (setq messages nil browsed nil)
                    (cl-letf (((symbol-function 'make-process)
                               (lambda (&rest plist)
                                 (setq captured-sentinel (plist-get plist :sentinel)
                                       captured-buf (plist-get plist :buffer)
                                       captured-err-buf (plist-get plist :stderr))
                                 fake-proc))
                              ((symbol-function 'process-status)
                               (lambda (_p) 'exit))
                              ((symbol-function 'process-exit-status)
                               (lambda (_p) 2))
                              ((symbol-function 'message)
                               (lambda (fmt &rest args)
                                 (push (apply #'format fmt args) messages))))
                      (gtd-md-nav-follow-at-point)
                      (should (buffer-live-p captured-err-buf))
                      (with-current-buffer captured-err-buf
                        (erase-buffer)
                        (insert "Traceback: provider crashed cleanly\nsecond stderr line\n"))
                      (funcall captured-sentinel fake-proc "exited abnormally with code 2\n")
                      (should-not (buffer-live-p captured-buf))
                      (should-not (buffer-live-p captured-err-buf))
                      (should (cl-some (lambda (m)
                                         (and (string-match-p "exit 2" m)
                                              (string-match-p "Traceback: provider crashed cleanly" m)))
                                       messages))))
                  ;; 2b. Tilde expansion in --default-dir when root is nil and default-directory is "~/gtd/".
                  (with-temp-buffer
                    (let ((default-directory "~/gtd/")
                          (gtd-md-nav-conv-open-command "/custom/jetski-open")
                          (captured-cmd nil))
                      (cl-letf (((symbol-function 'make-process)
                                 (lambda (&rest plist)
                                   (setq captured-cmd (plist-get plist :command))
                                   (when (buffer-live-p (plist-get plist :buffer))
                                     (kill-buffer (plist-get plist :buffer)))
                                   (when (buffer-live-p (plist-get plist :stderr))
                                     (kill-buffer (plist-get plist :stderr)))
                                   'mock-proc)))
                        (gtd-md-nav--open-conv-async
                         (list :kind 'ext :ext-kind "conv" :ref "conv:a1b2c3d4" :root nil))
                        (let ((ddir (nth (1+ (cl-position "--default-dir" captured-cmd :test #'equal))
                                         captured-cmd)))
                          (should (equal ddir (directory-file-name (expand-file-name "~/gtd/"))))
                          (should-not (string-prefix-p "~/" ddir))))))
                  ;; 3. Markdown off-conv C-c C-o delegates once on both [L2] and wrapped HTTP link.
                  (goto-char (point-min))
                  (search-forward "Wrapped conv link [CONV=a1b2c3d4]")
                  (backward-char 4)
                  (let ((md-calls nil)
                        (spawn-count 0))
                    (cl-letf (((symbol-function 'markdown-follow-thing-at-point)
                               (lambda (arg) (push arg md-calls)))
                              ((symbol-function 'make-process)
                               (lambda (&rest _) (cl-incf spawn-count) nil)))
                      (gtd-md-nav-follow-at-point nil)
                      (should (equal md-calls '(nil)))
                      (should (= spawn-count 0))))
                  (goto-char (point-min))
                  (search-forward "[L2](gtd.org#L2)")
                  (backward-char 4)
                  (let ((md-calls nil)
                        (spawn-count 0))
                    (cl-letf (((symbol-function 'markdown-follow-thing-at-point)
                               (lambda (arg) (push arg md-calls)))
                              ((symbol-function 'make-process)
                               (lambda (&rest _) (cl-incf spawn-count) nil)))
                      (gtd-md-nav-follow-at-point '(4))
                      (should (equal md-calls '((4))))
                      (should (= spawn-count 0)))))
              (kill-buffer (current-buffer))))
          ;; 4. Org off-conv C-c C-o suppresses gtd-md-nav-org-open-at-point and delegates once!
          (with-temp-file ledger
            (insert "* Projects :WORK:\n"
                    "** TODO Track item\n"
                    "   - Link: [[https://example.org][Example]]\n"
                    "   - Conv: CONV=a1b2c3d4\n"))
          (with-current-buffer (find-file-noselect ledger)
            (unwind-protect
                (progn
                  (org-mode)
                  (gtd-md-nav-mode 1)
                  (should (memq #'gtd-md-nav-org-open-at-point org-open-at-point-functions))
                  ;; Off-conv: org-open-at-point called once with arg, hook suppressed inside call.
                  (goto-char (point-min))
                  (search-forward "Example")
                  (backward-char 2)
                  (let ((org-calls nil)
                        (hook-present-during-call 'unset)
                        (spawn-count 0))
                    (cl-letf (((symbol-function 'org-open-at-point)
                               (lambda (&optional arg)
                                 (setq hook-present-during-call
                                       (memq #'gtd-md-nav-org-open-at-point
                                             org-open-at-point-functions))
                                 (push arg org-calls)))
                              ((symbol-function 'make-process)
                               (lambda (&rest _) (cl-incf spawn-count) nil)))
                      (gtd-md-nav-follow-at-point '(4))
                      (should (equal org-calls '((4))))
                      (should-not hook-present-during-call)
                      (should (= spawn-count 0))
                      ;; Hook restored outside let!
                      (should (memq #'gtd-md-nav-org-open-at-point org-open-at-point-functions))
                      ;; Direct org-open-at-point-functions hook returns nil off-conv.
                      (should-not (gtd-md-nav-org-open-at-point))))
                  ;; Direct org-open-at-point-functions hook triggers --open and returns t on conv.
                  (goto-char (point-min))
                  (search-forward "CONV=a1b2c3d4")
                  (backward-char 2)
                  (let ((spawn-count 0))
                    (cl-letf (((symbol-function 'make-process)
                               (lambda (&rest plist)
                                 (let ((b (plist-get plist :buffer))
                                       (eb (plist-get plist :stderr)))
                                   (when (buffer-live-p b) (kill-buffer b))
                                   (when (buffer-live-p eb) (kill-buffer eb)))
                                 (cl-incf spawn-count)
                                 'mock-proc)))
                      (should (eq (gtd-md-nav-org-open-at-point) t))
                      (should (= spawn-count 1)))))
              (kill-buffer (current-buffer)))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005
;; Verifies: docs/openspec/specs/markdown_readability_and_emacs_nav/spec.md#req-0005 EmacsNav.follow_at_point/requires[1] negative
(ert-deftest gtd-md-nav-test-follow-at-point-inactive-mode-guard ()
  "Verify `gtd-md-nav-follow-at-point' skips `--open' and delegates once when mode is nil."
  (let* ((tmp (make-temp-file "gtd-nav-conv-inactive-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp t))
               (daily (plist-get fix :daily))
               (ledger (plist-get fix :ledger))
               (gtd-md-nav-conv-open-command "/custom/jetski-open"))
          (with-temp-file daily
            (insert "# Daily Plan\n\n- Check CONV=802b4efb\n"))
          (with-current-buffer (find-file-noselect daily)
            (unwind-protect
                (progn
                  (setq major-mode 'markdown-mode)
                  (gtd-md-nav-mode -1)
                  (should-not gtd-md-nav-mode)
                  (goto-char (point-min))
                  (search-forward "CONV=802b4efb")
                  (backward-char 2)
                  (let ((md-calls nil)
                        (spawn-count 0))
                    (cl-letf (((symbol-function 'markdown-follow-thing-at-point)
                               (lambda (arg) (push arg md-calls)))
                              ((symbol-function 'make-process)
                               (lambda (&rest plist)
                                 (let ((b (plist-get plist :buffer))
                                       (eb (plist-get plist :stderr)))
                                   (when (buffer-live-p b) (kill-buffer b))
                                   (when (buffer-live-p eb) (kill-buffer eb)))
                                 (cl-incf spawn-count)
                                 'mock-proc)))
                      (gtd-md-nav-follow-at-point '(4))
                      (should (= spawn-count 0))
                      (should (equal md-calls '((4)))))))
              (kill-buffer (current-buffer))))
          (with-temp-file ledger
            (insert "* Projects :WORK:\n** TODO Item\n   - Check CONV=802b4efb\n"))
          (with-current-buffer (find-file-noselect ledger)
            (unwind-protect
                (progn
                  (org-mode)
                  (gtd-md-nav-mode -1)
                  (should-not gtd-md-nav-mode)
                  (goto-char (point-min))
                  (search-forward "CONV=802b4efb")
                  (backward-char 2)
                  (let ((org-calls nil)
                        (spawn-count 0))
                    (cl-letf (((symbol-function 'org-open-at-point)
                               (lambda (&optional arg) (push arg org-calls)))
                              ((symbol-function 'make-process)
                               (lambda (&rest plist)
                                 (let ((b (plist-get plist :buffer))
                                       (eb (plist-get plist :stderr)))
                                   (when (buffer-live-p b) (kill-buffer b))
                                   (when (buffer-live-p eb) (kill-buffer eb)))
                                 (cl-incf spawn-count)
                                 'mock-proc)))
                      (gtd-md-nav-follow-at-point nil)
                      (should (= spawn-count 0))
                      (should (equal org-calls '(nil))))))
              (kill-buffer (current-buffer)))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-default-ttl-900-and-custom-provider-toml ()
  "Verify default `:ext-ttl-seconds' is 900 and custom providers parse and match."
  (let* ((tmp (make-temp-file "gtd-nav-prov-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((extra (concat
                       "\n[external_refs.providers.jira]\n"
                       "enabled = true\n"
                       "command = [\"python3\", \"jira.py\"]\n"
                       "regex = '\\\\b(PROJ-[0-9]+)\\\\b'\n"
                       "emacs_regex = '\\<\\(PROJ-[0-9]+\\)\\>'\n"
                       "kind = \"jira\"\n"
                       "ref_group = 1\n"
                       "ref_prefix = \"jira:\"\n"
                       "ttl_seconds = 300\n"))
               (fix (test-gtd-md-nav--write-ext-fixture tmp t extra))
               (cfg (gtd-md-nav--parse-toml-file (expand-file-name "config.toml" tmp)))
               (provs (plist-get cfg :ext-providers))
               (jira (car provs))
               (note (expand-file-name "JIRA.md" tmp)))
          (should (= (plist-get cfg :ext-ttl-seconds) 900))
          (should (= (length provs) 1))
          (should (equal (plist-get jira :name) "jira"))
          (should (equal (plist-get jira :kind) "jira"))
          (should (equal (plist-get jira :ref-prefix) "jira:"))
          (should (= (plist-get jira :ref-group) 1))
          (should (equal (plist-get jira :emacs-regex) "\\<\\(PROJ-[0-9]+\\)\\>"))
          (with-temp-file note (insert "- Track PROJ-42 today\n"))
          (with-current-buffer (find-file-noselect note)
            (unwind-protect
                (progn
                  (gtd-md-nav-mode 1)
                  (goto-char (point-min))
                  (search-forward "PROJ-42")
                  (backward-char 2)
                  (let ((thing (gtd-md-nav--thing-at-point)))
                    (should (eq (plist-get thing :kind) 'ext))
                    (should (equal (plist-get thing :ext-kind) "jira"))
                    (should (equal (plist-get thing :ref) "jira:PROJ-42"))))
              (kill-buffer (current-buffer)))))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005
(ert-deftest test-gtd-md-nav-orphaned-doco-silent-nil-and-no-spawn ()
  "Verify orphaned bare `doco.*' returns nil and spawns zero subprocesses."
  (let* ((tmp (make-temp-file "gtd-nav-orphan-" t))
         (process-environment (cons "AGENTIC_GTD_CONFIG=" process-environment))
         (gtd-md-nav-user-config-file (expand-file-name "no-user.toml" tmp)))
    (test-gtd-md-nav--reset-ext-state)
    (unwind-protect
        (let* ((fix (test-gtd-md-nav--write-ext-fixture tmp t))
               (note (expand-file-name "ORPHAN.md" tmp))
               (spawn-count 0))
          (with-temp-file note (insert "- Unpaired doco.orphan999 here\n"))
          (with-temp-file (plist-get fix :ledger)
            (insert "* TODO Plain task\n  - Orphan doco.orphan888\n"))
          (cl-letf (((symbol-function 'make-process)
                     (lambda (&rest _) (cl-incf spawn-count) nil)))
            (with-current-buffer (find-file-noselect note)
              (unwind-protect
                  (progn
                    (gtd-md-nav-mode 1)
                    (goto-char (point-min))
                    (search-forward "doco.orphan999")
                    (backward-char 2)
                    (should-not (gtd-md-nav--thing-at-point))
                    (let ((captured 'unset))
                      (gtd-md-nav-eldoc-fn (lambda (s) (setq captured s)))
                      (should (eq captured 'unset))))
                (kill-buffer (current-buffer))))
            (with-current-buffer (find-file-noselect (plist-get fix :ledger))
              (unwind-protect
                  (progn
                    (gtd-md-nav-mode 1)
                    (goto-char (point-min))
                    (search-forward "doco.orphan888")
                    (backward-char 2)
                    (should-not (gtd-md-nav--thing-at-point)))
                (kill-buffer (current-buffer)))))
          (should (= spawn-count 0)))
      (delete-directory tmp t))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(ert-deftest test-gtd-md-nav-format-ext-summary-deduplicates-legacy-brackets ()
  "Verify plain titles and legacy pre-bracketed cache titles render cleanly."
  (let ((plain (make-hash-table :test 'equal))
        (legacy-cl (make-hash-table :test 'equal))
        (legacy-doc (make-hash-table :test 'equal)))
    (puthash "status" "DOC" plain)
    (puthash "title" "Q4 Design" plain)
    (puthash "turn_state" "INFO" plain)
    (puthash "turn_summary" "" plain)
    (puthash "summary_lines" '("Owner: alice | Modified: 2d") plain)
    (should (equal (gtd-md-nav--format-ext-summary-lines plain "gdoc:abc" "doc")
                   '("[DOC] gdoc:abc: Q4 Design"
                     "Owner: alice | Modified: 2d")))
    (puthash "status" "PENDING" legacy-cl)
    (puthash "title" "[cl/123 | PENDING | Wait: bob 1d] Fix bug" legacy-cl)
    (puthash "turn_state" "WAITING" legacy-cl)
    (puthash "turn_summary" "Wait: bob 1d" legacy-cl)
    (should (equal (gtd-md-nav--format-ext-summary-lines legacy-cl "cl/123" "cl")
                   '("[PENDING] cl/123: Fix bug"
                     "Turn (WAITING): Wait: bob 1d")))
    (puthash "status" "DOC" legacy-doc)
    (puthash "title" "[Doc | mod 2d] Q4 Design" legacy-doc)
    (puthash "turn_state" "INFO" legacy-doc)
    (puthash "turn_summary" "" legacy-doc)
    (should (equal (gtd-md-nav--format-ext-summary-lines legacy-doc "gdoc:abc" "doc")
                   '("[DOC] gdoc:abc: Q4 Design")))))

(provide 'test-gtd-md-nav)
;;; test-gtd-md-nav.el ends here
