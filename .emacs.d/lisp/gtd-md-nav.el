;;; gtd-md-nav.el --- Opt-in GTD Markdown & Org task navigation -*- lexical-binding: t; -*-
;; Governing: SPEC-0002, REQ-0005

;;; Commentary:
;; Provides opt-in `eldoc' hover cards, `C-c d' full-detail inspection,
;; drift-healed `C-c C-o' / `M-.' task jumps, `M-,' return navigation, and
;; `M-?' / `C-?' (`xref' / `helm-xref') cross-document reference listings for
;; GTD Markdown schedules and the configurable Org task ledger (`gtd.org').
;;
;; Activation is gated on TOML configuration (`[emacs] enabled = true') using
;; the precedence:
;;   1. $AGENTIC_GTD_CONFIG
;;   2. <workspace>/config.toml
;;   3. ~/.config/agentic-gtd/config.toml
;;
;; Usage Example (in ~/.emacs or init.el):
;;   (add-to-list 'load-path "~/.emacs.d/lisp")
;;   (require 'gtd-md-nav)
;;   (setq gtd-md-nav-ledger-filename "gtd.org")
;;   (gtd-md-nav-setup-hooks)

;;; Code:

(require 'cl-lib)
(require 'eldoc)
(require 'json)
(require 'subr-x)
(require 'xref)

(declare-function popup-tip "popup" (string &rest args))
(declare-function markdown-link-p "markdown-mode" ())
(declare-function markdown-link-url "markdown-mode" ())
(defvar markdown-follow-link-functions)

(defgroup gtd-md-nav nil
  "Opt-in GTD Markdown and Org task navigation via sidecar JSON index."
  :group 'convenience
  :prefix "gtd-md-nav-")

(defcustom gtd-md-nav-ledger-filename "gtd.org"
  "Basename of the GTD Org task ledger file.
Buffers visiting this file or Markdown files in a workspace containing this
file are eligible for `gtd-md-nav-mode' when opted in via TOML config."
  :type 'string
  :group 'gtd-md-nav)

(defcustom gtd-md-nav-index-relpath ".gtd/task_index.json"
  "Default relative path from the GTD root to the sidecar task index."
  :type 'string
  :group 'gtd-md-nav)

(defcustom gtd-md-nav-eldoc-max-lines 5
  "Maximum echo-area lines used by `eldoc' hover cards in `gtd-md-nav-mode'."
  :type 'integer
  :group 'gtd-md-nav)

(defcustom gtd-md-nav-user-config-file "~/.config/agentic-gtd/config.toml"
  "User-global fallback TOML configuration path."
  :type 'file
  :group 'gtd-md-nav)

(defconst gtd-md-nav--career-follow-words
  '("baseline" "em" "eng" "engineer" "ic" "impact" "level" "multiplier"
    "pm" "promo" "promotion" "readiness" "rubric" "scope" "senior" "staff"
    "swe" "tl" "toil" "trait" "work")
  "Words following `L1'..`L8' that indicate career-level prose.")

(defconst gtd-md-nav--career-precede-words
  '("at" "baseline" "career" "high-impact" "in" "level" "promo" "rubric"
    "sustainable" "target")
  "Words preceding `L1'..`L8' that indicate career-level prose.")

(defvar gtd-md-nav--index-cache (make-hash-table :test 'equal)
  "Cache mapping expanded index path to (MTIME SIZE PARSED-HASH-TABLE).")

;;; Configuration & Workspace Discovery

(defun gtd-md-nav--find-root (&optional file-path)
  "Return the GTD workspace root containing `gtd-md-nav-ledger-filename'."
  (let ((target (or file-path (buffer-file-name))))
    (when target
      (let ((dir (locate-dominating-file target gtd-md-nav-ledger-filename)))
        (when dir
          (file-name-as-directory (expand-file-name dir)))))))

(defun gtd-md-nav--parse-toml-file (path)
  "Parse `[task_index]' and `[emacs]' keys from TOML file at PATH.
Returns a plist (:emacs-enabled BOOL :eldoc-multiline BOOL :index-path STR
:ledger-filename STR)."
  (let ((section nil)
        (emacs-enabled nil)
        (eldoc-multiline t)
        (index-path gtd-md-nav-index-relpath)
        (ledger-filename gtd-md-nav-ledger-filename))
    (with-temp-buffer
      (insert-file-contents path)
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((raw-line (buffer-substring-no-properties
                          (line-beginning-position) (line-end-position)))
               ;; Strip inline comments outside quoted strings (simple TOML).
               (line (string-trim
                      (replace-regexp-in-string
                       "\\(?:^\\|[ \t]\\)#.*$" "" raw-line))))
          (cond
           ((string-match "^\\[\\([A-Za-z0-9_.-]+\\)\\]$" line)
            (setq section (match-string 1 line)))
           ((string-match
             "^\\([A-Za-z0-9_-]+\\)[ \t]*=[ \t]*\\(.+\\)$" line)
            (let ((key (match-string 1 line))
                  (val (string-trim (match-string 2 line))))
              (cond
               ((and (equal section "emacs") (equal key "enabled"))
                (setq emacs-enabled (equal val "true")))
               ((and (equal section "emacs") (equal key "eldoc_multiline"))
                (setq eldoc-multiline (equal val "true")))
               ((and (equal section "task_index") (equal key "path")
                     (string-match "^\"\\([^\"]+\\)\"$" val))
                (setq index-path (match-string 1 val)))
               ((and (equal section "task_index")
                     (equal key "ledger_filename")
                     (string-match "^\"\\([^\"]+\\)\"$" val))
                (setq ledger-filename (match-string 1 val))))))))
        (forward-line 1)))
    (list :emacs-enabled emacs-enabled
          :eldoc-multiline eldoc-multiline
          :index-path index-path
          :ledger-filename ledger-filename)))

(defun gtd-md-nav--resolve-config (root)
  "Resolve TOML config for GTD workspace ROOT using strict precedence."
  (let* ((env-raw (getenv "AGENTIC_GTD_CONFIG"))
         (env-path (and env-raw (not (string-empty-p (string-trim env-raw)))
                        (expand-file-name (string-trim env-raw))))
         (ws-path (and root (expand-file-name "config.toml" root)))
         (user-path (expand-file-name gtd-md-nav-user-config-file))
         (chosen (cond
                  (env-path
                   (if (file-regular-p env-path)
                       env-path
                     (message "gtd-md-nav: AGENTIC_GTD_CONFIG file not found: %s"
                              env-path)
                     nil))
                  ((and ws-path (file-regular-p ws-path)) ws-path)
                  ((file-regular-p user-path) user-path)
                  (t nil))))
    (if chosen
        (gtd-md-nav--parse-toml-file chosen)
      (list :emacs-enabled nil
            :eldoc-multiline t
            :index-path gtd-md-nav-index-relpath
            :ledger-filename gtd-md-nav-ledger-filename))))

;; Governing: SPEC-0002, REQ-0002, REQ-0005
(defun gtd-md-nav-opted-in-p (&optional file-path)
  "Return non-nil if FILE-PATH belongs to an opted-in GTD workspace."
  (let ((root (gtd-md-nav--find-root file-path)))
    (when root
      (plist-get (gtd-md-nav--resolve-config root) :emacs-enabled))))

;;; Cached Sidecar Index Loading

(defun gtd-md-nav--index-path (root)
  "Return expanded path to the sidecar task index for workspace ROOT."
  (let* ((cfg (gtd-md-nav--resolve-config root))
         (rel (or (plist-get cfg :index-path) gtd-md-nav-index-relpath)))
    (if (file-name-absolute-p rel)
        rel
      (expand-file-name rel root))))

(defun gtd-md-nav--load-index (root)
  "Load and cache the JSON sidecar index for ROOT by `(mtime . size)'."
  (let* ((path (gtd-md-nav--index-path root))
         (attrs (and path (file-attributes path))))
    (when (and attrs (file-regular-p path))
      (let* ((mtime (file-attribute-modification-time attrs))
             (size (file-attribute-size attrs))
             (cached (gethash path gtd-md-nav--index-cache)))
        (if (and cached
                 (equal (nth 0 cached) mtime)
                 (equal (nth 1 cached) size))
            (nth 2 cached)
          (condition-case nil
              (let ((parsed
                     (with-temp-buffer
                       (insert-file-contents path)
                       (goto-char (point-min))
                       (json-parse-buffer :object-type 'hash-table
                                          :array-type 'list
                                          :null-object nil
                                          :false-object :false))))
                (puthash path (list mtime size parsed) gtd-md-nav--index-cache)
                parsed)
            (error nil)))))))

;;; Token Parsing & False-Positive Guard

(defun gtd-md-nav--career-level-context-p (line start end num)
  "Return non-nil when bare `L<NUM>' at START..END in LINE is career prose."
  (when (and (<= 1 num) (<= num 8))
    (let* ((after (substring line end))
           (before (substring line 0 start))
           (follow (when (string-match
                          "^[ \t]*\\(\\+\\|->\\|/L[1-8]\\b\\|-L[1-8]\\b\\|[A-Za-z-]+\\)"
                          after)
                     (downcase (match-string 1 after))))
           (precede (when (string-match "\\([A-Za-z-]+\\)[ \t]*$" before)
                      (downcase (match-string 1 before)))))
      (or (and follow
               (or (member follow '("+" "->"))
                   (string-prefix-p "/l" follow)
                   (string-prefix-p "-l" follow)
                   (member follow gtd-md-nav--career-follow-words)
                   (cl-some (lambda (part)
                              (member part gtd-md-nav--career-follow-words))
                            (split-string follow "-"))))
          (and precede
               (member precede gtd-md-nav--career-precede-words))))))

(defun gtd-md-nav--ledger-buffer-p (&optional root)
  "Return non-nil if the current buffer visits the GTD ledger file."
  (when (buffer-file-name)
    (let* ((resolved-root (or root (gtd-md-nav--find-root)))
           (cfg (and resolved-root (gtd-md-nav--resolve-config resolved-root)))
           (ledger-name (or (plist-get cfg :ledger-filename)
                            gtd-md-nav-ledger-filename)))
      (string= (file-name-nondirectory (buffer-file-name)) ledger-name))))

(defun gtd-md-nav--org-task-at-point (index)
  "Resolve the current Org heading in the ledger buffer against INDEX."
  (let ((tasks (and index (gethash "tasks" index)))
        (line-map (and index (gethash "line_map" index))))
    (when (and (hash-table-p tasks) (hash-table-p line-map))
      (save-excursion
        (end-of-line)
        (when (re-search-backward "^\\*+\\s-+\\(.+\\)$" nil t)
          (let* ((heading-line (line-number-at-pos (point)))
                 (raw-heading (buffer-substring-no-properties
                               (line-beginning-position) (line-end-position)))
                 (by-line-id (gethash (format "L%d" heading-line) line-map))
                 (by-line-rec (and by-line-id (gethash by-line-id tasks)))
                 (found nil))
            (cond
             ((and by-line-rec
                   (equal (gethash "raw_heading" by-line-rec) raw-heading))
              by-line-rec)
             (t
              (maphash
               (lambda (_id rec)
                 (when (and (not found)
                            (equal (gethash "raw_heading" rec) raw-heading))
                   (setq found rec)))
               tasks)
              (or found by-line-rec)))))))))

;; Governing: SPEC-0002, REQ-0005
(defun gtd-md-nav--ref-at-point (ledger-filename)
  "Extract a task reference plist at point in a Markdown buffer, or nil.
Returns (:token \"L<N>\" :explicit BOOL :line N) when point is on a standard
Markdown link `[...](gtd.org#L<N>)', qualified `gtd(.org)?#L<N>', or bare
`L<N>' not in career-level prose."
  (let* ((bol (line-beginning-position))
         (eol (line-end-position))
         (col (- (point) bol))
         (line (buffer-substring-no-properties bol eol))
         (escaped (regexp-quote ledger-filename))
         (stem (regexp-quote (file-name-sans-extension ledger-filename)))
         (link-re (concat "\\[[^]]*\\]("
                          "\\(?:[^)[:space:]]*/\\)?"
                          escaped "#L\\([0-9]+\\))"))
         (qual-re (concat "\\(?:^\\|[^A-Za-z0-9_/.-]\\)"
                          "\\(?:" escaped "\\|" stem "\\)#L\\([0-9]+\\)\\_>"))
         (bare-re "\\(?:^\\|[^A-Za-z0-9_/#.-]\\)\\(L\\([0-9]+\\)\\)\\_>")
         (result nil))
    ;; 1. Standard CommonMark relative link `[L521](gtd.org#L521)`.
    (let ((pos 0))
      (while (and (not result) (string-match link-re line pos))
        (let ((mstart (match-beginning 0))
              (mend (match-end 0))
              (num (string-to-number (match-string 1 line))))
          (if (and (<= mstart col) (<= col mend) (> num 0))
              (setq result (list :token (format "L%d" num)
                                 :explicit t
                                 :line num))
            (setq pos mend)))))
    ;; 2. Qualified `gtd.org#L521` or `gtd#L521`.
    (let ((pos 0))
      (while (and (not result) (string-match qual-re line pos))
        (let ((mstart (match-beginning 0))
              (mend (match-end 0))
              (num (string-to-number (match-string 1 line))))
          (if (and (<= mstart col) (<= col mend) (> num 0))
              (setq result (list :token (format "L%d" num)
                                 :explicit t
                                 :line num))
            (setq pos mend)))))
    ;; 3. Bare `L521` (reject URLs and career-level prose).
    (let ((pos 0))
      (while (and (not result) (string-match bare-re line pos))
        (let ((tok-start (match-beginning 1))
              (tok-end (match-end 1))
              (num (string-to-number (match-string 2 line))))
          (if (and (<= tok-start col) (<= col tok-end) (> num 0)
                   (not (gtd-md-nav--career-level-context-p
                         line tok-start tok-end num)))
              (setq result (list :token (format "L%d" num)
                                 :explicit nil
                                 :line num))
            (setq pos tok-end)))))
    result))

;; Governing: SPEC-0002, REQ-0005
(defun gtd-md-nav--resolve-task-at-point ()
  "Resolve the task record at point using the sidecar index, or return nil."
  (let* ((root (gtd-md-nav--find-root))
         (index (and root (gtd-md-nav--load-index root))))
    (when index
      (if (gtd-md-nav--ledger-buffer-p root)
          (gtd-md-nav--org-task-at-point index)
        (let* ((ledger-name (or (gethash "ledger_filename" index)
                                gtd-md-nav-ledger-filename))
               (ref (gtd-md-nav--ref-at-point ledger-name))
               (tasks (gethash "tasks" index))
               (line-map (gethash "line_map" index))
               (all-doc-refs (gethash "doc_refs" index)))
          (when (and ref (hash-table-p tasks))
            (let* ((token (plist-get ref :token))
                   (explicit (plist-get ref :explicit))
                   (rel-doc (and (buffer-file-name)
                                 (file-relative-name (buffer-file-name) root)))
                   (doc-table (and rel-doc (hash-table-p all-doc-refs)
                                   (gethash rel-doc all-doc-refs)))
                   (doc-org-id (and (hash-table-p doc-table)
                                    (gethash token doc-table)))
                   (org-id (or doc-org-id
                               (and explicit (hash-table-p line-map)
                                    (gethash token line-map)))))
              (when org-id
                (gethash org-id tasks)))))))))

;;; Live Buffer Drift Fallback

(defun gtd-md-nav--locate-live-line (root task)
  "Return the current live 1-based line of TASK in ROOT's ledger file.
Scans an open modified ledger buffer first so unsaved edits still jump to the
moved heading."
  (let* ((index (gtd-md-nav--load-index root))
         (ledger-name (or (and index (gethash "ledger_filename" index))
                          gtd-md-nav-ledger-filename))
         (ledger-path (expand-file-name ledger-name root))
         (indexed-line (or (gethash "line" task) 1))
         (org-id (gethash "org_id" task))
         (raw-heading (gethash "raw_heading" task))
         (title (gethash "title" task))
         (buf (find-buffer-visiting ledger-path)))
    (if (not (and buf (buffer-live-p buf)))
        indexed-line
      (with-current-buffer buf
        (save-excursion
          (save-restriction
            (widen)
            (let ((found nil))
              ;; 1. Check indexed line directly first if raw heading matches.
              (goto-char (point-min))
              (forward-line (1- indexed-line))
              (when (and raw-heading
                         (equal (buffer-substring-no-properties
                                 (line-beginning-position) (line-end-position))
                                raw-heading))
                (setq found indexed-line))
              ;; 2. Scan for explicit :ID: / :CUSTOM_ID: property drawer match.
              (when (and (not found) org-id)
                (goto-char (point-min))
                (when (re-search-forward
                       (concat "^[ \t]*:\\(?:ID\\|CUSTOM_ID\\):[ \t]+"
                               (regexp-quote org-id) "[ \t]*$")
                       nil t)
                  (when (re-search-backward "^\\*+\\s-+" nil t)
                    (setq found (line-number-at-pos (point))))))
              ;; 3. Scan for exact raw_heading line.
              (when (and (not found) raw-heading)
                (goto-char (point-min))
                (when (re-search-forward
                       (concat "^" (regexp-quote raw-heading) "$")
                       nil t)
                  (setq found (line-number-at-pos (line-beginning-position)))))
              ;; 4. Scan for heading containing the clean title.
              (when (and (not found) title)
                (goto-char (point-min))
                (when (re-search-forward
                       (concat "^\\*+\\s-+.*" (regexp-quote title))
                       nil t)
                  (setq found (line-number-at-pos (line-beginning-position)))))
              (or found indexed-line))))))))

;;; Eldoc & Detail Popup Formatting

(defun gtd-md-nav--format-header (task root)
  "Format the compact one-line header for TASK."
  (let* ((state (let ((s (gethash "state" task)))
                  (if (and s (not (string-empty-p s))) s "ITEM")))
         (prio (gethash "priority" task))
         (dl (gethash "deadline" task))
         (title (or (gethash "title" task) ""))
         (live-line (gtd-md-nav--locate-live-line root task))
         (ledger-name (or (and (gtd-md-nav--load-index root)
                               (gethash "ledger_filename"
                                        (gtd-md-nav--load-index root)))
                          gtd-md-nav-ledger-filename))
         (meta (string-join
                (delq nil
                      (list (if prio (format "%s #%s" state prio) state)
                            (when dl (format "DL %s" dl))))
                " | ")))
    (format "[%s] %s (%s:L%d)" meta title ledger-name live-line)))

(defun gtd-md-nav--format-eldoc-card (task root)
  "Format a concise 2-to-3-line hover card for TASK."
  (let* ((header (gtd-md-nav--format-header task root))
         (summary (gethash "ai_summary" task))
         (ancestors (gethash "ancestors" task))
         (dod-rem (gethash "dod_remaining" task))
         (dod-tot (or (gethash "dod_total" task) 0))
         (parent-str (when ancestors (string-join ancestors " > ")))
         (dod-str (when (> dod-tot 0)
                    (format "Remaining DoD: %d/%d" (length dod-rem) dod-tot)))
         (footer (string-join
                  (delq nil (list (when parent-str
                                    (format "Parent: %s" parent-str))
                                  dod-str))
                  " | "))
         (lines (delq nil
                      (list header
                            (when (and summary (not (string-empty-p summary)))
                              (format "Summary: %s" summary))
                            (when (and footer (not (string-empty-p footer)))
                              footer)))))
    (string-join lines "\n")))

(defun gtd-md-nav--format-full-details (task root)
  "Format a full-detail card for TASK (used by `C-c d')."
  (let* ((index (gtd-md-nav--load-index root))
         (org-id (gethash "org_id" task))
         (header (gtd-md-nav--format-header task root))
         (summary (gethash "ai_summary" task))
         (ancestors (gethash "ancestors" task))
         (dod-rem (gethash "dod_remaining" task))
         (dod-tot (or (gethash "dod_total" task) 0))
         (logbook (gethash "latest_logbook" task))
         (refs (gethash "refs" task))
         (all-mentions (and index (gethash "doc_mentions" index)))
         (mentions (and (hash-table-p all-mentions) org-id
                        (gethash org-id all-mentions)))
         (parts (list header)))
    (when (and summary (not (string-empty-p summary)))
      (push (format "Summary: %s" summary) parts))
    (when ancestors
      (push (format "Parent: %s" (string-join ancestors " > ")) parts))
    (when (> dod-tot 0)
      (push (format "Remaining DoD (%d/%d):" (length dod-rem) dod-tot) parts)
      (dolist (item dod-rem)
        (push (format "  - [ ] %s" item) parts)))
    (when (and logbook (not (string-empty-p logbook)))
      (push (format "Latest Log: %s" logbook) parts))
    (when refs
      (push (format "Refs: %s" (string-join refs ", ")) parts))
    (when mentions
      (push (format "Mentions (%d): %s"
                    (length mentions)
                    (string-join
                     (mapcar (lambda (m)
                               (format "%s:L%d"
                                       (gethash "doc" m)
                                       (gethash "line" m)))
                             mentions)
                     ", "))
            parts))
    (string-join (nreverse parts) "\n")))

;; Governing: SPEC-0002, REQ-0005
(defun gtd-md-nav-eldoc-fn (callback &rest _ignored)
  "Eldoc documentation function displaying GTD task cards at point."
  (let* ((root (gtd-md-nav--find-root))
         (task (and root (gtd-md-nav--resolve-task-at-point))))
    (when task
      (funcall callback (gtd-md-nav--format-eldoc-card task root))
      t)))

;; Governing: SPEC-0002, REQ-0005
(defun gtd-md-nav-show-details ()
  "Display full task metadata at point via `popup-tip' or `*GTD Task Details*'."
  (interactive)
  (let* ((root (gtd-md-nav--find-root))
         (task (and root (gtd-md-nav--resolve-task-at-point))))
    (if (not task)
        (message "No GTD task reference at point.")
      (let ((details (gtd-md-nav--format-full-details task root)))
        (if (and (not noninteractive) (require 'popup nil t))
            (popup-tip details)
          (with-current-buffer (get-buffer-create "*GTD Task Details*")
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert details "\n")
              (goto-char (point-min))
              (special-mode))
            (display-buffer (current-buffer))))))))

;;; Standard Link Follow & Xref / Helm-Xref Backend

(defun gtd-md-nav--jump-to-task (root task)
  "Jump to TASK's live line in ROOT's ledger, pushing an xref return marker."
  (let* ((index (gtd-md-nav--load-index root))
         (ledger-name (or (and index (gethash "ledger_filename" index))
                          gtd-md-nav-ledger-filename))
         (ledger-path (expand-file-name ledger-name root))
         (live-line (gtd-md-nav--locate-live-line root task)))
    (xref-push-marker-stack)
    (find-file ledger-path)
    (goto-char (point-min))
    (forward-line (1- live-line))
    (when (fboundp 'org-fold-show-context)
      (ignore-errors (org-fold-show-context)))
    t))

;; Governing: SPEC-0002, REQ-0005
(defun gtd-md-nav-follow-link (url)
  "Hook for `markdown-follow-link-functions' handling `gtd.org#L<N>' links."
  (let* ((root (gtd-md-nav--find-root))
         (index (and root (gtd-md-nav--load-index root)))
         (ledger-name (or (and index (gethash "ledger_filename" index))
                          gtd-md-nav-ledger-filename))
         (url-re (concat "^\\(?:[^/]+/\\)*"
                         (regexp-quote ledger-name)
                         "#L\\([0-9]+\\)$")))
    (when (and root index (stringp url) (string-match url-re url))
      (let* ((token (format "L%d" (string-to-number (match-string 1 url))))
             (rel-doc (and (buffer-file-name)
                           (file-relative-name (buffer-file-name) root)))
             (all-doc-refs (gethash "doc_refs" index))
             (doc-table (and rel-doc (hash-table-p all-doc-refs)
                             (gethash rel-doc all-doc-refs)))
             (tasks (gethash "tasks" index))
             (line-map (gethash "line_map" index))
             (org-id (or (and (hash-table-p doc-table)
                              (gethash token doc-table))
                         (and (hash-table-p line-map)
                              (gethash token line-map))))
             (task (and org-id (hash-table-p tasks) (gethash org-id tasks))))
        (when task
          (gtd-md-nav--jump-to-task root task))))))

;; Governing: SPEC-0002, REQ-0005
(defun gtd-md-nav-xref-backend ()
  "Xref backend symbol for `gtd-md-nav-mode'."
  'gtd-md-nav)

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql gtd-md-nav)))
  "Return the stable `org_id' of the GTD task reference at point, or nil."
  (let ((task (gtd-md-nav--resolve-task-at-point)))
    (when task
      (gethash "org_id" task))))

(cl-defmethod xref-backend-identifier-completion-table ((_backend (eql gtd-md-nav)))
  "Return completion candidates of all indexed `org_id's."
  (let* ((root (gtd-md-nav--find-root))
         (index (and root (gtd-md-nav--load-index root)))
         (tasks (and index (gethash "tasks" index)))
         (ids nil))
    (when (hash-table-p tasks)
      (maphash (lambda (k _v) (push k ids)) tasks))
    ids))

(defun gtd-md-nav--make-ledger-xref (root task label-prefix)
  "Construct an `xref-item' pointing to TASK's live line in ROOT's ledger."
  (let* ((index (gtd-md-nav--load-index root))
         (ledger-name (or (and index (gethash "ledger_filename" index))
                          gtd-md-nav-ledger-filename))
         (ledger-path (expand-file-name ledger-name root))
         (live-line (gtd-md-nav--locate-live-line root task))
         (state (or (gethash "state" task) ""))
         (title (or (gethash "title" task) ""))
         (summary (string-trim (format "%s [%s] %s" label-prefix state title))))
    (xref-make summary (xref-make-file-location ledger-path live-line 0))))

;; Governing: SPEC-0002, REQ-0005
(cl-defmethod xref-backend-definitions ((_backend (eql gtd-md-nav)) org-id)
  "Return definition `xref-item' list for ORG-ID in the GTD ledger."
  (let* ((root (gtd-md-nav--find-root))
         (index (and root (gtd-md-nav--load-index root)))
         (tasks (and index (gethash "tasks" index)))
         (task (and (hash-table-p tasks) (gethash org-id tasks))))
    (when task
      (list (gtd-md-nav--make-ledger-xref root task "DEF")))))

;; Governing: SPEC-0002, REQ-0005
(cl-defmethod xref-backend-references ((_backend (eql gtd-md-nav)) org-id)
  "Return hierarchy and cross-document mention `xref-item's for ORG-ID."
  (let* ((root (gtd-md-nav--find-root))
         (index (and root (gtd-md-nav--load-index root)))
         (tasks (and index (gethash "tasks" index)))
         (task (and (hash-table-p tasks) (gethash org-id tasks)))
         (items nil))
    (when task
      ;; 1. Definition in gtd.org
      (push (gtd-md-nav--make-ledger-xref root task "TASK") items)
      ;; 2. Parent heading in gtd.org
      (let* ((parent-id (gethash "parent_id" task))
             (parent (and parent-id (gethash parent-id tasks))))
        (when parent
          (push (gtd-md-nav--make-ledger-xref root parent "PARENT") items)))
      ;; 3. Child subtasks in gtd.org
      (dolist (child-id (gethash "children_ids" task))
        (let ((child (gethash child-id tasks)))
          (when child
            (push (gtd-md-nav--make-ledger-xref root child "CHILD") items))))
      ;; 4. Schedule & review-plan Markdown mentions
      (let* ((all-mentions (gethash "doc_mentions" index))
             (mentions (and (hash-table-p all-mentions)
                            (gethash org-id all-mentions))))
        (dolist (m mentions)
          (let* ((doc (gethash "doc" m))
                 (line (or (gethash "line" m) 1))
                 (text (or (gethash "text" m) ""))
                 (full-path (expand-file-name doc root)))
            (push (xref-make (format "MENTION %s" text)
                             (xref-make-file-location full-path line 0))
                  items)))))
    (nreverse items)))

;;; Minor Mode & Opt-In Hook Wiring

(defvar gtd-md-nav-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c d") #'gtd-md-nav-show-details)
    map)
  "Keymap for `gtd-md-nav-mode'.")

;; Governing: SPEC-0002, REQ-0005
;;;###autoload
(define-minor-mode gtd-md-nav-mode
  "Minor mode providing GTD sidecar `eldoc', link-follow, and `xref' navigation."
  :lighter " GTDNav"
  :keymap gtd-md-nav-mode-map
  (if gtd-md-nav-mode
      (let* ((root (gtd-md-nav--find-root))
             (cfg (and root (gtd-md-nav--resolve-config root))))
        (add-hook 'eldoc-documentation-functions #'gtd-md-nav-eldoc-fn nil t)
        (add-hook 'xref-backend-functions #'gtd-md-nav-xref-backend -10 t)
        (when (derived-mode-p 'markdown-mode)
          (add-hook 'markdown-follow-link-functions
                    #'gtd-md-nav-follow-link -10 t))
        (when (plist-get cfg :eldoc-multiline)
          (setq-local eldoc-echo-area-use-multiline-p
                      gtd-md-nav-eldoc-max-lines))
        (eldoc-mode 1))
    (remove-hook 'eldoc-documentation-functions #'gtd-md-nav-eldoc-fn t)
    (remove-hook 'xref-backend-functions #'gtd-md-nav-xref-backend t)
    (remove-hook 'markdown-follow-link-functions #'gtd-md-nav-follow-link t)))

;; Governing: SPEC-0002, REQ-0005
;;;###autoload
(defun gtd-md-nav-maybe-enable ()
  "Enable `gtd-md-nav-mode' when buffer is in an opted-in GTD workspace.
Activates for Markdown buffers inside a workspace containing
`gtd-md-nav-ledger-filename' and for the ledger file itself."
  (when (and (buffer-file-name)
             (gtd-md-nav-opted-in-p)
             (or (derived-mode-p 'markdown-mode)
                 (gtd-md-nav--ledger-buffer-p)))
    (gtd-md-nav-mode 1)))

;; Governing: SPEC-0002, REQ-0005
;;;###autoload
(defun gtd-md-nav-setup-hooks ()
  "Register opt-in `gtd-md-nav-maybe-enable' hooks for Markdown and Org modes."
  (add-hook 'markdown-mode-hook #'gtd-md-nav-maybe-enable)
  (add-hook 'org-mode-hook #'gtd-md-nav-maybe-enable))

(provide 'gtd-md-nav)
;;; gtd-md-nav.el ends here
