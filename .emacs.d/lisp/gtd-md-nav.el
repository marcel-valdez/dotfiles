;;; gtd-md-nav.el --- Opt-in GTD Markdown & Org task navigation -*- lexical-binding: t; -*-
;; Governing: SPEC-0002, REQ-0002, REQ-0005, REQ-0007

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
(require 'url-parse)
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

(defcustom gtd-md-nav-ext-cache-relpath ".gtd/external_cache.json"
  "Default relative path from the GTD root to the external ref cache."
  :type 'string
  :group 'gtd-md-nav)

(defcustom gtd-md-nav-task-index-command nil
  "Optional command (string or argv list) to invoke `gtd_task_index.py'."
  :type '(choice (const :tag "Auto-detect" nil)
                 string
                 (repeat string))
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

(defvar gtd-md-nav--ext-cache-cache (make-hash-table :test 'equal)
  "Cache mapping expanded external cache path to (MTIME SIZE PARSED-HASH-TABLE).")

(defvar gtd-md-nav--ext-inflight (make-hash-table :test 'equal)
  "Global map of (EXPANDED-ROOT . CANONICAL-REF) to live refresh process.")

(defvar gtd-md-nav--ext-last-completed (make-hash-table :test 'equal)
  "Global map of (EXPANDED-ROOT . CANONICAL-REF) to completion epoch.")

(defvar-local gtd-md-nav--details-context nil
  "Buffer-local context plist for live `*GTD Task Details*' refreshes.")

(defvar gtd-md-nav--suppress-ext-spawn nil
  "Non-nil while sentinel-driven `eldoc' refresh must not spawn `refresh-ext'.")

;;; Configuration & Workspace Discovery

(defun gtd-md-nav--find-root (&optional file-path)
  "Return the GTD workspace root containing `gtd-md-nav-ledger-filename'."
  (let ((target (or file-path (buffer-file-name))))
    (when target
      (let ((dir (locate-dominating-file target gtd-md-nav-ledger-filename)))
        (when dir
          (file-name-as-directory (expand-file-name dir)))))))

;; Governing: SPEC-0002, REQ-0002, REQ-0005
(defun gtd-md-nav--parse-toml-file (path)
  "Parse `[task_index]', `[emacs]', and `[external_refs]' keys from PATH.
Returns a plist with task index, Emacs, and external_refs settings."
  (let ((section nil)
        (emacs-enabled nil)
        (eldoc-multiline t)
        (index-path gtd-md-nav-index-relpath)
        (ledger-filename gtd-md-nav-ledger-filename)
        (ext-enabled nil)
        (ext-cache-path gtd-md-nav-ext-cache-relpath)
        (ext-ttl-seconds 3600)
        (ext-error-backoff-seconds 120)
        (ext-debounce-seconds 10))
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
                (setq ledger-filename (match-string 1 val)))
               ((and (equal section "external_refs") (equal key "enabled"))
                (setq ext-enabled (equal val "true")))
               ((and (equal section "external_refs")
                     (equal key "cache_path")
                     (or (string-match "^\"\\([^\"]+\\)\"$" val)
                         (string-match "^'\\([^']+\\)'$" val)))
                (setq ext-cache-path (match-string 1 val)))
               ((and (equal section "external_refs")
                     (equal key "ttl_seconds")
                     (string-match "^[0-9]+$" val))
                (let ((n (string-to-number val)))
                  (when (>= n 1)
                    (setq ext-ttl-seconds n))))
               ((and (equal section "external_refs")
                     (equal key "error_backoff_seconds")
                     (string-match "^[0-9]+$" val))
                (let ((n (string-to-number val)))
                  (when (>= n 1)
                    (setq ext-error-backoff-seconds n))))
               ((and (equal section "external_refs")
                     (equal key "debounce_seconds")
                     (string-match "^[0-9]+$" val))
                (setq ext-debounce-seconds (string-to-number val))))))))
        (forward-line 1)))
    (list :emacs-enabled emacs-enabled
          :eldoc-multiline eldoc-multiline
          :index-path index-path
          :ledger-filename ledger-filename
          :ext-enabled ext-enabled
          :ext-cache-path ext-cache-path
          :ext-ttl-seconds ext-ttl-seconds
          :ext-error-backoff-seconds ext-error-backoff-seconds
          :ext-debounce-seconds ext-debounce-seconds)))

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
            :ledger-filename gtd-md-nav-ledger-filename
            :ext-enabled nil
            :ext-cache-path gtd-md-nav-ext-cache-relpath
            :ext-ttl-seconds 3600
            :ext-error-backoff-seconds 120
            :ext-debounce-seconds 10))))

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

(defun gtd-md-nav--ext-cache-abs-path (root cache-path)
  "Return expanded path for CACHE-PATH relative to ROOT."
  (let ((rel (or cache-path gtd-md-nav-ext-cache-relpath)))
    (if (file-name-absolute-p rel)
        (expand-file-name rel)
      (expand-file-name rel root))))

(defun gtd-md-nav--invalidate-external-cache (root cache-path)
  "Remove cached external cache entry for ROOT and CACHE-PATH."
  (let ((path (gtd-md-nav--ext-cache-abs-path root cache-path)))
    (remhash path gtd-md-nav--ext-cache-cache)))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(defun gtd-md-nav--load-external-cache (root cache-path)
  "Load and cache `.gtd/external_cache.json' for ROOT and CACHE-PATH.
Invalidates by `(mtime . size)' and returns nil on missing or corrupt JSON."
  (let* ((path (gtd-md-nav--ext-cache-abs-path root cache-path))
         (attrs (and path (file-attributes path))))
    (when (and attrs (file-regular-p path))
      (let* ((mtime (file-attribute-modification-time attrs))
             (size (file-attribute-size attrs))
             (cached (gethash path gtd-md-nav--ext-cache-cache)))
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
                                          :false-object nil))))
                (let ((sv (and (hash-table-p parsed)
                               (gethash "schema_version" parsed))))
                  (when (and (hash-table-p parsed)
                             (or (null sv) (equal sv 1))
                             (hash-table-p (gethash "entries" parsed)))
                    (puthash path (list mtime size parsed)
                             gtd-md-nav--ext-cache-cache)
                    parsed)))
            (error nil)))))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(defun gtd-md-nav--find-task-index-command (root)
  "Return argv list to invoke `gtd_task_index.py' for workspace ROOT, or nil."
  (cond
   ((and (stringp gtd-md-nav-task-index-command)
         (not (string-empty-p gtd-md-nav-task-index-command)))
    (list gtd-md-nav-task-index-command))
   ((and (listp gtd-md-nav-task-index-command)
         gtd-md-nav-task-index-command)
    (copy-sequence gtd-md-nav-task-index-command))
   (t
    (let* ((scripts-py (and root (expand-file-name "scripts/gtd_task_index.py" root)))
           (bin-py (and root (expand-file-name "bin/gtd_task_index.py" root)))
           (exe (executable-find "gtd-task-index")))
      (cond
       ((and scripts-py (file-regular-p scripts-py))
        (list "python3" "-P" scripts-py))
       ((and bin-py (file-regular-p bin-py))
        (list "python3" "-P" bin-py))
       (exe
        (list exe)))))))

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

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(defun gtd-md-nav--parse-google-url (raw-url)
  "Canonicalize RAW-URL into an external ref plist, or return nil."
  (when (stringp raw-url)
    (let* ((cleaned (replace-regexp-in-string "[.,;:!?]+$" "" (string-trim raw-url)))
           (parsed (condition-case nil
                       (url-generic-parse-url cleaned)
                     (error nil)))
           (scheme (and parsed (url-type parsed) (downcase (url-type parsed)))))
      (when (member scheme '("http" "https"))
        (let* ((host (downcase (or (url-host parsed) "")))
               (pq (url-path-and-query parsed))
               (path (or (car pq) ""))
               (query-str (cdr pq))
               (query (and query-str (not (string-empty-p query-str))
                           (url-parse-query-string query-str))))
          (cond
           ((string= host "critique.corp.google.com")
            (when (string-match "^/cl/\\([0-9]+\\)\\(?:/.*\\)?$" path)
              (list :kind 'ext :ext-kind "cl"
                    :ref (concat "cl/" (match-string 1 path))
                    :parent-id nil :url cleaned)))
           ((string= host "cl")
            (when (string-match "^/\\([0-9]+\\)\\(?:/.*\\)?$" path)
              (list :kind 'ext :ext-kind "cl"
                    :ref (concat "cl/" (match-string 1 path))
                    :parent-id nil :url cleaned)))
           ((member host '("b.corp.google.com" "buganizer.corp.google.com"))
            (when (string-match "^/issues/\\([0-9]+\\)\\(?:/.*\\)?$" path)
              (list :kind 'ext :ext-kind "bug"
                    :ref (concat "b/" (match-string 1 path))
                    :parent-id nil :url cleaned)))
           ((string= host "b")
            (when (string-match "^/\\([0-9]+\\)\\(?:/.*\\)?$" path)
              (list :kind 'ext :ext-kind "bug"
                    :ref (concat "b/" (match-string 1 path))
                    :parent-id nil :url cleaned)))
           (t
            (let ((doc-id
                   (cond
                    ((string= host "docs.google.com")
                     (when (string-match
                            "^/\\(?:document\\|spreadsheets\\|presentation\\)/\\(?:u/[0-9]+/\\)?d/\\([A-Za-z0-9][A-Za-z0-9_-]*\\)\\(?:/.*\\)?$"
                            path)
                       (match-string 1 path)))
                    ((string= host "drive.google.com")
                     (cond
                      ((string-match
                        "^/\\(?:file\\|drive\\)/\\(?:u/[0-9]+/\\)?d/\\([A-Za-z0-9][A-Za-z0-9_-]*\\)\\(?:/.*\\)?$"
                        path)
                       (match-string 1 path))
                      ((string-match
                        "^/drive/\\(?:u/[0-9]+/\\)?folders/\\([A-Za-z0-9][A-Za-z0-9_-]*\\)\\(?:/.*\\)?$"
                        path)
                       (match-string 1 path))
                      ((member path '("/open" "/uc"))
                       (let ((id-val (cadr (assoc "id" query))))
                         (when (and id-val (string-match-p "^[A-Za-z0-9][A-Za-z0-9_-]*$" id-val))
                           id-val))))))))
              (when doc-id
                (let ((disco (cadr (assoc "disco" query))))
                  (if (and disco
                           (let ((case-fold-search nil))
                             (string-match-p "^doco\\.[A-Za-z0-9_-]\\{3,\\}$" disco)))
                      (list :kind 'ext :ext-kind "doco"
                            :ref disco :parent-id doc-id :url cleaned)
                    (list :kind 'ext :ext-kind "doc"
                          :ref (concat "gdoc:" doc-id)
                          :parent-id nil :url cleaned))))))))))))

(defun gtd-md-nav--parse-link-target-ext (raw-target)
  "Parse an Org or Markdown link target RAW-TARGET into an external ref plist."
  (when (stringp raw-target)
    (let ((target (string-trim raw-target)))
      (when (string-match "^<\\(.+\\)>$" target)
        (setq target (match-string 1 target)))
      (cond
       ((string-match-p "^https?://" target)
        (gtd-md-nav--parse-google-url target))
       ((let ((case-fold-search t))
          (string-match "^cl/\\([0-9]+\\)$" target))
        (list :kind 'ext :ext-kind "cl"
              :ref (concat "cl/" (match-string 1 target))
              :parent-id nil :url nil))
       ((let ((case-fold-search t))
          (string-match "^b/\\([0-9]+\\)$" target))
        (list :kind 'ext :ext-kind "bug"
              :ref (concat "b/" (match-string 1 target))
              :parent-id nil :url nil))
       ((let ((case-fold-search nil))
          (string-match "^\\(doco\\.[A-Za-z0-9_-]\\{3,\\}\\)$" target))
        (list :kind 'ext :ext-kind "doco"
              :ref (match-string 1 target)
              :parent-id nil :url nil))))))

(defun gtd-md-nav--parse-ledger-link-target (raw-target ledger-filename)
  "Return task ref plist when RAW-TARGET points to LEDGER-FILENAME#L<N>."
  (when (stringp raw-target)
    (let ((trimmed (string-trim raw-target)))
      (when (not (string-match-p "^[A-Za-z][A-Za-z0-9+.-]*://" trimmed))
        (let* ((escaped (regexp-quote ledger-filename))
               (stem (regexp-quote (file-name-sans-extension ledger-filename)))
               (re (concat "^\\(?:[^/]+/\\)*\\(?:" escaped "\\|" stem
                           "\\)#L\\([0-9]+\\)$")))
          (when (string-match re trimmed)
            (let ((num (string-to-number (match-string 1 trimmed))))
              (when (> num 0)
                (list :token (format "L%d" num) :explicit t :line num)))))))))

(defun gtd-md-nav--valid-bare-drive-id-p (token)
  "Return non-nil when TOKEN matches a Google Drive/Docs bare ID."
  (let ((case-fold-search nil))
    (and (stringp token)
         (<= 20 (length token))
         (<= (length token) 64)
         (string-match-p "^[A-Za-z0-9][A-Za-z0-9_-]*$" token)
         (not (string-match-p
               "^[0-9a-fA-F]\\{8\\}-[0-9a-fA-F]\\{4\\}-[0-9a-fA-F]\\{4\\}-[0-9a-fA-F]\\{4\\}-[0-9a-fA-F]\\{12\\}$"
               token))
         (string-match-p "[A-Z]" token)
         (string-match-p "[a-z]" token)
         (string-match-p "[0-9]" token))))

(defun gtd-md-nav--extract-doc-id-from-line (line)
  "Extract the first Docs/Drive document ID on LINE, or nil."
  (let ((doc-id nil)
        (pos 0)
        (url-re "https?://[^][:space:]<>\"')`]+"))
    (while (and (not doc-id) (string-match url-re line pos))
      (let* ((mend (match-end 0))
             (m (gtd-md-nav--parse-google-url (match-string 0 line)))
             (kind (plist-get m :ext-kind))
             (ref (plist-get m :ref))
             (pid (plist-get m :parent-id)))
        (cond
         ((and (equal kind "doc") ref (string-prefix-p "gdoc:" ref))
          (setq doc-id (substring ref 5)))
         ((and (equal kind "doco") pid)
          (setq doc-id pid)))
        (setq pos mend)))
    (unless doc-id
      (let* ((no-urls (replace-regexp-in-string url-re " " line))
             (stripped (let ((case-fold-search nil))
                         (replace-regexp-in-string
                          "doco\\.[A-Za-z0-9_-]\\{3,\\}" " " no-urls)))
             (bare-re "\\(?:^\\|[^A-Za-z0-9_./-]\\)\\([A-Za-z0-9][A-Za-z0-9_-]\\{19,63\\}\\)\\(?:$\\|[^A-Za-z0-9_/-]\\)"))
        (setq pos 0)
        (let ((case-fold-search nil))
          (while (and (not doc-id)
                      (string-match bare-re stripped pos))
            (let ((cand (match-string 1 stripped))
                  (next-pos (match-end 1)))
              (when (gtd-md-nav--valid-bare-drive-id-p cand)
                (setq doc-id cand))
              (setq pos next-pos))))))
    doc-id))

;; Governing: SPEC-0002, REQ-0003, REQ-0005
(defun gtd-md-nav--scan-org-block-doc-id ()
  "Find enclosing Org heading block's parent Docs/Drive ID.
Checks the current line first, then prefers non-LOGBOOK lines in the block."
  (save-excursion
    (let ((current-line (buffer-substring-no-properties
                         (line-beginning-position) (line-end-position))))
      (or (gtd-md-nav--extract-doc-id-from-line current-line)
          (let ((orig-end (save-excursion
                            (end-of-line)
                            (if (re-search-forward "^\\*+\\s-+" nil t)
                                (match-beginning 0)
                              (point-max))))
                (cur-head (save-excursion
                            (end-of-line)
                            (if (re-search-backward "^\\*+\\s-+" nil t)
                                (point)
                              (point-min))))
                (found nil)
                (logbook-found nil))
            (let ((scan-block
                   (lambda (beg end)
                     (let ((in-logbook nil)
                           (non-log nil)
                           (in-log nil))
                       (goto-char beg)
                       (while (and (< (point) end) (not non-log))
                         (let* ((l (buffer-substring-no-properties
                                    (line-beginning-position) (line-end-position)))
                                (u (upcase (string-trim l))))
                           (cond
                            ((string= u ":LOGBOOK:") (setq in-logbook t))
                            ((and in-logbook (string= u ":END:")) (setq in-logbook nil))
                            (t
                             (let ((did (gtd-md-nav--extract-doc-id-from-line l)))
                               (when did
                                 (if in-logbook
                                     (unless in-log (setq in-log did))
                                   (setq non-log did)))))))
                         (forward-line 1))
                       (cons non-log in-log)))))
              (let ((res (funcall scan-block cur-head orig-end)))
                (setq found (car res)
                      logbook-found (cdr res)))
              (when (and (not found) (> cur-head (point-min)))
                (goto-char cur-head)
                (let ((cur-level (if (looking-at "^\\(\\*+\\)\\s-+")
                                     (length (match-string 1))
                                   1)))
                  (while (and (not found) (> cur-level 1)
                              (re-search-backward "^\\(\\*+\\)\\s-+" nil t))
                    (let ((lvl (length (match-string 1))))
                      (when (< lvl cur-level)
                        (setq cur-level lvl)
                        (let* ((anc-beg (point))
                               (anc-end (save-excursion
                                          (end-of-line)
                                          (if (re-search-forward "^\\*+\\s-+" nil t)
                                              (match-beginning 0)
                                            (point-max))))
                               (res (funcall scan-block anc-beg anc-end)))
                          (when (car res) (setq found (car res)))
                          (when (and (not logbook-found) (cdr res))
                            (setq logbook-found (cdr res)))))))))
              (or found logbook-found)))))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(defun gtd-md-nav--enrich-ext-ref (ext-plist root index ledger-p)
  "Attach `:root' and resolve `:parent-id' for EXT-PLIST when `doco.*'."
  (when ext-plist
    (let* ((norm-root (file-name-as-directory (expand-file-name root)))
           (ref (plist-get ext-plist :ref))
           (kind (plist-get ext-plist :ext-kind))
           (parent-id (plist-get ext-plist :parent-id)))
      (when (and (equal kind "doco") (not parent-id))
        (let ((dp (and index (gethash "doco_parents" index))))
          (when (hash-table-p dp)
            (let ((cand (gethash ref dp)))
              (when (and (stringp cand)
                         (let ((case-fold-search nil))
                           (string-match-p "^[A-Za-z0-9][A-Za-z0-9_-]*$" cand)))
                (setq parent-id cand)))))
        (when (and (not parent-id) ledger-p)
          (setq parent-id (gtd-md-nav--scan-org-block-doc-id))))
      (list :kind 'ext
            :ext-kind kind
            :ref ref
            :parent-id parent-id
            :url (plist-get ext-plist :url)
            :root norm-root))))

(defun gtd-md-nav--resolve-md-task-ref (ref root index)
  "Resolve Markdown task REF plist against INDEX in ROOT, or return nil."
  (let ((tasks (and index (gethash "tasks" index)))
        (line-map (and index (gethash "line_map" index)))
        (all-doc-refs (and index (gethash "doc_refs" index))))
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
                              (gethash token line-map))))
             (task (and org-id (gethash org-id tasks))))
        (when task
          (list :kind 'task
                :ref (gethash "org_id" task)
                :task task
                :root (file-name-as-directory (expand-file-name root))))))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(defun gtd-md-nav--line-span-ext-or-task (line col root index ledger-name ledger-p ext-enabled)
  "Inspect LINE at COL for Org links, Markdown links, URLs, and external tokens.
Returns a cons `(HANDLED . RESULT)' where HANDLED is non-nil when point sits
inside a link or URL span whose precedence suppresses bare `L<N>' fallback."
  (let ((handled nil)
        (result nil))
    ;; 1. Org bracket links `[[url][label]]' or `[[url]]'.
    (let ((pos 0)
          (org-re "\\[\\[\\([^]\n]+\\)\\]\\(?:\\[\\([^]\n]*\\)\\]\\)?\\]"))
      (while (and (not handled) (string-match org-re line pos))
        (let ((mstart (match-beginning 0))
              (mend (match-end 0))
              (url (match-string 1 line)))
          (if (and (<= mstart col) (<= col mend))
              (let ((ledger-ref (gtd-md-nav--parse-ledger-link-target url ledger-name))
                    (ext-ref (gtd-md-nav--parse-link-target-ext url)))
                (setq handled t)
                (setq result
                      (cond
                       (ledger-ref
                        (gtd-md-nav--resolve-md-task-ref ledger-ref root index))
                       ((and ext-ref ext-enabled)
                        (gtd-md-nav--enrich-ext-ref ext-ref root index ledger-p))
                       (t nil))))
            (setq pos mend)))))
    ;; 2. Markdown `[label](url)' links (not starting inside `[[').
    (unless handled
      (let ((pos 0)
            (md-re "\\[\\(?:[^][\n]\\|\\[[^]\n]*\\]\\)*\\](\\([^()\n]+\\))"))
        (while (and (not handled) (string-match md-re line pos))
          (let ((mstart (match-beginning 0))
                (mend (match-end 0))
                (url (match-string 1 line)))
            (if (and (<= mstart col) (<= col mend)
                     (not (and (> mstart 0) (eq (aref line (1- mstart)) ?\[)))
                     (not (string-prefix-p "[[" (substring line mstart))))
                (let ((ledger-ref (gtd-md-nav--parse-ledger-link-target url ledger-name))
                      (ext-ref (gtd-md-nav--parse-link-target-ext url)))
                  (setq handled t)
                  (setq result
                        (cond
                         (ledger-ref
                          (gtd-md-nav--resolve-md-task-ref ledger-ref root index))
                         ((and ext-ref ext-enabled)
                          (gtd-md-nav--enrich-ext-ref ext-ref root index ledger-p))
                         (t nil))))
              (setq pos mend))))))
    ;; 3. Bare `https?://...' URL spans.
    (unless handled
      (let ((pos 0)
            (url-re "https?://[^][:space:]<>\"')`]+"))
        (while (and (not handled) (string-match url-re line pos))
          (let ((mstart (match-beginning 0))
                (mend (match-end 0))
                (raw-url (match-string 0 line)))
            (if (and (<= mstart col) (<= col mend))
                (let ((ext-ref (gtd-md-nav--parse-google-url raw-url)))
                  (setq handled t)
                  (when (and ext-ref ext-enabled)
                    (setq result
                          (gtd-md-nav--enrich-ext-ref ext-ref root index ledger-p))))
              (setq pos mend))))))
    ;; 4. Bare external tokens (`doco.<id>', `cl/<digits>', `b/<digits>').
    (unless handled
      (let ((doco-re "\\(?:^\\|[^A-Za-z0-9_./-]\\)\\(doco\\.[A-Za-z0-9_-]\\{3,\\}\\)\\(?:$\\|[^A-Za-z0-9_/-]\\)")
            (cl-re "\\(?:^\\|[^A-Za-z0-9_./-]\\)\\(cl/\\([0-9]+\\)\\)\\(?:$\\|[^A-Za-z0-9_/-]\\)")
            (bug-re "\\(?:^\\|[^A-Za-z0-9_./-]\\)\\(b/\\([0-9]+\\)\\)\\(?:$\\|[^A-Za-z0-9_/-]\\)"))
        (let ((pos 0))
          (while (and (not handled)
                      (let ((case-fold-search nil))
                        (string-match doco-re line pos)))
            (let ((tstart (match-beginning 1))
                  (tend (match-end 1))
                  (tok (match-string 1 line)))
              (if (and (<= tstart col) (<= col tend))
                  (progn
                    (setq handled t)
                    (when ext-enabled
                      (setq result
                            (gtd-md-nav--enrich-ext-ref
                             (list :kind 'ext :ext-kind "doco"
                                   :ref tok :parent-id nil :url nil)
                             root index ledger-p))))
                (setq pos tend)))))
        (let ((pos 0))
          (while (and (not handled)
                      (let ((case-fold-search t))
                        (string-match cl-re line pos)))
            (let ((tstart (match-beginning 1))
                  (tend (match-end 1))
                  (num (match-string 2 line)))
              (if (and (<= tstart col) (<= col tend))
                  (progn
                    (setq handled t)
                    (when ext-enabled
                      (setq result
                            (gtd-md-nav--enrich-ext-ref
                             (list :kind 'ext :ext-kind "cl"
                                   :ref (concat "cl/" num)
                                   :parent-id nil :url nil)
                             root index ledger-p))))
                (setq pos tend)))))
        (let ((pos 0))
          (while (and (not handled)
                      (let ((case-fold-search t))
                        (string-match bug-re line pos)))
            (let ((tstart (match-beginning 1))
                  (tend (match-end 1))
                  (num (match-string 2 line)))
              (if (and (<= tstart col) (<= col tend))
                  (progn
                    (setq handled t)
                    (when ext-enabled
                      (setq result
                            (gtd-md-nav--enrich-ext-ref
                             (list :kind 'ext :ext-kind "bug"
                                   :ref (concat "b/" num)
                                   :parent-id nil :url nil)
                             root index ledger-p))))
                (setq pos tend)))))))
    (cons handled result)))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(defun gtd-md-nav--thing-at-point ()
  "Resolve the GTD task or external reference at point, or return nil.
Enforces strict precedence so Markdown/Org link spans and external URLs or
tokens are never shadowed by bare `L<N>'."
  (let ((root (gtd-md-nav--find-root)))
    (when root
      (let* ((cfg (gtd-md-nav--resolve-config root))
             (ext-enabled (plist-get cfg :ext-enabled))
             (index (gtd-md-nav--load-index root))
             (ledger-name (or (and index (gethash "ledger_filename" index))
                              (plist-get cfg :ledger-filename)
                              gtd-md-nav-ledger-filename))
             (ledger-p (gtd-md-nav--ledger-buffer-p root))
             (bol (line-beginning-position))
             (eol (line-end-position))
             (col (- (point) bol))
             (line (buffer-substring-no-properties bol eol))
             (span (gtd-md-nav--line-span-ext-or-task
                    line col root index ledger-name ledger-p ext-enabled))
             (handled (car span))
             (res (cdr span)))
        (cond
         (res res)
         ((and handled (not ledger-p)) nil)
         (ledger-p
          (let ((task (gtd-md-nav--org-task-at-point index)))
            (when task
              (list :kind 'task
                    :ref (gethash "org_id" task)
                    :task task
                    :root (file-name-as-directory (expand-file-name root))))))
         (index
          (let ((ref (gtd-md-nav--ref-at-point ledger-name)))
            (gtd-md-nav--resolve-md-task-ref ref root index))))))))

;; Governing: SPEC-0002, REQ-0005
(defun gtd-md-nav--resolve-task-at-point ()
  "Resolve the task record at point using the sidecar index, or return nil."
  (let ((thing (gtd-md-nav--thing-at-point)))
    (when (eq (plist-get thing :kind) 'task)
      (plist-get thing :task))))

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

;;; External Reference Formatting, Async Refresh & Non-Blocking Details

(defun gtd-md-nav--ext-key (root canonical-ref)
  "Build canonical `(EXPANDED-ROOT . CANONICAL-REF)' key for global maps."
  (cons (file-name-as-directory (expand-file-name root)) canonical-ref))

(defun gtd-md-nav--ext-has-display-data-p (entry)
  "Return non-nil if cache ENTRY contains prior fetched display fields."
  (when (hash-table-p entry)
    (let ((title (gethash "title" entry))
          (turn-sum (gethash "turn_summary" entry))
          (sum-lines (gethash "summary_lines" entry))
          (det-lines (gethash "detail_lines" entry))
          (fetched (gethash "fetched_at_epoch" entry)))
      (or (and (stringp title) (not (string-empty-p title)))
          (and (stringp turn-sum) (not (string-empty-p turn-sum)))
          (and (listp sum-lines) sum-lines)
          (and (listp det-lines) det-lines)
          (numberp fetched)))))

(defun gtd-md-nav--ext-error-fields (err-obj)
  "Extract `(REASON . MESSAGE)' strings from error hash table ERR-OBJ."
  (let* ((reason (and (hash-table-p err-obj) (gethash "reason" err-obj)))
         (kind (and (hash-table-p err-obj) (gethash "kind" err-obj)))
         (msg (and (hash-table-p err-obj) (gethash "message" err-obj))))
    (cons (cond
           ((and (stringp reason) (not (string-empty-p reason))) reason)
           ((and (stringp kind) (not (string-empty-p kind))) (downcase kind))
           (t "error"))
          (if (and (stringp msg) (not (string-empty-p msg))) msg ""))))

(defun gtd-md-nav--ext-take-lines (lines max-lines)
  "Truncate LINES to at most MAX-LINES elements."
  (let ((out nil)
        (count 0))
    (while (and lines (< count max-lines))
      (push (car lines) out)
      (setq lines (cdr lines)
            count (1+ count)))
    (nreverse out)))

(defun gtd-md-nav--format-ext-summary-lines (entry canonical-ref ext-kind &optional stale-suffix)
  "Build concise summary lines for external cache ENTRY."
  (let* ((status (gethash "status" entry))
         (title (gethash "title" entry))
         (turn-state (gethash "turn_state" entry))
         (turn-sum (gethash "turn_summary" entry))
         (sum-lines (gethash "summary_lines" entry))
         (badge (cond
                 ((and (stringp status) (not (string-empty-p status))) status)
                 ((and (stringp ext-kind) (not (string-empty-p ext-kind)))
                  (upcase ext-kind))
                 (t "EXT")))
         (header (concat (format "[%s] %s" badge canonical-ref)
                         (if (and (stringp title) (not (string-empty-p title)))
                             (format ": %s" title)
                           "")
                         (or stale-suffix "")))
         (lines (list header)))
    (when (and (stringp turn-sum) (not (string-empty-p turn-sum)))
      (push (if (and (stringp turn-state)
                     (not (string-empty-p turn-state))
                     (not (string= turn-state "INFO")))
                (format "Turn (%s): %s" turn-state turn-sum)
              (format "Turn: %s" turn-sum))
            lines))
    (when (listp sum-lines)
      (dolist (sl sum-lines)
        (when (and (stringp sl) (not (string-empty-p sl)))
          (push sl lines))))
    (nreverse lines)))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(defun gtd-md-nav--format-ext-eldoc-card (root ref-plist cfg)
  "Format external ref eldoc hover card and trigger async refresh if needed."
  (let* ((canonical-ref (plist-get ref-plist :ref))
         (ext-kind (plist-get ref-plist :ext-kind))
         (cache-path (plist-get cfg :ext-cache-path))
         (cache (gtd-md-nav--load-external-cache root cache-path))
         (entries (and cache (gethash "entries" cache)))
         (entry (and (hash-table-p entries) (gethash canonical-ref entries)))
         (now (float-time))
         (expires (and entry (gethash "expires_at_epoch" entry)))
         (fresh-p (and entry (numberp expires) (< now expires)))
         (perm-err (and entry (gethash "permanent_error" entry)))
         (stale-err (and entry (gethash "stale_error" entry)))
         (has-data (gtd-md-nav--ext-has-display-data-p entry)))
    (cond
     ;; 1. Fresh hit: concise <= 5-line card, zero spawn.
     ((and fresh-p (not perm-err) (not stale-err))
      (string-join
       (gtd-md-nav--ext-take-lines
        (gtd-md-nav--format-ext-summary-lines entry canonical-ref ext-kind)
        gtd-md-nav-eldoc-max-lines)
       "\n"))
     ;; 2. Active permanent_error: error card, zero background refresh on hover.
     ((and fresh-p (hash-table-p perm-err))
      (let* ((ef (gtd-md-nav--ext-error-fields perm-err))
             (reason (car ef))
             (msg (cdr ef))
             (raw (if (string-empty-p msg)
                      (format "[ERR %s] %s" reason canonical-ref)
                    (format "[ERR %s] %s: %s" reason canonical-ref msg))))
        (string-join
         (gtd-md-nav--ext-take-lines
          (split-string raw "\n")
          gtd-md-nav-eldoc-max-lines)
         "\n")))
     ;; 3. Active backed-off stale_error: error banner + preserved stale data, zero spawn.
     ((and fresh-p (hash-table-p stale-err))
      (let* ((ef (gtd-md-nav--ext-error-fields stale-err))
             (reason (car ef))
             (msg (cdr ef))
             (err-line (format "[ERR %s] %s (C-c d to retry)" reason canonical-ref))
             (lines (list err-line)))
        (if has-data
            (setq lines (append lines
                                (gtd-md-nav--format-ext-summary-lines
                                 entry canonical-ref ext-kind)))
          (when (not (string-empty-p msg))
            (setq lines (append lines (list msg)))))
        (string-join
         (gtd-md-nav--ext-take-lines lines gtd-md-nav-eldoc-max-lines)
         "\n")))
     ;; 4. Stale cache with prior display data: show cached card + trigger refresh.
     (has-data
      (gtd-md-nav--maybe-trigger-ext-refresh root ref-plist nil)
      (string-join
       (gtd-md-nav--ext-take-lines
        (gtd-md-nav--format-ext-summary-lines
         entry canonical-ref ext-kind " [stale, refreshing...]")
        gtd-md-nav-eldoc-max-lines)
       "\n"))
     ;; 5. Cold miss or expired error without display data: Loading + trigger refresh.
     (t
      (gtd-md-nav--maybe-trigger-ext-refresh root ref-plist nil)
      (format "Loading %s..." canonical-ref)))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(defun gtd-md-nav--format-ext-details-card (root ref-plist cache-path &optional refresh-error)
  "Format full-detail text for external ref REF-PLIST in `*GTD Task Details*'."
  (let* ((canonical-ref (plist-get ref-plist :ref))
         (ext-kind (plist-get ref-plist :ext-kind))
         (url (plist-get ref-plist :url))
         (parent-id (plist-get ref-plist :parent-id))
         (cache (gtd-md-nav--load-external-cache root cache-path))
         (entries (and cache (gethash "entries" cache)))
         (entry (and (hash-table-p entries) (gethash canonical-ref entries)))
         (perm-err (and entry (gethash "permanent_error" entry)))
         (stale-err (and entry (gethash "stale_error" entry)))
         (has-data (gtd-md-nav--ext-has-display-data-p entry))
         (has-refresh-err (and (stringp refresh-error)
                               (not (string-empty-p refresh-error))))
         (parts nil))
    (cond
     ((and (not entry) (not perm-err) (not stale-err))
      (push (if has-refresh-err
                (format "[ERR refresh_failed] %s: %s" canonical-ref refresh-error)
              (format "Loading %s..." canonical-ref))
            parts)
      (when (and (stringp url) (not (string-empty-p url)))
        (push (format "URL: %s" url) parts))
      (when (and (stringp parent-id) (not (string-empty-p parent-id)))
        (push (format "Parent Doc: %s" parent-id) parts)))
     ((and (hash-table-p perm-err) (not has-data))
      (when has-refresh-err
        (push (format "[ERR refresh_failed] %s: %s" canonical-ref refresh-error) parts))
      (let* ((ef (gtd-md-nav--ext-error-fields perm-err))
             (reason (car ef))
             (msg (cdr ef)))
        (push (if (string-empty-p msg)
                  (format "[ERR %s] %s" reason canonical-ref)
                (format "[ERR %s] %s: %s" reason canonical-ref msg))
              parts)))
     (t
      (when has-refresh-err
        (push (format "[ERR refresh_failed] %s: %s" canonical-ref refresh-error) parts))
      (when (hash-table-p stale-err)
        (let ((ef (gtd-md-nav--ext-error-fields stale-err)))
          (push (if (string-empty-p (cdr ef))
                    (format "[ERR %s] %s" (car ef) canonical-ref)
                  (format "[ERR %s] %s: %s" (car ef) canonical-ref (cdr ef)))
                parts)))
      (when has-data
        (dolist (line (gtd-md-nav--format-ext-summary-lines
                       entry canonical-ref ext-kind))
          (push line parts)))
      (let* ((e-url (or (and (stringp (gethash "url" entry))
                             (not (string-empty-p (gethash "url" entry)))
                             (gethash "url" entry))
                        url))
             (e-pid (or (gethash "parent_id" entry) parent-id))
             (det-lines (gethash "detail_lines" entry))
             (fetched (gethash "fetched_at_epoch" entry))
             (rendered-url-line (and (stringp e-url)
                                     (not (string-empty-p e-url))
                                     (format "URL: %s" e-url))))
        (when rendered-url-line
          (push rendered-url-line parts))
        (when (and (stringp e-pid) (not (string-empty-p e-pid)))
          (push (format "Parent Doc: %s" e-pid) parts))
        (when (listp det-lines)
          (dolist (dl det-lines)
            (when (and (stringp dl)
                       (not (string-empty-p dl))
                       (not (and rendered-url-line (string= dl rendered-url-line))))
              (push dl parts))))
        (when (numberp fetched)
          (push (format "Fetched: %s"
                        (format-time-string "%Y-%m-%d %H:%M:%S"
                                            (seconds-to-time fetched)))
                parts)))))
    (string-join (nreverse parts) "\n")))

(defun gtd-md-nav--render-ext-details-in-buffer (root ctx cache-path &optional refresh-error)
  "Render external ref details for CTX into `*GTD Task Details*'."
  (let ((details (gtd-md-nav--format-ext-details-card root ctx cache-path refresh-error)))
    (unless (derived-mode-p 'special-mode)
      (special-mode))
    (setq-local gtd-md-nav--details-context ctx)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert details "\n")
      (goto-char (point-min)))))

(defun gtd-md-nav--extract-proc-error (proc proc-buf)
  "Extract a concise error diagnostic from failed process PROC and PROC-BUF."
  (let* ((status (process-status proc))
         (code (process-exit-status proc))
         (raw (if (buffer-live-p proc-buf)
                  (with-current-buffer proc-buf
                    (string-trim
                     (buffer-substring-no-properties (point-min) (point-max))))
                ""))
         (parsed (and (not (string-empty-p raw))
                      (ignore-errors
                        (json-parse-string raw :object-type 'hash-table))))
         (json-err (and (hash-table-p parsed)
                        (gethash "error" parsed))))
    (cond
     ((and (stringp json-err) (not (string-empty-p json-err)))
      json-err)
     ((eq status 'signal)
      (format "refresh-ext failed (signal %s)" code))
     ((not (string-empty-p raw))
      (format "refresh-ext failed (exit %s): %s"
              code
              (car (split-string raw "\n" t))))
     (t
      (format "refresh-ext failed (exit %s)" code)))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(defun gtd-md-nav--on-ext-refresh-done (proc proc-buf key norm-root cache-path origin-buf &optional pre-mtime pre-size)
  "Process sentinel handler for external ref refresh completion."
  (unwind-protect
      (let* ((proc-ok (and (eq (process-status proc) 'exit)
                           (zerop (process-exit-status proc))))
             (abs-cache (gtd-md-nav--ext-cache-abs-path norm-root cache-path))
             (post-attrs (and abs-cache (file-attributes abs-cache)))
             (cache-updated-p
              (and post-attrs
                   (not (and (equal pre-mtime
                                    (file-attribute-modification-time post-attrs))
                             (equal pre-size (file-attribute-size post-attrs))))))
             (refresh-error nil))
        ;; 1. Clear inflight and record completion epoch.
        (when (eq (gethash key gtd-md-nav--ext-inflight) proc)
          (remhash key gtd-md-nav--ext-inflight))
        (puthash key (float-time) gtd-md-nav--ext-last-completed)
        ;; 2. Read failure output before killing proc-buf when process failed.
        (unless proc-ok
          (let ((proc-error (gtd-md-nav--extract-proc-error proc proc-buf)))
            (unless cache-updated-p
              (setq refresh-error proc-error))
            (message "gtd-md-nav: %s" proc-error)))
        ;; 3. Invalidate in-memory mtime/size cache and reload external cache.
        (gtd-md-nav--invalidate-external-cache norm-root cache-path)
        (gtd-md-nav--load-external-cache norm-root cache-path)
        ;; 4. Refresh visible *GTD Task Details* if matching context.
        (let ((details-buf (get-buffer "*GTD Task Details*")))
          (when (buffer-live-p details-buf)
            (with-current-buffer details-buf
              (when (and gtd-md-nav--details-context
                         (equal (plist-get gtd-md-nav--details-context :key) key))
                (gtd-md-nav--render-ext-details-in-buffer
                 norm-root gtd-md-nav--details-context cache-path refresh-error)))))
        ;; 5. Refresh eldoc in origin-buf only on success/cache update, with spawn suppressed.
        (when (and (or proc-ok cache-updated-p) (buffer-live-p origin-buf))
          (with-current-buffer origin-buf
            (when (and (eq (window-buffer (selected-window)) origin-buf)
                       (not (minibufferp))
                       eldoc-mode)
              (let ((cur (gtd-md-nav--thing-at-point)))
                (when (and cur
                           (eq (plist-get cur :kind) 'ext)
                           (equal (gtd-md-nav--ext-key
                                   (plist-get cur :root)
                                   (plist-get cur :ref))
                                  key))
                  (setq eldoc--last-request-state nil)
                  (let ((gtd-md-nav--suppress-ext-spawn t)
                        (eldoc-display-functions
                         (remq 'eldoc-display-in-buffer
                               eldoc-display-functions)))
                    (eldoc-print-current-symbol-info nil))))))))
    (when (buffer-live-p proc-buf)
      (kill-buffer proc-buf))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(defun gtd-md-nav--maybe-trigger-ext-refresh (root ref-plist force)
  "Trigger an async external ref refresh for ROOT and REF-PLIST when allowed.
Gated globally by `(expand-file-name root) . ref' inflight lock and
post-completion debounce (`debounce_seconds'). Returns process or nil."
  (let* ((norm-root (file-name-as-directory (expand-file-name root)))
         (cfg (gtd-md-nav--resolve-config norm-root))
         (ext-enabled (plist-get cfg :ext-enabled))
         (canonical-ref (plist-get ref-plist :ref))
         (parent-id (plist-get ref-plist :parent-id))
         (cache-path (or (plist-get cfg :ext-cache-path)
                         gtd-md-nav-ext-cache-relpath))
         (debounce (or (plist-get cfg :ext-debounce-seconds) 10))
         (key (and canonical-ref (gtd-md-nav--ext-key norm-root canonical-ref)))
         (inflight-proc (and key (gethash key gtd-md-nav--ext-inflight)))
         (last-done (and key (gethash key gtd-md-nav--ext-last-completed))))
    (when (and ext-enabled key
               (not gtd-md-nav--suppress-ext-spawn)
               (not (and inflight-proc (process-live-p inflight-proc)))
               (not (and (numberp last-done)
                         (> debounce 0)
                         (< (- (float-time) last-done) debounce))))
      (let ((cmd (gtd-md-nav--find-task-index-command norm-root)))
        (when cmd
          (let* ((abs-cache (gtd-md-nav--ext-cache-abs-path norm-root cache-path))
                 (pre-attrs (and abs-cache (file-attributes abs-cache)))
                 (pre-mtime (and pre-attrs (file-attribute-modification-time pre-attrs)))
                 (pre-size (and pre-attrs (file-attribute-size pre-attrs)))
                 (full-cmd
                  (append cmd
                          (list "--gtd-home" (directory-file-name norm-root)
                                "refresh-ext"
                                "--ref" canonical-ref)
                          (when (and (stringp parent-id)
                                     (let ((case-fold-search nil))
                                       (string-match-p "^[A-Za-z0-9][A-Za-z0-9_-]*$" parent-id)))
                            (list "--parent-doc" parent-id))
                          (when force
                            (list "--force"))
                          (list "--json")))
                 (origin-buf (current-buffer))
                 (proc-buf (generate-new-buffer " *gtd-md-nav-ext*"))
                 (default-directory norm-root)
                 (proc
                  (condition-case err
                      (make-process
                       :name (format "gtd-ext-refresh-%s" canonical-ref)
                       :buffer proc-buf
                       :command full-cmd
                       :connection-type 'pipe
                       :noquery t
                       :coding 'utf-8
                       :sentinel
                       (lambda (p _event)
                         (when (memq (process-status p) '(exit signal))
                           (gtd-md-nav--on-ext-refresh-done
                            p proc-buf key norm-root cache-path origin-buf
                            pre-mtime pre-size))))
                    (error
                     (when (buffer-live-p proc-buf)
                       (kill-buffer proc-buf))
                     (message "gtd-md-nav: failed to start refresh for %s: %s"
                              canonical-ref (error-message-string err))
                     nil))))
            (when proc
              (puthash key proc gtd-md-nav--ext-inflight)
              proc)))))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(defun gtd-md-nav-eldoc-fn (callback &rest _ignored)
  "Eldoc documentation function displaying GTD task and external ref cards."
  (let* ((thing (gtd-md-nav--thing-at-point))
         (kind (plist-get thing :kind))
         (root (plist-get thing :root)))
    (cond
     ((and (eq kind 'task) root)
      (funcall callback
               (gtd-md-nav--format-eldoc-card (plist-get thing :task) root))
      t)
     ((and (eq kind 'ext) root)
      (let ((cfg (gtd-md-nav--resolve-config root)))
        (when (plist-get cfg :ext-enabled)
          (funcall callback (gtd-md-nav--format-ext-eldoc-card root thing cfg))
          t))))))

;; Governing: SPEC-0002, REQ-0005, REQ-0007
(defun gtd-md-nav-show-details ()
  "Display full task metadata or non-blocking external ref details at point."
  (interactive)
  (let* ((thing (gtd-md-nav--thing-at-point))
         (kind (plist-get thing :kind))
         (root (plist-get thing :root)))
    (cond
     ((not thing)
      (message "No GTD task or external reference at point."))
     ((eq kind 'task)
      (let ((details (gtd-md-nav--format-full-details
                      (plist-get thing :task) root)))
        (if (and (not noninteractive)
                 (or (fboundp 'popup-tip) (require 'popup nil t)))
            (popup-tip details)
          (with-current-buffer (get-buffer-create "*GTD Task Details*")
            (unless (derived-mode-p 'special-mode)
              (special-mode))
            (setq-local gtd-md-nav--details-context nil)
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert details "\n")
              (goto-char (point-min)))
            (display-buffer (current-buffer))))))
     ((eq kind 'ext)
      (let* ((norm-root (file-name-as-directory (expand-file-name root)))
             (cfg (gtd-md-nav--resolve-config norm-root)))
        (if (not (plist-get cfg :ext-enabled))
            (message "External references are disabled in configuration.")
          (let* ((cache-path (or (plist-get cfg :ext-cache-path)
                                 gtd-md-nav-ext-cache-relpath))
                 (canonical-ref (plist-get thing :ref))
                 (key (gtd-md-nav--ext-key norm-root canonical-ref))
                 (ctx (list :key key
                            :root norm-root
                            :ref canonical-ref
                            :ext-kind (plist-get thing :ext-kind)
                            :parent-id (plist-get thing :parent-id)
                            :url (plist-get thing :url))))
            (with-current-buffer (get-buffer-create "*GTD Task Details*")
              (gtd-md-nav--render-ext-details-in-buffer norm-root ctx cache-path)
              (display-buffer (current-buffer)))
            (gtd-md-nav--maybe-trigger-ext-refresh norm-root thing t))))))))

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
    (when (and root index (stringp url)
               (not (string-match-p "^[A-Za-z][A-Za-z0-9+.-]*://" url))
               (string-match url-re url))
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
