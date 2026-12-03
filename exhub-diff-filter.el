;;; exhub-diff-filter.el --- Smart purpose filter for unified diffs -*- lexical-binding: t; -*-

;; Copyright (C) 2025 EdmondFrank

;; Author: EdmondFrank
;; Keywords: tools, git, diff, magit

;;; Commentary:

;; A reusable "keep only the diff hunks relevant to my current review focus"
;; command for any unified diff, not just the Gitee dashboard.  The heavy
;; lifting (parsing the diff into file/hunk chunks, judging each hunk with
;; Smart Decide, rebuilding the diff) happens in the ExHub backend
;; `Exhub.DiffFilter'; this file posts the diff to `POST /diff/filter' and
;; renders the result with Magit's diff washers, so file and hunk sections
;; still fold and highlight.
;;
;; `exhub-diff-filter' works on the current buffer (the whole buffer in a Magit
;; diff buffer) or on the active region, and opens a separate, read-only
;; `*Smart Diff: ...*' buffer.  The source buffer is never modified: a Magit
;; diff buffer owns its sections, staging commands and refresh path, so editing
;; it in place would break them.
;;
;; The filtered buffer uses `exhub-diff-filter-mode':
;;   f  toggle filtering (prompt for the focus when enabling)
;;   F  edit the focus
;;   g  refresh with the current focus
;;   q  quit
;;
;; From a Magit diff buffer, `C-c C-f' starts the filter.  The Gitee
;; dashboard's pull-request diff reuses the same mode, renderer and statistics
;; through `exhub-gitee-dashboard-diff.el'.

;;; Code:

(require 'json)
(require 'magit-diff)
(require 'subr-x)
(require 'url-http)
(require 'url-util)

(defgroup exhub-diff-filter nil
  "Filter unified diffs by a review focus."
  :group 'exhub)

(defcustom exhub-diff-filter-backend-url nil
  "Base URL of the ExHub backend serving `POST /diff/filter'.
When nil it is derived from `exhub-endpoint' (\"ws://localhost:9069/exhub\"
becomes \"http://localhost:9069\"); the fallback is
\"http://127.0.0.1:9069\"."
  :type '(choice (const :tag "Derive from exhub-endpoint" nil) string))

(defcustom exhub-diff-filter-model nil
  "System One model id sent with the filter request.
nil uses the backend default (`d3-flash').  A longer model such as
`APUS-OpenJev-v1-9B' can be used for unusually large hunks."
  :type '(choice (const :tag "Backend default" nil) string))

(defcustom exhub-diff-filter-timeout 120
  "Seconds to wait for the backend in the synchronous fallback."
  :type 'integer)

(defcustom exhub-diff-filter-async t
  "Whether to filter asynchronously.
When non-nil the source buffer never blocks Emacs while the backend judges
the hunks; the filtered buffer shows a placeholder until the result arrives."
  :type 'boolean)

(defconst exhub-diff-filter-buffer-format "*Smart Diff: %s*"
  "Buffer name of a filtered diff, %s being the source buffer name.")

(defvar-local exhub-diff-filter--source-text nil
  "Original unified diff of the current filtered buffer.")

(defvar-local exhub-diff-filter--source-buffer nil
  "Name of the buffer the current diff was taken from.")

(defvar-local exhub-diff-filter--purpose nil
  "Review focus of the current filtered buffer.")

(defvar-local exhub-diff-filter--enabled nil
  "Non-nil when the buffer shows only the hunks relevant to the focus.")

(defvar-local exhub-diff-filter--info nil
  "Filter statistics returned by the backend.")

(defvar-local exhub-diff-filter--generation 0
  "Identifier of the newest in-flight filter request of the current buffer.")

(defvar exhub-diff-filter-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map magit-diff-mode-map)
    map)
  "Keymap for `exhub-diff-filter-mode'.
Section motion and expansion come from `magit-section-mode-map'; the
repository commands of `magit-diff-mode-map' are shadowed where they would
run git (this buffer was produced by the backend, not by a repository).")

(define-derived-mode exhub-diff-filter-mode magit-diff-mode "SmartDiff"
  "Major mode for a unified diff filtered by a review focus.
Magit supplies the file and hunk sections; the content is read-only and was
produced by `POST /diff/filter'."
  (setq-local buffer-read-only t)
  (setq-local truncate-lines nil)
  ;; Nothing here belongs to a repository, so reloading must refilter the
  ;; stored diff instead of letting Magit run `git diff' in `default-directory'.
  (setq-local revert-buffer-function #'exhub-diff-filter--revert)
  ;; Sections take their keymap from these variables, so emptying them keeps
  ;; Magit's stage/apply/discard/reverse/visit commands out of the buffer.
  (setq-local magit-file-section-map (make-sparse-keymap))
  (setq-local magit-hunk-section-map (make-sparse-keymap))
  (magit-set-header-line-format " Smart Diff | 加载中…"))

(define-key exhub-diff-filter-mode-map (kbd "TAB")
  #'exhub-diff-filter-toggle-section)
(define-key exhub-diff-filter-mode-map (kbd "RET")
  #'exhub-diff-filter-toggle-section)
(define-key exhub-diff-filter-mode-map (kbd "g") #'exhub-diff-filter-refresh)
(define-key exhub-diff-filter-mode-map (kbd "f") #'exhub-diff-filter-toggle)
(define-key exhub-diff-filter-mode-map (kbd "F") #'exhub-diff-filter-set-focus)
(define-key exhub-diff-filter-mode-map (kbd "q") #'quit-window)

;;; ── Backend request ─────────────────────────────────────────────────────────

(defun exhub-diff-filter--backend-url ()
  "Return the HTTP base URL of the ExHub backend."
  (or exhub-diff-filter-backend-url
      (let ((endpoint (and (boundp 'exhub-endpoint) (symbol-value 'exhub-endpoint))))
        (if (and (stringp endpoint)
                 (string-match "\\`\\(wss?\\)://\\([^/]+\\)" endpoint))
            (concat (if (equal (match-string 1 endpoint) "wss") "https" "http")
                    "://"
                    (match-string 2 endpoint))
          "http://127.0.0.1:9069"))))

(defun exhub-diff-filter--post-data (diff purpose)
  "Return the JSON request body for DIFF and PURPOSE."
  (let ((payload (list (cons "diff" diff)
                       (cons "purpose" purpose))))
    (when (and exhub-diff-filter-model
               (not (string-empty-p exhub-diff-filter-model)))
      (setq payload (append payload (list (cons "model" exhub-diff-filter-model)))))
    (encode-coding-string (json-encode payload) 'utf-8)))

(defun exhub-diff-filter--json-get (text key)
  "Return KEY from the JSON object TEXT, or nil."
  (condition-case nil
      (let ((data (json-parse-string text
                                     :object-type 'alist
                                     :array-type 'list
                                     :null-object nil
                                     :false-object nil)))
        (when (listp data)
          (cdr (or (assq (intern-soft key) data) (assoc key data)))))
    (error nil)))

(defun exhub-diff-filter--error-text (status body)
  "Return a readable message for HTTP STATUS and BODY from the backend."
  (format "ExHub backend error (HTTP %s)%s"
          (or status "?")
          (let ((message (and (stringp body)
                              (exhub-diff-filter--json-get body "error"))))
            (if (and (stringp message) (not (string-empty-p message)))
                (concat ": " message)
              (let ((text (string-trim (or body ""))))
                (if (string-empty-p text)
                    ""
                  (concat ": " (truncate-string-to-width text 200))))))))

(defun exhub-diff-filter--response-body ()
  "Return the body of the current `url-http' response buffer."
  (save-restriction
    (widen)
    (let ((start (if (and (boundp 'url-http-end-of-headers)
                          url-http-end-of-headers)
                     (min url-http-end-of-headers (point-max))
                   (point-min))))
      (buffer-substring-no-properties start (point-max)))))

(defun exhub-diff-filter--parse (body)
  "Parse BODY (the JSON payload) into alists."
  (condition-case nil
      (let ((data (json-parse-string
                   body
                   :object-type 'alist
                   :array-type 'list
                   :null-object nil
                   :false-object nil)))
        (if (listp data)
            data
          (user-error "Unexpected smart-diff response: %s" body)))
    (error
     (user-error "Unexpected smart-diff response: %s"
                 (if (> (length body) 200) (concat (substring body 0 200) "…") body)))))

(defun exhub-diff-filter--notify (callback data error)
  "Call CALLBACK with (DATA ERROR), never letting it signal.
A rendering error inside CALLBACK would otherwise escape into the
`url-retrieve' process filter, where it only reaches the echo area as a
cryptic backtrace."
  (condition-case err
      (funcall callback data error)
    (error (message "Smart diff: %s" (error-message-string err)))))

(defun exhub-diff-filter--deliver (callback status body)
  "Hand the parsed BODY of HTTP STATUS to CALLBACK as (DATA ERROR)."
  (if (and (integerp status) (<= 200 status 299))
      (condition-case err
          (exhub-diff-filter--notify callback
                                     (exhub-diff-filter--parse body) nil)
        (error (exhub-diff-filter--notify callback nil (error-message-string err))))
    (exhub-diff-filter--notify callback nil (exhub-diff-filter--error-text status body))))

(defun exhub-diff-filter--request (diff purpose)
  "Synchronously filter DIFF by PURPOSE and return the parsed payload."
  (let ((url-request-method "POST")
        (url-request-extra-headers '(("Content-Type" . "application/json; charset=utf-8")
                                     ("Accept" . "application/json")))
        (url-request-data (exhub-diff-filter--post-data diff purpose))
        (url-proxy-services nil)
        (buffer nil))
    (setq buffer (url-retrieve-synchronously
                  (concat (exhub-diff-filter--backend-url) "/diff/filter")
                  t t exhub-diff-filter-timeout))
    (unless (buffer-live-p buffer)
      (user-error "ExHub backend unreachable at %s"
                  (exhub-diff-filter--backend-url)))
    (unwind-protect
        (with-current-buffer buffer
          (let ((status (if (bound-and-true-p url-http-response-status)
                            url-http-response-status
                          0))
                (body (exhub-diff-filter--response-body)))
            (if (and (integerp status) (<= 200 status 299))
                (exhub-diff-filter--parse body)
              (user-error "%s" (exhub-diff-filter--error-text status body)))))
      (kill-buffer buffer))))

(defun exhub-diff-filter--request-async (diff purpose callback)
  "Filter DIFF by PURPOSE in the background and call CALLBACK with (DATA ERROR).
CALLBACK runs in whatever buffer `url-retrieve' completes in; the temporary
response buffer is killed before it is called."
  (let ((url-request-method "POST")
        (url-request-extra-headers '(("Content-Type" . "application/json; charset=utf-8")
                                     ("Accept" . "application/json")))
        (url-request-data (exhub-diff-filter--post-data diff purpose))
        (url-proxy-services nil))
    (condition-case err
        (url-retrieve
         (concat (exhub-diff-filter--backend-url) "/diff/filter")
         (lambda (status-plist)
           (let ((failure (plist-get status-plist :error))
                 (status (if (bound-and-true-p url-http-response-status)
                             url-http-response-status
                           0))
                 (body (condition-case nil
                           (exhub-diff-filter--response-body)
                         (error ""))))
             (when (buffer-live-p (current-buffer))
               (let ((kill-buffer-query-functions nil))
                 (kill-buffer (current-buffer))))
             ;; `url-http' also reports a 4xx/5xx as a `:error' entry; the
             ;; status and body are still there, so let `--deliver' turn the
             ;; backend's JSON error message into the user-visible one.
             (if (and failure (not (and (integerp status) (> status 0))))
                 (exhub-diff-filter--notify callback nil (error-message-string failure))
               (exhub-diff-filter--deliver callback status body))))
         nil t)
      (error (exhub-diff-filter--notify callback nil (error-message-string err))))))

;;; ── Rendering helpers ───────────────────────────────────────────────────────

(defun exhub-diff-filter--strip-prefixes ()
  "Drop the a/ and b/ prefixes Gitee and git put on the file headers of a diff.
Magit's washer expects the `--no-prefix' form of the headers, which
`git diff --no-prefix' produces; left as they are, every file would be shown
as `a/x -> b/x', i.e. as if it had been renamed."
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (cond
       ((looking-at "^diff --git a/\\(.+\\) b/\\(.+\\)$")
        (let ((old (match-string 1))
              (new (match-string 2)))
          (when (equal old new)
            (replace-match (concat "diff --git " old " " old) t t))))
       ((looking-at "^--- a/\\(.+\\)$")
        (replace-match (concat "--- " (match-string 1)) t t))
       ((looking-at "^\\+\\+\\+ b/\\(.+\\)$")
        (replace-match (concat "+++ " (match-string 1)) t t)))
      (forward-line 1))))

(defun exhub-diff-filter--wash (diff)
  "Replace the buffer content with DIFF, washed into Magit sections.
Return non-nil when Magit parsed DIFF, in which case the buffer shows file and
hunk sections.  Otherwise it keeps the plain text, which is still readable but
has no sections and no hunk faces."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert diff)
    (unless (string-suffix-p "\n" diff) (insert "\n"))
    (goto-char (point-min))
    (exhub-diff-filter--strip-prefixes)
    (let ((washed
           (condition-case err
               (progn
                 ;; Reusing the previous tree lets a collapsed file stay
                 ;; collapsed across a refresh, exactly as in a Magit buffer.
                 (magit-insert-section (diffbuf)
                   (magit-diff-wash-diffs '("--no-prefix")))
                 ;; Magit paints the hunk bodies right after a refresh.
                 (magit-section-show magit-root-section)
                 ;; A diff Magit recognizes always yields at least one file.
                 (> (length (oref magit-root-section children)) 0))
             (error
              (message "Smart diff: Magit could not parse the diff: %s"
                       (error-message-string err))
              nil))))
      (goto-char (point-min))
      (unless washed
        ;; Keep the text, which is still better than an empty buffer.
        (setq magit-root-section nil)
        (erase-buffer)
        (insert diff)
        (unless (string-suffix-p "\n" diff) (insert "\n"))
        (goto-char (point-min)))
      washed)))

(defun exhub-diff-filter--lines (diff)
  "Return the unified DIFF as a list of lines, without a trailing empty line."
  (let ((lines (split-string (or diff "") "\n")))
    (if (and lines (not (string-empty-p (car (last lines)))))
        lines
      (butlast lines))))

(defun exhub-diff-filter--stats (lines)
  "Return (FILES ADDED DELETED) counted from the unified diff LINES.
The `+++' / `---' file headers are not changes, so they are skipped before
the one-character added / deleted prefixes are counted."
  (let ((files 0) (added 0) (deleted 0))
    (dolist (line lines)
      (cond
       ((string-prefix-p "diff --git " line) (setq files (1+ files)))
       ((string-prefix-p "+++ " line))
       ((string-prefix-p "--- " line))
       ((string-prefix-p "+" line) (setq added (1+ added)))
       ((string-prefix-p "-" line) (setq deleted (1+ deleted)))))
    (list files added deleted)))

(defun exhub-diff-filter--section-counts ()
  "Return (FILES HUNKS) covered by the sections of the current buffer.
Return nil when the buffer holds no Magit section, i.e. when the diff is being
shown as plain text."
  (when magit-root-section
    (let ((files (oref magit-root-section children)))
      (list (length files)
            (apply #'+ 0 (mapcar (lambda (file) (length (oref file children)))
                                 files))))))

(defun exhub-diff-filter--filter-summary (filter)
  "Return a header fragment describing FILTER, or nil when it did not run."
  (when (and filter (exhub-diff-filter--get filter "applied"))
    (let ((kept (exhub-diff-filter--get filter "hunks_kept"))
          (total (exhub-diff-filter--get filter "hunks_total"))
          (dropped (exhub-diff-filter--get filter "hunks_dropped"))
          (failed (exhub-diff-filter--get filter "hunks_failed"))
          (purpose (exhub-diff-filter--get filter "purpose"))
          (fallback (exhub-diff-filter--get filter "fallback")))
      (concat
       (format " · 聚焦 %s: 保留 %s/%s hunk" (or purpose "?") kept total)
       (if (and (numberp dropped) (> dropped 0))
           (format "（滤除 %s）" dropped)
         "")
       (if (and (numberp failed) (> failed 0))
           (format "（%s 个判断失败保留）" failed)
         "")
       (if fallback "（无相关 hunk，回退全文）" "")))))

(defun exhub-diff-filter--header-line (source lines stats hunks generated
                                               fallback filter)
  "Return the header line of a filtered buffer.
SOURCE is the source buffer name, LINES the number of diff lines, STATS the
\(FILES ADDED DELETED) triple, HUNKS the number of hunks Magit parsed,
GENERATED the render timestamp, FALLBACK non-nil when Magit could not parse
the diff, and FILTER the purpose-filter statistics."
  (pcase-let ((`(,files ,added ,deleted) stats))
    (format (concat " Smart Diff | %s · %d 个文件 · +%d / -%d · %d 行%s%s%s"
                    " | 更新 %s | TAB 折叠  S-TAB 全部  %s  F 关注点  g 刷新  q 退出")
            (or source "-")
            files added deleted lines
            (if hunks (format " · %d hunk" hunks) "")
            (if fallback "（纯文本回退）" "")
            (or (exhub-diff-filter--filter-summary filter) "")
            (or generated "-")
            (if (and filter (exhub-diff-filter--get filter "applied"))
                "f 显示全部"
              "f 过滤"))))

(defun exhub-diff-filter--get (data key)
  "Return KEY from the JSON alist DATA, or nil."
  (when (listp data)
    (cdr (or (assq (intern-soft key) data) (assoc key data)))))

(defun exhub-diff-filter--render (data)
  "Render the filtered payload DATA into the current buffer."
  (let* ((diff (or (exhub-diff-filter--get data "diff") ""))
         (empty (string-empty-p (string-trim diff)))
         (filter (exhub-diff-filter--get data "filter"))
         washed)
    (setq-local exhub-diff-filter--info filter)
    (when filter
      (if (exhub-diff-filter--get filter "applied")
          (setq-local exhub-diff-filter--purpose
                      (exhub-diff-filter--get filter "purpose"))
        (when exhub-diff-filter--enabled
          (setq-local exhub-diff-filter--enabled nil)
          (message "Smart diff: filter not applied (%s)"
                   (or (exhub-diff-filter--get filter "error")
                       (exhub-diff-filter--get filter "reason")
                       "unknown")))))
    (if empty
        (let ((inhibit-read-only t))
          (setq magit-root-section nil)
          (erase-buffer)
          (insert "（无变更）\n")
          (goto-char (point-min)))
      (setq washed (exhub-diff-filter--wash diff)))
    (let* ((lines (exhub-diff-filter--lines diff))
           (stats (if lines (exhub-diff-filter--stats lines) '(0 0 0)))
           (counts (and washed (exhub-diff-filter--section-counts))))
      (magit-set-header-line-format
       (exhub-diff-filter--header-line
        exhub-diff-filter--source-buffer
        (length lines)
        stats
        (nth 1 counts)
        (format-time-string "%Y-%m-%d %H:%M:%S")
        (and (not empty) (not washed))
        filter)))
    (set-buffer-modified-p nil)))

(defun exhub-diff-filter--render-original ()
  "Render the stored source diff without filtering."
  (let* ((diff (or exhub-diff-filter--source-text ""))
         (empty (string-empty-p (string-trim diff)))
         washed)
    (setq-local exhub-diff-filter--enabled nil)
    (setq-local exhub-diff-filter--info nil)
    (if empty
        (let ((inhibit-read-only t))
          (setq magit-root-section nil)
          (erase-buffer)
          (insert "（无变更）\n")
          (goto-char (point-min)))
      (setq washed (exhub-diff-filter--wash diff)))
    (let* ((lines (exhub-diff-filter--lines diff))
           (stats (if lines (exhub-diff-filter--stats lines) '(0 0 0)))
           (counts (and washed (exhub-diff-filter--section-counts))))
      (magit-set-header-line-format
       (exhub-diff-filter--header-line
        exhub-diff-filter--source-buffer
        (length lines)
        stats
        (nth 1 counts)
        (format-time-string "%Y-%m-%d %H:%M:%S")
        (and (not empty) (not washed))
        nil)))
    (set-buffer-modified-p nil)))

(defun exhub-diff-filter--loading ()
  "Show a placeholder while the filtered diff loads."
  (let ((inhibit-read-only t))
    (setq magit-root-section nil)
    (erase-buffer)
    (insert (format "加载 diff 中…  %s\n"
                    (or exhub-diff-filter--source-buffer "-")))
    (goto-char (point-min)))
  (magit-set-header-line-format " Smart Diff | 加载中…")
  (set-buffer-modified-p nil))

(defun exhub-diff-filter--error (message)
  "Replace the buffer with a readable error page for MESSAGE."
  (let ((inhibit-read-only t))
    (setq magit-root-section nil)
    (erase-buffer)
    (insert (format "无法过滤 diff: %s\n\n" (or exhub-diff-filter--source-buffer "-")))
    (insert (format "错误: %s\n\n" message))
    (insert (format "- 确认 ExHub 后端在运行: =curl %s/diff/filter=\n"
                    (exhub-diff-filter--backend-url)))
    (insert "- 按 =g= 重试\n"))
  (magit-set-header-line-format " Smart Diff | 加载失败 | g 重试  q 退出")
  (set-buffer-modified-p nil))

(defun exhub-diff-filter--generation-bump ()
  "Bump and return the current buffer's request generation."
  (setq exhub-diff-filter--generation
        (1+ (or exhub-diff-filter--generation 0))))

(defun exhub-diff-filter--refresh-buffer (buffer)
  "Filter the stored diff of BUFFER according to its current state."
  (with-current-buffer buffer
    (if (not exhub-diff-filter--enabled)
        (exhub-diff-filter--render-original)
      (let ((generation (exhub-diff-filter--generation-bump))
            (purpose exhub-diff-filter--purpose)
            (diff exhub-diff-filter--source-text))
        (if exhub-diff-filter-async
            (progn
              (exhub-diff-filter--loading)
              (exhub-diff-filter--request-async
               diff purpose
               (lambda (data error)
                 (when (and (buffer-live-p buffer)
                            (with-current-buffer buffer
                              (eql generation exhub-diff-filter--generation)))
                   (with-current-buffer buffer
                     (if error
                         (exhub-diff-filter--error error)
                       (exhub-diff-filter--render data)))))))
          (condition-case err
              (exhub-diff-filter--render (exhub-diff-filter--request diff purpose))
            (error (exhub-diff-filter--error (error-message-string err)))))))))

;;; ── Commands ────────────────────────────────────────────────────────────────

(defun exhub-diff-filter--read-purpose (&optional default)
  "Read a review focus, defaulting to DEFAULT or the current focus."
  (let* ((default (or default exhub-diff-filter--purpose))
         (prompt (if (and default (not (string-empty-p default)))
                     (format "Review focus (default %s): " default)
                   "Review focus: ")))
    (string-trim (or (read-string prompt nil nil default) ""))))

(defun exhub-diff-filter--show (source source-buffer purpose)
  "Display a filtered view of SOURCE from SOURCE-BUFFER using PURPOSE."
  (let ((buffer (get-buffer-create
                 (format exhub-diff-filter-buffer-format source-buffer))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'exhub-diff-filter-mode)
        (exhub-diff-filter-mode))
      (setq-local exhub-diff-filter--source-text source)
      (setq-local exhub-diff-filter--source-buffer source-buffer)
      (setq-local exhub-diff-filter--purpose purpose)
      (setq-local exhub-diff-filter--enabled t))
    (pop-to-buffer buffer)
    (exhub-diff-filter--refresh-buffer buffer)
    buffer))

;;;###autoload
(defun exhub-diff-filter ()
  "Filter the current diff to the hunks relevant to a review focus.
Uses the active region when there is one, otherwise the whole buffer.  The
result opens in a separate, read-only `*Smart Diff: ...*' buffer, leaving the
source buffer (and Magit's sections and refresh path) untouched."
  (interactive)
  (let* ((region (and (region-active-p)
                      (buffer-substring-no-properties
                       (region-beginning) (region-end))))
         (source (or region
                     (buffer-substring-no-properties (point-min) (point-max))))
         (source-buffer (buffer-name))
         (purpose (exhub-diff-filter--read-purpose)))
    (unless (string-match-p "\\(?:^\\|\n\\)\\(?:diff --git \\|--- \\)" source)
      (user-error "The current buffer does not contain a unified diff"))
    (when (string-empty-p purpose)
      (user-error "No review focus supplied"))
    (exhub-diff-filter--show source source-buffer purpose)))

;;;###autoload
(defun exhub-diff-filter-toggle-section ()
  "Collapse or expand the file or hunk section at point."
  (interactive)
  (let ((section (magit-current-section)))
    (cond ((or (null section) (eq section magit-root-section))
           (user-error "Point is not on a file or hunk heading"))
          ((magit-section-toggle section)))))

;;;###autoload
(defun exhub-diff-filter-toggle ()
  "Toggle filtering the current smart-diff buffer.
Enabling asks for the review focus; disabling shows the original diff."
  (interactive)
  (unless (derived-mode-p 'exhub-diff-filter-mode)
    (user-error "Not in a smart-diff buffer"))
  (if exhub-diff-filter--enabled
      (progn
        (setq-local exhub-diff-filter--enabled nil)
        (exhub-diff-filter--render-original)
        (message "Smart diff: showing the full diff"))
    (let ((purpose (exhub-diff-filter--read-purpose)))
      (if (string-empty-p purpose)
          (user-error "No review focus supplied")
        (setq-local exhub-diff-filter--purpose purpose)
        (setq-local exhub-diff-filter--enabled t)
        (exhub-diff-filter--refresh-buffer (current-buffer))
        (message "Smart diff: filtering by %s" purpose)))))

;;;###autoload
(defun exhub-diff-filter-set-focus ()
  "Set the review focus and show only the hunks relevant to it.
An empty focus disables filtering and shows the original diff."
  (interactive)
  (unless (derived-mode-p 'exhub-diff-filter-mode)
    (user-error "Not in a smart-diff buffer"))
  (let ((purpose (exhub-diff-filter--read-purpose)))
    (if (string-empty-p purpose)
        (progn
          (setq-local exhub-diff-filter--enabled nil)
          (exhub-diff-filter--render-original)
          (message "Smart diff: showing the full diff"))
      (setq-local exhub-diff-filter--purpose purpose)
      (setq-local exhub-diff-filter--enabled t)
      (exhub-diff-filter--refresh-buffer (current-buffer))
      (message "Smart diff: filtering by %s" purpose))))

;;;###autoload
(defun exhub-diff-filter-refresh ()
  "Refilter the current smart-diff buffer with its current focus."
  (interactive)
  (unless (derived-mode-p 'exhub-diff-filter-mode)
    (user-error "Not in a smart-diff buffer"))
  (exhub-diff-filter--refresh-buffer (current-buffer))
  (message "Smart diff refreshed"))

(defun exhub-diff-filter--revert (&rest _)
  "Reload the current smart-diff buffer from its stored diff.
This is the `revert-buffer-function' of `exhub-diff-filter-mode': it must not
fall through to Magit, which would ask git for a diff of `default-directory'."
  (when (derived-mode-p 'exhub-diff-filter-mode)
    (exhub-diff-filter--refresh-buffer (current-buffer))))

(with-eval-after-load 'magit-diff
  (define-key magit-diff-mode-map (kbd "C-c C-f") #'exhub-diff-filter))

(provide 'exhub-diff-filter)

;;; exhub-diff-filter.el ends here