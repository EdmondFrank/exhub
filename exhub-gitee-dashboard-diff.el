;;; exhub-gitee-dashboard-diff.el --- Gitee Enterprise dashboard: pull request diff -*- lexical-binding: t; -*-

;; Copyright (C) 2025 EdmondFrank

;; Author: EdmondFrank
;; Keywords: tools, gitee, dashboard

;;; Commentary:

;; The diff of a pull request lives in its own buffer rather than below the
;; detail: a large diff would bury the discussion.  It is rendered the way Magit
;; renders a diff: Magit's washer turns the raw unified diff into `file' and
;; `hunk' sections, which `TAB' collapses and expands, and the hunk bodies are
;; painted with `magit-diff-added' / `magit-diff-removed'.  `d' in a pull
;; request detail buffer opens it.
;;
;; The buffer is not tied to a repository: it only reuses Magit's diff parser
;; and section machinery on the text returned by `GET /gitee/diff'.  The section
;; commands that would run git (stage, apply, discard, reverse, visit-file) are
;; therefore stripped from the section keymaps, and `revert-buffer' reloads the
;; diff from the backend instead of asking git for one.
;;
;; The buffer fetches only `GET /gitee/diff' (the detail payload does not carry
;; the diff), asynchronously when `exhub-gitee-dashboard-async' is non-nil, and
;; discards a response that a newer refresh has superseded.
;;
;; Filtering is opt-in.  `f' keeps only the hunks the backend (Smart Decide)
;; judges relevant to a review focus, and `F' edits that focus.  The focus is
;; user-supplied -- it is not derived from the pull request -- so a reviewer can
;; narrow a large diff to what they are currently looking at.  Filtering drops
;; the other hunks; `f' again shows the full diff.
;;
;; The diff washing, section rendering, filter statistics and the `f'/`F' mode
;; are shared with `exhub-diff-filter.el' (which also serves a normal Magit
;; diff buffer); this file adds only the Gitee fetch, header and browse command.

;;; Code:

(require 'magit-diff)
(require 'subr-x)

(require 'exhub-gitee-dashboard-vars)
(require 'exhub-gitee-dashboard-fetch)
(require 'exhub-gitee-dashboard-format)
(require 'exhub-diff-filter)

(defvar exhub-gitee-dashboard-diff-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map exhub-diff-filter-mode-map)
    map)
  "Keymap for `exhub-gitee-dashboard-diff-mode'.
Section motion and expansion -- `TAB', `S-TAB', `n', `p', `^' and the level
keys -- come from `magit-section-mode-map'.")

(defvar-local exhub-gitee-dashboard--diff-request nil
  "Request plist of the current diff buffer.
Holds :kind, :ref, :subject, :repo, :title and :url.")

(define-derived-mode exhub-gitee-dashboard-diff-mode exhub-diff-filter-mode "GiteeDiff"
  "Major mode for the diff of a Gitee pull request.
Magit supplies the sections (`TAB' collapses and expands a file or a hunk),
the hunk faces and the section motion; the content is written by the
dashboard, so the buffer is read-only."
  ;; The Gitee buffer refetches from the backend instead of refiltering a
  ;; stored local diff, so override the general mode's revert function.
  (setq-local revert-buffer-function #'exhub-gitee-dashboard--diff-revert)
  (magit-set-header-line-format " Gitee Diff | 加载中…"))

(define-key exhub-gitee-dashboard-diff-mode-map (kbd "TAB")
  #'exhub-gitee-dashboard-diff-toggle-section)
(define-key exhub-gitee-dashboard-diff-mode-map (kbd "RET")
  #'exhub-gitee-dashboard-diff-toggle-section)
(define-key exhub-gitee-dashboard-diff-mode-map (kbd "g")
  #'exhub-gitee-dashboard-diff-refresh)
(define-key exhub-gitee-dashboard-diff-mode-map (kbd "f")
  #'exhub-gitee-dashboard-diff-toggle-filter)
(define-key exhub-gitee-dashboard-diff-mode-map (kbd "F")
  #'exhub-gitee-dashboard-diff-set-focus)
(define-key exhub-gitee-dashboard-diff-mode-map (kbd "o")
  #'exhub-gitee-dashboard-diff-browse)
(define-key exhub-gitee-dashboard-diff-mode-map (kbd "q") #'quit-window)

(defun exhub-gitee-dashboard--diff-buffer-name (request)
  "Return the diff buffer name of REQUEST."
  (format exhub-gitee-dashboard-diff-buffer-format
          (or (plist-get request :repo) "-")
          (or (plist-get request :ref) "-")))

(defun exhub-gitee-dashboard--diff-active-purpose ()
  "Return the review focus to send to the backend, or nil when unfiltered."
  (and exhub-diff-filter--enabled
       (not (string-empty-p (or exhub-diff-filter--purpose "")))
       exhub-diff-filter--purpose))

(defun exhub-gitee-dashboard--diff-header-line (request lines stats hunks
                                                       generated fallback filter)
  "Return the header line of a diff buffer for REQUEST.
LINES is the number of diff lines, STATS the (FILES ADDED DELETED) triple,
HUNKS the number of hunks Magit parsed (nil when the diff is plain text),
GENERATED the backend timestamp, FALLBACK non-nil when Magit could not parse
the diff, and FILTER the purpose-filter statistics (nil when it did not run)."
  (pcase-let ((`(,files ,added ,deleted) stats))
    (format (concat " %s!%s · Diff | %d 个文件 · +%d / -%d · %d 行%s%s%s"
                    " | 更新 %s | TAB 折叠  S-TAB 全部  %s  F 关注点  g 刷新  o 浏览器  q 退出")
            (or (plist-get request :repo) "-")
            (or (plist-get request :ref) "-")
            files added deleted lines
            (if hunks (format " · %d hunk" hunks) "")
            (if fallback "（纯文本回退）" "")
            (or (exhub-diff-filter--filter-summary filter) "")
            (or generated "-")
            (if (and filter (exhub-gitee-dashboard--get filter "applied"))
                "f 显示全部"
              "f 过滤"))))

(defun exhub-gitee-dashboard--render-diff (request data)
  "Render the diff payload DATA described by REQUEST into the current buffer."
  (let* ((diff (or (exhub-gitee-dashboard--get data "diff") ""))
         (empty (string-empty-p (string-trim diff)))
         (filter (exhub-gitee-dashboard--get data "filter"))
         washed)
    (setq-local exhub-diff-filter--info filter)
    (when filter
      (if (exhub-gitee-dashboard--get filter "applied")
          (setq-local exhub-diff-filter--purpose
                      (exhub-gitee-dashboard--get filter "purpose"))
        (when exhub-diff-filter--enabled
          (setq-local exhub-diff-filter--enabled nil)
          (message "Gitee diff: filter not applied (%s)"
                   (or (exhub-gitee-dashboard--get filter "error")
                       (exhub-gitee-dashboard--get filter "reason")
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
       (exhub-gitee-dashboard--diff-header-line
        request
        (length lines)
        stats
        (nth 1 counts)
        (exhub-gitee-dashboard--get data "generated_at")
        (and (not empty) (not washed))
        filter)))
    (set-buffer-modified-p nil)))

(defun exhub-gitee-dashboard--diff-error (request message)
  "Replace the diff buffer of REQUEST with an error page for MESSAGE."
  (let ((inhibit-read-only t))
    (setq magit-root-section nil)
    (erase-buffer)
    (insert (format "无法加载 diff: %s!%s\n\n"
                    (or (plist-get request :repo) "-")
                    (or (plist-get request :ref) "-")))
    (insert (format "错误: %s\n\n" message))
    (insert (format "- 确认 ExHub 后端在运行: =curl %s/gitee/diff=\n"
                    (exhub-gitee-dashboard--backend-url)))
    (insert "- 确认 =gitee_ent_mcp_access_token= 已存入 ExHub SecretVault\n")
    (insert "- 按 =g= 重试\n")
    (goto-char (point-min)))
  (magit-set-header-line-format " Gitee Diff | 加载失败 | g 重试  q 退出")
  (set-buffer-modified-p nil))

(defun exhub-gitee-dashboard--diff-buffer (request)
  "Return the diff buffer of REQUEST, in diff mode, with REQUEST stored."
  (let ((buffer (get-buffer-create
                 (exhub-gitee-dashboard--diff-buffer-name request))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'exhub-gitee-dashboard-diff-mode)
        (exhub-gitee-dashboard-diff-mode))
      (setq-local exhub-gitee-dashboard--diff-request request))
    buffer))

(defun exhub-gitee-dashboard--diff-render-or-error (request data error)
  "Fill REQUEST's diff buffer from DATA, or with an error page for ERROR.
Returns the buffer so the caller can display it."
  (let ((buffer (exhub-gitee-dashboard--diff-buffer request)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (condition-case err
            (if error
                (exhub-gitee-dashboard--diff-error request error)
              (exhub-gitee-dashboard--render-diff request data))
          (error
           (exhub-gitee-dashboard--diff-error request
                                              (error-message-string err))))))
    buffer))

(defun exhub-gitee-dashboard--diff-loading (request)
  "Show REQUEST's diff buffer with a placeholder while the diff loads."
  (let ((buffer (exhub-gitee-dashboard--diff-buffer request)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (setq magit-root-section nil)
        (erase-buffer)
        (insert (format "加载 diff 中…  %s!%s\n"
                        (or (plist-get request :repo) "-")
                        (or (plist-get request :ref) "-")))
        (goto-char (point-min)))
      (magit-set-header-line-format " Gitee Diff | 加载中…")
      (set-buffer-modified-p nil))
    (pop-to-buffer buffer)
    buffer))

(defun exhub-gitee-dashboard--refresh-diff-async (request)
  "Fetch REQUEST's diff in the background and fill its diff buffer.
A stale response (a newer refresh started meanwhile) is dropped."
  (let* ((buffer (exhub-gitee-dashboard--diff-buffer request))
         (generation (with-current-buffer buffer
                       (setq exhub-diff-filter--generation
                             (1+ (or exhub-diff-filter--generation 0))))))
    (exhub-gitee-dashboard--fetch-diff-async
     (plist-get request :ref) (plist-get request :subject)
     (lambda (data error)
       (when (and (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (and (derived-mode-p 'exhub-gitee-dashboard-diff-mode)
                         (eql generation exhub-diff-filter--generation))))
         (exhub-gitee-dashboard--diff-render-or-error request data error)))
     (with-current-buffer buffer
       (exhub-gitee-dashboard--diff-active-purpose)))
    buffer))

(defun exhub-gitee-dashboard--fetch-diff-into-buffer (request)
  "Fetch REQUEST's diff into its buffer, leaving display to the caller."
  (let* ((buffer (exhub-gitee-dashboard--diff-buffer request))
         (purpose (with-current-buffer buffer
                    (exhub-gitee-dashboard--diff-active-purpose))))
    (if exhub-gitee-dashboard-async
        (exhub-gitee-dashboard--refresh-diff-async request)
      (pcase-let ((`(,data ,error)
                   (condition-case err
                       (list (exhub-gitee-dashboard--fetch-diff
                              (plist-get request :ref)
                              (plist-get request :subject)
                              purpose)
                             nil)
                     (error (list nil (error-message-string err))))))
        (exhub-gitee-dashboard--diff-render-or-error request data error)))))

(defun exhub-gitee-dashboard--diff-revert (&rest _)
  "Reload the current diff buffer from the backend.
This is the `revert-buffer-function' of `exhub-gitee-dashboard-diff-mode': it
must not fall through to Magit, which would ask git for a diff of
`default-directory' and overwrite the pull request's diff with it."
  (when (and (derived-mode-p 'exhub-gitee-dashboard-diff-mode)
             exhub-gitee-dashboard--diff-request)
    (exhub-gitee-dashboard--fetch-diff-into-buffer
     exhub-gitee-dashboard--diff-request)))

(defun exhub-gitee-dashboard--open-diff (request)
  "Display REQUEST's diff, fetching it synchronously or asynchronously."
  (if exhub-gitee-dashboard-async
      (progn
        (exhub-gitee-dashboard--diff-loading request)
        (exhub-gitee-dashboard--fetch-diff-into-buffer request))
    (pop-to-buffer (exhub-gitee-dashboard--fetch-diff-into-buffer request))))

(defun exhub-gitee-dashboard--diff-read-purpose ()
  "Read a review focus, defaulting to the current focus or the PR title."
  (exhub-diff-filter--read-purpose
   (plist-get exhub-gitee-dashboard--diff-request :title)))

(defun exhub-gitee-dashboard--diff-apply-purpose (purpose)
  "Store PURPOSE and refetch the current diff filtered by it."
  (setq-local exhub-diff-filter--purpose purpose)
  (setq-local exhub-diff-filter--enabled t)
  (exhub-gitee-dashboard--open-diff exhub-gitee-dashboard--diff-request)
  (message "Gitee diff: filtering by %s" purpose))

(defun exhub-gitee-dashboard--diff-clear-filter ()
  "Refetch the current diff without the purpose filter."
  (setq-local exhub-diff-filter--enabled nil)
  (exhub-gitee-dashboard--open-diff exhub-gitee-dashboard--diff-request)
  (message "Gitee diff: showing the full diff"))

;;;###autoload
(defun exhub-gitee-dashboard-diff-toggle-filter ()
  "Toggle filtering the diff to the hunks relevant to a review focus.
Enabling asks for the focus; disabling shows the full diff again."
  (interactive)
  (unless (derived-mode-p 'exhub-gitee-dashboard-diff-mode)
    (user-error "Not in a Gitee diff buffer"))
  (if exhub-diff-filter--enabled
      (exhub-gitee-dashboard--diff-clear-filter)
    (let ((purpose (exhub-gitee-dashboard--diff-read-purpose)))
      (if (string-empty-p purpose)
          (user-error "No review focus supplied")
        (exhub-gitee-dashboard--diff-apply-purpose purpose)))))

;;;###autoload
(defun exhub-gitee-dashboard-diff-set-focus ()
  "Set the review focus and show only the hunks relevant to it.
An empty focus disables filtering and shows the full diff."
  (interactive)
  (unless (derived-mode-p 'exhub-gitee-dashboard-diff-mode)
    (user-error "Not in a Gitee diff buffer"))
  (let ((purpose (exhub-gitee-dashboard--diff-read-purpose)))
    (if (string-empty-p purpose)
        (exhub-gitee-dashboard--diff-clear-filter)
      (exhub-gitee-dashboard--diff-apply-purpose purpose))))

;;;###autoload
(defun exhub-gitee-dashboard-diff-toggle-section ()
  "Collapse or expand the file or hunk section at point."
  (interactive)
  (let ((section (magit-current-section)))
    (cond ((or (null section) (eq section magit-root-section))
           (user-error "Point is not on a file or hunk heading"))
          ((magit-section-toggle section)))))

;;;###autoload
(defun exhub-gitee-dashboard-diff-refresh ()
  "Refetch and redraw the current Gitee diff buffer."
  (interactive)
  (let ((request exhub-gitee-dashboard--diff-request))
    (unless (and (derived-mode-p 'exhub-gitee-dashboard-diff-mode) request)
      (user-error "Not in a Gitee diff buffer"))
    (exhub-gitee-dashboard--open-diff request)
    (message "Gitee diff refreshed")))

;;;###autoload
(defun exhub-gitee-dashboard-diff-browse ()
  "Open the pull request of the current diff buffer in a browser."
  (interactive)
  (if-let ((url (plist-get exhub-gitee-dashboard--diff-request :url)))
      (browse-url url)
    (user-error "No web URL for this pull request")))

(provide 'exhub-gitee-dashboard-diff)

;;; exhub-gitee-dashboard-diff.el ends here