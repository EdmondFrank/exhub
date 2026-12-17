;;; exhub-fim.el --- Code completion using LLM -*- lexical-binding: t; -*-

;;; Commentary:
;; LLM-powered code completion with dual modes:
;;
;; - Specialized prompts and various enhancements for chat-based LLMs
;;   on code completion tasks.
;; - Fill-in-the-middle (FIM) completion for compatible models
;;   (DeepSeek, Codestral, and some Ollama models).
;;
;; Exhub-fim supports multiple LLM providers (MoArk MiniCPM5-2B, OpenAI,
;; Claude, Gemini, Codestral, Ollama, Llama.cpp, and OpenAI-compatible
;; providers)
;;
;; You can use it with a dropdown menu of candidates at point (like
;; lsp-bridge's completion menu) via `exhub-fim-complete', with
;; overlay-based ghost text via `exhub-fim-show-suggestion', or by
;; selecting the candidates in the minibuffer via
;; `exhub-fim-complete-with-minibuffer'.  The UI used by
;; `exhub-fim-show-suggestion' and by automatic suggestions is
;; controlled by `exhub-fim-menu-display-function'.  You can toggle
;; automatic suggestion popup with `exhub-fim-auto-suggestion-mode'.
;;
;; Completions are also offered from every open buffer file, the way
;; lsp-bridge's search-words backend completes across open buffers; the
;; matching words are merged into the candidate list beside the answers
;; the LLM returned.  See `exhub-fim-enable-word-candidates'.

;;; Code:

(require 'plz)
(require 'dash)
(require 'cl-lib)
(require 'exhub-fim-menu)

(defgroup exhub-fim nil
  "Exhub-fim group."
  :group 'applications)

(declare-function evil-emacs-state-p "evil-states")
(declare-function evil-insert-state-p "evil-states")
(declare-function consult--read "consult")
(declare-function consult--insertion-preview "consult")
(declare-function exhub-fim--exhub-cancel-requests "exhub-fim")

(defcustom exhub-fim-auto-suggestion-debounce-delay 0.4
  "Debounce delay in seconds for auto-suggestions."
  :type 'number)

(defcustom exhub-fim-auto-suggestion-block-functions '(exhub-fim-evil-not-insert-state-p)
  "List of functions to determine whether auto-suggestions should be blocked.

Each function should return non-nil if auto-suggestions should be
blocked.  If any function in this list returns non-nil,
auto-suggestions will not be shown."
  :type '(repeat function))

(defcustom exhub-fim-auto-suggestion-throttle-delay 1.0
  "Minimum time in seconds between auto-suggestions."
  :type 'number)

(defface exhub-fim-suggestion-face
  '((t :inherit shadow))
  "Face used for displaying inline suggestions.")


(defvar-local exhub-fim--current-overlay nil
  "Overlay used for displaying the current suggestion.")


(defvar-local exhub-fim--last-point nil
  "Last known cursor position for suggestion overlay.")

(defvar-local exhub-fim--auto-last-point nil
  "Last known cursor position for auto-suggestion.")


(defvar-local exhub-fim--current-suggestions nil
  "List of current completion suggestions.")

(defvar-local exhub-fim--current-suggestion-index 0
  "Index of currently displayed suggestion.")

(defvar-local exhub-fim--current-requests nil
  "List of current active request processes for this buffer.")


(defvar-local exhub-fim--last-auto-suggestion-time nil
  "Timestamp of last auto-suggestion.")

(defvar-local exhub-fim--debounce-timer nil
  "Timer for debouncing auto-suggestions.")

(defvar exhub-fim-buffer-name "*exhub-fim*" "The basename for exhub-fim buffers.")

(defcustom exhub-fim-provider 'moark
  "The provider to use for code completion.
Must be one of the supported providers: moark, codestral, openai, claude, etc."
  :type '(choice (const :tag "MoArk MiniCPM5-2B" moark)
                 (const :tag "Codestral" codestral)
                 (const :tag "OpenAI" openai)
                 (const :tag "Claude" claude)
                 (const :tag "OpenAI Compatible" openai-compatible)
                 (const :tag "OpenAI FIM Compatible" openai-fim-compatible)
                 (const :tag "Gemini" gemini)))

(defcustom exhub-fim-context-window 16000
  "The maximum total characters of the context before and after cursor.
This limits how much surrounding code is sent to the LLM for context.
The default is 16000 characters which would roughly equate 4000
tokens."
  :type 'integer)

(defcustom exhub-fim-context-ratio 0.75
  "Ratio of context before cursor vs after cursor.
When the total characters exceed the context window, this ratio
determines how much context to keep before vs after the cursor.  A
larger ratio means more context before the cursor will be used."
  :type 'float)

(defcustom exhub-fim-request-timeout 3
  "Maximum timeout in seconds for sending completion requests."
  :type 'integer)

(defcustom exhub-fim-add-single-line-entry t
  "Whether to create additional single-line completion items.
When non-nil and a completion item has multiple lines, create another
completion item containing only its first line."
  :type 'boolean)

(defcustom exhub-fim-show-error-message-on-minibuffer nil
  "Whether to show the error messages in minibuffer.
When non-nil, if a request fails or times out without generating even
a single token, the error message will be shown in the minibuffer.
Note that you can always inspect `exhub-fim-buffer-name' to view the
complete error log."
  :type 'boolean)

(defcustom exhub-fim-after-cursor-filter-length 15
  "Length of context after cursor used to filter completion text.

Defines the length of non-whitespace context after the cursor used to
filter completion text.  Set to 0 to disable filtering.

Example: With after_cursor_filter_length = 3 and context: \"def
fib(n):\\n|\\n\\nfib(5)\" (where | represents cursor position), if the
completion text contains \"fib\", then \"fib\" and subsequent text
will be removed.  This setting filters repeated text generated by the
LLM.  A large value (e.g., 15) is recommended to avoid false
positives."
  :type 'integer)

(defcustom exhub-fim-n-completions 3
  "Number of completion items.
For FIM model, this is the number of requests to send.  For chat LLM ,
this is the number of completions encoded as part of the prompt.  Note
that when `exhub-fim-add-single-line-entry` is true, the actual number of
returned items may exceed this value.  Additionally, the LLM cannot
guarantee the exact number of completion items specified, as this
parameter serves only as a prompt guideline.  The default is `3`."
  :type 'integer)

(defcustom exhub-fim-menu-display-function 'dropdown
  "How completion candidates are presented.
`dropdown' shows a candidate menu at point (an idea borrowed from
lsp-bridge) and previews the selected candidate as ghost text; it is
used automatically only when more than one candidate comes back.
`overlay' shows one candidate at a time as ghost text, cycle through
them with `exhub-fim-next-suggestion'.  `minibuffer' reads the
candidates in the minibuffer, with `consult--read' when available."
  :type '(choice (const :tag "Dropdown menu at point" dropdown)
                 (const :tag "Inline ghost text" overlay)
                 (const :tag "Minibuffer" minibuffer))
  :group 'exhub-fim-menu)

(defcustom exhub-fim-menu-preview t
  "Whether the dropdown previews the selected candidate as ghost text.
When nil the dropdown alone lists the candidates and the buffer is not
touched until one is accepted."
  :type 'boolean
  :group 'exhub-fim-menu)

(defvar exhub-fim-default-prompt-prefix-first
  "You are the backend of an AI-powered code completion engine. Your task is to
provide code suggestions based on the user's input. The user's code will be
enclosed in markers:

- `<contextAfterCursor>`: Code context after the cursor
- `<cursorPosition>`: Current cursor location
- `<contextBeforeCursor>`: Code context before the cursor
"
  "The default prefix-first style prompt for exhub-fim completion.")

(defvar exhub-fim-default-prompt
  (concat exhub-fim-default-prompt-prefix-first
          "
Note that the user's code will be prompted in reverse order: first the code
after the cursor, then the code before the cursor.
") "The default prompt for exhub-fim completion.")

(defvar exhub-fim-default-guidelines
  "Guidelines:
1. Offer completions after the `<cursorPosition>` marker.
2. Make sure you have maintained the user's existing whitespace and indentation.
   This is REALLY IMPORTANT!
3. Provide multiple completion options when possible.
4. Return completions separated by the marker <endCompletion>.
5. The returned message will be further parsed and processed. DO NOT include
   additional comments or markdown code block fences. Return the result directly.
6. Keep each completion option concise, limiting it to a single line or a few lines.
7. Create entirely new code completion that DO NOT REPEAT OR COPY any user's existing code around <cursorPosition>."
  "The default guidelines for exhub-fim completion.")

(defvar exhub-fim-default-n-completion-template
  "8. Provide at most %d completion items."
  "The default prompt for exhub-fim for number of completions request.")

(defvar exhub-fim-default-system-template
  "{{{:prompt}}}\n{{{:guidelines}}}\n{{{:n-completions-template}}}"
  "The default template for exhub-fim system template.")

(defvar exhub-fim-default-chat-input-template
  "{{{:language-and-tab}}}
<contextAfterCursor>
{{{:context-after-cursor}}}
<contextBeforeCursor>
{{{:context-before-cursor}}}<cursorPosition>"
  "The default template for exhub-fim chat input.")

(defvar exhub-fim-default-chat-input-template-prefix-first
  "{{{:language-and-tab}}}
<contextBeforeCursor>
{{{:context-before-cursor}}}<cursorPosition>
<contextAfterCursor>
{{{:context-after-cursor}}}"
  "The default prefix-first style template for exhub-fim chat input.")

(defvar exhub-fim-default-fewshots
  `((:role "user"
           :content "# language: python
<contextAfterCursor>

fib(5)
<contextBeforeCursor>
def fibonacci(n):
    <cursorPosition>")
    (:role "assistant"
           :content "    '''
    Recursive Fibonacci implementation
    '''
    if n < 2:
        return n
    return fib(n - 1) + fib(n - 2)
<endCompletion>
    '''
    Iterative Fibonacci implementation
    '''
    a, b = 0, 1
    for _ in range(n):
        a, b = b, a + b
    return a
<endCompletion>
")))

(defvar exhub-fim-default-fewshots-prefix-first
  `((:role "user"
           :content "# language: python
<contextBeforeCursor>
def fibonacci(n):
    <cursorPosition>
<contextAfterCursor>

fib(5)")
    ,(cadr exhub-fim-default-fewshots)))

(defvar exhub-fim-claude-options
  `(:model "claude-3-5-haiku-20241022"
           :max_tokens 512
           :api-key "ANTHROPIC_API_KEY"
           :system
           (:template exhub-fim-default-system-template
                      :prompt exhub-fim-default-prompt
                      :guidelines exhub-fim-default-guidelines
                      :n-completions-template exhub-fim-default-n-completion-template)
           :fewshots exhub-fim-default-fewshots
           :chat-input
           (:template exhub-fim-default-chat-input-template
                      :language-and-tab exhub-fim--default-chat-input-language-and-tab-function
                      :context-before-cursor exhub-fim--default-chat-input-before-cursor-function
                      :context-after-cursor exhub-fim--default-chat-input-after-cursor-function)
           :optional nil)
  "Config options for Exhub-fim Claude provider.")

(defvar exhub-fim-openai-options
  `(:model "gpt-4o-mini"
           :api-key "OPENAI_API_KEY"
           :system
           (:template exhub-fim-default-system-template
                      :prompt exhub-fim-default-prompt
                      :guidelines exhub-fim-default-guidelines
                      :n-completions-template exhub-fim-default-n-completion-template)
           :fewshots exhub-fim-default-fewshots
           :chat-input
           (:template exhub-fim-default-chat-input-template
                      :language-and-tab exhub-fim--default-chat-input-language-and-tab-function
                      :context-before-cursor exhub-fim--default-chat-input-before-cursor-function
                      :context-after-cursor exhub-fim--default-chat-input-after-cursor-function)
           :optional nil)
  "Config options for Exhub-fim OpenAI provider.")

(defvar exhub-fim-codestral-options
  '(:model "codestral-latest"
           :end-point "https://codestral.mistral.ai/v1/fim/completions"
           :api-key "CODESTRAL_API_KEY"
           :template (:prompt exhub-fim--default-fim-prompt-function
                              :suffix exhub-fim--default-fim-suffix-function)
           :get-text-fn exhub-fim--openai-get-text-fn
           :transform ()
           :optional nil)
  "Config options for Exhub-fim Codestral provider.")

(defvar exhub-fim-openai-compatible-options
  `(:end-point "http://127.0.0.1:9069/openai/v1/chat/completions"
               :api-key "OPENAI_API_KEY"
               :model "qwen3-coder-next"
               :system
               (:template exhub-fim-default-system-template
                          :prompt exhub-fim-default-prompt
                          :guidelines exhub-fim-default-guidelines
                          :n-completions-template exhub-fim-default-n-completion-template)
               :fewshots exhub-fim-default-fewshots
               :chat-input
               (:template exhub-fim-default-chat-input-template
                          :language-and-tab exhub-fim--default-chat-input-language-and-tab-function
                          :context-before-cursor exhub-fim--default-chat-input-before-cursor-function
                          :context-after-cursor exhub-fim--default-chat-input-after-cursor-function)
               :optional nil)
  "Config options for Exhub-fim OpenAI compatible provider.")

(defvar exhub-fim-openai-fim-compatible-options
  '(:model "deepseek-chat"
           :end-point "https://api.deepseek.com/beta/completions"
           :api-key "DEEPSEEK_API_KEY"
           :name "Deepseek"
           :template (:prompt exhub-fim--default-fim-prompt-function
                              :suffix exhub-fim--default-fim-suffix-function)
           :get-text-fn exhub-fim--openai-fim-get-text-fn
           :transform ()
           :optional nil)
  "Config options for Exhub-fim OpenAI FIM compatible provider.")

(defvar exhub-fim-moark-options
  '(:model "MiniCPM5-2B"
           :end-point "https://api.moark.com/v1/chat/completions"
           :api-key "GITEEAI_API_KEY"
           :style "chat"
           :name "MoArk"
           :template (:prompt exhub-fim--default-fim-prompt-function
                              :suffix exhub-fim--default-fim-suffix-function)
           :get-text-fn exhub-fim--openai-get-text-fn
           :transform ()
           :optional nil)
  "Config options for the MoArk MiniCPM5-2B provider.

MoArk answers `400 暂不支持该接口` on `/v1/completions` for every model, so
this is a chat-style FIM provider: `Exhub.Fim.Client` posts the
before/after-cursor context to the OpenAI-compatible chat endpoint with
thinking disabled (`chat_template_kwargs.enable_thinking`).  The API key is
resolved on the ExHub side from the shared Gitee AI / MoArk secret.")

(defvar exhub-fim-gemini-options
  `(:model "gemini-2.0-flash"
           :end-point "http://localhost:9069/google/v1/models"
           :api-key "GEMINI_API_KEY"
           :system
           (:template exhub-fim-default-system-template
                      :prompt exhub-fim-default-prompt-prefix-first
                      :guidelines exhub-fim-default-guidelines
                      :n-completions-template exhub-fim-default-n-completion-template)
           :fewshots exhub-fim-default-fewshots-prefix-first
           :chat-input
           (:template exhub-fim-default-chat-input-template-prefix-first
                      :language-and-tab exhub-fim--default-chat-input-language-and-tab-function
                      :context-before-cursor exhub-fim--default-chat-input-before-cursor-function
                      :context-after-cursor exhub-fim--default-chat-input-after-cursor-function)
           :optional nil)
  "Config options for Exhub-fim Gemini provider.")


(defun exhub-fim-evil-not-insert-state-p ()
  "Return non-nil if evil is loaded and not in insert or Emacs state."
  (and (bound-and-true-p evil-local-mode)
       (not (or (evil-insert-state-p)
                (evil-emacs-state-p)))))

(defmacro exhub-fim-set-nested-plist (plist val &rest attributes)
  "Set or delete a PLIST's nested ATTRIBUTES.
PLIST is the plist to set.  If VAL is non-nil, set the nested
attribute to VAL.  If VAL is nil, delete the final attribute from its
parent plist."
  (if (null attributes)
      (error "exhub-fim-set-nested-plist requires at least one attribute key"))
  (if val
      (let ((access-form plist))
        (dolist (attr attributes)
          (setq access-form `(plist-get ,access-form ,attr)))
        `(setf ,access-form ,val))
    (let* ((all-but-last-attributes (butlast attributes))
           (last-attribute (car (last attributes)))
           (parent-plist-accessor plist))
      (dolist (attr all-but-last-attributes)
        (setq parent-plist-accessor `(plist-get ,parent-plist-accessor ,attr)))
      `(setf ,parent-plist-accessor (map-delete ,parent-plist-accessor ,last-attribute)))))

(defun exhub-fim-set-optional-options (options key val &optional parent-key)
  "Set the value of KEY in the PARENT-KEY of OPTIONS to VAL.
If PARENT-KEY is not provided, it defaults to :optional.  If VAL is nil,
then remove KEY from OPTIONS."
  (let ((parent-key (or parent-key :optional)))
    (exhub-fim-set-nested-plist options val parent-key key)))

(defun exhub-fim--eval-value (value)
  "Eval a VALUE for exhub-fim.
If value is a function (either lambda or a callable symbol), eval the
function (with no argument) and return the result.  Else if value is a
symbol, return its value.  Else return itself."
  (cond ((functionp value) (funcall value))
        ((and (symbolp value) (boundp value)) (symbol-value value))
        (t value)))

(defun exhub-fim--cancel-requests ()
  "Cancel all current exhub-fim requests for this buffer."
  (exhub-fim--exhub-cancel-requests)
  (when exhub-fim--current-requests
    (dolist (proc exhub-fim--current-requests)
      (when (process-live-p proc)
        (exhub-fim--log (format "%s process killed" (prin1-to-string proc)))
        (delete-process proc)))
    (setq exhub-fim--current-requests nil)))

(defun exhub-fim--cleanup-suggestion (&optional no-cancel)
  "Remove the current suggestion overlay and dropdown menu.
Also cancel any pending requests unless NO-CANCEL is t."
  (unless no-cancel
    (exhub-fim--cancel-requests))
  (when (exhub-fim-menu-visible-p)
    (exhub-fim-menu-hide))
  (when exhub-fim--current-overlay
    (delete-overlay exhub-fim--current-overlay)
    (setq exhub-fim--current-overlay nil))
  ;; The dropdown shows the menu without ever creating an overlay when
  ;; `exhub-fim-menu-preview' is nil, so deactivate the mode here too.
  (exhub-fim-active-mode -1)
  (remove-hook 'post-command-hook #'exhub-fim--on-cursor-moved t)
  (setq exhub-fim--last-point nil))

(defun exhub-fim--cursor-moved-p ()
  "Check if cursor moved from last suggestion position."
  (and exhub-fim--last-point
       (not (eq exhub-fim--last-point (point)))))

(defun exhub-fim--on-cursor-moved ()
  "Exhub-fim event on cursor moved."
  (when (exhub-fim--cursor-moved-p)
    (exhub-fim--cleanup-suggestion)))

(defun exhub-fim--show-ghost (suggestion &optional index total)
  "Display SUGGESTION as ghost text after the cursor.
When TOTAL is greater than one, an (INDEX/TOTAL) counter is appended to
the ghost text."
  (when exhub-fim--current-overlay
    (delete-overlay exhub-fim--current-overlay)
    (setq exhub-fim--current-overlay nil))
  (let ((ov-point (if (eolp) (point) (1+ (point))))
        (counter (if (and index total (> total 1))
                     (format " (%d/%d)" (1+ index) total)
                   "")))
    ;; HACK: Adapted from copilot.el.  We add a 'cursor text property to the
    ;; first character of the suggestion to simulate the visual effect of
    ;; placing the overlay after the cursor.  Also, ensure the overlay
    ;; appears after the cursor: if point is not at end-of-line, offset its
    ;; position by 1.
    ;; Work on a copy, so the `cursor' property below cannot end up on the
    ;; candidate string itself, which the menu and the suggestion list share.
    (put-text-property 0 1 'cursor t
                       (setq suggestion (substring-no-properties suggestion)))
    (let ((ov (make-overlay ov-point ov-point)))
      (overlay-put ov 'after-string
                   (propertize (format "%s%s" suggestion counter)
                               'face 'exhub-fim-suggestion-face))
      (overlay-put ov 'exhub-fim t)
      (setq exhub-fim--current-overlay ov))))

(defun exhub-fim--display-suggestion (suggestions &optional index)
  "Display suggestion from SUGGESTIONS at INDEX using an overlay at point."
  ;; we only cancel requests when cursor is moved. Because the
  ;; completion items may be accumulated during multiple concurrent
  ;; curl requests.
  (exhub-fim--cleanup-suggestion t)
  (when-let* ((suggestions suggestions)
              (cursor-not-moved (not (exhub-fim--cursor-moved-p)))
              (index (or index 0))
              (suggestion (nth index suggestions)))
    (add-hook 'post-command-hook #'exhub-fim--on-cursor-moved nil t)
    (setq exhub-fim--current-suggestions suggestions
          exhub-fim--current-suggestion-index index
          exhub-fim--last-point (point))
    (exhub-fim--show-ghost suggestion index (length suggestions))
    (exhub-fim-active-mode 1)))

(defun exhub-fim--normalize-items (items)
  "Return completion ITEMS ready for display.
Adds a single line entry for each multi-line candidate when
`exhub-fim-add-single-line-entry' is non-nil, then drops duplicates and
candidates that hold nothing but whitespace."
  (when exhub-fim-add-single-line-entry
    (setq items (exhub-fim--add-single-line-entry items)))
  (seq-remove (lambda (item) (string-empty-p (string-trim item)))
              (-distinct items)))

(defun exhub-fim--other-completion-ui-p ()
  "Return non-nil when another completion user interface is in use.
Showing the dropdown next to the completion menu of lsp-bridge, or while
the minibuffer is reading, only hides one of them."
  (or (bound-and-true-p acm-mode)
      (active-minibuffer-window)))

(defun exhub-fim--current-suggestion ()
  "Return the candidate to insert.
That is the one selected in the dropdown when it is visible, else the
one previewed as ghost text."
  (cond
   ((exhub-fim-menu-visible-p) (exhub-fim-menu-current-candidate))
   ((and exhub-fim--current-suggestions exhub-fim--current-overlay)
    (nth exhub-fim--current-suggestion-index exhub-fim--current-suggestions))))

(defun exhub-fim--show-menu (items &optional index)
  "Display completion ITEMS in the dropdown menu, selecting INDEX.
Fall back to `exhub-fim--display-suggestion' when the menu cannot be
displayed, e.g. on a text terminal."
  ;; Requests stream their answers in several rounds, so keep the candidate
  ;; the user already moved to unless one was asked for explicitly.
  (let* ((updating (and (exhub-fim-menu-visible-p)
                        (eq exhub-fim-menu--source-buffer (current-buffer))))
         (index (or index
                    (and updating exhub-fim-menu-index)
                    0)))
    ;; When refreshing the menu of a streamed response, skip the cleanup
    ;; that would hide and re-show the frame on every round: the ghost
    ;; overlay is replaced by the preview itself and the hook and minor
    ;; mode are already in place.
    (unless updating
      (exhub-fim--cleanup-suggestion t))
    (setq exhub-fim--current-suggestions items
          exhub-fim--current-suggestion-index index
          exhub-fim--last-point (point))
    (add-hook 'post-command-hook #'exhub-fim--on-cursor-moved nil t)
    (exhub-fim-active-mode 1)
    ;; The menu previews the selection through
    ;; `exhub-fim-menu-selection-hook'.
    (unless (exhub-fim-menu-show items index)
      (exhub-fim--display-suggestion items index))))

(defun exhub-fim--update-menu-preview ()
  "Preview the candidate selected in the dropdown as ghost text.
Runs from `exhub-fim-menu-selection-hook', in the buffer owning the
menu."
  (when (and exhub-fim-menu-preview exhub-fim-menu-candidates)
    (let ((candidate (exhub-fim-menu-current-candidate)))
      ;; Keep the overlay based commands in sync with the menu selection.
      (setq exhub-fim--current-suggestions exhub-fim-menu-candidates
            exhub-fim--current-suggestion-index exhub-fim-menu-index)
      (when candidate
        (exhub-fim--show-ghost candidate exhub-fim-menu-index
                               (length exhub-fim-menu-candidates))
        ;; Step the menu past the lines the preview added below point.
        (exhub-fim-menu-move (1- (length (split-string candidate "\n"))))))))

(defun exhub-fim--present-suggestions (items &optional display)
  "Display completion ITEMS, overriding the UI with DISPLAY.
DISPLAY is `dropdown', `overlay' or `minibuffer'.  When nil,
`exhub-fim-menu-display-function' decides."
  (let ((items (exhub-fim--normalize-items items)))
    (cond
     ((null items)
      (exhub-fim--cleanup-suggestion))
     ((eq display 'minibuffer)
      (exhub-fim--complete-in-minibuffer items))
     ((eq display 'overlay)
      (exhub-fim--display-suggestion items 0))
     ((eq display 'dropdown)
      (exhub-fim--show-menu items))
     ((and (eq exhub-fim-menu-display-function 'dropdown)
           (> (length items) 1)
           (not (exhub-fim--other-completion-ui-p)))
      (exhub-fim--show-menu items))
     (t
      (exhub-fim--display-suggestion items 0)))))

;; ===========================================================================
;; Cross-buffer word candidates
;;
;; An Emacs port of lsp-bridge's search-words backend
;; (core/search_file_words.py with acm/acm-backend-search-file-words.el): the
;; words of every open buffer file are collected into an index, the ones that
;; match the symbol at point are looked up when a completion is requested, and
;; they are merged into the candidate list beside the items the LLM returned.
;;
;; lsp-bridge pushes buffer diffs to a Python thread and searches the index
;; there; here the idle timer is the thread.  A completion request therefore
;; only reads what is already collected, and a cold index is filled inline
;; within the same budget so the very first completion still has candidates.
;; `kill-buffer-hook' drops the entries of buried buffers' files.
;; ===========================================================================

(defcustom exhub-fim-enable-word-candidates t
  "Whether to complete words from all open buffers.
Like lsp-bridge's `lsp-bridge-enable-search-words': the words collected
from the files of every open buffer are matched against the symbol at
point and appended to the candidates the LLM returned, so identifiers
used in another open file are offered even when the model is slow,
unavailable, or answers with nothing."
  :type 'boolean
  :group 'exhub-fim)

(defcustom exhub-fim-word-candidates-max-number 10
  "Maximum number of cross-buffer word candidates to add to a completion.
See `exhub-fim-enable-word-candidates'."
  :type 'integer
  :group 'exhub-fim)

(defcustom exhub-fim-word-candidates-min-prefix-length 1
  "Minimum length of the symbol at point before word candidates are searched.
Set to 0 to search from the first character."
  :type 'integer
  :group 'exhub-fim)

(defcustom exhub-fim-word-candidates-min-word-length 4
  "Minimum length of an indexed word.
Words of this length or less, and words holding no letter, are never
collected, as in lsp-bridge's word filter."
  :type 'integer
  :group 'exhub-fim)

(defcustom exhub-fim-word-candidates-max-buffers 20
  "Maximum number of open buffers to collect words from.
Buffers are taken in most-recently-used order, so the buffers just
worked in are the ones that contribute."
  :type 'integer
  :group 'exhub-fim)

(defcustom exhub-fim-word-candidates-max-buffer-chars 100000
  "Skip buffers bigger than this many characters when collecting words.
Collecting is a regexp scan over the whole buffer, so very large files
are left out rather than paid for."
  :type 'integer
  :group 'exhub-fim)

(defcustom exhub-fim-word-candidates-scope 'all-buffers
  "Which open buffers contribute words.
`all-buffers' collects every file-visiting buffer, as lsp-bridge does.
`same-mode' restricts the collection to buffers in the current
`major-mode', which keeps candidates to the language being edited."
  :type '(choice (const :tag "All file-visiting buffers" all-buffers)
                 (const :tag "Buffers in the same major mode" same-mode))
  :group 'exhub-fim)

(defcustom exhub-fim-word-candidates-prohibit-file-extensions
  '("png" "jpg" "jpeg" "gif" "pdf")
  "File extensions to leave out of the word index.
Buffers visiting files with these extensions never contribute words, as
with `lsp-bridge-search-words-prohibit-file-extensions'."
  :type '(repeat string)
  :group 'exhub-fim)

(defvar exhub-fim--word-index (make-hash-table)
  "Hash of BUFFER to (TICK . WORDS) for cross-buffer completion.
WORDS is a hash table whose keys are the words collected from BUFFER, and
TICK the `buffer-chars-modified-tick' they were collected at.")

(defvar exhub-fim--word-index-timer nil
  "Idle timer that collects the words of open buffers.")

(defvar exhub-fim--word-index-refresh-delay 0.3
  "Seconds of idleness between two passes of the word index timer.
Keeping collection on an idle timer is what lsp-bridge gets from doing it
in a Python thread instead of on the typing path.")

(defvar exhub-fim--word-index-time-budget 0.1
  "Seconds one word collection pass may take, on the timer and on a request.")

(defvar exhub-fim--word-tail-segment-min-length 3
  "Length the last `-'/`_' separated segment of a prefix must reach to be
searched on its own.  lsp-bridge retries any segment, which turns a prefix
ending in one letter into candidates that merely start with that letter.")

(defun exhub-fim--word-index-stop ()
  "Remove the word index hooks and idle timer."
  (remove-hook 'kill-buffer-hook #'exhub-fim--word-index-forget)
  (when exhub-fim--word-index-timer
    (cancel-timer exhub-fim--word-index-timer)
    (setq exhub-fim--word-index-timer nil)))

(defun exhub-fim--word-index-ensure-hooks ()
  "Install the hook and idle timer that keep the word index current.
Idempotent, so it can be called whenever a completion needs the index."
  (add-hook 'kill-buffer-hook #'exhub-fim--word-index-forget)
  (unless exhub-fim--word-index-timer
    (setq exhub-fim--word-index-timer
          (run-with-idle-timer exhub-fim--word-index-refresh-delay t
                               #'exhub-fim--word-index-refresh))))

(defun exhub-fim--word-index-forget ()
  "Drop the killed buffer from the word index.
Runs from `kill-buffer-hook', with the killed buffer current."
  (remhash (current-buffer) exhub-fim--word-index))

(defun exhub-fim--word-good-p (word)
  "Return non-nil when WORD is worth completing.
Words must be longer than `exhub-fim-word-candidates-min-word-length' and
hold a letter, so numbers and separator runs are never indexed."
  (and (> (length word) (1- exhub-fim-word-candidates-min-word-length))
       (string-match-p "[A-Za-z]" word)))

(defun exhub-fim--word-collect (buffer)
  "Collect the indexable words of BUFFER as a hash table."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (let ((words (make-hash-table :test 'equal)))
        (while (re-search-forward "[A-Za-z0-9_-]+" nil t)
          (let ((word (match-string-no-properties 0)))
            (when (exhub-fim--word-good-p word)
              (puthash word t words))))
        words))))

(defun exhub-fim--word-indexed-p (buffer)
  "Return non-nil when BUFFER contributes words to the index.
As in lsp-bridge, only file-visiting buffers count, and remote files and
`exhub-fim-word-candidates-prohibit-file-extensions' are left out."
  (when-let* ((file (and (buffer-live-p buffer) (buffer-file-name buffer)))
              ((not (file-remote-p file)))
              (extension (downcase (or (file-name-extension file) "")))
              ((not (member extension
                            exhub-fim-word-candidates-prohibit-file-extensions))))
    (<= (buffer-size buffer) exhub-fim-word-candidates-max-buffer-chars)))

(defun exhub-fim--word-index-fresh-p (buffer)
  "Return non-nil when the words indexed for BUFFER match its content."
  (when-let* ((entry (gethash buffer exhub-fim--word-index)))
    (eql (car entry) (buffer-chars-modified-tick buffer))))

(defun exhub-fim--word-index-entry (buffer &optional deadline)
  "Return the (TICK . WORDS) entry of BUFFER.
Words are collected when BUFFER has no entry or its entry is stale, but
only while DEADLINE, a `float-time' value, has not passed.  With no
DEADLINE the caller only wants what is already collected, so a stale entry
is returned rather than collected."
  (when (exhub-fim--word-indexed-p buffer)
    (let ((tick (buffer-chars-modified-tick buffer))
          (entry (gethash buffer exhub-fim--word-index)))
      (cond
       ((and entry (eql (car entry) tick)) entry)
       ((and deadline (< (float-time) deadline))
        (let ((fresh (cons tick (exhub-fim--word-collect buffer))))
          (puthash buffer fresh exhub-fim--word-index)
          fresh))
       (entry)
       (t nil)))))

(defun exhub-fim--word-index-refresh ()
  "Collect the words of the buffers missing from the index or stale.
Runs from `exhub-fim--word-index-timer' for at most
`exhub-fim--word-index-time-budget' seconds per pass, and stops the timer
once every indexable buffer is current, so an idle Emacs ends up doing
nothing until the next completion re-arms it."
  (if (not exhub-fim-enable-word-candidates)
      (exhub-fim--word-index-stop)
    (let ((pending nil))
      (dolist (buffer (buffer-list))
        (when (and (not (exhub-fim--word-index-fresh-p buffer))
                   (exhub-fim--word-indexed-p buffer))
          (push buffer pending)))
      (if (null pending)
          (exhub-fim--word-index-stop)
        (let ((deadline (+ (float-time) exhub-fim--word-index-time-budget)))
          (dolist (buffer pending)
            (when (< (float-time) deadline)
              (exhub-fim--word-index-entry buffer deadline))))))))

(defun exhub-fim--word-buffer-list ()
  "Return the buffers that contribute words, most recently used first.
Buffers are taken in most-recently-used order and capped by
`exhub-fim-word-candidates-max-buffers'; `same-mode' scope leaves out the
buffers whose `major-mode' differs from this one."
  (let ((buffers nil)
        (mode (and (eq exhub-fim-word-candidates-scope 'same-mode) major-mode)))
    (dolist (buffer (buffer-list) (nreverse buffers))
      (when (and (< (length buffers) exhub-fim-word-candidates-max-buffers)
                 (exhub-fim--word-indexed-p buffer))
        (unless (and mode (not (eq mode (buffer-local-value 'major-mode buffer))))
          (push buffer buffers))))))

(defun exhub-fim--word-prefix ()
  "Return the symbol being typed at point, up to point.
`thing-at-point' hands back the whole symbol, which would complete on what
follows the cursor as well; only the part before it is a prefix, as in
lsp-bridge's search-words backend."
  (when-let* ((bounds (bounds-of-thing-at-point 'symbol)))
    (buffer-substring-no-properties (car bounds)
                                    (min (point) (cdr bounds)))))

(defun exhub-fim--word-collect-matching (probe buffers start &optional deadline)
  "Return the distinct words in BUFFERS starting with PROBE, ignoring case.
Scanning gives up once `exhub-fim--word-index-time-budget' seconds have
passed since START, so a request never blocks for long.  DEADLINE, when
given, lets a buffer that was never indexed be collected inline; see
`exhub-fim--word-index-entry'."
  (let ((seen (make-hash-table :test 'equal))
        (found nil))
    (catch 'budget
      (dolist (buffer buffers found)
        (when (>= (- (float-time) start) exhub-fim--word-index-time-budget)
          (throw 'budget found))
        (when-let* ((entry (exhub-fim--word-index-entry buffer deadline)))
          (maphash (lambda (word _)
                     (when (and (string-prefix-p probe word t)
                                (not (gethash word seen)))
                       (puthash word t seen)
                       (push word found)))
                   (cdr entry)))))))

(defun exhub-fim--word-match (prefix buffers start &optional deadline)
  "Return the whole words completing PREFIX from BUFFERS, shortest first.
The matching follows lsp-bridge's search backend: a case-insensitive
prefix match, an all-caps prefix completing to upcased words, and a retry
on the last `-'/`_' separated segment of PREFIX when nothing matched the
whole prefix.  START and DEADLINE are the `float-time' the search began at
and how long it may take, see `exhub-fim--word-collect-matching'."
  (let ((matched (exhub-fim--word-collect-matching prefix buffers start deadline))
        (probe prefix)
        (head ""))
    ;; Retry on the tail segment of a dash or underscore separated name, the
    ;; way lsp-bridge completes `exhub-fim-comp' from `exhub-fim-complete'.
    (when (and (null matched)
               (string-match "[A-Za-z0-9]+\\'" prefix)
               (>= (length (match-string 0 prefix))
                   exhub-fim--word-tail-segment-min-length)
               (not (equal (match-string 0 prefix) prefix)))
      (setq probe (match-string 0 prefix)
            head (substring prefix 0 (- (length prefix) (length probe)))
            matched (exhub-fim--word-collect-matching probe buffers start deadline)))
    (setq matched (sort matched (lambda (a b) (< (length a) (length b)))))
    (let ((upcase-match (and (string-match-p "[A-Z]" probe)
                             (equal probe (upcase probe)))))
      (seq-map (lambda (word)
                 (concat head (if upcase-match
                                  (upcase word)
                                (concat probe (substring word (length probe))))))
               (seq-take matched exhub-fim-word-candidates-max-number)))))

(defun exhub-fim--word-item (candidate prefix)
  "Make a completion item out of CANDIDATE for the typed PREFIX.
The text of the item is what still has to be inserted after point, so
ghost text, accepting and line-accept all work unchanged; CANDIDATE
itself travels as a text property for the dropdown to label the item with
the whole word."
  (when (string-prefix-p prefix candidate)
    (let ((rest (substring candidate (length prefix))))
      (unless (string-empty-p rest)
        (propertize rest
                    'exhub-fim-word candidate
                    'exhub-fim-annotation "Word")))))

(defun exhub-fim--word-candidates ()
  "Return word candidates for the symbol at point as completion items.
The items are the tails of the matched words, ready to insert at point,
and nil when `exhub-fim-enable-word-candidates' is nil, the prefix is too
short, or nothing in the open buffers matches.

The index is normally filled by the idle timer, so the buffers opened
since the last completion are not searched until the next one; an empty
index is the exception, collected inline within the time budget so the
first completion of a session is not empty."
  (when (and exhub-fim-enable-word-candidates
             (not (minibufferp)))
    (exhub-fim--word-index-ensure-hooks)
    (let ((prefix (exhub-fim--word-prefix)))
      (when (and prefix
                 (>= (length prefix) exhub-fim-word-candidates-min-prefix-length))
        (let* ((start (float-time))
               (deadline (when (= 0 (hash-table-count exhub-fim--word-index))
                           (+ start exhub-fim--word-index-time-budget))))
          (delq nil
                (seq-map (lambda (candidate)
                           (exhub-fim--word-item candidate prefix))
                         (exhub-fim--word-match
                          prefix (exhub-fim--word-buffer-list) start deadline))))))))

(defun exhub-fim--merge-word-candidates (items words)
  "Append the word candidates WORDS to the completion ITEMS.
The LLM answers stay in front, being the better guess on average, and a
word already covered by an item is dropped."
  (if (null words)
      items
    (let ((seen (make-hash-table :test 'equal))
          (extra nil))
      (dolist (item items)
        (puthash (substring-no-properties item) t seen))
      (dolist (word words (append items (nreverse extra)))
        (let ((text (substring-no-properties word)))
          (unless (gethash text seen)
            (puthash text t seen)
            (push word extra)))))))

(defun exhub-fim--request (present-function)
  "Request completions at point and hand them to PRESENT-FUNCTION.
PRESENT-FUNCTION is called with the candidate list in the buffer the
request was sent from, and only while the cursor has not moved.

The word candidates of the other open buffers are collected here, before
the request goes out, so they match the prefix actually typed, and are
merged into the answers whenever they arrive."
  (exhub-fim--cleanup-suggestion)
  (setq exhub-fim--last-point (point))
  (let* ((current-buffer (current-buffer))
         (available-p-fn (intern (format "exhub-fim--%s-available-p" exhub-fim-provider)))
         (complete-fn (intern (format "exhub-fim--%s-complete" exhub-fim-provider)))
         (context (exhub-fim--get-context))
         ;; Prompt/prose completions should not be cluttered with identifier
         ;; words collected from other buffers.
         (word-items (unless (plist-get context :prose)
                       (exhub-fim--word-candidates))))
    (unless (funcall available-p-fn)
      (exhub-fim--log (format "Exhub-fim provider %s is not available" exhub-fim-provider))
      (error "Exhub-fim provider %s is not available" exhub-fim-provider))
    (funcall complete-fn
             context
             (lambda (items)
               ;; Merging here is what lets the word candidates show up even
               ;; when the provider timed out or answered with nothing.
               (let ((items (exhub-fim--merge-word-candidates items word-items)))
                 (when items
                   (with-current-buffer current-buffer
                     (unless (exhub-fim--cursor-moved-p)
                       (funcall present-function items)))))))))

;;;###autoload
(defun exhub-fim-next-suggestion ()
  "Cycle to next suggestion.
Moves the dropdown selection when the menu is displayed."
  (interactive)
  (cond
   ((exhub-fim-menu-visible-p)
    (exhub-fim-menu-select-next))
   ((and exhub-fim--current-suggestions exhub-fim--current-overlay)
    (exhub-fim--display-suggestion
     exhub-fim--current-suggestions
     (mod (1+ exhub-fim--current-suggestion-index)
          (length exhub-fim--current-suggestions))))
   (t (exhub-fim-show-suggestion))))

;;;###autoload
(defun exhub-fim-previous-suggestion ()
  "Cycle to previous suggestion.
Moves the dropdown selection when the menu is displayed."
  (interactive)
  (cond
   ((exhub-fim-menu-visible-p)
    (exhub-fim-menu-select-previous))
   ((and exhub-fim--current-suggestions exhub-fim--current-overlay)
    (exhub-fim--display-suggestion
     exhub-fim--current-suggestions
     (mod (1- exhub-fim--current-suggestion-index)
          (length exhub-fim--current-suggestions))))
   (t (exhub-fim-show-suggestion))))

;;;###autoload
(defun exhub-fim-show-suggestion ()
  "Show a code suggestion at point.
Candidates are presented according to `exhub-fim-menu-display-function'."
  (interactive)
  (exhub-fim--request #'exhub-fim--present-suggestions))

;;;###autoload
(defun exhub-fim-complete ()
  "Request completions and pick one from a dropdown menu at point.
Falls back to the minibuffer when a child frame cannot be displayed, and
to inline ghost text when another completion popup is already up."
  (interactive)
  (exhub-fim--request
   (if (and (exhub-fim-menu-can-display-p) (not (exhub-fim--other-completion-ui-p)))
       (lambda (items) (exhub-fim--present-suggestions items 'dropdown))
     (lambda (items) (exhub-fim--present-suggestions items 'minibuffer)))))

(defun exhub-fim--log (message &optional message-p)
  "Log exhub-fim messages into `exhub-fim-buffer-name'.
Also print the MESSAGE when MESSAGE-P is t."
  (with-current-buffer (get-buffer-create exhub-fim-buffer-name)
    (goto-char (point-max))
    (insert (format "%s %s\n" message (format-time-string "%Y-%02m-%02d %02H:%02M:%02S")))
    (when message-p
      (message "%s" message))))

(defun exhub-fim--add-tab-comment ()
  "Add comment string for tab use into the prompt."
  (if-let* ((language-p (derived-mode-p 'prog-mode 'text-mode 'conf-mode))
            (commentstring (format "%s %%s%s"
                                   (or (replace-regexp-in-string "^%" "%%" comment-start) "#")
                                   (or comment-end ""))))
      (if indent-tabs-mode
          (format commentstring "indentation: use \t for a tab")
        (format commentstring (format "indentation: use %d spaces for a tab" tab-width)))
    ""))

(defun exhub-fim--add-language-comment ()
  "Add comment string for language use into the prompt."
  (if-let* ((language-p (derived-mode-p 'prog-mode 'text-mode 'conf-mode))
            (mode (symbol-name major-mode))
            (mode (replace-regexp-in-string "-ts-mode" "" mode))
            (mode (replace-regexp-in-string "-mode" "" mode))
            (commentstring (format "%s %%s%s"
                                   (or (replace-regexp-in-string "^%" "%%" comment-start) "#")
                                   (or comment-end ""))))
      (format commentstring (concat "language: " mode))
    ""))

(defun exhub-fim--add-single-line-entry (data)
  "Add single line entry into the DATA.
Only multi line items get the extra entry: duplicating a single line item
would drop its text properties, which is how a word candidate keeps its
`exhub-fim-word' label, and the duplicate is dropped by the caller anyway."
  (cl-loop
   for item in data
   when (stringp item)
   append (if (string-match-p "\n" item)
              (list (car (split-string item "\n"))
                    item)
            (list item))))

(defun exhub-fim--remove-spaces (items)
  "Trim trailing whitespace of each item in ITEMS.
Leading whitespace is kept: a candidate that starts on a new line keeps its
newline and indentation, otherwise accepting it would glue the text onto the
current line.  Items that hold nothing but whitespace are dropped."
  (seq-filter #'identity
              (mapcar (lambda (x)
                        (when (and (stringp x) (not (string-blank-p x)))
                          ;; Emacs uses \\' to match the end of the string.
                          (replace-regexp-in-string "[ \t\n]+\\'" "" x)))
                      items)))

(defun exhub-fim--comint-prompt-bounds ()
  "Return (INPUT-START . PROMPT-END) for the live comint prompt at point.
In `comint-mode' descendants such as agent-shell buffers the buffer is a
transcript, so only the text typed after the last prompt marker is the
user's input.  Return nil outside `comint-mode' descendants or when point
is not in the last prompt."
  (when (and (derived-mode-p 'comint-mode)
             (bound-and-true-p comint-prompt-regexp))
    (let ((cursor (point))
          (end (point-max)))
      (save-excursion
        (goto-char end)
        (when (re-search-backward comint-prompt-regexp nil t)
          (let ((input-start (match-end 0)))
            (when (<= input-start cursor)
              (cons input-start end))))))))

(defun exhub-fim--get-context ()
  "Get the context for exhub-fim completion."
  (if-let* ((bounds (exhub-fim--comint-prompt-bounds)))
      (let ((input-start (car bounds))
            (end (cdr bounds)))
        `(:before-cursor ,(buffer-substring-no-properties input-start (point))
                         :after-cursor ,(buffer-substring-no-properties (point) end)
                         :language-and-tab ""
                         :prose t
                         :is-incomplete-before nil
                         :is-incomplete-after nil))
    (let* ((point (point))
           (n-chars-before point)
           (point-max (point-max))
           (n-chars-after (- point-max point))
           (before-start (point-min))
           (after-end point-max)
           (is-incomplete-before nil)
           (is-incomplete-after nil))
      ;; Calculate context window boundaries before extracting text
      (when (>= (+ n-chars-before n-chars-after) exhub-fim-context-window)
        (cond ((< n-chars-before (* exhub-fim-context-ratio exhub-fim-context-window))
               ;; If context before cursor does not exceed context-window,
               ;; only limit after-cursor content
               (setq after-end (+ point (- exhub-fim-context-window n-chars-before))
                     is-incomplete-after t))
              ((< n-chars-after (* (- 1 exhub-fim-context-ratio) exhub-fim-context-window))
               ;; If context after cursor does not exceed context-window,
               ;; limit before-cursor content
               (setq before-start (- point (- exhub-fim-context-window n-chars-after))
                     is-incomplete-before t))
              (t
               ;; At middle of file, use ratio to determine both boundaries
               (setq is-incomplete-before t
                     is-incomplete-after t
                     after-end (+ point (floor (* exhub-fim-context-window (- 1 exhub-fim-context-ratio))))
                     before-start (+ (point-min)
                                     (max 0 (- n-chars-before
                                               (floor (* exhub-fim-context-window exhub-fim-context-ratio)))))))))
      `(:before-cursor ,(buffer-substring-no-properties before-start point)
                       :after-cursor ,(buffer-substring-no-properties point after-end)
                       :language-and-tab ,(format "%s\n%s" (exhub-fim--add-language-comment) (exhub-fim--add-tab-comment))
                       :is-incomplete-before ,is-incomplete-before
                       :is-incomplete-after ,is-incomplete-after))))

(defun exhub-fim--make-chat-llm-shot (context options)
  "Build the final chat input for chat llm.
CONTEXT is read from current buffer content.
OPTIONS should be the provider options plist."
  (let* ((chat-input (copy-tree (plist-get options :chat-input)))
         (template (exhub-fim--eval-value (plist-get chat-input :template)))
         (parts nil))
    ;; Remove template from options to avoid infinite recursion
    (setq chat-input (plist-put chat-input :template nil))
    ;; Use cl-loop for better control flow
    (cl-loop with last-pos = 0
             for match = (string-match "{{{\\(.+?\\)}}}" template last-pos)
             until (not match)
             for start-pos = (match-beginning 0)
             for end-pos = (match-end 0)
             for key = (match-string 1 template)
             do
             ;; Add text before placeholder
             (when (> start-pos last-pos)
               (push (substring template last-pos start-pos) parts))
             ;; Get and add replacement value
             (when-let* ((repl-fn (plist-get chat-input (intern key)))
                         (value (funcall repl-fn context)))
               (push value parts))
             (setq last-pos end-pos)
             finally
             ;; Add remaining text after last match
             (push (substring template last-pos) parts))
    ;; Join parts in reverse order
    (apply #'concat (nreverse parts))))

(defconst exhub-fim--context-filter-min-length 3
  "Minimum length of an after-cursor line used to filter candidates.")

(defconst exhub-fim--context-filter-substring-min-length 8
  "Minimum sequence length for a match that is not at the start of a line.")

(defun exhub-fim--make-context-filter-sequence (context len)
  "Create a filtering string from the first non-empty line of CONTEXT.
The line is trimmed and limited to LEN characters.  Returns \"\" when no
usable line exists."
  (if-let* ((is-string (stringp context))
            (is-positive (> len 0))
            (line (seq-find (lambda (x) (not (string-blank-p x)))
                            (split-string context "\n")))
            (line (string-trim line))
            (line (substring line 0 (min len (length line))))
            (should-filter (>= (length line)
                               exhub-fim--context-filter-min-length)))
      line
    ""))

(defun exhub-fim--filter-text (text sequence)
  "Remove the SEQUENCE and the rest of TEXT from its first matching line.
A line-anchored match (optional indentation before SEQUENCE) always
counts, so duplicated closing lines are dropped even for short sequences
like \"end\"; a match inside a line only counts when SEQUENCE is at least
`exhub-fim--context-filter-substring-min-length' characters long, which
keeps short tokens from matching inside identifiers such as \"append\"."
  (cond
   ((or (null sequence) (null text)) text)
   ((equal sequence "") text)
   (t
    (let* ((quoted (regexp-quote sequence))
           (line-start (string-match (concat "\\(?:^\\|\n\\)[ \t]*" quoted) text)))
      (cond
       (line-start
        (substring text 0 line-start))
       ((>= (length sequence) exhub-fim--context-filter-substring-min-length)
        (let ((start (string-match-p quoted text)))
          (if start (substring text 0 start) text)))
       (t text))))))

(defun exhub-fim--filter-sequence-in-items (items sequence)
  "For each item in ITEMS, apply `exhub-fim--filter-text' with SEQUENCE."
  (mapcar (lambda (x) (exhub-fim--filter-text x sequence))
          items))

(defun exhub-fim--filter-context-sequence-in-items (items context)
  "Apply the filter sequence in each item in ITEMS.
The filter sequence is obtained from CONTEXT."
  (exhub-fim--filter-sequence-in-items
   items (exhub-fim--make-context-filter-sequence
          (plist-get context :after-cursor)
          exhub-fim-after-cursor-filter-length)))

(defun exhub-fim--stream-decode (response get-text-fn)
  "Decode the RESPONSE using GET-TEXT-FN."
  (setq response (split-string response "[\r]?\n"))
  (let (result)
    (dolist (line response)
      (if-let* ((json (ignore-errors
                        (json-parse-string
                         (replace-regexp-in-string "^data: " "" line)
                         :object-type 'plist :array-type 'list)))
                (text (ignore-errors
                        (funcall get-text-fn json))))
          (when (and (stringp text)
                     (not (equal text "")))
            (push text result))))
    (setq result (apply #'concat (nreverse result)))
    (if (equal result "")
        (progn (exhub-fim--log (format "Exhub-fim returns no text for streaming: %s" response))
               nil)
      result)))

(defmacro exhub-fim--make-process-stream-filter (response)
  "Store the data into RESPONSE which should hold a plain list."
  (declare (debug (gv-place)))
  `(lambda (proc text)
     (funcall #'internal-default-process-filter proc text)
     ;; (setq ,response (append ,response (list text)))
     (push text ,response)))

(defun exhub-fim--stream-decode-raw (response get-text-fn)
  "Decode the raw stream used by exhub-fim.

RESPONSE will be stored in the temp variable create by
`exhub-fim--make-process-stream-filter' parsed by GET-TEXT-FN."
  (when-let* ((response (nreverse response))
              (response (apply #'concat response)))
    (exhub-fim--stream-decode response get-text-fn)))

(defun exhub-fim--handle-chat-completion-timeout (context err response get-text-fn name callback)
  "Handle the timeout error for chat completion.
This function will decode and send the partial complete response to
the callback, and log the error.  CONTEXT, ERR, RESPONSE, GET-TEXT-FN,
NAME, CALLBACK are used to deliver partial completion items and log
the errors."
  (if (equal (car (plz-error-curl-error err)) 28)
      (progn
        (exhub-fim--log (format "%s Request timeout" name))
        (when-let* ((result (exhub-fim--stream-decode-raw response get-text-fn))
                    (completion-items (exhub-fim--parse-completion-itmes-default result))
                    (completion-items (exhub-fim--filter-context-sequence-in-items
                                       completion-items
                                       context))
                    (completion-items (exhub-fim--remove-spaces completion-items)))
          (funcall callback completion-items)))
    (exhub-fim--log (format "An error occured when sending request to %s" name))
    (exhub-fim--log err)))

(defmacro exhub-fim--with-temp-response (&rest body)
  "Execute BODY with a temporary response collection.
This macro creates a local variable `--response--' that can be used to
collect process output within the BODY.  It's designed to work in
conjunction with `exhub-fim--make-process-stream-filter'.  The
`--response--' variable is initialized as an empty list and can be
used to accumulate text output from a process.  After execution,
`--response--' will contain the collected responses in reverse order."
  (declare (debug t) (indent 0))
  `(let (--response--) ,@body))

;;;###autoload
(defun exhub-fim-accept-suggestion ()
  "Accept the current suggestion.
The candidate selected in the dropdown wins over the ghost text when the
menu is visible."
  (interactive)
  (when-let* ((suggestion (exhub-fim--current-suggestion)))
    (exhub-fim--cleanup-suggestion)
    ;; Strip the properties a word candidate carries for the menu label.
    (insert (substring-no-properties suggestion))))

;;;###autoload
(defun exhub-fim-dismiss-suggestion ()
  "Dismiss the current suggestion and its dropdown menu."
  (interactive)
  (exhub-fim--cleanup-suggestion)
  (message "Exhub-fim: suggestion dismissed"))

;;;###autoload
(defun exhub-fim-accept-suggestion-line (&optional n)
  "Accept N lines of the current suggestion.
When called interactively with a numeric prefix argument, accept that
many lines.  Without a prefix argument, accept only the first line."
  (interactive "p")
  (when-let* ((suggestion (exhub-fim--current-suggestion))
              (lines (split-string suggestion "\n"))
              (selected-lines (seq-take lines (or n 1))))
    (exhub-fim--cleanup-suggestion)
    (insert (string-join selected-lines "\n"))))

(defun exhub-fim--read-with-completing-read (items)
  "Read one of the completion ITEMS with `completing-read'."
  (completing-read "Complete: " items nil t))

(defun exhub-fim--read-with-consult (items)
  "Read one of the completion ITEMS with `consult--read'."
  (consult--read items
                 :prompt "Complete: "
                 :require-match t
                 :state (consult--insertion-preview (point) (point))))

(defun exhub-fim--complete-in-minibuffer (items)
  "Read one of the completion ITEMS in the minibuffer and insert it.
ITEMS are expected to be normalized, see `exhub-fim--normalize-items'."
  (exhub-fim--cleanup-suggestion t)
  ;; Close the current minibuffer session, if any.
  (when (active-minibuffer-window)
    (abort-recursive-edit))
  (when-let* ((reader (if (require 'consult nil t)
                          #'exhub-fim--read-with-consult
                        #'exhub-fim--read-with-completing-read))
              (selected (funcall reader items)))
    (unless (string-empty-p selected)
      ;; Strip the properties a word candidate carries for the menu label.
      (insert (substring-no-properties selected)))))

;;;###autoload
(defun exhub-fim-complete-with-minibuffer ()
  "Complete using minibuffer interface."
  (interactive)
  (exhub-fim--request (lambda (items)
                        (exhub-fim--present-suggestions items 'minibuffer))))

(defun exhub-fim--get-api-key (api-key)
  "Get the api-key from API-KEY.
API-KEY can be a string (as an environment variable) or a function.
Return nil if not exists or is an empty string."
  (let ((key (if (stringp api-key)
                 (getenv api-key)
               (when (functionp api-key)
                 (funcall api-key)))))
    (when (or (null key)
              (string-empty-p key))
      (exhub-fim--log
       (if (stringp api-key)
           (format "%s is not a valid environment variable.
If using ollama you can just set it to 'TERM'." api-key)
         "The api-key function returns nil or returns an empty string")))
    (and (not (equal key "")) key)))


(defun exhub-fim--codestral-available-p ()
  "Check if codestral if available."
  (exhub-fim--get-api-key (plist-get exhub-fim-codestral-options :api-key)))

(defun exhub-fim--openai-available-p ()
  "Check if openai if available."
  (exhub-fim--get-api-key (plist-get exhub-fim-openai-options :api-key)))

(defun exhub-fim--claude-available-p ()
  "Check if claude is available."
  (exhub-fim--get-api-key (plist-get exhub-fim-claude-options :api-key)))

(defun exhub-fim--openai-compatible-available-p ()
  "Check if the specified openai-compatible service is available."
  (when-let* ((options exhub-fim-openai-compatible-options)
              (env-var (plist-get options :api-key))
              (end-point (plist-get options :end-point))
              (model (plist-get options :model)))
    (exhub-fim--get-api-key env-var)))

(defun exhub-fim--openai-fim-compatible-available-p ()
  "Check if the specified openai-fim-compatible service is available."
  (when-let* ((options exhub-fim-openai-fim-compatible-options)
              (env-var (plist-get options :api-key))
              (name (plist-get options :name))
              (end-point (plist-get options :end-point))
              (model (plist-get options :model)))
    (exhub-fim--get-api-key env-var)))

(defun exhub-fim--moark-available-p ()
  "Return non-nil when MoArk MiniCPM5-2B can be used.

The key is resolved on the ExHub side from the shared Gitee AI / MoArk
secret, so a connected ExHub WebSocket is enough; a `GITEEAI_API_KEY`
environment variable also counts, for parity with the other providers."
  (or (and (fboundp 'exhub-open-connection) (exhub-open-connection))
      (let ((key (getenv "GITEEAI_API_KEY")))
        (and key (not (string-empty-p key))))))

(defun exhub-fim--gemini-available-p ()
  "Check if gemini is available."
  (exhub-fim--get-api-key (plist-get exhub-fim-gemini-options :api-key)))

(defun exhub-fim--parse-completion-itmes-default (items)
  "Parse ITEMS into a list of completion entries."
  (split-string items "<endCompletion>"))

(defun exhub-fim--make-system-prompt (template &optional n-completions)
  "Create system prompt used in chat LLM from TEMPLATE and N-COMPLETIONS."
  (let* ((tmpl (plist-get template :template))
         (tmpl (exhub-fim--eval-value tmpl))
         (n-completions (or n-completions exhub-fim-n-completions 1))
         (n-completions-template (plist-get template :n-completions-template))
         (n-completions-template (exhub-fim--eval-value n-completions-template))
         (n-completions-template (if (stringp n-completions-template)
                                     (format n-completions-template n-completions)
                                   "")))
    (setq tmpl (replace-regexp-in-string "{{{:n-completions-template}}}"
                                         n-completions-template
                                         tmpl)
          tmpl (replace-regexp-in-string
                "{{{\\([^{}]+\\)}}}"
                (lambda (str)
                  (exhub-fim--eval-value (plist-get template (intern (match-string 1 str)))))
                tmpl)
          ;; replace placeholders that are not replaced
          tmpl (replace-regexp-in-string "{{{.*}}}" "" tmpl))))

(defun exhub-fim--openai-fim-complete-base (options get-text-fn context callback)
  "The base function to complete code with openai fim API.
OPTIONS are the provider options.  GET-TEXT-FN are the function to get
the completion items from json.  CONTEXT is to be used to build the
prompt.  CALLBACK is the function to be called when completion items
arrive."
  (let ((total-try (or exhub-fim-n-completions 1))
        (name (plist-get options :name))
        (body (json-serialize
               `(,@(plist-get options :optional)
                 :stream t
                 :model ,(plist-get options :model)
                 :prompt ,(funcall (--> options
                                        (plist-get it :template)
                                        (plist-get it :prompt))
                                   context)
                 ,@(when-let* ((suffix-fn (--> options
                                               (plist-get it :template)
                                               (plist-get it :suffix))))
                     (list :suffix (funcall suffix-fn context))))))
        completion-items)
    (dotimes (_ total-try)
      (exhub-fim--with-temp-response
       (push
        (plz 'post (plist-get options :end-point)
             :headers `(("Content-Type" . "application/json")
                        ("Accept" . "application/json")
                        ("Authorization" . ,(concat "Bearer " (exhub-fim--get-api-key (plist-get options :api-key)))))
             :timeout exhub-fim-request-timeout
             :body body
             :as 'string
             :filter (exhub-fim--make-process-stream-filter --response--)
             :then
             (lambda (json)
               (when-let* ((result (exhub-fim--stream-decode json get-text-fn)))
                 ;; insert the current result into the completion items list
                 (push result completion-items))
               (setq completion-items (exhub-fim--filter-context-sequence-in-items
                                       completion-items
                                       context))
               (setq completion-items (exhub-fim--remove-spaces completion-items))
               (funcall callback completion-items))
             :else
             (lambda (err)
               (if (equal (car (plz-error-curl-error err)) 28)
                   (progn
                     (exhub-fim--log (format "%s Request timeout" name))
                     (when-let* ((result (exhub-fim--stream-decode-raw --response-- get-text-fn)))
                       (push result completion-items)))
                 (exhub-fim--log (format "An error occured when sending request to %s" name))
                 (exhub-fim--log err))
               (setq completion-items
                     (exhub-fim--filter-context-sequence-in-items
                      completion-items
                      context))
               (setq completion-items (exhub-fim--remove-spaces completion-items))
               (funcall callback completion-items)))
        exhub-fim--current-requests)))))

(defun exhub-fim--codestral-complete (context callback)
  "Complete code with codestral via the ExHub Elixir backend.
CONTEXT and CALLBACK follow the exhub-fim complete-fn contract.  The HTTP
request runs asynchronously on the ExHub server instead of blocking Emacs."
  (exhub-fim--exhub-complete
   'codestral context callback
   (list :model (plist-get exhub-fim-codestral-options :model)
         :endpoint (plist-get exhub-fim-codestral-options :end-point))))

(defun exhub-fim--openai-fim-compatible-complete (context callback)
  "Complete code with the OpenAI-FIM-compatible provider via ExHub.
CONTEXT and CALLBACK follow the exhub-fim complete-fn contract.  The HTTP
request runs asynchronously on the ExHub server instead of blocking Emacs."
  (exhub-fim--exhub-complete
   'openai-fim-compatible context callback
   (list :model (plist-get exhub-fim-openai-fim-compatible-options :model)
         :endpoint (plist-get exhub-fim-openai-fim-compatible-options :end-point))))

(defun exhub-fim--moark-complete (context callback)
  "Complete code with MoArk MiniCPM5-2B via the ExHub Elixir backend.
CONTEXT and CALLBACK follow the exhub-fim complete-fn contract.  The request
is a chat-style completion, see `exhub-fim-moark-options`."
  (exhub-fim--exhub-complete
   'moark context callback
   (list :model (plist-get exhub-fim-moark-options :model)
         :endpoint (plist-get exhub-fim-moark-options :end-point)
         :style (plist-get exhub-fim-moark-options :style))))

;; ===========================================================================
;; ExHub asynchronous backend (FIM providers routed through Elixir)
;;
;; The moark, codestral and openai-fim-compatible providers no longer fire
;; `plz` HTTP requests from Emacs.  Instead a command is sent over the ExHub
;; WebSocket; `Exhub.Fim.Server` runs the requests concurrently and pushes
;; results back, which arrive here as elisp forms evaluated by `exhub-eval`:
;;
;;   (exhub-fim-async-items REQUEST-ID '(item1 item2 ...))   ; list quoted for eval
;;   (exhub-fim-async-done REQUEST-ID)
;;   (exhub-fim-async-error REQUEST-ID "message")
;; ===========================================================================

(defvar exhub-fim--exhub-request-seq 0
  "Monotonic counter for ExHub async completion request ids.")

(defvar exhub-fim--exhub-requests nil
  "Alist of in-flight ExHub completions.
Each entry is (REQUEST-ID BUFFER CALLBACK ITEMS CONTEXT).  REQUEST-ID is an
integer, BUFFER is the buffer the completion was requested from, CALLBACK is
the completion callback, ITEMS accumulate results, and CONTEXT is the request
context used for after-cursor filtering.")

(defun exhub-fim--exhub-next-request-id ()
  "Return the next monotonic request id for ExHub completions."
  (cl-incf exhub-fim--exhub-request-seq))

(defun exhub-fim--exhub-send-complete (request-id provider context opts)
  "Send a FIM completion request to the ExHub backend.
REQUEST-ID, PROVIDER, CONTEXT and OPTS are sent over the WebSocket; the Elixir
`Exhub.Fim.Server` executes the HTTP request asynchronously."
  (exhub-call
   "exhub-fim" "complete" request-id provider
   (list :before-cursor (plist-get context :before-cursor)
         :after-cursor (plist-get context :after-cursor)
         :language-and-tab (plist-get context :language-and-tab)
         :prose (plist-get context :prose)
         :is-incomplete-before (plist-get context :is-incomplete-before)
         :is-incomplete-after (plist-get context :is-incomplete-after))
   opts))

(defun exhub-fim--exhub-complete (provider context callback &optional options)
  "Request FIM completion from PROVIDER via the ExHub Elixir backend.
CONTEXT and CALLBACK follow the exhub-fim complete-fn contract.  OPTIONS is a
plist of provider overrides (:model, :endpoint, :api-key, :style, :n).  When
the ExHub
WebSocket is not connected, CALLBACK is invoked with nil."
  (if (exhub-open-connection)
      (let* ((request-id (exhub-fim--exhub-next-request-id))
             (buffer (current-buffer))
             (opts (append (list :n (or (plist-get options :n) exhub-fim-n-completions))
                           options)))
        (push (list request-id buffer callback nil context) exhub-fim--exhub-requests)
        (exhub-fim--exhub-send-complete request-id provider context opts))
    (exhub-fim--log "[ExHub FIM] WebSocket not connected; skipped async completion" t)
    (funcall callback nil)))

(defun exhub-fim-async-items (request-id items)
  "Deliver completion ITEMS for REQUEST-ID reported by the ExHub backend.
Appends to the request's accumulated items, applies the standard context
filtering, and invokes the registered callback in its original buffer so the
overlay updates progressively as each concurrent request completes."
  (when-let* ((entry (assq request-id exhub-fim--exhub-requests))
              (buffer (nth 1 entry))
              (callback (nth 2 entry))
              (context (nth 4 entry)))
    (setf (nth 3 entry) (append (nth 3 entry) items))
    (let* ((prepared (exhub-fim--remove-spaces
                      (exhub-fim--filter-context-sequence-in-items
                       (nth 3 entry) context)))
           (prepared (-distinct prepared)))
      (with-current-buffer buffer
        (funcall callback prepared)))))

(defun exhub-fim-async-done (request-id)
  "Release the in-flight registration for REQUEST-ID."
  (setq exhub-fim--exhub-requests
        (cl-remove request-id exhub-fim--exhub-requests :key #'car)))

(defun exhub-fim-async-error (request-id message)
  "Log an error MESSAGE for REQUEST-ID reported by the ExHub backend."
  (exhub-fim--log (format "ExHub FIM error (request %s): %s" request-id message))
  (exhub-fim-async-done request-id))

(defun exhub-fim--exhub-cancel-requests ()
  "Cancel in-flight ExHub completions initiated from the current buffer."
  (let ((keep nil))
    (dolist (entry exhub-fim--exhub-requests)
      (if (eq (nth 1 entry) (current-buffer))
          (exhub-call "exhub-fim" "cancel" (car entry))
        (push entry keep)))
    (setq exhub-fim--exhub-requests (nreverse keep))))

(defun exhub-fim--openai-fim-get-text-fn (json)
  "Function to get the completion from a JSON object for openai-fim compatible."
  (--> json
       (plist-get it :choices)
       car
       (plist-get it :text)))

(defun exhub-fim--openai-get-text-fn (json)
  "Function to get the completion from a JSON object for openai compatible service."
  (--> json
       (plist-get it :choices)
       car
       (plist-get it :delta)
       (plist-get it :content)))

(defun exhub-fim--openai-complete-base (options context callback)
  "The base function to complete code with openai API.
OPTIONS are the provider options.  the completion items from json.
CONTEXT is to be used to build the prompt.  CALLBACK is the function
to be called when completion items arrive."
  (exhub-fim--with-temp-response
   (push
    (plz 'post (plist-get options :end-point)
         :headers
         `(("Content-Type" . "application/json")
           ("Accept" . "application/json")
           ("Authorization" . ,(concat "Bearer " (exhub-fim--get-api-key (plist-get options :api-key)))))
         :timeout exhub-fim-request-timeout
         :body
         (json-serialize
          `(,@(plist-get options :optional)
            :stream t
            :model ,(plist-get options :model)
            :messages ,(vconcat
                        `((:role "system"
                                 :content ,(exhub-fim--make-system-prompt (plist-get options :system)))
                          ,@(exhub-fim--eval-value (plist-get options :fewshots))
                          (:role "user"
                                 :content ,(exhub-fim--make-chat-llm-shot context options))))))
         :as 'string
         :filter (exhub-fim--make-process-stream-filter --response--)
         :then
         (lambda (json)
           (when-let* ((result (exhub-fim--stream-decode json #'exhub-fim--openai-get-text-fn))
                       (completion-items (exhub-fim--parse-completion-itmes-default result))
                       (completion-items (exhub-fim--filter-context-sequence-in-items
                                          completion-items
                                          context))
                       (completion-items (exhub-fim--remove-spaces completion-items)))
             ;; insert the current result into the completion items list
             (funcall callback completion-items)))
         :else
         (lambda (err)
           (exhub-fim--handle-chat-completion-timeout
            context err --response-- #'exhub-fim--openai-get-text-fn "OpenAI" callback)))
    exhub-fim--current-requests)))

(defun exhub-fim--openai-complete (context callback)
  "Complete code with OpenAI.
CONTEXT and CALLBACK will be passed to the base function."
  (exhub-fim--openai-complete-base
   (--> (copy-tree exhub-fim-openai-options)
        (plist-put it :end-point "https://api.openai.com/v1/chat/completions"))
   context callback))

(defun exhub-fim--openai-compatible-complete (context callback)
  "Complete code with OpenAI compatible service.
CONTEXT and CALLBACK will be passed to the base function."
  (exhub-fim--openai-complete-base
   (copy-tree exhub-fim-openai-compatible-options) context callback))

(defun exhub-fim--claude-get-text-fn (json)
  "Function to get the completion from a JSON object for claude."
  (--> json
       (plist-get it :delta)
       (plist-get it :text)))

(defun exhub-fim--claude-complete (context callback)
  "Complete code with Claude.
CONTEXT is to be used to build the prompt.  CALLBACK is the function
to be called when completion items arrive."
  (exhub-fim--with-temp-response
   (push
    (plz 'post "https://api.anthropic.com/v1/messages"
         :headers `(("Content-Type" . "application/json")
                    ("Accept" . "application/json")
                    ("x-api-key" . ,(exhub-fim--get-api-key (plist-get exhub-fim-claude-options :api-key)))
                    ("anthropic-version" . "2023-06-01"))
         :timeout exhub-fim-request-timeout
         :body
         (json-serialize
          (let ((options (copy-tree exhub-fim-claude-options)))
            `(,@(plist-get options :optional)
              :stream t
              :model ,(plist-get options :model)
              :system ,(exhub-fim--make-system-prompt (plist-get options :system))
              :max_tokens ,(plist-get options :max_tokens)
              :messages ,(vconcat
                          `(,@(exhub-fim--eval-value (plist-get options :fewshots))
                            (:role "user"
                                   :content ,(exhub-fim--make-chat-llm-shot context exhub-fim-claude-options)))))))
         :as 'string
         :filter (exhub-fim--make-process-stream-filter --response--)
         :then
         (lambda (json)
           (when-let* ((result (exhub-fim--stream-decode json #'exhub-fim--claude-get-text-fn))
                       (completion-items (exhub-fim--parse-completion-itmes-default result))
                       (completion-items (exhub-fim--filter-context-sequence-in-items
                                          completion-items
                                          context))
                       (completion-items (exhub-fim--remove-spaces completion-items)))
             ;; insert the current result into the completion items list
             (funcall callback completion-items)))
         :else
         (lambda (err)
           (exhub-fim--handle-chat-completion-timeout
            context err --response-- #'exhub-fim--claude-get-text-fn "Claude" callback)))
    exhub-fim--current-requests)))

(defun exhub-fim--transform-openai-chat-to-gemini-chat (chat)
  "Convert OpenAI-format chat to Gemini format.
CHAT is a list of plists with :role and :content keys"
  (let (new-chat)
    (dolist (message chat)
      (let ((gemini-message
             (pcase (plist-get message :role)
               ("user"
                `(:role "user" :parts [(:text ,(plist-get message :content))]))
               ("assistant"
                `(:role "model" :parts [(:text ,(plist-get message :content))]))
               (_ nil))))
        (when gemini-message
          (push gemini-message new-chat))))
    (nreverse new-chat)))

(defun exhub-fim--gemini-get-text-fn (json)
  "Function to get the completion from a JSON object for gemini."
  (--> json
       (plist-get it :candidates)
       car
       (plist-get it :content)
       (plist-get it :parts)
       car
       (plist-get it :text)))

(defun exhub-fim--gemini-complete (context callback)
  "Complete code with gemini.
CONTEXT is to be used to build the prompt.  CALLBACK is the function
to be called when completion items arrive."
  (exhub-fim--with-temp-response
   (push
    (plz 'post (format "https://generativelanguage.googleapis.com/v1beta/models/%s:streamGenerateContent?alt=sse&key=%s"
                       (plist-get exhub-fim-gemini-options :model)
                       (exhub-fim--get-api-key (plist-get exhub-fim-gemini-options :api-key)))
         :headers `(("Content-Type" . "application/json")
                    ("Accept" . "application/json"))
         :timeout exhub-fim-request-timeout
         :body
         (json-serialize
          (let* ((options (copy-tree exhub-fim-gemini-options))
                 (fewshots (exhub-fim--eval-value (plist-get options :fewshots)))
                 (fewshots (mapcar
                            (lambda (shot)
                              `(:role
                                ,(if (equal (plist-get shot :role) "user") "user" "model")
                                :parts
                                [(:text ,(plist-get shot :content))]))
                            fewshots)))
            `(,@(plist-get options :optional)
              :system_instruction (:parts (:text ,(exhub-fim--make-system-prompt (plist-get options :system))))
              :contents ,(vconcat
                          `(,@fewshots
                            (:role "user"
                                   :parts [(:text ,(exhub-fim--make-chat-llm-shot context exhub-fim-gemini-options))]))))))
         :as 'string
         :filter (exhub-fim--make-process-stream-filter --response--)
         :then
         (lambda (json)
           (when-let* ((result (exhub-fim--stream-decode json #'exhub-fim--gemini-get-text-fn))
                       (completion-items (exhub-fim--parse-completion-itmes-default result))
                       (completion-items (exhub-fim--filter-context-sequence-in-items
                                          completion-items
                                          context))
                       (completion-items (exhub-fim--remove-spaces completion-items)))
             (funcall callback completion-items)))
         :else
         (lambda (err)
           (exhub-fim--handle-chat-completion-timeout
            context err --response-- #'exhub-fim--gemini-get-text-fn "Gemini" callback)))
    exhub-fim--current-requests)))


(defun exhub-fim--setup-auto-suggestion ()
  "Setup auto-suggestion with `post-command-hook'."
  (add-hook 'post-command-hook #'exhub-fim--maybe-show-suggestion nil t))

(defun exhub-fim--is-minuet-command ()
  "Return t if current command is a exhub-fim command."
  (and this-command
       (symbolp this-command)
       (string-match-p "^exhub-fim" (symbol-name this-command))))

(defun exhub-fim--is-not-on-throttle ()
  "Return t if current time since last time is larger than the throttle delay."
  (or (null exhub-fim--last-auto-suggestion-time)
      (> (float-time (time-since exhub-fim--last-auto-suggestion-time))
         exhub-fim-auto-suggestion-throttle-delay)))

(defun exhub-fim--maybe-show-suggestion ()
  "Show suggestion with debouncing and throttling."
  (when (and (exhub-fim--is-not-on-throttle)
             (not (exhub-fim--is-minuet-command)))
    (when exhub-fim--debounce-timer
      (cancel-timer exhub-fim--debounce-timer))
    (setq exhub-fim--debounce-timer
          (let ((buffer (current-buffer)))
            (run-with-idle-timer
             exhub-fim-auto-suggestion-debounce-delay nil
             (lambda ()
               (when (and (eq buffer (current-buffer))
                          (or (null exhub-fim--auto-last-point)
                              (not (eq exhub-fim--auto-last-point (point))))
                          (not (run-hook-with-args-until-success 'exhub-fim-auto-suggestion-block-functions)))
                 (setq exhub-fim--last-auto-suggestion-time (current-time)
                       exhub-fim--auto-last-point (point))
                 (exhub-fim-show-suggestion))))))))

(defun exhub-fim--default-fim-prompt-function (ctx)
  "Default function to generate prompt for FIM completions from CTX."
  (format "%s\n%s"
          (plist-get ctx :language-and-tab)
          (plist-get ctx :before-cursor)))

(defun exhub-fim--default-fim-suffix-function (ctx)
  "Default function to generate suffix for FIM completions from CTX."
  (plist-get ctx :after-cursor))

(defun exhub-fim--default-chat-input-language-and-tab-function (ctx)
  "Default function to get language and tab style from CTX."
  (plist-get ctx :language-and-tab))

(defun exhub-fim--default-chat-input-before-cursor-function (ctx)
  "Default function to get before cursor from CTX.
If context is incomplete, remove first line to avoid partial code."
  (let ((text (plist-get ctx :before-cursor))
        (incomplete (plist-get ctx :is-incomplete-before)))
    (when incomplete
      (setq text (replace-regexp-in-string "\\`.*\n" "" text)))
    text))

(defun exhub-fim--default-chat-input-after-cursor-function (ctx)
  "Default function to get after cursor from CTX.
If context is incomplete, remove last line to avoid partial code."
  (let ((text (plist-get ctx :after-cursor))
        (incomplete (plist-get ctx :is-incomplete-after)))
    (when incomplete
      (setq text (replace-regexp-in-string "\n.*\\'" "" text)))
    text))

(defun exhub-fim--cleanup-auto-suggestion ()
  "Clean up auto-suggestion timers and hooks."
  (remove-hook 'post-command-hook #'exhub-fim--maybe-show-suggestion t)
  (when exhub-fim--debounce-timer
    (cancel-timer exhub-fim--debounce-timer)
    (setq exhub-fim--debounce-timer nil))
  (setq exhub-fim--auto-last-point nil))

;;;###autoload
(define-minor-mode exhub-fim-auto-suggestion-mode
  "Toggle automatic code suggestions.
When enabled, Exhub-fim will automatically show suggestions while you type."
  :init-value nil
  :lighter " Exhub-fim"
  (if exhub-fim-auto-suggestion-mode
      (exhub-fim--setup-auto-suggestion)
    (exhub-fim--cleanup-auto-suggestion)))

(defvar exhub-fim-active-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-b t") #'exhub-fim-complete-with-minibuffer)
    map)
  "Keymap used when `exhub-fim-active-mode' is enabled.")

(define-minor-mode exhub-fim-active-mode
  "Activated when there is an active suggestion in exhub-fim."
  :init-value nil
  :keymap exhub-fim-active-mode-map)

;; The dropdown reports what it selects and when it is accepted or
;; dismissed; this buffer keeps the ghost preview and the insertion in sync
;; with it.
(add-hook 'exhub-fim-menu-selection-hook #'exhub-fim--update-menu-preview)
(add-hook 'exhub-fim-menu-accept-hook #'exhub-fim-accept-suggestion)
(add-hook 'exhub-fim-menu-cancel-hook #'exhub-fim--cleanup-suggestion)

;;;###autoload
(defun exhub-fim-configure-provider ()
  "Configure a exhub-fim provider interactively.
This command offers an interactive approach to configuring provider
settings, as an alternative to manual configuration via `setq' and
`plist-put'.  When selecting either `openai-compatible' or
`openai-fim-compatible' providers, users will be prompted to specify
their endpoint and API key."
  (interactive)
  (let* ((providers '(("MoArk MiniCPM5-2B" . moark)
                      ("OpenAI" . openai)
                      ("Claude" . claude)
                      ("Codestral" . codestral)
                      ("OpenAI Compatible" . openai-compatible)
                      ("OpenAI FIM Compatible" . openai-fim-compatible)
                      ("Gemini" . gemini)))
         (provider-name (completing-read "Select provider: " providers nil t))
         (provider (alist-get provider-name providers nil nil #'equal))
         (options-sym (intern (format "exhub-fim-%s-options" provider)))
         (options (symbol-value options-sym))
         (current-model (plist-get options :model))
         (model (read-string "Model: " (or current-model ""))))

    (plist-put options :model model)

    ;; For OpenAI compatible providers, also configure endpoint and API key
    (when (memq provider '(openai-compatible openai-fim-compatible))
      (let* ((current-endpoint (plist-get options :end-point))
             (current-api-key (plist-get options :api-key))
             (endpoint (read-string "Endpoint URL: " (or current-endpoint "")))
             (api-key (read-string "API Key Environment Variable or Function: "
                                   (cond ((stringp current-api-key) current-api-key)
                                         ((symbolp current-api-key) (symbol-name current-api-key))
                                         (t ""))))
             ;; If the user enters nothing via `read-string`, retain the current API key.
             (final-api-key (cond ((equal "" api-key) current-api-key)
                                  ((functionp (intern-soft api-key)) (intern-soft api-key))
                                  (t api-key))))
        (plist-put options :end-point endpoint)
        (plist-put options :api-key final-api-key)))

    (setq exhub-fim-provider provider)
    (message "Exhub-fim provider configured to %s with model %s" provider-name model)))

(provide 'exhub-fim)
;;; exhub-fim.el ends here
