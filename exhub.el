;;; exhub.el --- Exhub (Elixir Plugin for Emacs)  -*- lexical-binding:t; -*-

;; Copyright (C) 2023 EdmondFrank

;; Author: Edmond Frank <EdmondFrank>
;; Version: 0.1
;; Package-Requires: ((websocket "1.10"))
;; Keywords: websocket elixir
;; URL: https://github.com/edmondfrank/exhub.el

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; This package provides a client for connecting to the Exhub Elixir WebSocket server.

;;; Code:

(require 'json)
(require 'websocket)


(defvar exhub-endpoint "ws://localhost:9069/exhub"
  "Endpoint of exhub elixir application.")

(defvar exhub--websocket nil
  "Websocket connection to Exhub.")

(defvar exhub--ping-timer nil
  "Timer for sending ping messages to the WebSocket.")

(defvar exhub--reconnect-timer nil
  "Pending timer that reconnects the WebSocket after an unexpected close.")

(defvar exhub--suppress-auto-reconnect nil
  "Non-nil while an intentional close/reconnect owns the WebSocket.")

(defvar exhub--connecting nil
  "Non-nil while `exhub-start' is inside its connect/retry loop.")

(defvar exhub--elixir-process nil
  "Elixir process.")

(defcustom exhub-backend-path (expand-file-name "_build/prod/rel/exhub/bin/exhub"
                                                (if load-file-name
                                                    (file-name-directory load-file-name)
                                                  default-directory))
  "The Exhub backend used to run exhub."
  :type 'string)

(defcustom exhub-mix-env "prod"
  "The MIX_ENV environment variable for the Elixir application."
  :type 'string)

(defcustom exhub-secret-vault-password nil
  "The SECRET_VAULT_PASSWORD environment variable for SecretVault.
If nil or empty, the environment variable will not be set."
  :type '(choice (const :tag "Not set" nil) string))

(defcustom exhub-restart-delay 5
  "Seconds to wait after starting the Elixir process before connecting WebSocket.
This allows the server time to bind the port and initialize."
  :type 'integer)

(defcustom exhub-max-retries 5
  "Maximum number of connection attempts when starting the WebSocket."
  :type 'integer)

(defcustom exhub-reconnect-delay 2
  "Seconds to wait before reconnecting after an unexpected WebSocket close.
Set to nil to leave the connection down until `exhub-restart-websocket'."
  :type '(choice (const :tag "Disabled" nil) integer))

(defun exhub--close-connection ()
  "Close `exhub--websocket' (if any) without triggering an auto-reconnect.
`exhub--websocket' is cleared before the close, so the `:on-close' callback
sees a socket this code no longer owns and stays quiet."
  (exhub--stop-ping-timer)
  (when exhub--websocket
    (let ((websocket exhub--websocket))
      (setq exhub--websocket nil)
      (ignore-errors
        (when (websocket-openp websocket)
          (websocket-close websocket))))))

(defun exhub--cancel-reconnect-timer ()
  "Cancel a pending auto-reconnect timer, if any."
  (when exhub--reconnect-timer
    (cancel-timer exhub--reconnect-timer)
    (setq exhub--reconnect-timer nil)))

(defun exhub-start ()
  "Start webserver connection to Exhub (Elixir WS server).

Any existing connection is closed first and a connect attempt already in
progress is not restarted: two live sockets leave an orphan the ping timer
never talks to, and the server closes an idle orphan with `:timeout'."
  (interactive)
  (if exhub--connecting
      (message "[Exhub] Connection attempt already in progress; skipping")
    (let ((exhub--connecting t)
          (retry-count 0)
          (max-retries exhub-max-retries)
          (success nil))
      (exhub--close-connection)
      (while (and (< retry-count max-retries) (not success))
        (condition-case err
            (progn
              (setq exhub--websocket
                    (websocket-open
                     exhub-endpoint
                     :on-message
                     (lambda (_websocket frame)
                       (let ((body (websocket-frame-text frame)))
                         (condition-case err
                             (exhub-eval body)
                           (error
                            (message "Error evaluating WebSocket message: %s" err)))))
                     :on-close (lambda (websocket)
                                 ;; Ignore callbacks from a socket that has
                                 ;; already been replaced by a newer one.
                                 (when (eq websocket exhub--websocket)
                                   (message "websocket closed")
                                   (setq exhub--websocket nil)
                                   (exhub--stop-ping-timer)
                                   (exhub--schedule-reconnect)))))
              (setq success t)
              (exhub--cancel-reconnect-timer)
              (exhub--start-ping-timer))  ; Start the ping timer
          (error
           (let ((wait-time (min 10 (* 2 (expt 2 retry-count)))))  ; Exponential backoff, max 10s
             (message "Attempt %d to connect to Exhub failed: %s (retrying in %ds)"
                      (1+ retry-count) err wait-time)
             (sleep-for wait-time)
             (setq retry-count (1+ retry-count))))))
      (unless success
        (message "Failed to connect to Exhub after %d attempts" max-retries)))))

(defun exhub--schedule-reconnect ()
  "Reconnect the WebSocket after `exhub-reconnect-delay' if it closed unexpectedly.

A close caused by an intentional shutdown (the graceful-restart flow or
`exhub-restart-websocket') is ignored via `exhub--suppress-auto-reconnect',
and a pending timer is reused so repeated close callbacks cannot stack."
  (unless (or exhub--suppress-auto-reconnect
              (null exhub-reconnect-delay)
              exhub--reconnect-timer)
    (setq exhub--reconnect-timer
          (run-at-time exhub-reconnect-delay nil
                       (lambda ()
                         (setq exhub--reconnect-timer nil)
                         (unless (exhub-open-connection)
                           (message "[Exhub] Reconnecting WebSocket after unexpected close...")
                           (exhub-start)))))))

(defun exhub-restart-websocket ()
  "Restart the websocket connection."
  (interactive)
  (when (exhub-open-connection)
    (setq exhub--suppress-auto-reconnect t)
    (websocket-close exhub--websocket)
    (exhub--stop-ping-timer))  ; Stop the ping timer
  (exhub-start)
  (setq exhub--suppress-auto-reconnect nil))

(defun exhub-send (payload)
  "Send a PAYLOAD message to the websocket."
  (interactive "sMessage: ")
  (unless (exhub-open-connection)
    (exhub-start))
  (when (exhub-open-connection)
    (websocket-send-text exhub--websocket payload)))

(defun exhub-call (&rest func-args)
  "Call Exhub function from Emacs."
  (if (exhub-open-connection)
      (websocket-send-text exhub--websocket
                           (json-encode (list "func" func-args)))
    (message "[Exhub] Application has exited.")))

(defun exhub-open-connection ()
  "Check if the websocket connection is open."
  (websocket-openp exhub--websocket))

(defun exhub-eval (string)
  "Evaluate elisp code stored in STRING."
  (eval (car (read-from-string string))))

(defun exhub-send-response (request-id response)
  "Send a RESPONSE back to Elixir for a specific REQUEST-ID.
This is used by the Emacs MCP server to return command results."
  (exhub-send (json-encode (list "emacs_response" request-id response))))

(defun exhub-pong ()
  "A no-operation function that does nothing."
  nil)

(defun exhub--pong ()
  "Send a pong message to the websocket."
  (exhub-send "exhub-pong"))

(defun exhub--ping ()
  "Send a pong message to the websocket."
  (exhub-send "exhub-ping"))

(defun exhub--start-ping-timer ()
  "Start the ping timer to send ping messages to the WebSocket."
  (exhub--stop-ping-timer)
  (when (exhub-open-connection)
    (setq exhub--ping-timer
          (run-with-timer 30 30 'exhub--ping))))

(defun exhub--stop-ping-timer ()
  "Stop the ping timer."
  (when exhub--ping-timer
    (cancel-timer exhub--ping-timer)
    (setq exhub--ping-timer nil)))

(defun exhub--switch-model-callback (response)
  (let* ((json-object-type 'hash-table)
         (json-array-type 'list)
         (json-key-type 'string)
         (llm-names (json-read-from-string response))
         (choices (mapcar (lambda (name) (cons name name)) llm-names)))
    (let ((selected-llm (completing-read "Select a model to switch to: " choices)))
      (exhub-call "exhub-config" "set-model" selected-llm))))

(defun exhub--display-current-model-callback (model-name)
  "Display the current model name in the minibuffer and copy it to the clipboard."
  (message "Current Model: %s" model-name)
  (kill-new model-name))

(defun exhub-switch-model ()
  "Switch the model by calling the Exhub configuration to list available models and prompt the user to select one."
  (interactive)

  ;; Call the Exhub configuration to list available models and handle the callback to prompt the user for selection
  (exhub-call "exhub-config" "switch-model" "exhub--switch-model-callback"))

(defun exhub-model ()
  (interactive)
  ;; Call the Exhub configuration to get the current model name
  (exhub-call "exhub-config" "current-model" "exhub--display-current-model-callback"))

(defun exhub-start-elixir ()
  "Start the Elixir application."
  (interactive)
  ;; Check if the Elixir process is already running
  (unless (and exhub--elixir-process (process-live-p exhub--elixir-process))
    (message "Starting Exhub backend with MIX_ENV=%s" exhub-mix-env)
    ;; Bind process-environment locally so env vars only affect this process
    (let ((process-environment
           (append
            (list (format "MIX_ENV=%s" exhub-mix-env))
            (when (and exhub-secret-vault-password
                       (not (string-empty-p exhub-secret-vault-password)))
              (list (format "SECRET_VAULT_PASSWORD=%s" exhub-secret-vault-password)))
            process-environment)))
      (setq exhub--elixir-process
            (start-process "exhub" "*exhub*" exhub-backend-path "start")))))

(defun exhub-restart-elixir ()
  "Restart the Elixir application."
  (interactive)
  (when exhub--elixir-process
    (when (process-live-p exhub--elixir-process)
      (kill-process exhub--elixir-process)
      (setq exhub--elixir-process nil)))
  (exhub-start-elixir))

(defun exhub-restart ()
  "Restart the websocket connection and the Elixir application.
Waits `exhub-restart-delay' seconds after starting the Elixir process
before attempting to connect the WebSocket."
  (interactive)
  (exhub-restart-elixir)
  (message "[Exhub] Waiting %d seconds for server to start..." exhub-restart-delay)
  (run-with-timer exhub-restart-delay nil
                  (lambda ()
                    (exhub-restart-websocket))))

(defun exhub-reload ()
  "Hot-reload all BEAM modules in the running Exhub server.

Uses two strategies:
1. RPC via the Exhub backend binary (preferred) — calls into the
   running BEAM VM and hot-swaps all modules without restarting
   the server or interrupting in-flight HTTP requests.
2. WebSocket fallback — sends a reload message over the WebSocket
   connection when the RPC binary is unavailable."
  (interactive)
  (message "[Exhub] Triggering hot reload via RPC...")
  (if (file-executable-p exhub-backend-path)
      (let ((buffer (get-buffer-create "*exhub-reload*")))
        (with-current-buffer buffer
          (erase-buffer))
        (let ((proc (start-process "exhub-reload" buffer exhub-backend-path "rpc" "Exhub.HotReload.reload_and_summarize()")))
          (set-process-sentinel proc
                                (lambda (proc _event)
                                  (when (memq (process-status proc) '(exit signal))
                                    (with-current-buffer (process-buffer proc)
                                      (message "%s" (buffer-string))))))))
    (message "[Exhub] Backend not executable, falling back to WebSocket reload")
    (exhub-send "exhub-reload")))

(defun exhub-reload-keys ()
  "Reload all API keys from SecretVault without restarting.

Re-reads secrets from the configured SecretVault and updates the
application environment. This allows key rotation without downtime.

Uses two strategies:
1. RPC via the Exhub backend binary (preferred)
2. WebSocket fallback"
  (interactive)
  (message "[Exhub] Triggering API key reload from SecretVault...")
  (if (file-executable-p exhub-backend-path)
      (let ((buffer (get-buffer-create "*exhub-reload-keys*")))
        (with-current-buffer buffer
          (erase-buffer))
        (let ((proc (start-process "exhub-reload-keys" buffer exhub-backend-path "rpc" "Exhub.Router.Config.reload_from_scr()")))
          (set-process-sentinel proc
                                (lambda (proc _event)
                                  (when (memq (process-status proc) '(exit signal))
                                    (with-current-buffer (process-buffer proc)
                                      (message "%s" (buffer-string))))))))
    (message "[Exhub] Backend not executable, falling back to WebSocket reload")
    (exhub-send "exhub-reload-keys")))

(defun exhub--source-dir ()
  "Derive the Exhub source tree root from `exhub-backend-path'.

The backend binary is expected at:
  <source-root>/_build/<env>/rel/exhub/bin/exhub

So the source root is five directories above the bin/ directory."
  (expand-file-name
   (concat (file-name-directory (expand-file-name exhub-backend-path))
           "../../../../../")))

(defcustom exhub-graceful-restart-delay 3000
  "Default delay in milliseconds before the BEAM VM restarts gracefully.
The WebSocket reconnect is attempted after this delay plus a 5-second
buffer to allow the server to finish starting up."
  :type 'integer)

(defun exhub-release ()
  "Build a new Exhub release and perform a graceful restart.

Steps executed in sequence:
  1. `mix compile'          -- compile changed modules (MIX_ENV=exhub-mix-env)
  2. `mix release --overwrite' -- assemble a new OTP release on disk
  3. Graceful soft restart  -- hot-swap the running VM into the new release

The source tree is derived automatically from `exhub-backend-path'.
Build output is written to the *exhub-release* buffer.  The final
result is displayed in the minibuffer.

The restart step uses `exhub--graceful-restart-internal', so the
WebSocket is automatically reconnected after the VM comes back up."
  (interactive)
  (let* ((source-dir (exhub--source-dir))
         (build-cmd  (format "cd %s && MIX_ENV=%s mix compile && MIX_ENV=%s mix release --overwrite"
                             (shell-quote-argument source-dir)
                             exhub-mix-env
                             exhub-mix-env))
         (buffer (get-buffer-create "*exhub-release*")))
    (with-current-buffer buffer
      (erase-buffer))
    (message "[Exhub] Building release from %s ..." source-dir)
    (let ((proc (start-process-shell-command "exhub-release" buffer build-cmd)))
      (set-process-sentinel
       proc
       (lambda (proc _event)
         (when (memq (process-status proc) '(exit signal))
           (if (= (process-exit-status proc) 0)
               (progn
                 (message "[Exhub] Release built. Scheduling graceful restart...")
                 (exhub--graceful-restart-internal "soft" exhub-graceful-restart-delay))
             (with-current-buffer (process-buffer proc)
               (message "[Exhub] Release build FAILED: %s"
                        (string-trim (buffer-string)))))))))))

(defun exhub--graceful-restart-internal (mode delay-ms)
  "Schedule a graceful BEAM restart via RPC and reconnect the WebSocket.
MODE is \"soft\" (`:init.restart/0') or \"hard\" (`:init.stop/0').
DELAY-MS is the milliseconds the BEAM waits before restarting.

Soft restart: OTP applications are stopped and restarted in-process;
the OS process stays alive.  Only the WebSocket needs to be reconnected.

Hard restart: the VM terminates entirely.  If Emacs owns the OS process
(started via `exhub-start-elixir'), it is restarted before the WebSocket
reconnect.  Otherwise an external supervisor (e.g. systemd) must restart
the process."
  (if (not (file-executable-p exhub-backend-path))
      (message "[Exhub] Backend binary not executable; cannot schedule graceful restart")
    (let* ((rpc-expr (format "Exhub.GracefulRestart.schedule_restart(:%s, %d)" mode delay-ms))
           ;; Reconnect after the BEAM delay + 5 s startup buffer.
           ;; Hard restarts need extra time for the OS process to come back up.
           (reconnect-after (+ (/ delay-ms 1000.0)
                               (if (string= mode "hard") 8 5))))
      (message "[Exhub] Scheduling %s restart in %dms (reconnect in ~%.0fs)..."
               mode delay-ms reconnect-after)
      ;; Close the WebSocket now to avoid spurious close-error messages.
      (when (exhub-open-connection)
        (setq exhub--suppress-auto-reconnect t)
        (websocket-close exhub--websocket)
        (exhub--stop-ping-timer))
      (let ((proc (start-process "exhub-graceful-restart" nil
                                 exhub-backend-path "rpc" rpc-expr)))
        (set-process-sentinel
         proc
         (lambda (_proc _event)
           (run-with-timer reconnect-after nil
                           (lambda ()
                             ;; The restart flow now owns the reconnect attempt.
                             (setq exhub--suppress-auto-reconnect nil)
                             ;; For hard restarts, revive the Emacs-owned OS process if needed.
                             (when (and (string= mode "hard")
                                        exhub--elixir-process
                                        (not (process-live-p exhub--elixir-process)))
                               (message "[Exhub] Restarting Elixir OS process after hard restart...")
                               (exhub-start-elixir)
                               ;; Give the release a moment to bind the port before connecting.
                               (run-with-timer 3 nil
                                               (lambda ()
                                                 (message "[Exhub] Reconnecting WebSocket after hard restart...")
                                                 (exhub-start))))
                             ;; Soft restart: process is already up, just reconnect.
                             (when (string= mode "soft")
                               (message "[Exhub] Reconnecting WebSocket after soft restart...")
                               (exhub-start))))))))))

(defun exhub-graceful-restart ()
  "Gracefully restart the Exhub BEAM VM using a soft restart.

Calls `Exhub.GracefulRestart.schedule_restart(:soft)' via RPC, which
gracefully stops and restarts all OTP applications without terminating
the OS process.  In-flight HTTP requests finish before the restart
begins; downtime is typically under 5 seconds.

The WebSocket connection is automatically re-established once the server
is back up.  The delay before restart is controlled by
`exhub-graceful-restart-delay'.

For a hard restart (VM exit + external supervisor), use
`exhub-graceful-restart-hard'."
  (interactive)
  (exhub--graceful-restart-internal "soft" exhub-graceful-restart-delay))

(defun exhub-graceful-restart-hard ()
  "Hard-restart the Exhub BEAM VM by stopping it entirely.

Calls `Exhub.GracefulRestart.schedule_restart(:hard)' via RPC, which
terminates the VM with `:init.stop/0'.  If Emacs owns the OS process
(started via `exhub-start-elixir'), it is restarted automatically.
Otherwise an external supervisor (e.g. systemd) is expected to bring
the process back up.

The WebSocket connection is re-established after the server is ready.
The delay before shutdown is controlled by `exhub-graceful-restart-delay'.

For a zero-downtime soft restart, use `exhub-graceful-restart'."
  (interactive)
  (exhub--graceful-restart-internal "hard" exhub-graceful-restart-delay))

(provide 'exhub)
;;; exhub.el ends here
