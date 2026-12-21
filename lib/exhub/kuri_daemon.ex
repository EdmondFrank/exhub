defmodule Exhub.KuriDaemon do
  @moduledoc """
  Supervised daemon that auto-starts the `kuri` HTTP server binary via Exile.

  Kuri is a Zig-based browser automation server that manages a Chrome instance
  via CDP and exposes an HTTP API (tabs, navigate, snapshot, action, etc.).
  This GenServer ensures kuri is running whenever Exhub boots, providing the
  browser backend for `kuri-agent` and the BrowserUse MCP tools.

  ## Robustness Features

  - **Deep health checks**: Verifies both HTTP liveness (`/health`) and Chrome/CDP
    functionality (`/tabs` with auth). Detects "zombie" state where kuri is up but
    Chrome is dead.
  - **Auto-recovery**: After 3 consecutive failed deep checks, kills and restarts kuri.
  - **Exponential backoff**: Restart delay grows 5s → 10s → 20s → 40s (cap 60s),
    resets on successful startup.
  - **Proper process management**: Tracks the OS pid via Exile port for clean SIGTERM.

  ## Duplicate Server Prevention

  Before starting a new kuri server, the daemon checks if a server is already
  running on the configured host:port. If a healthy kuri server is detected,
  the daemon will skip starting a new process and use the existing one instead.

  ## Orphaned Chrome Recovery

  Managed Chrome outlives its kuri parent when kuri is SIGKILLed (Exile's kill
  escalation) or crashes hard: the child is reparented to launchd and keeps the
  `~/.kuri/chrome-profile*` SingletonLock. Every later kuri launch then hands
  off to that live Chrome instead of opening its own CDP port, so it fails with
  `ConnectionRefused` while the daemon kill/restart loops forever. Before
  spawning, the daemon reaps Chrome processes bound to kuri's profile directory
  whose parent is gone (`ppid == 1`).

  ## Configuration (application env)

  | Key                 | Default                         | Description                        |
  |---------------------|---------------------------------|------------------------------------|
  | `:kuri_enabled`     | `true`                          | Enable/disable the daemon          |
  | `:kuri_port`        | `18080`                         | HTTP listen port                   |
  | `:kuri_host`        | `"127.0.0.1"`                   | Bind address                       |
  | `:kuri_headless`    | `true`                          | Run Chrome headless (launch mode)   |
  | `:kuri_binary`      | `nil` (auto-detect)             | Explicit path to `kuri` binary     |
  | `:kuri_cdp_url`     | `nil`                           | CDP endpoint to attach to          |
  | `:kuri_launch_chrome` | `false`                       | Let kuri launch its own Chrome     |

  ## Attach mode (default)

  ExHub must never start a Chrome on the user's behalf. Chrome registers one
  `Google Chrome` app instance per bundle id, and a kuri-launched Chrome that
  wins that registration swallows every later `open -a "Google Chrome" <url>`
  into an invisible process — the user sees no window at all.

  So by default kuri runs in **attach mode**: `CDP_URL` points at a browser
  that is already running (defaults to `http://127.0.0.1:9222`) and kuri never
  spawns one. When nothing is listening there, the daemon reports `:degraded`
  and retries — it does not launch a browser, and orphan reaping is skipped so
  it can never kill a Chrome the user started.

  Chrome 136+ refuses `--remote-debugging-port` on the default profile
  ("DevTools remote debugging requires a non-default data directory"), so the
  attach target needs its own `--user-data-dir`; see `bin/chrome-cdp`.

  Set `:exhub, :kuri_launch_chrome = true` to restore the old managed-Chrome
  behaviour.

  ## Binary resolution order

  Re-evaluated on every start attempt, so a moved or upgraded binary is picked
  up without a VM restart:

  1. `:kuri_binary` application env (if set)
  2. `System.find_executable("kuri")` (PATH)
  3. Common install dirs: `~/.cargo/bin/kuri`, `~/.local/bin/kuri`,
     `/opt/homebrew/bin/kuri`, `/usr/local/bin/kuri`
  4. `~/Code/kuri/zig-out/bin/kuri` (local dev build)

  ## Telemetry

  The managed server is started with `KURI_NO_TELEMETRY=1` (kuri telemetry is
  opt-out upstream since 0.5.1).
  """

  use GenServer
  require Logger

  @default_port 18080
  @default_host "127.0.0.1"
  @default_cdp_url "http://127.0.0.1:9222"
  @health_check_interval_ms 30_000
  @base_restart_delay_ms 5_000
  @max_restart_delay_ms 60_000
  @startup_timeout_ms 15_000
  @startup_poll_interval_ms 500
  @max_consecutive_failures 3
  @orphan_reap_timeout_ms 3_000

  # ── Client API ──────────────────────────────────────────────────────────────

  def start_link(opts \\ []) do
    GenServer.start_link(__MODULE__, opts, name: __MODULE__)
  end

  @doc "Returns `:healthy`, `:degraded`, `:unhealthy`, `:starting`, `:disabled`, or `:stopped`."
  def status do
    GenServer.call(__MODULE__, :status)
  end

  @doc "Returns the base URL of the running kuri server, e.g. `\"http://127.0.0.1:18080\"`."
  def base_url do
    GenServer.call(__MODULE__, :base_url)
  end

  @doc "Performs a synchronous deep health check (HTTP + CDP)."
  def health do
    GenServer.call(__MODULE__, :health, 15_000)
  end

  @doc """
  Returns the kuri API token for authenticating HTTP requests.

  Resolution order:
  1. `KURI_API_TOKEN` env var
  2. `KURI_SECRET` env var (legacy)
  3. `~/.kuri/api.token` file (auto-generated by kuri on first launch)
  """
  def api_token do
    System.get_env("KURI_API_TOKEN") ||
      System.get_env("KURI_SECRET") ||
      read_token_file() ||
      ""
  end

  # ── Server callbacks ────────────────────────────────────────────────────────

  @impl true
  def init(_opts) do
    # Ensure :inets is started for :httpc (health checks)
    :inets.start()
    :ssl.start()

    port = Application.get_env(:exhub, :kuri_port, @default_port)
    host = Application.get_env(:exhub, :kuri_host, @default_host)
    headless = Application.get_env(:exhub, :kuri_headless, true)
    enabled = Application.get_env(:exhub, :kuri_enabled, true)

    cdp_url =
      resolve_cdp_url(
        Application.get_env(:exhub, :kuri_cdp_url),
        Application.get_env(:exhub, :kuri_launch_chrome, false)
      )

    if is_binary(cdp_url) do
      Logger.info(
        "[KuriDaemon] Attach mode — driving Chrome at #{cdp_url} (no browser will be launched)"
      )
    end

    state = %{
      port: port,
      host: host,
      headless: headless,
      cdp_url: cdp_url,
      status: :stopped,
      binary: nil,
      daemon_ref: nil,
      daemon_pid: nil,
      os_pid: nil,
      health_timer: nil,
      restart_timer: nil,
      consecutive_failures: 0,
      restart_count: 0,
      cdp_warned: false
    }

    if enabled do
      case resolve_binary() do
        nil ->
          Logger.warning(
            "[KuriDaemon] `kuri` binary not found — daemon disabled. " <>
              "Install kuri or set :exhub, :kuri_binary in config."
          )

          {:ok, %{state | status: :disabled}}

        binary ->
          Logger.info("[KuriDaemon] Found kuri binary at #{binary}")
          send(self(), :start_daemon)
          {:ok, %{state | status: :starting, binary: binary}}
      end
    else
      Logger.info("[KuriDaemon] Disabled via :exhub, :kuri_enabled = false")
      {:ok, %{state | status: :disabled}}
    end
  end

  @impl true
  def handle_call(:status, _from, state) do
    {:reply, state.status, state}
  end

  def handle_call(:base_url, _from, state) do
    {:reply, "http://#{state.host}:#{state.port}", state}
  end

  def handle_call(:health, _from, state) do
    result = deep_health_check(state.host, state.port)
    {:reply, result, state}
  end

  @impl true
  def handle_info(:start_daemon, state) do
    case resolve_binary() do
      nil ->
        # Binary is missing or was moved (e.g. after an upgrade). Spawning now
        # would crash Exile with a MatchError, so back off and retry instead.
        Logger.warning(
          "[KuriDaemon] `kuri` binary not found on PATH or in common install dirs " <>
            "(~/.cargo/bin, ~/.local/bin, /opt/homebrew/bin). Install kuri or set " <>
            ":exhub, :kuri_binary. Not starting daemon."
        )

        timer = Process.send_after(self(), :start_daemon, restart_delay(state.restart_count))

        {:noreply,
         %{
           state
           | status: :disabled,
             binary: nil,
             daemon_ref: nil,
             daemon_pid: nil,
             health_timer: nil,
             restart_timer: timer,
             restart_count: state.restart_count + 1
         }}

      binary ->
        # Re-resolve on every attempt so an upgraded/relocated binary is picked
        # up without restarting the VM.
        if binary != state.binary do
          Logger.info("[KuriDaemon] Using kuri binary at #{binary}")
        end

        state = %{state | binary: binary}

        # Check if a server is already running on this port
        case check_existing_server(state.host, state.port) do
          {:ok, _body} ->
            Logger.info(
              "[KuriDaemon] ✓ kuri server already running at http://#{state.host}:#{state.port}"
            )

            timer = schedule_health_check()
            {:noreply, %{state | status: :healthy, health_timer: timer, consecutive_failures: 0}}

          {:error, {:port_in_use, status}} ->
            Logger.warning(
              "[KuriDaemon] Port #{state.port} is in use but returned status #{status}. " <>
                "Proceeding with caution — may conflict with existing service."
            )

            start_new_daemon(state)

          {:error, :no_server} ->
            start_new_daemon(state)
        end
    end
  end

  def handle_info({ref, result}, %{daemon_ref: ref} = state) when is_reference(ref) do
    # Daemon process completed (kuri exited)
    Process.demonitor(ref, [:flush])
    Logger.warning("[KuriDaemon] kuri process exited: #{inspect(result)}")

    schedule_restart(state)
  end

  def handle_info({:DOWN, ref, :process, _pid, reason}, %{daemon_ref: ref} = state) do
    Logger.warning("[KuriDaemon] kuri process crashed: #{inspect(reason)}")

    schedule_restart(state)
  end

  def handle_info(:health_check, state) do
    {new_status, new_failures} =
      case deep_health_check(state.host, state.port) do
        {:ok, :full} ->
          {:healthy, 0}

        {:ok, :http_only} ->
          # HTTP is up but Chrome/CDP is dead — degraded
          {:degraded, state.consecutive_failures + 1}

        {:error, _} ->
          {:unhealthy, state.consecutive_failures + 1}
      end

    if new_status != state.status do
      Logger.info("[KuriDaemon] Health status changed: #{state.status} → #{new_status}")
    end

    # Auto-restart after too many consecutive failures. In attach mode a missing
    # browser is the user's business, not a wedged kuri, so only restart kuri
    # when its own HTTP surface is gone (:unhealthy).
    restart? =
      new_failures >= @max_consecutive_failures and state.daemon_pid != nil and
        (new_status == :unhealthy or not attach_mode?(state))

    if restart? do
      Logger.warning("[KuriDaemon] #{new_failures} consecutive failures — restarting kuri daemon")

      kill_daemon(state)
      timer = Process.send_after(self(), :start_daemon, restart_delay(state.restart_count))

      {:noreply,
       %{
         state
         | status: :stopped,
           daemon_ref: nil,
           daemon_pid: nil,
           os_pid: nil,
           health_timer: nil,
           restart_timer: timer,
           consecutive_failures: 0,
           restart_count: state.restart_count + 1
       }}
    else
      timer = schedule_health_check()

      {:noreply,
       %{state | status: new_status, health_timer: timer, consecutive_failures: new_failures}}
    end
  end

  defp start_new_daemon(state) do
    cond do
      not (is_binary(state.binary) and File.exists?(state.binary)) ->
        Logger.warning(
          "[KuriDaemon] kuri binary #{inspect(state.binary)} is not available — " <>
            "skipping start and retrying later."
        )

        schedule_restart(state)

      attach_mode?(state) and not cdp_reachable?(Map.get(state, :cdp_url)) ->
        # Nothing to attach to, and we refuse to launch a browser ourselves.
        # `Map.get/2` so a state map built before `:cdp_warned` existed (live
        # after a hot reload) doesn't raise KeyError.
        log_no_cdp(Map.get(state, :cdp_url), Map.get(state, :cdp_warned, false))

        timer = Process.send_after(self(), :start_daemon, @health_check_interval_ms)

        {:noreply,
         %{
           state
           | status: :degraded,
             daemon_ref: nil,
             daemon_pid: nil,
             os_pid: nil,
             health_timer: nil,
             restart_timer: timer,
             cdp_warned: true
         }}

      true ->
        # Only a kuri-launched Chrome belongs to us; never reap a browser the
        # user started in attach mode.
        unless attach_mode?(state), do: reap_orphaned_profile_chrome(state)
        Logger.info("[KuriDaemon] Starting kuri server on #{state.host}:#{state.port}...")
        do_start_new_daemon(state)
    end
  end

  # Attach mode with no browser listening is the user's business, not a fault:
  # warn once when entering that state, then keep retry attempts at debug level
  # so the release log isn't spammed every heal check interval.
  defp log_no_cdp(cdp_url, warned?) do
    message =
      "[KuriDaemon] No Chrome CDP endpoint at #{inspect(cdp_url)} — " <>
        "not starting kuri and not launching a browser. Start one with bin/chrome-cdp " <>
        "(or set :exhub, :kuri_launch_chrome = true)."

    if warned?, do: Logger.debug(message), else: Logger.warning(message)
  end

  defp do_start_new_daemon(state) do
    env = build_env(state)

    {pid, ref} =
      spawn_monitor(fn ->
        run_kuri(state.binary, env)
      end)

    # Wait for kuri to become healthy (or bail out early if the process died)
    case wait_for_startup(state.host, state.port, ref) do
      :ok ->
        Logger.info("[KuriDaemon] ✓ kuri server is healthy at http://#{state.host}:#{state.port}")
        timer = schedule_health_check()

        {:noreply,
         %{
           state
           | status: :healthy,
             daemon_ref: ref,
             daemon_pid: pid,
             health_timer: timer,
             consecutive_failures: 0,
             restart_count: 0
         }}

      {:daemon_exited, reason} ->
        Logger.warning("[KuriDaemon] kuri exited during startup: #{inspect(reason)}")
        schedule_restart(state)

      :timeout ->
        Logger.warning(
          "[KuriDaemon] kuri started but health check timed out after #{@startup_timeout_ms}ms"
        )

        timer = schedule_health_check()

        {:noreply,
         %{
           state
           | status: :unhealthy,
             daemon_ref: ref,
             daemon_pid: pid,
             health_timer: timer
         }}
    end
  end

  @impl true
  def terminate(_reason, state) do
    cancel_timer(state.health_timer)
    cancel_timer(state.restart_timer)
    kill_daemon(state)
    :ok
  end

  # ── Private helpers ─────────────────────────────────────────────────────────

  defp resolve_binary do
    explicit = Application.get_env(:exhub, :kuri_binary)
    home = System.user_home!()

    candidates =
      [
        explicit,
        System.find_executable("kuri")
      ] ++
        [
          Path.join([home, ".cargo", "bin", "kuri"]),
          Path.join([home, ".local", "bin", "kuri"]),
          "/opt/homebrew/bin/kuri",
          "/usr/local/bin/kuri",
          Path.join([home, "Code", "kuri", "zig-out", "bin", "kuri"])
        ]

    Enum.find(candidates, fn
      path when is_binary(path) -> File.exists?(path)
      _ -> false
    end)
  end

  @doc false
  def build_env(state) do
    base =
      [
        {"HOST", state.host},
        {"PORT", Integer.to_string(state.port)},
        # kuri telemetry is opt-out upstream (since 0.5.1); don't phone home.
        {"KURI_NO_TELEMETRY", "1"}
      ] ++ chrome_env(state)

    # Filter out nil/empty values from env
    Enum.reject(base, fn {_k, v} -> is_nil(v) or v in ["nil", ""] end)
  end

  # Attach mode (default): kuri drives an already-running Chrome and must never
  # spawn one. `KuriDaemon` launches no browser at all unless explicitly asked.
  # `Map.get/2` keeps this safe across a hot-reload of a GenServer whose state
  # map predates the `:cdp_url` key.
  defp chrome_env(state) do
    case Map.get(state, :cdp_url) do
      cdp_url when is_binary(cdp_url) and cdp_url != "" ->
        [{"CDP_URL", cdp_url}]

      # Launch mode (opt-in via :exhub, :kuri_launch_chrome = true).
      _ ->
        [{"HEADLESS", to_string(Map.get(state, :headless, true))}]
    end
  end

  # Resolve the effective CDP target:
  #   * explicit :kuri_cdp_url wins (attach)
  #   * :kuri_launch_chrome = true → nil (kuri launches its own Chrome)
  #   * otherwise attach to the local default endpoint, never launch
  @doc false
  def resolve_cdp_url(cdp_url, _launch_chrome) when is_binary(cdp_url) and cdp_url != "",
    do: cdp_url

  def resolve_cdp_url(_cdp_url, true), do: nil
  def resolve_cdp_url(_cdp_url, _launch_chrome), do: @default_cdp_url

  defp attach_mode?(state) do
    cdp_url = Map.get(state, :cdp_url)
    is_binary(cdp_url) and cdp_url != ""
  end

  defp cdp_reachable?(cdp_url) when is_binary(cdp_url) do
    url = String.trim_trailing(cdp_url, "/") <> "/json/version"

    case :httpc.request(:get, {to_charlist(url), []}, [timeout: 1_000], body_format: :binary) do
      {:ok, {{_, 200, _}, _headers, _body}} -> true
      _ -> false
    end
  end

  defp cdp_reachable?(_cdp_url), do: false

  defp run_kuri(binary, env) do
    Logger.info("[KuriDaemon] Executing: #{binary}")

    Exile.stream([binary], env: env, stderr: :consume)
    |> Enum.reduce(:ok, fn
      {:stdout, data}, acc ->
        data
        |> String.trim()
        |> String.split("\n")
        |> Enum.each(fn line -> Logger.debug("[kuri] #{line}") end)

        acc

      {:stderr, data}, acc ->
        data
        |> String.trim()
        |> String.split("\n")
        |> Enum.each(&log_kuri_line/1)

        acc

      {:exit, {:status, code}}, _acc ->
        Logger.warning("[kuri] Process exited with status #{code}")
        {:exit, code}

      {:exit, :epipe}, _acc ->
        Logger.info("[kuri] Process exited (epipe)")
        {:exit, 0}

      _event, acc ->
        acc
    end)
  end

  # kuri writes structured log lines to stderr ("info:", "warning:", "error:").
  # Classify them so normal startup output isn't logged as a warning.
  defp log_kuri_line(line) do
    trimmed = String.trim_leading(line)

    cond do
      String.contains?(trimmed, "error") -> Logger.error("[kuri] #{trimmed}")
      String.contains?(trimmed, "warning") -> Logger.warning("[kuri] #{trimmed}")
      true -> Logger.debug("[kuri] #{trimmed}")
    end
  end

  defp wait_for_startup(host, port, ref) do
    wait_for_startup(host, port, ref, 0)
  end

  defp wait_for_startup(_host, _port, _ref, elapsed) when elapsed >= @startup_timeout_ms do
    :timeout
  end

  defp wait_for_startup(host, port, ref, elapsed) do
    receive do
      {:DOWN, ^ref, :process, _pid, reason} when is_reference(ref) ->
        Process.demonitor(ref, [:flush])
        {:daemon_exited, reason}

      {^ref, result} when is_reference(ref) ->
        Process.demonitor(ref, [:flush])
        {:daemon_exited, result}
    after
      0 ->
        case do_http_health_check(host, port) do
          {:ok, _} ->
            :ok

          _ ->
            Process.sleep(@startup_poll_interval_ms)
            wait_for_startup(host, port, ref, elapsed + @startup_poll_interval_ms)
        end
    end
  end

  @doc false
  # Deep health check: verifies HTTP liveness AND Chrome/CDP functionality.
  # Returns:
  #   {:ok, :full}       — both HTTP and CDP are working
  #   {:ok, :http_only}  — HTTP is up but CDP/Chrome is dead (degraded)
  #   {:error, reason}   — HTTP is unreachable
  defp deep_health_check(host, port) do
    case do_http_health_check(host, port) do
      {:ok, _body} ->
        # HTTP is up — now verify Chrome/CDP via /tabs
        case do_tabs_check(host, port) do
          {:ok, _tabs} -> {:ok, :full}
          {:error, _} -> {:ok, :http_only}
        end

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp do_http_health_check(host, port) do
    url = "http://#{host}:#{port}/health"

    case :httpc.request(:get, {to_charlist(url), []}, [timeout: 5_000], body_format: :binary) do
      {:ok, {{_, 200, _}, _headers, body}} ->
        {:ok, body}

      {:ok, {{_, status, _}, _headers, body}} ->
        {:error, {:http_error, status, body}}

      {:error, reason} ->
        {:error, reason}
    end
  end

  # Checks /tabs endpoint with auth to verify Chrome/CDP is functional.
  defp do_tabs_check(host, port) do
    url = "http://#{host}:#{port}/tabs"
    token = api_token()
    headers = [{~c"authorization", to_charlist("Bearer #{token}")}]

    case :httpc.request(:get, {to_charlist(url), headers}, [timeout: 5_000], body_format: :binary) do
      {:ok, {{_, 200, _}, _headers, body}} ->
        {:ok, body}

      {:ok, {{_, status, _}, _headers, body}} ->
        {:error, {:http_error, status, body}}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp schedule_health_check do
    Process.send_after(self(), :health_check, @health_check_interval_ms)
  end

  defp schedule_restart(state) do
    cancel_timer(state.health_timer)
    delay = restart_delay(state.restart_count)

    Logger.info(
      "[KuriDaemon] Scheduling restart in #{delay}ms (attempt #{state.restart_count + 1})"
    )

    timer = Process.send_after(self(), :start_daemon, delay)

    {:noreply,
     %{
       state
       | status: :stopped,
         daemon_ref: nil,
         daemon_pid: nil,
         os_pid: nil,
         health_timer: nil,
         restart_timer: timer,
         restart_count: state.restart_count + 1
     }}
  end

  # Exponential backoff: 5s, 10s, 20s, 40s, capped at 60s
  defp restart_delay(restart_count) do
    delay = (@base_restart_delay_ms * :math.pow(2, restart_count)) |> round()
    min(delay, @max_restart_delay_ms)
  end

  defp cancel_timer(nil), do: :ok
  defp cancel_timer(ref), do: Process.cancel_timer(ref)

  # Kill the kuri daemon process. Tries OS-level kill first, falls back to
  # killing the Elixir spawn pid.
  defp kill_daemon(%{daemon_pid: nil}), do: :ok

  defp kill_daemon(state) do
    if state.daemon_ref do
      Process.demonitor(state.daemon_ref, [:flush])
    end

    # Try to find and kill the actual kuri OS process
    killed =
      case find_kuri_os_pid(state.port) do
        {:ok, os_pid} ->
          Logger.info("[KuriDaemon] Sending SIGTERM to kuri OS pid #{os_pid}")
          System.cmd("kill", ["-TERM", Integer.to_string(os_pid)], stderr_to_stdout: true)
          true

        :error ->
          false
      end

    unless killed do
      # Fallback: kill the Elixir process (which should terminate Exile stream)
      if Process.alive?(state.daemon_pid) do
        Process.exit(state.daemon_pid, :kill)
      end
    end

    :ok
  end

  # Find the OS pid of the kuri process listening on our port
  defp find_kuri_os_pid(port) do
    case System.cmd("lsof", ["-ti", ":#{port}"], stderr_to_stdout: true) do
      {output, 0} ->
        case output |> String.trim() |> String.split("\n") |> List.first() do
          nil ->
            :error

          "" ->
            :error

          pid_str ->
            case Integer.parse(pid_str) do
              {pid, _} -> {:ok, pid}
              :error -> :error
            end
        end

      _ ->
        :error
    end
  end

  # ── Orphaned managed-Chrome reaping ─────────────────────────────────────────

  # A Chrome left behind by a previous kuri still holds the profile's
  # SingletonLock, so the kuri we are about to start cannot open its own CDP
  # port (Chrome hands off to the live instance and exits). Reap those orphans
  # first, and wait for them to release the lock before spawning.
  defp reap_orphaned_profile_chrome(state) do
    profile_dir = chrome_profile_dir(state.headless)

    profile_dir
    |> orphaned_profile_chrome_pids()
    |> Enum.each(fn pid ->
      Logger.warning(
        "[KuriDaemon] Reaping orphaned managed Chrome pid #{pid} holding #{profile_dir}"
      )

      System.cmd("kill", ["-TERM", Integer.to_string(pid)], stderr_to_stdout: true)
      wait_for_process_exit(pid, @orphan_reap_timeout_ms)
    end)
  end

  # kuri pins managed Chrome to `~/.kuri/chrome-profile-headless` (or
  # `chrome-profile` when HEADLESS=false) — see chrome/launcher.zig.
  defp chrome_profile_dir(headless) do
    subdir = if headless, do: "chrome-profile-headless", else: "chrome-profile"
    Path.join([System.user_home!(), ".kuri", subdir])
  end

  defp orphaned_profile_chrome_pids(profile_dir) do
    case System.cmd("ps", ["-Ao", "pid=,ppid=,command="], stderr_to_stdout: true) do
      {output, 0} -> parse_orphaned_profile_chrome_pids(output, profile_dir)
      _ -> []
    end
  end

  @doc false
  # Chrome pids in `ps -Ao pid=,ppid=,command=` output that use `profile_dir` as
  # their `--user-data-dir` and no longer have a parent (reparented to launchd,
  # `ppid == 1`). The ppid filter keeps a healthy kuri-owned Chrome — whose ppid
  # is the live kuri process — out of the kill list.
  #
  # The flag is compared as a whole argv token, not a substring: the
  # `chrome-profile` dir is a prefix of `chrome-profile-headless`, so a
  # `contains?` test would let a headless Chrome match the non-headless profile.
  def parse_orphaned_profile_chrome_pids(ps_output, profile_dir) do
    needle = "--user-data-dir=#{profile_dir}"

    ps_output
    |> String.split("\n", trim: true)
    |> Enum.flat_map(fn line ->
      case line |> String.trim_leading() |> String.split(~r/\s+/, parts: 3) do
        [pid, "1", command] ->
          with {pid, ""} <- Integer.parse(pid),
               true <- String.contains?(command, "Chrome"),
               true <- Enum.any?(String.split(command), &(&1 == needle)) do
            [pid]
          else
            _ -> []
          end

        _ ->
          []
      end
    end)
  end

  defp wait_for_process_exit(pid, timeout_ms) do
    deadline = System.monotonic_time(:millisecond) + timeout_ms
    do_wait_for_process_exit(pid, deadline)
  end

  defp do_wait_for_process_exit(pid, deadline) do
    if process_alive?(pid) and System.monotonic_time(:millisecond) < deadline do
      Process.sleep(100)
      do_wait_for_process_exit(pid, deadline)
    end
  end

  defp process_alive?(pid) do
    case System.cmd("ps", ["-p", Integer.to_string(pid), "-o", "pid="], stderr_to_stdout: true) do
      {output, _status} -> String.trim(output) != ""
    end
  end

  defp check_existing_server(host, port) do
    url = "http://#{host}:#{port}/health"

    case :httpc.request(:get, {to_charlist(url), []}, [timeout: 2_000], body_format: :binary) do
      {:ok, {{_, 200, _}, _headers, body}} ->
        # Server is already running and healthy
        {:ok, body}

      {:ok, {{_, status, _}, _headers, _body}} ->
        # Port is in use but not healthy
        {:error, {:port_in_use, status}}

      {:error, _reason} ->
        # No server running on this port
        {:error, :no_server}
    end
  end

  defp read_token_file do
    path = Path.join([System.user_home!(), ".kuri", "api.token"])

    case File.read(path) do
      {:ok, content} -> String.trim(content)
      {:error, _} -> nil
    end
  end
end
