defmodule Exhub.MCP.Hub.ServerConfig do
  alias Exhub.MCP.Hub.EnvTemplate

  @moduledoc """
  Server configuration struct for MCP Hub upstream servers.

  Defines the configuration structure for connecting to upstream MCP servers
  via various transports (stdio, sse, streamable_http, websocket).

  ## Configuration Format

  ### stdio transport
      %{
        "name" => "desktop-commander",
        "transport" => "stdio",
        "command" => "npx",
        "args" => ["-y", "@wonderwhy/desktop-commander"],
        "cwd" => "/path/to/project",
        "env" => %{},
        "enabled" => true,
        "expose_route" => "desktop-commander"
      }

  ### SSE transport
      %{
        "name" => "fetch-server",
        "transport" => "sse",
        "url" => "http://localhost:3001/sse",
        "headers" => %{},
        "enabled" => true
      }

  ### Streamable HTTP transport
      %{
        "name" => "remote-mcp",
        "transport" => "streamable_http",
        "url" => "http://api.example.com/mcp",
        "headers" => %{"Authorization" => "Bearer token"},
        "enabled" => false
      }

  ### Instructions

  An optional `"instructions"` string carries the usage guidance an agent should
  read before calling this server's tools. It is published verbatim in the hub's
  MCP `initialize` result (see `Exhub.MCP.Hub.Instructions`), which is the only
  way to surface an upstream server's own handshake instructions: the Anubis
  client keeps `serverInfo`/`capabilities` from that handshake but drops its
  `instructions` field.
  """

  @type transport_type :: :stdio | :sse | :streamable_http | :websocket

  @type t :: %__MODULE__{
          name: String.t(),
          transport: transport_type(),
          enabled: boolean(),
          command: String.t() | nil,
          args: [String.t()] | nil,
          cwd: String.t() | nil,
          env: map() | nil,
          url: String.t() | nil,
          headers: map() | nil,
          expose_route: String.t() | nil,
          builtin: boolean(),
          instructions: String.t() | nil,
          created_at: DateTime.t(),
          updated_at: DateTime.t()
        }

  defstruct [
    :name,
    :transport,
    :enabled,
    :command,
    :args,
    :cwd,
    :env,
    :url,
    :headers,
    :expose_route,
    :instructions,
    :created_at,
    :updated_at,
    builtin: false
  ]

  @doc """
  Creates a ServerConfig struct from JSON/map data.
  """
  @spec from_json(map() | keyword()) :: t()
  def from_json(%{} = data) do
    transport = parse_transport(data["transport"] || data[:transport])

    struct(__MODULE__,
      name: data["name"] || data[:name],
      transport: transport,
      enabled: parse_boolean(data["enabled"]) || parse_boolean(data[:enabled]) || true,
      command: data["command"] || data[:command],
      args: data["args"] || data[:args] || [],
      cwd: data["cwd"] || data[:cwd],
      env: data["env"] || data[:env] || %{},
      url: data["url"] || data[:url],
      headers: data["headers"] || data[:headers] || %{},
      expose_route: data["expose_route"] || data[:expose_route],
      instructions: data["instructions"] || data[:instructions],
      builtin: parse_boolean(data["builtin"]) || parse_boolean(data[:builtin]) || false,
      created_at: parse_datetime(data["created_at"]),
      updated_at: parse_datetime(data["updated_at"])
    )
  end

  @doc """
  Converts a ServerConfig to Anubis.Client child_spec options.
  """
  @spec to_anubis_client_opts(t()) :: keyword()
  def to_anubis_client_opts(%__MODULE__{transport: :stdio} = config) do
    config = expand_secrets(config)
    opts = stdio_command_opts(config)
    cwd = Map.get(config, :cwd)
    opts = if cwd, do: Keyword.put(opts, :cwd, cwd), else: opts
    opts = if config.env, do: Keyword.put(opts, :env, config.env), else: opts

    [
      name: client_name(config.name),
      transport_name: transport_name(config.name),
      transport: {:stdio, opts},
      client_info: %{"name" => "exhub-mcp-hub-#{config.name}", "version" => "1.0.0"},
      capabilities: %{}
    ]
  end

  def to_anubis_client_opts(%__MODULE__{transport: :sse} = config) do
    config = expand_secrets(config)

    sse_opts =
      if String.ends_with?(config.url || "", "/sse") do
        stripped = String.replace_suffix(config.url, "/sse", "")
        [base_url: stripped, base_path: "/"]
      else
        [base_url: config.url]
      end

    [
      name: client_name(config.name),
      transport_name: transport_name(config.name),
      transport: {:sse, [server: sse_opts] ++ transport_headers(config)},
      protocol_version: "2024-11-05",
      client_info: %{"name" => "exhub-mcp-hub-#{config.name}", "version" => "1.0.0"},
      capabilities: %{}
    ]
  end

  def to_anubis_client_opts(%__MODULE__{transport: :streamable_http} = config) do
    config = expand_secrets(config)
    # Anubis.Transport.StreamableHTTP appends "/mcp" (default mcp_path) to base_url
    # via URI.append_path/2, so strip a trailing "/mcp" to avoid doubling the path.
    base_url = strip_mcp_path(config.url)

    [
      name: client_name(config.name),
      transport_name: transport_name(config.name),
      transport: {:streamable_http, [base_url: base_url] ++ transport_headers(config)},
      client_info: %{"name" => "exhub-mcp-hub-#{config.name}", "version" => "1.0.0"},
      capabilities: %{}
    ]
  end

  def to_anubis_client_opts(%__MODULE__{transport: :websocket} = config) do
    config = expand_secrets(config)

    [
      name: client_name(config.name),
      transport_name: transport_name(config.name),
      transport: {:websocket, url: config.url},
      client_info: %{"name" => "exhub-mcp-hub-#{config.name}", "version" => "1.0.0"},
      capabilities: %{}
    ]
  end

  # Resolves `${VAR}` placeholders in the secret-bearing fields right before the
  # config is handed to Anubis. The stored struct keeps its templates, so no
  # resolved secret is ever persisted back to mcp_servers.json (see
  # Exhub.MCP.Hub.EnvTemplate).
  defp expand_secrets(%__MODULE__{} = config) do
    %{
      config
      | command: EnvTemplate.expand_value(config.command),
        args: EnvTemplate.expand_value(config.args || []),
        env: EnvTemplate.expand_value(config.env || %{}),
        url: EnvTemplate.expand_value(config.url),
        headers: EnvTemplate.expand_value(config.headers || %{})
    }
    # `Map.put/3` (not a struct update) so a struct instance created before
    # `:cwd` existed — i.e. still live after a hot reload — doesn't raise.
    |> Map.put(:cwd, EnvTemplate.expand_value(Map.get(config, :cwd)))
  end

  # Only forward HTTP headers (e.g. Authorization) to remote transports when the
  # config actually carries some; an empty map is the transport default anyway.
  defp transport_headers(%__MODULE__{headers: headers})
       when is_map(headers) and map_size(headers) > 0,
       do: [headers: headers]

  defp transport_headers(_config), do: []

  @doc """
  Converts a ServerConfig to a JSON-serializable map.
  """
  @spec to_json(t()) :: map()
  def to_json(%__MODULE__{} = config) do
    %{
      "name" => config.name,
      "transport" => to_string(config.transport),
      "enabled" => config.enabled,
      "command" => config.command,
      "args" => config.args,
      "cwd" => Map.get(config, :cwd),
      "env" => config.env,
      "url" => config.url,
      "headers" => config.headers,
      "expose_route" => config.expose_route,
      "instructions" => config.instructions,
      "builtin" => config.builtin,
      "created_at" => DateTime.to_iso8601(config.created_at),
      "updated_at" => DateTime.to_iso8601(config.updated_at)
    }
  end

  @doc """
  Checks if the server has a virtual route exposed.
  """
  @spec exposed?(t()) :: boolean()
  def exposed?(%__MODULE__{expose_route: route}) when is_binary(route) and route != "", do: true
  def exposed?(_), do: false

  @doc """
  Validates a server configuration.
  """
  @spec validate(t()) :: :ok | {:error, atom()}
  def validate(%__MODULE__{name: nil}), do: {:error, :name_required}
  def validate(%__MODULE__{name: ""}), do: {:error, :name_required}

  def validate(%__MODULE__{transport: :stdio, command: nil}),
    do: {:error, :command_required_for_stdio}

  def validate(%__MODULE__{transport: :stdio, command: ""}),
    do: {:error, :command_required_for_stdio}

  def validate(%__MODULE__{transport: transport, url: nil})
      when transport in [:sse, :streamable_http, :websocket] do
    {:error, :url_required}
  end

  def validate(%__MODULE__{transport: transport, url: ""})
      when transport in [:sse, :streamable_http, :websocket] do
    {:error, :url_required}
  end

  def validate(_), do: :ok

  defp parse_transport("stdio"), do: :stdio
  defp parse_transport("sse"), do: :sse
  defp parse_transport("http"), do: :streamable_http
  defp parse_transport("streamable_http"), do: :streamable_http
  defp parse_transport("websocket"), do: :websocket
  defp parse_transport(other) when is_atom(other), do: other
  defp parse_transport(_), do: :stdio

  defp parse_boolean(nil), do: nil
  defp parse_boolean(true), do: true
  defp parse_boolean(false), do: false
  defp parse_boolean("true"), do: true
  defp parse_boolean("false"), do: false
  defp parse_boolean(_), do: nil

  defp parse_datetime(nil), do: DateTime.utc_now()
  defp parse_datetime(%DateTime{} = dt), do: dt

  defp parse_datetime(str) when is_binary(str) do
    case DateTime.from_iso8601(str) do
      {:ok, dt, _} -> dt
      _ -> DateTime.utc_now()
    end
  end

  @doc """
  Returns the Registry via-tuple name for a client process.
  """
  @spec client_name(String.t()) :: {:via, Registry, term()}
  def client_name(name), do: {:via, Registry, {Exhub.Registry, {:mcp_hub_client, name}}}

  defp transport_name(name), do: {:via, Registry, {Exhub.Registry, {:mcp_hub_transport, name}}}

  # Strips a trailing "/mcp" suffix from a URL so that Anubis's default
  # mcp_path ("/mcp") doesn't produce a doubled path like "/mcp/mcp".
  # Anubis spawns the stdio child with `Port.open/2`, so on Erlang the child
  # inherits the BEAM's stderr — in a release that is run_erl's pty. `npx`
  # (npm/node) hangs when stderr is a TTY and never answers the MCP
  # `initialize` handshake, so run stdio servers through
  # `sh -c 'exec "$0" "$@" 2>>log'` to send their stderr to a log file.
  # `exec` replaces the shell, keeping the process tree identical.
  defp stdio_command_opts(%__MODULE__{command: command, args: args} = config)
       when is_binary(command) do
    args = args || []

    if match?({:unix, _}, :os.type()) do
      log_path = shell_quote(stdio_stderr_log(config))

      [
        command: "/bin/sh",
        args: ["-c", ~s(exec "$0" "$@" 2>>#{log_path}), command | args]
      ]
    else
      [command: command, args: args]
    end
  end

  defp stdio_command_opts(%__MODULE__{command: command, args: args}) do
    [command: command, args: args || []]
  end

  @doc """
  Path of the stderr log file used for a stdio server (Unix only).

  The log lives in the system temp dir, so server diagnostics do not land in
  the release's run_erl pty and cannot be mixed into the JSON-RPC stream.
  """
  @spec stdio_stderr_log(t()) :: String.t()
  def stdio_stderr_log(%__MODULE__{name: name}) do
    safe = name |> to_string() |> String.replace(~r/[^A-Za-z0-9._-]/u, "_")
    Path.join(System.tmp_dir!(), "exhub-mcp-#{safe}.stderr.log")
  end

  defp shell_quote(value) do
    "'" <> String.replace(value, "'", "'\\''") <> "'"
  end

  defp strip_mcp_path(url) when is_binary(url) do
    url = String.trim_trailing(url, "/")
    String.replace_suffix(url, "/mcp", "")
  end
end
