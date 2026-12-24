defmodule Exhub.ProxyPlug do
  @moduledoc """
  Reverse proxy plug for forwarding requests to upstream servers.
  Handles request/response transformation and error handling.
  """

  require Logger

  # Models that require reasoning_content to be preserved across turns.
  @kimi_reasoning_models ["kimi-k2.5", "kimi-k2.6", "mimo-v2.5-pro", "mimo-v2.5"]

  @doc """
  Returns whether proxy should be used for the given provider.

  Configuration via `:exhub, :proxy_providers`:
  - `:all` — all providers use proxy (default for backward compatibility)
  - `list(String.t())` — only specified providers use proxy
  - `:none` or `[]` — no providers use proxy
  """
  def proxy_enabled_for_provider?(provider) when is_binary(provider) do
    providers = Application.get_env(:exhub, :proxy_providers, :all)

    case providers do
      :all -> true
      :none -> false
      list when is_list(list) -> provider in list
      _ -> true
    end
  end

  @doc """
  Returns the proxy URL to use for a given provider, or an empty string
  if no proxy should be used.
  """
  def proxy_for_provider(provider) when is_binary(provider) do
    if proxy_enabled_for_provider?(provider) do
      Application.get_env(:exhub, :proxy, "")
    else
      ""
    end
  end

  @doc """
  Forward connection to upstream server with proper error handling.
  """
  def forward_upstream(conn, upstream, opts \\ []) do
    # TLS compat opts first so caller-provided client_options win on conflict.
    client_options =
      Exhub.TLSCompat.httpoison_opts(upstream)
      |> Keyword.merge(Keyword.get(opts, :client_options, []))

    params =
      ReverseProxyPlug.init(
        upstream: upstream,
        response_mode: Keyword.get(opts, :response_mode, :stream),
        client: Exhub.ProxyClient,
        client_options: client_options,
        preserve_host_header: Keyword.get(opts, :preserve_host_header, false)
      )

    custom_headers = Keyword.get(opts, :custom_headers, [])

    conn =
      Enum.reduce(custom_headers, conn, fn {header, value}, conn ->
        header = String.downcase(header)
        conn = Plug.Conn.delete_req_header(conn, header)
        Plug.Conn.put_req_header(conn, header, to_string(value))
      end)

    {pre_body, conn} =
      case Map.get(conn, :req_body) do
        nil -> ReverseProxyPlug.read_body(conn)
        body -> {body, conn}
      end

    body = build_request_body(conn, pre_body, opts)

    model_name = extract_model_name(conn)
    provider = extract_provider(conn.request_path)

    # Store request body for token tracking
    request_body_for_tracking = body

    path_info = resolve_path_info(conn, opts)

    conn
    |> Map.put(:path_info, path_info)
    |> ReverseProxyPlug.request(body, params)
    |> case do
      {:ok, resp} when is_function(resp) or is_struct(resp, Stream) or is_list(resp) ->
        wrapped_resp = {:ok, wrap_stream(resp, model_name, provider, request_body_for_tracking)}
        log_response(wrapped_resp, conn)
        ReverseProxyPlug.response(wrapped_resp, conn, params)

      {:ok, %{body: _body} = resp} ->
        wrapped_resp = {:ok, resp}
        log_response(wrapped_resp, conn)
        track_token_usage(wrapped_resp, model_name, provider, request_body_for_tracking)
        ReverseProxyPlug.response(wrapped_resp, conn, params)

      {:error, _error} = error_resp ->
        log_response(error_resp, conn)
        ReverseProxyPlug.response(error_resp, conn, params)
    end
  end

  defp wrap_stream(stream, model_name, provider, request_body) do
    acc_ref = :erlang.unique_integer([:positive, :monotonic])
    acc_ref_bin = Integer.to_string(acc_ref)

    # The accumulator is a plain `spawn` (not linked) so a tracker crash can
    # never take the response down, but it must not outlive the request that
    # created it: without this monitor an aborted stream leaves it holding
    # every accumulated chunk (megabytes, for a large completion) until its
    # 5-minute timeout. Monitor the caller and exit as soon as it goes away.
    caller = self()
    acc_pid = spawn(fn -> stream_accumulator(caller, acc_ref_bin, [], request_body) end)

    wrapped_stream =
      stream
      |> Stream.transform(
        fn -> {acc_pid, acc_ref_bin, []} end,
        fn element, {pid, ref, acc} ->
          case element do
            {:chunk, chunk} ->
              send(pid, {:accumulate, ref, chunk})
              {[element], {pid, ref, [chunk | acc]}}

            other ->
              {[other], {pid, ref, acc}}
          end
        end,
        fn {pid, ref, _chunks} ->
          send(pid, {:process, ref, model_name, provider})
          :ok
        end
      )

    wrapped_stream
  end

  defp stream_accumulator(caller, ref, chunks, request_body) do
    monitor = Process.monitor(caller)
    accumulate(monitor, ref, chunks, request_body)
  end

  defp accumulate(monitor, ref, chunks, request_body) do
    receive do
      {:accumulate, ^ref, chunk} ->
        accumulate(monitor, ref, [chunk | chunks], request_body)

      {:process, ^ref, model_name, provider} ->
        Process.demonitor(monitor, [:flush])
        response_body = chunks |> Enum.reverse() |> Enum.join()

        if response_body != "" or request_body != "" do
          spawn(fn ->
            try do
              Exhub.TokenUsage.Tracker.track_openai_usage(
                response_body,
                model_name,
                provider,
                request_body
              )
            rescue
              _ ->
                try do
                  Exhub.TokenUsage.Tracker.track_estimate_only(
                    model_name,
                    provider,
                    response_body,
                    request_body
                  )
                rescue
                  _ -> :ok
                end
            end
          end)
        end

        if model_name in @kimi_reasoning_models do
          Exhub.Router.ReasoningCache.put_from_response(response_body)
        end

        :ok

      {:DOWN, ^monitor, :process, _pid, _reason} ->
        # The request process is gone (client disconnected / stream halted):
        # drop the accumulated chunks instead of retaining them for 5 minutes.
        :ok

      _ ->
        accumulate(monitor, ref, chunks, request_body)
    after
      300_000 ->
        :ok
    end
  end

  # Resolves the upstream path_info for a forwarded request.
  #
  # An explicit `:path_info` option wins (fixed routes such as `/v1/responses`),
  # wildcard proxy routes keep their captured `path` param, and everything else
  # keeps the request's own `path_info`.
  @doc false
  def resolve_path_info(conn, opts \\ []) do
    Keyword.get(opts, :path_info) || (conn.path_params || %{})["path"] || conn.path_info
  end

  # Builds the forwarding request body.
  #
  # Options:
  #   * `:default_temperature` — when `false`, skips the temperature
  #     normalisation/backfill. The Responses API (`/v1/responses`) forwards
  #     the client body untouched (Codex omits `temperature`, and reasoning
  #     models may reject it).
  @doc false
  def build_request_body(conn, pre_body, opts \\ []) do
    conn =
      if Keyword.get(opts, :default_temperature, true) do
        # Validate temperature for requests
        validate_temperature(conn)
      else
        conn
      end

    cond do
      pre_body == "" && Plug.Conn.get_req_header(conn, "content-type") == ["application/json"] ->
        encode_json_body(conn)

      pre_body == "" &&
          Plug.Conn.get_req_header(conn, "content-type") == ["application/x-www-form-urlencoded"] ->
        Plug.Conn.Query.encode(conn.body_params)

      true ->
        pre_body
    end
  end

  defp validate_temperature(conn) do
    case conn.body_params do
      %{"temperature" => temp} when is_number(temp) and temp >= 0 and temp <= 1 ->
        conn

      %{"temperature" => _} ->
        %{conn | body_params: Map.put(conn.body_params, "temperature", 0.7)}

      _ ->
        %{conn | body_params: Map.put(conn.body_params, "temperature", 0.7)}
    end
  end

  defp encode_json_body(conn) do
    if List.first(conn.path_info) == "cohere" do
      Jason.encode!(Map.delete(conn.body_params, "n"))
    else
      encode_body_with_model_transforms(conn.body_params, conn)
    end
  end

  # Builds the upstream JSON body, applying model-name transforms. Exposed
  # (without docs) for tests.
  @doc false
  def encode_body_with_model_transforms(body_params, conn) do
    body_params = fill_tool_calls_content(body_params)
    body_params = normalize_developer_role(body_params)
    body_params = maybe_redact(body_params, conn)

    # Name-encoded reasoning controls (`Exhub.Router.ModelVariant`, Qwen family)
    # are honoured on the OpenAI-compatible routes only.
    openai? = openai_proxy?(conn)

    # Normalize model name by stripping prefixes before sending to API
    body_params =
      case Map.get(body_params, "model") do
        nil ->
          body_params

        model ->
          # A variant suffix (e.g. `qwen3.6-flash--no-think`) is stripped here so
          # the upstream model name, provider lookup and billing all use the
          # base model. See `Exhub.Router.ModelVariant`.
          base = Exhub.Router.ModelVariant.normalize(model)

          normalized_model = Exhub.Router.Config.resolve_model_alias(base)

          body_params = Map.put(body_params, "model", normalized_model)

          body_params =
            if openai?,
              do: Exhub.Router.ModelVariant.apply_params(body_params, model),
              else: body_params

          # `reasoning_effort`: the name suffix (explicit per-request override)
          # wins over a rule configured in router.json (`Exhub.Router.Settings`).
          provider = Exhub.Router.Config.provider_for_model(base)

          variant_effort = if openai?, do: Exhub.Router.ModelVariant.reasoning_effort(model)

          effort =
            variant_effort || Exhub.Router.Settings.reasoning_effort(base, provider)

          if is_binary(effort) do
            Logger.info(
              "[ReasoningEffort] Override for model=#{model} provider=#{provider} effort=#{effort}"
            )

            Map.put(body_params, "reasoning_effort", effort)
          else
            body_params
          end
      end

    case body_params do
      %{"model" => "deepseek-v3.2"} ->
        Jason.encode!(
          body_params
          |> Map.put("think", false)
          |> Map.put("max_tokens", 8192)
          |> Map.put("thinking_budget", 4096)
        )

      %{"model" => "minimax-m2.1", "messages" => messages} ->
        transformed_messages =
          Enum.map(messages, fn message ->
            if message["role"] == "system" do
              Map.put(message, "role", "user")
            else
              message
            end
          end)

        Jason.encode!(Map.put(body_params, "messages", transformed_messages))

      %{"model" => model}
      when model in ["kimi-k2.5", "kimi-k2.6", "mimo-v2.5-pro", "mimo-v2.5"] ->
        body_params
        |> Map.put("temperature", 1)
        |> Exhub.Router.Config.transform_request_body(model)
        |> Jason.encode!()

      _ ->
        Jason.encode!(body_params)
    end
  end

  defp fill_tool_calls_content(%{"messages" => messages} = body_params) when is_list(messages) do
    transformed_messages =
      Enum.map(messages, fn message ->
        if Map.has_key?(message, "tool_calls") and
             (is_nil(message["content"]) or message["content"] == "") do
          Map.put(message, "content", "exploring")
        else
          message
        end
      end)

    Map.put(body_params, "messages", transformed_messages)
  end

  defp fill_tool_calls_content(body_params), do: body_params

  defp normalize_developer_role(%{"messages" => messages} = body_params) when is_list(messages) do
    transformed_messages =
      Enum.map(messages, fn message ->
        if is_map(message) and Map.get(message, "role") == "developer" do
          Map.put(message, "role", "system")
        else
          message
        end
      end)

    Map.put(body_params, "messages", transformed_messages)
  end

  defp normalize_developer_role(body_params), do: body_params

  # In-band PII redaction (`Exhub.Redaction`): message content and system
  # prompts are scrubbed before the request leaves the machine. Tool arguments,
  # model name, and the tools themselves are untouched so the request still
  # means the same thing upstream. `x-exhub-pii-redaction: off` opts one request
  # out — drafting a message to a specific person needs the real address.
  defp maybe_redact(body_params, conn) do
    if pii_redaction_disabled?(conn),
      do: body_params,
      else: Exhub.Redaction.redact_body(body_params)
  end

  defp pii_redaction_disabled?(conn) do
    case Plug.Conn.get_req_header(conn, "x-exhub-pii-redaction") do
      [value | _] -> String.downcase(String.trim(value)) in ~w(off 0 false no)
      [] -> false
    end
  end

  # Model-name variant suffixes (`Exhub.Router.ModelVariant`) are honoured on
  # the OpenAI-compatible routes only.
  defp openai_proxy?(conn) do
    String.contains?(conn.request_path, "/openai/")
  end

  defp extract_model_name(conn) do
    case conn.body_params do
      %{"model" => model} when is_binary(model) -> model
      _ -> "unknown"
    end
  end

  def extract_provider(path) do
    cond do
      String.contains?(path, "openai") -> "openai"
      String.contains?(path, "responses") -> "openai"
      String.contains?(path, "anthropic") -> "anthropic"
      String.contains?(path, "groq") -> "groq"
      String.contains?(path, "google") -> "google"
      String.contains?(path, "cohere") -> "cohere"
      String.contains?(path, "samba") -> "samba"
      true -> "unknown"
    end
  end

  defp log_response(resp, conn) do
    case resp do
      {:ok, %{status: status, body: resp_body}} when status < 200 or status >= 300 ->
        Logger.warning(
          "Upstream request failed: status=#{status}, path=#{conn.request_path}, body=#{Exhub.Redaction.Scrub.scrub_error(inspect(resp_body), 1_000)}"
        )

      {:ok, %{status: status}} when status < 200 or status >= 300 ->
        Logger.warning("Upstream request failed: status=#{status}, path=#{conn.request_path}")

      {:error, reason} ->
        Logger.error(
          "Upstream request error: path=#{conn.request_path}, reason=#{Exhub.Redaction.Scrub.scrub_error(reason)}"
        )

      _ ->
        :ok
    end
  end

  defp track_token_usage({:ok, %{body: resp_body}}, model_name, provider, req_body)
       when is_binary(resp_body) and resp_body != "" do
    if model_name in @kimi_reasoning_models do
      Exhub.Router.ReasoningCache.put_from_response(resp_body)
    end

    spawn(fn ->
      try do
        Exhub.TokenUsage.Tracker.track_openai_usage(resp_body, model_name, provider, req_body)
      rescue
        _ -> :ok
      end
    end)
  end

  defp track_token_usage(_, _, _, _), do: :ok
end
