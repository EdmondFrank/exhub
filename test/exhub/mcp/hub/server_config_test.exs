defmodule Exhub.MCP.Hub.ServerConfigTest do
  use ExUnit.Case, async: false

  alias Exhub.MCP.Hub.ServerConfig

  @token_var "EXHUB_SERVER_CONFIG_TEST_TOKEN"

  setup do
    System.delete_env(@token_var)
    on_exit(fn -> System.delete_env(@token_var) end)
    :ok
  end

  describe "to_anubis_client_opts/1 with ${VAR} templates" do
    test "expands stdio env values and args" do
      System.put_env(@token_var, "tok-123")

      config =
        ServerConfig.from_json(%{
          "name" => "github",
          "transport" => "stdio",
          "command" => "npx",
          "args" => ["-y", "srv", "${#{@token_var}}"],
          "env" => %{"TOKEN" => "${#{@token_var}}"}
        })

      {:stdio, stdio_opts} = ServerConfig.to_anubis_client_opts(config)[:transport]

      assert stdio_opts[:env] == %{"TOKEN" => "tok-123"}
      assert stdio_opts[:command] == "/bin/sh"

      assert ["-c", script, "npx", "-y", "srv", "tok-123"] = stdio_opts[:args]
      assert script =~ ~s(exec "$0" "$@" 2>>)
      assert script =~ ServerConfig.stdio_stderr_log(config)
    end

    test "redirects stdio stderr to a per-server log file on unix" do
      config =
        ServerConfig.from_json(%{
          "name" => "my server/1",
          "transport" => "stdio",
          "command" => "npx",
          "args" => ["-y", "srv"]
        })

      {:stdio, stdio_opts} = ServerConfig.to_anubis_client_opts(config)[:transport]

      log_path = ServerConfig.stdio_stderr_log(config)
      assert log_path =~ Path.join(System.tmp_dir!(), "exhub-mcp-my_server_1.stderr.log")

      assert ["-c", script, "npx", "-y", "srv"] = stdio_opts[:args]
      assert script =~ "2>>'#{log_path}'"
    end

    test "expands remote transport headers" do
      System.put_env(@token_var, "tok-123")

      config =
        ServerConfig.from_json(%{
          "name" => "remote",
          "transport" => "streamable_http",
          "url" => "https://example.com/mcp",
          "headers" => %{"Authorization" => "Bearer ${#{@token_var}}"}
        })

      {:streamable_http, http_opts} = ServerConfig.to_anubis_client_opts(config)[:transport]

      assert http_opts[:headers] == %{"Authorization" => "Bearer tok-123"}
    end

    test "passes cwd to the STDIO transport and persists it" do
      System.put_env(@token_var, "/tmp/project")

      config =
        ServerConfig.from_json(%{
          "name" => "github",
          "transport" => "stdio",
          "command" => "npx",
          "cwd" => "${#{@token_var}}"
        })

      {:stdio, stdio_opts} = ServerConfig.to_anubis_client_opts(config)[:transport]

      assert stdio_opts[:cwd] == "/tmp/project"
      assert ServerConfig.to_json(config)["cwd"] == "${#{@token_var}}"
    end

    test "omits cwd from STDIO transport options when unset" do
      config =
        ServerConfig.from_json(%{
          "name" => "github",
          "transport" => "stdio",
          "command" => "npx"
        })

      {:stdio, stdio_opts} = ServerConfig.to_anubis_client_opts(config)[:transport]

      refute Keyword.has_key?(stdio_opts, :cwd)
    end

    test "handles a config struct created before :cwd existed" do
      config =
        ServerConfig.from_json(%{
          "name" => "github",
          "transport" => "stdio",
          "command" => "npx"
        })
        |> Map.delete(:cwd)

      assert ServerConfig.to_json(config)["cwd"] == nil
      assert {:stdio, _} = ServerConfig.to_anubis_client_opts(config)[:transport]
    end

    test "does not mutate the stored config, so templates are what gets persisted" do
      System.put_env(@token_var, "tok-123")

      config =
        ServerConfig.from_json(%{
          "name" => "github",
          "transport" => "stdio",
          "command" => "npx",
          "env" => %{"TOKEN" => "${#{@token_var}}"}
        })

      _opts = ServerConfig.to_anubis_client_opts(config)

      assert config.env == %{"TOKEN" => "${#{@token_var}}"}
      assert ServerConfig.to_json(config)["env"] == %{"TOKEN" => "${#{@token_var}}"}
    end
  end
end
