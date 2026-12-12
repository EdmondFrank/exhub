defmodule Exhub.Redaction.VaultTest do
  use ExUnit.Case, async: false

  alias Exhub.Redaction.Vault

  setup do
    previous = Application.get_env(:exhub, Vault)
    Application.put_env(:exhub, Vault, enabled: true, min_secret_len: 4, exclude_keys: [])
    :persistent_term.erase({Vault, :entries})

    on_exit(fn ->
      case previous do
        nil -> Application.delete_env(:exhub, Vault)
        value -> Application.put_env(:exhub, Vault, value)
      end

      :persistent_term.erase({Vault, :entries})
    end)

    :ok
  end

  defp load(pairs), do: Vault.load_entries(pairs)

  describe "mask_term/1" do
    test "masks a stored value with its key" do
      load([{"OPENAI_API_KEY", "sk-secret-value"}])

      assert Vault.mask_term("key sk-secret-value!") ==
               "key [REDACTED:OPENAI_API_KEY]!"
    end

    test "longest value wins so a nested secret is masked whole" do
      load([{"SHORT", "sk-abc"}, {"LONG", "sk-abcdef"}])

      assert Vault.mask_term("a sk-abcdef b sk-abc c") ==
               "a [REDACTED:LONG] b [REDACTED:SHORT] c"
    end

    test "masks adjacent and repeated occurrences" do
      load([{"K", "abcd"}])
      assert Vault.mask_term("abcdabcd") == "[REDACTED:K][REDACTED:K]"
    end

    test "ignores values below min_secret_len" do
      load([{"PIN", "123"}])
      assert Vault.mask_term("pin=123") == "pin=123"
    end

    test "is idempotent" do
      load([{"K", "secret-value"}])
      once = Vault.mask_term("x secret-value y")
      assert Vault.mask_term(once) == once
    end

    test "masks nested strings but keeps map keys and structure" do
      load([{"TOKEN", "top-secret"}])

      term = %{
        "content" => [%{"type" => "text", "text" => "value top-secret"}],
        "isError" => false
      }

      assert Vault.mask_term(term) == %{
               "content" => [%{"type" => "text", "text" => "value [REDACTED:TOKEN]"}],
               "isError" => false
             }
    end

    test "skips image and audio payloads" do
      load([{"TOKEN", "top-secret"}])
      part = %{"type" => "image", "data" => "top-secret", "mimeType" => "image/png"}
      assert Vault.mask_term(part) == part
    end

    test "is a no-op when disabled" do
      load([{"K", "secret-value"}])
      Application.put_env(:exhub, Vault, enabled: false, min_secret_len: 4, exclude_keys: [])
      assert Vault.mask_term("secret-value") == "secret-value"
    end

    test "does not mask the OS identity (a password equal to the login name)" do
      original = System.get_env("USER")
      System.put_env("USER", "identity-user")

      on_exit(fn ->
        if original, do: System.put_env("USER", original), else: System.delete_env("USER")
      end)

      load([{"PASSWORD", "identity-user"}])
      assert Vault.mask_term("hi identity-user") == "hi identity-user"
    end

    test "excludes configured keys" do
      Application.put_env(:exhub, Vault,
        enabled: true,
        min_secret_len: 4,
        exclude_keys: ["HTTP_URL"]
      )

      load([{"HTTP_URL", "http://host"}, {"TOKEN", "secret-value"}])

      assert Vault.mask_term("http://host secret-value") ==
               "http://host [REDACTED:TOKEN]"
    end
  end
end
