defmodule Exhub.Redaction.StoreTest do
  use ExUnit.Case, async: false

  alias Exhub.Redaction
  alias Exhub.Redaction.Store

  setup do
    start_supervised!(Store)
    original = Application.get_env(:exhub, Redaction)

    on_exit(fn ->
      case original do
        nil -> Application.delete_env(:exhub, Redaction)
        value -> Application.put_env(:exhub, Redaction, value)
      end
    end)

    :ok
  end

  test "hands out stable counter ids for the same value" do
    assert {:ok, id} = Store.intern("EMAIL", "alice@corp.com")
    assert {:ok, ^id} = Store.intern("EMAIL", "alice@corp.com")
    assert is_integer(id) and id > 0
  end

  test "different values and kinds get different ids" do
    {:ok, a} = Store.intern("EMAIL", "alice@corp.com")
    {:ok, b} = Store.intern("EMAIL", "bob@corp.com")
    {:ok, c} = Store.intern("PHONE", "alice@corp.com")

    assert length(Enum.uniq([a, b, c])) == 3
  end

  test "placeholders read as KIND_n" do
    assert Redaction.placeholder(:EMAIL, "alice@corp.com") =~ ~r/\A\[EMAIL_\d+\]\z/
  end

  test "keeps the same placeholder across calls through the public API" do
    first = Redaction.redact("mail alice@corp.com")
    second = Redaction.redact("again alice@corp.com")
    placeholder = first |> String.split(" ") |> List.last()
    assert placeholder in String.split(second)
  end

  test "identities beyond max_identity_entries collapse to KIND_0" do
    Application.put_env(:exhub, Redaction, max_identity_entries: 2)

    assert {:ok, 1} = Store.intern("EMAIL", "one@corp.com")
    assert {:ok, 2} = Store.intern("EMAIL", "two@corp.com")
    assert {:ok, 0} = Store.intern("EMAIL", "three@corp.com")

    # Existing identities keep their stable id.
    assert {:ok, 1} = Store.intern("EMAIL", "one@corp.com")
  end

  test "reset/0 rotates the key and clears identities" do
    {:ok, before_reset} = Store.intern("EMAIL", "alice@corp.com")
    fingerprint_before = Store.fingerprint("alice@corp.com")

    :ok = Store.reset()

    assert Store.fingerprint("alice@corp.com") != fingerprint_before
    assert {:ok, 1} = Store.intern("EMAIL", "alice@corp.com")
    assert before_reset != 0
  end

  test "fingerprints never contain the plaintext" do
    fingerprint = Store.fingerprint("alice@corp.com")
    assert byte_size(fingerprint) == 16
    refute fingerprint =~ "alice"
  end
end
