defmodule Exhub.RedactionTest do
  use ExUnit.Case, async: true

  alias Exhub.Redaction

  # The store may or may not be running depending on test order: with it the
  # id is a counter, without it a six-hex digest. Both are placeholders.
  defp placeholder?(text, kind), do: Regex.match?(~r/\[#{kind}_[A-Za-z0-9]+\]/, text)

  defp rewrite(text) do
    redacted = Redaction.redact(text)
    assert redacted != text, "expected #{inspect(text)} to be redacted"
    redacted
  end

  describe "has_match?/1" do
    test "is false for clean prose and code" do
      refute Redaction.has_match?("defmodule Foo do\n  def bar, do: :ok\nend")
      refute Redaction.has_match?("exploring")
    end

    test "is true when an email is present" do
      assert Redaction.has_match?("contact alice@corp.com")
    end
  end

  describe "performance" do
    test "a long token run with no email stays cheap (no quadratic backtracking)" do
      # ~192 KB of hex: real prompts carry hashes, JWTs and base64 blobs. The
      # unbounded local-part `[...]+` before a required `@` used to rescan to
      # end-of-string at every start position, taking ~14 s here.
      text = String.duplicate("deadbeef0123456789abcdef", 8_000)

      task = Task.async(fn -> Redaction.has_match?(text) end)

      assert Task.await(task, 5_000) == false
    end
  end

  describe "clean text" do
    test "is returned unchanged (same binary)" do
      text = "defmodule Foo do\n  def bar(socket), do: {:ok, socket}\nend"
      assert Redaction.redact(text) == text
    end

    test "does not touch code identifiers that merely look sensitive" do
      for text <- [
            ~s(user_email = "alice"),
            ~s(max_tokens: 8192),
            ~s(tokens_used = 42),
            "released 2026-12-08T15:20:31.637",
            "version 1.2.3",
            "550e8400-e29b-41d4-a716-446655440000",
            "1234 5678 9012 3456"
          ] do
        assert Redaction.redact(text) == text, "expected #{inspect(text)} to survive"
      end
    end

    test "leaves allowlisted dev and git domains alone" do
      for text <- ["git@github.com", "alice@example.com", "bob@sub.example.org"] do
        assert Redaction.redact(text) == text
      end
    end
  end

  describe "emails" do
    test "are replaced and the domain part is swallowed" do
      out = rewrite("mail alice@corp.com today")

      assert placeholder?(out, "EMAIL")
      refute out =~ "alice@corp.com"
      assert out =~ "mail "
      assert out =~ " today"
    end

    test "the same address keeps the same placeholder" do
      first = rewrite("alice@corp.com")
      second = rewrite("again alice@corp.com")
      assert first in String.split(second)
    end
  end

  describe "cards" do
    test "Luhn-valid numbers are redacted" do
      out = rewrite("card 4111 1111 1111 1111 expires later")
      assert placeholder?(out, "CARD")
      refute out =~ "4111"
    end

    test "a number that fails Luhn is kept" do
      assert Redaction.redact("ref 1234 5678 9012 3456 ok") == "ref 1234 5678 9012 3456 ok"
    end
  end

  describe "phones" do
    test "international and local forms are redacted" do
      for text <- ["call +1 (415) 555-2671", "call 415-555-2671", "call +7 916 123-45-67"] do
        out = rewrite(text)
        assert placeholder?(out, "PHONE"), "expected #{inspect(text)} to be redacted"
      end
    end
  end

  describe "ids" do
    test "an SSN is redacted" do
      out = rewrite("ssn 123-45-6789 on file")
      assert placeholder?(out, "ID")
      refute out =~ "123-45-6789"
    end

    test "a labelled passport number is redacted" do
      out = rewrite("passport number: AB1234567")
      assert placeholder?(out, "ID")
      refute out =~ "AB1234567"
    end
  end

  describe "tokens" do
    test "key=value assignments redact the value only" do
      out = rewrite("api_key = sk-abcdefghijklmnopqrst")
      assert placeholder?(out, "TOKEN")
      assert out =~ "api_key = "
      refute out =~ "sk-abcdefghijklmnopqrst"
    end

    test "a Bearer token is redacted" do
      out = rewrite("Authorization: Bearer abcdefghijklmnopqrstuvwxyz012345")
      assert placeholder?(out, "TOKEN")
      refute out =~ "abcdefghijklmnopqrstuvwxyz012345"
    end

    test "prefixed provider tokens are redacted" do
      for token <- [
            "ghp_0123456789abcdefghijABCDEFGHIJ0123",
            "glpat-0123456789abcdefghij",
            "AKIAIOSFODNN7EXAMPLE"
          ] do
        out = rewrite("token #{token} done")
        assert placeholder?(out, "TOKEN")
        refute out =~ token
      end
    end
  end

  describe "idempotence" do
    test "redact/1 is stable on its own output" do
      text = "alice@corp.com +1 415 555 2671 card 4111 1111 1111 1111"
      once = Redaction.redact(text)
      assert Redaction.redact(once) == once
      assert once != text
    end
  end

  describe "redact_body/1" do
    test "redacts message content and keeps the rest of the request intact" do
      body = %{
        "model" => "kimi-k2.6",
        "messages" => [
          %{"role" => "system", "content" => "You help alice@corp.com"},
          %{
            "role" => "user",
            "content" => "call +1 (415) 555-2671",
            "tool_calls" => [
              %{"id" => "c1", "function" => %{"arguments" => "{\"to\":\"alice@corp.com\"}"}}
            ]
          }
        ],
        "temperature" => 0.2
      }

      out = Redaction.redact_body(body)

      assert out["model"] == "kimi-k2.6"
      assert out["temperature"] == 0.2
      assert placeholder?(out["messages"] |> hd() |> Map.fetch!("content"), "EMAIL")
      assert placeholder?(Enum.at(out["messages"], 1)["content"], "PHONE")

      # Tool-call arguments round-trip untouched: they are machine-consumed.
      assert Enum.at(out["messages"], 1)["tool_calls"]
             |> hd()
             |> get_in(["function", "arguments"]) =~
               "alice@corp.com"
    end

    test "accepts a string system prompt" do
      out = Redaction.redact_body(%{"system" => "reply to bob@corp.com", "messages" => []})
      assert placeholder?(out["system"], "EMAIL")
    end

    test "leaves a clean body structurally identical" do
      body = %{"model" => "kimi-k2.6", "messages" => [%{"role" => "user", "content" => "hello"}]}
      assert Redaction.redact_body(body) == body
    end

    test "passes non-map bodies through" do
      assert Redaction.redact_body("text") == "text"
      assert Redaction.redact_body(nil) == nil
    end
  end

  describe "redact_content/1" do
    test "redacts text parts" do
      parts = [
        %{"type" => "text", "text" => "ping alice@corp.com"},
        %{"type" => "image_url", "image_url" => %{"url" => "https://cdn.example/img.png"}}
      ]

      assert [text_part, image_part] = Redaction.redact_content(parts)
      assert placeholder?(text_part["text"], "EMAIL")
      assert image_part["type"] == "image_url"
    end

    test "drops an image URL carrying credentials" do
      parts = [
        %{"type" => "image_url", "image_url" => %{"url" => "https://u:p@cdn.example/img.png"}}
      ]

      assert Redaction.redact_content(parts) == []
    end

    test "drops an image URL with a token query parameter" do
      url = "https://cdn.example/img.png?X-Amz-Signature=deadbeef&token=abc"
      assert Redaction.drop_credentialed_url?(url)
      refute Redaction.drop_credentialed_url?("https://cdn.example/img.png?width=100")
    end
  end

  describe "redact_messages/1" do
    test "redacts LangChain message structs" do
      message = LangChain.Message.new!(%{role: :user, content: "email alice@corp.com"})
      [out] = Redaction.redact_messages([message])

      assert %LangChain.Message{} = out
      assert [%LangChain.Message.ContentPart{type: :text, content: text}] = out.content
      assert placeholder?(text, "EMAIL")
    end

    test "leaves tool-call-only messages alone" do
      message = LangChain.Message.new!(%{role: :assistant, content: "", tool_calls: []})
      assert Redaction.redact_messages([message]) == [message]
    end
  end

  describe "placeholder/2" do
    test "is stable for the same value" do
      assert Redaction.placeholder(:EMAIL, "alice@corp.com") ==
               Redaction.placeholder(:EMAIL, "alice@corp.com")
    end

    test "differs across values and kinds" do
      refute Redaction.placeholder(:EMAIL, "alice@corp.com") ==
               Redaction.placeholder(:EMAIL, "bob@corp.com")

      refute Redaction.placeholder(:EMAIL, "same") == Redaction.placeholder(:PHONE, "same")
    end
  end
end
