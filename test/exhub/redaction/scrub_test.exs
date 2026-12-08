defmodule Exhub.Redaction.ScrubTest do
  use ExUnit.Case, async: true

  alias Exhub.Redaction.Scrub

  describe "scrub_secrets/1" do
    test "redacts a Bearer token, keeping a four-character hint" do
      out = Scrub.scrub_secrets("Authorization: Bearer abcdefghijklmnopqrstuvwxyz012345")
      assert out =~ "Bearer [REDACTED:2345]"
      refute out =~ "abcdefghijklmnopqrstuvwxyz"
    end

    test "redacts a key=value assignment" do
      out = Scrub.scrub_secrets(~s(api_key = sk-abcdefghijklmnopqrst))
      assert out =~ "api_key = [REDACTED:qrst]"
      refute out =~ "sk-abcdefghijklmnopqrst"
    end

    test "redacts prefix tokens" do
      out = Scrub.scrub_secrets("ghp_0123456789abcdefghijABCDEFGHIJ0123")
      assert out == "[REDACTED:0123]"
    end

    test "is a no-op on clean text" do
      text = "Upstream request failed: status=402, body=%{\"error\" => \"budget\"}"
      assert Scrub.scrub_secrets(text) == text
    end

    test "passes non-binary values through" do
      assert Scrub.scrub_secrets(nil) == nil
    end
  end

  describe "scrub_headers/1" do
    test "masks credential headers in a map" do
      headers = %{"Authorization" => "Bearer abc", "content-type" => "application/json"}
      out = Scrub.scrub_headers(headers)

      assert out["Authorization"] == "***REDACTED***"
      assert out["content-type"] == "application/json"
    end

    test "masks atom-keyed tuples in a list" do
      out = Scrub.scrub_headers([{:authorization, "Bearer abc"}, {"accept", "text/event-stream"}])
      assert out == [{:authorization, "***REDACTED***"}, {"accept", "text/event-stream"}]
    end
  end

  describe "scrub_error/2" do
    test "scrubs and caps at the default length" do
      message = "HTTP 401: " <> String.duplicate("x", 500)
      out = Scrub.scrub_error(message)

      assert String.length(out) <= 201
      assert String.ends_with?(out, "…")
    end

    test "scrubs secrets before capping" do
      out = Scrub.scrub_error("bad key sk-abcdefghijklmnopqrst", 200)
      refute out =~ "sk-abcdefghijklmnopqrst"
    end

    test "inspects non-binary reasons" do
      assert Scrub.scrub_error({:error, :timeout}) =~ "timeout"
    end
  end

  test "memory secret scanning shares the scrubber but drops the hint" do
    assert Exhub.Memory.SecretScan.redact("ghp_0123456789abcdefghijABCDEFGHIJ0123") ==
             "[REDACTED]"
  end

  test "hint: false yields the bare placeholder" do
    assert Scrub.scrub_secrets("Bearer abcdefghijklmnopqrstuvwxyz012345", hint: false) ==
             "Bearer [REDACTED]"
  end
end
