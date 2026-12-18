defmodule Exhub.MCP.ComputerUse.Ocr do
  @moduledoc """
  Local macOS Vision OCR for screenshots saved to disk.

  Uses the system Vision framework through a small Swift program (compiled
  once with `swiftc` and cached under the temp dir). No network calls and no
  macOS Accessibility/Screen Recording permission is needed for OCR itself —
  the image has already been captured by nanocua.
  """

  @swift_source """
  import Foundation
  import Vision
  import AppKit

  guard CommandLine.arguments.count > 1 else { exit(2) }
  let path = CommandLine.arguments[1]
  guard let img = NSImage(contentsOfFile: path),
        let tiff = img.tiffRepresentation,
        let rep = NSBitmapImageRep(data: tiff),
        let cg = rep.cgImage else {
    FileHandle.standardError.write("cannot load image\\n".data(using: .utf8)!)
    exit(1)
  }
  let request = VNRecognizeTextRequest()
  request.recognitionLevel = .accurate
  request.usesLanguageCorrection = true
  request.recognitionLanguages = ["zh-Hans", "en-US"]
  let handler = VNImageRequestHandler(cgImage: cg, options: [:])
  do {
    try handler.perform([request])
    for obs in (request.results ?? []) {
      if let top = obs.topCandidates(1).first { print(top.string) }
    }
  } catch {
    FileHandle.standardError.write("ocr failed: \\(error)\\n".data(using: .utf8)!)
    exit(1)
  }
  """

  @spec recognize(String.t()) :: {:ok, String.t()} | {:error, String.t()}
  def recognize(path) when is_binary(path) do
    if File.regular?(path) do
      case ensure_runner() do
        {:ok, {exe, args}} ->
          case System.cmd(exe, args ++ [path], stderr_to_stdout: false) do
            {out, 0} -> {:ok, String.trim(out)}
            {out, status} -> {:error, "vision ocr exited #{status}: #{String.trim(out)}"}
          end

        {:error, reason} ->
          {:error, reason}
      end
    else
      {:error, "image not found: #{path}"}
    end
  end

  defp ensure_runner do
    dir = Path.join(System.tmp_dir!(), "exhub-computer-use")
    bin = Path.join(dir, "vision-ocr")
    src = Path.join(dir, "vision-ocr.swift")

    if File.regular?(bin) do
      {:ok, {bin, []}}
    else
      File.mkdir_p!(dir)

      case File.write(src, @swift_source) do
        :ok -> compile_or_interpret(src, bin)
        {:error, reason} -> {:error, "could not write OCR helper: #{inspect(reason)}"}
      end
    end
  end

  defp compile_or_interpret(src, bin) do
    swiftc = System.find_executable("swiftc") || "/usr/bin/swiftc"
    tmp_bin = bin <> "." <> Integer.to_string(System.unique_integer([:positive]))

    case System.cmd(swiftc, ["-O", src, "-o", tmp_bin], stderr_to_stdout: true) do
      {_, 0} ->
        _ = File.rename(tmp_bin, bin)
        {:ok, {bin, []}}

      {out, _status} ->
        _ = File.rm(tmp_bin)
        swift = System.find_executable("swift") || "/usr/bin/swift"

        if File.regular?(swift) do
          {:ok, {swift, [src]}}
        else
          {:error, "swiftc failed and swift is unavailable: #{String.trim(out)}"}
        end
    end
  end
end
