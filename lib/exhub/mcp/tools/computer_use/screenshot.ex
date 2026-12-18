defmodule Exhub.MCP.Tools.ComputerUse.Screenshot do
  @moduledoc "MCP Tool: screenshot"
  alias Exhub.MCP.ComputerUse.{Backend, Helpers, Ocr, Selectors}
  use Anubis.Server.Component, type: :tool

  def name, do: "screenshot"

  @impl true
  def description do
    "Capture an app window as JPEG (occlusion-proof). Saves to output or a temp path and returns saved_to + pixel→point mapping. selector captures that element's region; ocr=true returns local Vision OCR text instead of an image."
  end

  schema do
    field(:app, :string, description: "Application name")
    field(:pid, :integer, description: "Process ID (alternative to app)")
    field(:output, :string, description: "File path to save the image (default: temp file)")

    field(:ocr, :boolean,
      description:
        "Run local macOS Vision OCR on the saved image; returns OCR text and saved_to path",
      default: false
    )

    field(:selector, :string,
      description: "selector resolved locally; captures that element's frame region"
    )

    field(:whole_screen, :boolean, description: "nanocua: capture the display", default: false)
    field(:x, :any, description: "nanocua: region x (screen points)")
    field(:y, :any, description: "nanocua: region y (screen points)")
    field(:width, :any, description: "nanocua: region width (screen points)")
    field(:height, :any, description: "nanocua: region height (screen points)")
    field(:max_size, :integer, description: "nanocua: max image dimension in px")
  end

  @impl true
  def execute(params, frame) do
    res =
      with {:ok, region} <- resolve_region(params) do
        args =
          Helpers.compact(%{
            "app" => params[:app],
            "pid" => params[:pid],
            "whole_screen" => params[:whole_screen],
            "x" => region[:x],
            "y" => region[:y],
            "width" => region[:width],
            "height" => region[:height],
            "max_size" => params[:max_size]
          })

        case Backend.nanocua("screenshot", args) do
          {:ok, %{images: [img | _]} = r} -> capture_and_save(r, img, params)
          {:ok, r} -> {:ok, r}
          {:error, msg} -> {:error, msg}
        end
      end

    {:reply, Helpers.to_response(res), frame}
  end

  defp resolve_region(params) do
    if is_binary(params[:selector]) and params[:selector] != "" do
      with {:ok, el} <- Selectors.first(params, params[:selector]) do
        case el.frame do
          nil ->
            {:error, "matched element has no frame: #{Selectors.describe(el)}"}

          {x, y, w, h} ->
            {:ok, %{x: x, y: y, width: w, height: h}}
        end
      end
    else
      {:ok, %{x: params[:x], y: params[:y], width: params[:width], height: params[:height]}}
    end
  end

  defp capture_and_save(res, img, params) do
    path = output_path(params[:output], ".jpg")

    with true <- is_binary(img.data),
         {:ok, bin} <- Base.decode64(img.data),
         :ok <- File.mkdir_p(Path.dirname(path)),
         :ok <- File.write(path, bin) do
      if params[:ocr] do
        run_ocr(res, path)
      else
        suffix = if res.text in [nil, ""], do: "", else: "\n"
        {:ok, %{res | text: (res.text || "") <> suffix <> "saved_to: " <> path}}
      end
    else
      _ ->
        if params[:ocr],
          do: {:error, "screenshot captured but could not be saved to #{path}"},
          else: {:ok, res}
    end
  end

  defp run_ocr(res, path) do
    case Ocr.recognize(path) do
      {:ok, text} ->
        body = if text == "", do: "(no text recognized)", else: text
        {:ok, %{res | text: body <> "\nsaved_to: " <> path, images: []}}

      {:error, reason} ->
        {:error, "Vision OCR failed: #{format_reason(reason)} (image saved_to: #{path})"}
    end
  end

  defp format_reason(r) when is_binary(r), do: r
  defp format_reason(r), do: inspect(r)

  defp output_path(nil, ext) do
    dir = Path.join(System.tmp_dir!(), "exhub-computer-use")
    File.mkdir_p(dir)
    Path.join(dir, "screenshot-#{System.os_time(:millisecond)}#{ext}")
  end

  defp output_path(path, _ext) when is_binary(path), do: Path.expand(path)
end
