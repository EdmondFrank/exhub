defmodule Exhub.MCP.ImageGenServer do
  @moduledoc """
  MCP Server for AI image generation via Gitee AI.

  Exposes the `image_gen` tool which generates images from text descriptions
  and the `i2i` tool which generates images guided by existing image(s), both
  using the Gitee AI image generation API (OpenAI-compatible).

  Supported models: Qwen-Image 2.0, Wan 2.7, GLM-Image, FLUX.2-klein,
  FLUX.1-Kontext, MiniMax H3-Image, LongCat-Image, and more.

  The server uses HTTP transport and can be accessed at the /image-gen/mcp endpoint.
  """

  use Anubis.Server,
    name: "exhub-image-gen-server",
    version: "1.0.0",
    capabilities: [:tools]

  component(Exhub.MCP.Tools.ImageGen)
  component(Exhub.MCP.Tools.I2I)

  @impl true
  def init(client_info, frame) do
    _ = client_info
    {:ok, frame}
  end

  @impl true
  def handle_request(request, frame) do
    Exhub.MCP.ServerHelpers.handle_request_with_filtered_tools(__MODULE__, request, frame)
  end
end
