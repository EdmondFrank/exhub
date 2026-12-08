defmodule Exhub.Llm.Chain do
  alias LangChain.Chains.LLMChain
  alias LangChain.Utils.ChainResult
  alias LangChain.ChatModels.ChatOpenAI
  alias LangChain.ChatModels.ChatMistralAI
  alias LangChain.ChatModels.ChatGoogleAI
  alias LangChain.ChatModels.ChatAnthropic
  alias LangChain.LangChainError
  alias Exhub.Llm.LlmConfigServer
  alias Exhub.Router.TokenPool
  alias Exhub.TLSCompat
  require Logger

  def create_llm_chain do
    {:ok, config} = LlmConfigServer.get_default_llm_config()
    create_llm_chain_from_config(config)
  end

  def create_llm_chain(llm_name, opts \\ %{}) do
    {:ok, config} = LlmConfigServer.get_llm_config(llm_name)
    create_llm_chain_from_config(config, opts)
  end

  def execute(llm_chain, initial_messages) do
    initial_messages = Exhub.Redaction.redact_messages(initial_messages)
    llm_chain = maybe_apply_pool(llm_chain, initial_messages)

    case LLMChain.new!(llm_chain)
         |> LLMChain.add_messages(initial_messages)
         |> LLMChain.run(mode: :while_needs_response) do
      {:ok, updated_chain} ->
        updated_chain |> ChainResult.to_string()

      {:error, _, %LangChainError{message: message} = error} ->
        Logger.error("LLMChain.run failed: #{Exhub.Redaction.Scrub.scrub_error(error, 1_000)}")
        message
    end
  end

  def execute(llm_chain, initial_messages, functions, custom_context) do
    initial_messages = Exhub.Redaction.redact_messages(initial_messages)
    llm_chain = maybe_apply_pool(llm_chain, initial_messages, functions)

    case LLMChain.new!(Map.put(llm_chain, :custom_context, custom_context))
         |> LLMChain.add_tools(functions)
         |> LLMChain.add_messages(initial_messages)
         |> LLMChain.run(mode: :while_needs_response) do
      {:ok, updated_chain} ->
        updated_chain |> ChainResult.to_string()

      {:error, _, %LangChainError{message: message} = error} ->
        Logger.error("LLMChain.run failed: #{Exhub.Redaction.Scrub.scrub_error(error, 1_000)}")
        message
    end
  end

  def run(llm_chain, initial_messages, functions, custom_context, callbacks \\ %{}) do
    initial_messages = Exhub.Redaction.redact_messages(initial_messages)
    llm_chain = maybe_apply_pool(llm_chain, initial_messages, functions)
    chain = LLMChain.new!(Map.put(llm_chain, :custom_context, custom_context))
    # chain = if functions != [], do: LLMChain.add_tools(chain, functions), else: chain
    chain = LLMChain.add_messages(chain, initial_messages)
    chain = if map_size(callbacks) > 0, do: LLMChain.add_callback(chain, callbacks), else: chain
    LLMChain.run(chain)
  end

  def execute_with_schema(llm_chain, initial_messages, json_schema) do
    initial_messages = Exhub.Redaction.redact_messages(initial_messages)
    llm_chain = maybe_apply_pool(llm_chain, initial_messages)

    # Add response_format to the LLM configuration for structured output
    updated_llm =
      Map.put(llm_chain.llm, :response_format, %{
        type: "json_schema",
        json_schema: %{
          name: "improved_document",
          schema: json_schema,
          strict: true
        }
      })

    updated_chain = %{llm_chain | llm: updated_llm}

    case LLMChain.new!(updated_chain)
         |> LLMChain.add_messages(initial_messages)
         |> LLMChain.run(mode: :while_needs_response) do
      {:ok, updated_chain} ->
        updated_chain |> ChainResult.to_string()

      {:error, _, %LangChainError{message: message} = error} ->
        Logger.error(
          "LLMChain.run with schema failed: #{Exhub.Redaction.Scrub.scrub_error(error, 1_000)}"
        )

        {:error, message}
    end
  end

  defp create_llm_chain_from_config(config, opts \\ %{}) do
    [provider, model_name] = String.split(config[:model], "/", parts: 2)

    # Base configuration
    base_config =
      case provider do
        "google" ->
          %{endpoint: config[:api_base], model: model_name, api_key: config[:api_key]}

        "anthropic" ->
          %{
            endpoint: "#{config[:api_base]}/messages",
            model: model_name,
            api_key: config[:api_key]
          }

        _ ->
          %{
            endpoint: "#{config[:api_base]}/chat/completions",
            model: model_name,
            api_key: config[:api_key]
          }
      end

    # Merge user-provided options (max_tokens, temperature, stream, etc.)
    llm_config = Map.merge(base_config, opts)

    # `req_config` is the extension point chat models merge into their Req
    # request; it carries the TLS compat verify_fun down to Mint. Empty for the
    # providers whose struct has no such field. `put_new` keeps a
    # caller-supplied `req_config` in `opts` winning.
    llm_config = Map.put_new(llm_config, :req_config, TLSCompat.langchain_req_config(provider))

    # Create LLM struct with merged configuration
    llm =
      case provider do
        "google" -> ChatGoogleAI.new!(llm_config)
        "mistral" -> ChatMistralAI.new!(llm_config)
        "anthropic" -> ChatAnthropic.new!(llm_config)
        _ -> ChatOpenAI.new!(llm_config)
      end

    %{
      llm: llm,
      verbose: false
    }
  end

  # Swaps the llm api_key to the Gitee AI token-pool key when the pool
  # applies to the model and the request messages. No-op otherwise, keeping
  # the originally configured key untouched. The tool definitions are counted
  # towards the context estimate: they are sent with every request and are a
  # large part of an agent prompt.
  defp maybe_apply_pool(llm_chain, messages, tools \\ []) do
    with %{llm: %{model: model, api_key: current_key}} <- llm_chain,
         true <- is_binary(model),
         pooled_key when is_binary(pooled_key) <-
           TokenPool.resolve_langchain_key(model, messages,
             fallback: current_key,
             tools: tools
           ),
         true <- pooled_key != current_key do
      %{llm_chain | llm: Map.put(llm_chain.llm, :api_key, pooled_key)}
    else
      _ -> llm_chain
    end
  end
end
