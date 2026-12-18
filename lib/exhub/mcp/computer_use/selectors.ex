defmodule Exhub.MCP.ComputerUse.Selectors do
  @moduledoc """
  Minimal selector matching over nanocua `get_ui_tree` output.

  Supported selector forms:
    * role token: `button`, `Button/StandardWindow`, `statictext`
    * attribute filters: `button[title="Send"]`, `[desc="Close"]`, `[value="abc"]`
    * substring filters: `[title*="周报"]`, `[text*="周报"]` (text = title/desc/value)
    * bare text (anything not starting with an ASCII role token): `周报-51`

  A selector resolves against the current accessibility tree to an element map
  with `:ref`, `:role`, `:title`, `:desc`, `:value`, `:frame`, `:raw` and flags.
  """

  alias Exhub.MCP.ComputerUse.{Backend, Helpers}

  @type element :: %{
          required(:ref) => integer(),
          required(:role) => String.t(),
          required(:title) => String.t() | nil,
          required(:desc) => String.t() | nil,
          required(:value) => String.t() | nil,
          required(:frame) => {integer(), integer(), integer(), integer()} | nil,
          required(:raw) => String.t(),
          optional(:disabled) => boolean(),
          optional(:focused) => boolean(),
          optional(:selected) => boolean()
        }

  @doc "Fetches the tree for params and returns the first element matching selector."
  def first(params, selector, max_nodes \\ 1000) do
    args =
      Helpers.compact(%{"app" => params[:app], "pid" => params[:pid], "max_nodes" => max_nodes})

    case Backend.nanocua("get_ui_tree", args) do
      {:ok, %{text: text}} ->
        case find(text, selector) do
          [] -> {:error, "selector matched no element: #{selector}"}
          [el | _] -> {:ok, el}
        end

      {:error, _} = err ->
        err
    end
  end

  @doc "Returns all elements matching selector in tree order."
  @spec find(String.t(), String.t()) :: [element()]
  def find(tree_text, selector) when is_binary(tree_text) and is_binary(selector) do
    {role, filters, text} = parse_selector(selector)

    tree_text
    |> parse_tree()
    |> Enum.filter(&match?(&1, role, filters, text))
  end

  @doc "Parses nanocua get_ui_tree text into element maps."
  @spec parse_tree(String.t()) :: [element()]
  def parse_tree(tree_text) do
    tree_text
    |> String.split("\n")
    |> Enum.flat_map(fn line ->
      case parse_line(line) do
        nil -> []
        el -> [el]
      end
    end)
  end

  defp parse_line(line) do
    case Regex.run(~r/^\s*\[(\d+)\]\s+(\S+)(.*)$/, line) do
      [_, ref, role, rest] ->
        %{
          ref: String.to_integer(ref),
          role: role,
          role_leaf: role |> String.split("/") |> List.last(),
          title: extract_title(rest),
          desc: extract_kv(rest, "desc"),
          value: extract_kv(rest, "value"),
          frame: extract_frame(rest),
          disabled: String.contains?(rest, "disabled"),
          focused: String.contains?(rest, "focused"),
          selected: String.contains?(rest, "selected"),
          raw: line
        }

      _ ->
        nil
    end
  end

  defp extract_title(rest) do
    case Regex.run(~r/^\s*"([^"]*)"/, rest) do
      [_, title] -> title
      _ -> nil
    end
  end

  defp extract_kv(rest, key) do
    case Regex.run(~r/#{key}="([^"]*)"/, rest) do
      [_, v] -> v
      _ -> nil
    end
  end

  defp extract_frame(rest) do
    case Regex.run(~r/@(-?\d+),(-?\d+)\s+(\d+)x(\d+)/, rest) do
      [_, x, y, w, h] ->
        {String.to_integer(x), String.to_integer(y), String.to_integer(w), String.to_integer(h)}

      _ ->
        nil
    end
  end

  @known_roles MapSet.new([
                 "button",
                 "statictext",
                 "textfield",
                 "textarea",
                 "link",
                 "image",
                 "group",
                 "heading",
                 "window",
                 "standardwindow",
                 "list",
                 "contentlist",
                 "radiobutton",
                 "radiobuttongroup",
                 "tabbutton",
                 "checkbox",
                 "webarea",
                 "menuitem",
                 "dialog",
                 "applicationdialog",
                 "cell",
                 "row",
                 "table",
                 "scrollarea",
                 "toolbar",
                 "popupbutton",
                 "combobox",
                 "slider",
                 "switch",
                 "tabgroup",
                 "document",
                 "menu",
                 "application"
               ])

  defp parse_selector(selector) do
    sel = String.trim(selector)

    {role, rest} =
      case Regex.run(~r/^([A-Za-z][A-Za-z0-9_\/]*)(.*)$/, sel) do
        [_, token, rest] ->
          leaf = token |> String.split("/") |> List.last() |> String.downcase()

          if String.starts_with?(rest, "[") or String.contains?(token, "/") or
               MapSet.member?(@known_roles, leaf) do
            {token, rest}
          else
            {nil, sel}
          end

        _ ->
          {nil, sel}
      end

    filters = parse_filters(rest)
    text = if role == nil and filters == [], do: sel, else: nil
    {role, filters, text}
  end

  defp parse_filters(rest) do
    Regex.scan(~r/\[([A-Za-z_]+)\s*([*^$~]?=)\s*"([^"]*)"\]/, rest)
    |> Enum.map(fn [_, key, op, value] -> {String.downcase(key), op, value} end)
  end

  defp match?(el, role, filters, text) do
    role_ok?(el, role) and filters_ok?(el, filters) and text_ok?(el, text)
  end

  defp role_ok?(_el, nil), do: true

  defp role_ok?(el, role) do
    r = String.downcase(role)
    String.downcase(el.role) == r or String.downcase(el.role_leaf) == r
  end

  defp filters_ok?(el, filters) do
    Enum.all?(filters, fn {key, op, value} ->
      actual = attribute(el, key)

      case op do
        "*=" ->
          is_binary(actual) and
            String.contains?(String.downcase(actual), String.downcase(value))

        _ ->
          actual == value
      end
    end)
  end

  defp text_ok?(_el, nil), do: true

  defp text_ok?(el, text) do
    needle = String.downcase(text)

    [el.title, el.desc, el.value]
    |> Enum.any?(fn v -> is_binary(v) and String.contains?(String.downcase(v), needle) end)
  end

  @doc "Returns an attribute value from an element."
  def attribute(el, key) when is_binary(key) do
    case String.downcase(key) do
      "role" -> el.role
      "title" -> el.title
      "desc" -> el.desc
      "description" -> el.desc
      "value" -> el.value
      "text" -> el.title || el.desc || el.value
      "ref" -> Integer.to_string(el.ref)
      "reference" -> Integer.to_string(el.ref)
      "frame" -> format_frame(el.frame)
      "position" -> format_pos(el.frame)
      "x" -> frame_part(el.frame, 0)
      "y" -> frame_part(el.frame, 1)
      "width" -> frame_part(el.frame, 2)
      "height" -> frame_part(el.frame, 3)
      "disabled" -> to_string(el.disabled)
      "focused" -> to_string(el.focused)
      "selected" -> to_string(el.selected)
      _ -> nil
    end
  end

  @doc "Center point of an element frame."
  def center(%{frame: {x, y, w, h}}), do: {div(x + w, 2), div(y + h, 2)}
  def center(_), do: nil

  @doc "Human-readable summary for tool results."
  def describe(el) do
    label = el.title || el.desc || el.value || "(#{el.role})"
    "ref=#{el.ref} role=#{el.role} text=#{inspect(label)}"
  end

  defp format_frame(nil), do: nil
  defp format_frame({x, y, w, h}), do: "#{x},#{y} #{w}x#{h}"
  defp format_pos(nil), do: nil
  defp format_pos({x, y, _, _}), do: "#{x},#{y}"
  defp frame_part(nil, _), do: nil
  defp frame_part({x, y, w, h}, i), do: Enum.at([x, y, w, h], i)
end
