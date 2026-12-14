# exhub-translate

The `exhub-translate` package provides translation functionality for Emacs using Exhub.

## Setup

Add the following to your Emacs configuration file (e.g., `~/.emacs.d/init.el`):
```elisp
(require 'exhub-translate)
```

## Custom Translation Model

Translations use `openai/HY-MT3-7B` (Tencent Hunyuan MT3 7B on the
Moark/Gitee AI catalog) by default — see `:exhub, :translate_llm` in
`config/config.exs`. A different model can be assigned to the
`exhub-translate` module:

- **Config file** (`config.exs` / `runtime.exs` / env-specific config):
  ```elixir
  config :exhub, translate_llm: "codestral/codestral-latest"
  ```
- **Environment variable** (`EXHUB_TRANSLATE_LLM`), read at runtime, e.g.:
  ```sh
  EXHUB_TRANSLATE_LLM=openai/deepseek-v4-flash
  ```

The value must be a model name from the Exhub `llms` config map (see
`Exhub.LLMModels.build_llms_config/1`). When no custom model is set — or the
configured name is not a valid LLM name — the default LLM model is used, so
existing behavior is unchanged.

## Prompt Design

The prompts in `Exhub.Llm.Translate` follow the "AI Expert" prompt format of
[Immersive Translate](https://github.com/immersive-translate/immersive-translate)
(their prompt corpus is public in
[immersive-translate/prompts](https://github.com/immersive-translate/prompts)).
Three parts of that format are reproduced here:

- **Native-translator framing.** The system prompt opens with "You are a
  professional *{target language}* native translator who needs to fluently
  translate text into *{target language}*", and the target arrives as a
  language *name* (`Simplified Chinese`, `Traditional Chinese`, `English`, …)
  rather than the code the frontend sends (`ZH`, `zh-TW`, `EN`) — see
  `Translate.language_name/1`.
- **A numbered rule list** — output only the translation (no preamble, no
  notes, no wrapping quotes or code fences), preserve code, identifiers,
  paths, URLs, numbers and format placeholders (`%s`, `{:ok, _}`, `${VAR}`),
  keep Markdown/HTML/org markup while translating only the prose, keep
  library/product/command names, preserve structure and sentence count, be
  idiomatic rather than word-for-word, and return the text unchanged when it
  is already in the target language.
- **An explicit input delimiter that ends the prompt.** The payload sits
  between `<<<` and `>>>` instead of a Markdown code fence, because translation
  input is often code or a docstring and the fence would be read as part of it.
  Nothing follows the closing delimiter: HY-MT3-7B is a 7B MT model and echoes
  any trailing instruction into the translation (a stray `>>>` plus "following
  the translation rules" appended to the output).

A `## Context` section (the Emacs analogue of Immersive Translate's page-title
/ page-summary hints) carries the buffer name — `lib/foo.rs`, `README.md`,
`*git-commit*` — so terminology follows the subject matter. It is wired from
`Exhub.ResponseHandlers.ExhubTranslate`, which already receives the buffer
name, and is omitted when blank.

`exhub-translate-fix-grammar` uses the same format against editing rules
instead of translation rules: fix only real errors, smallest change, no
rewrite/paraphrase/shorten, keep code and placeholders intact, respond in the
original language, return the text unchanged when it is already correct.

The grammar fixer also pins the answer to the input's script
(`Translate.source_language/1`): unpinned, HY-MT3-7B answered an already
correct Chinese sentence in Japanese. Han text is pinned to Chinese, kana to
Japanese, Hangul to Korean; Latin text is left to the rule list. The input is
delimited rather than quoted, since a quoted input comes back wrapped in
quotes.

## Usage

### Insert Translations

- `exhub-translate-insert`: Insert translation based on the current mode.
- `exhub-translate-insert-original-translation`: Insert original translation.
- `exhub-translate-insert-with-line`: Insert translation with line style.
- `exhub-translate-insert-with-underline`: Insert translation with underline style.
- `exhub-translate-insert-with-camel`: Insert translation with camel case style.

### Replace Translations

- `exhub-translate-replace`: Replace the current symbol with its English translation.
- `exhub-translate-replace-with-line`: Replace with line style.
- `exhub-translate-replace-with-underline`: Replace with underline style.
- `exhub-translate-replace-with-camel`: Replace with camel case style.
- `exhub-translate-replace-zh`: Translate and replace the selected region to Chinese.

### Fix Grammar

- `exhub-translate-fix-grammar`: Fix grammar and spelling errors in the selected region (or symbol at point). Removes the original text and replaces it with the corrected version — minimal changes only, preserving the original meaning, tone, style, and language (inspired by the "Fix Grammar & Spelling" mode of the Ai-rewrite extension). Uses the same `:exhub, :translate_llm` model selection as translations.

### Posframe Translation

- `exhub-translate-posframe`: Show translation in a posframe.

The frame is sized to the translation instead of growing with it: the width
hugs the longest line (clamped to `exhub-translate-posframe-min-width`, 24, and
`exhub-translate-posframe-max-width`, 80 columns) and longer text **wraps** at
that width — previously the text was passed as `:string`, which is measured as
one long line, so a long translation produced a frame as wide as the screen.
The height is measured by posframe itself — `:max-height` is passed, never
`:height`. Wrapped lines cannot be counted from character widths: `word-wrap`
breaks at word boundaries and leaves the tail of every line unused, so an
arithmetic estimate undercounts word-heavy text (11 lines computed against 14
rendered for the same paragraph) and cut the translation off.

A translation taller than `exhub-translate-posframe-max-height` (80 lines, also
capped to the parent frame) is shown in the `*Translation Results*` window
instead of the frame — a child frame cannot scroll, so it would otherwise be
clipped. That case is detected by comparing the posframe window's `window-end`
with the end of the text. Both displays are dismissed by the next key press,
and terminal Emacs (where posframe is unavailable) always uses the window.
