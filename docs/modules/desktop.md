# Desktop MCP Server

## Overview

The Desktop MCP Server provides a set of MCP (Model Context Protocol) tools that give an LLM agent direct access to the local filesystem and process management. These tools enable reading, writing, searching, and manipulating files and directories on the host system.

All tool responses are TOON-encoded (not JSON) to reduce token consumption by 30–60%, while maintaining full readability and semantic equivalence. If TOON encoding fails for any reason, the system automatically falls back to JSON encoding.

## Architecture

- **Tool modules**: All tools live under `Exhub.MCP.Tools.Desktop.*`
- **Shared helpers**: `Exhub.MCP.Desktop.Helpers` provides common utilities:
  - `toon_response/2` — Encodes a map as TOON text and adds it to a tool response
  - `expand_path/1` — Resolves `~` and `~/...` to the user home directory; passes other paths through unchanged
- **Tool structure**: Each tool uses `use Anubis.Server.Component, type: :tool` and implements:
  - `name/0` — Returns the tool name string
  - `description/0` — Returns a detailed description string
  - `schema/1` — Defines parameter schema with types, defaults, and descriptions
  - `execute/2` — Executes the tool logic, returning `{:reply, resp, frame}`

## Tools Reference

### read_file

Reads the contents of a file from the filesystem. Supports both plain text files and document files (PDF, DOCX, images) with automatic text extraction.

**Supported File Types**

| Category   | Extensions                                                                                  | Behavior                                          |
|------------|---------------------------------------------------------------------------------------------|---------------------------------------------------|
| Text files | `.txt`, `.md`, `.ex`, `.exs`, `.json`, `.yaml`, `.xml`, `.html`, `.css`, `.js`, `.ts`, etc. | Line-based reading with offset/length             |
| Office     | `.docx`, `.xlsx`, `.pptx`                                                                   | Local text extraction via [nanoxml](https://github.com/justrach/nanoxml) CLI — no API needed |
| Documents  | `.pdf`, `.doc`                                                                              | Text extraction via Gitee AI Unlimited-OCR-2      |
| Images     | `.png`, `.jpg`, `.jpeg`, `.tiff`, `.bmp`, `.gif`, `.webp`                                   | OCR text extraction via Gitee AI Unlimited-OCR-2  |

**Parameters**

| Name      | Type    | Required | Default | Description                                                                                  |
|-----------|---------|----------|---------|----------------------------------------------------------------------------------------------|
| `path`    | string  | yes      | —       | Absolute path to the file to read                                                            |
| `offset`  | integer | no       | `0`     | Line number to start reading from (0-based, e.g. 100 skips first 100 lines); text files only |
| `length`  | integer | no       | `1000`  | Maximum number of lines to read; text files only                                             |
| `with_lines` | boolean | no       | `false` | Prefix each line with its 1-based file line number (`12\|text`)                                |
| `since_hash` | string  | no       | —       | A `sha256` from an earlier read; an unchanged file returns metadata only                      |
| `extract` | boolean | no       | `true`  | Whether to attempt document extraction for non-text files                                    |

**Return Value (success) — Text Files**

| Field         | Type    | Description                                           |
|---------------|---------|-------------------------------------------------------|
| `path`        | string  | The absolute path that was read                       |
| `offset`      | integer | The offset that was applied                           |
| `lines_read`  | integer | Number of lines actually returned                     |
| `total_lines` | integer | Total lines in the file                               |
| `sha256`      | string  | First 12 hex chars of the file digest                 |
| `mtime`       | integer | File modification time (Unix seconds)                 |
| `size`        | integer | File size in bytes                                    |
| `content`     | string  | The file content (newline-separated, optionally `N\|`-prefixed) |

**Return Value (success) — Document Files**

| Field        | Type    | Description                                  |
|--------------|---------|----------------------------------------------|
| `path`       | string  | The absolute path that was read              |
| `extraction` | boolean | `true` — content came from an extractor      |
| `sha256`     | string  | First 12 hex chars of the file digest        |
| `mtime`      | integer | File modification time (Unix seconds)        |
| `size`       | integer | File size in bytes                           |
| `content`    | string  | The extracted text content (Markdown format) |

**Line anchors and unchanged re-reads**

`with_lines: true` labels each returned line with its 1-based file line
number (`42|`), which is what `edit_block` reports in its errors and what a
grep hit means. `offset` stays 0-based, so line `N` is read with
`offset: N - 1`. The prefix is presentation only — never copy it into
`edit_block`'s `old_string`. A trailing newline terminates the last line rather
than starting an empty one, so `total_lines` matches the content you see.

Every response carries `sha256` (12 hex chars, `nil` above 8 MB) and `mtime`.
Pass the digest back as `since_hash` and an unchanged file answers with
`{path, unchanged: true, sha256, mtime, size}` instead of the content, so a
re-read costs a few tokens rather than the whole file. A changed file returns
the normal payload with the new digest.

**Document Extraction Requirements**

- **Office files** (`.docx`, `.xlsx`, `.pptx`): Extracted locally via the [nanoxml](https://github.com/justrach/nanoxml) CLI binary — no API key or network access required. The `nanoxml` binary must be on `PATH`.
- **Other documents** (`.pdf`, `.doc`) and **images** (`.png`, `.jpg`, etc.): Require the Gitee AI API key to be configured (same as the `doc_extract` tool). See [docs/modules/doc-extract.md](docs/modules/doc-extract.md) for setup instructions.

**Error Cases**

- `"File not found: #{path}"` — File does not exist
- `"Permission denied: #{path}"` — Insufficient permissions
- `"Path is a directory: #{path}"` — Path points to a directory
- `"Invalid path"` — Path is empty or not a valid string
- `"Document extraction failed: #{reason}"` — Failed to extract text from document

---

### read_multiple_files

Reads multiple files in a single call with parallel execution. Returns results for each file with success status and content or error message. Supports optional offset/length for text files and document extraction for supported file types.

**Parameters**

| Name      | Type            | Required | Default | Description                                                                                  |
|-----------|-----------------|----------|---------|----------------------------------------------------------------------------------------------|
| `paths`   | list of strings | yes      | —       | List of absolute paths to the files to read                                                  |
| `offset`  | integer         | no       | `0`     | Line number to start reading from (0-based, e.g. 100 skips first 100 lines); text files only |
| `length`  | integer         | no       | `2000`  | Maximum number of lines to read; text files only                                             |
| `extract` | boolean         | no       | `false` | Whether to attempt document extraction for non-text files                                    |

**Return Value (success)**

| Field     | Type | Description                     |
|-----------|------|---------------------------------|
| `results` | list | List of result maps (see below) |

Each result in `results` contains:

| Field         | Type    | Description                                         |
|---------------|---------|-----------------------------------------------------|
| `path`        | string  | The path that was read                              |
| `success`     | boolean | Whether the read was successful                     |
| `content`     | string  | The file content (present when `success: true`)     |
| `lines_read`  | integer | Number of lines actually returned (text files only) |
| `total_lines` | integer | Total lines in the file (text files only)           |
| `error`       | string  | Error message (present when `success: false`)       |

**Parallel Execution**

Files are read concurrently using `Task.async_stream/3` with `max_concurrency: 10`. Results maintain the same order as the input `paths` list, regardless of which file finishes reading first.

**UTF-8 Sanitization**

All file content is sanitized to ensure valid UTF-8 encoding. Invalid byte sequences are replaced with the Unicode replacement character (U+FFFD) to prevent encoding errors in the response.

**Document Extraction**

When `extract: true`:

- **Office files** (`.docx`, `.xlsx`, `.pptx`): Extracted locally via the [nanoxml](https://github.com/justrach/nanoxml) CLI — no API key required.
- **Other documents** (`.pdf`, `.doc`) and **images**: Processed using Gitee AI Unlimited-OCR-2 for text extraction. See [docs/modules/doc-extract.md](docs/modules/doc-extract.md) for setup instructions.

**Error Cases**

Each file is processed independently, so errors are reported per-file in the `results` array with `success: false` and an `error` field:

- `"File not found: #{path}"` — File does not exist
- `"Permission denied: #{path}"` — Insufficient permissions
- `"Invalid path: #{path}"` — Path is not absolute or valid
- Document extraction errors (when `extract: true`)

---

### write_file

Writes or appends content to a file on the filesystem. Creates the file and any missing parent directories if they do not exist.

**Parameters**

| Name      | Type   | Required | Default       | Description                             |
|-----------|--------|----------|---------------|-----------------------------------------|
| `path`    | string | yes      | —             | Absolute path to the file to write      |
| `content` | string | yes      | —             | The text content to write to the file   |
| `mode`    | string | no       | `"overwrite"` | Write mode: `"overwrite"` or `"append"` |

**Modes**

- `"overwrite"` — Replaces the entire file with new content (default)
- `"append"` — Adds content to the end of an existing file

**Return Value (success)**

| Field           | Type    | Description                        |
|-----------------|---------|------------------------------------|
| `path`          | string  | The absolute path that was written |
| `bytes_written` | integer | Number of bytes written            |

**Error Cases**

- `"Permission denied: #{path}"` — Insufficient permissions
- `"Cannot create directory #{dir}: #{reason}"` — Failed to create parent directories
- `"Invalid path"` — Path is empty or not a valid string

---

### list_directory

Lists the contents of a directory with optional recursion depth, glob pattern filter, and modified-time display.

**Parameters**

| Name            | Type    | Required | Default | Description                                             |
|-----------------|---------|----------|---------|---------------------------------------------------------|
| `path`          | string  | yes      | —       | Absolute path to the directory to list                  |
| `depth`         | integer | no       | `0`     | Recursion depth (0 = immediate children only)           |
| `show_modified` | boolean | no       | `false` | Include last modified time in entries                   |
| `pattern`       | string  | no       | `nil`   | Glob pattern to filter entries (e.g. `*.rb`, `**/*.ex`) |

**Pattern Behavior**

- Directories are always recursed into, but only entries matching the pattern are included in results
- Empty directories are suppressed when a pattern is active (they carry no matches)
- Supports `*` (matches any characters except `/`), `**` (matches any characters including `/`), and `?` (matches any single character except `/`)

**Return Value (success)**

| Field     | Type | Description        |
|-----------|------|--------------------|
| `entries` | list | List of entry maps |

Each entry contains:

| Field      | Type   | Description                                                               |
|------------|--------|---------------------------------------------------------------------------|
| `path`     | string | Relative path from the requested directory; directories suffixed with `/` |
| `size`     | string | Human-readable size (`"42 B"`, `"1.5 KB"`, `"2.3 MB"`, `"1.0 GB"`)        |
| `modified` | string | (Optional) ISO 8601 timestamp when `show_modified: true`                  |

**Error Cases**

- `"Not a directory: #{path}"` — Path is not a directory
- `"Directory not found: #{path}"` — Directory does not exist
- `"Permission denied: #{path}"` — Insufficient permissions

---

### delete_file

Deletes a file or directory from the filesystem.

**Parameters**

| Name        | Type    | Required | Default | Description                                                |
|-------------|---------|----------|---------|------------------------------------------------------------|
| `path`      | string  | yes      | —       | Absolute path to the file or directory to delete           |
| `recursive` | boolean | no       | `false` | If true, delete directories and their contents recursively |

**Return Value (success)**

| Field     | Type   | Description                        |
|-----------|--------|------------------------------------|
| `path`    | string | The absolute path that was deleted |
| `message` | string | `"Deleted successfully."`          |

**Error Cases**

- `"Path not found: #{path}"` — Path does not exist
- `"Permission denied: #{path}"` — Insufficient permissions
- `"Directory is not empty. Use recursive: true to delete non-empty directories."` — Attempting to delete non-empty directory without `recursive: true`
- `"eexist"` — Generic error when directory is not empty

---

### move_file

Moves or renames a file or directory on the filesystem. Creates missing destination parent directories automatically.

**Parameters**

| Name          | Type   | Required | Default | Description                                    |
|---------------|--------|----------|---------|------------------------------------------------|
| `source`      | string | yes      | —       | Absolute path of the file or directory to move |
| `destination` | string | yes      | —       | Absolute path of the new location              |

**Cross-Device Moves**

If the source and destination are on different filesystems (returns `:exdev` error), the tool automatically performs a copy-then-delete operation using `File.cp_r/2` and `File.rm_rf/1`.

**Return Value (success)**

| Field         | Type   | Description             |
|---------------|--------|-------------------------|
| `source`      | string | The original path       |
| `destination` | string | The new path            |
| `message`     | string | `"Moved successfully."` |

**Error Cases**

- `"Source not found: #{path}"` — Source path does not exist
- `"Permission denied"` — Insufficient permissions
- `"Cannot create destination directory: #{reason}"` — Failed to create parent directories
- `"Copy failed: #{reason}"` — Cross-device copy operation failed

---

### create_directory

Creates a directory and all missing parent directories (equivalent to `mkdir -p`). Succeeds silently if the directory already exists.

**Parameters**

| Name   | Type   | Required | Default | Description                              |
|--------|--------|----------|---------|------------------------------------------|
| `path` | string | yes      | —       | Absolute path of the directory to create |

**Return Value (success)**

| Field | Type | Description |
|-------|------|-------------|
| `message` | string | `"Directory created successfully."` |
| `path` | string | The absolute path that was created |

**Error Cases**

- `"Permission denied: #{path}"` — Insufficient permissions
- `"Failed to create directory: #{reason}"` — Other filesystem errors

---

### edit_block

Performs a targeted find-and-replace edit within a text file. This is the preferred tool for surgical edits — use it over rewriting the whole file when only a small section needs to change.

**Features**

- **Exact case-sensitive match**: The search string must match exactly
- **Line-ending normalization**: Automatically detects file line endings (LF/CRLF/CR) and normalizes the search string, so `old_string` with `\n` will match files with `\r\n` line endings
- **Replacement count guard**: Errors if the actual occurrence count differs from `expected_replacements`
- **Fuzzy-match fallback**: When exact match fails, searches for similar text using Levenshtein distance and reports the closest match with a character-level diff
- **Large-edit warning**: Warns when search or replace text exceeds 50 lines

**Parameters**

| Name                    | Type    | Required | Default | Description                        |
|-------------------------|---------|----------|---------|------------------------------------|
| `file_path`             | string  | yes      | —       | Absolute path to the file to edit  |
| `old_string`            | string  | yes      | —       | The exact text to find and replace |
| `new_string`            | string  | yes      | —       | The replacement text               |
| `expected_replacements` | integer | no       | `1`     | Number of replacements expected    |

**Return Value (success)**

| Field       | Type   | Description                                                 |
|-------------|--------|-------------------------------------------------------------|
| `file_path` | string | The absolute path that was edited                           |
| `message`   | string | Success message with replacement count and optional warning |

**Error Cases**

- `"File not found: #{path}"` — File does not exist
- `"Permission denied: #{path}"` — Insufficient permissions
- `"old_string cannot be empty — an empty search string would match everywhere."` — Empty search string
- `"Expected #{expected} replacement(s) but found #{count} occurrence(s)..."` — Count mismatch with actionable suggestions
- `"Exact match not found in #{file_path}, but a similar passage was found with X% similarity..."` — Fuzzy match found above 70% threshold, includes character-level diff `{-removed-}{+added+}`
- `"String not found in #{file_path}. The closest match..."` — No match above threshold

**Character-Level Diff Format**

When a fuzzy match is found, the error includes a diff showing what differs:

```
common_prefix{-removed_text-}{+added_text+}common_suffix
```

This helps identify exactly what needs to be corrected in `old_string`.

---

### search_files

Searches a codebase in one of three modes (`search_type`): `semantic` (the default) — probe-backed, AST-aware BM25 code search returning whole code blocks; `glob` — glob matching over relative file and directory paths (mirrors aider-desk's `power_glob`); `content` — literal/regex content matching with context lines. The `glob` and `content` modes use ripgrep (`rg`) if available and fall back to a native Elixir implementation; `semantic` shells out to the `probe` CLI instead. The Emacs `exhub-probe` frontend ([probe.md](probe.md)) invokes this tool in-process via `BuiltInRegistry`, without the MCP-hub HTTP round trip.

**Parameters**

| Name            | Type    | Required              | Default      | Description                                                          |
|-----------------|---------|-----------------------|--------------|----------------------------------------------------------------------|
| `path`          | string  | yes                   | —            | Absolute path (or `~` shorthand) to the directory or single file to search in       |
| `search_type`   | string  | no                    | `"semantic"` | `"semantic"` (default), `"glob"` or `"content"`                     |
| `query`         | string  | for `semantic`        | —            | Semantic query; Elasticsearch syntax and hints supported             |
| `purpose`       | string  | no                    | `nil`        | Natural-language purpose for the Smart Decide filter (falls back to `query`) |
| `pattern`       | string  | for `glob`/`content`  | —            | For `glob`, a glob pattern relative to `path` (trailing `/` = directories only); for `content`, substring/regex |
| `file_pattern`  | string  | no                    | `nil`        | Glob pattern to filter files (e.g. `*.ex`), only for content search  |
| `allow_tests`   | boolean | no                    | `false`      | Include test files in semantic results                               |
| `exact`         | boolean | no                    | `false`      | Tokenization-free, case-insensitive semantic match                   |
| `max_results`   | integer | no                    | `1000`/`50`  | Max results (`glob` default `1000`, `content` `50`); optional for `semantic` |
| `max_tokens`    | integer | no                    | `5000`       | Max tokens of code content returned by semantic search               |
| `language`      | string  | no                    | `nil`        | Restrict semantic search to one language (see below)                 |
| `ignore_case`   | boolean | no                    | `true`       | Case-insensitive matching (`content`)                                |
| `ignore`        | list    | no                    | `nil`        | Glob patterns to exclude from `glob` results                         |
| `include_ignored` | boolean | no                  | `false`      | Include `.gitignore`/`.ignore`/`.rgignore` matches and hidden dotfiles |
| `include_dirs`  | boolean | no                    | `true`       | Include directories (suffixed `/`) in `glob` results                 |
| `context_lines` | integer | no                    | `2`          | Number of context lines around content matches                       |
| `filter`        | boolean | no                    | `true`       | Smart Decide relevance filtering of semantic results (`false` = raw results) |

#### search_type: "semantic" (default)

AST-aware, BM25-ranked code search over `query`, backed by the [`probe`](https://github.com/probelabs/probe) CLI. Unlike `glob`/`content` this returns whole code blocks (with file path and block line numbers) rather than individual matching lines, and it understands Elasticsearch-style query syntax.

**Query syntax**

| Syntax        | Example                                                | Meaning                                                     |
|---------------|--------------------------------------------------------|-------------------------------------------------------------|
| Required term | `+authenticate`                                        | Term must appear                                            |
| Excluded term | `-migration`                                           | Term must not appear                                        |
| Boolean       | `parse AND token`                                      | Both terms                                                  |
| Phrase        | `"reset password"`                                     | Exact phrase                                                |
| Hint          | `ext:ex`, `dir:lib`, `lang:elixir`, `file:src/**/*.py` | Restrict by extension / directory / language / glob         |

**Probe invocation**

`semantic` mode shells out to `probe` (the `glob`/`content` modes never do):

```
probe search [--exact] [--allow-tests] [--max-results N] --max-tokens N [--language L] --timeout 300 -- <query> <path>
```

`--max-tokens` defaults to `5000`; the probe-side timeout is fixed at 300 s (ExHub kills the subprocess after 310 s). Defaults mirror aider-desk's `semantic_search` Power Tool. `path` may name a single file — probe accepts file and directory paths alike.

**Return Value (success)**

Plain text — not a structured/TOON payload:

```
Pattern: <query>
Path: <path>
---
File: /abs/path/to/file.ext

<line>  <code>
...

---
```

**Error Cases**

- `"Missing required parameter: query (for search_type \"semantic\")."` — `query` omitted or blank
- `"The 'probe' binary was not found. ..."` — no `probe` on `PATH` and `:probe_binary` unset
- `"Semantic search failed: <reason>"` — probe exited non-zero or could not be started
- `"No results found."` — probe produced no output

**Caveats**

- **Non-deterministic ranking.** `probe` re-indexes per invocation and tie-breaks nondeterministically, so identical repeated calls can return the same files in a different order (and occasionally a slightly different byte size). Compare medians across repeats rather than single runs.
- **Build-dependent results.** Distinct `probe` builds can report the same version (`probe-code 0.6.0`) yet behave differently; in local measurements the npm-bundled build (`~/.bun/bin/probe`) was ~2.5x slower and returned ~2x the output tokens of the native build. Pin `:probe_binary` (see [Probe Binary](#probe-binary)) when reproducible results matter.

#### search_type: "glob"

Finds files and directories whose paths match a glob `pattern` (relative to `path`) and returns paths relative to `path`. Mirrors aider-desk's `power_glob`.

Supports `*`, `**`, `?`, `[...]` and `{a,b}` (e.g. `src/**/*.ts`, `*.md`, `config/*.{ex,exs}`). A pattern without a `/` is anchored to `path`, so `*.ex` matches only files directly under `path`. **Directories are included by default and suffixed with `/`** (set `include_dirs: false` for files only); a pattern ending in `/` returns directories only. Directories are discovered as the ancestors of the files ripgrep reports, so a directory with no non-ignored file (e.g. an empty one) is not returned. Hidden dotfiles and entries matched by `.gitignore`/`.ignore`/`.rgignore` are excluded unless `include_ignored` is true; pass `ignore` to exclude additional globs. Results are capped at `max_results` (default 1000) with a 5000-entry walk limit — truncation is reported via `limit_reached`/`notice` rather than silently dropped. When `path` names a single file, the candidate set is just that file, matched against `pattern` by its basename; a pattern ending in `/` then matches nothing.

**Return Value (success)**

| Field           | Type    | Description                          |
|-----------------|---------|--------------------------------------|
| `path`          | string  | The directory that was searched      |
| `pattern`       | string  | The glob pattern used                |
| `search_type`   | string  | `"glob"`                             |
| `results`       | list    | Paths relative to `path` (directories end in `/`) |
| `count`         | integer | Number of results                    |
| `limit_reached` | boolean | `true` when results were truncated   |
| `notice`        | string  | Truncation guidance, when truncated  |

#### search_type: "content"

Finds files whose contents contain the pattern.

**Return Value (success)**

| Field         | Type    | Description                     |
|---------------|---------|---------------------------------|
| `path`        | string  | The directory that was searched |
| `pattern`     | string  | The search pattern used         |
| `search_type` | string  | `"content"`                     |
| `results`     | list    | List of result maps             |
| `count`       | integer | Number of files with matches    |

Each result contains:

| Field     | Type   | Description           |
|-----------|--------|-----------------------|
| `path`    | string | Full path to the file |
| `matches` | list   | List of match maps    |

Each match contains:

| Field         | Type    | Description                                        |
|---------------|---------|----------------------------------------------------|
| `line_number` | integer | 1-based line number of the match                   |
| `line`        | string  | The matching line text                             |
| `context`     | string  | Multi-line string showing context around the match |

**Context Format**

The `context` field shows `context_lines` before and after each match:

```
   5: line before match
   6: another context line
=> 7: the matching line
   8: line after match
   9: more context
```

- The match line is prefixed with `=>`
- Context lines are prefixed with spaces
- Each line shows its 1-based line number
- **Each match gets an independent context window** — overlapping windows between nearby matches do NOT merge

**Error Cases**

- `"Not a file or directory: #{path}"` — Path is neither a directory nor a regular file
- `"Path not found: #{path}"` — Path does not exist
- `"Unknown search_type: #{search_type}. Use \"semantic\", \"glob\" or \"content\"."` — Invalid search type

---

### execute_command

Runs a shell command in a login shell as a tracked process. The default is
non-blocking: the call waits up to `wait_ms` for the command to finish, then
answers with either the result or a `process_id` the other process tools accept.
A command containing a `sleep` defaults to blocking instead (unless `async` is
set explicitly), since a sleep is an intentional wait. This one tool replaces
the former `execute_command` / `start_process` split.

**Parameters**

| Name          | Type    | Required   | Default     | Description                                                                 |
|---------------|---------|------------|-------------|-----------------------------------------------------------------------------|
| `command`     | string  | yes        | —           | The shell command to execute                                                |
| `working_dir` | string  | see below  | —           | Working directory; falls back to the request's `x-project-dir` header       |
| `async`       | boolean | no         | `true`*     | Return once `wait_ms` elapses instead of blocking. *Commands containing `sleep` default to `false` (blocking) unless set explicitly |
| `wait_ms`     | integer | no         | `5000`      | How long to wait for completion in async mode                               |
| `timeout_ms`  | integer | no         | `30000`     | Blocking-mode timeout; the command is killed at it. Only honoured when `async: false` — it does not switch modes |
| `interactive` | boolean | no         | `false`     | Keep stdin open for `interact_with_process`                                 |
| `pty`         | boolean | no         | `interactive` | Allocate a PTY (requires `interactive: true`)                             |

**Reply format**

Replies are plain text: a `key: value` header, a blank line, then the command's
output exactly as the child printed it — stdout first, then a `--- stderr ---`
section when the child wrote to stderr. Nothing is quoted or escaped, so a
newline costs one byte instead of the two that `\n` quoting charged, and the
output reads like a terminal (see `Helpers.text_body/2`). Structured tools keep
their TOON encoding.

**Header — finished inside the wait window**

| Field       | Type    | Description                                  |
|-------------|---------|----------------------------------------------|
| `exit_code` | integer | Exit status                                  |
| `cwd`       | string  | The directory the command actually ran in    |

`stdout`/`stderr` are the body; either is empty when the child wrote nothing.
The process is removed from the store when its result is delivered inline, so it
does not linger in `list_managed_processes`.

**Return Value — still running after `wait_ms`** (a normal response, not an error)

| Field       | Type    | Description                                                             |
|-------------|---------|-------------------------------------------------------------------------|
| `process_id`| string  | Pass to `read_process_output`, `interact_with_process`, `kill_process`   |
| `pid`       | integer | The child's real OS pid                                                 |
| `status`    | string  | `"running"`                                                             |
| `waited_ms` | integer | The wait window that elapsed                                            |
| `hint`      | string  | How to follow the process                                               |

The body holds the output captured so far (tail-capped at 8000 bytes per
stream).

Non-interactive output is buffered in the process store (stdout and stderr
merged), so `read_process_output` returns its continuation plus the transcript
captured up to that point. Each process buffers at most 1 MB
(`ProcessStore.max_output_bytes/0`): past that the oldest complete lines are
dropped, and readers report `truncated`, `dropped_bytes` and `dropped_lines`, so
`offset: 0` no longer means the very first line once truncation has happened.

**Return Value — `interactive: true`**

`process_id`, `pid`, `status: "running"`, `interactive`, `pty`, `backend` and a
`hint`. The reply is immediate; the process waits for input.

**Error Cases**

- `"Missing required parameter: command"`
- `"Missing required parameter: working_dir. ..."` — see the working-directory gate
- `"pty: true requires interactive: true. ..."`
- `"Failed to start process: <reason>"` — the port/PTY backend refused to start
- `"Command timed out after <n>ms. Output captured before termination:\n\n<header>\n\n<output>"` — `async: false` only
- `"Command execution failed: <reason>"` — the child could not be streamed

**Examples**

```bash
# Short command: the result comes back inline
execute_command(command="git status", working_dir="/repo")
# → exit_code: 0, cwd: "/repo"  +  the `git status` output

# Long command: the reply says it is still running
execute_command(command="mix test", working_dir="/repo", wait_ms=5000)
# → process_id: "proc_…", status: running  +  the partial output so far
read_process_output(process_id="proc_…", offset=0)

# Historical blocking behaviour
execute_command(command="mix test", async=false, timeout_ms=30000)
```

---

### interact_with_process

Sends input to an interactive process's stdin. Use this to interact with REPLs, interactive shells, or any process that requires user input.

**Parameters**

| Name            | Type    | Required | Default | Description                                                                  |
|-----------------|---------|----------|---------|------------------------------------------------------------------------------|
| `process_id`    | string  | yes      | —       | The process ID returned by `execute_command` (still running)                 |
| `input`         | string  | yes      | —       | The text to send to the process's stdin                                      |
| `mode`          | string  | no       | `"raw"` | `"raw"` (send as-is) or `"template"` (expand `${VAR}` and `` `command` ``)    |
| `wait_seconds`  | integer | no       | `2`     | Seconds to wait after sending before returning; `0` returns immediately      |
| `return_output` | boolean | no       | `true`  | Include `output`, `status`, `exit_code`, `total_lines` in the response       |
| `auto_newline`  | boolean | no       | auto    | Append `\n` before sending; defaults to `true` for PTY (`pty: true`) processes |
| `offset`        | integer | no       | `0`     | Line offset to start reading output from                                     |
| `length`        | integer | no       | `1000`  | Maximum number of output lines to return                                     |

**Input modes**

- `raw` (default) — the input is sent to stdin unchanged.
- `template` — a single, left-to-right pass expands:
  - `${VAR_NAME}` → the environment variable's value (empty string if unset);
  - `` `command` `` → the command's stdout, with trailing newlines trimmed.

  The output of a command substitution is not re-scanned, matching shell semantics.

**Security**

A `` `command` `` substitution is an `execute_command` by another name, so it passes
through the same `CostGuard`/`SecretGuard` gates before anything runs; a
substitution that would scan the whole disk or expose a secret is refused and
nothing is sent to the process.

When any expansion occurs the expanded value is treated as sensitive: it is not
echoed back in `input_sent`, and it is masked (`[redacted]`) in the returned
`output`, so a child that echoes its stdin (`cat`, a REPL, `ssh`) cannot leak it.

**Return Value (success)**

| Field            | Type    | Description                                            |
|------------------|---------|--------------------------------------------------------|
| `success`        | boolean | `true`                                                 |
| `process_id`     | string  | The process ID                                          |
| `input_sent`     | string  | The input sent — omitted when any expansion occurred    |
| `input_expanded` | boolean | Whether a template was expanded                         |
| `auto_newline`   | boolean | Whether a newline was appended                          |
| `output`         | string  | Output from `offset`, capped at `length` lines          |
| `offset`         | integer | The offset applied                                      |
| `lines_returned` | integer | Number of lines returned                                |
| `total_lines`    | integer | Total lines buffered                                    |
| `status`         | string  | `running` \| `completed` \| `terminated` \| `error`     |
| `exit_code`      | integer | Exit code (null while running)                          |
| `has_more`       | boolean | Whether more lines remain                               |

**Error Cases**

- `"Process not found: #{process_id}"` — No process with that ID exists
- `"Process #{process_id} is not interactive. Start with interactive: true."` — Process was not started in interactive mode
- `"Process #{process_id} has no port reference"` — Internal error, port not initialized
- `"Process #{process_id} is not running"` — Process has completed or crashed
- `"Input expansion failed: Command substitution failed for …"` — A substitution failed or was refused by a gate

**Example**

```bash
# Start an interactive shell with a PTY (auto_newline defaults to true)
execute_command(command="sh", interactive=true)
# Returns: {"process_id": "proc_123_456", "pid": 12345, "interactive": true, "pty": true, "backend": "erlexec"}

# Send a command (the newline is appended automatically for PTY processes)
interact_with_process(process_id="proc_123_456", input="echo hi")
# Returns: {"success": true, "process_id": "proc_123_456", "auto_newline": true, "output": "hi\n", ...}
```

---

### terminate_process

Terminates a managed process started by `execute_command`. Sends SIGTERM to the process.

**Parameters**

| Name         | Type   | Required | Default | Description                                |
|--------------|--------|----------|---------|--------------------------------------------|
| `process_id` | string | yes      | —       | The process ID returned by `execute_command` |

**Return Value (success)**

| Field        | Type   | Description                          |
|--------------|--------|--------------------------------------|
| `process_id` | string | The process ID that was terminated   |
| `status`     | string | The process status after termination |

**Error Cases**

- `"Process not found: #{process_id}"` — No process with that ID exists
- `"Process has no associated system PID"` — Process entry exists but has no PID

### Process lifecycle, backends and PIDs

`execute_command` chooses one of three backends (only the Exile backend is ever
waited on; the interactive backends answer immediately):

| `interactive` | `pty`   | Backend     | Used for                                                                 |
|---------------|---------|-------------|--------------------------------------------------------------------------|
| `false`       | —       | Exile       | Long-running, non-interactive commands                                    |
| `true`        | `false` | Erlang port | Pipe-based stdin/stdout (no TTY)                                          |
| `true`        | `true`  | erlexec PTY | SSH, REPLs, anything that needs a TTY (default when `interactive: true`)  |

- **PIDs are never guessed.** Each backend records the child's real OS pid — a
  port's `:os_pid`, erlexec's `ospid`, or `Exile.Process.os_pid/1` — so
  `kill_process` signals the process you actually started. (An earlier version
  resolved the pid with `pgrep -f <command>` and took the first match, which for
  a short command such as `ls` matched an unrelated process.)
- **PTY listeners are not tied to the request.** Anubis runs each `tools/call`
  in a transient task; the erlexec listener therefore lives exactly as long as
  its child instead of monitoring that task (which killed every PTY process
  immediately after `execute_command` returned).
- A command that finished inside the wait window is removed as soon as its
  result is returned; a process that outlived the window stays readable.
- A finished entry (`completed`/`terminated`/`error`) is pruned after 10 minutes;
  any entry is dropped after 1 hour of inactivity. `read_process_output` and
  `interact_with_process` reset that idle timer.
- Output per process is capped at 1 MB. Older complete lines are dropped and
  reported as truncation, so a runaway command (`find /`, `yes`) cannot grow the
  store without bound — before the cap, each append copied the whole buffer and
  the store fell behind for seconds, queueing every other desktop tool call.
- A `:running` entry that never got a consumer, port or pid attached within 5
  minutes is dropped as an orphan, and `register` refuses a caller whose call
  already timed out, so a request that dies mid-start leaves nothing behind.

## Response Format

### Success Response

All successful responses are TOON-encoded as plain text with key-value pairs:

```
path: /Users/example/file.txt
lines_read: 10
total_lines: 100
content: "file contents here"
```

TOON encoding eliminates JSON syntax overhead (no quotes around keys, no braces, no commas), reducing token consumption by 30–60% while remaining fully readable.

### Error Response

Error responses set `isError: true` on the response struct with a plain-text error message:

```
Failed to read file: File not found: /nonexistent/path.txt
```

## Testing

Tests live under `test/exhub/mcp/tools/desktop/`. Each test file covers one tool.

**Test Structure**

- Tests use `ExUnit.Case, async: true`
- Each test creates a temporary directory in `System.tmp_dir!()` with a random suffix
- `on_exit/1` callback cleans up the temporary directory
- Tests verify both success cases and error handling

**Running Tests**

```bash
# Run all desktop tool tests
mix test test/exhub/mcp/tools/desktop/

# Run a specific test file
mix test test/exhub/mcp/tools/desktop/read_file_test.exs

# Run with verbose output
mix test test/exhub/mcp/tools/desktop/ --trace
```

**Special Setup for search_files**

The `SearchFilesTest` module starts the `:exile` application via `setup_all` to enable ripgrep/grep and probe subprocess support. Semantic-mode tests therefore assume a `probe` binary is resolvable (config or `PATH`); they assert on output shape rather than a fixed ranking, since `probe` ordering is non-deterministic.

```elixir
setup_all do
  Application.ensure_all_started(:exile)
  :ok
end
```

## Shell Configuration

The Desktop MCP Server allows you to customize the shell used for executing commands. By default, it uses `sh`, but you can configure any shell executable.

### Configuration

Set the shell in your `config/config.exs` or `config/runtime.exs`:

```elixir
config :exhub, :shell, "bash"
```

Or via environment variable in `runtime.exs`:

```elixir
config :exhub, :shell, System.get_env("EXHUB_SHELL", "sh")
```

### Supported Shells

The following shells are automatically detected and use appropriate flags:

| Shell  | Arguments Used | Notes                                     |
|--------|----------------|-------------------------------------------|
| `sh`   | `-l -c`        | Default shell, uses login shell mode      |
| `bash` | `-l -c`        | Bourne-again shell with login mode        |
| `zsh`  | `-l -c`        | Z shell with login mode                   |
| `dash` | `-l -c`        | Debian Almquist shell                     |
| `ksh`  | `-l -c`        | Korn shell                                |
| `fish` | `-c`           | Friendly interactive shell (no `-l` flag) |
| Other  | `-c`           | Falls back to `-c` for unknown shells     |

### Affected Tools

The custom shell configuration applies to:

- `execute_command` — Executes shell commands (and long-running managed
  processes) with the configured shell
- `search_files` — Uses the configured shell for grep fallback operations

### Examples

```elixir
# Use bash with its full feature set
config :exhub, :shell, "bash"

# Use zsh on macOS
config :exhub, :shell, "zsh"

# Use fish shell
config :exhub, :shell, "fish"

# Use a specific path to a shell
config :exhub, :shell, "/usr/local/bin/bash"
```

## Probe Binary

`search_files` in `semantic` mode (the default) shells out to the `probe` CLI. ExHub resolves it from the `:exhub, :probe_binary` config, falling back to the first `probe` on the system `PATH` (`System.find_executable("probe")`). The `glob` and `content` modes are unaffected — they use `rg`/native Elixir.

Pin it when reproducible results matter, since different builds (even those reporting the same version) rank results differently and run at different speeds:

```elixir
# config/config.exs
config :exhub, :probe_binary, "/usr/local/bin/probe"
```

Set it to `nil` (or delete the key) to fall back to `PATH` lookup. As with the shell, the value can be overridden in `config/runtime.exs`.

## Path Expansion

All `path` parameters support tilde expansion via `Helpers.expand_path/1`:

| Input            | Output                                      |
|------------------|---------------------------------------------|
| `~`              | User home directory (`System.user_home!()`) |
| `~/foo/bar`      | `$HOME/foo/bar`                             |
| `/absolute/path` | `/absolute/path` (unchanged)                |
| `relative/path`  | `relative/path` (unchanged)                 |
| `nil`            | `nil` (for optional path parameters)        |

This allows tools to accept user-friendly paths like `~/Documents/file.txt` without requiring the caller to expand them first.

## Decision layers (Smart Decide)

Several tool behaviours are decided per call by a typed System One judgment
(`smart_decide`, default `Intern-Decision-4B`) instead of a static rule, and
each follows the same layered shape: a **local fast path**, then **Smart
Decide**, then a **deterministic fallback** whose direction depends on what a
wrong answer would cost — fail-closed when a false negative would leak or
misroute (the working-dir and proxy gates), fail-open when a false refusal would
block legitimate work (the cost and secret gates). Verdicts are cached in a
named ETS table owned by a supervised child (started before `DesktopServer`),
because Anubis runs every `tools/call` in a transient task.

### Working-directory gate — `Exhub.MCP.Desktop.WorkingDir`

Decides whether `execute_command` must be given `working_dir`.

1. A command that names its own location (absolute / `~` path, or a `cd` into
   one) is resolved locally and never needs one.
2. Everything else is judged by one `noul` question: *does running this command
   depend on the current working directory?*
3. Model off or failing → `Helpers.needs_working_dir?/1`, which fails closed.

### Proxy-environment gate — `Exhub.MCP.Desktop.ProxyEnv`

Decides whether a failed outbound command should be retried with HTTP(S) proxy
variables in **that child process's** environment.

1. **Local gates** — the command must make an outbound request
   (`network_fetch?/1`) and must have failed the way a blocked route fails
   (`proxy_failure?/1`: `HTTP 000`, `SSL_ERROR_SYSCALL`, `Could not resolve
   host`, `curl: (7)`, `no such host`, …). A command that reported success is
   **never** re-run (`retry_candidate?/2` requires a non-zero exit code).
2. **Hard guards, before any API call** — a credential in the URL, a header, or
   a flag (`credentials_in_url?/1`) stops the decision, so a token can never be
   handed to a third-party CONNECT proxy; an already-exported proxy is left
   alone; a proxy candidate that does not TCP-connect is never injected.
3. **Measured facts** — the target host the command is trying to reach is
   extracted (`target_host/1`: URL host, else an `ssh`/`scp`/`git@host:` target on
   port 22) and connected to **directly** (`probe_host/3`, no payload, default
   1.5 s, cached per `host:port` in the same table). The outcome — reachable with
   its connect time, or unreachable with the reason named (`SYN timeout after
   1500 ms`, `connection refused`, `DNS did not resolve`) — goes into the evidence
   as a measured line, because it is the one fact the model cannot supply and the
   one that separates a blocked route from a live listener.
4. **Smart Decide** — three questions in one call: `needs_proxy` (`noul`),
   `mechanism` (`choice`: `proxy_env` / `direct_no_proxy` / `url_rewrite` /
   `tool_own_config` / `unrelated_failure`), and `leak_risk` (`score`). Each
   question carries the network premise and the "the measured probe is decisive"
   rule in its own `instructions`, because the schema is flat — answers are
   judged independently and cannot see each other. Injection requires
   `needs_proxy ≥ :min_confidence`, `mechanism == proxy_env` and `leak_risk ≤
   :max_leak_risk`. Everything else — including an abstention near 0.5, which this
   model really does produce on cases it has not seen — leaves the environment
   untouched.
5. **Fail closed** — any model error, timeout, or crash means "do nothing".
   There is deliberately no heuristic fallback here: the heuristic answer to "is
   a proxy the fix?" is a guess about the network, and guessing means routing
   someone's traffic through an unrelated host.

### Why the wording of the prompt is load-bearing

Both the premise and the probe were added after measuring this model's answers on
a live VM, on byte-identical failure evidence:

| evidence | `needs_proxy` | correct? |
|---|---|---|
| `curl https://www.google.com` timeout, as generated by v1 | 0.033 | ✗ abstained |
| same + one premise line in the instructions | 0.992 | ✓ |
| same + premise, target probe **unreachable** | 0.9998 | ✓ |
| `curl https://www.baidu.com` timeout, target probe **reachable** | 0.182 | ✓ |
| `docker pull`, registry probe unreachable | 0.999 | ✓ |
| a private hostname that needs a DNS record | 0.018 | ✓ |

Without the premise the model has no idea where the machine is, so it declines
the most obvious case in this deployment. With the premise but **without** the
target probe it over-corrects: a domestic `www.baidu.com` timeout scored 0.958
and `api.moark.com` scored 0.986 — both cases where a proxy changes nothing. The
measured probe is what re-couples confidence to reality.

For the same reason the operator's proxy inventory is passed as
`Advisory host network notes (reference only, not a rule)` and `no_proxy` is not
enforced anywhere in this module: asked to weigh `NO_PROXY: api.moark.com` as
prose, the model proxied that host anyway (0.706), so the list is treated as
information it may overrule rather than as a veto — including a veto in the code
would just hide the judgment.

The model is given observed evidence only (it has no network access of its
own), with URLs masked and output truncated so the prompt stays inside the
default model's 8K.

Only `mechanism == proxy_env` is *set up*; `url_rewrite` and
`tool_own_config` (apt `Acquire::https::proxy`, `git config http.proxy`, the
Docker daemon) are reported as advice, never applied — those write config.

**What it never does:** nothing is persisted. No shell rc file, no
`/etc/apt/apt.conf.d`, no git config. The variables live in one child process
and die with it, and the command string is never rewritten. `HTTPS_PROXY`,
`HTTP_PROXY`, `ALL_PROXY` and a merged `NO_PROXY` are set in both upper- and
lower-case, because curl, git, Go, npm and apt each read a different
convention.

A non-blocking run returns before its child produces output, so it cannot
observe a failure: it reuses the verdict a blocking run of the same command
already recorded (`cached_additions/1`), or inherits the environment untouched.

### The HTTP counterpart — `Exhub.MCP.WebTools.Proxy`

`web_fetch` has no child process to give an environment to, so it cannot use
this module directly — but it uses the same judgment.
`Exhub.MCP.WebTools.Proxy` renders the request as a `curl -fsSL -X GET <url>`
evidence line, hands the transport-shaped failure to `judge/3`, and turns the
resulting verdict into hackney's `proxy:` option for one retry. It reuses this
module's candidate list, target probe, thresholds and **verdict cache**, so a
proxy already approved for a URL (by a shell command or an earlier fetch) is
applied without a second model call — and a proxy that a command found
unreachable is not offered again.

Two differences are worth naming. First, hackney left to itself honours an
exported `HTTPS_PROXY`/`HTTP_PROXY`/`ALL_PROXY` — a route no decision approved —
so `web_fetch` passes `no_proxy_env: true` and expresses the verdict as a
request option (`proxy:`) rather than an env injection; only an approved proxy
is ever set. Second, the `NO_PROXY`/loopback exemption is *enforced* on the HTTP
path rather than offered as advice: for a shell command the bypass rides in the
same `NO_PROXY` variable being injected, so the model can overrule it, whereas
the only way to honour it for `web_fetch` is not to set `proxy:` at all.
`Exhub.MCP.WebTools.Proxy` therefore short-circuits an exempt host on every
branch, the judged one included (`judge/4` takes `respect_bypass: false` to put
such a host in front of the model deliberately). See
[`web-tools.md`](web-tools.md) → *Proxy decision (Smart Decide)*.

### Cost gate — `Exhub.MCP.Desktop.CostGuard`

Refuses `search_files` / `list_directory` / `execute_command` calls that look
set to scan the whole home directory or disk. Blatant targets
(`~`, `/`, `/Users`; `find ~`, `grep -r /`) are refused locally; the rest are
judged by one `noul` question, and — because a false refusal here would block
legitimate work — the gate **fails open**. Verdicts are cached per
`{tool, arguments}`.

### Secret-exposure gate — `Exhub.MCP.Desktop.SecretGuard`

Refuses `read_file` / `read_multiple_files` / `search_files` /
`execute_command` calls that look set to expose secrets — a
credential, private key, envless vault value, or production/release config —
into the tool result and therefore into the conversation.

1. **Local fast path** — the blatant cases, refused without a model call:
   - the `envless` CLI printing a value (`envless get` / `export` / `show` /
     `print`), or `envless exec` wrapped around an environment dump (`env`,
     `printenv`, `set`). The value-free `envless list` and a consuming child
     (`envless exec -- CMD`) are allowed;
   - a bare `env` / `printenv` / `set`, or one naming a credential-shaped
     variable (an `env FOO=1 cmd` assignment prefix is not caught);
   - a keychain / secret-manager read (`security find-generic-password`,
     `op read`, `pass show`, `gh auth token`, `sops -d`,
     `aws secretsmanager get-secret-value`, `kubectl get secret`);
   - a `.env` / private-key / credential file, or a file under an envless
     vault's `.envless/` or `secrets/` subtree. The vault root is `$ENVLESS_ROOT`
     (else `~/GTD`), read at decision time; plain notes that merely share the
     vault directory (e.g. `~/GTD/PKB/…`) are **not** refused, only the store.
     `*.example` / `*.sample` / `*.template` copies are exempt;
   - a production / release configuration file (`config/runtime.exs`,
     `prod.exs`, `sys.config`, `vm.args`, `env.sh`).
2. **Smart Decide** — everything else gets one `noul` question: *would this
   invocation expose a secret value into the output?*
3. **Fail open** — a disabled, erroring or timed-out model means allow; only the
   fast path refuses.

Verdicts are cached per `{tool, arguments}` in `:exhub_secret_guard_cache`,
owned by the supervised `SecretGuard` child.

```elixir
config :exhub, Exhub.MCP.Desktop.SecretGuard,
  enabled: true,
  model: "SemIf-OpenJev-4B",   # task-specific pick; NOT CostGuard's APUS-9B
  threshold: 0.3,             # lower cut buys recall for a security gate
  guarded_tools: ~w(read_file read_multiple_files execute_command search_files),
  always_allow: [],
  vault_roots: nil            # nil ⇒ $ENVLESS_ROOT, else ~/GTD
```

### Configuration

```elixir
config :exhub, Exhub.MCP.Desktop.ProxyEnv,
  enabled: true,               # off ⇒ no retry, no probe, no model call
  mode: :on_fail,              # or :pre (also pre-inject for non-blocking runs)
  proxy_url: nil,              # candidate proxy; nil ⇒ env, then fallbacks
  fallback_proxies: ["http://127.0.0.1:7890", "http://127.0.0.1:1080"],
  no_proxy: [],                # mechanical bypass only (loopback is built in)
  network_premise: nil,        # nil ⇒ @mainland_premise; set nil-text to drop it
  network_notes: nil,          # advisory proxy inventory shown to the model
  target_probe: true,          # measure the target host directly before asking
  target_probe_timeout_ms: 1_500,
  min_confidence: 0.6,         # below this the model is treated as abstaining
  max_leak_risk: 2.0,          # `leak_risk` score above which injection is refused
  probe_timeout_ms: 50         # TCP reachability budget per candidate
```

The default premise is `@mainland_premise` in `proxy_env.ex` (mainland-China
egress: overseas blocked, domestic direct, a local CONNECT proxy is the intended
path). Host with unrestricted egress should set `network_premise: ""`, which
switches the questions to "the evidence alone, with no assumed regional
restriction".

`config/test.exs` sets `enabled: false, target_probe: false` so the shell tools
stay offline and deterministic; each gate is exercised directly with an injected `:decider`
(and, for this one, `:probe`) in
`test/exhub/mcp/tools/desktop/proxy_env_test.exs` and
`working_dir_test.exs`.

A retried response carries a `proxy_env` field naming the proxy, the variables
injected, and the three probabilities, so a second run of the same command is
never unexplained.

See [`smart-decide.md`](smart-decide.md) for the decision API and model family.
