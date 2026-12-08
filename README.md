# Hutian

Hutian is an AI coding shell. You describe a task, and a model works on your
project with shell, web-fetch, subagent, and MCP tools — while every command runs
inside a rootless [gVisor](https://gvisor.dev/) sandbox.

It is packaged as a Nix flake. The sandbox sees only your working directory at
`/source` (read-only unless `sandbox.writable = true`), the runtime closures of
`sandbox.packages` under `/nix/store`, and — with `sandbox.nixDaemon = true` —
the host Nix store and daemon socket. Everything else on the host is hidden.

The shell has two input modes:

- **LLM mode** (default): a bold pink `ask` line precedes input sent to the
  model.
- **Term mode** (`Ctrl+X`): a bold pink `shell` line precedes input run through
  BusyBox `ash`.

Every model tool has a mandatory three-way policy: `"deny"` hides it and refuses
calls, `"ask"` advertises it but requires approval, and `"allow"` runs it
automatically.

## Quick start

Run the published flake directly:

```console
$ cd /some/project
$ nix run github:knupfer/hutian#hutian
```

Ask a single question without the interactive shell. The argument is the first
user message, and only the main agent's final answer is printed:

```console
$ nix run github:knupfer/hutian#hutian -- "Find the failing test"
$ echo "Find the failing test" | nix run github:knupfer/hutian#hutian > answer.txt
```

Attach images to a batch prompt with one or more leading `--image PATH`
arguments. The paths are resolved inside the sandbox, so they must name files
under the project directory:

```console
$ nix run github:knupfer/hutian#hutian -- --image shot.png "What is wrong here?"
```

With `sandbox.writable = true`, writes under `/source` appear in the host working
directory. `/tmp` is private to the sandbox and the sandbox root is read-only.

## Use it in your project

The [`examples/`](./examples) directory contains a ready-to-run configuration:

- [`hutian.nix`](./examples/hutian.nix) — the annotated option set.
- [`dedicated.nix`](./examples/dedicated.nix) — a flake that exposes Hutian as
  its only app.
- [`existing-project.nix`](./examples/existing-project.nix) — a flake that adds
  Hutian beside an existing `default`.

For a project that only needs Hutian, copy both files and rename the flake:

```console
$ cp /path/to/hutian/examples/hutian.nix .
$ cp /path/to/hutian/examples/dedicated.nix flake.nix
$ $EDITOR hutian.nix      # set endpoint.url, agent.model, and tools
$ nix run .#hutian
```

`nix run .#hutian` builds and starts the `hutian` app from the local flake;
`nix build .#hutian` builds the package instead.

To keep an existing flake's `default`, copy `existing-project.nix` as `flake.nix`
(or merge its `outputs` into yours), keep `hutian.nix` beside it, and run
`nix run .#hutian`. That example uses `mkApp` and `mkPackage`, so the project's
own `default` stays in place.

The flake exports `hutian.lib.mkFlake`, `mkApp`, and `mkPackage`. All take the
same option set:

- `mkFlake nixpkgs options` returns `packages.<system>.hutian` and
  `apps.<system>.hutian` for `x86_64-linux` and `aarch64-linux`.
- `mkApp pkgs options` returns one app; `mkPackage pkgs options` returns the
  derivation. Use them for a single system or an existing `pkgs` instance.

None replaces `default`, and `lib` exports nothing else. Validation runs when the
result is evaluated, so `nix flake check` reports a bad configuration without
building.

## Tools

`agent.tools` has five groups. The flake requires all five keys, including
`image`:

- `shell`: `shell`, `shell_background`, `jobs`, `job_output`, and `job_kill`. In
  `"ask"` mode, listing jobs and reading logs are free; starting and stopping
  jobs need approval.
- `webfetch`: fetches an http or https URL from inside the sandbox.
- `image`: the `view_image` tool, which reads a PNG, JPEG, GIF, or WebP file
  from the sandbox and attaches it to the model context. `"ask"` asks before
  each read. Images require an OpenAI-compatible `/v1/chat/completions`
  endpoint and a vision-capable model; the native `/completion` endpoint cannot
  carry them.
- `subagent`: names mapped to subagents, each with a `model`, a `description`, a
  `systemPrompt`, and its own `tools`. Each is advertised as its own tool named
  after its configured name with only a `prompt` argument; its description is
  the configured one, and it returns only its final answer. Names are sanitized
  into the model namespace; Hutian rejects duplicates, built-in shadowing, and
  the reserved `mcp__` prefix when it loads the configuration.
- `mcp`: names mapped to MCP servers. Hutian discovers each server's tools and
  advertises them as `mcp__<server>__<tool>` (prompts show
  `mcp.<server>.<tool>`). Each server has a `url`, a `policy`, and a `handlers`
  map; see [Tool result handlers](#tool-result-handlers). Server names must be
  unique after sanitization, and no server's `mcp__<server>__` prefix may be a
  prefix of another's, because a tool name can contain underscores that would
  otherwise make two function names identical.
  Servers are discovered concurrently, and a subagent or handler discovers its
  own servers once per session. Calls to the same server share its session and
  run concurrently; an expired session is refreshed once for all of them.

Images attach to a model turn in four ways: the batch `--image PATH` option
(repeatable), the model's `view_image` tool, image content returned by an MCP
server, and an image response from `webfetch`. Files must be visible inside the
sandbox. Hutian accepts PNG, JPEG, GIF, and WebP, caps each image at 8 MiB, and
caps a batch prompt and each tool result at eight images. Attachments are sent as
OpenAI-compatible `image_url` content parts, so the endpoint must be
`/v1/chat/completions` and the model must have vision support. Transcripts and
tool text name each attachment; base64 payloads never reach the terminal or the
Markdown transcript. A `view_image` call with an `"ask"` policy asks for
approval before the file is read. The interactive prompt has no attachment
command; use the model's `view_image` tool or a batch prompt.

When the model requests several tool calls in one assistant message, Hutian
runs them concurrently but presents their output in request order, so the
terminal reads as if the calls ran one after another: the first call's prompts,
output, and result appear as they happen while later calls queue theirs.
Approvals are asked when a call reaches the front, not up front, so a call that
needs approval waits there while the other calls keep running; a subagent
inside a batch asks for its own tools the same way. An abort stops the turn,
answers later approval questions as aborted, and suppresses the rest of the
batch's output, though calls that already started still finish and return their
results. Diagnostics take the same ordered path. Calls that depend on each
other must still be split across messages; the system prompt states this rule.

MCP tool calls show their JSON arguments with dim JSON highlighting. Error lines
are bold red when standard error is a terminal.

## Modes and output

Hutian starts the interactive shell only when stdin and stdout are both
terminals and no prompt argument is given. Any other invocation runs one batch
turn instead: the positional arguments are the first user message, or stdin is
read to EOF when there are none. Batch mode shows no prompt, suppresses
reasoning, tool calls, and tool output, denies `"ask"` tools because there is no
approval prompt, and writes only the main agent's final answer to stdout. A
turn with no final answer exits with an error instead of printing an empty
answer. On a terminal the final answer is rendered with the same Markdown and
syntax styling as the interactive shell; when stdout is redirected or piped it
stays plain text. `NO_COLOR` and `TERM=dumb` disable styling. Diagnostics stay
on stderr. If stdin is a terminal and no prompt is given, batch mode reports
how to supply one instead of reading a blind prompt.

```console
$ nix run github:knupfer/hutian#hutian -- "Summarize this repository"
$ cat question.txt | nix run github:knupfer/hutian#hutian > answer.txt
```

The launcher passes prompt arguments after `--`, so a prompt may start with a
dash:

```console
$ nix run github:knupfer/hutian#hutian -- --explain-the-question
```

### Session transcripts

Set `output.transcript = true` to record every session:

```nix
output = {
  verbosity = "normal";
  maxToolResultBytes = 8192;
  transcript = true;
};
```

Each session writes to a fresh directory under the user state directory:

```text
$XDG_STATE_HOME/hutian/transcripts/2026-11-26T104217Z/
  transcript.jsonl
  transcript.md
```

`XDG_STATE_HOME` defaults to `$HOME/.local/state` when unset. The launcher
reserves the directory atomically, so two sessions starting in the same second
get a numeric suffix instead of overwriting each other. The JSON Lines file is
canonical and contains `conversation.snapshot` events after each completed turn.
The Markdown file gives every prompt and block label a level-one heading and
demotes top-level ATX headings inside those blocks by one so they cannot collide
with the labels. It does not wrap content in synthetic code fences. The
launcher creates `transcript.jsonl` and `transcript.md` up front and mounts
those two files into the sandbox, so the shell appends in place as the session
runs. No transcript directory is exposed to the sandbox, and the files remain
after Ctrl+C. Because they are written from inside the sandbox, treat them as a
session log rather than a tamper-evident audit trail.

`output.verbosity` and the approval prompt apply to the interactive shell only.

The prompt starts in LLM mode; `Ctrl+X` switches to term mode. Each mode keeps
its own input buffer. LLM input is Markdown-highlighted and sent to the model;
term input is shell-highlighted and run with `/bin/sh -c`. Each term command is a
fresh shell, so `cd` and exported variables do not persist.

| Key | Effect |
| --- | --- |
| `Enter` | New line in LLM mode; execute in term mode. A trailing `\` or unclosed quote continues the command. |
| `Up`/`Down` | Recall history; in LLM mode, move through lines first. |
| `Backspace`/`Delete` | Edit text; deleting a newline joins lines. |
| Arrow keys, `Home`/`End` | Move the cursor; jump to line start or end. |
| `Tab` | Complete command names and paths in term mode. |
| `Ctrl+D` | Exit on empty input; in LLM mode, submit non-empty input. |
| `Ctrl+C` | Clear the current input; in term mode, cancel the running command. |

Prompt labels are dotted paths: the main agent prints `ask` for its input,
`think`, `answer`, `output`, and the tool name; a subagent `foo` prefixes them
with `foo.` (`foo.ask`, `foo.think`, `foo.answer`, `foo.shell`,
`foo.shell.output`); nesting extends the path (`foo.bar.ask`).

`output.verbosity` controls detail:

- `"low"`: tool calls with arguments and main-turn answers; other blocks show
  only their prompt.
- `"normal"`: adds main-agent thinking; a subagent's final answer streams dim.
- `"high"`: everything, including full reasoning and every subagent block, plus
  the exact system message and the exact JSON tool definitions sent with the
  request.

Only the user's prompt and the top-level answer use normal emphasis. Reasoning,
tool calls, tool output, subagents, and handlers are dimmed. Handler input is
shown only at high verbosity.

In `"ask"` mode an `approve` prompt appears with `[y] Yes` and `[n] No`; only
`y`/`n` decide, and `Ctrl+C` aborts the turn. Shell output appears under a dimmed
`shell.output` line and tool output under `<tool>.output`.

Shell, webfetch, and MCP results are capped at `output.maxToolResultBytes`
(default 8192) before they reach the model. A capped result keeps the first
quarter and last three quarters of the budget and carries a marker naming a
private file under the session's job directory that holds the retained output;
the shell tool can read the rest from there. Foreground command capture keeps at
most 4 MiB per stream. If that capture budget is exceeded, the result says so
and the marker names the retained tail rather than the complete command output.

A foreground `shell` command stops after `agent.shellTimeoutSeconds` (default
300). On timeout or Ctrl+C the command's process group is terminated, and a
timeout result contains the output collected so far.

Background jobs (`shell_background`) return a job id immediately; stdin is
closed. A bounded live tail of stdout/stderr is kept in memory and written to
the per-job log when the job's shell exits. `jobs` lists them, `job_output`
prints the end of a log (50 lines by default, at most 500) and can wait up to 30
seconds for a running job to finish first, and `job_kill` stops the process
group, including children left behind by an exited shell. Finished jobs are
announced between prompts and recorded in the transcript. Up to eight run at
once; exiting the shell stops any still running. Job output uses the same
`<tool>.output` layout.

## Configuration

The same options apply to all three helpers. The `sandbox`, `endpoint`, `output`,
and `agent` groups are required, and every nested key is mandatory. Omitting one
fails with an error naming the path; unknown keys are rejected. Write `null` for
`endpoint.apiKeyCommand` and `{ }` for an empty `subagent`, `mcp`, or `handlers`
map.

| Option | Description |
| --- | --- |
| `sandbox.packages` | `pkgs` selector for closures mounted under `/nix/store` and added to `PATH`. |
| `sandbox.writable` | Allow writes to `/source`; `false` mounts it read-only. |
| `sandbox.nixDaemon` | Expose the host `/nix/store` and Nix daemon socket. |
| `sandbox.network` | Direct gVisor networking; `true` is `host`, `false` is `none`. |
| `endpoint.url` | OpenAI-compatible chat or native `/completion` URL. |
| `endpoint.apiKeyCommand` | Command that prints the upstream key, or `null`. |
| `output.verbosity` | `"low"`, `"normal"`, or `"high"`. |
| `output.maxToolResultBytes` | Byte budget for one shell, webfetch, or MCP result (default 8192). |
| `output.transcript` | Record each session under `$XDG_STATE_HOME/hutian/transcripts/`. |
| `agent.model` | Model name sent to the endpoint. |
| `agent.shellTimeoutSeconds` | Limit for one foreground `shell` command, in seconds (at most 86400). |
| `agent.systemPrompt` | System message for every request. |
| `agent.tools` | `shell`, `webfetch`, `image`, `subagent`, and `mcp` policies. |

A minimal configuration:

```nix
{
  sandbox = {
    packages = pkgs: [ pkgs.coreutils pkgs.git ];
    writable = true;
    nixDaemon = false;
    network = false;
  };
  endpoint = {
    url = "http://127.0.0.1:8080/v1/chat/completions";
    apiKeyCommand = null;
  };
  output = {
    verbosity = "normal";
    maxToolResultBytes = 8192;
    transcript = false;
  };
  agent = {
    model = "your-model";
    shellTimeoutSeconds = 300;
    systemPrompt = "You are a careful coding assistant.";
    tools = {
      shell = "ask";
      webfetch = "deny";
      image = "deny";
      subagent = { };
      mcp = { };
    };
  };
}
```

See [`examples/hutian.nix`](./examples/hutian.nix) for the annotated version,
including commented subagent, MCP, and handler examples.

`/source` is read-only unless `sandbox.writable = true`. `sandbox.network = false`
is a hard gate: `GVISOR_NETWORK` cannot re-enable networking, but the host relay
still carries model traffic. With `sandbox.network = true`, the host's
`/etc/resolv.conf` is mounted read-only into the sandbox, so hostnames resolve
inside gVisor's host network mode.

`agent.tools.shell = "deny"` removes the shell tools from requests and refuses
calls; term mode still works. `"ask"` requires approval per command (job listing
and log reads are free), and `"allow"` runs automatically. `webfetch` and
`image` use the same values.

Subagents and MCP servers are configured under `agent.tools`:

```nix
tools = {
  shell = "ask";
  webfetch = "deny";
  image = "deny";
  subagent = {
    summarize = {
      model = "cheap-summary-model";
      description = "Fetch and summarize web pages when needed.";
      systemPrompt = "Fetch pages and summarize them concisely.";
      tools = { shell = "deny"; webfetch = "allow"; image = "deny"; subagent = { }; mcp = { }; };
    };
  };
  mcp = {
    search = {
      url = "https://mcp.example.test/mcp";
      policy = "ask";
      handlers = { };
    };
  };
};
```

MCP discovery and calls run in the sandbox, so `sandbox.network = true` is needed
for normal internet access. With networking enabled, the host resolver
configuration is mounted read-only, so a URL such as
`https://mcp.exa.ai/mcp` can be resolved. Use a local proxy when the server
needs credentials or a fixed network path.

### Tool result handlers

A handler is a subagent configuration attached to one MCP tool. It receives the
raw result and returns only its final answer, in its own context with its own
model and tools:

```nix
tools.mcp.szmcp = {
  url = "http://localhost:3001";
  policy = "allow";
  handlers.zim_get = {
    model = "tiny";
    description = "Summarize the article; preserve paths and citations.";
    systemPrompt = "Summarize tool output tersely; preserve facts and citations.";
    tools = { shell = "deny"; webfetch = "deny"; image = "deny"; subagent = { }; mcp = { }; };
  };
};
```

The handler has no `name`; its input prompt is
`mcp.<server>.<tool>.handler.ask`, nested under the tool call. When the agent
calls `mcp__szmcp__zim_get` (shown as `mcp.szmcp.zim_get`), the raw result
becomes the handler's entire prompt and only its answer is appended as the tool
result and recorded in the transcript. There is no separate `<tool>.output`
block: the prompt body is shown under the handler label and follows tool-output
visibility. Handlers can use real tools and their own MCP handlers; they never
inherit the caller's.

The handler's `description` is appended to the tool description after a newline.
An unknown handler is reported after discovery and ignored. Built-in tools and
error results bypass handlers.

### Nix inside the sandbox

Set `sandbox.nixDaemon = true` to expose the host Nix store and daemon socket:

```nix
sandbox = {
  packages = pkgs: [ pkgs.coreutils pkgs.git ];
  writable = true;
  nixDaemon = true;
  network = true;
};
```

`nix build`, `nix shell`, `nix run`, and `nix develop` then act as clients of the
host daemon, so builds run on the host. Flakes and the `nix` command are enabled,
and a CA bundle is provided for HTTPS fetches. The launcher supplies a local
registry mapping `nixpkgs` to the configuring flake's nixpkgs input; host
registries are hidden, so other indirect names are unavailable unless the
project defines them. Locked local builds work offline when their inputs are in
the store.

gVisor normally caches directory entries; the launcher disables that cache
(`--dcache=0`) so host changes appear. The interactive shell also avoids keeping
its working directory inside the shared directory, so each command sees the
current host state.

### Environment

The sandbox gets `TERM=xterm-256color` and `LANG=C.UTF-8`. Only these can be
overridden:

| Variable | Default | Description |
| --- | --- | --- |
| `GVISOR_PLATFORM` | `systrap` | Use `ptrace` if your host requires it. |
| `GVISOR_NETWORK` | `host` | `host` or `none`; ignored when `sandbox.network = false`. |

## Relay and API keys

Model traffic always goes through a host-side relay. The shell uses
`--llama-socket /run/hutian/llm.sock` and the logical URL
`http://hutian-relay/...`, so the real upstream host, credentials, query, and
fragment never enter the sandbox.

`endpoint.apiKeyCommand` is mandatory: set it to `null` or to a command that
prints the key:

```nix
endpoint.apiKeyCommand = "pass show llama/api-key";
```

The launcher starts `hutian-llm-relay` on the host, evaluates the command with
the host shell, and pipes its output to the relay. The command is trusted and
runs in the foreground before the sandbox, so password prompts work. Without a
key the relay uses `--no-auth` and sends no `Authorization` header.

The relay listens on a per-session Unix socket under `$XDG_RUNTIME_DIR` (or
`/tmp`), in a `0700` directory bind-mounted read-only at `/run/hutian`. The
sandbox can connect but cannot unlink or replace the socket, and the directory
holds no key material.

The relay uses a private framing protocol: the sandbox sends only a request body
and closes its write half. The relay forwards it to the fixed path and query of
`endpoint.url` with `Content-Type: application/json`,
`Accept: text/event-stream`, `Connection: close`, and `Authorization: Bearer
<key>` when configured. It uses a fresh upstream connection per request, returns
a four-byte status followed by the body (including SSE), and does not follow
redirects. Because the client never supplies a request line or headers, the
sandbox cannot choose the upstream, redirect the key, or use the relay as a
general proxy.

Keep `apiKeyCommand` as a fetcher (`pass`, `sops`, `cat`) rather than embedding
the key, because option values live in the Nix store. Do not read the key from
`/source` or the Nix store, which the sandbox can read.

## Security model

`sandbox.*` applies to everything in the sandbox; `agent.tools` restricts only
the model; `endpoint.apiKeyCommand` affects only the host relay.

- `runsc --rootless` runs the sandbox as your unprivileged host user in a user
  namespace; UID 0 inside maps to your host UID and gains no host privileges.
- `sandbox.network = false` removes direct networking only. The relay still
  reaches the fixed model upstream, and `sandbox.nixDaemon = true` still lets the
  host daemon fetch and build. A fixed-output derivation can send anything the
  sandbox can read to any URL the host reaches, so treat `network = false` as
  advisory in that mode.
- `sandbox.network = true` shares the host network namespace. `GVISOR_NETWORK`
  can narrow it to `none` but cannot widen `false`.
- `sandbox.writable = true` writes through to the host working directory. `false`
  still lets the model read `/source` and send it upstream; set `shell = "deny"`,
  `webfetch = "deny"`, and disable subagents (or use a local model) if
  confidentiality matters.
- The relay socket accepts only a request body for one fixed target. The key
  stays on the host, and every sandbox process can use the endpoint but cannot
  choose another upstream or read the key.
- `agent.tools.shell = "deny"` omits the shell tools and refuses calls. `"ask"`
  requires approval; `"allow"` runs automatically. Term mode still works.
- A static `dumb-init` runs as PID 1 to reap orphaned background jobs while
  keeping the controlling terminal and `/dev/tty` available.
- Writes outside `/source`, `/tmp`, and the mounted package store are refused.
- With `sandbox.nixDaemon = true`, the full host `/nix/store` and daemon socket
  are visible; other host paths, including flake registries, stay hidden.
- The sandbox uses `systrap` by default; set `GVISOR_PLATFORM=ptrace` if needed.

## Development

```console
$ nix build .#packages.x86_64-linux.hutian   # builds and runs the test suite
$ nix build .#checks.x86_64-linux.configuration
$ nix build .#checks.x86_64-linux.haskell-lint
$ nix build .#checks.x86_64-linux.nix-lint
$ nix build .#checks.x86_64-linux.liquid
$ nix fmt
```

The test suite combines HUnit and QuickCheck for the editor, prompt reducer,
rendering, completion, history, conversation, LLM requests and streaming, tool
plans and configuration, MCP, web fetches, jobs, framing, and interrupts, plus
integration tests for HTTP and relay streaming, MCP discovery and calls, shell
execution, and background jobs. Tests run one at a time with a buffered Tasty
report because some suites redirect stdout/stderr or install signal handlers.

`haskell-lint` runs HLint; `nix-lint` runs Statix and DeadNix. LiquidHaskell
verifies the pure modules `Hutian.Ansi`, `Hutian.Cli`, `Hutian.Command`,
`Hutian.Completion`, `Hutian.Conversation`, `Hutian.Editor`, `Hutian.History`,
`Hutian.Jobs`, `Hutian.Json`, `Hutian.Key`, `Hutian.Llm.Request`,
`Hutian.Llm.Settings`, `Hutian.Llm.Stream`, `Hutian.Paths`, `Hutian.Policy`,
`Hutian.Prompt`, `Hutian.Relay.Protocol`, `Hutian.Tool`, and `Hutian.Width`.
All checks also run during `nix build`, and `nix flake check` runs them with the
package build.

The package uses `GHC2021` and compiles with strict warnings and `-Werror`.

### Benchmarks

`nix build .#checks.x86_64-linux.benchmark` builds and runs the `tasty-bench`
suite in `bench/`, which covers the paths a session actually exercises:

- a complete model reply streamed through the real Markdown and ANSI presenter,
  once as a first token and once as 2000 token-sized pieces, written and flushed
  like the console;
- a shell result through the captured path (64 KiB, 256 KiB, and 1 MiB) that
  goes to the model, and through the streamed 1 MiB term-mode path;
- Markdown and syntax highlighting, SSE parsing, editor and prompt keystrokes,
  the redraw layout for a 500-line prompt, and the startup PATH scan behind Tab
  completion.

Each reported time is one run. For the streaming cases, divide the chunk count
by the time to get tokens per second. Save runs to compare them:

```console
$ cabal bench --benchmark-options='--timeout=5 --csv=bench.csv'
```

`scripts/bench.sh` measures the layer tasty-bench cannot reach. An Expect script
drives the interactive TUI through a real pty to report startup-to-prompt and
keystroke-echo latency. `expect` is fetched through Nix when it is not
installed. Set `HUTIAN_TUI_RUNS` to change the number of pty runs (default 3):

```console
$ scripts/bench.sh
```

Add `+RTS -s` to any Hutian run to print allocation and GC statistics.

## Requirements

- Linux with unprivileged user namespaces enabled.
- x86_64 or aarch64.

If user namespaces are disabled, `runsc` reports an error. On Debian-style
systems:

```console
$ sudo sysctl kernel.unprivileged_userns_clone=1
```
