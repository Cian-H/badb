# badb

A lightweight, agentic microharness.

![badb TUI](docs/tui-screenshot.png)

badb is a small, contract-governed harness core designed to grow at runtime rather than ship a fixed feature set. When you need a new capability, you or an agent:

1. designs a TDD contract for the feature (`spec.geis.scm`),
2. implements a plugin that fulfills that contract (`plugin.scm`), and
3. installs and locks the resulting bundle into the harness gate

as a self-contained *geasa bundle* (contract spec + plugin + manifest), either system-wide or scoped to a project.

## About the name

In Celtic mythology, **Badb** (pronounced "bave", like "cave" with a "b") is a shapeshifting deity associated with cunning. She granted heroes great powers, but only through rigid *geasa* (contracts); power that was lost if the contract was broken.

That is how this harness works: the harness morphs into whatever shape you require, granting powerful agentic capabilities governed by verified contracts.

**Status:** Alpha — ships with a pure microkernel, 77 contract-verified geasa bundles, and a full-featured interactive terminal user interface (TUI).

---

## Table of Contents

- [Quickstart](#quickstart)
- [Architecture & Core Concepts](#architecture--core-concepts)
  - [The Microkernel](#the-microkernel)
  - [Geasa Bundles](#geasa-bundles)
  - [Project Infrastructure (`.badb/`)](#project-infrastructure-badb)
- [CLI Reference](#cli-reference)
  - [Global Commands](#global-commands)
  - [`badb geis` Subcommands](#badb-geis-subcommands)
  - [`badb ctx` Subcommands](#badb-ctx-subcommands)
- [Interactive TUI Guide](#interactive-tui-guide)
  - [Modes & Navigation](#modes--navigation)
  - [Slash Commands](#slash-commands)
  - [Dynamic Geis Synthesis Workflow](#dynamic-geis-synthesis-workflow)
- [Model & MCP Configuration](#model--mcp-configuration)
  - [Model Providers & Endpoints](#model-providers--endpoints)
  - [MCP Server Integration](#mcp-server-integration)
- [Optional System-1 Geis Gate](#optional-system-1-geis-gate)
- [Testing & Quality Verification](#testing--quality-verification)
- [Project Layout](#project-layout)
- [License](#license)

---

## Quickstart

The development environment is fully reproducible via [GNU Guix], pinned to a specific channel revision.

Drop into the shell:

```sh
./scripts/devenv
```

Or invoke the Guix time-machine directly:

```sh
guix time-machine -C channels.scm -- shell -m manifest.scm
```

### Launching badb

```sh
# Start the interactive TUI (default)
./scripts/devenv -- ./scripts/badb

# View CLI options
./scripts/devenv -- ./scripts/badb --help

# Initialize badb in your current repository
./scripts/devenv -- ./scripts/badb init
```

### Installing as a Single-File Executable (`~/.local/bin/badb`)

Build a relocatable single-file executable, install it to `~/.local/bin/badb`, and bootstrap the base geasa into `~/.local/share/badb/geasa`:

```sh
just install
```

Or manually:

```sh
./scripts/dist --single-file -o dist/badb
install -Dm755 dist/badb ~/.local/bin/badb
~/.local/bin/badb bootstrap --from ./src/geasa
```

Terminal output respects standard `NO_COLOR` and `FORCE_COLOR` environment variables.

---

## Architecture & Core Concepts

badb is partitioned into a zero-macro, mutation-bounded microkernel and an extensible user space composed of self-contained *geasa*.

### The Microkernel

The core microkernel lives under `src/badb/kernel/` (`(badb kernel ...)`):

- **`registry.scm`**: In-memory registry tracking features, active tools, system components, and metadata.
- **`journal.scm`**: Append-only provenance log (`.badb/journal.jsonl`) recording iterations, checkpoints, and execution history.
- **`transaction.scm`**: Transactional isolation and rollback machinery.
- **`digest.scm`**: Cryptographic content digests and manifest pinning (`sha256`).
- **`geis-gate.scm`**: Kernel-owned verification gate that replays contract specifications (`spec.geis.scm`) inside isolated subprocesses before locking capabilities into runtime.
- **`ipc.scm`**: Safe inter-process communication primitives.

Formal kernel invariants (zero user-space imports, epistemic purity, McCabe complexity limits, whitelist containment) are continuously verified in the test suite (`test/test-kernel-design.scm`).

### Geasa Bundles

Every capability, surface, runtime, or persona is encapsulated as a bundle under `src/geasa/<feature-id>/` (or `.badb/geasa/<feature-id>/`):

```text
<feature-id>/
├── manifest.scm      # Feature ID, version, entrypoints, and sha256 checksums
├── spec.geis.scm     # Executable contract specifications (property tests & invariants)
├── plugin.scm        # Implementation module: (geasa <feature-id> plugin)
└── workflow.sema     # Optional: Sema workflow, prompts, and cassettes for synthesized bundles
```

When badb starts or loads a bundle, `geis-gate` executes the bundle's `spec.geis.scm`. If any contract assertion fails, the bundle is rejected.

Bundles are discovered in `BADB_GEIS_PATH` (colon-separated when set; otherwise the roots are `geis`, the user store `~/.local/share/badb/geasa`, `src/geasa`, and any `<load-path>/geasa` directories — see `geis-bundle-search-path` in `src/badb/geis/bundle.scm`). `.badb/geasa` is the kernel gate's read-only lock store for verified bundles.

#### Project bundle isolation and permissions

Bundles mounted from `.badb/geasa`, `.badb/workflows`, or extra project search paths are
untrusted. A manifest cannot mark itself trusted. Built-in bundles are trusted only when
badb wires them directly as part of its installed application. Project plugins must list
their exported tool names in `tools`; the loader does not evaluate a plugin in the host
process to discover exports.

Each project tool runs in a bubblewrap worker with a clean environment, a temporary home,
read-only access to badb's source and Guix store, a private process namespace, and no network
namespace access. The project workspace and host home are not mounted into the worker. A
120-second timeout terminates stuck workers. Plugins can still start child processes using
programs visible in the Guix store, but those children remain in the private namespaces.
Permissions are deny-by-default: an absent `capabilities` list grants nothing. Declared
`(kind target)` requests are granted only when the host supplies an approving
`capability-provider`; the worker calls those attenuated host closures over the worker's
JSON protocol. Existing project plugins that use ambient filesystem, network, or environment
access must migrate those operations to `geis-capability` and request the narrow target they
need. The worker's Guile module paths are limited to badb source and the active Guix store
profile, which remains readable so the runtime can load. Each tool call gets a fresh worker,
so plugins must not rely on process-local globals persisting between calls. If bubblewrap or
the Guix store is unavailable, the worker fails closed.

### Project Infrastructure (`.badb/`)

Running `./scripts/badb init` or `onboard` establishes project-scoped harness state in `.badb/`:

- `.badb/geasa/`: Local geasa bundles scoped to the repository.
- `.badb/workflows/`: Declarative workflows (e.g. `verify.sema`).
- `.badb/memories/`: Persistent project memory (e.g. `architecture.md`, `symbols.md`).
- `.badb/rules.scm`: Project-specific constraints and prompt additions.
- `.badb/journal.jsonl`: Checkpoint and audit log.

---

## CLI Reference

### Global Commands

```sh
# Launch the interactive TUI
./scripts/badb [tui] [--clean]
#   --clean    start with stock defaults (no user/project config or geasa)
#   --serve <stdio|unix://PATH|tcp://HOST:PORT>   serve the TUI for remote clients
#   --attach <stdio|unix://PATH|tcp://HOST:PORT>  attach to a served TUI session
#   --ssh <host>               attach to a served TUI over SSH

# Initialize project geasa, workflows & memories in current workspace
./scripts/badb init

# Fetch, verify, and lock base geasa into the user store
./scripts/badb bootstrap [--from ./src/geasa]

# Onboard project toolchain & synthesize baseline geasa
./scripts/badb onboard [--workspace <dir>]

# Run the test suite
./scripts/badb test

# Run the built-in stdio filetree MCP server
./scripts/badb mcp-filetree

# Run the Sema plugin synthesis workflow
./scripts/badb synthesize <feature-id> [options]

# Inspect, verify, or manage geasa bundles
./scripts/badb geis <subcommand>

# Context index token virtualization statistics
./scripts/badb ctx stats

# Serve the Agent Client Protocol over stdio (editor surface)
./scripts/badb acp

# Help and version flags
./scripts/badb -h, --help
./scripts/badb -V, --version
```

### `badb geis` Subcommands

The `geis` CLI manages contract specifications, verification, packaging, and distillation. Package-management subcommands (`add`, `remove`, `update`, `sync`, `pin`, `unpin`, `repin`, `rollback`, `enable`, `disable`) accept a `--user` or `--project` scope flag (default: `--user`):

| Subcommand | Description |
| :--- | :--- |
| `badb geis list` | List all discovered bundles along with lock and verification status. |
| `badb geis status [fid]` | Show status and manifest details for a specific bundle or all bundles. |
| `badb geis verify <fid>` | Replay a bundle's contract spec inside a disposable kernel subprocess. |
| `badb geis verify --all` | Run parallel verification across all registered geasa bundles. |
| `badb geis model [name]` | Inspect or set the default model for geis contract synthesis. |
| `badb geis synthesize <fid>` | Run the Sema plugin synthesis workflow for a locked feature. |
| `badb geis pack <fid>` | Create a distributable tarball (`.tar.gz`) of the bundle with hashes. |
| `badb geis install <dir>` | Lock and verify a bundle directory into the kernel gate. |
| `badb geis pin <dir...>` | Recompute and update `sha256` content pins in `manifest.scm`. |
| `badb geis replay <fid>` | Replay a synthesized bundle's recorded workflow and verify hash matches. |
| `badb geis distill [--analyze-only]` | Distill recent agent execution trajectories into a reusable Geis bundle. |
| `badb geis onboard [--workspace <dir>]` | Inspect workspace toolchains and synthesize baseline geasa. |
| `badb geis add <url>#<subpath>[@<ref>]` | Fetch and lock a bundle from a remote git repository into a scope. |
| `badb geis remove <fid>` | Remove an installed bundle from a scope. |
| `badb geis update [fid]... [--force]` | Refresh installed bundles from their git sources (skips pinned or locally modified bundles unless forced). |
| `badb geis sync` | Reconcile a scope with the geasa declared in the config (install missing, prune undeclared). |
| `badb geis pin <fid>` / `unpin <fid>` | Pin or unpin a bundle's version so `update` skips it. |
| `badb geis rollback <fid>` | Roll a bundle back to its previously installed version. |
| `badb geis enable <fid>` / `disable <fid>` | Toggle whether a bundle is active in a scope. |

### `badb ctx` Subcommands

```sh
# Show BM25 context index stats and token virtualization savings
./scripts/badb ctx stats
```

---

## Interactive TUI Guide

![badb vanilla TUI](docs/tui-screenshot.png)

*Vanilla TUI captured with `./scripts/screenshot-tui` (zero user or project configuration).*

The terminal interface provides an interactive coding and steering environment for agentic ReAct loops.

### Modes & Navigation

- **Input Prompt:** Type regular messages to talk to the agent. Use `@` to reference workspace files, `Tab` / `Shift + Tab` to complete slash commands and `@` mentions, `Ctrl + R` to fuzzy-search input history, `Ctrl + X` to compose in `$EDITOR`, `Shift + Enter` to insert a newline, and `Ctrl + Z` to undo input edits.
- **Command Palette:** Press `Ctrl + K` (or `/keys`) to open the chord-free command palette with fuzzy search and the active keybinding table.
- **Shell Commands:** Prefix input with `!` (or use `/sh <cmd>`) to execute local shell commands directly.
- **Scheme Evaluation:** Prefix with `,` or enter an s-expression `(...)` (or use `/eval <expr>`) to evaluate Guile Scheme in the running harness.
- **Message Selection:** Use `Ctrl + Up` and `Ctrl + Down` to navigate message history blocks; `PageUp` / `PageDown` scroll the transcript; `Ctrl + F` (or `/find <query>`) searches it.
- **Fold/Unfold:** Press `Ctrl + O` to collapse or expand the selected message card (`Ctrl + E` also toggles collapse while a card is selected; `/fold` toggles all tool and thinking cards).
- **Interactive Steering:** While an agent loop is running, type text and press `Enter` to queue steering instructions (or use `/steer [--urgent|!] <text>`).
- **Interrupt:** While a run is active, `Esc` interrupts the agent at its next boundary and `Ctrl + C` force-stops the run and its subprocesses (equivalently `/interrupt` and `/stop`). In `chat` mode, `Ctrl + C` exits the TUI.
- **Menus:** Typing `/` opens categorized, nested command menus (`Up`/`Down` to navigate, `Enter` to select, `Esc`/`Left` to go back or close), as do `/model`, `/endpoint`, and `/config`.

### Slash Commands

The TUI provides built-in commands for managing the session, models, tools, and contracts:

#### Model & Endpoint
- `/model [NAME]` — Switch active model (opens selection menu if name is omitted).
- `/models` — Query and list available models from the active endpoint.
- `/endpoint [URL]` — Switch API base URL (opens selection menu if omitted).
- `/provider [NAME]` — Switch or inspect provider presets (e.g. `openai`, `anthropic`, `local`).
- `/config [CMD]` — Inspect, reload, save, or set badb configuration (opens menu if omitted).
- `/theme [NAME]` — Switch UI theme with live preview.

#### Environment & MCP
- `/mcp` — Manage Model Context Protocol servers:
  - `/mcp list` — Show configured MCP servers and tool counts.
  - `/mcp start <name|all>` — Start MCP server processes.
  - `/mcp stop <name|all>` — Stop running MCP servers.
  - `/mcp restart <name|all>` — Restart servers.
  - `/mcp tools [name]` — Inspect available MCP tools.
  - `/mcp add <name> <cmd> [args...]` — Register a new MCP server.
  - `/mcp remove <name>` — Remove an MCP server configuration.

#### Safety & State
- `/guardrail [LEVEL]` — Set execution guardrail policy (`disabled`, `permissive`, `cautious`, `strict`, `paranoid`).
- `/checkpoint [DESC]` — Take a snapshot of the current workspace state.
- `/rollback [ID]` — Revert workspace to latest or specified checkpoint.
- `/fork [ID]` — Create a conversation branch at the current or specified checkpoint.
- `/replay <ID>` — Restore a saved conversation and workspace checkpoint.
- `/compact` — Compact conversation history to reduce context window usage.
- `/resume` — Resume a saved chat session from disk.
- `/export [PATH]` — Export the current conversation as pretty Markdown.
- `/rename [NAME]` — Rename the current chat (also updates the saved session title).
- `/clear` — Clear the conversation buffer.

#### Workspace & Execution
- `/todo [add|toggle|remove|clear]` — Manage the interactive session task list.
- `/diff [ARGS]` — View formatted unstaged `git diff` output in the transcript (opens the diff-review modal when no args are given).
- `/steer [--urgent|!] <TEXT>` — Queue steering text for the running or next agent loop.
- `/interrupt` / `/stop` — Halt the agent at its next boundary or force-stop the active run.
- `/subagents` — List active subagents for the current run.
- `/debug [SUB]` — Debug helpers: `dump-chat`, `dump-trajectory`, `dump-state`, and Guile hooks.

#### UI & Navigation
- `/keys` — Open the command palette with fuzzy search and the active keybindings (`Ctrl + K`).
- `/sessions` — Browse and resume saved chat sessions.
- `/agents` — Open the live subagent mission-control monitor.
- `/drawer [next]` — Toggle the right-hand side drawer (or cycle its panels).
- `/notifications` — Open the notification history modal.
- `/find <QUERY>` — Search the transcript (`Ctrl + F`).
- `/copy [code]` — Copy the selected or last reply to the clipboard.
- `/fold` — Fold or unfold all tool and thinking cards.
- `/help` — Show the categorized help manual and shortcuts.
- `/quit` — Exit the harness (`Ctrl + C` or `Ctrl + D` in chat mode).

#### Context & Knowledge
- `/rules` — View discovered project rules, conventions, and filetree structure.
- `/context` — Display token usage breakdown and context metrics.
- `/ctx [stats|query]` — Query the BM25 context index or show token virtualization savings.
- `/skills` — List active agent skills.
- `/memories [TOPIC]` — Read and query persistent knowledge notes in `.badb/memories/`.
- `/usage` — Show cumulative session token consumption.
- `/features` — List all registered kernel and geasa features.
- `/journal` — View recent checkpoint and iteration provenance from `journal.jsonl`.

#### Geasa Contracts & Synthesis
- `/geis add <feature description>` — Trigger the agentic synthesis loop to create and verify a new feature bundle.
- `/geis model [name]` — Inspect or set default LLM model for geis contract synthesis.
- `/geis list` — Display status of all discovered and locked geasa bundles.
- `/geis status [fid]` — Check status and hash of locked contract(s).
- `/geis verify <fid>` — Run verification for a bundle (replays the locked copy in `.badb/`).
- `/geis synthesize <fid>` — Run the Sema plugin synthesis workflow for a locked feature.
- `/geis bindings` — Show shifting geis bindings and the journal plot.
- `/geis bootstrap` — Initialize project geasa structure.
- `/geis distill` — Analyze recent tool usage patterns and distill into a new geis bundle.

### Dynamic Geis Synthesis Workflow

To extend badb with a new capability at runtime:

1. Launch the TUI: `./scripts/badb`
2. Run `/geis add <description>` (for example: `/geis add git-commit-helper`).
3. An agent synthesizes:
   - Contract test suite: `spec.geis.scm`
   - Implementation plugin: `plugin.scm`
   - Manifest with metadata: `manifest.scm`
4. The kernel's `geis-gate` executes the spec in a subprocess.
5. Upon passing, the bundle is locked into the registry and immediately available without restarting the harness.

---

## Optional System-1 Geis Gate

An optional gate in the autonomous ReAct loop consults a cheap "system 1"
judgment model after tool calls have executed. When it judges that the recent
activity repeats a reusable capability the harness lacks, it pauses the task
and injects the contract-gated geis synthesis instruction; otherwise it fails
open and the loop continues unchanged.

- **Provider:** `providers-systemone` speaks the TypeSafe Jev HTTP API directly
  (`POST https://api.typesafe.ai/v1/systemone`, bearer `TYPESAFE_API_KEY`).
  It never routes through the jev MCP server.
- **Policy:** `policies-systemone-gate` acts only on a confident `generate_geis`
  (stop and synthesize) or `ask_user` (escalate) choice with companion-Noul
  agreement. Low confidence, a failed Noul, transport errors, timeouts, or an
  unparseable answer all fail open to `continue`.
- **Triggers:** the ReAct `post-turn` hook (throttled by `every-nth-step`) and
  the `detect-step-loops!` exploration tripwire. Both respect the post-stop
  cooldown and skip while `spec.lock`/`spec.synthesize` are running.
- **Disabled by default:** an absent config block means zero hooks and
  byte-identical loop behavior.

Every evaluated or skipped step journals one row with
`feature-id: systemone-gate` and checkpoint `post-turn` or
`exploration-checkpoint`. To enable it in `.badb/config.scm`:

```scheme
(options
  (providers
    (typesafe
      (endpoint "https://api.typesafe.ai/v1/systemone")
      (api-key "...") ; or export TYPESAFE_API_KEY
      (kind systemone)))
  (systemone-gate
    (enabled #t)
    (provider typesafe)
    (model "jev-latest")
    (auto-accept 0.8)
    (noul-floor 0.5)
    (every-nth-step 1)
    (max-history 24)
    (cooldown-steps 5)
    (max-context-chars 4000)))
```

---

## Model & MCP Configuration

### Model Providers & Endpoints

badb supports any OpenAI-compatible or local model endpoint (such as llama.cpp, Ollama, LM Studio, or vLLM), as well as Anthropic and direct provider adapters via `providers-model`.

You can configure endpoints through:
- **Environment variables:**
  ```sh
  export BADB_API_KEY="your-api-key"
  export BADB_ENDPOINT="http://localhost:1234/v1"
  export BADB_MODEL="llama-3.3-70b-instruct"
  ```
- **Interactive TUI commands:**
  ```text
  /endpoint http://localhost:11434/v1
  /model llama3.3:latest
  /provider openai
  ```
- **Configuration files:** Saved under `.badb/config.scm` or `~/.config/badb/config.scm`.

### MCP Server Integration

Connect any standard MCP server over stdio:

```text
/mcp add filesystem guile -s src/badb/capabilities/filetree-mcp.scm
/mcp start filesystem
/mcp tools
```

Or run badb's built-in filetree MCP server as a standalone subprocess for other tools:

```sh
./scripts/badb mcp-filetree
```

---

## Testing & Quality Verification

badb features a comprehensive testing pipeline covering kernel invariants, adversarial attack vectors, contract replays, and headless TUI interactions:

```sh
# Run bootstrap test suite (kernel invariants + all geasa specs)
./scripts/test

# Run geasa contracts only in parallel
./scripts/verify-geasa

# Run end-to-end integration and TUI tests
./scripts/devenv -- ./scripts/test-e2e

# Run only non-TUI integration tests
./scripts/devenv -- ./scripts/test-e2e --integration

# Run headless TUI terminal scenarios via tui-test
./scripts/devenv -- ./scripts/test-e2e --tui

# Run adversarial challenger suites
./scripts/devenv -- ./scripts/test-adversarial

# Run the ACP Test Compatibility Kit against `badb acp`
./scripts/devenv -- ./scripts/test-acp-tck
```

### Real Model Testing

By default, e2e chat tests run against a hermetic mock endpoint (`test/e2e/fake-endpoint.scm`). To execute against a live model:

```sh
E2E_CHAT_ENDPOINT=http://127.0.0.1:1234/v1 \
E2E_CHAT_MODEL="your-model-id" \
./scripts/devenv -- ./scripts/test-e2e
```

---

## Project Layout

```text
badb/
├── channels.scm / manifest.scm   # Pinned GNU Guix environment definitions
├── LICENSE.md                    # LGPLv3 license terms
├── docs/tui-screenshot.png       # Vanilla TUI screenshot
├── scripts/
│   ├── badb                      # Harness CLI entrypoint launcher
│   ├── devenv                    # Guix time-machine development shell wrapper
│   ├── dist                      # Relocatable Guix pack tarball builder
│   ├── format-scheme             # cl-indentify formatter & bundle manifest re-pinner
│   ├── screenshot-tui            # Vanilla TUI screenshot capture via tui-test
│   ├── test                      # Bootstrap unit and kernel invariant test runner
│   ├── test-acp-tck              # ACP Test Compatibility Kit runner
│   ├── test-adversarial          # Adversarial challenger test runner
│   ├── test-e2e                  # Headless end-to-end and TUI test runner
│   ├── commit-feature            # Run tests, stage one bundle, commit, tag geis/<fid>
│   ├── update-version            # Bump VERSION and regenerate derived version files
│   └── verify-geasa              # Parallel geis contract verification script
├── src/
│   ├── badb/                     # Microkernel core, bundle tooling & CLI dispatch
│   │   ├── kernel/               # Pure kernel: digest, geis-gate, ipc, journal, registry, transaction
│   │   ├── spec.scm              # Contract & property test engine
│   │   ├── dist.scm              # Relocatable bundle distribution helper
│   │   ├── version.scm           # Version constant
│   │   ├── geis/                 # Bundle discovery, capabilities, worker & verification (gate tooling; the gate itself is kernel/geis-gate.scm)
│   │   ├── capabilities/         # filetree-mcp (stdio MCP server)
│   │   ├── surfaces/cli.scm      # CLI rendering, formatting & ANSI colors
│   │   └── main.scm              # Command-line entrypoint & option dispatch
│   └── geasa/                    # Modular capability bundles (the geasa):
│       ├── agents-*              # code-review, coordination, extract-chunks, lifecycle, subagent, tool, verified-lookup, verify-tests
│       ├── capabilities-*        # bubblewrap, code-nav, context-index, fs-tools, git, history-tools, lsp, macro, mcp, mcp-server, rtk, scheme-eval, skills, structural-editing, treesitter, tui-git
│       ├── foundation-*          # config, log, srfi-253, util
│       ├── persona-*             # badb, base, extractor, fact-checker, investigator, reviewer, synthesizer, test-runner
│       ├── policies-*            # guardrail, systemone-gate, tui-handoff
│       ├── providers-*           # model, systemone
│       ├── runtimes-*            # context, editor, freshness, geis-loader, geis-pkg, geis-updater, loop-guard, prompt, react, react-stream, retry, rollback, synthesis, verify, workflows
│       └── surfaces-*            # acp, agent-monitor, command-palette, config-modal, context-inspector, crud, debug, diff-review, drawer, geis-manager, geis-updater, knowledge-browser, mcp-manager, notify, overlay, session-browser, spec-tools, theme, tui, tui-handoff, widgets
├── workflows/                    # Declarative Sema workflows
└── test/                         # Test fixtures, adversarial suites, specs & e2e tests
```

---

## License

badb is released under the **GNU Lesser General Public License v3.0** (LGPLv3). See [LICENSE.md](LICENSE.md) for complete details.

[GNU Guix]: https://guix.gnu.org
[GNU Guile]: https://www.gnu.org/software/guile/
