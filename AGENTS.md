# AGENTS.md: emagent

These are the instructions for coding agents and humans who work in this
repository. Read them before you change anything.

## What this is

There are two Emacs packages in one repository:

| Package | Files | Prefix | Role |
|---|---|---|---|
| `emagent-acp` | `emagent-acp/emagent-acp-*.el` | `emagent-acp-` | The ACP v1 client library. JSON-RPC over stdio, sessions, prompt turns, permissions, and `fs/*` and `terminal/*` providers. It has **no UI**. |
| `emagent` | `emagent/emagent*.el` | `emagent-` | The chat experience in Org buffers. It is built only on the public `emagent-acp-` API. |

The target agents are claude-agent-acp, codex-acp, and agy (`agy acp`).
They are separate projects. Do not vendor them, do not add them as
submodules, and do not patch them from here.

The design and the protocol notes are in `docs/`. Start with
`docs/technical_architecture.org`, `docs/CONFORMANCE.org`, and
`docs/ACP-CLIENT.org`. The spec
copy is in `docs/acp/`.

## Rules

1. **Conform to ACP v1, and only to ACP v1** (`docs/CONFORMANCE.org`). Each
   client MUST in `docs/ACP-CLIENT.org` section 9 has a test. Advertise a
   capability only when the code implements it, and never advertise a
   vendor `_meta` opt-in. Never call a method that the agent did not
   advertise. Never read `_meta`. Ignore unknown update variants, unknown
   keys, unknown notifications, and unknown enum values. Do not fail on
   them.
2. **No special cases for agents.** No code path may depend on which agent
   is connected. Outside attribution headers, agent names appear only
   in the agent registry. A lint test enforces this. When an agent
   breaks the spec, tolerate it, count
   it, and record the loss in the CONFORMANCE.org matrix. Do not add a
   workaround. Consistency is more important than streaming latency.
3. **Layering.** `emagent-*` UI code uses only the public API of
   `emagent-acp-*` (names without `--`). The client library never requires
   org, a window, or a buffer of the UI. The client state (one canonical
   model) is the source of truth, and buffers are views of it.
4. **Multi-session from day one.** Assume that many connections run at the
   same time (one agent process per connection) and many sessions run on
   one connection. Never use a global "current session" or "current
   process". All state is in the connection and session objects. Every
   callback receives the connection and session. No code may depend on the
   selected buffer or window when a message arrives.
5. **Org is the product.** The chat buffer is Org. ACP Markdown is
   converted to Org: fences become `#+begin_src`, and headings are demoted
   below the turn heading. Text is line-buffered (CONFORMANCE.org rule 7),
   so the converter sees only complete lines and never rewrites text that
   is already in the buffer.
6. **Simplicity.** Prefer a small amount of plain Elisp. Use `cl-defstruct`,
   not EIEIO. Do not add a package dependency beyond Emacs 29.1 built-ins
   without approval. No heuristics on agent text: ACP is typed, so use the
   types.
7. **Security.** Agent content is untrusted. Never `eval` it. Never open
   links or locations outside the session roots without user action. Check
   `fs/*` and `terminal/*` paths against the session roots. Neutralize
   terminal control sequences in the text that we show. Keep secrets out of
   logs: the traffic log is opt-in, and it redacts `authMethods` and env
   values.

## Performance (critical)

Emacs is single-threaded. A slow filter freezes the user's editor, so
performance bugs count as correctness bugs.

- **The process filter does minimum work.** It appends the chunk to a
  pending string, splits on `\n`, parses the complete lines with
  `json-parse-string` (C code), and queues them. It does no rendering, no
  regexes on the payload, no `concat` in a loop over the whole buffer, and
  no `buffer-string`.
- **Dispatch on a timer with a time budget** (`emagent-acp-drain-budget`,
  default 10 ms). Yield to redisplay and input between batches. Do not
  route while `inhibit-redisplay` is non-nil.
- **Coalesce rendering.** Line-buffer the message text, and render each
  dirty session once per drain, at most every `emagent-render-interval`
  (50 ms). Insert at a marker, not with `goto-char (point-max)` and a
  search. Do not refontify the whole buffer. Do not call `org-element` on
  each chunk.
- **Patch tool calls in place** through markers stored in the tool-call
  struct (O(1) lookup by `toolCallId` in a hash table). Never search the
  buffer for a heading.
- **Bound everything.** Tool output that we show is truncated (user option)
  with a "show all" button. Terminal output follows `outputByteLimit`. The
  traffic log has a size cap.
- **No polling.** Use sentinels, filters, and timers only. Use
  `accept-process-output` only in sync helpers for tests and batch use.
- **Startup cost is zero.** Autoload the entry points. Requiring the
  packages must not start processes or read the network.
- **Allocation.** Parse JSON to plists with `:false-object :false
  :null-object :null`. Do not convert the parsed object again. Keep the
  object as it came and read it with `plist-get`.

### Benchmarks

`make bench` byte-compiles and runs `test/emagent-bench.el` in batch
mode across 20 workloads (recorded traffic in `docs/probes/live/*.jsonl`
and generated streams) through the real filter, dispatch, and render
path, enforcing a four-part gate (`emagent-bench-limits`): per-phase
work-time ceilings (excl. GC), per-phase wall-time pause ceilings (incl.
GC, with zero uncaptured GCs), deterministic `memory-use-counts`
allocation budgets, and total wall-time targets.  `make
bench-interactive-gc` runs the same suite at `gc-cons-percentage` 0.1
as a diagnostic.  Key targets include:

| Benchmark | Target |
|---|---|
| Parse and queue 10k small messages (filter only) | < 50 ms |
| 1 MB single JSON line in 4 KB reads | < 25 ms |
| Stream 1 MB of agent text in 4 KB chunks into an Org chat buffer | < 250 ms total, no pause > 25 ms, work <= 5 ms |
| 500 tool calls, each with 3 updates (UI / client) | < 100 ms / < 50 ms |
| 50 diff/large tool calls + budgeted view reopen | < 200 ms total, reopen work <= 12 ms |
| Incremental native `font-lock` (128 KB Org stream) | < 350 ms total, font-lock work <= 5 ms |
| 8 concurrent sessions streaming at the same time | no pause > 25 ms, work <= 5 ms |

A change to the filter, the dispatch, or the rendering must include a
`make bench` run before and after, and the result in the MR description. A
regression of more than 10% needs an explanation.

## Coding conventions

- Every file has `lexical-binding: t`, a correct package header, and passes
  `checkdoc`. The byte-compile has no warnings (`byte-compile-error-on-warn`).
- Public names are `emagent-acp-NAME` or `emagent-NAME`. Private names use
  `--`. Every `defcustom` has `:type` and `:group`.
- JSON goes through `emagent-acp--json-*` helpers only. The traps:
  - `nil` serializes as `{}`.
  - Arrays must be vectors.
  - `false` is `:false`.
  - `null` is `:null`.
- Key bindings follow the Emacs rules. Major modes use `C-c C-LETTER`
  or `C-c PUNCTUATION`. `C-c LETTER` is for users.
- Do not use `sit-for` or `sleep-for` in library code.
- Keep each definition at cyclomatic complexity 15 or less and cognitive
  complexity 20 or less (`make complexity`, run in CI). Split a function
  that grows past them into named helpers. Do not raise the limits.

## Tests

- `make test` runs the ERT suite in `emacs -Q --batch`. It must pass with
  no network and no agent installed. The tests use:
  - the **fake transport** (unit), where scripted incoming messages go
    straight into the dispatcher;
  - `test/fake-agent.py` (integration over real pipes, stdlib Python 3,
    with JSONL scenario files in `test/scenarios/`);
  - **replay fixtures** from `docs/probes/` for rendering tests.
- `make live AGENT=claude|codex|agy` runs the opt-in tests against
  real agents. They cost tokens and need logins. Never run them as part
  of `make test`.
- Every bug fix comes with a regression test. Every ACP feature comes with
  a test for the success path, a capability-absent path, and an error path.
- Coverage target: every public function, every `session/update` variant,
  and every incoming request method.

## Commands

```sh
make compile      # byte-compile, warnings are errors
make lint-deps    # once: install package-lint into .lint/ (network)
make lint         # checkdoc and package-lint (if installed)
make complexity   # fail on a definition over cyclomatic 15 or cognitive 20
make test         # ERT, offline
make bench        # performance benchmarks
make live AGENT=claude   # opt-in, real agent
make live AGENT=claude RECORD=docs/probes/live   # also record fixtures
tools/acp-probe.py --prompt "hi" -- npx -y @agentclientprotocol/claude-agent-acp
```

## Agent commands (for live tests)

| Agent | Command |
|---|---|
| Claude | `npx -y @agentclientprotocol/claude-agent-acp` |
| Codex | `npx -y @agentclientprotocol/codex-acp` |
| Antigravity | `agy acp` (agy 1.5.23 or later) |

## AI attribution

When an AI coding agent helps write package code, update the affected
package's main file (`emagent/emagent.el` or `emagent-acp/emagent-acp.el`).
Follow [MELPA's guidance](https://github.com/melpa/melpa/blob/master/CONTRIBUTING.org)
and put one `;; Assisted-by: AGENT_NAME:MODEL_VERSION` line per distinct
agent and model immediately below `Author`.

- For work done through Emagent, use
  `;; Assisted-by: Emagent/AGENT_NAME:MODEL_VERSION`.
- Preserve existing credits and avoid duplicates. Verify the agent, model
  version and client from the session or contributor. Ask when unsure.
- Keep the human author and maintainer. The maintainer reviews all
  AI-assisted contributions before merging.
- Keep the GPL-3.0-or-later SPDX notice in every source file and the full
  license in `LICENSE`.

## Commits

Before committing, verify that `git var GIT_AUTHOR_IDENT` and
`git var GIT_COMMITTER_IDENT` each use the corresponding user's own
[GitHub noreply address](https://docs.github.com/en/account-and-profile/reference/email-addresses-reference).

Use Conventional Commits. Record notable user-facing changes (new commands,
options, behavior changes, or protocol updates) in `CHANGELOG.org` under a
dated `* YYYY-MM-DD` heading in the same commit.
