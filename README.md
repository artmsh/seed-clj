# seed-clj

A Clojure port of `~/projects/seed`: a minimal self-growing agent. Its only tool is `eval`, which runs Clojure in a sandboxed [SCI](https://github.com/babashka/sci) context. The model is called through `tools.agents.anthropic` (clj-tools-agents) via llm-gateway.example.

```
cd some-empty-dir && ~/projects/seed-clj/bin/seed-clj [-m claude-opus-5-5]
```

## Frozen vs. rewritable

| Frozen (host, `src/seed/core.clj`) | Rewritable (SCI, ns `agent`) |
|---|---|
| reading a line, calling the API, dispatching `eval`, printing | `system-prompt` (atom), `config` (atom: model, max-tokens, max-steps, eval-timeout-ms) |
| the tool list: always exactly `[eval]`. Server tools and `mcp_servers` are stripped from hook output, because they would give network access by proxy | `on-input`, `build-request` (how history and the prompt become a request), `format-result` |
| conversation history (host-owned). `agent/history` is a snapshot the host overwrites before each eval | anything else the agent defines, in any namespace |

The hook's output is also checked before the host prints, compares or encodes it. It must be finite plain data (no `(range)`), and it must contain no URL or Files-API `source`, no `file_id` and no `container_upload`, since the API would fetch those server-side. `format-result` shapes only what the model reads back: the person always sees the raw result in a fixed format. The views `agent/history`, `agent/journal`, `agent/host-source` and `agent/defaults-source` are never journaled and are reset by the host.

If a hook throws, times out or returns an invalid value, the host uses `agent/default-*` and adds a host notice to the next request's system prompt. If the API rejects a hook-built request with a 400, the host retries once with the default request.

## Sandbox

SCI with an allow-list of value classes: Math, String, StringBuilder, boxed numbers, exceptions, UUID, Instant and Duration. There is no `slurp`/`spit`/`load-file`, no `clojure.java.*`, no `System`, no `Class/forName`, no `future`/`Thread`, no `*in*` and no `#=`. `test/seed/core_test.clj` asserts each of these is denied. Each eval runs under a timeout (default 10 s). JDK 21+ has no `Thread.stop`, so a runaway busy loop is abandoned rather than killed.

## Persistence (`<dir>/self/`, a git repo committed after every turn that changed something)

- `journal.edn`: the source of each top-level form that changed a var, with its namespace. Entries are compacted so each var is owned by its latest definition, and they are replayed in order on start. Replay is tolerant: failed entries are retried once after the rest, and any that still fail are reported.
- `atoms.edn`: values of var-held atoms whose contents round-trip as EDN. These are restored after replay, which covers `swap!`.
- `SYSTEM.md`: `agent/system-prompt`, written after every eval.
- `sessions/`: transcripts, gitignored and never visible to the agent.

The journal stores source, not values. A form like `(def x (rand))` gets a new value on replay unless it holds an atom, and `defonce` over an existing var is a no-op, so it is not journaled.

## Recovering a bricked self

- `--no-replay`: safe mode. Fresh sandbox with nothing persisted.
- `--drop ID`: remove a journal entry (ids are in `self/journal.edn`).
- `git -C self log` / `git -C self revert`.

## Config

Environment variables:

| Variable | Default | Notes |
|---|---|---|
| `SEED_BASE_URL` | `https://llm-gateway.example` | |
| `SEED_API_KEY` | `seed-clj` | harness label |
| `SEED_PROVIDER` | `anthropic` | sent as `x-switchyard-provider`; empty omits it |

The JVM uses `-Djavax.net.ssl.trustStoreType=KeychainStore` because the gateway's CA is in the macOS keychain.

## Tests

`clojure -M:test` runs hermetic tests against a scripted model, restarting real `self/` dirs.

## License

Apache-2.0, see [LICENSE](LICENSE).
