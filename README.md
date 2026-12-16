# mcp-protocol

CLOS MCP client/server for cl-stack. Dual-era:

| Era | Revision | Wire |
|-----|----------|------|
| **Modern** (default) | `2026-07-28` | stateless `_meta`, `server/discover`, `resultType` |
| **Legacy** | `2025-11-25` | `initialize` + `notifications/initialized` |

JSON-RPC via [`rpc-protocol`](https://github.com/egao1980/rpc-protocol). **Not** a wrap of `cl-mcp`.

```lisp
(asdf:load-system "mcp-protocol")
(asdf:load-system "rpc-backend-inprocess")

(let* ((server (make-instance 'mcp-protocol:mcp-server :name "demo" :version "0.1.0"))
       (transport (rpc-backend-inprocess:make-inprocess-rpc-transport))
       (client (make-instance 'mcp-protocol:mcp-client :transport transport)))
  (mcp-protocol:register-tool
   server (mcp-protocol:make-mcp-tool "ping" :handler (lambda (args)
                                                        (declare (ignore args))
                                                        "pong")))
  (mcp-protocol:serve-mcp server :transport transport)
  (mcp-protocol:mcp-initialize client)   ; discover; any non-retryable error → initialize
  (mcp-protocol:call-tool client "ping" (mcp-protocol:json-object)))
```

Transports: [`mcp-backend-stdio`](https://github.com/egao1980/mcp-backend-stdio), [`mcp-backend-streamable-http`](https://github.com/egao1980/mcp-backend-streamable-http).

Spec surface (GFs + CLOS). Backends may leave I/O unimplemented:

| Area | Types / GFs |
|------|-------------|
| Tools / resources / prompts | `mcp-tool`, `mcp-resource`, `mcp-prompt`, `list-*`, `call-tool`, `read-resource`, `get-prompt` |
| Resource templates | `mcp-resource-template` (`:handler (lambda (uri vars) ...)` serves `resources/read` for matching URIs), `register-resource-template`, `list-resource-templates`, `match-uri-template` (`{var}`, `{+var}`) |
| Completions | `mcp-completion-ref`, `complete` |
| Subscriptions | `mcp-subscription`, `listen-subscriptions`, `subscribe-resource` / `unsubscribe-resource` (`resources/subscribe`), `notify-*-list-changed`, `notify-resources-updated` (sent only for subscribed URIs) |
| Sampling / elicitation / roots | `mcp-sampling-request`, `mcp-elicit-request`, `mcp-root`, `create-message`, `elicit`, `list-roots` |
| MRTR | `mcp-input-required`, `request-sampling` / `request-elicitation` / `request-roots`, `fulfill-input-requests` |
| Logging / progress | `mcp-log-message`, `mcp-progress`, `mcp-log` (filtered by `set-log-level`), `send-progress` (uses the request's `_meta.progressToken`, bound as `*progress-token*`) |
| Server → client notifications | `mcp-notify`; the backend supplies the path: `mcp-server-notifier` (any thread, set while serving stdio) or `*mcp-notifier*` (bound per request, e.g. HTTP SSE) |
| Validation | `validate-json-schema` / `validate-tool-arguments` via `schema-protocol-json` **≥0.1.1** |
| Argument repair | `repair-tool-arguments` (GF) runs before validation: a property under another spelling (camelCase / snake_case / kebab-case) is renamed; `"false"` / `"20"` / `"1.5"` for boolean / integer / number and a number for a string are coerced. Anything with more than one reading is left for validation to reject |

OAuth stays transport-level (HTTP backend), not a protocol GF.

### 0.5.0: host answers

Rules: the header of `src/host.lisp`.

- **Capabilities from handlers.** A client without `:capabilities` advertises what it can answer: `sampling: {}` (a sampling handler), `elicitation: {form: {}}` (an elicitation handler), `roots: {}` (roots). They go in the 2025-11-25 `initialize` and every 2026-07-28 request's `_meta`. `mcp-client-default-capabilities` returns them. Explicit `:capabilities` replace them whole; to extend them, start from `(mcp-client-default-capabilities client)`.
- **MRTR, server side.** While `tools/call` is handled, `*mcp-input-responses*` and `*mcp-request-state*` hold the request's `inputResponses` / `requestState`. A tool re-runs from the top on every round. `request-sampling` / `request-elicitation` / `request-roots` return an answer that is there instead of signalling; `mcp-input-response id` → `(values value present-p)`.
- **MRTR, client side.** `call-tool` answers `input_required` rounds through `fulfill-input-requests`. Each round carries every answer so far (merged by id, the later wins) and the latest `requestState`, with the full `:timeout`. After `+max-input-rounds+` (10) rounds it signals `mcp-error` (-32603, "tools/call NAME still needs input after N rounds"). A handler's `mcp-error` (a refusal) ends `call-tool` with that error. `with-auto-retry` does not retry these (0.7.0).

### 0.6.0: catalog cursors, tool _meta

- `list-prompts`, `list-resources` and `list-resource-templates` on a client → `(values ITEMS NEXT-CURSOR)`, like `list-tools`. All take `:cursor`; `list-prompts` gained it (#21). NEXT-CURSOR is NIL on the last page.
- A 2026-07-28 result keeps its own `_meta` keys; the server adds `io.modelcontextprotocol/serverInfo` to them instead of replacing the object (#22).

### 0.7.0: bounded auto-retry (#19)

- `(with-auto-retry (&key (max 3) (test #'mcp-retryable-p)) body…)` retries an `mcp-error` only when TEST is true, at most MAX times; then the error goes on. Was: every `mcp-error`, no bound. The old `(with-auto-retry body…)` form must add `()`.
- `mcp-retryable-p` (GF): T for `mcp-timeout`, NIL otherwise (a server or handler error fails the same way again). Add methods for your own transient errors.
- `call-with-auto-retry thunk &key max test` is the function form. The `auto-retry` handler checks `mcp-retryable-p` too.

Brief: [cl-stack/docs/capabilities/mcp.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/mcp.md). Tracks [cl-stack#185](https://github.com/egao1980/cl-stack/issues/185).

### 0.7.2: capabilities key order (#28)

- `mcp-client-default-capabilities` no longer promises a key order: JSON objects are unordered and hash-table order differs by Lisp (ECL). Same keys and values as before.

## License

MIT
