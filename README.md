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
  (mcp-protocol:mcp-initialize client)   ; discover; the server refuses it → initialize
  (mcp-protocol:call-tool client "ping" (mcp-protocol:json-object)))
```

Transports: [`mcp-backend-stdio`](https://github.com/egao1980/mcp-backend-stdio), [`mcp-backend-streamable-http`](https://github.com/egao1980/mcp-backend-streamable-http).

Spec surface (GFs + CLOS). Backends may leave I/O unimplemented:

| Area | Types / GFs |
|------|-------------|
| Tools / resources / prompts | `mcp-tool`, `mcp-resource`, `mcp-prompt`, `list-*`, `call-tool`, `read-resource`, `get-prompt` |
| Resource templates | `mcp-resource-template` (`:handler (lambda (uri vars) ...)` serves `resources/read` for matching URIs), `register-resource-template`, `list-resource-templates`, `match-uri-template` (`{var}`, `{+var}`) |
| Completions | `mcp-completion-ref`, `complete` |
| Subscriptions | `mcp-subscription`, `listen-subscriptions`, `subscribe-resource` / `unsubscribe-resource` (`resources/subscribe`), `*mcp-session*` / `with-mcp-session` / `end-mcp-session` (0.8.0), `notify-*-list-changed`, `notify-resources-updated` (sent only for subscribed URIs) |
| Cancelled requests | `*mcp-cancel-token*`, `mcp-request-cancelled-p`, `check-mcp-cancelled`, `mcp-request-cancelled` (`-id`, `-reason`), `*mcp-request-id*` (0.12.0) |
| Sampling / elicitation / roots | `mcp-sampling-request`, `mcp-elicit-request`, `mcp-root`, `create-message`, `elicit`, `list-roots` |
| MRTR | `mcp-input-required`, `request-sampling` / `request-elicitation` / `request-roots`, `fulfill-input-requests` |
| Errors | `mcp-error`, `mcp-timeout`; `with-mcp-errors-as-rpc-errors` for a handler that calls `dispatch-mcp-method` without `serve-mcp` |
| Logging / progress | `mcp-log-message`, `mcp-progress`, `mcp-log` (sent when the client asked: `_meta` logLevel, or `set-log-level` before 2026-07-28), `send-progress` (uses the request's `_meta.progressToken`, bound as `*progress-token*`) |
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

### 0.8.0: review fixes (#30, #31, #32)

- **Cancelled requests (#25, 0.12.0).** `notifications/cancelled` cancels the event-protocol token of the running request. Stopping is up to the tool:

  ```lisp
  (lambda (arguments)                       ; a tool handler
    (dolist (step (steps arguments) "done")
      (mcp-protocol:check-mcp-cancelled)    ; signals mcp-request-cancelled
      (run-step step)))
  ```

  - `*mcp-cancel-token*` goes to whatever waits: `event-protocol:on-cancel`, `:token` arguments, `(io-socket:with-io-cancel (mcp-protocol:*mcp-cancel-token*) …)`. NIL outside a request. A thread the tool starts needs the token handed over.
  - A signalled `mcp-request-cancelled` is an `event-canceled` and an `mcp-error` (code -32800): the answer is a JSON-RPC error, which the client ignores. Its reason is the client's text: untrusted.
  - Only the session that sent the request can cancel it. A cancel for an id that is not running yet is kept for it (the last 32 per server, until the session ends). `initialize` cannot be cancelled.
  - Transports bind `*mcp-request-id*` around `dispatch-mcp-method` or the `serve-mcp` handler. Without it (the in-process transport) there is no token.
  - A server class with its own `mcp-cancel` method calls `call-next-method`.
- **Sessions (#31).** Subscriptions, log level and protocol version belong to the session in `*mcp-session*` (EQUAL key; NIL = default). Transports bind it per connection / `Mcp-Session-Id` and call `(end-mcp-session server session)` when it ends; `(with-mcp-session (server key) body…)` does both.
  - Caps: `:max-subscriptions` (256 per session; `subscriptions/listen` drops the oldest, `resources/subscribe` refuses with `reason` `subscriptionLimit`), `:max-sessions` (1024, `reason` `sessionLimit`).
  - `resources/subscribe` refuses a URI that names no resource and matches no template. `subscriptions/listen` keeps only those it can serve.
  - Listen ids are unique (`listen-N`). Registries and session state are guarded by one `concurrency-protocol` lock.
  - Changed: `mcp-server-subscriptions` / `mcp-server-resource-subscriptions` are now functions `(server &optional session)` returning lists. `mcp-server-protocol-version` / `mcp-server-log-level` are server defaults; per session: `mcp-session-protocol-version`, `log-level-enabled-p`.
- **URI templates (#30).** `match-uri-template` runs in about (parts × length) steps; URIs longer than `*mcp-max-uri-length*` (4096, NIL = none) match nothing. Same greedy matches as before.
- **Tool arguments (#32).** Non-object `arguments` answer -32602 (`reason` `inputSchema`), with or without a schema. `additionalProperties: false` and any other constraint keyword are no longer skipped.

## License

MIT

### 0.9.0: sampling readers exported (#34)

- A host that gets a typed `mcp-sampling-request` reads it through exported readers: `mcp-sampling-request-messages`, `-model-preferences`, `-system-prompt`, `-max-tokens`, `-include-context`, `-temperature`, `-stop-sequences`, `-metadata`, `-tools`, `-tool-choice`; `mcp-sampling-message-role` / `-content`; `mcp-model-preferences-hints`, `-cost-priority`, `-speed-priority`, `-intelligence-priority`. Each slot's docstring names its JSON key. Additions only.

### 0.10.0: session end (#36)

- `(mcp-session-live-p server &optional session)`: true from `initialize` until `end-mcp-session`.
- `(mcp-session-ended server session)`: a generic function `end-mcp-session` calls once per live session, after its state is gone. Specialize it on your server class to drop what you keep per session.
- `(modern-protocol-version-p version)`: true for 2026-07-28 and later.

```lisp
(defmethod mcp-protocol:mcp-session-ended ((server my-server) session)
  (remhash session (my-server-images server)))
```

### 0.11.0: image and audio content (#40)

- `(make-image-content data mime-type &key annotations)` and `make-audio-content`: content blocks for tool results, prompts and sampling messages. `data` is a vector of octets, or a string that is base64 already. `annotations` is an `mcp-annotations` or a JSON object.

```lisp
(list (mcp-protocol:make-text-content "The chart")
      (mcp-protocol:make-image-content png-octets "image/png"))
```

### 0.13.0: what the client asked for, who it is, traces

Changed behaviour:

- **Log messages (#46).** A 2026-07-28 request gets `mcp-log` messages only when its `_meta` has `io.modelcontextprotocol/logLevel`, and only at or above that level. A client sends it with `:log-level` / `(setf mcp-client-log-level)` / `set-log-level`; with a `:log-handler` and no level it asks for all. Sessions before 2026-07-28 are unchanged.
- **Input requests in the same image (#47).** `provide-input`, `decline-input` and the restarts of an `mcp-error` work through `call-tool` on a server. A question nobody answers is an `mcp-error` (its data has `inputRequests`); it was NIL.
- **Connecting (#49).** `mcp-initialize` falls back to `initialize` only when the server answered `server/discover` with an error. A failed connection is signalled, and the next call tries both again.
- **Timeouts (#44).** An `rpc-protocol:rpc-timeout` of the transport is an `mcp-timeout`, also when it comes a little early.

New:

- **The client, in a handler (#39).** `(mcp-session-client-info server)` and `(mcp-session-client-capabilities server)`: JSON objects from the 2026-07-28 request or the session's `initialize`. `(mcp-client-can-p "elicitation")`: can it be asked now? `request-elicitation`, `request-sampling` and `request-roots` send a client before 2026-07-28 a request of its own, when the transport binds `*mcp-requester*` and the client declared the capability. `request-elicitation` takes an `mcp-elicit-request`, which has exported readers now.
- **Errors (#51).** `(with-mcp-errors-as-rpc-errors () body…)`: an `mcp-error` in BODY is signalled as the `rpc-error` a peer gets, with message, code and data.
- **Spans (#50).** One telemetry-protocol span per method: `:client` for each message sent, `:server` for each one handled, over every transport. Named `tools/call add` or `tools/list`, with `mcp.method.name`, `jsonrpc.request.id` (when known here), `mcp.protocol.version`, `gen_ai.tool.name`. A tool's `isError` sets `error.type` = `tool_error`. Spans have the type of an error and not its text; so have the spans your handler opens, unless it binds `telemetry-protocol:*record-exception-messages*` to T.
- **Trace context (#45).** `:trace-context t` on a client (or `(setf mcp-client-trace-context)`) sends `traceparent` and `tracestate` in each request's `_meta`; a list also sends the baggage it names. Off by default. A server continues the trace it gets.
- **Log lines (#50)** through log-protocol, logger `MCP-PROTOCOL`. Names and condition types only, never params or the text of an error.

| level | line |
|---|---|
| warn | `tool failed` (tool, id, condition), `notification handler failed` (handler, method, condition), `cancel of a timed-out request not sent` (method, id, condition) |
| info | `server/discover refused` (code): the client goes on with `initialize` |

```lisp
(lambda (args)
  (cond ((not (mcp-protocol:mcp-client-can-p "elicitation")) "nobody to ask")
        ((equal "accept" (gethash "action"
                                  (mcp-protocol:request-elicitation
                                   (mcp-protocol:make-mcp-elicit-request "Delete it?"))))
         (delete-it args))
        (t "kept")))
```
