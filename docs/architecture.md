# Arizona Architecture

## Source modules

| Module                                    | Purpose                                                                                                                                                                                   |
| ----------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `include/arizona_wire.hrl`                | Public wire header -- diff op codes (`OP_TEXT` ... `OP_LIST_PATCH`), mirrored by every client                                                                                             |
| `src/arizona.hrl`                         | Private header -- `?EACH` constant, `#stream{}` record                                                                                                                                    |
| `src/arizona_template.erl`                | Pure helpers -- binding access (`get/2,3`), dep tracking (`track/1`), descriptor constructors (`stateful/2`, `stateless/2,3`), `each/2`, `to_bin/1`, snapshot utilities                   |
| `src/arizona_eval.erl`                    | Template evaluation -- dynamics to snapshots, stateful/stateless child eval, stream/each eval                                                                                             |
| `src/arizona_render.erl`                  | Render orchestration (target-aware) -- `render/1,2`, SSR (`render_to_iolist/1,2`, `render_view_to_iolist/2`), `zip/2`, `fingerprint_payload/1`                                            |
| `src/arizona_utf8.erl`                    | UTF-8 output contract -- `refuse/3` (names an encoder failure `non_utf8_render`), the reloader's checked `render_view/2` / `locate_live/3`, `format_error/2`                              |
| `src/arizona_renderer.erl`                | Render-target backend behaviour -- byte emission + `attr_command/2`; HTML and JSON backends below                                                                                         |
| `src/arizona_html.erl`                    | HTML render backend -- emits HTML statics/attrs (the `?html` target)                                                                                                                      |
| `src/arizona_json.erl`                    | JSON render backend -- emits a JSON widget tree (the `?json` target); see docs/json.md                                                                                                    |
| `src/arizona_diff.erl`                    | Diff engine -- `diff/2,3,4`, stream/list diffing, LIS algorithm                                                                                                                           |
| `src/arizona_effect.erl`                  | Neutral effect plumbing -- the `{arizona_effect, [...]}` tuple; `encode/1` (HTML attr) + `encode_json/1` (raw); op codes in `include/arizona_effect.hrl`                                  |
| `src/arizona_js.erl`                      | Web/browser command/effect builders -- `push_event`, `navigate`, `patch`, `fetch`, `toggle`/`show`/`hide`, `focus`/`blur`/`scroll_to`, `on_key`, `dispatch_event`, `set_title`, `reload`  |
| `src/arizona_android.erl`                 | Android (`?json`) command builders -- the portable `push_event/1,2` and `navigate/1,2`                                                                                                    |
| `src/arizona_os.erl`                      | Native-shell (OS) capability command builders -- typed sugars (`set_title`, `focus`, `notify`, ...) plus the `command/2` escape hatch, all funnelled through the single `?EFFECT_OS` op   |
| `src/arizona_stream.erl`                  | Pure stream data structure -- create, insert, delete, update, move, sort, reset, `clear_stream_pending/2`, `stream_keys/1`, drain marks (`drain_mark/1`, `undrained_ops/2`)               |
| `src/arizona_stateful.erl`                | Behaviour for all live handlers (route-page roots + embedded `?stateful`) -- `mount`/`render`/`handle_*`/`unmount` callbacks, the `call_*` dispatchers, and `format_error/2`              |
| `src/arizona_req.erl`                     | Opaque request -- eager `method`/`path`/`qs`, lazy `bindings`/`params`/`cookies`/`headers`/`body`/`user_agent`, `redirect`/`halted_redirect`                                              |
| `src/arizona_middleware.erl`              | Request-to-bindings middleware pipeline -- `apply_middlewares/3` runner, built-in steps (`extract/1`, `check_origin/2`, ...) + the HTTP response transform constructors (`etag/0`, ...)   |
| `src/arizona_origin.erl`                  | CSRF Origin check -- `check/3` (same-origin authority+scheme, or `csrf_origins` allowlist; missing Origin ok); default-on `check_origin/2` step                                           |
| `src/arizona_crypto.erl`                  | Signed/encrypted value primitives -- `sign/2,3`+`verify/2` (HMAC-SHA256) and `encrypt/2,3`+`decrypt/2` (AES-256-GCM), domain-separated by `Purpose`, optional `#{ttl}`                    |
| `src/arizona_flash.erl`                   | Signed, one-time flash cookie codec -- `encode/1`/`decode/1` (signed JSON + baked-in TTL), `resp_cookie/2`; HTTP full-page-redirect path (a live navigate carries flash in-process)       |
| `src/arizona_session.erl`                 | Encrypted, durable session cookie codec -- `encode/1`/`decode/1` (AES-256-GCM via `arizona_crypto`, TTL = max-age), durable `resp_cookie/2`; a read does not consume                      |
| `src/arizona_session_store.erl`           | Server-side session store behaviour -- `get/put/update/delete` (+ optional `child_spec/0`); opt-in via `session_store`, opaque signed-id cookie; mirrors `Plug.Session.Store`             |
| `src/arizona_session_store_ets.erl`       | Default in-memory `arizona_session_store` -- a supervised public-ETS owner + periodic sweep + lazy expiry; `get/put/update/delete` run off the request process                            |
| `src/arizona_user_agent.erl`              | User-Agent classification for dual-serve views -- `browser/1`, `os/1`, `mobile/1` (best-effort); pairs with `arizona_req:user_agent/1`                                                    |
| `src/arizona_http.erl`                    | Transport-agnostic HTTP render pipeline -- `render/3` runs middlewares and renders; `reply/3` folds it into `{Status, Headers, Body, Req}`                                                |
| `src/arizona_controller.erl`              | Controller routes -- `dispatch/3` (pipeline + action + flush), `reply_effects/1,2` / `reply_redirect/1`, the action context, reply kinds                                                  |
| `src/arizona_static.erl`                  | Offline static-site generation -- `generate/2,3` renders route handlers to HTML files under an out-dir; returns `{Written, Failed}`                                                       |
| `src/arizona_ws.erl`                      | Transport-agnostic WS upgrade -- `prepare/3` resolves + runs middlewares; `upgrade/3` answers the request (reply or `101` lines); `init/1` starts the socket                              |
| `src/arizona_live.erl`                    | Gen_server -- mount (stateful or view), handle_event, handle_info, views map, transport push                                                                                              |
| `src/arizona_parse_transform.erl`         | Compile-time transform -- `?html`/`?json`, `?each` DSL to `#{s, d, f}` maps, `az-view` auto-injection, `az-nodiff`, attribute compilation, cross-target nesting guard                     |
| `src/arizona_socket.erl`                  | Framework-agnostic WebSocket protocol state machine -- JSON encode/decode, event dispatch, navigation, op scoping. Crash closes cleanly; client reconnects via backoff                    |
| `src/arizona_reload_controller.erl`       | Dev hot-reload endpoint as a controller -- a `loop` reply that streams `arizona_reloader` broadcasts as Server-Sent Events                                                                |
| `src/arizona_jsonrpc.erl`                 | JSON-RPC 2.0 codec -- `decode/1`, `result/2`, `error/3`, `notification/2`                                                                                                                 |
| `src/arizona_mcp.erl`                     | MCP server behaviour an app implements (`init/1`, `tools/1`, `handle_tool/4`, optional `resources`/`prompts`/`channels`/`terminate`) plus the server-push API (`broadcast/3`, `notify/3`) |
| `src/arizona_mcp_handler.erl`             | Controller -- MCP Streamable HTTP transport (POST/GET/DELETE), the peer/Origin/auth gate, and the pure `dispatch/3` / `handle_method/4` method dispatch                                   |
| `src/arizona_mcp_session.erl`             | Per-session `gen_server` -- holds the handler state, serializes a session's requests, owns the SSE channel and the resumability buffer                                                    |
| `src/arizona_mcp_session_registry.erl`    | ETS registry mapping `Mcp-Session-Id` to a session pid; sweeps dead pids on lookup                                                                                                        |
| `src/arizona_mcp_sup.erl`                 | `simple_one_for_one` supervisor owning the session processes (so a session outlives its connection) and the registry table                                                                |
| `src/arizona_crash.erl`                   | `loggable/4` -- what a server adapter may let its server log of a crash in a request                                                                                                      |
| `src/arizona_error.erl`                   | Error-reporting helpers -- `did_you_mean/2`, `raise_or_propagate/6` (re-tag a failure at the user's callback), the crash formatters (`format_text/3`, ...) and the plain-text 500 bodies  |
| `src/arizona_error_page.erl`              | The HTML backend's crash report (`arizona_html:error_template/1`), reached when a listener names `arizona_error_template`                                                                 |
| `src/arizona_error_template.erl`          | Core's crash report, named as a listener's `error_template` -- dispatches a page crash to the route's backend `error_template/1`, plain text when none                                    |
| `src/arizona_log_formatter.erl`           | A `logger` formatter printing the request ID (binary metadata as text, once on core's own crash lines)                                                                                    |
| `src/arizona_config.erl`                  | App-env reader with env-var resolution -- `get_env/1,2` (drop-in for `application:get_env`) + `resolve/1`; expands `{env, "VAR"}` / `{env, "VAR", Default}` refs, coerced by default type |
| `src/arizona_app.erl`                     | Application callback -- starts `arizona_sup` and, when the `server` env is set, boots its listener through the `adapter` it names                                                         |
| `src/arizona_server.erl`                  | Behaviour for an HTTP/WS server adapter -- `start/2`, `stop/1`, `drain/2` (delivers `{arizona_drain, Deadline}`), `recompile_routes/0`                                                    |
| `src/arizona_server_registry.erl`         | `persistent_term` set of adapters that ran a listener -- `register/1`, `adapters/0`, `recompile_routes/0` (called by the dev reloader)                                                    |
| `src/arizona_route.erl`                   | Route kinds and the rules every adapter compiles from -- `kind/1`, `methods/1`, `steps/1` (CSRF default), `transforms/2`, `live/2`, `controller/1`                                        |
| `src/arizona_route_table.erl`             | The routing-contract matcher for adapters whose router lacks it -- `compile/3` (refuses unsupported kinds, shadowing), `match/3`, `allow/2`                                               |
| `src/arizona_http_transforms.erl`         | Reference HTTP response transforms over `{Status, Headers, Body}` -- etag, compress, cors (`preflight/3`), security headers (`wrap/3`)                                                    |
| `src/arizona_ascii.erl`                   | ASCII operations on binaries that need not be UTF-8 -- `lowercase/1`, `trim/1` (space/tab); never decodes, so never raises on non-UTF-8 bytes                                             |
| `src/arizona_cookie.erl`                  | `Set-Cookie` serialization independent of any server -- `serialize/3`, used by `arizona_req:flush/1`                                                                                      |
| `src/arizona_watcher.erl`                 | Behaviour for a file-system watcher -- `init/2`, `handle_info/2` (raw event to changed paths), optional `terminate/1`; no implementation in core                                          |
| `src/arizona_reloader_rule.erl`           | One reloader rule per process -- runs the configured `arizona_watcher`, filters by patterns, debounces, calls the callback, broadcasts via `arizona_pubsub`                               |
| `src/arizona_reloader_sup.erl`            | Supervisor of the rule processes -- a `temporary` child of `arizona_sup`, so a crash-looping watch stops hot reload, not the app                                                          |
| `src/arizona_reloader.erl`                | Dev-mode hot reloader -- recompiles changed `.erl` files, broadcasts reload messages on the `arizona_reloader` pubsub topic                                                               |
| `src/arizona_reloader_consistency.erl`    | Post-reload call-consistency check -- `check/1` reports callers whose beam `imports` chunk names a function a just-reloaded module no longer exports, plus loaded-vs-disk stale modules   |
| `src/arizona_dev_mcp.erl`                 | Dev-time MCP server exposing the running node to a coding agent -- introspection tools plus `eval`/`reload`; localhost-only by default (`allow_remote_access => false`); see docs/mcp.md  |
| `src/arizona_dev_log.erl`                 | Bounded log ring behind the dev MCP's `get_logs` tool -- a `logger` handler keeping the last 1024 events; table owned by `arizona_sup`, handler installed with a listener serving it      |
| `src/arizona_dev_apart.erl`               | Runs an app's code for the dev MCP's tools in a process of its own, with a limit on time and memory                                                                                       |
| `src/arizona_dev_check.erl`               | Asks every page for the dev MCP's `check_pages`: crashes, redirects, and slots a change doesn't reach                                                                                     |
| `src/arizona_dev_page.erl`                | Asks a page by its path for the dev MCP's `render_route`: the route, each middleware step, the answer                                                                                     |
| `src/arizona_dev_template.erl`            | Explains a template slot by slot for the dev MCP's `explain_template`, marking a slot that uses a binding it doesn't read                                                                 |
| `src/arizona_dev_trace.erl`               | Starts, finds and ends the traces of the dev MCP's `trace_view`, one for each MCP session and page                                                                                        |
| `src/arizona_dev_tracer.erl`              | Records what each event did to one live page, from an OTP trace session on its process, and writes it as text                                                                             |
| `src/arizona_request_scope.erl`           | Takes back what a request subscribed to, and a page's timers, once it is answered                                                                                                         |
| `src/arizona_pubsub.erl`                  | PubSub -- thin `pg` wrapper for cross-view communication                                                                                                                                  |
| `src/arizona_sup.erl`                     | Supervisor -- always starts `arizona_pubsub`, `arizona_mcp_sup` and `arizona_dev_trace`; additionally starts `arizona_reloader_sup` when the reloader has rules                           |
| `src/arizona_test.erl`                    | For the tests of an app -- `request/0,1` builds the request a middleware or controller action takes; see [Testing an app](#testing-an-app----arizona_test)                                |
| `src/az.erl`                              | User-facing facade -- shared type aliases and short-form helpers re-exported from internal modules                                                                                        |

## API -- `arizona_template.erl`

Pure helpers for binding access, descriptor construction, and template composition.

- `get/2,3`, `get_lazy/3` -- binding access with dep tracking via process dictionary
  (`$arizona_deps`)
- `track/1` -- manually track a binding key as a dependency
- `with/2` -- tracked projection: `track/1`s each key then `maps:with(Keys, Bindings)`;
  hands a bindings subset to a sub-context while declaring its deps
- `stateful/2` -- returns `#{stateful => Handler, props => Props}` descriptor for child views
- `stateless/2` -- returns `#{callback => Callback, props => Props}` descriptor (Callback is a
  fun/1)
- `stateless/3` -- returns `#{callback => fun Handler:Fun/1, props => Props}` descriptor
- `each/2` -- template composition: 1-arg `fun(Item)` for lists, 2-arg `fun(Item, Key)` for streams,
  2-arg `fun(Key, Value)` for maps. Returns `#{t, source, template}` descriptor
- `to_bin/1` -- convert value to binary (binary/integer/float/atom/iolist). An effect command is
  not text: a value holding one raises `{effect_in_content, V}` (see "Effects in content"). A
  float prints the shortest digits that read back as the same float: positional when
  `1.0e-7 =< |x| < 1.0e21`
  (the range JS prints positionally; `1500.0`, `0.00001`), exponent form outside it (`1.0e21`,
  `1.0e-8`). An integral value keeps the Erlang `.0` (`1000.0`), and `-0.0` stays `-0.0`

## API -- `arizona_render.erl`

HTML output and rendering.

- `render/1` -- evaluate dynamics, produce `{HTML, Snapshot}`
- `render/2` -- like `render/1` but threads a views map for stateful children, collects deps:
  `{HTML, Snapshot, Views}`
- `render_snapshot/2` -- `render/2` without the document: `{Snapshot, Views}`. Every live mount
  renders through this: a fingerprinted reconnect or navigate ships the fingerprint payload, and a
  first connect ships no page at all. Evaluating the snapshot (`arizona_eval`) is what observes
  the opaque command attributes the connect frame declares
- `snapshot_html/1` -- rebuild the document `render/2` would have produced from a snapshot, for
  a root with no fingerprint
- `render_to_iolist/1` -- render a template to iolist (used for layout templates with
  `diff => false`)
- `render_to_iolist/2` -- stateful-component SSR (test-only): `render_to_iolist(Handler, Opts)`
  where Opts may contain `layouts => [{Mod, Fun}]` and `bindings => map()`. `on_mount` is not
  honored -- it's a route-level concept
- `render_view_to_iolist/2` -- SSR for a route-level view, page only (static generation):
  `render_view_to_iolist(Handler, Opts)`.
  Mounts via `arizona_stateful:call_mount/2`, applies `on_mount` hooks, optionally
  wraps in a layout
- `render_view/2` -- the same, returning `{ContentType, Page}`: the outermost rendered
  template that records a backend names the document's media type (`content_type/0`);
  a backendless layout inherits the page's
- `render_view/3` -- `render_view/2` with the page's template passed through a fun
  between its `render/1` and the walk: the one mount sequence, which
  `arizona_utf8:render_view/2` (a listener serving a reload route) uses to check every value
- `resolve_id/1` -- resolves a binary id (passthrough) or a `#{s, d}` template (renders to binary)
- `zip/2` -- interleave statics and evaluated dynamics into iolist
- `fingerprint_payload/1` -- convert a snapshot to fingerprint wire format

### Error location -- `arizona_loc`

Every compiled dynamic carries `Loc = {Module, Line}`, its template source line. Each
evaluator of a located dynamic catches an exception raised while evaluating it and
re-raises it as `{arizona_loc, {Module, Line}, Reason}`, keeping the class and
stacktrace (`arizona_eval:relocate/4`). The evaluators are the SSR walk
(`arizona_render`), the live mount and snapshot render (`arizona_eval`'s `eval_one_v/2`
and `eval_one/1`), and the diff's re-evaluation of a changed slot, including the
`?each`-source and az-nodiff-az-nodiff element paths (`eval_each_def/2`,
`eval_unless_same_nodiff/3`). So a crash names the same template line whether it
happens at the first page render, at connect, or after an event changed a binding, and
whether it sits in a top-level value, an attribute, an `?each` item, a conditional
branch or a `?stateless` body.

An enclosing dynamic never re-wraps a tag a nested one already attached: the deepest location,
closest to the failure, wins. The tag is the reason itself, so it reaches every consumer unchanged.
The crash report (`arizona_error:format_text/3`, or the HTML `arizona_error_page` that
`arizona_error_template` answers with) titles the report with the location and formats the inner
reason; the socket's crash log (`Live process ~p crashed: ~p`) prints the live process's exit
reason, tag included. A crash in a `?stateful` child's `mount/1` or `handle_update/3` is tagged with
the line of the slot that holds the child, as at SSR. A 2-tuple dynamic (no `Loc`, built by hand) is
evaluated without the catch.

The catch is one `try` per located dynamic on the path every slot evaluation already
takes. It adds no reductions; only a crash pays, for the re-raise.

### Output is UTF-8 -- `non_utf8_render`

Every render target writes UTF-8: an HTML response is served as `text/html;
charset=utf-8`, and a WebSocket frame and a `?json` document are JSON. So a rendered
**binary must be UTF-8**. A list is chardata and needs nothing from the app:
`arizona_template:to_bin/1` decodes it as Unicode code points, producing UTF-8, and
refuses one that does not decode (a list wrapping non-UTF-8 bytes raises
`{non_utf8_render, Byte, Offset}`, any other non-chardata `bad_template_value`). A
binary is emitted as the bytes it holds, unchecked, because checking every value on the
render path was measured at +22% to +49% on non-ASCII SSR (see docs/performance.md,
"What did not work").

Two characters the HTML parser rewrites before the page exists are escaped too, so the
page holds what a live update writes through the DOM: a CR (alone or before a LF, which
the parser turns into a LF) is written `&#13;`, which decodes to the CR itself, and a
NUL, which no HTML can hold (the parser drops it in text and replaces it elsewhere), is
written U+FFFD, which the web client also writes for a NUL in a live text or attribute
value. Likewise the parser drops a newline right after a `<textarea>` start tag in HTML
content (not an SVG `textArea`), so that start tag is followed by one
(`element_open_end/2`) and content starting with a newline keeps it.

The usual source of a non-UTF-8 binary is a bare `<<"café">>` literal: with no type
spec, each character is stored as one byte, which is Latin-1. Fix it at the source:

- write `~"café"` or `<<"café"/utf8>>`;
- convert Latin-1 data from outside (a file, a legacy database, a socket) with
  `unicode:characters_to_binary(Bin, latin1)`.

The contract is enforced where it costs nothing:

- **Compile time.** A template static is not the trap: the parse transform folds a
  binary literal in a content or attribute position as UTF-8 text
  (`extract_bin_element/1`), so `{p, [{title, <<"é">>}], [<<"café">>]}` renders
  `café`. Everywhere else in a module using the Arizona headers -- `mount/1`,
  `handle_event/3`, a helper, a `?get` default, a conditional branch value, a hoisted
  variable, a `?raw` payload, a `?stateless`/`?stateful` prop -- a non-ASCII
  `<<"...">>` with no `/utf8` gets the compile **warning** `latin1_binary_literal`
  (an error under `warnings_as_errors`). It is not re-encoded: such a literal may be
  data compared against other Latin-1 bytes or a protocol constant, and the transform
  cannot tell which. `~"..."`, `<<"..."/utf8>>` and ASCII-only literals never trigger
  it. There is no suppression option: bytes meant as bytes (a PNG signature, a
  protocol constant) are spelled so they do not look like text -- integer segments
  (`<<16#89, "PNG\r\n", 16#1A, "\n">>`, `<<16#E9>>`) or a sized string
  (`<<"\351":8>>`, `<<"é":8>>`), which compile to the same bytes. The warning text
  names both.
- **Failure paths.** The JSON encoder validates UTF-8 as it escapes, so a frame or a
  `?json` value holding other bytes is already refused -- as the encoder's
  `{invalid_byte, _}` or `unexpected_end`, which names neither the value nor the cause.
  `arizona_utf8:refuse/3`, run only after the encoder raised, renames it
  `{non_utf8_render, Byte, Offset}`, finding the bytes in a structured value too (a
  command array). `?json` escapes inside the slot's located evaluation, so its error
  carries the template line; a socket frame failure is logged with the formatted
  reason and closes 4500 (4501 for the frame delivering the page on screen's own mount; a
  navigate's is answered with the load of its page first).
- **The reloader's check** (on a listener serving a `{reload, Path, _}` route, which
  `arizona_route:build_opts/2` marks on its live routes as `reload_url`). `arizona_http` renders
  each page through `arizona_utf8:render_view/2` instead of `arizona_render:render_view/2`: the same
  mount, the same output bytes, but every dynamic is wrapped so its value is checked inside the
  slot's located `try` -- in the page, nested templates, `?each` items, `?stateless` children, and
  `?stateful` children, whose handler a stand-in (`arizona_utf8:mount/1`, `render/1`) wraps so the
  SSR walk still mounts each one once and marks it a view boundary. A bad value raises
  `{arizona_loc, {Module, Line}, {non_utf8_render, Byte, Offset}}`, which reaches the error
  template; the finished document is then checked once (one BIF pass) for what no slot produced, a
  layout's values. Nothing is rendered twice, so `mount/1` side effects run once, as in an unchecked
  render. A refused WebSocket frame is located from the live process's current views
  (`arizona_utf8:locate_live/3`, via `arizona_live:view_state/1`): each view renders again from the
  bindings it holds, children skipped and checked from their own, so nothing is mounted, and with
  the live process's connection state (`?connected`, `?capabilities`/`?capability`, `?reconnected`)
  copied in for the render, so it takes the branches that produced the frame. That frame locating is
  node-wide (the `arizona_reload_url` persistent term, set while any listener serves a reload route)
  and affects only the log. A listener with no reload route pays a map match on the route's options
  per render and nothing per frame.

`format_error/2` (`arizona_utf8`) names the byte, its offset, the value's bytes (as
integers -- `~p` would print a Latin-1 binary as the very text it fails to be) and the
fix. What `Offset` counts depends on where the bytes were refused:

- **A binary** -- a JSON encoder's refusal (`?json`, an effect command, a socket
  frame; `arizona_utf8:refuse/3`) and the reloader's per-value check: the offset into
  that binary, which the preview shows.
- **A list** -- `arizona_template:to_bin/1` decoding chardata: the offset into the
  decoded output, i.e. how many UTF-8 bytes the elements before the bad one produced.
  The raising call's argument is the list, so there is no preview.
- **The finished document** -- the reloader's check after a page renders (bytes no slot
  produced, such as a layout's): the offset into the document; the preview is the 32
  bytes around it.

Handler effects are not template values; the socket encodes them, so a non-UTF-8
string in one is named on the same failure path.

### Values from users

A value in a template is escaped, so it cannot add markup. What it means where it lands is the
app's to check:

- **A URL.** `{href, ?get(url)}` escapes the value, but `javascript:alert(1)` is a complete URL
  that runs in the page when clicked. Check the scheme of any URL attribute (`href`, `src`,
  `action`, `formaction`, an SVG `xlink:href`) built from user data:
  `arizona_req:location_kind/1` reads it as a browser does and answers `local` (a path on this
  origin), `external` (an `http`/`https`, scheme-relative or relative URL) or `unsafe` (any other
  scheme). Check it where the value is stored, or before rendering it. A literal prefix
  (`[~"/u/", ?get(name)]`) fixes the scheme by itself.
- **A redirect target.** A `next` parameter handed to `arizona_req:redirect/2,3`,
  `arizona_controller:reply_redirect/1` or `arizona_js:navigate/1,2` can send the user to any
  site. Only an `unsafe` scheme is refused for you, so follow one only when
  `arizona_req:location_kind/1` answers `local`, or it is on a list of your own.
- **A selector.** `arizona_js:hide(<<"#item-", Id/binary>>)` takes a CSS selector, so an `Id` of
  `x, .notice` hides every notice too. Build selectors from ids the app generates, or refuse one
  holding anything but letters, digits, `_` and `-`.
- **A view id.** A `?stateful` whose id is another view's (the root's `~"page"`, say) raises
  `duplicate_view_id`, so a user who can pick the id can break the page. Prefix it
  (`<<"room-", Id/binary>>`), and use data that is unique in the list.
- **Data for a script.** Put it in a script with a literal JSON type and read it from there:
  `{script, [{type, ~"application/json"}], [?raw(json:encode(Data))]}`. Its values are written so
  that they are the same data wherever the script renders ("Data scripts" under
  [Op codes](#op-codes)). JSON inside JavaScript code is not safe where the browser parses it as
  markup.

## Render targets outside core

Every target's macro names its `arizona_renderer` backend, core's included:
`?html(Elems)` expands to `arizona_template:target(arizona_html, Elems)` and `?json` to
`arizona_template:target(arizona_json, Elems)`. The parse transform has no built-in
target, so one outside core works exactly the same way. The
[arizona_terminal](https://github.com/arizona-framework/arizona_terminal) package's
header, for one:

```erlang
-define(terminal(Elems), arizona_template:target(arizona_terminal, Elems)).
```

The transform calls the backend's `c:arizona_renderer:target/0` while it compiles
the module, to learn the target's name, and compiles the call with that backend,
so it never hardcodes a backend. The backend must therefore be written as a literal
module and already be loadable (a dependency, or `erl_first_files` in the same app,
where core lists `arizona_html` and `arizona_json`). One name is one backend per
module, and a name cannot be an `arizona_template` function (`raw`, `each`, ...).
A target exists in a module only once a `target/2` call names its backend, so a
hand-written `arizona_template:html(Elems)` (or a `fun arizona_template:html/1`) in a
module that never does is the compile error `undefined_function` -- there it is just
an undefined function, as is a typo -- not an `undef` at render. A fun reference to a
target the module does name (`fun arizona_template:html/1`) is `unknown_constructor`:
the parse transform compiles a target's calls, not a reference written by hand. Without the parse
transform a `target/2` call raises `parse_transform_not_applied`, and a hand-written
`html/1` is an `undef`.

Everything else is the backend's capability callbacks, asked at compile time. Whether
a live handler's root is compiled live is `c:arizona_renderer:supports_live_root/0`: a target
whose transport repaints whole frames (`?terminal`) answers `false`, so its root gets no
view marker. `supports_keyed_item_ops/0` false lets a stream `?each` body skip `az_key`, since
nothing addresses an item; `attr_names/0` decides which repeated attribute names are an
error. Mentions of `?terminal` elsewhere in this document describe that package's target.

The callbacks, by whether a backend must implement them (every one is documented in
`arizona_renderer`):

| Kind | Callbacks |
| --- | --- |
| Required | `name/1`, `element_open/1`, `az_attr/1`, `element_open_end/2`, `element_void_close/0`, `element_close/1`, `attr/2`, `attr_bool/2`, `attr_command/2`, `attr_dynamic_prefix/1`, `children_sep/0`, `each_items/1`, `text_child/1`, `content_slot_az/2`, `content_slot_open/1`, `content_slot_close/0`, `is_void/1`, `raw_text_kind/2`, `data_format/2`, `content_context/2`, `scope_static/3`, `supports_list_patch/0`, `target/0`, `supports_live_root/0`, `content_type/0`, `error_template/1`, `supports_local/0`, `supports_nodiff_keep/0`, `implied_attrs/2`, `single_root_document/0`, `supports_keyed_item_ops/0`, `boolean_attrs/0`, `attr_names/0`, `escape/1`, `wire_escape/1`, `neutralize_raw_text/4`, `render_attr/2`, `wire_attr/2`, `format_error/1` |
| Optional | `selection_role/2`, `controlled/3`, `embed_attrs/2`, `embed_static_page/2` |
| Required if | `markup_text/2` when `supports_local/0` is `true`; `mark_choices/2` when `selection_role/2` is implemented |

A required-if callback a template needs but the backend lacks is the compile error
`{missing_callback, Backend, {Function, Arity}, Need}`, located where the template uses it (an
attribute `?local` beside fixed text, a choice valued by text that holds a value, a chooser's child
the transform cannot see into), never an `undef` at render.

A backend refuses what its markup cannot express by raising
`erlang:error({arizona_render_reject, Message})` from a callback the transform calls while it
compiles: `name/1`, `element_open/1`, `attr/2`, `attr_bool/2`, `attr_command/2` and
`attr_dynamic_prefix/1`. The transform reports it as the compile error `{render_reject, Message}`
at the element's or attribute's line, with the backend's message as written. `arizona_html`
refuses `<plaintext>` this way, and a tag or attribute name holding `/`, `>`, `=`, `"`, `'` or `<`
(whitespace and other controls are the core's `tag_not_text` / `attr_name_not_text`);
`arizona_terminal` refuses a tag or style outside its vocabulary.

**What an external backend must change** since the terminal package's pinned commit (`15bc87f6`):
rename `attr_dyn_name/1` to `attr_dynamic_prefix/1`, `text_az/2` to `content_slot_az/2`,
`text_slot_open/1` to `content_slot_open/1`, `text_slot_close/0` to `content_slot_close/0`,
`raw_text/4` to `neutralize_raw_text/4`, `live_root/0` to `supports_live_root/0` and
`keyed_item_ops/0` to `supports_keyed_item_ops/0`; take `element_open_end/2` (the tag and its
content context) instead of `element_open_end/0`; implement the new required `format_error/1`;
implement `markup_text/2` if `supports_local/0` answers `true` (a terminal's does not); and read the
root content context as `undefined` (`content_context()` is any atom, no longer `html | foreign`). A
backend written against a later commit may also carry names that were added and changed since:
`static_document/2` is now `embed_attrs/2`, `markup_text/1` is `markup_text/2` (it adds the `text |
attribute` reading), `controlled/2` is `controlled/3` and `selection_role/1` is `selection_role/2`
(each adds the content context), and `attr_markup/1` is gone (`markup_text/2` in `attribute` reads a
fixed part as the page holds it).

The backend also words the errors whose explanation lives in its vocabulary,
`c:arizona_renderer:format_error/1`. The core raises them with neutral reasons and never
words them itself: HTML's message for `dynamic_in_raw_text` names `<script>` and the XSS it
prevents, JSON's for `effect_in_content` an `on_tap` prop, and a third target says it in its
own terms. At compile time the parse transform reports such an error under the backend
module (`{Location, arizona_html, dynamic_in_raw_text}`), so the compiler's `format_error/1`
call reaches the backend; at render time the error is raised with the backend in its
`error_info` (`#{module => arizona_template, backend => Backend}`), and the core module's
`format_error/2` asks it. The callback is required, and a backend words every reason its
other capability answers let reach it: always the `?each` and element-shape advice
(`computed_element_tag`, `element_in_comprehension`, `each_body_not_element`,
`each_stream_body_not_element`, `each_stream_body_control_flow`,
`each_named_fun_multi_clause`, `each_named_fun_undefined`, `each_remote_fun_ref`,
`improper_template_list`, whose examples are the target's own elements), `local_orphaned`,
`nodiff_value`, `nested_nodiff`, `effect_in_content`, `stream_each_multi_root` and
`{stateful_in_layout, Layout, Function, Handler}`; `local_unsupported` when
`supports_local/0` is `false`; `stream_each_keyless` when
`supports_keyed_item_ops/0` is `true`; the raw-text family (`dynamic_in_raw_text`,
`local_in_raw_text`, `markup_in_raw_text`, `{markup_in_raw_text, Element, Value}`) when a
tag's `raw_text_kind/2` is not `none`; and `{select_value, {option_selected, Tag, Name,
Chooser}}` with `selection_role/2`. Errors whose advice needs no element of the target
(`duplicate_attr`, `invalid_element`, ...) stay the core's, as does the runtime
`effect_in_content` a value raises where no backend is known.

A few callbacks are optional, each a capability some targets lack by nature (`selection_role/2`,
`mark_choices/2`, `markup_text/2`, `controlled/3`, `embed_attrs/2`, `embed_static_page/2`), though
`markup_text/2` is required of a backend whose `supports_local/0` is `true` and `mark_choices/2` of
one implementing `selection_role/2`.
`c:arizona_renderer:selection_role/2` is for a target whose output has no attribute for an element's
chosen value. HTML is that target: `value` on a `<select>` is ignored by the parser, which loads on
the first option (or the one marked `selected`), while a diff writes the `.value` property, so the
page and every later update would disagree. The backend names the roles -- `select` is a `chooser`
(its `value`, its `multiple`, its `option` choices), `option` a `choice` (its `value`, its
`selected`) -- in the content context the element sits in (`Context`, as `controlled/3` takes it),
and only in HTML content: a `select` inside `<svg>` is no HTML select, so its `value` stays an
ordinary attribute and its options get no `selected`. The transform does the rest generically: it
drops the chooser's value and appends to every choice under it a `selected` calling
`arizona_template:chosen(Backend, ChoiceValue, ChooserValue, Multiple)` (both read as the text the
page holds, `attr_text/2`: an escaped value as its own text, a NUL as U+FFFD, `attr_input/1` (the
escape writes a CR as a reference, see "Output is UTF-8"); a literal `?raw` value, or an
interpolated one with a literal `?raw` part assembled as `raw_attr/2` renders it, is markup, so its
character references are decoded too, through the backend's optional
`c:arizona_renderer:markup_text/2` in `attribute`; a raw a helper returns renders escaped and
compares as its text; the transform marks the parts of both values as the attribute renders them, so
every path compares them alike, and under `multiple` each part of a literal list holding a `?raw` is
its own pick), folded to a static `true`/`false` when both values are literals (text, or a literal
`?raw` of text). The choices are found where the chooser compiles (`compile_element/5`), after
hoisted variables and helper bodies are spliced, through elements, content lists and conditional
tails. An `?each` compiles bottom-up, before its chooser, so the pre-pass (`mark_targets/3`, and
again after each splice) wraps an `?each` under a chooser in a `'$arizona_choice'` mark carrying the
value; the each takes it off and rewrites its item as it compiles (`compile_each_clause/11`). A
template compiled before the chooser was seen counts as reached only when every option element in
its statics carries a `chosen/4` call.

A choice without a `value` is valued by its text, as the browser values an option (ASCII whitespace
stripped and collapsed). Both kinds of text are read through the backend's optional
`c:arizona_renderer:markup_text/2` (for HTML what the option's `text` reads: tags and comments left
out, character references decoded, up to what would end the option). Static text folds at compile
time when it holds no markup syntax. Text holding a value compares `arizona_template:choice_text/2`
of the children, so it tracks and diffs like the value case; a value there that renders markup (a
template, a `?stateless` component) is rendered in the SSR form (`arizona_render:render_markup/2`)
and adds the text it shows, on the SSR, live and diff paths alike. A `?stateful` there is
`stateful_in_text`: reading its text would mount it a second time, outside the view tree. Markup
that ends the option (an `<hr>`, another `<option>`) cuts the text of its own part there, and the
parts after it are still read; browsers disagree on such an option (the classic select parser and
the customizable-select one end it differently), so keep markup in an option's text inline.

What the transform cannot reach -- a `?stateless`/`?stateful` component, a remote or non-inlined
helper, a runtime value, `?raw` or static markup, an option valued by markup -- still renders under
the chooser. Each such child is marked where the chooser compiles (`opaque_child/2`, a
`'$arizona_choices'` call carrying the chooser's value and multiple), and its slot takes the mark
off where it compiles (`compile_child/4`, `compile_mixed_item/3`) and wraps the slot's value in
`arizona_template:choices(Picks, Esc, Child)` instead: `Picks` a closure returning the value and
multiple, `Esc` whether the slot escapes (decided on the child, so a literal `?raw` stays
verbatim). A conditional whose tail is such a child is marked whole; an `?each` item root cannot
become a slot, so one that is (an option valued by markup) is left as written and the compiled
each, which then holds an unmarked option, is marked whole. The chooser keeps its value, rendered by
`arizona_template:chooser_value/3` (the text the page holds, or under `multiple` a JSON array of
texts), whenever its compiled children hold such a mark or a `choices/3` call (an `?each` item
compiled before it).

The SSR render (`render_ssr_val/2`) evaluates `Picks`, renders the child in place, and returns it
tagged `{arizona_choices, Picks, Rendered}` (`Picks` the texts `arizona_template:picks/3` gives);
`scope_slot/2` scopes through the tag, and `render_dyn/2` hands only that child's output to the
backend's optional `c:arizona_renderer:mark_choices/2`. For HTML, that pass tokenizes the fragment
as the parser would: start tags with their attributes (values never read as markup), comments, bogus
comments, the content of raw-text elements (`raw_text_kind/2`) and of `<template>`, CDATA in foreign
content (`content_context/2`, where an `option` is not an HTML option either), and stops at what
closes the select (`</select>`, a `select`/`input`/`keygen`/`textarea` start tag). Raw text follows
the in-body rules: classic in-select parsing ignores those start tags (it switches only for `script`
and `template`), so an option inside one there is real and is left for the client; an option whose
text runs past the fragment is valued by the part inside it. An option's value is its `value`
attribute, else its text as its `text` property reads it, with the input preprocessed (CR LF and CR
to LF, NUL to U+FFFD; the picks are the text the page holds) and character references decoded the
way the tokenizer decodes them (`arizona_html_entities`, the standard's whole named table, legacy
names and the attribute-value exception included), and it is marked when it is one of `Picks` (a
`selected` the markup carries is cut from any other option, as the client clears it). A page without
such a chooser renders exactly as before, and one with it pays for that child's bytes only. A live
render and every diff see the child as written (`arizona_eval` and `peek_nodiff` unwrap it; an
`?each` inside still diffs item by item), and `Picks` is never called there. In the live client the
select's `value` is applied to its options' `selected` attributes (and, on a change, their
selection): when the page starts, when an op writes it, and after any batch that rendered or changed
an option (`applyChooser`, `arizona-attrs.js`). Options the transform reached keep their own
`selected` diffs beside it; both compute the same choice. A backend without the callbacks keeps
`value` as an ordinary attribute, which is what `?json` wants. Options sharing a value are all
marked, by every path, so the browser selects the last of them, as the parser selects the last
`selected` option (the `.value` setter would pick the first).

## API -- `arizona_diff.erl`

Diff engine.

- `diff/2` -- compare new template against old snapshot: `{Ops, NewSnapshot}`
- `diff/3` -- like `diff/2` with views map: `{Ops, NewSnapshot, Views}`
- `diff/4` -- like `diff/3` but skips dynamics whose deps haven't changed (takes `Changed` map):
  `{Ops, NewSnapshot, Views}`

## Dep tracking and per-dynamic isolation

Each dynamic owns a private dep set: `#{key() => true}` of the binding keys
read while it was evaluated. The diff engine compares each dep set against
the `Changed` map and skips re-evaluation when they don't intersect.

The mechanism is a single process-dictionary slot, `'$arizona_deps'`, holding
the open dependency scope:

- `eval_one_v` (in `arizona_eval`) opens a scope around each dynamic
  (`open_deps/0`, which puts `#{}` and answers the enclosing scope) and closes
  it at exit (`close_deps/1`).
- `arizona_template:get/2,3`, `arizona_template:get_lazy/3`, and
  `arizona_template:track/1` write the read key into the open scope.
- The dynamic's deps are read back when its scope closes and stored on the
  snapshot (parallel to `d`).

Scopes nest. Closing a scope opened inside another hands its reads to the
enclosing one, so a dynamic evaluated while another's scope is open counts
toward both. That is deliberate in exactly one place, an `?each`'s items (below);
everywhere else the enclosing scope is suspended first.

**Per-dynamic isolation invariant:** every nested-template entry point
runs inside a `with_saved_deps` wrapper (in `arizona_eval`), which
suspends the enclosing scope (erases the slot) for its duration and restores
it after. Without this, an inner template's `?get` calls would land in the
outer dynamic's deps. Bracketed entry points and what each covers:

- `eval_template` -- the inner template's per-dynamic eval loop
- `eval_stateful` -- the whole lifecycle: `mount/1` / `handle_update/3`,
  `render/1`, and the inner per-dynamic eval loop
- the stateless inline path -- the entire `eval_val_v` recursion for
  `#{callback := _, props := _}` descriptors, including the callback
  body and any subsequent unwrapping

Inner *dynamics* open their own scope, so per-inner-dynamic deps are
independent of outer.

**An `?each`'s items are the exception, and they feed the each slot.** The items
of an each render inside the each slot's scope (`arizona_eval:eval_items/2`, one
scope around them all), so whatever the callback reads -- an outer binding
(`?each(fun(I) -> {li, [], [I, ?get(suffix)]} end, ?get(items))`), at any depth,
an inner each's items included -- becomes a dep of the each slot beside its
source. A change to such a binding re-evaluates the each, and the per-item diff
then patches only the items it changed. The deps are the reads that actually
happened, so a key computed at runtime (`?get(Key)`), a read in one branch, and a
read in a helper the callback calls all count, with no compile-time analysis. Each
item dynamic keeps its own deps too, which is what per-item skipping reads. Two
consequences of collecting at runtime:

- Every tracked read in an item counts, including an item-field read with an
  explicit `arizona_template:get(text, Item)` (the only form stream per-item
  skipping can vouch for; see "A changed stream item reuses only what its deps can
  vouch for" below), so a view binding that happens to share that name
  re-evaluates the each too. That over-tracks; the item diff then emits nothing.
- An az-nodiff item template renders once, so its items are evaluated with the
  scope suspended (`eval_items/2`) and their reads never reach the slot.

On the diff path the each slot's own closure is re-run without its items
(`eval_each_def/2`), and the each diff adds the reads of the items it renders. A
list or map diff renders every item, so the slot's deps come out exact. A stream
diff renders only what its queued ops touch, so the stream snapshot keeps the
items' reads beside it (`item_deps`), grown by each diff's renders. When a
changed binding is among them, the queued ops alone would leave every other item
stale, so the stream reconciles against its current source in one step instead
of draining (`diff_stream/5`'s `Reconcile`: a single `{reset, #{}}`, which
re-renders the visible items and patches only those that differ). A stream nested
inside an item is diffed from a value the walk already evaluated whole, so there
the drain is checked against that render and the container reconciles against it
(`stream_relist/7`) when the queue does not account for it (`nested_drain/4`). A
nested stream whose render holds child views always reconciles that way, without
draining: the drain renders the items its ops touch a second time, so each
`?stateful` among them would run `mount/1` twice and the first instance would be
dropped without `unmount/1`.

**Content-slot conditional branches:** a `case`/`if`/`maybe` in a content slot
compiles each *element* branch into a nested template, so by this invariant the
branch's `?get` reads land in the nested template's slot, not the enclosing
conditional dynamic's -- which freezes the branch when only a branch-read binding
changes (the conditional's deps would otherwise hold just the scrutinee). The parse
transform (`branch_track_touches/1` in `arizona_parse_transform`) compensates by
injecting `arizona_template:track/1` for each literal key read in an element branch
tail, recording them as deps of the conditional dynamic itself. `track/1` records the
key without reading the binding, so an absent non-taken-branch key is safe; value
(scalar) branches are left alone (their reads already track when taken). See the
"Bare element tuples in conditional tails" rule in `.claude/rules/erlang.md`.

On re-render the diff then fine-grains: `make_ops/4` diffs a
same-statics nested template's inner dynamics (each globally `Az`-addressed and
marker-anchored) and patches only the changed inner slot(s) -- the same
per-inner-dynamic diff the `view_id` child-view path uses (`diff_child_dynamics/2`),
minus the `[VId, ChildOps]` wrapper, since a plain nested template is inline in the
parent view. It recurses through nested-nested templates to the deepest slot; an
inner attribute change is a precise `?OP_SET_ATTR`. A wholesale `?OP_TEXT` re-render
is the fallback only when the statics differ (a different branch / structure change) or
the slot holds another child view (a different `id`).

**`?OP_TEXT` escaping -- text vs HTML.** SSR escapes a dynamic value
(`render_dyn/1` -> `escape_value/1`); the live diff sends it **raw** (`make_op/3` ->
`to_bin/1`), with escaping completed at the *client's* output boundary -- the wire
carries text as a bare string and HTML as an object, so the client knows which to do.
A scalar `?get` value is a bare binary; the JS client renders it with a **text node**,
so a `<` is literal text (never parsed -- can't inject, matches SSR). An HTML fragment
(a nested-template / plain-list-`?each` zip-map, whose inner values `zip_or_fp` already
escaped) is a map; the client `innerHTML`s it. A template built by hand (a loader's), with no
fingerprint, is sent joined and tagged `#{~"raw" => Html}`. The escape opt-out `?raw` is the one
scalar that must `innerHTML`, so `make_op/3` tags it `#{~"raw" => Html}` (a map, not a
bare string) -- the only thing distinguishing trusted markup from a `?get` value that
merely contains `<`. The worker sets `op[3] = true` for the HTML cases. Attribute values
are escaped by the client's `setAttribute`. A `?raw` attribute value is the exception again:
SSR splices it inside `name="..."`, where the parser decodes its entities, so `make_op/3`
tags it `#{~"raw" => Markup}` on `?OP_SET_ATTR` too and the client decodes it in that same
double-quoted context (a bare string would leave `&amp;` literal after the first update).
A value holding a literal `?raw`, whole or as a part (`{href, [~"/a?", ?raw(Q)]}`), is
markup as a whole: the transform wraps it in a `raw_attr` call, which splices the raw parts
verbatim and escapes every other part, static or dynamic, so SSR and the tagged live update
carry the same assembled markup. Inside a double-quoted value only character references
are markup and a bare `"` would end the value, so the backend writes a raw's `"` as `&quot;`
on the page and the client does the same before decoding: both show the author's `"` as text.
That call is what marks the opt-out (its value is the
internal `{arizona_markup, Bin}`), so a raw any other attribute value returns at runtime --
a helper's -- is escaped and sent as a bare string, as content escapes one.
(`?raw` is an HTML-target feature; the
`?json`/`?terminal` backends don't HTML-escape, so `?raw` there is unsupported -- a
target-aware tag would be the follow-up if it ever needs to behave like a plain value.)

**Usage convention:** outer-scope `?get` reads belong in the props
expression of `?stateful`/`?stateless` -- the parse transform places them
in the outer dynamic's closure, where they track correctly. Eager `?get`
calls inside a `?stateless` callback body, or inside a stateful's
`mount/1` / `handle_update/3`, are discarded by the wrap; this is
intentional -- those reads belong to the inner scope. Idiomatic callbacks
use a named fun reference (`?stateless(fun bar/1, Props)`), which cannot
close over outer `Bindings` and therefore avoids the footgun entirely.

## Binding-read inlining

Dep tracking requires a `?get` to run *inside* its slot's `'$arizona_deps'`
bracket. A read hoisted into the render function body --

```erlang
render(Bindings) ->
    Name = arizona_template:get(name, Bindings),
    ?html({p, [], [Name]}).
```

-- would otherwise compile the slot to `fun() -> Name end`: a captured value
with no `?get`, so it records empty deps and the slot freezes after the first
render. The parse transform (`arizona_parse_transform`) closes the gap by
rewriting each interpolated variable back into its defining expression, so the
`?get` re-executes inside the per-slot bracket -- exactly as if it had been
written inline. This is purely compile-time; the runtime/diff path is unchanged
and idiomatic templates (reads written inside `?html`) are unaffected.

- **`collect_inline/1`** builds a per-clause map of top-level `Var = RHS`
  matches whose RHS transitively reaches a `get`/`get_lazy`/`track`/`with` call
  (`with` tracks too, so a hoisted `Sub = with(Keys, Bindings)` must inline back
  into the slot bracket or its tracking runs outside any bracket and freezes).
  Rebound vars are dropped; a derivation with no read (e.g. `Id = make_uuid()`)
  is left captured: it runs once in the body and every slot sees that one value.
  A definition that does read runs in the body *and* again in each slot that
  uses it (see "Template code is a pure function of the bindings" below).
- **`transform_scoped_tail/4`** does the same per body along the tail of the
  clause's last expression (the `case`/`if`/`begin`/`try`/`maybe`/`receive`
  tails the live root accepts), so a read hoisted inside a branch
  (`a -> N = ?get(n), ?html({p, [], [N]})`) inlines into that branch's templates,
  on top of the enclosing map. A match on a name already bound -- by the clause
  head, an earlier statement or outside the body -- is an equality test: the match
  stays as written, so the test still runs and the earlier binding stays used, and
  its read is still inlined, so the slot stays tracked. The render function re-runs
  on every diff, so the test runs on every render.
- **`inline_vars/2`** substitutes those variables wherever they appear in a
  `?html`/`?each` argument -- including inside a `case` scrutinee or an opaque
  call -- recursively and scope-aware (fun parameters and comprehension
  generators shadow; patterns and guards are never substituted, so a
  substitution can never form an illegal pattern or a guard `?get` -- a pattern or
  guard that reads one is tracked by a touch instead, see below). A
  substitution under a fun parameter, named fun or generator that rebinds a
  name the definition reads is a compile error (`hoisted_var_captured`): the
  copy would read the inner binding.
- **`normalize_tail_binds/1`** lifts a statement-form `case` that binds one
  variable as the whole body of every branch
  (`case ?get(m) of a -> X = ?get(p); _ -> X = ?get(q) end`) into value form
  (`X = case ?get(m) of a -> ?get(p); _ -> ?get(q) end`) so the same machinery
  inlines it.
- A now-template-only match is underscore-prefixed so `warnings_as_errors`
  (unused variable) stays satisfied.

**The invariant:** a slot tracks only the reads performed *inside its own closure*.
The transform arranges that automatically when a `?get` result reaches the slot
through a bare variable -- it rewrites the body binding to `_ = get(...)` and inlines
a fresh read into the closure, so the read re-runs inside the dependency bracket. It
cannot when the value arrives any other way: bound through a non-bare-var pattern, or
derived by intermediate computation (`Side` in `#{side := Side} = f(?get(k))`, which
compiles to `fun() -> Side end`). Such a slot renders once at SSR and never updates,
and nothing says so -- the view re-renders normally and its sibling slots move, so it
reads as a diff bug rather than a missing dependency. When the slot's value is
*computed* rather than read, put the read in the slot itself (`f(?get(k))`).

A nested template is the exception the transform makes to that invariant, beside the
guard and pattern touches below. A `?html`/`?json`/`?terminal` anywhere inside a
slot's expression -- a `?stateless` prop (`?stateless(fun drawer/1, #{content =>
?html([... ?get(x) ...])})`), a call argument -- compiles to a template whose reads
run in that template's closures, not the slot's. `branch_track_touches/1` gives the
slot a `track/1` touch for each key read inside it that names no variable, so the slot
re-runs when one changes, as it does for the same template hoisted into a variable
(`prepare_inline_rhs/2`); a nested target written directly as a content child, and an
`?each` handed on as a value (a prop, a call argument other than `?raw` -- even one a
helper hands back as the slot's content, which then over-tracks while hidden), are
covered the same way. Not touched: any other `?each` (directly in the slot, in a
branch, under a `?raw` or through a variable), whose items render inside the slot's
bracket already; a read inside an az-nodiff template (it renders once); a read whose
map is a variable a fun head or a comprehension generator binds (an `?each` item, a
`fun(Bindings) -> ... end` prop reading its own argument), along with the touches the
transform injected for such a read; and a computed key (`?get(<<"k_", F/binary>>)`),
since the touch is prepended to the slot where `F` may not be bound -- read it in the
slot itself. The same rules hold for a template hoisted into a variable, except that
its computed key is touched when every variable it names is bound where the template
is (the clause head or the body), and for a conditional element branch, whose computed
keys are kept unless a generator or fun head inside the slot binds one of their
variables (such a key is not touched, so it does not update). A computed key naming a
variable bound inside a hoisted definition is not touched either. In a branch, one
naming a variable any other pattern inside the slot binds -- the branch's own clause
pattern (`F -> {p, [], [?get(<<"k_", F/binary>>)]}`), a match, a `case` inside a fun
-- does not compile, since such a pattern may instead test a variable bound outside:
bind the key before the slot. Touches can over-track: a change that leaves the nested
template's output unchanged ships no op, but a `?stateful` child in the slot still
gets `handle_update/3`. A `?get_lazy` fallback read inside a nested template is
touched whether or not the fallback is taken, as for a hoisted constructor. Still
untracked: an `?each` that reaches a prop through a variable (`try ?each(...) of X ->
?stateless(F, #{c => X}) ...`), under a `?raw`, or inside a tuple or record there.

**Reads that do not inline** (left captured, slot stays static): a binding
destructured in the function head (`render(#{foo := Foo})`) or through any
non-bare-var pattern (`{ok, V} = ?get(...)`) -- a pattern match is an untracked
read; read the whole value with `?get(foo)` and destructure with plain Erlang.
Also: a variable bound inside a `case` branch whose clause head itself binds a
variable, and a rebound variable. Use `?get` for the top-level binding and plain
`maps:get/2` for sub-structures (only the `?get` records a dep, which is the
correct grain). In these cases the read is left captured and the slot keeps its
SSR value.

**Template code is a pure function of the bindings.** Everything a slot evaluates
is evaluated lazily: the slot expression itself, the definition of a hoisted
variable the template reads (re-inlined into every slot that uses it, and still run
once in the body), and the arguments of an inlined local element helper
(substituted at each use of the parameter, and not evaluated at all when the
parameter is unused). A slot runs once on first render, then again only when its
own dependencies change, while the render function's body runs on every diff
cycle. So one source expression may run zero, one or several times per render, in
no fixed order, and two slots that read the same variable each compute it
themselves -- capturing the value once would not help, since the body and the
slots run on different schedules. Keep that code deterministic and free of side
effects. A value that must be generated once and shared -- a unique id pairing a
`label` with its `input`, a timestamp, a random token -- belongs in state: create
it in `mount/1` or `handle_event/3` and read it with `?get`, or derive it from
bindings (`<<"field-", (?get(name))/binary>>`).

The transform rejects the cases it can see with `template_impure_expr`, located at
the offending call: a construct from a fixed always-impure set -- a send (`!`),
`receive`, `make_ref`, `erlang:unique_integer`, the clock reads
(`erlang:now`/`timestamp`/`system_time`/`monotonic_time`, `os:system_time`,
`calendar:local_time`/`universal_time`), `put`/`erase`, `spawn*`, and any call into
`rand`, `os`, `ets`, `io` or `logger` -- anywhere in a hoisted definition that is
re-inlined (`check_hoisted_pure/3`, at substitution time in `iv/2`, so a
definition no template uses runs once and is never checked), or in a helper
argument whose parameter does not occur exactly once in the helper body
(`check_helper_args_pure/5`, counted on the source body, patterns and guards
included). A fun that is only constructed there is not entered, since its body
runs where it is called. Calls into your own functions are not checked.

**A tracked read used in a guard is auto-tracked, not frozen:** a binding read in a
**guard** (`case Status of active when Confirming -> ...`, an `if`) can't run inside the
slot's dependency bracket on its own -- a guard cannot hold the `get/2` call (Erlang
rejects that as an illegal guard expression), so `inline_vars` leaves guards as bound
variables. Left alone the read would run once in the function body, outside the bracket,
and the slot would silently freeze on that binding. Instead, the guard-bearing `iv` node
(`{'case',...}` / `{'if',...}` / `{'receive',...}` / `{'try',...}` / `{'maybe',...}`, and
a nested `fun`) wraps itself in a block that first reads each tracked binding its clause
guards reference -- `begin _ = arizona_template:get(K, Bindings), ..., <expr> end` -- for
the `track/1` side effect, recording those bindings as slot dependencies
(`wrap_touches/4`, collecting via `clause_tracked_vars/2` / `fun_tracked_vars/2` with
per-clause shadow handling). The guard keeps using the captured value, which each diff
cycle rebuilds from current bindings, so a change to a guard binding re-renders the slot.
Reusing the inline expansion as the touch (`iv({var,L,V}, Inline)`) handles
`get`/`get_lazy`/`with` and transitively-derived vars uniformly. A non-tracked local or a
pattern-bound variable in a guard needs no touch (no binding dependency).

**Patterns get the same touch.** A pattern cannot hold the call either, and an inlined
variable a pattern reads would freeze the slot the same way: an equality test against a
hoisted variable (`case I of Sel -> ...` -- the variable is already bound, so the clause
tests it and its body's `Sel` is the same value, substituted as usual), a map-pattern key,
a binary segment size, or a `maybe` `?=`. Case-like clauses, match expressions, fun
heads (keys and sizes only -- a fun parameter binds) and comprehension generators (keys and
sizes only, the generator's own bindings shadowing later qualifiers) all collect them. A
`?=` must stay a direct expression of its `maybe` body, so its touches are placed ahead of
it in that body rather than in a wrapping block. The one fun NOT wrapped is a top-level
`?each` callback (handled in `inline_vars/2`): `compile_each` needs a single-clause fun,
and its guards are over the item param, not outer tracked vars.

## Tracked accessors, the sub-map diagnostic, and `with/2`

`get/2,3`, `get_lazy/3`, and `with/2` (and their `az:` aliases) are the
dependency-tracking accessors: each calls `track/1` regardless of which map it
reads. That makes reading a *nested* map a footgun -- `Foo = ?get(foo), ?get(bar,
Foo)` records `bar` (a key of `Foo`) as a top-level slot dep, which both
over-tracks and frantically misfires. The parse transform rejects it at compile
time (`tracked_get_on_non_bindings_map`): a tracked read whose map argument is a
local provably holding a value read out of a map -- bound by a tracked accessor,
`maps:get/2,3` or `map_get/2`, bound to a value by a map pattern (`#{user := U}`
in a match, a function or fun head, or a case clause), or aliased from such a
local -- is an error. Any other local may be the bindings (a parameter, an alias,
a `with/2` projection, a value threaded through a helper or a `case`), and the
transform cannot tell, so it is not flagged: a false rejection would block correct
code, a missed one only over-tracks. Read sub-structures with plain `maps:get/2`.
Non-variable map arguments (a literal map, a `maps:get` call) are never flagged.

**Nested-template / passed-bindings freeze.** A child template embedded via a raw
function call (or an explicit nested `?html(...)` returning a template) renders at
SSR but never updates: the outer slot is `fun() -> child(Bindings) end`, and
building `child` fires no `?get` at the outer level (the reads live in `child`'s own
closures, isolated by `with_saved_deps`), so the outer slot captures empty deps and
the diff engine skips it forever. Idiomatic composition is `?stateful`/`?stateless`,
whose props expressions read on the parent slot; an inline nested *element* is also
fine (it flattens into the parent template). When you must hand a bindings subset to
a sub-context, `?with([keys])` (`arizona_template:with([keys], Bindings)`, or the
`az:with/2` alias when `Bindings` isn't in scope) is the explicit fix: it
`track/1`s each key (so the outer slot re-renders when any listed key changes) and
returns `maps:with(Keys, Bindings)` (so the sub-context cannot silently depend on an
untracked key -- an omitted key raises `missing_binding` rather than freezing). No
`with_all`: tracking every key makes the slot depend on everything, defeating
fine-grained diffing.

**Eager `get/3` defaults over-track.** `?get(a, ?get(b))` records `b` even when `a`
is present, because Erlang evaluates the default argument eagerly and `?get(b)`
tracks unconditionally. `?get_lazy(a, fun() -> ?get(b) end)` tracks the fallback key
only when the default is actually taken.

**A changed stream item reuses only what its deps can vouch for.** The main
per-dynamic diff path skips a slot whose deps are empty (the documented frozen residue
above). A changed stream item (`arizona_stream:update/3`, or a kept item of a reset)
cannot trust its deps that way: the item value is an input to every dynamic, and deps
record only the reads that went through `get`. A plain `maps:get(n, Item)`, a
head-destructured field (`fun(#{text := T}, _) -> ...`), a value derived in the
callback body, or a read inside a nested template's closure (a conditional branch, an
inner `?each` callback) never reaches them -- and a dynamic that also reads a view
binding has non-empty deps that name none of the fields it used. So the parse
transform decides which dynamics are provable: a per-item template carries
`reuse => [boolean()]`, one flag per dynamic, `true` only when the dynamic references
no variable but the item key outside the map argument of a tracked read
(`arizona_template:get/2,3`, `get_lazy/3`, `with/2`, or their `az` aliases) in its
own closure. That map must be the item itself (the bare item parameter, or the
variable side of a `Pat = Var` head) or the view bindings (bound outside the
callback): a sub-map bound in the head or the body records its own keys, not the
item field that holds it. A dynamic with no reads and no item reference (a static
value, `?connected`, the key attribute) is kept on an item update.
`arizona_eval:render_stream_item_skipping/6` keeps a dynamic's old
`{Az, Val, Deps}` only when it is flagged and its deps miss the changed fields;
everything else re-evaluates, and a template without the list (none qualified, a
1-arg callback, a hand-built template) re-renders the whole changed item. An item
whose value did not change at all is still reused whole. The result: untracked item
reads stay current inside stream items, and only a fully tracked dynamic gets
skipped.

**`?each` item bodies must be elements.** Because each item compiles into a per-item
template (`#{s, d, f}`), the callback body must be an element (`{Tag, Attrs, Children}`),
a list of elements, or a static/mixed fragment. `classify_body/1` in
`arizona_parse_transform` buckets the body; the only non-template bucket, `text_dynamic`
(a bare value, a runtime binary, a `?stateful`/`?stateless` descriptor, or a `case`/`if`),
compiles to one opaque value slot. A scalar value renders at
SSR and diffs (the per-item key is `arizona_template:to_bin/1` of its value), but gets no
per-item template diffing -- pointless where a comprehension is the right tool; a template or
descriptor value goes further and crashes on the first diff, when `to_bin/1` hits the stored
template/descriptor and raises `bad_template_value`. So `compile_each` rejects a
`text_dynamic` body (`each_body_not_element` for a 1-arg/list callback,
`each_stream_body_not_element` for a 2-arg/stream-or-map callback -- the two differ only in fix
advice, since a list has a comprehension fallback and a stream/map, keyed per item, does not)
at compile time. Over a **stream**, a keyed callback must also return exactly **one** element:
the keyed ops (`OP_INSERT`/`OP_REMOVE`/`OP_MOVE`/`OP_ITEM_PATCH`) address an item by the single
element carrying its `az-key`, and any other root of the item would be left behind on a remove
and out of order on a move. The same 2-arg callback may iterate a **map**, which diffs through the
list machinery (positionally for a single-root item, else a wholesale container `OP_TEXT`) and so
takes a list of elements, a text+element fragment or bare text. The source is only known at
runtime, so `compile_each` stamps such a body `multi_root => true` and `arizona_template:each/2`
raises `stream_each_multi_root` when it is paired with an `arizona_stream` -- on every evaluation,
so the render and the diff alike -- unless the per-item template is nodiff (never addressed by a
keyed op). A one-element list body is taken as its element. Over a stream that root must carry
`az_key` (the client looks items up by `az-key`, so an unkeyed item is unreachable to every keyed
op and the DOM drifts from the stream). A map diffs positionally and needs no key, so this is the
same runtime pairing check: `compile_each` stamps a single-element body whose root has no literal
`az_key` with `keyless => true`, and `arizona_template:each/2` raises `stream_each_keyless` over a
stream, again unless the item is nodiff, and only on a backend whose client applies keyed item ops
(the `supports_keyed_item_ops/0` callback; `?terminal` redraws whole frames). A keyed callback whose
body is a *conditional* raises `each_stream_body_control_flow` instead, because the fix is
different: "wrap the value in an element" reads as advice to pick a tag, when the real constraint is
that every item shares ONE compiled per-item template, so an item's **outer tag is fixed at compile
time**. That shared template is exactly what makes per-item diffing cheap (statics once, dynamics
per item). The branches themselves may be entirely different elements -- they go inside one stable
item element carrying `az_key`, where a conditional child may return bare element tuples. Containers
whose child tag is fixed anyway (`ul`/`ol`) lose nothing, and a `div` with `display: contents` keeps
the wrapper out of layout elsewhere.

That wrapper is not legal in every container, and the two where it is not are the two where a
varying sibling tag is most legitimate. Inside `table`/`tr` the parser foster-parents a wrapper
out of the table entirely -- the `th`/`td` land in the row, the `az-key` ends up on a stray
`div` before the `<table>`. Inside `select`, Firefox drops it while Chromium keeps it, so the
idiom silently works in one browser and freezes the list in the other. Both verified in real
browsers. `ul`/`ol` is the only container whose child tag genuinely was never free.

Supporting a varying item tag would mean a distinct template per item, giving up the shared
statics and reducing a branch swap to a full item re-render.

A tag written as an expression rather than a literal atom reaches this from the other side, and
earlier: `extract_element/1` raises `computed_element_tag` (a literal of the wrong type, a binary
say, still gets the form error `invalid_element`). It carries the same idiom, because it is the
same constraint seen from the tag rather than from the callback body.

`compile_each` also rejects a bare list whose item is a template or descriptor
(`[?html(...)]`, `[?stateless(...)]`) -- the item lands in the same fragile value slot --
while keeping a list of elements or a static/dynamic-text fragment.
Map plain values with a list comprehension / `lists:map` (no per-item diffing); put a
conditional inside an element child (`{li, [], [case ... end]}`). The reverse is a compile
error too: a comprehension in a content slot builds its list at render, as one value, so an
element-shaped body (`[row(X) || X <- Xs]`, `[{li, [], [X]} || ...]`, `[?html(...) || ...]`)
is `element_in_comprehension` (`is_lc_element_body/2`, checked where the helper-inlining walk
reaches the comprehension). A comprehension handed to a function stays data and is untouched.

The callback may be an inline fun **or a local single-clause function reference** (`fun row/1`,
or `fun row/2` for a stream/map). `compile_each` looks the function up in the module's forms
(`collect_fun_defs/1`) and inlines its clause through the same path, so the identical body rules
apply (a non-element body still raises `each_body_not_element`/`each_stream_body_not_element`).
Inlining orphans the named function, so `parse_transform/2` injects
`-compile({nowarn_unused_function, ...})` and `-ignore_xref(...)` for the consumed pairs --
the function needn't be exported or otherwise used. A **same-module** explicit ref
(`fun ?MODULE:row/1`, module literal = the current module) is rewritten to the bare local form
and resolved identically. Rejected: a **genuinely remote** reference (`each_remote_fun_ref` --
another module's, or a variable module, body isn't visible to inline; an `-import`ed function
referenced as a bare `fun row/1` falls through to `each_named_fun_undefined` since it isn't in
`FunDefs`) and a **multi-clause** function (`each_named_fun_multi_clause` -- clauses would select
different per-item structures, but there is only one shared per-item template); collapse
multiple clauses into a `case` inside the returned element.

A whole-body backend wrapper -- `?html(...)` (or `?json`/`?terminal` matching the each's
target) -- is **accepted**: `compile_each` unwraps it to the element it wraps and builds the
same per-item template as the bare element (both go through `compile_body_parts/4` +
`scope_az/4` with the same fingerprint, so the result is byte-identical). The two callback
forms reach `compile_each` as different AST: a **named** ref resolves to its untransformed
clause, so its body is a raw `?html` call (resolved to `arizona_template:html(...)`),
unwrapped to its argument; an **inline** fun's `?html` was already compiled bottom-up into a
template-map literal, taken directly (re-wrapping its `d`-list into the per-item `fun`). A
wrapper as a **list item** (`[?html(...)]`) is **not** unwrapped -- only a whole-body wrapper --
so it stays rejected like a wrapped descriptor.

A per-item **component** -- a descriptor **inside** the item element, `{li, [], [?stateless(...)]}`
-- compiles, renders, and diffs. A `?stateless` child keeps the positional per-item path: an inner
value change ships one `OP_LIST_PATCH` carrying an `OP_ITEM_PATCH` for the affected index, and an
append ships an `OP_INSERT`. A `?stateful` child also renders and diffs, but it costs that path:
`diff_each_items/6` patches positionally only when the render added **no** child view
(`map_size(NewLocal1) =:= map_size(NewLocal0)`), because a child view must be re-mounted by a full
re-render. A plain list bearing per-item `?stateful` children therefore falls back to the wholesale
marker `OP_TEXT`, re-rendering every item on any change. When you want self-diffing children, use a
**stream** `?each`: items are keyed by `az_key`, each `?stateful` item is its own self-diffing
live view (an entry in the root live process's `views` map, not a process of its own),
and `merge_stream_child_views/4` carries the child ids incrementally across diffs. A child
lives exactly as long as its item is in the DOM: whichever way the item leaves -- `delete/2`,
`reset/2`, a new stream bound over the slot, a `drop` eviction, or a sort or insert pushing it
out of a `limit` window -- its child unmounts, and an item that comes back into the window
mounts a fresh one. A key deleted and re-inserted within one update keeps its child (the new
render reaches it through `handle_update/3`, not `mount/1`), while the client gets an
`OP_REMOVE` and a fresh `OP_INSERT`, so state the browser holds inside it (`?local` values,
hooks) starts over.

**A keyed container reached through a `?stateful` child stays per-item, but by a different
route.** `diff_stream/4` derives its ops by draining the stream's pending op log, and
`arizona_eval` clears that log *before* rendering a child (`clear_stream_pending/2`, which is what
stops a prop-fed child accumulating one queue entry per root update for the life of the process).
So a container under such a child has an empty log while its order HAS changed: draining alone
emits nothing, and the container silently never updates. `diff_dynamics/4` therefore takes the
incremental path only when the log can account for the difference -- an unchanged order needs no
ops, a changed order needs a non-empty log -- and otherwise reconciles the two key orders through
`stream_reset/8`, which needs no log at all: dropped keys are removed, kept keys patched only
where their dynamics differ, new keys inserted, and the minimal moves emitted from the LIS.

The reconciliation diffs against the state the enclosing walk already evaluated, so it renders
nothing extra: dropped keys are removed, kept keys patched only where their dynamics differ, new
keys inserted, and moves emitted from the LIS. An earlier version handed the source to
`stream_reset/8` instead, which rendered the whole list a SECOND time -- twice the work, and it
re-ran every item child's `mount/1` / `handle_update/3`, so a child that subscribes or arms a
timer in mount did it twice per diff. Measured on a container under a `?stateful` ancestor: 258
bytes flat at 100 items and at 400, and 1,2 ms per diff at 400 heavy items.

A **map-source** `?each` patches positionally like a list. `maybe_single_root_opt/4` stamps
`single_root` by the item BODY (one top-level element) rather than the source kind, so the 2-arg
each carries it too -- that one compiled template serves both a stream and a map, and a stream
never reads the flag (it keys items by `az-key` and diffs through `diff_stream/4`, which has no
positional walk to gate).

Positional patching is always *correct* -- position N is item N in both the DOM and the new
render -- but not always the *smaller* patch, and that is what `outgrows_re_render/3` decides.
Insert or remove anywhere but the tail and every later item patches with its neighbour's content,
so the ops grow with the list while the wholesale re-render stays one op. Erlang iterates a small
map in term order, so a mid-container insert is the common case there, not the exotic one.

**Counting how much of the container changed cannot decide it.** The three per-op costs are
structurally different: an `?OP_INSERT` carries a whole rendered item, statics included; an
`?OP_ITEM_PATCH` carries values plus framing; an `?OP_REMOVE` is a couple of integers. Wholesale
ships the statics ONCE plus every item's values. A count therefore assumes a statics-to-value
ratio, and the real crossover moves from a few percent to nearly all of the container across
ordinary shapes. Two concrete failures of the count form: a constant tuned on inserts overcharges
positional-on-remove by exactly one statics block, so an early remove was re-rendered wholesale
when staying positional was 4.5x smaller; and a shrink whose surviving prefix is unchanged
produces no item patches at all, so no threshold could ever trip it, leaving a 200-item container
shipping 198 removes where one re-render was 2.2x cheaper.

**Before any of that, the walk strips what did not change.** `diff_list_positional/5`
removes the common prefix and, when the lengths differ, the common suffix, and diffs only
the middle. Without it a head insert reads as "every position differs" and emits one item
patch per item plus a tail append -- each patch carrying the value of an item that merely
shifted along. With it the same change is a single `?OP_INSERT` at the position the item
actually goes, at any container size, and a single delete is one `?OP_REMOVE`. Sub-op
indices address the OLD positions, which is what the client resolves them against:
`applyListPatch` snapshots the item roots before applying anything, so an insert at N
lands before whatever was at N, and repeated inserts at one index keep their emitted
order. The suffix strip is skipped at equal lengths, where it costs two reverses and
cannot produce a pure insert or remove.

The same question is asked of a keyed **stream**, which had no size decision at all:
every `?OP_INSERT` carries a whole rendered item, so a bulk grow re-sends the item
statics once per item where one container re-render sends them once in total. Measured
on a 554-item stream, a grow from 31 items shipped 85.046 bytes against a 14.325-byte
re-render. Two differences from the list case. The drain does not visit every item, so
there is nothing free to accumulate and the wholesale side is estimated from the old
items' average size against the new visible count. And a stream carrying **child views
is never collapsed**: the incremental path keeps their bookkeeping
(`merge_stream_child_views/4`) while the container re-render has none, so collapsing
would re-mount every child and reset its state. That holds for the children the drain
itself rendered too, even when the old items held none: the re-render would evaluate
those items a second time and mount each child again, leaving the drain's instance
never unmounted.

That mostly retires the fallback for insertions -- one op is never worth re-rendering a
container for. What still reaches it is a long run of removes, which no amount of
stripping collapses.

**Both sides are then estimated in bytes.** The wholesale side costs nothing extra to obtain:
`diff_list_positional/5` already visits every new item, so it accumulates their value bytes as it
walks and returns them beside the ops. `wire_bytes/1` approximates the JSON size of the ops
without encoding them -- only the ratio matters.

The comparison is biased toward staying positional, because those ops also preserve the DOM: the
container is never torn down, so focus, scroll position and `?local` values inside it survive.
Wholesale has to be **clearly** smaller (a 3:2 ratio) and to save something worth having in
absolute terms (`?RE_RENDER_MIN_SAVING`). The absolute floor matters because a short container can
be twice as cheap to re-render while the saving is a hundred-odd bytes, which is not a trade worth
losing an in-progress selection over -- so a 10-item list keeps its per-item ops and a 200-item one
does not.

## API -- effect commands (`arizona_js` / `arizona_android` / `arizona_os` / `arizona_effect`)

Client effect commands, built per platform -- `arizona_js` (web), `arizona_android` (native),
`arizona_os` (native-shell OS capabilities) -- all returning the neutral tuple
`{arizona_effect, [OpCode, ...Args]}` (type `arizona_effect:cmd()`, encoded by `arizona_effect`).
Used in two contexts:

**Template attributes** -- commands embedded in `az-click`, `az-submit`, etc.:

```erlang
{'button', [{az_click, arizona_js:push_event(~"inc")}], [<<"+">>]}
{'button', [{az_click, [arizona_js:push_event(~"inc"), arizona_js:toggle(~"#modal")]}], [<<"Both">>]}
```

Auto-encoded by the render target's attribute renderer (HTML-safe JSON for `?html`, a JSON value
for `?json`). No explicit `encode` call needed.

**Effects in content.** A command belongs in an event attribute's value or in a handler's
returned effects. In content no client runs it, so it is an error: a literal builder call there
(`{p, [], [arizona_js:hide(~"#x")]}`, in a content-slot list, a conditional tail, a `?raw` or a
content `?local`) is the compile error `effect_in_content`, and a command reaching content at
runtime (through a binding, a helper) raises `{effect_in_content, V}`, located at the slot, on
SSR, live render and diff alike. To show a command as text, encode it explicitly:
`arizona_effect:encode_json(Cmd)`. A command after text in a list (`[~"a", Cmd]`) is found only
when the value is converted at output, so on the live path that one is not located.

**Handler effects** -- returned from `handle_event/3` and `handle_info/2`:

```erlang
handle_event(~"inc", _P, B) ->
    {B#{count => Count + 1}, #{}, [arizona_js:set_title(~"Updated")]}.
```

**Commands:**

- `push_event/1,2,3` -- send event to server. Without explicit payload, auto-collects
  from element context (see below). Explicit payload is merged on top of auto-collected (explicit
  wins). `push_event/3` takes options, carried as the command's fourth element only when one
  differs from its default (`[0, Event, Payload, Opts]`, so a client reading the event at 1 and
  the payload at 2 is unaffected): `on_repeat` (`allow`, the default, or `drop`) decides what a
  repeat does while the previous send awaits its reply -- the same event to the same view from
  the same holder (the trigger; the form for `az_submit`; the page for a handler effect). `drop`
  sends none and dispatches `arizona:event-dropped` instead, judged as the event goes out (after
  `az-debounce`/`az-throttle`). The frame of a `drop` send carries a reply ref; the guard ends
  when the reply lands, before its effects run, or when the socket closes, and the holder
  carries `az-busy` meanwhile, as for a `fetch` in flight. A UI guard, not exactly-once
  delivery. Web client only: the native clients track no replies, so `arizona_android` has no
  `push_event/3` and a `?json` client ignores the option. See "Event attributes & effects" in
  `CLAUDE.md`.
- `toggle/1`, `show/1`, `hide/1` -- element visibility via `hidden` attribute
- `add_class/2`, `remove_class/2`, `toggle_class/2` -- CSS class manipulation
- `set_attr/3`, `remove_attr/2`, `toggle_attr/2,4` -- attribute manipulation (`toggle_attr/2`
  presence toggle: add if absent, remove if present; `toggle_attr/4` flips between two values).
  Under an `az-*` name `set_attr/3` and `toggle_attr/4` also take a command (or list), written as
  the JSON array an event attribute holds; only a non-empty one proves the name to the client, a
  binary there being data and `[]` (no command, clearing the handler) proving nothing
- `dispatch_event/2` -- dispatch CustomEvent on document
- `navigate/1,2` -- SPA navigation, replaces the root view (opts: `#{replace => true}`)
- `patch/1,2` -- in-place SPA navigation, keeps the root view and re-renders it via
  `handle_update/3`
- `fetch/2` -- HTTP request via the browser `fetch()`, **no page reload** (opts: `method`, `body`,
  `headers`, `credentials`, `on_error`, `keep_alive`). The only mode that can set a real
  `Set-Cookie` (HttpOnly honored) without navigating, so it suits flows that rotate a session cookie
  while keeping form fields and showing inline validation. Hits a controller route (e.g. `{post,
  ...}`) that returns the `{"e": [...]}` effects payload via `arizona_controller:reply_effects/1`;
  those effects are applied (against the trigger element) **whatever the status, a `4xx`
  included** (so the controller can use a real status and still drive inline validation), when the
  body is sent as `application/json`. To re-render
  the **submitting** view, return an `arizona_js:push_event` in the response -- the client relays it
  over the existing WebSocket and the view re-renders via `handle_event` (no pubsub); broadcast over
  `arizona_pubsub` only to reach **other** views. `on_error` (plus an `arizona:fetch-error` DOM
  event) runs only when there is no usable effects body -- a response that is not
  `application/json`, an empty non-2xx, one a redirect took to another origin than the request was
  sent to (its effects would run as the app's own), or a network failure. The event's detail is
  `{url, status, requestId}`, `requestId` the response's
  `x-request-id` (the ID the server's log lines name; a cross-origin response gives it only when
  its cors `expose` lists it), or `{url, error, requestId}` when the request or its body failed,
  `requestId` `null` only when no response came.
  A response whose page was replaced before it landed (a navigate, or a patch the
  server degraded to a replace) applies nothing, as a full load would: no effects, no `on_error`, no
  reset; nor does one landing while a navigate's reply is still owed. A navigate the server answers
  with a full load replaces nothing until the page unloads, so a response landing after that answer
  (the load held back, or cancelled) still applies. A redirect is an `arizona_js:navigate` effect
  (`arizona_controller:reply_redirect/1`), not an HTTP 3xx. `keep_alive` (default `false`) maps to
  the browser's `fetch(url, { keepalive: true })` so a request fired just before a navigation
  completes instead of being cancelled (browser inflight-body cap ~64KB). `on_repeat` (`allow`,
  the default, `drop` or `latest`) decides what a repeat does while the previous request is in
  flight -- the same method and URL from the same holder (the form the request posts, else the
  trigger); `drop` issues none and dispatches `arizona:fetch-dropped` (`reason: 'in_flight'`)
  instead. `latest` keeps the newest: a GET/HEAD repeat aborts the older request and is issued,
  any other method's is queued (one, built as raised, a newer one replacing it) and sent once the
  request in flight got a response (any status) and its effects or `on_error` ran -- `latest`
  orders sends, not server execution, so behind a request that got none (a network failure, a
  page load cancelling it) the queued one is not sent but reported `reason: 'failed'` after its
  `on_error`, a `keep_alive` one excepted; the aborted or replaced one runs
  nothing of its answer and is reported with `reason: 'superseded'`. Every `latest` request carries
  `az-fetch-seq: <page>:<n>` (`arizona_req:fetch_seq/1`): a random id of the document and its
  rising count, ordered only within one page, a client claim the endpoint compares atomically with
  its write; `az-*` request headers are reserved, and a cross-origin endpoint's `cors/1` must list
  `~"az-fetch-seq"` in `headers`; `az-form-reset` resets
  on the 2xx of the slot's last request only; a queued request whose page was replaced (a new
  page put on screen since it was raised) is dropped with a warning and no
  `arizona:fetch-dropped`, which would reach the new page's listeners -- as is the report of a
  superseded or failed one from such a page -- while one whose turn comes as a navigate's reply is
  still owed is sent (the page may stay: a full-load answer held back or cancelled), its response
  judged as any is; a queued `keep_alive` one is sent anyway (at `pagehide` too), beside the one it
  waited for.
  The queue is per holder node, so a form a non-resync re-render replaces sends beside the old
  one's request (`az-fetch-seq` orders them), and a 2xx landing between the user leaving and the
  unload still sends the queued request, which the unload then cancels (use `keep_alive`).
  The holder carries `az-busy` while a request it holds is in flight or queued, under any policy
  (and while a `push_event` it holds under `drop` awaits its reply); a reconnect resync moves the
  request, any request queued behind it, and a pending `az-form-reset`, onto the node that
  replaces its holder. See "HTTP fetch" in `CLAUDE.md`.
- `transition/1,2` -- wrap a command (or list) so its DOM change animates in a view
  transition (opts: `#{types => [binary()]}`); see "View transitions" below
- `focus/1`, `blur/1` -- focus management
- `reset_form/1` -- reset (clear typed fields on) every form matching the selector, imperatively
  (unlike `az-form-reset`, which fires only on a successful submit/fetch); a non-form match is a
  safe no-op
- `select/1` -- select (highlight) the first matching `<input>`/`<textarea>`'s text
  (`HTMLInputElement.select`); a non-input match is a safe no-op
- `copy_to_clipboard/1` -- copy the first match's `value` (an `input`, `textarea`, `select` or
  `output`, or a custom element's string `value`) or else its `textContent` to the
  clipboard (`navigator.clipboard.writeText`); needs a secure context + user gesture, so it is an
  **event command only** (not a handler effect); a missing/blocked clipboard is a safe no-op
- `show_modal/1`, `close_modal/1` -- open the first matching `<dialog>` as a true modal
  (`showModal`, top layer + `::backdrop` + ESC-to-close, unlike the `open` attribute) / close it
  (`close`); a non-dialog match is a safe no-op
- `scroll_to/1,2` -- scroll element into view, smoothly by default; `scrollIntoView` opts merge onto
  that default (`#{block => <<"center">>}` stays smooth, `#{behavior => <<"auto">>}` jumps)
- `set_title/1` -- set document title
- `reload/0` -- reload page
- `encode/1` -- encode single cmd or list of cmds to HTML-safe JSON binary (called by the `?html`
  attribute renderer)

**Native-shell (OS) commands (`arizona_os`).** When the app runs inside a native shell
(Tauri/Electron/...), `arizona_os` builds OS-capability commands -- all through one generic op
`?EFFECT_OS` carrying a capability **name** plus args (the shell owns the vocabulary; new
capabilities are new names, not new op codes): `set_title/1`, `focus/0`, `minimize/0`,
`maximize/0,1`, `fullscreen/1`, `notify/1,2`, `capture_protection/1`, `command/1,2`. Negotiated via
the `_az_caps` connect param and read server-side with `?capability(Name)`; a safe no-op in a
plain browser. See [os.md](os.md).

**Selector targeting:** the broadcast commands (`toggle`/`show`/`hide`, the `*_class` and
`*_attr` ops, `reset_form`) act on **all** elements matching the selector;
`focus`/`blur`/`scroll_to`/`select`/`copy_to_clipboard`/`show_modal`/`close_modal`
act on the **first** match. A selector built from user data can match more than intended: see
[Values from users](#values-from-users).

**Payload auto-collection** (`push_event`): When `push_event` fires on an element, the client
auto-collects a base payload from the element and event context, then merges explicit payload on
top:

- **Drop events** → `{data_transfer: "dragged-key", drop_index: N}` -- drag data from `dataTransfer`
  and the position, among the `az-drop` container's `[az-key]` children, of the child the drop
  landed in; `-1` when it landed on the container itself (an empty column, the gap after the last
  item). The whole container is the drop zone, so an empty one accepts a drop. Only an **item drag**
  is claimed -- one whose `dragstart` began on an `[az-key]` element in the page: any other drag (text
  or a file dropped onto an input in the container's header, onto its blank space, or anywhere outside
  a container) is the browser's own, and `dragover`/`drop` are left uncancelled
- **Forms** → `new FormData(form, submitter)` as a map -- all form field values keyed by
  `name`; when the form was submitted by a named submit button, that button's `name`/`value` is
  included too (the native `FormData` submitter arg), so a form with two submit buttons reports
  which one fired. A non-submit trigger (a plain `az-click` button) has no submitter, so it never
  drags the enclosing form's fields along -- gathering is a property of submitting the form (the
  **Other** case below stays `{}`). A repeated name is a list. Three kinds of field are lists by
  their markup, whatever is selected -- `["a"]` for one value and `[]` for none, never a bare string
  or a missing key, so a handler matches one shape: a `<select multiple>`, a checkbox **group** (more
  than one checkbox sharing a name), and any field whose name ends in `[]`. The `[]` suffix is the one
  to use for a group whose rendered size comes from data: a group that can render a **single** box
  has no second box to mark it as a group, so `name="tags"` would send a string with one tag and a
  list with two, while `name="tags[]"` always sends a list. The key keeps its brackets (`"tags[]"`),
  exactly as a native form POST or a `fetch` body sends it (the server's query-string parser keeps
  keys verbatim). A lone checkbox without the suffix stays a single field (its value when checked,
  absent when not), and a disabled field is left out as the browser leaves it out of a native
  submit. **Behaviour change:** a checkbox group or multiple select with one value used to arrive as
  a bare string, and with none as a missing key; a handler matching those shapes must now match a list
- **Inputs/selects/textareas** → `{value: el.value}` -- current input value; a checkbox/radio adds
  `checked`, and a `<select multiple>` sends `value` as the list of selected values
- **Other** → `{}` -- empty

This means `az-keydown` or `az-focusout` on an input automatically includes `{value: "typed text"}`,
and `az-drop` automatically includes `{data_transfer, drop_index}`. No special attributes needed.

**Op codes** defined in `include/arizona_effect.hrl` -- integer constants shared with the client JS
runtime. Same codes for both template commands and server effects.

**Key filtering** via `on_key/2` -- wraps a command so it only executes when the pressed key
matches:

```erlang
%% Atom -- literal match
{az_keydown, arizona_js:on_key(enter, arizona_js:push_event(~"submit"))}
%% List -- match any
{az_keydown, arizona_js:on_key([enter, escape], arizona_js:push_event(~"close"))}
%% Binary -- regex pattern
{az_keydown, arizona_js:on_key(~"^[a-z0-9]$", arizona_js:push_event(~"type"))}
```

## View transitions

A view transition wraps **any** DOM change in `document.startViewTransition`; it is not tied to
navigation. The API is mostly CSS -- the framework only *starts* the transition. Requested
per-trigger (no global switch) by `arizona_js:transition(Cmd[, Opts])` (wraps the command whose
DOM change should animate, like `on_key/2`; `Cmd` is one command or a list) or the `az_transition`
attribute on any triggering element (link or `az_click`/...; bare = cross-fade,
`{az_transition, ~"slide back"}` = space-separated `types`).

The client picks sync vs async from the wrapped command:

- **Sync effect** (`toggle`/`add_class`/...): wrapped in place immediately.
- **`navigate`**: the page swap is a future `OP_REPLACE` (op 8); the intent is held in
  `_pendingTransition` (`kind: 'replace'`) and the worker message handler wraps that batch (a stray
  text/attr tick is ignored).
- **`push_event`**: the resulting diff is a future message; `_pendingTransition` (`kind: 'any'`)
  wraps the first response batch and is then consumed either way (a no-diff event can't dangle onto
  a later one). A concurrent server push (e.g. a timer) could race; navigation and sync effects are
  race-free. (Same-message server diffs still can't be wrapped -- the client applies ops before
  effects -- so a handler-returned `transition` pairs with `navigate`/`push_event`.)

Wrapping a mix of sync and async commands animates the async result; sync siblings apply
immediately. The wrap is applied at the **worker message handler**, so a message's ops and effects
animate together, in order. By default the whole root cross-fades; a `view-transition-name` on an
element scopes/morphs just it (and must be unique among rendered elements or the browser skips it).

Guards: no-op (instant swap) when `startViewTransition` is absent or `prefers-reduced-motion`;
`types` use the object-form call only when `:active-view-transition-type()` is supported.
Back/forward is per edge: a transitioned nav stamps both ends of the edge it creates (the outgoing
entry's `_azTransitionNext`, the new entry's `_azTransitionPrev`), every SPA entry records its
position (`_azIdx`), and popstate replays the transition of the edge it crossed -- so traversing that
edge animates in either direction, and Back over a plain edge into an entry that was reached by a
transition does not. Cross-document (real `<a href>`) navigations animate via the user's
`@view-transition { navigation: auto; }` CSS with no framework code. All styling
(`view-transition-name`, `::view-transition-*`, `:active-view-transition-type`) is user CSS. See
`.claude/rules/js.md` for the client surface.

## Server-owned controls -- `az-ctl`

A form control's `value`/`checked`/`selected` attribute (and a `<textarea>`'s content) is only
its **default**: once the user edits the control, the browser's dirty flags detach what it
shows (the `.value`/`.checked`/`.selected` property) from the attribute. A handler that
refuses an edit (`qty` stays `5` when the user types `999`) or normalises it (`"abc "` stored
as `"abc"`) leaves the binding unchanged, so the diff sends no op and the field would keep
the user's text forever.

**Compile time.** The optional `c:arizona_renderer:controlled/3` callback names the parts that
are such defaults; `arizona_html` answers `true` for `value` on `input`/`select`,
`checked` on `input`, `selected` on `option` (the one the transform derives from a select's
`value` included) and `textarea` content. An element holding a **diffable** dynamic for one
of them gets the static attribute `az-ctl` (via `attr/2`), after the author's attributes and
the implied ones, naming the parts it renders (`az-ctl="value checked"`): the client syncs
only those, so a checkbox whose rendered part is only its `value` keeps its checkedness. A
`?local` (the client's own), an az-nodiff subtree (never updated) and a backend without the
callback (`?json`, `?terminal`) emit nothing. The callback takes the content context the element
sits in, and `arizona_html` marks only an element in HTML content: an SVG `textArea` (foreign
content) is no form control. `az-ctl` is
reserved (`reserved_attr`), like `az`, `az-local` and `az-busy`.

**Client.** The guarantee: *once the server has answered an event that carried a control's
value, and the user has not changed the control since, the control shows what the server
rendered.* A `push_event` raised on a marked control (a radio with its marked group) or on a
form (its marked controls) snapshots what each sends and tags its frame with a reply ref;
while it is in flight a server write to the control reaches the attribute only, and when the
reply has been applied each control still showing its snapshot is synced to its default.
Each control follows its latest event, so an earlier reply never puts back what was typed
after it. A control the user has edited and not yet sent (focused, or its event still
debounced) is held the same way, so a server push does not replace what they type; when
focus moves elsewhere in the page with nothing pending, a write held meanwhile wins (the
server changed what was being edited), and with none the edit is kept for the event that
sends it -- also when the user typed past an edit still in flight, where only a frame
answering that edit counts as its reply and any other write is a push. A `<textarea>`
content update follows the same rules as a value write. A property is never written
mid-IME-composition. Mechanism and limits in
`.claude/rules/js.md`.

Any event carrying a form's marked fields follows the same rule, an `az-change` validator as
much as an `az-submit`: a field the handler does not store back reverts to what the server
rendered (a login form whose error path drops the typed email empties it -- store it). Only
server-applied writes (a frame's ops and effects) are held; a command the user's own event
runs writes through. To tell a reply's echo from a push, the socket ships the pushes it
drains ahead of an event/patch reply as their own frame, and answers the ref of a frame it
cannot decode.

**A page loaded again.** Browsers put back what the controls of a page showed when they load it
again: all of them on a Back, Firefox on a reload too. The view behind it is a new one, so a
restored checkbox would disagree with it, and its next click would ask for the opposite of what it
shows. When the page connects, a marked checkbox, radio or select that is in no form therefore
shows what the server rendered. Text fields and everything in a form keep what the browser put
back, as a draft. A choice the user makes after the client started is kept too; one made before
that, while the page was still loading, cannot be told from one the browser put back, and is reset.

## Client-owned slots -- `?local`

A `?local(Key, Init)` slot is **static to the server, dynamic to the client**: the server
renders `Init` once at SSR and marks the slot `diff => false` so it is never patched; the
browser owns the value (keyed by `Key`) and mutates it locally with **no WebSocket
round-trip**. For UI-only state (dialog open/close, tabs, toggles) the server doesn't need.

Authoring (`?local` = `arizona_template:local/2`, also `az:local/2`):

```erlang
{'span', [], [?local(~"title", ~"Hello")]}                 %% content
{'dialog', [{open, ?local(~"modal_open", false)}], [...]}  %% boolean attribute
{'div', [{'data-active', ?local(~"tab", ~"home")}], [...]} %% valued attribute (CSS-driven tabs)
{'p', [], [~"Name: ", ?local(~"first", ~"Ada"), ~" ", ?local(~"last", ~"Lovelace")]} %% many content slots + static text
{'a', [{href, [~"/u/", ?local(~"id", ~"1"), ~"/edit"]}], [...]} %% interpolated attribute (static + one local)
```

Compile-time constraints: `Key` must be a literal binary or atom (an atom normalizes to a
binary); a key can't bind both content and an attribute on one element; not allowed in
`?json` templates. Under `az-nodiff` only the element holding a content `?local` gets an `az`
and that slot's marker; a layout's local sits outside every view, so `set_all` reaches it.
A content `?local` does **not** have to be the sole child -- an element can hold several
content slots, freely mixed with static text and other dynamic children. An attribute value
may also **interpolate** one `?local` with static text around it (the statics become a
prefix/suffix); two `?local` in one attribute, or a `?local` mixed with a server-owned
dynamic there, are compile errors (`local_attr_multiple` / `local_attr_mixed`). A literal
`?raw` of literal text is static and may be an affix part. Its argument means what it means
anywhere else, a runtime value whose bytes Erlang builds (an integer segment a byte, a bare
`<<"...">>` Latin-1), so the transform builds those bytes, as the render would, and refuses
bytes that are not UTF-8 with `local_attr_raw_not_utf8` at the raw (the affix is text the
client composes with). It builds them itself and never evaluates the literal, so a size never
reaches the allocator: each segment is a literal integer, character or string (a sign
allowed), unsized, `:8` or `/utf8`, or a literal binary spliced as `/binary`. Any other size,
unit, type or operator expression of constants is `local_attr_raw_layout`, a `/utf8` segment
naming no character is `local_attr_raw_not_code_point`, and a part read at runtime stays
`local_attr_mixed`. It folds valid bytes to the
text their markup reads as on its own (the backend's `markup_text/2`, in `attribute`) and
treats that as static text, which the page holds exactly once escaped (HTML writes a CR
as `&#13;`, see "Output is UTF-8"). Every affix is the text the page reads back
(`markup_text/2` of the escaped part), so a static NUL, which no attribute can hold, is
the U+FFFD the page shows.
Spliced verbatim, the value beside it could complete an open reference in it (`&amp`
before `1` reads `&amp1`) or a `"` could end the attribute, and the page would stop
holding the affix the client composes with on `set` and strips on `get`. A select's
value is read as the page holds one: its parts joined as exact text, a NUL as U+FFFD, so
a CR ending one part and a LF starting the next stay a CR and a LF (each part alone
under `multiple`).
A raw of a computed value is still `local_attr_mixed`: the affixes ride on the static
descriptor and the slot never diffs, so a server-side change could never reach the
attribute the client owns. Interpolation is for
**string-valued** attributes (`class`, `style`, `href`, `data-*`, `value`); a boolean
attribute must use a **whole-value** `?local` (`{disabled, ?local(~"d", false)}`, which
renders `false` → absent / `true` → bare) -- an interpolated value always renders
`name="value"`, so an interpolated boolean would be `disabled="false"`, i.e. still present.

Mechanism: `arizona_template:local/2` returns `#{diff => false, az_local => Key, v => Init}`
(attributes add `target => {attr, Name}`). `eval` preserves it; `arizona_diff` skips it via
its per-dynamic `az_local` clauses (never re-evaluated, never patched); `arizona_render`
unwraps it. Each content slot is an individually comment-marked text node
(`<!--az:X-->Init<!--/az-->`), exactly like any dynamic text child. The parse transform
bakes a self-describing `az-local` descriptor attribute (escaped JSON
`{c: {slotIdx: key}, a: {attrName: key}, ap: {attrName: [prefix, suffix]}}`) onto the element
-- `c` maps each content slot's dynamic-slot index to its key, `a` maps each attribute name to
its key, and `ap` (present only for interpolated attributes) carries the
static prefix/suffix. The client scans `[az-local]` live (no persistent index): for a content
slot it reconstructs the marker `az` from the element's runtime `az` + the slot index
(mirroring `arizona_html:content_slot_az/2`); for an interpolated attribute it recomposes
`prefix ++ value ++ suffix` on set and strips them on read (from the live property for a
control's `value` -- what the user typed or picked -- and `null` when it no longer carries
them). An interpolated attribute's composed initial value is baked into the bind-map's `v`
(`[Prefix, to_bin(Init), Suffix]`), so SSR render and diff-skip reuse the whole-value attribute
path unchanged.

A `?local` `value` on a `<select>` is the one place the rendered attribute is not the local's
text as written: the transform rewrites it to one whole local whose init is
`arizona_template:chooser_value/3` of the value it stands for, so under `multiple` it renders
the JSON array of picks like any kept select value. A local in a list with static parts stands
for what any select value's list does: without `multiple` the one composed text, under it a
pick per static part with the local's own picks in its place
(`arizona_template:local_choice/5`, deciding at render when `multiple` is a runtime value).
The descriptor is built from the attributes as written; for a select value its `ap` entry
holds the static parts as lists (`[[Before...], [After...]]`), so the client can rebuild the
array around the picks a `set` gives the local (a list is the picks, `false`/`null` none,
anything else one), or join them as affixes without `multiple`. `get` reads the live
selection: under `multiple` the selected values but those a static part names, else the
selected value with the affixes stripped. A runtime `multiple` the server flips changes what
the value means and nothing re-renders the local, so the client's `multiple` write carries it:
it reads the local's value as the select held it and writes it back in the new form (the parts
around it becoming picks, or affixes again), a single select keeping the last of several picks
as the browser does.

The options under such a select are marked from the initial by the page alone: their
`selected`, decided at compile time or not, compiles as a browser-owned slot (the `az_local`
map a `?local` attribute is, never re-evaluated or patched) flagged `ssr_only`, which the SSR
render renders and every live render (`render_dyn/2`, the wire payloads of `render_fp_val/2`)
renders empty. The selection is the client's: a server change of a binding the initial reads
must not move it, neither by a `selected` op nor by an option it inserts marked, which in a
single select would take the user's pick. The client marks an inserted option from the value
it owns (`applyChoosers` after the batch).

Updating (event attributes / handler effects via `arizona_js`; never sent to the server --
op `?EFFECT_SET_LOCAL`):

| Builder                              | Scope                                     |
| ------------------------------------ | ----------------------------------------- |
| `arizona_js:set(Key, Value)`         | closest view of the trigger (markup-only) |
| `arizona_js:set(ViewId, Key, Value)` | a named view                              |
| `arizona_js:set_all(Key, Value)`     | every view (document-wide)                |

As a **handler effect** (returned from `handle_event`/`handle_info`), use `set/3` or
`set_all/2`: the closest-view `set/2` resolves against the trigger element, which a handler
effect runs without (`applyEffects` dispatches against `<html>`), so it is a no-op there.

Client JS API: `arizona.set(viewId, key, value)`, `arizona.setAll(key, value)`,
`arizona.get(key)` / `arizona.get(viewId, key)`. Content writes are **text-only** (a `<` in
a value renders as text, never HTML -- no injection); attribute writes reuse
`setAttribute`/`removeAttribute` (with `value`/`checked` property sync): boolean `true` =>
present, `false` => absent.

Caveats (by design):

- **Wholesale re-render resets it.** A `?local` value survives normal per-slot diffs, but an
  enclosing subtree re-rendered as a unit (an `OP_TEXT` replacing a whole slot, `OP_REPLACE`, an
  `?each` item swap, a conditional template switch) recreates the slot at its SSR initial -- unless
  it sits inside an az-nodiff element that is kept.
- **Inside `?each`, items share the slot key.** `?local` keys are compile-time literals (you
  can't build `?local(<<"open_", Id/binary>>, ...)` -- that errors `local_key_not_literal`), so
  every item rendered from the same template carries the **same** key and `set`/`set_all`
  updates all of them at once. `?local` therefore can't hold per-item independent client state
  in a list/stream -- use server state for that. (An item reorder/remove is also a wholesale
  re-render that resets that item's slot.)
- **Under an `az-*` name it must start as a command.** Only the initial value proves the name,
  at compile time: `{az_click, ?local(~"act", arizona_js:push_event(~"go"))}` proves `click`,
  `{az_click, ?local(~"act", ~"")}` proves nothing, and no later `set` does, even of a command
  array -- a `?local` value is client-side data.
- **Forced reconnect resets it.** A non-1000 socket close fresh-mounts the view.
- **Server never reads the value.** To use it server-side, read it client-side
  (`arizona.get`) and include it in a `push_event` payload -- auto-collection ignores `[az-local]`.
- **No JS = frozen at initial**; `get` returns strings (no type preservation).
- **`az-hook` `updated()` fires on a client `set`.** A bound element carrying an `az-hook`
  sees `updated()` for changes the server never observed -- treat that hook's state as
  client-local too.
- **Accessibility is the author's job.** Driving a presentational attribute (`open`,
  `data-active`) does not touch ARIA. A native `<dialog open>` is announced for free, but the
  CSS-tabs pattern above sets no `aria-selected` -- and since `?local` writes a literal value
  (no expressions), per-element ARIA that depends on the slot needs one boolean slot per
  element or server-tracked state.
- **Dangerous attributes are the author's responsibility.** Content writes are always text
  (never HTML), but binding `href`/`style`/an `on*` handler to author-supplied data is on you
  -- only the attribute *name* is fixed at compile time, the value is not escaped.

## API -- `arizona_roadrunner_router.erl`

Roadrunner route compilation. A `{reload, ...}` entry adds the dev-mode SSE endpoint, and a
build-opts variant supports hot-reload-safe rebuilds.

- `compile_routes/3` -- build the map-shape roadrunner dispatch from route specs and store it
  under the listener-scoped `{arizona_roadrunner_dispatch, Name}` persistent term (the key
  `resolve_route/3` reads); threads build-time opts (e.g. `compress => false`) for replay
  across hot reloads
- `routes/1,2` -- expand specs into roadrunner's map-shape route entries without compiling
  (used by the listener boot path)

**Route types**:

- `{live, Path, Handler, Opts}` -- live route, GET/HEAD-only (`Opts` may contain
  `layouts => [{Mod, Fun}]` and `bindings => map()`)
- `{ws, Path, Opts}` -- WebSocket endpoint
- `{asset, Path, {priv_dir, App, SubDir}}` -- static asset from priv (served via zero-copy
  sendfile by roadrunner's built-in `roadrunner_static`)
- `{asset, Path, {dir, Dir}}` -- static asset from absolute directory
- Either asset form is GET/HEAD-only (`roadrunner_static` serves the file whatever the method,
  so any other verb gets `405` + `Allow` from the router); a `cors/1` transform on it also lets
  `OPTIONS` through so the preflight reaches the transform.
- Either asset form compiles to `Path/*path`, so the catch-all is generated and never appears
  in the route list. Matching is first-match-wins in list order, so a shorter asset path listed
  ahead of a longer one it prefixes swallows it -- order the longer prefix first.
- `{Verb, Path, Handler, Opts}` (`Verb` = `get`/`post`/`put`/`patch`/`delete`/`head`/`options`) --
  single-verb controller; `{match, Spec, Path, Handler, Opts}` covers multi/custom/any-method
  (`Spec` = a verb, a list of verbs, a custom uppercase binary like `~"PROPFIND"`, or `'*'`). Behind
  the Arizona middleware pipeline (CSRF `check_origin` on by default); `Opts` is `controller_opts()`
  carrying `state`/`action`/`middlewares`/`check_origin`. Dispatches through
  `arizona_controller:dispatch/3`, which calls `Handler:Action/2` (the `action` option, default
  `handle`). A wrong-verb request gets `405` + `Allow` from the adapter's router before any
  middleware, and two routes may share a path with disjoint verbs for REST-style dispatch. (Declare
  mutations non-GET: a state-changing GET is CSRF-able regardless -- a cross-site GET nav carries a
  `SameSite=Lax` cookie but no `Origin`.)
- `{reload, Path, Opts}` -- dev SSE reload endpoint (`arizona_reload_controller`, served as a
  controller `loop` reply by any adapter that supports the `reload` capability)

These are the shapes core defines (`arizona_route:route()`). An adapter may serve route shapes of
its own beside them, for a feature its server has and Arizona does not define; its own
documentation describes them. Core and every other adapter refuse such a shape as `unknown_route`
at boot (see [adapters.md](adapters.md#routing)).

## API -- `arizona_stream.erl`

Pure stream data structure -- create, mutate, and query streams. The `#stream{}` record is defined
in `src/arizona.hrl`. All rendering/diffing of streams stays in
`arizona_eval.erl`/`arizona_diff.erl`.

- `new/1,2,3` -- create a stream with key function, optional initial items, and optional opts
  (`#{limit => pos_integer() | infinity, on_limit => halt | drop}`; see "Limit modes" below)
- `insert/2,3` -- insert item (append or at position)
- `delete/2` -- delete item by key
- `update/3` -- update item by key
- `move/3` -- move item to new position (emits `{move, Key, AfterKey}` pending op)
- `sort/2` -- sort by comparator function (emits `reorder` pending op)
- `reset/1,2` -- clear stream or replace with new items (emits `reset` pending op)
- `to_list/1` -- return items in order
- `get/2` -- look up item by key (crashes if key not found)
- `get/3` -- look up item by key with default value
- `get_lazy/3` -- look up item by key, calls `Fun()` only if key is missing
- `clear_stream_pending/2` -- clear pending ops for stream keys in bindings
- `stream_keys/1` -- scan bindings for stream keys
- `pending_ops/1` -- the queued ops, oldest first (stamps stripped)
- `drain_mark/1` -- the mark a drain records in its snapshot: the stamp of the last queued op, or
  `none` when the queue is empty
- `undrained_ops/2` -- the ops a drain holding that mark has not consumed yet

### Keys must be unique once rendered

An item is addressed on the wire and in the DOM by its key's **text**
(`arizona_template:to_bin/1`): the key field of `OP_INSERT`/`OP_REMOVE`/`OP_MOVE`/`OP_ITEM_PATCH`
and the item's `az-key`. So keys that are distinct terms but render alike -- `1` and `~"1"`, `a`
and `~"a"` -- are two items to the stream and one address to the client, and an op meant for one
patches the other. Give a stream keys of one type.

### Drain marks

Each queued op carries a globally unique, monotonic stamp (`{Seq, Op}` inside `pending`). A drain
records `drain_mark/1` on its snapshot (`drained` key) and the next drain of the same slot calls
`undrained_ops/2` to resume just past it, so a queue that is re-drained emits only the new ops
instead of replaying its history.

This matters because the queue is drained by the differ but cleared by the live process, which only
reaches streams held as **top-level** bindings. A stream nested inside another value -- a field of a
parent stream's item, or a stream inside a map binding -- is never cleared, so every re-eval of the
enclosing slot re-drains it.

The resume **locates** the stamp rather than counting positions off the head. A stream is an
immutable value and can have several divergent successors (a view that keeps a pristine stream and
re-derives the rendered one per event), and position counting cannot tell such siblings apart --
it would drop a sibling's genuine ops. A stamp the queue does not contain (a fork, `reset/1,2`,
`clear_stream_pending/2`, a rebuilt or rolled-back stream) falls back to a full drain, which never
skips. The search runs backwards from the newest op and stops at the mark, or the moment it drops
below it, so it costs O(ops added this cycle) rather than O(queue length).

That guard sits at one call site, so the other two ways into `diff_stream/4` -- the dep-aware walk
(`diff_each/9`, which `diff/4` uses, i.e. production) and the stream-inside-a-stream-item walk
(`diff_item_dynamics_v/3`) -- reached the drain straight and dropped the change: on identical
input `diff/3` emitted the removals and `diff/4` emitted nothing. `diff_stream/4` now reconciles
an empty drain itself (`drainable_ops/3` substitutes a `{reset, #{}}`), so every entry point
agrees. The two mechanisms are complementary rather than redundant: `stream_relist/7` diffs
against the state the enclosing walk already evaluated, which `diff_each/9` does not have.

**What a full drain assumes -- and the genesis reset that keeps it true.** A drain replays a log
against what the client actually holds, so a full drain is correct only when the queue's own
starting point IS that state. It is for the flow the fallback was written for: the live process
clears a top-level binding's queue right after each drain, so the queue restarts exactly where the
client is. A **constructed** stream is the case where it is not -- `new/1,2,3` starts from an empty
collection, so queueing its items as pending INSERTS described the delta from empty. Bind such a
stream over a slot that already holds one (rather than mutating the stream that is there) and
those inserts were all the differ had: keys the new stream dropped were never mentioned, and keys
present in both were skipped as replays, so a shrink, a reorder and an in-place content change
each diffed to NOTHING and the stale list stayed on screen with no self-heal. The constructors
therefore open the queue with a **genesis reset** (`reset`) -- the op that already means
"reconcile the client to my current state" -- which makes the log truthful for any consumer.
It costs the incremental path nothing: a resume that finds its mark skips past it, and replaying
it in a re-drain is idempotent.

**A log that reorders drains as one reconcile.** The drain replays ops one at a time against
what the client holds, and the one thing it cannot always follow op by op is order: a `reorder`
(`sort/2`) carries no order of its own, so the only order the drain can see is the final one,
not the one the client has reached by that point. A positional op after it was placed against an
order the client did not hold yet, and a second sort then found the client "already" in the
final order and moved nothing. So a drained log holding a `reorder` or a
`reset` is replaced by one reset (`drainable_ops/3`): remove what left, patch what stayed, move
the stayers into order, then insert each arrival at its final index. A log of sorts alone needs
no item walk and drains as one `reorder` from the client's order to the final window instead.
A `move` and a positional insert are different: each is placed by where it sits in the source
when it is queued (`move/3` records the key it lands after, `insert/3` an index), so on an
unlimited stream, whose client holds the whole source in order at every step, they replay op
by op exactly. On a limited stream hidden keys count toward that placement but are not on the
page, so there they take the reset too. An unlimited stream takes it for the same reason
when a positional insert or a move was queued while a key the event inserts and deletes again
was in the source: the drain never sends that key, so an index that counted it lands one slot
off and a move anchored on it lands at the tail. An append, or a positional op queued after
the delete, counts no such key and stays op by op. A log of appends, deletes and updates keeps the
op-by-op drain, and a `move/3` to the position a key already holds queues nothing. The
invariant, checked by a randomized model test in `arizona_stream_SUITE`: after a frame's ops the
client shows exactly an SSR of the stream's final state.

**A reset measures kept items against the snapshot, not against the pre-reset source.** The
`reset` op carries no items. The drain re-renders a kept item only where its fields differ from
the item the client's DOM was rendered from, which is the `source` the stream's snapshot keeps
(every stream snapshot does, the post-drain one included). The source as it stood just before
`reset/1,2` is not that item whenever the same event touched it first: `reset/2` rebuilds the
queue, so an earlier `update/3` is gone by the drain, and measuring from the updated item found
nothing to ship.

**Each key renders once per drain, from its final item.** One event can queue several ops for a
key -- an insert then an update, two updates, an insert, a delete and an insert again -- and
rendering the item once per op ran every `?stateful` child in it once per op as well, each time
against the views from before the diff: a second render mounted a second instance (the first was
never unmounted) or ran `handle_update/3` again from the pre-event state. So the op-by-op drain
renders an item from the stream's final source (which is already the post-op state) the first
time an op needs it, and a later op for that key reuses that render: an update of a key the drain
already rendered has nothing left to patch, and a re-insert ships the same render again. The client
still receives every op the log implies, in log order, so positional ops placed against the
intermediate order keep their meaning. An update re-renders against the item the client's DOM was
rendered from (the snapshot's `source`, as for a reset), so the skipped dynamics are those that
every update of the key in the event left alone; the queued `{update, Key, Item}` op therefore
carries no changed-field set of its own.

The queue of an unclearable nested stream still grows, one retained op term per mutation. Keep a
stream that mutates over a long-lived session as a top-level binding.

### Limit modes -- `limit` + `on_limit`

`limit` is a **visible window**, not a hard cap: items past it stay in the source, invisible.
`on_limit` decides only what happens to the *source* when a full stream is appended to:

- `infinity` (the default) -- no cap, every item visible.
- `{Limit, halt}` (`on_limit => halt`, the default when `limit` is set) -- once `Limit` items are
  present, further items are kept in `items` but stay outside the window.
- `{Limit, drop}` -- a bounded tail -f buffer. An **append** (`insert/2`, or the `update/3` upsert
  of a missing key) to a full stream evicts the oldest (front-of-order) item from the source, so
  the window slides onto the new tail. **Only appends evict**: "oldest" is well-defined only for
  the append flow, so a positional `insert/3` (a window position, not an age) and pre-population
  (`new/3`, `reset/2`, which set the whole order at once) keep `halt` semantics. An append to an
  overfull `drop` stream evicts down to the limit, so it converges to `size =< Limit`. Each
  eviction queues a `{delete, Key}`, so a key evicted and re-appended in one event reaches the
  client as a removal and a fresh insert rather than as a replay of a key it already shows.

**Window reconciliation is shared by both modes** (`apply_limit/6` in `arizona_diff`). By the time
the diff runs, `order` already reflects the halt/drop retention decision, so reconciliation is
purely: remove the DOM items that fell out of the window, and insert the newly-visible ones **at
their ordered position**. Positional back-fill is what lets a delete slide the next hidden item into
the freed slot and a sort bring a hidden item into view at the right spot (appending at `-1` only
happened to be right when the new item was last in the window). `window_unchanged/4` is the
allocation-light fast path: when the new window equals the pre-frame one element-wise and the
snapshot holds exactly those keys, the whole remove/back-fill pass is skipped -- the common case of
a content update to an already-visible item.

## API -- `arizona_watcher.erl`

Behaviour for the file-system watcher behind the dev reloader. Core ships no implementation, so the
file-system dependency stays out of every build that does not reload code; `arizona_watcher_fs` (a
separate package on the `fs` library) is the reference one, added to a dev-only rebar3 profile and
named in the `reloader` env:

```erlang
%% rebar.config
{profiles, [{dev, [{deps, [arizona_watcher_fs]}]}]}.

%% config/dev.config
{arizona, [
    {reloader, #{
        enabled => true,
        watcher => arizona_watcher_fs,
        rules => [
            #{directory => "src", patterns => [".*\\.erl$"],
              callback => fun arizona_reloader:reload_erl/1},
            #{directory => "priv/static", patterns => [".*\\.css$"],
              callback => fun arizona_reloader:reload_css/1}
        ]
    }}
]}.
```

`watcher` is a module or `{Module, Opts}` (an `Opts` map handed to `init/2`). An implementation is a
callback module run inside the rule process, not a process of its own:

- `init(Dir, Opts) -> {ok, State} | {error, Reason}` -- start watching the absolute `Dir`,
  delivering events to the calling process
- `handle_info(Info, State) -> {ok, Paths, State} | {stop, Reason, State}` -- translate one
  message into the paths whose content changed (created, modified, deleted, renamed into the
  directory); `[]` for anything else, including a directory rename or a file moved out. `stop`
  reports a dead watch: the rule stops with `Reason` and is restarted
- `terminate(State) -> ok` (optional) -- release what the watch holds; runs on every stop,
  supervisor shutdown included (the rule traps exits), within the 5 s shutdown timeout

The rule traps exits, so a process the implementation links to it that exits abnormally stops the
rule with that reason. Rules with no `watcher`, a watcher not on the code path (its package is not
a dependency of the running profile), or a rule without `directory` fail the boot with a formatted
error naming the fix. An `enabled` env with no rules needs no watcher (code still reloads through
the dev MCP `reload` tool).

## API -- `arizona_reloader_rule.erl`

One process per reloader rule, from `child_specs/1`, under `arizona_reloader_sup`. That supervisor
is a `temporary` child of `arizona_sup`, so a watch that keeps crashing exhausts the reloader's
restart intensity (5 in 10 s) and stops hot reload, not the application.

- `start_link(Dir, Opts)` -- starts a linked gen_server that runs `Opts`' `watcher` on `Dir`.
  Options: `watcher` (required), `patterns` (list of regex strings, default `[".*"]`), `callback`
  (fun receiving the list of changed file paths), `debounce` (ms, default 100). On debounce fire:
  calls the callback, then broadcasts `{arizona_watcher, Dir, Files}` (`Dir` the rule's absolute
  directory) via `arizona_pubsub` on channel `arizona_watcher`
- `child_specs(Reloader)` -- the rule processes for a `reloader` env map, validating its `watcher`

## API -- `arizona_pubsub.erl`

PubSub for cross-view communication. Thin wrapper around `pg` with scope `arizona_pubsub`. Channels
are arbitrary terms. Messages are raw data (no wrapper tuple).

- `subscribe(Channel, Pid)` -- subscribe `Pid` to `Channel`; `ok`, or `{error, already_joined}`
  when `Pid` is already subscribed. The membership check and the join are not atomic, so concurrent
  subscribes of the same pid from different processes can both return `ok` and join it twice (see
  the moduledoc); `?subscribe(Topic)` subscribes the calling live process itself, which cannot race
  itself, so through the macro a topic is joined once. Every view in a live process shares its pid
  and therefore its membership: a second view subscribing the same topic gets
  `{error, already_joined}` (so do not match the result against `ok`), and one view's
  `?unsubscribe` removes the subscription for all of them. In `mount/1` guard it with `?connected`:
  that callback runs for the HTTP answer too, in the process of the request. A subscription made
  there, or by a controller's action, ends with the answer (a `{loop, ...}` reply keeps its own)
- `unsubscribe(Channel, Pid)` -- remove `Pid` from `Channel`; `ok`, or `{error, not_joined}` when
  `Pid` was not subscribed
- `broadcast(Channel, Data)` -- send `Data` to all subscribers via `Pid ! Data`
- `broadcast_from(From, Channel, Data)` -- same but excludes `From` pid
- `subscribers(Channel)` -- return list of subscriber pids

## API -- `arizona_live.erl`

Simplified gen_server wrapper:

- `start_link/4` -- start with handler module, initial bindings, transport PID, and `on_mount`
  hook list. The transport PID receives `{arizona_push, ...}` updates; pass `undefined` for a
  standalone (non-pushing) process. The live process is transport-agnostic and takes no request
- `start_link/5` -- as `/4` plus the connection context the transport knows,
  `#{capabilities => map(), reconnect => boolean(), push_barrier => boolean(), on_event =>
  on_event()}` -- the first two are what `capability/1`, `capabilities/0`, and `reconnected/0` read,
  the last the route's [event hooks](#event-hooks). `/5` is the **browser
  WebSocket** path (`arizona_socket:init/4` is its only caller in `src/`, always with
  `push_barrier => true`); `/4` is the **terminal** transport (`arizona_terminal_session`). SSR
  starts no live process at all, so it calls neither
- `mount/1` -- calls `Handler:mount(Bindings)`. Extracts `ViewId = maps:get(id, Bindings)`, calls
  `Handler:render(B1)` via `arizona_stateful:call_render/2`, builds a snapshot via
  `arizona_render:render_snapshot/2` (no document: the connect frame ships none, and evaluating
  the snapshot observes its command attributes). Returns `{ok, ViewId}` (no HTML -- SSR is handled
  separately by `arizona_roadrunner_http`). It does not check a value's renderability: SSR rendered
  the same template moments before, and a value only a connected render produces is refused by
  the first render that ships it
- `handle_event/4` -- unified event dispatch: `handle_event(Pid, ViewId, Event, Payload)`. Checks
  views map -- if `ViewId` is a known child, dispatches to the child handler; if it is the root's
  id, to the root handler. The route's [event hooks](#event-hooks) run between the two,
  and a halt answers `{ok, [], Effects}` with no handler run. Returns `{ok, Ops, Effects}`. An id
  that is **neither** is dropped
  (`{ok, [], []}`) rather than falling through to the root, so a crafted frame cannot address the
  root via a bogus id -- and **logged as a warning**, because the drop is otherwise invisible from
  both ends (no frame back, no view run). Legitimate causes: an in-flight frame for a view a diff
  just removed, an `az-target` naming a view that does not exist, or an `az-view` marker for a view
  that was never registered. The client never has to guess: it sends `null` for "the root view" and
  `arizona_socket`'s `event_target/2` resolves it against the root id the socket tracks, so a
  `push_event` handler effect, a hook outside any view, or `arizona.pushEvent/2` is always
  recoverable -- a DOM-derived guess would not be
- `send_event/5` -- raises an event from outside the browser: as `handle_event/4`, but what the
  event sends is pushed to the page's transport too, so the open page follows. Returns `{handled |
  refused, Ops, Effects}` (`refused`: a hook halted it). For tools, such as the dev MCP's
  `send_event`
- `handle_info/2` -- gen_server callback for Erlang messages (`Pid ! Msg`, `erlang:send_after`,
  etc.). If handler exports `handle_info/2`, calls it, diffs, and pushes `{arizona_push, RootViewId,
  Ops, Effects, Observed, SentAt}` to `transport_pid`. Pre-mount messages and handlers without
  `handle_info/2` are silently dropped, except a drain, a `disconnect/2` and the transport's exit,
  which stop the process. Empty ops+effects are not pushed
- `navigate/3,5` -- `navigate(Pid, NewHandler, InitBindings [, OnMount, OnEvent])`. Tears
  the old page down in this order: **cancel timers first** (`cancel_pending_timers/0` erases the whole
  `$arizona_timers` registry, cancels every ref, then drains already-delivered
  `{arizona_view, _, _}` messages from the mailbox), **then unmount -- embedded child views, then
  the root**, the same children-first order a diff removal and `terminate/2` use, so every child's
  `unmount/1` runs while the ROOT is still mounted. That guarantee is against the root only:
  `views` is a flat map walked with `maps:foreach`, so among nested views the order is the map's
  key order -- a nested parent may unmount before its own child. Then mounts the new handler
  (applying any `OnMount` hooks),
  resets gen_server state (handler, snapshot, views), preserves `transport_pid` and `sent_fps`, and
  returns `{ok, NewViewId, PageContent}`. The previous root handler's final bindings are carried
  forward as the floor for the new handler's mount input, minus `arizona_eval:restricted_keys/0`
  -- those are route-bound, and `do_mount` requires the new handler's mount to keep them
  verbatim, so carrying them would force the new route to pretend it is the old one.
  `InitBindings` (route static config + middleware enrichments) overrides on key overlap. Keys the
new handler omits from its mount return
  value are dropped on the next navigate. Stateful children's state (in `views`) is wiped: a child
  that was alive on the old page is gone unless the new page re-embeds it
- `patch/3` -- `patch(Pid, Params, OnEvent)`. In-place navigation: keeps the current root
  mounted, runs its `handle_update/3` with `Params`, and re-renders through the diff (no
  unmount, no remount, no timer cancel, no `OP_REPLACE`). `OnEvent` replaces the event hooks.
  `handler`, view id, and child views all survive. Returns `{ok, Ops, Effects}` -- the diff ops
  plus the reaction's effects (`handle_update`'s, folded with any child's). Mirrors
  `handle_root_event`, but the reaction is `handle_update` instead of `handle_event`
- `view_state/1(Pid)` -- a live process's current view state for dev-time introspection (root
  handler/bindings plus each child view's). A call with a timeout of 5 seconds, so a view busy in
  a callback times the reader out. Backs the dev MCP's `view_state`.
- `disconnect/2` -- `disconnect(Pid, Effects)` ends the page from outside: `Effects` are pushed, then
  the process stops with `{shutdown, disconnect}` and the socket closes 1000. Effects that cannot be
  encoded raise in the caller. Before the first mount (a deferred reconnect resync) the effects ship
  too, to the page the client still shows, and no page is rendered. See
  [Ending live pages](#ending-live-pages)
- `apply_on_mount/2` -- folds the `on_mount` hook chain: `apply_on_mount(OnMount, Bindings)`.
  Each hook is `fun((Bindings) -> Bindings)` or `{Module, Function}`

Internal state: `#state{handler, bindings, snapshot, views, on_mount, on_event, transport_pid,
sent_fps, push_barrier, pending_refresh}` where `views :: #{ViewId => #{handler, bindings,
snapshot}}` and `sent_fps` tracks fingerprints already shipped to the client for deduplication.

`compute_changed/2` builds the Changed map by comparing old and new bindings key-by-key.
A key the handler took away counts as changed too.

`push/4` sends `{arizona_push, RootViewId, Ops, Effects, Observed, SentAt}` to the transport PID --
`RootViewId` names the emitting page's root view, `Observed` holds the `az-*` names and command
modules the render met, and `SentAt` is the monotonic time in milliseconds.
No-ops when PID is `undefined` or ops and effects are both empty.

### Per-view messages and the timer registry

`send/2` is `self() ! {arizona_view, ViewId, Msg}` -- messages are **view-id tagged**, so
`handle_info/2` routes a tagged message to the matching root or child view (an unknown id raises
`{unknown_view, ...}`). An untagged message still reaches the root through the catch-all clause, but
it can never address an embedded child, so `?send`/`?send_after` are the API.

`send_after/3` additionally registers its ref in the `$arizona_timers` process-dictionary map,
`#{ViewId => {Count, Limit, [reference()]}}`. A fired ref is pruned when its message is delivered.
A timer the app cancels itself with `erlang:cancel_timer/1` (a debounce, an idle watchdog) delivers
nothing, so `send_after/3` also drops the view's dead refs when an arm would take the list past
`Limit` -- twice the live count the previous prune found, with a small floor. Without that the
registry would grow by one ref per re-arm for the page's lifetime; pruning on every arm instead
would cost O(live timers) per arm, quadratic for a view arming many concurrent timers. The
doubling keeps the list within 2x the live timers at O(1) amortized per arm. A removed child
view's timers are cancelled synchronously (and its queued view messages flushed) on unmount; and
`navigate/3,5` cancels them all. A render that keeps a child's id but switches its handler
(`case ?get(k) of a -> ?stateful(a, #{id => ~"c"}); b -> ?stateful(b, #{id => ~"c"}) end`) is a
removal of the old instance too: its timers and queued messages are dropped before its `unmount/1`,
and before the new handler mounts, so they never reach the new handler's `handle_info/2` while a
timer the new handler arms at mount survives.

**What the navigate sweep does and does not guarantee.** The sweep runs **before** the unmount
callbacks, so it covers every timer armed during the old page's normal lifetime -- `mount/1`,
`handle_event/3`, `handle_info/2` -- and none of those can fire into the new page. It does **not**
cover a timer armed **inside** `unmount/1`: `cancel_pending_timers/0` has already erased the
registry by then, `send_after/3` re-creates it, and nothing sweeps it again before the new mount.
Such a ref survives, and when it fires the new page's root id and views map do not know the old view
id, so `handle_info/2` raises `{unknown_view, OldViewId, Msg}` and the live process dies (or, if the
new page happens to reuse the same view id, the stale message is delivered to a different handler).
So **do not arm timers in `unmount/1`** -- it is a teardown callback, and the ordering is chosen so
the cancel cannot race a timer the old page armed while it was still running.

The same goes for a plain `?send` from `unmount/1`, on a diff removal as well as on navigate: the
removed view's queued view messages are flushed **before** its `unmount/1` runs, so a message the
callback sends to its own id lands after the view is gone and raises `{unknown_view, ViewId, Msg}`
once the live process reads it. On navigate there is one exception, and it is worse: when the new
page reuses the id (the same root id, or a child id it renders again), the message is delivered to
the **new** handler's `handle_info/2` instead. On `terminate/2` the process is exiting, so the
message simply dies with it. Release resources in `unmount/1`; never message the view being torn
down.

### Process-dictionary keys

The live process's dictionary holds the keys below, all read through accessor functions rather
than directly. Some are `arizona_live`'s own connection and scheduling state, the rest are set by
the render/diff, which runs in the same process -- the "Set by" column is authoritative:

| Key | Set by | Read by |
| --- | ------ | ------- |
| `$arizona_connected` | set `true` while a transport is attached | `connected/0` (the `?connected` macro) -- SSR vs live |
| `$arizona_reconnected` | set `true` when this connection is a reconnection; erased by `navigate/3,5` (the new page's mount is its first), kept by `patch/3` (same handler only; a cross-handler patch is a navigate) | `reconnected/0` (the `?reconnected` macro) -- gate one-shot commands with `?connected andalso not ?reconnected` |
| `$arizona_capabilities` | the `_az_caps` map the client advertised at connect | `capabilities/0` / `capability/1` (`?capabilities` / `?capability`). A UI/effect hint, **never** authorization |
| `$arizona_timers` | `send_after/3` | unmount and `navigate/3,5`, to cancel |
| `$arizona_unmounted` | `unmount_view/3`, for every child view a pass unmounts while the state still lists it (a swapped-out handler, a diff removal, the outgoing page's children on navigate), and navigate for the outgoing root (under the key `root`); erased once the pass has unmounted the last of them (root and child diffs, `do_mount/4`, `navigate/3,5`) | `terminate/2`, so a pass that raised after unmounting a view or the root (its own `unmount/1` included) does not unmount it a second time |
| `$arizona_mounted` | `note_mounted_view/3`, from `arizona_eval` after each child `mount/1` of a pass the live process began (root and child diffs, `do_mount/4`); erased with `$arizona_unmounted` | `terminate/2`, which unmounts the children a pass that raised had mounted, since no state it can see lists them |
| `$arizona_deps` | the per-dynamic eval bracket | `arizona_eval`, `arizona_template:track/1` -- the dependency capture set |
| `$arizona_update_effects` | `arizona_eval:set_update_effects/1`, seeded with the originating callback's effects before a diff | `current_update_effects/0` while child `handle_update/3`s fold onto it; `drain_update_effects/0` erases and returns the final list. Threading it here is what lets a child's effects join the root's with no concatenation at the call site |
| `{'$arizona_scoped_statics', Prefix, Fp}` | `scoped_statics/4` in `arizona_template` | itself -- a memo for the per-slot static prefixing (`scope_static/3` on the render backend, per element), keyed by scope prefix + template fingerprint |

Only `$arizona_deps`, `$arizona_update_effects`, `$arizona_timers`, `$arizona_unmounted` and
`$arizona_mounted` are ever erased; the rest are set once and left. What makes the scoped-statics
memo different is that it is the one entry that **grows unboundedly** rather than holding a
fixed-size value. That is deliberate and safe -- prefixing a static list is pure and deterministic
in `(Prefix, statics)`, so a stale entry cannot be wrong, and the payoff is that a re-render or diff
of the same slot (and every level of a deep stateless nest, whose inner statics would otherwise be
re-walked once per ancestor) reuses the cached result. It is bounded by the number of distinct
`(slot prefix, fingerprint)` pairs the process ever renders, and dies with the process; note it when
reasoning about a long-lived live process's memory, and do not expect a navigate to clear it.

## API -- `arizona_socket.erl`

Framework-agnostic WebSocket protocol state machine. The transport handler
(`arizona_roadrunner_ws`) feeds frames in and ships return tuples out, so the wire protocol
lives here independent of the server.

- `init/4` -- `init(Handler, Bindings, Req, Opts)`. Traps exits, starts
  `arizona_live:start_link/4` (passing `self()` as transport PID and any `on_mount`
  hooks), mounts. On reconnect (`#{reconnect => true}`), also renders and returns `OP_REPLACE`
  frame -- unless the client flagged `fps_follow` (the `_az_fps_follow` upgrade param): then
  the mount+render is DEFERRED until the client's `cached_fps` frame arrives, so the resync
  payload dedups statics against the announced fingerprints (a deploy-drain reconnect storm
  re-ships roughly the dynamics instead of every page's full statics). Any other first frame
  (or a `?RESYNC_TIMEOUT_MS` backstop) flushes the resync undeduped first, the frame's own
  reply following it on the wire (`reply_many`); a client without the flag keeps the
  immediate resync. Opts: `reconnect` (boolean), `fps_follow` (boolean), `on_mount` (list of
  `t:arizona_live:on_mount_hook/0`), `on_event` (list of `t:arizona_live:on_event_hook/0`).
  The route adapter for SPA navigate is recovered from `Req` via `arizona_req:adapter/1`
- `handle_in/2` -- decode incoming text frame: ping/pong, `["cached_fps", FpList]`,
  `["navigate", #{~"path" := Path, ~"qs" := Qs}]` (replace), `["patch", #{~"path", ~"qs"}]`
  (in-place, same-handler -> `patch/3`, else falls back to navigate), `[target, event, payload]`.
  The last three may carry a trailing integer reply ref (`0..2^53-1`), which the frame's result
  answers exactly once (`answer/2`): spliced into the front of its reply frame, or alone
  (`{"r":Ref}`) when the frame produced none. A close answers nothing. The fingerprints are taken
  once per connection (a repeat is ignored), at most 10000 of them, and one over 32 bytes, which no
  template has, is dropped (its statics would only be sent again)
- `handle_info/2` -- handle `{arizona_push, ViewId, Ops, Effects, Observed, SentAt}` from
  `arizona_live` (ops tagged with the view id the push names), the `arizona_resync_timeout`
  backstop, and `EXIT` signals from the live process. A push that waited over 60 s with over 100
  messages still queued behind it closes 1001 (see "A client that falls behind" below). On a synchronous
  event/patch/navigate reply, every push already queued in the socket mailbox up to the live
  process's barrier is taken, whatever view id it names, and shipped first (causal wire order), in
  the reply frame ahead of its own ops. For a navigate their ops ride ahead of the `OP_REPLACE`: one
  may carry the first statics of a
  fingerprint the replace then references bare, and the replace supersedes them anyway. Their
  effects are dropped and logged by op code (a client applies a frame's effects after its ops, so
  they would run against the new page), with a warning for a dropped `navigate`/`patch` that
  carried a flash, at any wrapper depth (`transition`, `on_key`, a `fetch`'s `on_error`). Only
  this socket navigates its live process: `arizona_live:navigate/3,5` are transport-facing (apps
  navigate through the `arizona_js:navigate`/`patch` effects)

**A client that falls behind.** The live process pushes without waiting for the client, so the
updates a client does not take pile up in the transport's mailbox. Two bounds end it:

- A client that takes nothing blocks the transport in its send, until the server's own send timeout
  ends the connection (Ranch's `send_timeout`, 30 s by default, under Cowboy; Roadrunner's listener
  option of the same name). Until then the socket is not running and can close nothing, so on a
  server with no send timeout such a client keeps its queue.
- A client that takes frames slower than the page sends them may never meet that timeout, so the
  socket closes 1001 once a push has waited over 60 s and over 100 messages are still queued behind
  it. The client reconnects and gets one render of the page as it is now. A burst does not trigger
  it, however large, unless delivering it takes over a minute.

Memory is therefore bounded by a time, not a size: about what one page pushes in a minute, plus what
queues while one send is blocked, more when its frames are large. A view fed by a fast source should
render on a tick (`?send_after`, keeping the latest value in between) rather than once per message,
which also spares every client the frames it cannot show.

A transport outside core (a terminal session) has its own queue and is not covered.

**Exit reason to close code** -- five cases, plus the mount-failure and refusal closes, and the difference
matters because the JS worker treats **any non-1000 code as reconnectable**:

| Exit reason | Close code | Client behaviour |
| ----------- | ---------- | ---------------- |
| `{shutdown, drain}` | `?CLOSE_GOING_AWAY` (1001) | **Reconnects** -- the deliberate drain path (RFC 6455 §7.4 "going away"); the main thread preserves form state |
| none: the client fell behind the page's updates | 1001 | **Reconnects** -- one render replaces the backlog (see "A client that falls behind" below) |
| `normal` | 1000 | No reconnect |
| `{shutdown, disconnect}` | 1000 | No reconnect -- `arizona_live:disconnect/2`, its effects shipped first (see [Ending live pages](#ending-live-pages)). An `unmount/1` that raises on the way out makes it a crash (4500) |
| `shutdown` / `{shutdown, _}` (any other reason) | 1000 | No reconnect -- opt into the reconnect path by exiting `{shutdown, drain}` explicitly |
| anything else, after the view mounted (a crash; the web client also closes with it itself, on a frame it could not read) | `?CLOSE_CRASH` (4500) | **Reconnects** with no page load: the worker's backoff reconnect remounts the page on screen in place, and the main thread restores typed form fields. A navigation the server could not complete was answered with the load of its page before the close; one still owed a reply is not one it failed, and goes out again once the page on screen is live, except that one a person issued loads its page when the client closed on a frame it could not read (see "Reconnecting to the page on screen"). A crash within 10 s of the view's last mount (the main thread tells the worker: a first connect's frame, a reconnect's resync, a navigate's `OP_REPLACE`) does not reset the backoff, so a view that crashes right after every remount keeps backing off; the native clients apply the same rule from their `OP_REPLACE`. Crash remount is deliberately not attempted server-side |
| a failure to mount the page on screen (its connect or a reconnect's resync) | `?CLOSE_MOUNT_FAILED` (4501) | **Reconnects**, and reloads the page after a random 5-10 s delay (the page may be stale, e.g. after a deploy); a mount that succeeds first cancels the reload. Consecutive reloads of one path are counted per tab, in one `sessionStorage` key holding `{path, count}` (a reload of another path starts over), so a failing path, which may carry a secret, never outlives the tab; only a successful mount removes it (`pagehide` and `disconnect()` just cancel the pending reload); from the 10th on the delay is 30 s, logged once per page load, and retrying never stops. Form fields saved on the close are lost by the reload, unless a reconnect mounts first and restores them. Never resets the backoff. A navigation never closes 4501 |
| none: the route refused the upgrade, and the client asked to be told (`_az_refusal=1`) | `?CLOSE_REFUSED` (4502) | Loads the page, so the refusal's own answer shows (see [A refused reconnect](#a-refused-reconnect)). No live process ever started. The worker's next attempt is at the backoff's cap, for a load that leaves the page on screen |

Every socket's first frame, its connect frame, carries the upgrade request's ID
(`arizona_req:request_id/1`) as `i`: the ID every log line of the session names, in its text
for a crash and in the logger metadata of every process of the session. A crash close (`4500` from
the server, `4501`) and a refusal (`4502`) carry it too, as their whole reason, since a mount that
fails on connect and a refused upgrade close before any frame. The web client hands the closed
socket's ID to `arizona:disconnected` as `requestId`, and the reference JSON client to its
`ondisconnect`, on any close of a socket that connected. Every other close's reason is empty. A
crash during the upgrade
itself (its middlewares, its flush) is the server's HTTP answer, so the browser sees a failed
handshake (`1006`) with no ID; a raise in an adapter's own WebSocket glue closes with no ID either
(`1011`, or a bare `1006`, depending on the adapter);
and a failed navigate's full-load answer ships before its `4500`, so the page is unloading when the
event fires. The log has the ID in each case.

An application stop takes the drain path: `arizona_app:prep_stop/1` drains the `arizona_http`
listener (its adapter's `drain/2`) instead of
stopping it, so a restart or deploy closes every live socket 1001 and its clients reconnect --
to the new node once it is up. The
listen socket closes first, each view gets `handle_drain/2`, and the stop waits up to the
`server` config's `drain_timeout` (milliseconds, default 5000) for the sessions before killing
what is left. The application that depends on Arizona has stopped by then, and so have the
processes it supervises: an application whose requests need them drains in its own
`prep_stop/1` (see `arizona_app`).

A dev reload closes the same way. While the node can broadcast a code reload
(`arizona_reloader:enabled/0`: the `reloader` app env holds `enabled => true` and a `rules`
list, or an `arizona_dev_mcp` route is mounted, whose `reload` tool swaps code without the
watchers -- the router marks that at route compile, not at the first MCP session, so a view
connected before the agent is covered too), each WebSocket session process joins the
`arizona_reloader` topic at connect and closes 1001 on `{arizona_reloader, reload}`, so its
client reconnects and remounts on fresh code.
Without it a live view outlives every reload, and a fun held in its state (a stream's key
fun, a fun prop, a closure the app stored) points into code the module's second reload
purges: the next callback that calls it raises `{badfun, _}` and the socket closes 4500.
The transport process joins rather than the live process, so the membership never meets an
app's own `?subscribe`, and the session exits on the first close, so a burst of broadcasts
closes it once. A `reload_css` broadcast changes no code and closes nothing.

Browser pages close too. A page whose layout runs the SSE reload script
(`arizona-reloader.js`, connected to a `{reload, ...}` route) reloads 50 ms after the
event, well before the worker's first reconnect (`backoff(0)`, about 1 s), so the close only
costs that page a brief `az-disconnected` (a reload slower than that lets the worker reconnect
first, one extra mount on fresh code that the reload then discards); a page without the
script, which the socket cannot tell apart from a native client, reconnects and remounts
instead of keeping the stale view.
A production node (neither a `reloader` env nor a dev MCP route) reads one persistent term
and the app env once per connection and joins nothing.

The mount sites that close 4501 on any raise: the connect's mount in `init/4` (a first connect,
and an unflagged reconnect's mount + render) and the deferred reconnect resync (`flush_resync/1`,
whichever leg settles it). Each covers encoding the frame that delivers the view, since until it
arrives the client has no mounted view. A resync mount that crashes takes the live process down
under the call, so it follows the dropped-frame rule below: the socket notes the failed call was a
mount, and the queued crash exit then closes 4501 instead of 4500 (a live process already gone
before the call closes per its own exit).

A navigate or patch the socket cannot complete is answered instead (`nav_frame/5`): the new page's
mount or the old page's unmount crashing under the call (a `patch` that degrades to a navigate
too), a same-handler patch whose `handle_update/3` raises, or a middleware, the route adapter or the
encode of the reply raising. The server knows which navigation failed, so it answers that frame's
ref with the full load of its URL -- the same `navigate(Url, #{full => true, replace => true})` a
target the socket cannot serve in place gets -- and then closes 4500, so the reconnect remounts the
page on screen if the load does not happen (a `beforeunload` prompt the user cancels). A client
never sends that navigation over the socket again, where it would fail again. The close comes from
the crash exit queued behind the process's last pushes, or, with the live process still up (a
middleware raise), from a message the socket queues to itself behind the reply. With the process
gone, a frame queued behind the failed one stays unanswered and the close fails its ref; with it
still up, the frames already queued ahead of that message run and are answered before the close.
A call that finds the process gone before it (`noproc`) or ended deliberately (a drain) is not the
navigation's failure: the frame is dropped and the exit decides, as below.
A navigate/patch whose middleware halts without a redirect is not a mount failure but
a deliberate refusal: the socket replies with a full navigation to the requested URL
(`arizona_js:navigate(Url, #{full => true})`), so the browser loads it over HTTP and shows the
middleware's own response at once. A native client takes a `full` navigate as a fresh connection to
that path and query.

A raise inside the socket itself after the mount closes the same way as a crash: `handle_in/2`
and `handle_info/2` each catch anything their handling raises -- a handler crash, or a frame that
cannot be JSON-encoded, such as a value holding invalid UTF-8 -- and turn it into a logged 4500.
The transport has no catch of its own, so without that the session would end with no close frame
at all (a bare 1006). One raise is not a socket crash: a call into the live process that fails with
the process no longer alive -- gone before the call, or exited under it (a drain landing while an
event, navigate, patch or resync frame is in flight). The frame is dropped and the close is left to
the queued `'EXIT'`, which arrives behind every push the process sent before exiting -- so a
drain's `handle_drain/2` effects still ship -- and then closes per the mapping above: 1001 for
`{shutdown, drain}`, 1000 for a deliberate end (a `disconnect/2`, whose effects ship the
same way), a logged 4500 for a crash (4501 when the failed call was a resync's mount). A failed call
to a live process that is still alive has no exit to wait for and is a crash, as is a `noproc` from
any other process a middleware or route adapter calls --
except under a navigate or patch frame, which is answered as above.

**Return type** (`result()`): `{ok, Socket}` | `{reply, iodata(), Socket}` |
`{reply_many, [iodata()], Socket}` | `{close, Code, Reason, Socket}`. `reply_many` exists for the
deferred-resync flush: a non-`cached_fps` first frame produces the resync frame **and** its own
reply, in that order, on one return.

The `#socket{}` record carries `pid, view_id, handler, req, pending_flash, pending_resync` -- the
post-mount state needed to dispatch events and navigate. `handler` is the current root handler (so
a `patch` frame can tell same-handler in-place patch from a full navigate); `pending_flash` holds a
one-shot flash carried in-process across an SPA navigate/patch; `pending_resync` holds the backstop
timer ref while a flagged reconnect waits for its `cached_fps` frame (`undefined` once flushed, or
when the connection never deferred); `fps_announced` tells whether the client's one announcement
came; `layouts` holds the connect route's layouts, so either
frame kind can tell an in-place swap from one needing the whole page rebuilt; `flash_replay` holds the
path whose middlewares produced `pending_flash`, when they did. Flash over a WS navigate requires
a destination that stays on the socket: a target degrading to a full-page navigation destroys it
(and a WS frame has no `Set-Cookie` leg), so a middleware-set flash is replayed by navigating to
the stashed requested path instead of the target -- the halt re-runs over HTTP and redirects with a
real flash cookie. `flash_replay` holds the redirect target beside that path so the reroute fires
only for the redirect it belongs to, never hijacking an unrelated navigation. A handler-set flash,
which nothing reproduces, is dropped with a logged warning. A gate on the navigation a flash was
carried into treats it the way HTTP treats the signed cookie on a 3xx. A gate that only redirects
puts it back on the socket for the redirect; a replayable one keeps its original path so a chain
of gates replays from the first, but only when the gated navigation is the redirect it was armed
for (a navigation that beat the follow-up frame is never rerouted through that gate). A gate that
flashes replaces it, so the live path and the replay agree. A `fetch_flash` step that read it
before the gate halted spends it (`arizona_req` records that read), as that read clears the
cookie on the 3xx. A halt without a redirect is a full load like any other, replayed or dropped
loudly. A handler effect's flash is captured
from a bare `navigate`/`patch` and from one a `transition` wraps (both run when the frame lands);
one an `on_key` or a `fetch`'s `on_error` wraps runs later, if ever, so its flash is stripped with a
warning rather than stashed for whatever navigation comes next. A `flash` opt that never passes
through the socket -- an event attribute, a controller response -- has no carrier at all, so
`arizona_effect`'s encoders refuse it (`flash_outside_live_effect`) instead of shipping it to a
client that would drop it. The route adapter is recovered from
`req` on demand. `mount_failed` marks a dropped frame whose failed live call was a resync's mount,
so the queued crash exit closes 4501.

**Op scoping happens at JSON-encode time, in two steps.** `flatten_ops/2` walks the nested
`[[ChildViewId, ChildOps] | ...]` shape `arizona_live` produces and returns a flat list of
`{ViewId, RawOp}` tuples, each tagged with its **owning** view -- it does no string surgery.
`op_encoder/2`, the custom encoder passed to `json:encode/2`, then emits each op's target inline as
`"<ViewId>:<Az>"`. Doing the scoping in the encoder means the target string is built once, straight
into the output iodata, instead of allocating a rewritten op list first. Inner ops of an
`OP_ITEM_PATCH` stay item-relative and are not scoped.

Other internal functions: `encode_reply/3` (build the `#{<<"o">> => Ops, <<"e">> => Effects}` JSON),
`flush_resync/1` + `resync_then/2` (the deferred-resync flush), `close_crash/1` and
`close_mount_failed/1` (close tuples), `dispatch_event/4`, `handle_navigate/3` (drives SPA
navigate by invoking the adapter's `resolve_route/3`).

### Whose page it is

An open page keeps what was typed into it over a reconnect: visible fields, hidden ones, a password,
and it replays the form's `az-change`. When somebody else signed in meanwhile, in another tab, none
of that may reach them. So the connect frame carries `u`, a hash that stays the same as long as the
same user is looking, and the web client compares it with the last socket's:

| `u`, of the view on screen and now | What happens |
| --------------------------------- | ------------ |
| the same, or empty both times (nobody is signed in) | the resync keeps what was typed, `az-nodiff` elements and a fetch in flight |
| another one, or empty now: another user, or nobody any more | the page loads itself again |
| empty before, a user now | the resync keeps only what one sees: it is mostly the same person, as a cart starts a session too |
| missing once: the server cannot tell | the resync keeps only what one sees, as somebody else may have typed it |
| missing both times | the resync keeps everything, as nobody can tell |

The view on screen counts, not the last socket: one that drops before it rebuilt the view changes
nothing. Where no socket was up before, a user now counts as "missing once" and nobody as the same.
After a bfcache restore the two rows where nobody is named keep only what one sees too.

**Only what one sees** means that a field for its user alone is as the server renders it: a hidden
or a password field, also one shown as text by a button, and one whose `autocomplete` is
`current-password`, `new-password`, `one-time-code` or a payment card's, such as `cc-number`. Any
other value for its user alone, such as a tax number, needs the attribute `az-private`, on the
field or on a form or a `fieldset` for all fields in it: `{input, [{name, ~"tax_id"},
az_private]}`. A code or a card number in a field with neither counts as seen. No `az-change` is
replayed, and an `az-nodiff` element that holds such a field is rendered afresh. A form whose
hidden values are no longer the ones the server renders is left as rendered as a whole: a date
picker that shows one date and sends another would be worse than an empty one. So a hidden value
that differs with every render, such as a nonce, costs what was typed into its form when the
browser goes Back. `arizona_req:put_viewer/2` avoids that for a signed-in user.

**The page loads itself again** in place of its history entry, as a refused reconnect does. A resync
renders the view and never the layout around it, where the first user's name mostly stands.
`arizona:viewer-changed` is dispatched first (see [Connection events](#connection-events)). The load
waits for a `fetch` in flight, up to 5 seconds, and longer when the tab has had ten loads within five
minutes that nobody asked for. It does not come while the browser is leaving the page. Until it
comes, the resync shows the view with nothing of the first user's in it, and the layout stays.

Unless everything is kept, what was raised before is dropped as after a navigate: a debounced event,
the answer to a `fetch`, a request queued behind one. So is an event of the old view between the
connect frame and the resync. A request already on its way is not stopped.

The hash is made of the session by itself: of its ID with a `session_store`, else of a random value
in the encrypted cookie, made with the first write and new after `clear_session/1`. So **sign in with
`clear_session/1` before `put_session/3`**: without it the session, and its hash, stay the first
user's, and so does what was typed. An app that keeps its logins elsewhere names the login in a
middleware:

```erlang
require_login(Req0, Bindings) ->
    {Cookies, Req} = arizona_req:cookies(Req0),
    case my_logins:find(Cookies) of
        {ok, Login, User} -> {cont, arizona_req:put_viewer(Req, Login), Bindings#{user => User}};
        error -> {halt, arizona_req:redirect(Req, ~"/login")}
    end.
```

Name the login, not the user: a script on the page can see the hash, and one made of the user's ID
would be the same on every visit and device. Do so on every live route a page can `navigate` to, when
somebody is signed in: a page that connected on a route with it and reconnects on one without it
finds nobody there, and loads itself again. `put_viewer(Req, undefined)` says that nobody is signed
in, as leaving it out does.

The same person counts as another user, whose open pages load themselves once, after:

- **a sign-in with a new session**, or a password change that starts one, in another tab
- **a new `secret_key`**, for `put_viewer/2` alone: the session's hash outlives a rotation
- **an upgrade of OTP in a rolling deploy**, if `put_viewer/2` names the login by a tuple, a map or
  a list: Erlang may write such a term down differently

A session that the connect itself started is nobody's until the client comes back with its cookie.
The server cannot tell, and leaves `u` out, when the session is from before 0.6 and not written
since, when a mark would not have fitted into the cookie, and when the cookies cannot be read. The
hash says nothing about who may do what: that stays with the middlewares and event hooks.

## SPA navigate / patch route resolution

There are two SPA navigation modes, picked per-link by the client:

- **`navigate`** (`az-navigate` / `arizona_js:navigate`) -- *replaces* the root view: the live
  process unmounts the old root, mounts the new handler, and ships one `OP_REPLACE` of the whole
  view element.
- **`patch`** (`az-patch` / `arizona_js:patch`) -- *keeps* the root view: the live process delivers
  the new route's params to the current root's `handle_update/3` and re-renders through the diff,
  shipping only the changed slots. The process, view id, child views, and DOM (chrome, scroll, open
  menus) all survive. `arizona_socket` decides per frame: it tracks the current root `handler` on
  the `#socket{}`, and a patch whose path resolves to the **same** handler is applied in place
  (`arizona_live:patch/3`); a patch to a **different** handler can't keep the view, so it degrades
  to a full navigate/replace, and so does one whose bindings -- the route's, after its middlewares
  -- name an `id` other than the live view's (two routes on one handler with different ids are two
  views; the replace reuses those bindings, so no middleware runs twice). Persistent live chrome
  is therefore an ordinary app pattern (a view with a swappable `?stateful(?get(page), ...)`
  child), not a framework feature -- demo fixture `arizona_patch_demo` (`/patch-demo/:section`).

**A patch runs no mount step.** `mount/1` and `on_mount` run whenever the view *(re)mounts* --
initial GET, reconnect, `navigate` -- and **not** on a patch, which by design keeps the view alive.
This is deliberate: `on_mount` is a mount input (its output feeds `mount/1`), so re-running it on a
patch -- where there is no `mount/1` -- would dump a mount-time transform straight onto the live
bindings and clobber the state the patch preserves. Per-arrival request-shaped derivation (session,
path params) belongs in a **middleware**, which *does* run on a patch (`do_patch`) and whose output
arrives as `Params`; handler-specific per-navigation logic goes in `handle_update/3`. So: mount-time
setup -> `mount/1`/`on_mount`; every-arrival setup -> middleware; per-navigation reaction ->
`handle_update/3`.

**A patch does replace the event hooks.** Two routes may share a handler under different `on_event`
hooks, so a patch puts the new route's in place, as a navigate does (see "Event hooks" below).

Both modes resolve the target route the same way. `arizona_socket` invokes the optional
`resolve_route/3` callback declared on the `arizona_req` behaviour:

```erlang
-callback resolve_route(Path :: binary(), Qs :: binary(), Raw :: term()) ->
    {ok, module(), arizona_live:route_opts(), arizona_req:request()} | error.

-optional_callbacks([resolve_route/3]).
```

On a live route the callback returns `{ok, Handler, RouteOpts, NavReq}` -- a handler module, the
route's static options (`t:arizona_live:route_opts/0` -- `bindings`, `on_mount`, `on_event`,
`layouts`, `middlewares`), and a navigate-scoped `arizona_req` carrying the new URL. Cookies/headers
on the returned Request are inherited from the original upgrade Req (rebuilt from its raw value), except
the framework cookies the upgrade itself changed (a route middleware, flushed onto the `101`):
`arizona_socket` replays them onto the rebuilt request (internally, in `arizona_req`). A written or
cleared session is replayed as the browser now holds it, so a navigate's middlewares see it -- in
store mode the signed id, resolved through the store on read, so an in-place store write or a
revocation is seen as well. A flash the upgrade consumed or newly set is dropped from the rebuilt
request: the consumed one is gone from the browser, and the new one belongs to its next HTTP
request, which would show it a second time (nothing over the socket can clear the cookie the
browser holds). The replay is read-only (nothing re-emits or re-commits it), and it is the cookie
as of connect: one the browser receives later (a controller fetch that rewrites it) is invisible to
the socket until the next reconnect. `path`, `bindings` (path bindings from the router), and
`params` reflect the new path/qs. In particular `path` is the **resolved
route path** (the `_az_path` value), not the `/ws` transport path the WebSocket rode in on, so a
middleware reading `arizona_req:path/1` on a navigate/upgrade sees the same logical route as a
plain HTTP GET.

The `Path` is client-supplied (the `_az_path` upgrade param, or a navigate/patch frame), so the
callback returns `error` -- never crashes -- when it does not resolve to a live route: no matching
route, a non-live route (controller/asset/ws), or a method mismatch. A WS upgrade to such a path
is rejected with `404`; an in-session navigate/patch degrades to a full-page navigation
(`arizona_js:navigate(Path, #{full => true})`) rather than tearing down the live session. So does
one whose path and query pass 8 KiB together, unresolved: a request line that long is refused over
HTTP by default (Roadrunner takes 8192 bytes, Cowboy 8000), and a frame has no limit of its own. The
load leaves the answer to the server, a `414` or the page where its limit is higher.

A target that *does* resolve degrades the same way when its `layouts` differ from the ones
already on screen. Layouts render once, at SSR: `?OP_REPLACE` swaps only the view *inside* them
and a patch keeps the shell outright, so no frame can re-render one, and serving such a target
in place would drop the new page into the old page's shell. `arizona_socket` tracks the connect
route's `layouts` (threaded `arizona_ws:prepare/3` -> `arizona_socket:init/4`) and compares by
whole-list term equality -- `apply_layouts/4` nests the list, so an inner layer wraps the
replaced view exactly as the outer one does and a difference at any depth disqualifies an
in-place swap. The check sits on both frame handlers, which also covers the middleware
halt-redirect path: that halt emits a navigate effect the client replays as an ordinary
navigate frame.

**Shipped implementation:** `arizona_roadrunner_req` exports the optional `resolve_route/3` and
runs `roadrunner_router:match/3` against the compiled dispatch stored by
`arizona_roadrunner_router`.

## Ending live pages

A route's middlewares run at connect, navigate and patch. A page that is already open keeps taking
events and pushes after its user is banned or signs out, until it reconnects.
`arizona_live:disconnect(Pid, Effects)` ends it from the server: `Effects` ship, the live process
stops with `{shutdown, disconnect}` (its `unmount/1` runs) and the socket closes `1000`. It is a
message the live process takes in turn, so what is queued ahead of it finishes and nothing queued
behind it runs. The framework knows no users: the app subscribes its pages to channels of its own
and ends each subscriber.

The routes of a signed-in area carry the middleware that checks the login and the hook that
subscribes the page:

```erlang
{live, ~"/members", members_page, #{
    middlewares => [
        {arizona_middleware, fetch_session}, {my_auth, require_login}
    ],
    on_mount => [{my_auth, join_pages}]
}}
```

```erlang
%% Middleware. The session cookie carries a login id; `my_logins` is the app's
%% server-side record of the ones still valid.
require_login(Req, #{session := #{~"login" := Login}} = Bindings) ->
    case my_logins:user(Login) of
        {ok, User} -> {cont, Req, Bindings#{auth => #{login => Login, user => User}}};
        error -> {halt, arizona_req:redirect(Req, ~"/login")}
    end;
require_login(Req, _Bindings) ->
    {halt, arizona_req:redirect(Req, ~"/login")}.

%% on_mount hook. It runs for the page render too, whose process must not join.
join_pages(#{auth := #{login := Login, user := User}} = Bindings) ->
    case arizona_live:connected() of
        true ->
            ok = join({login_pages, Login}),
            ok = join({user_pages, User}),
            %% Checked after joining: a login revoked since the middleware ran.
            {ok, User} = my_logins:user(Login),
            Bindings;
        false ->
            Bindings
    end.

%% A navigate keeps the process, so it may be joined already.
join(Channel) ->
    case arizona_pubsub:subscribe(Channel, self()) of
        ok -> ok;
        {error, already_joined} -> ok
    end.

%% The ban: revoke first, then end the pages.
ban(User) ->
    ok = my_logins:revoke_user(User),
    end_pages({user_pages, User}, ~"/login?reason=banned").

end_login_pages(Login) ->
    end_pages({login_pages, Login}, ~"/login").

end_pages(Channel, Url) ->
    Effects = [arizona_js:navigate(Url, #{full => true})],
    lists:foreach(
        fun(Pid) -> ok = arizona_live:disconnect(Pid, Effects) end,
        arizona_pubsub:subscribers(Channel)
    ).
```

- **Revoke first.** The disconnect ends the open pages; the middleware is what refuses the next one.
- **Check again after joining.** A revocation between the middleware and the join reads a subscriber
  list this page is not on yet. The failed match crashes the mount, so nothing of the page ships: a
  connect or a reconnect closes `4501` and the browser reloads the page, a navigate is answered with
  the load of its URL, and either way the middleware answers over HTTP. It is a view crash like any
  other, so each refusal is logged as one. On several nodes a join takes a moment to reach the
  others, so a page connecting to one node as another bans its user can still be missed; authorize
  in the handler where that matters.
- **Read a key only the middleware sets** (`auth` here), and return it from no view. A navigate
  carries the old page's bindings into the hook, so a key a view also uses (`user`, on a page showing
  somebody's profile) can subscribe the page to the wrong user.
- **A patch skips `on_mount`.** Routes that share a handler must share the hook, or a patch from the
  one without it reaches the other unsubscribed.
- **Keep a record of the logins that are valid**, as `my_logins` above. A cookie cannot be revoked.
  In store mode deleting the entry ends that session for good, but the store finds none by user, and
  a request already under way that rotates the session (`clear_session/1` then `put_session/3`)
  stores a new one, login and all.
- **A page with no open socket is not ended by the ban**, but refused by the middleware at its next
  connect. A web page in its reconnect backoff then loads itself, and the middleware's own answer
  (the login page) shows (see [A refused reconnect](#a-refused-reconnect)). Two stay on screen, dead,
  until the user leaves them: a page rendered and not connected yet when the ban lands, and one of a
  client that does not ask to hear a refusal (the native clients).
- **Do not end other pages from a mount hook** ("one tab at a time"): each page that reloads ends the
  others, which reload and end it, without end.
- **Effects.** `arizona_js:navigate/2` with `#{full => true}` loads any URL in a browser. A `?json`
  client connects to it instead, so there it must name a live route, and `arizona_js:reload/0` does
  nothing. A page that loads nothing (no such effect, or a load the user cancels at a `beforeunload`
  prompt) stays on screen, dead: it can send nothing and gets nothing more. A `flash` opt raises
  `flash_outside_live_effect`, since the socket that would carry it is closing; name the reason in
  the URL.

### Logout

**Never end a user's own pages from the action that sets their cookie.** The page that sent the
request loads another one while its response is on the way, which cancels the response and the
`Set-Cookie` it carries: a slow logout leaves the cookie in place, a slow login or password change
loses the new one. End them once the browser has the response, from an event it raises, with a
server-side timer for the page that closes before raising it:

```erlang
%% {post, ~"/logout", my_auth, #{action => logout, middlewares => [
%%     {arizona_middleware, fetch_session}, {my_auth, require_login}]}}
logout(Req, #{bindings := #{auth := #{login := Login}}}) ->
    ok = my_logins:revoke(Login),
    {ok, _TRef} = timer:apply_after(10_000, my_auth, end_login_pages, [Login]),
    Reply = arizona_controller:reply_effects([arizona_js:push_event(~"logged_out")]),
    {Reply, arizona_req:clear_session(Req)}.

%% The view holding the logout form
%% ({az_submit, arizona_js:fetch(~"/logout", #{method => post})}), whose mount/1 kept
%% `login => Login`.
handle_event(~"logged_out", _Payload, #{login := Login} = Bindings) ->
    ok = my_auth:end_login_pages(Login),
    {Bindings, #{}, []}.
```

The timer must outlast a slow response; when the event came first it finds no page left. A page
whose [event hook](#event-hooks) checks the login must list `logged_out` as safe: the
login is already revoked when it arrives, and the event is what ends its pages. A plain form POST
has no effects to raise the event with, so there only the timer ends the pages. End the pages of the
login (`{login_pages, Login}`) for a logout, and of the user for a ban or "sign out everywhere".

### Shared computers

Where several people use one browser, a logout has to leave nothing for the next one:

- **Keep signed-in pages out of the browser's cache.** A live route's page that used the session,
  or whose user a middleware named with `arizona_req:put_viewer/2`, is sent with `no-store` already
  (see [Session pages and the browser's cache](#session-pages-and-the-browsers-cache)). Send the
  header yourself with what a controller answers a signed-in user.
- **Call `arizona_req:clear_session/1` at the logout**, not `delete_session/2` for the user's key: that
  leaves everything else the session holds to whoever signs in next. Call it at a sign-in too,
  before `put_session/3`, so the new login starts with an empty session and, in store mode, a new id.
- **End the login's open pages**, as [Logout](#logout) does. A tab left open keeps its user until it
  reconnects, whoever has signed in in another tab. What was typed into it does not reach the next
  user (see [Whose page it is](#whose-page-it-is)).
- **Closing the browser is no logout.** The session cookie lives for `session_max_age`, 7 days by
  default, counted from the last write of the session. Set it shorter where people forget to sign out.
- **In cookie mode a logout only removes the cookie from this browser.** A copy of it stays valid until
  it expires. With a `session_store` the entry is deleted, so a copy resolves to nothing; so does a
  record of the valid logins, as `my_logins` above.

## Event hooks

Middlewares run at connect, navigate and patch, never on an ordinary event. A live route's
`on_event` option is a list of hooks `arizona_live` runs before every event of the page, the root's
or a child's, whoever calls `handle_event/4`:

```erlang
Hook(
    #{
        view_id := ViewId,
        handler := Handler,
        event := Event,
        payload := Payload,
        bindings := ViewBindings
    },
    Bindings
) ->
    {cont | halt, Effects}
```

Its types are `t:az:event/0` and `t:az:on_event_ret/0`.

- **What a hook is handed.** `Bindings` are the ones the route's middlewares produced at the last
  connect, navigate or patch. The live process keeps them in its own state beside the hooks, apart
  from every view's bindings: `mount/1` may omit a key and a handler may overwrite one, so a hook that
  took the user from the view's bindings could be told who is acting by the view it guards. A route
  without hooks keeps no copy, and its events pay one pattern match.
- **The view's bindings** are in the event, the target's own (the root's or the child's) as the event
  arrives, for a decision about that view: refuse its edits while it is `locked`. A child's event
  carries the child's bindings, never the root's, so a clause matching a key only the root has lets
  every child's event through: hand the key to the child as a prop when it must be covered. A hook
  only reads them; changing state stays with each view's `handle_event/3`.
- **Order.** The target view is resolved first: an id that names no view is dropped with its warning
  and runs no hook. Hooks then run in list order, and the first `{halt, Effects}` stops them.
- **Going on with effects.** `{cont, Effects}` allows the event, `[]` being no effect. The effects
  of all the hooks, in list order, come ahead of the handler's own in the reply. They go with an
  event that runs: when a later hook halts, only the halt's effects ship. An effect that raises an
  event runs the hooks again, so `{cont, [arizona_js:push_event(~"seen")]}` for every event loops
  without bound, the handler running each time: return `{cont, []}` for the event it raises. Leave
  the page with a halt, not from here: after a hook's SPA `navigate` (not a `full` one) the web
  client drops a `push_event` of the handler's, and a flash on the handler's own navigate goes to
  the hook's page.
- **A halt** runs no handler, changes no state and ships no op. `Effects` are the event's reply, and
  its reply ref is answered with or without them, so a client's pending state (`az-busy`, a
  server-owned control) settles as after any reply. A denied submit was sent, so an `az-form-reset`
  form resets.
- **Failing closed.** A hook that raises crashes the view before the handler runs (close `4500`; one
  that exits closes by its reason, as any exit of the live process, so `normal` or `shutdown` is
  `1000`). One that returns anything else raises `{bad_on_event_return, Hook, Value}`, whose message
  names both. A `{Module, Function}` naming nothing raises at the first event, not while the routes
  compile.
- **Replacement.** Hooks and bindings are one value, replaced together by a navigate, a patch (same
  handler or not) and a patch served as a replace because its bindings name another `id`. A
  navigation that puts no page on screen -- halted by a middleware, served as a full page load,
  failed before the live process was called -- leaves the page there with its own hooks.
- **Reconnect.** `arizona_live:start_link/5` takes the hooks, so they are in place before the page
  mounts. An event that beats a deferred resync waits for the mount, then is checked against the
  bindings the new upgrade's middlewares produced.
- **What it does not cover.** A halt refuses an event, not the page: pushes and `handle_info/2` go
  on. SSR, `arizona_static` and layouts have no events and ignore the option.

Write a hook as **checked unless listed as safe**, so an event added later is checked. This one looks
up the session the page was opened with:

```erlang
{live, ~"/admin", admin_page, #{
    middlewares => [{my_auth, require_user}],
    on_event => [{my_auth, check_event}]
}}

require_user(Req0, Bindings) ->
    {_Session, Req} = arizona_req:read_session(Req0),
    case arizona_req:get_session(Req, user_id) of
        {ok, UserId} ->
            SessionId = arizona_req:session_id(Req),
            {cont, Req, Bindings#{user_id => UserId, session_id => SessionId}};
        error ->
            {halt, arizona_req:redirect(Req, ~"/login")}
    end.

-spec check_event(az:event(), az:bindings()) -> az:on_event_ret().
check_event(#{event := ~"toggle_help"}, _Bindings) ->
    {cont, []};
check_event(_Event, #{session_id := Id, user_id := UserId}) ->
    case arizona_session_store_ets:get(Id) of
        {ok, #{~"user_id" := UserId}} -> {cont, []};
        _GoneChangedOrUnreadable -> {halt, [arizona_js:reload()]}
    end.
```

It needs a server-side record of the session: here the `session_store` env, set to
`arizona_session_store_ets`. With a cookie-only session there is nothing to look up
(`arizona_req:session_id/1` is `undefined`), so keep a record of your own and bind its id instead.

Check all that the middleware demands, not only that the session exists: `clear_session/1` deletes
it, but a sign-out by `arizona_req:delete_session/2` leaves it without its user, and a sign-in that
does not clear it first changes the user in place. A session's keys are binaries in the store:
`put_session(Req, user_id, _)` is read back as `~"user_id"`.

The bindings are as old as the last navigation and the socket never sees a cookie the browser gets
later, so look up by id whatever may have changed, and refuse when the lookup fails. When the session
gets a new id (`clear_session/1` then `put_session/3`), the page holds the old one:

- **Answer the `fetch` that rotated it with `arizona_js:reload/0`.** Otherwise the page's next event
  is refused, and its next `navigate` runs the middlewares on the old id, which sends a signed-in user
  to the login page. A `push_event` in that response is refused too, unless listed as safe; a safe
  event runs for anyone, a revoked session included, so its handler must be harmless.
  The user's other tabs hold the old id too, until they reload or reconnect: an event there is
  refused and reloads the page, a `navigate` goes to the login page.
- **Replace a record of your own last in the action, after any slow work.** From then on the page's
  next event is refused, and the reload cancels the response still on its way, with its new cookie:
  the user is signed out. A `session_store` rotation already happens as the response is sent.
- **Rotate in a controller, not in a middleware.** One that rotates after the id was bound leaves the
  hook an id that no longer exists, so every event is refused. One that rotates before the id is bound
  works at connect, but a `navigate` or `patch` commits no session, so after each of them the hook
  holds an id that was never stored.

The hook refuses the next event; the page stays open until there is one. To close a user's pages at
once, on a ban or a logout, see [Ending live pages](#ending-live-pages),
which also says why a ban needs the app's own record of valid logins rather than the session's entry.

**Choosing the effects of a halt:**

- **`arizona_js:reload/0`, only for a refusal that a fresh load settles.** The route's middlewares
  decide with the cookie the browser holds now: they redirect a signed-out user, or bind values the
  hook then accepts (a rotated session, another user). When the hook would refuse the new page as
  well, a page that raises an event as it mounts reloads in a tight loop.
- **Any other refusal needs another effect.** For a role check behind a login middleware, leave for
  a page this hook does not guard (loading one it does loops the same way), or load nothing:

  ```erlang
  check_admin(_Event, #{user_id := UserId}) ->
      case my_users:role(UserId) of
          admin -> {cont, []};
          _Other -> {halt, [arizona_js:navigate(~"/", #{full => true})]}
          %% or, staying on the page: {halt, [arizona_js:dispatch_event(~"denied", #{})]}
      end.
  ```

- **Never one that raises an event the hooks refuse.** `{halt, [arizona_js:push_event(~"denied")]}`
  loops without bound unless `denied` is listed as safe: each refusal raises the next. Tell the user
  with an effect that raises none, such as `dispatch_event/2` or `set_title/1`.
- **On a `?json` page, a full navigate.** Those clients skip `reload/0`, so the refused event would
  show nothing. Halt with `arizona_js:navigate(Path, #{full => true})`, `Path` a live route the user
  may open, such as the login view.

A hook runs in the live process, so a slow one delays the whole page. A check that belongs to one
event needs no hook: write it in `handle_event/3`.

`arizona_route` refuses a malformed option (`bad_on_event`) and the key on a route that is not
`live` (`on_event_not_live`) while the routes compile. A misspelled key is ignored, as for any route
option, and leaves the events unchecked.

## API -- `arizona_req.erl`

Opaque request abstraction backed by the transport adapter. Constructed via
`new/3(Adapter, Raw, #{method := ..., path := ..., qs := ..., request_id := ...})`; other fields are
lazy-loaded via the adapter's behaviour callbacks on first access and cached in the returned request.

**Accessors** (eager):

- `method/1` -- HTTP method (`~"GET"`, `~"POST"`, ...)
- `path/1` -- the logical route path, no query string. On a WebSocket SPA-navigate or upgrade
  this is the resolved route path (from `_az_path`), **not** the `/ws` transport path -- so it
  matches a plain HTTP GET to the same route on both transports
- `qs/1` -- the raw query string of that URL, without its `?`; `params/1` is the parsed form
- `scheme/1` -- the connection's own scheme (`https` only on TLS); what `check_origin/2` compares
  the `Origin` against, after folding in `X-Forwarded-Proto`
- `request_id/1` -- the ID the adapter generated for the request, in the logger metadata as
  `request_id`, in the line logging a page crash, and in the `x-request-id` header `flush/1`
  adds to every response (see "The request ID" in [adapters.md](adapters.md))
- `adapter/1` -- the `arizona_req` adapter module backing this request
- `raw/1` -- the native transport value the adapter wraps

**Accessors** (lazy, return `{Value, Req1}`):

- `bindings/1` -- route-pattern path bindings (a map keyed by binary names)
- `params/1` -- parsed query string as a proplist (a key or value holding a malformed escape such
  as `%G1` is kept as written on every adapter)
- `cookies/1` -- parsed cookies as a proplist
- `headers/1` -- request headers as a map
- `user_agent/1` -- the `User-Agent` header (pairs with `arizona_user_agent:browser/1` etc.)
- `body/1` -- the request body

**Response stash** (a live view and a middleware cannot reply directly, so they stash):

- `put_resp_header/3`, `put_resp_cookie/4`, `put_resp_status/2` -- accumulate onto the request
- `resp_headers/1`, `resp_cookies/1`, `resp_status/1` -- pure getters the transport reads at flush;
  `resp_cookies/1` only *builds* the cookie list, it performs no side effect
- `commit_session/1` -- called at response flush (by `flush/1`). In server-side store mode this
  is the write that persists the session, so the persist is **commit-on-success**: a handler that
  crashes after `put_session/3` leaves the store untouched
- `flush/1` -- what a server adapter calls once per response: commits the session and returns the
  header lines to add (stashed headers, then one `set-cookie` per cookie, serialized by
  `arizona_cookie:serialize/3`), whatever the response's shape
- `halt_reply/1` -- the `{Status, Headers}` of a middleware halt (redirect, else stashed status,
  else `403`), `flush/1`'s lines included

Every response a transport builds flushes the stash, the WebSocket upgrade included: a cookie, a
header or a session write a route middleware stashes during `arizona_ws:prepare/3` rides the
`101 Switching Protocols` (and, in store mode, commits to the store) exactly as it would ride a
page response. A navigate/patch frame has no HTTP response, so no cookie or header stashed there
is flushed (a flash has its own in-process carry instead).

**Other:**

- `set_raw/2` -- swap the native raw value, clear all lazy caches
- `call_resolve_route/4` -- invoke the adapter's optional `resolve_route/3` (SPA navigate)
- `redirect/2(Req, Location)` / `redirect/3(Req, Status, Location)` -- stash a 3xx redirect
  intent in the request. Transports pick it up on halt and translate uniformly (HTTP 3xx
  reply, or `arizona_js:navigate` effect on WS navigate)
- `halted_redirect/1` -- returns `{Status, Location}` if `redirect/2,3` was called, else
  `undefined`
- `location_kind/1` -- reads a `Location` as a browser will (leading C0/space trimmed, tab/LF/CR
  removed): `local` for a path on this origin (one leading `/`), the only form a SPA navigation
  follows; `external` for an `http`/`https` URL, a scheme-relative `//host` or `/\host`, or a
  relative path (resolved against the URL of the request it answers, as an HTTP `Location`
  is), which the transports send as a full load; `unsafe` for any other scheme, which never
  reaches the client
- flash (one-request): `put_flash/3` (set), `flash/1` (read) -- signed messages cleared on read;
  survive a full-page HTTP redirect (signed `az_flash` cookie) and a WebSocket SPA navigate
  (`arizona_socket` in-process carry, exactly-once, no cookie). The WS carry needs a destination
  that stays on the socket, so a navigate degrading to a full-page navigation splits by origin:
  a flash a **halting middleware** set is reproducible, and the socket sends the full navigation
  to the gated path instead of the target so the halt replays over HTTP and redirects with a
  real flash cookie; a flash an **in-view handler** set has no request-side generator and is
  dropped with a logged warning. `flash_out/1`, `consume_flash/1`, `seed_flash/2` are the
  transport-side plumbing
- session (durable): `put_session/3`, `delete_session/2`, `clear_session/1`, `session/1`,
  `get_session/2,3`, `read_session/1` -- encrypted state; a read does not consume, the response
  re-emits the cookie only on a write. `session_id/1` returns the opaque id in server-side store
  mode (`undefined` in cookie mode or before there is a session), so an app can record it to
  revoke later; `session_error/1` reports a store read failure, kept distinct from a genuinely
  absent session. A write to a session that was revoked meanwhile is dropped and sends no session
  cookie. One to a session that could not be read raises `{session_unread, Reason}` as the response
  is built, with the store untouched: read it first and check `session_error/1` before
  writing. A live route's page whose request used the session is sent with
  `cache-control: no-store`, see [Session pages and the browser's cache](#session-pages-and-the-browsers-cache)

### Session and flash cookie security

Both cookies are keyed off the `secret_key` app env (`arizona_crypto` warns below 32 random
bytes). Flash is **signed** (`arizona_flash`, HMAC-SHA256 + a baked-in TTL, so a cookie replayed
past its `Max-Age` is rejected rather than merely soft-expired); the session is **encrypted**
(`arizona_session`, AES-256-GCM) with an absolute expiry stamped inside, so a client can neither
read, forge, nor outlive it.

| App env | Default | Effect |
| ------- | ------- | ------ |
| `secret_key_previous` | `[]` | Rotated-out keys `verify`/`decrypt` still accept (signing uses `secret_key` only). Each must be a non-empty binary like the primary, else every sign, encrypt, verify and decrypt raises `secret_key_previous_invalid`: an empty key is a public constant. From an env var, write `{env, "OLD_SECRET_KEY", []}` (unset or empty resolves to `[]`), not a `~""` default, which resolves to `[<<>>]` |
| `session_max_age` | 604800 (7 days) | Session cookie `Max-Age` and the expiry baked into the ciphertext (or, in store mode, into the signed id) |
| `session_max_bytes` | 4096 | Cap on the **serialized `Set-Cookie` line** -- name + value + attributes, what browsers actually count. `arizona_session:encode/1` errors `{session_too_large, ...}` past it instead of letting the browser silently drop the cookie |
| `session_secure` | `false` | The session cookie's `Secure` flag |
| `flash_secure` | `false` | The flash cookie's `Secure` flag |
| `session_store` | unset (cookie mode) | An `arizona_session_store` module; must be set **before the app boots** (`arizona_sup` reads it at init) |
| `session_store_sweep_ms` | 60000 | `arizona_session_store_ets` periodic sweep interval (plus lazy expiry) |

`session_secure`/`flash_secure` default `false` **because a `Secure` cookie is silently dropped
over plain-HTTP dev** and a TLS-terminating proxy cannot be auto-detected -- set them `true` in
production. Enabling one also switches that cookie to its `__Host-` prefixed name
(`__Host-az_session` / `__Host-az_flash`), whose browser-enforced Secure + `Path=/` + Domain-less
rules close sibling-subdomain cookie tossing.

`arizona_session_store_ets` has no size bound. A session lives in it for `session_max_age` from its
last write, so a route that writes one for an anonymous visitor adds a row per request without a
cookie: a crawler that keeps no cookies makes one per page, each held for 7 days by default. Write a
session only once there is something to keep (a sign-in, a cart), or limit the rate of such requests
ahead of the app, shorten `session_max_age`, or use a store with a bound of its own.

### Session pages and the browser's cache

A live route's page whose request used the session goes out with `cache-control: no-store`.
Without it, Back after a logout shows the page from the browser's own cache: no request is made, so
no middleware refuses it. `private, no-cache` is not enough, as Chromium and Firefox show the
stored page on Back all the same.

- **Used** means that the session was read and held something, that it was written or cleared, or
  that its store failed. A visitor without a session keeps a page the browser may store, also on a
  route with `fetch_session`.
- **The app's own rule wins.** A `cache-control` a middleware stashes
  (`arizona_req:put_resp_header/3`) is sent instead, for one route or, in a shared middleware, for
  all.
- **An app that keeps its logins without the session** gets the header with
  `arizona_req:put_viewer/2`, which names the user of the page.
- **Not covered:** what a controller answers, and a middleware's halt. They set the header
  themselves. A page that shows a flash and uses no session can show it again on Back.
- **What it costs.** Back from another document loads the page from the server again. A `navigate`
  or a `patch` inside the app stays in one document, so Back between its pages works as before.
  What was typed into a page is gone with it when Back loads it again from another site.
- **A page reached by `navigate`** has the header of the document it was reached in. One loaded
  from a public route without a session can be kept by the browser, and Back then shows the
  signed-in page it ended on until the reconnect is answered. Read the session on such public
  routes too, and load the page after a sign-in rather than `navigate` to it.

## API -- `arizona_controller.erl`

Reply helpers for **controller routes** -- plain HTTP handlers (a verb tag like `{post, ...}`, or
`{match, ...}`) that the browser reaches through `arizona_js:fetch/2`. Because a controller answers
a real HTTP request, its response can carry a `Set-Cookie` (HttpOnly honored) that the WebSocket
transport cannot, which is what makes it the right place to rotate a session cookie while the page
stays put. The adapter dispatches the route through `dispatch/2`, which runs the middleware
pipeline (Origin check default-on) and then calls `Handler:Action/2` -- the `action` option,
default `handle` -- with the post-middleware `arizona_req:request()` and a context,
`#{state := State, bindings := Bindings}` (the route's `state` option and the bindings the
pipeline produced, such as `session` after `fetch_session`). The action returns
`{Reply, Request}`, and what the returned request carries (session, flash, cookies) is flushed
ahead of the reply's headers.

A reply is one of four kinds. A buffered `{Status, Headers, Body}` works on every adapter; a
`{stream, Status, Headers, Fun}`, a `{sendfile, Status, Headers, {Path, Offset, Length}}` and a
`{loop, Status, Headers, State}` (messages reach the controller's `handle_info(Msg, Push,
State)`, a client gone away as `{arizona_disconnect, Reason}`) are capabilities the adapter
declares (`arizona_server` `capabilities/0`): `dispatch/3` refuses one it lacks with
`{unsupported_reply, Kind, Adapter}` before the session commits, rather than degrade the reply.
Roadrunner and Cowboy have all four.

- `reply_effects/1(Effects)` -- a `200` whose body is the `{"e": [...]}` effects wire payload, the
  same shape the WebSocket sends. A fetch form auto-resets on this leg (`az-form-reset` fires only
  on a 2xx, and leaves a control the user changed while the request was in flight). Only a
  **full** navigate in it resolves a relative URL against the URL the response came from (after
  redirects), as an HTTP 3xx `Location` does; every other URL (an SPA `navigate`/`patch`, a
  nested `fetch` and that nested fetch's own `on_error`) is the page's and resolves against the
  document base, as on the WebSocket
- `reply_effects/2(Status, Effects)` -- the same with an explicit status. The `fetch` command
  applies response effects on **any** status, so an error leg returns a real `422`: the effects
  still run (inline validation) while the form's typed fields survive
- `reply_redirect/1(Location)` -- sugar for `reply_effects([arizona_js:navigate(Location)])`. A
  fetch-followed HTTP 3xx cannot drive a SPA navigation (`redirect: 'manual'` yields an
  opaque-redirect whose `Location` is unreadable), so a redirect is delivered as an effect. A
  `Location` that is not a path on this origin (`arizona_req:location_kind/1`) goes out with
  `full => true`, since `pushState` refuses another origin; a relative one loads in full, resolved
  against the URL the response came from (after redirects), as over HTTP -- not against the
  page that posted or its `<base href>`. An unsafe scheme (`javascript:`, `data:`) raises
  `{unsafe_redirect, Location}` rather than reach the client. An `http`/`https` URL to any site is
  followed, so check a `Location` taken from the request
  ([Values from users](#values-from-users))

The response is deliberately **effects-only, no ops**: a stateless controller holds no diff
snapshot to make ops from (hence the `accept: application/json` request header). To re-render the
**submitting** view, return an `arizona_js:push_event` -- the client relays it over the existing
WebSocket and the view re-renders through its own `handle_event/3`. To reach **other** views or
users, broadcast over `arizona_pubsub` with a topic scoped by user/session. Either way the view
renders from its own state; the response effects are for request-local imperative UI only.

The behaviour expects adapters to implement `parse_bindings/1`, `parse_params/1`,
`parse_cookies/1`, `parse_headers/1`, `read_body/1`, `scheme/1` against their native request
type. `scheme/1` reports the connection's own scheme (`https` only on TLS), which
`check_origin/2` compares the `Origin` against after folding in `X-Forwarded-Proto`.

## API -- `arizona_middleware.erl`

The request-to-bindings middleware pipeline. A middleware reduces a request into the plain
bindings a `mount/1` handler consumes, keeping the live process and handlers free of any
request/transport coupling.

- `apply_middlewares/3(Middlewares, Req, Bindings)` -- threads a request and bindings map through
  a list of `middleware()` left-to-right, returning `{cont, Req1, Bindings1}` or `{halt, HaltReq}`;
  stops on the first halt. Run by the HTTP and WS transports before mounting a view.
- `extract/1(Keys)` -- builds a middleware copying selected request data into bindings so a
  handler reads it with `?get(Key)`. Keys: `path_bindings`, `params`, `headers`, `cookies`,
  `body`, `method`, `user_agent`. Being a call rather than a term, it is writable only where
  routes are declared in Erlang; a route declared in `config/sys.config` is parsed by
  `file:consult/1` and must name a 2-arity wrapper (`{my_app_mw, path_bindings}`) instead.
- `put_request/2` -- escape-hatch middleware exposing the whole request under the `request`
  binding for lazy access; prefer `extract/1` for specific data.
- `fetch_flash/2` / `fetch_session/2` -- read the flash (consuming) / session (non-consuming)
  cookie into the `flash` / `session` binding. Opt-in; both run on the GET render and the WS
  upgrade, so a live view is seeded at mount.
- `check_origin/2` -- CSRF Origin check (see `arizona_origin`); the router prepends it to
  `live`/controller routes by default.

### Guarding a page

Put a page's access check in its route's `middlewares`. They run for every way in: the page
request, the WebSocket upgrade, and each navigate or patch.

A rule on the request path that runs outside Arizona (a reverse proxy's `location`, a WAF, a
middleware of the server itself) cannot guard a live page:

- **The WebSocket reaches every live route.** An upgrade names its page in the query
  (`/ws?_az_path=/admin/settings`), and a client on a public page can send a navigate frame for
  `/admin/settings`. The rule sees a request for `/ws`, or no request at all.
- **One route answers several paths.** Empty segments, `.` segments and a trailing slash are
  ignored and escapes decoded, so `//admin/settings`, `/admin/settings/`, `/./admin/settings` and
  `/%61dmin/settings` are all `/admin/settings`. A page load with a repeated or a different trailing
  slash is redirected to the declared form; the other spellings, and a navigate frame, are not.

The second point holds for controller and asset routes too, which redirect nothing, and for a step
that compares `arizona_req:path/1`, which is the path as the client sent it: one that asks for a
login when the path is `/admin` lets `/%61dmin` through. Attach the gate to the
routes it protects instead of testing the path:

```erlang
Admin = #{middlewares => [{my_auth, require_admin}]},
[
    {live, ~"/", home_page, #{}},
    {live, ~"/admin/settings", admin_settings_page, Admin},
    {post, ~"/admin/settings", admin_settings_controller, Admin}
]
```

Only `live` and controller routes run steps; the listener refuses to start with one on any other
route (`middlewares_not_run`). Serve files that need a check from a controller, and keep them
outside every `asset` directory: a guarded route inside one does not cover a link to its files, nor
`x.pdf.gz` beside a guarded `x.pdf`. Gate the live routes rather than the `ws` route they connect
through, and give an `mcp` route its `auth` option (see [mcp.md](mcp.md)). A page already open when
access is taken away is a separate case: see [Ending live pages](#ending-live-pages) and [Event
hooks](#event-hooks).

## Testing an app -- `arizona_test`

A login check takes a request, so a test of one needs a request.
`arizona_test:request/1` builds it, from only what the test is about:

```erlang
visitor_is_sent_to_login(Config) when is_list(Config) ->
    Req = arizona_test:request(#{path => ~"/admin/settings"}),
    {halt, Halted} = arizona_middleware:apply_middlewares(admin_steps(), Req, #{}),
    ?assertEqual({302, ~"/login"}, arizona_req:halted_redirect(Halted)).

admin_gets_in(Config) when is_list(Config) ->
    Req = arizona_test:request(#{path => ~"/admin/settings", session => #{role => admin}}),
    ?assertMatch({cont, _, _}, arizona_middleware:apply_middlewares(admin_steps(), Req, #{})).

admin_steps() ->
    [{arizona_middleware, fetch_session}, {my_auth, require_admin}].
```

A controller action takes the same request, and its context as a map:

```erlang
Req = arizona_test:request(#{method => ~"POST", body => ~"name=Ada"}),
{{200, _Headers, _Body}, _Req} = my_controller:handle(Req, #{state => #{}, bindings => #{}}).
```

- **Fields**: `method`, `path`, `qs`, `bindings` (the path's captures), `headers`, `cookies`,
  `body`, `session`, `flash`, `scheme`, `peer` and `request_id`, each with a default. A name it
  does not know, and a value no server would hand over (`path => ~"/x?a=1"`, a binding `42`), raise
  an error that says so.
- **`session` and `flash` need no `secret_key` and no cookie.** They read back as in the app: only
  once a step such as `fetch_session` read them, so a test fails for a route that forgot it, and
  under binary keys. An atom value in a flash, and in a session kept in the cookie, is a binary
  then: `role => admin` above reaches `require_admin/2` as `~"admin"`. With a
  `session_store` the session is really put into that store, which the test must have started, so a
  revocation or a logout reaches it: give what the app writes at a login.
- **What can fail**: `body => {error, too_large}` is a body that cannot be read, and with a
  `session_store` `session => {error, Reason}` a store that cannot.
- **The Origin check** a route runs by default is `{arizona_middleware, check_origin}`. The
  request's `host` is `localhost`, so `http://localhost` is its own origin.
- **It is no server.** Routes are not matched: the test gives the `bindings`, and runs the steps
  it names. Code that hands `arizona_req:raw/1` to a function of the server (`roadrunner_req`,
  `cowboy_req`) needs a request the adapter's own `new/1` built.

The conformance suite sends a request to each server adapter and compares what `arizona_req`
reads from it with a test request of the same fields.

## API -- `arizona_http.erl`

Shared HTTP render pipeline that serves an Arizona view as the initial page response. Wraps the
native request in an `arizona_req:request()`, runs any route middlewares, and calls
`arizona_render:render_view/2` (`render_view_to_iolist/2` paired with the document's media
type). The transport handler translates the returned result into its native reply shape.

The page carries the `az-*` names proven to hold commands (`arizona_event_attrs:embed/2`, the
render target's `embed_attrs/2`: an `?html` page gets `<script type="application/json"
id="arizona-attrs">` as its body's last child, even when the set is empty, so an element injected
ahead of it in the normal flow is never the client's last match), the same set the socket's
connect frame delivers. The client runs a command only under a proven name, and that frame lands
a round trip after the socket opens, so without the embedded set a click or an HTTP-form
`az-submit` in between would find no proof.

Where it goes is read from the document's **end** only: `arizona_html:embed_attrs/2` walks
the rendered iolist from the right for its last 64 bytes, copying only the spines of the lists
on the path to them, and when they are `</body>` followed by nothing but whitespace and at
most one `</html>` (ASCII case-insensitive), inserts the script before that `</body>`, so the
document stays valid HTML.
Any other ending -- a fragment (a page with no layout), a comment or other content after
`</body>`, whitespace past the 64 bytes -- gets the script appended after the document, where the
HTML parser's "after body" recovery still makes it the body's last element. The page is neither
flattened nor searched: a `</body>` before the end (text, a comment, a raw-text element, a data
island, `?raw` markup) is never read, and escaped content cannot produce the one at the end. Both
placements leave the script the document's last element, which is what the client's "last
match" rule needs. How the body was written does not matter (a layout or the page, nested
layouts, a helper, a `?stateless` component, a layout dropping or repeating the page): only the
bytes are read. It does not stop a forged set:
`?raw` is trusted markup, and untrusted markup spliced through it can inject its own embed
followed by an unclosed `<!--` (or a raw-text or RCDATA element left unclosed, e.g. `textarea`,
`title`, `style`, `script`, `xmp`, `iframe`, `noembed`, `noframes`, `plaintext`, or `noscript`
with scripting on), which swallows the real one, so the forged set is the last match. Under a
strict CSP that blocks the injected markup's own scripts, the allowed client then runs its
`az-*` data as commands. A `?json` page has nowhere to embed and waits for the connect frame.

**One URL per page.** The router ignores repeated slashes and a trailing slash, so `/docs`,
`/docs/` and `//docs` all match one route. The form the route is declared with is the page's URL,
and `reply/3` answers a page load on another one with a `308` to it, the query string kept as sent,
before the route's middlewares run:

| Declared | `/docs` | `/docs/` | `//docs` |
| -------- | ------- | -------- | -------- |
| `/docs` | served | to `/docs` | to `/docs` |
| `/docs/` | to `/docs/` | served | to `/docs/` |
| `/docs/*rest` | served | served | to `/docs` |

A `*name` stands for any path, so such a route declares no ending: its pages answer with the slash
and without, and only repeated slashes redirect. For one URL there, name it in a `<link
rel="canonical">`.

Only slashes are judged. The router also decodes escapes and ignores `.` segments, and a path spelled
so (`/%64ocs`), which no link writes by accident, is served where it is.

Only a page load is redirected. Controllers, assets, `mcp` and `reload` routes, navigates and
patches answer on every spelling, and `render/3` never redirects. The redirect carries
`cache-control: no-cache`, since a browser that reused it unchecked would loop once the route is
declared the other way. A path holding a dot segment, a backslash, a `#`, a space or a control
character, which no browser sends, is served where it is, because a client would read it
differently as a location.

What to watch for:

- **A proxy that wants the other ending loops.** nginx with `location /docs/ { proxy_pass
  http://app; }` redirects `/docs` to `/docs/`: declare the route `/docs/`. The same goes for a
  proxy that rewrites the path to add a slash and for a middleware that redirects to add one.
- **A proxy that doubles the first slash loops on every page.** `proxy_pass
  http://app/$request_uri;` sends `//docs` for `/docs`. No route can fix it: write
  `http://app$request_uri`.
- **A proxy that strips a prefix** (`location /app/ { proxy_pass http://app/; }`) sends the page
  without it, so a redirect leaves the prefix. A live page does not connect there either: the
  socket asks for the browser's path, which names no route.
- **A site that used to redirect to the slash** may have left that `301` in a visitor's browser,
  which then loops with a route declared without one. Declare it with the slash.
- **Relative links** resolve against the URL on screen: `intro` is `/docs/intro` on `/docs/` and
  `/intro` on `/docs`. Write in-app links in the declared form: a navigate serves any spelling and
  leaves it in the address bar. Reloading such an entry goes through the redirect, which drops its
  history state.
- **While a deploy that changes a route's ending rolls out**, a visitor can bounce between old and
  new nodes until it ends.

- `render/3(Handler, Req, Opts)` -- returns one of (each threads the request back so the
  transport can flush any middleware-stashed response headers/cookies):
  - `{halt, Request}` -- middleware halted; the transport decodes the stashed redirect
    (`arizona_req:halted_redirect/1`) or status off the request via
    `arizona_req:halt_reply/1`, which answers a halt carrying neither with `403`
    (one default for pages, controllers, and the WS upgrade alike)
  - `{ok, resp_status(), ContentType, iolist(), Request}` -- rendered page body; the status
    defaults to 200, but a view or middleware may stash a non-200 (e.g. 401). `ContentType` is
    the document's media type, answered by its render backend's `content_type/0` (HTML for an
    `?html` view, `application/json` for a `?json` one)
  - `{error, 500, ContentType, iodata(), Request}` -- a crash in a middleware or the render, or
    (on a listener serving a reload route) a stashed hot-reload error, logged with
    `request_id=<Id>` in its text, the request carrying `cache-control: no-store` (replacing a
    stashed one). The line names the binding keys and leaves their values out, as every crash
    line core writes does (see [What a crash writes to the log](#what-a-crash-writes-to-the-log)).
    With no listener `error_template` the body is plain text naming the ID
    (`arizona_error:error_text/1`), never the crash. A named template is handed the route
    bindings, `request_id` and the whole crash as `error_info`; core's
    `arizona_error_template` asks the crashed route's render backend (`-arizona_targets` on its
    handler) for its `error_template/1` report, and answers the plain-text crash report
    (`arizona_error:crash_text/2`) when that backend cannot be told. A template that crashes or
    returns neither a template nor `{ContentType, Body}` is logged and the ID-only plain text
    served. `reply/3` turns a crash in its flush (which
    commits the session) into a 500 with no stashed cookie or header

`arizona_roadrunner_http` consumes this helper and maps the three result shapes into roadrunner's
reply tuple.

## What a crash writes to the log

What users type, the session and the request reach a crash through its reason and its arguments.
So the log says what went wrong and where, and leaves the values out (`arizona_error:loggable/2`,
for pages, live processes, WebSockets, MCP and, through the adapters, controllers):

| The app's code | In the log |
| -------------- | ---------- |
| `#{~"name" := N} = Payload` | `{badmatch, #{~"email" => redacted, ~"password" => redacted}}` |
| `{ok, _} = {error, enoent}` | `{badmatch, {error, enoent}}` |
| `{ok, _} = {error, ~"no such user"}` | `{badmatch, {error, redacted}}` |
| `error({no_such_user, ~"ada"})` | `{no_such_user, ~"ada"}` |

- **What Erlang puts into an error by itself** (`badmatch`, `case_clause`, `badmap`, `badfun` and
  the like) keeps its atoms, the form of a tuple and the names of a map that read like one: a map
  can be keyed by e-mails or tokens. So does what a `gen_server` or a `gen_statem` of the app
  returned wrongly, `{bad_return_value, Value}` and the like. Numbers are hidden too, but for a
  controller on Roadrunner, whose log keeps those of up to nine digits.
- **What the app raises, throws or exits with in its own words** is written as it is, so keep
  secrets out of it. Hidden even there: a request, with what was read from it beside it, a cookie or
  authorization header, a missing key that does not read like a name, and what a session store
  raises.
- **An exception of Elixir code** keeps its name, its message and its atoms, and its other fields
  lose their values: `Jason.DecodeError` holds the whole body. The message is the text of whoever
  raised it, and some repeat what they were given, such as the one of `Date.from_iso8601!/1`. Its
  sister without the `!` returns an error that doesn't.
- **The stack trace** has the number of arguments, not the arguments.
- **`redacted`** is a hidden value, and `'...'` a cut one: a term is written 20 levels deep and up to
  1000 elements, since printing a deeply nested one takes the square of its depth.

### Seeing the values

With the dev reloader on, the log shows the values. Without it, one setting does:

```erlang
{arizona, [{log, #{redact => false}}]}
```

What a controller throws reaches the server's middlewares around it whole, with or without the
setting, as one of them may answer with it. What none of them catches is cleaned for the log. On a
Cowboy listener that Arizona didn't start, such as Nova's, the middlewares are not Arizona's to run:
there they get it without the request and the cookies, with the setting too.

`redact` is `true` when it is not set and the reloader is off. An explicit value wins over the
reloader, either way. Another key in `log` stops the start. The whole request can stand in the log
then, with its cookies, so it is no setting for production. `arizona_roadrunner` passes it on to
Roadrunner's own option `log`; one in `proto_opts` wins there for what Roadrunner writes.

### What the app still gets

Only the log is redacted. An `error_template` gets the whole crash, and a `try` in the app's code
catches it as it was raised. Roadrunner's `request_exception` event gets the values of a failed match
too, but not what is hidden even in the app's own words, nor the arguments.
To log a value on purpose, catch the error where you know what is in it:

```erlang
handle_event(~"import", #{~"file" := File}, Bindings) ->
    try my_import:run(File) of
        Count -> {Bindings#{count => Count}, #{}, []}
    catch
        error:{badmatch, {error, {line, Line, Why}}} ->
            logger:error("import stopped at line ~b: ~ts", [Line, Why]),
            {Bindings#{failed_at => Line}, #{}, []}
    end.
```

Two places get what the log gets, since OTP prints the very reason a process ends with: a process
of the app that links or monitors a live page's process, and Cowboy's stream handlers and metrics.
With `redact => false` they get the whole.

A process of the app's own is the app's: when a `gen_server` crashes, OTP writes its last message
and its state, so a form that was sent to it is in that report. Its `format_status/1` can leave them
out.

## API -- `arizona_ws.erl`

Transport-agnostic upgrade bootstrap for WebSocket handlers.

- `prepare/3(QS, Adapter, AdapterState)` -- accepts the pre-parsed upgrade query string
  (`[{binary(), binary() | true}]`), reads the `_az_path`, `_az_reconnect`, `_az_fps_follow`, and
  `_az_caps` framework keys (`_az_caps` is a JSON object of native-shell capabilities; an
  undecodable or non-object value is treated as "no capabilities" rather than crashing the
  upgrade), strips them to compute the user-visible query string, resolves the target route via
  the adapter's `resolve_route/3` callback, runs middlewares, and returns:
  - `{halt, az:request()}` -- middleware blocked the upgrade; caller extracts the native raw
    via `arizona_req:raw/1` to emit its transport response
  - `not_found` -- the client-supplied `_az_path` did not resolve to a live route; the caller
    rejects the upgrade with `404` (never crashes on the attacker-controllable path)
  - `{cont, State}` -- `State` is a map carrying `handler`, `bindings`, `on_mount`, `on_event`,
    `layouts`, `req`, `reconnect`, `fps_follow`, `capabilities` that the caller threads into `arizona_socket:init/4`

- `upgrade/3(QS, Adapter, AdapterState)` -- `prepare/3` folded into the answer to the request:
  `{reply, Status, Headers, Raw}` for a halt or an unknown path, else `{upgrade, Headers, State}`.
  A client that sends `_az_refusal=1` gets a refusal as `{upgrade, Headers, State}` too, whose
  `init/1` closes `4502` (see [A refused reconnect](#a-refused-reconnect))
- `init/1(State)` -- starts the socket for an upgraded connection, or closes it for a refused one

`arizona_roadrunner_ws` collapses to a few lines that call `parse_qs`, invoke
`arizona_ws:upgrade/3`, and wire the result into roadrunner's callback contract.

## API -- `arizona_static.erl`

Offline static-site generation -- renders route handlers to HTML files with no server, live
process, or WebSocket (built on `arizona_render:render_view_to_iolist/2`).

- `generate/2,3(OutDir, Specs[, DefaultOpts])` -- renders each spec under `OutDir`, writes the
  HTML files, and returns `{Written, Failed}` (the paths plus `{Spec, Reason}` for any spec that
  failed -- a `mount`/`render` crash, a non-map `Opts`, a collection's file or directory that does
  not load, a file the batch already wrote, or a write error; one failure does not stop the batch).
  A spec is `{Handler, Outfile}` or `{Handler, Outfile, Opts}`; `Outfile` is
  joined onto `OutDir` (an absolute `Outfile` bypasses it and `..` segments are honoured: it is the
  caller's own path, not untrusted input). In place of `Outfile`, a collection
  (`#{dir, match, load}`) renders one page per file of `dir`, a path or an `asset` route's
  `{priv_dir, App, Path}`: `load` turns a file into the page's
  bindings, `docs/forms.md` is written to `docs/forms/index.html`, and each page also gets
  its URL `path` and the `pages` of the whole collection. Core reads no file format; that is
  the loader's.
  `Opts` (and the optional `DefaultOpts`, which each spec's `Opts` override) is the offline subset
  of `t:arizona_live:route_opts/0` (`bindings`/`on_mount`/`layouts`; no `middlewares`, and
  `on_event` is ignored: a generated page sends no event). The client
  `<script>` lives in the layout: a pure-static page loads `arizona-static.min.js` and calls
  `start()` instead of `connect('/ws')`, and browser-side commands (`?local`, toggles, dialogs,
  PiP) run with no server. Each page is handed its proven names, an empty set too -- what
  an HTTP-rendered live page embeds the same way -- through its target's
  `embed_attrs/2` renderer callback: HTML embeds them as
  `<script type="application/json" id="arizona-attrs">`, the body's last child, and
  `start()` delegates exactly those. The callback is optional: a target with no client script
  to read the names (a terminal) leaves it out and its page is written as rendered.

**Navigating between generated pages.** An `az_navigate`/`az_patch` link or a `navigate`/`patch`
command fetches the next page's file and swaps its view in, so the layout's DOM and state survive.
That is right only when a load would have rendered the same layout, which the generator knows and
the client could not tell cheaply: `arizona_static` renders the layouts around a view with a random
mark at each end, splits the document there (no second render, and no search for bytes the page
might repeat), and hands `{Before, View, After}` to the target's optional `embed_static_page/2`.
HTML hashes `Before` and `After`, the `<head>` left out, into `data-shell` on the names element; a
target with `embed_attrs/2` alone gets the document there, as does a page whose layout drops or
repeats the view, and neither ever swaps. A view whose root carries no `az-view` (one a helper
returns, as the compiler marks only a root written in `render/1`) gets no hash either, since the
client would take a child's marker for it. The head stays out because pages differ there by design:
the client replaces the title, the named, `property` and `itemprop` metas, the canonical,
`alternate`, `prev` and `next` links and the JSON scripts, and requires every other element to be
equal. It compares the head as it is when the client starts, so a script that adds any element to
it earlier makes every page load. So does an `<img>` in the head, a tracking pixel in a `<noscript>`
included: it ends the head for the parser, so put it in the body.

Anything else loads the page: another shell or head, another policy header, a script or a
declarative shadow root in the view (both need the browser's own parser), a status other than `200`,
a redirect, another media type, a failed fetch, a popped-out root view, a browser without the
Navigation API. The page is fetched before the browser is told of the navigation, so a quick one
never shows the tab as loading; past 200 ms the navigation starts without it, and the browser shows
the new address and the loading tab as for any slow link. A newer navigation gives up the one still
waiting. Whichever way a page ends up loaded, it gets a document of its own, so Back from it is a
real navigation even where no client answers (a 404 page). The entries app code pushes on a page stay
that page's, after a reload too (kept in `sessionStorage`; without it, those whose URL differs only
in its query): Back and Forward among them fetch nothing. `?local` values start at the new page's
initial, as on a live navigate, hooks are destroyed and mounted, and the event names of every page
visited stay proven. Unlike a live page's, Back and Forward do not replay a link's `az_transition`.

A document runs under the `Content-Security-Policy` and `Permissions-Policy` it was loaded with,
whatever is swapped into it, so a page the host sends with others is loaded. A document cannot read
its own headers: the first navigation asks for them once, beside its page, from the HTTP cache at
any age (the host is asked only when the cache holds nothing). When they cannot be told, every page
is loaded.

## Roadrunner handlers

- `arizona_roadrunner_http.erl` -- thin HTTP handler. Delegates the pipeline to
  `arizona_http:reply/3` and translates its result into roadrunner's `{Response, Req}` reply shape
- `arizona_roadrunner_ws.erl` -- thin WebSocket handler. Delegates the upgrade to
  `arizona_ws:prepare/3`, flushes the middlewares' stash onto the 101, and forwards
  frames to `arizona_socket`. Translates `arizona_socket:result()` to roadrunner
  return tuples

## Data flow

**SSR (HTTP):** `arizona_roadrunner_http:handle/1` wraps the native req in an
`arizona_req:request()` and delegates to `arizona_http:reply/3`, which redirects a path not in the
declared form (see "One URL per page") and otherwise calls `render/3`: it runs any route middlewares
(`arizona_middleware:apply_middlewares/3`), then calls `arizona_render:render_view(Handler, Opts)`
where Opts may contain `layouts => [{Mod, Fun}]`, `bindings => map()`, and `on_mount => [...]`.
`render_view/2` mounts the page via `arizona_stateful:call_mount/2`, applies `on_mount` hooks,
renders to page HTML, then optionally injects the rendered page into mount bindings as
`inner_content` -- as an opaque nested template, not iodata (see **Slots** below) -- and passes the
bindings to the layout's `render/1`. A layout is a stateless HTML shell (DOCTYPE, head, body,
scripts) with no markers or `az` attributes: `?inner_content` is itself what marks the whole layout
`az-nodiff`, so an explicit `az_nodiff` attribute is redundant and no layout fixture in the repo
writes one. A `?stateful` inside a layout is a **render-time error** (`stateful_in_layout`): layouts
render on the request-free SSR path, which has no `views` accumulator, so the child is mounted and
discarded while its `az-view` marker -- baked into the module's compiled statics, so it cannot be
stripped here -- still reaches the DOM naming a view the server never registered. The check is at
render rather than compile time because the disqualifying property is the *path*, not the template:
a `?stateful` under a user `az-nodiff` renders on the live path, is registered, and works. Use
`?stateless` for layout chrome; chrome that must stay live across navigation belongs in a view the
routes share, linked with `az_patch`. A layout must share the page's render target
(`cross_target_layout` otherwise): the page reaches it as a backendless template, which the
nested-template target check waves through. A `?json` document, like a `?json` view, must
have a single root node (`multi_root_layout` otherwise): a JSON document is one JSON value, and
several top-level nodes would be served comma-joined. Only the final document root counts, so a
multi-root layout wrapped by a single-root one renders; a layer that adds no node of its own
(`?inner_content` returned bare, `?json([?inner_content])`) passes the wrapped root through. The
parse transform stamps the shape (`multi_root`, a literal list of several nodes at any depth of
nested lists) when the backend's `single_root_document/0` asks for it, and the render threads the
document root through the layers, since only the route config says which functions are layouts.
Roots known only at runtime are not judged, nor is a layout with no node (`?json([])`, an empty
document). `?html` and `?terminal` layouts may have several roots. `layouts` is always a list,
applied outermost-first
(`[Root, Section]` produces `Root(Section(Page))`); an empty list renders the page directly, with no
wrapper. Route config provides `bindings`, `on_mount`, `on_event`, `layouts`, `middlewares`, and
`check_origin` -- the single canonical `t:arizona_live:route_opts/0`. URL data (path
bindings, query params) does NOT flat-merge into Bindings -- a route opts into
`arizona_middleware:extract/1` middlewares (or `arizona_middleware:put_request/2`) to project what
its handler needs. Middleware halts that call `arizona_req:redirect/2,3` surface as a `{redirect,
Status, Location}` result that the transport emits as a 3xx reply.

**WebSocket mount:** `arizona_roadrunner_ws:handle/1` delegates to `arizona_ws:prepare/3`, which
reads the framework query keys -- `_az_path`, `_az_reconnect`, `_az_fps_follow`, `_az_caps` (and
`arizona_ws:upgrade/3` reads `_az_refusal`, see [A refused reconnect](#a-refused-reconnect)) --
resolves the route, runs middlewares (so the Origin check gates the upgrade too), and returns the
state for the transport to hand to `arizona_socket:init/4`. The socket calls
`arizona_live:start_link/5` (passing `self()` as transport PID, the route `on_mount` hooks, and the
connection context `#{capabilities, reconnect}`) then `arizona_live:mount/1`. Mount establishes the
server-side snapshot (matching SSR). Returns `{ok, ViewId}` where ViewId comes from
`maps:get(id, MountBindings)`.

A **flagged reconnect** (`_az_fps_follow=1`, which the worker sets on every reconnect open) defers
that whole mount+render until the client's promised `cached_fps` frame arrives, so the resync
`OP_REPLACE` dedups its statics against the announced fingerprints -- see `arizona_socket:init/4`
above for the full handshake and its 1 s backstop.

Handlers detect the connected context via the `?connected` macro (delegates to
`arizona_live:connected()`), which reads a process-dictionary flag set in `arizona_live:init/1`;
`?reconnected` (`arizona_live:reconnected()`) additionally distinguishes a re-opened socket from a
first connect, so a **one-shot** command (`notify`, `focus`) can be gated with `?connected andalso
not ?reconnected` while a **declarative** one (`set_title`, `fullscreen`) is re-asserted on every
connect. The flag is per live process and describes the current page's mount: a `navigate` after a
reconnect clears it, since the page it mounts is new to this connection, and a same-handler `patch`
keeps it with the view (a `patch` to a different handler degrades to a navigate and clears it). For
post-connection effects, handlers use `?send(arizona_connected)` in mount and handle it in
`handle_info/2`.

**Server push (`handle_info`) -- per-view routing:** Messages sent via `?send(Msg)` /
`arizona_live:send(ViewId, Msg)` are tagged as `{arizona_view, ViewId, Msg}` and routed to the
correct handler's `handle_info/2` -- root or child. The root view ID is matched from
`#state.bindings`, children from the views map. Unknown view IDs crash with
`{unknown_view, ViewId, Msg}`. Plain untagged messages (`Pid ! Msg`) route to the root handler for
backward compatibility. Delayed sends use `?send_after(Time, Msg)` /
`arizona_live:send_after(ViewId, Time, Msg)`. PubSub subscriptions use `?subscribe(Topic)` /
`?unsubscribe(Topic)`. After `handle_info/2` returns, the template is re-rendered and diffed, and
ops+effects are sent as `{arizona_push, RootViewId, Ops, Effects, Observed, SentAt}` to the
transport PID.

**Events:** Client sends `[target, eventName, payload]` over WebSocket. `arizona_roadrunner_ws`
dispatches to `arizona_live:handle_event/4`. The gen_server checks the views map -- if target is a
known child view, dispatches to child; otherwise dispatches to root handler. Returns
`{ok, Ops, Effects}`. Ops are scoped with `"viewId:target"` format. The response is sent as a JSON
envelope `{"o": scopedOps, "e": effects}`, or not at all when the event changed nothing. A client
that waits on the reply appends a reply ref (`[target, eventName, payload, ref]`): the envelope
then carries `"r": ref`, and an event that changed nothing is answered by `{"r": ref}` alone. The
web client tags an event whose reply something waits on -- a view transition, the server-owned
controls it carries, or the `on_repeat => drop` guard of a `push_event` -- with one ref shared by
all of them.

**SPA navigation + unmount:** Client clicks `[az-navigate]` link -> JS intercepts, calls
`history.pushState`, sends `["navigate", {path, qs}, ref]` over WebSocket. `arizona_socket`'s navigate
handler resolves the new route via the adapter, then runs the new route's middlewares (lifecycle
parity with HTTP init and WS upgrade). If middleware halts with `arizona_req:redirect/2,3`, the
socket emits `[arizona_js:navigate(Location, #{replace => true})]` as a client effect -- no
`arizona_live:navigate` call happens; the browser **replaces** the gated URL it already pushed
(an HTTP 3xx never leaves it in history either, so Back does not bounce off the gate) and the
follow-up navigate frame runs middleware again on the redirect target. That needs a `Location`
that is a path on this origin (`arizona_req:location_kind/1`); any other -- an identity
provider -- cannot be SPA-navigated, so the socket instead has the browser load the gated path
over HTTP, where the same halt is a real 3xx that also carries any cookie the middleware set
before redirecting (the gate's middlewares run twice, the cost the flash replay already pays).
An unsafe-scheme `Location` takes the same road, so it never reaches the client. Every full load the
socket degrades a navigate/patch frame to (no live route, a layout change, these halts, the flash
replay) carries `replace => true` and runs as `location.replace`: it finishes a navigation the
client already recorded. The exception is a load of the very page the frame asked for, which loads
the entry the navigation pushed (see "Reconnecting to the page on screen"). On `cont`,
`arizona_live:navigate/5` is called. Before mounting the new handler it cancels every pending
`send_after` timer (`cancel_pending_timers/0`, over the whole `$arizona_timers` registry) and then
unmounts the outgoing page **children first, then the root** (`unmount_removed_views/1` over the old
views map, then `arizona_stateful:call_unmount/2` on the old root). Discarding the page is a
removal, so it unmounts exactly like a diff removal does, and `terminate/2` uses the same order for
any exit reason -- every child's `unmount/1` runs while the root is still mounted, and no handler
has to propagate unmount by hand. Note the guarantee is against the root: `views` is flat and walked
with `maps:foreach`, so nested views unmount in key order, not parent-before-child. Then the new
handler is mounted and gen_server state is reset. The mount runs in a `handle_continue/2` from a
state whose snapshot and views are cleared, which is what `terminate/2` reads as "nothing mounted",
so a new mount that raises exits the process without unmounting the old page a second time. Returns
`{ok, NewViewId, PageHTML, Observed}`. The WS handler sends one frame: the old page's pushes queued
ahead of the live process's barrier, their ops first, then `[OP_REPLACE, OldViewId, PageHTML]`
(their effects are dropped with a log line, see `handle_info/2` above). Browser back/forward also
triggers navigate via `popstate`.

**The page-swap window is closed by the client.** The server replaces the root while handling the
navigate frame, but the old DOM stays on screen until the `OP_REPLACE` arrives, and an event sent
from it in between is dispatched by view id alone -- to the *new* root, which often shares the id
(`page`), where it either crashes on an event it does not handle or runs the old page's intent.
The server cannot protect itself without a wire change: frames are handled in order, so by the
time the stale event is read the replace has already happened, and the event carries nothing that
tells it from one sent after the client applied the swap (dropping the root id for "a while" would
eat legitimate events from the new page). So the web client drops every view event raised between
posting a `navigate` and its reply -- the frame carrying the navigate's reply ref back (its
`OP_REPLACE`, or a navigate effect: a full-page load, where the server kept the old view, or a
redirect, which is itself a navigate and re-arms), or a reconnect's resync `OP_REPLACE` (after
which a navigate still owed is usually sent again and re-arms, see "Reconnecting to the page
on screen") -- exactly as a full page load would. The window holds the refs of the navigates in
flight, so back-to-back navigates keep it open until the last reply, and a frame carrying no
navigate's ref settles none: an old-page push carrying a navigate effect ahead of the reply, or the
`OP_REPLACE` of a patch the server degraded to a replace, answers something else. A dropped event is
logged by name. A `patch` does not arm the window: it usually keeps the view, and the client cannot
know ahead that the server will degrade a cross-handler patch to a replace, so that case keeps the
window. A debounced or throttled event the old page raised (before the navigate or inside its
window, or before a patch the server degraded to a replace) is dropped when it fires after the new
page is on screen. The native clients (Android/iOS) do not gate yet.

**Reconnecting to the page on screen.** A reconnect always dials the page the DOM holds, never the
address bar: the resync is an `OP_REPLACE` of that view, by its id, so dialing a page the DOM does
not hold would mount a view whose id the page lacks, and the old page would stay up under the new
URL. The web client tracks that page and the worker's reconnect URL follows it: each
`navigate`/`patch` frame is tagged, for the worker, with the page it asks for, and the worker moves
its reconnect URL when the frame carrying that ref arrives without a navigate/patch effect of its
own -- on arrival, before any reconnect timer can fire, and before the frame is applied (a reply
held behind a view transition is still applied before a later resync. A reply that navigates again
(a halt redirect, a `handle_update/3` redirect, a full load the server answered the frame with)
moves nothing; its own navigation does when answered. A
navigate/patch effect that only names a fragment of the page the reply answers for (the same path
and query, no `full`) only scrolls it, so it does not count as one. A bfcache respawn builds its URL
from the same page.

A navigation the socket cannot carry waits for that page to be live again:

- **Issued while down.** With a reconnect due (an abnormal close, a bfcache restore) on a page
  that has mounted once, a `navigate`/`patch` effect, an `az-navigate`/`az-patch` click and a
  popstate push (or replace) the history entry as usual and become the one pending navigation --
  the last one wins -- with the scroll and view transition they were issued with, and send nothing.
  One naming the page on screen (Back to it) leaves nothing to carry: it drops the pending one.
  Before a first mount nothing proves a socket will ever open (a proxy that never upgrades), so
  the page a navigation names loads (a click is left to the browser, a popstate reloads), as with
  no socket at all.
- **Owed a reply a close lost.** A close of any code (or `pagehide`) makes the last navigate/patch
  still owed the pending one (none is pending then: a navigation sent on a live socket supersedes
  the pending one). A navigation the server failed is never among them: it is answered before
  the close. One whose reply was lost on the client's side (its socket dropped while the server
  was still handling it, a `pagehide`) may have run and runs again, so a navigation must be
  idempotent, as any request. The exception is a close the client makes itself on a frame it could
  not read (`4500`, see [Connection events](#connection-events)): that frame may be the reply, and
  asking again could fail forever, so a navigation a person issued loads its page instead. One
  nobody acted on (a page navigating itself on connect) is still sent again, paced by the worker's
  backoff, since loading it would reload the page forever.

Once the frame proving the page on screen mounted is applied (the first connect's frame, a
reconnect's resync, with its form restore and focus), the pending navigation is sent, in that same
apply, so no user event can be raised between the two; its scroll and transition are armed again
for its own reply (left armed, the resync's `OP_REPLACE` would consume them). One naming the page
on screen is dropped. A page a replayed `navigate` reaches is reached by a navigate, so it reads
`?reconnected` as `false`; a replayed same-handler `patch` keeps the view the reconnect mounted,
so it keeps reading `true`: a reconnect mounted it.

A navigation the server could not complete (its page failed to mount, its old page crashed as it
unmounted, the view crashed reacting to a patch, a middleware raised) is answered with the load of
its page, then the session closes `4500`; see "Exit handling". That is the navigation's one outcome.
Let through, the load is of the entry the navigation pushed when it names the page the
navigation's frame asked for, while the address bar still names it -- as does any full load among a
navigation's reply effects, the app's own included (a patch's `handle_update/3` returning one): the
path and query the frame carried, compared as the frame carried them rather than as URL text (a link
to `/x?` asks for `qs: ''`, and the server answers with `/x`), and no fragment of its own (the frame
carries none). The entry keeps its history state, its URL as the link wrote it and its fragment,
which the loaded page scrolls to; one whose path is not in the form its route declares is redirected
as it loads, which drops its state. A load the reply runs inside a `transition`, in the transition's
update callback after the reply has been applied, still answers the navigation: it loads the entry
the same way and is bounded as the reply's own load. A recovery load of the address bar's own URL (a
pending navigation's fallback, the resync of a view the page does not hold) loads a new entry the
same way. For an entry that was there before, it goes by URL, except with a fragment, where that
would only scroll: an entry the client stamped (`_azIdx`/`_azScroll` in its state) reloads with its
fragment, an unstamped one loads without it, since it may be a form POST's. Any other load (a URL
that differs, a fragment of the page on screen included, an app's `full` navigate outside a
navigation's reply, a `fetch` response's load, which is also unbounded) goes by URL, as the browser
takes it. Cancelled in a `beforeunload` prompt, the navigation is settled: the `4500` reconnects the
page on screen, which stays live, and nothing asks again. A navigate queued behind a crashing event
did not run, so it goes out again once the page on screen is live: two pages that crash and navigate
to each other on connect loop over the socket under the worker's backoff, loading nothing.

How an entry is loaded (`loadEntry` in `arizona-connection.js`) depends on whether it is new.
Entries an SPA navigation pushed share the document they were pushed from, and a `location.reload()`
replaces it for all of them, so Back from a loaded page that runs no Arizona client (a 404, a
controller's page) would change the address and leave that page on screen. So a **new** entry (one a
link or a command pushed, or replaced the page on screen in) gets a document of its own: the client
names the entry after the page on screen, then runs `location.replace` with the entry's own URL. A
page left on screen after all (a cancelled `beforeunload` prompt, a download, a `204`) is then under
its own address, or under another spelling of it (a trailing `?` or `&`) when the entry named that
page already, and a user who leaves before the load arrives finds no entry for the page that never
came, as with a plain link. An entry a **Back or Forward** led to is reloaded instead, with or
without a socket: under another name, it would lose its page for good if the user left before the
load arrived or cancelled it. There a loaded page with no client does stay on screen across the
entries that shared its document.

The new entry's state crosses the load in `sessionStorage` (`arizona:entry`), as JSON, and `connect`
puts it back when the URL, the history length and the time the document started (within 5 s of the
load) all match; a loaded page with no client leaves it there, for the next `connect` in the tab to
drop. The load runs under the ordinary cache rules, as a link's does.

Newer wins: the reply to a navigation older than the last one issued runs no navigation it carries
(a halt redirect, the full load the server answered it with), since replies keep frame order and it
would override the newer one; its ops and other effects still apply. Only navigations the client
issues itself are ordered: a load started outside it (a plain `<a href>`, Back or Forward to a
document not in the bfcache, a typed URL, a download, a `full` navigate) is not ordered against an
older owed navigation's full-load answer, which may still load over it: newer wins does not cover
it. The client cannot know up front whether such a load commits (a download or a 204 never does), so
it cannot safely treat it as the newer navigation. And the loads answering navigations issued with
no person acting since the page mounted are bounded per tab: whether a person acted, not who chose
the URL, tells a loop from a person. A person acting is a trusted `pointerdown`, `keydown` or
`click` (a page's own code cannot make those trusted: a scripted `click()` is untrusted; a held
key's autorepeat is no fresh act), caught on the window and on each Picture-in-Picture window ahead
of any listener that could stop it, or a cross-page Back or Forward the Navigation API reports
`userInitiated` (a script's `history.back()` is then no person; how far a browser reports its own UI
so is its own: Playwright's Firefox and WebKit report its Back as not user-initiated, so it
is bounded there), and without the API every cross-page traversal counts, the limit of what popstate
tells. Not `input` or `change`: a page's own checkbox `click()` or `execCommand` fires them trusted.
The fragment-only popstate fast path (the page on screen, no navigation owed or pending; a script
writing `location.hash`) never counts, and nor does what the page's own code sends (an
`arizona:connected` listener, a hook, a timer, an app's `executeJS` or `fetch`). A navigate reply's
mount keeps its navigation's input, so a person's chain through a live hop stays theirs; any other
mount clears it. Two pages whose navigations fail over the socket but load over HTTP, each
navigating to the other on connect, would otherwise load each other forever. Each such load is
recorded in `sessionStorage` (`arizona:nav-loads`) before it starts, as `{t, slow}`; once 10 fall
within 5 minutes, every further one waits 30 s first, said once per page load, and that slow state
sticks until 30 s pass with no such load, so a loop slower than the window cannot drift out of it: a
loop settles at one load per 30 s plus its own pace (a load answering another such navigation while
one waits takes its place and keeps its deadline; a reply that puts a newer navigation's page on
screen live drops it). Nothing clears the record (its entries expire). A load answering a navigation
issued after user input (a layout-crossing click, a wizard step whose handler redirects) is never
counted or delayed.

A `1000` (a deliberate end) is never reconnected: a pending navigation loads the address bar's URL,
and a navigation issued after it loads its URL. A page load an effect started since that navigation
was issued, such as one among the effects of a `disconnect/2`, wins over it; one the app's own script
starts (in a listener of a `dispatch_event`) does not. A connection that could not be started at all
(see "Connection events") is served the same way. After `disconnect()` nothing runs.

A reconnect attempt that never opens tells the client nothing about the page (a proxy restarting
answers for the app, an upgrade middleware may answer `503`), so the worker keeps backing off and
the page stays as it is until an attempt opens (a refusal opens, and says so with its close code: see
[A refused reconnect](#a-refused-reconnect)) -- unless a navigation is pending: once an attempt that
started after it was pended fails without opening, no socket is about to carry it (a server down,
a `404`, a halt with `503`), so it runs as with no socket, a load of the address bar's URL --
leaving the page the user was already leaving. One pended while an attempt is in flight waits for
the next attempt, so the resync wins when the socket comes back first. One requeued from a lost
reply waits longer: the user issued nothing while down, so it loads only once an attempt scheduled
at the backoff's cap (10 s, after the 1, 2 and 5 s steps) fails, and an ordinary server restart has
time to come back first.

A resync that names a view the page does not hold cannot be applied: the reconnect mounted some
page other than the one the DOM holds (its view id changed, or the reconnect URL named another
page). Left alone, the old page would stay up with every event
reaching a view that is gone, so the client applies nothing and loads the address bar's URL, the
page the user last asked for (not always the one the reconnect mounted). It does not loop: the
loaded page holds its own view, so its own resyncs find what they replace.

The reference JSON client (`e2e/utils/json_client.js`) follows the same rule for `?json`: its
reconnect re-mounts the page on screen, moved by a navigate's reply that put its page there, and a
navigate a down socket could not carry (issued while down, or owed a reply a close lost; the last
one wins) goes out once the reconnect's `OP_REPLACE` has put that page back, or is dropped when it
names that page, whatever the close; a navigate the server answered with a full navigate connects
fresh to its page, and a reply to an older navigate than the last one sent runs no navigation. It
connects fresh to a pending navigate after a `1000` close (its full navigate), as it does to a
navigate issued before its first mount or after such a close. A pending navigate behind attempts
that keep failing gets the same two rules as on the web: one issued while down connects fresh to its
page once an attempt started after it fails without opening, one a close lost only once such an
attempt at the backoff's cap fails. A native client must bound its fresh connections the same way,
since a full navigate there costs only a socket: the reference client delays one answering a
navigate issued with no person acting since the view mounted by the web client's rule (10 within 5
minutes, then one per 30 s until 30 s pass with none). A native client has no DOM to tell a person
from code, so it marks input from its own touch and key handlers: the reference client's
`noteUserInput()` (its `tap()` calls it), never a bare app `navigate()`, `navigateAwait()`,
`pushEvent()` or `pushEventAwait()`. A navigate reply's mount keeps that navigate's own input, any
other mount clears it. That delay keeps the client's socket closed for up to 30 s. A person's
navigate during it connects fresh to their page at once; an app's waits it out.

**SPA patch (in-place):** Client clicks an `[az-patch]` link (or runs `arizona_js:patch`) -> JS
sends `["patch", {path, qs}, ref]`. `arizona_socket` resolves the route + runs middlewares as for
navigate, then compares the resolved handler against the tracked root `handler`: same handler ->
`arizona_live:patch/3` (the root's `handle_update/3` runs, then a diff-in-place, returning `{ok,
Ops, Effects}` -- no unmount/remount/`OP_REPLACE`); different handler -> falls back to the
navigate/replace path above, and so does a post-middleware `id` binding other than the live view's
(mounted with the bindings already produced). The client tags the
history entry (`_azNav`) and stamps the outgoing entry so back/forward replays the patch, keeping
live chrome across the edge. See "SPA navigate / patch route resolution".

**Stateful children:** `arizona_template:stateful(Handler, Props)` returns a descriptor map. During
`eval_val_v/2`, the engine checks if the child is already in the views map -- if so, calls
`handle_update/3` (or `maps:merge` if not exported); if not, calls `Handler:mount(Props)`. Child
templates are recursively rendered/diffed with their own snapshots. The views map uses a
`{OldViews, NewViews}` tuple during eval -- `OldViews` is read-only for child lookup, `NewViews`
accumulates only children rendered this cycle. Children removed from the template (conditional
rendering) are pruned from the views map and their `unmount/1` callback is called if exported.
Every instance's `unmount/1` runs **exactly once**, on removal or on the way out: one that raises
stops neither its siblings' nor the root's (each still runs, and the first error is re-raised after
the last), `terminate/2` skips a view (or a navigate's outgoing root) the failed pass already
unmounted, and it unmounts a child the failed pass had mounted before raising.

The views map is keyed by id, and events, timers and messages are routed by it, so a child's id
must be unique among the views on the page -- the root view's own id included. A live render or
diff (armed by `arizona_live` around each; see `arizona_eval:claim_view_ids/1`) refuses a second claim
of an id in one pass with `{duplicate_view_id, Id, FirstHandler, SecondHandler}`: every `?stateful`
it evaluates claims its id, and every view it keeps without evaluating -- a dep-skipped slot's
subtree, the children of the stream items a drain does not touch -- claims its id as it is kept. A
child's own event renders only that child's subtree, so there the views mounted elsewhere on the
page count as claimed too. Without the check the two instances collapsed into one entry: one was
never unmounted, the other's slot was updated from its state, and every event reached only one.
Re-rendering the same view in a later pass, keeping it, or swapping its handler under the same id
are one claim each. SSR keeps no views map and does not check, so such a page loads and then fails
as it connects. An id built from user data needs a prefix of its own (see [Values from
users](#values-from-users)).

A page holds a NUL as U+FFFD, so ids that differ only there are one DOM id, and one duplicate: a
view mounted under an id holding either character claims the other spellings in use too. Only a new
view pays for it, since the views already mounted read apart from each other.

**Slots:** Slots are implemented via stateless children and bindings. A layout places the page it
wraps with the **`?inner_content`** macro; the binding key is fixed (`apply_layouts/4` injects
`inner_content` into the layout's bindings), not configurable. Stateless components receive props
with arbitrary content:

```erlang
%% Layout slot -- ?inner_content places the wrapped page AND marks the layout az-nodiff
render(Bindings) ->
    ?html({body, [], [?inner_content]}).

%% Component slot -- via stateless child props
?stateless(render_card, #{label => ~"Hello", content => SomeTemplate})
```

Use the **macro**, not `maps:get(inner_content, Bindings)`: the parse transform recognizes
`?inner_content` as a block, which is what marks the whole layout `az-nodiff` (a layout renders once
at SSR and is never diffed, so it needs no `az` targets). A raw `maps:get` is invisible to it, so
the layout keeps diff markers and the page lands in an ordinary escaping value slot.

`az-nodiff` -- explicit or a layout's implicit one -- inherits downward through the compile unit:
conditional-branch templates, nested `?html`, `?each` item templates (at any depth), hoisted
constructors and inlined local helpers all compile nodiff and emit no `az` attributes or slot
markers, so the HTML is plain. `az_nodiff` on an `?each` item's root element, or on a bare
element in a conditional branch, reaches the templates nested in it the same way. Inheritance stops
where what is built can land in a live view's diffed slot (a nodiff value there never updates in
place): a `?stateful` child's props, and any fun
(anonymous or named) other than an `?each` callback, since a fun prop is called later by whichever
view receives it. A `?stateless` callback is a separate compile unit and keeps its own markers. A
`?local` under a nodiff template keeps the `az` and slot marker the client resolves it by, and
nothing else does.

A slot whose current value is a nodiff template still diffs as a slot: the server decides whether
the az-nodiff element exists and which one it is, the client owns what is inside. See
[Embedding client-side components](#embedding-client-side-components).

The page arrives as an **opaque nested template** (`#{s := [Page], d := []}`), not iodata and not a
binary. That is what lets a content slot splice it verbatim rather than copying and
UTF-8-re-decoding the whole page once per layout layer. Consequences: it belongs in a content slot
whole -- fine in a `case` tail or handed to a child as a prop, but `iolist_size/1` on it raises
`badarg`, and in an **attribute** value it raises `bad_template_value` carrying the whole page in
the error term. `az:inner_content/1` documents the full set of accepted and rejected placements;
`arizona_render_SUITE`'s `ssr_inner_content_*` cases pin them.

### A refused reconnect

While a page's socket is down its user may sign out or be banned, and the route's middlewares then
refuse the reconnect. A browser hides the HTTP answer to an upgrade from the page's script, so that
would look like a server that is down. A page that has mounted once therefore sends `_az_refusal=1`
on every connect after that, and the server reports a refusal as a close code: the upgrade proceeds
and the socket closes `4502` at once, with no live process, no mount and no subscription. The client
then loads the page, in place of its history entry, and the browser shows what the middlewares
answer.
The flag is the client's claim, so it changes only how a refusal is told, never whether there is one.

| The upgrade | Answered with the flag |
| ----------- | ---------------------- |
| A middleware halts (a redirect, a `4xx`, a bare halt) | `101`, then close `4502` |
| A middleware halts with `408`, `429` or a `5xx`: come back later | That status, as without the flag; the client keeps retrying |
| A middleware halts while the session store cannot be read (`arizona_req:session_error/1`): a login gate sees no login in an outage | The halt's HTTP answer, as without the flag; the client keeps retrying |
| Its path is no live route: a node of a rolling deploy may not know it yet | `404`, as without the flag; the client keeps retrying |
| Its `Origin` is refused | `403`, as without the flag |
| Allowed | The page's resync, as without the flag |

- **The route's middlewares run twice**: for the refused upgrade, then for the page load, as they do
  for a navigation that degrades to a load. What the halt stashed (cookies, a flash, a session
  write) goes out on the `101` as it does on the plain answer; its redirect does not. The load runs
  the halt again, which sets its flash again, so the flash shows once.
- **Every open page of the user goes there**, not only the one in use: each tab loads itself, and
  signing in again in one does not bring the others back. A gate that redirects should therefore
  remember where to return to (the path asked for, as a query param of the login page).
- **A gate that will let the page in again must not redirect.** Maintenance mode, a dependency that
  is down: halt with `503` (`arizona_req:put_resp_status/2`), and every open page stays where it is
  and reconnects once the gate opens. A redirect, or a `403`, moves them all away for good.
- **The page is told first**: `arizona:disconnected` with `code: 4502` is dispatched as the load is
  scheduled, `reloadInMs` its delay, normally `0`. Save state in that listener, synchronously
  (`sessionStorage`): the load starts as soon as it returns.
- **The load replaces the page's history entry.** A navigation that is pending, or was owed a reply
  when the socket closed, loads its own page instead.
- **A load the user cancels** at a `beforeunload` prompt leaves the page as it is, retrying every
  10 s or so, and is not asked for again until the page has been live once more. A navigation the
  user makes meanwhile loads its own page.
- **A page the browser is already leaving is left to it**: a load would throw away the answer to a
  native form POST, or a link the user followed. The client learns of it from `beforeunload`, which
  iOS Safari does not fire. Nothing reports the page staying after all (a download, a cancelled
  prompt), so after 2 minutes it counts as staying and the next refusal loads it. A navigation that
  was pending before waits as long; one issued since does not.
- **An `arizona_js:fetch/2` in flight is waited for**, and so is a write queued behind it
  (`on_repeat => latest`): a load would cancel both. The client asks again every 10 s or so, and the
  first refusal that finds none loads the page; a request that signed the user in makes that attempt
  succeed instead. After 2 minutes of finding one each time (a hung request, a poll that repeats
  itself) the page loads anyway. A pending navigation does not wait, as a link would not, and a
  request of the app's own `fetch()` is not seen.
- **A load nobody asked for is bounded** as those answering a page's own navigations are: a route
  that serves its page over HTTP and refuses each reconnect settles at one load per 30 s. A page a
  person acted on since it mounted is no loop, and a mount drops a load still waiting.
- **A page that never mounted does not ask**: its connect was refused just after HTTP served it, so
  a load could repeat that forever. It keeps retrying, and so do the native clients and the
  reference JSON client, which do not send the flag.

## Embedding client-side components

An `az-nodiff` element is **rendered by the server once, then owned by the client**. That is the
seam for a component another library draws -- a chart, a map, a React or Svelte island: mount it
from an `az_hook` on the az-nodiff element's root, and the server never touches its DOM again.

```erlang
render(Bindings) ->
    ?html({main, [], [
        case ?get(view) of
            chart ->
                {'div', ['az-nodiff', {az_hook, ~"Chart"}, {data_series, ?get(series_json)},
                         {az_key, ?get(dataset)}], [~"Loading chart..."]};
            table ->
                {'div', ['az-nodiff', {az_hook, ~"Grid"}], []};
            none ->
                <<>>
        end
    ]}).
```

```js
hooks.Chart = {
    mounted() {
        this.chart = new ChartLib(this.el, JSON.parse(this.el.dataset.series));
        this.onSeries = (e) => this.chart.update(e.detail);
        document.addEventListener('chart:series', this.onSeries);
    },
    destroyed() {
        document.removeEventListener('chart:series', this.onSeries);
        this.chart.destroy();
    },
};
```

**The rules.**

1. Nothing inside an az-nodiff element is ever patched: no op targets it, and its dynamics are not
   evaluated once it is on screen.
2. The server still decides whether the az-nodiff element exists. The slot holding it diffs like any
   other: it can hide the az-nodiff element, show it, or switch it to another one. A switch replaces
   the slot through its markers, so the old widget's `destroyed()` runs while its element is still
   attached and the new one's `mounted()` runs after.
3. The same az-nodiff element chosen again keeps the existing DOM untouched, even when the values it
   was rendered from changed. It is never re-rendered.

**What "the same az-nodiff element" means.** An az-nodiff element is identified by its template's
fingerprint, the conditional branch (clause) that produced it, and an optional `az_key` on its root.
Two clauses that produce identical markup -- or call the same helper, `chart(~"line")` and
`chart(~"bar")` -- are two az-nodiff elements, so moving from one to the other remounts. The values
an az-nodiff element was rendered from are deliberately not part of its identity: that would remount
the widget, and destroy its state, on every change. When a change *should* remount (a different
dataset), put that value in `az_key`: a new key value replaces the az-nodiff element, and the key's
reads are dependencies of the slot. A child view whose own root is `az-nodiff` is identified by its
id; a new id replaces it.

The branch is taken from the conditional in the az-nodiff element's **own** slot, not from any
conditional above it. When a switch higher up lands on a wrapper with the same statics, the diff
descends into the wrapper and the az-nodiff element's slot still chooses the same branch, so the
az-nodiff element is kept:

```erlang
case ?get(tab) of
    sales -> {section, [{class, ~"tab"}], [chart(?get(series))]};
    costs -> {section, [{class, ~"tab"}], [chart(?get(series))]}
end
%% chart/1 returns {'div', ['az-nodiff', {az_hook, ~"Chart"}, ...], [...]}
```

Moving from `sales` to `costs` keeps the chart. To remount it, give its root an `az_key` that
names what changed (`{az_key, ?get(tab)}`).

**Props.** A widget reads its initial props from attributes at mount (`data-*`, parsed in
`mounted()`); the server-rendered children are a placeholder for the first paint. Later updates go
to the widget, not through the diff: return `arizona_js:dispatch_event(~"chart:series", Payload)`
from a handler and let the hook listen for it on `document`, or remount with a new `az_key`. The
widget talks back with `this.pushEvent(name, payload)`. Reads inside an az-nodiff element are not
tracked on its slot -- they can never patch -- so only the reads that choose the az-nodiff element
(and its `az_key`) re-run the slot. When that slot re-runs and lands on the same az-nodiff element,
the check runs before the az-nodiff element is evaluated, so it costs O(1) whatever the az-nodiff
element's size. Paths that re-evaluate a whole enclosing template -- a plain-list `?each` item, a
wrapper the diff descends into, `diff/3` -- evaluate the az-nodiff element and then compare it, so
they cost the az-nodiff element's size; the result is the same (no op, child views kept).

**Child views inside an az-nodiff element** take their props at mount only. An az-nodiff element is
never re-rendered, so a parent-driven `handle_update/3` would move the child's state past a DOM no
op will ever touch; the same handler at the same id keeps its view on every path the az-nodiff
element is reached through (a branch, a `?stateless` body, a list item). That holds when a switch
replaces the az-nodiff element too: a child with the same handler at the same id keeps its state,
and the new props are ignored. A child still handles its own events.

**Wholesale re-renders keep the az-nodiff element.** Some changes re-render the markup around an
az-nodiff element whole instead of patching it: a plain-list `?each` that falls back to its
container `?OP_TEXT` (always, when its items are themselves az-nodiff elements), a stream's
container render, and the `?OP_REPLACE` that resyncs a view after a reconnect. The new markup holds
a fresh copy of every az-nodiff element in it, so the client carries the old ones over: each
az-nodiff element's root keeps its directive in the HTML with its identity as the value,
`az-nodiff="TOKEN"` (the fingerprint, branch and `az_key` above, spelled by
`arizona_template:nodiff_token/3`), and an az-nodiff element whose old and new copies sit at the
same place under the same name keeps its existing DOM -- the old element is moved into the new
markup in place of the new copy, and its hook sees neither `destroyed()` nor `mounted()`. "The same
place" is the slot that holds it plus, on the way up, its own and each enclosing element's `az-key`
and view id, so an az-nodiff element in a keyed item follows its key and a child view whose root is
an az-nodiff element is kept only under the same id. An az-nodiff element the new render does not
name there is replaced as before.

**List items are kept only when keyed.** Unkeyed items share one template, so nothing tells which
old item a new one is -- that is exactly why such a list re-renders wholesale. An unkeyed `?each`
item whose root is an az-nodiff element therefore keeps a bare `az-nodiff` -- client-owned, never
carried over, and nothing inside it is either -- and when two az-nodiff elements inside unkeyed
items share a name and place, neither is kept: both remount for their own item. Give the item an
`az_key` (`{li, ['az-nodiff', {az_key, Id}], [...]}`) and its widget follows it through adds, drops,
reorders and a reconnect.

A reconnect mounts the view afresh, so what survives it is decided by what the fresh mount renders:
an az-nodiff element its initial state chooses again keeps its widget and client state; one chosen
by state the old process had built up (another branch, a later `az_key`) is replaced by the
az-nodiff element the fresh state names. A navigate is a new page and keeps nothing.

**Caveats.**

- A kept az-nodiff element is moved, not re-created, so its element leaves the document for an
  instant: focus inside it is lost, and so is the state of anything the platform resets on removal
  (an `<iframe>` reloads, media restarts). Its JavaScript state, form values and `?local` values
  stay.
- An az-nodiff element holding a child view is replaced by a reconnect anyway: the reconnect mounted
  that view afresh, and the DOM it left behind no longer matches its state.
- A switch above the az-nodiff element's slot to a wrapper with different statics moves the
  az-nodiff element into a different slot, so it is remounted; a wrapper with the same statics keeps
  it (see "What the same az-nodiff element means"), and `az_key` remounts it.
- Only a template whose single root element carries `az-nodiff` is named. A root of a multi-element
  nodiff fragment keeps a bare `az-nodiff`, and the `?json` and `?terminal` targets (whose clients
  keep no az-nodiff elements) emit none; all are re-created by a wholesale re-render.
- The directive is written bare. Its value in the HTML is the compiler's, so an authored one
  (`{'az-nodiff', V}`, `{az_nodiff, true}`) is a compile error.
- The first paint is the server's placeholder. Mount the component from the hook's `mounted()`
  rather than hydrating the server markup; the server never rendered the component itself.
- `az-*` attributes inside the widget's own DOM are markup Arizona did not render: the client
  delegates only the event names the compiled templates declared, and mounts hooks only in markup
  it inserted. Call the exported `mountHooks(root)` on the widget's root after rendering such
  markup; it scans for both. The scan proves every `az-*` name it finds, so pass only the
  widget's own root, never `document` or the server-rendered view around it.

## Connection events

The client announces connection changes as `CustomEvent`s on `document`, in the same style as
`arizona:fetch-error`. They are for client code the server cannot reach while the socket is
down -- a hooked widget, an embedded component, a status badge:

- **`arizona:disconnected`**, detail `{code, reloadInMs, willReconnect, requestId}` -- the page is
  not live. `requestId` is the closed socket's upgrade request ID, the one every log line of its
  session names: show it so a user's report finds those lines. It is a server crash's (`4500`/`4501`)
  or a refusal's (`4502`) close reason, else the ID the socket's connect frame named, so a deliberate
  end, a drain, a network drop and a `4500` the client makes itself name it too; `null` only when
  the socket never delivered a frame (the upgrade failed, the worker never started). It is the page's
  only handle on the ID: a script cannot read its own document's response headers. Fired **once per
  outage, and again when a page reload gets scheduled during it, `willReconnect` changes, or the
  server crashed**: the first close of a live (or not yet live)
  page announces the outage, and the worker's reconnect attempts that fail while the server is still
  down report closes of their own, which announce nothing until a mount has ended the outage --
  unless one is a `4501` or a `4502` that schedules a page load, the moment a widget has to save its
  state. Write listeners to be idempotent. `code` is the close code the browser reports: the
  server's (`1001` drain or a client that fell behind, `4500` crash, `4501` mount failure) or, for
  a connection that ended without a close frame -- a network drop, a failed handshake, a first
  connect that never opened -- `1006`. The client also closes with `4500` itself, on a frame it
  cannot read (bad JSON, a
  fingerprint it does not hold): the page would otherwise go stale with the socket up. The error
  still reaches the console and `window`'s `error` event, and the reconnect remounts the view, which
  loses its in-memory state as after any dropped connection. `reloadInMs` is the delay of the page
  load this close scheduled, `null` for none (one already pending included): a `4501` reloads the
  page after some seconds, and a refused reconnect (`4502`) loads it at once, `0`, or after the wait
  that bounds a loop, unless the load is held back (see [A refused
  reconnect](#a-refused-reconnect)). `willReconnect` says whether the page comes back by itself:
  `true` while the client retries or a reload is pending, `false` once it has stopped trying, the
  cue to offer a reload of your own. It is `false` in two cases:
  - The connection could not be started at all: the client's worker script did not load (a `404`
    after a deploy, a CSP that blocks it) or failed as it ran. No socket ever existed, so `code` is
    `null`. Fired once per failed start. Links, Back/Forward and navigations then load their pages
    over HTTP, while an event command (`az-click`) does nothing, as in any outage. A bfcache restore
    tries again.
  - The server deliberately ended the page (`1000`) during an outage already announced.

  A `1000` close with no outage announced (a deliberate end, which the client does not reconnect
  after), `disconnect()`, and `pagehide` fire nothing: the last two terminate the worker, so no
  close reaches the page.
- **`arizona:viewer-changed`**, detail `{reloadInMs}` -- the page reconnected as another user, or as
  nobody where there was one, and loads itself again (see [Whose page it is](#whose-page-it-is)):
  `0` for at once, else about how many milliseconds it waits, `null` where no load comes. Keep
  nothing of the first user's where the next one can read it, such as `sessionStorage`.
- **`arizona:connected`**, detail `{reconnect}` -- a view mounted on a new socket, fired once the
  ops of the frame that proves it (the first frame of a first connect, the resync of a reconnect)
  have been applied -- after a view transition's deferred update when one wraps that frame, and
  not at all if the socket closes before then. `reconnect` means **this page had a mounted view
  before**: `false` for the page load's first mount (even one reached through a reconnect after a
  first connect that never opened), `true` for every later one, including a bfcache restore,
  which has no `arizona:disconnected` before it unless the page was already down. A navigate's
  `OP_REPLACE` reply on a live socket is not a connection event and fires nothing.

So a widget can pause while the server is unreachable and refresh what it may have missed once
the view is back:

```javascript
hooks.Ticker = {
    mounted() {
        this.off = new AbortController();
        const { signal } = this.off;
        document.addEventListener('arizona:disconnected', () => this.pause(), { signal });
        document.addEventListener(
            'arizona:connected',
            (e) => e.detail.reconnect && this.refresh(),
            { signal },
        );
    },
    destroyed() {
        this.off.abort();
    },
    pause() { /* stop polling, grey out */ },
    refresh() { /* refetch, resume */ },
};
```

A page-wide banner tells the two kinds of outage apart. Register it in page code, before or right
after `connect()`, not in a hook: hooks mount once the first socket opens, so on a first
load none hears a connection that never started.

```javascript
document.addEventListener('arizona:disconnected', ({ detail }) => {
    showBanner(detail.willReconnect ? 'Reconnecting...' : 'Offline. Reload the page to go live.');
});
document.addEventListener('arizona:connected', hideBanner);
```

Neither event covers the main client script itself failing to load, since nothing is left to fire
them, nor a worker script that hangs, until the browser gives up on it.

The `az-connected`/`az-disconnected` classes on `<html>` remain the CSS-side view of the same
state; they flip on the socket's open and close, before the mount the event waits for.

## Client errors

One hook, op, effect or command that throws must not stop the ones after it, so the client catches
it. It then reports the error as the browser reports an uncaught one (`reportError`): `window`'s
`error` event fires with `event.error` being the very object thrown, so an error monitor that
listens there needs nothing of Arizona's. The console names what failed (`[arizona] hook Chart
mounted() threw`) in a line of its own; for an event attribute or a view transition, only the first
time on the page. Reported are:

- a hook callback, a server op, an effect a handler returned, a `fetch`'s response effects,
  `on_error` and form reset, and a form's `az-change` replayed after a reconnect, each time they
  throw;
- a command of an event attribute: each time for `az-submit` and `az-drop`, else once per element
  and attribute, since such an event can fire at every pointer move. One an event runs inside a view
  transition is reported once per element and event type, for a submit or a drop too. A value under
  an `az-*` name that is no command list is a warning only.

```javascript
window.addEventListener('error', ({ error, message }) => report(error ?? message));
window.addEventListener('unhandledrejection', ({ reason }) => report(reason));
```

Listen to both: an `async mounted()` that throws, and a frame that throws as it is applied inside a
view transition, are rejections. `event.error` is `null` for an error thrown in the client's worker,
which the browser reports with its message alone.

- The report comes in a microtask, once the running batch is done. An error the listener causes
  while it runs is only logged. One it causes later is reported (after an `await`, in a view
  transition, or in the server's answer to an event it pushed), so a listener that always causes one
  loops: do not push an event to the view from it without a limit.
- `preventDefault()` on the event keeps the error out of the console, but not the line naming it.
- An op or hook that throws on every update is reported on every update.
- An app that shows a crash screen on any `error` shows it for these too, though the page goes on.

What is not an error is not reported: a failed request (`arizona:fetch-error`), a refused clipboard,
Picture-in-Picture or native-shell command, and a warning such as an op whose target is gone.

## Handler callbacks

Two handler kinds, each with its own header:

- **Live handlers** (`arizona_stateful`) include `arizona_stateful.hrl` (sets
  `-behaviour(arizona_stateful)`, parse transform, template macros). Mount is `mount/1`. The same
  behaviour serves **route-level pages** -- spawned as a live-process root, with request data
  arriving as bindings via `arizona_middleware:extract/1` middlewares on the route -- and
  **embedded components**, instantiated from a parent template via `?stateful(Handler, Props)`.
- **Pure stateless templates** include `arizona_stateless.hrl` (parse transform only, no
  behaviour). Invoked via `?stateless(Callback, Props)` or `?stateless(Mod, Fun, Props)`.

```erlang
%% Route-level page
-module(my_page).
-include("arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).

%% Construct a fresh map -- never `maps:merge(Defaults, Bindings)` or `Bindings#{...}`.
%% A navigate carries arbitrary keys forward from previously visited pages, so
%% merging lets a foreign key collide with a handler-owned default. Pull each
%% accepted override out explicitly.
mount(Bindings) ->
    {#{
        id => ~"page",
        count => maps:get(count, Bindings, 0)
    }, #{}}.

render(Bindings) ->
    ?html({'div', [], [?get(count, 0)]}).

handle_event(~"inc", _Payload, Bindings) ->
    {Bindings#{count => maps:get(count, Bindings, 0) + 1}, #{}, []}.
```

**Callback signatures** (see `src/arizona_stateful.erl` for authoritative types):

```erlang
mount(Bindings) -> {NewBindings, Resets}.                                      %% Required
render(Bindings) -> #{s => [...], d => [...]}.                                 %% Required
handle_event(Event, Payload, Bindings) -> {NewBindings, Resets, Effects}.      %% Optional
handle_info(Info, Bindings) -> {NewBindings, Resets, Effects}.                 %% Optional
handle_update(Props, Bindings, Effects) -> {NewBindings, Resets, Effects}.     %% Optional (embedded child OR patched root)
handle_drain(Deadline, Bindings) -> ok | {stop, Bindings, Effects}.           %% Optional
unmount(Bindings) -> term().                                                   %% Optional
```

`Resets` is a map of binding values reapplied on top of `NewBindings` after the callback returns --
typically `#{}`, or a subset of keys you want cleared (form fields, transient flags). `Effects` is a
list of `arizona_js:cmd()` values to run client-side after the diff is applied.

Mount must produce `Bindings` containing an `id` key -- this becomes the ViewId used for event
routing and navigate targeting. The parse transform auto-injects `az-view` as a boolean attribute
on the root element of `render/1` when the module declares the `arizona_stateful` behaviour. Using
`az_view` manually outside this context raises a compile error.

The injection (and the `{id, ?get(id)}` enforcement below) happens only when the parse transform
sees a **literal template call** (`?html`/`?json`) as `render/1`'s tail expression. A `render/1`
that **delegates** instead -- `render(B) -> page(B).` -- falls through both: the root carries no
`az-view` marker and skips the `id` check, so an embedded component's events resolve to the
enclosing view with no diagnostic. A page has no enclosing view, so its own events still reach it.
This is not caught at compile time: inline the `?html(...)` in `render/1`, composing sub-views as
`?stateful`/`?stateless` children within it rather than delegating the whole body.

**`id` attribute restriction:** The root element's `id` MUST use `{id, ?get(id)}` (or the equivalent
`arizona_template:get(id, Bindings)` / `az:get(id, Bindings)`). Static binaries and composed values
are not allowed. This is a compile-time check.

The `id` serves three roles simultaneously: DOM id (`document.getElementById`), views map key
(server-side state tracking), and wire protocol target (op scoping). All three must be the same
value. Using `?get(id)` ensures the template renders the same value the parent passed in Props and
the server uses for tracking. `id` is a restricted key -- the handler's mount callback cannot
override the value passed by the parent in Props, and no later callback that keeps the view
running (`handle_update/3` or the default patch merge, `handle_event/3`, `handle_info/2`, a
`handle_drain/2` that does not stop) may change or drop it: each raises
`restricted_key_modified`.

**Dispatcher error tagging.** Each `arizona_stateful:call_*` wrapper catches `error:undef` and
`error:function_clause` only when the failing stack frame is the user's exact callback, and
re-raises with a structured reason carrying an `error_info` annotation: `{missing_callback, Mod,
Name, Arity}`, `{unhandled_event, Mod, Event, Bindings}`, `{unhandled_info, Mod, Info, Bindings}`,
`{unhandled_update, Mod, Props, Bindings}`, `{unhandled_unmount, Mod, Bindings}`, or
`{render_no_clause, Mod, Bindings}`. `arizona_stateful:format_error/2` turns each into a sentence
that names the offending module/event and (when known) the view id. Errors raised from inside a
callback's body propagate untagged.

`handle_event/3` effects: a list of `arizona_js:cmd()` tuples, built using functions in
`arizona_js.erl`. Same commands used in template attributes. Common effects:

- `arizona_js:dispatch_event(Name, Payload)` -- dispatches a CustomEvent on the client's document
- `arizona_js:set_title(Title)` -- sets the browser document title
- `arizona_js:reload()` -- reloads the page
- Any other `arizona_js` command (toggle, show, hide, etc.) also works as an effect

`handle_info/2` is invoked for any Erlang term landing in the gen_server mailbox (`?send`,
`?send_after`, pubsub, raw `Pid ! Msg`). If not exported, messages are silently dropped (checked via
`erlang:function_exported/3`).

`handle_update/3` reacts to new props arriving from an enclosing context: a parent re-rendering an
embedded child with new `Props`, **or** a `patch` navigation delivering the new route's params to a
route root (navigation as the root's prop source). If not exported, the framework merges `Props`
into `Bindings` directly (`call_handle_update/4`). `Effects` is the accumulator of effects already
queued for this update cycle; return it extended with this callback's own effects (the default
returns it verbatim) -- so a patch reaction can set the document title or redirect, threaded without
any caller-side concatenation. See "SPA navigate / patch route resolution".

For an embedded child, "new props" means "the diff re-evaluated this child's `?stateful`
descriptor while the view already existed under the same id and handler". That happens when the
slot holding the descriptor re-evaluates, and the props may then be term-equal to the previous ones:
a read outside them (`case ?get(tab) of _ -> ?stateful(c, #{x => ?get(x)}) end`, an event changing
only `tab`) or a prop derived from a changed binding whose value did not (`x => ?get(n) div 10`).
The framework does not filter equal props out: a view entry keeps the child's bindings, which the
callback may have transformed, and not the props it was last given, so there is nothing to compare
against without storing a second copy per view. Keep `handle_update/3` idempotent for equal props,
and compare against the child's own bindings when a side effect (subscribe, timer) must run only on
an actual change.

The descriptor is **not** re-evaluated, so `handle_update/3` is not called, when:

- the slot is dep-skipped (none of its reads changed);
- the child sits in a stream `?each` item the diff did not touch -- an insert evaluates only the
  inserted and changed items, not the existing ones;
- the child's own root is az-nodiff, or it sits inside an az-nodiff element: it takes its props at
  mount only, so changed props never reach it either.

And it is `mount/1`, not `handle_update/3`, that runs on the child's first appearance and when a
render keeps the id but switches the handler (the old instance is unmounted first). An `id` prop
that changes names another view: the slot is rendered whole (one `?OP_TEXT`, wherever the child
sits), the new view is mounted with fresh state and the old one unmounted, its timers and queued
messages with it. An id already on the page keeps that view's state in its new place, so two
children that trade ids trade places.

`unmount/1` runs when an instance is removed -- either the parent stopped rendering it (conditional,
a list or stream item leaving the DOM, or navigate) or the live process is shutting down. Use it to
release resources (timers, external subscriptions). Return value is discarded. Do not `?send` or
`?send_after` to the view from it: on a removal or a navigate the view is gone by the time the
message arrives, so the live process raises `{unknown_view, ...}`, or delivers it to a new handler
that reuses the id (see "Per-view messages and the timer registry").

## Dynamic `eval` return values

- `iodata()` -- rendered value
- `#{s => ..., d => ...}` -- nested template (recursively rendered/diffed)
- `#{stateful => Handler, props => Props}` -- stateful child descriptor
- `#{callback => Fun, props => Props}` -- stateless child descriptor
- `remove` -- sentinel that triggers `OP_REMOVE_NODE`

## Change tracking

`arizona_template:get/2,3` tracks which binding keys each dynamic reads via the process dictionary
key `'$arizona_deps'`. The structure is a map of keys, e.g. `#{count => true, title => true}`, or
`undefined` when inactive.

**Lifecycle per dynamic (in `eval_one_v`):**

1. `erlang:put('$arizona_deps', #{})` -- start tracking
2. The dynamic's fun is called -- each `arizona_template:get(Key, Bindings)` adds `Key => true`
3. `erlang:erase('$arizona_deps')` -- harvest the dep map
4. Deps are stored in the snapshot as `deps => [#{key() => true}]`, parallel to the `d` list

**Nesting:** Stateful children and nested templates save/restore `'$arizona_deps'`
(`SavedDeps = erlang:get(...)` before, `erlang:put(..., SavedDeps)` after) to prevent child `get`
calls from polluting the parent's dep list.

**Inactive paths:** `render/1`, `diff/2`, and SSR never set `'$arizona_deps'`, so
`arizona_template:track/1` sees `undefined` and is a no-op.

**Consumption:** Only `diff/4` uses deps. `deps_changed/2` checks whether any key in a dynamic's dep
map appears in the `Changed` map (via `maps:intersect`). If none do, the dynamic is skipped entirely
-- its fun is never called.

## Op codes

Defined in the public header `include/arizona_wire.hrl`. Every client mirrors them by hand
(`assets/js/arizona.js`, its worker, `e2e/utils/json_client.js`, the Android `Wire.kt`, the iOS
`Wire.swift`), and `arizona_wire_SUITE` checks each copy against the header. The web client must
declare the whole set; a native client must declare every op its backend can emit (all but
`OP_LIST_PATCH`, which `arizona_json:supports_list_patch/0` opts out of).

| Code | Name             | Args                       | Description                                            |
| ---- | ---------------- | -------------------------- | ------------------------------------------------------ |
| 0    | `OP_TEXT`        | `[target, value]`          | Replace marker content (text, nested tmpl, plain each) |
| 1    | `OP_SET_ATTR`    | `[target, attr, value]`    | Set attr (command: its array; `?json` bool: JSON bool) |
| 2    | `OP_REM_ATTR`    | `[target, attr]`           | Remove attribute                                       |
| 4    | `OP_REMOVE_NODE` | `[target]`                 | Remove element                                         |
| 5    | `OP_INSERT`      | `[target, key, pos, html]` | Stream insert (pos=-1 -> append, otherwise index)      |
| 6    | `OP_REMOVE`      | `[target, key]`            | Stream remove                                          |
| 7    | `OP_ITEM_PATCH`  | `[target, key, innerOps]`  | Stream item patch                                      |
| 8    | `OP_REPLACE`     | `[target, html]`           | Element swap (navigate); `target` is the OLD view id   |
| 9    | `OP_MOVE`        | `[target, key, afterKey]`  | Stream move (afterKey=null -> prepend)                 |
| 10   | `OP_LIST_PATCH`  | `[target, subOps]`         | Single-root plain-list `?each` positional item patch   |

**Code 3 is unassigned.** It was `OP_UPDATE` (`[target, html]`, an `innerHTML` write on the
resolved element), removed once every container full render moved to the marker-aware `OP_TEXT`
-- a content slot's `az` is not reliably carried by an element, so `innerHTML` on whatever the
client resolves destroys the slot's static siblings (the whole view when that element is the
view root). Nothing emits it and no client claims it. It is free to reuse for a genuinely new
op: codes 0..9 emit as a single byte (`arizona_socket`'s op-code encoder) and 10+ cost an extra
one per op, so the cheap range is worth reclaiming -- but a reuse must land on the server and
every client together (the web client, `json_client.js`, and the `arizona_android` and
`arizona_ios` repos), since a code means whatever both ends agree it means.

A content-slot dynamic -- a value, a nested template, *or a plain-list `?each`* -- is anchored
by `<!--az:X-->...<!--/az-->` comment markers in SSR (no wrapper element carries the slot `az`),
so its diff patch replaces only the span between the markers, leaving the slot's static siblings
and the enclosing element intact. A single-root plain-list `?each` patches in place with
`OP_LIST_PATCH`: its `subOps` address items by DOM-order position between the markers
(`[OP_ITEM_PATCH, idx, innerOps]` patches item `idx`, `[OP_REMOVE, idx]` removes it, and
`[OP_INSERT, idx, html]` inserts), so an item change never touches the container's `childList`.
The wholesale marker-aware `OP_TEXT` re-render is the fallback -- used when positional patching is
unsound (the old slot was not a list, the item is not a single root element, or the list rendered a
per-item child view), and also when it would be sound but larger (the container shifted far enough
that per-item patches outgrow one re-render -- see `outgrows_re_render/3` above). A scalar value
or a nested template still patches via that `OP_TEXT`.

That fallback re-renders the whole container, so `list_changed/3` decides whether it is warranted
by whether a slot RENDERS differently (`item_changed/2`), not by term inequality. A value can
differ as a term yet render the same bytes: an integer against its binary (`1` and `~"1"`, both
`"1"`) is invisible. Answering on
term inequality tore the container down to rebuild byte-identical markup, losing focus, scroll
position and every `?local` inside it for nothing.

The same question is asked of EVERY slot, not only a container's, by
`maybe_make_ops/5` -- one decision point shared by the plain and the dep-aware walk.
A value that changed as a term has not necessarily changed on screen, and the write is
not free: an `?OP_SET_ATTR` is a style-recalc trigger, and the client's
`applySetAttrOp` additionally assigns the live property for `value`, which can move a
caret or drop a selection in an input the user is working in. An attribute is compared
like any other value with one exception -- a boolean is not a value there. `true`
renders as a bare attribute and `false` removes it outright, so neither may be called
equal to a string that happens to print the same: `true` against `~"true"` really is a
change, from a bare attribute to `name="true"`.

Nothing is rendered to answer it in the common case. `collapses_to_same_bytes/2` runs only once
the terms already differ, and two same-type scalars are settled by their types alone: `to_bin/1`
is the identity on binaries, and `integer_to_binary`/`atom_to_binary` and the shortest
round-trip float format are injective, so two distinct ones cannot print the same. Only the pairs
that genuinely can collapse are rendered -- a value against a different type. An escape marker is
deliberately not comparable: `to_bin/1` unwraps it, so `{arizona_esc, ~"<b>"}` and a bare
`~"<b>"` look identical to it, while the wholesale re-render escapes the wrapped one and not the
bare one -- treating them as equal would drop a visible change and in one direction leave
unescaped markup on screen. A pair SHARING the marker is unwrapped and compared, which is what
makes the comparison reach real templates at all, since the parse transform marker-wraps every
content slot value. A map (nested template, each snapshot, child view) or a descriptor tuple is
never rendered either: it counts as changed, the conservative answer. The snapshot is still
advanced to the new values when the re-render is suppressed, so nothing drifts.

**Context -- inside `<svg>` a `<title>` is not raw text.** The classification takes the content
context (`raw_text_kind/2`, second argument `undefined | foreign`: HTML content or foreign),
threaded through the transform by `content_context/2`: `<svg>` opens foreign content and its HTML
integration points -- `<foreignObject>`, `<desc>` and `<title>` -- switch back for their children. A
breakout start tag (`div`, `p`, `span`, `ul`, `table`, `b`, `h1`, ... -- the parser's list) leaves
foreign content too: that element's descendants are HTML content. The parser also takes
everything after the breakout up to the `</svg>` out of it (what follows the breakout and what
follows its ancestors inside the `<svg>`), which a template tree cannot model, and `font`
breaks out only with a `color`, `face` or `size` attribute, which the callback cannot see, so it
stays foreign. In foreign content an element is ordinary parsed markup -- comments really are
comments -- so every tag is classified `none` there (`raw_text_kind_name/2`): an SVG `title`,
`script` or `style` keeps its slot markers and stays diffable, and an SVG `textArea` is no RCDATA
element (no newline after its start tag, no `az-ctl`). This matters because an SVG `<title>` is a
graphic's accessible name, so a bound one would otherwise freeze after SSR with no symptom. MathML
is deliberately not tracked -- it would need its own integration points to be correct, and leaving
it in HTML content (`undefined`) keeps existing behaviour rather than half-handling it.

The context reaches a construct compiled elsewhere through the top-down marking pass. A **local
element helper** is spliced into the caller's element AST before that element compiles, so it
carries the context directly. A **`?each`** is compiled bottom-up, before the enclosing element,
so the pass appends the backend and the content context it sits in to the call as two bare atom
arguments (`each(Fun, Source, Backend, Context)`), and the per-item template compiles in that
context. Because the marking happens at the *call site*, a `fun row/1` callback
defined elsewhere in the module inherits it too.

An `?each` is marked once, at the place it appears in the template that renders it. A **hoisted**
`Items = ?each(...)` is bound outside every template, where the pass can only give it the default
target and context, so that marking is provisional: the hoisted value has it stripped
(`prepare_inline/2`) and is marked again where `Items` is spliced in (`splice_vars/4`, at the root
of the `?html`/`?json`/`?terminal` that uses it, or the target and context of the `?each` whose
callback or source uses it). It therefore compiles exactly as the same `?each` written at the use
site -- JSON nodes under `?json`, foreign content inside `<svg>` -- and the splice is checked
like written code, so a hoisted `?html` used inside `?json` is a `cross_target_nesting` compile
error rather than a render-time `cross_target_child`. A local element helper does **not** re-mark
what it is handed: its body is marked, but an argument -- a written `?each` already compiled
bottom-up, or a spliced hoisted one already marked -- keeps the context of the call site. So
`wrap(?each(...))` with `wrap(X) -> {svg, [], [X]}` called from HTML content compiles its items as
HTML; write the `?each` inside the `<svg>` element for SVG treatment.

A **`?stateless`/`?stateful` child** is the one construct that cannot: it is a separate template
with no call site at compile time, so a `<title>` there is compiled in HTML content
(`undefined`), classified `escapable`, and its slot comes out markerless. That much is not
fixable -- the same child may be used in both contexts, and nothing in its own source says
which.

The *update* still lands, though, because the child's own slot in the caller does have markers.
`make_ops/5` checks whether a markerless slot inside a nested template changed value, and
escalates to a whole re-render of that template (`markerless_changed/2`) rather than dropping the
change the way `diff_dynamics/4` does at a template's top level. The distinction is capability,
not policy: a top-level markerless slot has no enclosing target to patch against, a nested one
does.

Backends name their own markers, so the transform holds no target vocabulary: a backend with one
content context returns the same marker for every context, which makes the renaming inert for it
by its own answer rather than by a target check in the pass.

**A local element helper is still the better factoring for SVG chrome.** That is already the
documented split -- a helper factors *markup*, `?stateless` is for a component with its own
props -- and the helper keeps the fine-grained patch (one slot, one value) where the child pays a
re-render of its whole template for the same change. The child is correct either way now, just
coarser. None of this is fixable by classifying `title` as `none` everywhere and
special-casing `<head>`: that inverts which side fails silently, and the other side fails worse.
Comment markers inside a real HTML `<title>` are literal text, so a layout's page title would
render `<!--az:0-->Home<!--/az-->` in the browser tab -- visible corruption traded for an
invisible frozen accessible name. A compile warning is no better: the only available signal is
"a `<title>` holding a dynamic", which is exactly what a legitimate `<head>` title looks like.

**Raw text is an HTML-only classification.** All four tags are raw text in HTML, but inside
`<svg>` the parser is in foreign content where `script` and `style` content is ordinary parsed
markup: a comment there is a real comment node and a bare `<` starts an element. They are
therefore `none` in `foreign`, which makes the slot both escaped and diffable -- the parser
decodes the references straight back, so `a &gt; b` reaches CSS as `a > b` unchanged. Classifying
them `raw` there had forced the author to mark the value `?raw`, splicing it verbatim into a
context that parses markup, where the `</script>`/`</style>` neutralization behind that opt-out
is not the breakout available.

**Data scripts -- raw text in every context.** The transform knows only the content context of the
template it compiles. A `?stateless` component compiles as HTML content, so one placed inside an
`<svg>` has its `<script>` classified `raw` while the browser parses that script's content as
markup: a `<` in a JSON string starts an element, and a `&quot;` in one decodes to a quote that ends
the string. The backend's `data_format/2` closes this for a script holding JSON, told by
its literal `type`: `application/json`, `text/json`, any `+json` type (`application/ld+json`),
`importmap` and `speculationrules`. The type counts as literal when it is written in the attribute
as text or as a whole literal `?raw`; held in a variable (`T = ~"application/json"`, then `{type,
T}`) it is a computed value like any other, and the script gets the JavaScript rule. Its content is
`raw` in every context, so the slot takes a `?raw` there too, and `neutralize_raw_text/4` gets the
tag as `{script, json}` and writes every `<` of a value as `\u003c` and every `&` as `\u0026`. A
JSON string reads both back unchanged, and JSON has neither character outside a string. A `<` or `&`
that ends the static text before a value is kept from starting an element or a reference with it, by
escaping the value's first byte. The page, a live render, a diff's ops and a generated file all
evaluate the same slot, so all carry the same bytes.

Everything else keeps the rule of the context it was compiled in, so these stay the author's to
avoid when a component may render inside an `<svg>` (or, however written, inside `<math>`, whose
context is not tracked):

- a `?raw` value in a **JavaScript** `<script>`, or in one whose `type` is computed. A `<` there may
  be an operator, so it cannot be rewritten. Move the data to a JSON script;
- a `?raw` value in a `<style>` (`<` is part of CSS media queries), an `<xmp>` or an `<iframe>`;
- the **static** text of any of them, a JSON script's included: it is spliced as written, so write a
  `<` or `&` in a literal JSON string as its escape.

A `?raw` value in a `<script>` or `<style>` written directly inside an `<svg>` is markup, as in any
other element.

**Exception -- raw-text elements (`script`/`style`/`textarea`/`title`).** The browser does not
parse HTML comments inside these, so a comment marker becomes literal content and corrupts it (an
inline module script's `<!--` is even a `SyntaxError`). A dynamic content slot inside a raw-text
element is therefore **markerless**: it renders at SSR with `Az = undefined`, and the diff engine
skips any `undefined`-`Az` dynamic (`diff_dynamics/3` and `diff_dynamics_v/5`).

The full set follows the HTML tree builder, not just the four common tags: `<xmp>`, `<iframe>`,
`<noembed>` and `<noframes>` are RAWTEXT exactly like `<style>` (the list lives in
`arizona_html`), so they classify `raw` too and their slots need the same `?raw` opt-out. A value
there cannot close the element: the neutralizer checks only each element's own end tag there
(`</xmp` becomes `<\/xmp`; `</script` and `</style` are plain text in an `<xmp>` and are left
alone). Nothing decodes in RAWTEXT, so no rewrite is invisible: the backslash shows in an `<xmp>`,
which displays its content, but only in text that would otherwise have closed it, and
`<iframe>`/`<noembed>`/`<noframes>` content is never displayed. Two relatives are deliberately left
out. `<noscript>` is RAWTEXT only where scripting is enabled, and there it is never displayed; it is
displayed only where scripting is off, where it parses as ordinary HTML and no live view ever
connects, so it stays an ordinary element whose values are escaped for that audience. **Do not put
sanitized `?raw` HTML inside a `<noscript>`:** a scripting-enabled browser reads its content as
RAWTEXT, so markup a sanitizer passes as harmless (`<p title="</noscript><img src=x onerror=...>">`)
closes the element there and runs. `<plaintext>` has no end tag at all -- everything after it, the
rest of the page and the client script included, would read as text -- so the HTML backend refuses
it at compile time.

**The address goes on the element instead.** Markers cannot live *inside* a raw-text element, but
an attribute *on* it is fine, so `compile_element/5` gives such an element its own `az` and
`compile_element_children/7` folds its whole content -- statics and dynamics both -- into one
nested template held there. Any inner change re-renders that element's content, shipped as a
single `?OP_TEXT` against its az by `make_ops/5`'s markerless escalation. Without this the value
silently never updated, in the same template where a sibling `<p>` patched normally, and a
`<textarea>` or an SVG `<title>` inside a `?stateless`/`?stateful` child froze at its SSR value
with no diagnostic. The escalation's granularity is what makes it safe: one raw-text element, not
the enclosing template, so a `<textarea>` is untouched when a sibling `<title>` changes.

Escaping is preserved structurally rather than reimplemented -- the children compile through the
ordinary `compile_children/3` walk, so each dynamic keeps its own policy: `raw` goes verbatim through
`neutralize_raw_text/4` neutralization; `escapable` goes through the same callback, a plain value
marked by `arizona_template:mark_esc/1` and HTML-escaped, a `?raw` spliced with the element's end
tag defused, and a template with no element rendered as its text. A content `?local` in either kind
is a compile error (`local_in_raw_text`), since raw-text content carries no slot markers.

**An executable `<script>` is the one case where updating is questionable, and `az-nodiff` is the
answer.** A script element carries an "already started" flag, so mutating its text after it has run
does not re-execute it: the element's source would read one thing while the code in effect says
another. That is a browser rule, not a framework choice. The update is still right for the
sanctioned use -- a `?raw(json:encode(Data))` data island, whose consumer reads `textContent` later
-- so the fold applies by default and the fold guard honours `az-nodiff`, which keeps an executable
script markerless and render-once exactly as before. The backend classifies the tag via the
`arizona_renderer` `raw_text_kind/2` callback: `raw` (`script`, `style` and the other RAWTEXT
elements) renders the value
without HTML escaping (the browser decodes no character references there, so escaping would corrupt
it), as written but for the breakout rewrites below, and in a JSON script (a JSON-LD blob) with `<`
and `&` written as their JSON escapes. So a CSP hash of an inline script must be taken over the
rendered text, not over the value handed to `?raw`;
`escapable` (`textarea`/`title`) HTML-escapes a scalar (references *are* decoded there) but is still
markerless. Because a `raw` slot is spliced byte for byte and escaping is *impossible* there, the
parse transform **requires** the value to carry a literal `?raw(...)` at the slot
(`dynamic_in_raw_text`): an unmarked `?get` in a `<script>` would otherwise be the one content
position where user data reaches the output unescaped, free to close the JavaScript string it sits
in. Literal script/CSS text is static, not a slot, so it is unaffected; `escapable` elements escape
and so are not gated. The opt-out marks the value trusted for HTML *escaping*, not for the raw-text
tokenizer -- a trusted JSON blob's own string data can still spell an element breakout -- so
`arizona_html:neutralize_raw_text/4` unwraps the `?raw` and neutralizes the payload anyway (for a
JSON script, by escaping every `<` and `&`: "Data scripts" above). It takes
the **tag**, because which sequences break out is a property of that element's tokenizer state rather
than of raw text at large. `</script`/`</style` becomes `<\/script` in both elements -- strictly
only the *appropriate* end tag (the one whose name matches the element being parsed) closes a
raw-text element, so `</style>` inside a `<script>` is ordinary text, but both names are neutralized
in both as a harmless superset that keeps this half of the rule tag-independent. `<!--` and
`<script` (which together reach script-data-**double**-escaped, where the element's own `</script>`
stops closing it and the rest of the document is swallowed) have their `<` rewritten as `\u003c`,
but **only inside `<script>`**: `<style>` content is RAWTEXT, which has no escaped state, so
rewriting them there would defend nothing while corrupting the stylesheet (`\u003c` is a JS/JSON
escape a CSS parser reads as `u003c`, and `<!--`/`-->` are legitimate CSS CDO/CDC tokens). A
tag name counts only where the tokenizer reads one -- followed by whitespace, `/` or `>`, or by
the end of the value, which a neighbour may complete -- so `i<scripts.length` is left alone. It
also takes the slot's **static neighbours** (the template text before and after it in the
element), because the tokenizer reads static and value as one stream: `~"var s = '<"` followed by
a value `/script>...` closes the element though the value holds no `<`. When the `<` is the
static's, the value's first byte is escaped instead (`\u002f` in a script, a space-terminated
CSS hex escape `\2f` in a style), and a value ending in `</scr` is judged against a static
`ipt>` after it. Every rewrite therefore decodes back to the original in the context it is applied
to. It covers every
shape `to_bin/1` can turn into attacker-chosen bytes: a binary, an **atom** (rendered with
`atom_to_binary`, so it carries bytes exactly like a binary), **chardata** -- the documented remedy
`?raw(json:encode(Data))` hands it an iolist, not a binary, so a binary-only guard would wave a
breakout through on the very form the compile error recommends -- and a `?raw` wrapping any of
those. An integer and a float cannot spell a sequence, so they pass through; an effect command is
not text and is refused (`effect_in_content`).

**An empty slot hides nothing.** The text before a slot is read through the slots between as if they
were empty: in `[~"x='<", ?raw(A), ?raw(B)]` both values are judged as following the `<`, since `A`
may be empty. It cannot depend on what `A` holds, because a diff keeps `B`'s value as it was when
only `A` changes. With an `A` that is not empty, `B` may have its first byte escaped where nothing
required it, which reads back as the same byte (in `<xmp>`, which decodes nothing, the backslash
shows).

**Where the known text ends, a partial sequence counts.** A slot sees at most 32 bytes of the static
text around it; past them -- another slot, whose bytes exist only at render time, or the element's
end -- the next bytes are unknown, so a value ending in a **strict prefix** of a sequence (`<`,
`</scr`, `<!`, `<!-`, `<scr`) is neutralized as if the rest followed. Every slot therefore defuses
the partial it holds, whatever its neighbours are: a constant `?raw(~"x='<")` before an attacker's
`/script>...`, two values split by a static (`~"</scr"`, `~"i"`, `~"pt>"`), and three slots reaching
the double escape (`~"<!"`, `~"--<scr"`, `~"ipt>"`) all stay inside the element. The one thing not
checked is the template's own static text, which is the author's markup: statics spelling a close
tag around an *empty* value (`~"</scr"`, empty, `~"ipt>"`) are the author's own, and an empty value
has no byte to escape.
A dynamic *attribute* on a raw-text element
stays fully diffable -- only
the content slot is markerless. Limitation: the slot will not update after the initial render, and
`?local` is unsupported inside a raw-text element (no marker to address); a live `?get` there
silently freezes at its first value. Addressing a marker-anchored slot with an op that writes the
resolved element **whole** is a bug: no element carries the slot `az`, so the client resolves the
slot through its comment marker to the *enclosing* element, where such a write clobbers its
siblings -- and when the enclosing element is the view root, the whole view. That is why **every**
content-slot `?each` container render is the marker-aware `OP_TEXT`: both the plain-list clause
and the `order`-keyed **stream** clause of `arizona_diff`'s `make_op/3` emit it, as do
`full_update/5` and `diff_stream/4`'s no-`order` (type-switch) clause. It is also why the
innerHTML op (code 3) was removed outright rather than kept for the cases that happened to
resolve correctly. A stream's *incremental* ops keep their own op codes: they carry
the **same container az** as the target (the item is named by key in a later field) but mutate one
keyed child instead of the container's whole content, so the full-render op code does not govern
them -- their own limitation is placement, below. The client refuses
`OP_REPLACE`/`OP_REMOVE_NODE` on a marker-resolved target outright, so a stray one
warns and skips instead of destroying a view.

The **stream -> list** type switch is consistent with this: a binding that was an
`arizona_stream` and becomes a plain list routes through `diff_list/4 -> full_update/5 -> OP_TEXT`,
which replaces only the surviving marker span -- so the list renders as real HTML and the slot's
siblings survive. The stream's keyed `az-key` items are element children, and stream ops
(insert/remove/move/patch look items up among the slot span's keyed children) never delete the
comment markers, so the marker is still present at switch time.

The **list -> stream** switch and every other stream **container full render** now use the same
`OP_TEXT`, so a stream `?each` sharing a content slot with static siblings re-renders in place
instead of clobbering them.

**Stream incremental ops are anchored to the slot span.**
`insertItemEl` and `moveItemEl` resolve `slotBounds(el, az)` and place relative to the slot's
markers when the container has them -- a tail insert goes before the closing `<!--/az-->`, a
move-to-head after the opening one, and `keyedChildren` restricts positional indexing to the span.
So an each sharing its container with static siblings no longer strands items after a footer or
before a header.

The **marker-only** container (no element carries the slot az at all -- a stream among a live
root's static siblings, or in a content-slot list fragment) works the same way: `resolveOpTarget`
resolves it through its opening marker to the enclosing element, and the markers are that
element's direct children, so `slotBounds` finds the span and `OP_INSERT`/`OP_MOVE` place within
it.

The same holds **inside a stream item**. An item's `innerOps` resolve through the same three arms
scoped to the item (element, compound base, marker), so a nested stream whose marker sits in a
deeper element of the item -- behind a conditional fragment, say -- is placed within its own span.
An inner az that resolves to nothing is skipped with a warning; it is never retargeted at the item
itself, which would let an `OP_TEXT` rewrite the whole item.

**Key lookup is scoped to the span too.** Two streams can share one parent element -- a second
`?each` among siblings takes the compound az `<El>:1`, whose base is the same element -- and their
keys can overlap. Lookups by key therefore read only the keyed children between the stream's own
markers, so an `OP_REMOVE` or `OP_ITEM_PATCH` for one stream never lands on the other's item.

## Target scoping

Patch targets on the wire are `"viewId:relativeTarget"`. Root view `<<"page">>`: `"page:0"`,
`"page:1"`. Child view `<<"counter">>`: `"counter:0"`, `"counter:1"` (a real az carries its
template's fingerprint: `"counter:1MRTX5Z-0"`). `OP_REPLACE` names the view alone, by its id.

A view id is the app's and may hold any character, a `:` included, so a client splits a target
**from the right**. In `?html` an az is `X`, or `X:n` for a further content slot of one element,
where `X` is two or more dash-joined segments and holds no `:` -- so the text after the last `:` is
all digits exactly when it is that `n`, and every target reads one way. A `?json` az never holds a
`:` (a further slot is `XtN`), so there the last one splits.

The web client finds a view by the element under its id that carries `az-view`, so an element of
the app sharing the id does not stand in for it. A page holds a NUL as U+FFFD, so the client
compares view ids and item keys in that form, and `arizona_live` reads an event's target so when no
view has the id as sent.

An az names a place in a view's markup, so a view holding another with the same markup (a comment
tree) holds its az values twice: the client looks one up in the view named, never in a view nested
in it, which it knows by its `az-view`.

`arizona_live` emits ops with **relative** targets, nesting a child view's ops as
`[ChildViewId, ChildOps]`. `arizona_socket` applies the view id in two steps, both at
JSON-encode time: `flatten_ops/2` walks that nesting and returns a flat list of `{ViewId, RawOp}`
tuples, each tagged with its owning view (no string surgery); the custom encoder `op_encoder/2`,
passed to `json:encode/2`, then writes each target inline as `"<ViewId>:<Az>"`. Building the scoped
target straight into the output iodata avoids allocating a rewritten op list first. Inner ops of an
`OP_ITEM_PATCH` are item-relative and are deliberately **not** scoped.

The socket's op flattening unwraps the `[ChildViewId, ChildOps]` nesting only at the **top**
level of an ops list, so a `?stateful` child inside a stream `?each` item ships the wrapper still
nested inside its `OP_ITEM_PATCH` `innerOps`. The client tells the two apart by the head: an op
code is a number, a wrapper's head is the child view id, whose ops it resolves against that
view's root and applies with the same item-op dispatcher (so a grandchild
wrapper recurses).

### Repeated stateless components -- per-instance az namespacing

A stateless component's inner `az` ids derive only from its own template fingerprint (`<Fp>-<n>`,
baked at compile time by `scope_az/4`), and it has no `view_id` boundary of its own. So the *same*
render function rendered more than once in a view (`?stateless(card, #{...})` twice) would emit
byte-identical `az` targets; on the client every diff op resolves with `querySelector` (first
match) and lands on the first DOM instance. To keep each instance an independent diff target,
`arizona_template:scope_slot/2` namespaces a slot value's snapshot -- its fingerprint, its statics'
baked `az`/marker ids, and every inner dynamic `az` (recursing through inline nested templates) --
by the enclosing slot `az` at runtime, where the slot is in scope. A stateless child evaluates to
a plain snapshot map (the `#{callback, props}` clause of `arizona_eval:eval_val`/`eval_val_v` and
`arizona_render:render_ssr_val` returns it directly, with no wrapper tag), and the per-dynamic
caller (`eval_one`/`eval_one_v`/`render_ssr_one`, which knows the slot `az`) applies
`scope_slot/2`. So instance A at slot
`<<"p-0">>` becomes `p-0-<Fp>-<n>` and instance B at slot `<<"p-0:1">>` becomes `p-0-1-<Fp>-<n>`;
nested stateless children compose the full slot path. The prefix is made colon-free (`:` -> `-`)
because the client treats `:` as the content-slot-index separator (a base element `az` never
contains one) and recovers a base element by stripping at the *first* colon -- an internal colon
in the prefix would misroute multi-slot and `?each`-among-siblings ops, so no client change is
needed.

`scope_slot/2` discriminates purely by structure (it delegates to the same `scope_val/2` used when
recursing inside a scoped snapshot): a **stateless child** and an **inline nested template** (a
conditional-tail branch, or an explicit nested `?html`) are byte-identical `#{s, d}` snapshot maps,
so both are namespaced by the slot `az` -- there is no tag telling them apart, and none is needed.
Uniform scoping is also strictly *more* correct than scoping only stateless children: two
structurally identical conditional branches in different slots share a fingerprint, so without the
slot prefix their inner ids would collide on the client exactly as repeated stateless children do.
A **stateful** child (its own `view_id` boundary), an `?each` container (items addressed relative
to the container, not by global `az`), and a client-owned `?local` slot are left untouched -- only
the container/element `az` in the enclosing statics is prefixed. A stateful child is skipped by its
snapshot's `view_id`: the live path sets it via `make_child_snap`, and the SSR path
(`render_ssr_val`) sets it too, so the SSR HTML (which the client reuses on connect) and the live
snapshot produce identical ids -- without it, a stateful child nested in a stateless parent would
be scoped only at SSR and its diff ops would miss the DOM.

Prefixing a statics list is a `binary:replace` per element -- pure and deterministic in
`(prefix, statics)` -- so `scope_snapshot` memoizes it per `(prefix, fingerprint)` in the process
dictionary: a re-render or diff of the same slot (and each level of a deep nest, whose inner
statics would otherwise be re-walked once per ancestor) reuses the cached scoped statics instead of
re-scoping. Only the first render of a given slot pays the walk; the fingerprint keys the statics
the same way the client's statics cache does.

### Scoping must not touch user content

A static carries framework markers (`az="…"`, `<!--az:…-->`) *and* user bytes, and a static text
child is spliced verbatim (the raw-HTML seam), so a page that shows markup carries those same
sequences as ordinary content. Both scoping passes therefore discriminate rather than
search-and-replace blindly:

- **Compile time** (`scope_az/4`) is structural. The parse transform accumulates each static as a
  list of segments, with the markers it emits held as tagged `{az_attr, Id}` / `{az_slot, Id}`
  entries rather than bytes; scoping rebuilds exactly those through the backend's `az_attr/1` /
  `content_slot_open/1` with the fingerprint prepended, and copies literal segments through untouched.
  The fingerprint is taken over the *unscoped* segments, so scoping does not change it. Each dynamic
  attribute also leaves a `{dyn_attr, Name, Bytes}` segment carrying its name: HTML renders the name
  inside the dynamic, so without it two templates differing only in a dynamic attribute's name
  would share a fingerprint and the diff would patch one into the other, leaving the old attribute.
- **Runtime** (the `scope_static/3` renderer callback) has only bytes, so it anchors on the
  template's own fingerprint: every framework `az` in a compiled static is `<Fp>-<id>`, so the
  backend matches `az="<Fp>` / `<!--az:<Fp>` (HTML) or `"az":"<Fp>` (JSON), never the bare marker
  opener. After a pass the statics read `<Prefix>-<Fp>-<id>` and `f` becomes `<Prefix>-<Fp>`, so
  re-scoping an already-scoped snapshot anchors correctly too. The terminal backend writes no
  markers, so its `scope_static/3` is the identity.

## Server integration

The core engine (`arizona_template`, `arizona_render`, `arizona_diff`, `arizona_live`,
`arizona_stream`, `arizona_pubsub`, `arizona_js`, parse transform) is transport-agnostic. The
server is an `arizona_server` adapter package (the `server` env's required `adapter`), not part of
Arizona; each adapter routes natively and must pass the black-box
`arizona_server_conformance_SUITE` through its own `arizona_conformance_driver` -- the full
contract is in [adapters.md](adapters.md). The `arizona_roadrunner` package wires roadrunner in
through a thin layer of modules that translate between roadrunner's callbacks and Arizona's shared
pipeline (`arizona_cowboy` does the same for Cowboy with three):

- `arizona_roadrunner_server` -- the `arizona_server` adapter: boots the listener and compiles
  routes
- `arizona_roadrunner_router` -- compiles route specs into roadrunner's dispatch
- `arizona_roadrunner_http` -- HTTP handler; sends what `arizona_http:reply/3` returns
- `arizona_roadrunner_ws` -- WebSocket handler; answers the upgrade with `arizona_ws:upgrade/3`
  (the middlewares' stash rides the 101), starts the socket with `arizona_ws:init/1`, forwards
  frames to `arizona_socket`, and relays drain through `arizona_socket:drain/2`
- `arizona_roadrunner_controller` -- controller-route handler; maps what
  `arizona_controller:dispatch/3` returns onto roadrunner, routing a loop's messages to the
  controller's `handle_info/3`
- `arizona_roadrunner_req` -- implements the `arizona_req` behaviour (the request abstraction
  consumed by handlers), including the optional `resolve_route/3` for SPA navigate

The `arizona_req` behaviour is the boundary between the server and the engine: handlers and the
shared pipeline only ever see an `arizona_req:request()`, never roadrunner's native request type.

## Configuration -- `arizona_config`

Every `arizona` app-env value may be a literal or an environment-variable reference resolved at
startup. `arizona_config` centralizes both the read and the resolution:

- `get_env/1` / `get_env/2` -- drop-in replacements for `application:get_env(arizona, Key[,
  Default])` that pass the stored value through `resolve/1`. The scattered scalar reads
  (`arizona_origin`, `arizona_session`, `arizona_flash`, `arizona_crypto`, `arizona_sup`,
  `arizona_req`, `arizona_session_store_ets`) call these.
- `resolve/1` -- expands references in an arbitrary term. Called once at the top of each
  adapter's `start/2` (`arizona_roadrunner_server`, `arizona_cowboy_server`) to resolve the whole
  `server` opts map, so nested `port` / `scheme` / `tls` / `proto_opts` references work and every
  direct caller (the test server, CT suites) benefits without change.

Reference forms:

- `{env, "VAR"}` -- **required**. Returns `$VAR` as a binary; raises `env_not_set` (with a
  `format_error/2` message) when unset. For a secret with no sensible default. The value must be
  UTF-8 text, so write a random secret as Base64 or hex.
- `{env, "VAR", Default}` -- **optional**. Coerces `$VAR` to the type of `Default`, or returns
  `Default` when unset.

Coercion is by the default's Erlang type (env vars are always strings): integer, float (an
integer value like `"2"` reads as `2.0`), boolean (`"true"`/`"false"`, case-insensitive), binary,
atom (`list_to_existing_atom/1`), or list (a comma-split into trimmed binaries -- the
`csrf_origins` / `secret_key_previous` shape). The required form yields a binary. A default of
any other type (a map, a tuple, a list of atoms) has no coercion and raises `unsupported_default`
(with a `format_error/2` message) whether or not the variable is set.

`resolve/1` recurses into **maps, lists, and 2-tuples only**:

```erlang
resolve({env, Var}) -> ...;                 %% required
resolve({env, Var, Default}) -> ...;        %% optional, coerced
resolve(Map) when is_map(Map) -> #{K => resolve(V) || K := V <- Map};
resolve(List) when is_list(List) -> [resolve(E) || E <- List];
resolve({A, B}) -> {resolve(A), resolve(B)};
resolve(Other) -> Other.
```

Limiting tuple recursion to 2-tuples (proplist pairs like `{port, ...}`, `{certfile, ...}`) is
the safety property: route tuples (`{live, Path, Handler, Opts}` and friends -- all >=3-tuples)
fall to the `Other` clause and pass through untouched, so an operator-supplied literal `{env, _,
_}` sitting inside a route's `bindings`/`state` is never rewritten. Resolution is idempotent, so
resolving in `start/2` is safe even if a caller already resolved.

The flip side is that `env` is a **reserved tag**: a reference is recognised by shape alone, so a
proplist pair that merely happens to be keyed `env` (`{env, "production"}` among a listener's
options) is read as a reference to the variable `production` -- substituted when it is set, and
raising `env_not_set` when it is not. That message says `{env, _}` is the reference form, so a
hijacked pair is diagnosable; the fix is to key the option something else.

## MCP server

An Arizona app exposes a Model Context Protocol (MCP) server to AI agents (Claude Code, Cursor,
Claude Desktop) by implementing the `arizona_mcp` behaviour and mounting it on a route:

```erlang
{mcp, ~"/mcp", my_mcp, #{sessions => true, origins => [~"http://localhost:3000"]}}
```

MCP rides the same transport as everything else -- it is pure application-layer code, a controller
(`arizona_route:controller/1` turns an `{mcp, ...}` route into `arizona_mcp_handler` behind no
pipeline), with no MCP-aware feature in any server. The boundary: the server adapter supplies the
mechanism (routing, the request, the controller `{loop, ...}` reply, the
`{arizona_disconnect, _}` signal); Arizona supplies the JSON-RPC 2.0 envelope, `arizona_sse`
framing, the MCP lifecycle, the tool/resource/prompt registry, the session lifecycle, and the
peer/Origin/auth policy.

### Transport

MCP's Streamable HTTP maps onto controller reply kinds with no new transport feature:

- **POST** -- the client sends one JSON-RPC message. The handler decodes and dispatches; it returns
  a buffered `application/json` reply, or -- for a `tools/call` carrying a `_meta.progressToken`
  from a client that accepts `text/event-stream` -- answers as an SSE stream (the tool's
  `notifications/progress`, then the result, then close).
- **GET** (session mode) -- opens the long-lived server-to-client SSE channel as
  `{loop, 200, [event-stream headers], State}`; `handle_info/3` forwards server-initiated
  notifications and stops the loop on `{arizona_disconnect, _}`.
- **DELETE** (session mode) -- tears the session down.

The channel works on every protocol the adapter sends loops over; roadrunner wires them on h1, h2,
and h3 (h2/h3 multiplex many sessions over one connection with no head-of-line blocking). Every
`Push` flushes one frame to the wire with no coalescing, so a `notifications/*` message reaches the
agent at emit time.

### Progress streaming

When a token-bearing `tools/call` streams (the client accepted SSE), the tool runs in a worker
process so the connection loop is free to push its progress as it arrives. In **stateless** mode the
loop spawns the worker; in **session** mode the session spawns it (so the session stays responsive
to a cancel) and the worker reports its threaded-back state on completion. Either way the tool emits
via the `Ctx` handed to `handle_tool/4` -- `arizona_mcp:progress/2,3` relays each
`notifications/progress` to the POST's loop, which pushes it; the final result is the last frame,
then the loop stops. The context is inert (a no-op) for a non-streaming call, so a tool can always
call `progress/2,3`.

**A JSON-RPC object is encoded by whoever produces it, never by the process that writes it to the
wire.** `json:encode/1` rejects a binary that is not valid UTF-8, and a callback module can return
one; encoding at the producer keeps that failure inside the producer's crash guard, which answers
`-32603` like any other callback crash. So the tool worker frames its own progress notifications and
its final result (`arizona_mcp_handler:message_frame/1`), and the connection loop only pushes bytes;
the buffered reply paths encode inside the same guard. The one object that cannot be answered is a
server-initiated **notification** -- it carries no id -- so an unencodable one is logged and dropped
rather than taken out on the session process, which would kill every request in flight on it.

### Dispatch, cancellation, and timeouts

A request reusing the id of one still in flight is answered -32600, so an id always names one
worker.

Requests run in a worker process (the only exceptions are `resources/subscribe`/`unsubscribe`, which
own a session-keyed pubsub subscription and run no app code), so the session process never blocks on
app code -- it stays responsive to cancels, idle-reap, and server pushes even while a tool runs.
**Buffered** (non-streaming) requests are served through a one-at-a-time queue (so their state
threading stays serialized) and replied to asynchronously; a request that outlives
`request_timeout_ms` (default 60s) frees the client with a -32603 while the session keeps running
it. A **streaming** `tools/call` runs concurrently in its own worker, reading a state snapshot and
threading nothing back -- so the serialized buffered queue is the only path that mutates session
state, and nothing races on it. It has no timeout; it ends when the tool returns, on a cancel, or
when its connection does, which the session monitors.

Any in-flight request is cancellable: a `notifications/cancelled {requestId}` (routed to the
session) or a client disconnect kills the worker and frees the caller -- a buffered caller with a
-32603, a streaming POST loop told to stop. The session monitors each worker, so an unexpected
worker death frees the caller with a -32603 rather than hanging it.

An in-flight streaming request holds its session alive the way an attached channel does -- the idle
TTL is suspended while a stream runs, so a long stream is never reaped mid-run, and re-arms once it
finishes or is cancelled. A buffered worker deliberately does *not* hold the session: the idle TTL
stays the safety net that reaps, and so kills, a stuck buffered tool. Tearing the session down
(DELETE, idle TTL, or shutdown) kills any still-running worker, so a blocking tool cannot orphan and
run forever.

### Stateless vs session mode

Without `sessions => true` every request is self-contained: the handler runs `init/1` per request,
dispatches, and discards the state. With `sessions => true`, `initialize` mints an `Mcp-Session-Id`
and starts an `arizona_mcp_session` process (owned by `arizona_mcp_sup`, not linked to the
connection, so it outlives any single request); later requests carrying that id route to the process
via `arizona_mcp_session_registry`, which runs them one at a time (each in a worker, so a slow tool
never blocks the session) against its held state. A stateful callback's returned state threads back
into the session, so the session is genuinely stateful across requests; a crash answers `-32603` and
leaves the prior state intact. A session belongs to the route that opened it: the registry keys it
by the declared route (path, handler, options) and what the path captured, and any other route
answers its id as unknown. An idle session is reaped after `session_ttl_ms` (default 5 minutes).

### Resumability and server push

The session assigns a monotonic `id` to each emitted SSE event and buffers the last
`session_buffer_max` of them; a client that reconnects with `Last-Event-ID` gets the newer events
replayed. Two ways to push a `notifications/*` message:

- `broadcast/3` -- publishes to an `arizona_pubsub` channel; every session subscribed to it (via its
  optional `channels/1` callback) forwards the notification. Decoupled -- the caller holds no
  session reference.
- `notify/3` -- pushes to one session by its `Mcp-Session-Id`.

Both are no-ops for a session with no attached SSE channel.

### Resource subscriptions and templates

`resources/subscribe` joins the session to a per-uri `arizona_pubsub` channel
(`{mcp_resource, Uri}`); `arizona_mcp:resource_updated/1` broadcasts to it, so every subscribed
session forwards `notifications/resources/updated`. `resources/unsubscribe` leaves the channel, and
`pg` auto-removes a session on exit, so there is no per-session subscription bookkeeping. It is the
same fan-out path as `broadcast/3` + `channels/1`, just keyed per uri and joined at runtime. The
optional `resource_templates/1` callback backs `resources/templates/list` (URI templates like
`mem://user/{id}`), paginated through the same `list_reply`.

### Logging and completion

`logging/setLevel` stores a minimum severity in the session map (`log_min_severity`, default
`info`), threaded back like any other state; `arizona_mcp:log/3` resolves the level severity
caller-side and casts to the session, which emits a `notifications/message` only when the message is
at or above the stored minimum. `completion/complete` decodes the ref (`{prompt, Name}` |
`{resource, Uri}`) and the partial argument, calls the optional `complete/3` callback, and caps the
returned values at 100, setting `hasMore`. Both are capability-gated (`logging` / `completions`).

### Pagination

The `*/list` methods paginate with opaque cursors, framework-side: the `tools/1` / `resources/1` /
`prompts/1` callbacks keep returning their full list, and the transport slices it by an offset
cursor (base64 of the offset), emitting `nextCursor` when more remain. The page size is the route's
`page_size` opt (default 50), so a list that fits returns in one page with no cursor. A malformed
cursor is a `-32602`; an offset past the end returns an empty final page. The callbacks never see a
cursor. Because the cursor is an offset, it assumes a stable list across pages -- a list mutated
mid-pagination can skip or repeat an item (acceptable for the near-static MCP lists, and a
`list_changed` notification has the client re-list anyway).

### Resource limits and keep-alive

Three opt-in knobs bound a session-mode route. `max_sessions` caps the live sessions **per route**
(counted by the declared route, whatever spelling of its URL or `:param` values a session came by,
so two routes sharing a handler module still cap independently); an `initialize` past the cap is
answered with a `503` plus a JSON-RPC error body. The count is read just before starting, so a burst
of concurrent initializes can admit a few over the cap -- fine for a soft limit.
`session_max_pending` (default 100) bounds the per-session buffered-dispatch queue and, counted
apart, the session's running streaming calls; a request arriving at the cap is rejected with a
-32603. `session_keepalive_ms` (default 30s, `infinity` disables) makes the session emit a periodic
`roadrunner_sse:comment/1` over an attached channel so idle proxies don't close the stream; the
comment carries no event id, so it is never buffered for resumption, and the timer runs only while a
channel is attached.

### Capability gating and security

`init/1` returns an atom-keyed capability map; the transport serves `resources/*` and `prompts/*`
only when the matching capability was advertised, answering `method not found` otherwise. Tools are
always available. Before any dispatch a request passes the security gate: the `Origin` allowlist (a
DNS-rebinding defense), the loopback-peer check unless `allow_remote_access => true`
(`arizona_req:peer/1`; with no `auth` a request carrying a proxy's forwarding header is refused
too), and the route's optional `auth` hook, which is handed the
`arizona_req:request()`.

### Known caveat -- loop backpressure

The SSE channel pushes notifications into the loop process's mailbox. If an app pushed faster than
the client drains, an h1 loop mailbox is unbounded (h2/h3 have implicit stream-window backpressure).
A dev-tool MCP server pushes trivial volume, so this is not on the critical path; it matters only
for a deployment streaming high-volume notifications.
