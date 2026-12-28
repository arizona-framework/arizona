---
description: Test structure, handler modules, CT suites, and E2E conventions
paths:
  - "test/**"
  - "e2e/**"
---

# Testing Conventions

Four layers, in the order to reach for them:

| Layer | Where | Run |
|-------|-------|-----|
| Common Test (default) | `test/*_SUITE.erl` | `make test-ct`, `rebar3 ct --suite=arizona_diff_SUITE` |
| Inline EUnit (private fns only) | `-ifdef(TEST)` blocks in `src/*.erl` | `make test-eunit`, `rebar3 eunit --module=arizona_socket` |
| Playwright E2E | `e2e/parallel`, `e2e/sequential`, `e2e/json` | `make test-e2e` |
| Vitest (client JS) | `assets/js/*.test.js` | `make test-js` |

**New tests go in a CT suite.** Inline EUnit exists only to reach module-private functions;
grep `-ifdef(TEST)` in `src/` for the current set. There is no `test/*_test.erl`
module -- parse-transform tests live in `test/arizona_parse_transform_SUITE.erl`, a CT suite.

## Suite conventions

- One suite per module under test, named `<module>_SUITE`. Group related cases with
  `groups/0`, and mark a group `[parallel]` when its cases share no global state.
- Test helpers expose values; assert with the stdlib macros (`?assertMatch` with a `when`
  guard for anything structured, `?assertEqual` for scalars).
- `test/support/` is on the code path under the `test` profile. Fixtures live there, never
  inside a suite.

### Binding a listener -- always `arizona_test_port:pick/0`

Any suite that starts a real listener (HTTP, WebSocket, MCP) **must** take its port from
`arizona_test_port:pick/0`. It binds an ephemeral port (`0`), reads it back, and releases it,
so nothing is deterministic across VM restarts. Do **not** hand-roll a `Base + counter`
scheme: the counter restarts at 1 in every fresh VM, so the first listener of every run lands
on the same port -- colliding with a prior run's socket in `TIME_WAIT` and with any parallel
checkout of this repo, which surfaces as `eaddrinuse` in `init_per_suite` and then cascades
into unrelated suites through a half-started application. `pick/0` also re-rolls past the
WHATWG "bad ports" ceiling (10080), since a browser -- and the MCP SDK client the conformance
suite drives -- refuses to connect to one of those.

Current users: `arizona_app_SUITE`, `arizona_ws_SUITE`, `arizona_roadrunner_http_SUITE`,
`arizona_mcp_e2e_SUITE`, `arizona_mcp_conformance_SUITE`, `arizona_bench_lib`. A suite whose
server assigns the port itself and reads it back needs nothing.

## E2E tests

Playwright, split into projects/directories, all served by
`scripts/start_test_server.sh` on `$PORT` (default 4041):

- `e2e/parallel/` -- `fullyParallel`, run in Chromium (project `chromium`), Firefox (project
  `firefox`) and WebKit (project `webkit`). Where they rightly differ, a spec states what each
  does by `browserName`; it skips one only when nothing can be checked there. The default: a spec
  belongs here unless it mutates state the whole server shares. Two worth knowing about because
  their setup is unobvious -- `arizona_os` drives the native-shell capability seam against the
  real client with a fake `window.__arizona_os__` installed via `page.addInitScript` (the
  Electron-preload equivalent), and `arizona_stream_siblings` covers a stream `?each` among static
  siblings, the shape whose container render must patch through the slot marker rather than the
  enclosing element.
- `e2e/sequential/` -- `workers: 1`, and `dependencies` on the other projects, so it runs
  after them and alone. A spec belongs here if it disturbs every connection on the server: the
  drain spec soft-drains the whole listener, and the reload spec (a JSON client) turns the dev
  reloader on node-wide, so every socket opened before it fires closes `1001` and remounts its
  view empty. Run beside another project, either one resets that project's pages mid-test.
  Serializing buys ordering, **not** state isolation -- the e2e server starts once for the
  whole run, so anything keyed globally outlives every test. A spec needing isolation must scope
  its own state (the chat spec scopes its pubsub channel to the `:room` path segment and visits
  a fresh random room per test); putting it here instead will not fix it.
- `e2e/json/` -- the `?json` wire e2e. A real WebSocket client, no browser
  (`e2e/utils/json_client.js`), driving the JSON views over the live server.

`make test-e2e-chromium` / `test-e2e-firefox` / `test-e2e-webkit` / `test-e2e-sequential` /
`test-e2e-json` run one project (`test-e2e-sequential` passes `--no-deps`, so it skips the
projects it waits for).

## `test/support/`

Do not read it as a list -- read it as categories. A new fixture joins one of these and
follows its naming.

| Category | Naming | Header | Notes |
|----------|--------|--------|-------|
| Route-level live pages | `arizona_<page>` | `arizona_stateful.hrl` | Routed in `arizona_test_server:routes/0` |
| Embeddable stateful components | `arizona_<thing>` | `arizona_stateful.hrl` | Instantiated via `?stateful(...)`; never their own live process |
| Stateless templates / layouts | `arizona_<name>`, `arizona_*_layout` | `arizona_stateless.hrl` | Pure `render/1` |
| HTTP controllers | `arizona_*_controller` | plain module | Reached by `arizona_js:fetch/2`; export the action (default `handle/1`) |
| `?json` render target | `arizona_json_*` | `arizona_stateful.hrl` | Drive the `e2e/json` specs and `arizona_json_SUITE` |
| Render target outside core | `arizona_text_backend` | `-behaviour(arizona_renderer)` | Named by backend (`arizona_template:target(arizona_text_backend, Elems)`) in the parse transform suite |
| MCP servers | `arizona_mcp_*_server` | `-behaviour(arizona_mcp)` | Minimal / crashing / unencodable variants for the MCP suites |
| `?local` fixtures | `arizona_local*`, `*_local` | either | Client-owned slots: content, attribute, nested, XSS |
| Parse-transform + diff shapes | `arizona_conditional_*`, `arizona_each_*`, `arizona_nested_*`, ... | either | One module per compile/diff shape under test |
| Benchmarks | `arizona_bench_*` | `arizona_stateful.hrl` | Workloads for `make bench` (`scripts/bench.escript`) |
| Test infrastructure | see below | plain modules | Machinery, not fixtures |

Test infrastructure, by what each is for:

- `arizona_test_port` -- free-port picker (mandatory, see above).
- `arizona_test_server` -- the E2E/dev server: `start/0`, `stop/0`, and `routes/0` (exposed so
  `arizona_dev_mcp`'s `list_routes` tool can introspect the live routes).
- `arizona_test_log_handler` -- a `logger` handler that forwards each event to a test pid, so
  a suite can assert a specific log was emitted.
- `arizona_test:request/1` (in `src/`, for apps) -- a valid request from a few fields; prefer it
  where a test needs a request and no adapter behaviour of its own.
- `arizona_req_test_adapter` -- stub `arizona_req` adapter. `new/0` returns the canonical test
  request used for every `arizona_live:start_link` call in the suites, and its
  `resolve_route/3` reads a `routes` map off the raw value, so route wiring is testable
  without a listener.
- `arizona_failing_session_store` -- an `arizona_session_store` whose read always fails, for
  asserting that a store failure is observable and distinct from a genuinely absent session.
- `arizona_bench_lib` / `arizona_profiler` -- harnesses for `scripts/bench.escript` and
  `scripts/profile.escript` (`make bench`, `make prof`).

## Handler fixture rules

Handlers pick one of the two header forms:

- `arizona_stateful.hrl` -- live handlers: route-level pages and embeddable components
  (`mount/1`; pages get request data as bindings via `arizona_middleware:extract/1`
  middlewares, components are instantiated via `?stateful(...)` in a parent template).
- `arizona_stateless.hrl` -- pure template modules (`render/1` only).

**Mount rule:** `mount/1` builds a **fresh** map literal and pulls each accepted override via
`maps:get/3`. Never `maps:merge(Defaults, Bindings)` or `Bindings#{...}` -- a navigate carries
arbitrary keys from previously visited pages, and merging lets a foreign key collide with a
handler-owned default.

### Route-level pages (`arizona_stateful.hrl`)
- `arizona_page.erl` -- page with 3 stateful counter children, connected status
- `arizona_about.erl` -- about page with `handle_info/2` tick timer, `az-hook="Tick"`, SPA navigation
- `arizona_crashable.erl` -- crash fixtures: `mount`, `handle_event`, and `handle_info` crash paths
- `arizona_chat.erl` -- pubsub cross-tab messaging, stream-based, owner-guarded delete; channel scoped per `:room` path segment
- `arizona_datatable.erl` -- stream sort/move/reset, 5 initial rows
- `arizona_mixed_children.erl` -- stateless + dynamic children, az numbering correctness
- `arizona_os_demo.erl` -- native-shell (OS) capability seam e2e fixture (route `/os`): capability-gated UI via the `?connected` binding pattern, server-emitted + client-triggered `arizona_os` commands, inbound OS events into `handle_event/3`
- `arizona_scroll_home.erl` / `arizona_scroll_about.erl` -- dedicated E2E scroll fixtures (tall content + hash anchor + replace-nav button). Routed at `/scroll-home` and `/scroll-about`; kept off the demo nav to avoid polluting the other E2E cases. `/scroll-section` routes `arizona_scroll_about` under an extra layout (`arizona_scroll_layout`), so an SPA navigate there degrades to a full page load.
- `arizona_session_gate.erl` -- `on_event` e2e fixture (route `/session-gate`): the hook looks up a session record `arizona_session_gate_controller` keeps on the server, so revoking or rotating it refuses the next click
- `arizona_todo.erl` -- stream operations (add/remove/update/clear/move/insert_at/reset_with)
- `arizona_timer.erl` -- `handle_info/2` with set_message/set_message_with_effect
- `arizona_effectful.erl` -- dispatch_event effects (notify/multi/noop)
- `arizona_stream_with_child.erl` -- stream items each wrap an embedded `arizona_counter`; used to test child views surviving dep-skip
- `arizona_root_counter.erl` -- minimal counter view (inc/dec/noop) for `arizona_live` machinery tests
- `arizona_no_info_root.erl` -- view without `handle_info/2`; asserts inbox messages are silently dropped

**Spawn rule:** `arizona_live:start_link/4,5` spawns a handler as a **route root**. A stateful
handler embedded as a child (via `?stateful`) is never spawned as its own live process -- drive
embedded-handler behaviour either via direct calls (`arizona_stateful:call_mount/2`,
`arizona_render:render_to_iolist/2`) or via a parent that embeds it and dispatches events to it.

**Callback shapes that bite:** `handle_update/3` -- `(Params, Bindings, Effects) -> {Bindings,
Resets, Effects}` (e.g. `arizona_counter`), not the 2-arg form; `handle_event/3`;
`handle_info/2`; and a layout is a stateless `render/1` that splices the page through
`?inner_content` (e.g. `arizona_layout`), not a `render/2` taking the inner content as an
argument.
