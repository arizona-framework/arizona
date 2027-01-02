# MCP servers

Arizona can serve the [Model Context Protocol](https://modelcontextprotocol.io) (MCP), so an AI
agent (Claude Code, Cursor, the MCP Inspector, ...) can call into your app. You write a handler
module that exposes **tools**, **resources**, and **prompts**, and mount it on a route. The
transport is MCP's Streamable HTTP (JSON-RPC over HTTP POST, with an optional SSE channel for
server-initiated messages); it rides the same listener as the rest of your app, on any server
adapter with the `mcp` capability (roadrunner and Cowboy both have it).

Two shapes fall out of the same engine:

- A **dev tool**: a coding agent introspects your *running* dev app (its routes, its docs) and
  runs code against it. Localhost, single developer, trusted.
- A **user-facing server**: your app exposes its features as tools to end-users' agents at
  runtime. Untrusted and concurrent, so the session, auth, and resource-limit features earn their
  keep.

Arizona ships a batteries-included dev tool, [`arizona_dev_mcp`][dev]. Add it to your **dev**
server's routes and point a coding agent at it:

```erlang
arizona_dev_mcp:route(~"/mcp")
```

`route/1` defaults to `sessions => true` (so `eval` is a persistent REPL); `route/2` merges extra
opts. You can mount it as-is (jump to [Introspection tools](#introspection-tools)) or write your own
-- this guide covers both.

[dev]: https://github.com/arizona-framework/arizona/blob/main/src/arizona_dev_mcp.erl

## The behaviour

An MCP server is a module with `-behaviour(arizona_mcp)`. Only three callbacks are required --
`init/1`, `tools/1`, and `handle_tool/4` -- the rest (resources, prompts, completion, logging) are
optional and gated by the capabilities `init/1` advertises.

```erlang
-module(my_mcp).
-behaviour(arizona_mcp).
-export([init/1, tools/1, handle_tool/4]).

init(_InitParams) ->
    %% {ok, ServerInfo, Capabilities, State}
    {ok, #{name => ~"my_app_dev", version => ~"0.1.0"}, #{tools => #{}}, #{}}.

tools(_State) ->
    [
        #{
            name => ~"list_routes",
            description => ~"List the routes this app serves",
            input_schema => #{type => ~"object", properties => #{}}
        }
    ].

handle_tool(~"list_routes", _Args, _Ctx, State) ->
    Lines = [format_route(R) || R <- my_app:routes()],
    {reply, iolist_to_binary(lists:join($\n, Lines)), State}.

%% Route tuples are not all one shape: `{live|post|..., Path, Handler, Opts}` is a
%% 4-tuple, `{ws|asset|reload, Path, Opts}` a 3-tuple, `{match, Spec, Path, Handler,
%% Opts}` a 5-tuple. Destructuring a single shape in the generator head would
%% silently drop every other route, so match per clause and keep a catch-all.
format_route({Type, Path, Handler, _Opts}) when is_atom(Handler) ->
    io_lib:format("~p ~ts -> ~p", [Type, Path, Handler]);
format_route({Type, Path, _}) ->
    io_lib:format("~p ~ts", [Type, Path]);
format_route(Other) ->
    io_lib:format("~p", [Other]).
```

`handle_tool/4` returns `{reply, Result, State}` (a binary, or a map with `content` /
`structured_content`) or `{error, Message, State}` for an in-band tool error. The returned `State`
threads back into the session, so state mutated by one call is visible to the next.

## Mounting it

Add an `mcp` route. For a dev tool, run it in **session mode** so per-session state (like a REPL's
bindings) persists across calls:

```erlang
{mcp, ~"/mcp", my_mcp, #{sessions => true}}
```

The `Origin` check is a DNS-rebinding defense: a request with no `Origin` (a CLI agent, or the
Inspector's proxy) is allowed; a browser `Origin` must be in the `origins` allowlist, which defaults
to empty. So a CLI agent needs no `origins` at all -- omitting it blocks every browser origin, the
safest posture. Add `origins => [~"http://localhost:PORT"]` only to allow a direct browser-based
client.

### Connecting an agent

```bash
claude mcp add --transport http my-app-dev http://localhost:4040/mcp
# or, to explore by hand:
npx @modelcontextprotocol/inspector
```

To have it for everybody who works on the project, commit it as `.mcp.json` in the project's root.
Claude Code reads that file. In an interactive session it asks each person before it first uses a
server from it; `claude -p` doesn't ask, and `arizona_dev_mcp` runs any code it is given:

```json
{
  "mcpServers": {
    "my-app-dev": {
      "type": "http",
      "url": "http://localhost:4040/mcp"
    }
  }
}
```

The server is there while the app runs, so start the app before the agent, or reconnect from `/mcp`
in Claude Code. Other agents have a file of their own for the same address.

## Introspection tools

The built-in `arizona_dev_mcp` ships these, each a thin wrapper over data the running node already
has. Mount it with `arizona_dev_mcp:route(~"/mcp")` and point your agent at `/mcp`:

- `list_routes` -- the routes of every running listener, grouped by listener name, whether the
  application started it from the `server` env or the host started it through an adapter.
- `describe_component` -- a component's kind (stateful/stateless), its exports, and its moduledoc.
- `get_docs` -- a module's or function's documentation via `code:get_doc/1` (EEP-48).
- `get_source_location` -- where a module (or function) is defined.
- `reloader_status` -- the dev reloader's current compile error (`arizona_reloader:get_error/0`)
  **plus loaded-vs-disk drift**: the modules whose loaded code differs from their beam on disk. A
  node serving stale code otherwise reads "ok", so the drift list is the useful half.
- `get_logs` -- recent log output from the running node, filtered by `tail`, `level`, `grep` and
  `since`. Each reply ends with a cursor; passing it back as `since` returns only what was logged
  after that read, so a loop that checks the logs after every action stops re-reading its own
  previous window. An agent driving the node has no terminal, so without this a crash report --
  the one artifact naming the module and line -- is unreadable, and a live process dying on every
  interaction reads back as a healthy app. Output produced by the MCP's own tool calls is
  excluded, so an `eval` that logs does not come back as the app's behaviour. Backed by a bounded
  ring (`arizona_dev_log`) installed with the first listener that serves this route, so a node
  that never had one captures nothing, and what was logged before an agent connected is there. It
  shows whatever the app's own logger level already allows: `logger` applies the primary level
  before any handler, so capturing below it would mean raising the app's level -- changing the
  system in order to observe it. Crash reports are `error`, so the case this exists for is
  unaffected.
- `view_state` -- a live view's current bindings, by `view_id`; omit it to list the live views,
  the process of each and their child views. Two tabs on one page hold the same id in two
  processes: the reply then names both, and `pid` picks one. Long state is cut, so the reply ends
  with the binding keys; `key` reads one binding with more room. A process too busy to answer
  within 5 seconds is named rather than left out. Where `get_logs` answers "what happened", this
  answers "what does this view believe now", which is what separates a slot rendering a stale
  value from a slot that has no dependency at all (see "The invariant" in
  [architecture.md](architecture.md)). Live views are found by scanning processes, not through a
  registry: a live process is spawned per WebSocket and linked to it, never registered by id, and
  a dev-only scan avoids adding bookkeeping to every connection for a tool used a handful of
  times. A view exists only while a page holds its socket.
- `trace_view` -- what each event did to a live page, by `view_id`. The first call starts the
  trace, the next ones read it, `stop` ends it, and `since` takes the cursor each reply ends with.
  For an event it shows the payload, what the process died of, the bindings that changed, the
  effects, the ops the diff made, and the slots of the view with their template line and what each
  reads: the ones that read a changed binding, then the others. So it answers what `view_state`
  can't: the state changed, and no slot reads it. At most 10 effects of the hooks, 10 of the
  handler, 10 ops and 20 slots of each kind are listed, and long values are cut. Not shown are
  slots inside a conditional branch, a component or a list item, a component that its page gave
  new props, and an event for a view id the page doesn't have (`get_logs` has that warning). It
  needs session mode, keeps the last 50 events, and ends after five minutes without a read or with
  the session. It is an OTP trace session on that one process: without a trace nothing is added to
  any page, during one the node's other pages pay a few microseconds an event.
- `send_event` -- raises `event` in the live page that holds `view_id`, with `payload` as the
  handler gets it, so an agent can try a change with no browser of its own. The route's `on_event`
  hooks and the real handler run, whatever they do: one that deletes, deletes. What changes is
  sent to the open page, and the reply names it, or says that a hook refused the event, or why the
  page ended: a crash with its file and line, or a value that can't be written as JSON, such as
  text that isn't UTF-8. What the handler sent its own process (`?send`) comes later and isn't
  named. To see which slots an event reached, call `trace_view` first. It doesn't show that an
  element on the page raises this event, nor what the browser would have added to the payload,
  such as a form's fields. It waits 15 seconds for the handler, or `timeout_ms`, at most 50
  seconds.
- `app_info` -- `application:get_key/2`, `erlang:system_info/1`.
- `render_component` -- render a view/component module to HTML with given bindings. A render that
  fails answers the reason and the stack, with file and line where a frame has them.
- `render_route` -- a page by its `path`, as a browser asks for it: the route that takes it, each
  middleware step and the one that stopped it, the status, the headers and the page, or the crash
  with its stack in place of the error page. So it answers why a page redirects. `session` is what
  the app stored at a login (`{"user_id": 42}`), so no cookie is needed to see a page behind one;
  `headers` and `cookies` are there too. With several listeners the first by name that has a page
  there answers, and `listener` picks one. It makes no HTTP request: the page's middlewares and
  `mount/1` run as for one, but what the server adds is missing, such as the headers of `cors/1`
  and `security_headers/0,1`, and the request comes from 127.0.0.1, over plain HTTP unless
  `scheme` is `https`, with the host `localhost` unless `headers` gives another. Other routes than
  pages are named and not asked. It is stopped after 30 seconds or at 256 MB.
- `check_pages` -- every page at once: those that crash, with the line, those that a middleware
  step stops, and the slots that use a binding they don't read, as `explain_template` marks them,
  in the page's view and the views within. Each is asked as `render_route` asks one. One that
  renders is then mounted in a live process, as its WebSocket would mount it, and left again, so
  one that crashes only as it connects or as it is left is told too; what comes later, such as a
  timer, is not. So `mount/1` runs twice and `unmount/1` once for each page, as when a browser
  opens and closes it. A route whose path takes a value is named, and asked when `paths` holds a
  path for it; with `paths` only those are asked. `session`, `scheme` and `listener` are as for
  `render_route`, but without `listener` the pages of all are asked. A page has 8 seconds to
  answer and 8 to mount, and after 40 no other is begun.
- `explain_template` -- a template slot by slot, with no event and no page needed: the template
  line of each, what it holds and which bindings it reads. `view_id` takes a live view with the
  bindings it has now; `module` with `bindings` mounts a stateful component, or takes a stateless
  one, and shows it as before a socket connects. A slot of a view that uses a binding without
  reading it is marked with `!`, as it keeps its old value when that binding alone changes:
  `maps:get(count, Bindings)` in place of `?get(count)`, or a helper that is handed all of
  `Bindings`. That is found by rendering the view again with each binding changed and taken away,
  so the slots' code runs with such values too; where `render/1` itself fails on them, the answer
  says it can't tell. No mark is no proof: a branch that isn't taken doesn't run, and of an
  `?each` only the first item does. A `?stateful` child is named, not entered. It is stopped after
  30 seconds or at 256 MB.
- `reload` -- **force a compile+reload sync now**: recompile the project (via `rebar_agent` under
  `rebar3 shell`) and reload every module whose beam on disk differs from the loaded code, except
  modules of an app listed in rebar3's `app_reload_blacklist` -- reloading purges the old code,
  which kills any process still lingering in it. This is the action to take when `reloader_status`
  reports drift. A compile that fails is answered with the file, line and message of each error in
  the project's `.erl` files. `reloader_status` keeps them until a compile succeeds, and so does
  every page of a listener with a reload route, which then shows the error in place of the page.
  For a failure elsewhere, in a dependency for instance, the reply says to read the console
  running the server. It **swaps running code** in the live node, so it sits behind the same
  localhost-only gate as `eval` (see below), not the read-only introspection tools.
- `eval` -- run Erlang in the live node (see below).

It also serves one resource, `arizona://guide`: [Building an app with Arizona](../priv/agents.md),
written for coding agents. It ships in the package (`priv/agents.md`), so it fits the installed
version and an agent can read it with no node running. The answer to `initialize` names it in its
`instructions`, a text a client may show to its model; a server of your own sets it with the
`instructions` key of the server info `init/1` returns.

## `eval`: powerful, and a footgun

`arizona_dev_mcp`'s `eval` tool runs Erlang in the live node and keeps its bindings across calls (a
REPL the agent drives), by scanning/parsing/evaluating against the session's `erl_eval` bindings:

```erlang
handle_tool(~"eval", #{~"code" := Code}, _Ctx, #{bindings := Bindings} = State) ->
    case eval_code(Code, Bindings) of
        {ok, Value, NewBindings} -> {reply, format_value(Value), State#{bindings := NewBindings}};
        {error, Message} -> {error, Message, State}
    end.
```

Code that fails while it runs answers the reason and the stack, with file and line where a frame
has them. Code that does not parse answers the parse error alone.

This is what makes a dev tool genuinely useful -- the agent can inspect any state and call any
function. It is also **arbitrary remote code execution**, so `eval` is always available but the dev
route is **localhost-only by default**: `arizona_dev_mcp:route/1,2` set `allow_remote_access => false`,
and the MCP handler refuses any request whose peer is not a loopback address -- regardless of which
interface the listener bound. That peer check -- the route protecting itself rather than
being gated per tool -- is the primary guard, alongside the `Origin` check and
keeping this a dev-only dependency; set `allow_remote_access => true` only on a network you trust.

**The peer check cannot see past a proxy or tunnel.** It trusts the immediate TCP peer, so a
same-host reverse proxy or a dev tunnel (ngrok/cloudflared/port-forward) makes every remote client
look like loopback -- and binding the listener to loopback does *not* help (the tunnel connects to
loopback anyway). A route with no `auth` therefore also refuses, with a `403` naming the remedy, a
request carrying a header such a hop adds: `Forwarded`, `X-Forwarded-For`, `X-Forwarded-Host`,
`X-Forwarded-Proto` or `Via`. A proxy or tunnel that adds none of them still passes (nginx's plain
`proxy_pass`, an `ssh -R` forward), and the `Host` is not judged, so this narrows the gap without
closing it. Whenever the port is reachable through anything but a direct local socket, gate `eval`
with an `auth` hook (a shared secret) instead; `proto_opts => #{ip => {127,0,0,1}}` only hardens a
*direct* remote connection, and `proxy_protocol => true` lets a client spoof the peer. Running it in
session mode means a slow eval runs in the session's worker, so it is cancellable rather than
wedging the session, and its client is freed after `request_timeout_ms` unless the call streams (see
[Limits](#limits)).

A listener serving `arizona_dev_mcp` logs a warning as it starts, naming it and any other
development feature it has on.

## Sessions belong to their route

A session is found only through the route that opened it: on any other `mcp` route its id is unknown
(`404`), so a session opened behind one route's `auth` cannot be used through a route with a weaker
one. When the path captures values (`{mcp, ~"/t/:tenant/mcp", ...}`), it is also found only under
the values it was opened with, so an `auth` hook that decides by the path keeps one tenant's session
out of another's URL. This covers every verb and `notifications/cancelled`.

The route is the one you declared, not the URL's spelling: `/mcp/` and `//mcp` reach the same
sessions as `/mcp`, and all of them, whatever a `:param` captured, count toward one `max_sessions`.
Two listeners given the very same route (path, handler and options) share its sessions and its
count; different options make them different routes.

`auth` runs on every request, but a session is not tied to the credential that opened it: another
client that passes the same route's `auth` and knows the session id can use the session. Ids are
random, so treat one as a secret.

## Limits

A **buffered** request (one JSON reply) waits its turn in the session and is bounded by
`request_timeout_ms`. A **streaming** one (a `tools/call` with a `progressToken`, from a client that
accepts `text/event-stream`) has no timeout: it runs until the tool returns, the client cancels it
or disconnects, or the session ends. `session_max_pending` caps each kind on its own, the buffered
requests waiting and the streaming calls running; one past the cap is answered `-32603` ("Session
overloaded"). Without `sessions` there is no session to count in, so only the server's own
limits bound the calls running at once.

A request whose id is that of one still in flight in the session is answered `-32600`: the first
keeps running, and stays cancellable by that id. A buffered request that timed out is still in
flight while its tool runs.

## Route options

All optional, with safe defaults; a route that sets none behaves as a plain stateless MCP server.

| Option | Default | Meaning |
| ------ | ------- | ------- |
| `sessions` | `false` | Opt into stateful sessions (`initialize` mints an `Mcp-Session-Id`). |
| `origins` | `[]` | `Origin` allowlist (no-`Origin` requests are always allowed). |
| `auth` | none | A per-route auth hook run after the `Origin` check: `fun((arizona_req:request()) -> ok \| {reject, Status})` or `{Module, Function}`. |
| `allow_remote_access` | `false` | Localhost-only unless `true`: refuse a non-loopback peer and, with no `auth`, a request marked as forwarded (a proxy that adds no header still passes -- use `auth`). |
| `max_sessions` | unbounded | Cap on live sessions for this declared route, all its `:param` values together; `initialize` past it gets a `503`. |
| `session_ttl_ms` | `300000` | Idle timeout before an abandoned session is reaped. |
| `request_timeout_ms` | `60000` | How long a buffered request waits before the client gets a timeout. Streaming calls have none. |
| `session_max_pending` | `100` | Cap per session on queued buffered requests, and separately on running streaming calls. |
| `session_keepalive_ms` | `30000` | SSE keep-alive comment interval (`infinity` disables). |
| `page_size` | `50` | Page size for `*/list` pagination. |

See [architecture.md](architecture.md) for how the transport, sessions, and dispatch work under the
hood.
