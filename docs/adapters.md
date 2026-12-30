# Server adapters

Arizona runs on any HTTP/WebSocket server through an **adapter**, a package of its own. Two exist:
[`arizona_roadrunner`](https://github.com/arizona-framework/arizona_roadrunner) (`adapter =>
arizona_roadrunner_server`) and
[`arizona_cowboy`](https://github.com/arizona-framework/arizona_cowboy) (`adapter =>
arizona_cowboy_server`), and both pass the conformance suite. Cowboy's is also the worked example
of an adapter for a server whose router cannot express the routing contract: it mounts one
catch-all route and matches in `arizona_route_table`. This page is the contract an adapter meets
and the core functions it builds on.

Everything security-relevant or user-visible is decided in core, once: what a route means, the
CSRF check, sessions and cookies, what a page, an upgrade, or a controller answers. An adapter
**routes natively** and **maps** core's answers onto its server. What core cannot enforce, the
black-box `arizona_server_conformance_SUITE` checks (see [Conformance](#conformance)).

## Configuration

The application starts the `server` env's listener through the adapter its required `adapter` key
names; Arizona ships none, so there is no default. Every other key but `drain_timeout` is the
adapter's own:

```erlang
{arizona, [
    {server, #{
        adapter => my_cowboy_adapter,
        drain_timeout => 5000,
        routes => [...]
        %% ...my_cowboy_adapter's own options
    }}
]}
```

By convention an adapter also takes `compress` and `error_template`, and builds the `BuildOpts` it
compiles its routes with by calling `arizona_route:build_opts(Routes, Opts)` with the listener's
routes and options, never by hand: that is where the listener option set lives (`compress`,
`error_template` when set, and `reload_url` when the listener serves a `{reload, Path, _}` route,
which gives its live routes the reloader's features), so a new option needs no adapter change (it
also logs the start's one warning about development features, so call it once per listener start,
not per recompile). `error_template` is a `{Module, Function}` answering a page crash on any of the
listener's live routes, in any render target; unset, a crash answers plain text naming the request
ID (see the `arizona_http` moduledoc).

### The WebSocket frame limit

A client may send a frame of up to 1 MiB on Roadrunner and 10 MiB on the Cowboy adapter. The largest
one Arizona needs is an event carrying a form's fields. The limit is what one client can make a
session buffer, so set it to what the app's largest form needs, with room for the client's
fingerprint announcement (about 10 KB):

```erlang
%% arizona_roadrunner: a message may not be smaller than a frame, so set both
#{proto_opts => #{ws => #{max_frame_size => 262144, max_message_size => 262144}}}

%% arizona_cowboy
#{ws_opts => #{max_frame_size => 262144}}
```

A frame over it closes the connection (`1009`), its event lost, and the client reconnects.

### The request ID

`arizona_req:new/3` takes a `request_id` the adapter generates for each request:

- **Server-generated**, never copied from the client (an `X-Request-Id` header), so a client cannot
  make its request's log lines read as another's; the 500 a page crash answers shows it, so the
  user can quote it.
- **1 to 64 bytes of `A-Z`, `a-z`, `0-9`, `_` and `-`**, a token safe unescaped in a log line, a
  header or a page; `new/3` raises `{bad_request_id, Value}` on anything else, and
  `{missing_request_keys, Keys}` when it, `method`, `path` or `qs` is left out. 16
  lowercase hex characters from `crypto:strong_rand_bytes(8)` is a good choice (roadrunner's own,
  and what the cowboy adapter mints): 64 random bits is plenty to correlate with a timestamp, and
  hex reads aloud unambiguously.
- **Kept across a navigate**: the request an adapter rebuilds in `resolve_route/3` carries the
  upgrade's ID, so a WebSocket session has one.

Core puts the ID on every response it builds, as an `x-request-id` header `arizona_req:flush/1`
adds last (replacing one a middleware stashed; `arizona_controller:dispatch/3` also drops one an
action's reply set), so an adapter that sends `flush/1`'s lines as they are sends it with no code
of its own. Responses no Arizona request is behind carry none: the router's own answers (a 404, a
405, an `OPTIONS` 204), an asset, a WebSocket upgrade whose `_az_path` is no live route (its
`404`), and the adapter's own 500 for a crash in a controller action or a WebSocket upgrade's
middleware. A cross-origin `fetch` reads the header only when the route's
`arizona_middleware:cors/1` lists `~"x-request-id"` in `expose`. A WebSocket session names its ID
on its connect frame (`i`) and in a crash's or a refusal's close reason.

Core puts the ID in the logger metadata (`request_id`) of the process it runs in, at its own entry
points, so the adapter need not, whatever process layout it has. A process the adapter **reuses
across requests** must replace (not merge) its logger metadata per request, so a request that
never reaches core (an asset, a 404) does not carry the previous one's ID. The conformance suite
checks the format, that every request gets its own, and that a client's `x-request-id` is not
used.

## The pieces

| An adapter provides | Built on | Contract |
| ------------------- | -------- | -------- |
| Listener lifecycle | `arizona_server` behaviour, `arizona_server_registry` | start, stop, drain, recompile routes |
| Request access | `arizona_req` behaviour | parse callbacks, `read_body/1`, `scheme/1`, `resolve_route/3` |
| Its router | `arizona_route`, `arizona_route_table` | the [routing contract](#routing) |
| Live pages | `arizona_http:reply/3` | reply as returned, plus framing |
| WebSocket | `arizona_ws:upgrade/3`, `arizona_ws:init/1`, `arizona_socket` | the [WebSocket](#websocket) mapping |
| Controllers | `arizona_controller:dispatch/3` | the [reply kinds](#controllers) |
| Assets | `arizona_route:asset_dir/1` | the server's own static-file handler |
| Response transforms | `arizona_http_transforms` | etag, compress, cors, security headers |

### Listener lifecycle -- `arizona_server`

`start/2`, `stop/1`, `drain/2`, `notify_drain/2`, `recompile_routes/0`, and the optional
`capabilities/0`: the capability route kinds (`mcp`, `reload`) and controller reply kinds (`stream`,
`sendfile`, `loop`) the adapter supports, every kind when omitted. Core refuses the rest for you, so
an unsupported kind fails loudly instead of degrading. Report each listener once it is up,
`arizona_server_registry:listener_up(Adapter, Name, Routes)`, and when it stops,
`listener_down(Name)`: the dev reloader then recompiles its routes after a code reload (route terms
can hold funs from reloaded modules), and the node's dev-mode signals follow the `reload` and dev
MCP routes actually running. A listener another framework owns reports the same way.

**Drain** closes the listen socket and sends each live WebSocket session's live process
`{arizona_drain, Deadline}` through `arizona_socket:drain/2`, with `Deadline` an
`erlang:monotonic_time(millisecond)` value `Timeout` ahead; the view runs `handle_drain/2` and by
default closes `1001`, which clients reconnect from. Sessions still open at the deadline are
killed. A server with no drain of its own (Cowboy) stops accepting, notifies the WebSocket sessions
it tracks, waits for every request in flight (pages, controller replies, loops), then stops, which
closes the idle keep-alive connections. One whose server cannot stop accepting without stopping
altogether answers new requests `503` with `connection: close` until it is done.
**`notify_drain/2`** is the rolling-deploy half: it tells the live sessions exactly as a drain
does, but closes nothing and stops nothing, so the listener keeps accepting and the reconnects land
on it.

### Request access -- `arizona_req`

Wrap each request with `arizona_req:new/3`, giving its `method`, `path`, `qs` and `request_id`:
`path` and `qs` (without the `?`, empty when there is none) are the bytes the client sent, neither
decoded nor normalized, and for a request `resolve_route/3` returns, the navigate target's.

`parse_bindings/1` (binary keys, percent-decoded values), `parse_params/1` (form decoding: `+` is a
space, each escape the octet it encodes, a bare key `true`; a key or value holding a malformed
escape such as `%G1` is kept as written, its `+` still a space, never a `400`; an adapter may cap
the number of query keys and answer `400` past it, not counting, on a WebSocket upgrade, the ones
Arizona's client adds: `_az_path`, `_az_reconnect`, `_az_fps_follow`, `_az_refusal` and `_az_caps`,
each once), `parse_cookies/1` (a pair with no name or no `=` is left out and the others stay,
however many there are: the browser sends what any page of the site or of a sibling domain has set,
so refusing the request would keep its visitor out), `parse_headers/1` (lowercase names; a repeated
field combined in order, `Cookie` lines joined by a semicolon; `host` always the request's
authority, made from `:authority` over HTTP/2 and HTTP/3, where browsers send no `host` field, with
the port left out when it is the scheme's default, as browsers do: the Origin check compares it
with `Origin`, so without it every same-origin POST and upgrade gets `403`), `read_body/1` (`{ok,
Body, Raw1}`, or `{error, too_large | trailers_too_large | timeout | invalid}`), and `scheme/1`
(the connection's own, `https` only on TLS). `resolve_route/3` resolves a navigate target: its full
contract is on the callback in `arizona_req`. In short, never crash or reply on an unknown path (it
is client-supplied), match as a `GET` (an HTTP/2 WebSocket upgrade arrives as `CONNECT`), and match
exactly as an HTTP request to that path would, a malformed escape included. A navigate to a URL an
HTTP request would refuse (a query past the adapter's key cap) returns `error`, so core does a full
page load, which gets the same answer. The optional `peer/1` is the connection's `{IP, Port}`:
without it, `arizona_req:peer/1` is `undefined` and an `mcp` route's localhost gate refuses every
request.

### Routing

`arizona_route:kind/1` names a route (`live`, `ws`, `asset`, `controller`, `mcp`, `reload`) and
refuses a term that is no route. `mcp` and `reload` are capabilities: a route kind the adapter
lacks raises `arizona_route:unsupported/2` while compiling, so the listener refuses to start. A
`reload` route is a controller (`arizona_route:controller/1` names `arizona_reload_controller`, a
`loop` reply), and so is an `mcp` route (`arizona_mcp_handler`, buffered JSON and `loop`
replies, gating its own requests), so an adapter that sends loops serves both like any other
controller route.

`arizona_route:route()` is the type of the routes core defines. An adapter may serve route shapes
of its own beside them (a feature its server has and Arizona does not define): it matches them
before calling `kind/1`, declares its route type as `arizona_route:route()` or its own shapes,
and reports them to `arizona_server_registry:listener_up/3` with the rest. On any other adapter
such a shape reaches `kind/1` and fails with `unknown_route`, so a route list is never served
in part.

Compile from `arizona_route` rather than restating its rules:

- `path/1`, `methods/1` -- the pattern and the allowlist (`GET` implies `HEAD`; `any`).
- `steps/1` -- the pipeline, the CSRF `check_origin` step first unless opted out.
- `transforms/2` -- the response transforms, validated, compression outermost and on by default
  for pages and assets.
- `live/2`, `controller/1`, `asset_dir/1` -- what each kind is served with. `resolve_route/3`
  returns `live/2`'s whole map minus `handler` as the route options, never a list of keys picked
  from it: a dropped `on_event` leaves the page's events unchecked. `kind/1` refuses `on_event` on
  a route that is not `live` and a middleware on a route that would never run it, and `live/2` a
  malformed `on_event`, so call both while compiling, `kind/1` on every core route.

The router must behave as follows. Most servers' routers do not (no method dimension, no `Allow`
union), and for those core has the whole matcher: `arizona_route_table:compile(Routes, BuildOpts,
Adapter)` builds the table (refusing unsupported kinds and shadowed routes) and `match/3` and
`allow/2` answer requests, so an adapter whose router cannot express the contract matches here.
A server whose router already expresses the rules (roadrunner) may compile to it natively:

- Routes are tried in declaration order; the first match wins. A route the earlier ones fully
  shadow is a configuration error, refused at start.
- `:name` captures one segment, `*name` the rest (zero or more segments, as a list). A path is
  split at each `/`, then every segment is percent-decoded on its own, each escape to the octet it
  encodes, UTF-8 or not, so an escape never fails the match: `/p/%FF` matches `/p/:id` with
  `<<255>>`, and `/w/a%2Fb` matches `/w/*rest` with `[<<"a/b">>]`. Unlike a query param, a `+`
  stays a `+`. A route's literal segments are decoded too and compared case-sensitively, so
  `/%61dmin` is the route `/admin`, and `/caf%C3%A9` and `/café` are one route. A segment holding a
  malformed escape (`%G1`, a trailing `%4`) is kept whole, as written, none of its escapes decoded
  (`a%41%G1` stays `a%41%G1`), over HTTP, on a navigate and in a WebSocket upgrade's `_az_path`
  alike: it is a path to match, not a bad request. Empty segments, `.` segments (`%2E` too) and a
  trailing slash are ignored; a `..` is a segment like any other, for an asset route to refuse. A
  check on the raw request path ahead of the adapter can therefore be passed by another spelling of
  the path; see "Guarding a page" in [architecture.md](architecture.md).
- Several routes may share a path with different methods. A path that matches but whose method
  no matching route allows gets `405` with an `Allow` header listing the methods of **every**
  route matching that URL, across different patterns.
- A route with a `cors` transform answers `OPTIONS` even when it declares no such method: the
  preflight reaches the transform (`204` plus the `Access-Control-*` headers), and a plain
  `OPTIONS` gets `204` with the `Allow` set a `405` there would carry.

### Live pages

A page load on another spelling of its route's path (a repeated slash, or a trailing slash the
route was not declared with, or the reverse) is answered with a `308` to the declared form, the
query string kept. `arizona_http:reply/3` does it from `path`, `qs` and the `trailing_slash` of
`arizona_route:live/2`, which its options must hold: match such a path as usual and send what it
returns. Only page loads are redirected; a navigate, a patch and an upgrade's `_az_path` are served
as they are, and so is every other route kind. See "One URL per page" in
[architecture.md](architecture.md).

`arizona_http:reply(Handler, ArzReq, RouteOpts)` runs the pipeline and the render (or the halt)
and returns `{Status, Headers, Body, ArzReq1}`. Send the headers as listed, add your framing (a
`content-length`), and hand your server back `arizona_req:raw(ArzReq1)`: reading the body
advances the raw request.

### WebSocket

On the upgrade request, `arizona_ws:upgrade(QS, Adapter, Raw)` (with `QS` the parsed query
string) answers `{reply, Status, Headers, Raw1}` -- send it as a plain HTTP response -- or
`{upgrade, Headers, State}`: upgrade, with `Headers` on the `101`. `State` is a map whose keys are
core's: hand it to `init/1` whole. In the process that owns the
upgraded connection, `arizona_ws:init(State)` starts the socket. Feed text frames to
`arizona_socket:handle_in/2` and every other message to `arizona_socket:handle_info/2`. Each
returns `{ok, Socket}`, `{reply, Data, Socket}`, `{reply_many, Frames, Socket}` (send the text
frames in order), or `{close, Code, Reason, Socket}`. `init/1` may close at once: that is how a
client hears that its page is refused (`4502`), so that close frame must reach it.

### Controllers

`arizona_controller:dispatch(arizona_route:controller(Route), ArzReq, Adapter)` runs the pipeline
and the action (`Handler:Action(Request, #{state, bindings})`) and returns `{Reply, ArzReq1}`,
the reply's headers already carrying the flushed cookies. A reply is one of four kinds:

| Kind | Shape |
| ---- | ----- |
| buffered | `{Status, Headers, Body}` -- every adapter |
| stream | `{stream, Status, Headers, Fun}` -- call `Fun(Send)`, `Send(Data, nofin \| fin)` |
| sendfile | `{sendfile, Status, Headers, {Path, Offset, Length}}` |
| loop | `{loop, Status, Headers, State}` |

The last three are capabilities: `dispatch/3` refuses one `Adapter` lacks with
`{unsupported_reply, Kind, Adapter}` before the session commits. For a loop, route every message
the connection receives to `Handler:handle_info(Msg, Push, State)` (the route's handler), where
`Push(Data)` writes one chunk; `{ok, State}` continues and `{stop, State}` ends the response.
Translate your server's client-disconnect signal into one final `{arizona_disconnect, Reason}`. A
client that leaves before the response has started may leave a loop that never runs, which then
gets no such message.
If hearing it means trapping exits, keep every other link's meaning: a linked process exiting
`normal` is no event, and one exiting with any other reason ends the loop with that reason, and the
client's response with it, on every protocol you serve (the MCP
handler relies on a link to stop a streaming tool when its connection dies).

A server that runs the requests of a connection in one process, one after the other, must not serve
another one there after a loop, `HEAD` included, or after a refused WebSocket upgrade: close the
connection. Behind a proxy the next request is another visitor's, and an event stream would get the
messages of the last one ([GHSA-4289-p7xv-6ccx](https://github.com/arizona-framework/arizona_roadrunner/security/advisories/GHSA-4289-p7xv-6ccx)).
What a page or another reply subscribed to through `arizona_pubsub` core takes back itself, but not
a plain timer or a `pg` group: render a page in a process of its own, as `arizona_roadrunner` does
beside a controller route.

### Assets

Serve `arizona_route:asset_dir/1` with your server's static handler, from the `*path` capture:
`GET` and `HEAD` only (`405` otherwise), `404` for a missing file, nothing outside the directory
under any spelling of `..` or through a symlink whose target lies outside it, and the route's
`cache_control` option, when set, on a cacheable `200` only. Arizona's own files, a route whose
source is `{priv_dir, arizona, _}`, go out with `cache-control: no-cache` when it isn't set: their
names stay the same, so a browser would go on with the last version's client after an upgrade.

The route's `cache_ttl_ms` option is leave, not a duty: a server that can keep what it read of a
file may do so for that long, and an adapter whose server cannot ignores it. Without it every
request sees the file as it is on the disk. `kind/1` has checked the value.

### Response transforms

`arizona_route:transforms/2` lists them in wrapping order, first outermost. Core implements them
all in `arizona_http_transforms` -- `preflight/3` answers a CORS preflight, `wrap/3` applies the
rest to a response -- so an adapter applies those rather than re-deriving CORS or HSTS. A server
with native equivalents (roadrunner) may use them instead, as long as the conformance suite
passes. What each does:

- `etag` -- a weak validator of the body; on a `GET` or `HEAD`, a matching `If-None-Match`
  gets `304`. It hashes the uncompressed body, which is why compression wraps it.
- `compress` -- gzip or deflate by `Accept-Encoding`, for a body above a size threshold
  (roadrunner's is 860 bytes).
- `{cors, Config}` -- preflight and response headers for the configured origins. `origins => any`
  never comes with `credentials => true`: `arizona_route:transforms/2` refuses the pair.
- `security_headers` / `{security_headers, Config}` -- by default `x-content-type-options:
  nosniff`, `x-frame-options: SAMEORIGIN`, and `referrer-policy:
  strict-origin-when-cross-origin`; `Config` overrides or drops each one (`false`) and opts into
  `content-security-policy` and, over HTTPS only, `strict-transport-security` (`hsts`).

### A crash of the app's code

What an action or a middleware raises is the adapter's to answer (a 500) and mostly the server's to
log, with the reason and the stack trace. Both can hold the request, its cookies and what the visitor
typed. Around each call into the app, take them out before the server sees them:

```erlang
without_request(Fun) ->
    try
        Fun()
    catch
        Class:Reason0:Stacktrace0 ->
            case arizona_error:shows_values() of
                true ->
                    erlang:raise(Class, Reason0, Stacktrace0);
                false ->
                    {Reason, Stacktrace} = arizona_crash:loggable(Class, Reason0, Stacktrace0, #{}),
                    erlang:raise(Class, Reason, Stacktrace)
            end
    end.
```

- `arizona_crash:loggable/4` keeps an app's own words and the place, and says `redacted` for the rest.
  With `#{server_hides => true}` it leaves the values of Erlang's own errors to a server that hides
  them itself
- **If the process ends with the crash, call `arizona_error:hide_values/0` before you raise again.**
  `proc_lib` prints the mailbox of such a process and its dictionary, where a part of the body or the
  request can be. The call drops what is in the mailbox, so not where the process goes on
- A server's middleware that wraps the call may catch what is thrown, as a reply. If the server lets
  you, put `without_request/1` outside of such middlewares too, and let a throw pass inside, but only
  while they run. What a stream, a loop or a WebSocket throws after them has nobody to catch it

## The flush rule

Every response built from an Arizona request goes through `arizona_req:flush/1` exactly once (or
`arizona_req:halt_reply/1`, which includes it) -- pages, controller replies of every kind, and
the WebSocket `101` -- and that is also the session store's commit point. The `reply`, `upgrade`,
and `dispatch` functions above do it for you. A value holding a NUL, CR or LF is refused with a
`500`, whoever made it, since core does not look: an app that echoes input into a header must not
let its client write headers of its own. Header lines come back **in send order**: emit them
as listed, since a browser keeps the last `Set-Cookie` for a name.

## Conformance

`arizona_server_conformance_SUITE` boots listeners through a driver (`arizona_conformance_driver`:
`start/3`, `stop/1`, `drain/2`, `notify_drain/2`, and the optional `supports_reply/1`,
`supports_route/1` and `supports_protocol/1`) and asserts only what crosses the wire. Write a
driver for your adapter and run the suite with it:

```sh
ARIZONA_CONFORMANCE_DRIVER=my_cowboy_conformance \
    rebar3 ct --suite=arizona_server_conformance_SUITE
```

A capability your driver reports unsupported is skipped for replies and must be refused for routes.
The port `start/3` answers takes cleartext HTTP/2 beside HTTP/1.1, unless
`supports_protocol(http2)` says it does not; those cases are then skipped. Run it in your adapter's
CI against Arizona's `main`, so a change in core that breaks your adapter shows up there.
`arizona_roadrunner` and `arizona_cowboy` do it with `make test-conformance`: clone Arizona, link
the adapter checkout into its `_checkouts`, and run the suite with the adapter's driver. Arizona's
own test profile depends on both, so its CI runs every driver too. For another adapter the link
alone does nothing: rebar3 takes a checkout only for a dependency that is declared, so add yours to
the `deps` of the clone's test profile, and copy your driver into its `test/support`.

Not covered by the suite, so not proven for any adapter: HTTP/2 WebSockets (its client speaks
HTTP/1.1) and request-size limits, which each server configures its own way.
