-module(arizona_req).
-moduledoc """
HTTP request abstraction with adapter pattern for different web servers.

Provides a unified interface for HTTP requests behind a transport
behaviour each server adapter implements. Features lazy
loading of request data with caching to avoid re-parsing across accesses.

## Adapter pattern

A web-server adapter implements the mandatory parsing callbacks:

- `parse_bindings/1` -- extract route-pattern path bindings
- `parse_params/1` -- parse the query string as a proplist
- `parse_cookies/1` -- parse the Cookie header as a proplist
- `parse_headers/1` -- headers as a map
- `read_body/1` -- consume the request body: `{ok, Body, Raw1}`, or
  `{error, body_error()}` when the read fails
- `scheme/1` -- the connection scheme (`http` | `https`)

Plus one optional callback for live-capable transports:

- `resolve_route/3` -- resolve a SPA-navigate target. Required for
  WebSocket sessions, omitted for HTTP-only adapters.

The adapter module is stored inside the request record itself, so every
accessor dispatches to the correct backend, and `arizona_socket`
recovers the adapter via `arizona_req:adapter/1` for navigate.

## Lazy loading

Fields other than `method`, `path` and `qs` are populated on first access and
cached. Accessors return `{Value, Request1}` -- the updated request
carries the cached value. Callers thread the returned request forward.
The one exception is `body/1`, whose read can fail: it returns
`{ok, Body, Request1}` or `{error, body_error()}`.

```erlang
Method = arizona_req:method(Req).          %% eager, no thread
{Bs,     Req1} = arizona_req:bindings(Req).
{Params, Req2} = arizona_req:params(Req1).
{ok, Body, Req3} = arizona_req:body(Req2).
```
""".

%% This module is the HTTP request API surface: one lazy accessor per request
%% field plus the response stash (headers, cookies, status, flash). That is a
%% cohesive set of small accessors, so it legitimately exceeds the god-module
%% function count, and `request()`, one key per field, the map key count.
-elvis([{elvis_style, no_god_modules, disable}]).
-elvis([{elvis_style, max_map_type_keys, disable}]).

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([new/3]).
-export([adapter/1]).
-export([method/1]).
-export([path/1]).
-export([qs/1]).
-export([scheme/1]).
-export([peer/1]).
-export([client_scheme/1]).
-export([client_scheme/2]).
-export([request_id/1]).
-export([raw/1]).
-export([set_raw/2]).
-export([bindings/1]).
-export([params/1]).
-export([cookies/1]).
-export([headers/1]).
-export([user_agent/1]).
-export([fetch_seq/1]).
-export([body/1]).
-export([call_resolve_route/4]).
-export([redirect/2]).
-export([redirect/3]).
-export([halted_redirect/1]).
-export([location_kind/1]).
-export([put_resp_header/3]).
-export([delete_resp_header/2]).
-export([is_header/2]).
-export([put_resp_cookie/4]).
-export([put_resp_status/2]).
-export([resp_headers/1]).
-export([resp_cookies/1]).
-export([commit_session/1]).
-export([flush/1]).
-export([halt_reply/1]).
-export([resp_status/1]).
-export([refuse_origin/1]).
-export([origin_refused/1]).
-export([put_flash/3]).
-export([flash/1]).
-export([flash_out/1]).
-export([consume_flash/1]).
-export([seed_flash/2]).
-export([with_stored/2]).
-export([stored_session_id/1]).
-export([seeded_flash_read/1]).
-export([put_session/3]).
-export([delete_session/2]).
-export([clear_session/1]).
-export([session/1]).
-export([get_session/2]).
-export([get_session/3]).
-export([read_session/1]).
-export([session_id/1]).
-export([session_error/1]).
-export([has_used_session/1]).
-export([put_viewer/2]).
-export([viewer_mark/1]).
-export([format_error/2]).
-export([carried_cookies/1]).
-export([seed_cookies/2]).
-export([consumed_cookies/1]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% Called by the server adapters, which live in their own packages.
-ignore_xref([new/3]).

-ignore_xref([method/1]).
-ignore_xref([path/1]).
-ignore_xref([scheme/1]).
-ignore_xref([request_id/1]).
-ignore_xref([set_raw/2]).
-ignore_xref([bindings/1]).
-ignore_xref([params/1]).
-ignore_xref([cookies/1]).
-ignore_xref([headers/1]).
-ignore_xref([user_agent/1]).
-ignore_xref([fetch_seq/1]).
-ignore_xref([body/1]).
-ignore_xref([redirect/2]).
-ignore_xref([redirect/3]).
-ignore_xref([halted_redirect/1]).
-ignore_xref([put_resp_header/3]).
-ignore_xref([delete_resp_header/2]).
-ignore_xref([client_scheme/2]).
-ignore_xref([put_resp_cookie/4]).
-ignore_xref([put_resp_status/2]).
-ignore_xref([resp_headers/1]).
-ignore_xref([resp_cookies/1]).
-ignore_xref([resp_status/1]).
-ignore_xref([commit_session/1]).
-ignore_xref([put_flash/3]).
-ignore_xref([flash/1]).
-ignore_xref([put_session/3]).
-ignore_xref([delete_session/2]).
-ignore_xref([clear_session/1]).
-ignore_xref([session/1]).
-ignore_xref([get_session/2]).
-ignore_xref([get_session/3]).
-ignore_xref([session_id/1]).
-ignore_xref([session_error/1]).
-ignore_xref([put_viewer/2]).
-ignore_xref([format_error/2]).

%% --------------------------------------------------------------------
%% Types exports
%% --------------------------------------------------------------------

-export_type([request/0]).
-export_type([adapter/0]).
-export_type([raw/0]).
-export_type([method/0]).
-export_type([path/0]).
-export_type([scheme/0]).
-export_type([bindings/0]).
-export_type([params/0]).
-export_type([cookies/0]).
-export_type([headers/0]).
-export_type([body/0]).
-export_type([body_error/0]).
-export_type([redirect_status/0]).
-export_type([resp_status/0]).
-export_type([flash/0]).
-export_type([session/0]).
-export_type([stored/0]).
-export_type([resp_cookie_opts/0]).
-export_type([qs/0]).
-export_type([carried_cookies/0]).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

-opaque request() :: #{
    adapter := adapter(),
    raw := raw(),
    method := method(),
    path := path(),
    qs := qs(),
    request_id := binary(),
    bindings => bindings(),
    params => params(),
    cookies => cookies(),
    headers => headers(),
    body => body(),
    redirect => {redirect_status(), binary()},
    resp_headers => [{binary(), iodata()}],
    resp_cookies => [{binary(), binary(), resp_cookie_opts()}],
    %% `origin_refused`: the `403` of `refuse_origin/1`.
    resp_status => resp_status() | origin_refused,
    flash_out => flash(),
    flash_in => flash(),
    flash_consumed => boolean(),
    %% What the session and flash cookies would decode to (`with_stored/2`).
    stored => stored(),
    %% Set by seed_flash/2; `read` once consume_flash/1 took the carried flash.
    flash_seed => unread | read,
    session_in => session(),
    session_out => session(),
    session_dirty => boolean(),
    %% Set by clear_session/1: the next write rotates to a fresh id (store mode).
    session_reset => boolean(),
    session_id => binary(),
    %% The id the client came with. `session_id` differs once this request minted
    %% its own (store mode).
    session_in_id => binary(),
    session_error => {error, term()},
    %% What tells this session from another one (cookie mode, `arizona_session`).
    session_mark => binary(),
    %% This request made the session's mark: what the client had before, no session or one
    %% without a mark.
    session_before => nobody | unknown,
    %% The mark of who the app says is looking (`put_viewer/2`).
    viewer => binary()
}.

-nominal adapter() :: module().
-nominal raw() :: dynamic().
-nominal method() :: binary().
-nominal path() :: binary().
-nominal scheme() :: http | https.
-nominal bindings() :: #{binary() => dynamic()}.
-nominal params() :: [{binary(), binary() | true}].
-nominal cookies() :: [{binary(), binary()}].
-nominal headers() :: #{binary() => iodata()}.
-nominal body() :: binary().

%% Framework cookies a response changed, as the browser's jar sees them once it
%% lands: each name with the value it now sends, or `clear` when the cookie is gone.
%% See `carried_cookies/1`.
-nominal carried_cookies() :: [{binary(), binary() | clear}].

%% Why a body could not be read, transport-neutral: `too_large` (over the
%% server's body cap), `trailers_too_large` (a chunked body's trailer block
%% over the request-header limits), `timeout` (the client stalled or sent too
%% slowly), `invalid` (malformed framing, or the connection closed mid-body).
-nominal body_error() :: too_large | trailers_too_large | timeout | invalid.

%% HTTP redirect status codes (RFC 9110 §15.4). The most common are
%% 301 (moved permanently), 302 (found), 303 (see other), 307
%% (temporary redirect), 308 (permanent redirect). The full 3xx range
%% is allowed so rarer codes (300 multiple choices, 304 not modified,
%% etc.) remain expressible -- callers pick the semantics they want.
-nominal redirect_status() :: 300..399.

%% Any HTTP response status. Stashed by `put_resp_status/2` and used as the OK
%% status of a rendered page (default 200) -- e.g. a 401 from an auth gate.
-nominal resp_status() :: 100..599.

%% A flash payload: short-lived display messages carried across one redirect.
%% Keys are binaries (an atom key passed to `put_flash/3` is normalized); values
%% are anything `json:encode/1` accepts (typically display strings).
-nominal flash() :: #{binary() => term()}.

%% A session payload: durable state carried across requests in an encrypted cookie.
%% Keys are binaries (an atom key passed to `put_session/3` is normalized); values
%% are anything `json:encode/1` accepts. Encrypted (confidential), but a cookie store
%% cannot be revoked before expiry -- keep sessions small (an id, light state).
-nominal session() :: #{binary() => term()}.

%% The content of a test request's session and flash cookies (`with_stored/2`). With a
%% session store that is the session's ID, and `session_error` what reading it fails with.
-nominal stored() :: #{
    session => session(),
    session_id => binary(),
    session_error => {error, term()},
    flash => flash()
}.

%% Response cookie options stashed by `put_resp_cookie/4` and serialized by
%% `arizona_cookie:serialize/3` at `flush/1`.
-nominal resp_cookie_opts() :: #{
    domain => binary(),
    path => binary(),
    max_age => non_neg_integer(),
    expires => binary(),
    secure => boolean(),
    http_only => boolean(),
    same_site => strict | lax | none
}.

%% A raw query string, without its `?`; empty when the URL has none.
-nominal qs() :: binary().

%% --------------------------------------------------------------------
%% Behaviour callbacks
%% --------------------------------------------------------------------

-callback parse_bindings(raw()) -> bindings().
-callback parse_params(raw()) -> params().
-callback parse_cookies(raw()) -> cookies().
%% Header names lowercase; a field repeated across lines is combined into one
%% entry, values in the order received (RFC 9110 §5.3), not last-line-wins.
-callback parse_headers(raw()) -> headers().
-callback read_body(raw()) -> {ok, body(), raw()} | {error, body_error()}.

%% The scheme of the connection the request arrived on -- `https` only when the
%% transport itself is TLS. A TLS-terminating proxy in front reports `http` here
%% (the hop the adapter sees); `arizona_middleware:check_origin/2` folds in the
%% proxy's `X-Forwarded-Proto` before deciding.
-callback scheme(raw()) -> scheme().

%% Optional: live-capable adapters export this for SPA navigate.
%% Returns `{ok, Handler, RouteOpts, NavRequest}` when the path resolves to a
%% live (page) route, or `error` when it does not -- no matching route, a
%% non-live route (controller/asset/ws), or a method mismatch. The path is
%% client-supplied (`_az_path` on the WS upgrade, or a navigate/patch frame), so
%% the callback must never crash on it, and must not answer the request itself
%% (a router that replies 404 on a miss is unusable here: the raw request may
%% already be a WebSocket); the caller turns `error` into a 404 upgrade
%% rejection or a full-page navigate. HTTP-only adapters can omit it.
%%
%% The rest of the contract, which `arizona_server_conformance_SUITE` checks:
%%
%% - Match as a GET, whatever the raw request's own method: a navigate targets a
%%   page, and an HTTP/2 WebSocket upgrade arrives as `CONNECT`.
%% - Match exactly as an HTTP request to `Path` would: same routes (those of the
%%   listener that accepted the raw request), same order, same percent-decoded
%%   bindings, a segment holding a malformed escape (`%G1`) kept as written.
%% - Return `error` for a URL an HTTP request would refuse (a query past the
%%   adapter's key cap): a navigate then does a full page load, which gets the
%%   same answer.
%% - `RouteOpts` is what that route renders with, the map `arizona_route:live/2`
%%   returns minus `handler`: `bindings`, `on_mount`, `on_event` (dropped, the
%%   page's events run unchecked), `layouts` (the socket compares them to decide
%%   whether a navigate can swap the page in place), and `middlewares` with the
%%   `check_origin` step the route compiles in.
%% - `NavRequest` reports `Path` as its path and `Qs` as its query string, not the
%%   WebSocket endpoint's, and carries the raw request's headers and cookies.
-callback resolve_route(path(), qs(), raw()) ->
    {ok, module(), arizona_live:route_opts(), request()} | error.

%% Optional: the address and port of the connection's peer -- the immediate TCP
%% peer, so a same-host proxy makes every client look like itself. Read by
%% gates that trust the network position of a client (the MCP localhost gate);
%% an adapter that omits it reports `undefined`, which such a gate fails closed.
-callback peer(raw()) -> {inet:ip_address(), inet:port_number()} | undefined.

-optional_callbacks([resolve_route/3, peer/1]).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Creates a request backed by `Adapter` wrapping `Raw`.

`Opts` must contain `method`, `path`, `qs` (the raw query string, without its
`?`) and `request_id`: an ID the server
generates for each request, never one copied from the client (a header such as
`X-Request-Id`), so a client cannot make its request's log lines read as
another's. It is 1 to 64 bytes of `A-Z`, `a-z`, `0-9`, `_` and `-`, a token safe
unescaped in a log line, a header or a page; any other value raises
`{bad_request_id, Value}`. Leaving any of the four out raises
`{missing_request_keys, Keys}`. Any of
`bindings | params | cookies | headers | body` may be pre-populated to
skip their adapter callbacks on first access.
""".
-spec new(Adapter, Raw, Opts) -> request() when
    Adapter :: adapter(),
    Raw :: raw(),
    Opts :: #{
        method := method(),
        path := path(),
        qs := qs(),
        request_id := binary(),
        bindings => bindings(),
        params => params(),
        cookies => cookies(),
        headers => headers(),
        body => body()
    }.
new(Adapter, Raw, #{method := Method, path := Path, qs := Qs, request_id := Id} = Opts) when
    is_atom(Adapter)
->
    ok = check_request_id(Id),
    Base = #{adapter => Adapter, raw => Raw, method => Method, path => Path, qs => Qs},
    maps:merge(Base, maps:without([method, path, qs], Opts));
new(Adapter, _Raw, Opts) when is_atom(Adapter), is_map(Opts) ->
    Missing = [method, path, qs, request_id] -- maps:keys(Opts),
    erlang:error({missing_request_keys, Missing}, none, [{error_info, #{module => ?MODULE}}]).

-doc "Returns the adapter module that backs the request.".
-spec adapter(request()) -> adapter().
adapter(#{adapter := Adapter}) -> Adapter.

-doc "Returns the HTTP method (e.g. `~\"GET\"`, `~\"POST\"`).".
-spec method(request()) -> method().
method(#{method := Method}) -> Method.

-doc "Returns the request path (no query string).".
-spec path(request()) -> path().
path(#{path := Path}) -> Path.

-doc """
Returns the query string as the client sent it, without its `?`, empty when the URL
has none. `params/1` is the parsed form.
""".
-spec qs(request()) -> qs().
qs(#{qs := Qs}) -> Qs.

-doc """
Returns the scheme of the connection the request arrived on (`http` | `https`),
straight from the adapter -- eager, nothing to thread.

This is the transport's own view, so a deployment behind a TLS-terminating proxy
reports `http` even though the browser spoke HTTPS. Callers that need the
*client-facing* scheme (`arizona_middleware:check_origin/2`) fold in the proxy's
`X-Forwarded-Proto` header on top of this.
""".
-spec scheme(request()) -> scheme().
scheme(#{adapter := Adapter, raw := Raw}) -> Adapter:scheme(Raw).

-doc """
The connection's peer address and port, or `undefined` when the adapter does not
report it. The immediate TCP peer: behind a same-host proxy it is the proxy.
""".
-spec peer(request()) -> {inet:ip_address(), inet:port_number()} | undefined.
peer(#{adapter := Adapter, raw := Raw}) ->
    case erlang:function_exported(Adapter, peer, 1) of
        true -> Adapter:peer(Raw);
        false -> undefined
    end.

-doc """
The scheme the **browser** used: `scheme/1`, upgraded to `https` when a proxy in
front reports the original request was (`X-Forwarded-Proto`, its first,
client-facing entry). Upgrade-only, so a forged header can tighten what depends
on it (the Origin check rejecting the forger's own request) but never loosen it,
which is why it needs no trusted-proxy configuration. Threads the request, whose
headers it may have parsed.
""".
-spec client_scheme(Request) -> {scheme(), Request} when
    Request :: request().
client_scheme(Req0) ->
    {Headers, Req} = headers(Req0),
    {client_scheme(scheme(Req), Headers), Req}.

-doc """
`client_scheme/1`'s rule on a connection scheme and the request's (lowercased-name)
headers, for an adapter reading the client scheme off a request it never wrapped (a
response it only transforms), so building an `arizona_req` -- and its ID -- is not
needed for that.
""".
-spec client_scheme(Scheme, Headers) -> scheme() when
    Scheme :: scheme(),
    Headers :: headers().
client_scheme(https, _Headers) -> https;
client_scheme(http, Headers) -> forwarded_scheme(Headers).

-doc """
Returns the request's ID, which its adapter generated for this request (e.g.
roadrunner's 16-char hex correlation token).

Arizona puts it in the logger metadata of every process serving the request (as
`request_id`, which a formatter can print) and in the text of the line logging a
page crash, and the default 500 a page crash answers shows it, so a user's
report matches the log line.
""".
-spec request_id(request()) -> binary().
request_id(#{request_id := Id}) -> Id.

-doc "Returns the raw, transport-native request value the adapter wraps.".
-spec raw(request()) -> raw().
raw(#{raw := Raw}) -> Raw.

-doc """
Replaces the raw value inside `Request` and clears all lazy caches.

Useful after a transport-specific mutation (e.g. writing a reply on
halt) that returns an updated raw. Cached fields are dropped because
they may no longer reflect the new raw.
""".
-spec set_raw(request(), raw()) -> request().
set_raw(Req, Raw) ->
    maps:without([bindings, params, cookies, headers, body], Req#{raw => Raw}).

-doc """
Returns route-pattern path bindings. Lazy-loaded via the adapter on
first access, cached in the returned request for subsequent calls.

A value is the octets its percent-escapes encode, not necessarily UTF-8 (as with
`params/1`), so validate it before rendering it: a non-UTF-8 one fails a render
on a listener serving a reload route and any `?json` render (`500`), and any
live frame that renders it: a reconnect resync (socket closed `4501`), a
navigate or patch to its page (answered with the load of that page, then socket
closed `4500`), or a later diff (socket closed `4500`). Only the HTTP render of
an `?html` page on any other listener carries its raw bytes, so such a page
loads and then dies on its first reconnect. `unicode:characters_to_binary/1`
returns a binary unchanged only when it is UTF-8; a `*name` binding is a list of
segments, so apply it to each (the call would join them into one).
""".
-spec bindings(request()) -> {bindings(), request()}.
bindings(#{bindings := Bindings} = Req) ->
    {Bindings, Req};
bindings(#{adapter := Adapter, raw := Raw} = Req) ->
    Bindings = Adapter:parse_bindings(Raw),
    {Bindings, Req#{bindings => Bindings}}.

-doc """
Returns parsed query-string params as a proplist. Lazy-loaded and cached.

Preserves repeat keys (`?tag=a&tag=b` returns two entries).

A value is decoded as form encoding is: `+` is a space and each escape the octet
it encodes, UTF-8 or not, and a bare key (`?debug`) is `true`. A key or value
holding a malformed escape (`%G1`, a trailing `%4`) is kept as written, its `+`
still a space, on every adapter. An adapter may cap the number of query keys
and answer `400` past it.
""".
-spec params(request()) -> {params(), request()}.
params(#{params := Params} = Req) ->
    {Params, Req};
params(#{adapter := Adapter, raw := Raw} = Req) ->
    Params = Adapter:parse_params(Raw),
    {Params, Req#{params => Params}}.

-doc "Returns parsed cookies as a proplist. Lazy-loaded and cached.".
-spec cookies(request()) -> {cookies(), request()}.
cookies(#{cookies := Cookies} = Req) ->
    {Cookies, Req};
cookies(#{adapter := Adapter, raw := Raw} = Req) ->
    Cookies = Adapter:parse_cookies(Raw),
    {Cookies, Req#{cookies => Cookies}}.

-doc """
Returns request headers as a map. Lazy-loaded and cached.

A field sent on several lines arrives as one entry holding every value in the
order received, comma-separated (RFC 9110 §5.3) -- `cookie` uses its own `; `
separator. Names are lowercase.
""".
-spec headers(request()) -> {headers(), request()}.
headers(#{headers := Headers} = Req) ->
    {Headers, Req};
headers(#{adapter := Adapter, raw := Raw} = Req) ->
    Headers = Adapter:parse_headers(Raw),
    {Headers, Req#{headers => Headers}}.

-doc """
Returns the `User-Agent` request header (or `<<>>` if absent).

A view that serves both browsers (HTML) and native apps (a native JSON tree)
reads this via an `arizona_middleware:extract([user_agent])` middleware and
branches in `render/1`. Match it directly (you know your own native client's
UA), or classify it with the pure helpers in `arizona_user_agent` (`browser/1`,
`os/1`, `mobile/1`). The framework decides and injects nothing -- you own the
binding and the branch. For an explicit signal instead, send a query param and
extract it with `arizona_middleware:extract([params])`.
""".
-spec user_agent(request()) -> {binary(), request()}.
user_agent(Req0) ->
    {Headers, Req1} = headers(Req0),
    {iolist_to_binary(maps:get(~"user-agent", Headers, <<>>)), Req1}.

-doc """
Returns where an `arizona_js:fetch/2` request under `on_repeat => latest` stands
in its page's order, read from its `az-fetch-seq` header (`<page>:<n>`): `Page`
names the document that sent it (22 base64url characters) and `Seq` counts that
document's `latest` requests, from 1.

Two values are ordered only when their `Page` is equal: the page survives a SPA
navigate or patch, a reconnect and a bfcache restore, while a reload, a new tab
or a duplicated tab is another page, whose `Seq` starts again at 1. How writes
from different pages compare is the app's conflict policy.

The header is a client claim, never authorization: key what you store by the
principal, the resource and `Page`, and compare atomically with the write that
depends on it, so a late older write is refused, not applied --

```sql
UPDATE drafts SET body = $1, last_seq = $2
 WHERE user_id = $3 AND doc_id = $4 AND page = $5 AND last_seq < $2
```

Returns `error` when the header is missing or is anything but that shape (a
`Seq` of at most 16 digits, no sign or leading zero); it never raises.
""".
-spec fetch_seq(request()) -> {{ok, {Page, Seq}} | error, request()} when
    Page :: binary(),
    Seq :: pos_integer().
fetch_seq(Req0) ->
    case headers(Req0) of
        {#{~"az-fetch-seq" := Value}, Req1} -> {parse_fetch_seq(iolist_to_binary(Value)), Req1};
        {#{}, Req1} -> {error, Req1}
    end.

-doc """
Consumes the request body. Lazy-loaded; the underlying raw request is
updated because reading a body is mutating in most transports.

Returns `{error, Reason}` when the transport could not deliver the body (see
`t:body_error/0`) -- a body over the server's cap read on demand, a stalled or
vanished client. Nothing is cached then, so the caller answers from the
request it already holds (`arizona_middleware:extract/1`'s `body` key halts
with `413`, `431`, `408` or `400`).
""".
-spec body(request()) -> {ok, body(), request()} | {error, body_error()}.
body(#{body := Body} = Req) ->
    {ok, Body, Req};
body(#{adapter := Adapter, raw := Raw} = Req) ->
    case Adapter:read_body(Raw) of
        {ok, Body, Raw1} -> {ok, Body, Req#{raw => Raw1, body => Body}};
        {error, _Reason} = Error -> Error
    end.

%% Internal use only -- invoked by `arizona_socket:handle_navigate/3`
%% and `arizona_ws:prepare/3`. Crashes with `undef` if `Adapter` did
%% not implement the optional `resolve_route/3` callback.
-doc false.
-spec call_resolve_route(Adapter, Path, Qs, Raw) ->
    {ok, module(), arizona_live:route_opts(), request()} | error
when
    Adapter :: adapter(),
    Path :: path(),
    Qs :: qs(),
    Raw :: raw().
call_resolve_route(Adapter, Path, Qs, Raw) ->
    Adapter:resolve_route(Path, Qs, Raw).

-doc """
Stashes a 302 redirect intent in `Request` so downstream transports
translate it uniformly.

Middleware authors should return `{halt, arizona_req:redirect(Req,
Location)}` instead of writing a transport-specific response
directly. HTTP transports read the intent and emit a proper redirect
reply; WS navigate transports emit an `arizona_js:navigate/1`
client effect so the browser pushes the new URL. Only a path on this origin
(see `location_kind/1`) can be followed that way: for any other `Location` --
an identity provider, another subdomain -- the WS transport has the browser load
the gated path over HTTP instead, where this redirect is a real 3xx.

A `Location` is sent as given, to any site. Check one taken from the request (a `next`
parameter) first: `location_kind/1` answers `local` for a path on this origin.
""".
-spec redirect(Request, Location) -> Request when
    Request :: request(),
    Location :: binary().
redirect(Req, Location) ->
    redirect(Req, 302, Location).

-doc "Like `redirect/2` but lets callers pick the 3xx status code.".
-spec redirect(Request, Status, Location) -> Request when
    Request :: request(),
    Status :: redirect_status(),
    Location :: binary().
redirect(Req, Status, Location) when
    is_integer(Status), Status >= 300, Status =< 399, is_binary(Location)
->
    Req#{redirect => {Status, Location}}.

-doc """
Returns the stashed redirect intent, or `undefined` when no
`redirect/2,3` was called on this request. Transports use this to
translate a middleware `{halt, Req}` return into the appropriate
client-visible response.
""".
-spec halted_redirect(Request) -> {redirect_status(), binary()} | undefined when
    Request :: request().
halted_redirect(#{redirect := Redirect}) -> Redirect;
halted_redirect(_) -> undefined.

-doc """
Classifies a redirect `Location` the way a browser will read it, for a transport
that must deliver it as a client navigation rather than an HTTP 3xx.

- `local` -- a path on this origin (a single leading `/`), the only form a SPA
  navigation can follow.
- `external` -- a page load is needed: an `http`/`https` URL, a scheme-relative one
  (`//host`, and `/\host`, which browsers read the same way), or a relative path,
  which resolves against the URL of the request it answers, exactly as an HTTP
  `Location` does (a fetch response's full navigate against the response's URL). It may
  still be same-origin, but the server cannot tell -- behind a proxy it does not know
  its public origin -- and a page load is correct for any URL.
- `unsafe` -- any other scheme (`javascript:`, `data:`, ...). Loading it would run
  it in the page, so no transport may hand it to the client.

The input is normalized as a browser's URL parser does first: leading C0
controls and spaces are trimmed and every tab, LF and CR is removed, so
`/<TAB>/host` is `//host` and `java<TAB>script:` is `javascript:`.

Use it too on a URL from a user before it is an `href` or another URL attribute (refuse
`unsafe`: escaping does not stop `javascript:`), and on a redirect target from a request
parameter (follow only `local`: an `external` one can be any site).
""".
-spec location_kind(Location) -> local | external | unsafe when
    Location :: binary().
location_kind(Location) ->
    case url_normalize(Location) of
        <<"/", C, _/binary>> when C =:= $/; C =:= $\\ -> external;
        <<"/", _/binary>> -> local;
        Normalized -> scheme_kind(url_scheme(Normalized, <<>>))
    end.

%% Bytes, not characters: a Location is client-influenced and need not be UTF-8.
%% Only the head decides the kind, so the trailing trim is not needed.
url_normalize(<<C, Rest/binary>>) when C =< 32 ->
    url_normalize(Rest);
url_normalize(Bin) ->
    <<<<C>> || <<C>> <= Bin, C =/= $\t, C =/= $\n, C =/= $\r>>.

%% RFC 3986: ALPHA *( ALPHA / DIGIT / "+" / "-" / "." ) ":". No scheme means a
%% relative reference.
url_scheme(<<C, Rest/binary>>, Acc) when C >= $a, C =< $z ->
    url_scheme(Rest, <<Acc/binary, C>>);
url_scheme(<<C, Rest/binary>>, Acc) when C >= $A, C =< $Z ->
    url_scheme(Rest, <<Acc/binary, (C bor 16#20)>>);
url_scheme(<<C, Rest/binary>>, <<_, _/binary>> = Acc) when C >= $0, C =< $9 ->
    url_scheme(Rest, <<Acc/binary, C>>);
url_scheme(<<C, Rest/binary>>, <<_, _/binary>> = Acc) when C =:= $+; C =:= $-; C =:= $. ->
    url_scheme(Rest, <<Acc/binary, C>>);
url_scheme(<<$:, _/binary>>, <<_, _/binary>> = Acc) ->
    {scheme, Acc};
url_scheme(_, _Acc) ->
    relative.

scheme_kind({scheme, ~"http"}) -> external;
scheme_kind({scheme, ~"https"}) -> external;
scheme_kind({scheme, _Other}) -> unsafe;
scheme_kind(relative) -> external.

-doc """
Stashes a response header on `Request`. Transports flush stashed headers
onto the outgoing response (redirect, rendered page, or halt). Repeated
calls accumulate (newest first).
""".
-spec put_resp_header(Request, Name, Value) -> Request when
    Request :: request(),
    Name :: binary(),
    Value :: iodata().
put_resp_header(Req, Name, Value) when is_binary(Name) ->
    Headers = maps:get(resp_headers, Req, []),
    Req#{resp_headers => [{Name, Value} | Headers]}.

-doc """
Removes every response header stashed on `Request` under `Name`, compared
ASCII case-insensitively (`put_resp_header/3` keeps a name's case), so a header
the framework sets itself (the 500's `cache-control`) replaces a stashed one
rather than going out beside it.
""".
-spec delete_resp_header(Request, Name) -> Request when
    Request :: request(),
    Name :: binary().
delete_resp_header(Req, Name) when is_binary(Name) ->
    Lower = arizona_ascii:lowercase(Name),
    Headers = [
        Header
     || Header <- maps:get(resp_headers, Req, []),
        not is_header(Header, Lower)
    ],
    Req#{resp_headers => Headers}.

%% Internal use only -- whether `Header` is a `{Name, Value}` pair whose `Name` is
%% `Lower`, compared ASCII case-insensitively, byte by byte (`Lower` must already be
%% lowercase, or nothing matches). It never raises, whatever the pair holds, so a
%% filter built on it (`delete_resp_header/2`, `arizona_controller:dispatch/3`)
%% cannot fail a response on a malformed header.
-doc false.
-spec is_header(Header, Lower) -> boolean() when
    Header :: term(),
    Lower :: binary().
is_header({Name, _Value}, Lower) when is_binary(Name), byte_size(Name) =:= byte_size(Lower) ->
    arizona_ascii:lowercase(Name) =:= Lower;
is_header(_Header, _Lower) ->
    false.

-doc """
Stashes a response cookie on `Request`, serialized by the transport when the
response is built. Lets a middleware set a cookie alongside a `redirect/2,3`
or a rendered page. `Opts` follows `resp_cookie_opts()`.
""".
-spec put_resp_cookie(Request, Name, Value, Opts) -> Request when
    Request :: request(),
    Name :: binary(),
    Value :: binary(),
    Opts :: resp_cookie_opts().
put_resp_cookie(Req, Name, Value, Opts) when
    is_binary(Name), is_binary(Value), is_map(Opts)
->
    Cookies = maps:get(resp_cookies, Req, []),
    Req#{resp_cookies => [{Name, Value, Opts} | Cookies]}.

-doc "Returns the stashed response headers (newest first), or `[]`.".
-spec resp_headers(Request) -> [{binary(), iodata()}] when
    Request :: request().
resp_headers(#{resp_headers := Headers}) -> Headers;
resp_headers(_) -> [].

-doc """
Returns the stashed response cookies (newest first), or `[]`, plus the flash and
session cookies when warranted: a freshly `put_flash/3`-set flash serializes to a
signed `Set-Cookie` (a consumed incoming flash with no new one serializes to a
clearing cookie); a written session (`put_session/3`/`delete_session/2`) serializes
to an encrypted `Set-Cookie` (in store mode, the signed session id), a cleared one
(`clear_session/1`) to a clearing cookie, and an untouched session to nothing.
Transports flush this list verbatim.

A pure getter: it builds the cookie list and nothing else. In store mode the
matching store write/delete is `commit_session/1`, which the transports call at
response flush.
""".
-spec resp_cookies(Request) -> [{binary(), binary(), resp_cookie_opts()}] when
    Request :: request().
resp_cookies(Req) ->
    Stashed = maps:get(resp_cookies, Req, []),
    FlashOut = maps:get(flash_out, Req, #{}),
    Consumed = maps:get(flash_consumed, Req, false),
    WithFlash =
        case arizona_flash:resp_cookie(FlashOut, Consumed) of
            none -> Stashed;
            FlashCookie -> Stashed ++ [FlashCookie]
        end,
    case session_resp_cookie(Req) of
        none -> WithFlash;
        SessionCookie -> WithFlash ++ [SessionCookie]
    end.

%% The session `Set-Cookie` for this response -- built, not committed: a non-empty
%% dirty session emits the fresh cookie (store mode: the signed id), a cleared one
%% (logout) the clearing cookie, an untouched session nothing. The store-mode
%% write/delete lives in `commit_session/1`.
session_resp_cookie(Req) ->
    case session_store() of
        undefined ->
            SessionOut = maps:get(session_out, Req, #{}),
            Dirty = maps:get(session_dirty, Req, false),
            case Req of
                #{session_mark := Mark} when Dirty, map_size(SessionOut) > 0 ->
                    arizona_session:set_marked_cookie(SessionOut, Mark);
                #{} ->
                    arizona_session:resp_cookie(SessionOut, Dirty)
            end;
        _Store ->
            store_resp_cookie(Req)
    end.

%% Pure store-mode counterpart of `arizona_session:resp_cookie/2`.
store_resp_cookie(Req) ->
    case session_outcome(Req) of
        {write, _SessionOut} -> arizona_session:set_cookie_id(maps:get(session_id, Req));
        clear -> arizona_session:clear_cookie();
        untouched -> none
    end.

%% THE classification of what this request did to the session, consumed by
%% both the cookie build (store_resp_cookie/1) and the store commit
%% (commit_session_store/2) -- one definition, so the Set-Cookie and the
%% store write can never disagree about the outcome.
session_outcome(#{session_dirty := true, session_out := SessionOut}) when
    map_size(SessionOut) > 0
->
    {write, SessionOut};
session_outcome(#{session_dirty := true}) ->
    clear;
session_outcome(_Req) ->
    untouched.

-doc """
Commits a written session to the server-side store (store mode); a no-op in cookie
mode or when the session is untouched.

- A session this request started is `put` under its fresh id. On a rotation
  (`clear_session/1` then `put_session/3`, the login pattern) the entry it replaces is
  dropped, so a fixated id cannot be reused.
- A session the client came with is `update`d. When it was revoked since it was read, the
  write is dropped and the answer is `no_session`.
- One that could not be read (`session_error/1`) raises `{session_unread, Reason}`, the
  store untouched: the write holds nothing of what the entry does and would replace it.
- A cleared one (logout) is deleted, unread or not.

`flush/1` calls it once, last, and leaves out the session cookie of a dropped write, so
the cookie and the store always agree. Do not write the session after it. Flushing is
the commit point: a response that is never built commits nothing. A `{live, ...}` render
crash is not such a case -- it is caught and flushed as a 500 error page, so a session
written before the crash does commit.
""".
-spec commit_session(Request) -> ok | no_session when
    Request :: request().
commit_session(Req) ->
    case session_store() of
        undefined -> ok;
        Store -> commit_session_store(Store, Req)
    end.

commit_session_store(Store, Req) ->
    case {session_outcome(Req), Req} of
        {untouched, _Req} ->
            ok;
        {clear, #{session_reset := true}} ->
            maybe_delete_stored(Store, maps:get(session_in_id, Req, undefined));
        {_Outcome, #{session_id := Id, session_in_id := Id, session_error := {error, Reason}}} ->
            %% Not read, so the write holds none of what the entry does and would wipe it.
            %% No arguments: they would put the session's data in the crash log.
            erlang:error({session_unread, Reason}, none, [
                {error_info, #{module => ?MODULE}}
            ]);
        {{write, Session}, #{session_id := Id, session_in_id := Id}} ->
            Store:update(Id, Session, arizona_session:max_age());
        {clear, #{session_id := Id, session_in_id := Id}} ->
            %% Its last key was removed. `delete/1` does not tell a revoked session.
            case Store:update(Id, #{}, arizona_session:max_age()) of
                ok -> Store:delete(Id);
                no_session -> no_session
            end;
        {{write, Session}, #{session_id := Id}} ->
            ok = Store:put(Id, Session, arizona_session:max_age()),
            %% On a rotation (clear_session then put_session, e.g. login) drop the
            %% pre-rotation entry so a pre-login / fixated id cannot be reused.
            maybe_delete_stored(Store, maps:get(session_in_id, Req, undefined));
        {clear, _Req} ->
            maybe_delete_stored(Store, maps:get(session_in_id, Req, undefined))
    end.

maybe_delete_stored(_Store, undefined) -> ok;
maybe_delete_stored(Store, Id) -> Store:delete(Id).

-doc """
Ends the request: commits a written session (`commit_session/1`) and returns
the header lines to add to the response, **in the order they must be sent**:
one `set-cookie` line per `resp_cookies/1` entry (serialized by
`arizona_cookie:serialize/3`), then the stashed headers (`put_resp_header/3`),
each oldest first, then `x-request-id` naming `request_id/1`. Values are binaries.

`x-request-id` is the framework's: it replaces one a middleware or action stashed,
any case of the name, since the log lines carry this ID and a different value would
point nowhere.

The order is part of the contract: the stash is newest first, and a browser
keeps the **last** `Set-Cookie` for a name, so a cookie written twice must
reach the wire in the order it was written. Emit the lines as listed.

A write to a session revoked meanwhile is dropped, its cookie left out. One to a session
the store could not read raises (see `commit_session/1`): answer it as any other crash.

A server adapter calls this, or `halt_reply/1` on a middleware halt, exactly
once for every response it builds from an Arizona request, whatever the
response's shape: a page, a controller reply, a stream, a WebSocket upgrade
(whose `101` then carries the cookies). Skipping it drops the stashed cookies
and, in store mode, the session write, with nothing reporting it.
""".
-spec flush(Request) -> [{binary(), binary()}] when
    Request :: request().
flush(Req) ->
    %% Serialize before committing: a cookie that cannot be sent raises here, and
    %% must do so before the store is written (or, on a login rotation, the old
    %% session revoked) for a response that then never goes out.
    Lines = flush_lines(Req),
    case commit_session(Req) of
        ok ->
            Lines;
        no_session ->
            %% The cookie names a session that is gone, and would replace the one another
            %% response may have given the browser since.
            flush_lines(maps:remove(session_dirty, Req))
    end.

%% Bounded and plain so it is safe in a log line, a header and HTML without
%% escaping.
check_request_id(Id) when is_binary(Id), byte_size(Id) >= 1, byte_size(Id) =< 64 ->
    case is_base64url(Id) of
        true -> ok;
        false -> bad_request_id(Id)
    end;
check_request_id(Id) ->
    bad_request_id(Id).

bad_request_id(Id) ->
    erlang:error({bad_request_id, Id}, none, [{error_info, #{module => ?MODULE}}]).

flush_lines(Req0) ->
    Req = delete_resp_header(Req0, ~"x-request-id"),
    [
        {~"set-cookie", arizona_cookie:serialize(Name, Value, Opts)}
     || {Name, Value, Opts} <- lists:reverse(resp_cookies(Req))
    ] ++
        [{Name, iolist_to_binary(Value)} || {Name, Value} <- lists:reverse(resp_headers(Req))] ++
        [{~"x-request-id", request_id(Req)}].

-doc """
The response to a middleware `{halt, Request}`: its status, and its header
lines in send order -- `flush/1`'s (so it also commits the session), then a
redirect's `location`. The body is empty.

A halting middleware says what the client should see by stashing a redirect
(`redirect/2,3`: the status and a `location` header) or a status
(`put_resp_status/2`). A halt carrying neither is a refusal with no reason
disclosed, which is exactly `403 Forbidden` (RFC 9110 §15.5.4): `204` would
report a denial as success (a `fetch` sees `ok` and resets the form), and `400`
would blame request syntax the framework knows nothing about.
""".
-spec halt_reply(Request) -> {resp_status(), [{binary(), binary()}]} when
    Request :: request().
halt_reply(Req) ->
    case halted_redirect(Req) of
        {Status, Location} ->
            {Status, flush(Req) ++ [{~"location", Location}]};
        undefined ->
            case resp_status(Req) of
                undefined -> {403, flush(Req)};
                Status -> {Status, flush(Req)}
            end
    end.

-doc """
Stashes the refusal of the request's `Origin`: a `403`, marked so a WebSocket
upgrade tells it from any other refusal (`arizona_ws:upgrade/3`).
""".
-spec refuse_origin(Request) -> Request when
    Request :: request().
refuse_origin(Req) ->
    Req#{resp_status => origin_refused}.

-doc "Whether `refuse_origin/1` refused this request.".
-spec origin_refused(Request) -> boolean() when
    Request :: request().
origin_refused(#{resp_status := origin_refused}) -> true;
origin_refused(_) -> false.

-doc """
Stashes the HTTP status for a rendered page. Lets a view or middleware return
a non-200 status (e.g. `401` from an auth gate, `404` from a not-found page)
while still rendering a body. Ignored for redirects and halts, which carry
their own status.
""".
-spec put_resp_status(Request, Status) -> Request when
    Request :: request(),
    Status :: resp_status().
put_resp_status(Req, Status) when is_integer(Status), Status >= 100, Status =< 599 ->
    Req#{resp_status => Status}.

-doc "Returns the stashed response status, or `undefined`.".
-spec resp_status(Request) -> resp_status() | undefined when
    Request :: request().
resp_status(#{resp_status := origin_refused}) -> 403;
resp_status(#{resp_status := Status}) -> Status;
resp_status(_) -> undefined.

-doc """
Stashes a flash message to carry across one redirect (the Post/Redirect/Get
pattern). On the response it serializes to a signed, short-lived `Set-Cookie`;
the next request reads it once via `flash/1` (or the auto-injected `flash`
binding) and it is then cleared. `Key` may be an atom or binary (normalized to a
binary); repeated calls accumulate, last write wins per key.

Requires `secret_key` in the `arizona` application env (used to sign the cookie);
errors if it is unset.
""".
-spec put_flash(Request, Key, Value) -> Request when
    Request :: request(),
    Key :: atom() | binary(),
    Value :: term().
put_flash(Req, Key, Value) ->
    %% Fail fast at the call site if signing is unconfigured, rather than later
    %% when the response serializes the cookie.
    _ = arizona_flash:secret(),
    FlashOut = maps:get(flash_out, Req, #{}),
    Req#{flash_out => FlashOut#{arizona_flash:key(Key) => Value}}.

-doc """
Returns the incoming flash for this request (the message a `put_flash/3` set on the
prior request before a redirect), or `#{}` when there is none.

The app-facing flash reader. The framework materializes the flash before your view
runs -- decoded from the signed cookie on a fresh request, or carried in-process
across a WebSocket SPA navigate -- so a view reads it here or through the
auto-injected `flash` binding. Pair it with `put_flash/3` (the writer).
""".
-spec flash(Request) -> flash() when
    Request :: request().
flash(#{flash_in := Flash}) -> Flash;
flash(_) -> #{}.

-doc """
Returns the outgoing flash this request has staged via `put_flash/3` (destined for
the *next* request), or `#{}` when none was set.

The companion to `flash/1`: where `flash/1` reads the **incoming** flash (what this
request received), `flash_out/1` reads the **outgoing** one (what it has queued to
send). The framework carries this map onward -- a signed cookie for a full-page
redirect, or in-process across a WebSocket SPA navigate -- so it is primarily an
introspection/testing helper: a test can assert what a middleware or handler
flashed before a redirect without decoding the cookie.
""".
-spec flash_out(Request) -> flash() when
    Request :: request().
flash_out(#{flash_out := Flash}) -> Flash;
flash_out(_) -> #{}.

%% Internal use only -- the consuming cookie reader behind the `fetch_flash`
%% middleware and the HTTP render pipeline: reads, verifies, and decodes the flash
%% cookie into the request, marking it consumed so the response clears it
%% (read-once). Returns `{Flash, Req}` and consumes -- the destructive counterpart
%% to the non-consuming `read_session/1`. Idempotent (a second call returns the
%% cached value without re-marking). App code reads the flash with `flash/1` or the
%% `flash` binding.
-doc false.
-spec consume_flash(Request) -> {flash(), Request} when
    Request :: request().
consume_flash(#{flash_in := Flash, flash_seed := unread} = Req) ->
    {Flash, Req#{flash_seed => read}};
consume_flash(#{flash_in := Flash} = Req) ->
    {Flash, Req};
consume_flash(#{stored := #{flash := Flash}} = Req) ->
    {Flash, Req#{flash_in => Flash, flash_consumed => true}};
consume_flash(Req0) ->
    {Cookies, Req} = cookies(Req0),
    case lists:keyfind(arizona_flash:cookie_name(), 1, Cookies) of
        {_, Value} ->
            Flash = arizona_flash:decode(Value),
            {Flash, Req#{flash_in => Flash, flash_consumed => true}};
        false ->
            {#{}, Req#{flash_in => #{}}}
    end.

%% Internal use only -- carry plumbing invoked by `arizona_socket` to seed the
%% incoming side of the follow-up request with a flash a halting middleware set
%% (the `flash_out` map) -- so `flash/1` reads it with no cookie -- when carried
%% in-process across a WebSocket SPA navigate, where a `{halt, redirect}` has no
%% `Set-Cookie` leg. Merges onto any flash already present (last write wins per
%% key). App code sets a flash with `put_flash/3` and reads it with `flash/1`; it
%% never calls this.
-doc false.
-spec seed_flash(Request, Flash) -> Request when
    Request :: request(),
    Flash :: flash().
seed_flash(Req, Flash) when is_map(Flash) ->
    Current = maps:get(flash_in, Req, #{}),
    Req#{flash_in => maps:merge(Current, Flash), flash_seed => unread}.

%% The store's ID of the session a test request was given (`with_stored/2`), which
%% `session_id/1` tells only once the request was read.
-doc false.
-spec stored_session_id(Request) -> binary() | undefined when
    Request :: request().
stored_session_id(#{stored := #{session_id := Id}}) -> Id;
stored_session_id(#{}) -> undefined.

%% Internal use only -- a request whose session or flash `arizona_test:request/1` was
%% given: a session itself, or with a session store the ID it is stored under. They
%% stand where the cookies' content would, so a request still sees them only
%% once it reads them (`fetch_session`, `fetch_flash`): a test does not pass for a route
%% that forgot the step.
-doc false.
-spec with_stored(Request, Stored) -> Request when
    Request :: request(),
    Stored :: stored().
with_stored(Req, Stored) ->
    Req#{stored => Stored}.

%% Internal use only -- did a consuming read (`consume_flash/1`, i.e. a
%% `fetch_flash` step) take the flash `seed_flash/2` carried in? Over HTTP that read
%% clears the cookie on whatever response follows, so `arizona_socket` treats the
%% carried flash as spent when the request halts afterwards.
-doc false.
-spec seeded_flash_read(Request) -> boolean() when
    Request :: request().
seeded_flash_read(#{flash_seed := read}) -> true;
seeded_flash_read(_) -> false.

%% Internal use only -- carry plumbing for `arizona_socket`. The framework cookies
%% this request's response changes, in the terms of the browser's cookie jar once it
%% lands. The socket takes them from the WebSocket upgrade -- the one exchange of a
%% live session with a `Set-Cookie` leg -- and replays them onto every request it
%% rebuilds for a navigate/patch (`seed_cookies/2`), which otherwise start from the
%% upgrade's raw `Cookie` header and so predate what the upgrade itself did:
%%
%% - The session, when written: its new value (cookie mode: a fresh encryption of
%%   the map the flush encrypted; store mode: the signed id of the entry the flush
%%   committed, or of a revoked one, which reads empty), or `clear` when cleared.
%% - The flash, when the upgrade consumed it or set a new one: `clear` either way. A
%%   consumed flash is gone from the browser, so replaying it would show it again;
%%   a new one belongs to the browser's next HTTP request, and a navigate taking it
%%   would show it twice (once here, once there), since nothing over the socket can
%%   clear the cookie the browser holds.
-doc false.
-spec carried_cookies(Request) -> carried_cookies() when
    Request :: request().
carried_cookies(Req) ->
    carried_session_cookie(Req) ++ carried_flash_cookie(Req).

carried_session_cookie(Req) ->
    case session_outcome(Req) of
        untouched ->
            [];
        clear ->
            [{arizona_session:cookie_name(), clear}];
        {write, _SessionOut} ->
            {Name, Value, _Opts} = session_resp_cookie(Req),
            [{Name, Value}]
    end.

carried_flash_cookie(Req) ->
    FlashOut = maps:get(flash_out, Req, #{}),
    Consumed = maps:get(flash_consumed, Req, false),
    case arizona_flash:resp_cookie(FlashOut, Consumed) of
        none -> [];
        {Name, _Value, _Opts} -> [{Name, clear}]
    end.

%% Internal use only -- carry plumbing for `arizona_socket`. The flash cookie a
%% navigate/patch request consumed (a `fetch_flash` step read it from the rebuilt
%% `Cookie` header), as a `clear` entry to fold into the socket's carried cookies.
%% Over HTTP that read clears the cookie on the response, so the browser no longer
%% holds it; the socket's later navigates must not find it in the upgrade's raw
%% header again. Unlike `carried_cookies/1` it ignores a flash this request set and
%% the session: a navigate has no `Set-Cookie` leg, so neither reaches the browser.
-doc false.
-spec consumed_cookies(Request) -> carried_cookies() when
    Request :: request().
consumed_cookies(#{flash_consumed := true}) ->
    [{arizona_flash:cookie_name(), clear}];
consumed_cookies(_Req) ->
    [].

%% Internal use only -- applies a `carried_cookies/1` result to a request rebuilt
%% from the upgrade's raw value, as the browser's jar would: each carried cookie is
%% replaced (or removed) before anything reads it, so the normal readers decode it --
%% in store mode `read_session/1` is a store lookup by the carried id, so the
%% entry's current state (a later write under the same id, a revocation) is what a
%% navigate sees. The request stays unwritten, so nothing is re-emitted or
%% re-committed on its behalf. App code never calls this.
-doc false.
-spec seed_cookies(Request, Carried) -> Request when
    Request :: request(),
    Carried :: carried_cookies().
seed_cookies(Req, []) ->
    Req;
seed_cookies(Req0, Carried) ->
    {Cookies0, Req} = cookies(Req0),
    Kept = [Cookie || {Name, _} = Cookie <:- Cookies0, not lists:keymember(Name, 1, Carried)],
    Req#{cookies => [{Name, Value} || {Name, Value} <:- Carried, Value =/= clear] ++ Kept}.

-doc """
Writes `Key => Value` into the session. On the response the session serializes to a
freshly encrypted `Set-Cookie` (durable -- it persists until overwritten or
cleared). `Key` may be an atom or binary (normalized to a binary); repeated calls
accumulate, last write wins per key.

The first write seeds the pending session from the **incoming** session (reading the
cookie if not already read), so a write merges onto existing state even without the
`fetch_session` middleware. Requires `secret_key` in the `arizona` application env
(used to encrypt the cookie); errors if it is unset.

A sign-in calls `clear_session/1` first. Without it the new user goes on in the session of
the one before, with everything it holds and under the same id, and an open page of the
earlier user cannot tell that it is somebody else's now (see `put_viewer/2`).

In store mode, a write to a session the store failed to read makes the response fail; see
`session_error/1`. The key `_az_sid` is the framework's: writing it raises
`{reserved_session_key, Key}`.
""".
-spec put_session(Request, Key, Value) -> Request when
    Request :: request(),
    Key :: atom() | binary(),
    Value :: term().
put_session(Req0, Key, Value) ->
    ok = check_session_key(arizona_session:key(Key)),
    %% Fail fast at the call site if encryption is unconfigured, rather than later
    %% when the response serializes the cookie.
    _ = arizona_crypto:secret(),
    {Current, Req} = ensure_session_out(Req0),
    Req#{
        session_out => Current#{arizona_session:key(Key) => Value},
        session_dirty => true
    }.

check_session_key(Key) ->
    case arizona_session:is_reserved(Key) of
        false ->
            ok;
        true ->
            erlang:error({reserved_session_key, Key}, none, [
                {error_info, #{module => ?MODULE}}
            ])
    end.

-doc """
Removes `Key` from the session and marks it written. On the response the session
serializes to the re-encrypted (still non-empty) cookie, or a clearing cookie if
this removed the last key. A write like `put_session/3`, so it fails the response in the
same case.
""".
-spec delete_session(Request, Key) -> Request when
    Request :: request(),
    Key :: atom() | binary().
delete_session(Req0, Key) ->
    _ = arizona_crypto:secret(),
    {Current, Req} = ensure_session_out(Req0),
    Req#{
        session_out => maps:remove(arizona_session:key(Key), Current),
        session_dirty => true
    }.

-doc """
Clears the entire session (logout). On the response a clearing `Set-Cookie` is
sent regardless of the incoming session, and in store mode the server-side entry
is dropped at flush -- logout revokes, so a captured signed-id cookie stops
resolving immediately, whether or not anything read the session earlier this
request (the incoming cookie's id is resolved here). In cookie mode it does not
require `secret_key` -- clearing encrypts nothing, so logout always works; store
mode reads the signed id with the `secret_key` store mode requires anyway.
""".
-spec clear_session(Request) -> Request when
    Request :: request().
clear_session(Req0) ->
    %% In store mode, resolve the incoming cookie's id first (the read path):
    %% only `read_session` stashes `session_id`, so a clear on a request that
    %% never read the session would otherwise clear just the client cookie and
    %% leave the store entry -- and any captured signed-id cookie -- live until
    %% TTL, defeating logout revocation.
    Req =
        case session_store() of
            undefined ->
                Req0;
            _Store ->
                {_Session, ReadReq} = read_session(Req0),
                ReadReq
        end,
    %% Mark the session reset. In store mode a subsequent write (the login
    %% rotation pattern `clear_session` then `put_session`) then mints a FRESH id
    %% rather than reusing the incoming one, so a pre-login -- possibly
    %% attacker-planted -- id never becomes the authenticated session (fixation).
    %% A pure logout (no following write) just clears and drops the old entry.
    Req#{session_out => #{}, session_dirty => true, session_reset => true}.

-doc """
Returns the effective session for this request: the pending written state
(`session_out`) when it has been written this request, otherwise the incoming
session (`session_in`, `#{}` if not yet read). A view or controller sees the session
including its own writes.
""".
-spec session(Request) -> session() when
    Request :: request().
session(#{session_dirty := true, session_out := Session}) -> Session;
session(#{session_in := Session}) -> Session;
session(_) -> #{}.

%% Internal use only -- whether the answer may depend on who is signed in: the app named
%% one, a session that held something was read, one was written or cleared, or the store
%% failed to read it. A session read and empty has nothing to tell.
-doc false.
-spec has_used_session(Request) -> boolean() when
    Request :: request().
has_used_session(#{viewer := Mark}) when Mark =/= <<>> -> true;
has_used_session(#{session_dirty := true}) -> true;
has_used_session(#{session_error := _}) -> true;
has_used_session(#{session_in := Session}) -> map_size(Session) > 0;
has_used_session(_) -> false.

-doc """
Says who is looking at the page, for an app that keeps its logins without the session. Call
it in a middleware of the live route, with what tells one login from another: the ID of the
login, not the user's. A script on the page can see the hash made of it, and one made of a
user's ID would be the same on every visit and every device of that user.

An open page keeps what was typed into it over a reconnect. When somebody else signed in
meanwhile, in another tab, that must not reach them: hidden fields, a password, a replayed
`az-change`. So the server tells the page on each connect whose it is, by a keyed hash of
`Viewer` that says nothing about it, and the page loads itself again when that changed. The
page is sent with `cache-control: no-store` too, as one that used the session is.

An app that signs its users in with the session needs none of this: the session itself is the
mark, new after `clear_session/1`. `Viewer` wins over it, and `undefined` says that nobody is
signed in. What was typed is lost once when the hash changes: with a new `secret_key`, and
possibly between two OTP releases if `Viewer` is no binary, number or atom.

It decides what a page keeps, never who may do what. Requires `secret_key` in the `arizona`
application env; errors if it is unset.
""".
-spec put_viewer(Request, Viewer) -> Request when
    Request :: request(),
    Viewer :: term().
put_viewer(Req, undefined) ->
    Req#{viewer => <<>>};
put_viewer(Req, Viewer) ->
    %% Hashed here, so a bad key fails this call and not the socket's connect, and what
    %% names the login stays in no request.
    Mark = arizona_crypto:fingerprint(~"arizona.viewer", term_to_binary(Viewer, [deterministic])),
    Req#{viewer => Mark}.

%% Internal use only -- the mark of `put_viewer/2`, or of the session: the same as long as the
%% same one is looking, empty when nobody is. `undefined` when that cannot be told, so the
%% client leaves things as they are. For the client to compare, never to decide access by.
-doc false.
-spec viewer_mark(Request) -> binary() | undefined when
    Request :: request().
viewer_mark(#{viewer := Mark}) ->
    Mark;
viewer_mark(Req) ->
    case session_ref(Req) of
        {ok, Ref} ->
            %% Random already, so without the key, whose rotation it then outlives.
            <<Hash:16/binary, _/binary>> = crypto:hash(sha256, [~"arizona.session_mark", Ref]),
            base64:encode(Hash, #{mode => urlsafe, padding => false});
        nobody ->
            <<>>;
        unknown ->
            undefined
    end.

-doc """
Returns the opaque session id for this request in store mode (`session_store`
configured), or `undefined` in cookie mode or when there is no session yet. Apps can
record it to revoke the session later via the store's `delete/1`.
""".
-spec session_id(Request) -> binary() | undefined when
    Request :: request().
session_id(#{session_id := Id}) -> Id;
session_id(_) -> undefined.

-doc """
Returns `{error, Reason}` when reading the server-side session failed this request, or
`undefined` when it did not, or when nothing has read it yet (`read_session/1`, or the
`fetch_session` middleware).

Set in store mode when the store's `get/1` answers `{error, Reason}` (the backing store
was unreachable) -- **not** for a genuinely absent, expired, or revoked session, nor a
tampered/forged cookie, all of which read as a signed-out request with no error. Lets an
app at the request boundary (a controller, or a middleware after `fetch_session`) log
the outage or serve a degraded response; the auth decision is unaffected, since a failed
read still yields an empty session. Read the session and check this before writing it: a
write to an unread one makes the response fail (`{session_unread, Reason}`), since it
would replace everything stored. After `clear_session/1` (a logout, or a login) writing
is safe. The wrapper keeps any `Reason` (including `undefined`) distinct from the
no-error sentinel.
""".
-spec session_error(Request) -> {error, term()} | undefined when
    Request :: request().
session_error(#{session_error := Error}) -> Error;
session_error(_) -> undefined.

-doc """
Looks up `Key` in the effective session, returning `{ok, Value}` or `error`. `Key`
may be an atom or binary (normalized). Reads the post-write state when the session
was written earlier this request.
""".
-spec get_session(Request, Key) -> {ok, term()} | error when
    Request :: request(),
    Key :: atom() | binary().
get_session(Req, Key) ->
    BinKey = arizona_session:key(Key),
    case session(Req) of
        #{BinKey := Value} -> {ok, Value};
        #{} -> error
    end.

-doc "Like `get_session/2` but returns `Default` instead of `error` when absent.".
-spec get_session(Request, Key, Default) -> term() when
    Request :: request(),
    Key :: atom() | binary(),
    Default :: term().
get_session(Req, Key, Default) ->
    case get_session(Req, Key) of
        {ok, Value} -> Value;
        error -> Default
    end.

-doc """
Reads, authenticates, and decodes the incoming session cookie into the request.
Returns the session map (`#{}` when absent, tampered, malformed, or expired) and the
updated request. Idempotent and **non-consuming**: unlike `consume_flash/1` it does not
mark the session for clearing -- a durable session survives a read untouched.

Go on with the request it returns, also when only the session is of interest: a page is kept
out of the browser's cache (`cache-control: no-store`) when its request says that a session
was read.

Run by the `fetch_session` middleware (opt-in); apps normally use `session/1`,
`get_session/2,3`, or the `session` binding rather than calling this directly.
""".
-spec read_session(Request) -> {session(), Request} when
    Request :: request().
read_session(#{session_in := Session} = Req) ->
    {Session, Req};
read_session(#{stored := #{session := Session}} = Req) ->
    {Session, Req#{session_in => Session}};
read_session(#{stored := #{session_id := Id, session_error := Error}} = Req) ->
    stored_session(Error, Id, Req);
read_session(#{stored := #{session_id := Id}} = Req) ->
    Store = session_store(),
    stored_session(Store:get(Id), Id, Req);
read_session(Req0) ->
    {Cookies, Req} = cookies(Req0),
    case lists:keyfind(arizona_session:cookie_name(), 1, Cookies) of
        {_, Value} ->
            read_session_value(Value, Req);
        false ->
            {#{}, Req#{session_in => #{}}}
    end.

%% Decode the cookie per mode: cookie mode is the encrypted session map; store mode is a
%% signed opaque id resolved through the store. A missing/revoked/expired store entry
%% reads as an empty session with no id, so a later write mints a fresh one rather than
%% resurrecting a revoked id. A store *failure* ({error, Reason}) also reads empty (a
%% failed read must never grant access), but records the error so an app can tell an outage
%% from a signed-out request (session_error/1).
read_session_value(Value, Req) ->
    case session_store() of
        undefined ->
            case arizona_session:decode_marked(Value) of
                {Session, undefined} -> {Session, Req#{session_in => Session}};
                {Session, Mark} -> {Session, Req#{session_in => Session, session_mark => Mark}}
            end;
        Store ->
            case arizona_session:decode_id(Value) of
                {ok, Id} -> stored_session(Store:get(Id), Id, Req);
                error -> {#{}, Req#{session_in => #{}}}
            end
    end.

%% What the store answered for `Id`.
stored_session(Result, Id, Req) ->
    case Result of
        {ok, Session} ->
            {Session, Req#{session_in => Session, session_id => Id, session_in_id => Id}};
        no_session ->
            {#{}, Req#{session_in => #{}}};
        {error, _Reason} = Error ->
            %% The id is validly signed even though the entry read failed, so keep it:
            %% a logout during a transient read outage still revokes at flush
            %% (commit_session's cleared leg deletes by this id) instead of leaving the
            %% entry -- and any captured cookie -- live until TTL. The session DATA
            %% stays empty; a failed read grants nothing.
            {#{}, Req#{
                session_in => #{},
                session_id => Id,
                session_in_id => Id,
                session_error => Error
            }}
    end.

%% The configured server-side session store module, or `undefined` for the default
%% cookie store (the session map encrypted into the cookie).
session_store() ->
    arizona_config:get_env(session_store, undefined).

%% Returns the pending session (session_out), seeded from the incoming session on
%% first write, plus the (possibly cookie-read) request. Idempotent: once written,
%% session_out is authoritative and read_session is not re-run.
ensure_session_out(#{session_out := Out} = Req) ->
    %% session_out is already present -- a prior write this request, or a reset by
    %% clear_session. Still run ensure_session_id: a reset must rotate the id here
    %% (the first write after clear), since read_session -- which normally mints
    %% it -- is skipped once session_out exists.
    {Out, ensure_session_id(Req)};
ensure_session_out(Req0) ->
    {In, Req} = read_session(Req0),
    {In, ensure_session_id(Req#{session_out => In})}.

%% In store mode a write needs an id. A reset (clear_session) rotates to a fresh id
%% at the first following write so the new session never lands under the incoming
%% id, whose entry the flush drops. Otherwise reuse the id `read_session` resolved, else
%% mint a fresh one. No-op when an unreset id is already present. In cookie mode the same
%% holds for the session's mark.
ensure_session_id(#{session_reset := true} = Req) ->
    new_session_id(maps:remove(session_reset, Req));
ensure_session_id(#{session_id := _} = Req) ->
    Req;
ensure_session_id(#{session_mark := _} = Req) ->
    Req;
ensure_session_id(#{session_in := Session} = Req) ->
    new_session_id(Req#{session_before => unmarked_session_ref(Session)}).

new_session_id(Req) ->
    case session_store() of
        undefined -> Req#{session_mark => arizona_session:new_mark()};
        _ -> Req#{session_id => arizona_session:new_id()}
    end.

%% What tells the session of this request from another one: the store's ID or the cookie's
%% mark, as the client holds it once this response is out.
session_ref(Req) ->
    case session_outcome(Req) of
        clear -> nobody;
        _WrittenOrUntouched -> session_ref_held(Req)
    end.

%% Of a mark made by this request, what was there before it: a client that keeps no cookies
%% gets another one at each connect, and is nobody each time.
session_ref_held(#{session_before := Before}) -> Before;
session_ref_held(#{session_id := Id}) -> {ok, Id};
session_ref_held(#{session_mark := Mark}) -> {ok, Mark};
session_ref_held(#{session_in := Session}) -> unmarked_session_ref(Session);
session_ref_held(#{stored := #{session_id := Id}}) -> {ok, Id};
session_ref_held(#{stored := _}) -> unknown;
session_ref_held(Req) -> cookie_session_ref(Req).

%% One written before there were marks, or with no room for one.
unmarked_session_ref(Session) when map_size(Session) > 0 -> unknown;
unmarked_session_ref(_Session) -> nobody.

%% Nothing read the session: from the cookie alone, without asking the store. The route
%% may use neither cookies nor the `secret_key`, so what is wrong with them must not keep
%% its page from connecting.
cookie_session_ref(Req) ->
    try
        {Cookies, _Req} = cookies(Req),
        case lists:keyfind(arizona_session:cookie_name(), 1, Cookies) of
            {_, Value} -> session_value_ref(Value);
            false -> nobody
        end
    catch
        _:_ -> unknown
    end.

session_value_ref(Value) ->
    case session_store() of
        undefined ->
            case arizona_session:decode_marked(Value) of
                {Session, undefined} -> unmarked_session_ref(Session);
                {_Session, Mark} -> {ok, Mark}
            end;
        _Store ->
            case arizona_session:decode_id(Value) of
                {ok, Id} -> {ok, Id};
                error -> nobody
            end
    end.

%% `X-Forwarded-Proto` is a comma-separated chain when several proxies append to
%% it; the client-facing hop is the first entry.
%% Compared byte by byte (`arizona_ascii`): the header is the client's bytes, and
%% `string:trim/1` or `string:equal/3` would raise on bytes that are not UTF-8,
%% failing the Origin check, and so the request, with a 500.
forwarded_scheme(#{~"x-forwarded-proto" := Proto}) ->
    [First | _] = binary:split(iolist_to_binary(Proto), ~","),
    case arizona_ascii:lowercase(arizona_ascii:trim(First)) of
        ~"https" -> https;
        _Other -> http
    end;
forwarded_scheme(#{}) ->
    http.

%% `<page>:<n>`, as `fetch_seq/1` documents it.
parse_fetch_seq(<<Page:22/binary, $:, Seq/binary>>) when byte_size(Seq) =< 16 ->
    case is_base64url(Page) andalso is_pos_decimal(Seq) of
        true -> {ok, {Page, binary_to_integer(Seq)}};
        false -> error
    end;
parse_fetch_seq(_Value) ->
    error.

is_base64url(<<C, Rest/binary>>) when
    (C >= $A andalso C =< $Z) orelse (C >= $a andalso C =< $z) orelse
        (C >= $0 andalso C =< $9) orelse C =:= $- orelse C =:= $_
->
    is_base64url(Rest);
is_base64url(<<>>) ->
    true;
is_base64url(_Bin) ->
    false.

is_pos_decimal(<<C, Rest/binary>>) when C >= $1, C =< $9 ->
    is_decimal(Rest);
is_pos_decimal(_Bin) ->
    false.

is_decimal(<<C, Rest/binary>>) when C >= $0, C =< $9 ->
    is_decimal(Rest);
is_decimal(<<>>) ->
    true;
is_decimal(_Bin) ->
    false.

%% --------------------------------------------------------------------
%% Format error
%% --------------------------------------------------------------------

-doc """
Formats `arizona_req` runtime errors into a human-readable message. Picked up by
`erl_error:format_exception/3` via the `error_info` annotation attached at the raise site.
""".
-spec format_error(Reason, Stacktrace) -> ErrorInfo when
    Reason :: term(),
    Stacktrace :: [tuple()],
    ErrorInfo :: #{general := iolist()}.
format_error({bad_request_id, Value}, _ST) ->
    #{
        general => io_lib:format(
            "the adapter gave the request the ID ~0tp. A request ID is 1 to 64 bytes of "
            "A-Z, a-z, 0-9, `_` and `-`, generated by the server for each request, never "
            "copied from the client. A request built by hand, in a test, takes any such "
            "text, `~~\"test\"` for instance.",
            [Value]
        )
    };
format_error({missing_request_keys, Keys}, _ST) ->
    #{
        general => io_lib:format(
            "the request was built without ~ts. `arizona_req:new/3` needs `method`, `path`, `qs` "
            "(the query string without its `?`, empty when the URL has none) and `request_id`, "
            "which the server generates for each request. A request built by hand, in a test, "
            "takes any ID, `~~\"test\"` for instance.",
            [lists:join(~" and ", [io_lib:format("`~ts`", [Key]) || Key <- Keys])]
        )
    };
format_error({reserved_session_key, Key}, _ST) ->
    #{
        general => io_lib:format(
            "the session key ~0tp is the framework's own, which tells one session from "
            "another by it. Write under another name.",
            [Key]
        )
    };
format_error({session_unread, Reason}, _ST) ->
    #{
        general => io_lib:format(
            "the session was written, but the session store failed to read it first (~0tp), so "
            "the write would replace everything it holds. Nothing was stored. Read the session "
            "first (`arizona_req:read_session/1`, or the `fetch_session` middleware) and write "
            "it only when `arizona_req:session_error/1` is then `undefined`; a login can call "
            "`clear_session/1` first, which needs nothing of the old one.",
            [Reason]
        )
    }.
