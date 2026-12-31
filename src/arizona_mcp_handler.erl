-module(arizona_mcp_handler).
-moduledoc """
The MCP (Model Context Protocol) endpoint, a controller (`arizona_controller`)
every `arizona_server` adapter with the `mcp` capability serves.

Implements MCP's Streamable HTTP transport for a tools server: a client
POSTs a single JSON-RPC 2.0 message and receives a buffered
`application/json` reply; with sessions enabled, `GET` opens the SSE
channel and `DELETE` tears a session down. Before any dispatch the request
passes the security gate: the `Origin` allowlist (DNS-rebinding defense)
and the route's optional `auth` hook.

The MCP method dispatch (`dispatch/3`) is a pure function over a decoded
request and the app's `arizona_mcp` module -- it is exported so it can be
unit-tested without a transport, mirroring `arizona_stateful`'s `call_*`
helpers. `handle/2` owns the transport: reading the body, the `Origin`
gate, and mapping a dispatch crash to a JSON-RPC `-32603` error so the
protocol contract holds even when a tool raises. The SSE channel and a
streaming POST are controller `loop` replies, fed by `handle_info/3`.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([handle/2]).
-export([handle_info/3]).
-export([dispatch/3]).
-export([handle_method/4]).
-export([run_streaming_tool/5]).
-export([log_crash/4]).
-export([message_frame/1]).

%% --------------------------------------------------------------------
%% Types exports
%% --------------------------------------------------------------------

-export_type([session/0]).
-export_type([auth_hook/0]).
-export_type([auth_result/0]).
-export_type([route_opts/0]).
-export_type([route_key/0]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% `dispatch/3` is called by `handle/2` and exercised directly from the
%% test suite; it has no cross-module caller in the release.
-ignore_xref([dispatch/3]).
%% Called by the controller dispatch an `{mcp, ...}` route compiles to.
-ignore_xref([handle/2]).
-ignore_xref([handle_info/3]).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

%% The dispatch context: the handler module, its state, the capabilities
%% negotiated at initialize, the list page size, and the minimum log severity
%% the client set (via `logging/setLevel`). `arizona_mcp_session` holds one
%% across a stateful connection; `dispatch/3` builds an ephemeral one per
%% request, marked `stateless`.
-type session() :: #{
    mod := module(),
    state := arizona_mcp:state(),
    caps := arizona_mcp:capabilities(),
    page_size := pos_integer(),
    log_min_severity := 0..7,
    stateless => true,
    %% The session's own process, set as it starts.
    pid => pid()
}.

%% An optional per-route auth hook, run after the Origin check and before any
%% dispatch. `{reject, Status}` short-circuits with that HTTP status.
-type auth_hook() :: fun((arizona_req:request()) -> auth_result()) | {module(), atom()}.
-type auth_result() :: ok | {reject, arizona_req:resp_status()}.

%% The options of an `{mcp, Path, Handler, Opts}` route.
-type route_opts() :: #{
    origins => [binary()],
    auth => auth_hook(),
    sessions => boolean(),
    max_sessions => pos_integer() | infinity,
    %% Caps a session's queued buffered requests and, apart, its running streams.
    session_max_pending => pos_integer(),
    %% Buffered requests only: a streaming call has no timeout.
    request_timeout_ms => timeout(),
    session_ttl_ms => pos_integer(),
    session_buffer_max => pos_integer(),
    %% Localhost gate (default `false`, safe-by-default like `origins`): unless
    %% `true`, refuse a request whose peer is not a loopback address, regardless
    %% of the listener's bind interface. `arizona_dev_mcp` relies on this for its
    %% always-on `eval` (RCE). With no `auth`, a request a proxy marked as
    %% forwarded is refused too; one from a same-host proxy/tunnel that adds no
    %% header passes -- use `auth` for non-direct remote exposure.
    allow_remote_access => boolean(),
    _ => term()
}.

%% What a session belongs to: the route that opened it, as declared (its path,
%% handler and options, so two spellings of its URL are one route and a listener
%% serving the same path behind another `auth` is another), and the values its
%% `:param`/`*name` segments captured, since `auth` may decide by them.
%% Recompiling a listener's routes replays the same terms, so the key survives it.
-type route_key() :: {Route :: term(), Captured :: arizona_req:bindings()}.

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

%% Protocol revisions this server speaks. The client's requested version
%% is echoed when supported, else the preferred one is offered.
-define(PREFERRED_VERSION, ~"2025-11-25").
-define(SUPPORTED_VERSIONS, [~"2025-11-25", ~"2025-06-18", ~"2025-03-26"]).

%% Idle teardown for a stateful session, overridable via the route's
%% `session_ttl_ms` opt. Five minutes is generous for an interactive agent.
-define(DEFAULT_TTL_MS, 300000).

%% Resumability buffer depth per session, overridable via the route's
%% `session_buffer_max` opt.
-define(DEFAULT_BUFFER_MAX, 256).

%% Page size for the `*/list` methods, overridable via the route's `page_size`
%% opt. A list at or under this size returns no cursor; a larger one paginates.
-define(DEFAULT_PAGE_SIZE, 50).

%% The minimum log level before the client sends `logging/setLevel`: `info`, so
%% operational logs flow but `debug` is suppressed until requested.
-define(DEFAULT_LOG_LEVEL, info).

%% How long a buffered (non-streaming) request waits on its session before the
%% client is freed with a timeout, overridable via the route's
%% `request_timeout_ms` opt. Generous, since a tool may legitimately run a while.
-define(DEFAULT_REQUEST_TIMEOUT_MS, 60000).

%% Cap on queued (not-yet-running) buffered requests per session, and, counted
%% apart, on its running streaming calls; overridable via the route's
%% `session_max_pending` opt. Generous -- a well-behaved client has
%% at most a handful in flight.
-define(DEFAULT_MAX_PENDING, 100).

%% Interval between SSE keep-alive comments over an attached channel, overridable
%% via the route's `session_keepalive_ms` opt (`infinity` disables it). Shorter
%% than common 60s proxy idle timeouts.
-define(DEFAULT_KEEPALIVE_MS, 30000).

%% Request headers a proxy adds to what it forwards (lowercase, as parsed).
-define(FORWARDING_HEADERS, [
    ~"forwarded", ~"x-forwarded-for", ~"x-forwarded-host", ~"x-forwarded-proto", ~"via"
]).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
The controller action. Serves the MCP endpoint: a JSON-RPC POST returns a
buffered `application/json` reply (or, for a progress-tracked `tools/call`, an
SSE stream). When sessions are enabled, `GET` opens the SSE channel and
`DELETE` tears a session down; otherwise non-POST methods return `405`. The
route options, the `handler` module among them, are the context's `state`.
""".
-spec handle(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
handle(Req0, #{state := Opts}) ->
    %% Parsed once; `header/2` reads the cached map.
    {_Headers, Req} = arizona_req:headers(Req0),
    serve(arizona_req:method(Req), Req, Opts).

%% POST is always served. GET (the SSE channel) and DELETE (teardown) exist only
%% in session mode. Everything else is method-not-allowed. Every arm hands back
%% the request it ends with: reading the body advances it.
serve(~"POST", Req, Opts) ->
    gated(Req, Opts, fun() -> handle_post(Req, Opts) end);
serve(~"GET", Req, Opts) ->
    {session_verb(Req, Opts, fun() -> handle_get(Req, Opts) end), Req};
serve(~"DELETE", Req, Opts) ->
    {session_verb(Req, Opts, fun() -> handle_delete(Req, Opts) end), Req};
serve(_Method, Req, Opts) ->
    {method_not_allowed(Opts), Req}.

%% The POST arm reads the body, so the gate's refusals carry the request it
%% was handed and a success the one `handle_post/2` returns.
gated(Req, Opts, Fun) ->
    case gate(Req, Opts) of
        ok -> Fun();
        Refusal -> {Refusal, Req}
    end.

sessions_enabled(Opts) ->
    maps:get(sessions, Opts, false).

%% GET (the SSE channel) and DELETE (teardown) exist only in session mode;
%% like POST they pass the security gate first.
session_verb(Req, Opts, Fun) ->
    case sessions_enabled(Opts) of
        true -> with_gate(Req, Opts, Fun);
        false -> method_not_allowed(Opts)
    end.

%% The security gate every verb passes: the localhost-only remote-access check,
%% the DNS-rebinding `Origin` check, then the optional auth hook. Any may
%% short-circuit the request.
with_gate(Req, Opts, Fun) ->
    case gate(Req, Opts) of
        ok -> Fun();
        Refusal -> Refusal
    end.

gate(Req, Opts) ->
    case check_remote_access(Req, Opts) of
        forbidden ->
            status(403);
        forwarded ->
            forwarded_refused();
        ok ->
            case check_origin(Req, Opts) of
                forbidden ->
                    status(403);
                ok ->
                    case check_auth(Req, Opts) of
                        ok -> ok;
                        {reject, Status} -> status(Status)
                    end
            end
    end.

%% Localhost gate, safe-by-default. Unless the route sets
%% `allow_remote_access => true`, refuse a request whose peer is not a loopback
%% address -- regardless of which interface the listener bound. This is the
%% primary guard for a dev MCP's `eval` (RCE): the tool self-protects at the
%% application layer rather than trusting the operator to bind loopback.
%% Default `false` matches the sibling `origins`/`check_origin` gates
%% (a genuinely-remote MCP opts in explicitly) rather than leaning on the mount
%% helper to close the hole.
%%
%% The peer is the immediate TCP peer, so a same-host reverse proxy or a dev
%% tunnel (ngrok/cloudflared) makes every client look loopback. A request such a
%% hop marked as forwarded is therefore refused unless the route has an `auth`
%% hook to judge it. A hop that adds no header is not seen: pair any non-direct
%% exposure with `auth`. The `Host` is not judged, since a custom local name is
%% legitimate.
check_remote_access(Req, Opts) ->
    case maps:get(allow_remote_access, Opts, false) of
        false ->
            case is_loopback_peer(arizona_req:peer(Req)) of
                true -> check_forwarded(Req, Opts);
                false -> forbidden
            end;
        true ->
            ok
    end.

check_forwarded(_Req, #{auth := Hook}) when Hook =/= undefined ->
    ok;
check_forwarded(Req, _Opts) ->
    {Headers, _Req} = arizona_req:headers(Req),
    case maps:with(?FORWARDING_HEADERS, Headers) of
        None when map_size(None) =:= 0 -> ok;
        _Forwarded -> forwarded
    end.

forwarded_refused() ->
    json(
        403,
        arizona_jsonrpc:error(
            null,
            -32600,
            <<
                "Refused: a proxy forwarded this request and the route serves only local clients. "
                "Set the route's `auth` option, or `allow_remote_access` on a trusted network"
            >>
        )
    ).

%% A loopback peer: IPv4 127.0.0.0/8, IPv6 `::1`, or an IPv4-mapped
%% `::ffff:127.0.0.0/8`. A missing peer (`undefined`) fails closed.
is_loopback_peer({{127, _, _, _}, _Port}) -> true;
is_loopback_peer({{0, 0, 0, 0, 0, 0, 0, 1}, _Port}) -> true;
is_loopback_peer({{0, 0, 0, 0, 0, 16#ffff, G, _}, _Port}) when G bsr 8 =:= 127 -> true;
is_loopback_peer(_) -> false.

%% Run the route's optional `auth` hook (a `fun/1` or `{Module, Function}`)
%% against the request. Absent => allow.
check_auth(Req, Opts) ->
    case maps:get(auth, Opts, undefined) of
        undefined -> ok;
        Hook when is_function(Hook, 1) -> Hook(Req);
        {Mod, Fun} -> Mod:Fun(Req)
    end.

method_not_allowed(Opts) ->
    Allow =
        case sessions_enabled(Opts) of
            true -> ~"POST, GET, DELETE";
            false -> ~"POST"
        end,
    {405, [{~"allow", Allow}], <<>>}.

-doc """
The controller `loop` callback for the two SSE loops:

- the **GET channel** (`#{session := Pid}`) -- forwards server-initiated events
  from the session; on client disconnect it detaches from the session (which
  keeps the session alive) and stops.
- the **streaming POST** (`#{mcp_post_stream := true}`) -- pushes the running
  tool's `notifications/progress` as they arrive, then the final result, then
  stops; a client disconnect just stops the loop.

Both loops monitor their session (`session_mon`), so a session death of any
cause -- idle reap, `DELETE`, a crash, even one racing the loop's setup --
releases the connection instead of leaving it open forever.
""".
-spec handle_info(Info, Push, State) -> {ok, State} | {stop, State} when
    Info :: term(),
    Push :: arizona_controller:push_fun(),
    State :: #{session := pid(), _ => term()} | #{mcp_post_stream := true, _ => term()}.
%% Each message carries an already-framed (and so already encoded) event: this
%% process only pushes bytes. Encoding here would run outside every crash guard,
%% so a callback returning content `json:encode/1` rejects would kill the
%% connection instead of being answered. See `message_frame/1`.
handle_info({mcp_event, Frame}, Push, State) ->
    _ = Push(Frame),
    {ok, State};
handle_info({mcp_progress, Frame}, Push, State) ->
    _ = Push(Frame),
    {ok, State};
handle_info({mcp_result, Frame}, Push, State) ->
    _ = Push(Frame),
    {stop, State};
handle_info(mcp_cancelled, _Push, State) ->
    %% The session cancelled this streaming request (or died taking it along);
    %% close the stream, no result.
    {stop, State};
handle_info(mcp_session_closed, _Push, State) ->
    %% The session was torn down (DELETE / idle reap); the GET channel loop
    %% dies with it.
    {stop, State};
handle_info({'DOWN', Mon, process, _Pid, _Reason}, _Push, #{session_mon := Mon} = State) ->
    %% The monitored session died without a clean teardown signal (a crash, a
    %% kill skipping terminate/2, or a death racing this loop's setup). Nothing
    %% will ever feed this loop again -- stop it.
    {stop, State};
%% The streaming-POST disconnect is checked first: its state may also carry
%% `session`, which would otherwise match the GET-channel clause below.
handle_info({arizona_disconnect, _Reason}, _Push, #{mcp_post_stream := true} = State) ->
    cancel_stream(State),
    {stop, State};
handle_info({arizona_disconnect, _Reason}, _Push, #{session := SessionPid} = State) ->
    ok = arizona_mcp_session:detach_channel(SessionPid, self()),
    {stop, State};
handle_info(_Info, _Push, State) ->
    {ok, State}.

%% On client disconnect, stop the running streaming tool: kill the stateless
%% worker, or ask the session to cancel the request it tracks. Unlink first so
%% the kill does not ride the link back into this connection process, which is
%% mid-teardown and owes its server a clean return.
cancel_stream(#{worker := Worker}) ->
    true = unlink(Worker),
    true = exit(Worker, kill),
    ok;
cancel_stream(#{session := SessionPid, id := Id}) ->
    arizona_mcp_session:cancel(SessionPid, Id);
cancel_stream(_State) ->
    ok.

-doc """
Frame a JSON-RPC message (a progress notification or the final result) as a
single SSE `message` event. The streaming POST is request-scoped, so -- unlike
the resumable GET channel -- the events carry no id.

Called by whoever *produces* the object, never by the connection process that
pushes the frame. `json:encode/1` rejects a binary that is not valid UTF-8, and
a callback module can return one; encoding at the producer keeps that failure
inside the producer's crash guard, which answers `-32603`. Encoded in the
connection process it would instead kill the connection, and the client would
see the socket drop with no reply.
""".
-spec message_frame(Object) -> iodata() when
    Object :: map().
message_frame(Object) ->
    arizona_sse:event(~"message", iolist_to_binary(json:encode(Object))).

-doc """
Pure MCP method dispatch. Maps a decoded JSON-RPC request and the app's
`arizona_mcp` module to one of:

- `{reply, Object}` -- a JSON-RPC response object to encode and return,
- `notification` -- an accepted notification with no reply (HTTP 202),
- `{error, Object}` -- a JSON-RPC error object to encode and return.

Exported for unit testing; `handle/2` calls it inside a crash guard.
""".
-spec dispatch(Mod, Request, Ctx) -> {reply, map()} | notification | {error, map()} when
    Mod :: module(),
    Request :: arizona_jsonrpc:request(),
    Ctx :: map().
dispatch(Mod, #{method := Method, params := Params, id := Id}, Ctx) ->
    PageSize = maps:get(page_size, Ctx, ?DEFAULT_PAGE_SIZE),
    case Id of
        %% A JSON-RPC notification (no id) is accepted and never answered,
        %% whatever its method -- `notifications/initialized` included.
        undefined ->
            notification;
        _ when Method =:= ~"initialize" ->
            {ServerInfo, #{caps := Caps}} =
                open_session(Mod, Params, PageSize),
            {reply, arizona_jsonrpc:result(Id, initialize_result(ServerInfo, Caps, Params))};
        _ ->
            %% Stateless: a fresh per-request session sourced from `init/1`.
            %% Nothing outlives the request, so the threaded-back session is
            %% discarded -- the next request rebuilds from `init/1`.
            {_ServerInfo, Session} = open_session(Mod, #{}, PageSize),
            {Outcome, _Session1} = handle_method(Method, Params, Id, Session#{stateless => true}),
            Outcome
    end.

%% Build a session from the handler's `init/1`: the server identity plus the
%% state, negotiated capabilities, and list page size the methods run against.
%% The session map is what `arizona_mcp_session` holds for a stateful
%% (`Mcp-Session-Id`) connection; `dispatch/3` builds an ephemeral one per
%% request.
-spec open_session(Mod, InitParams, PageSize) -> {ServerInfo, Session} when
    Mod :: module(),
    InitParams :: arizona_mcp:init_params(),
    PageSize :: pos_integer(),
    ServerInfo :: arizona_mcp:server_info(),
    Session :: session().
open_session(Mod, InitParams, PageSize) ->
    {ok, ServerInfo, Caps, State} = Mod:init(InitParams),
    Session = #{
        mod => Mod,
        state => State,
        caps => Caps,
        page_size => PageSize,
        log_min_severity => arizona_mcp:level_severity(?DEFAULT_LOG_LEVEL)
    },
    {ServerInfo, Session}.

%% Build the `initialize` result: negotiated protocol version, advertised
%% capabilities, the server identity, and its instructions when it has some.
-spec initialize_result(ServerInfo, Caps, Params) -> map() when
    ServerInfo :: arizona_mcp:server_info(),
    Caps :: arizona_mcp:capabilities(),
    Params :: map().
initialize_result(ServerInfo, Caps, Params) ->
    maybe_put(~"instructions", instructions, ServerInfo, #{
        ~"protocolVersion" => negotiate_version(Params),
        ~"capabilities" => Caps,
        ~"serverInfo" => server_info_json(ServerInfo)
    }).

%% --------------------------------------------------------------------
%% Internal functions - transport
%% --------------------------------------------------------------------

handle_post(Req0, Opts) ->
    case arizona_req:body(Req0) of
        {ok, Body, Req} ->
            {decoded(arizona_jsonrpc:decode(Body), Req, Opts), Req};
        {error, Reason} ->
            {status(body_error_status(Reason)), Req0}
    end.

decoded({error, parse_error}, _Req, _Opts) ->
    json(arizona_jsonrpc:error(null, -32700, ~"Parse error"));
decoded({error, invalid_request}, _Req, _Opts) ->
    json(arizona_jsonrpc:error(null, -32600, ~"Invalid Request"));
decoded({ok, Request}, Req, Opts) ->
    serve_request(Request, Req, Opts).

%% The status a server answers a body it could not read with.
body_error_status(too_large) -> 413;
body_error_status(trailers_too_large) -> 431;
body_error_status(timeout) -> 408;
body_error_status(invalid) -> 400.

%% A `tools/call` carrying a `_meta.progressToken` streams its POST as SSE (the
%% progress notifications, then the result, then close) -- but only when the
%% client accepts `text/event-stream`, the Streamable HTTP precondition for an
%% SSE response. Everything else (and a token-bearing call from a client that
%% does not accept SSE) is a buffered JSON reply. The streaming decision owns the
%% response *shape*, so it is made here before the buffered dispatch.
serve_request(Request, Req, Opts) ->
    case streaming_progress(Request) of
        {stream, Call} ->
            case accepts_sse(Req) of
                true -> serve_streaming(Call, Req, Opts);
                false -> serve_buffered(Request, Req, Opts)
            end;
        none ->
            serve_buffered(Request, Req, Opts)
    end.

%% The client opts into a streamed response by listing `text/event-stream` in
%% its `Accept`. Absent it, the server must answer with a buffered body.
accepts_sse(Req) ->
    case header(~"accept", Req) of
        undefined -> false;
        Accept -> binary:match(Accept, ~"text/event-stream") =/= nomatch
    end.

%% Recognise a well-formed token-bearing `tools/call`. A missing/non-binary
%% name, non-object arguments or absent token falls through to the buffered path
%% (which produces the matching error); declared-ness is checked later, where the
%% handler module is in hand.
streaming_progress(#{method := ~"tools/call", id := Id, params := Params}) when
    Id =/= undefined
->
    case {Params, call_arguments(Params)} of
        {#{~"name" := Name, ~"_meta" := #{~"progressToken" := Token}}, {ok, Args}} when
            is_binary(Name)
        ->
            {stream, #{name => Name, args => Args, token => Token, id => Id}};
        _ ->
            none
    end;
streaming_progress(_Request) ->
    none.

serve_buffered(Request, Req, Opts) ->
    case sessions_enabled(Opts) of
        false -> reply_stateless(Request, Opts);
        true -> reply_session(Request, Req, Opts)
    end.

%% A present `Origin` must be in the allowlist; an absent one is allowed
%% (non-browser clients send no Origin, and the rebinding attack is
%% browser-only). An empty allowlist rejects every browser origin -- an
%% app opts its origins in explicitly.
check_origin(Req, Opts) ->
    case header(~"origin", Req) of
        undefined ->
            ok;
        Origin ->
            case lists:member(Origin, maps:get(origins, Opts, [])) of
                true -> ok;
                false -> forbidden
            end
    end.

%% Stateless mode: every request is self-contained -- dispatch against a fresh
%% per-request session, encode. No `Mcp-Session-Id`.
reply_stateless(Request, #{handler := Mod} = Opts) ->
    reply_dispatch(Mod, Request, page_size(Opts)).

%% The configured list page size, defaulting when the route does not set it. A
%% `page_size` of zero/negative would make the cursor never advance (an empty
%% page that always re-issues the same cursor -- an infinite client loop), so a
%% misconfigured route fails loudly (a `function_clause`) rather than looping.
page_size(Opts) ->
    valid_page_size(maps:get(page_size, Opts, ?DEFAULT_PAGE_SIZE)).

valid_page_size(N) when is_integer(N), N >= 1 ->
    N.

%% Session mode: `initialize` opens a session and returns its id; every
%% other request is routed to the session named by `Mcp-Session-Id`.
reply_session(#{method := Method, params := Params, id := Id} = Request, Req, Opts) ->
    case Id of
        undefined ->
            session_notification(Method, Params, Req, Opts),
            status(202);
        _ when Method =:= ~"initialize" ->
            session_initialize(Params, Id, Req, Opts);
        _ ->
            session_request(Request, Req, Opts)
    end.

%% A `notifications/cancelled {requestId}` cancels the in-flight streaming
%% request on the addressed session; any other notification is accepted with no
%% action. (Stateless mode has no session to route a cancel to.)
session_notification(~"notifications/cancelled", #{~"requestId" := RequestId}, Req, Opts) ->
    case header(~"mcp-session-id", Req) of
        undefined ->
            ok;
        SessionId ->
            case arizona_mcp_session_registry:lookup(SessionId, route_key(Req, Opts)) of
                {ok, Pid} -> arizona_mcp_session:cancel(Pid, RequestId);
                error -> ok
            end
    end;
session_notification(_Method, _Params, _Req, _Opts) ->
    ok.

%% The key a session is opened under and found by. The options carry the route's
%% handler and declared path (`arizona_route:controller/1`), so they are the route.
-spec route_key(Req, Opts) -> route_key() when
    Req :: arizona_req:request(),
    Opts :: route_opts().
route_key(Req, Opts) ->
    {Captured, _Req} = arizona_req:bindings(Req),
    {Opts, Captured}.

%% The configured buffered-request timeout.
request_timeout(Opts) ->
    maps:get(request_timeout_ms, Opts, ?DEFAULT_REQUEST_TIMEOUT_MS).

session_initialize(Params, Id, Req, Opts) ->
    case at_capacity(Opts) of
        true ->
            json(503, arizona_jsonrpc:error(Id, -32603, ~"Server at capacity"));
        false ->
            start_initialized_session(Params, Id, route_key(Req, Opts), Opts)
    end.

%% Reject a new session once this route is at its `max_sessions` cap, whatever
%% spelling of its URL and whatever `:param` values its sessions came by. The count
%% is read just before starting, so a burst of concurrent initializes can admit
%% a few over the cap -- fine for a soft limit.
at_capacity(Opts) ->
    case maps:get(max_sessions, Opts, infinity) of
        infinity ->
            false;
        Max ->
            arizona_mcp_session_registry:count(Opts) >= Max
    end.

start_initialized_session(Params, Id, RouteKey, #{handler := Mod} = Opts) ->
    SessionId = generate_session_id(),
    %% A crashing `init/1` is guarded the same way the stateless path guards
    %% dispatch: answer `-32603` rather than killing the connection.
    try
        %% The session id is handed to the handler so it can address its own
        %% session later via `arizona_mcp:notify/3`. An atom key can't collide
        %% with the client's binary-keyed JSON params.
        InitParams = Params#{mcp_session_id => SessionId},
        {ServerInfo, #{caps := Caps} = Session} = open_session(Mod, InitParams, page_size(Opts)),
        SessionOpts = #{
            ttl_ms => maps:get(session_ttl_ms, Opts, ?DEFAULT_TTL_MS),
            buffer_max => maps:get(session_buffer_max, Opts, ?DEFAULT_BUFFER_MAX),
            max_pending => maps:get(session_max_pending, Opts, ?DEFAULT_MAX_PENDING),
            keepalive_ms => maps:get(session_keepalive_ms, Opts, ?DEFAULT_KEEPALIVE_MS),
            route_key => RouteKey
        },
        {ok, _Pid} = arizona_mcp_sup:start_session(SessionId, Session, SessionOpts),
        Result = arizona_jsonrpc:result(Id, initialize_result(ServerInfo, Caps, Params)),
        {200, Headers, Body} = json(Result),
        {200, [{~"mcp-session-id", SessionId} | Headers], Body}
    catch
        Class:Reason:Stacktrace ->
            ok = log_crash("MCP initialize crashed", Class, Reason, Stacktrace),
            json(arizona_jsonrpc:error(Id, -32603, ~"Internal error"))
    end.

session_request(#{method := Method, params := Params, id := Id}, Req, Opts) ->
    case header(~"mcp-session-id", Req) of
        undefined ->
            json(arizona_jsonrpc:error(Id, -32600, ~"Missing Mcp-Session-Id"));
        SessionId ->
            with_session(
                SessionId,
                route_key(Req, Opts),
                fun(Pid) ->
                    {_Tag, Object} = arizona_mcp_session:dispatch(
                        Pid, Method, Params, Id, request_timeout(Opts)
                    ),
                    safe_json(Object, Id)
                end,
                fun() -> unknown_session(Id) end
            )
    end.

%% The 404 a session-scoped request gets when its `Mcp-Session-Id` names no live
%% session of this route -- the client should re-initialize.
unknown_session(Id) ->
    json(404, arizona_jsonrpc:error(Id, -32600, ~"Unknown or expired session")).

handle_delete(Req, Opts) ->
    case header(~"mcp-session-id", Req) of
        undefined ->
            status(400);
        SessionId ->
            with_session(
                SessionId,
                route_key(Req, Opts),
                fun(Pid) ->
                    ok = arizona_mcp_session:stop(Pid),
                    status(204)
                end,
                fun() -> status(404) end
            )
    end.

%% GET opens the server-to-client SSE channel: attach this loop process to
%% the named session, then stream events from it.
handle_get(Req, Opts) ->
    case header(~"mcp-session-id", Req) of
        undefined ->
            status(400);
        SessionId ->
            with_session(
                SessionId,
                route_key(Req, Opts),
                fun(Pid) -> attach_or_reject(Pid, header(~"last-event-id", Req)) end,
                fun() -> status(404) end
            )
    end.

%% Resolve a session id of the route `RouteKey` and call into it. A session another
%% route opened is not found: its own route's gate guards it. The registry lookup and the
%% subsequent gen_server call are not atomic, so a session that dies in the
%% gap surfaces as a `noproc`/`normal` exit -- treat that, like an unknown id,
%% as not-found rather than crashing the connection.
with_session(SessionId, RouteKey, Found, NotFound) ->
    case arizona_mcp_session_registry:lookup(SessionId, RouteKey) of
        {ok, Pid} ->
            try
                Found(Pid)
            catch
                exit:{noproc, _} -> NotFound();
                exit:{normal, _} -> NotFound()
            end;
        error ->
            NotFound()
    end.

%% Become the session's SSE channel (replaying any events newer than
%% `Last-Event-ID`), or `409` if one is already attached -- the spec allows a
%% single server-to-client stream per session.
attach_or_reject(Pid, LastEventId) ->
    case arizona_mcp_session:attach_channel(Pid, self(), LastEventId) of
        ok ->
            %% Monitor the session so its death of any cause releases this
            %% channel loop (the clean teardown also sends mcp_session_closed).
            Mon = erlang:monitor(process, Pid),
            {loop, 200, sse_headers(), #{session => Pid, session_mon => Mon}};
        {error, already_attached} ->
            status(409)
    end.

sse_headers() ->
    [
        {~"content-type", ~"text/event-stream"},
        {~"cache-control", ~"no-cache"}
    ].

%% Stream a token-bearing `tools/call` over its POST as SSE. The tool runs off
%% this connection process (a worker in stateless mode, the session process in
%% session mode); it relays `notifications/progress` and the final result back
%% as messages, which the loop's `handle_info/3` pushes -- progress events
%% first, then the result, then stop.
serve_streaming(#{name := Name, args := Args, token := Token, id := Id} = Call, Req, Opts) ->
    ConnPid = self(),
    case sessions_enabled(Opts) of
        false ->
            #{handler := Mod} = Opts,
            %% Stateless: a fresh per-request session; the worker frees the loop
            %% to push, and any state it mutates is per-request and discarded.
            %% page_size is irrelevant to a tools/call -- the default suffices.
            %% A crashing `init/1` is guarded like every sibling path (the
            %% buffered stateless leg via reply_dispatch's guard, the session
            %% initialize via its own try/catch): answer `-32603` rather than
            %% dropping the socket.
            try open_session(Mod, #{}, ?DEFAULT_PAGE_SIZE) of
                {_ServerInfo, Session} ->
                    Ctx = #{token => Token, to => ConnPid, session => undefined},
                    %% Linked, so the worker dies with the connection it serves:
                    %% the clean disconnect below kills it explicitly, but a conn
                    %% that dies without running that path (the
                    %% `exit(Pid, shutdown)` a listener drain sends, a conn
                    %% crash) has no other reaper -- a stateless worker has no
                    %% session, no monitor, and no TTL, so a blocking tool would
                    %% otherwise run for the life of the node.
                    Worker = spawn_link(fun() ->
                        Frame = run_streaming_tool(Session, Name, Args, Id, Ctx),
                        ConnPid ! {mcp_result, Frame}
                    end),
                    %% Track the worker so a client disconnect kills it.
                    stream_loop(#{mcp_post_stream => true, worker => Worker})
            catch
                Class:Reason:Stacktrace ->
                    ok = log_crash("MCP streaming init crashed", Class, Reason, Stacktrace),
                    json(arizona_jsonrpc:error(Id, -32603, ~"Internal error"))
            end;
        true ->
            case header(~"mcp-session-id", Req) of
                undefined ->
                    json(arizona_jsonrpc:error(Id, -32600, ~"Missing Mcp-Session-Id"));
                SessionId ->
                    with_session(
                        SessionId,
                        route_key(Req, Opts),
                        fun(Pid) -> stream_on_session(Pid, Call, ConnPid) end,
                        fun() -> unknown_session(Id) end
                    )
            end
    end.

stream_on_session(Pid, #{name := Name, args := Args, token := Token, id := Id}, ConnPid) ->
    case arizona_mcp_session:start_streaming_tool(Pid, Name, Args, Id, Token, ConnPid) of
        ok ->
            %% Track the session + request id so a disconnect cancels it (a
            %% `notifications/cancelled` arrives on its own POST instead). The
            %% monitor releases the loop when the session dies, at once when it
            %% already has.
            Mon = erlang:monitor(process, Pid),
            stream_loop(#{mcp_post_stream => true, session => Pid, id => Id, session_mon => Mon});
        {error, Object} ->
            json(Object)
    end.

%% The streaming-POST loop: a request-scoped stream (no resumability), tagged so
%% `handle_info/3` distinguishes it from the GET channel. The state also carries
%% what to cancel on disconnect.
stream_loop(LoopState) ->
    {loop, 200, sse_headers(), LoopState}.

-doc """
Run a streaming `tools/call` against a snapshot of `Session`, relaying any
`notifications/progress` via `Ctx` and returning the result's frame for the
caller to send as `{mcp_result, Frame}`. Threads no state back -- streaming
runs on a snapshot, and only the serialized buffered queue mutates session
state. Shared by the stateless worker and the session process; exported for the
latter's cross-module call.
""".
-spec run_streaming_tool(Session, Name, Args, Id, Ctx) -> Frame when
    Session :: session(),
    Name :: binary(),
    Args :: map(),
    Id :: arizona_jsonrpc:id(),
    Ctx :: arizona_mcp:progress_ctx(),
    Frame :: iodata().
run_streaming_tool(Session, Name, Args, Id, Ctx) ->
    %% Guard the whole run -- the `tools/1` read and the result's encoding
    %% included: a crash must answer -32603 rather than leave the POST loop
    %% hanging, and a tool whose content `json:encode/1` rejects must fail here
    %% rather than in the connection process pushing the frame. The tool's
    %% returned state is discarded (snapshot semantics).
    try
        {Object, _NewState} = run_tool(Session, Name, Args, Id, Ctx),
        message_frame(Object)
    catch
        Class:Reason:Stacktrace ->
            ok = log_crash("MCP streaming tool crashed", Class, Reason, Stacktrace),
            message_frame(arizona_jsonrpc:error(Id, -32603, ~"Internal error"))
    end.

%% Internal: every crash the MCP modules answer is logged here, the arguments a client
%% sent left out (`arizona_error:loggable/2`).
-doc false.
-spec log_crash(What, Class, Reason, Stacktrace) -> ok when
    What :: unicode:chardata(),
    Class :: error | exit | throw,
    Reason :: term(),
    Stacktrace :: erlang:stacktrace().
log_crash(What, Class, Reason0, Stacktrace0) ->
    {Reason, Stacktrace} = arizona_error:loggable(Reason0, Stacktrace0),
    logger:error("~ts: ~ts:~tp~n~tp", [What, Class, Reason, Stacktrace]).

%% Validate the tool name, run it, and shape the outcome into a
%% `{ResultObject, NewState}` pair (the streaming caller keeps only the result
%% -- it runs on a snapshot). Unknown name -> a -32602 result.
run_tool(#{mod := Mod, state := State}, Name, Args, Id, Ctx) ->
    case lists:member(Name, [N || #{name := N} <- Mod:tools(State)]) of
        false ->
            {arizona_jsonrpc:error(Id, -32602, <<"Unknown tool: ", Name/binary>>), State};
        true ->
            stream_tool_outcome(Mod:handle_tool(Name, Args, Ctx, State), Id)
    end.

stream_tool_outcome({reply, Result, NewState}, Id) ->
    {arizona_jsonrpc:result(Id, tool_content(Result, false)), NewState};
stream_tool_outcome({error, ToolError, NewState}, Id) ->
    {arizona_jsonrpc:result(Id, tool_content(ToolError, true)), NewState}.

%% A URL-safe, unguessable session id: 128 bits of CSPRNG output as hex.
generate_session_id() ->
    binary:encode_hex(crypto:strong_rand_bytes(16), lowercase).

reply_dispatch(Mod, Request, PageSize) ->
    try dispatch(Mod, Request, #{page_size => PageSize}) of
        {reply, Object} -> safe_json(Object, reply_id(Request));
        {error, Object} -> safe_json(Object, reply_id(Request));
        notification -> status(202)
    catch
        Class:Reason:Stacktrace ->
            ok = log_crash("MCP dispatch crashed", Class, Reason, Stacktrace),
            json(arizona_jsonrpc:error(reply_id(Request), -32603, ~"Internal error"))
    end.

%% A crash mid-dispatch still owes the request a reply; a notification has
%% no id, so answer with the JSON-RPC `null` id.
reply_id(#{id := undefined}) -> null;
reply_id(#{id := Id}) -> Id.

%% JSON-RPC responses -- including error objects -- ride HTTP 200; the
%% fault is carried in the JSON-RPC envelope, not the HTTP status.
json(Object) ->
    json(200, Object).

json(Status, Object) ->
    {Status, [{~"content-type", ~"application/json"}], json:encode(Object)}.

status(Status) ->
    {Status, [], <<>>}.

%% A request header, from the map `handle/2` parsed (lowercase names).
header(Name, Req) ->
    {Headers, _Req} = arizona_req:headers(Req),
    maps:get(Name, Headers, undefined).

%% `json/1` encodes eagerly, and `json:encode/1` rejects a binary
%% that is not valid UTF-8 -- which a callback module can return. Both buffered
%% reply sites encode outside any guard (in `reply_dispatch/3`'s `of` body, and
%% after the session's own guarded dispatch has returned), so a bad object would
%% crash the connection with no reply. Answer -32603 instead, the same outcome a
%% crashing callback already gets.
safe_json(Object, Id) ->
    try
        json(Object)
    catch
        Class:Reason:Stacktrace ->
            ok = log_crash("MCP response encode failed", Class, Reason, Stacktrace),
            json(arizona_jsonrpc:error(Id, -32603, ~"Internal error"))
    end.

%% --------------------------------------------------------------------
%% Internal functions - MCP methods
%% --------------------------------------------------------------------

-doc """
Run one non-initialize MCP method against a session, returning the JSON-RPC
outcome paired with the (possibly updated) session. `arizona_mcp_session`
calls this with its held session and stores the returned session back, so a
stateful callback's new state (`handle_tool` / `read_resource` /
`get_prompt`) carries into the session's later requests; `dispatch/3`
(stateless) discards the returned session. Methods that run no stateful
callback (`ping`, the `*/list` reads, an unknown or capability-gated-off
method) return the session unchanged.
""".
-spec handle_method(Method, Params, Id, Session) -> {Outcome, Session} when
    Method :: binary(),
    Params :: map(),
    Id :: arizona_jsonrpc:id(),
    Session :: session(),
    Outcome :: {reply, map()} | {error, map()}.
handle_method(~"ping", _Params, Id, Session) ->
    {{reply, arizona_jsonrpc:result(Id, #{})}, Session};
handle_method(~"tools/list", Params, Id, #{mod := Mod, state := State} = Session) ->
    list_reply(Mod:tools(State), fun tool_json/1, ~"tools", Params, Id, Session);
handle_method(~"tools/call", Params, Id, Session) ->
    call_tool(Params, Id, Session);
handle_method(~"resources/list", Params, Id, Session) ->
    capability(resources, Id, Session, fun(#{mod := Mod, state := State} = S) ->
        list_reply(Mod:resources(State), fun resource_json/1, ~"resources", Params, Id, S)
    end);
handle_method(~"resources/read", Params, Id, Session) ->
    capability(resources, Id, Session, fun(S) -> read_resource(Params, Id, S) end);
handle_method(~"resources/templates/list", Params, Id, Session) ->
    capability(resources, Id, Session, fun(#{mod := Mod, state := State} = S) ->
        Templates = resource_templates(Mod, State),
        list_reply(Templates, fun resource_template_json/1, ~"resourceTemplates", Params, Id, S)
    end);
handle_method(~"resources/subscribe", Params, Id, Session) ->
    capability(resources, Id, Session, fun(S) -> subscribe_resource(Params, Id, S) end);
handle_method(~"resources/unsubscribe", Params, Id, Session) ->
    capability(resources, Id, Session, fun(S) -> unsubscribe_resource(Params, Id, S) end);
handle_method(~"prompts/list", Params, Id, Session) ->
    capability(prompts, Id, Session, fun(#{mod := Mod, state := State} = S) ->
        list_reply(Mod:prompts(State), fun prompt_json/1, ~"prompts", Params, Id, S)
    end);
handle_method(~"prompts/get", Params, Id, Session) ->
    capability(prompts, Id, Session, fun(S) -> get_prompt(Params, Id, S) end);
handle_method(~"logging/setLevel", Params, Id, Session) ->
    capability(logging, Id, Session, fun(S) -> set_level(Params, Id, S) end);
handle_method(~"completion/complete", Params, Id, Session) ->
    capability(completions, Id, Session, fun(S) -> complete(Params, Id, S) end);
handle_method(_Method, _Params, Id, Session) ->
    method_not_found(Id, Session).

%% Paginate a full list by the request's opaque `cursor`, map the page to wire
%% JSON under `Key`, and add `nextCursor` when more remain. A malformed cursor
%% is a -32602. The app's list callback is unchanged -- it returns the full
%% list and the transport owns the slicing.
list_reply(Full, ItemFun, Key, Params, Id, #{page_size := PageSize} = Session) ->
    case paginate(Full, Params, PageSize) of
        {ok, Page, Next} ->
            Items = [ItemFun(Item) || Item <- Page],
            Result = maybe_next_cursor(Next, #{Key => Items}),
            {{reply, arizona_jsonrpc:result(Id, Result)}, Session};
        error ->
            {{error, arizona_jsonrpc:error(Id, -32602, ~"Invalid cursor")}, Session}
    end.

%% Slice `Full` at the cursor's offset for `PageSize` items, returning the page
%% and the next cursor (`undefined` once exhausted). A bad cursor -> `error`. An
%% offset past the end (a stale or tampered cursor) yields an empty final page
%% rather than crashing `lists:sublist/3`.
paginate(Full, Params, PageSize) ->
    case cursor_offset(Params) of
        {ok, Offset} ->
            Len = length(Full),
            Page =
                case Offset < Len of
                    true -> lists:sublist(Full, Offset + 1, PageSize);
                    false -> []
                end,
            Next =
                case Offset + PageSize < Len of
                    true -> encode_cursor(Offset + PageSize);
                    false -> undefined
                end,
            {ok, Page, Next};
        error ->
            error
    end.

%% Absent cursor -> page from the start; present -> decode it (a non-binary or
%% malformed cursor is rejected).
cursor_offset(#{~"cursor" := Cursor}) when is_binary(Cursor) ->
    decode_cursor(Cursor);
cursor_offset(#{~"cursor" := _}) ->
    error;
cursor_offset(_Params) ->
    {ok, 0}.

maybe_next_cursor(undefined, Result) -> Result;
maybe_next_cursor(Next, Result) -> Result#{~"nextCursor" => Next}.

%% Cursors are opaque to the client: a base64 of the integer offset.
encode_cursor(Offset) ->
    base64:encode(integer_to_binary(Offset)).

decode_cursor(Cursor) ->
    try binary_to_integer(base64:decode(Cursor)) of
        Offset when Offset >= 0 -> {ok, Offset};
        _ -> error
    catch
        _:_ -> error
    end.

%% An optional capability (resources/prompts) is served only when the server
%% advertised it at initialize; otherwise the method does not exist. The gated
%% path runs no callback, so it returns the session unchanged.
capability(Capability, Id, #{caps := Caps} = Session, Fun) ->
    case Caps of
        #{Capability := _} -> Fun(Session);
        _ -> method_not_found(Id, Session)
    end.

%% The shared "method not found" outcome: an unknown method, or a method
%% gated behind an unadvertised capability. No callback ran, so the session
%% threads back unchanged.
method_not_found(Id, Session) ->
    {{error, arizona_jsonrpc:error(Id, -32601, ~"Method not found")}, Session}.

%% Resolve a required string param against the list of declared names, then
%% dispatch, threading the session through. Only the `Found` branch can mutate
%% state -- a missing param (`Missing`, a `-32602` producer) or an undeclared
%% value (`NotFound`) ran no callback, so they pair their error with the
%% unchanged `Session`. Shared by tools/call, resources/read, prompts/get.
with_member(Params, Key, Declared, Session, Missing, NotFound, Found) ->
    case Params of
        #{Key := Value} when is_binary(Value) ->
            case lists:member(Value, Declared) of
                true -> Found(Value);
                false -> {{error, NotFound(Value)}, Session}
            end;
        _ ->
            {{error, Missing()}, Session}
    end.

call_tool(Params, Id, #{mod := Mod, state := State} = Session) ->
    with_member(
        Params,
        ~"name",
        [N || #{name := N} <- Mod:tools(State)],
        Session,
        fun() -> arizona_jsonrpc:error(Id, -32602, ~"Invalid params: missing tool name") end,
        fun(Name) -> arizona_jsonrpc:error(Id, -32602, <<"Unknown tool: ", Name/binary>>) end,
        fun(Name) ->
            case call_arguments(Params) of
                {ok, Args} ->
                    tool_reply(Mod:handle_tool(Name, Args, inert_ctx(Session), State), Id, Session);
                error ->
                    {{error, invalid_arguments(Id)}, Session}
            end
        end
    ).

%% `arguments` is an optional JSON object; `handle_tool/4` and `get_prompt/3`
%% are promised a map, so any other value is the client's error (-32602) rather
%% than a crash inside the callback (an opaque -32603). A null is absent, as a
%% null `id` is (`arizona_jsonrpc`).
call_arguments(#{~"arguments" := Args}) when is_map(Args) ->
    {ok, Args};
call_arguments(#{~"arguments" := null}) ->
    {ok, #{}};
call_arguments(#{~"arguments" := _NotAnObject}) ->
    error;
call_arguments(#{}) ->
    {ok, #{}}.

invalid_arguments(Id) ->
    arizona_jsonrpc:error(Id, -32602, ~"Invalid params: arguments must be an object").

%% The progress context for a buffered (non-streaming) `tools/call`: inert, so
%% `arizona_mcp:progress/2,3` is a no-op. Streaming calls build a live context
%% in `serve_streaming/3` instead.
inert_ctx(Session) ->
    #{token => undefined, to => undefined, session => maps:get(pid, Session, undefined)}.

read_resource(Params, Id, #{mod := Mod, state := State} = Session) ->
    with_member(
        Params,
        ~"uri",
        [U || #{uri := U} <- Mod:resources(State)],
        Session,
        fun() -> arizona_jsonrpc:error(Id, -32602, ~"Invalid params: missing resource uri") end,
        fun(Uri) -> arizona_jsonrpc:error(Id, -32002, <<"Resource not found: ", Uri/binary>>) end,
        fun(Uri) -> resource_contents(Mod:read_resource(Uri, State), Uri, Id, Session) end
    ).

%% The optional `resource_templates/1` callback; absent means no parameterized
%% resources, so the transport advertises an empty template list.
resource_templates(Mod, State) ->
    case erlang:function_exported(Mod, resource_templates, 1) of
        true -> Mod:resource_templates(State);
        false -> []
    end.

%% `resources/subscribe` / `unsubscribe` join/leave the per-uri pubsub channel as
%% the calling process -- the session process in session mode, so the
%% subscription persists and `arizona_mcp:resource_updated/1` broadcasts reach it
%% (forwarded as `notifications/resources/updated`). Stateless mode has no SSE
%% channel to deliver on, so it accepts the subscription and joins nothing, as a
%% push to a session without a channel is dropped. Joining there would subscribe
%% the connection process, which a keep-alive connection keeps alive for every
%% later request: a membership no request ever leaves, collecting updates in a
%% mailbox nothing reads. Both answer the MCP empty result.
subscribe_resource(Params, Id, #{stateless := true} = Session) ->
    resource_subscription(Params, Id, Session, fun no_subscription/1);
subscribe_resource(Params, Id, Session) ->
    resource_subscription(Params, Id, Session, fun join_resource/1).

unsubscribe_resource(Params, Id, #{stateless := true} = Session) ->
    resource_subscription(Params, Id, Session, fun no_subscription/1);
unsubscribe_resource(Params, Id, Session) ->
    resource_subscription(Params, Id, Session, fun leave_resource/1).

no_subscription(_Channel) ->
    ok.

resource_subscription(#{~"uri" := Uri}, Id, Session, Fun) when is_binary(Uri) ->
    ok = Fun({mcp_resource, Uri}),
    {{reply, arizona_jsonrpc:result(Id, #{})}, Session};
resource_subscription(_Params, Id, Session, _Fun) ->
    {{error, arizona_jsonrpc:error(Id, -32602, ~"Invalid params: missing resource uri")}, Session}.

join_resource(Channel) ->
    case arizona_pubsub:subscribe(Channel, self()) of
        ok -> ok;
        {error, already_joined} -> ok
    end.

leave_resource(Channel) ->
    case arizona_pubsub:unsubscribe(Channel, self()) of
        ok -> ok;
        {error, not_joined} -> ok
    end.

get_prompt(Params, Id, #{mod := Mod, state := State} = Session) ->
    with_member(
        Params,
        ~"name",
        [N || #{name := N} <- Mod:prompts(State)],
        Session,
        fun() -> arizona_jsonrpc:error(Id, -32602, ~"Invalid params: missing prompt name") end,
        fun(Name) -> arizona_jsonrpc:error(Id, -32602, <<"Unknown prompt: ", Name/binary>>) end,
        fun(Name) ->
            case call_arguments(Params) of
                {ok, Args} -> prompt_messages(Mod:get_prompt(Name, Args, State), Id, Session);
                error -> {{error, invalid_arguments(Id)}, Session}
            end
        end
    ).

%% `logging/setLevel` stores the client's minimum severity in the session, so a
%% later `log/3` below it is dropped. A bad or missing level is a -32602.
set_level(#{~"level" := LevelBin}, Id, Session) when is_binary(LevelBin) ->
    case arizona_mcp:parse_level(LevelBin) of
        {ok, Level} ->
            Session1 = Session#{log_min_severity := arizona_mcp:level_severity(Level)},
            {{reply, arizona_jsonrpc:result(Id, #{})}, Session1};
        error ->
            {
                {error,
                    arizona_jsonrpc:error(Id, -32602, <<"Invalid log level: ", LevelBin/binary>>)},
                Session
            }
    end;
set_level(_Params, Id, Session) ->
    {{error, arizona_jsonrpc:error(Id, -32602, ~"Invalid params: missing level")}, Session}.

%% `completion/complete` decodes the ref + argument, runs the app's `complete/3`,
%% caps the values at the MCP limit of 100, and reports `hasMore`. A malformed
%% ref or argument is a -32602.
complete(#{~"ref" := Ref, ~"argument" := Arg}, Id, #{mod := Mod, state := State} = Session) ->
    case {decode_ref(Ref), decode_arg(Arg)} of
        {{ok, DecRef}, {ok, DecArg}} ->
            {reply, Values, NewState} = Mod:complete(DecRef, DecArg, State),
            Result = completion_result(Values),
            {{reply, arizona_jsonrpc:result(Id, Result)}, Session#{state := NewState}};
        _ ->
            {
                {error, arizona_jsonrpc:error(Id, -32602, ~"Invalid completion ref or argument")},
                Session
            }
    end;
complete(_Params, Id, Session) ->
    {
        {error, arizona_jsonrpc:error(Id, -32602, ~"Invalid params: missing ref or argument")},
        Session
    }.

decode_ref(#{~"type" := ~"ref/prompt", ~"name" := Name}) when is_binary(Name) ->
    {ok, {prompt, Name}};
decode_ref(#{~"type" := ~"ref/resource", ~"uri" := Uri}) when is_binary(Uri) ->
    {ok, {resource, Uri}};
decode_ref(_Ref) ->
    error.

decode_arg(#{~"name" := Name, ~"value" := Value}) when is_binary(Name), is_binary(Value) ->
    {ok, {Name, Value}};
decode_arg(_Arg) ->
    error.

completion_result(Values) ->
    Capped = lists:sublist(Values, 100),
    #{~"completion" => #{~"values" => Capped, ~"hasMore" => length(Values) > 100}}.

%% The callback ran -- thread its returned state back into the session whether
%% it succeeded or failed in-band, since a failed-but-ran tool may have
%% legitimately mutated state. Both kinds become a `tools/call` result; the
%% MCP `isError` flag inside distinguishes them.
tool_reply({reply, Result, NewState}, Id, Session) ->
    reply_with_state(tool_content(Result, false), Id, Session, NewState);
tool_reply({error, ToolError, NewState}, Id, Session) ->
    reply_with_state(tool_content(ToolError, true), Id, Session, NewState).

%% Wrap a result object as a `{reply, _}` outcome paired with the session
%% carrying the callback's returned state.
reply_with_state(ResultObject, Id, Session, NewState) ->
    {{reply, arizona_jsonrpc:result(Id, ResultObject)}, Session#{state := NewState}}.

%% --------------------------------------------------------------------
%% Internal functions - wire shaping
%% --------------------------------------------------------------------

negotiate_version(#{~"protocolVersion" := Version}) when is_binary(Version) ->
    case lists:member(Version, ?SUPPORTED_VERSIONS) of
        true -> Version;
        false -> ?PREFERRED_VERSION
    end;
negotiate_version(_) ->
    ?PREFERRED_VERSION.

%% Copy an optional key from a source map onto the wire map under its wire
%% name, or leave the wire map unchanged when the source key is absent.
maybe_put(WireKey, SourceKey, Source, Map) ->
    case Source of
        #{SourceKey := Value} -> Map#{WireKey => Value};
        _ -> Map
    end.

server_info_json(#{name := Name, version := Version} = ServerInfo) ->
    Base = #{~"name" => Name, ~"version" => Version},
    maybe_put(~"title", title, ServerInfo, Base).

tool_json(#{name := Name, description := Description, input_schema := Schema} = Tool) ->
    Base = #{~"name" => Name, ~"description" => Description, ~"inputSchema" => Schema},
    maybe_put(~"title", title, Tool, Base).

%% A bare binary is one text content block. A map provides its own content
%% blocks (encoded verbatim) and may carry structured content. Either way
%% the MCP `isError` flag distinguishes success from an in-band tool error.
tool_content(Bin, IsError) when is_binary(Bin) ->
    #{~"content" => [#{~"type" => ~"text", ~"text" => Bin}], ~"isError" => IsError};
tool_content(#{content := Content} = Result, IsError) ->
    Base = #{~"content" => Content, ~"isError" => IsError},
    maybe_put(~"structuredContent", structured_content, Result, Base).

resource_json(#{uri := Uri, name := Name} = Resource) ->
    Base = #{~"uri" => Uri, ~"name" => Name},
    WithDescription = maybe_put(~"description", description, Resource, Base),
    maybe_put(~"mimeType", mime_type, Resource, WithDescription).

resource_template_json(#{uri_template := UriTemplate, name := Name} = Template) ->
    Base = #{~"uriTemplate" => UriTemplate, ~"name" => Name},
    WithDescription = maybe_put(~"description", description, Template, Base),
    maybe_put(~"mimeType", mime_type, Template, WithDescription).

%% A bare binary becomes one text entry keyed by the requested uri; a map
%% supplies its content entries verbatim. An `{error, _}` is a -32002. Either
%% way the callback ran, so its returned state threads back into the session.
resource_contents({reply, Text, NewState}, Uri, Id, Session) when is_binary(Text) ->
    Contents = [#{~"uri" => Uri, ~"text" => Text}],
    reply_with_state(#{~"contents" => Contents}, Id, Session, NewState);
resource_contents({reply, #{contents := Contents}, NewState}, _Uri, Id, Session) ->
    reply_with_state(#{~"contents" => Contents}, Id, Session, NewState);
resource_contents({error, Message, NewState}, _Uri, Id, Session) when is_binary(Message) ->
    {{error, arizona_jsonrpc:error(Id, -32002, Message)}, Session#{state := NewState}}.

prompt_json(#{name := Name} = Prompt) ->
    Base = #{~"name" => Name},
    WithDescription = maybe_put(~"description", description, Prompt, Base),
    maybe_put(~"arguments", arguments, Prompt, WithDescription).

prompt_messages({reply, #{messages := Messages} = Result, NewState}, Id, Session) ->
    Base = #{~"messages" => Messages},
    Object = maybe_put(~"description", description, Result, Base),
    reply_with_state(Object, Id, Session, NewState);
prompt_messages({error, Message, NewState}, Id, Session) when is_binary(Message) ->
    {{error, arizona_jsonrpc:error(Id, -32602, Message)}, Session#{state := NewState}}.
