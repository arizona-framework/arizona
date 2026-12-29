-module(arizona_mcp_session).
-moduledoc """
A per-session process for a stateful (`Mcp-Session-Id`) MCP connection.

Started by `arizona_mcp_sup` when an `initialize` request opens a session,
and **not** linked to the connection process that created it -- it is owned
by the supervisor so it outlives any single HTTP request, which is the
point of an MCP session. It holds the session record `arizona_mcp_handler` builds at initialize (the
handler module, its state, and the negotiated capabilities) and serves its
requests one at a time in a worker, so app code never blocks the session
process and a session's requests never race on its state.

The session registers itself in `arizona_mcp_session_registry` on start and
removes itself on terminate. An idle timer tears the session down after a
configurable quiet period, so an abandoned session (a client that never
sends `DELETE`) does not leak; every served request resets it.
""".

-behaviour(gen_server).

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([start_link/3]).
-export([dispatch/4]).
-export([dispatch/5]).
-export([start_streaming_tool/6]).
-export([cancel/2]).
-export([attach_channel/3]).
-export([detach_channel/2]).
-export([notify/3]).
-export([log/4]).
-export([stop/1]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% Referenced only by `arizona_mcp_sup`'s child spec (an MFA tuple, not a call).
-ignore_xref([start_link/3]).

%% A test-only convenience wrapper (the release dispatches via `dispatch/5`).
-ignore_xref([dispatch/4]).

%% --------------------------------------------------------------------
%% gen_server callback exports
%% --------------------------------------------------------------------

-export([init/1]).
-export([handle_call/3]).
-export([handle_cast/2]).
-export([handle_info/2]).
-export([terminate/2]).
-export([format_status/1]).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

-record(state, {
    id :: binary(),
    session :: arizona_mcp_handler:session(),
    ttl_ms :: pos_integer(),
    ttl_timer :: reference() | undefined,
    %% The attached server-to-client SSE channel (a controller `loop` process),
    %% monitored so a racing conn death still detaches.
    channel :: pid() | undefined,
    channel_mon :: reference() | undefined,
    %% Pubsub channels subscribed for server-initiated notifications.
    channels :: [arizona_mcp:channel()],
    %% Resumability: a monotonic event id (never resets) and a bounded buffer
    %% of recent framed events, replayed past a client's Last-Event-ID.
    next_event_id :: pos_integer(),
    buffer :: queue:queue({pos_integer(), iodata()}),
    buffer_len :: non_neg_integer(),
    buffer_max :: pos_integer(),
    %% In-flight streaming `tools/call` workers, by their request id, so a
    %% `notifications/cancelled` (or a client disconnect) can kill one.
    streams :: #{arizona_jsonrpc:id() => stream()},
    %% Buffered (non-streaming) dispatch runs in a worker so the session process
    %% never blocks on app code. One worker at a time keeps the state threading
    %% serialized; the rest wait their turn in `dispatch_q`.
    dispatch_active :: active_dispatch() | undefined,
    dispatch_q :: queue:queue(pending_dispatch()),
    %% Cap on queued (not-yet-running) buffered requests, and, counted apart, on
    %% `streams`; a request arriving at the cap is rejected.
    max_pending :: pos_integer(),
    %% Periodic SSE keep-alive comment over an attached channel, so idle proxies
    %% don't close the stream. `infinity` disables it.
    keepalive_ms :: pos_integer() | infinity,
    keepalive_timer :: reference() | undefined
}).

-type state() :: #state{}.
-type session_opts() :: #{
    ttl_ms := pos_integer(),
    buffer_max := pos_integer(),
    max_pending := pos_integer(),
    keepalive_ms := pos_integer() | infinity,
    %% The route the session belongs to: it is found through no other one, and
    %% counts toward that route's session cap.
    route_key := arizona_mcp_handler:route_key()
}.
%% A running streaming call: its worker and the POST loop it feeds, each with its
%% monitor.
-type stream() :: {
    Worker :: pid(), WorkerMon :: reference(), Conn :: pid(), ConnMon :: reference()
}.
%% A queued buffered request awaiting its turn: the caller to reply to, its
%% request id, and the method/params to run.
-type pending_dispatch() :: {gen_server:from(), arizona_jsonrpc:id(), binary(), map()}.
%% The running buffered worker: its pid, monitor, caller to reply, request id.
-type active_dispatch() :: {pid(), reference(), gen_server:from(), arizona_jsonrpc:id()}.

-export_type([session_opts/0]).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Start a session process holding `Session`, registered under `SessionId`.
`SessionOpts` carries the idle `ttl_ms` and the resumability `buffer_max`.
Called by `arizona_mcp_sup:start_session/3`.
""".
-spec start_link(SessionId, Session, SessionOpts) -> gen_server:start_ret() when
    SessionId :: binary(),
    Session :: arizona_mcp_handler:session(),
    SessionOpts :: session_opts().
start_link(SessionId, Session, SessionOpts) ->
    gen_server:start_link(?MODULE, {SessionId, Session, SessionOpts}, []).

-doc """
Run one non-initialize MCP method against the session, returning the
JSON-RPC outcome (`{reply, Object}` | `{error, Object}`). The method runs
in a worker (replied to asynchronously), so a slow tool never blocks the
session process; requests are still served one at a time, so they never
race on the session's state. Resets the idle timer. A request whose `Id` is
that of one still in flight is refused with a -32600.
""".
-spec dispatch(Pid, Method, Params, Id) -> {reply, map()} | {error, map()} when
    Pid :: pid(),
    Method :: binary(),
    Params :: map(),
    Id :: arizona_jsonrpc:id().
dispatch(Pid, Method, Params, Id) ->
    dispatch(Pid, Method, Params, Id, infinity).

-spec dispatch(Pid, Method, Params, Id, Timeout) -> {reply, map()} | {error, map()} when
    Pid :: pid(),
    Method :: binary(),
    Params :: map(),
    Id :: arizona_jsonrpc:id(),
    Timeout :: timeout().
dispatch(Pid, Method, Params, Id, Timeout) ->
    %% Bounded by the route's `request_timeout_ms`: a buffered tool that runs
    %% past it frees the client with a -32603 (the session stays responsive and
    %% keeps running the call in its worker). A session that ends mid-wait (a
    %% DELETE -- a served or queued request holds off the idle reap) frees the
    %% caller the same way rather than crashing it.
    try
        gen_server:call(Pid, {dispatch, Method, Params, Id}, Timeout)
    catch
        exit:{timeout, _} ->
            %% The freed caller abandons its request: one still waiting its turn
            %% is dropped, so it neither runs for nobody (a client that re-sends
            %% would have the tool run twice) nor holds a `max_pending` slot
            %% against the callers still waiting. A request already running is
            %% left alone, as above.
            ok = gen_server:cast(Pid, {abandon, Id}),
            {error, arizona_jsonrpc:error(Id, -32603, ~"Request timed out")};
        exit:_ ->
            {error, arizona_jsonrpc:error(Id, -32603, ~"Session ended")}
    end.

-doc """
Start a streaming `tools/call` in a worker process tracked by `Id`, relaying the
result and any `notifications/progress` to `ConnPid` (the POST's loop process).
The worker reads a snapshot of the session state and does **not** thread state
back -- only the serialized buffered queue mutates session state, so nothing
races on it. It frees the session to handle a `cancel/2` for the same `Id`.

Starts nothing and returns the JSON-RPC error to answer with when `Id` is that of
a request still in flight (-32600) or `max_pending` streams already run (-32603).
""".
-spec start_streaming_tool(Pid, Name, Args, Id, Token, ConnPid) -> ok | {error, map()} when
    Pid :: pid(),
    Name :: binary(),
    Args :: map(),
    Id :: arizona_jsonrpc:id(),
    Token :: binary() | integer(),
    ConnPid :: pid().
start_streaming_tool(Pid, Name, Args, Id, Token, ConnPid) ->
    %% No timeout: the session process never blocks on a tool, and a caller that
    %% gave up could not tell whether its worker started. A session that ends
    %% mid-wait frees the caller as in `dispatch/5`.
    try
        gen_server:call(Pid, {start_streaming_tool, Name, Args, Id, Token, ConnPid}, infinity)
    catch
        exit:_ -> {error, arizona_jsonrpc:error(Id, -32603, ~"Session ended")}
    end.

-doc """
Cancel an in-flight request by its `Id` (a `notifications/cancelled`, or a
client disconnect). A streaming `tools/call` has its worker killed and its POST
loop told to stop; a buffered request has its worker killed (or is dropped from
the queue) and its caller freed with a -32603. A no-op for an unknown or
already-finished id.
""".
-spec cancel(Pid, Id) -> ok when
    Pid :: pid(),
    Id :: arizona_jsonrpc:id().
cancel(Pid, Id) ->
    gen_server:cast(Pid, {cancel, Id}).

-doc """
Attach a server-to-client SSE channel (a controller `loop` process) to the
session. Buffered events newer than `LastEventId` (a `Last-Event-ID` header
value, or `undefined` for a fresh stream) are replayed to the channel.
Returns `{error, already_attached}` if one is already attached -- the spec
allows only one such stream per session.
""".
-spec attach_channel(Pid, ChannelPid, LastEventId) -> ok | {error, already_attached} when
    Pid :: pid(),
    ChannelPid :: pid(),
    LastEventId :: binary() | undefined.
attach_channel(Pid, ChannelPid, LastEventId) ->
    gen_server:call(Pid, {attach_channel, ChannelPid, LastEventId}, 5000).

-doc "Detach the SSE channel (on client disconnect). Fire-and-forget.".
-spec detach_channel(Pid, ChannelPid) -> ok when
    Pid :: pid(),
    ChannelPid :: pid().
detach_channel(Pid, ChannelPid) ->
    gen_server:cast(Pid, {detach_channel, ChannelPid}).

-doc """
Push a server-initiated `notifications/<Method>` with `Params` to the
session's SSE channel. A no-op if no channel is attached. Fire-and-forget.
""".
-spec notify(Pid, Method, Params) -> ok when
    Pid :: pid(),
    Method :: binary(),
    Params :: map().
notify(Pid, Method, Params) ->
    gen_server:cast(Pid, {notify, Method, Params}).

-doc """
Send a `notifications/message` log to the session, dropped if `Severity` is
below the session's set minimum (`logging/setLevel`). `Level` is the wire level
atom and `Data` the message body. Fire-and-forget.
""".
-spec log(Pid, Severity, Level, Data) -> ok when
    Pid :: pid(),
    Severity :: 0..7,
    Level :: arizona_mcp:log_level(),
    Data :: term().
log(Pid, Severity, Level, Data) ->
    gen_server:cast(Pid, {log, Severity, Level, Data}).

-doc "Terminate the session (the `DELETE` teardown).".
-spec stop(Pid) -> ok when
    Pid :: pid().
stop(Pid) ->
    gen_server:stop(Pid).

%% --------------------------------------------------------------------
%% gen_server Callbacks
%% --------------------------------------------------------------------

%% OTP reports a crash of any of these, and `stop/1` hands it to its caller.
-spec init({SessionId, Session, SessionOpts}) -> {ok, state()} when
    SessionId :: binary(),
    Session :: arizona_mcp_handler:session(),
    SessionOpts :: session_opts().
init(Args) ->
    try
        loggable(fun() -> do_init(Args) end)
    catch
        Class:Reason:Stacktrace ->
            ok = arizona_error:hide_values(),
            erlang:raise(Class, Reason, Stacktrace)
    end.

-spec handle_call(Request, gen_server:from(), state()) -> Return when
    Request ::
        {dispatch, binary(), map(), arizona_jsonrpc:id()}
        | {start_streaming_tool, binary(), map(), arizona_jsonrpc:id(), Token, pid()}
        | {attach_channel, pid(), binary() | undefined},
    Token :: binary() | integer(),
    Return :: {noreply, state()} | {reply, Reply, state()},
    Reply :: {reply, map()} | {error, map()} | ok | {error, already_attached}.
handle_call(Request, From, State) ->
    loggable_callback(handle_call, fun() -> do_handle_call(Request, From, State) end).

-spec handle_cast(term(), state()) -> {noreply, state()}.
handle_cast(Msg, State) ->
    loggable_callback(handle_cast, fun() -> do_handle_cast(Msg, State) end).

-spec handle_info(term(), state()) -> {noreply, state()} | {stop, normal, state()}.
handle_info(Info, State) ->
    loggable_callback(handle_info, fun() -> do_handle_info(Info, State) end).

-spec terminate(term(), state()) -> ok.
terminate(Reason, State) ->
    try
        loggable(fun() -> do_terminate(Reason, State) end)
    after
        ok = arizona_error:hide_values()
    end.

%% The state holds the session id, which is a credential, and what the tools keep; the
%% last message a client's arguments.
-spec format_status(gen_server:format_status()) -> gen_server:format_status().
format_status(Status) ->
    case arizona_error:shows_values() of
        true -> Status;
        false -> maps:map(fun loggable_status/2, Status)
    end.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

%% A `throw` in one of these is gen_server's to take for the return value.
loggable_callback(Callback, Fun) ->
    try
        loggable(Fun)
    catch
        throw:Value -> arizona_error:rethrow_loggable(Callback, Value)
    end.

loggable(Fun) ->
    try
        Fun()
    catch
        error:Reason:Stacktrace -> arizona_error:reraise_loggable(error, Reason, Stacktrace);
        exit:Reason:Stacktrace -> arizona_error:reraise_loggable(exit, Reason, Stacktrace)
    end.

do_init({SessionId, Session, SessionOpts}) ->
    #{
        ttl_ms := TtlMs,
        buffer_max := BufferMax,
        max_pending := MaxPending,
        keepalive_ms := KeepaliveMs,
        route_key := RouteKey
    } = SessionOpts,
    %% Trap exits so a supervisor shutdown runs terminate/2 (killing the
    %% in-flight workers, running the app's Mod:terminate/2, dropping the
    %% registry row) instead of killing the session outright and orphaning its
    %% workers for the life of the node.
    false = process_flag(trap_exit, true),
    %% Not the id: a crash report prints the label.
    proc_lib:set_label({arizona_mcp_session, map_get(mod, Session)}),
    %% Before the row is added, which a crash of the app's callback would leave behind.
    Channels = subscribe_channels(Session),
    ok = arizona_mcp_session_registry:add(SessionId, self(), RouteKey),
    State = #state{
        id = SessionId,
        session = Session,
        ttl_ms = TtlMs,
        channels = Channels,
        next_event_id = 1,
        buffer = queue:new(),
        buffer_len = 0,
        buffer_max = BufferMax,
        streams = #{},
        dispatch_active = undefined,
        dispatch_q = queue:new(),
        max_pending = MaxPending,
        keepalive_ms = KeepaliveMs,
        keepalive_timer = undefined
    },
    {ok, refresh_ttl(State)}.

do_handle_call({dispatch, Method, Params, Id}, From, State) ->
    case {in_flight(Id, State), session_coupled(Method)} of
        {true, _} ->
            {reply, {error, id_in_flight(Id)}, State};
        {false, true} ->
            %% `resources/subscribe`/`unsubscribe` own a pubsub subscription
            %% keyed to THIS process, so they must run in the session process,
            %% not a worker. They run no app code (a pg join/leave), so running
            %% them inline never blocks.
            #state{session = Session} = State,
            {Outcome, Session1} = safe_handle_method(Method, Params, Id, Session),
            {reply, Outcome, refresh_ttl(State#state{session = Session1})};
        {false, false} ->
            %% Everything else runs in a worker, replied to asynchronously, so a
            %% slow tool never blocks the session process (it stays responsive to
            %% cancels, idle-reap, and channel pushes). One worker at a time keeps
            %% the state threading serialized; the rest wait in the queue, up to
            %% `max_pending` -- past that the session is overloaded and rejects.
            #state{dispatch_q = Q, max_pending = MaxPending} = State,
            case queue:len(Q) >= MaxPending of
                true ->
                    {reply, {error, overloaded(Id)}, State};
                false ->
                    Q1 = queue:in({From, Id, Method, Params}, Q),
                    {noreply, refresh_ttl(start_next_dispatch(State#state{dispatch_q = Q1}))}
            end
    end;
do_handle_call(
    {start_streaming_tool, Name, Args, Id, Token, ConnPid},
    _From,
    #state{streams = Streams, max_pending = MaxPending} = State
) ->
    case in_flight(Id, State) of
        true ->
            {reply, {error, id_in_flight(Id)}, State};
        false when map_size(Streams) >= MaxPending ->
            {reply, {error, overloaded(Id)}, State};
        false ->
            Stream = start_stream(Name, Args, Id, Token, ConnPid, State),
            {reply, ok, refresh_ttl(State#state{streams = Streams#{Id => Stream}})}
    end;
do_handle_call({attach_channel, ChannelPid, LastEventId}, _From, State) ->
    case channel_alive(State) of
        true ->
            {reply, {error, already_attached}, State};
        false ->
            %% No channel, or the old one is dead -- a fast reconnect can beat
            %% the disconnect cleanup, so replace a dead channel rather than
            %% rejecting the resume with a spurious 409.
            Cleared = clear_channel(State),
            Mon = erlang:monitor(process, ChannelPid),
            Attached = Cleared#state{channel = ChannelPid, channel_mon = Mon},
            Replayed = replay(parse_last_event_id(LastEventId), Attached),
            {reply, ok, arm_keepalive(refresh_ttl(Replayed))}
    end.

do_handle_cast({detach_channel, ChannelPid}, #state{channel = ChannelPid} = State) ->
    {noreply, do_detach(State)};
do_handle_cast({notify, Method, Params}, State) ->
    {noreply, emit(Method, Params, State)};
do_handle_cast({log, Severity, Level, Data}, #state{session = Session} = State) ->
    %% Deliver only when at or above the level the client set via setLevel.
    case Severity >= maps:get(log_min_severity, Session) of
        true ->
            Params = #{~"level" => atom_to_binary(Level), ~"data" => Data},
            {noreply, emit(~"notifications/message", Params, State)};
        false ->
            {noreply, State}
    end;
do_handle_cast({cancel, Id}, State) ->
    {noreply, cancel_request(Id, State)};
do_handle_cast({abandon, Id}, #state{dispatch_q = Q} = State) ->
    %% The caller timed out and is already freed, so there is nobody to reply to
    %% -- just release the queue slot. A request that has meanwhile become the
    %% active one is left alone (it keeps running, as the timeout documents).
    case drop_queued(Id, Q) of
        {_From, Q1} -> {noreply, refresh_ttl(State#state{dispatch_q = Q1})};
        error -> {noreply, State}
    end;
do_handle_cast(_Msg, State) ->
    {noreply, State}.

do_handle_info({arizona_mcp_notification, Method, Params}, State) ->
    {noreply, emit(Method, Params, State)};
do_handle_info(
    {dispatch_done, WorkerPid, Outcome, Session1}, #state{dispatch_active = Active} = State
) ->
    %% The active buffered worker finished: reply to its caller, store the
    %% threaded-back session, and start the next queued request. A stale message
    %% (the worker was cancelled just before completion) is ignored.
    case Active of
        {WorkerPid, MonRef, From, _Id} ->
            true = erlang:demonitor(MonRef, [flush]),
            gen_server:reply(From, Outcome),
            State1 = State#state{session = Session1, dispatch_active = undefined},
            {noreply, refresh_ttl(start_next_dispatch(State1))};
        _ ->
            {noreply, State}
    end;
do_handle_info(
    {'DOWN', Mon, process, ChannelPid, _Reason},
    #state{channel_mon = Mon, channel = ChannelPid} = State
) ->
    %% The channel's connection died without a clean detach.
    {noreply, do_detach(State)};
do_handle_info(
    {'DOWN', Mon, process, _Pid, _Reason}, #state{dispatch_active = {_W, Mon, From, Id}} = State
) ->
    %% The active buffered worker died without reporting done (an untrappable
    %% kill -- safe_handle_method catches everything else). Free its caller.
    gen_server:reply(From, {error, arizona_jsonrpc:error(Id, -32603, ~"Internal error")}),
    {noreply, refresh_ttl(start_next_dispatch(State#state{dispatch_active = undefined}))};
do_handle_info({streaming_done, WorkerPid, Id}, #state{streams = Streams} = State) ->
    %% The streaming worker finished and is sending the result to the POST loop.
    %% Drop the tracking; its state snapshot is discarded. Ignored if the request
    %% was cancelled just before completion, even when its id is in use again.
    case Streams of
        #{Id := {WorkerPid, _WorkerMon, _ConnPid, _ConnMon}} ->
            {noreply, drop_stream(Id, State)};
        _ ->
            {noreply, State}
    end;
do_handle_info({'DOWN', MonRef, process, _Pid, _Reason}, #state{streams = Streams} = State) ->
    case stream_by_mon(MonRef, Streams) of
        {conn, Id} ->
            %% The POST loop's process died with no disconnect to report (a kill,
            %% a listener shutdown). Nobody is left to answer or to cancel the
            %% call, which would hold its id and its place under the cap for good.
            {noreply, cancel_request(Id, State)};
        {worker, Id, ConnPid} ->
            %% A streaming worker died without reporting done -- a crash. Answer
            %% the POST loop with -32603 and drop the tracking.
            Error = arizona_jsonrpc:error(Id, -32603, ~"Internal error"),
            ConnPid ! {mcp_result, arizona_mcp_handler:message_frame(Error)},
            {noreply, drop_stream(Id, State)};
        error ->
            {noreply, State}
    end;
do_handle_info(mcp_keepalive, #state{channel = undefined} = State) ->
    %% The channel detached before this tick; nothing to keep alive.
    {noreply, State};
do_handle_info(mcp_keepalive, #state{channel = ChannelPid} = State) ->
    %% A comment line keeps idle proxies from closing the SSE stream. It carries
    %% no event id, so it is never buffered for resumption.
    ChannelPid ! {mcp_event, arizona_sse:comment(~"keepalive")},
    {noreply, arm_keepalive(State)};
do_handle_info({timeout, Ref, session_ttl_expired}, #state{ttl_timer = Ref} = State) ->
    {stop, normal, State};
do_handle_info({timeout, _StaleRef, session_ttl_expired}, State) ->
    %% A timer that fired before refresh_ttl/1 cancelled it: its message was
    %% already queued (cancelling does not flush it), behind the very request
    %% that refreshed the session. Only the current timer's expiry is idleness.
    {noreply, State};
do_handle_info({'EXIT', _Pid, _Reason}, State) ->
    %% A linked worker's exit signal (exits are trapped). Worker outcomes are
    %% fully handled through their monitors (`'DOWN'` / `dispatch_done` /
    %% `streaming_done`); the link exists only so workers die with the session
    %% -- even an untrappable kill, which skips terminate/2. Nothing to do.
    %% (An exit from the supervisor never lands here: gen_server intercepts the
    %% parent's exit and runs terminate/2.)
    {noreply, State};
do_handle_info(_Info, State) ->
    {noreply, State}.

do_terminate(
    Reason,
    #state{
        id = SessionId,
        session = #{mod := Mod, state := HandlerState},
        streams = Streams,
        dispatch_active = Active,
        channel = Channel
    }
) ->
    %% Kill any in-flight workers (streaming + the active buffered one) so none
    %% outlive the session (a blocking tool would otherwise run forever,
    %% orphaned), and release the connection loops held on this session: each
    %% streaming POST loop is told to stop (no result -- its request dies with
    %% the session), as is the attached GET channel. The loops also monitor the
    %% session, so a teardown that skips terminate/2 releases them too.
    maps:foreach(
        fun(_Id, {WorkerPid, _WorkerMon, ConnPid, _ConnMon}) ->
            true = exit(WorkerPid, kill),
            ConnPid ! mcp_cancelled
        end,
        Streams
    ),
    kill_active_dispatch(Active),
    notify_channel_closed(Channel),
    %% Drop the registry row, then run the app's optional cleanup hook, which may
    %% crash. (pg auto-removes the session from its subscribed channels on exit.)
    ok = arizona_mcp_session_registry:remove(SessionId),
    erlang:function_exported(Mod, terminate, 2) andalso Mod:terminate(Reason, HandlerState),
    ok.

loggable_status(state, #state{session = #{mod := Mod}}) ->
    #{mod => Mod};
%% One that a tool threw.
loggable_status(state, State) ->
    arizona_error:shape(State);
loggable_status(message, {dispatch, Method, Params, Id}) ->
    {dispatch, arizona_error:clip(Method), arizona_error:shape(Params), arizona_error:clip(Id)};
loggable_status(message, Message) ->
    arizona_error:shape(Message);
loggable_status(reason, Reason0) ->
    {Reason, []} = arizona_error:loggable(Reason0, []),
    Reason;
loggable_status(log, _Events) ->
    [];
loggable_status(_Key, Value) ->
    Value.

%% Guard a method against a crashing tool/resource/prompt: the session must
%% survive a bad request, answering with a JSON-RPC `-32603` rather than
%% dying (which would silently drop the whole session). A crash discards any
%% partial state, so the unchanged session is threaded back.
safe_handle_method(Method, Params, Id, Session) ->
    try
        arizona_mcp_handler:handle_method(Method, Params, Id, Session)
    catch
        Class:Reason:Stacktrace ->
            ok = arizona_mcp_handler:log_crash(
                "MCP session dispatch crashed", Class, Reason, Stacktrace
            ),
            {{error, arizona_jsonrpc:error(Id, -32603, ~"Internal error")}, Session}
    end.

%% Whether a request with this id is still being served: streaming, or buffered
%% and active or queued. A second one under the same id could be neither tracked
%% nor cancelled, and MCP forbids a client to reuse an id within a session.
in_flight(Id, #state{streams = Streams}) when is_map_key(Id, Streams) -> true;
in_flight(Id, #state{dispatch_active = {_WorkerPid, _MonRef, _From, Id}}) -> true;
in_flight(Id, #state{dispatch_q = Q}) -> queue:any(fun({_From, QId, _M, _P}) -> QId =:= Id end, Q).

id_in_flight(Id) ->
    arizona_jsonrpc:error(Id, -32600, ~"Request id already in flight").

overloaded(Id) ->
    arizona_jsonrpc:error(Id, -32603, ~"Session overloaded").

%% Run the tool in a monitored worker so the session stays free to handle a
%% cancel. The worker reads a snapshot of the session, relays progress + result
%% to `ConnPid`, and threads no state back (only the buffered queue mutates
%% session state). It signals completion so we can drop the tracking, before it
%% sends the result: the client may answer that with its next request, which must
%% not find this one still counted. Linked (exits are trapped) so it dies with the
%% session even on an untrappable kill, which skips terminate/2's explicit worker
%% reaping.
start_stream(Name, Args, Id, Token, ConnPid, #state{session = Session}) ->
    SessionPid = self(),
    Ctx = #{token => Token, to => ConnPid},
    WorkerPid = spawn_link(fun() ->
        Frame = arizona_mcp_handler:run_streaming_tool(Session, Name, Args, Id, Ctx),
        SessionPid ! {streaming_done, self(), Id},
        ConnPid ! {mcp_result, Frame}
    end),
    {WorkerPid, erlang:monitor(process, WorkerPid), ConnPid, erlang:monitor(process, ConnPid)}.

%% Stop tracking a stream; dropping the last one re-arms the idle timer.
drop_stream(Id, #state{streams = Streams} = State) ->
    {{_WorkerPid, WorkerMon, _ConnPid, ConnMon}, Streams1} = maps:take(Id, Streams),
    true = erlang:demonitor(WorkerMon, [flush]),
    true = erlang:demonitor(ConnMon, [flush]),
    refresh_ttl(State#state{streams = Streams1}).

%% Find the streaming request a monitor belongs to, and which of its two processes
%% it watched.
stream_by_mon(MonRef, Streams) ->
    case
        [
            Stream
         || {_Id, {_Worker, WorkerMon, _Conn, ConnMon}} = Stream <:- maps:to_list(Streams),
            WorkerMon =:= MonRef orelse ConnMon =:= MonRef
        ]
    of
        [{Id, {_Worker, MonRef, Conn, _ConnMon}}] -> {worker, Id, Conn};
        [{Id, _Stream}] -> {conn, Id};
        [] -> error
    end.

%% Methods that own a pubsub subscription keyed to the session process, so they
%% must run there rather than in a worker (they run no app code, so they don't
%% block). Everything else is offloaded.
session_coupled(~"resources/subscribe") -> true;
session_coupled(~"resources/unsubscribe") -> true;
session_coupled(_Method) -> false.

%% Spawn a monitored worker for the head of the dispatch queue if none is
%% active. The worker runs the method against the current session snapshot and
%% reports `{dispatch_done, ...}`; one-at-a-time keeps the state threading
%% serialized (the next starts only once this one completes or is cancelled).
start_next_dispatch(#state{dispatch_active = Active} = State) when Active =/= undefined ->
    State;
start_next_dispatch(#state{dispatch_q = Q, session = Session} = State) ->
    case queue:out(Q) of
        {empty, _} ->
            State;
        {{value, {From, Id, Method, Params}}, Q1} ->
            SessionPid = self(),
            %% Linked like the streaming workers: exits are trapped, and the
            %% link reaps the worker even when the session is killed untrappably.
            WorkerPid = spawn_link(fun() ->
                {Outcome, Session1} = safe_handle_method(Method, Params, Id, Session),
                SessionPid ! {dispatch_done, self(), Outcome, Session1}
            end),
            MonRef = erlang:monitor(process, WorkerPid),
            State#state{dispatch_active = {WorkerPid, MonRef, From, Id}, dispatch_q = Q1}
    end.

%% Cancel by request id: a streaming worker, the active buffered worker, or a
%% still-queued buffered request -- whichever holds the id (at most one). A no-op
%% if none does.
cancel_request(Id, #state{streams = Streams} = State) ->
    case Streams of
        #{Id := {WorkerPid, _WorkerMon, ConnPid, _ConnMon}} ->
            true = exit(WorkerPid, kill),
            %% Tell the POST loop to stop -- the spec says a cancelled request
            %% gets no response.
            ConnPid ! mcp_cancelled,
            drop_stream(Id, State);
        _ ->
            cancel_buffered(Id, State)
    end.

%% Cancel a buffered request: kill the active worker (replying a -32603 to its
%% caller so the held HTTP POST closes), or drop a still-queued one.
cancel_buffered(Id, #state{dispatch_active = {WorkerPid, MonRef, From, Id}} = State) ->
    true = erlang:demonitor(MonRef, [flush]),
    true = exit(WorkerPid, kill),
    gen_server:reply(From, dispatch_cancelled(Id)),
    refresh_ttl(start_next_dispatch(State#state{dispatch_active = undefined}));
cancel_buffered(Id, #state{dispatch_q = Q} = State) ->
    case drop_queued(Id, Q) of
        {From, Q1} ->
            gen_server:reply(From, dispatch_cancelled(Id)),
            refresh_ttl(State#state{dispatch_q = Q1});
        error ->
            State
    end.

%% Remove the queued request with the given id, returning its caller. Queues are
%% short, so a list round-trip is fine.
drop_queued(Id, Q) ->
    case lists:partition(fun({_From, QId, _M, _P}) -> QId =:= Id end, queue:to_list(Q)) of
        {[], _} -> error;
        {[{From, _, _, _} | _], Rest} -> {From, queue:from_list(Rest)}
    end.

dispatch_cancelled(Id) ->
    {error, arizona_jsonrpc:error(Id, -32603, ~"Request cancelled")}.

kill_active_dispatch({WorkerPid, _MonRef, _From, _Id}) ->
    true = exit(WorkerPid, kill),
    ok;
kill_active_dispatch(undefined) ->
    ok.

%% Tell the attached GET channel loop the session is gone, so it stops instead
%% of hanging open forever (it otherwise stops only on client disconnect).
notify_channel_closed(undefined) ->
    ok;
notify_channel_closed(ChannelPid) ->
    ChannelPid ! mcp_session_closed,
    ok.

%% Subscribe to the handler's declared pubsub channels (if it exports
%% channels/1) so broadcasts reach this session. pg auto-removes the session
%% from them when it exits, so terminate needs no explicit unsubscribe.
subscribe_channels(#{mod := Mod, state := HandlerState}) ->
    case erlang:function_exported(Mod, channels, 1) of
        true ->
            Channels = Mod:channels(HandlerState),
            lists:foreach(fun ensure_subscribed/1, Channels),
            Channels;
        false ->
            []
    end.

ensure_subscribed(Channel) ->
    case arizona_pubsub:subscribe(Channel, self()) of
        ok -> ok;
        {error, already_joined} -> ok
    end.

%% Frame a server-initiated notification with a monotonic event id, buffer it
%% for possible replay, and forward it to the channel if one is attached.
%%
%% `json:encode/1` rejects params a callback made unencodable (a binary that is
%% not valid UTF-8). This runs in the session process, so crashing would take the
%% session -- and every request in flight on it -- down over one notification.
%% A notification carries no id and so cannot be answered: log it and drop it,
%% leaving `next_event_id` untouched (no event reached the channel to replay).
emit(Method, Params, #state{next_event_id = EventId} = State) ->
    Notification = arizona_jsonrpc:notification(Method, Params),
    try iolist_to_binary(json:encode(Notification)) of
        Data ->
            Frame = arizona_sse:event(~"message", Data, integer_to_binary(EventId)),
            push_frame(Frame, State),
            buffer_event(EventId, Frame, State#state{next_event_id = EventId + 1})
    catch
        Class:Reason:Stacktrace ->
            ok = arizona_mcp_handler:log_crash(
                ["MCP notification dropped, ", Method, " params are not encodable"],
                Class,
                Reason,
                Stacktrace
            ),
            State
    end.

push_frame(_Frame, #state{channel = undefined}) ->
    ok;
push_frame(Frame, #state{channel = ChannelPid}) ->
    ChannelPid ! {mcp_event, Frame},
    ok.

%% Append a framed event to the replay buffer, evicting the oldest when the
%% bound is reached. An evicted event is no longer resumable.
buffer_event(EventId, Frame, #state{buffer = Q, buffer_len = Len, buffer_max = Max} = State) ->
    Q1 = queue:in({EventId, Frame}, Q),
    case Len + 1 > Max of
        true ->
            {_Dropped, Q2} = queue:out(Q1),
            State#state{buffer = Q2, buffer_len = Max};
        false ->
            State#state{buffer = Q1, buffer_len = Len + 1}
    end.

%% Replay buffered events newer than `LastEventId` to the freshly attached
%% channel, in order. `undefined` (a fresh stream) replays nothing.
replay(undefined, State) ->
    State;
replay(LastEventId, #state{buffer = Q, channel = ChannelPid} = State) ->
    Frames = [Frame || {EventId, Frame} <:- queue:to_list(Q), EventId > LastEventId],
    lists:foreach(fun(Frame) -> ChannelPid ! {mcp_event, Frame} end, Frames),
    State.

parse_last_event_id(undefined) ->
    undefined;
parse_last_event_id(Bin) ->
    try binary_to_integer(Bin) of
        EventId -> EventId
    catch
        error:badarg -> undefined
    end.

channel_alive(#state{channel = undefined}) ->
    false;
channel_alive(#state{channel = Pid}) ->
    is_process_alive(Pid).

%% Forget the current channel, demonitoring it (and flushing any pending DOWN)
%% so a stale signal can't detach a freshly attached replacement.
clear_channel(#state{channel = undefined} = State) ->
    State;
clear_channel(#state{channel_mon = Mon} = State) ->
    demonitor_channel(Mon),
    %% No channel left to keep alive.
    cancel_keepalive(State#state{channel = undefined, channel_mon = undefined}).

%% Detach the channel: stop monitoring it, forget it, and re-arm the idle
%% timer (the session is connectionless again and may be abandoned).
do_detach(State) ->
    refresh_ttl(clear_channel(State)).

demonitor_channel(undefined) ->
    ok;
demonitor_channel(Mon) ->
    true = erlang:demonitor(Mon, [flush]),
    ok.

%% A session with a live SSE channel or an in-flight request is kept alive by
%% it; an otherwise connectionless session counts down to teardown. Cancel any
%% pending timer, then arm a fresh one only when nothing holds it (so a tool is
%% never idle-reaped mid-run).
refresh_ttl(#state{ttl_timer = Old, ttl_ms = TtlMs} = State) ->
    cancel_timer(Old),
    case held_open(State) of
        true ->
            State#state{ttl_timer = undefined};
        false ->
            Ref = erlang:start_timer(TtlMs, self(), session_ttl_expired),
            State#state{ttl_timer = Ref}
    end.

%% An attached channel, any in-flight streaming worker, the active buffered
%% dispatch, or a queued buffered request holds the session open -- a session
%% actively serving a request is not idle, so a `session_ttl_ms` below a tool's
%% runtime must not reap it mid-run ("Session ended" to a waiting caller).
held_open(#state{
    channel = Channel, streams = Streams, dispatch_active = Active, dispatch_q = Q
}) ->
    Channel =/= undefined orelse Streams =/= #{} orelse Active =/= undefined orelse
        not queue:is_empty(Q).

%% Arm the periodic keep-alive timer, but only when enabled and a channel is
%% attached (there is nothing to keep alive otherwise).
arm_keepalive(#state{keepalive_ms = infinity} = State) ->
    State;
arm_keepalive(#state{channel = undefined} = State) ->
    State;
arm_keepalive(#state{keepalive_ms = Ms, keepalive_timer = Old} = State) ->
    cancel_timer(Old),
    Ref = erlang:send_after(Ms, self(), mcp_keepalive),
    State#state{keepalive_timer = Ref}.

cancel_keepalive(#state{keepalive_timer = Old} = State) ->
    cancel_timer(Old),
    State#state{keepalive_timer = undefined}.

cancel_timer(undefined) ->
    ok;
cancel_timer(Ref) ->
    _ = erlang:cancel_timer(Ref),
    ok.
