-module(arizona_mcp_session_SUITE).
-include_lib("stdlib/include/assert.hrl").

-export([all/0, init_per_suite/1, end_per_suite/1]).
-export([
    lookup_after_start/1,
    lookup_unknown/1,
    dispatch_runs_method/1,
    state_accumulates_across_calls/1,
    error_outcome_threads_state/1,
    crash_preserves_prior_state/1,
    crash_reports_leave_values_out/1,
    unencodable_result_log_leaves_values_out/1,
    status_leaves_values_out/1,
    resource_read_threads_state/1,
    prompt_get_threads_state/1,
    stop_removes_registration/1,
    stale_pid_is_swept/1,
    count_sweeps_dead_sessions/1,
    lookup_finds_a_session_of_its_route_only/1,
    count_spans_captured_values/1,
    idle_ttl_terminates/1,
    ignores_unknown_messages/1,
    notify_pushes_to_channel/1,
    notify_unencodable_is_dropped/1,
    broadcast_reaches_subscribed_session/1,
    resource_subscribe_receives_update/1,
    resource_unsubscribe_stops_updates/1,
    resource_subscribe_idempotent/1,
    resource_unsubscribe_without_subscribe/1,
    log_filtered_by_default_level/1,
    log_respects_set_level/1,
    cancel_stops_streaming_tool/1,
    cancel_unknown_id_is_noop/1,
    streaming_worker_crash_errors_conn/1,
    streaming_conn_death_cancels/1,
    streaming_id_in_flight_refused/1,
    buffered_id_in_flight_refused/1,
    stale_streaming_done_ignored/1,
    streaming_cap_rejects/1,
    dispatch_bounded_timeout/1,
    streaming_tool_holds_session/1,
    terminate_kills_streaming_worker/1,
    buffered_dispatch_runs_in_worker/1,
    buffered_dispatch_survives_short_ttl/1,
    stale_ttl_expiry_spares_active_session/1,
    buffered_cancel_frees_caller/1,
    buffered_worker_crash_frees_caller/1,
    buffered_block_does_not_wedge_session/1,
    buffered_requests_serialize/1,
    cancel_queued_buffered_request/1,
    buffered_queue_cap_rejects/1,
    buffered_timeout_frees_queue_slot/1,
    keepalive_pings_channel/1,
    keepalive_off_when_infinity/1,
    keepalive_stops_on_detach/1,
    notify_without_channel_is_noop/1,
    notify_unknown_session_is_noop/1,
    log_unknown_session_is_noop/1,
    detach_re_enables_attach/1,
    channel_cancels_idle_ttl/1,
    detach_re_arms_ttl/1,
    replay_after_last_event_id/1,
    replay_buffer_evicts_oldest/1,
    fresh_attach_no_replay/1,
    terminate_calls_app/1,
    supervisor_shutdown_runs_terminate/1,
    session_kill_reaps_workers/1,
    terminate_releases_streaming_conn/1,
    terminate_releases_channel/1
]).

all() ->
    [
        lookup_after_start,
        lookup_unknown,
        dispatch_runs_method,
        state_accumulates_across_calls,
        error_outcome_threads_state,
        crash_preserves_prior_state,
        crash_reports_leave_values_out,
        unencodable_result_log_leaves_values_out,
        status_leaves_values_out,
        resource_read_threads_state,
        prompt_get_threads_state,
        stop_removes_registration,
        stale_pid_is_swept,
        count_sweeps_dead_sessions,
        lookup_finds_a_session_of_its_route_only,
        count_spans_captured_values,
        idle_ttl_terminates,
        ignores_unknown_messages,
        notify_pushes_to_channel,
        notify_unencodable_is_dropped,
        broadcast_reaches_subscribed_session,
        resource_subscribe_receives_update,
        resource_unsubscribe_stops_updates,
        resource_subscribe_idempotent,
        resource_unsubscribe_without_subscribe,
        log_filtered_by_default_level,
        log_respects_set_level,
        cancel_stops_streaming_tool,
        cancel_unknown_id_is_noop,
        streaming_worker_crash_errors_conn,
        streaming_conn_death_cancels,
        streaming_id_in_flight_refused,
        buffered_id_in_flight_refused,
        stale_streaming_done_ignored,
        streaming_cap_rejects,
        dispatch_bounded_timeout,
        streaming_tool_holds_session,
        terminate_kills_streaming_worker,
        buffered_dispatch_runs_in_worker,
        buffered_dispatch_survives_short_ttl,
        stale_ttl_expiry_spares_active_session,
        buffered_cancel_frees_caller,
        buffered_worker_crash_frees_caller,
        buffered_block_does_not_wedge_session,
        buffered_requests_serialize,
        cancel_queued_buffered_request,
        buffered_queue_cap_rejects,
        buffered_timeout_frees_queue_slot,
        keepalive_pings_channel,
        keepalive_off_when_infinity,
        keepalive_stops_on_detach,
        notify_without_channel_is_noop,
        notify_unknown_session_is_noop,
        log_unknown_session_is_noop,
        detach_re_enables_attach,
        channel_cancels_idle_ttl,
        detach_re_arms_ttl,
        replay_after_last_event_id,
        replay_buffer_evicts_oldest,
        fresh_attach_no_replay,
        terminate_calls_app,
        supervisor_shutdown_runs_terminate,
        session_kill_reaps_workers,
        terminate_releases_streaming_conn,
        terminate_releases_channel
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(arizona),
    Config.

end_per_suite(_Config) ->
    _ = application:stop(arizona),
    ok.

%% --------------------------------------------------------------------
%% Tests
%% --------------------------------------------------------------------

lookup_after_start(_Config) ->
    {Id, Pid} = start(60000),
    ?assertEqual({ok, Pid}, arizona_mcp_session_registry:lookup(Id)).

lookup_unknown(_Config) ->
    ?assertEqual(error, arizona_mcp_session_registry:lookup(~"no-such-session")).

dispatch_runs_method(_Config) ->
    {_Id, Pid} = start(60000),
    %% The session serves a method against its held state; tools/list works
    %% and the session is reusable across calls.
    {reply, #{~"result" := #{~"tools" := Tools}}} =
        arizona_mcp_session:dispatch(Pid, ~"tools/list", #{}, 1),
    ?assert(lists:member(~"add", [maps:get(~"name", T) || T <- Tools])),
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 2)).

state_accumulates_across_calls(_Config) ->
    {_Id, Pid} = start(60000),
    %% The fixture's `count` tool increments a session-held counter and returns
    %% it; across calls on the same session the value accumulates, proving the
    %% callback's returned state threads back into the session.
    ?assertEqual({false, ~"1"}, count_call(Pid, 1, #{})),
    ?assertEqual({false, ~"2"}, count_call(Pid, 2, #{})),
    ?assertEqual({false, ~"3"}, count_call(Pid, 3, #{})).

error_outcome_threads_state(_Config) ->
    {_Id, Pid} = start(60000),
    %% A `count` call that fails in-band (isError true) still advances the
    %% session counter, so the next call continues from it -- the error path
    %% threads state, not just the success path.
    ?assertEqual({false, ~"1"}, count_call(Pid, 1, #{})),
    ?assertEqual({true, ~"2"}, count_call(Pid, 2, #{~"fail" => true})),
    ?assertEqual({false, ~"3"}, count_call(Pid, 3, #{})).

crash_preserves_prior_state(_Config) ->
    {_Id, Pid} = start(60000),
    %% A crashing call answers -32603 but must leave the session's prior state
    %% intact: the next call continues the counter rather than resetting it.
    ?assertEqual({false, ~"1"}, count_call(Pid, 1, #{})),
    ?assertMatch(
        {error, #{~"error" := #{~"code" := -32603}}},
        arizona_mcp_session:dispatch(Pid, ~"tools/call", #{~"name" => ~"crash"}, 2)
    ),
    ?assertEqual({false, ~"2"}, count_call(Pid, 3, #{})).

%% What gen_server, proc_lib and the supervisor print of a session that crashes, and the
%% reason `stop/1` exits with, name the callback and hold nothing a client sent.
crash_reports_leave_values_out(_Config) ->
    Id = ~"session-id-secret",
    {module, _} = code:ensure_loaded(arizona_mcp_secrets_server),
    Start = fun(State) ->
        Session = (session())#{mod := arizona_mcp_secrets_server, state := State},
        arizona_mcp_sup:start_session(Id, Session, opts(#{}))
    end,
    Sent = #{~"token" => ~"typed-secret"},
    Stopped = logged(fun() ->
        {ok, Pid} = Start(Sent),
        ok = sys:suspend(Pid),
        ok = arizona_mcp_session:notify(Pid, ~"m", #{~"a" => ~"queued-secret"}),
        try
            arizona_mcp_session:stop(Pid)
        catch
            exit:Reason -> Reason
        end
    end),
    NotStarted = logged(fun() -> Start(Sent#{bad_channels => true}) end),
    %% The row, not `lookup/1`, which sweeps a dead session's.
    ?assertEqual([], ets:lookup(arizona_mcp_sessions, Id)),
    [
        begin
            ?assertMatch({Name, {_, _}}, {Name, binary:match(Text, Name)}),
            [
                ?assertEqual({Name, Secret, nomatch}, {Name, Secret, binary:match(Text, Secret)})
             || Secret <- [Id, ~"typed-secret", ~"queued-secret"]
            ]
        end
     || {Name, Text} <- [
            {~"Generic server", Stopped},
            {~"child_terminated", Stopped},
            {~"arizona_mcp_secrets_server:terminate/2", Stopped},
            {~"arizona_mcp_secrets_server:channels/1", NotStarted}
        ]
    ].

%% A result no JSON can hold is logged by its shape, however deep in it the value is.
unencodable_result_log_leaves_values_out(_Config) ->
    Session = (session())#{mod := arizona_mcp_secrets_server, state := #{}},
    Text = logged(fun() ->
        _Frame = arizona_mcp_handler:run_streaming_tool(
            Session, ~"nested", #{~"to" => ~"typed-secret"}, 1, #{token => 1, to => self()}
        ),
        ok
    end),
    ?assertMatch({_, _}, binary:match(Text, ~"{unsupported_type,{hello,redacted}}")),
    ?assertEqual(nomatch, binary:match(Text, ~"typed-secret")).

status_leaves_values_out(_Config) ->
    {_Id, Pid} = start(60000),
    State = sys:get_state(Pid),
    ?assertEqual(
        #{
            state => #{mod => arizona_mcp_test_server},
            message => {dispatch, ~"tools/call", #{~"arguments" => redacted}, 1},
            reason => {badmatch, {error, redacted}},
            log => []
        },
        arizona_mcp_session:format_status(#{
            state => State,
            message => {dispatch, ~"tools/call", #{~"arguments" => ~"typed-secret"}, 1},
            reason => {badmatch, {error, ~"typed-secret"}},
            log => [~"typed-secret"]
        })
    ).

%% What `Fun` logs, as the default formatter prints it, with the value it returns.
logged(Fun) ->
    ok = logger:add_handler(?MODULE, arizona_test_log_handler, #{
        level => warning, config => #{pid => self()}
    }),
    try
        Value = Fun(),
        %% The supervisor logs a child's crash after the caller has its answer.
        _ = supervisor:which_children(arizona_mcp_sup),
        iolist_to_binary([
            [logger_formatter:format(E, #{single_line => false}) || E <- log_events()],
            io_lib:format("~0tp", [Value])
        ])
    after
        ok = logger:remove_handler(?MODULE)
    end.

log_events() ->
    receive
        {arizona_test_log_handler, Event} -> [Event | log_events()]
    after 0 -> []
    end.

resource_read_threads_state(_Config) ->
    {_Id, Pid} = start(60000),
    %% A stateful resource read threads its returned state back too.
    ?assertEqual(~"1", read_counter(Pid, 1)),
    ?assertEqual(~"2", read_counter(Pid, 2)).

prompt_get_threads_state(_Config) ->
    {_Id, Pid} = start(60000),
    %% A stateful prompt get threads its returned state back too.
    ?assertEqual(~"1", get_counter(Pid, 1)),
    ?assertEqual(~"2", get_counter(Pid, 2)).

stop_removes_registration(_Config) ->
    {Id, Pid} = start(60000),
    ok = arizona_mcp_session:stop(Pid),
    ?assertEqual(error, arizona_mcp_session_registry:lookup(Id)).

stale_pid_is_swept(_Config) ->
    {Id, Pid} = start(60000),
    %% A brutal kill skips terminate/2, leaving a stale registry row; the
    %% next lookup detects the dead pid and sweeps it.
    Ref = erlang:monitor(process, Pid),
    exit(Pid, kill),
    receive
        {'DOWN', Ref, process, Pid, _} -> ok
    after 5000 -> ct:fail(session_did_not_die)
    end,
    ?assertEqual(error, arizona_mcp_session_registry:lookup(Id)).

count_sweeps_dead_sessions(_Config) ->
    %% A brutal kill skips terminate/2, leaving a stale registry row. Its client
    %% never presents that id again, so lookup/1's lazy sweep can't fire -- yet
    %% the row must not consume max_sessions capacity forever: count/1 sweeps
    %% dead pids itself.
    Route = ~"/count-sweep",
    {_Id, Pid} = start_opts(#{route_key => {Route, #{}}}),
    ?assertEqual(1, arizona_mcp_session_registry:count(Route)),
    Ref = erlang:monitor(process, Pid),
    exit(Pid, kill),
    receive
        {'DOWN', Ref, process, Pid, _} -> ok
    after 5000 -> ct:fail(session_did_not_die)
    end,
    ?assertEqual(0, arizona_mcp_session_registry:count(Route)).

%% A session is the route's that opened it, under the values its path captured;
%% the app's own `lookup/1` finds it by id alone.
lookup_finds_a_session_of_its_route_only(_Config) ->
    Key = {#{path => ~"/t/:tenant/mcp"}, #{~"tenant" => ~"a"}},
    {Id, Pid} = start_opts(#{route_key => Key}),
    ?assertEqual({ok, Pid}, arizona_mcp_session_registry:lookup(Id, Key)),
    ?assertEqual({ok, Pid}, arizona_mcp_session_registry:lookup(Id)),
    [
        ?assertEqual(error, arizona_mcp_session_registry:lookup(Id, Other))
     || Other <- [
            {#{path => ~"/other"}, #{~"tenant" => ~"a"}},
            {#{path => ~"/t/:tenant/mcp"}, #{~"tenant" => ~"b"}}
        ]
    ],
    ok = exit_and_wait(Pid),
    ?assertEqual(error, arizona_mcp_session_registry:lookup(Id, Key)).

%% The cap counts the declared route, whatever its path captured. The option
%% values are data, though a match pattern would read them as a wildcard.
count_spans_captured_values(_Config) ->
    Route = #{path => ~"/count/:t", extra => '_'},
    Other = Route#{extra => '$1'},
    {_, A} = start_opts(#{route_key => {Route, #{~"t" => ~"a"}}}),
    {_, B} = start_opts(#{route_key => {Route, #{~"t" => ~"b"}}}),
    {_, C} = start_opts(#{route_key => {Other, #{~"t" => ~"a"}}}),
    ?assertEqual(2, arizona_mcp_session_registry:count(Route)),
    ?assertEqual(1, arizona_mcp_session_registry:count(Other)),
    [ok = arizona_mcp_session:stop(Pid) || Pid <- [A, B, C]],
    ?assertEqual(0, arizona_mcp_session_registry:count(Route)).

idle_ttl_terminates(_Config) ->
    {Id, Pid} = start(100),
    Ref = erlang:monitor(process, Pid),
    receive
        {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(normal, Reason)
    after 5000 -> ct:fail(ttl_did_not_fire)
    end,
    ?assertEqual(error, arizona_mcp_session_registry:lookup(Id)).

ignores_unknown_messages(_Config) ->
    {Id, Pid} = start(60000),
    ok = gen_server:cast(Pid, some_cast),
    Pid ! some_info,
    %% The session shrugs off stray cast/info and keeps serving.
    ?assertEqual({ok, Pid}, arizona_mcp_session_registry:lookup(Id)),
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 1)).

notify_pushes_to_channel(_Config) ->
    {_Id, Pid} = start(60000),
    %% This test process plays the SSE channel and receives framed events.
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    ok = arizona_mcp_session:notify(Pid, ~"notifications/message", #{~"text" => ~"hi"}),
    receive
        {mcp_event, Frame} ->
            Bin = iolist_to_binary(Frame),
            ?assertNotEqual(nomatch, binary:match(Bin, ~"notifications/message")),
            ?assertNotEqual(nomatch, binary:match(Bin, ~"hi"))
    after 5000 -> ct:fail(no_event)
    end.

broadcast_reaches_subscribed_session(_Config) ->
    {_Id, Pid} = start(60000),
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    %% The fixture's channels/1 subscribed the session to mcp_test_channel.
    ok = arizona_mcp:broadcast(mcp_test_channel, ~"notifications/tools/list_changed", #{}),
    receive
        {mcp_event, Frame} ->
            ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Frame), ~"list_changed"))
    after 5000 -> ct:fail(no_broadcast)
    end.

resource_subscribe_receives_update(_Config) ->
    {_Id, Pid} = start(60000),
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    Uri = ~"mem://greeting",
    %% Dispatched in the session process, so the session joins the per-uri
    %% channel; a resource_updated/1 broadcast then reaches it. subscribe answers
    %% the MCP empty result.
    {reply, #{~"result" := #{}}} =
        arizona_mcp_session:dispatch(Pid, ~"resources/subscribe", #{~"uri" => Uri}, 1),
    ok = arizona_mcp:resource_updated(Uri),
    receive
        {mcp_event, Frame} ->
            Bin = iolist_to_binary(Frame),
            ?assertNotEqual(nomatch, binary:match(Bin, ~"notifications/resources/updated")),
            ?assertNotEqual(nomatch, binary:match(Bin, Uri))
    after 5000 -> ct:fail(no_update)
    end.

resource_unsubscribe_stops_updates(_Config) ->
    {_Id, Pid} = start(60000),
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    Uri = ~"mem://greeting",
    {reply, _} = arizona_mcp_session:dispatch(Pid, ~"resources/subscribe", #{~"uri" => Uri}, 1),
    {reply, _} = arizona_mcp_session:dispatch(Pid, ~"resources/unsubscribe", #{~"uri" => Uri}, 2),
    %% The synchronous unsubscribe has left the channel before we publish.
    ok = arizona_mcp:resource_updated(Uri),
    receive
        {mcp_event, _} -> ct:fail(unexpected_update)
    after 200 -> ok
    end.

resource_subscribe_idempotent(_Config) ->
    {_Id, Pid} = start(60000),
    Uri = ~"mem://greeting",
    %% A second subscribe to the same uri is idempotent (already_joined -> ok).
    {reply, #{~"result" := #{}}} =
        arizona_mcp_session:dispatch(Pid, ~"resources/subscribe", #{~"uri" => Uri}, 1),
    ?assertMatch(
        {reply, #{~"result" := #{}}},
        arizona_mcp_session:dispatch(Pid, ~"resources/subscribe", #{~"uri" => Uri}, 2)
    ).

resource_unsubscribe_without_subscribe(_Config) ->
    {_Id, Pid} = start(60000),
    %% Unsubscribing a uri that was never subscribed is a no-op (not_joined -> ok).
    ?assertMatch(
        {reply, #{~"result" := #{}}},
        arizona_mcp_session:dispatch(Pid, ~"resources/unsubscribe", #{~"uri" => ~"mem://never"}, 1)
    ).

log_filtered_by_default_level(_Config) ->
    {Id, Pid} = start(60000),
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    %% Default level is info: debug drops, info delivers. Casts are ordered, so
    %% the only event that arrives is the info one.
    ok = arizona_mcp:log(Id, debug, ~"should-drop"),
    ok = arizona_mcp:log(Id, info, ~"should-send"),
    receive
        {mcp_event, Frame} ->
            Bin = iolist_to_binary(Frame),
            ?assertNotEqual(nomatch, binary:match(Bin, ~"notifications/message")),
            ?assertNotEqual(nomatch, binary:match(Bin, ~"should-send")),
            ?assertEqual(nomatch, binary:match(Bin, ~"should-drop"))
    after 5000 -> ct:fail(no_log)
    end,
    no_more_events().

log_respects_set_level(_Config) ->
    {Id, Pid} = start(60000),
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    %% Raise the threshold to warning: info now drops, error delivers.
    {reply, #{~"result" := #{}}} =
        arizona_mcp_session:dispatch(Pid, ~"logging/setLevel", #{~"level" => ~"warning"}, 1),
    ok = arizona_mcp:log(Id, info, ~"info-drop"),
    ok = arizona_mcp:log(Id, error, ~"error-send"),
    receive
        {mcp_event, Frame} ->
            Bin = iolist_to_binary(Frame),
            ?assertNotEqual(nomatch, binary:match(Bin, ~"error-send")),
            ?assertEqual(nomatch, binary:match(Bin, ~"info-drop"))
    after 5000 -> ct:fail(no_log)
    end.

cancel_stops_streaming_tool(_Config) ->
    {_Id, Pid} = start(60000),
    ConnPid = self(),
    %% Start a blocking streaming tool in a worker, then cancel it by id.
    ok = arizona_mcp_session:start_streaming_tool(Pid, ~"block", #{}, 7, ~"tok", ConnPid),
    ok = arizona_mcp_session:cancel(Pid, 7),
    %% The POST loop (us) is told to stop and gets no result.
    receive
        mcp_cancelled -> ok
    after 5000 -> ct:fail(no_cancel)
    end,
    no_result(),
    %% The session survived the cancel and still serves.
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 8)).

cancel_unknown_id_is_noop(_Config) ->
    {_Id, Pid} = start(60000),
    %% A cancel that races past a request's completion (no in-flight stream for
    %% that id) is a silent no-op; the session keeps serving.
    ok = arizona_mcp_session:cancel(Pid, 999),
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 1)).

streaming_worker_crash_errors_conn(_Config) ->
    {_Id, Pid} = start(60000),
    ConnPid = self(),
    %% A streaming worker that dies without reporting done makes the session
    %% answer the POST loop with -32603, rather than leaving it hanging.
    ok = arizona_mcp_session:start_streaming_tool(Pid, ~"selfkill", #{}, 7, ~"tok", ConnPid),
    receive
        {mcp_result, Frame} ->
            Bin = iolist_to_binary(Frame),
            ?assertNotEqual(nomatch, binary:match(Bin, ~"\"code\":-32603"))
    after 5000 -> ct:fail(no_error_result)
    end.

%% A POST loop that dies with no disconnect to report cannot cancel its call, so
%% the session does: the worker dies, and its id and its place under the cap are
%% free again.
streaming_conn_death_cancels(_Config) ->
    {_Id, Pid} = start_opts(#{max_pending => 1}),
    Conn = spawn(timer, sleep, [infinity]),
    Worker = start_block(Pid, 7, Conn),
    WRef = erlang:monitor(process, Worker),
    ok = exit_and_wait(Conn),
    receive
        {'DOWN', WRef, process, Worker, killed} -> ok
    after 5000 -> ct:fail(worker_not_killed)
    end,
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 7)),
    _ = start_block(Pid, 7, self()),
    ok = arizona_mcp_session:stop(Pid).

%% A second request under the id of a running stream is refused, streaming or
%% not; the first stays tracked, so it is still cancellable and dies with the
%% session.
streaming_id_in_flight_refused(_Config) ->
    {_Id, Pid} = start(60000),
    Worker = start_block(Pid, 7, self()),
    ?assertMatch(
        {error, #{~"id" := 7, ~"error" := #{~"code" := -32600}}},
        arizona_mcp_session:start_streaming_tool(
            Pid, ~"block", #{watch => self()}, 7, ~"tok", self()
        )
    ),
    receive
        {block_started, _} -> ct:fail(second_stream_started)
    after 100 -> ok
    end,
    [
        ?assertMatch(
            {error, #{~"error" := #{~"code" := -32600}}},
            arizona_mcp_session:dispatch(Pid, Method, Params, 7)
        )
     || {Method, Params} <:- [
            {~"ping", #{}}, {~"resources/subscribe", #{~"uri" => ~"mem://dup"}}
        ]
    ],
    WRef = erlang:monitor(process, Worker),
    ok = arizona_mcp_session:cancel(Pid, 7),
    receive
        {'DOWN', WRef, process, Worker, killed} -> ok
    after 5000 -> ct:fail(worker_not_killed)
    end,
    %% The id is free once its request is done.
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 7)).

%% The same for a buffered request, running (7) or waiting its turn (8).
buffered_id_in_flight_refused(_Config) ->
    {_Id, Pid} = start(60000),
    Self = self(),
    Params = #{~"name" => ~"block", ~"arguments" => #{watch => Self}},
    _C1 = spawn(fun() ->
        Self ! {r1, arizona_mcp_session:dispatch(Pid, ~"tools/call", Params, 7)}
    end),
    receive
        {block_started, _} -> ok
    after 5000 -> ct:fail(block_did_not_start)
    end,
    _C2 = spawn(fun() -> Self ! {r2, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 8)} end),
    timer:sleep(50),
    [
        begin
            ?assertMatch(
                {error, #{~"error" := #{~"code" := -32600}}},
                arizona_mcp_session:dispatch(Pid, ~"ping", #{}, Id, 1000)
            ),
            ?assertMatch(
                {error, #{~"error" := #{~"code" := -32600}}},
                arizona_mcp_session:start_streaming_tool(
                    Pid, ~"block", #{}, Id, ~"tok", self()
                )
            )
        end
     || Id <- [7, 8]
    ],
    ok = arizona_mcp_session:cancel(Pid, 7),
    receive
        {r2, R2} -> ?assertMatch({reply, _}, R2)
    after 5000 -> ct:fail(queued_not_run)
    end.

%% A worker cancelled as it finished reports late, when its id may name a new
%% stream: that one stays tracked.
stale_streaming_done_ignored(_Config) ->
    {_Id, Pid} = start(60000),
    Worker = start_block(Pid, 7, self()),
    Pid ! {streaming_done, self(), 7},
    WRef = erlang:monitor(process, Worker),
    ok = arizona_mcp_session:cancel(Pid, 7),
    receive
        {'DOWN', WRef, process, Worker, killed} -> ok
    after 5000 -> ct:fail(worker_untracked)
    end.

%% `max_pending` caps the running streams too, apart from the buffered queue.
streaming_cap_rejects(_Config) ->
    {_Id, Pid} = start_opts(#{max_pending => 2}),
    _ = start_block(Pid, 1, self()),
    _ = start_block(Pid, 2, self()),
    ?assertMatch(
        {error, #{~"id" := 3, ~"error" := #{~"message" := ~"Session overloaded"}}},
        arizona_mcp_session:start_streaming_tool(Pid, ~"block", #{}, 3, ~"tok", self())
    ),
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 4)),
    ok = arizona_mcp_session:cancel(Pid, 1),
    _ = start_block(Pid, 3, self()),
    ok = arizona_mcp_session:stop(Pid).

notify_unencodable_is_dropped(_Config) ->
    {_Id, Pid} = start(60000),
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    %% A param binary that is not valid UTF-8 cannot be encoded, and a
    %% notification carries no id to answer with -32603. It is dropped: the
    %% session survives (crashing here would kill every request in flight on it)
    %% and burns no event id, so the next notification is still event 1.
    ok = arizona_mcp_session:notify(Pid, ~"notifications/message", #{~"text" => <<225>>}),
    ok = arizona_mcp_session:notify(Pid, ~"notifications/message", #{~"text" => ~"hi"}),
    Bin = recv_event(),
    ?assertNotEqual(nomatch, binary:match(Bin, ~"hi")),
    ?assertNotEqual(nomatch, binary:match(Bin, ~"id: 1\n")),
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 1)).

dispatch_bounded_timeout(_Config) ->
    {_Id, Pid} = start(60000),
    %% A buffered tool slower than the timeout frees the client with -32603 (the
    %% session keeps running it; the sleep tool finishes, so nothing leaks).
    Result = arizona_mcp_session:dispatch(Pid, ~"tools/call", #{~"name" => ~"sleep"}, 9, 50),
    ?assertMatch({error, #{~"error" := #{~"code" := -32603}}}, Result).

streaming_tool_holds_session(_Config) ->
    {_Id, Pid} = start(100),
    ConnPid = self(),
    %% A blocking streaming tool holds the session up past what the 100ms idle
    %% TTL would otherwise allow -- an in-flight stream is not idle-reaped.
    ok = arizona_mcp_session:start_streaming_tool(Pid, ~"block", #{}, 7, ~"tok", ConnPid),
    timer:sleep(250),
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 8)),
    %% Cancelling the last stream re-arms the idle timer, so the session is reaped.
    Ref = erlang:monitor(process, Pid),
    ok = arizona_mcp_session:cancel(Pid, 7),
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok
    after 5000 -> ct:fail(ttl_did_not_rearm)
    end.

terminate_kills_streaming_worker(_Config) ->
    {_Id, Pid} = start(60000),
    %% Stopping a session with an in-flight streaming worker kills the worker, so
    %% a blocking tool does not orphan and run forever.
    ok = arizona_mcp_session:start_streaming_tool(
        Pid, ~"block", #{watch => self()}, 7, ~"tok", self()
    ),
    Worker =
        receive
            {block_started, W} -> W
        after 5000 -> ct:fail(worker_did_not_start)
        end,
    WRef = erlang:monitor(process, Worker),
    ok = arizona_mcp_session:stop(Pid),
    receive
        {'DOWN', WRef, process, Worker, killed} -> ok
    after 5000 -> ct:fail(worker_not_killed)
    end.

buffered_dispatch_runs_in_worker(_Config) ->
    {_Id, Pid} = start(60000),
    %% A buffered tool runs in a worker, not the session process: the tool's
    %% pid is reported and differs from the session pid.
    Params = #{~"name" => ~"block", ~"arguments" => #{watch => self()}},
    Caller = spawn(fun() -> arizona_mcp_session:dispatch(Pid, ~"tools/call", Params, 7) end),
    Worker =
        receive
            {block_started, W} -> W
        after 5000 -> ct:fail(worker_did_not_start)
        end,
    ?assertNotEqual(Pid, Worker),
    ?assertNotEqual(Caller, Worker),
    %% The session stays responsive while the buffered tool blocks: a cancel is
    %% served and frees the caller with a -32603.
    ok = arizona_mcp_session:cancel(Pid, 7),
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 8)).

buffered_dispatch_survives_short_ttl(_Config) ->
    {_Id, Pid} = start(100),
    %% An actively-served buffered request holds the session open, like an
    %% in-flight streaming request: with session_ttl_ms (100) below the tool's
    %% runtime (the sleep tool, 300ms), the request must complete rather than
    %% the session being idle-reaped mid-run ("Session ended" to its caller).
    Result = arizona_mcp_session:dispatch(Pid, ~"tools/call", #{~"name" => ~"sleep"}, 7),
    ?assertMatch(
        {reply, #{~"result" := #{~"content" := [#{~"text" := ~"slept"}]}}}, Result
    ),
    %% With the dispatch done and nothing else holding it, the idle timer
    %% re-arms and the session is reaped.
    Ref = erlang:monitor(process, Pid),
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok
    after 5000 -> ct:fail(ttl_did_not_rearm)
    end.

%% The idle timer fires while a request already sits in the session's mailbox.
%% Serving it cancels the timer, but the expiry is already queued behind it; that
%% stale expiry must not reap the session the request is now holding open.
stale_ttl_expiry_spares_active_session(_Config) ->
    {_Id, Pid} = start(500),
    ok = sys:suspend(Pid),
    Self = self(),
    Caller = spawn(fun() ->
        Result = arizona_mcp_session:dispatch(Pid, ~"tools/call", #{~"name" => ~"sleep"}, 7),
        Self ! {result, self(), Result}
    end),
    %% Resume only once the mailbox holds the request with the expiry behind it,
    %% the order a refresh_ttl/1 cancel cannot flush; waiting on that rather than
    %% on a sleep keeps the race the test is about from depending on timing.
    ?assertEqual([dispatch, expiry], await_mailbox(Pid, [dispatch, expiry], 5000)),
    ok = sys:resume(Pid),
    receive
        {result, Caller, Result} ->
            ?assertMatch(
                {reply, #{~"result" := #{~"content" := [#{~"text" := ~"slept"}]}}}, Result
            )
    after 5000 -> ct:fail(no_result)
    end.

%% Poll `Pid`'s mailbox until it holds the `Kinds` of message (in any order),
%% then return them in mailbox order.
await_mailbox(Pid, Kinds, Timeout) when Timeout =< 0 ->
    ct:fail({mailbox_never_held, Kinds, erlang:process_info(Pid, messages)});
await_mailbox(Pid, Kinds, Timeout) ->
    {messages, Msgs} = erlang:process_info(Pid, messages),
    Seen = [Kind || Msg <- Msgs, Kind <- [message_kind(Msg)], lists:member(Kind, Kinds)],
    case lists:sort(Seen) =:= lists:sort(Kinds) of
        true ->
            Seen;
        false ->
            timer:sleep(10),
            await_mailbox(Pid, Kinds, Timeout - 10)
    end.

message_kind({'$gen_call', _From, {dispatch, _Method, _Params, _Id}}) -> dispatch;
message_kind({timeout, _Ref, session_ttl_expired}) -> expiry;
message_kind(_Other) -> other.

buffered_cancel_frees_caller(_Config) ->
    {_Id, Pid} = start(60000),
    Self = self(),
    %% A blocking buffered tool from another process; cancelling it by id frees
    %% that caller with a -32603 and leaves the session serving.
    Params = #{~"name" => ~"block", ~"arguments" => #{watch => Self}},
    _Caller = spawn(fun() ->
        Result = arizona_mcp_session:dispatch(Pid, ~"tools/call", Params, 7),
        Self ! {caller_result, Result}
    end),
    receive
        {block_started, _W} -> ok
    after 5000 -> ct:fail(block_did_not_start)
    end,
    ok = arizona_mcp_session:cancel(Pid, 7),
    receive
        {caller_result, R} -> ?assertMatch({error, #{~"error" := #{~"code" := -32603}}}, R)
    after 5000 -> ct:fail(caller_not_freed)
    end,
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 8)).

buffered_worker_crash_frees_caller(_Config) ->
    {_Id, Pid} = start(60000),
    %% An untrappable worker death (the tool kills itself, bypassing the crash
    %% guard) frees the caller with a -32603 rather than hanging it.
    R = arizona_mcp_session:dispatch(Pid, ~"tools/call", #{~"name" => ~"selfkill"}, 7),
    ?assertMatch({error, #{~"error" := #{~"code" := -32603}}}, R),
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 8)).

buffered_block_does_not_wedge_session(_Config) ->
    {_Id, Pid} = start(100),
    Self = self(),
    %% A never-returning buffered tool does not wedge the session process (the
    %% tool runs in a worker), and -- like an in-flight streaming request -- an
    %% actively-served buffered request holds the session open past the 100ms
    %% idle TTL rather than being reaped mid-run.
    Params = #{~"name" => ~"block", ~"arguments" => #{watch => Self}},
    _Caller = spawn(fun() ->
        Result = arizona_mcp_session:dispatch(Pid, ~"tools/call", Params, 7),
        Self ! {caller_result, Result}
    end),
    Worker =
        receive
            {block_started, W} -> W
        after 5000 -> ct:fail(block_did_not_start)
        end,
    timer:sleep(250),
    ?assert(is_process_alive(Pid)),
    %% Cancelling the stuck request kills its worker, frees its caller, and
    %% re-arms the idle timer, so the session is then reaped.
    SRef = erlang:monitor(process, Pid),
    WRef = erlang:monitor(process, Worker),
    ok = arizona_mcp_session:cancel(Pid, 7),
    receive
        {caller_result, R} -> ?assertMatch({error, #{~"error" := #{~"code" := -32603}}}, R)
    after 5000 -> ct:fail(caller_not_freed)
    end,
    receive
        {'DOWN', WRef, process, Worker, killed} -> ok
    after 5000 -> ct:fail(worker_not_killed)
    end,
    receive
        {'DOWN', SRef, process, Pid, normal} -> ok
    after 5000 -> ct:fail(ttl_did_not_rearm)
    end.

buffered_requests_serialize(_Config) ->
    {_Id, Pid} = start(60000),
    Self = self(),
    %% A first buffered tool blocks, holding the single worker slot.
    P1 = #{~"name" => ~"block", ~"arguments" => #{watch => Self}},
    _C1 = spawn(fun() ->
        R1 = arizona_mcp_session:dispatch(Pid, ~"tools/call", P1, 7),
        Self ! {r1, R1}
    end),
    receive
        {block_started, _} -> ok
    after 5000 -> ct:fail(block_did_not_start)
    end,
    %% A second request queues behind it -- one worker at a time, so it must not
    %% run while the first blocks.
    _C2 = spawn(fun() ->
        R2 = arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 8),
        Self ! {r2, R2}
    end),
    receive
        {r2, _} -> ct:fail(ran_out_of_order)
    after 300 -> ok
    end,
    %% Cancelling the first frees the slot, so the queued request then runs.
    ok = arizona_mcp_session:cancel(Pid, 7),
    receive
        {r1, R1} -> ?assertMatch({error, #{~"error" := #{~"code" := -32603}}}, R1)
    after 5000 -> ct:fail(first_not_freed)
    end,
    receive
        {r2, R2} -> ?assertMatch({reply, _}, R2)
    after 5000 -> ct:fail(queued_not_run)
    end.

cancel_queued_buffered_request(_Config) ->
    {_Id, Pid} = start(60000),
    Self = self(),
    P1 = #{~"name" => ~"block", ~"arguments" => #{watch => Self}},
    _C1 = spawn(fun() ->
        R1 = arizona_mcp_session:dispatch(Pid, ~"tools/call", P1, 7),
        Self ! {r1, R1}
    end),
    receive
        {block_started, _} -> ok
    after 5000 -> ct:fail(block_did_not_start)
    end,
    _C2 = spawn(fun() ->
        R2 = arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 8),
        Self ! {r2, R2}
    end),
    %% Let the second request enqueue, then cancel it while it is still queued
    %% (not the active one); its caller is freed with a -32603.
    timer:sleep(50),
    ok = arizona_mcp_session:cancel(Pid, 8),
    receive
        {r2, R2} -> ?assertMatch({error, #{~"error" := #{~"code" := -32603}}}, R2)
    after 5000 -> ct:fail(queued_not_cancelled)
    end,
    %% The active (blocking) request is untouched; cancel it to clean up.
    ok = arizona_mcp_session:cancel(Pid, 7),
    receive
        {r1, _} -> ok
    after 5000 -> ct:fail(active_not_freed)
    end.

buffered_queue_cap_rejects(_Config) ->
    {_Id, Pid} = start_opts(#{max_pending => 1}),
    Self = self(),
    %% Occupy the single worker slot with a blocking tool.
    P1 = #{~"name" => ~"block", ~"arguments" => #{watch => Self}},
    _C1 = spawn(fun() ->
        R1 = arizona_mcp_session:dispatch(Pid, ~"tools/call", P1, 7),
        Self ! {r1, R1}
    end),
    receive
        {block_started, _} -> ok
    after 5000 -> ct:fail(block_did_not_start)
    end,
    %% One queued request fills the cap (max_pending = 1).
    _C2 = spawn(fun() ->
        R2 = arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 8),
        Self ! {r2, R2}
    end),
    timer:sleep(50),
    %% A further buffered request is rejected: the queue is full.
    R3 = arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 9),
    ?assertMatch({error, #{~"error" := #{~"code" := -32603}}}, R3),
    %% Cancelling the blocker drains the queued (not rejected) request.
    ok = arizona_mcp_session:cancel(Pid, 7),
    receive
        {r2, R2} -> ?assertMatch({reply, _}, R2)
    after 5000 -> ct:fail(queued_not_run)
    end.

buffered_timeout_frees_queue_slot(_Config) ->
    {_Id, Pid} = start_opts(#{max_pending => 1}),
    Self = self(),
    %% Occupy the single worker slot with a blocking tool.
    P1 = #{~"name" => ~"block", ~"arguments" => #{watch => Self}},
    _C1 = spawn(fun() ->
        R1 = arizona_mcp_session:dispatch(Pid, ~"tools/call", P1, 7),
        Self ! {r1, R1}
    end),
    receive
        {block_started, _} -> ok
    after 5000 -> ct:fail(block_did_not_start)
    end,
    %% A queued request whose caller times out is dropped: it neither runs later
    %% for a caller that is gone nor keeps holding the only pending slot.
    R2 = arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 8, 100),
    ?assertMatch({error, #{~"error" := #{~"message" := ~"Request timed out"}}}, R2),
    %% Let the drop land, then take the freed slot: the next request queues (and
    %% times out on the same blocker) instead of being rejected as overloaded.
    timer:sleep(50),
    R3 = arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 9, 100),
    ?assertMatch({error, #{~"error" := #{~"message" := ~"Request timed out"}}}, R3),
    %% Free the blocking request's caller to clean up.
    ok = arizona_mcp_session:cancel(Pid, 7),
    receive
        {r1, _} -> ok
    after 5000 -> ct:fail(active_not_freed)
    end.

keepalive_pings_channel(_Config) ->
    {_Id, Pid} = start_opts(#{keepalive_ms => 50}),
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    %% With keep-alive enabled, the attached channel receives a periodic comment.
    receive
        {mcp_event, Frame} ->
            ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Frame), ~"keepalive"))
    after 5000 -> ct:fail(no_keepalive)
    end.

keepalive_off_when_infinity(_Config) ->
    {_Id, Pid} = start(60000),
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    %% keepalive_ms = infinity (the helper default) disables it: no comment.
    receive
        {mcp_event, _} -> ct:fail(unexpected_keepalive)
    after 200 -> ok
    end.

keepalive_stops_on_detach(_Config) ->
    {_Id, Pid} = start_opts(#{keepalive_ms => 50}),
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    receive
        {mcp_event, _} -> ok
    after 5000 -> ct:fail(no_keepalive)
    end,
    ok = arizona_mcp_session:detach_channel(Pid, self()),
    %% A sync dispatch flushes the detach cast; after it, the timer is cancelled,
    %% so no further comments arrive.
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 1)),
    flush_events(),
    receive
        {mcp_event, _} -> ct:fail(keepalive_after_detach)
    after 200 -> ok
    end.

notify_without_channel_is_noop(_Config) ->
    {_Id, Pid} = start(60000),
    ok = arizona_mcp_session:notify(Pid, ~"notifications/message", #{}),
    receive
        {mcp_event, _} -> ct:fail(unexpected_event)
    after 100 -> ok
    end,
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 1)).

notify_unknown_session_is_noop(_Config) ->
    %% arizona_mcp:notify/3 to an unknown session id is a silent no-op.
    ?assertEqual(ok, arizona_mcp:notify(~"no-such-session", ~"notifications/message", #{})).

log_unknown_session_is_noop(_Config) ->
    %% arizona_mcp:log/3 to an unknown session id is a silent no-op.
    ?assertEqual(ok, arizona_mcp:log(~"no-such-session", info, ~"x")).

detach_re_enables_attach(_Config) ->
    {_Id, Pid} = start(60000),
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    ?assertEqual(
        {error, already_attached}, arizona_mcp_session:attach_channel(Pid, self(), undefined)
    ),
    ok = arizona_mcp_session:detach_channel(Pid, self()),
    %% detach is a cast; a synchronous dispatch flushes it before we re-attach.
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 1)),
    ?assertEqual(ok, arizona_mcp_session:attach_channel(Pid, self(), undefined)).

channel_cancels_idle_ttl(_Config) ->
    {_Id, Pid} = start(100),
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    %% A live channel keeps the session up past what the idle TTL would allow.
    timer:sleep(250),
    ?assertMatch({reply, _}, arizona_mcp_session:dispatch(Pid, ~"ping", #{}, 1)).

detach_re_arms_ttl(_Config) ->
    {_Id, Pid} = start(100),
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    ok = arizona_mcp_session:detach_channel(Pid, self()),
    Ref = erlang:monitor(process, Pid),
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok
    after 5000 -> ct:fail(ttl_did_not_rearm)
    end.

replay_after_last_event_id(_Config) ->
    {_Id, Pid} = start(60000),
    %% Two events emitted with no channel attached: they buffer.
    ok = arizona_mcp_session:notify(Pid, ~"notifications/message", #{~"n" => 1}),
    ok = arizona_mcp_session:notify(Pid, ~"notifications/message", #{~"n" => 2}),
    %% Resume from event 1: only event 2 (id 2) replays, carrying its id.
    ok = arizona_mcp_session:attach_channel(Pid, self(), ~"1"),
    Frame = recv_event(),
    ?assertNotEqual(nomatch, binary:match(Frame, ~"\"n\":2")),
    ?assertNotEqual(nomatch, binary:match(Frame, ~"id: 2")),
    no_more_events().

replay_buffer_evicts_oldest(_Config) ->
    {_Id, Pid} = start(60000, 2),
    ok = arizona_mcp_session:notify(Pid, ~"notifications/message", #{~"n" => 1}),
    ok = arizona_mcp_session:notify(Pid, ~"notifications/message", #{~"n" => 2}),
    ok = arizona_mcp_session:notify(Pid, ~"notifications/message", #{~"n" => 3}),
    %% A 2-deep buffer keeps events 2 and 3; event 1 was evicted.
    ok = arizona_mcp_session:attach_channel(Pid, self(), ~"0"),
    Second = recv_event(),
    Third = recv_event(),
    ?assertNotEqual(nomatch, binary:match(Second, ~"\"n\":2")),
    ?assertNotEqual(nomatch, binary:match(Third, ~"\"n\":3")),
    no_more_events().

fresh_attach_no_replay(_Config) ->
    {_Id, Pid} = start(60000),
    ok = arizona_mcp_session:notify(Pid, ~"notifications/message", #{~"n" => 1}),
    %% A fresh attach (no Last-Event-ID) replays nothing.
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    no_more_events().

terminate_calls_app(_Config) ->
    Id = integer_to_binary(erlang:unique_integer([positive])),
    %% Thread a watcher pid through the handler state; the fixture's
    %% terminate/2 signals it on teardown.
    Session = #{
        mod => arizona_mcp_test_server,
        state => #{terminate_pid => self()},
        caps => #{tools => #{}},
        page_size => 50,
        log_min_severity => 1
    },
    SessionOpts = #{
        ttl_ms => 60000,
        buffer_max => 256,
        max_pending => 100,
        keepalive_ms => infinity,
        route_key => {~"/test", #{}}
    },
    {ok, Pid} = arizona_mcp_sup:start_session(Id, Session, SessionOpts),
    ok = arizona_mcp_session:stop(Pid),
    receive
        {mcp_terminated, _Reason} -> ok
    after 5000 -> ct:fail(terminate_not_called)
    end.

supervisor_shutdown_runs_terminate(_Config) ->
    %% A supervisor shutdown reaches the session as a trappable exit signal --
    %% the session must trap exits so gen_server runs terminate/2 (killing its
    %% workers, running the app's Mod:terminate/2, dropping the registry row)
    %% instead of dying silently and orphaning its workers for the node's life.
    Id = integer_to_binary(erlang:unique_integer([positive])),
    Session = #{
        mod => arizona_mcp_test_server,
        state => #{terminate_pid => self()},
        caps => #{tools => #{}},
        page_size => 50,
        log_min_severity => 1
    },
    SessionOpts = #{
        ttl_ms => 60000,
        buffer_max => 256,
        max_pending => 100,
        keepalive_ms => infinity,
        route_key => {~"/test", #{}}
    },
    {ok, Pid} = arizona_mcp_sup:start_session(Id, Session, SessionOpts),
    ok = arizona_mcp_session:start_streaming_tool(
        Pid, ~"block", #{watch => self()}, 7, ~"tok", self()
    ),
    Worker =
        receive
            {block_started, W} -> W
        after 5000 -> ct:fail(worker_did_not_start)
        end,
    WRef = erlang:monitor(process, Worker),
    ok = supervisor:terminate_child(arizona_mcp_sup, Pid),
    receive
        {mcp_terminated, shutdown} -> ok
    after 5000 -> ct:fail(terminate_not_run)
    end,
    receive
        {'DOWN', WRef, process, Worker, killed} -> ok
    after 5000 -> ct:fail(worker_orphaned)
    end,
    ?assertEqual(error, arizona_mcp_session_registry:lookup(Id)).

terminate_releases_streaming_conn(_Config) ->
    {_Id, Pid} = start(60000),
    %% A DELETE mid-stream must tell the POST loop (us) to stop: the worker
    %% dying alone leaves the conn waiting on a result that never comes, since
    %% the loop only stops on {mcp_result, _} / mcp_cancelled / disconnect.
    ok = arizona_mcp_session:start_streaming_tool(Pid, ~"block", #{}, 7, ~"tok", self()),
    ok = arizona_mcp_session:stop(Pid),
    receive
        mcp_cancelled -> ok
    after 5000 -> ct:fail(conn_not_released)
    end,
    no_result().

terminate_releases_channel(_Config) ->
    {_Id, Pid} = start(60000),
    %% The GET channel loop only stops on client disconnect; a session teardown
    %% must release it too.
    ok = arizona_mcp_session:attach_channel(Pid, self(), undefined),
    ok = arizona_mcp_session:stop(Pid),
    receive
        mcp_session_closed -> ok
    after 5000 -> ct:fail(channel_not_released)
    end.

session_kill_reaps_workers(_Config) ->
    {_Id, Pid} = start(60000),
    %% An untrappable kill of the session skips terminate/2 entirely; the
    %% worker link is then what reaps the tool, instead of orphaning it for
    %% the life of the node.
    ok = arizona_mcp_session:start_streaming_tool(
        Pid, ~"block", #{watch => self()}, 7, ~"tok", self()
    ),
    Worker =
        receive
            {block_started, W} -> W
        after 5000 -> ct:fail(worker_did_not_start)
        end,
    WRef = erlang:monitor(process, Worker),
    exit(Pid, kill),
    receive
        {'DOWN', WRef, process, Worker, killed} -> ok
    after 5000 -> ct:fail(worker_orphaned)
    end.

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

%% Start a blocking streaming call fed to `Conn`, returning its worker.
start_block(Pid, Id, Conn) ->
    ok = arizona_mcp_session:start_streaming_tool(
        Pid, ~"block", #{watch => self()}, Id, ~"tok", Conn
    ),
    receive
        {block_started, Worker} -> Worker
    after 5000 -> ct:fail(worker_did_not_start)
    end.

exit_and_wait(Pid) ->
    Ref = erlang:monitor(process, Pid),
    true = exit(Pid, kill),
    receive
        {'DOWN', Ref, process, Pid, _} -> ok
    after 5000 -> ct:fail(still_alive)
    end.

no_more_events() ->
    receive
        {mcp_event, _} -> ct:fail(unexpected_event)
    after 100 -> ok
    end.

%% Assert no streaming result frame follows (a cancelled request gets none).
no_result() ->
    receive
        {mcp_result, _} -> ct:fail(unexpected_result)
    after 100 -> ok
    end.

%% Dispatch the `count` tool with Args; return {IsError, CounterText} from the
%% reply so a test can assert both the in-band error flag and the value.
count_call(Pid, Id, Args) ->
    Params = #{~"name" => ~"count", ~"arguments" => Args},
    {reply, #{~"result" := #{~"content" := [#{~"text" := Text}], ~"isError" := IsError}}} =
        arizona_mcp_session:dispatch(Pid, ~"tools/call", Params, Id),
    {IsError, Text}.

%% Read the stateful `mem://counter` resource and return its counter text.
read_counter(Pid, Id) ->
    {reply, #{~"result" := #{~"contents" := [#{~"text" := Text}]}}} =
        arizona_mcp_session:dispatch(Pid, ~"resources/read", #{~"uri" => ~"mem://counter"}, Id),
    Text.

%% Get the stateful `count` prompt and return its message counter text. The
%% message keeps atom keys until the JSON encode at the transport boundary.
get_counter(Pid, Id) ->
    {reply, #{~"result" := #{~"messages" := [#{content := #{text := Text}}]}}} =
        arizona_mcp_session:dispatch(Pid, ~"prompts/get", #{~"name" => ~"count"}, Id),
    Text.

start(TtlMs) ->
    start(TtlMs, 256).

start(TtlMs, BufferMax) ->
    start_opts(#{ttl_ms => TtlMs, buffer_max => BufferMax}).

%% Start a session with `Overrides` merged over the default opts, so a test can
%% set just the knob it exercises (e.g. `max_pending`, `keepalive_ms`).
start_opts(Overrides) ->
    Id = integer_to_binary(erlang:unique_integer([positive])),
    {ok, Pid} = arizona_mcp_sup:start_session(Id, session(), opts(Overrides)),
    {Id, Pid}.

opts(Overrides) ->
    Base = #{
        ttl_ms => 60000,
        buffer_max => 256,
        max_pending => 100,
        keepalive_ms => infinity,
        route_key => {~"/test", #{}}
    },
    maps:merge(Base, Overrides).

recv_event() ->
    receive
        {mcp_event, Frame} -> iolist_to_binary(Frame)
    after 5000 -> ct:fail(no_event)
    end.

flush_events() ->
    receive
        {mcp_event, _} -> flush_events()
    after 0 -> ok
    end.

session() ->
    #{
        mod => arizona_mcp_test_server,
        state => #{},
        caps => #{
            tools => #{}, resources => #{}, prompts => #{}, logging => #{}, completions => #{}
        },
        page_size => 50,
        log_min_severity => 1
    }.
