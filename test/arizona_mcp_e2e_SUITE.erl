-module(arizona_mcp_e2e_SUITE).
-include_lib("stdlib/include/assert.hrl").
-include_lib("common_test/include/ct.hrl").

-export([all/0, groups/0]).
-export([init_per_suite/1, end_per_suite/1]).
-export([init_per_group/2, end_per_group/2]).
-export([
    post_initialize/1,
    post_tools_list/1,
    post_tools_call/1,
    post_streaming_progress/1,
    post_progress_without_accept_buffered/1,
    post_streaming_non_object_arguments_invalid_params/1,
    stateless_subscribe_joins_nothing/1,
    post_fractional_id_invalid_request/1,
    stateless_disconnect_kills_worker/1,
    stateless_conn_kill_kills_worker/1,
    post_tools_list_paginates/1,
    post_resources_read/1,
    post_resources_templates_list/1,
    post_completion_complete/1,
    post_prompts_get/1,
    get_returns_405/1,
    post_disallowed_origin_403/1,
    session_initialize_returns_id/1,
    session_request_uses_session/1,
    session_delete/1,
    session_unknown_id_404/1,
    session_missing_id/1,
    session_delete_without_id/1,
    session_tool_crash_survives/1,
    session_tool_unencodable_survives/1,
    session_get_without_id_400/1,
    session_channel_receives_push/1,
    session_resource_subscribe_pushes_update/1,
    session_set_level_filters_log/1,
    session_second_channel_409/1,
    session_survives_channel_disconnect/1,
    session_resumes_with_last_event_id/1,
    session_streaming_progress/1,
    session_cancel_stops_stream/1,
    session_disconnect_cancels_stream/1,
    session_delete_releases_streaming_post/1,
    session_death_releases_streaming_post/1,
    session_delete_releases_channel_get/1,
    session_buffered_cancel_frees_request/1,
    session_max_sessions_503/1,
    session_of_another_route_404/1,
    session_of_another_tenant_404/1,
    session_url_spellings_are_one_route/1,
    session_survives_route_recompile/1,
    session_stream_id_in_flight_refused/1,
    auth_missing_token_401/1,
    auth_valid_token_ok/1,
    session_init_crash_internal_error/1,
    stateless_streaming_init_crash_internal_error/1
]).

%% The `auth` hook of `/t/:tenant/mcp`.
-export([tenant_auth/1]).

-define(LISTENER, arizona_mcp_e2e).
-define(ALLOWED_ORIGIN, ~"http://localhost:3000").
-define(BLOCK_WATCH, arizona_mcp_e2e_block_watch).

%% Every case runs on each adapter, through its conformance driver.
all() ->
    [{group, roadrunner}, {group, cowboy}, {group, cowboy_mounted}].

groups() ->
    [{roadrunner, [], cases()}, {cowboy, [], cases()}, {cowboy_mounted, [], cases()}].

cases() ->
    [
        post_initialize,
        post_tools_list,
        post_tools_call,
        post_streaming_progress,
        post_progress_without_accept_buffered,
        post_streaming_non_object_arguments_invalid_params,
        stateless_subscribe_joins_nothing,
        post_fractional_id_invalid_request,
        stateless_disconnect_kills_worker,
        stateless_conn_kill_kills_worker,
        post_tools_list_paginates,
        post_resources_read,
        post_resources_templates_list,
        post_completion_complete,
        post_prompts_get,
        get_returns_405,
        post_disallowed_origin_403,
        session_initialize_returns_id,
        session_request_uses_session,
        session_delete,
        session_unknown_id_404,
        session_missing_id,
        session_delete_without_id,
        session_tool_crash_survives,
        session_tool_unencodable_survives,
        session_get_without_id_400,
        session_channel_receives_push,
        session_resource_subscribe_pushes_update,
        session_set_level_filters_log,
        session_second_channel_409,
        session_survives_channel_disconnect,
        session_resumes_with_last_event_id,
        session_streaming_progress,
        session_cancel_stops_stream,
        session_disconnect_cancels_stream,
        session_delete_releases_streaming_post,
        session_death_releases_streaming_post,
        session_delete_releases_channel_get,
        session_buffered_cancel_frees_request,
        session_max_sessions_503,
        session_of_another_route_404,
        session_of_another_tenant_404,
        session_url_spellings_are_one_route,
        session_survives_route_recompile,
        session_stream_id_in_flight_refused,
        auth_missing_token_401,
        auth_valid_token_ok,
        session_init_crash_internal_error,
        stateless_streaming_init_crash_internal_error
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(arizona),
    Config.

end_per_suite(_Config) ->
    _ = application:stop(arizona),
    ok.

init_per_group(Group, Config) ->
    Driver = driver(Group),
    Auth = fun(Req) ->
        case arizona_req:headers(Req) of
            {#{~"authorization" := ~"Bearer let-me-in"}, _Req} -> ok;
            _ -> {reject, 401}
        end
    end,
    Routes = [
        {mcp, ~"/mcp", arizona_mcp_test_server, #{origins => [?ALLOWED_ORIGIN]}},
        {mcp, ~"/mcp-session", arizona_mcp_test_server, #{
            origins => [?ALLOWED_ORIGIN],
            sessions => true
        }},
        {mcp, ~"/mcp-auth", arizona_mcp_test_server, #{
            origins => [?ALLOWED_ORIGIN],
            auth => Auth
        }},
        {mcp, ~"/mcp-crash", arizona_mcp_crashing_server, #{origins => [?ALLOWED_ORIGIN]}},
        {mcp, ~"/mcp-session-crash", arizona_mcp_crashing_server, #{
            origins => [?ALLOWED_ORIGIN],
            sessions => true
        }},
        {mcp, ~"/mcp-unencodable", arizona_mcp_unencodable_server, #{
            origins => [?ALLOWED_ORIGIN],
            sessions => true
        }},
        {mcp, ~"/mcp-paged", arizona_mcp_test_server, #{
            origins => [?ALLOWED_ORIGIN],
            page_size => 2
        }},
        {mcp, ~"/mcp-capped", arizona_mcp_test_server, #{
            origins => [?ALLOWED_ORIGIN],
            sessions => true,
            max_sessions => 1
        }},
        {mcp, ~"/mcp-private", arizona_mcp_test_server, #{
            sessions => true,
            auth => Auth
        }},
        {mcp, ~"/t/:tenant/mcp", arizona_mcp_test_server, #{
            sessions => true,
            max_sessions => 2,
            auth => {?MODULE, tenant_auth}
        }}
    ],
    {ok, Port} = arizona_conformance_driver:start(Driver, ?LISTENER, Routes, #{}),
    [{driver, Driver}, {port, Port} | Config].

end_per_group(_Group, Config) ->
    ok = arizona_conformance_driver:stop(?config(driver, Config), ?LISTENER).

driver(roadrunner) -> arizona_conformance_roadrunner;
driver(cowboy) -> arizona_conformance_cowboy;
driver(cowboy_mounted) -> arizona_conformance_cowboy_mounted.

%% --------------------------------------------------------------------
%% Tests
%% --------------------------------------------------------------------

post_initialize(Config) ->
    Body =
        ~"""
    {"jsonrpc":"2.0","id":1,"method":"initialize",
     "params":{"protocolVersion":"2025-06-18","capabilities":{},
               "clientInfo":{"name":"ct","version":"1"}}}
    """,
    Resp = post(Config, "/mcp", [], Body),
    ?assertEqual(200, status_code(Resp)),
    ?assertNotEqual(nomatch, binary:match(headers(Resp), ~"application/json")),
    #{~"result" := Result} = body_json(Resp),
    ?assertEqual(~"2025-06-18", maps:get(~"protocolVersion", Result)),
    ?assertEqual(
        #{~"name" => ~"arizona_test", ~"version" => ~"0.1.0"},
        maps:get(~"serverInfo", Result)
    ).

post_tools_list(Config) ->
    Body =
        ~"""
    {"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}
    """,
    Resp = post(Config, "/mcp", [], Body),
    ?assertEqual(200, status_code(Resp)),
    #{~"result" := #{~"tools" := Tools}} = body_json(Resp),
    Names = [maps:get(~"name", T) || T <- Tools],
    ?assert(lists:member(~"add", Names)),
    [Add | _] = Tools,
    ?assert(maps:is_key(~"inputSchema", Add)).

post_tools_call(Config) ->
    Body =
        ~"""
    {"jsonrpc":"2.0","id":3,"method":"tools/call",
     "params":{"name":"add","arguments":{"a":2,"b":3}}}
    """,
    Resp = post(Config, "/mcp", [], Body),
    ?assertEqual(200, status_code(Resp)),
    #{~"result" := Result} = body_json(Resp),
    ?assertEqual(
        #{~"content" => [#{~"type" => ~"text", ~"text" => ~"5"}], ~"isError" => false},
        Result
    ).

post_streaming_progress(Config) ->
    %% A token-bearing tools/call answers its POST as an SSE stream: the
    %% progress notifications (carrying the client's token) arrive before the
    %% result. Stateless mode runs the tool in a conn-side worker.
    Body =
        ~"""
    {"jsonrpc":"2.0","id":8,"method":"tools/call",
     "params":{"name":"progress","arguments":{},"_meta":{"progressToken":"tok-1"}}}
    """,
    Data = post_stream_until(Config, "/mcp", [], Body, ~"\"done\""),
    ?assertNotEqual(nomatch, binary:match(Data, ~"text/event-stream")),
    ?assertNotEqual(nomatch, binary:match(Data, ~"notifications/progress")),
    ?assertNotEqual(nomatch, binary:match(Data, ~"\"progressToken\":\"tok-1\"")),
    ?assertNotEqual(nomatch, binary:match(Data, ~"step 1")),
    ?assertNotEqual(nomatch, binary:match(Data, ~"step 2")),
    %% The progress events precede the final result on the wire.
    {Step1, _} = binary:match(Data, ~"step 1"),
    {Done, _} = binary:match(Data, ~"\"done\""),
    ?assert(Step1 < Done).

post_progress_without_accept_buffered(Config) ->
    %% A token-bearing tools/call from a client that does NOT accept SSE (no
    %% `Accept: text/event-stream`) falls back to a buffered JSON reply: the tool
    %% still runs, the progress notifications are simply dropped.
    Body =
        ~"""
    {"jsonrpc":"2.0","id":10,"method":"tools/call",
     "params":{"name":"progress","arguments":{},"_meta":{"progressToken":"tok-2"}}}
    """,
    Resp = post(Config, "/mcp", [], Body),
    ?assertEqual(200, status_code(Resp)),
    ?assertNotEqual(nomatch, binary:match(headers(Resp), ~"application/json")),
    #{~"result" := Result} = body_json(Resp),
    ?assertEqual(
        #{~"content" => [#{~"type" => ~"text", ~"text" => ~"done"}], ~"isError" => false},
        Result
    ).

%% A token-bearing tools/call whose `arguments` is not an object is rejected
%% (-32602) like a buffered one, instead of starting a streaming worker that
%% hands the tool a non-map.
post_streaming_non_object_arguments_invalid_params(Config) ->
    Body =
        ~"""
    {"jsonrpc":"2.0","id":12,"method":"tools/call",
     "params":{"name":"progress","arguments":"oops","_meta":{"progressToken":"tok-3"}}}
    """,
    Data = post_stream_until(Config, "/mcp", [], Body, ~"must be an object"),
    ?assertNotEqual(nomatch, binary:match(Data, ~"-32602")),
    ?assertEqual(nomatch, binary:match(Data, ~"notifications/progress")).

%% A stateless subscribe has no channel to deliver on. It is accepted but joins
%% nothing: joining as the request's process would subscribe the connection,
%% which a keep-alive connection keeps alive past the request.
stateless_subscribe_joins_nothing(Config) ->
    Uri = ~"mem://stateless-subscribe",
    Body = iolist_to_binary(
        json:encode(#{
            ~"jsonrpc" => ~"2.0",
            ~"id" => 13,
            ~"method" => ~"resources/subscribe",
            ~"params" => #{~"uri" => Uri}
        })
    ),
    Sock = keep_alive_post(Config, "/mcp", Body),
    Data = recv_until(Sock, ~"\"result\":{}", 5000),
    Subscribers = arizona_pubsub:subscribers({mcp_resource, Uri}),
    ok = gen_tcp:close(Sock),
    ?assertNotEqual(nomatch, binary:match(Data, ~"200 OK")),
    ?assertEqual([], Subscribers).

post_fractional_id_invalid_request(Config) ->
    %% A fractional id is not an MCP request id. The client still expects an
    %% answer to its POST, so it gets a -32600 -- never a bodyless 202, which
    %% would leave it waiting for a response that never comes.
    Body =
        ~"""
    {"jsonrpc":"2.0","id":2.5,"method":"ping"}
    """,
    Resp = post(Config, "/mcp", [], Body),
    ?assertEqual(200, status_code(Resp)),
    ?assertMatch(#{~"error" := #{~"code" := -32600}}, body_json(Resp)).

stateless_disconnect_kills_worker(Config) ->
    %% A stateless streaming tool that blocks; dropping the connection kills its
    %% worker. The server stays up to serve the next request.
    Before = streaming_workers(),
    Body =
        ~"""
    {"jsonrpc":"2.0","id":20,"method":"tools/call",
     "params":{"name":"block","arguments":{},"_meta":{"progressToken":"t"}}}
    """,
    Sock = stream_post(Config, "/mcp", [], Body),
    _Head = recv_until(Sock, ~"\r\n\r\n", 5000),
    Worker = await_new_streaming_worker(Before, 5000),
    gen_tcp:close(Sock),
    ?assertEqual(ok, await_dead(Worker, 5000)),
    %% The server survived; a fresh request still works.
    Ping =
        ~"""
    {"jsonrpc":"2.0","id":21,"method":"ping"}
    """,
    Resp = post(Config, "/mcp", [], Ping),
    ?assertEqual(200, status_code(Resp)),
    ?assertMatch(#{~"result" := #{}}, body_json(Resp)).

stateless_conn_kill_kills_worker(Config) ->
    %% The stateless streaming worker is linked to its POST connection, so a
    %% conn death that never delivers `arizona_disconnect` reaps it too --
    %% the `exit(Pid, shutdown)` a listener drain sends at its deadline. Nothing
    %% else could: a stateless worker has no session, no monitor, and no TTL.
    Before = streaming_workers(),
    Body =
        ~"""
    {"jsonrpc":"2.0","id":22,"method":"tools/call",
     "params":{"name":"block","arguments":{},"_meta":{"progressToken":"t"}}}
    """,
    Sock = stream_post(Config, "/mcp", [], Body),
    _Head = recv_until(Sock, ~"\r\n\r\n", 5000),
    Worker = await_new_streaming_worker(Before, 5000),
    {parent, ConnPid} = erlang:process_info(Worker, parent),
    true = exit(ConnPid, shutdown),
    ?assertEqual(ok, await_dead(Worker, 5000)),
    gen_tcp:close(Sock).

post_tools_list_paginates(Config) ->
    %% On the page_size=2 route, the first tools/list page carries 2 tools and a
    %% nextCursor; following the cursor returns the next, different, page.
    Page1 =
        ~"""
    {"jsonrpc":"2.0","id":11,"method":"tools/list","params":{}}
    """,
    Resp1 = post(Config, "/mcp-paged", [], Page1),
    ?assertEqual(200, status_code(Resp1)),
    #{~"result" := #{~"tools" := Tools1, ~"nextCursor" := Cursor}} = body_json(Resp1),
    ?assertEqual(2, length(Tools1)),
    %% Follow the cursor for page 2.
    Page2 = json:encode(#{
        jsonrpc => ~"2.0",
        id => 12,
        method => ~"tools/list",
        params => #{cursor => Cursor}
    }),
    Resp2 = post(Config, "/mcp-paged", [], iolist_to_binary(Page2)),
    ?assertEqual(200, status_code(Resp2)),
    #{~"result" := #{~"tools" := Tools2}} = body_json(Resp2),
    ?assertEqual(2, length(Tools2)),
    Names1 = [maps:get(~"name", T) || T <- Tools1],
    Names2 = [maps:get(~"name", T) || T <- Tools2],
    ?assertNotEqual(Names1, Names2).

post_resources_read(Config) ->
    Body =
        ~"""
    {"jsonrpc":"2.0","id":5,"method":"resources/read",
     "params":{"uri":"mem://greeting"}}
    """,
    Resp = post(Config, "/mcp", [], Body),
    ?assertEqual(200, status_code(Resp)),
    #{~"result" := #{~"contents" := [Content]}} = body_json(Resp),
    ?assertEqual(~"mem://greeting", maps:get(~"uri", Content)),
    ?assertEqual(~"hello", maps:get(~"text", Content)).

post_resources_templates_list(Config) ->
    Body =
        ~"""
    {"jsonrpc":"2.0","id":13,"method":"resources/templates/list","params":{}}
    """,
    Resp = post(Config, "/mcp", [], Body),
    ?assertEqual(200, status_code(Resp)),
    #{~"result" := #{~"resourceTemplates" := [Template]}} = body_json(Resp),
    ?assertEqual(~"mem://user/{id}", maps:get(~"uriTemplate", Template)),
    ?assertEqual(~"user", maps:get(~"name", Template)).

post_completion_complete(Config) ->
    Body =
        ~"""
    {"jsonrpc":"2.0","id":16,"method":"completion/complete",
     "params":{"ref":{"type":"ref/prompt","name":"greet"},
               "argument":{"name":"who","value":"Ad"}}}
    """,
    Resp = post(Config, "/mcp", [], Body),
    ?assertEqual(200, status_code(Resp)),
    #{~"result" := #{~"completion" := #{~"values" := Values}}} = body_json(Resp),
    ?assertEqual([~"Ada", ~"Adam"], Values).

post_prompts_get(Config) ->
    Body =
        ~"""
    {"jsonrpc":"2.0","id":6,"method":"prompts/get",
     "params":{"name":"greet","arguments":{"who":"Ada"}}}
    """,
    Resp = post(Config, "/mcp", [], Body),
    ?assertEqual(200, status_code(Resp)),
    #{~"result" := #{~"messages" := [Message]}} = body_json(Resp),
    ?assertEqual(~"user", maps:get(~"role", Message)),
    #{~"content" := #{~"text" := Text}} = Message,
    ?assertEqual(~"Hello, Ada", Text).

get_returns_405(Config) ->
    Resp = request(Config, "GET", "/mcp", [], <<>>),
    ?assertEqual(405, status_code(Resp)),
    ?assertNotEqual(nomatch, binary:match(string:lowercase(headers(Resp)), ~"allow: post")).

post_disallowed_origin_403(Config) ->
    Body =
        ~"""
    {"jsonrpc":"2.0","id":4,"method":"ping"}
    """,
    Resp = post(Config, "/mcp", ["Origin: http://evil.example\r\n"], Body),
    ?assertEqual(403, status_code(Resp)).

%% --------------------------------------------------------------------
%% Session-mode tests (/mcp-session, sessions => true)
%% --------------------------------------------------------------------

session_initialize_returns_id(Config) ->
    Resp = post(Config, "/mcp-session", [], initialize_body()),
    ?assertEqual(200, status_code(Resp)),
    ?assert(byte_size(header_value(Resp, ~"mcp-session-id")) > 0).

session_request_uses_session(Config) ->
    SessionId = open_session(Config),
    Body =
        ~"""
    {"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}
    """,
    Resp = post(Config, "/mcp-session", session_header(SessionId), Body),
    ?assertEqual(200, status_code(Resp)),
    #{~"result" := #{~"tools" := Tools}} = body_json(Resp),
    ?assert(lists:member(~"add", [maps:get(~"name", T) || T <- Tools])).

session_delete(Config) ->
    SessionId = open_session(Config),
    Deleted = request(Config, "DELETE", "/mcp-session", session_header(SessionId), <<>>),
    ?assertEqual(204, status_code(Deleted)),
    %% After teardown the session is gone -> 404.
    Body =
        ~"""
    {"jsonrpc":"2.0","id":3,"method":"ping"}
    """,
    Resp = post(Config, "/mcp-session", session_header(SessionId), Body),
    ?assertEqual(404, status_code(Resp)).

session_unknown_id_404(Config) ->
    Body =
        ~"""
    {"jsonrpc":"2.0","id":4,"method":"ping"}
    """,
    Resp = post(Config, "/mcp-session", session_header(~"deadbeef"), Body),
    ?assertEqual(404, status_code(Resp)).

session_missing_id(Config) ->
    Body =
        ~"""
    {"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}
    """,
    Resp = post(Config, "/mcp-session", [], Body),
    ?assertEqual(200, status_code(Resp)),
    ?assertMatch(#{~"error" := #{~"code" := -32600}}, body_json(Resp)).

session_delete_without_id(Config) ->
    Resp = request(Config, "DELETE", "/mcp-session", [], <<>>),
    ?assertEqual(400, status_code(Resp)).

session_tool_unencodable_survives(Config) ->
    SessionId = open_session(Config, "/mcp-unencodable"),
    %% The tool returns a binary `json:encode/1` rejects. Before the encode was
    %% guarded this closed the socket with no reply at all -- the client saw the
    %% connection drop, not an error.
    Call =
        ~"""
    {"jsonrpc":"2.0","id":2,"method":"tools/call",
     "params":{"name":"latin1","arguments":{}}}
    """,
    Resp = post(Config, "/mcp-unencodable", session_header(SessionId), Call),
    ?assertEqual(200, status_code(Resp)),
    ?assertMatch(#{~"id" := 2, ~"error" := #{~"code" := -32603}}, body_json(Resp)),
    %% The session survived it and still serves.
    Ping =
        ~"""
    {"jsonrpc":"2.0","id":3,"method":"ping"}
    """,
    Pong = post(Config, "/mcp-unencodable", session_header(SessionId), Ping),
    ?assertEqual(200, status_code(Pong)),
    ?assertMatch(#{~"result" := #{}}, body_json(Pong)).

session_tool_crash_survives(Config) ->
    SessionId = open_session(Config),
    Crash =
        ~"""
    {"jsonrpc":"2.0","id":2,"method":"tools/call",
     "params":{"name":"crash","arguments":{}}}
    """,
    Crashed = post(Config, "/mcp-session", session_header(SessionId), Crash),
    ?assertEqual(200, status_code(Crashed)),
    ?assertMatch(#{~"error" := #{~"code" := -32603}}, body_json(Crashed)),
    %% The session survived the crashing tool and still serves.
    Ping =
        ~"""
    {"jsonrpc":"2.0","id":3,"method":"ping"}
    """,
    Resp = post(Config, "/mcp-session", session_header(SessionId), Ping),
    ?assertEqual(200, status_code(Resp)),
    ?assertMatch(#{~"result" := #{}}, body_json(Resp)).

session_get_without_id_400(Config) ->
    Resp = request(Config, "GET", "/mcp-session", [], <<>>),
    ?assertEqual(400, status_code(Resp)).

session_channel_receives_push(Config) ->
    SessionId = open_session(Config),
    {ok, Sock} = open_channel(Config, SessionId),
    %% Push from the server side (in-node) and read it off the SSE stream.
    ok = arizona_mcp:notify(SessionId, ~"notifications/message", #{~"text" => ~"hello-sse"}),
    Data = recv_until(Sock, ~"hello-sse", 5000),
    gen_tcp:close(Sock),
    ?assertNotEqual(nomatch, binary:match(Data, ~"notifications/message")),
    ?assertNotEqual(nomatch, binary:match(Data, ~"hello-sse")).

session_resource_subscribe_pushes_update(Config) ->
    SessionId = open_session(Config),
    {ok, Sock} = open_channel(Config, SessionId),
    %% Subscribe (the POST is served by the session process, which joins the
    %% per-uri channel), then announce the change server-side (in-node).
    SubBody =
        ~"""
    {"jsonrpc":"2.0","id":14,"method":"resources/subscribe",
     "params":{"uri":"mem://greeting"}}
    """,
    SubResp = post(Config, "/mcp-session", session_header(SessionId), SubBody),
    ?assertEqual(200, status_code(SubResp)),
    ok = arizona_mcp:resource_updated(~"mem://greeting"),
    Data = recv_until(Sock, ~"resources/updated", 5000),
    gen_tcp:close(Sock),
    ?assertNotEqual(nomatch, binary:match(Data, ~"notifications/resources/updated")),
    ?assertNotEqual(nomatch, binary:match(Data, ~"mem://greeting")).

session_set_level_filters_log(Config) ->
    SessionId = open_session(Config),
    {ok, Sock} = open_channel(Config, SessionId),
    %% Raise the threshold to warning via the wire, then log info (dropped) and
    %% error (delivered) in-node.
    SetBody =
        ~"""
    {"jsonrpc":"2.0","id":17,"method":"logging/setLevel","params":{"level":"warning"}}
    """,
    SetResp = post(Config, "/mcp-session", session_header(SessionId), SetBody),
    ?assertEqual(200, status_code(SetResp)),
    ok = arizona_mcp:log(SessionId, info, ~"info-drop"),
    ok = arizona_mcp:log(SessionId, error, ~"error-send"),
    Data = recv_until(Sock, ~"error-send", 5000),
    gen_tcp:close(Sock),
    ?assertNotEqual(nomatch, binary:match(Data, ~"notifications/message")),
    ?assertNotEqual(nomatch, binary:match(Data, ~"error-send")),
    ?assertEqual(nomatch, binary:match(Data, ~"info-drop")).

session_second_channel_409(Config) ->
    SessionId = open_session(Config),
    {ok, Sock} = open_channel(Config, SessionId),
    %% A second GET for the same session is rejected: one stream per session.
    Resp = request(Config, "GET", "/mcp-session", session_header(SessionId), <<>>),
    gen_tcp:close(Sock),
    ?assertEqual(409, status_code(Resp)).

session_survives_channel_disconnect(Config) ->
    SessionId = open_session(Config),
    {ok, Sock} = open_channel(Config, SessionId),
    gen_tcp:close(Sock),
    %% The session outlives the dropped channel and still serves requests.
    Body =
        ~"""
    {"jsonrpc":"2.0","id":7,"method":"ping"}
    """,
    Resp = post(Config, "/mcp-session", session_header(SessionId), Body),
    ?assertEqual(200, status_code(Resp)),
    ?assertMatch(#{~"result" := #{}}, body_json(Resp)).

session_resumes_with_last_event_id(Config) ->
    SessionId = open_session(Config),
    %% Two events emitted while no channel is attached: they buffer.
    ok = arizona_mcp:notify(SessionId, ~"notifications/message", #{~"seq" => 1}),
    ok = arizona_mcp:notify(SessionId, ~"notifications/message", #{~"seq" => 2}),
    %% Reconnect resuming from event 1: event 2 replays over the new stream.
    %% Read the whole response (the replay can arrive bundled with the head).
    Sock = send_channel_get(Config, SessionId, ["Last-Event-ID: 1\r\n"]),
    Data = recv_until(Sock, ~"\"seq\":2", 5000),
    gen_tcp:close(Sock),
    ?assertNotEqual(nomatch, binary:match(Data, ~"\"seq\":2")).

session_streaming_progress(Config) ->
    %% Same streaming contract in session mode -- the session runs the tool and
    %% relays progress + result to the POST's stream. Uses an integer token.
    SessionId = open_session(Config),
    Body =
        ~"""
    {"jsonrpc":"2.0","id":9,"method":"tools/call",
     "params":{"name":"progress","arguments":{},"_meta":{"progressToken":42}}}
    """,
    Data = post_stream_until(Config, "/mcp-session", session_header(SessionId), Body, ~"\"done\""),
    ?assertNotEqual(nomatch, binary:match(Data, ~"text/event-stream")),
    ?assertNotEqual(nomatch, binary:match(Data, ~"notifications/progress")),
    ?assertNotEqual(nomatch, binary:match(Data, ~"\"progressToken\":42")),
    ?assertNotEqual(nomatch, binary:match(Data, ~"\"done\"")).

session_cancel_stops_stream(Config) ->
    SessionId = open_session(Config),
    %% Open a blocking streaming tool, then cancel it by request id on another
    %% connection. The streaming response then ends (the loop stopped).
    Body =
        ~"""
    {"jsonrpc":"2.0","id":18,"method":"tools/call",
     "params":{"name":"block","arguments":{},"_meta":{"progressToken":"t"}}}
    """,
    Sock = stream_post(Config, "/mcp-session", session_header(SessionId), Body),
    Head = recv_until(Sock, ~"\r\n\r\n", 5000),
    ?assertNotEqual(nomatch, binary:match(Head, ~"200 OK")),
    Cancel =
        ~"""
    {"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":18}}
    """,
    CancelResp = post(Config, "/mcp-session", session_header(SessionId), Cancel),
    ?assertEqual(202, status_code(CancelResp)),
    ?assertEqual(ended, wait_ended(Sock, 5000)),
    gen_tcp:close(Sock).

session_disconnect_cancels_stream(Config) ->
    SessionId = open_session(Config),
    %% Dropping a session's streaming connection cancels the worker; the session
    %% itself survives and keeps serving.
    Body =
        ~"""
    {"jsonrpc":"2.0","id":19,"method":"tools/call",
     "params":{"name":"block","arguments":{},"_meta":{"progressToken":"t"}}}
    """,
    Sock = stream_post(Config, "/mcp-session", session_header(SessionId), Body),
    _Head = recv_until(Sock, ~"\r\n\r\n", 5000),
    gen_tcp:close(Sock),
    Ping =
        ~"""
    {"jsonrpc":"2.0","id":22,"method":"ping"}
    """,
    Resp = post(Config, "/mcp-session", session_header(SessionId), Ping),
    ?assertEqual(200, status_code(Resp)),
    ?assertMatch(#{~"result" := #{}}, body_json(Resp)).

session_delete_releases_streaming_post(Config) ->
    SessionId = open_session(Config),
    %% A DELETE during a streaming tools/call must release the POST connection
    %% (its loop stops and the response ends) -- not just kill the worker while
    %% the conn hangs open forever.
    Body =
        ~"""
    {"jsonrpc":"2.0","id":41,"method":"tools/call",
     "params":{"name":"block","arguments":{},"_meta":{"progressToken":"t"}}}
    """,
    Sock = stream_post(Config, "/mcp-session", session_header(SessionId), Body),
    Head = recv_until(Sock, ~"\r\n\r\n", 5000),
    ?assertNotEqual(nomatch, binary:match(Head, ~"200 OK")),
    Deleted = request(Config, "DELETE", "/mcp-session", session_header(SessionId), <<>>),
    ?assertEqual(204, status_code(Deleted)),
    ?assertEqual(ended, wait_ended(Sock, 5000)),
    gen_tcp:close(Sock).

session_death_releases_streaming_post(Config) ->
    SessionId = open_session(Config),
    Body =
        ~"""
    {"jsonrpc":"2.0","id":42,"method":"tools/call",
     "params":{"name":"block","arguments":{},"_meta":{"progressToken":"t"}}}
    """,
    Sock = stream_post(Config, "/mcp-session", session_header(SessionId), Body),
    Head = recv_until(Sock, ~"\r\n\r\n", 5000),
    ?assertNotEqual(nomatch, binary:match(Head, ~"200 OK")),
    %% Kill the session brutally: terminate/2 never runs, so only the conn
    %% loop's monitor on the session can release it. (The same monitor closes
    %% the gap after the call that started the tool -- a session dead by then
    %% delivers an immediate 'DOWN' instead of leaving the loop waiting forever.)
    {ok, Pid} = arizona_mcp_session_registry:lookup(SessionId),
    exit(Pid, kill),
    ?assertEqual(ended, wait_ended(Sock, 5000)),
    gen_tcp:close(Sock).

session_delete_releases_channel_get(Config) ->
    SessionId = open_session(Config),
    {ok, Sock} = open_channel(Config, SessionId),
    %% Tearing the session down must release its GET channel loop too -- it
    %% otherwise stops only on client disconnect.
    Deleted = request(Config, "DELETE", "/mcp-session", session_header(SessionId), <<>>),
    ?assertEqual(204, status_code(Deleted)),
    ?assertEqual(ended, wait_ended(Sock, 5000)),
    gen_tcp:close(Sock).

session_buffered_cancel_frees_request(Config) ->
    SessionId = open_session(Config),
    %% A buffered (no progressToken) blocking tool holds its HTTP POST open. The
    %% session stays responsive: a notifications/cancelled on another connection
    %% frees the held request with a -32603 (proving it wasn't blocking the
    %% session process).
    %%
    %% A buffered POST sends no byte until it is answered, so the tool reports
    %% its start instead: a cancel for an id the session does not hold yet is
    %% ignored, as the spec allows, and the request would then hang to its
    %% timeout.
    true = register(?BLOCK_WATCH, self()),
    Body =
        ~"""
    {"jsonrpc":"2.0","id":31,"method":"tools/call",
     "params":{"name":"block","arguments":{"notify":"arizona_mcp_e2e_block_watch"}}}
    """,
    Sock = stream_post(Config, "/mcp-session", session_header(SessionId), Body),
    Worker =
        receive
            {block_started, W} -> W
        after 5000 -> ct:fail(block_not_started)
        end,
    true = unregister(?BLOCK_WATCH),
    Mon = erlang:monitor(process, Worker),
    Cancel =
        ~"""
    {"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":31}}
    """,
    CancelResp = post(Config, "/mcp-session", session_header(SessionId), Cancel),
    ?assertEqual(202, status_code(CancelResp)),
    Data = recv_until(Sock, ~"-32603", 5000),
    ?assertNotEqual(nomatch, binary:match(Data, ~"-32603")),
    receive
        {'DOWN', Mon, process, Worker, Reason} -> ?assertEqual(killed, Reason)
    after 5000 -> ct:fail(worker_not_killed)
    end,
    gen_tcp:close(Sock).

session_max_sessions_503(Config) ->
    %% A route capped at one session: the first initialize opens it, the second
    %% is rejected with a 503 (the route is at capacity).
    R1 = post(Config, "/mcp-capped", [], initialize_body()),
    ?assertEqual(200, status_code(R1)),
    R2 = post(Config, "/mcp-capped", [], initialize_body()),
    ?assertEqual(503, status_code(R2)),
    %% Sessions outlive the listener, so free the route for the next group.
    SessionId = header_value(R1, ~"mcp-session-id"),
    Deleted = request(Config, "DELETE", "/mcp-capped", session_header(SessionId), <<>>),
    ?assertEqual(204, status_code(Deleted)).

%% A session opened behind one route's `auth` is unknown on every other route: the
%% weaker one can neither use it, stream from it, cancel its requests nor end it.
session_of_another_route_404(Config) ->
    Token = "Authorization: Bearer let-me-in\r\n",
    Opened = post(Config, "/mcp-private", Token, initialize_body()),
    SessionId = header_value(Opened, ~"mcp-session-id"),
    Header = session_header(SessionId),
    ok = assert_unknown(Config, "/mcp-session", Header),
    %% A cancel through the other route is accepted, as any notification, and
    %% stops nothing.
    Body = block_body(61),
    Sock = stream_post(Config, "/mcp-private", [Header, Token], Body),
    _Head = recv_until(Sock, ~"\r\n\r\n", 5000),
    Cancel =
        ~"""
    {"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":61}}
    """,
    ?assertEqual(202, status_code(post(Config, "/mcp-session", Header, Cancel))),
    ?assertEqual(open, wait_ended(Sock, 300)),
    ?assertEqual(202, status_code(post(Config, "/mcp-private", [Header, Token], Cancel))),
    ?assertEqual(ended, wait_ended(Sock, 5000)),
    ok = gen_tcp:close(Sock),
    Deleted = request(Config, "DELETE", "/mcp-private", [Header, Token], <<>>),
    ?assertEqual(204, status_code(Deleted)).

%% One route, two tenants: `auth` passes each on its own path, and a session
%% opened under one captured value is unknown under the other. Both count toward
%% the route's `max_sessions`.
session_of_another_tenant_404(Config) ->
    As = fun(Tenant) -> ["X-Tenant: ", Tenant, "\r\n"] end,
    [A, B] = [
        begin
            Opened = post(Config, "/t/" ++ Tenant ++ "/mcp", As(Tenant), initialize_body()),
            header_value(Opened, ~"mcp-session-id")
        end
     || Tenant <- ["a", "b"]
    ],
    ?assertEqual(503, status_code(post(Config, "/t/c/mcp", As("c"), initialize_body()))),
    ok = assert_unknown(Config, "/t/b/mcp", [session_header(A), As("b")]),
    [
        ?assertEqual(
            204,
            status_code(
                request(
                    Config,
                    "DELETE",
                    "/t/" ++ Tenant ++ "/mcp",
                    [session_header(Id), As(Tenant)],
                    <<>>
                )
            )
        )
     || {Tenant, Id} <:- [{"a", A}, {"b", B}]
    ],
    ok.

tenant_auth(Req0) ->
    {#{~"tenant" := Tenant}, Req} = arizona_req:bindings(Req0),
    case arizona_req:headers(Req) of
        {#{~"x-tenant" := Tenant}, _Req} -> ok;
        _ -> {reject, 403}
    end.

%% `/mcp-capped/` and `//mcp-capped` are the declared route: they neither get an
%% allowance of their own nor hide its sessions.
session_url_spellings_are_one_route(Config) ->
    Opened = post(Config, "/mcp-capped", [], initialize_body()),
    Header = session_header(header_value(Opened, ~"mcp-session-id")),
    [
        begin
            ?assertEqual(503, status_code(post(Config, Path, [], initialize_body()))),
            ?assertEqual(200, status_code(post(Config, Path, Header, ping_body())))
        end
     || Path <- ["/mcp-capped/", "//mcp-capped", "/mcp-capped?x=1"]
    ],
    Deleted = request(Config, "DELETE", "//mcp-capped/", Header, <<>>),
    ?assertEqual(204, status_code(Deleted)).

%% A hot reload recompiles the listener's routes; the sessions open on them go on.
session_survives_route_recompile(Config) ->
    Header = session_header(open_session(Config, "/mcp-session")),
    ok = arizona_server_registry:recompile_routes(),
    ?assertEqual(200, status_code(post(Config, "/mcp-session", Header, ping_body()))).

%% A second streaming call under a running one's id is answered as JSON, not
%% streamed, and the first is still cancellable.
session_stream_id_in_flight_refused(Config) ->
    Header = session_header(open_session(Config)),
    Sock = stream_post(Config, "/mcp-session", Header, block_body(62)),
    _Head = recv_until(Sock, ~"\r\n\r\n", 5000),
    Second = post(
        Config,
        "/mcp-session",
        [Header, "Accept: application/json, text/event-stream\r\n"],
        block_body(62)
    ),
    ?assertMatch(#{~"id" := 62, ~"error" := #{~"code" := -32600}}, body_json(Second)),
    Cancel =
        ~"""
    {"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":62}}
    """,
    ?assertEqual(202, status_code(post(Config, "/mcp-session", Header, Cancel))),
    ?assertEqual(ended, wait_ended(Sock, 5000)),
    gen_tcp:close(Sock).

%% --------------------------------------------------------------------
%% Auth-gated tests (/mcp-auth, auth => bearer hook)
%% --------------------------------------------------------------------

auth_missing_token_401(Config) ->
    Resp = post(Config, "/mcp-auth", [], initialize_body()),
    ?assertEqual(401, status_code(Resp)).

auth_valid_token_ok(Config) ->
    Headers = ["Authorization: Bearer let-me-in\r\n"],
    Resp = post(Config, "/mcp-auth", Headers, initialize_body()),
    ?assertEqual(200, status_code(Resp)).

%% A crashing init/1 on the session path is guarded: -32603, not a dead conn.
session_init_crash_internal_error(Config) ->
    Resp = post(Config, "/mcp-session-crash", [], initialize_body()),
    ?assertEqual(200, status_code(Resp)),
    ?assertMatch(#{~"error" := #{~"code" := -32603}}, body_json(Resp)).

%% A crashing init/1 on the stateless STREAMING leg (a token-bearing tools/call
%% from an SSE-accepting client) must answer -32603 like every sibling path --
%% the buffered stateless leg (reply_dispatch's guard) and the session
%% initialize (its own try/catch) -- not drop the socket.
stateless_streaming_init_crash_internal_error(Config) ->
    Body =
        ~"""
    {"jsonrpc":"2.0","id":50,"method":"tools/call",
     "params":{"name":"block","arguments":{},"_meta":{"progressToken":"t"}}}
    """,
    Headers = ["Accept: application/json, text/event-stream\r\n"],
    Resp = post(Config, "/mcp-crash", Headers, Body),
    ?assertEqual(200, status_code(Resp)),
    ?assertMatch(#{~"id" := 50, ~"error" := #{~"code" := -32603}}, body_json(Resp)).

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

%% Every verb answers the session as unknown through `Path`: a buffered and a
%% streaming POST, the GET channel, and a DELETE.
assert_unknown(Config, Path, Headers) ->
    ?assertEqual(404, status_code(post(Config, Path, Headers, ping_body()))),
    Accept = "Accept: application/json, text/event-stream\r\n",
    ?assertEqual(404, status_code(post(Config, Path, [Headers, Accept], block_body(60)))),
    ?assertEqual(404, status_code(request(Config, "GET", Path, Headers, <<>>))),
    ?assertEqual(404, status_code(request(Config, "DELETE", Path, Headers, <<>>))),
    ok.

ping_body() ->
    ~"""
    {"jsonrpc":"2.0","id":1,"method":"ping"}
    """.

%% A streaming call of the tool that never returns.
block_body(Id) ->
    iolist_to_binary([
        ~"{\"jsonrpc\":\"2.0\",\"id\":",
        integer_to_binary(Id),
        ~",\"method\":\"tools/call\",\"params\":{\"name\":\"block\",\"arguments\":{},",
        ~"\"_meta\":{\"progressToken\":\"t\"}}}"
    ]).

open_session(Config) ->
    open_session(Config, "/mcp-session").

open_session(Config, Path) ->
    Resp = post(Config, Path, [], initialize_body()),
    header_value(Resp, ~"mcp-session-id").

open_channel(Config, SessionId) ->
    open_channel(Config, SessionId, []).

%% Open the server-to-client SSE channel and confirm the loop response opened
%% (a 200 header block means the channel attached). The socket stays open.
%% (Reads only the header block; reply data follows on later recvs.)
open_channel(Config, SessionId, ExtraHeaders) ->
    Sock = send_channel_get(Config, SessionId, ExtraHeaders),
    Head = recv_until(Sock, ~"\r\n\r\n", 5000),
    ?assertNotEqual(nomatch, binary:match(Head, ~"200 OK")),
    {ok, Sock}.

%% Connect and send the channel GET without reading the response -- the
%% caller reads the whole stream (used when replay events may arrive bundled
%% with the header block).
send_channel_get(Config, SessionId, ExtraHeaders) ->
    Port = ?config(port, Config),
    {ok, Sock} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
    Req = [
        "GET /mcp-session HTTP/1.1\r\n",
        "Host: localhost:",
        integer_to_list(Port),
        "\r\n",
        "Mcp-Session-Id: ",
        SessionId,
        "\r\n",
        "Accept: text/event-stream\r\n",
        ExtraHeaders,
        "\r\n"
    ],
    ok = gen_tcp:send(Sock, Req),
    Sock.

%% A POST whose socket stays open after the response, as a keep-alive client's
%% does: the connection process outlives the request.
keep_alive_post(Config, Path, Body) ->
    {ok, Sock} = gen_tcp:connect("localhost", ?config(port, Config), [binary, {active, false}]),
    ok = gen_tcp:send(Sock, [
        "POST ",
        Path,
        " HTTP/1.1\r\nHost: localhost\r\nContent-Type: application/json\r\n",
        "Content-Length: ",
        integer_to_list(byte_size(Body)),
        "\r\n\r\n",
        Body
    ]),
    Sock.

%% Send a POST and read its streamed (SSE) response until `Needle` appears. The
%% response has no Content-Length (it is chunked), so the buffered `recv_response`
%% does not apply.
%% Send a streaming POST (with the SSE Accept header) and return the open socket.
stream_post(Config, Path, ExtraHeaders, Body) ->
    Port = ?config(port, Config),
    {ok, Sock} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
    Req = [
        "POST ",
        Path,
        " HTTP/1.1\r\n",
        "Host: localhost:",
        integer_to_list(Port),
        "\r\n",
        "Content-Type: application/json\r\n",
        %% The Streamable HTTP precondition for an SSE response.
        "Accept: application/json, text/event-stream\r\n",
        "Content-Length: ",
        integer_to_list(byte_size(Body)),
        "\r\n",
        ExtraHeaders,
        "\r\n",
        Body
    ],
    ok = gen_tcp:send(Sock, Req),
    Sock.

%% Read until the peer closes the connection (or `open` if it stays up).
%% Whether the response being read ends: its connection closes, or (kept alive
%% for the next request) its chunked body's last chunk arrives.
wait_ended(Sock, Timeout) ->
    wait_ended(Sock, Timeout, <<>>).

wait_ended(Sock, Timeout, Acc) ->
    case gen_tcp:recv(Sock, 0, Timeout) of
        {error, closed} ->
            ended;
        {error, timeout} ->
            open;
        {ok, Chunk} ->
            Data = <<Acc/binary, Chunk/binary>>,
            %% The last chunk follows the head (already read) or another chunk.
            case
                Data =:= ~"0\r\n\r\n" orelse
                    binary:longest_common_suffix([Data, ~"\r\n0\r\n\r\n"]) =:= 7
            of
                true -> ended;
                false -> wait_ended(Sock, Timeout, Data)
            end
    end.

post_stream_until(Config, Path, ExtraHeaders, Body, Needle) ->
    Sock = stream_post(Config, Path, ExtraHeaders, Body),
    Data = recv_until(Sock, Needle, 5000),
    gen_tcp:close(Sock),
    Data.

%% Every process currently running a streaming tool. A worker is an anonymous
%% spawn with no handle reachable from outside the connection, so it is
%% identified by the `run_streaming_tool` frame on its stack.
streaming_workers() ->
    [Pid || Pid <- erlang:processes(), in_streaming_tool(Pid)].

in_streaming_tool(Pid) ->
    case erlang:process_info(Pid, current_stacktrace) of
        {current_stacktrace, Stack} ->
            lists:any(
                fun({Mod, Fun, _Arity, _Loc}) ->
                    Mod =:= arizona_mcp_handler andalso Fun =:= run_streaming_tool
                end,
                Stack
            );
        undefined ->
            false
    end.

%% Wait for a streaming worker that was not running at `Before`.
await_new_streaming_worker(Before, Timeout) when Timeout =< 0 ->
    ct:fail({no_streaming_worker, Before});
await_new_streaming_worker(Before, Timeout) ->
    case streaming_workers() -- Before of
        [Worker | _] ->
            Worker;
        [] ->
            timer:sleep(25),
            await_new_streaming_worker(Before, Timeout - 25)
    end.

await_dead(_Pid, Timeout) when Timeout =< 0 ->
    {error, still_alive};
await_dead(Pid, Timeout) ->
    case is_process_alive(Pid) of
        false ->
            ok;
        true ->
            timer:sleep(25),
            await_dead(Pid, Timeout - 25)
    end.

%% Accumulate socket data until `Needle` appears or time runs out.
recv_until(Sock, Needle, Timeout) ->
    recv_until(Sock, Needle, Timeout, <<>>).

recv_until(_Sock, _Needle, Timeout, Acc) when Timeout =< 0 ->
    Acc;
recv_until(Sock, Needle, Timeout, Acc) ->
    T0 = erlang:monotonic_time(millisecond),
    case gen_tcp:recv(Sock, 0, min(Timeout, 500)) of
        {ok, Chunk} ->
            Acc1 = <<Acc/binary, Chunk/binary>>,
            case binary:match(Acc1, Needle) of
                nomatch ->
                    Elapsed = erlang:monotonic_time(millisecond) - T0,
                    recv_until(Sock, Needle, Timeout - Elapsed, Acc1);
                _ ->
                    Acc1
            end;
        {error, timeout} ->
            %% A sub-recv timing out is NOT the end of the budget: `recv` is capped at
            %% 500ms a call so the deadline stays responsive, but the caller asked for
            %% `Timeout` total. Returning here made the advertised budget a 500ms one,
            %% so any pause longer than that (CI scheduling, a GC hit) returned a short
            %% Acc and failed the match -- the flake in
            %% `session_buffered_cancel_frees_request`. Keep waiting until the real
            %% deadline; the `Timeout =< 0` clause above is the only exit.
            Elapsed = erlang:monotonic_time(millisecond) - T0,
            recv_until(Sock, Needle, Timeout - Elapsed, Acc)
    end.

session_header(SessionId) ->
    [<<"Mcp-Session-Id: ">>, SessionId, <<"\r\n">>].

initialize_body() ->
    ~"""
    {"jsonrpc":"2.0","id":1,"method":"initialize",
     "params":{"protocolVersion":"2025-06-18","capabilities":{}}}
    """.

%% Extract a response header value (case-insensitive on the name).
header_value(Resp, Name) ->
    Pattern = <<"(?i)", Name/binary, ":\\s*([^\r\n]+)">>,
    {match, [Value]} = re:run(headers(Resp), Pattern, [{capture, [1], binary}]),
    Value.

post(Config, Path, ExtraHeaders, Body) ->
    request(Config, "POST", Path, ExtraHeaders, Body).

request(Config, Method, Path, ExtraHeaders, Body) ->
    Port = ?config(port, Config),
    {ok, Sock} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
    Req = [
        Method,
        " ",
        Path,
        " HTTP/1.1\r\n",
        "Host: localhost:",
        integer_to_list(Port),
        "\r\n",
        "Content-Type: application/json\r\n",
        "Content-Length: ",
        integer_to_list(byte_size(Body)),
        "\r\n",
        ExtraHeaders,
        "\r\n",
        Body
    ],
    ok = gen_tcp:send(Sock, Req),
    Resp = recv_response(Sock, <<>>),
    gen_tcp:close(Sock),
    Resp.

%% Read until the full Content-Length body has arrived (responses are
%% buffered, so they always carry one), or the socket goes quiet.
recv_response(Sock, Acc) ->
    case complete(Acc) of
        true ->
            Acc;
        false ->
            case gen_tcp:recv(Sock, 0, 5000) of
                {ok, Chunk} -> recv_response(Sock, <<Acc/binary, Chunk/binary>>);
                {error, _} -> Acc
            end
    end.

complete(Resp) ->
    case binary:split(Resp, ~"\r\n\r\n") of
        [HeadersPart, Body] ->
            case content_length(HeadersPart) of
                undefined -> true;
                Len -> byte_size(Body) >= Len
            end;
        _ ->
            false
    end.

content_length(HeadersPart) ->
    Lower = string:lowercase(HeadersPart),
    case re:run(Lower, ~"content-length:\\s*(\\d+)", [{capture, [1], binary}]) of
        {match, [Bin]} -> binary_to_integer(Bin);
        nomatch -> undefined
    end.

status_code(Resp) ->
    [StatusLine | _] = binary:split(Resp, ~"\r\n"),
    [_Version, CodeBin | _] = binary:split(StatusLine, ~" ", [global]),
    binary_to_integer(CodeBin).

headers(Resp) ->
    [HeadersPart, _Body] = binary:split(Resp, ~"\r\n\r\n"),
    HeadersPart.

body_json(Resp) ->
    [_HeadersPart, Body] = binary:split(Resp, ~"\r\n\r\n"),
    json:decode(Body).
