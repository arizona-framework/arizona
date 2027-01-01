-module(arizona_roadrunner_http_SUITE).
-include_lib("stdlib/include/assert.hrl").
-include_lib("common_test/include/ct.hrl").

-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).

-export([handle_returns_the_threaded_raw_request/1]).
-export([handle_returns_the_threaded_raw_request_on_a_render_crash/1]).
-export([manual_body_read_keeps_pipelining_intact/1]).
-export([manual_body_over_the_cap_halts_with_413/1]).
-export([manual_body_cut_short_halts_with_400/1]).
-export([manual_body_oversized_trailer_halts_with_431/1]).
-export([body_read_across_recvs_is_a_binary/1]).
-export([transforms_apply_over_the_wire/1]).
-export([page_carries_its_targets_content_type/1]).
-export([cors_answers_a_preflight/1]).
-export([cors_route_answers_a_plain_options/1]).
-export([cors_route_keeps_its_verbs_and_405/1]).
-export([cors_plain_options_allow_follows_pattern_overlaps/1]).
-export([cors_beside_default_origin_check/1]).
-export([asset_route_answers_get_and_head_only/1]).
-export([render_route_answers_as_the_server/1]).
-export([stopped_reload_listener_clears_the_reload_url/1]).
-export([loop_disconnect_reaches_the_controller_as_arizona_disconnect/1]).

%% The longest trailer line and block, and the most fields, a chunked body may end with.
-define(TRAILER_LIMITS, {8192, 10240, 100}).

all() ->
    [
        handle_returns_the_threaded_raw_request,
        handle_returns_the_threaded_raw_request_on_a_render_crash,
        manual_body_read_keeps_pipelining_intact,
        manual_body_over_the_cap_halts_with_413,
        manual_body_cut_short_halts_with_400,
        manual_body_oversized_trailer_halts_with_431,
        body_read_across_recvs_is_a_binary,
        transforms_apply_over_the_wire,
        page_carries_its_targets_content_type,
        cors_answers_a_preflight,
        cors_route_answers_a_plain_options,
        cors_route_keeps_its_verbs_and_405,
        cors_plain_options_allow_follows_pattern_overlaps,
        cors_beside_default_origin_check,
        asset_route_answers_get_and_head_only,
        render_route_answers_as_the_server,
        stopped_reload_listener_clears_the_reload_url,
        loop_disconnect_reaches_the_controller_as_arizona_disconnect
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(arizona),
    {ok, _} = application:ensure_all_started(roadrunner),
    Listener = arizona_roadrunner_http_test,
    Port = arizona_test_port:pick(),
    AssetDir = filename:join(?config(priv_dir, Config), "assets"),
    ok = filelib:ensure_path(AssetDir),
    ok = file:write_file(filename:join(AssetDir, "app.txt"), ~"asset-bytes"),
    Routes = [
        {asset, ~"/files", {dir, AssetDir}},
        {asset, ~"/cors_files", {dir, AssetDir}, #{
            middlewares => [arizona_middleware:cors(#{origins => [~"https://other.example"]})]
        }},
        {live, ~"/echo_body", arizona_about, #{
            middlewares => [arizona_middleware:extract([body])]
        }},
        %% Response-transform wire fixtures: a controller with a deterministic
        %% body, and a live page big enough (>= roadrunner_compress's 860-byte
        %% threshold) that the compress/etag composition is real over the wire.
        {get, ~"/etag_api", arizona_transform_probe_controller, #{
            middlewares => [arizona_middleware:etag()]
        }},
        {live, ~"/etag_page", arizona_about, #{
            bindings => #{
                tags => [<<"tag-", (integer_to_binary(I))/binary>> || I <- lists:seq(1, 100)]
            },
            middlewares => [arizona_middleware:etag()]
        }},
        {live, ~"/json_page", arizona_json_counter_demo, #{}},
        {live, ~"/gated/:id", arizona_about, #{
            middlewares => [{arizona_members_auth, require_login}]
        }},
        {live, ~"/crash_page", arizona_crashable, #{bindings => #{crash_on_mount => true}}},
        %% CORS wire fixtures: a POST controller sharing its path with a
        %% cors-less DELETE sibling, and a live page.
        {post, ~"/cors_api", arizona_transform_probe_controller, #{
            check_origin => false, middlewares => [cors_transform()]
        }},
        {delete, ~"/cors_api", arizona_transform_probe_controller, #{}},
        {live, ~"/cors_page", arizona_about, #{
            check_origin => false, middlewares => [cors_transform()]
        }},
        %% Siblings that match the same URLs through a different pattern: a
        %% param under another name, a param beside a literal, a wildcard.
        {post, ~"/ov/:id", arizona_transform_probe_controller, #{
            check_origin => false, middlewares => [cors_transform()]
        }},
        {delete, ~"/ov/:name", arizona_transform_probe_controller, #{}},
        {post, ~"/ovl/me", arizona_transform_probe_controller, #{
            check_origin => false, middlewares => [cors_transform()]
        }},
        {delete, ~"/ovl/:id", arizona_transform_probe_controller, #{}},
        {post, ~"/ovw/x", arizona_transform_probe_controller, #{
            check_origin => false, middlewares => [cors_transform()]
        }},
        {delete, ~"/ovw/*rest", arizona_transform_probe_controller, #{}},
        %% cors without opting out of the default Origin check.
        {post, ~"/cors_guarded", arizona_transform_probe_controller, #{
            middlewares => [cors_transform()]
        }}
    ],
    {ok, _} = arizona_roadrunner_server:start(Listener, #{
        transport_opts => [{port, Port}],
        %% The whole point: in manual mode the conn does not pre-read the body,
        %% so reading it inside a middleware mutates the raw request.
        proto_opts => #{body_buffering => manual},
        routes => Routes
    }),
    [{port, Port}, {listener, Listener} | Config].

end_per_suite(Config) ->
    ok = arizona_roadrunner_server:stop(?config(listener, Config)),
    %% Started here, so stopped here: `arizona_app_SUITE` boots the application
    %% with its own `server` env, which a still-running one never reads.
    application:stop(arizona).

%% The dev MCP's `render_route` makes no HTTP request, and tells what one is answered.
render_route_answers_as_the_server(Config) when is_list(Config) ->
    lists:foreach(
        fun(Path) ->
            {Status, Headers, Body} = get_page(?config(port, Config), Path),
            {reply, Text, _} = arizona_dev_mcp:handle_tool(
                ~"render_route",
                #{
                    ~"path" => Path,
                    ~"listener" => atom_to_binary(?config(listener, Config))
                },
                #{token => undefined, to => undefined, session => undefined},
                #{}
            ),
            Expected =
                [<<"answer: ", Status/binary, "\n">>] ++
                    [
                        <<"  ", Name/binary, ": ", Value/binary, "\n">>
                     || Name <- [~"location", ~"content-type"], #{Name := Value} <- [Headers]
                    ] ++
                    %% The tool shows the crash, the server its page.
                    [<<"\n", Body/binary, "\n">> || Status =/= ~"500", Body =/= <<>>],
            ?assertEqual(
                [], [Part || Part <- Expected, binary:match(Text, Part) =:= nomatch], Path
            )
        end,
        [
            ~"/etag_page",
            ~"/json_page",
            ~"/%6ason_page",
            ~"/json_page/?a=1",
            ~"//etag_page",
            ~"/gated/7",
            ~"/crash_page"
        ]
    ).

get_page(Port, Path) ->
    {ok, Socket} = gen_tcp:connect({127, 0, 0, 1}, Port, [binary, {active, false}]),
    ok = gen_tcp:send(Socket, [
        ~"GET ", Path, ~" HTTP/1.1\r\nhost: localhost\r\nconnection: close\r\n\r\n"
    ]),
    Answer = receive_all(Socket, []),
    [Head, Body] = binary:split(Answer, ~"\r\n\r\n"),
    [<<"HTTP/1.1 ", Status:3/binary, _/binary>> | Lines] = binary:split(Head, ~"\r\n", [global]),
    Headers =
        #{
            string:lowercase(Name) => Value
         || Line <- Lines, [Name, Value] <- [binary:split(Line, ~": ")]
        },
    {Status, Headers, Body}.

receive_all(Socket, Acc) ->
    case gen_tcp:recv(Socket, 0, 5_000) of
        {ok, Data} -> receive_all(Socket, [Acc, Data]);
        {error, closed} -> iolist_to_binary(Acc)
    end.

%% --------------------------------------------------------------------
%% Request threading
%% --------------------------------------------------------------------

%% A middleware that consumes the body advances the raw request's body reader.
%% `handle/1` hands roadrunner back THAT request, not the one it was called
%% with, as roadrunner's handler contract asks: read again, it has nothing left.
handle_returns_the_threaded_raw_request(Config) when is_list(Config) ->
    Body = ~"body-bytes",
    Req = manual_body_req(Body, arizona_about, #{}),
    {{Status, _Headers, _RespBody}, ReqOut} = arizona_roadrunner_http:handle(Req),
    ?assertEqual(200, Status),
    ?assertMatch(#{body_reader := _}, ReqOut),
    ?assertMatch({ok, <<>>, _}, roadrunner_req:read_body(ReqOut)).

%% Same threading on the error arm: a render crash still returns the advanced
%% request.
handle_returns_the_threaded_raw_request_on_a_render_crash(Config) when is_list(Config) ->
    Body = ~"body-bytes",
    Req = manual_body_req(Body, arizona_crashable, #{crash_on_mount => true}),
    {{Status, _Headers, _RespBody}, ReqOut} = arizona_roadrunner_http:handle(Req),
    ?assertEqual(500, Status),
    ?assertMatch(#{body_reader := _}, ReqOut),
    ?assertMatch({ok, <<>>, _}, roadrunner_req:read_body(ReqOut)).

%% --------------------------------------------------------------------
%% Manual-mode body read failures
%% --------------------------------------------------------------------

%% In manual mode the body is read on demand, so the cap roadrunner enforces
%% up front in auto mode surfaces only when a middleware reads it. Auto mode
%% answers an oversized body 413; the on-demand read must too, not crash.
manual_body_over_the_cap_halts_with_413(Config) when is_list(Config) ->
    Body = ~"0123456789",
    Req = framed_body_req(Body, Body, byte_size(Body) - 1, arizona_about, #{}),
    ?assertMatch({{413, _, _}, _}, arizona_roadrunner_http:handle(Req)).

%% The client declared more bytes than it sent and the connection closed: a
%% malformed request, answered 400 like auto mode answers it.
manual_body_cut_short_halts_with_400(Config) when is_list(Config) ->
    Req = framed_body_req(~"0123456789", ~"01234", 1024, arizona_about, #{}),
    ?assertMatch({{400, _, _}, _}, arizona_roadrunner_http:handle(Req)).

%% A chunked body's trailer block obeys the request-header limits; auto mode
%% answers an oversized trailer field 431, like an oversized header.
manual_body_oversized_trailer_halts_with_431(Config) when is_list(Config) ->
    Reader = body_reader(
        chunked,
        ~"0\r\nx-trailer: far-longer-than-the-line-limit\r\n\r\n",
        closed(),
        1024,
        {16, 10240, 100}
    ),
    Req = body_req(Reader, arizona_about, #{}),
    ?assertMatch({{431, _, _}, _}, arizona_roadrunner_http:handle(Req)).

%% Roadrunner hands back a body that arrived in several socket reads as
%% iodata; `arizona_req:body()` is a binary, so the adapter flattens it.
body_read_across_recvs_is_a_binary(Config) when is_list(Config) ->
    Recv = fun(_Deadline) -> {ok, ~"56789"} end,
    Reader = body_reader({content_length, 10}, ~"01234", Recv, 1024, ?TRAILER_LIMITS),
    Raw = body_req(Reader, arizona_about, #{}),
    ?assertMatch(
        {ok, ~"0123456789", _}, arizona_req:body(arizona_roadrunner_req:new(Raw))
    ).

%% --------------------------------------------------------------------
%% Keep-alive framing
%% --------------------------------------------------------------------

%% A guard, not a test of the threading above: a manual-mode body read on a
%% keep-alive connection leaves the pipelined next request intact, or closes
%% the connection and says so. Roadrunner drains from the latest reader it
%% remembers, so even a handler returning an older request passes; a server
%% that drained a stale reader would pull the next request's bytes and answer
%% it 400.
manual_body_read_keeps_pipelining_intact(Config) ->
    Port = ?config(port, Config),
    {ok, Sock} = gen_tcp:connect(
        "127.0.0.1", Port, [binary, {active, false}, {packet, raw}]
    ),
    try
        Body = ~"hello-body-0123456789",
        Head = [
            "GET /echo_body HTTP/1.1\r\nHost: localhost\r\nContent-Length: ",
            integer_to_binary(byte_size(Body)),
            "\r\n\r\n"
        ],
        %% Send the headers alone so the manual body_reader is built with an
        %% empty buffer -- the body then has to come off the socket, which is
        %% what makes a re-read observable.
        ok = gen_tcp:send(Sock, Head),
        ok = timer:sleep(150),
        ok = gen_tcp:send(Sock, Body),
        ok = timer:sleep(150),
        %% Pipelined follow-up on the same keep-alive connection.
        ok = gen_tcp:send(Sock, ~"GET /echo_body HTTP/1.1\r\nHost: localhost\r\n\r\n"),
        Data = recv_until_quiet(Sock, <<>>),
        case binary:match(Data, ~"connection: close") of
            nomatch ->
                ?assertEqual([~"HTTP/1.1 200 OK", ~"HTTP/1.1 200 OK"], status_lines(Data));
            _ ->
                ?assertEqual([~"HTTP/1.1 200 OK"], status_lines(Data))
        end
    after
        ok = gen_tcp:close(Sock)
    end.

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

%% A hand-built roadrunner request in manual body mode: the body sits in the
%% reader's buffer, so the body-reading middleware needs no socket.
manual_body_req(Body, Handler, Bindings) ->
    framed_body_req(Body, Body, 1024, Handler, Bindings).

%% `Declared` sizes the content-length framing; `Buffered` is what actually
%% arrived (the socket then reports closed); `Max` is the body cap.
framed_body_req(Declared, Buffered, Max, Handler, Bindings) ->
    Framing = {content_length, byte_size(Declared)},
    Reader = body_reader(Framing, Buffered, closed(), Max, ?TRAILER_LIMITS),
    body_req(Reader, Handler, Bindings).

%% A socket with nothing past the buffer.
closed() -> fun(_Deadline) -> {error, closed} end.

%% Built by roadrunner itself, since what a reader is made of is its own.
body_reader(Framing, Buffered, Recv, Max, TrailerLimits) ->
    Deadline = erlang:monotonic_time(millisecond) + 5000,
    roadrunner_conn:make_body_reader(Framing, Buffered, Recv, Max, TrailerLimits, Deadline).

body_req(Reader, Handler, Bindings) ->
    #{
        method => ~"GET",
        path => ~"/echo_body",
        target => ~"/echo_body",
        version => {1, 1},
        headers => [{~"host", ~"localhost"}],
        bindings => #{},
        %% Roadrunner gives every request it parses an ID.
        request_id => ~"0123456789abcdef",
        body_reader => Reader,
        state => #{
            arizona => #{
                handler => Handler,
                bindings => Bindings,
                middlewares => [arizona_middleware:extract([body])],
                trailing_slash => never
            }
        }
    }.

%% The status line of every response found in `Data`.
status_lines(Data) ->
    [
        hd(binary:split(binary:part(Data, Pos, min(64, byte_size(Data) - Pos)), ~"\r\n"))
     || {Pos, _Len} <- binary:matches(Data, ~"HTTP/1.1 ")
    ].

%% Read until the peer goes quiet for 500 ms (or closes). Both responses are on
%% the wire well before that; a server that drained a stale reader sends one
%% 200 then a 400.
recv_until_quiet(Sock, Acc) ->
    case gen_tcp:recv(Sock, 0, 500) of
        {ok, Data} -> recv_until_quiet(Sock, <<Acc/binary, Data/binary>>);
        {error, _} -> Acc
    end.

%% --------------------------------------------------------------------
%% HTTP response transforms
%% --------------------------------------------------------------------

%% The router-suite tests pin the COMPILED shape; this one proves the wire
%% behavior the docs promise. Controller leg: the etag transform tags a
%% deterministic body and answers the conditional with 304. Live leg: the
%% compress-outermost composition -- the identity and gzip responses carry
%% the SAME weak tag (the etag hashed the pre-compression body), the gzip
%% body really is the encoded identity body, and the conditional still 304s
%% through compression.
transforms_apply_over_the_wire(Config) when is_list(Config) ->
    Port = ?config(port, Config),
    {200, ApiHeaders, ApiBody} = raw_get(Port, ~"/etag_api", []),
    #{~"etag" := ApiTag} = ApiHeaders,
    ?assertMatch(<<"W/\"", _/binary>>, ApiTag),
    ?assertEqual(~"stable-transform-probe-body", ApiBody),
    {304, _, <<>>} = raw_get(Port, ~"/etag_api", [{~"if-none-match", ApiTag}]),
    {200, PlainHeaders, PlainBody} = raw_get(Port, ~"/etag_page", []),
    #{~"etag" := PageTag} = PlainHeaders,
    ?assertNot(is_map_key(~"content-encoding", PlainHeaders)),
    {200, GzipHeaders, GzipBody} = raw_get(Port, ~"/etag_page", [
        {~"accept-encoding", ~"gzip"}
    ]),
    ?assertEqual(~"gzip", maps:get(~"content-encoding", GzipHeaders)),
    ?assertEqual(PageTag, maps:get(~"etag", GzipHeaders)),
    ?assertEqual(PlainBody, zlib:gunzip(GzipBody)),
    {304, _, <<>>} = raw_get(Port, ~"/etag_page", [
        {~"accept-encoding", ~"gzip"},
        {~"if-none-match", PageTag}
    ]).

%% A `?json` route answers GET and HEAD with its JSON document under
%% `application/json`, an HTML route with `text/html`, and a render crash with
%% no error template configured is plain text.
page_carries_its_targets_content_type(Config) when is_list(Config) ->
    Port = ?config(port, Config),
    {200, NativeHeaders, NativeBody} = raw_get(Port, ~"/json_page", []),
    ?assertEqual(~"application/json", maps:get(~"content-type", NativeHeaders)),
    ?assertMatch(#{~"type" := ~"Column"}, json:decode(NativeBody)),
    {200, HeadHeaders, <<>>} = raw_request(Port, ~"HEAD", ~"/json_page", []),
    ?assertEqual(~"application/json", maps:get(~"content-type", HeadHeaders)),
    {200, HtmlHeaders, _} = raw_get(Port, ~"/etag_page", []),
    ?assertEqual(~"text/html; charset=utf-8", maps:get(~"content-type", HtmlHeaders)),
    Req = manual_body_req(~"", arizona_crashable, #{crash_on_mount => true}),
    {{500, CrashHeaders, _}, _} = arizona_roadrunner_http:handle(Req),
    ?assertEqual(
        {~"content-type", ~"text/plain; charset=utf-8"},
        lists:keyfind(~"content-type", 1, CrashHeaders)
    ).

%% --------------------------------------------------------------------
%% CORS
%% --------------------------------------------------------------------

%% roadrunner gates a route's method allowlist before any per-route middleware,
%% so the router must open OPTIONS on a cors route or the transform never sees
%% the preflight -- it would be a 405 on both route kinds.
cors_answers_a_preflight(Config) when is_list(Config) ->
    Port = ?config(port, Config),
    Preflight = [
        {~"origin", ~"https://other.example"},
        {~"access-control-request-method", ~"POST"}
    ],
    ?assertMatch(
        {204,
            #{
                ~"access-control-allow-origin" := ~"https://other.example",
                ~"access-control-allow-methods" := ~"POST",
                ~"vary" := ~"Origin"
            },
            <<>>},
        raw_request(Port, ~"OPTIONS", ~"/cors_api", Preflight)
    ),
    ?assertMatch(
        {204, #{~"access-control-allow-origin" := ~"https://other.example"}, <<>>},
        raw_request(Port, ~"OPTIONS", ~"/cors_page", Preflight)
    ),
    %% A disallowed origin still gets the transform's answer (no
    %% allow-origin), not a 405.
    {204, Denied, <<>>} = raw_request(Port, ~"OPTIONS", ~"/cors_api", [
        {~"origin", ~"https://evil.example"},
        {~"access-control-request-method", ~"POST"}
    ]),
    ?assertNot(is_map_key(~"access-control-allow-origin", Denied)).

%% An OPTIONS that is not a preflight passes through the transform; it must be
%% answered with the path's Allow set, never run the controller action or
%% render the live page, which declared no OPTIONS.
cors_route_answers_a_plain_options(Config) when is_list(Config) ->
    Port = ?config(port, Config),
    {204, ApiHeaders, <<>>} = raw_request(Port, ~"OPTIONS", ~"/cors_api", []),
    %% The DELETE sibling shares the path, so it is listed too.
    ?assertEqual(~"DELETE, OPTIONS, POST", maps:get(~"allow", ApiHeaders)),
    ?assertNot(is_map_key(~"content-type", ApiHeaders)),
    {204, PageHeaders, <<>>} = raw_request(Port, ~"OPTIONS", ~"/cors_page", []),
    ?assertEqual(~"GET, HEAD, OPTIONS", maps:get(~"allow", PageHeaders)),
    %% With an Origin but no Access-Control-Request-Method it is an actual
    %% CORS request: same answer, decorated by the transform.
    ?assertMatch(
        {204,
            #{
                ~"allow" := ~"DELETE, OPTIONS, POST",
                ~"access-control-allow-origin" := ~"https://other.example"
            },
            <<>>},
        raw_request(Port, ~"OPTIONS", ~"/cors_api", [{~"origin", ~"https://other.example"}])
    ).

%% Opening OPTIONS changes nothing else: the declared verbs still reach their
%% handlers (decorated when cross-origin), and a 405 advertises OPTIONS now
%% that the path answers it.
cors_route_keeps_its_verbs_and_405(Config) when is_list(Config) ->
    Port = ?config(port, Config),
    Len0 = [{~"content-length", ~"0"}],
    ?assertMatch(
        {200, #{~"access-control-allow-origin" := ~"https://other.example"},
            ~"stable-transform-probe-body"},
        raw_request(Port, ~"POST", ~"/cors_api", [{~"origin", ~"https://other.example"} | Len0])
    ),
    ?assertMatch(
        {200, _, ~"stable-transform-probe-body"}, raw_request(Port, ~"DELETE", ~"/cors_api", Len0)
    ),
    ?assertMatch(
        {405, #{~"allow" := ~"DELETE, OPTIONS, POST"}, _},
        raw_request(Port, ~"PUT", ~"/cors_api", Len0)
    ),
    ?assertMatch(
        {405, #{~"allow" := ~"GET, HEAD, OPTIONS"}, _},
        raw_request(Port, ~"POST", ~"/cors_page", Len0)
    ),
    ?assertMatch({200, _, _}, raw_get(Port, ~"/cors_page", [])).

%% The Allow set is the one a 405 on that URL carries, so a sibling matching
%% the same URL through a different pattern is listed too.
cors_plain_options_allow_follows_pattern_overlaps(Config) when is_list(Config) ->
    Port = ?config(port, Config),
    [
        ?assertMatch(
            {204, #{~"allow" := ~"DELETE, OPTIONS, POST"}, <<>>},
            raw_request(Port, ~"OPTIONS", Path, [])
        )
     || Path <- [~"/ov/42", ~"/ovl/me", ~"/ovw/x"]
    ],
    ok.

%% The transform answers the preflight, but the default Origin check still
%% refuses the cross-origin request that follows: an origin a cors route
%% serves must also be trusted (csrf_origins) or the route opt out.
cors_beside_default_origin_check(Config) when is_list(Config) ->
    Port = ?config(port, Config),
    ?assertMatch(
        {204, #{~"access-control-allow-origin" := ~"https://other.example"}, <<>>},
        raw_request(Port, ~"OPTIONS", ~"/cors_guarded", [
            {~"origin", ~"https://other.example"},
            {~"access-control-request-method", ~"POST"}
        ])
    ),
    ?assertMatch(
        {403, _, _},
        raw_request(Port, ~"POST", ~"/cors_guarded", [
            {~"origin", ~"https://other.example"}, {~"content-length", ~"0"}
        ])
    ).

cors_transform() ->
    arizona_middleware:cors(#{origins => [~"https://other.example"], methods => [~"POST"]}).

%% An asset route serves files: GET and HEAD. roadrunner_static ignores the
%% method, so without an allowlist any other verb would be served the file
%% too; the router gates it to a 405 with the Allow set.
asset_route_answers_get_and_head_only(Config) when is_list(Config) ->
    Port = ?config(port, Config),
    ?assertMatch({200, _, ~"asset-bytes"}, raw_get(Port, ~"/files/app.txt", [])),
    ?assertMatch({200, _, <<>>}, raw_request(Port, ~"HEAD", ~"/files/app.txt", [])),
    Len0 = [{~"content-length", ~"0"}],
    [
        ?assertMatch(
            {405, #{~"allow" := ~"GET, HEAD"}, _},
            raw_request(Port, Method, ~"/files/app.txt", Len0)
        )
     || Method <- [~"POST", ~"DELETE", ~"OPTIONS"]
    ],
    %% A cors asset route still lets the preflight through to the transform.
    ?assertMatch(
        {204, #{~"access-control-allow-origin" := ~"https://other.example"}, <<>>},
        raw_request(Port, ~"OPTIONS", ~"/cors_files/app.txt", [
            {~"origin", ~"https://other.example"},
            {~"access-control-request-method", ~"GET"}
        ])
    ),
    %% A plain OPTIONS there is answered with the Allow set, not the file.
    ?assertMatch(
        {204, #{~"allow" := ~"GET, HEAD, OPTIONS"}, <<>>},
        raw_request(Port, ~"OPTIONS", ~"/cors_files/app.txt", [])
    ),
    ?assertMatch(
        {405, #{~"allow" := ~"GET, HEAD, OPTIONS"}, _},
        raw_request(Port, ~"POST", ~"/cors_files/app.txt", Len0)
    ).

%% --------------------------------------------------------------------
%% Reloader state
%% --------------------------------------------------------------------

%% A listener serving a reload route stopped in the same node takes the node's
%% reload URL along.
stopped_reload_listener_clears_the_reload_url(Config) when is_list(Config) ->
    undefined = persistent_term:get(arizona_reload_url, undefined),
    Listener = arizona_reload_listener_test,
    {ok, _} = arizona_roadrunner_server:start(Listener, #{
        routes => [{reload, ~"/listener-reload", #{}}],
        transport_opts => [{port, arizona_test_port:pick()}]
    }),
    try
        ?assertEqual(~"/listener-reload", persistent_term:get(arizona_reload_url, undefined))
    after
        ok = arizona_roadrunner_server:stop(Listener)
    end,
    ?assertEqual(undefined, persistent_term:get(arizona_reload_url, undefined)).

%% A controller only ever sees the server-neutral disconnect, so it ends a loop
%% the same way on every adapter.
loop_disconnect_reaches_the_controller_as_arizona_disconnect(Config) when is_list(Config) ->
    Push = fun(_Data) -> ok end,
    State = {arizona_loop_controller, #{notify => self()}},
    ?assertEqual(
        {ok, State},
        arizona_roadrunner_controller:handle_info({roadrunner_disconnect, closed}, Push, State)
    ),
    receive
        {arizona_loop_controller, Info} -> ?assertEqual({arizona_disconnect, closed}, Info)
    after 1000 -> ct:fail(no_disconnect)
    end.

raw_get(Port, Path, ExtraHeaders) ->
    raw_request(Port, ~"GET", Path, ExtraHeaders).

raw_request(Port, Method, Path, ExtraHeaders) ->
    {ok, Sock} = gen_tcp:connect(
        "127.0.0.1", Port, [binary, {active, false}, {packet, raw}]
    ),
    try
        HeaderLines = [[K, ~": ", V, ~"\r\n"] || {K, V} <- ExtraHeaders],
        ok = gen_tcp:send(Sock, [
            Method,
            ~" ",
            Path,
            ~" HTTP/1.1\r\nhost: localhost\r\nconnection: close\r\n",
            HeaderLines,
            ~"\r\n"
        ]),
        parse_response(recv_until_closed(Sock, <<>>))
    after
        gen_tcp:close(Sock)
    end.

recv_until_closed(Sock, Acc) ->
    case gen_tcp:recv(Sock, 0, 5000) of
        {ok, Data} -> recv_until_closed(Sock, <<Acc/binary, Data/binary>>);
        {error, closed} -> Acc
    end.

parse_response(Raw) ->
    [Head, Body] = binary:split(Raw, ~"\r\n\r\n"),
    [StatusLine | HeaderLines] = binary:split(Head, ~"\r\n", [global]),
    <<"HTTP/1.1 ", StatusBin:3/binary, _/binary>> = StatusLine,
    Headers = maps:from_list([
        {string:lowercase(Name), Value}
     || Line <- HeaderLines,
        [Name, Value] <- [binary:split(Line, ~": ")]
    ]),
    {binary_to_integer(StatusBin), Headers, Body}.
