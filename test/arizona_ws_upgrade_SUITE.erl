-module(arizona_ws_upgrade_SUITE).
-moduledoc """
`arizona_ws:upgrade/3`, the server-neutral answer to a WebSocket upgrade
request, over the in-memory `arizona_req_test_adapter` (no listener).
""".
-include_lib("stdlib/include/assert.hrl").

-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).

-export([unknown_path_is_a_404_reply/1]).
-export([halt_is_its_halt_reply/1]).
-export([upgrade_carries_the_flushed_lines/1]).
-export([upgrade_tells_no_value_it_cannot_write/1]).
-export([upgrade_state_carries_the_route_hooks/1]).
-export([user_query_is_rebuilt_as_escaped_ascii/1]).
-export([refusal_asked_for_closes_with_its_code/1]).

all() ->
    [
        unknown_path_is_a_404_reply,
        halt_is_its_halt_reply,
        upgrade_carries_the_flushed_lines,
        upgrade_tells_no_value_it_cannot_write,
        upgrade_state_carries_the_route_hooks,
        user_query_is_rebuilt_as_escaped_ascii,
        refusal_asked_for_closes_with_its_code
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(arizona),
    ok = application:set_env(arizona, secret_key, ~"test-secret-key-0123456789abcdef"),
    Config.

end_per_suite(Config) when is_list(Config) ->
    ok = application:unset_env(arizona, secret_key),
    ok = application:stop(arizona).

%% The reply goes back with the adapter state it belongs to, untouched.
unknown_path_is_a_404_reply(Config) when is_list(Config) ->
    Raw = raw(#{}),
    ?assertEqual(
        {reply, 404, [], Raw},
        arizona_ws:upgrade([{~"_az_path", ~"/missing"}], arizona_req_test_adapter, Raw)
    ).

halt_is_its_halt_reply(Config) when is_list(Config) ->
    Gate = fun(R, _B) ->
        R1 = arizona_req:put_resp_cookie(R, ~"gate", ~"seen", #{}),
        {halt, arizona_req:redirect(R1, 303, ~"/login")}
    end,
    ?assertMatch(
        {reply, 303,
            [{~"set-cookie", ~"gate=seen"}, {~"x-request-id", _}, {~"location", ~"/login"}], #{}},
        arizona_ws:upgrade(
            [{~"_az_path", ~"/"}], arizona_req_test_adapter, raw(#{middlewares => [Gate]})
        )
    ).

upgrade_carries_the_flushed_lines(Config) when is_list(Config) ->
    Stash = fun(R, B) -> {cont, arizona_req:put_resp_cookie(R, ~"probe", ~"ws", #{}), B} end,
    ?assertMatch(
        {upgrade, [{~"set-cookie", ~"probe=ws"}, {~"x-request-id", _}], #{
            handler := arizona_root_counter
        }},
        arizona_ws:upgrade(
            [{~"_az_path", ~"/"}], arizona_req_test_adapter, raw(#{middlewares => [Stash]})
        )
    ).

%% What cannot be written is a session's or a cookie's value, and the server logs the crash.
upgrade_tells_no_value_it_cannot_write(Config) when is_list(Config) ->
    Secret = ~"SECRET-token",
    [
        try
            arizona_ws:upgrade(
                [{~"_az_path", ~"/"}],
                arizona_req_test_adapter,
                (raw(#{middlewares => [fun(Req, B) -> After(Write(Req), B) end]}))#{cookies => []}
            )
        of
            Result -> error({written, Expected, Result})
        catch
            error:Reason:Stacktrace ->
                ?assertEqual(Expected, element(1, Reason)),
                Told = iolist_to_binary(io_lib:format("~0tp", [{Reason, Stacktrace}])),
                ?assertEqual({Expected, nomatch}, {Expected, binary:match(Told, Secret)})
        end
     || After <- [fun(Req, B) -> {cont, Req, B} end, fun(Req, _B) -> {halt, Req} end],
        {Expected, Write} <- [
            {not_storable, fun(Req) -> arizona_req:put_session(Req, ~"t", {Secret, self()}) end},
            {session_too_large, fun(Req) ->
                arizona_req:put_session(
                    Req, ~"t", <<Secret/binary, (binary:copy(~"x", 9000))/binary>>
                )
            end},
            {not_storable, fun(Req) -> arizona_req:put_flash(Req, info, {Secret, self()}) end},
            {invalid_cookie_value, fun(Req) ->
                arizona_req:put_resp_cookie(Req, ~"own", <<Secret/binary, "\r\n">>, #{})
            end}
        ]
    ].

%% A route's `on_event` hooks travel from the resolved route to the live process.
upgrade_state_carries_the_route_hooks(Config) when is_list(Config) ->
    Effect = arizona_js:reload(),
    Hook = fun(_Event, _Bindings) -> {halt, [Effect]} end,
    {upgrade, _, #{on_event := [Hook]} = State} = arizona_ws:upgrade(
        [{~"_az_path", ~"/"}], arizona_req_test_adapter, raw(#{on_event => [Hook]})
    ),
    {reply, _, Socket} = arizona_ws:init(State),
    ?assertMatch(
        {ok, [], [Effect], _},
        arizona_live:handle_event(arizona_socket:live_pid(Socket), ~"counter", ~"inc", #{})
    ),
    ?assertMatch(
        {upgrade, _, #{on_event := []}},
        arizona_ws:upgrade([{~"_az_path", ~"/"}], arizona_req_test_adapter, raw(#{}))
    ).

%% The parsed query is rebuilt for the route without the `_az_*` keys: every
%% octet but the unreserved ones escaped, a reserved character and a byte that
%% is not UTF-8 alike, so it parses back to the same pairs on any server.
user_query_is_rebuilt_as_escaped_ascii(Config) when is_list(Config) ->
    QS = [
        {~"_az_path", ~"/"},
        {~"x", <<255>>},
        {~"k&=", ~"%&=#"},
        {~"y", ~"a b+~-._"},
        {~"_az_reconnect", ~"1"},
        {~"_az_refusal", ~"1"},
        {~"flag", true}
    ],
    {cont, #{req := Req}} = arizona_ws:prepare(QS, arizona_req_test_adapter, raw(#{})),
    ?assertMatch(
        #{resolved_qs := ~"x=%FF&k%26%3D=%25%26%3D%23&y=a%20b%2B~-._&flag"},
        arizona_req:raw(Req)
    ).

%% The upgrade completes only to carry the close code: the socket starts no process
%% and the 101 carries the halt's cookies, not its redirect.
refusal_asked_for_closes_with_its_code(Config) when is_list(Config) ->
    Gate = fun(R, _B) ->
        R1 = arizona_req:put_resp_cookie(R, ~"gate", ~"seen", #{}),
        {halt, arizona_req:redirect(R1, 303, ~"/login")}
    end,
    Raw = raw(#{middlewares => [Gate]}),
    QS = [{~"_az_refusal", ~"1"}],
    {upgrade, Lines, State} = arizona_ws:upgrade(
        [{~"_az_path", ~"/"} | QS], arizona_req_test_adapter, Raw
    ),
    ?assertMatch([{~"set-cookie", ~"gate=seen"}, {~"x-request-id", _}], Lines),
    ?assertMatch({close, 4502, _, _}, arizona_ws:init(State)),
    {close, _, _, Socket} = arizona_ws:init(State),
    ?assertEqual(undefined, arizona_socket:live_pid(Socket)),
    %% A path that is no live route is no refusal.
    ?assertEqual(
        {reply, 404, [], Raw},
        arizona_ws:upgrade([{~"_az_path", ~"/missing"} | QS], arizona_req_test_adapter, Raw)
    ),
    %% Any other value asks for nothing.
    ?assertMatch(
        {reply, 303, _, _},
        arizona_ws:upgrade(
            [{~"_az_path", ~"/"}, {~"_az_refusal", true}], arizona_req_test_adapter, Raw
        )
    ).

raw(RouteOpts) ->
    #{headers => #{}, routes => #{~"/" => {arizona_root_counter, RouteOpts}}}.
