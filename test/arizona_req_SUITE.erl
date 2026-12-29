-module(arizona_req_SUITE).
-include_lib("stdlib/include/assert.hrl").

-export([all/0]).
-export([groups/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).

-export([new_stores_method_path_and_qs/1]).
-export([new_accepts_prepopulated_fields/1]).
-export([new_refuses_a_bad_request_id/1]).
-export([new_names_the_missing_keys/1]).
-export([client_scheme_from_a_scheme_and_headers/1]).
-export([delete_resp_header_ignores_case/1]).
-export([method_and_path_are_eager/1]).
-export([scheme_comes_from_the_adapter/1]).
-export([raw_returns_underlying/1]).
-export([bindings_lazy_loads_and_caches/1]).
-export([params_preserves_repeats/1]).
-export([cookies_lazy_loads_and_caches/1]).
-export([headers_lazy_loads_and_caches/1]).
-export([user_agent_returns_header/1]).
-export([user_agent_absent_is_empty/1]).
-export([fetch_seq_reads_page_and_seq/1]).
-export([fetch_seq_absent_is_error/1]).
-export([fetch_seq_malformed_is_error/1]).
-export([body_threads_updated_raw/1]).
-export([body_read_error_is_returned/1]).
-export([put_resp_header_accumulates/1]).
-export([put_resp_cookie_accumulates/1]).
-export([put_resp_status_stashes/1]).
-export([resp_stash_defaults_empty/1]).
-export([flush_returns_lines_in_send_order/1]).
-export([flush_replaces_a_stashed_request_id/1]).
-export([halt_reply_redirects_with_a_location/1]).
-export([halt_reply_uses_a_stashed_status/1]).
-export([halt_reply_without_reason_is_403/1]).
-export([put_flash_serializes_into_resp_cookies/1]).
-export([consume_flash_round_trips_and_clears/1]).
-export([consume_flash_absent_is_empty/1]).
-export([flash_out_reads_outgoing/1]).
-export([seed_flash_merges_incoming/1]).
-export([put_session_serializes_into_resp_cookies/1]).
-export([put_session_merges_onto_incoming/1]).
-export([get_session_reads_effective_state/1]).
-export([delete_session_removes_key/1]).
-export([delete_session_emptying_clears/1]).
-export([clear_session_clears_cookie/1]).
-export([read_session_round_trips_and_does_not_clear/1]).
-export([read_session_caches/1]).
-export([read_session_absent_is_empty/1]).
-export([viewer_mark_follows_the_session/1]).
-export([viewer_mark_without_a_session/1]).
-export([viewer_mark_of_the_app_wins/1]).
-export([viewer_mark_outlives_a_key_rotation/1]).
-export([viewer_mark_never_fails_a_request/1]).
-export([put_viewer_fails_on_a_bad_key/1]).
-export([session_without_room_for_a_mark_is_written/1]).
-export([session_mark_never_reaches_the_app/1]).
-export([call_resolve_route_dispatches_to_adapter/1]).

all() ->
    [{group, accessors}, {group, resolve_route}, {group, node_wide}].

groups() ->
    [
        {accessors, [parallel], [
            new_stores_method_path_and_qs,
            new_accepts_prepopulated_fields,
            new_refuses_a_bad_request_id,
            new_names_the_missing_keys,
            client_scheme_from_a_scheme_and_headers,
            delete_resp_header_ignores_case,
            method_and_path_are_eager,
            scheme_comes_from_the_adapter,
            raw_returns_underlying,
            bindings_lazy_loads_and_caches,
            params_preserves_repeats,
            cookies_lazy_loads_and_caches,
            headers_lazy_loads_and_caches,
            user_agent_returns_header,
            user_agent_absent_is_empty,
            fetch_seq_reads_page_and_seq,
            fetch_seq_absent_is_error,
            fetch_seq_malformed_is_error,
            body_threads_updated_raw,
            body_read_error_is_returned,
            put_resp_header_accumulates,
            put_resp_cookie_accumulates,
            put_resp_status_stashes,
            resp_stash_defaults_empty,
            flush_returns_lines_in_send_order,
            flush_replaces_a_stashed_request_id,
            halt_reply_redirects_with_a_location,
            halt_reply_uses_a_stashed_status,
            halt_reply_without_reason_is_403,
            put_flash_serializes_into_resp_cookies,
            consume_flash_round_trips_and_clears,
            consume_flash_absent_is_empty,
            flash_out_reads_outgoing,
            seed_flash_merges_incoming,
            put_session_serializes_into_resp_cookies,
            put_session_merges_onto_incoming,
            get_session_reads_effective_state,
            delete_session_removes_key,
            delete_session_emptying_clears,
            clear_session_clears_cookie,
            read_session_round_trips_and_does_not_clear,
            read_session_caches,
            read_session_absent_is_empty,
            viewer_mark_follows_the_session,
            viewer_mark_without_a_session,
            viewer_mark_of_the_app_wins,
            session_without_room_for_a_mark_is_written,
            session_mark_never_reaches_the_app
        ]},
        %% Sequential and last: these change the `secret_key` the others use.
        {node_wide, [], [
            viewer_mark_outlives_a_key_rotation,
            viewer_mark_never_fails_a_request,
            put_viewer_fails_on_a_bad_key
        ]},
        {resolve_route, [parallel], [
            call_resolve_route_dispatches_to_adapter
        ]}
    ].

init_per_suite(Config) ->
    application:set_env(arizona, secret_key, ~"test-secret-key-0123456789abcdef"),
    Config.

end_per_suite(_Config) ->
    application:unset_env(arizona, secret_key),
    ok.

%% --------------------------------------------------------------------
%% Accessor cases
%% --------------------------------------------------------------------

new_stores_method_path_and_qs(Config) when is_list(Config) ->
    Req = arizona_req:new(arizona_req_test_adapter, #{}, #{
        method => ~"POST", path => ~"/items", qs => ~"a=1&b", request_id => ~"r1"
    }),
    ?assertEqual(~"POST", arizona_req:method(Req)),
    ?assertEqual(~"/items", arizona_req:path(Req)),
    ?assertEqual(~"a=1&b", arizona_req:qs(Req)).

%% The ID must be a token safe unescaped in a log line, a header or a page, so an
%% adapter's ID outside 1..64 bytes of [A-Za-z0-9_-] fails at once, in its own
%% tests.
new_names_the_missing_keys(Config) when is_list(Config) ->
    All = #{method => ~"GET", path => ~"/", qs => ~"", request_id => ~"test"},
    New = fun(Opts) -> arizona_req:new(arizona_req_test_adapter, #{}, Opts) end,
    ?assertEqual(~"test", arizona_req:request_id(New(All))),
    [
        ?assertError({missing_request_keys, [Key]}, New(maps:remove(Key, All)))
     || Key <- maps:keys(All)
    ],
    Reason =
        try New(maps:without([qs, request_id], All)) of
            Req -> ct:fail({built, Req})
        catch
            error:Error -> Error
        end,
    ?assertEqual({missing_request_keys, [qs, request_id]}, Reason),
    #{general := Message} = arizona_req:format_error(Reason, []),
    ?assertMatch(
        <<"the request was built without `qs` and `request_id`. ", _/binary>>,
        iolist_to_binary(Message)
    ).

new_refuses_a_bad_request_id(Config) when is_list(Config) ->
    New = fun(Id) ->
        arizona_req:new(arizona_req_test_adapter, #{}, #{
            method => ~"GET", path => ~"/", qs => <<>>, request_id => Id
        })
    end,
    [
        ?assertError({bad_request_id, Bad}, New(Bad))
     || Bad <- [
            <<>>, binary:copy(~"a", 65), ~"has space", ~"quo\"te", ~"new\nline", ~"é", undefined
        ]
    ],
    ?assertEqual(~"Az09_-", arizona_req:request_id(New(~"Az09_-"))),
    ?assertEqual(64, byte_size(arizona_req:request_id(New(binary:copy(~"a", 64))))).

%% The forwarded-proto rule on a scheme and headers alone, as an adapter reads it
%% off a request it never wrapped: upgrade-only, first entry, case-insensitive.
client_scheme_from_a_scheme_and_headers(Config) when is_list(Config) ->
    ?assertEqual(https, arizona_req:client_scheme(https, #{~"x-forwarded-proto" => ~"http"})),
    ?assertEqual(
        https, arizona_req:client_scheme(http, #{~"x-forwarded-proto" => ~" HTTPS , http"})
    ),
    ?assertEqual(http, arizona_req:client_scheme(http, #{~"x-forwarded-proto" => ~"http, https"})),
    ?assertEqual(http, arizona_req:client_scheme(http, #{})),
    %% Spaces inside the entry still disqualify it, as before.
    ?assertEqual(http, arizona_req:client_scheme(http, #{~"x-forwarded-proto" => ~"https x"})),
    %% The client's bytes need not be UTF-8: compared byte by byte, they never raise.
    [
        ?assertEqual(http, arizona_req:client_scheme(http, #{~"x-forwarded-proto" => Bad}))
     || Bad <- [<<255>>, <<" ", 255>>, <<"https", 255>>, <<255, ", https">>]
    ].

%% Every stashed header of the name goes, whatever its case; the others stay.
delete_resp_header_ignores_case(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{}),
    Req1 = arizona_req:put_resp_header(Req0, ~"Cache-Control", ~"max-age=60"),
    Req2 = arizona_req:put_resp_header(Req1, ~"x-other", ~"1"),
    Req3 = arizona_req:put_resp_header(Req2, ~"cache-control", ~"public"),
    ?assertEqual(
        [{~"x-other", ~"1"}],
        arizona_req:resp_headers(arizona_req:delete_resp_header(Req3, ~"CACHE-CONTROL"))
    ).

new_accepts_prepopulated_fields(Config) when is_list(Config) ->
    %% Pre-populating a field short-circuits the adapter callback on
    %% first access. Set distinct values in Raw vs Opts; the accessor
    %% must return the Opts value (pre-populated) not the Raw one
    %% (which would come back from the adapter).
    Raw = #{
        bindings => #{~"id" => ~"from_adapter"},
        params => [{~"x", ~"from_adapter"}]
    },
    Req = arizona_req:new(arizona_req_test_adapter, Raw, #{
        method => ~"GET",
        path => ~"/",
        qs => <<>>,
        request_id => ~"r1",
        bindings => #{~"id" => ~"from_opts"},
        params => [{~"x", ~"from_opts"}]
    }),
    {Bindings, Req1} = arizona_req:bindings(Req),
    ?assertEqual(#{~"id" => ~"from_opts"}, Bindings),
    {Params, _Req2} = arizona_req:params(Req1),
    ?assertEqual([{~"x", ~"from_opts"}], Params).

method_and_path_are_eager(Config) when is_list(Config) ->
    Req = arizona_req_test_adapter:new(#{}),
    %% Accessors return direct values, no threading.
    ?assertEqual(~"GET", arizona_req:method(Req)),
    ?assertEqual(~"/", arizona_req:path(Req)).

scheme_comes_from_the_adapter(Config) when is_list(Config) ->
    %% Eager like method/path, and answered by the adapter (the transport knows
    %% whether the connection is TLS -- it is never read off a client header).
    ?assertEqual(http, arizona_req:scheme(arizona_req_test_adapter:new(#{}))),
    ?assertEqual(https, arizona_req:scheme(arizona_req_test_adapter:new(#{scheme => https}))).

raw_returns_underlying(Config) when is_list(Config) ->
    Raw = #{marker => raw_value},
    Req = arizona_req_test_adapter:new(Raw),
    ?assertEqual(Raw, arizona_req:raw(Req)).

bindings_lazy_loads_and_caches(Config) when is_list(Config) ->
    Raw = #{bindings => #{~"user_id" => ~"42"}},
    Req0 = arizona_req_test_adapter:new(Raw),
    %% First call dispatches to the adapter and returns a cached request.
    {Bindings, Req1} = arizona_req:bindings(Req0),
    ?assertEqual(#{~"user_id" => ~"42"}, Bindings),
    ?assertNotEqual(Req0, Req1),
    %% Second call short-circuits via the cache.
    ?assertEqual({Bindings, Req1}, arizona_req:bindings(Req1)).

params_preserves_repeats(Config) when is_list(Config) ->
    Raw = #{params => [{~"tag", ~"a"}, {~"tag", ~"b"}, {~"sort", ~"asc"}]},
    Req = arizona_req_test_adapter:new(Raw),
    {Params, _Req1} = arizona_req:params(Req),
    ?assertEqual([{~"tag", ~"a"}, {~"tag", ~"b"}, {~"sort", ~"asc"}], Params).

cookies_lazy_loads_and_caches(Config) when is_list(Config) ->
    Raw = #{cookies => [{~"session", ~"abc"}]},
    Req0 = arizona_req_test_adapter:new(Raw),
    {Cookies, Req1} = arizona_req:cookies(Req0),
    ?assertEqual([{~"session", ~"abc"}], Cookies),
    ?assertEqual({Cookies, Req1}, arizona_req:cookies(Req1)).

headers_lazy_loads_and_caches(Config) when is_list(Config) ->
    Raw = #{headers => #{~"host" => ~"example.com"}},
    Req0 = arizona_req_test_adapter:new(Raw),
    {Headers, Req1} = arizona_req:headers(Req0),
    ?assertEqual(#{~"host" => ~"example.com"}, Headers),
    ?assertEqual({Headers, Req1}, arizona_req:headers(Req1)).

user_agent_returns_header(Config) when is_list(Config) ->
    UA = ~"Mozilla/5.0 (Windows NT 10.0; Win64) Chrome/120.0 Safari/537.36",
    Req0 = arizona_req_test_adapter:new(#{headers => #{~"user-agent" => UA}}),
    {Got, Req1} = arizona_req:user_agent(Req0),
    ?assertEqual(UA, Got),
    %% Built on headers/1, which caches; a second read short-circuits.
    ?assertEqual({UA, Req1}, arizona_req:user_agent(Req1)).

user_agent_absent_is_empty(Config) when is_list(Config) ->
    Req = arizona_req_test_adapter:new(#{headers => #{}}),
    {Got, _Req1} = arizona_req:user_agent(Req),
    ?assertEqual(<<>>, Got).

%% The `az-fetch-seq` a `latest` fetch carries: its page and its place on it.
fetch_seq_reads_page_and_seq(Config) when is_list(Config) ->
    Page = ~"AbCdEfGhIjKlMnOpQr-_09",
    Req0 = arizona_req_test_adapter:new(#{headers => #{~"az-fetch-seq" => <<Page/binary, ":42">>}}),
    {Got, Req1} = arizona_req:fetch_seq(Req0),
    ?assertEqual({ok, {Page, 42}}, Got),
    %% Built on headers/1, which caches; a second read short-circuits.
    ?assertEqual({Got, Req1}, arizona_req:fetch_seq(Req1)).

fetch_seq_absent_is_error(Config) when is_list(Config) ->
    Req = arizona_req_test_adapter:new(#{headers => #{}}),
    ?assertMatch({error, _}, arizona_req:fetch_seq(Req)).

%% The header is a client claim: anything but `<page>:<n>` -- 22 base64url
%% characters, then a positive decimal integer of at most 16 digits, no sign or
%% leading zero -- is `error`, never a crash.
fetch_seq_malformed_is_error(Config) when is_list(Config) ->
    Page = ~"AbCdEfGhIjKlMnOpQr-_09",
    [
        %% Paired with the value, so a failure names it.
        ?assertMatch(
            {Value, {error, _}},
            {Value,
                arizona_req:fetch_seq(
                    arizona_req_test_adapter:new(#{headers => #{~"az-fetch-seq" => Value}})
                )}
        )
     || Value <- [
            <<>>,
            ~"1",
            Page,
            <<Page/binary, ":">>,
            <<Page/binary, "1">>,
            <<"AbCdEfGhIjKlMnOpQr-_0:1">>,
            <<"AbCdEfGhIjKlMnOpQr-_090:1">>,
            <<"AbCdEfGhIjKlMnOpQr+/09:1">>,
            <<"AbCdEfGhIjKlMnOpQr-_0=:1">>,
            <<"AbCdEfGhIjKlMnOpQr-_\x{e9}9:1">>,
            <<Page/binary, ":0">>,
            <<Page/binary, ":01">>,
            <<Page/binary, ":-1">>,
            <<Page/binary, ":+1">>,
            <<Page/binary, ":1.5">>,
            <<Page/binary, ":1 ">>,
            <<Page/binary, ":1:2">>,
            <<Page/binary, ":12345678901234567">>,
            <<Page/binary, ":1, ", Page/binary, ":2">>
        ]
    ].

body_threads_updated_raw(Config) when is_list(Config) ->
    %% read_body in the test adapter returns {ok, Body, Raw#{body_read => true}}.
    %% The accessor must update both the cached body and the raw.
    Raw = #{body => ~"hello"},
    Req0 = arizona_req_test_adapter:new(Raw),
    {ok, Body, Req1} = arizona_req:body(Req0),
    ?assertEqual(~"hello", Body),
    ?assertEqual(#{body => ~"hello", body_read => true}, arizona_req:raw(Req1)).

body_read_error_is_returned(Config) when is_list(Config) ->
    %% A failed read surfaces the adapter's reason instead of crashing.
    Req = arizona_req_test_adapter:new(#{body_error => too_large}),
    ?assertEqual({error, too_large}, arizona_req:body(Req)).

%% --------------------------------------------------------------------
%% Response stash -- put_resp_header/3, put_resp_cookie/4, put_resp_status/2
%% --------------------------------------------------------------------

put_resp_header_accumulates(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{}),
    ?assertEqual([], arizona_req:resp_headers(Req0)),
    Req1 = arizona_req:put_resp_header(Req0, ~"x-a", ~"1"),
    Req2 = arizona_req:put_resp_header(Req1, ~"x-b", ~"2"),
    %% Newest first.
    ?assertEqual([{~"x-b", ~"2"}, {~"x-a", ~"1"}], arizona_req:resp_headers(Req2)).

put_resp_cookie_accumulates(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{}),
    ?assertEqual([], arizona_req:resp_cookies(Req0)),
    Opts = #{path => ~"/", http_only => true},
    Req1 = arizona_req:put_resp_cookie(Req0, ~"session", ~"abc", Opts),
    Req2 = arizona_req:put_resp_cookie(Req1, ~"theme", ~"dark", #{}),
    ?assertEqual(
        [{~"theme", ~"dark", #{}}, {~"session", ~"abc", Opts}],
        arizona_req:resp_cookies(Req2)
    ).

put_resp_status_stashes(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{}),
    ?assertEqual(undefined, arizona_req:resp_status(Req0)),
    Req1 = arizona_req:put_resp_status(Req0, 401),
    ?assertEqual(401, arizona_req:resp_status(Req1)),
    %% Last write wins.
    Req2 = arizona_req:put_resp_status(Req1, 404),
    ?assertEqual(404, arizona_req:resp_status(Req2)).

resp_stash_defaults_empty(Config) when is_list(Config) ->
    Req = arizona_req_test_adapter:new(#{}),
    ?assertEqual([], arizona_req:resp_headers(Req)),
    ?assertEqual([], arizona_req:resp_cookies(Req)),
    ?assertEqual(undefined, arizona_req:resp_status(Req)).

%% Send order: cookies then headers, each oldest first, so a cookie written
%% twice goes out with its latest value last -- the one a browser keeps.
flush_returns_lines_in_send_order(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{}),
    ?assertEqual([{~"x-request-id", ~"test-request"}], arizona_req:flush(Req0)),
    Req1 = arizona_req:put_resp_header(Req0, ~"x-a", [~"1", ~"0"]),
    Req2 = arizona_req:put_resp_header(Req1, ~"x-b", ~"2"),
    Req3 = arizona_req:put_resp_cookie(Req2, ~"theme", ~"dark", #{path => ~"/"}),
    Req4 = arizona_req:put_resp_cookie(Req3, ~"theme", ~"light", #{path => ~"/"}),
    ?assertEqual(
        [
            {~"set-cookie", ~"theme=dark; Path=/"},
            {~"set-cookie", ~"theme=light; Path=/"},
            {~"x-a", ~"10"},
            {~"x-b", ~"2"},
            {~"x-request-id", ~"test-request"}
        ],
        arizona_req:flush(Req4)
    ).

%% `x-request-id` is the framework's: one a middleware stashed, any case of the
%% name, is replaced, so the response names exactly the ID its log lines carry.
flush_replaces_a_stashed_request_id(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{request_id => ~"real-id"}),
    Req1 = arizona_req:put_resp_header(Req0, ~"X-Request-Id", ~"forged"),
    Req2 = arizona_req:put_resp_header(Req1, ~"x-request-id", ~"forged-too"),
    ?assertEqual([{~"x-request-id", ~"real-id"}], arizona_req:flush(Req2)).

halt_reply_redirects_with_a_location(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{}),
    Req1 = arizona_req:put_resp_cookie(Req0, ~"gate", ~"seen", #{}),
    Req2 = arizona_req:redirect(Req1, 303, ~"/login"),
    ?assertEqual(
        {303, [
            {~"set-cookie", ~"gate=seen"},
            {~"x-request-id", ~"test-request"},
            {~"location", ~"/login"}
        ]},
        arizona_req:halt_reply(Req2)
    ).

halt_reply_uses_a_stashed_status(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{}),
    Req1 = arizona_req:put_resp_header(Req0, ~"www-authenticate", ~"Basic"),
    ?assertEqual(
        {401, [{~"www-authenticate", ~"Basic"}, {~"x-request-id", ~"test-request"}]},
        arizona_req:halt_reply(arizona_req:put_resp_status(Req1, 401))
    ).

halt_reply_without_reason_is_403(Config) when is_list(Config) ->
    ?assertEqual(
        {403, [{~"x-request-id", ~"test-request"}]},
        arizona_req:halt_reply(arizona_req_test_adapter:new(#{}))
    ).

put_flash_serializes_into_resp_cookies(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{}),
    Req1 = arizona_req:put_flash(Req0, error, ~"Invalid email or password."),
    %% resp_cookies includes the signed flash cookie, which round-trips back.
    [{Name, Value, Opts}] = arizona_req:resp_cookies(Req1),
    ?assertEqual(~"az_flash", Name),
    ?assert(maps:get(max_age, Opts) > 0),
    ?assertEqual(#{~"error" => ~"Invalid email or password."}, arizona_flash:decode(Value)).

consume_flash_round_trips_and_clears(Config) when is_list(Config) ->
    %% A request carrying a valid flash cookie reads it, and the response clears
    %% it (read-once).
    Encoded = arizona_flash:encode(#{~"error" => ~"nope"}),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_flash", Encoded}]}),
    {Flash, Req1} = arizona_req:consume_flash(Req0),
    ?assertEqual(#{~"error" => ~"nope"}, Flash),
    ?assertEqual(Flash, arizona_req:flash(Req1)),
    [{~"az_flash", <<>>, Opts}] = arizona_req:resp_cookies(Req1),
    ?assertEqual(0, maps:get(max_age, Opts)).

consume_flash_absent_is_empty(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{cookies => []}),
    {Flash, Req1} = arizona_req:consume_flash(Req0),
    ?assertEqual(#{}, Flash),
    %% Nothing consumed and nothing set -> no flash cookie on the response.
    ?assertEqual([], arizona_req:resp_cookies(Req1)).

flash_out_reads_outgoing(Config) when is_list(Config) ->
    %% flash_out exposes the flash a middleware stashed via put_flash/3, so a
    %% transport can carry it in-process; absent it is empty.
    Req0 = arizona_req_test_adapter:new(#{}),
    ?assertEqual(#{}, arizona_req:flash_out(Req0)),
    Req1 = arizona_req:put_flash(Req0, error, ~"boom"),
    ?assertEqual(#{~"error" => ~"boom"}, arizona_req:flash_out(Req1)).

seed_flash_merges_incoming(Config) when is_list(Config) ->
    %% seed_flash seeds the incoming flash with no cookie: flash/1 and consume_flash/1
    %% read it back, and a second seed merges (last write wins per key).
    Req0 = arizona_req_test_adapter:new(#{cookies => []}),
    Req1 = arizona_req:seed_flash(Req0, #{~"error" => ~"seeded"}),
    ?assertEqual(#{~"error" => ~"seeded"}, arizona_req:flash(Req1)),
    {Flash, _Req2} = arizona_req:consume_flash(Req1),
    ?assertEqual(#{~"error" => ~"seeded"}, Flash),
    %% Merge: a new key is added, an existing key is overwritten.
    Req3 = arizona_req:seed_flash(Req1, #{~"info" => ~"more", ~"error" => ~"new"}),
    ?assertEqual(#{~"error" => ~"new", ~"info" => ~"more"}, arizona_req:flash(Req3)).

put_session_serializes_into_resp_cookies(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{cookies => []}),
    Req1 = arizona_req:put_session(Req0, user_id, ~"42"),
    %% resp_cookies includes the encrypted session cookie, which round-trips back.
    [{Name, Value, Opts}] = arizona_req:resp_cookies(Req1),
    ?assertEqual(~"az_session", Name),
    ?assert(maps:get(max_age, Opts) > 0),
    ?assertEqual(#{~"user_id" => ~"42"}, arizona_session:decode(Value)).

%% The cookie is another one after each write, the mark is the session's: kept by a write,
%% new after a clear, and the same whether anything read the session or not.
viewer_mark_follows_the_session(Config) when is_list(Config) ->
    First = arizona_req:put_session(arizona_req_test_adapter:new(#{cookies => []}), user, 1),
    %% Nobody until the client comes back with the cookie: one that keeps none starts another
    %% session with every connect. So does a tab whose user signed out in another one.
    ?assertEqual(<<>>, arizona_req:viewer_mark(First)),

    Next = next_request(First),
    Mark = arizona_req:viewer_mark(Next),
    ?assertMatch(<<_:22/binary>>, Mark),
    {#{~"user" := 1}, Read} = arizona_req:read_session(Next),
    ?assertEqual(Mark, arizona_req:viewer_mark(Read)),

    Written = arizona_req:put_session(Next, cart, 2),
    ?assertEqual(Mark, arizona_req:viewer_mark(Written)),
    ?assertEqual(Mark, arizona_req:viewer_mark(next_request(Written))),

    Cleared = arizona_req:clear_session(Next),
    ?assertEqual(<<>>, arizona_req:viewer_mark(Cleared)),
    ?assertEqual(<<>>, arizona_req:viewer_mark(arizona_req:delete_session(Next, user))),
    Other = arizona_req:put_session(Cleared, user, 2),
    ?assertNotEqual(Mark, arizona_req:viewer_mark(Other)),
    ?assertEqual(
        arizona_req:viewer_mark(Other), arizona_req:viewer_mark(next_request(Other))
    ).

viewer_mark_without_a_session(Config) when is_list(Config) ->
    Mark = fun(Cookies) ->
        arizona_req:viewer_mark(arizona_req_test_adapter:new(#{cookies => Cookies}))
    end,
    ?assertEqual(<<>>, Mark([])),
    ?assertEqual(<<>>, Mark([{~"az_session", ~"forged"}])),
    %% Somebody, but nobody can tell who: a cookie from before there were marks, up to the
    %% first request after its next write.
    Old = arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode(#{~"user" => 1})}]
    }),
    ?assertEqual(undefined, arizona_req:viewer_mark(Old)),
    {_, Read} = arizona_req:read_session(Old),
    ?assertEqual(undefined, arizona_req:viewer_mark(Read)),
    Written = arizona_req:put_session(Old, a, 1),
    ?assertEqual(undefined, arizona_req:viewer_mark(Written)),
    ?assertMatch(<<_:22/binary>>, arizona_req:viewer_mark(next_request(Written))).

%% The largest session that fits must still be written: without a mark, then.
session_without_room_for_a_mark_is_written(Config) when is_list(Config) ->
    Empty = arizona_req_test_adapter:new(#{cookies => []}),
    Fits = fun(Size) ->
        try arizona_session:encode(#{~"v" => binary:copy(~"x", Size)}) of
            _ -> true
        catch
            error:{session_too_large, _, _} -> false
        end
    end,
    Largest = lists:last(lists:takewhile(Fits, lists:seq(2500, 4096))),
    Value = binary:copy(~"x", Largest),
    Next = next_request(arizona_req:put_session(Empty, v, Value)),
    ?assertEqual(undefined, arizona_req:viewer_mark(Next)),
    ?assertMatch({#{~"v" := Value}, _}, arizona_req:read_session(Next)).

viewer_mark_of_the_app_wins(Config) when is_list(Config) ->
    Req = arizona_req:put_session(arizona_req_test_adapter:new(#{cookies => []}), user, 1),
    Mark = fun(Viewer) -> arizona_req:viewer_mark(arizona_req:put_viewer(Req, Viewer)) end,
    ?assertEqual(Mark({login, 7}), Mark({login, 7})),
    ?assertNotEqual(Mark({login, 7}), Mark({login, 8})),
    ?assertNotEqual(arizona_req:viewer_mark(next_request(Req)), Mark({login, 7})),
    %% As on a route without the call, where nobody has a session.
    ?assertEqual(<<>>, Mark(undefined)),
    %% The client learns nothing of it.
    ?assertEqual(nomatch, binary:match(Mark(~"alice"), ~"alice")).

viewer_mark_outlives_a_key_rotation(Config) when is_list(Config) ->
    Next = next_request(
        arizona_req:put_session(arizona_req_test_adapter:new(#{cookies => []}), user, 1)
    ),
    Mark = arizona_req:viewer_mark(Next),
    with_env(
        #{secret_key => binary:copy(~"n", 32), secret_key_previous => [arizona_crypto:secret()]},
        fun() -> ?assertEqual(Mark, arizona_req:viewer_mark(Next)) end
    ).

%% A route may use neither sessions nor cookies, so nothing wrong with them may keep its
%% page from connecting.
viewer_mark_never_fails_a_request(Config) when is_list(Config) ->
    None = arizona_req_test_adapter:new(#{cookies => []}),
    Stray = arizona_req_test_adapter:new(#{cookies => [{~"az_session", ~"another app's"}]}),
    Unreadable = arizona_req_test_adapter:new(#{cookies => unreadable}),
    [
        with_env(#{secret_key => Key}, fun() ->
            ?assertEqual(<<>>, arizona_req:viewer_mark(None)),
            ?assertEqual(undefined, arizona_req:viewer_mark(Stray)),
            ?assertEqual(undefined, arizona_req:viewer_mark(Unreadable)),
            [
                ?assertMatch(
                    {reply, _, _}, arizona_socket:init(arizona_root_counter, #{}, Req, #{})
                )
             || Req <- [None, Stray, Unreadable]
            ]
        end)
     || Key <- [{env, "ARIZONA_TEST_KEY_THAT_IS_NOT_SET"}, ~""]
    ].

%% It fails the page's own request, where the app sees it, not every connect after it.
put_viewer_fails_on_a_bad_key(Config) when is_list(Config) ->
    Req = arizona_req_test_adapter:new(#{cookies => []}),
    with_env(#{secret_key_previous => [<<>>]}, fun() ->
        ?assertError({secret_key_previous_invalid, _}, arizona_req:put_viewer(Req, {login, 7}))
    end).

with_env(Env, Fun) ->
    Before = [{Key, application:get_env(arizona, Key)} || Key <- maps:keys(Env)],
    maps:foreach(fun(Key, Value) -> ok = application:set_env(arizona, Key, Value) end, Env),
    try
        Fun()
    after
        lists:foreach(
            fun
                ({Key, undefined}) -> ok = application:unset_env(arizona, Key);
                ({Key, {ok, Value}}) -> ok = application:set_env(arizona, Key, Value)
            end,
            Before
        )
    end.

session_mark_never_reaches_the_app(Config) when is_list(Config) ->
    First = arizona_req:put_session(arizona_req_test_adapter:new(#{cookies => []}), user, 1),
    {Session, Read} = arizona_req:read_session(next_request(First)),
    ?assertEqual(#{~"user" => 1}, Session),
    ?assertEqual(#{~"user" => 1}, arizona_req:session(Read)),
    ?assertEqual(error, arizona_req:get_session(Read, '_az_sid')),
    ?assertError({reserved_session_key, ~"_az_sid"}, arizona_req:put_session(Read, '_az_sid', 1)),
    %% With its last own key gone nothing is left, so the cookie is cleared.
    ?assertMatch(
        [{~"az_session", <<>>, _}], arizona_req:resp_cookies(arizona_req:delete_session(Read, user))
    ).

%% The browser's next request, with the cookies `Req` was answered with.
next_request(Req) ->
    arizona_req_test_adapter:new(#{
        cookies => [{Name, Value} || {Name, Value, _Opts} <- arizona_req:resp_cookies(Req)]
    }).

put_session_merges_onto_incoming(Config) when is_list(Config) ->
    %% A write merges onto the existing session even without the fetch_session
    %% middleware: the first write seeds session_out from the incoming cookie.
    Encoded = arizona_session:encode(#{~"a" => 1}),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Encoded}]}),
    Req1 = arizona_req:put_session(Req0, b, 2),
    [{~"az_session", Value, _Opts}] = arizona_req:resp_cookies(Req1),
    ?assertEqual(#{~"a" => 1, ~"b" => 2}, arizona_session:decode(Value)).

get_session_reads_effective_state(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{cookies => []}),
    Req1 = arizona_req:put_session(Req0, x, 9),
    ?assertEqual({ok, 9}, arizona_req:get_session(Req1, x)),
    ?assertEqual(error, arizona_req:get_session(Req1, missing)),
    ?assertEqual(default, arizona_req:get_session(Req1, missing, default)),
    ?assertEqual(#{~"x" => 9}, arizona_req:session(Req1)).

delete_session_removes_key(Config) when is_list(Config) ->
    Encoded = arizona_session:encode(#{~"a" => 1, ~"b" => 2}),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Encoded}]}),
    Req1 = arizona_req:delete_session(Req0, a),
    ?assertEqual(#{~"b" => 2}, arizona_req:session(Req1)),
    [{~"az_session", Value, _Opts}] = arizona_req:resp_cookies(Req1),
    ?assertEqual(#{~"b" => 2}, arizona_session:decode(Value)).

delete_session_emptying_clears(Config) when is_list(Config) ->
    %% Deleting the last key empties the session, so the response clears the cookie.
    Encoded = arizona_session:encode(#{~"only" => 1}),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Encoded}]}),
    Req1 = arizona_req:delete_session(Req0, only),
    [{~"az_session", <<>>, Opts}] = arizona_req:resp_cookies(Req1),
    ?assertEqual(0, maps:get(max_age, Opts)).

clear_session_clears_cookie(Config) when is_list(Config) ->
    Encoded = arizona_session:encode(#{~"user_id" => ~"42"}),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Encoded}]}),
    Req1 = arizona_req:clear_session(Req0),
    ?assertEqual(#{}, arizona_req:session(Req1)),
    [{~"az_session", <<>>, Opts}] = arizona_req:resp_cookies(Req1),
    ?assertEqual(0, maps:get(max_age, Opts)).

read_session_round_trips_and_does_not_clear(Config) when is_list(Config) ->
    %% The durable counterpart to consume_flash: a read returns the session but,
    %% unlike flash, does NOT mark it for clearing -- the response emits no cookie.
    Encoded = arizona_session:encode(#{~"user_id" => ~"42"}),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Encoded}]}),
    {Session, Req1} = arizona_req:read_session(Req0),
    ?assertEqual(#{~"user_id" => ~"42"}, Session),
    ?assertEqual(Session, arizona_req:session(Req1)),
    ?assertEqual([], arizona_req:resp_cookies(Req1)).

read_session_caches(Config) when is_list(Config) ->
    Encoded = arizona_session:encode(#{~"a" => 1}),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Encoded}]}),
    {Session, Req1} = arizona_req:read_session(Req0),
    %% Idempotent: a second read returns the cached value and the same request.
    ?assertEqual({Session, Req1}, arizona_req:read_session(Req1)).

read_session_absent_is_empty(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{cookies => []}),
    {Session, Req1} = arizona_req:read_session(Req0),
    ?assertEqual(#{}, Session),
    ?assertEqual([], arizona_req:resp_cookies(Req1)).

%% --------------------------------------------------------------------
%% resolve_route -- exercises the optional callback wiring
%% --------------------------------------------------------------------

call_resolve_route_dispatches_to_adapter(Config) when is_list(Config) ->
    Routes = #{~"/items" => {items_handler, #{bindings => #{kind => ~"item"}}}},
    Raw = #{routes => Routes},
    {ok, Handler, RouteOpts, NavReq} = arizona_req:call_resolve_route(
        arizona_req_test_adapter, ~"/items", ~"q=1", Raw
    ),
    ?assertEqual(items_handler, Handler),
    ?assertEqual(#{bindings => #{kind => ~"item"}}, RouteOpts),
    ?assertEqual(~"/items", arizona_req:path(NavReq)),
    ?assertEqual(arizona_req_test_adapter, arizona_req:adapter(NavReq)),
    %% A path that does not resolve to a live route returns `error`, not a crash.
    ?assertEqual(
        error,
        arizona_req:call_resolve_route(arizona_req_test_adapter, ~"/nope", ~"", Raw)
    ).
