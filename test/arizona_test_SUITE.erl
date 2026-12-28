-module(arizona_test_SUITE).
-moduledoc "What `arizona_test:request/1` builds, and what it refuses.".
-include_lib("stdlib/include/assert.hrl").

-export([all/0]).
-export([groups/0]).
-export([init_per_testcase/2]).
-export([end_per_testcase/2]).

-export([request_has_defaults/1]).
-export([request_holds_its_fields/1]).
-export([session_shows_once_read/1]).
-export([session_reads_back_as_from_the_cookie/1]).
-export([session_reads_back_as_from_the_store/1]).
-export([store_that_cannot_be_read_grants_nothing/1]).
-export([body_that_cannot_be_read_answers_its_error/1]).
-export([session_can_be_written/1]).
-export([flash_shows_once_read/1]).
-export([origin_check_knows_the_host/1]).
-export([login_check_needs_no_secret_key/1]).
-export([unknown_field_is_refused/1]).
-export([value_no_server_hands_over_is_refused/1]).

-export([check_login/2]).

all() ->
    [{group, main}].

%% In sequence: some cases set the app's environment.
groups() ->
    [
        {main, [], [
            request_has_defaults,
            request_holds_its_fields,
            session_shows_once_read,
            session_reads_back_as_from_the_cookie,
            session_reads_back_as_from_the_store,
            store_that_cannot_be_read_grants_nothing,
            body_that_cannot_be_read_answers_its_error,
            session_can_be_written,
            flash_shows_once_read,
            origin_check_knows_the_host,
            login_check_needs_no_secret_key,
            unknown_field_is_refused,
            value_no_server_hands_over_is_refused
        ]}
    ].

init_per_testcase(_Case, Config) ->
    ok = application:unset_env(arizona, secret_key),
    ok = application:unset_env(arizona, session_store),
    Config.

end_per_testcase(_Case, Config) ->
    ok = application:unset_env(arizona, secret_key),
    ok = application:unset_env(arizona, session_store),
    Config.

request_has_defaults(Config) when is_list(Config) ->
    Req = arizona_test:request(),
    ?assertEqual(
        {~"GET", ~"/", <<>>, http, ~"test"},
        {
            arizona_req:method(Req),
            arizona_req:path(Req),
            arizona_req:qs(Req),
            arizona_req:scheme(Req),
            arizona_req:request_id(Req)
        }
    ),
    ?assertMatch({Bindings, _} when map_size(Bindings) =:= 0, arizona_req:bindings(Req)),
    ?assertMatch({[], _}, arizona_req:params(Req)),
    ?assertMatch({[], _}, arizona_req:cookies(Req)),
    {Headers, _} = arizona_req:headers(Req),
    ?assertEqual(#{~"host" => ~"localhost"}, Headers),
    ?assertEqual({{127, 0, 0, 1}, 50000}, arizona_req:peer(Req)),
    ?assertMatch({ok, <<>>, _}, arizona_req:body(Req)),
    ?assertMatch({Session, _} when map_size(Session) =:= 0, arizona_req:read_session(Req)).

request_holds_its_fields(Config) when is_list(Config) ->
    Req = arizona_test:request(#{
        method => ~"POST",
        path => ~"/items/42",
        qs => ~"a=1&flag&b=x%20y",
        bindings => #{~"id" => ~"42"},
        headers => #{~"User-Agent" => [~"Probe", ~"/1"], ~"Host" => ~"shop.test"},
        cookies => [{~"theme", ~"dark"}],
        body => [~"name=", ~"Ada"],
        scheme => https,
        peer => {{10, 0, 0, 7}, 4000},
        request_id => ~"r1"
    }),
    ?assertEqual(~"POST", arizona_req:method(Req)),
    ?assertEqual(~"/items/42", arizona_req:path(Req)),
    ?assertEqual(https, arizona_req:scheme(Req)),
    ?assertEqual(~"r1", arizona_req:request_id(Req)),
    ?assertMatch({#{~"id" := ~"42"}, _}, arizona_req:bindings(Req)),
    ?assertMatch(
        {[{~"a", ~"1"}, {~"flag", true}, {~"b", ~"x y"}], _}, arizona_req:params(Req)
    ),
    {Headers, _} = arizona_req:headers(Req),
    ?assertEqual(
        #{~"user-agent" => ~"Probe/1", ~"host" => ~"shop.test", ~"cookie" => ~"theme=dark"},
        Headers
    ),
    ?assertEqual({{10, 0, 0, 7}, 4000}, arizona_req:peer(Req)),
    ?assertMatch({[{~"theme", ~"dark"}], _}, arizona_req:cookies(Req)),
    ?assertMatch({ok, ~"name=Ada", _}, arizona_req:body(Req)).

%% A route that forgot `fetch_session` sees no session in the app, so not here either.
session_shows_once_read(Config) when is_list(Config) ->
    Req0 = arizona_test:request(#{session => #{~"user_id" => 42}}),
    ?assertEqual(#{}, arizona_req:session(Req0)),
    {cont, Req, Bindings} = arizona_middleware:fetch_session(Req0, #{}),
    ?assertEqual(#{session => #{~"user_id" => 42}}, Bindings),
    ?assertEqual({ok, 42}, arizona_req:get_session(Req, user_id)).

%% The helper's session and the same one written, sent and read by real requests.
session_reads_back_as_from_the_cookie(Config) when is_list(Config) ->
    Session = #{user_id => 42, role => admin, ~"tags" => [a, ~"b"], limit => 1.5},
    ok = application:set_env(arizona, secret_key, binary:copy(~"k", 32)),
    Written = maps:fold(
        fun(Key, Value, Req) -> arizona_req:put_session(Req, Key, Value) end,
        arizona_test:request(),
        Session
    ),
    [{Name, Cookie, _Opts}] = arizona_req:resp_cookies(Written),
    {Real, _} = arizona_req:read_session(arizona_test:request(#{cookies => [{Name, Cookie}]})),
    ?assertMatch(#{~"role" := ~"admin"}, Real),
    ?assertMatch({Real, _}, arizona_req:read_session(arizona_test:request(#{session => Session}))).

session_reads_back_as_from_the_store(Config) when is_list(Config) ->
    ok = application:set_env(arizona, session_store, arizona_session_store_ets),
    {ok, _} = arizona_session_store_ets:start_link(),
    Req0 = arizona_test:request(#{session => #{role => admin}}),
    {Session, Req} = arizona_req:read_session(Req0),
    ?assertEqual(#{~"role" => admin}, Session),
    %% An empty session is none, here as in the cookie store.
    {_, NoSession} = arizona_req:read_session(arizona_test:request(#{session => #{}})),
    ?assertEqual(undefined, arizona_req:session_id(NoSession)),
    %% A logout reaches the entry.
    Id = arizona_req:session_id(Req),
    ?assertEqual({ok, Session}, arizona_session_store_ets:get(Id)),
    ok = arizona_req:commit_session(arizona_req:clear_session(Req)),
    ?assertEqual(no_session, arizona_session_store_ets:get(Id)).

store_that_cannot_be_read_grants_nothing(Config) when is_list(Config) ->
    ok = application:set_env(arizona, session_store, arizona_failing_session_store),
    Req0 = arizona_test:request(#{session => {error, econnrefused}}),
    {cont, Req, Bindings} = arizona_middleware:fetch_session(Req0, #{}),
    ?assertMatch(#{session := Session} when map_size(Session) =:= 0, Bindings),
    ?assertEqual({error, econnrefused}, arizona_req:session_error(Req)),
    ?assert(is_binary(arizona_req:session_id(Req))).

body_that_cannot_be_read_answers_its_error(Config) when is_list(Config) ->
    Req = arizona_test:request(#{body => {error, too_large}}),
    ?assertEqual({error, too_large}, arizona_req:body(Req)).

session_can_be_written(Config) when is_list(Config) ->
    ok = application:set_env(arizona, secret_key, binary:copy(~"k", 32)),
    Req = arizona_req:put_session(
        arizona_test:request(#{session => #{user_id => 42}}), theme, ~"dark"
    ),
    ?assertEqual(#{~"user_id" => 42, ~"theme" => ~"dark"}, arizona_req:session(Req)),
    [{Name, Cookie, _}] = arizona_req:resp_cookies(Req),
    {Next, _} = arizona_req:read_session(arizona_test:request(#{cookies => [{Name, Cookie}]})),
    ?assertEqual(arizona_req:session(Req), Next).

flash_shows_once_read(Config) when is_list(Config) ->
    Req0 = arizona_test:request(#{flash => #{notice => saved}}),
    ?assertEqual(#{}, arizona_req:flash(Req0)),
    {cont, Req, Bindings} = arizona_middleware:fetch_flash(Req0, #{}),
    ?assertMatch(#{flash := #{~"notice" := ~"saved"}}, Bindings),
    ?assertEqual(#{~"notice" => ~"saved"}, arizona_req:flash(Req)),
    {_, NoFlash} = arizona_req:consume_flash(arizona_test:request(#{flash => #{}})),
    ?assertEqual([], arizona_req:resp_cookies(NoFlash)),
    %% Shown once: the response clears it.
    ?assertMatch([{_, <<>>, #{max_age := 0}}], arizona_req:resp_cookies(Req)).

%% A same-origin form passes the check a route runs by default, another site's does not.
origin_check_knows_the_host(Config) when is_list(Config) ->
    Check = fun(Origin) ->
        arizona_middleware:check_origin(
            arizona_test:request(#{method => ~"POST", headers => #{~"origin" => Origin}}), #{}
        )
    end,
    ?assertMatch({cont, _, _}, Check(~"http://localhost")),
    ?assertMatch({halt, _}, Check(~"http://evil.test")).

login_check_needs_no_secret_key(Config) when is_list(Config) ->
    Steps = [{arizona_middleware, fetch_session}, {?MODULE, check_login}],
    Run = fun(Fields) ->
        arizona_middleware:apply_middlewares(Steps, arizona_test:request(Fields), #{})
    end,
    {halt, Halted} = Run(#{path => ~"/account"}),
    ?assertEqual({302, ~"/login"}, arizona_req:halted_redirect(Halted)),
    ?assertMatch(
        {cont, _, #{user := 42}}, Run(#{path => ~"/account", session => #{user_id => 42}})
    ).

unknown_field_is_refused(Config) when is_list(Config) ->
    ?assertError(
        {unknown_request_fields, [header, params]},
        arizona_test:request(maps:from_keys([params, header], []))
    ),
    #{general := Message} = arizona_test:format_error({unknown_request_fields, [header]}, []),
    ?assertMatch(
        <<"a test request has no `header`. Its fields are `bindings`, `body`, ", _/binary>>,
        iolist_to_binary(Message)
    ).

value_no_server_hands_over_is_refused(Config) when is_list(Config) ->
    [
        begin
            ?assertError(
                {bad_request_field, Field, Value}, arizona_test:request(#{Field => Value})
            ),
            #{general := Message} = arizona_test:format_error(
                {bad_request_field, Field, Value}, []
            ),
            ?assertNotEqual(nomatch, string:find(Message, atom_to_binary(Field)))
        end
     || {Field, Value} <:- [
            {method, get},
            {method, ~"get"},
            {path, ~"account"},
            {path, ~"/account?tab=2"},
            {path, "/account"},
            {qs, ~"?tab=2"},
            {qs, ~"tab=a b"},
            {method, ~"GET /"},
            {method, <<255>>},
            {path, ~"/a b"},
            {bindings, #{~"id" => 42}},
            {bindings, #{~"rest" => [a]}},
            {headers, #{~"cookie" => ~"theme=dark"}},
            {headers, #{~"X-A" => ~"1", ~"x-a" => ~"2"}},
            {cookies, [{~"a", ~"b; c=d"}]},
            {cookies, [{~"a=b", ~"c"}]},
            {cookies, [{~"a", ~" b"}]},
            {headers, #{~"" => ~"1"}},
            {headers, #{~"a b" => ~"1"}},
            {headers, #{~"x-a" => ~"1\r\nx-b: 2"}},
            {session, #{user => {a, 1}}},
            {session, #{1 => a}},
            {session, #{a => 1, ~"a" => 2}},
            {flash, #{notice => self()}},
            {peer, ~"127.0.0.1"},
            {bindings, #{id => ~"42"}},
            {headers, [{~"accept", ~"*/*"}]},
            {headers, #{accept => ~"*/*"}},
            {headers, #{~"accept" => any}},
            {cookies, #{~"theme" => ~"dark"}},
            {cookies, [{~"theme", dark}]},
            {body, #{name => ~"Ada"}},
            {body, {error, no_such_reason}},
            {session, {error, no_store_configured}},
            {session, [{user_id, 42}]},
            {flash, ~"saved"},
            {scheme, ~"https"}
        ]
    ],
    ?assertError({bad_request_id, <<>>}, arizona_test:request(#{request_id => <<>>})).

%% The login check of an app.
check_login(Req, #{session := #{~"user_id" := UserId}} = Bindings) ->
    {cont, Req, Bindings#{user => UserId}};
check_login(Req, _Bindings) ->
    {halt, arizona_req:redirect(Req, 302, ~"/login")}.
