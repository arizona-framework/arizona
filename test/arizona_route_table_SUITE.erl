-module(arizona_route_table_SUITE).
-include_lib("stdlib/include/assert.hrl").

%% The route table every adapter shares: which routes compile, which are refused as
%% dead, and what a request matches. The live routes name a handler that is never
%% called, since a table is only compiled and matched here.

-export([all/0]).
-export([groups/0]).
-export([match_binds_and_decodes/1]).
-export([every_spelling_of_a_path_is_one_route/1]).
-export([routes_differing_in_escapes_are_one/1]).
-export([route_literals_are_decoded_once/1]).
-export([method_routing/1]).
-export([allow_lists_the_methods_of_a_path/1]).
-export([asset_route_matches_below_its_path/1]).
-export([wildcard_must_be_last/1]).
-export([fully_shadowed_route_is_refused/1]).
-export([shadowing_needs_every_method/1]).
-export([shadowing_follows_the_pattern/1]).
-export([unsupported_route_kind_is_refused/1]).

all() ->
    [{group, table}].

groups() ->
    [
        {table, [parallel], [
            match_binds_and_decodes,
            every_spelling_of_a_path_is_one_route,
            routes_differing_in_escapes_are_one,
            route_literals_are_decoded_once,
            method_routing,
            allow_lists_the_methods_of_a_path,
            asset_route_matches_below_its_path,
            wildcard_must_be_last,
            fully_shadowed_route_is_refused,
            shadowing_needs_every_method,
            shadowing_follows_the_pattern,
            unsupported_route_kind_is_refused
        ]}
    ].

%% --------------------------------------------------------------------
%% Matching
%% --------------------------------------------------------------------

match_binds_and_decodes(Config) when is_list(Config) ->
    Table = compile([get_route(~"/users/:name"), get_route(~"/files/*path")]),
    ?assertMatch(
        {ok, #{route := {get, ~"/users/:name", _, _}}, #{~"name" := ~"a b/c"}},
        arizona_route_table:match(~"GET", ~"/users/a%20b%2Fc", Table)
    ),
    ?assertMatch(
        {ok, #{route := {get, ~"/files/*path", _, _}}, #{~"path" := [~"x", ~"é"]}},
        arizona_route_table:match(~"GET", ~"/files/x/%C3%A9", Table)
    ),
    %% A malformed escape is kept as written.
    ?assertMatch(
        {ok, _, #{~"name" := ~"%G1"}}, arizona_route_table:match(~"GET", ~"/users/%G1", Table)
    ),
    ?assertEqual(not_found, arizona_route_table:match(~"GET", ~"/users", Table)).

%% Else a guarded route could be passed by, into a wildcard after it, under a name the
%% guard does not match and a file system does.
every_spelling_of_a_path_is_one_route(Config) when is_list(Config) ->
    Table = compile([
        get_route(~"/files/a+b/*rest"), get_route(~"/files/my%20docs/:name"), get_route(~"/*all")
    ]),
    Route = fun(Path) ->
        {ok, #{route := {get, Declared, _, _}}, Bindings} =
            arizona_route_table:match(~"GET", Path, Table),
        {Declared, Bindings}
    end,
    [
        ?assertEqual({Path, {~"/files/a+b/*rest", #{~"rest" => [~"x"]}}}, {Path, Route(Path)})
     || Path <- [
            ~"/files/a+b/x",
            ~"/files/a%2Bb/x",
            ~"/files/a%2bb/x",
            ~"/%66iles/a+%62/%78",
            ~"/./files/%2e/a+b/./x/.",
            %% A WebSocket frame may name a path with no slash before it.
            ~"./files/a+b/x",
            ~"files/a+b/x"
        ]
    ],
    [
        ?assertEqual({Path, {~"/files/my%20docs/:name", #{~"name" => ~"x"}}}, {Path, Route(Path)})
     || Path <- [~"/files/my%20docs/x", ~"/files/m%79%20docs/x", ~"/files/my docs/x"]
    ],
    %% An escaped slash is part of its segment, and a dot-dot is the handler's to refuse.
    [
        ?assertEqual({Path, {~"/*all", #{~"all" => All}}}, {Path, Route(Path)})
     || {Path, All} <- [
            {~"/files/a+b%2Fx", [~"files", ~"a+b/x"]},
            {~"/files/x/../a+b/x", [~"files", ~"x", ~"..", ~"a+b", ~"x"]},
            {~"/files/%2E%2E/x", [~"files", ~"..", ~"x"]},
            {~"/files/.a/x", [~"files", ~".a", ~"x"]}
        ]
    ],
    ?assertEqual([~"GET", ~"HEAD"], arizona_route_table:allow(~"/files/%61+b/x", Table)),
    [?assertEqual({~"/*all", #{~"all" => []}}, Route(Path)) || Path <- [~"/", ~".", ~"/%2E", <<>>]].

%% A route is read as a path is, its `:` and `*` before its escapes: an escaped one is text.
route_literals_are_decoded_once(Config) when is_list(Config) ->
    Table = compile([
        get_route(~"/./a/%2E/b"), get_route(~"/%3Aid"), get_route(~"/%2Aall"), get_route(~"/%G1%41")
    ]),
    [
        ?assertMatch(
            {ok, #{route := {get, Declared, _, _}}, #{}} when is_binary(Declared),
            arizona_route_table:match(~"GET", Path, Table)
        )
     || {Path, Declared} <- [
            {~"/a/b", ~"/./a/%2E/b"},
            {~"/:id", ~"/%3Aid"},
            {~"/%3aid", ~"/%3Aid"},
            {~"/*all", ~"/%2Aall"},
            {~"/%G1%41", ~"/%G1%41"}
        ]
    ],
    [
        ?assertEqual({Path, not_found}, {Path, arizona_route_table:match(~"GET", Path, Table)})
     || Path <- [~"/other", ~"/%G1A"]
    ].

routes_differing_in_escapes_are_one(Config) when is_list(Config) ->
    ?assertError(
        {unreachable_route, 2, ~"/café", _},
        compile([get_route(~"/caf%C3%A9"), get_route(~"/café")])
    ).

method_routing(Config) when is_list(Config) ->
    Table = compile([get_route(~"/a"), route(post, ~"/a"), route('*', ~"/any")]),
    ?assertMatch(
        {ok, #{route := {post, ~"/a", _, _}}, _},
        arizona_route_table:match(~"POST", ~"/a", Table)
    ),
    ?assertEqual(
        {method_not_allowed, [~"GET", ~"HEAD", ~"POST"]},
        arizona_route_table:match(~"DELETE", ~"/a", Table)
    ),
    ?assertMatch({ok, _, _}, arizona_route_table:match(~"PROPFIND", ~"/any", Table)).

allow_lists_the_methods_of_a_path(Config) when is_list(Config) ->
    Table = compile([get_route(~"/a"), route(post, ~"/a"), route('*', ~"/any")]),
    ?assertEqual([~"GET", ~"HEAD", ~"POST"], arizona_route_table:allow(~"/a", Table)),
    %% No set can enumerate "every method".
    ?assertEqual([], arizona_route_table:allow(~"/any", Table)),
    ?assertEqual([], arizona_route_table:allow(~"/none", Table)).

asset_route_matches_below_its_path(Config) when is_list(Config) ->
    Table = compile([{asset, ~"/assets", {dir, ~"priv"}}]),
    ?assertMatch(
        {ok, _, #{~"path" := [~"js", ~"app.js"]}},
        arizona_route_table:match(~"GET", ~"/assets/js/app.js", Table)
    ),
    ?assertMatch(
        {method_not_allowed, _}, arizona_route_table:match(~"POST", ~"/assets/a.js", Table)
    ).

%% --------------------------------------------------------------------
%% Refused tables
%% --------------------------------------------------------------------

wildcard_must_be_last(Config) when is_list(Config) ->
    {Reason, Msg} = refused([get_route(~"/files/*path/edit")]),
    ?assertEqual({invalid_route_path, ~"/files/*path/edit", wildcard_not_last}, Reason),
    ?assertNotEqual(nomatch, binary:match(Msg, ~"/files/*path/edit has a segment after")).

fully_shadowed_route_is_refused(Config) when is_list(Config) ->
    {Reason, Msg} = refused([get_route(~"/users/:id"), get_route(~"/users/new")]),
    ?assertEqual({unreachable_route, 2, ~"/users/new", [{1, ~"/users/:id"}]}, Reason),
    ?assertNotEqual(nomatch, binary:match(Msg, ~"route #2 (/users/new) can never be reached")),
    %% The specific one first is fine.
    ?assertMatch([_, _], compile([get_route(~"/users/new"), get_route(~"/users/:id")])).

shadowing_needs_every_method(Config) when is_list(Config) ->
    Any = fun(Path) -> route('*', Path) end,
    %% Another method keeps it reachable, and finite lists never exhaust "any".
    ?assertMatch([_, _], compile([get_route(~"/a"), route(post, ~"/a")])),
    ?assertMatch([_, _], compile([get_route(~"/a"), Any(~"/a")])),
    ?assertMatch([_, _], compile([route(post, ~"/a"), route([post, put], ~"/a")])),
    %% Two earlier routes that take one method each shadow it together, both named.
    ?assertMatch(
        {{unreachable_route, 3, ~"/a", [{1, ~"/a"}, {2, ~"/:x"}]}, _},
        refused([route(post, ~"/a"), route(put, ~"/:x"), route([post, put], ~"/a")])
    ),
    ?assertMatch(
        {{unreachable_route, 2, ~"/a", [{1, ~"/a"}]}, _}, refused([Any(~"/a"), route(post, ~"/a")])
    ).

shadowing_follows_the_pattern(Config) when is_list(Config) ->
    Shadows = fun(Earlier, Later) ->
        try compile([get_route(Earlier), get_route(Later)]) of
            [_, _] -> false
        catch
            error:{unreachable_route, 2, Later, [{1, Earlier}]} -> true
        end
    end,
    ?assertEqual(
        [true, true, true, true, false, false, false, false],
        [
            Shadows(Earlier, Later)
         || {Earlier, Later} <- [
                {~"/*all", ~"/a/b"},
                {~"/a/*rest", ~"/a/:x/c"},
                {~"/:x/b", ~"/:y/b"},
                {~"/a/:x", ~"/a/b"},
                {~"/a/*rest", ~"/b/c"},
                {~"/a", ~"/a/b"},
                {~"/a/b", ~"/a/:x"},
                {~"/:x", ~"/*all"}
            ]
        ]
    ).

%% arizona_fake_server declares no optional route kind.
unsupported_route_kind_is_refused(Config) when is_list(Config) ->
    ?assertError({unsupported_route, reload, arizona_fake_server}, compile([{reload, ~"/r", #{}}])),
    ?assertError(
        {unsupported_route, mcp, arizona_fake_server}, compile([{mcp, ~"/m", a_handler, #{}}])
    ),
    ?assertMatch([_], compile([get_route(~"/a")])).

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

compile(Routes) ->
    arizona_route_table:compile(Routes, #{}, arizona_fake_server).

get_route(Path) ->
    route(get, Path).

route(Verb, Path) when Verb =:= get; Verb =:= post; Verb =:= put ->
    {Verb, Path, a_controller, #{}};
route(Spec, Path) ->
    {match, Spec, Path, a_controller, #{}}.

refused(Routes) ->
    try compile(Routes) of
        Table -> error({not_refused, Table})
    catch
        error:Reason:ST ->
            #{general := Msg} = arizona_route_table:format_error(Reason, ST),
            {Reason, unicode:characters_to_binary(Msg)}
    end.
