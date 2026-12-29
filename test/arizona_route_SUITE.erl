-module(arizona_route_SUITE).
-include_lib("stdlib/include/assert.hrl").

-export([all/0]).

-export([kind_names_every_route_shape/1]).
-export([kind_refuses_a_term_that_is_no_route/1]).
-export([unsupported_names_kind_and_adapter/1]).
-export([path_reads_every_shape/1]).
-export([methods_imply_head_and_any/1]).
-export([methods_refuse_a_wildcard_inside_a_list/1]).
-export([steps_put_check_origin_first_unless_opted_out/1]).
-export([transforms_put_compression_outermost/1]).
-export([transforms_refuse_typos/1]).
-export([steps_are_refused_on_a_route_that_runs_none/1]).
-export([middlewares_must_be_a_list/1]).
-export([route_errors_tell_no_value/1]).
-export([asset_cache_ttl_ms_must_be_a_time/1]).
-export([transforms_refuse_a_bad_cors_policy/1]).
-export([live_and_controller_name_what_they_run/1]).
-export([build_opts_derive_from_the_listener/1]).
-export([build_opts_warns_of_development_features/1]).
-export([live_names_the_declared_ending/1]).
-export([malformed_on_event_is_refused/1]).
-export([on_event_is_refused_on_a_route_that_is_not_live/1]).

all() ->
    [
        kind_names_every_route_shape,
        kind_refuses_a_term_that_is_no_route,
        unsupported_names_kind_and_adapter,
        path_reads_every_shape,
        methods_imply_head_and_any,
        methods_refuse_a_wildcard_inside_a_list,
        steps_put_check_origin_first_unless_opted_out,
        transforms_put_compression_outermost,
        transforms_refuse_typos,
        steps_are_refused_on_a_route_that_runs_none,
        middlewares_must_be_a_list,
        route_errors_tell_no_value,
        asset_cache_ttl_ms_must_be_a_time,
        transforms_refuse_a_bad_cors_policy,
        live_and_controller_name_what_they_run,
        build_opts_derive_from_the_listener,
        build_opts_warns_of_development_features,
        live_names_the_declared_ending,
        malformed_on_event_is_refused,
        on_event_is_refused_on_a_route_that_is_not_live
    ].

kind_names_every_route_shape(Config) when is_list(Config) ->
    ?assertEqual(
        [live, ws, asset, asset, controller, controller, controller, mcp, reload],
        [
            arizona_route:kind(R)
         || R <- [
                {live, ~"/", page, #{}},
                {ws, ~"/ws", #{}},
                {asset, ~"/a", {dir, "priv"}},
                {asset, ~"/a", {dir, "priv"}, #{}},
                {post, ~"/c", ctrl, #{}},
                {options, ~"/c", ctrl, #{}},
                {match, '*', ~"/c", ctrl, #{}},
                {mcp, ~"/mcp", server, #{}},
                {reload, ~"/reload", #{}}
            ]
        ]
    ).

%% A route list is plain data (often a sys.config), so a typo -- an unknown tag,
%% a string path, a missing element -- is refused with the valid shapes named.
kind_refuses_a_term_that_is_no_route(Config) when is_list(Config) ->
    [
        ?assertError({unknown_route, Route}, arizona_route:kind(Route))
     || Route <- [
            {lvie, ~"/", page, #{}},
            {live, "/", page, #{}},
            {ws, ~"/ws"},
            {fetch, ~"/c", ctrl, #{}}
        ]
    ],
    Message = format(arizona_route, kind, [{lvie, ~"/", page, #{}}]),
    ?assertNotEqual(nomatch, binary:match(Message, ~"is not a route")),
    %% An adapter may define route shapes of its own, so the message names that
    %% possibility for a shape core does not know.
    ?assertNotEqual(nomatch, binary:match(Message, ~"a route your server adapter defines")).

unsupported_names_kind_and_adapter(Config) when is_list(Config) ->
    ?assertError(
        {unsupported_route, mcp, some_adapter}, arizona_route:unsupported(mcp, some_adapter)
    ),
    Message = format(arizona_route, unsupported, [mcp, some_adapter]),
    ?assertNotEqual(
        nomatch, binary:match(Message, ~"some_adapter server adapter cannot serve a mcp")
    ).

path_reads_every_shape(Config) when is_list(Config) ->
    ?assertEqual(~"/c", arizona_route:path({match, '*', ~"/c", ctrl, #{}})),
    ?assertEqual(~"/c", arizona_route:path({post, ~"/c", ctrl, #{}})),
    ?assertEqual(~"/ws", arizona_route:path({ws, ~"/ws", #{}})).

methods_imply_head_and_any(Config) when is_list(Config) ->
    ?assertEqual([~"GET", ~"HEAD"], arizona_route:methods({live, ~"/", page, #{}})),
    ?assertEqual([~"GET", ~"HEAD"], arizona_route:methods({get, ~"/c", ctrl, #{}})),
    ?assertEqual([~"POST"], arizona_route:methods({post, ~"/c", ctrl, #{}})),
    ?assertEqual(
        [~"PROPFIND", ~"MOVE"],
        arizona_route:methods({match, [~"propfind", move], ~"/c", ctrl, #{}})
    ),
    ?assertEqual(any, arizona_route:methods({match, '*', ~"/c", ctrl, #{}})),
    ?assertEqual(any, arizona_route:methods({ws, ~"/ws", #{}})).

methods_refuse_a_wildcard_inside_a_list(Config) when is_list(Config) ->
    ?assertError(
        wildcard_in_method_list, arizona_route:methods({match, [get, '*'], ~"/c", ctrl, #{}})
    ),
    ?assertError(wildcard_in_method_list, arizona_route:methods({match, [~"*"], ~"/c", ctrl, #{}})).

%% The CSRF check is a default an adapter must not be able to forget: it is
%% part of the steps the route compiles to.
steps_put_check_origin_first_unless_opted_out(Config) when is_list(Config) ->
    Step = {my_mod, my_step},
    Mws = [arizona_middleware:etag(), Step],
    ?assertEqual(
        [{arizona_middleware, check_origin}, Step],
        arizona_route:steps({post, ~"/c", ctrl, #{middlewares => Mws}})
    ),
    ?assertEqual(
        [Step],
        arizona_route:steps({live, ~"/", page, #{middlewares => Mws, check_origin => false}})
    ).

%% A cors policy is checked when the routes compile, on every adapter, with the
%% error roadrunner's own CORS middleware raises: a bad value fails once, loudly,
%% not quietly on each request.
transforms_refuse_a_bad_cors_policy(Config) when is_list(Config) ->
    Route = fun(Policy) ->
        {post, ~"/c", ctrl, #{middlewares => [{http_transform, {cors, Policy}}]}}
    end,
    Good = #{
        origins => [~"https://a.example"],
        methods => [~"POST"],
        headers => reflect,
        expose => [~"x-request-id"],
        credentials => true,
        max_age => 600
    },
    ?assertMatch([_ | _], arizona_route:transforms(Route(Good), #{})),
    ?assertMatch([_ | _], arizona_route:transforms(Route(#{origins => any}), #{})),
    ?assertMatch(
        [_ | _], arizona_route:transforms(Route(#{origins => fun(_) -> true end}), #{})
    ),
    [
        ?assertError(
            {invalid_cors_opt, Key, _},
            arizona_route:transforms(Route(maps:merge(#{origins => any}, Bad)), #{})
        )
     || {Key, Bad} <- [
            {origins, #{origins => ~"https://a.example"}},
            {methods, #{methods => ~"POST"}},
            {headers, #{headers => [x_a]}},
            {expose, #{expose => "x-a"}},
            {credentials, #{credentials => yes}},
            {max_age, #{max_age => -1}}
        ]
    ],
    ?assertError({invalid_cors_opt, origins, undefined}, arizona_route:transforms(Route(#{}), #{})),
    %% Any origin with credentials would let every site act as the user.
    Any = #{origins => any, credentials => true},
    ?assertError(
        {invalid_cors_opt, credentials, true}, arizona_route:transforms(Route(Any), #{})
    ),
    ?assertNotEqual(nomatch, binary:match(format_raise(Route(Any)), ~"List the origins to trust")),
    ?assertMatch(
        [_ | _], arizona_route:transforms(Route(Any#{credentials => false}), #{})
    ),
    ?assertMatch(
        [_ | _], arizona_route:transforms(Route(Any#{origins => fun(_) -> true end}), #{})
    ),
    %% Only a literal sys.config term can be no map at all.
    ?assertError({invalid_cors_opt, config, nope}, arizona_route:transforms(Route(nope), #{})),
    ?assertNotEqual(nomatch, binary:match(format_raise(Route(nope)), ~"policy is nope, not a map")),
    %% The message names the key, its value and the valid shapes.
    Message = format_raise(Route(#{origins => 1})),
    ?assertNotEqual(nomatch, binary:match(Message, ~"the cors transform's origins is 1")),
    ?assertNotEqual(nomatch, binary:match(Message, ~"`reflect`")).

%% The formatted message of the error compiling `Route`'s transforms raises.
format_raise(Route) ->
    try arizona_route:transforms(Route, #{}) of
        Unexpected -> error({no_raise, Unexpected})
    catch
        error:Reason:ST ->
            unicode:characters_to_binary(erl_error:format_exception(error, Reason, ST))
    end.

transforms_put_compression_outermost(Config) when is_list(Config) ->
    Etag = arizona_middleware:etag(),
    Compress = arizona_middleware:compress(),
    Page = {live, ~"/", page, #{middlewares => [Etag]}},
    ?assertEqual([Compress, Etag], arizona_route:transforms(Page, #{})),
    ?assertEqual([Etag], arizona_route:transforms(Page, #{compress => false})),
    Explicit = {post, ~"/c", ctrl, #{middlewares => [Etag, Compress]}},
    ?assertEqual([Compress, Etag], arizona_route:transforms(Explicit, #{compress => false})),
    ?assertEqual(
        [Etag], arizona_route:transforms({post, ~"/c", ctrl, #{middlewares => [Etag]}}, #{})
    ),
    ?assertEqual([], arizona_route:transforms({ws, ~"/ws", #{}}, #{})).

transforms_refuse_typos(Config) when is_list(Config) ->
    ?assertError(
        {unknown_http_transform, etga},
        arizona_route:transforms(
            {live, ~"/", page, #{middlewares => [{http_transform, etga}]}}, #{}
        )
    ).

%% Nothing runs a step on these kinds, so an access check there would be a check
%% that never happens: `kind/1`, which every adapter calls on every route, refuses
%% it. A response transform beside it is not named, but on a `ws` route: that one runs
%% none either.
steps_are_refused_on_a_route_that_runs_none(Config) when is_list(Config) ->
    Etag = arizona_middleware:etag(),
    Step = {my_mod, my_step},
    Routes = fun(Middlewares) ->
        Opts = #{middlewares => Middlewares},
        [
            {ws, {ws, ~"/x", Opts}},
            {asset, {asset, ~"/x", {dir, "priv"}, Opts}},
            {mcp, {mcp, ~"/x", server, Opts}},
            {reload, {reload, ~"/x", Opts}}
        ]
    end,
    [
        begin
            Entries = [Etag || Kind =:= ws] ++ [Step],
            Reason = {middlewares_not_run, Kind, ~"/x", Entries},
            ?assertError(Reason, arizona_route:kind(Route)),
            #{general := Msg} = arizona_route:format_error(Reason, []),
            Text = unicode:characters_to_binary(Msg),
            lists:foreach(
                fun(Part) ->
                    ?assertNotEqual({Kind, nomatch}, {Kind, binary:match(Text, Part)})
                end,
                [
                    atom_to_binary(Kind),
                    ~"/x",
                    ~"{my_mod,my_step}]"
                    | steps_advice(Kind)
                ]
            )
        end
     || {Kind, Route} <:- Routes([Etag, Step])
    ],
    [
        ?assertEqual(Kind, arizona_route:kind(Route))
     || {Kind, Route} <:- Routes([Etag]), Kind =/= ws
    ],
    ?assertError(
        {middlewares_not_run, ws, ~"/x", [Etag]},
        arizona_route:kind({ws, ~"/x", #{middlewares => [Etag]}})
    ),
    ?assertEqual(ws, arizona_route:kind({ws, ~"/x", #{middlewares => []}})),
    %% So its message suggests no transform.
    #{general := WsMsg} = arizona_route:format_error({middlewares_not_run, ws, ~"/x", [Step]}, []),
    ?assertEqual(nomatch, binary:match(unicode:characters_to_binary(WsMsg), ~"http_transform")),
    Opts = #{middlewares => [Step]},
    ?assertEqual(live, arizona_route:kind({live, ~"/x", page, Opts})),
    ?assertEqual(controller, arizona_route:kind({get, ~"/x", ctrl, Opts})).

asset_cache_ttl_ms_must_be_a_time(Config) when is_list(Config) ->
    Route = fun(Ms) -> {asset, ~"/x", {dir, "priv"}, #{cache_ttl_ms => Ms}} end,
    [?assertEqual(asset, arizona_route:kind(Route(Ms))) || Ms <- [0, 1000, infinity]],
    [
        ?assertError({bad_cache_ttl_ms, ~"/x", Told}, arizona_route:kind(Route(Bad)))
     || {Bad, Told} <- [
            {-1, -1},
            {1.5, 1.5},
            {~"1000", redacted},
            {undefined, undefined},
            {{1, second}, {redacted, second}}
        ]
    ],
    ?assertMatch(
        {match, _}, re:run(format(arizona_route, kind, [Route(-1)]), ~"cache_ttl_ms.*/x.*not -1")
    ).

%% A route's `state` or `auth` may hold anything, and the report of a refused start prints the
%% reason. What is no value still shows.
route_errors_tell_no_value(Config) when is_list(Config) ->
    S = ~"S3CRET",
    Named = [{state, redacted}],
    [
        try {arizona_route:kind(Route), arizona_route:live(Route, #{})} of
            Accepted -> error({accepted, Route, Accepted})
        catch
            error:Reason:Stacktrace ->
                ?assertEqual(Expected, Reason),
                #{general := Text} = arizona_route:format_error(Reason, Stacktrace),
                Told = iolist_to_binary([Text, io_lib:format("~0tp", [Stacktrace])]),
                ?assertEqual({Route, nomatch}, {Route, binary:match(Told, S)})
        end
     || {Route, Expected} <- [
            {{get, ~"/x", h, [{state, S}]}, {unknown_route, {get, ~"/x", h, Named}}},
            {{gett, ~"/x", h, [{state, S}]}, {unknown_route, {gett, ~"/x", h, Named}}},
            {
                {live, "/x", h, #{state => S}},
                {unknown_route, {live, "/x", h, #{state => redacted}}}
            },
            {{live, ~"/x", h, S}, {unknown_route, {live, ~"/x", h, redacted}}},
            {
                {live, ~"/x", h, untyped([{state, S} | untyped(S)])},
                {unknown_route, {live, ~"/x", h, redacted}}
            },
            {
                {live, ~"/x", h, #{middlewares => {auth, S}}},
                {bad_middlewares, ~"/x", {auth, redacted}}
            },
            {
                {ws, ~"/x", #{middlewares => [{m, S}]}},
                {middlewares_not_run, ws, ~"/x", [{m, redacted}]}
            },
            {{live, ~"/x", h, #{on_event => [{auth, S}]}}, {bad_on_event, [{auth, redacted}]}}
        ]
    ],
    ?assertError(routes_not_a_list, arizona_route:build_opts(untyped(S), #{})),
    ?assertError(
        routes_not_a_list, arizona_route:build_opts(untyped([{ws, ~"/x", #{}} | untyped(S)]), #{})
    ).

%% Wrong on purpose, which Dialyzer would tell.
untyped(Term) ->
    binary_to_term(term_to_binary(Term)).

%% One middleware written without its list is named, on any kind of route.
middlewares_must_be_a_list(Config) when is_list(Config) ->
    [
        begin
            Opts = #{middlewares => Bad},
            Reason = {bad_middlewares, ~"/x", Told},
            [
                ?assertError(Reason, arizona_route:kind(Route))
             || Route <- [
                    {live, ~"/x", page, Opts},
                    {ws, ~"/x", Opts},
                    {asset, ~"/x", {dir, "priv"}, Opts},
                    {get, ~"/x", ctrl, Opts},
                    {match, '*', ~"/x", ctrl, Opts},
                    {mcp, ~"/x", server, Opts},
                    {reload, ~"/x", Opts}
                ]
            ],
            #{general := Msg} = arizona_route:format_error(Reason, []),
            ?assertNotEqual(nomatch, binary:match(unicode:characters_to_binary(Msg), ~"/x"))
        end
     || {Bad, Told} <- [
            {{my_auth, require_admin}, {my_auth, require_admin}},
            {undefined, undefined},
            {[{my_auth, require_admin}] ++ tail, redacted}
        ]
    ].

steps_advice(ws) -> [~"live routes", ~"csrf_origins"];
steps_advice(asset) -> [~"http_transform", ~"controller"];
steps_advice(mcp) -> [~"http_transform", ~"auth"];
steps_advice(reload) -> [~"http_transform", ~"drop"].

%% The listener option set, built once in core for every adapter: `compress`
%% defaults on, `error_template` only when set, and `reload_url` from the
%% listener's last reload route, which `live/2` then carries onto every live route.
build_opts_derive_from_the_listener(Config) when is_list(Config) ->
    Live = {live, ~"/", page, #{}},
    ?assertEqual(#{compress => true}, arizona_route:build_opts([Live], #{routes => [Live]})),
    Opts = arizona_route:build_opts(
        [Live, {reload, ~"/r1", #{}}, {reload, ~"/r2", #{}}],
        #{compress => false, error_template => {my_err, render}, port => 1}
    ),
    ?assertEqual(
        #{compress => false, error_template => {my_err, render}, reload_url => ~"/r2"}, Opts
    ),
    ?assertMatch(
        #{error_template := {my_err, render}, reload_url := ~"/r2"},
        arizona_route:live(Live, Opts)
    ).

%% One warning per listener names every development feature it has on; a listener
%% with none, an app's own `error_template` included, logs nothing.
build_opts_warns_of_development_features(Config) when is_list(Config) ->
    Live = {live, ~"/", page, #{}},
    [Warning] = warnings(fun() ->
        arizona_route:build_opts(
            [Live, arizona_dev_mcp:route(~"/dev-mcp"), {reload, ~"/dev-reload", #{}}],
            #{error_template => {arizona_error_template, render}}
        )
    end),
    [
        ?assertNotEqual(nomatch, string:find(Warning, Part), Part)
     || Part <- [~"/dev-mcp", ~"/dev-reload", ~"arizona_error_template", ~"not for production"]
    ],
    ?assertEqual(
        [],
        warnings(fun() ->
            arizona_route:build_opts(
                [Live, {mcp, ~"/mcp", my_mcp, #{}}], #{error_template => {my_err, render}}
            )
        end)
    ).

%% The texts of the warnings `Fun` logs from this process.
warnings(Fun) ->
    ok = logger:add_handler(?MODULE, arizona_test_log_handler, #{
        level => warning, config => #{pid => self()}
    }),
    try
        _ = Fun(),
        received_warnings(self())
    after
        ok = logger:remove_handler(?MODULE)
    end.

received_warnings(Self) ->
    receive
        {arizona_test_log_handler, #{
            level := warning, msg := {Format, Args}, meta := #{pid := Self}
        }} ->
            [unicode:characters_to_binary(io_lib:format(Format, Args)) | received_warnings(Self)]
    after 0 -> []
    end.

live_and_controller_name_what_they_run(Config) when is_list(Config) ->
    ?assertEqual(
        #{
            handler => page,
            layouts => [{lay, render}],
            bindings => #{a => 1},
            on_mount => [],
            on_event => [{my_auth, check_event}],
            middlewares => [{arizona_middleware, check_origin}],
            trailing_slash => never,
            error_template => {my_err, render}
        },
        arizona_route:live(
            {live, ~"/", page, #{
                layouts => [{lay, render}],
                bindings => #{a => 1},
                on_event => [{my_auth, check_event}]
            }},
            #{error_template => {my_err, render}}
        )
    ),
    %% No listener `error_template`, none injected: the default template answers.
    ?assertEqual(
        #{
            handler => page,
            layouts => [],
            bindings => #{},
            on_mount => [],
            on_event => [],
            middlewares => [{arizona_middleware, check_origin}],
            trailing_slash => never
        },
        arizona_route:live({live, ~"/", page, #{}}, #{compress => true})
    ),
    ?assertEqual(
        #{
            handler => ctrl,
            action => create,
            state => #{k => v},
            middlewares => [{arizona_middleware, check_origin}]
        },
        arizona_route:controller({post, ~"/c", ctrl, #{action => create, state => #{k => v}}})
    ),
    ?assertEqual("priv", arizona_route:asset_dir({asset, ~"/a", {dir, "priv"}})).

%% Only the path decides: not a key of that name among the route's own options.
live_names_the_declared_ending(Config) when is_list(Config) ->
    [
        ?assertMatch(
            {Path, #{trailing_slash := Ending}},
            {Path, arizona_route:live({live, Path, page, #{trailing_slash => ignored}}, #{})}
        )
     || {Path, Ending} <:- [
            {~"/", never},
            {~"//", never},
            {~"/docs", never},
            {~"//docs", never},
            {~"/docs/", always},
            {~"/items/:id", never},
            {~"/items/:id/", always},
            {~"/w/*rest", as_sent},
            {~"/w/*rest/", as_sent},
            {~"/*rest", as_sent}
        ]
    ].

malformed_on_event_is_refused(Config) when is_list(Config) ->
    Route = fun(OnEvent) -> {live, ~"/", page, #{on_event => OnEvent}} end,
    OneArg = fun(_Event) -> {cont, []} end,
    [
        ?assertError({bad_on_event, Told}, arizona_route:live(Route(Bad), #{}))
     || {Bad, Told} <- [
            {{my_auth, check_event}, {my_auth, check_event}},
            {check_event, check_event},
            {undefined, undefined},
            {[check_event], [check_event]},
            {[OneArg], [OneArg]},
            {[{my_auth, check_event, 2}], [{my_auth, check_event, redacted}]},
            {[{"my_auth", check_event}], [{redacted, check_event}]}
        ]
    ],
    Message = format(arizona_route, live, [Route({my_auth, check_event}), #{}]),
    ?assertMatch({match, _}, re:run(Message, ~"on_event must be a list of hooks")).

on_event_is_refused_on_a_route_that_is_not_live(Config) when is_list(Config) ->
    Opts = #{on_event => [{my_auth, check_event}]},
    [
        ?assertError({on_event_not_live, Kind, ~"/p"}, arizona_route:kind(Route))
     || {Kind, Route} <- [
            {ws, {ws, ~"/p", Opts}},
            {asset, {asset, ~"/p", {dir, "priv"}, Opts}},
            {controller, {post, ~"/p", ctrl, Opts}},
            {controller, {match, '*', ~"/p", ctrl, Opts}},
            {mcp, {mcp, ~"/p", server, Opts}},
            {reload, {reload, ~"/p", Opts}}
        ]
    ],
    ?assertEqual(live, arizona_route:kind({live, ~"/p", page, Opts})),
    [
        ?assertMatch(
            {match, _},
            re:run(
                format(arizona_route, kind, [Route]),
                <<"only a live route takes on_event\\. ", Advice/binary>>
            )
        )
     || {Route, Advice} <- [
            {{ws, ~"/p", Opts}, ~"The events a ws route carries .* set them there"},
            {{asset, ~"/p", {dir, "priv"}, Opts}, ~"This route has no events: drop"},
            {{post, ~"/p", ctrl, Opts}, ~"A controller has no events: check .* in middlewares"},
            {{mcp, ~"/p", server, Opts}, ~"This route has no events: drop"}
        ]
    ].

%% The rendered error of calling `M:F(A...)`, which must raise.
format(M, F, A) ->
    try apply(M, F, A) of
        Value -> error({not_raised, Value})
    catch
        error:Reason:ST -> iolist_to_binary(erl_error:format_exception(error, Reason, ST))
    end.
