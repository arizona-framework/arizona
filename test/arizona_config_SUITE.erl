-module(arizona_config_SUITE).
-include_lib("stdlib/include/assert.hrl").

-export([all/0]).
-export([groups/0]).

-export([resolve_integer/1]).
-export([resolve_float/1]).
-export([resolve_float_accepts_integer/1]).
-export([resolve_boolean/1]).
-export([resolve_binary/1]).
-export([resolve_atom/1]).
-export([resolve_list_comma_split/1]).
-export([resolve_string_default_kept/1]).
-export([resolve_required_returns_binary/1]).
-export([resolve_non_ascii_value_keeps_its_bytes/1]).
-export([resolve_list_trims_ascii_whitespace_only/1]).
-export([resolve_required_missing_crashes/1]).
-export([resolve_default_when_unset/1]).
-export([resolve_empty_uses_default/1]).
-export([resolve_empty_required_crashes/1]).
-export([resolve_invalid_integer_crashes/1]).
-export([resolve_invalid_boolean_crashes/1]).
-export([resolve_invalid_atom_crashes/1]).
-export([invalid_value_error_is_formatted/1]).
-export([resolve_unsupported_default_crashes_formatted/1]).
-export([env_keyed_pair_error_names_the_reserved_tag/1]).
-export([resolve_scalar_passthrough/1]).
-export([resolve_nested_server_map/1]).
-export([resolve_tls_paths/1]).
-export([resolve_passes_an_improper_list_through/1]).
-export([resolve_leaves_routes_untouched/1]).
-export([get_env_2_resolves/1]).
-export([get_env_2_resolves_default/1]).
-export([get_env_1_resolves/1]).
-export([get_env_1_undefined/1]).

all() ->
    [{group, config}].

groups() ->
    %% Sequential: os env vars are VM-global, so cases must not run concurrently.
    [
        {config, [], [
            resolve_integer,
            resolve_float,
            resolve_float_accepts_integer,
            resolve_boolean,
            resolve_binary,
            resolve_atom,
            resolve_list_comma_split,
            resolve_string_default_kept,
            resolve_required_returns_binary,
            resolve_non_ascii_value_keeps_its_bytes,
            resolve_list_trims_ascii_whitespace_only,
            resolve_required_missing_crashes,
            resolve_default_when_unset,
            resolve_empty_uses_default,
            resolve_empty_required_crashes,
            resolve_invalid_integer_crashes,
            resolve_invalid_boolean_crashes,
            resolve_invalid_atom_crashes,
            invalid_value_error_is_formatted,
            resolve_unsupported_default_crashes_formatted,
            env_keyed_pair_error_names_the_reserved_tag,
            resolve_scalar_passthrough,
            resolve_nested_server_map,
            resolve_tls_paths,
            resolve_passes_an_improper_list_through,
            resolve_leaves_routes_untouched,
            get_env_2_resolves,
            get_env_2_resolves_default,
            get_env_1_resolves,
            get_env_1_undefined
        ]}
    ].

%% --------------------------------------------------------------------
%% resolve/1 -- coercion by default type
%% --------------------------------------------------------------------

resolve_integer(Config) when is_list(Config) ->
    with_env("AZ_CFG_INT", "9001", fun() ->
        ?assertEqual(9001, arizona_config:resolve({env, "AZ_CFG_INT", 8080}))
    end).

resolve_float(Config) when is_list(Config) ->
    with_env("AZ_CFG_FLOAT", "2.5", fun() ->
        ?assertEqual(2.5, arizona_config:resolve({env, "AZ_CFG_FLOAT", 1.0}))
    end).

resolve_float_accepts_integer(Config) when is_list(Config) ->
    %% `list_to_float/1` rejects "2"; for a float default it plainly means 2.0.
    with_env("AZ_CFG_FLOAT_INT", "2", fun() ->
        ?assertEqual(2.0, arizona_config:resolve({env, "AZ_CFG_FLOAT_INT", 1.0}))
    end),
    with_env("AZ_CFG_FLOAT_INT", "2x", fun() ->
        ?assertError(
            {env_invalid_value, "AZ_CFG_FLOAT_INT", redacted, float},
            arizona_config:resolve({env, "AZ_CFG_FLOAT_INT", 1.0})
        )
    end).

resolve_boolean(Config) when is_list(Config) ->
    %% Case-insensitive, and the default's own boolean value is irrelevant to parsing.
    with_env("AZ_CFG_BOOL", "TRUE", fun() ->
        ?assertEqual(true, arizona_config:resolve({env, "AZ_CFG_BOOL", false}))
    end),
    with_env("AZ_CFG_BOOL", "false", fun() ->
        ?assertEqual(false, arizona_config:resolve({env, "AZ_CFG_BOOL", true}))
    end).

resolve_binary(Config) when is_list(Config) ->
    with_env("AZ_CFG_BIN", "hello", fun() ->
        ?assertEqual(~"hello", arizona_config:resolve({env, "AZ_CFG_BIN", ~"default"}))
    end).

resolve_atom(Config) when is_list(Config) ->
    %% `http`/`https` are interned by referencing them here, so list_to_existing_atom works.
    _ = https,
    with_env("AZ_CFG_ATOM", "https", fun() ->
        ?assertEqual(https, arizona_config:resolve({env, "AZ_CFG_ATOM", http}))
    end).

resolve_list_comma_split(Config) when is_list(Config) ->
    %% An empty-list default coerces a comma string into trimmed binaries (csrf_origins shape).
    with_env("AZ_CFG_LIST", "https://a.example, https://b.example ,", fun() ->
        ?assertEqual(
            [~"https://a.example", ~"https://b.example"],
            arizona_config:resolve({env, "AZ_CFG_LIST", []})
        )
    end).

resolve_string_default_kept(Config) when is_list(Config) ->
    %% A char-list (string) default -- e.g. a tls cert path -- keeps the raw string
    %% rather than comma-splitting into binaries.
    with_env("AZ_CFG_PATH", "/etc/ssl/app.pem", fun() ->
        ?assertEqual(
            "/etc/ssl/app.pem", arizona_config:resolve({env, "AZ_CFG_PATH", "priv/cert.pem"})
        )
    end).

resolve_required_returns_binary(Config) when is_list(Config) ->
    with_env("AZ_CFG_REQ", "s3cr3t", fun() ->
        ?assertEqual(~"s3cr3t", arizona_config:resolve({env, "AZ_CFG_REQ"}))
    end).

%% The variable holds UTF-8, which the VM hands over as characters or, under a locale
%% that is not UTF-8, as bytes; it resolves to the same UTF-8 either way.
resolve_non_ascii_value_keeps_its_bytes(Config) when is_list(Config) ->
    Text = ~"é 日本, Å",
    Value =
        case file:native_name_encoding() of
            utf8 -> unicode:characters_to_list(Text);
            latin1 -> binary_to_list(Text)
        end,
    with_env("AZ_CFG_UTF8", Value, fun() ->
        ?assertEqual(Text, arizona_config:resolve({env, "AZ_CFG_UTF8"})),
        ?assertEqual(Text, arizona_config:resolve({env, "AZ_CFG_UTF8", ~"x"})),
        ?assertEqual([~"é 日本", ~"Å"], arizona_config:resolve({env, "AZ_CFG_UTF8", []}))
    end).

%% 16#85 is a line break to the default trim, but also the last byte of "Å" where the VM
%% hands over bytes, so it is kept. A byte that is not UTF-8 does not fail the list.
resolve_list_trims_ascii_whitespace_only(Config) when is_list(Config) ->
    with_env("AZ_CFG_TRIM", "\t a\r\n, \xe9 ,\v\fb\n,c\x85", fun() ->
        [A, NotUtf8, B, C] = arizona_config:resolve({env, "AZ_CFG_TRIM", []}),
        ?assertEqual({~"a", ~"b"}, {A, B}),
        ?assertNotEqual(<<>>, NotUtf8),
        ?assertMatch({$c, 16#85}, {binary:first(C), binary:last(C)})
    end).

resolve_required_missing_crashes(Config) when is_list(Config) ->
    without_env("AZ_CFG_MISSING", fun() ->
        ?assertError(
            {env_not_set, "AZ_CFG_MISSING"},
            arizona_config:resolve({env, "AZ_CFG_MISSING"})
        )
    end).

resolve_default_when_unset(Config) when is_list(Config) ->
    without_env("AZ_CFG_UNSET", fun() ->
        ?assertEqual(8080, arizona_config:resolve({env, "AZ_CFG_UNSET", 8080}))
    end).

%% --------------------------------------------------------------------
%% resolve/1 -- empty and invalid values
%% --------------------------------------------------------------------

resolve_empty_uses_default(Config) when is_list(Config) ->
    %% A set-but-empty var (`PORT=`) is treated as unset: the optional form falls
    %% back to its default rather than trying (and failing) to coerce "".
    with_env("AZ_CFG_EMPTY", "", fun() ->
        ?assertEqual(8080, arizona_config:resolve({env, "AZ_CFG_EMPTY", 8080})),
        ?assertEqual([], arizona_config:resolve({env, "AZ_CFG_EMPTY", []}))
    end).

resolve_empty_required_crashes(Config) when is_list(Config) ->
    %% Empty is unset, so the required form raises `env_not_set` rather than <<>>.
    with_env("AZ_CFG_EMPTY_REQ", "", fun() ->
        ?assertError(
            {env_not_set, "AZ_CFG_EMPTY_REQ"},
            arizona_config:resolve({env, "AZ_CFG_EMPTY_REQ"})
        )
    end).

resolve_invalid_integer_crashes(Config) when is_list(Config) ->
    with_env("AZ_CFG_BADINT", "abc", fun() ->
        ?assertError(
            {env_invalid_value, "AZ_CFG_BADINT", redacted, integer},
            arizona_config:resolve({env, "AZ_CFG_BADINT", 8080})
        )
    end).

resolve_invalid_boolean_crashes(Config) when is_list(Config) ->
    with_env("AZ_CFG_BADBOOL", "yes", fun() ->
        ?assertError(
            {env_invalid_value, "AZ_CFG_BADBOOL", redacted, boolean},
            arizona_config:resolve({env, "AZ_CFG_BADBOOL", false})
        )
    end).

resolve_invalid_atom_crashes(Config) when is_list(Config) ->
    %% An atom default coerces via list_to_existing_atom; a value that is not an
    %% already-known atom raises env_invalid_value rather than a raw badarg. The env
    %% string is never written as an atom literal here, so it stays non-existing.
    with_env("AZ_CFG_BADATOM", "az_cfg_definitely_not_an_atom_42", fun() ->
        ?assertError(
            {env_invalid_value, "AZ_CFG_BADATOM", redacted, atom},
            arizona_config:resolve({env, "AZ_CFG_BADATOM", http})
        )
    end).

invalid_value_error_is_formatted(Config) when is_list(Config) ->
    #{general := General} = arizona_config:format_error(
        {env_invalid_value, "PORT", redacted, integer}, []
    ),
    Msg = unicode:characters_to_binary(General),
    ?assertMatch({_, _}, binary:match(Msg, ~"PORT")),
    ?assertMatch({_, _}, binary:match(Msg, ~"not a valid integer")),
    %% The other types a value can fail to convert to say what they expect.
    [
        with_env("AZ_CFG_INVALID", "nope_not_an_atom", fun() ->
            Raised = formatted_error(fun() ->
                arizona_config:resolve({env, "AZ_CFG_INVALID", Default})
            end),
            ?assertNotEqual(nomatch, binary:match(Raised, Expected), Raised)
        end)
     || {Default, Expected} <- [
            {1.5, ~"not a valid float"},
            {true, ~"not a valid boolean (expected \"true\" or \"false\")"},
            {info, ~"not a valid atom (it must already be a known atom)"}
        ]
    ].

%% A default with no coercion is a broken reference whether or not the variable
%% is set, and says so through `format_error/2` instead of a bare function_clause.
resolve_unsupported_default_crashes_formatted(Config) when is_list(Config) ->
    Defaults = [{map, #{a => 1}}, {tuple, {a, b}}, {list, [a, b]}],
    [ok, ok, ok] = without_env("AZ_CFG_BADDEFAULT", fun() ->
        [
            ?assertError(
                {unsupported_default, "AZ_CFG_BADDEFAULT", Type},
                arizona_config:resolve({env, "AZ_CFG_BADDEFAULT", Default})
            )
         || {Type, Default} <- Defaults
        ]
    end),
    with_env("AZ_CFG_BADDEFAULT", "x", fun() ->
        Msg = formatted_error(fun() ->
            arizona_config:resolve({env, "AZ_CFG_BADDEFAULT", #{a => 1}})
        end),
        ?assertMatch({_, _}, binary:match(Msg, ~"AZ_CFG_BADDEFAULT")),
        ?assertMatch({_, _}, binary:match(Msg, ~"unsupported type"))
    end).

%% `env` is a reserved tag: a proplist pair keyed `env` IS a reference, so an
%% option that only happens to use the key fails as an unset variable. The
%% message must say so, or the operator is left hunting for a variable named
%% after their option value.
env_keyed_pair_error_names_the_reserved_tag(Config) when is_list(Config) ->
    without_env("production", fun() ->
        Fun = fun() -> arizona_config:resolve(#{opts => [{env, "production"}, {port, 8080}]}) end,
        ?assertError({env_not_set, "production"}, Fun()),
        Msg = formatted_error(Fun),
        ?assertMatch({_, _}, binary:match(Msg, ~"reserved tag")),
        ?assertMatch({_, _}, binary:match(Msg, ~"`{env, \"production\"}` was meant"))
    end).

%% --------------------------------------------------------------------
%% resolve/1 -- structure recursion
%% --------------------------------------------------------------------

resolve_scalar_passthrough(Config) when is_list(Config) ->
    ?assertEqual(true, arizona_config:resolve(true)),
    ?assertEqual(42, arizona_config:resolve(42)),
    ?assertEqual(~"x", arizona_config:resolve(~"x")),
    ?assertEqual([1, 2, 3], arizona_config:resolve([1, 2, 3])),
    ?assertEqual(#{a => 1}, arizona_config:resolve(#{a => 1})).

resolve_nested_server_map(Config) when is_list(Config) ->
    with_env("AZ_CFG_PORT", "9090", fun() ->
        Server = #{
            scheme => http,
            transport_opts => [{port, {env, "AZ_CFG_PORT", 8080}}],
            proto_opts => #{max_clients => {env, "AZ_CFG_MAXC", 200}}
        },
        Resolved = arizona_config:resolve(Server),
        ?assertEqual([{port, 9090}], maps:get(transport_opts, Resolved)),
        %% Unset nested env falls back to its default inside a map.
        ?assertEqual(#{max_clients => 200}, maps:get(proto_opts, Resolved))
    end).

%% A comprehension would raise with what follows the bar, here a password.
-dialyzer({no_improper_lists, resolve_passes_an_improper_list_through/1}).
resolve_passes_an_improper_list_through(Config) when is_list(Config) ->
    Tls = [{certfile, "c.pem"} | {password, "secret"}],
    ?assertEqual(#{tls => Tls}, arizona_config:resolve(#{tls => Tls})).

resolve_tls_paths(Config) when is_list(Config) ->
    with_env("AZ_CFG_CERT", "/etc/ssl/app.pem", fun() ->
        Tls = [{certfile, {env, "AZ_CFG_CERT", ~"priv/cert.pem"}}, {keyfile, ~"priv/key.pem"}],
        ?assertEqual(
            [{certfile, ~"/etc/ssl/app.pem"}, {keyfile, ~"priv/key.pem"}],
            arizona_config:resolve(Tls)
        )
    end).

resolve_leaves_routes_untouched(Config) when is_list(Config) ->
    %% A literal {env, _, _} sitting inside a route's opts (a >=3-tuple) must NOT be
    %% rewritten -- resolve only descends into maps, lists, and 2-tuples.
    Routes = [
        {live, ~"/", my_page, #{state => {env, "SHOULD_NOT_RESOLVE", 1}}},
        {ws, ~"/ws", #{}}
    ],
    Server = #{transport_opts => [{port, {env, "AZ_CFG_RT_PORT", 4040}}], routes => Routes},
    Resolved = arizona_config:resolve(Server),
    ?assertEqual(Routes, maps:get(routes, Resolved)),
    ?assertEqual([{port, 4040}], maps:get(transport_opts, Resolved)).

%% --------------------------------------------------------------------
%% get_env/1,2 -- application env + resolution
%% --------------------------------------------------------------------

get_env_2_resolves(Config) when is_list(Config) ->
    with_env("AZ_CFG_GE2", "7777", fun() ->
        with_app_env(some_test_key, {env, "AZ_CFG_GE2", 8080}, fun() ->
            ?assertEqual(7777, arizona_config:get_env(some_test_key, 0))
        end)
    end).

get_env_2_resolves_default(Config) when is_list(Config) ->
    %% The default itself is resolved when `Key` is unset: an `{env, ...}`
    %% reference used as a default reads the variable (or falls back to its own
    %% fallback), rather than being returned as the raw reference tuple.
    application:unset_env(arizona, nonexistent_test_key),
    with_env("AZ_CFG_GE2_DEF", "1234", fun() ->
        ?assertEqual(
            1234, arizona_config:get_env(nonexistent_test_key, {env, "AZ_CFG_GE2_DEF", 8080})
        )
    end),
    without_env("AZ_CFG_GE2_DEF", fun() ->
        ?assertEqual(
            8080, arizona_config:get_env(nonexistent_test_key, {env, "AZ_CFG_GE2_DEF", 8080})
        )
    end).

get_env_1_resolves(Config) when is_list(Config) ->
    with_env("AZ_CFG_GE1", "abc", fun() ->
        with_app_env(some_test_key, {env, "AZ_CFG_GE1"}, fun() ->
            ?assertEqual({ok, ~"abc"}, arizona_config:get_env(some_test_key))
        end)
    end).

get_env_1_undefined(Config) when is_list(Config) ->
    application:unset_env(arizona, nonexistent_test_key),
    ?assertEqual(undefined, arizona_config:get_env(nonexistent_test_key)).

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

with_env(Var, Value, Fun) ->
    true = os:putenv(Var, Value),
    try
        Fun()
    after
        os:unsetenv(Var)
    end.

%% The message `erl_error` renders for the error `Fun` raises, through the
%% raise site's `error_info` annotation.
formatted_error(Fun) ->
    try Fun() of
        Result -> error({no_error, Result})
    catch
        error:Reason:Stacktrace ->
            unicode:characters_to_binary(erl_error:format_exception(error, Reason, Stacktrace))
    end.

without_env(Var, Fun) ->
    os:unsetenv(Var),
    Fun().

with_app_env(Key, Value, Fun) ->
    ok = application:set_env(arizona, Key, Value),
    try
        Fun()
    after
        application:unset_env(arizona, Key)
    end.
