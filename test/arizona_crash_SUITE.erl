-module(arizona_crash_SUITE).
-moduledoc """
What `arizona_crash:loggable/4` leaves of a crash: an app's own words, and no request, cookie,
argument or value beside them.
""".
-include_lib("stdlib/include/assert.hrl").

-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).

-export([reason_loses_only_the_request/1]).
-export([server_that_hides_gets_erlangs_values/1]).
-export([shared_table_holds_no_value/1]).
-export([exception_keeps_its_message/1]).
-export([wrong_return_keeps_its_form/1]).
-export([reason_is_cut_to_what_a_log_needs/1]).
-export([missing_key_is_named/1]).
-export([wrong_reply_shows_its_form/1]).
-export([who_raised_it_is_told_by_the_frames/1]).
-export([stack_trace_loses_its_values/1]).
-export([anything_can_be_raised/1]).

all() ->
    [
        reason_loses_only_the_request,
        server_that_hides_gets_erlangs_values,
        shared_table_holds_no_value,
        exception_keeps_its_message,
        wrong_return_keeps_its_form,
        reason_is_cut_to_what_a_log_needs,
        missing_key_is_named,
        wrong_reply_shows_its_form,
        who_raised_it_is_told_by_the_frames,
        stack_trace_loses_its_values,
        anything_can_be_raised
    ].

init_per_suite(Config) ->
    %% Whose a frame is, is told by the application's list of modules.
    {ok, _} = application:ensure_all_started(arizona),
    Config.

end_per_suite(Config) when is_list(Config) ->
    ok = application:stop(arizona).

%% An app's reason may hold one.
-dialyzer({no_improper_lists, reason_loses_only_the_request/1}).
reason_loses_only_the_request(Config) when is_list(Config) ->
    Call = {gen_server, call, [auth, {login, secret}]},
    Req = #{adapter => some_req, raw => secret, method => ~"GET"},
    Info = {error_info, #{module => erl_erts_errors, cause => {1, binary, type, secret}}},
    Kept = {error_info, #{module => erl_erts_errors, cause => {1, binary, type, redacted}}},
    [
        ?assertEqual({Class, Expected}, raised(Class, Reason))
     || {Class, Reason, Expected} <- [
            {error, {told, {error, [1 | 2]}}, {told, {error, [1 | 2]}}},
            {error, {badkey, id}, {badkey, id}},
            {error, {badfun, ~"secret"}, {badfun, redacted}},
            {error, {badmatch, #{~"password" => ~"secret"}},
                {badmatch, #{~"password" => redacted}}},
            {error, {badmatch, {error, enoent}}, {badmatch, {error, enoent}}},
            {error, {badarg, ~"secret"}, {badarg, redacted}},
            %% Four parts are not a stack trace yet.
            {error, {badarg, [{user, ~"secret", ~"secret", 1}]}, {badarg, redacted}},
            {error, {badmatch, #{5511987654321 => a}}, {badmatch, #{redacted => redacted}}},
            {error, {badmatch, #{{phone, 5511987654321} => a}},
                {badmatch, #{{phone, redacted} => redacted}}},
            {error, {badkey, 5511987654321}, {badkey, redacted}},
            {error, {badbool, 'and', #{~"password" => ~"secret"}},
                {badbool, 'and', #{~"password" => redacted}}},
            {error, {badmatch, #{~"secret@example.org" => 1, id => ~"secret"}},
                {badmatch, #{redacted => redacted, id => redacted}}},
            {error, {case_clause, {login, ~"secret"}}, {case_clause, {login, redacted}}},
            {error, {{badmatch, ~"secret"}, [{m, f, [1], []}]},
                {{badmatch, redacted}, [{m, f, 1, []}]}},
            {error, {told, {[{~"s", secret}], Req}}, {told, {redacted, redacted}}},
            {error, {told, {ok, ~"password=secret", Req}}, {told, {ok, redacted, redacted}}},
            {throw, {~"secret", Req}, {redacted, redacted}},
            {throw, [refused, ~"secret", Req], [refused, redacted, redacted]},
            {throw, {refused, #{told => ~"secret", req => Req}},
                {refused, #{told => redacted, req => redacted}}},
            {throw, {refused, {missing_role, admin}, Req},
                {refused, {missing_role, admin}, redacted}},
            {throw, {refused, #{~"Authorization" => ~"secret", ~"host" => h}},
                {refused, #{~"Authorization" => redacted, ~"host" => h}}},
            {error, {told, [{~"cookie", ~"secret"}, {~"host", h}]},
                {told, [{~"cookie", redacted}, {~"host", h}]}},
            {error, {upstream, 503, #{method => ~"GET", headers => []}},
                {upstream, 503, #{method => ~"GET", headers => []}}},
            {error, {badkey, ~"user_id"}, {badkey, ~"user_id"}},
            {error, {badkey, ~"Content-Type"}, {badkey, ~"Content-Type"}},
            {error, {badkey, ~"token9f3b"}, {badkey, redacted}},
            {error, {badkey, id, #{a => secret}}, {badkey, id, redacted}},
            {error, {badkey, ~"user\n"}, {badkey, redacted}},
            {error, {badkey, ~"abcdefghijklmnopqrstuv"}, {badkey, redacted}},
            {error, {badarity, {fun erlang:node/0, [secret]}}, {badarity, {fun erlang:node/0, 1}}},
            {error, {exception, undef, [{m, f, [secret], []}]},
                {exception, undef, [{m, f, 1, []}]}},
            {error, {told, #{adapter => pump, raw => 1, method => fast}},
                {told, #{adapter => pump, raw => 1, method => fast}}},
            {error, {told, {error, {timeout, Call}}},
                {told, {error, {timeout, {gen_server, call, [auth, redacted]}}}}},
            {exit, {{{told, 1}, [{m, f, [Req], []}]}, Call}, {
                {{told, 1}, [{m, f, 1, []}]}, {gen_server, call, [auth, redacted]}
            }},
            {error, {unsupported_type, {id, ~"secret"}}, {unsupported_type, redacted}},
            %% What only looks like a call or a stack frame says what went wrong.
            {error, {told, {error, invalid, ["taken"]}}, {told, {error, invalid, ["taken"]}}},
            {error, {refused, {error, db_down, "refused"}}, {refused, {error, db_down, "refused"}}},
            {error, {told, {ok, rows, []}}, {told, {ok, rows, []}}},
            {error, {told, {error, db, "08006", "refused"}},
                {told, {error, db, "08006", "refused"}}},
            {throw, [#{Req => [Req | Req]}], [#{redacted => [redacted | redacted]}]},
            {exit, {badarg, [{m, f, 2, [Info]}]}, {badarg, [{m, f, 2, [Kept]}]}},
            {exit, {undef, [{m, f, [Req, 1], [{line, 3}]}]}, {undef, [{m, f, 2, [{line, 3}]}]}},
            {exit, {m, f, [Req], [Req]}, {m, f, [redacted], [redacted]}},
            {exit, {timeout, Call}, {timeout, {gen_server, call, [auth, redacted]}}}
        ]
    ].

%% Roadrunner hides these in its log, and its events get them whole. A request in one is hidden
%% all the same, and so is what such a server does not know.
server_that_hides_gets_erlangs_values(Config) when is_list(Config) ->
    Form = #{~"password" => ~"secret"},
    Req = #{adapter => some_req, raw => secret, method => ~"GET"},
    [
        ?assertEqual({Reason, Expected}, {Reason, reason(error, Reason, #{server_hides => true})})
     || {Reason, Expected} <- [
            {{badmatch, Form}, {badmatch, Form}},
            {{badarg, Form}, {badarg, Form}},
            {{badbool, 'and', Form}, {badbool, 'and', Form}},
            {{case_clause, {ok, Req}}, {case_clause, {ok, redacted}}},
            {{with_clause, Form}, {with_clause, #{~"password" => redacted}}},
            {{badstruct, user, Form}, {badstruct, user, #{~"password" => redacted}}},
            {{bad_return_value, Form}, {bad_return_value, Form}},
            {{bad_action, Form}, {bad_action, #{~"password" => redacted}}},
            {{badfun, ~"secret"}, {badfun, redacted}}
        ]
    ].

%% Here, and where Arizona logs itself.
exception_keeps_its_message(Config) when is_list(Config) ->
    Cause = #{
        '__struct__' => 'Elixir.KeyError', '__exception__' => true, key => id, term => ~"secret"
    },
    Exception = Cause#{
        '__struct__' := 'Elixir.My.Error',
        key := ~"token9f3b",
        message => ~"what the app says",
        cause => Cause,
        limit => 5511987654321
    },
    Expected = #{
        '__struct__' => 'Elixir.My.Error',
        '__exception__' => true,
        key => redacted,
        term => redacted,
        message => ~"what the app says",
        cause => Cause#{term := redacted},
        limit => redacted
    },
    [
        ?assertEqual({Wrap, Expected}, {Wrap, element(1, Loggable)})
     || {Wrap, Loggable} <- [
            {crash, arizona_crash:loggable(error, Exception, [], #{})},
            {error, arizona_error:loggable(Exception, [])}
        ]
    ],
    ?assertMatch({{told, [Expected]}, []}, arizona_error:loggable({told, [Exception]}, [])).

%% Of a `gen_server` or a `gen_statem` that a page or an action called.
wrong_return_keeps_its_form(Config) when is_list(Config) ->
    Returned = {ok, #{~"password" => ~"secret"}, ~"secret"},
    Form = {ok, #{~"password" => redacted}, redacted},
    [
        ?assertEqual({Kind, [{Kind, Form}]}, {
            Kind,
            lists:usort([
                element(1, arizona_error:loggable({Kind, Returned}, [])),
                reason(exit, {Kind, Returned}, #{})
            ])
        })
     || Kind <- [
            bad_return_value,
            bad_action,
            bad_return,
            bad_return_from_init,
            bad_return_from_callback_mode,
            bad_return_from_state_function,
            bad_action_from_state_function,
            bad_reply_action_from_state_function,
            bad_state_enter_return_from_state_function,
            bad_state_enter_action_from_state_function
        ]
    ],
    Call = {gen_server, call, [worker, {save, ~"secret"}]},
    ?assertMatch(
        {{{bad_return_value, Form}, {gen_server, call, 2}}, []},
        arizona_error:loggable({{bad_return_value, Returned}, Call}, [])
    ).

%% The errors each adapter is held to by the conformance suite, in every class.
shared_table_holds_no_value(Config) when is_list(Config) ->
    [
        begin
            Text = unicode:characters_to_binary(
                io_lib:format("~0tp", [reason(Class, Reason, #{})])
            ),
            ?assertEqual(
                {Kind, nomatch}, {Kind, binary:match(Text, arizona_value_errors:secrets())}
            )
        end
     || {Kind, Reason} <- more_kinds() ++ arizona_value_errors:kinds(),
        Class <- [error, exit, throw]
    ].

%% What Elixir code raises, and what a process of the app's returned wrongly.
more_kinds() ->
    Form = #{~"email" => ~"S3CRET@example.org", ~"password" => ~"S3CRETPASSWORD"},
    [
        {protocol_error, #{
            '__struct__' => 'Elixir.Protocol.UndefinedError',
            '__exception__' => true,
            protocol => 'Elixir.String.Chars',
            value => Form,
            description => ~""
        }},
        {json_error, #{
            '__struct__' => 'Elixir.JSON.DecodeError',
            '__exception__' => true,
            message => ~"invalid byte at position 1",
            offset => 1,
            data => ~"S3CRETBODY"
        }},
        {bad_return, {{bad_return_value, Form}, {gen_server, call, [worker, {save, Form}]}}},
        {bad_state, {told, {{bad_return_from_state_function, {next, Form}}, []}}},
        {wrapped_error,
            {told, #{
                '__struct__' => 'Elixir.MatchError', '__exception__' => true, term => {ok, Form}
            }}}
    ].

%% An action that fails to match on a decoded body has all of it in the reason. Printed whole,
%% each level would be indented further than the one above it.
-dialyzer({no_improper_lists, reason_is_cut_to_what_a_log_needs/1}).
reason_is_cut_to_what_a_log_needs(Config) when is_list(Config) ->
    Deep = lists:foldl(fun(_, Acc) -> #{~"a" => Acc} end, 1, lists:seq(1, 700)),
    Rows = lists:duplicate(20000, [~"a", null]),
    Long = binary:copy(~"x", 1000000),
    [
        begin
            {error, {told, Cut}} = raised(error, {told, Term}),
            ?assert(iolist_size(io_lib:format("~p", [Cut])) < 100000)
        end
     || Term <- [Deep, Rows, Long, #{Long => Rows}, {Deep, [Rows | Deep]}]
    ],
    %% What fits stays whole.
    Small = #{~"name" => ~"Ada", ~"tags" => [~"a", [1, 2.5, {ok, nil}]]},
    ?assertEqual({error, {told, Small}}, raised(error, {told, Small})),
    %% A reply that is thrown may be caught above.
    Reply = {respond, 422, Long, lists:seq(1, 5000)},
    ?assertEqual({throw, Reply}, raised(throw, Reply)),
    {throw, Thrown} = raised(throw, {respond, Deep}),
    ?assert(iolist_size(io_lib:format("~p", [Thrown])) < 100000).

%% `erl_error` makes its sentence from these arguments: the missing key, and those there are.
missing_key_is_named(Config) when is_list(Config) ->
    try
        arizona_template:get(nmae, #{name => ~"secret"})
    catch
        error:missing_binding:Stacktrace ->
            ?assertMatch(
                {missing_binding, [{arizona_template, get, [nmae, #{name := Hidden}], _} | _]} when
                    is_atom(Hidden),
                arizona_crash:loggable(error, missing_binding, Stacktrace, #{})
            )
    end.

raised(Class, Reason) -> {Class, reason(Class, Reason, #{})}.

reason(Class, Reason, Opts) ->
    {Loggable, []} = arizona_crash:loggable(Class, Reason, [], Opts),
    Loggable.

%% What `arizona_controller` raises for a reply it cannot send.
wrong_reply_shows_its_form(Config) when is_list(Config) ->
    [
        ?assertMatch(
            {Expected, _},
            arizona_crash:loggable(error, Reason, [{arizona_controller, check_reply, 2, []}], #{})
        )
     || {Reason, Expected} <- [
            {
                {bad_reply, {200, [{~"x-a", ~"secret"}], ~"secret"}},
                {bad_reply, {200, [{~"x-a", redacted}], redacted}}
            },
            {{bad_reply, [~"secret"]}, {bad_reply, redacted}},
            {{bad_reply, #{id => ~"secret"}}, {bad_reply, redacted}},
            {{bad_reply_header, {~"x-count", nope}}, {bad_reply_header, {~"x-count", nope}}},
            {{bad_reply_header, ~"secret"}, {bad_reply_header, redacted}}
        ]
    ].

%% An app's own words stay, a session store's do not: it is given the session.
who_raised_it_is_told_by_the_frames(Config) when is_list(Config) ->
    Told = {told, ~"by the app"},
    Lookup = {maps, get, 2, []},
    [
        ?assertMatch({Told, _}, arizona_crash:loggable(error, Told, Frames, #{}))
     || Frames <- [
            [],
            [{an_app, handle, 2, []}],
            [Lookup, {arizona_controller, dispatch_action, 4, []}],
            [{erlang, binary_to_integer, 1, []}, Lookup, {an_app, handle, 2, []}]
        ]
    ],
    Store = [{a_store, get, 1, []}, {arizona_req, session, 1, []}],
    {Reason, _} = arizona_crash:loggable(error, {down, #{user => ~"secret"}}, Store, #{}),
    ?assertEqual({Reason, nomatch}, {Reason, string:find(printed(Reason), "secret")}).

stack_trace_loses_its_values(Config) when is_list(Config) ->
    Info = fun(Cause) -> [{error_info, #{module => erl_erts_errors, cause => Cause}}] end,
    Frames = [
        {an_app, handle, [~"secret"], Info(badarg)},
        {an_app, handle, 2, Info(#{value => ~"secret"})}
    ],
    {told, Stacktrace} = arizona_crash:loggable(error, told, Frames, #{}),
    ?assertEqual(length(Frames), length(Stacktrace)),
    ?assertMatch(
        [{an_app, handle, _, [{error_info, #{cause := badarg}}]}, {an_app, handle, 2, _}],
        Stacktrace
    ),
    ?assertEqual({Stacktrace, nomatch}, {Stacktrace, string:find(printed(Stacktrace), "secret")}).

anything_can_be_raised(Config) when is_list(Config) ->
    [
        ?assertEqual({error, Expected}, raised(error, Reason))
     || {Reason, Expected} <- [
            %% Headers as `httpc` has them.
            {
                {told, [{"Cookie", "secret"}, {"Host", "h"}]},
                {told, [{"Cookie", redacted}, {"Host", "h"}]}
            },
            {
                {timeout, {gen_server, call, [{auth, a@host}, ~"secret"]}},
                {timeout, {gen_server, call, [{auth, a@host}, redacted]}}
            },
            {
                {timeout, {gen_server, call, [{via, registry, ~"secret"}, ~"secret"]}},
                {timeout, {gen_server, call, [redacted, redacted]}}
            },
            {{told, #{method => ~"GET", headers => #{}, version => 'HTTP/1.1'}}, {told, redacted}},
            %% What only looks like a stack trace.
            {{told, [{m, f, x, [{file, "a"}]}]}, {told, [{m, f, x, [{file, "a"}]}]}},
            {{told, [{m, f, 1, [odd]}]}, {told, [{m, f, 1, [odd]}]}},
            {{told, 1 bsl 2000}, {told, '...'}}
        ]
    ],
    {error, {told, Many}} = raised(error, {told, #{N => N || N <- lists:seq(1, 2000)}}),
    ?assertMatch(#{'...' := '...'}, Many),
    %% With the empty and the small at the depth where it is cut.
    Deep = lists:foldl(fun(_, Acc) -> {{}, 1, Acc} end, {end_of, it}, lists:seq(1, 30)),
    {error, {told, Cut}} = raised(error, {told, Deep}),
    ?assertNotEqual(nomatch, string:find(printed(Cut), "'...'")),
    %% A frame it cannot read costs the stack trace, and not the crash that is logged.
    Told = {told, ~"by the app"},
    Failing = [{fun erlang:node/0, [~"secret"], []}],
    ?assertEqual({Told, []}, arizona_crash:loggable(error, Told, Failing, #{})).

printed(Term) ->
    lists:flatten(io_lib:format("~0p", [Term])).
