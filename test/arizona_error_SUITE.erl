-module(arizona_error_SUITE).
-include_lib("stdlib/include/assert.hrl").

-export([all/0, groups/0]).
-export([
    did_you_mean_atom_typo_returns_match/1,
    did_you_mean_binary_typo_returns_match/1,
    did_you_mean_no_match_returns_undefined/1,
    did_you_mean_empty_candidates_returns_undefined/1,
    did_you_mean_exact_match_returns_undefined/1,
    did_you_mean_short_target_strict_threshold/1,
    did_you_mean_one_char_target_never_matches/1,
    did_you_mean_two_char_target_rejects_total_mismatch/1,
    did_you_mean_prefix_typo_still_matches/1
]).
-export([raise_or_propagate_retags_at_the_callback/1]).
-export([raise_or_propagate_propagates_other_arity_of_same_name/1]).
-export([raise_or_propagate_propagates_inner_failure/1]).
-export([format_title_compile_error/1]).
-export([format_title_arizona_loc/1]).
-export([format_title_prefers_template_module_frame/1]).
-export([format_title_all_framework_stack_uses_loc/1]).
-export([format_title_keeps_genuine_user_frame/1]).
-export([format_title_unicode_module/1]).
-export([format_reason_compile_error/1]).
-export([format_reason_compile_error_empty/1]).
-export([format_reason_arizona_loc/1]).
-export([format_text_names_reason_and_frames/1]).
-export([
    format_text_compile_error/1,
    app_raised_compile_error/1
]).
-export([loggable_shapes_what_arizona_raised/1]).
-export([loggable_keeps_the_apps_reason/1]).
-export([loggable_keeps_a_setting/1]).
-export([loggable_hides_a_request/1]).
-export([loggable_hides_credentials/1]).
-export([loggable_survives_any_reason/1]).

%% Improper lists are what these feed the redaction.
-dialyzer(
    {no_improper_lists, [
        loggable_survives_any_reason/1, loggable_keeps_an_exit_the_socket_reads/1
    ]}
).
-export([loggable_keeps_an_exit_the_socket_reads/1]).
-export([loggable_keeps_a_reason_that_only_looks_like_a_call/1]).
-export([loggable_hides_what_erlang_put_there/1]).
-export([loggable_hides_what_erlang_put_there_below/1]).
-export([loggable_hides_what_a_session_store_raises/1]).
-export([loggable_heeds_the_log_setting/1]).
-export([loggable_shows_a_missing_key_that_is_a_name/1]).
-export([loggable_is_cut_to_what_a_log_needs/1]).
-export([rethrow_loggable_passes_return_values/1]).
-export([clip_shortens_a_long_string/1]).

%% Probe callbacks -- the failing "user callbacks" the retag tests crash on.
-export([probe_handle/1]).
-export([probe_inner_undef/1]).

all() ->
    [
        {group, tests},
        {group, raise_or_propagate},
        {group, format},
        {group, loggable},
        %% By itself, as it sets the application's env.
        loggable_heeds_the_log_setting
    ].

groups() ->
    [
        {tests, [parallel], [
            did_you_mean_atom_typo_returns_match,
            did_you_mean_binary_typo_returns_match,
            did_you_mean_no_match_returns_undefined,
            did_you_mean_empty_candidates_returns_undefined,
            did_you_mean_exact_match_returns_undefined,
            did_you_mean_short_target_strict_threshold,
            did_you_mean_one_char_target_never_matches,
            did_you_mean_two_char_target_rejects_total_mismatch,
            did_you_mean_prefix_typo_still_matches
        ]},
        {raise_or_propagate, [parallel], [
            raise_or_propagate_retags_at_the_callback,
            raise_or_propagate_propagates_other_arity_of_same_name,
            raise_or_propagate_propagates_inner_failure
        ]},
        {loggable, [parallel], [
            loggable_shapes_what_arizona_raised,
            loggable_keeps_the_apps_reason,
            loggable_keeps_a_setting,
            loggable_hides_a_request,
            loggable_hides_credentials,
            loggable_survives_any_reason,
            loggable_keeps_an_exit_the_socket_reads,
            loggable_keeps_a_reason_that_only_looks_like_a_call,
            loggable_hides_what_erlang_put_there,
            loggable_hides_what_erlang_put_there_below,
            loggable_hides_what_a_session_store_raises,
            loggable_shows_a_missing_key_that_is_a_name,
            loggable_is_cut_to_what_a_log_needs,
            rethrow_loggable_passes_return_values,
            clip_shortens_a_long_string
        ]},
        {format, [parallel], [
            format_title_compile_error,
            format_title_arizona_loc,
            format_title_prefers_template_module_frame,
            format_title_all_framework_stack_uses_loc,
            format_title_keeps_genuine_user_frame,
            format_title_unicode_module,
            format_reason_compile_error,
            format_reason_compile_error_empty,
            format_reason_arizona_loc,
            format_text_names_reason_and_frames,
            format_text_compile_error,
            app_raised_compile_error
        ]}
    ].

%% --- did_you_mean/2 ------------------------------------------------------

did_you_mean_atom_typo_returns_match(Config) when is_list(Config) ->
    %% One-character transposition against an atom candidate list.
    ?assertEqual(title, arizona_error:did_you_mean(tilte, [id, title, count])).

did_you_mean_binary_typo_returns_match(Config) when is_list(Config) ->
    %% Same with binary keys.
    ?assertEqual(
        <<"alpha">>,
        arizona_error:did_you_mean(<<"alpah">>, [<<"alpha">>, <<"beta">>])
    ).

did_you_mean_no_match_returns_undefined(Config) when is_list(Config) ->
    %% Nothing close enough -- distance exceeds the threshold.
    ?assertEqual(undefined, arizona_error:did_you_mean(xyzzy, [id, title, count])).

did_you_mean_empty_candidates_returns_undefined(Config) when is_list(Config) ->
    ?assertEqual(undefined, arizona_error:did_you_mean(foo, [])).

did_you_mean_exact_match_returns_undefined(Config) when is_list(Config) ->
    %% An exact match means the target is in the list -- the caller
    %% wouldn't be asking for a suggestion in the first place. Returns
    %% undefined so the caller doesn't suggest "did you mean X" for X.
    ?assertEqual(undefined, arizona_error:did_you_mean(title, [id, title, count])).

did_you_mean_short_target_strict_threshold(Config) when is_list(Config) ->
    %% Threshold scales with target length. A 2-char target should not
    %% match a 5-char candidate even though Levenshtein is small (5)
    %% relative to the 5-char candidate -- it's too large for the 2-char
    %% target.
    ?assertEqual(undefined, arizona_error:did_you_mean(ab, [hello])).

did_you_mean_one_char_target_never_matches(Config) when is_list(Config) ->
    %% A one-character key has no near miss: every other one-character key is
    %% 100% different. The old absolute floor of 2 swallowed the whole relative
    %% term for any key up to 11 bytes, so `x` "meant" `y`.
    ?assertEqual(undefined, arizona_error:did_you_mean(x, [y])),
    ?assertEqual(undefined, arizona_error:did_you_mean(x, [y, z, a])).

did_you_mean_two_char_target_rejects_total_mismatch(Config) when is_list(Config) ->
    %% Same length, nothing in common -- distance 2 over a 2-char key. It used
    %% to suggest `xy` for `id`; at most half a short key may differ.
    ?assertEqual(undefined, arizona_error:did_you_mean(id, [xy])),
    %% One of two characters still counts as a near miss.
    ?assertEqual(is, arizona_error:did_you_mean(id, [is])).

did_you_mean_prefix_typo_still_matches(Config) when is_list(Config) ->
    %% The behavior worth keeping: a real key that is a two-character extension
    %% of what was typed is still suggested.
    ?assertEqual(counter, arizona_error:did_you_mean(count, [id, title, counter])).

%% --- raise_or_propagate/6 ------------------------------------------------

raise_or_propagate_retags_at_the_callback(Config) when is_list(Config) ->
    %% The callback itself is missing: the top frame names it at the arity the
    %% dispatcher asked for, so the failure is re-tagged into the friendly reason.
    ST = crash_stacktrace(fun() -> (self_mod()):probe_missing(arg) end),
    ?assertMatch(
        {{missing_action, ?MODULE, probe_missing, 1}, _},
        retag(ST, {?MODULE, probe_missing, 1})
    ).

raise_or_propagate_propagates_other_arity_of_same_name(Config) when is_list(Config) ->
    %% `probe_handle/1` exists and ran; it crashed calling an undefined
    %% `probe_handle/2`. Matching on name alone reported the *running* callback as
    %% missing ("does not export probe_handle/1"), pointing at the wrong function
    %% entirely -- the arity is what tells the two apart.
    ST = crash_stacktrace(fun() -> ?MODULE:probe_handle(arg) end),
    ?assertMatch([{?MODULE, probe_handle, [arg, extra], _} | _], ST),
    ?assertEqual({undef, ST}, retag(ST, {?MODULE, probe_handle, 1})).

raise_or_propagate_propagates_inner_failure(Config) when is_list(Config) ->
    %% A failure from a different function inside the callback body propagates
    %% untouched, original stacktrace included.
    ST = crash_stacktrace(fun() -> ?MODULE:probe_inner_undef(arg) end),
    ?assertEqual({undef, ST}, retag(ST, {?MODULE, probe_inner_undef, 1})).

%% --- Crash formatting ------------------------------------------------------

%% The reloader's `{compile_error, _}` comes without a stacktrace. An app that raises the
%% same tag has one, and may hold anything beside it: reporting that must not crash.
app_raised_compile_error(Config) when is_list(Config) ->
    Stacktrace = [{my_mod, go, 0, [{file, "src/my_mod.erl"}, {line, 7}]}],
    [
        begin
            Text = arizona_error:format_text(error, {compile_error, What}, Stacktrace),
            ?assertMatch({_, _}, binary:match(Text, ~"my_mod:7")),
            ?assertMatch({_, _}, binary:match(Text, ~"compile_error"))
        end
     || What <- [foo, [], [{"a", ~"x"}]]
    ].

format_title_compile_error(Config) when is_list(Config) ->
    ?assertEqual(~"Compilation Error", arizona_error:format_title(error, {compile_error, []}, [])).

%% Empty stack -> the title falls back to `arizona_loc`'s captured location.
format_title_arizona_loc(Config) when is_list(Config) ->
    ?assertEqual(
        ~"my_mod:42", arizona_error:format_title(error, {arizona_loc, {my_mod, 42}, badarg}, [])
    ).

%% An app module named `arizona_*` is dropped by the name-prefix framework test,
%% so the generic walk finds no user frame. The loc names the template module, so
%% a frame from THAT module is the right answer.
format_title_prefers_template_module_frame(Config) when is_list(Config) ->
    Reason = {arizona_loc, {arizona_userapp, 7}, badarg},
    Stack = [
        {arizona_template, to_bin, 1, [{line, 400}]},
        {arizona_userapp, '-render/1-fun-0-', 1, [{line, 9}]}
    ],
    ?assertEqual(~"arizona_userapp:9", arizona_error:format_title(error, Reason, Stack)).

%% A value that fails AFTER its closure returned leaves no template frame at all;
%% the lexical loc is the only real answer.
format_title_all_framework_stack_uses_loc(Config) when is_list(Config) ->
    Reason = {arizona_loc, {my_page, 5}, {bad_template_value, #{}}},
    Stack = [
        {arizona_template, to_bin, 1, [{line, 447}]},
        {arizona_render, zip, 3, [{line, 253}]}
    ],
    ?assertEqual(~"my_page:5", arizona_error:format_title(error, Reason, Stack)).

%% A crash inside a helper module still names that module.
format_title_keeps_genuine_user_frame(Config) when is_list(Config) ->
    Reason = {arizona_loc, {my_page, 5}, badarg},
    Stack = [
        {my_helper, fmt, 1, [{line, 42}]},
        {my_page, '-render/1-fun-0-', 1, [{line, 5}]}
    ],
    ?assertEqual(~"my_helper:42", arizona_error:format_title(error, Reason, Stack)).

%% A module atom outside Latin-1 is named, not a `badarg` from the formatter.
format_title_unicode_module(Config) when is_list(Config) ->
    ?assertEqual(
        ~"中:3", arizona_error:format_title(error, badarg, [{'中', f, 0, [{line, 3}]}])
    ),
    ?assertEqual(~"中:4", arizona_error:format_title(error, {arizona_loc, {'中', 4}, badarg}, [])).

format_reason_compile_error(Config) when is_list(Config) ->
    Errors = [{"src/foo.erl", [{{10, 1}, erl_lint, {unused_var, 'X'}}]}],
    ?assertEqual(
        ~"src/foo.erl:\n  line 10: variable 'X' is unused",
        arizona_error:format_reason(error, {compile_error, Errors}, [])
    ).

%% No diagnostics recovered -- the body must still say where they are.
format_reason_compile_error_empty(Config) when is_list(Config) ->
    Bin = arizona_error:format_reason(error, {compile_error, []}, []),
    ?assertNotEqual(nomatch, binary:match(Bin, ~"console")).

%% The `arizona_loc` wrapper is stripped and the inner reason rendered by erl_error.
format_reason_arizona_loc(Config) when is_list(Config) ->
    ?assertEqual(
        ~"bad argument", arizona_error:format_reason(error, {arizona_loc, {m, 1}, badarg}, [])
    ).

format_text_names_reason_and_frames(Config) when is_list(Config) ->
    Stack = [
        {my_page, '-render/1-fun-0-', 1, [{file, "src/my_page.erl"}, {line, 9}]},
        {my_helper, fmt, [a], []}
    ],
    ?assertEqual(
        iolist_to_binary([
            ~"my_page:9\n\nbad argument\n\n",
            ~"  my_page:render/1 (anonymous fun) src/my_page.erl:9\n",
            ~"  my_helper:fmt/1\n"
        ]),
        arizona_error:format_text(error, {arizona_loc, {my_page, 9}, badarg}, Stack)
    ).

format_text_compile_error(Config) when is_list(Config) ->
    Errors = [{"src/foo.erl", [{{10, 1}, erl_lint, {unused_var, 'X'}}]}],
    ?assertEqual(
        ~"Compilation Error\n\nsrc/foo.erl:\n  line 10: variable 'X' is unused\n\n",
        arizona_error:format_text(error, {compile_error, Errors}, [])
    ).

%% --- Helpers -------------------------------------------------------------

%% Runs the dispatcher-side retag with a fixed reason/args, so a test only varies
%% the stacktrace and the callback MFA being claimed. The helper never returns
%% normally, so this reports what it raised, stacktrace included.
retag(ST, MFA) ->
    {Mod, Fn, Arity} = MFA,
    try
        arizona_error:raise_or_propagate(
            undef, ST, MFA, {missing_action, Mod, Fn, Arity}, [Mod, Fn], ?MODULE
        )
    catch
        error:Reason:RaisedST -> {Reason, RaisedST}
    end.

%% The real stacktrace of a real `undef`, not a synthesized one -- the frame shape
%% (args list vs arity integer) is exactly what the match depends on.
crash_stacktrace(Fun) ->
    try Fun() of
        _ -> ct:fail(expected_undef)
    catch
        error:undef:ST -> ST
    end.

%% Exists, runs, and crashes calling an undefined function of the same name and a
%% different arity -- the shape that used to be misreported.
probe_handle(Arg) ->
    (self_mod()):probe_handle(Arg, extra).

%% Exists, runs, and crashes calling an undefined function of another name.
probe_inner_undef(Arg) ->
    (self_mod()):probe_helper(Arg).

%% This module, behind a call the compiler cannot resolve -- the probes above
%% deliberately call functions that do not exist, which a literal `?MODULE:` call
%% would (correctly) warn about at compile time.
self_mod() ->
    ?MODULE.

%% --------------------------------------------------------------------
%% loggable
%% --------------------------------------------------------------------

loggable_shapes_what_arizona_raised(Config) when is_list(Config) ->
    B = #{id => ~"v", pw => ~"SECRET"},
    Core = [{arizona_live, handle_root_event, [B], [{line, 1}]}],
    Shaped = #{id => ~"v", pw => redacted},
    Named = #{id => redacted, pw => redacted},
    [
        ?assertEqual(
            {Want, [{arizona_live, handle_root_event, 1, [{line, 1}]}]},
            arizona_error:loggable(Reason, Core)
        )
     || {Reason, Want} <:- [
            {{badmatch, B}, {badmatch, Named}},
            {{badmatch, {B, #{}}}, {badmatch, {Named, #{}}}},
            {{case_clause, ~"SECRET"}, {case_clause, redacted}},
            {{bad_template_value, [~"SECRET"]}, {bad_template_value, redacted}},
            {{arizona_loc, {m, 1}, {badmatch, B}}, {arizona_loc, {m, 1}, {badmatch, Named}}},
            {{unhandled_event, m, ~"e", B}, {unhandled_event, m, ~"e", Shaped}},
            {
                {unhandled_info, m, {told, ~"SECRET"}, B},
                {unhandled_info, m, {told, redacted}, Shaped}
            },
            {{unhandled_update, m, B, B}, {unhandled_update, m, Shaped, Shaped}},
            {{unhandled_unmount, m, B}, {unhandled_unmount, m, Shaped}},
            {{unknown_view, ~"v", {told, ~"SECRET"}}, {unknown_view, ~"v", {told, redacted}}},
            {{unhandled_drain, m, 5, B}, {unhandled_drain, m, 5, Shaped}},
            {{unhandled_info, m, {pin, 1234}, B}, {unhandled_info, m, {pin, redacted}, Shaped}},
            {{missing_callback, m, render, 1}, {missing_callback, m, render, 1}},
            {{non_utf8_render, 255, 3}, {non_utf8_render, 255, 3}}
        ]
    ],
    %% A call into OTP is its caller's; the missing key is still named.
    ?assertMatch(
        {{badmap, redacted}, _},
        arizona_error:loggable({badmap, ~"SECRET"}, [{maps, get, 2, []} | Core])
    ),
    ?assertMatch(
        {missing_binding, [{arizona_template, get, [name, Shaped], _}]},
        arizona_error:loggable(missing_binding, [
            {arizona_template, get, [name, B], [{error_info, #{module => arizona_template}}]}
        ])
    ).

loggable_keeps_the_apps_reason(Config) when is_list(Config) ->
    %% Core's modules are told by the application's list, read once it is loaded.
    _ = application:load(arizona),
    App = [{my_view, render, [~"SECRET"], [{line, 1}]}],
    ?assertEqual(
        {{badmatch, {error, enoent}}, [{my_view, render, 1, [{line, 1}]}]},
        arizona_error:loggable({badmatch, {error, enoent}}, App)
    ),
    loggable_keeps_the_apps_reason_over_core(my_view),
    loggable_keeps_the_apps_reason_over_core(arizona_named_app_view),
    %% A module under `code:root_dir()` that is no library core calls, as the whole app is
    %% in a release that ships its own ERTS.
    loggable_keeps_the_apps_reason_over_core(xref).

%% The app's frame is over core's, as in any callback, and over a library's; its module
%% may be named like core's.
loggable_keeps_the_apps_reason_over_core(App) ->
    Reason = {my_error, ~"order", 42},
    Stack = [{App, handle_event, 3, []}, {arizona_live, handle_root_event, 4, []}],
    ?assertEqual({Reason, Stack}, arizona_error:loggable(Reason, Stack)),
    ?assertMatch({Reason, _}, arizona_error:loggable(Reason, [{maps, get, 2, []} | Stack])).

%% Wherever a request stands in what the app raises, and what was read from it beside it.
%% What only looks a little like one stays.
-dialyzer({no_improper_lists, loggable_hides_a_request/1}).
loggable_hides_a_request(Config) when is_list(Config) ->
    Raw = #{method => ~"GET", version => {1, 1}, headers => #{~"cookie" => ~"SECRET"}},
    Req = arizona_req_test_adapter:new(#{cookies => [{~"s", ~"SECRET"}]}),
    [
        ?assertEqual({{told, Expected}, []}, arizona_error:loggable({told, Told}, []))
     || Secret <- [Req, Raw],
        {Told, Expected} <- [
            {Secret, redacted},
            {[a, Secret | Secret], [a, redacted | redacted]},
            {#{k => {b, Secret}, Secret => 1}, #{k => {b, redacted}, redacted => 1}},
            {arizona_req:cookies(Req), {redacted, redacted}},
            {{ok, ~"password=SECRET", Secret}, {ok, redacted, redacted}},
            {{~"SECRET", Secret}, {redacted, redacted}},
            {[refused, ~"SECRET", Secret], [refused, redacted, redacted]},
            {#{told => ~"SECRET", by => me, req => Secret}, #{
                told => redacted, by => me, req => redacted
            }},
            {
                {refused, {missing_role, admin, ~"SECRET"}, 403, Secret},
                {refused, {missing_role, admin, redacted}, 403, redacted}
            },
            {maps:without([raw], binary_to_term(term_to_binary(Req))), redacted},
            {#{method => 'GET', headers => h}, #{method => 'GET', headers => h}},
            {#{method => ~"GET"}, #{method => ~"GET"}},
            %% An app's own call to another service.
            {
                {upstream, {status, 503}, #{method => ~"GET", headers => []}},
                {upstream, {status, 503}, #{method => ~"GET", headers => []}}
            }
        ]
    ],
    Cause = fun(Term) -> [{my_app, f, 1, [{error_info, #{module => my_app, cause => Term}}]}] end,
    ?assertEqual({oops, Cause({no, redacted})}, arizona_error:loggable(oops, Cause({no, Req}))).

%% Without the request around them too: a map of headers, a list of cookies.
-dialyzer({no_improper_lists, loggable_hides_credentials/1}).
loggable_hides_credentials(Config) when is_list(Config) ->
    [
        ?assertEqual({{told, Expected}, []}, arizona_error:loggable({told, Told}, []))
     || {Told, Expected} <- [
            {#{~"cookie" => ~"SECRET", ~"accept" => ~"*/*"}, #{
                ~"cookie" => redacted, ~"accept" => ~"*/*"
            }},
            {[{~"authorization", ~"SECRET"}, {~"host", ~"h"}], [
                {~"authorization", redacted}, {~"host", ~"h"}
            ]},
            {[{~"az_session", ~"SECRET"}, {~"theme", ~"dark"}], [
                {~"az_session", redacted}, {~"theme", ~"dark"}
            ]},
            {#{~"Cookie" => ~"SECRET", authorization => ~"SECRET"}, #{
                ~"Cookie" => redacted, authorization => redacted
            }},
            {{"Set-Cookie", "SECRET"}, {"Set-Cookie", redacted}},
            {{authorization, denied}, {authorization, denied}},
            {{error, ~"cookie"}, {error, ~"cookie"}},
            {{[1 | 2], [$a | b]}, {[1 | 2], [$a | b]}}
        ]
    ].

loggable_keeps_a_setting(Config) when is_list(Config) ->
    Core = [{arizona_config, resolve, 1, []}],
    [
        ?assertEqual({Reason, Core}, arizona_error:loggable(Reason, Core))
     || Reason <- [
            {env_not_set, "VAR"},
            {session_too_large, 5000, 4096},
            {not_storable, session, ~"k", not_json},
            {secret_key_previous_invalid, 2}
        ]
    ],
    ?assertEqual(
        {{env_invalid_value, "VAR", redacted, integer}, Core},
        arizona_error:loggable({env_invalid_value, "VAR", ~"SECRET", integer}, Core)
    ).

%% Whatever the app raises, redacting it raises nothing and shows no value.
loggable_survives_any_reason(Config) when is_list(Config) ->
    Core = {arizona_live, f, [~"SECRET" | x], [{error_info, #{module => arizona_live}}]},
    [
        ?assertEqual(
            nomatch,
            binary:match(
                iolist_to_binary(io_lib:format("~tp", [arizona_error:loggable(Reason, Stack)])),
                ~"SECRET"
            )
        )
     || {Reason, Stack} <:- [
            {{a, [{m, f, [~"SECRET"], []} | x]}, []},
            {{badmatch, ~"SECRET"}, [Core]},
            {{badmatch, ~"SECRET"}, [{arizona_live, f, 1, []}, not_a_frame]}
        ]
    ].

loggable_keeps_an_exit_the_socket_reads(Config) when is_list(Config) ->
    [
        ?assertEqual({Reason, []}, arizona_error:loggable(Reason, []))
     || Reason <- [normal, shutdown, {shutdown, drain}, {shutdown, {a, b, [x | y]}}, killed]
    ],
    Call = {timeout, {gen_server, call, [self(), {event, ~"SECRET"}, 5000]}},
    ?assertEqual({{timeout, {gen_server, call, 3}}, []}, arizona_error:loggable(Call, [])),
    ?assertMatch(
        {{timeout, {my, call, _}}, []}, arizona_error:loggable({timeout, {my, call, [a | b]}}, [])
    ).

%% As gen_server takes them.
rethrow_loggable_passes_return_values(Config) when is_list(Config) ->
    Thrown = fun(Callback, Value) ->
        try
            arizona_error:rethrow_loggable(Callback, Value)
        catch
            Class:Reason -> {Class, Reason}
        end
    end,
    Actions = [
        0,
        5000,
        infinity,
        hibernate,
        {continue, x},
        {timeout, 5, m},
        {timeout, 5, m, []},
        {hibernate, 5, m},
        {hibernate, 5, m, []}
    ],
    [
        ?assertEqual({throw, Value}, Thrown(handle_call, Value))
     || Value <-
            [{noreply, s}, {reply, r, s}, {stop, normal, s}, {stop, {shutdown, x}, r, s}] ++
                [{noreply, s, Action} || Action <- Actions] ++
                [{reply, r, s, Action} || Action <- Actions]
    ],
    [
        ?assertEqual({exit, {bad_return_value, Value}}, Thrown(Callback, Value))
     || {Callback, Value} <- [
            {handle_info, {reply, r, s}},
            {handle_info, {stop, normal, r, s}},
            {handle_call, {noreply, s, -1}},
            {handle_call, {noreply, s, soon}},
            {handle_call, {noreply, s, []}},
            {handle_call, {stop, normal}},
            {handle_call, []},
            {handle_call, not_found}
        ]
    ].

%% A page that fails to match on an event's payload has all of it in the reason. Printed
%% whole, each level would be indented further than the one above it.
-dialyzer({no_improper_lists, loggable_is_cut_to_what_a_log_needs/1}).
loggable_is_cut_to_what_a_log_needs(Config) when is_list(Config) ->
    Deep = lists:foldl(fun(_, Acc) -> #{~"a" => Acc} end, 1, lists:seq(1, 700)),
    Rows = lists:duplicate(20000, [~"a", null]),
    Long = binary:copy(~"x", 1000000),
    Wide = #{integer_to_binary(N) => N || N <- lists:seq(1, 100000)},
    Size = fun(Term) -> iolist_size(io_lib:format("~p", [Term])) end,
    [
        begin
            ?assert(Size(arizona_error:loggable({badmatch, Term}, [])) < 100000),
            ?assert(Size(arizona_error:shape(Term)) < 100000),
            ?assert(Size(arizona_error:clip(Term)) < 100000)
        end
     || Term <- [Deep, Rows, Long, Wide, #{Long => Rows}, {Deep, [Rows | Deep]}, 1 bsl 1000000]
    ],
    %% What fits stays whole.
    Small = {my_error, #{~"name" => ~"Ada", ~"tags" => [~"a", [1, 2.5, {ok, nil}]]}},
    ?assertEqual({Small, []}, arizona_error:loggable(Small, [])),
    % The stack trace as well, with what OTP says of the value that did not fit.
    Info = #{module => erl_erts_errors, function => format_bs_fail},
    Frame = fun(ErrorInfo) -> {app, f, 3, [{line, 1}, {error_info, ErrorInfo}]} end,
    ?assertEqual(
        {badarg, [Frame(Info#{cause => {1, binary, type, redacted}}), Frame(Info#{cause => id})]},
        arizona_error:loggable(badarg, [
            Frame(Info#{cause => {1, binary, type, Deep}}), Frame(Info#{cause => id})
        ])
    ),
    % A huge integer wherever it stands.
    Nested = lists:foldl(fun(_, Acc) -> [Acc] end, 1 bsl 100000, lists:seq(1, 19)),
    ?assert(Size(arizona_error:loggable({badmatch, Nested}, [])) < 1000).

%% What was looked up may be a token.
loggable_shows_a_missing_key_that_is_a_name(Config) when is_list(Config) ->
    [
        ?assertEqual({{badkey, Shown}, []}, arizona_error:loggable({badkey, Key}, []))
     || {Key, Shown} <- [
            {id, id},
            {5511987654321, redacted},
            {{session, ~"token9f3b"}, {session, redacted}},
            {[~"token9f3b"], redacted},
            {~"user_id", ~"user_id"},
            {~"Content-Type", ~"Content-Type"},
            {~"token9f3b", redacted},
            {~"user\n", redacted},
            {~"abcdefghijklmnopqrstuv", redacted}
        ]
    ],
    ?assertEqual(
        {{badkey, id, redacted}, []}, arizona_error:loggable({badkey, id, #{a => secret}}, [])
    ).

%% A form with one field missing would have all that was typed in the log. The names stay,
%% and the app's own words where it raises them itself.
loggable_hides_what_erlang_put_there(Config) when is_list(Config) ->
    App = [{my_view, handle_event, 3, []}],
    Payload = #{~"email" => ~"SECRET", ~"password" => ~"SECRET"},
    Names = #{~"email" => redacted, ~"password" => redacted},
    [
        ?assertEqual({Expected, App}, arizona_error:loggable(Reason, App))
     || {Reason, Expected} <- [
            {{badmatch, Payload}, {badmatch, Names}},
            {{badmatch, {error, enoent}}, {badmatch, {error, enoent}}},
            {{badmatch, #{5511987654321 => a}}, {badmatch, #{redacted => redacted}}},
            {
                {badmatch, #{{phone, 5511987654321} => a}},
                {badmatch, #{{phone, redacted} => redacted}}
            },
            {
                {badmatch, #{~"SECRET@example.org" => a, id => ~"SECRET"}},
                {badmatch, #{redacted => redacted, id => redacted}}
            },
            {{badmatch, {ok, rows, []}}, {badmatch, {ok, rows, []}}},
            {{badmatch, {error, invalid, ["SECRET"]}}, {badmatch, {error, invalid, redacted}}},
            {{case_clause, {login, ~"SECRET"}}, {case_clause, {login, redacted}}},
            {{badmap, ~"SECRET"}, {badmap, redacted}},
            {{badfun, "SECRET"}, {badfun, redacted}},
            {{badarity, {fun erlang:node/0, [~"SECRET"]}}, {badarity, {fun erlang:node/0, 1}}},
            {{badbool, 'and', ~"SECRET"}, {badbool, 'and', redacted}},
            {{nocatch, {refused, ~"SECRET"}}, {nocatch, {refused, redacted}}},
            {{my_error, ~"no such user"}, {my_error, ~"no such user"}}
        ]
    ].

%% As a called or a linked process ends with it.
loggable_hides_what_erlang_put_there_below(Config) when is_list(Config) ->
    Stack = [{my_worker, handle_call, 3, []}],
    Crash = fun(Value) -> {{badmatch, Value}, Stack} end,
    ?assertEqual({Crash(redacted), []}, arizona_error:loggable(Crash(~"SECRET"), [])),
    %% `badarg` can stand beside a value and beside its stacktrace, which stays.
    ?assertEqual({{badarg, Stack}, []}, arizona_error:loggable({badarg, Stack}, [])),
    ?assertEqual({{badarg, redacted}, []}, arizona_error:loggable({badarg, ~"SECRET"}, [])),
    ?assertMatch(
        {{{{badmatch, redacted}, Stack}, {gen_server, call, _}}, []},
        arizona_error:loggable({Crash(~"SECRET"), {gen_server, call, [w, ~"SECRET"]}}, [])
    ).

%% It was given the session, and may put it into its error.
loggable_hides_what_a_session_store_raises(Config) when is_list(Config) ->
    Reason = {db_error, down, #{params => [~"SECRET"]}},
    Store = [{my_db, query, 2, []}, {my_store, get, 1, []}],
    Req = [{arizona_req, read_session, 1, []}, {my_gate, check, 2, []}],
    ?assertEqual(
        {{db_error, down, #{params => redacted}}, Store ++ Req},
        arizona_error:loggable(Reason, Store ++ Req)
    ),
    %% The same of the app's own middleware is its own word.
    Gate = Store ++ [{arizona_middleware, apply_middlewares, 3, []}],
    ?assertEqual({Reason, Gate}, arizona_error:loggable(Reason, Gate)).

%% The setting, the dev reloader where it says nothing, and hidden when it can't be read.
loggable_heeds_the_log_setting(Config) when is_list(Config) ->
    Reason = {badmatch, ~"SECRET"},
    Hidden = {{badmatch, redacted}, []},
    Shown = {Reason, []},
    Seen = [
        begin
            [ok = application:set_env(arizona, Key, Value) || Key := Value <- Env],
            Result = arizona_error:loggable(Reason, []),
            [ok = application:unset_env(arizona, Key) || Key := _ <- Env],
            Result
        end
     || Env <- [
            #{},
            #{log => #{redact => false}},
            #{reloader => #{enabled => true, rules => []}},
            #{reloader => #{enabled => true, rules => []}, log => #{}},
            #{reloader => #{enabled => true, rules => []}, log => #{redact => true}},
            #{log => nonsense}
        ]
    ],
    ?assertEqual([Hidden, Shown, Shown, Shown, Hidden, Hidden], Seen).

%% An app's own reason may look like a failed call.
loggable_keeps_a_reason_that_only_looks_like_a_call(Config) when is_list(Config) ->
    [
        ?assertEqual({Reason, []}, arizona_error:loggable(Reason, []))
     || Reason <- [
            {my_error, {error, invalid, ["email is taken"]}},
            {refused, {error, db_down, "connection refused"}},
            {gone, {ok, rows, []}}
        ]
    ].

clip_shortens_a_long_string(Config) when is_list(Config) ->
    ?assertEqual(~"short", arizona_error:clip(~"short")),
    ?assertEqual(103, byte_size(arizona_error:clip(binary:copy(~"x", 1000)))).
