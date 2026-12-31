-module(arizona_reloader_SUITE).
-include_lib("stdlib/include/assert.hrl").
-include_lib("kernel/include/file.hrl").
-export([parse_transform/2]).
-export([
    all/0,
    groups/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_group/2,
    end_per_group/2,
    init_per_testcase/2,
    end_per_testcase/2
]).

%% logger handler callback (used by the consistency integration tests)
-export([log/2]).

%% pubsub group tests
-export([
    join_without_pg_scope/1,
    join_with_pg_scope/1,
    join_idempotent/1,
    leave_stops_broadcasts/1,
    broadcast_no_members/1,
    broadcast_single/1,
    broadcast_multiple/1,
    broadcast_dead_member/1
]).

%% integration group tests
-export([
    rule_triggers_reload/1,
    rule_runs_callback/1
]).

%% compile group tests
-export([
    get_error_default_undefined/1,
    clear_error_resets/1,
    compile_success_reloads_module/1,
    compile_attr_only_edit_refreshes_event_walk/1,
    compile_module_name_differs_from_basename/1,
    compile_error_stores_error/1,
    compile_error_cleared_on_success/1,
    compile_error_kept_across_unrelated_wave/1,
    compile_error_dropped_when_file_deleted/1,
    non_erl_files_skip_compile/1,
    mixed_files_only_compile_erl/1,
    deleted_file_skips_compile/1,
    deleted_file_alongside_good_compiles_good/1,
    load_failure_stashes_error/1,
    warnings_as_errors_is_a_compile_error/1
]).

%% agent group tests (compiling through a running rebar_agent)
-export([
    agent_success_clears_every_error/1,
    agent_failure_stashes_changed_file_errors/1,
    agent_failure_unreproduced_is_unattributed/1,
    agent_failure_finds_a_file_outside_the_wave/1,
    agent_failure_skips_deleted_file/1,
    agent_failure_reports_warnings_as_errors/1,
    sync_failure_names_the_broken_file/1,
    sync_failure_leaves_built_files_alone/1,
    sync_failure_follows_a_changed_header/1,
    failure_is_found_with_the_projects_options/1,
    sync_failure_looks_where_rebar3_does/1,
    sync_failure_finds_an_umbrella_app/1,
    sync_failure_drops_what_is_mended/1,
    sync_failure_drops_what_is_deleted/1,
    sync_failure_never_reads_as_mended/1,
    sync_failure_leaves_out_what_is_not_compiled/1,
    sync_failure_unreproduced_is_unattributed/1,
    sync_failure_without_rebar_state/1,
    sync_failure_reads_well_over_mcp/1
]).

%% blacklist group tests
-export([
    blacklisted_app_module_not_reloaded/1,
    unblacklisted_app_module_reloaded/1,
    blacklist_scoped_to_named_app/1,
    module_without_app_reloaded/1
]).

%% consistency group tests
-export([
    broken_edge_detected/1,
    consistent_reload_reports_nothing/1,
    unreloaded_target_not_flagged/1,
    stale_beam_detected/1,
    fresh_beam_not_stale/1,
    beam_facts_cached_by_mtime/1,
    beam_cache_owned_by_supervisor/1,
    beam_cache_survives_transient_caller/1,
    candidate_modules_excludes_otp/1,
    check_reports_broken_edge/1,
    check_clean_reports_nothing/1,
    check_best_effort_never_crashes/1
]).

%% ============================================================================
%% CT callbacks
%% ============================================================================

all() ->
    [
        {group, pubsub},
        {group, integration},
        {group, compile},
        {group, agent},
        {group, consistency},
        {group, blacklist}
    ].

groups() ->
    [
        {pubsub, [sequence], [
            join_without_pg_scope,
            join_with_pg_scope,
            join_idempotent,
            leave_stops_broadcasts,
            broadcast_no_members,
            broadcast_single,
            broadcast_multiple,
            broadcast_dead_member
        ]},
        {integration, [sequence], [
            rule_triggers_reload,
            rule_runs_callback
        ]},
        {compile, [sequence], [
            get_error_default_undefined,
            clear_error_resets,
            compile_success_reloads_module,
            compile_attr_only_edit_refreshes_event_walk,
            compile_module_name_differs_from_basename,
            compile_error_stores_error,
            compile_error_cleared_on_success,
            compile_error_kept_across_unrelated_wave,
            compile_error_dropped_when_file_deleted,
            non_erl_files_skip_compile,
            mixed_files_only_compile_erl,
            deleted_file_skips_compile,
            deleted_file_alongside_good_compiles_good,
            load_failure_stashes_error,
            warnings_as_errors_is_a_compile_error
        ]},
        {agent, [], [
            agent_success_clears_every_error,
            agent_failure_stashes_changed_file_errors,
            agent_failure_unreproduced_is_unattributed,
            agent_failure_finds_a_file_outside_the_wave,
            agent_failure_skips_deleted_file,
            agent_failure_reports_warnings_as_errors,
            sync_failure_names_the_broken_file,
            sync_failure_leaves_built_files_alone,
            sync_failure_follows_a_changed_header,
            failure_is_found_with_the_projects_options,
            sync_failure_looks_where_rebar3_does,
            sync_failure_finds_an_umbrella_app,
            sync_failure_drops_what_is_mended,
            sync_failure_drops_what_is_deleted,
            sync_failure_never_reads_as_mended,
            sync_failure_leaves_out_what_is_not_compiled,
            sync_failure_unreproduced_is_unattributed,
            sync_failure_without_rebar_state,
            sync_failure_reads_well_over_mcp
        ]},
        {blacklist, [sequence], [
            blacklisted_app_module_not_reloaded,
            unblacklisted_app_module_reloaded,
            blacklist_scoped_to_named_app,
            module_without_app_reloaded
        ]},
        {consistency, [sequence], [
            broken_edge_detected,
            consistent_reload_reports_nothing,
            unreloaded_target_not_flagged,
            stale_beam_detected,
            fresh_beam_not_stale,
            beam_facts_cached_by_mtime,
            beam_cache_owned_by_supervisor,
            beam_cache_survives_transient_caller,
            candidate_modules_excludes_otp,
            check_reports_broken_edge,
            check_clean_reports_nothing,
            check_best_effort_never_crashes
        ]}
    ].

init_per_suite(Config) ->
    Config.

end_per_suite(Config) when is_list(Config) ->
    ok.

init_per_group(pubsub, Config) ->
    ensure_pg_stopped(),
    Config;
init_per_group(integration, Config) ->
    _ = ensure_pg_started(),
    Config;
init_per_group(compile, Config) ->
    Config;
init_per_group(agent, Config) ->
    install_fake_agent() ++ Config;
init_per_group(blacklist, Config) ->
    %% The sweep reads the beam-facts cache table that `arizona_sup` owns.
    {ok, _} = application:ensure_all_started(arizona),
    Config;
init_per_group(consistency, Config) ->
    %% The beam-facts cache table is created and owned by `arizona_sup`, so the
    %% consistency checks run against a started app exactly as they do in dev.
    {ok, _} = application:ensure_all_started(arizona),
    Config.

end_per_group(compile, _Config) ->
    ok;
end_per_group(agent, Config) ->
    remove_fake_agent(Config);
end_per_group(blacklist, _Config) ->
    _ = application:stop(arizona),
    ok;
end_per_group(consistency, _Config) ->
    _ = application:stop(arizona),
    ok;
end_per_group(_Group, _Config) ->
    ensure_pg_stopped(),
    ok.

init_per_testcase(join_without_pg_scope, Config) ->
    ensure_pg_stopped(),
    Config;
init_per_testcase(TC, Config) ->
    case lists:member(TC, pubsub_tests()) of
        true ->
            _ = ensure_pg_started(),
            Config;
        false ->
            arizona_reloader:clear_error(),
            Dir = make_tmp_dir(TC, Config),
            [{tmp_dir, Dir} | Config]
    end.

end_per_testcase(_TC, Config) ->
    ok = application:unset_env(rebar, refresh_paths_blacklist),
    _ =
        case proplists:get_value(tmp_dir, Config) of
            undefined -> ok;
            Dir -> rm_rf(Dir)
        end,
    _ = flush(),
    Config.

%% ============================================================================
%% pubsub group tests
%% ============================================================================

join_without_pg_scope(Config) when is_list(Config) ->
    ?assertEqual(undefined, erlang:whereis(arizona_pubsub)),
    ?assertEqual(ok, arizona_reloader:join(self())),
    ?assertEqual(ok, arizona_reloader:leave(self())).

join_with_pg_scope(Config) when is_list(Config) ->
    ?assertEqual(ok, arizona_reloader:join(self())),
    Subscribers = arizona_pubsub:subscribers(arizona_reloader),
    ?assert(lists:member(self(), Subscribers)),
    arizona_pubsub:unsubscribe(arizona_reloader, self()).

join_idempotent(Config) when is_list(Config) ->
    arizona_reloader:join(self()),
    arizona_reloader:join(self()),
    Subscribers = arizona_pubsub:subscribers(arizona_reloader),
    Count = length([P || P <- Subscribers, P =:= self()]),
    ?assertEqual(1, Count),
    arizona_pubsub:unsubscribe(arizona_reloader, self()).

leave_stops_broadcasts(Config) when is_list(Config) ->
    ok = arizona_reloader:join(self()),
    ?assertEqual(ok, arizona_reloader:leave(self())),
    ok = arizona_reloader:broadcast(),
    assert_no_messages(),
    %% Leaving again is no error.
    ?assertEqual(ok, arizona_reloader:leave(self())).

broadcast_no_members(Config) when is_list(Config) ->
    ?assertEqual(ok, arizona_reloader:broadcast()),
    assert_no_messages().

broadcast_single(Config) when is_list(Config) ->
    arizona_reloader:join(self()),
    arizona_reloader:broadcast(),
    receive
        {arizona_reloader, reload} -> ok
    after 1000 -> ct:fail(timeout)
    end,
    arizona_pubsub:unsubscribe(arizona_reloader, self()).

broadcast_multiple(Config) when is_list(Config) ->
    Self = self(),
    Pids = [
        spawn_link(fun() ->
            arizona_reloader:join(self()),
            Self ! {joined, self()},
            receive
                {arizona_reloader, reload} ->
                    Self ! {got_reload, self()}
            after 2000 ->
                Self ! {timeout, self()}
            end
        end)
     || _ <- [1, 2, 3]
    ],
    %% Wait for all to join.
    [
        receive
            {joined, P} -> ok
        after 1000 -> ct:fail({join_timeout, P})
        end
     || P <- Pids
    ],
    arizona_reloader:broadcast(),
    Received = [
        receive
            {got_reload, P} -> P;
            {timeout, P} -> ct:fail({reload_timeout, P})
        after 2000 ->
            ct:fail(collect_timeout)
        end
     || P <- Pids
    ],
    ?assertEqual(lists:sort(Pids), lists:sort(Received)).

broadcast_dead_member(Config) when is_list(Config) ->
    Pid = spawn(fun() ->
        arizona_reloader:join(self()),
        receive
            stop -> ok
        after 5000 -> exit(timeout)
        end
    end),
    timer:sleep(20),
    exit(Pid, kill),
    timer:sleep(50),
    ?assertEqual(ok, arizona_reloader:broadcast()).

%% ============================================================================
%% integration group tests
%% ============================================================================

rule_triggers_reload(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    arizona_reloader:join(self()),
    {ok, W} = arizona_reloader_rule:start_link(Dir, #{
        watcher => arizona_fake_watcher,
        debounce => 30,
        callback => fun(_Files) -> arizona_reloader:broadcast() end
    }),
    change(W, [Dir ++ "/file.erl"]),
    receive
        {arizona_reloader, reload} -> ok
    after 500 -> ct:fail(no_reload)
    end,
    gen_server:stop(W),
    arizona_pubsub:unsubscribe(arizona_reloader, self()).

rule_runs_callback(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Self = self(),
    {ok, W} = arizona_reloader_rule:start_link(Dir, #{
        watcher => arizona_fake_watcher,
        callback => fun(Files) -> Self ! {cb, Files} end,
        debounce => 30
    }),
    File = Dir ++ "/test.erl",
    change(W, [File]),
    receive
        {cb, Files} -> ?assert(lists:member(File, Files))
    after 500 -> ct:fail(no_callback)
    end,
    gen_server:stop(W).

%% ============================================================================
%% compile group tests (arizona_reloader)
%% ============================================================================

get_error_default_undefined(Config) when is_list(Config) ->
    ?assertEqual(undefined, arizona_reloader:get_error()).

clear_error_resets(Config) ->
    File = filename:join(proplists:get_value(tmp_dir, Config), "arizona_dev_ct_bad.erl"),
    ok = file:write_file(File, bad_module_src()),
    {error, _} = arizona_reloader:compile([File]),
    ?assertMatch(#{errors := [_ | _]}, arizona_reloader:get_error()),
    ok = arizona_reloader:clear_error(),
    ?assertEqual(undefined, arizona_reloader:get_error()).

compile_success_reloads_module(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    File = filename:join(Dir, "arizona_dev_ct_good.erl"),
    ok = file:write_file(File, good_module_src(1)),
    ?assertEqual(ok, arizona_reloader:compile([File])),
    ?assertEqual(undefined, arizona_reloader:get_error()),
    ?assertEqual(1, erlang:apply(arizona_dev_ct_good, value, [])),
    %% Recompile with updated value to confirm hot reload.
    ok = file:write_file(File, good_module_src(2)),
    ?assertEqual(ok, arizona_reloader:compile([File])),
    ?assertEqual(2, erlang:apply(arizona_dev_ct_good, value, [])).

%% The connect walk caches each module's az names stamped with the code MD5,
%% which the compiler computes without attributes. An edit to only a
%% hand-written `-arizona_az_attrs` leaves the MD5 unchanged, so the reloader
%% must drop the module's entry when it loads the new code, or the walk keeps
%% serving the old names.
compile_attr_only_edit_refreshes_event_walk(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    File = filename:join(Dir, "arizona_dev_ct_az_attrs.erl"),
    ok = file:write_file(File, az_attrs_module_src("az-copy")),
    ?assertEqual(ok, arizona_reloader:compile([File])),
    ?assertEqual([~"az-copy"], arizona_event_attrs:all([arizona_dev_ct_az_attrs])),
    ok = file:write_file(File, az_attrs_module_src("az-paste")),
    ?assertEqual(ok, arizona_reloader:compile([File])),
    ?assertEqual([~"az-paste"], arizona_event_attrs:all([arizona_dev_ct_az_attrs])).

%% A file whose `-module` differs from its filename compiles to the *declared*
%% module name, not the basename. manual_compile/2 must bind and reload that
%% actual module rather than pattern-matching the basename-derived atom (which
%% `case_clause`es, crashing the reloader gen_server).
compile_module_name_differs_from_basename(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    File = filename:join(Dir, "arizona_dev_ct_basename.erl"),
    ok = file:write_file(File, mismatch_module_src()),
    ?assertEqual(ok, arizona_reloader:compile([File])),
    ?assertEqual(undefined, arizona_reloader:get_error()),
    ?assertEqual(ok, erlang:apply(arizona_dev_ct_declared, check, [])).

compile_error_stores_error(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    File = filename:join(Dir, "arizona_dev_ct_bad.erl"),
    ok = file:write_file(File, bad_module_src()),
    ?assertMatch({error, #{errors := [_ | _]}}, arizona_reloader:compile([File])),
    ?assertMatch(#{errors := [_ | _]}, arizona_reloader:get_error()).

%% Fixing the broken file clears its error.
compile_error_cleared_on_success(Config) ->
    File = filename:join(proplists:get_value(tmp_dir, Config), "arizona_dev_ct_good2.erl"),
    ok = file:write_file(File, bad_module_src2()),
    ?assertMatch({error, _}, arizona_reloader:compile([File])),
    ?assertMatch(#{errors := [{File, _} | _]}, arizona_reloader:get_error()),
    ok = file:write_file(File, good_module_src2()),
    ?assertEqual(ok, arizona_reloader:compile([File])),
    ?assertEqual(undefined, arizona_reloader:get_error()).

%% Saving an unrelated file that compiles must not hide a file still broken:
%% errors are kept per file and only a wave carrying the file clears them.
compile_error_kept_across_unrelated_wave(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    BadFile = filename:join(Dir, "arizona_dev_ct_bad2.erl"),
    GoodFile = filename:join(Dir, "arizona_dev_ct_good2.erl"),
    ok = file:write_file(BadFile, bad_module_src2()),
    ok = file:write_file(GoodFile, good_module_src2()),
    {error, #{errors := BadErrors}} = arizona_reloader:compile([BadFile]),
    ?assertEqual(ok, arizona_reloader:compile([GoodFile])),
    ?assertEqual(#{errors => BadErrors}, arizona_reloader:get_error()),
    %% A second broken file joins the first rather than replacing it.
    ok = file:write_file(GoodFile, bad_module_src2()),
    {error, #{errors := GoodErrors}} = arizona_reloader:compile([GoodFile]),
    #{errors := Both} = arizona_reloader:get_error(),
    ?assertEqual(lists:sort(BadErrors ++ GoodErrors), lists:sort(Both)).

%% A broken file deleted in a later wave is no longer an error.
compile_error_dropped_when_file_deleted(Config) ->
    File = filename:join(proplists:get_value(tmp_dir, Config), "arizona_dev_ct_bad2.erl"),
    ok = file:write_file(File, bad_module_src2()),
    {error, _} = arizona_reloader:compile([File]),
    ok = file:delete(File),
    ?assertEqual(ok, arizona_reloader:compile([File])),
    ?assertEqual(undefined, arizona_reloader:get_error()).

non_erl_files_skip_compile(Config) when is_list(Config) ->
    ?assertEqual(ok, arizona_reloader:compile(["/tmp/app.js", "/tmp/style.css"])),
    ?assertEqual(undefined, arizona_reloader:get_error()).

mixed_files_only_compile_erl(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    ErlFile = filename:join(Dir, "arizona_dev_ct_mixed.erl"),
    JsFile = filename:join(Dir, "app.js"),
    ok = file:write_file(ErlFile, mixed_good_module_src()),
    ok = file:write_file(JsFile, <<"// js">>),
    ?assertEqual(ok, arizona_reloader:compile([JsFile, ErlFile])),
    ?assertEqual(undefined, arizona_reloader:get_error()),
    ?assertEqual(ok, erlang:apply(arizona_dev_ct_mixed, check, [])).

%% The watcher treats a delete as a relevant event, so the manual-compile
%% fallback can receive a path that no longer exists. Compiling it would stash
%% a spurious {epp, enoent} on the crash report until an unrelated successful
%% wave clears it -- a vanished path is skipped instead.
deleted_file_skips_compile(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Missing = filename:join(Dir, "arizona_dev_ct_gone.erl"),
    ?assertEqual(ok, arizona_reloader:compile([Missing])),
    ?assertEqual(undefined, arizona_reloader:get_error()).

%% A delete arriving in the same wave as a real edit must not poison the wave:
%% the surviving file compiles and no error is stashed.
deleted_file_alongside_good_compiles_good(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Missing = filename:join(Dir, "arizona_dev_ct_gone2.erl"),
    Good = filename:join(Dir, "arizona_dev_ct_alive.erl"),
    ok = file:write_file(Good, alive_module_src()),
    ?assertEqual(ok, arizona_reloader:compile([Missing, Good])),
    ?assertEqual(undefined, arizona_reloader:get_error()),
    ?assertEqual(ok, erlang:apply(arizona_dev_ct_alive, check, [])).

%% A module that compiles but fails to load (`-on_load` not returning `ok`) is
%% reported like a compile error -- stashed for the error page, which renders
%% it -- instead of raising out of the watcher callback, and the rest of the
%% wave still loads.
load_failure_stashes_error(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    OnLoad = filename:join(Dir, "arizona_dev_ct_onload.erl"),
    Good = filename:join(Dir, "arizona_dev_ct_after_onload.erl"),
    ok = file:write_file(
        OnLoad,
        "-module(arizona_dev_ct_onload).\n-on_load(init/0).\n-export([init/0]).\ninit() -> error.\n"
    ),
    ok = file:write_file(
        Good, "-module(arizona_dev_ct_after_onload).\n-export([check/0]).\ncheck() -> ok.\n"
    ),
    Reason = {load_failed, arizona_dev_ct_onload, on_load_failure},
    ?assertEqual(
        {error, #{errors => [{OnLoad, [{none, arizona_reloader, Reason}]}]}},
        arizona_reloader:compile([OnLoad, Good])
    ),
    ?assertEqual(ok, erlang:apply(arizona_dev_ct_after_onload, check, [])),
    ?assertMatch(#{errors := [{OnLoad, _}]}, arizona_reloader:get_error()),
    ErrorInfo = #{
        class => error,
        reason => {compile_error, [{OnLoad, [{none, arizona_reloader, Reason}]}]},
        stacktrace => []
    },
    Page = iolist_to_binary(
        arizona_render:render_to_iolist(
            arizona_error_page:render(#{
                request_id => ~"r1",
                error_info => ErrorInfo#{
                    handler => h, backend => arizona_html, reload_url => ~"/r"
                }
            })
        )
    ),
    ?assertMatch({match, _}, re:run(Page, ~"arizona_dev_ct_onload compiled but did not load")).

%% A module whose source turns on `warnings_as_errors` fails on a warning alone:
%% the compiler answers `{error, [], Warnings}`. That is a failed compile -- the
%% module is not reloaded -- so the warnings are its errors, not an `ok`.
warnings_as_errors_is_a_compile_error(Config) ->
    File = filename:join(proplists:get_value(tmp_dir, Config), "arizona_dev_ct_wae.erl"),
    ok = file:write_file(File, wae_module_src()),
    ?assertMatch(
        {error, #{errors := [{File, [{_, erl_lint, {unused_var, 'X'}}]}]}},
        arizona_reloader:compile([File])
    ),
    ?assertMatch(#{errors := [{File, [_]}]}, arizona_reloader:get_error()),
    ?assertNot(erlang:function_exported(arizona_dev_ct_wae, f, 1)).

%% ============================================================================
%% agent group tests (arizona_reloader, rebar_agent mode)
%% ============================================================================

%% rebar_agent compiles the whole project, so a clean compile clears every
%% stashed error, including one for a file outside the wave.
agent_success_clears_every_error(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Bad = filename:join(Dir, "arizona_dev_ct_bad.erl"),
    ok = file:write_file(Bad, bad_module_src()),
    ok = set_agent_result({error, failed}),
    {error, #{errors := [_ | _]}} = arizona_reloader:compile([Bad]),
    ok = set_agent_result(ok),
    ?assertEqual(ok, arizona_reloader:compile([filename:join(Dir, "other.erl")])),
    ?assertEqual(undefined, arizona_reloader:get_error()).

agent_failure_stashes_changed_file_errors(Config) ->
    Bad = filename:join(proplists:get_value(tmp_dir, Config), "arizona_dev_ct_bad.erl"),
    ok = file:write_file(Bad, bad_module_src()),
    ok = set_agent_result({error, failed}),
    {error, #{errors := Errors}} = arizona_reloader:compile([Bad]),
    ?assertMatch([{Bad, _} | _], Errors),
    ?assertEqual(#{errors => Errors}, arizona_reloader:get_error()).

%% The project failed but no changed file reproduces it (a dependency, a file
%% outside the wave): the stash says so with an empty list, which the error page
%% explains, rather than reading as no error at all.
agent_failure_unreproduced_is_unattributed(Config) ->
    Good = filename:join(proplists:get_value(tmp_dir, Config), "arizona_dev_ct_alive.erl"),
    ok = file:write_file(Good, alive_module_src()),
    ok = set_agent_result({error, failed}),
    ?assertEqual({error, #{errors => []}}, arizona_reloader:compile([Good])),
    ?assertEqual(#{errors => []}, arizona_reloader:get_error()).

%% rebar3 fails on the whole project, so what broke it can be a file the wave does not
%% name: one known to be broken, or one that a changed behaviour or header broke.
agent_failure_finds_a_file_outside_the_wave(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(AppDir) ->
        Bad = write(AppDir, "src/arizona_dev_ct_bad.erl", bad_module_src()),
        Good = write(AppDir, "src/arizona_dev_ct_alive.erl", alive_module_src()),
        {error, #{errors := Errors}} = arizona_reloader:compile([Good]),
        ?assertEqual([Bad], lists:usort([File || {File, _} <:- Errors])),
        ?assertEqual(#{errors => Errors}, arizona_reloader:get_error()),
        %% Named by a relative path it is still one file.
        ?assertEqual(
            {error, #{errors => Errors}}, arizona_reloader:compile(["src/arizona_dev_ct_bad.erl"])
        )
    end).

%% A deletion is not a compile error in this mode either: recompiling the
%% vanished path for diagnostics would stash an `{epp, enoent}` that outlives the
%% wave and hides the unattributed explanation.
agent_failure_skips_deleted_file(Config) ->
    Missing = filename:join(proplists:get_value(tmp_dir, Config), "arizona_dev_ct_gone.erl"),
    ok = set_agent_result({error, failed}),
    ?assertEqual({error, #{errors => []}}, arizona_reloader:compile([Missing])),
    ?assertEqual(#{errors => []}, arizona_reloader:get_error()).

%% The diagnostics recompile sees a warnings-as-errors failure the same way the
%% manual compile does: the warnings are the errors.
agent_failure_reports_warnings_as_errors(Config) ->
    File = filename:join(proplists:get_value(tmp_dir, Config), "arizona_dev_ct_wae.erl"),
    ok = file:write_file(File, wae_module_src()),
    ok = set_agent_result({error, failed}),
    ?assertMatch(
        {error, #{errors := [{File, [{_, erl_lint, {unused_var, 'X'}}]}]}},
        arizona_reloader:compile([File])
    ).

%% A forced sync has no list of changed files. It looks for them: rebar3's own answer,
%% `{throw, rebar_abort}`, names nothing. The error is kept as a wave's is, so asking
%% for the status afterwards does not answer that all is well.
sync_failure_names_the_broken_file(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(AppDir) ->
        Bad = write(AppDir, "src/deep/arizona_dev_ct_bad.erl", bad_module_src()),
        _ = write(AppDir, "src/arizona_dev_ct_alive.erl", alive_module_src()),
        {error, #{errors := Errors}} = arizona_reloader:sync(),
        %% The compiler answers one file in several entries.
        ?assertEqual([Bad], lists:usort([File || {File, [_ | _]} <:- Errors])),
        ?assertEqual(#{errors => Errors}, arizona_reloader:get_error()),
        ok = set_agent_result(ok),
        {ok, #{agent := true}} = arizona_reloader:sync(),
        ?assertEqual(undefined, arizona_reloader:get_error())
    end).

%% Only what is newer than its beam can be what broke the build.
sync_failure_leaves_built_files_alone(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(AppDir) ->
        Old = write(AppDir, "src/arizona_dev_ct_old.erl", "-module(arizona_dev_ct_old).\nbroken"),
        ok = set_age(Old, 100),
        _ = write(AppDir, "ebin/arizona_dev_ct_old.beam", ""),
        Bad = write(AppDir, "src/arizona_dev_ct_bad.erl", bad_module_src()),
        {error, #{errors := Errors}} = arizona_reloader:sync(),
        ?assertEqual([Bad], lists:usort([File || {File, _} <:- Errors]))
    end).

%% A header breaks modules that nobody touched. rebar3 leaves the one that failed without
%% a beam, which is how it is found.
sync_failure_follows_a_changed_header(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(AppDir) ->
        Src =
            "-module(arizona_dev_ct_hrl).\n-export([a/0]).\n"
            "-include(\"arizona_dev_ct.hrl\").\na() -> ?ANSWER.\n",
        User = write(AppDir, "src/deep/arizona_dev_ct_hrl.erl", Src),
        ok = set_age(User, 100),
        _ = write(AppDir, "include/arizona_dev_ct.hrl", "-define(ANSWER, Unbound).\n"),
        ?assertMatch(
            {error, #{errors := [{User, [{_, erl_lint, {unbound_var, 'Unbound'}}]}]}},
            arizona_reloader:sync()
        )
    end).

%% The options are the project's: a warning is an error only by them, and a macro is
%% there only by them. A forced sync and a watcher's wave ask rebar3 alike.
failure_is_found_with_the_projects_options(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(AppDir) ->
        _ = write(
            AppDir, "rebar.config", "{erl_opts, [warnings_as_errors, {d, 'ANSWER', 42}]}.\n"
        ),
        Src =
            "-module(arizona_dev_ct_opts).\n-export([a/0]).\n"
            "a() -> Unused = 1, ?ANSWER.\n",
        File = write(AppDir, "src/arizona_dev_ct_opts.erl", Src),
        Expected = [{File, [{{3, 8}, erl_lint, {unused_var, 'Unused'}}]}],
        ?assertEqual({error, #{errors => Expected}}, arizona_reloader:sync()),
        ?assertEqual({error, #{errors => Expected}}, arizona_reloader:compile([File]))
    end).

%% Several applications under one root, as rebar3 lays them out. A folder that is no
%% application, a dependency's under `_build` for one, is not looked at.
sync_failure_finds_an_umbrella_app(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(Root) ->
        [
            ok = filelib:ensure_path(filename:join(Root, Dir))
         || Dir <- ["apps/one/src", "apps/none/src", "_build/default/lib/dep/src"]
        ],
        _ = write(Root, "apps/one/src/one.app.src", app_src("one")),
        _ = write(Root, "_build/default/lib/dep/src/dep.app.src", app_src("dep")),
        Bad = write(Root, "apps/one/src/arizona_dev_ct_bad.erl", bad_module_src()),
        _ = write(Root, "apps/none/src/arizona_dev_ct_bad2.erl", bad_module_src2()),
        _ = write(Root, "_build/default/lib/dep/src/arizona_dev_ct_bad2.erl", bad_module_src2()),
        {error, #{errors := Errors}} = arizona_reloader:sync(),
        ?assertEqual([Bad], lists:usort([File || {File, _} <:- Errors]))
    end).

%% An application's own `src_dirs`, in its own rebar.config.
sync_failure_looks_where_rebar3_does(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(Root) ->
        [ok = filelib:ensure_path(filename:join(Root, D)) || D <- ["apps/two/src", "apps/two/gen"]],
        _ = write(Root, "apps/two/src/two.app.src", app_src("two")),
        _ = write(Root, "apps/two/rebar.config", "{src_dirs, [\"src\", \"gen\"]}.\n"),
        Bad = write(Root, "apps/two/gen/arizona_dev_ct_bad.erl", bad_module_src()),
        {error, #{errors := Errors}} = arizona_reloader:sync(),
        ?assertEqual([Bad], lists:usort([File || {File, _} <:- Errors]))
    end).

%% rebar3 stops at the first module that fails, so one mended since is built, and is no
%% error any more, though the compile fails on another.
sync_failure_drops_what_is_mended(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(AppDir) ->
        First = write(AppDir, "src/arizona_dev_ct_bad.erl", bad_module_src()),
        {error, #{errors := [{First, _} | _]}} = arizona_reloader:sync(),
        ok = set_age(First, 100),
        _ = write(AppDir, "ebin/arizona_dev_ct_bad.beam", ""),
        Second = write(AppDir, "src/arizona_dev_ct_bad2.erl", bad_module_src2()),
        {error, _} = arizona_reloader:sync(),
        #{errors := Errors} = arizona_reloader:get_error(),
        ?assertEqual([Second], lists:usort([File || {File, _} <:- Errors]))
    end).

%% A page or a tool that asks while the errors are collected again must not hear that all
%% is well. The compile of a file with a parse transform tells when that is.
sync_failure_never_reads_as_mended(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(AppDir) ->
        _ = write(AppDir, "src/arizona_dev_ct_bad.erl", bad_module_src()),
        {error, #{errors := [_ | _]}} = arizona_reloader:sync(),
        _ = write(
            AppDir,
            "src/arizona_dev_ct_asks.erl",
            "-module(arizona_dev_ct_asks).\n"
            "-compile({parse_transform, arizona_reloader_SUITE}).\n"
        ),
        persistent_term:put(arizona_reloader_suite_asker, self()),
        {error, _} = arizona_reloader:sync(),
        true = persistent_term:erase(arizona_reloader_suite_asker),
        receive
            {asked, Error} -> ?assertMatch(#{errors := [_ | _]}, Error)
        after 0 -> ct:fail(never_asked)
        end
    end).

%% The parse transform of the case above: asks in the middle of the collecting.
parse_transform(Forms, _Options) ->
    persistent_term:get(arizona_reloader_suite_asker) ! {asked, arizona_reloader:get_error()},
    Forms.

%% A renamed file leaves no error under its old name.
sync_failure_drops_what_is_deleted(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(AppDir) ->
        First = write(AppDir, "src/arizona_dev_ct_bad.erl", bad_module_src()),
        {error, #{errors := [{First, _} | _]}} = arizona_reloader:sync(),
        ok = file:delete(First),
        ?assertEqual({error, #{errors => []}}, arizona_reloader:sync()),
        ?assertEqual(#{errors => []}, arizona_reloader:get_error())
    end).

%% An example below a folder that rebar3 is told not to walk is no source.
sync_failure_leaves_out_what_is_not_compiled(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(AppDir) ->
        _ = write(AppDir, "rebar.config", "{src_dirs, [{\"src\", [{recursive, false}]}]}.\n"),
        _ = write(AppDir, "src/deep/arizona_dev_ct_bad2.erl", bad_module_src2()),
        Bad = write(AppDir, "src/arizona_dev_ct_bad.erl", bad_module_src()),
        {error, #{errors := Errors}} = arizona_reloader:sync(),
        ?assertEqual([Bad], lists:usort([File || {File, _} <:- Errors]))
    end).

sync_failure_unreproduced_is_unattributed(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(AppDir) ->
        _ = write(AppDir, "src/arizona_dev_ct_alive.erl", alive_module_src()),
        ?assertEqual({error, #{errors => []}}, arizona_reloader:sync()),
        ?assertEqual(#{errors => []}, arizona_reloader:get_error())
    end).

%% The project's folders come from rebar3's own state. Another shape finds no file, and
%% the failure is still told.
sync_failure_without_rebar_state(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(AppDir) ->
        _ = write(AppDir, "src/arizona_dev_ct_bad.erl", bad_module_src()),
        _ = persistent_term:erase(arizona_reloader_suite_agent_state),
        ?assertEqual({error, #{errors => []}}, arizona_reloader:sync())
    end).

%% What an agent gets: the file and the line, from both tools.
sync_failure_reads_well_over_mcp(Config) ->
    with_app(?FUNCTION_NAME, Config, fun(AppDir) ->
        Bad = write(AppDir, "src/arizona_dev_ct_bad.erl", bad_module_src()),
        Call = fun(Tool) -> arizona_dev_mcp:handle_tool(Tool, #{}, #{}, #{}) end,
        {error, Reload, _} = Call(~"reload"),
        {reply, Status, _} = Call(~"reloader_status"),
        [
            begin
                ?assertMatch({_, _}, binary:match(Text, ~"compile error")),
                ?assertMatch({_, _}, binary:match(Text, list_to_binary(Bad))),
                ?assertMatch({match, _}, re:run(Text, ~"line [0-9]+: "))
            end
         || Text <- [Reload, Status]
        ]
    end).

%% ============================================================================
%% consistency group tests (arizona_reloader_consistency)
%% ============================================================================

%% A caller whose beam still calls a function the reloaded callee dropped is the
%% exact broken edge the check exists to surface.
broken_edge_detected(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Caller = az_cc_caller_a,
    Callee = az_cc_callee_a,
    {Caller, _} = compile_and_load(Caller, caller_src(Caller, Callee), Dir),
    %% Reload the callee so it exports foo/2 and no longer foo/1.
    {Callee, _} = compile_and_load(Callee, callee_foo2_src(Callee), Dir),
    Edges = arizona_reloader_consistency:broken_edges([Callee], [Caller]),
    ?assertEqual([{Caller, {Callee, foo, 1}}], Edges).

%% A callee that still exports what the caller calls is consistent: no edge.
consistent_reload_reports_nothing(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Caller = az_cc_caller_b,
    Callee = az_cc_callee_b,
    {Caller, _} = compile_and_load(Caller, caller_src(Caller, Callee), Dir),
    {Callee, _} = compile_and_load(Callee, callee_foo1_src(Callee), Dir),
    ?assertEqual([], arizona_reloader_consistency:broken_edges([Callee], [Caller])).

%% A structurally-broken edge whose target was NOT reloaded this wave is not
%% flagged: the check reports only what this wave could have broken.
unreloaded_target_not_flagged(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Caller = az_cc_caller_c,
    Callee = az_cc_callee_c,
    {Caller, _} = compile_and_load(Caller, caller_src(Caller, Callee), Dir),
    {Callee, _} = compile_and_load(Callee, callee_foo2_src(Callee), Dir),
    %% The edge exists (callee dropped foo/1) but callee is not in Reloaded.
    ?assertEqual([], arizona_reloader_consistency:broken_edges([], [Caller])).

%% A module running an older version than its beam on disk is stale.
stale_beam_detected(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Mod = az_cc_stale_a,
    {Mod, Beam} = compile_and_load(Mod, versioned_src(Mod, 1), Dir),
    %% Rewrite the beam on disk to a different version WITHOUT reloading it.
    Bin2 = compile_only(Mod, versioned_src(Mod, 2), Dir),
    ok = file:write_file(Beam, Bin2),
    Stale = arizona_reloader_consistency:stale_modules([Mod]),
    ?assertMatch([{Mod, LoadedVsn, DiskVsn}] when LoadedVsn =/= DiskVsn, Stale),
    %% Reloading to match disk clears the staleness (and tidies up for later tests).
    {module, Mod} = code:load_binary(Mod, Beam, Bin2),
    ?assertEqual([], arizona_reloader_consistency:stale_modules([Mod])).

%% A freshly loaded module whose beam matches memory is not stale.
fresh_beam_not_stale(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Mod = az_cc_fresh_a,
    {Mod, _} = compile_and_load(Mod, versioned_src(Mod, 1), Dir),
    ?assertEqual([], arizona_reloader_consistency:stale_modules([Mod])).

%% The per-module beam facts (imports + disk vsn) are cached across waves keyed
%% by the beam file's mtime, so an unchanged module costs one stat -- not two
%% full disk reads -- per save. Proven by rewriting the beam while restoring
%% its mtime (cache hit: the old facts still apply) and then bumping the mtime
%% (cache invalidated: the new beam is read and the mismatch surfaces).
beam_facts_cached_by_mtime(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Mod = az_cc_cache_a,
    {Mod, Beam} = compile_and_load(Mod, versioned_src(Mod, 1), Dir),
    {ok, #file_info{mtime = Mtime} = Info} = file:read_file_info(Beam, [{time, posix}]),
    %% Prime the cache: memory matches disk, nothing stale.
    ?assertEqual([], arizona_reloader_consistency:stale_modules([Mod])),
    %% Rewrite the beam to a different version but restore the original mtime:
    %% an unchanged mtime means no re-read, so the cached facts still apply.
    Bin2 = compile_only(Mod, versioned_src(Mod, 2), Dir),
    ok = file:write_file(Beam, Bin2),
    ok = file:write_file_info(Beam, Info#file_info{mtime = Mtime}, [{time, posix}]),
    ?assertEqual([], arizona_reloader_consistency:stale_modules([Mod])),
    %% Bumping the mtime invalidates the entry: the new beam is read and the
    %% version mismatch surfaces.
    ok = file:write_file_info(Beam, Info#file_info{mtime = Mtime + 5}, [{time, posix}]),
    ?assertMatch(
        [{Mod, LoadedVsn, DiskVsn}] when LoadedVsn =/= DiskVsn,
        arizona_reloader_consistency:stale_modules([Mod])
    ).

%% The cache table has a stable owner: `arizona_sup` creates it at boot, so it
%% spans the node's lifetime rather than being created by (and dying with)
%% whichever process happened to run the first check.
beam_cache_owned_by_supervisor(Config) when is_list(Config) ->
    Cache = ets:whereis(arizona_reloader_beam_cache),
    ?assertNotEqual(undefined, Cache),
    ?assertEqual(erlang:whereis(arizona_sup), ets:info(Cache, owner)).

%% The dev MCP tools call the checks from a per-dispatch `spawn_link`ed worker
%% that dies immediately after answering. The cache used to be created BY that
%% worker and die with it, so the documented "one stat per loaded module" was
%% false for every MCP caller (each call re-read every beam) and the next caller
%% raced a half-dead table. Rows written from a transient caller must outlive it.
beam_cache_survives_transient_caller(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Mod = az_cc_transient_a,
    {Mod, _Beam} = compile_and_load(Mod, versioned_src(Mod, 1), Dir),
    Cache = ets:whereis(arizona_reloader_beam_cache),
    true = ets:delete(Cache, Mod),
    ok = run_in_short_lived_process(fun() ->
        [] = arizona_reloader_consistency:stale_modules([Mod])
    end),
    ?assertEqual(Cache, ets:whereis(arizona_reloader_beam_cache)),
    ?assertMatch([{Mod, _Path, _Mtime, _Facts}], ets:lookup(Cache, Mod)).

%% Runs `Fun` in a process that exits as soon as it returns, and waits for the
%% exit -- the MCP dispatch worker's lifetime.
run_in_short_lived_process(Fun) ->
    {Pid, Ref} = erlang:spawn_monitor(Fun),
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok
    after 5000 -> ct:fail(worker_did_not_finish)
    end.

%% The candidate set is application code only: it includes a loaded module with a
%% readable non-OTP beam and excludes OTP (a stdlib module).
candidate_modules_excludes_otp(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Mod = az_cc_candidate_a,
    {Mod, _} = compile_and_load(Mod, versioned_src(Mod, 1), Dir),
    Candidates = arizona_reloader_consistency:candidate_modules(),
    ?assert(lists:member(Mod, Candidates)),
    ?assertNot(lists:member(lists, Candidates)).

%% End-to-end: check/1 discovers the caller itself, detects the broken edge, and
%% logs a warning naming the caller and the missing callee.
check_reports_broken_edge(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Caller = az_cc_caller_d,
    Callee = az_cc_callee_d,
    {Caller, _} = compile_and_load(Caller, caller_src(Caller, Callee), Dir),
    {Callee, _} = compile_and_load(Callee, callee_foo2_src(Callee), Dir),
    CalleeErl = filename:join(Dir, atom_to_list(Callee) ++ ".erl"),
    Msgs = with_log_capture(fun() ->
        ?assertEqual(ok, arizona_reloader_consistency:check([CalleeErl]))
    end),
    ?assert(
        lists:any(
            fun(M) -> contains(M, "az_cc_caller_d") andalso contains(M, "az_cc_callee_d") end,
            Msgs
        )
    ).

%% End-to-end: a consistent reload produces no finding about the reloaded pair.
check_clean_reports_nothing(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Caller = az_cc_caller_e,
    Callee = az_cc_callee_e,
    {Caller, _} = compile_and_load(Caller, caller_src(Caller, Callee), Dir),
    {Callee, _} = compile_and_load(Callee, callee_foo1_src(Callee), Dir),
    CalleeErl = filename:join(Dir, atom_to_list(Callee) ++ ".erl"),
    Msgs = with_log_capture(fun() ->
        ?assertEqual(ok, arizona_reloader_consistency:check([CalleeErl]))
    end),
    ?assertEqual(
        [],
        [M || M <- Msgs, contains(M, "az_cc_caller_e") orelse contains(M, "az_cc_callee_e")]
    ).

%% The whole pass is best-effort: a garbage argument that would crash the scan
%% is swallowed and check/1 still returns ok. (The bad value is laundered through
%% proplists:get_value/3 so its static type stays term().)
check_best_effort_never_crashes(Config) when is_list(Config) ->
    Bad = proplists:get_value(no_such_key, Config, not_a_list),
    ?assertEqual(ok, arizona_reloader_consistency:check(Bad)).

%% ============================================================================
%% blacklist group tests
%% ============================================================================

%% A stale module whose owning app is blacklisted keeps its loaded code.
%% Reloading purges the old code, which kills any process still lingering in it
%% -- the listener that makes the option necessary in the first place.
blacklisted_app_module_not_reloaded(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Mod = az_bl_skipped,
    App = az_bl_skipped_app,
    ok = stale_module(Mod, Dir),
    ok = own_app(App, [Mod]),
    ok = application:set_env(rebar, refresh_paths_blacklist, [App]),
    {ok, #{reloaded := Reloaded}} = arizona_reloader:sync(),
    ?assertNot(lists:member(Mod, Reloaded)),
    ?assertEqual(1, Mod:value()).

%% The same module reloads when nothing is blacklisted, so the skip above is the
%% blacklist and not some unrelated reason the sweep passed the module over.
unblacklisted_app_module_reloaded(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Mod = az_bl_reloaded,
    App = az_bl_reloaded_app,
    ok = stale_module(Mod, Dir),
    ok = own_app(App, [Mod]),
    {ok, #{reloaded := Reloaded}} = arizona_reloader:sync(),
    ?assert(lists:member(Mod, Reloaded)),
    ?assertEqual(2, Mod:value()).

%% The blacklist only covers the apps it names.
blacklist_scoped_to_named_app(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Mod = az_bl_other,
    App = az_bl_other_app,
    ok = stale_module(Mod, Dir),
    ok = own_app(App, [Mod]),
    ok = application:set_env(rebar, refresh_paths_blacklist, [az_bl_unrelated_app]),
    {ok, #{reloaded := Reloaded}} = arizona_reloader:sync(),
    ?assert(lists:member(Mod, Reloaded)),
    ?assertEqual(2, Mod:value()).

%% A module owned by no app cannot be matched against the blacklist at all, so a
%% blacklist that is set does not stop it reloading.
module_without_app_reloaded(Config) ->
    Dir = proplists:get_value(tmp_dir, Config),
    Mod = az_bl_appless,
    ok = stale_module(Mod, Dir),
    ?assertEqual(undefined, application:get_application(Mod)),
    ok = application:set_env(rebar, refresh_paths_blacklist, [az_bl_unrelated_app]),
    {ok, #{reloaded := Reloaded}} = arizona_reloader:sync(),
    ?assert(lists:member(Mod, Reloaded)),
    ?assertEqual(2, Mod:value()).

%% ============================================================================
%% Helpers
%% ============================================================================

%% Load Mod at version 1, then rewrite its beam to version 2 without reloading
%% it -- leaving exactly the staleness the sweep looks for.
stale_module(Mod, Dir) ->
    {Mod, Beam} = compile_and_load(Mod, versioned_src(Mod, 1), Dir),
    file:write_file(Beam, compile_only(Mod, versioned_src(Mod, 2), Dir)).

%% Register Mods as belonging to App, so `application:get_application/1` resolves
%% them: the sweep decides by owning app, not by module name.
own_app(App, Mods) ->
    Spec =
        {application, App, [
            {description, "blacklist test app"},
            {vsn, "1"},
            {modules, Mods},
            {registered, []},
            {applications, [kernel, stdlib]}
        ]},
    case application:load(Spec) of
        ok -> ok;
        {error, {already_loaded, App}} -> ok
    end.

pubsub_tests() ->
    [
        join_without_pg_scope,
        leave_stops_broadcasts,
        join_with_pg_scope,
        join_idempotent,
        broadcast_no_members,
        broadcast_single,
        broadcast_multiple,
        broadcast_dead_member
    ].

ensure_pg_started() ->
    case erlang:whereis(arizona_pubsub) of
        undefined ->
            {ok, Pid} = pg:start_link(arizona_pubsub),
            unlink(Pid),
            Pid;
        Pid ->
            Pid
    end.

ensure_pg_stopped() ->
    case erlang:whereis(arizona_pubsub) of
        undefined ->
            ok;
        Pid ->
            stop_process(Pid),
            ok
    end.

%% Reports `Paths` as changed through the fake watcher.
change(Rule, Paths) ->
    _ = Rule ! {arizona_fake_watcher, Paths},
    ok.

flush() ->
    receive
        Msg -> [Msg | flush()]
    after 0 -> []
    end.

assert_no_messages() ->
    case flush() of
        [] -> ok;
        Msgs -> ct:fail({unexpected_messages, Msgs})
    end.

%% Under the run's priv_dir: a unique_integer is unique per node only, and two
%% fresh CT nodes (parallel worktrees) hand out the same ones.
make_tmp_dir(TC, Config) ->
    Dir = filename:join(proplists:get_value(priv_dir, Config), atom_to_list(TC)),
    ok = file:make_dir(Dir),
    Dir.

rm_rf(Dir) ->
    file:del_dir_r(Dir).

stop_process(Pid) when is_pid(Pid), node(Pid) =:= node() ->
    case is_process_alive(Pid) of
        true ->
            exit(Pid, kill),
            ok;
        false ->
            ok
    end;
stop_process(_) ->
    ok.

good_module_src(Value) ->
    io_lib:format(
        "-module(arizona_dev_ct_good).\n"
        "-export([value/0]).\n"
        "value() -> ~b.\n",
        [Value]
    ).

az_attrs_module_src(Name) ->
    io_lib:format(
        "-module(arizona_dev_ct_az_attrs).\n"
        "-arizona_az_attrs([<<\"~s\">>]).\n"
        "-export([value/0]).\n"
        "value() -> ok.\n",
        [Name]
    ).

good_module_src2() ->
    "-module(arizona_dev_ct_good2).\n"
    "-export([value/0]).\n"
    "value() -> ok.\n".

bad_module_src() ->
    "-module(arizona_dev_ct_bad).\n"
    "-export([value/0]).\n"
    "value() -> {\n".

bad_module_src2() ->
    "-module(arizona_dev_ct_bad2).\n"
    "-export([value/0]).\n"
    "value() -> {\n".

mismatch_module_src() ->
    "-module(arizona_dev_ct_declared).\n"
    "-export([check/0]).\n"
    "check() -> ok.\n".

mixed_good_module_src() ->
    "-module(arizona_dev_ct_mixed).\n"
    "-export([check/0]).\n"
    "check() -> ok.\n".

wae_module_src() ->
    "-module(arizona_dev_ct_wae).\n"
    "-compile(warnings_as_errors).\n"
    "-export([f/1]).\n"
    "f(X) -> ok.\n".

%% --- fake rebar_agent ---

%% The reloader compiles through `rebar_agent` when a process is registered under
%% that name, calling `rebar_agent:do(compile)`. Stand one in: a stub module
%% answering whatever `set_agent_result/1` stored, and a registered idle process.
%% `rebar3 ct` runs in rebar3's own node, whose real `rebar_agent` module may be
%% loaded, so its object code is kept to restore afterwards.
install_fake_agent() ->
    Original =
        case code:is_loaded(rebar_agent) of
            {file, _} -> code:get_object_code(rebar_agent);
            false -> error
        end,
    Forms = [
        parse_form("-module(rebar_agent)."),
        parse_form("-export([do/1])."),
        parse_form("do(compile) -> persistent_term:get(arizona_reloader_suite_agent_result).")
    ],
    {ok, rebar_agent, Bin} = compile:forms(Forms),
    _ = code:purge(rebar_agent),
    {module, rebar_agent} = code:load_binary(rebar_agent, "rebar_agent.erl", Bin),
    Agent = spawn(fun fake_agent_loop/0),
    true = register(rebar_agent, Agent),
    [{fake_agent, {Agent, Original}}].

remove_fake_agent(Config) ->
    {Agent, Original} = proplists:get_value(fake_agent, Config),
    true = exit(Agent, kill),
    _ = persistent_term:erase(arizona_reloader_suite_agent_result),
    _ = persistent_term:erase(arizona_reloader_suite_agent_state),
    _ = code:purge(rebar_agent),
    true = code:delete(rebar_agent),
    _ = code:purge(rebar_agent),
    case Original of
        {rebar_agent, Bin, File} ->
            {module, rebar_agent} = code:load_binary(rebar_agent, File, Bin),
            ok;
        error ->
            ok
    end.

parse_form(Src) ->
    {ok, Tokens, _} = erl_scan:string(Src),
    {ok, Form} = erl_parse:parse_form(Tokens),
    Form.

%% Answers `sys:get_state/1` with what `set_agent_root/1` stored, in the shape the real
%% agent keeps its state in.
fake_agent_loop() ->
    receive
        {system, From, get_state} ->
            State = persistent_term:get(arizona_reloader_suite_agent_state, no_rebar_state),
            gen_server:reply(From, {ok, State}),
            fake_agent_loop()
    after infinity -> ok
    end.

%% The project's root is `Root`. Its state lists no application, as the real one's after
%% a compile that succeeded. `rebar3 ct` runs in rebar3's own node, so the state is
%% built with its own functions.
set_agent_root(Root) ->
    RebarState = rebar(dir, [rebar(new, []), Root]),
    persistent_term:put(
        arizona_reloader_suite_agent_state, {state, RebarState, Root, false}
    ).

%% Applied, as the module is there only when rebar3 runs the suite.
rebar(Function, Args) ->
    apply(rebar_state, Function, Args).

app_src(Name) ->
    ["{application, ", Name, ", [{vsn, \"1\"}, {applications, [kernel, stdlib]}]}.\n"].

%% An application's folder with a `src` and an `include`, its `ebin` on the code path.
with_app(TC, Config, Fun) ->
    AppDir = filename:join(proplists:get_value(tmp_dir, Config), atom_to_list(TC)),
    [ok = filelib:ensure_path(filename:join(AppDir, D)) || D <- ["src/deep", "include", "ebin"]],
    Ebin = filename:join(AppDir, "ebin"),
    true = code:add_patha(Ebin),
    _ = write(AppDir, "src/arizona_dev_ct_app.app.src", app_src("arizona_dev_ct_app")),
    ok = set_agent_root(AppDir),
    ok = set_agent_result({error, {throw, rebar_abort}}),
    %% rebar3 reads the configuration of the folder it runs in.
    {ok, Cwd} = file:get_cwd(),
    ok = file:set_cwd(AppDir),
    try
        Fun(AppDir)
    after
        ok = file:set_cwd(Cwd),
        true = code:del_path(Ebin)
    end.

write(AppDir, File, Text) ->
    Path = filename:join(AppDir, File),
    ok = file:write_file(Path, Text),
    Path.

%% Whole seconds, so a file is made older or newer by setting its time, never by waiting.
set_age(Path, SecondsAgo) ->
    Now = calendar:datetime_to_gregorian_seconds(calendar:local_time()),
    ok = file:change_time(Path, calendar:gregorian_seconds_to_datetime(Now - SecondsAgo)).

set_agent_result(Result) ->
    persistent_term:put(arizona_reloader_suite_agent_result, Result).

alive_module_src() ->
    "-module(arizona_dev_ct_alive).\n"
    "-export([check/0]).\n"
    "check() -> ok.\n".

%% --- consistency helpers ---

%% Compile Src to a real .beam file under Dir and load it from that path, so
%% code:which/1 returns a readable non-OTP beam (what the check reads). Returns
%% {Module, BeamPath}.
compile_and_load(Name, Src, Dir) ->
    Erl = filename:join(Dir, atom_to_list(Name) ++ ".erl"),
    ok = file:write_file(Erl, Src),
    {ok, Name, Bin} = compile:file(Erl, [binary, return_errors]),
    Beam = filename:join(Dir, atom_to_list(Name) ++ ".beam"),
    ok = file:write_file(Beam, Bin),
    code:purge(Name),
    {module, Name} = code:load_binary(Name, Beam, Bin),
    {Name, Beam}.

%% Compile Src to a binary without loading it. Returns the beam binary.
compile_only(Name, Src, Dir) ->
    Erl = filename:join(Dir, atom_to_list(Name) ++ ".erl"),
    ok = file:write_file(Erl, Src),
    {ok, Name, Bin} = compile:file(Erl, [binary, return_errors]),
    Bin.

caller_src(Name, Callee) ->
    io_lib:format(
        "-module(~p).\n"
        "-export([run/1]).\n"
        "run(X) -> ~p:foo(X).\n",
        [Name, Callee]
    ).

callee_foo1_src(Name) ->
    io_lib:format(
        "-module(~p).\n"
        "-export([foo/1]).\n"
        "foo(_) -> ok.\n",
        [Name]
    ).

callee_foo2_src(Name) ->
    io_lib:format(
        "-module(~p).\n"
        "-export([foo/2]).\n"
        "foo(_, _) -> ok.\n",
        [Name]
    ).

versioned_src(Name, Value) ->
    io_lib:format(
        "-module(~p).\n"
        "-export([value/0]).\n"
        "value() -> ~b.\n",
        [Name, Value]
    ).

%% Capture the warnings logged while Fun runs, as flattened strings.
with_log_capture(Fun) ->
    HandlerId = az_cc_capture,
    true = register(az_cc_log_collector, self()),
    ok = logger:add_handler(HandlerId, ?MODULE, #{level => warning}),
    try
        Fun(),
        collect_logs()
    after
        ok = logger:remove_handler(HandlerId),
        true = unregister(az_cc_log_collector)
    end.

collect_logs() ->
    receive
        {az_cc_log, Msg} -> [Msg | collect_logs()]
    after 200 -> []
    end.

contains(Str, Sub) ->
    string:find(Str, Sub) =/= nomatch.

%% logger handler callback: forwards each formatted message to the collector.
log(#{msg := Msg}, _Config) ->
    case erlang:whereis(az_cc_log_collector) of
        undefined ->
            ok;
        Pid ->
            Pid ! {az_cc_log, format_msg(Msg)},
            ok
    end.

format_msg({Format, Args}) when is_list(Format) ->
    lists:flatten(io_lib:format(Format, Args));
format_msg(Other) ->
    lists:flatten(io_lib:format("~p", [Other])).
