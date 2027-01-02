-module(arizona_dev_mcp_SUITE).
-include_lib("stdlib/include/assert.hrl").

-export([all/0, init_per_suite/1, end_per_suite/1, init_per_testcase/2, end_per_testcase/2]).
-export([
    tools_list/1,
    serves_the_agent_guide/1,
    instructions_lead_to_the_guide/1,
    instructions_name_the_tools/1,
    route_bounds_sessions/1,
    list_routes_lists_mcp_route/1,
    list_routes_formats_shapes/1,
    list_routes_names_each_listener/1,
    list_routes_listener_without_routes/1,
    list_routes_prints_adapter_route_shape/1,
    list_routes_none_running/1,
    get_logs_returns_captured_output/1,
    logs_are_kept_from_the_listener_on/1,
    get_logs_rejects_unknown_level/1,
    get_logs_rejects_non_integer_tail/1,
    get_logs_rejects_non_string_grep/1,
    get_logs_rejects_invalid_grep/1,
    get_logs_reports_no_matches/1,
    get_logs_emits_a_cursor_naming_its_argument/1,
    get_logs_rejects_negative_since/1,
    view_state_lists_live_views/1,
    view_state_returns_root_bindings/1,
    view_state_returns_child_bindings/1,
    view_state_reports_unknown_id/1,
    view_state_rejects_non_string_id/1,
    view_state_names_the_process/1,
    view_state_same_id_in_two_processes/1,
    view_state_reads_by_pid/1,
    view_state_rejects_unknown_pid/1,
    view_state_names_a_busy_process/1,
    view_state_asks_busy_processes_at_once/1,
    view_state_names_the_keys/1,
    view_state_bounds_the_keys/1,
    view_state_lists_an_id_that_is_no_text/1,
    view_state_same_text_in_one_process/1,
    view_state_reads_one_key/1,
    view_state_reads_a_key_as_listed/1,
    view_state_reports_unknown_key/1,
    view_state_pid_and_key_need_a_view_id/1,
    view_state_rejects_non_string_pid_and_key/1,
    send_event_changes_the_page/1,
    send_event_reaches_a_child/1,
    send_event_says_when_nothing_is_sent/1,
    send_event_tells_a_crash/1,
    send_event_tells_a_refusal/1,
    send_event_tells_what_can_not_be_sent/1,
    send_event_tells_a_page_that_ends_after_it/1,
    send_event_waits_as_long_as_told/1,
    send_event_takes_an_id_as_the_page_spells_it/1,
    send_event_needs_a_view_that_is_there/1,
    send_event_checks_its_arguments/1,
    explain_template_names_each_slot/1,
    explain_template_marks_what_the_diff_does_not_send/1,
    explain_template_marks_the_page/1,
    explain_template_of_a_component/1,
    explain_template_runs_the_first_item/1,
    explain_template_ends/1,
    explain_template_tells_a_clock_apart/1,
    explain_template_of_a_layout/1,
    explain_template_bears_a_large_state/1,
    explain_template_says_what_it_can_not_tell/1,
    explain_template_of_a_live_view/1,
    explain_template_tells_a_failure/1,
    explain_template_is_bounded/1,
    explain_template_checks_its_arguments/1,
    render_route_shows_the_page/1,
    render_route_names_the_step_that_stopped_it/1,
    render_route_asks_as_the_given_visitor/1,
    render_route_tells_a_crash/1,
    render_route_names_a_route_that_is_no_page/1,
    render_route_redirects_as_declared/1,
    render_route_picks_a_listener/1,
    render_route_leaves_nothing_behind/1,
    render_route_drops_the_session_it_stored/1,
    render_route_tells_a_store_that_is_gone/1,
    render_route_asks_over_the_given_scheme/1,
    render_route_names_a_wrong_step/1,
    render_route_shows_any_page_as_text/1,
    render_route_asks_the_first_listener_with_the_page/1,
    render_route_checks_its_arguments/1,
    check_pages_tells_what_is_wrong/1,
    check_pages_mounts_as_a_browser_does/1,
    check_pages_leaves_a_stopped_page_alone/1,
    check_pages_mounts_with_what_the_steps_made/1,
    check_pages_asks_a_path_as_a_browser_does/1,
    check_pages_names_the_listener/1,
    check_pages_guards_what_it_started/1,
    check_pages_is_bounded/1,
    check_pages_looks_into_child_views/1,
    check_pages_asks_the_given_paths/1,
    check_pages_asks_as_the_given_visitor/1,
    check_pages_stops_a_page/1,
    check_pages_finds_the_repos_own/1,
    describe_component_stateful/1,
    describe_component_stateless/1,
    describe_component_other/1,
    describe_component_not_loaded/1,
    describe_component_unseen_module/1,
    unknown_module_mints_no_atom/1,
    describe_component_non_ascii_docs/1,
    get_module_docs/1,
    get_function_docs/1,
    get_docs_unknown_function/1,
    get_source_location_module/1,
    get_source_location_function/1,
    get_source_location_no_line_info/1,
    get_source_location_unknown_function/1,
    reloader_status_ok/1,
    reloader_status_reports_stale_modules/1,
    reload_ok_reports_no_agent/1,
    reload_syncs_stale_module/1,
    app_info_reports_version/1,
    eval_returns_value/1,
    eval_appends_dot/1,
    eval_bindings_persist/1,
    eval_error_is_in_band/1,
    eval_failure_names_the_line/1,
    eval_result_is_utf8/1,
    eval_result_utf8_over_crash_band/1,
    eval_source_is_decoded_as_utf8/1,
    eval_source_roundtrips_non_ascii/1,
    render_component_stateful/1,
    render_component_stateless/1,
    render_component_other/1,
    render_component_bad_bindings/1,
    render_component_failure_names_the_line/1,
    render_component_failure_names_the_template_line/1,
    render_component_unknown_key/1,
    missing_required_argument_is_in_band/1,
    mistyped_argument_is_in_band/1
]).

all() ->
    [
        tools_list,
        serves_the_agent_guide,
        instructions_lead_to_the_guide,
        instructions_name_the_tools,
        route_bounds_sessions,
        list_routes_lists_mcp_route,
        list_routes_formats_shapes,
        list_routes_names_each_listener,
        list_routes_listener_without_routes,
        list_routes_prints_adapter_route_shape,
        list_routes_none_running,
        get_logs_returns_captured_output,
        logs_are_kept_from_the_listener_on,
        get_logs_rejects_unknown_level,
        get_logs_rejects_non_integer_tail,
        get_logs_rejects_non_string_grep,
        get_logs_rejects_invalid_grep,
        get_logs_reports_no_matches,
        get_logs_emits_a_cursor_naming_its_argument,
        get_logs_rejects_negative_since,
        view_state_lists_live_views,
        view_state_returns_root_bindings,
        view_state_returns_child_bindings,
        view_state_reports_unknown_id,
        view_state_rejects_non_string_id,
        view_state_names_the_process,
        view_state_same_id_in_two_processes,
        view_state_reads_by_pid,
        view_state_rejects_unknown_pid,
        view_state_names_a_busy_process,
        view_state_asks_busy_processes_at_once,
        view_state_names_the_keys,
        view_state_bounds_the_keys,
        view_state_lists_an_id_that_is_no_text,
        view_state_same_text_in_one_process,
        view_state_reads_one_key,
        view_state_reads_a_key_as_listed,
        view_state_reports_unknown_key,
        view_state_pid_and_key_need_a_view_id,
        view_state_rejects_non_string_pid_and_key,
        send_event_changes_the_page,
        send_event_reaches_a_child,
        send_event_says_when_nothing_is_sent,
        send_event_tells_a_crash,
        send_event_tells_a_refusal,
        send_event_tells_what_can_not_be_sent,
        send_event_tells_a_page_that_ends_after_it,
        send_event_waits_as_long_as_told,
        send_event_takes_an_id_as_the_page_spells_it,
        send_event_needs_a_view_that_is_there,
        send_event_checks_its_arguments,
        explain_template_names_each_slot,
        explain_template_marks_what_the_diff_does_not_send,
        explain_template_marks_the_page,
        explain_template_of_a_component,
        explain_template_runs_the_first_item,
        explain_template_ends,
        explain_template_tells_a_clock_apart,
        explain_template_of_a_layout,
        explain_template_bears_a_large_state,
        explain_template_says_what_it_can_not_tell,
        explain_template_of_a_live_view,
        explain_template_tells_a_failure,
        explain_template_is_bounded,
        explain_template_checks_its_arguments,
        render_route_shows_the_page,
        render_route_names_the_step_that_stopped_it,
        render_route_asks_as_the_given_visitor,
        render_route_tells_a_crash,
        render_route_names_a_route_that_is_no_page,
        render_route_redirects_as_declared,
        render_route_picks_a_listener,
        render_route_leaves_nothing_behind,
        render_route_drops_the_session_it_stored,
        render_route_tells_a_store_that_is_gone,
        render_route_asks_over_the_given_scheme,
        render_route_names_a_wrong_step,
        render_route_shows_any_page_as_text,
        render_route_asks_the_first_listener_with_the_page,
        render_route_checks_its_arguments,
        check_pages_tells_what_is_wrong,
        check_pages_mounts_as_a_browser_does,
        check_pages_leaves_a_stopped_page_alone,
        check_pages_mounts_with_what_the_steps_made,
        check_pages_asks_a_path_as_a_browser_does,
        check_pages_names_the_listener,
        check_pages_guards_what_it_started,
        check_pages_is_bounded,
        check_pages_looks_into_child_views,
        check_pages_asks_the_given_paths,
        check_pages_asks_as_the_given_visitor,
        check_pages_stops_a_page,
        check_pages_finds_the_repos_own,
        describe_component_stateful,
        describe_component_stateless,
        describe_component_other,
        describe_component_not_loaded,
        describe_component_unseen_module,
        unknown_module_mints_no_atom,
        describe_component_non_ascii_docs,
        get_module_docs,
        get_function_docs,
        get_docs_unknown_function,
        get_source_location_module,
        get_source_location_function,
        get_source_location_no_line_info,
        get_source_location_unknown_function,
        reloader_status_ok,
        reloader_status_reports_stale_modules,
        reload_ok_reports_no_agent,
        reload_syncs_stale_module,
        app_info_reports_version,
        eval_returns_value,
        eval_appends_dot,
        eval_bindings_persist,
        eval_error_is_in_band,
        eval_failure_names_the_line,
        eval_result_is_utf8,
        eval_result_utf8_over_crash_band,
        eval_source_is_decoded_as_utf8,
        eval_source_roundtrips_non_ascii,
        render_component_stateful,
        render_component_stateless,
        render_component_other,
        render_component_bad_bindings,
        render_component_failure_names_the_line,
        render_component_failure_names_the_template_line,
        render_component_unknown_key,
        missing_required_argument_is_in_band,
        mistyped_argument_is_in_band
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(arizona),
    Config.

end_per_suite(_Config) ->
    _ = application:stop(arizona),
    ok.

init_per_testcase(_Case, Config) ->
    %% list_routes reads the running listeners; report one serving the dev
    %% server's routes, as an adapter does once its listener is up.
    ok = arizona_server_registry:listener_up(
        arizona_fake_server, arizona_http, arizona_test_server:routes()
    ),
    Config.

end_per_testcase(_Case, _Config) ->
    [ok = arizona_server_registry:listener_down(Name) || Name <- [arizona_http, host_http]],
    ok.

%% --------------------------------------------------------------------
%% tools
%% --------------------------------------------------------------------

%% All tools are advertised, including eval -- it is always available; the dev
%% route's localhost-only gate (not a per-tool switch) is what keeps it safe.
tools_list(_Config) ->
    {ok, _, _, DefaultState} = arizona_dev_mcp:init(#{}),
    Names = [maps:get(name, Tool) || Tool <- arizona_dev_mcp:tools(DefaultState)],
    Expected = [
        ~"list_routes",
        ~"describe_component",
        ~"get_docs",
        ~"get_source_location",
        ~"reloader_status",
        ~"get_logs",
        ~"view_state",
        ~"trace_view",
        ~"send_event",
        ~"app_info",
        ~"render_component",
        ~"explain_template",
        ~"render_route",
        ~"check_pages",
        ~"eval",
        ~"reload"
    ],
    ?assertEqual(lists:sort(Expected), lists:sort(Names)).

serves_the_agent_guide(_Config) ->
    {ok, _, _, State} = arizona_dev_mcp:init(#{}),
    [#{uri := Uri, mime_type := ~"text/markdown"}] = arizona_dev_mcp:resources(State),
    {ok, Guide} = file:read_file(filename:join(code:priv_dir(arizona), "agents.md")),
    ?assertMatch({reply, Guide, State}, arizona_dev_mcp:read_resource(Uri, State)).

%% Not every client shows resources to its agent, so the file is named as well.
instructions_lead_to_the_guide(_Config) ->
    {ok, #{instructions := Text}, _, State} = arizona_dev_mcp:init(#{}),
    [#{uri := Uri}] = arizona_dev_mcp:resources(State),
    ?assertMatch({_, _}, binary:match(Text, Uri)),
    {match, [File]} = re:run(Text, ~"/\\S+agents\\.md", [{capture, first, list}]),
    ?assert(filelib:is_regular(File)),
    %% The answer to `initialize` holds them beside `serverInfo`, not in it.
    Request = #{method => ~"initialize", params => #{}, id => 1},
    {reply, #{~"result" := Result}} = arizona_mcp_handler:dispatch(arizona_dev_mcp, Request, #{}),
    ?assertMatch(#{~"instructions" := Text, ~"capabilities" := #{resources := _}}, Result),
    ?assertNot(is_map_key(~"instructions", maps:get(~"serverInfo", Result))).

%% What an agent reads as it connects, often all it reads: each name there is a tool, and
%% the tools that answer a question of its own are there.
instructions_name_the_tools(_Config) ->
    {ok, #{instructions := Text}, _, State} = arizona_dev_mcp:init(#{}),
    {match, Spans} = re:run(Text, ~"`([^`]+)`", [global, {capture, all_but_first, binary}]),
    Named = lists:usort(lists:append(Spans)),
    ?assertEqual([], Named -- [Name || #{name := Name} <- arizona_dev_mcp:tools(State)]),
    ?assertEqual(
        [],
        [
            ~"reload",
            ~"reloader_status",
            ~"check_pages",
            ~"render_route",
            ~"send_event",
            ~"explain_template",
            ~"view_state",
            ~"trace_view",
            ~"get_logs"
        ] -- Named
    ).

%% The dev route bounds concurrent sessions (M2) so a client cannot pin unbounded
%% memory by looping `initialize`, and keeps session mode on; an explicit
%% override wins.
route_bounds_sessions(_Config) ->
    ?assertMatch(
        {mcp, ~"/mcp", arizona_dev_mcp, #{
            sessions := true, max_sessions := 32, allow_remote_access := false
        }},
        arizona_dev_mcp:route(~"/mcp")
    ),
    {mcp, _, _, Opts} = arizona_dev_mcp:route(~"/mcp", #{max_sessions => 4}),
    ?assertEqual(4, maps:get(max_sessions, Opts)).

%% --------------------------------------------------------------------
%% list_routes
%% --------------------------------------------------------------------

list_routes_lists_mcp_route(_Config) ->
    {reply, Text, _} = call(~"list_routes", #{}),
    ?assertMatch({_, _}, binary:match(Text, ~"arizona_dev_mcp")),
    ?assertMatch({_, _}, binary:match(Text, ~"/mcp")).

list_routes_formats_shapes(_Config) ->
    {reply, Text, _} = call(~"list_routes", #{}),
    %% A 4-tuple (live), and the two 3-tuple shapes (ws, asset).
    ?assertMatch({_, _}, binary:match(Text, ~"live")),
    ?assertMatch({_, _}, binary:match(Text, ~"ws")),
    ?assertMatch({_, _}, binary:match(Text, ~"asset")).

%% A listener the host started itself, not through the `server` env, is listed
%% under its own name beside the application's.
list_routes_names_each_listener(_Config) ->
    ok = arizona_server_registry:listener_up(arizona_fake_server, host_http, [
        {live, ~"/host", host_page, #{}}
    ]),
    {reply, Text, _} = call(~"list_routes", #{}),
    ?assertMatch({_, _}, binary:match(Text, ~"arizona_http:\n  ")),
    ?assertMatch({_, _}, binary:match(Text, ~"\nhost_http:\n  live /host -> host_page")).

list_routes_listener_without_routes(_Config) ->
    ok = arizona_server_registry:listener_down(arizona_http),
    ok = arizona_server_registry:listener_up(arizona_fake_server, host_http, []),
    ?assertMatch({reply, ~"host_http: (no routes)", _}, call(~"list_routes", #{})).

%% A listener reports its adapter's own route shapes beside core's, and their
%% second element need not be a path: each is listed as the term it is, on one
%% line however long it is.
list_routes_prints_adapter_route_shape(_Config) ->
    Long = #{codecs => [very_long_codec_module_name_one, very_long_codec_module_name_two]},
    ok = arizona_server_registry:listener_up(arizona_fake_server, host_http, [
        {grpc, [chat_service], #{health => true}},
        {grpc, [chat_service], handler, Long},
        {live, ~"/host", host_page, #{}}
    ]),
    {reply, Text, _} = call(~"list_routes", #{}),
    Expected = iolist_to_binary([
        ~"\nhost_http:",
        ~"\n  {grpc,[chat_service],#{health => true}}",
        ~"\n  ",
        io_lib:format("~0tp", [{grpc, [chat_service], handler, Long}]),
        ~"\n  live /host"
    ]),
    ?assertMatch({_, _}, binary:match(Text, Expected)).

list_routes_none_running(_Config) ->
    ok = arizona_server_registry:listener_down(arizona_http),
    ?assertMatch({reply, ~"(no listeners running)", _}, call(~"list_routes", #{})).

%% --------------------------------------------------------------------
%% describe_component
%% --------------------------------------------------------------------

describe_component_stateful(_Config) ->
    {reply, Text, _} = call(~"describe_component", #{~"module" => ~"arizona_counter"}),
    ?assertMatch({_, _}, binary:match(Text, ~"stateful")),
    ?assertMatch({_, _}, binary:match(Text, ~"mount/1")),
    ?assertMatch({_, _}, binary:match(Text, ~"render/1")).

describe_component_stateless(_Config) ->
    {reply, Text, _} = call(~"describe_component", #{~"module" => ~"arizona_layout"}),
    ?assertMatch({_, _}, binary:match(Text, ~"stateless")),
    ?assertMatch({_, _}, binary:match(Text, ~"render/1")),
    ?assertEqual(nomatch, binary:match(Text, ~"mount")).

describe_component_other(_Config) ->
    %% arizona_pubsub is a plain module (no mount/1 or render/1).
    {reply, Text, _} = call(~"describe_component", #{~"module" => ~"arizona_pubsub"}),
    ?assertMatch({_, _}, binary:match(Text, ~"other")).

describe_component_not_loaded(_Config) ->
    Args = #{~"module" => ~"arizona_no_such_module_xyzzy"},
    ?assertMatch({error, Bin, _} when is_binary(Bin), call(~"describe_component", Args)).

%% A module on disk that nothing has mentioned yet has no atom in the node, so its
%% name alone cannot tell it from a typo.
describe_component_unseen_module(Config) ->
    Dir = tmp_dir(?FUNCTION_NAME, Config),
    Name = unseen_name(~"arizona_dev_mcp_unseen"),
    ok = compile_elsewhere(Name, Dir),
    true = code:add_pathz(Dir),
    try
        {reply, Text, _} = call(~"describe_component", #{~"module" => Name}),
        ?assertMatch({_, _}, binary:match(Text, ~"value/0"))
    after
        true = code:del_path(Dir)
    end.

%% Only a module that is there may add an atom: an agent's typos must not.
unknown_module_mints_no_atom(_Config) ->
    Name = unseen_name(~"arizona_dev_mcp_missing"),
    {error, Message, _} = call(~"describe_component", #{~"module" => Name}),
    ?assertMatch({_, _}, binary:match(Message, ~"unknown module")),
    ?assertError(badarg, binary_to_existing_atom(Name)).

describe_component_non_ascii_docs(_Config) ->
    %% describe_component renders the moduledoc through `~ts`, so its codepoints
    %% pass through fmt/2. Emitted as latin1 they become bare high bytes and the
    %% reply fails to encode -- the widest blast radius of the bug, since it
    %% needs only a module documented in a language with accents. (`get_docs`
    %% returns the doc binary verbatim and was never affected.)
    Args = #{~"module" => ~"arizona_accented_docs"},
    {reply, Text, _} = call(~"describe_component", Args),
    ?assertMatch({_, _}, binary:match(Text, ~"Relatório")),
    ?assertMatch(<<_/binary>>, encode_json(Text)).

%% --------------------------------------------------------------------
%% get_docs
%% --------------------------------------------------------------------

get_module_docs(_Config) ->
    %% arizona_mcp has a substantial moduledoc mentioning MCP.
    {reply, Text, _} = call(~"get_docs", #{~"module" => ~"arizona_mcp"}),
    ?assertMatch({_, _}, binary:match(Text, ~"MCP")).

get_function_docs(_Config) ->
    Args = #{~"module" => ~"arizona_mcp", ~"function" => ~"progress"},
    ?assertMatch({reply, Bin, _} when is_binary(Bin) andalso Bin =/= <<>>, call(~"get_docs", Args)).

get_docs_unknown_function(_Config) ->
    %% A function name that isn't a known atom reports no docs, in-band.
    Args = #{~"module" => ~"arizona_mcp", ~"function" => ~"zzz_no_such_fn_zzz"},
    ?assertMatch({reply, ~"(no documentation for that function)", _}, call(~"get_docs", Args)).

%% --------------------------------------------------------------------
%% get_source_location
%% --------------------------------------------------------------------

get_source_location_module(_Config) ->
    {reply, Text, _} = call(~"get_source_location", #{~"module" => ~"arizona_counter"}),
    ?assertMatch({_, _}, binary:match(Text, ~"arizona_counter.erl")).

get_source_location_function(_Config) ->
    %% arizona_mcp has a doc chunk, so the function's line is resolved.
    Args = #{~"module" => ~"arizona_mcp", ~"function" => ~"progress"},
    {reply, Text, _} = call(~"get_source_location", Args),
    ?assertMatch({_, _}, binary:match(Text, ~"arizona_mcp.erl")),
    ?assertMatch({_, _}, binary:match(Text, ~"line")).

get_source_location_no_line_info(_Config) ->
    %% A known atom that isn't a function of the module: source file, no line.
    Args = #{~"module" => ~"arizona_counter", ~"function" => ~"start_link"},
    {reply, Text, _} = call(~"get_source_location", Args),
    ?assertMatch({_, _}, binary:match(Text, ~"arizona_counter.erl")),
    ?assertMatch({_, _}, binary:match(Text, ~"no line info")).

get_source_location_unknown_function(_Config) ->
    %% A function name that isn't a known atom still returns the source file.
    Args = #{~"module" => ~"arizona_counter", ~"function" => ~"zzz_no_such_fn_zzz"},
    {reply, Text, _} = call(~"get_source_location", Args),
    ?assertMatch({_, _}, binary:match(Text, ~"arizona_counter.erl")),
    ?assertMatch({_, _}, binary:match(Text, ~"no such function")).

%% --------------------------------------------------------------------
%% reloader_status / app_info
%% --------------------------------------------------------------------

reloader_status_ok(_Config) ->
    ok = arizona_reloader:clear_error(),
    {reply, Text, _} = call(~"reloader_status", #{}),
    ?assertMatch({_, _}, binary:match(Text, ~"ok")),
    %% The ok leg vouches for both signals: no compile error AND no drift.
    ?assertMatch({_, _}, binary:match(Text, ~"no stale modules")).

%% A node serving stale code (loaded code differs from the beam on disk -- e.g.
%% a rebuild outside the watcher's eye) must be reported, not read "ok"; an
%% agent asking the dev node otherwise debugs against code that isn't running.
reloader_status_reports_stale_modules(Config) ->
    ok = arizona_reloader:clear_error(),
    Dir = tmp_dir(reloader_status_reports_stale_modules, Config),
    Mod = az_dev_mcp_stale,
    try
        {Mod, Beam} = compile_and_load(Mod, versioned_src(Mod, 1), Dir),
        %% Rewrite the beam on disk to a different version WITHOUT reloading.
        Bin2 = compile_only(Mod, versioned_src(Mod, 2), Dir),
        ok = file:write_file(Beam, Bin2),
        {reply, Text, _} = call(~"reloader_status", #{}),
        ?assertMatch({_, _}, binary:match(Text, ~"stale")),
        ?assertMatch({_, _}, binary:match(Text, ~"az_dev_mcp_stale")),
        %% Re-sync loaded code to disk so later tests see no drift.
        {module, Mod} = code:load_binary(Mod, Beam, Bin2),
        {reply, OkText, _} = call(~"reloader_status", #{}),
        ?assertMatch({_, _}, binary:match(OkText, ~"no stale modules"))
    after
        _ = file:del_dir_r(Dir)
    end.

%% CT does not run under `rebar3 shell`, so the forced sync reports the
%% source-recompilation gap (no rebar_agent) while confirming loaded code is
%% already in sync with the beams on disk.
reload_ok_reports_no_agent(_Config) ->
    {reply, Text, _} = call(~"reload", #{}),
    ?assertMatch({_, _}, binary:match(Text, ~"ok")),
    ?assertMatch({_, _}, binary:match(Text, ~"no rebar_agent")).

%% The thing an agent wants after reloader_status reports drift: force the
%% loaded code back in sync with the beams on disk, and say what was reloaded.
reload_syncs_stale_module(Config) ->
    Dir = tmp_dir(reload_syncs_stale_module, Config),
    Mod = az_dev_mcp_reload,
    try
        {Mod, Beam} = compile_and_load(Mod, versioned_src(Mod, 1), Dir),
        ?assertEqual(1, Mod:value()),
        Bin2 = compile_only(Mod, versioned_src(Mod, 2), Dir),
        ok = file:write_file(Beam, Bin2),
        {reply, Text, _} = call(~"reload", #{}),
        ?assertMatch({_, _}, binary:match(Text, ~"reloaded")),
        ?assertMatch({_, _}, binary:match(Text, ~"az_dev_mcp_reload")),
        %% The disk version is now the running code.
        ?assertEqual(2, Mod:value()),
        %% And the status tool agrees the drift is gone.
        {reply, StatusText, _} = call(~"reloader_status", #{}),
        ?assertMatch({_, _}, binary:match(StatusText, ~"no stale modules"))
    after
        _ = file:del_dir_r(Dir)
    end.

%% The tool an agent reaches for when a live view crashed: it has no terminal,
%% so this is the only path to the report that names the module and line.
get_logs_returns_captured_output(_Config) ->
    ok = arizona_dev_log:install(),
    Token = ~"devmcp-logs-token-end",
    Self = self(),
    %% From an unmarked process: handle_tool/4 marks its caller, and a marked
    %% writer is excluded by design.
    _Pid = spawn(fun() ->
        logger:error("boom ~ts", [Token]),
        Self ! logged
    end),
    receive
        logged -> ok
    after 5000 -> ct:fail(never_logged)
    end,
    {reply, Text, _} = call(~"get_logs", #{~"grep" => Token}),
    ?assertMatch({_, _}, binary:match(Text, Token)).

%% The crash an agent is asked about often came before it connected. A listener with the
%% dev route is what decides, so nothing is kept for an app without one.
logs_are_kept_from_the_listener_on(_Config) ->
    ok = arizona_dev_log:uninstall(),
    ok = arizona_server_registry:listener_down(arizona_http),
    ok = arizona_server_registry:listener_up(
        arizona_fake_server, host_http, [{live, ~"/", arizona_page, #{}}]
    ),
    ?assertNot(lists:member(arizona_dev_log, logger:get_handler_ids())),
    ok = arizona_server_registry:listener_up(
        arizona_fake_server, arizona_http, [arizona_dev_mcp:route(~"/mcp")]
    ),
    ?assert(lists:member(arizona_dev_log, logger:get_handler_ids())),
    %% A host's listener stays up while Arizona restarts, and logs go on being kept.
    ok = application:stop(arizona),
    ?assertNot(lists:member(arizona_dev_log, logger:get_handler_ids())),
    ok = application:start(arizona),
    ?assert(lists:member(arizona_dev_log, logger:get_handler_ids())).

get_logs_rejects_unknown_level(_Config) ->
    %% Agent input, so it answers in-band and names the accepted set rather than
    %% crashing the dispatch.
    {error, Message, _} = call(~"get_logs", #{~"level" => ~"loud"}),
    ?assertMatch({_, _}, binary:match(Message, ~"unknown level")),
    ?assertMatch({_, _}, binary:match(Message, ~"emergency")).

get_logs_rejects_non_integer_tail(_Config) ->
    %% A silently-ignored bad argument is worse than a rejected one: the agent
    %% would get the default 50 entries and no signal that its `tail` was
    %% dropped. JSON has no integer/string distinction agents reliably honour.
    {error, Message, _} = call(~"get_logs", #{~"tail" => ~"50"}),
    ?assertMatch({_, _}, binary:match(Message, ~"positive integer")).

get_logs_rejects_non_string_grep(_Config) ->
    {error, Message, _} = call(~"get_logs", #{~"grep" => 7}),
    ?assertMatch({_, _}, binary:match(Message, ~"must be a string")).

get_logs_rejects_invalid_grep(_Config) ->
    {error, Message, _} = call(~"get_logs", #{~"grep" => ~"[oops"}),
    ?assertMatch({_, _}, binary:match(Message, ~"invalid grep pattern")).

get_logs_reports_no_matches(_Config) ->
    %% An empty reply would read as a broken tool; say it in words instead. The
    %% cursor still rides along so a polling loop keeps advancing.
    {reply, Text, _} = call(~"get_logs", #{~"grep" => ~"zzz-no-such-entry-zzz"}),
    ?assertMatch({0, _}, binary:match(Text, ~"(no matching log entries)")),
    ?assertMatch({_, _}, binary:match(Text, ~"[cursor: ")).

get_logs_emits_a_cursor_naming_its_argument(_Config) ->
    %% The reply is the only place an agent can discover the cursor exists, so it
    %% has to name the argument that consumes it.
    {reply, Text, _} = call(~"get_logs", #{}),
    ?assertMatch({_, _}, binary:match(Text, ~"[cursor: ")),
    ?assertMatch({_, _}, binary:match(Text, ~"since")).

get_logs_rejects_negative_since(_Config) ->
    {error, Message, _} = call(~"get_logs", #{~"since" => -1}),
    ?assertMatch({_, _}, binary:match(Message, ~"non-negative integer")).

%% The question an agent cannot otherwise ask: what does this view believe right
%% now. Diagnosing a slot that renders once and never updates means comparing the
%% binding against what was rendered, and without this the binding is unreachable.
view_state_lists_live_views(_Config) ->
    with_live_view(fun(_Pid) ->
        {reply, Text, _} = call(~"view_state", #{}),
        ?assertMatch({_, _}, binary:match(Text, ~"page")),
        ?assertMatch({_, _}, binary:match(Text, ~"arizona_page")),
        %% Embedded children are listed too, since they are addressable ids.
        ?assertMatch({_, _}, binary:match(Text, ~"counter"))
    end).

view_state_returns_root_bindings(_Config) ->
    with_live_view(fun(_Pid) ->
        {reply, Text, _} = call(~"view_state", #{~"view_id" => ~"page"}),
        ?assertMatch({_, _}, binary:match(Text, ~"arizona_page")),
        ?assertMatch({_, _}, binary:match(Text, ~"title"))
    end).

view_state_returns_child_bindings(_Config) ->
    %% A child stateful view is an entry in the root's `views` map, not its own
    %% process, so it is reachable only by decoding the root's state.
    with_live_view(fun(_Pid) ->
        {reply, Text, _} = call(~"view_state", #{~"view_id" => ~"counter"}),
        ?assertMatch({_, _}, binary:match(Text, ~"arizona_counter")),
        ?assertMatch({_, _}, binary:match(Text, ~"count"))
    end).

view_state_reports_unknown_id(_Config) ->
    %% Names the call that lists the ids, so a wrong guess is one step from right.
    {error, Message, _} = call(~"view_state", #{~"view_id" => ~"no-such-view"}),
    ?assertMatch({_, _}, binary:match(Message, ~"no live view")),
    ?assertMatch({_, _}, binary:match(Message, ~"list them")).

view_state_rejects_non_string_id(_Config) ->
    {error, Message, _} = call(~"view_state", #{~"view_id" => 7}),
    ?assertMatch({_, _}, binary:match(Message, ~"must be a string")).

view_state_names_the_process(_Config) ->
    with_live_view(fun(Pid) ->
        {reply, Text, _} = call(~"view_state", #{}),
        ?assertMatch({_, _}, binary:match(Text, pid_text(Pid)))
    end).

%% Two tabs on one page hold the same view id in two processes. Answering with
%% either would show one tab's state as if it were the only one.
view_state_same_id_in_two_processes(_Config) ->
    with_live_view(fun(Pid1) ->
        with_live_view(fun(Pid2) ->
            %% A root and a child alike: both ids are in both processes.
            [
                begin
                    {error, Message, _} = call(~"view_state", #{~"view_id" => ViewId}),
                    ?assertMatch({_, _}, binary:match(Message, pid_text(Pid1))),
                    ?assertMatch({_, _}, binary:match(Message, pid_text(Pid2))),
                    ?assertMatch({_, _}, binary:match(Message, ~"\"pid\""))
                end
             || ViewId <- [~"page", ~"counter"]
            ]
        end)
    end).

view_state_reads_by_pid(_Config) ->
    with_live_view(#{title => ~"First tab"}, fun(Pid1) ->
        with_live_view(#{title => ~"Second tab"}, fun(Pid2) ->
            [
                begin
                    Args = #{~"view_id" => ~"page", ~"pid" => pid_text(Pid)},
                    {reply, Text, _} = call(~"view_state", Args),
                    ?assertMatch({_, _}, binary:match(Text, Title)),
                    ?assertMatch({_, _}, binary:match(Text, pid_text(Pid)))
                end
             || {Pid, Title} <:- [{Pid1, ~"First tab"}, {Pid2, ~"Second tab"}]
            ]
        end)
    end).

view_state_rejects_unknown_pid(_Config) ->
    with_live_view(fun(_Pid) ->
        %% A process that holds no view, and text that names no process.
        [
            begin
                Args = #{~"view_id" => ~"page", ~"pid" => PidText},
                {error, Message, _} = call(~"view_state", Args),
                ?assertMatch({_, _}, binary:match(Message, PidText)),
                ?assertMatch({_, _}, binary:match(Message, ~"list them"))
            end
         || PidText <- [pid_text(self()), ~"nonsense"]
        ]
    end).

%% A view stuck in a callback is the one an agent looks for, so a reply that could
%% not ask it says so instead of passing for complete. Read side by side, since each
%% waits for the call's timeout.
view_state_names_a_busy_process(_Config) ->
    with_live_view(#{title => ~"Free tab"}, fun(Free) ->
        with_live_view(fun(Busy) ->
            ok = sys:suspend(Busy),
            Page = #{~"view_id" => ~"page"},
            Answers = call_all([
                #{}, Page, Page#{~"pid" => pid_text(Busy)}, Page#{~"key" => ~"none"}
            ]),
            [{reply, Listing, _}, {reply, View, _}, {error, ByPid, _}, {error, NoKey, _}] = Answers,
            [
                ?assertMatch({_, _}, binary:match(Text, <<"did not answer: ", Pid/binary>>))
             || Pid <- [pid_text(Busy)], Text <- [Listing, View, ByPid, NoKey]
            ],
            ?assertMatch({_, _}, binary:match(View, ~"Free tab")),
            %% Which one had no such key: the busy one may have it.
            ?assertMatch({_, _}, binary:match(NoKey, <<"in process ", (pid_text(Free))/binary>>)),
            %% Only the process asked for is waited for.
            FreeArgs = Page#{~"pid" => pid_text(Free)},
            {reply, Alone, _} = call(~"view_state", FreeArgs),
            ?assertEqual(nomatch, binary:match(Alone, ~"did not answer")),
            ok = sys:resume(Busy)
        end)
    end).

%% Each busy page takes the call's whole timeout, so asked one after the other a few would
%% outlast the request. Both hold the question at the same time here, which the second
%% would not before the first has answered.
view_state_asks_busy_processes_at_once(_Config) ->
    with_live_view(fun(Pid1) ->
        with_live_view(fun(Pid2) ->
            Pids = [Pid1, Pid2],
            [ok = sys:suspend(Pid) || Pid <- Pids],
            {Asker, Ref} = spawn_monitor(fun() -> exit({done, call(~"view_state", #{})}) end),
            ok = wait_until(fun() -> lists:all(fun is_asked/1, Pids) end),
            [ok = sys:resume(Pid) || Pid <- Pids],
            receive
                {'DOWN', Ref, process, Asker, Reason} ->
                    {done, {reply, Text, _}} = Reason,
                    ?assertEqual(nomatch, binary:match(Text, ~"did not answer")),
                    [?assertMatch({_, _}, binary:match(Text, pid_text(Pid))) || Pid <- Pids]
            after 30_000 -> ct:fail(no_answer)
            end
        end)
    end).

is_asked(Pid) ->
    {messages, Messages} = erlang:process_info(Pid, messages),
    [] =/= [Message || {'$gen_call', _, view_state} = Message <- Messages].

%% The testcase's timetrap bounds it.
wait_until(Fun) ->
    case Fun() of
        true ->
            ok;
        false ->
            erlang:yield(),
            wait_until(Fun)
    end.

%% The reply is the only place an agent can learn that a key can be read alone.
view_state_names_the_keys(_Config) ->
    with_live_view(#{title => binary:copy(~"x", 10_000)}, fun(_Pid) ->
        {reply, Text, _} = call(~"view_state", #{~"view_id" => ~"page"}),
        %% The value is cut, so the keys must be named apart from it.
        ?assert(byte_size(Text) < 10_000),
        {Start, _} = binary:match(Text, ~"[keys: "),
        <<_:Start/binary, Keys/binary>> = Text,
        ?assertMatch({_, _}, binary:match(Keys, ~"title")),
        ?assertMatch({_, _}, binary:match(Keys, ~"\"key\""))
    end).

view_state_bounds_the_keys(_Config) ->
    Many = maps:from_keys([integer_to_binary(N) || N <- lists:seq(1, 10_000)], ~"v"),
    with_live_view(arizona_many_keys, Many, fun(_Pid) ->
        {reply, Text, _} = call(~"view_state", #{~"view_id" => ~"many"}),
        ?assert(string:length(Text) < 10_000),
        Args = #{~"view_id" => ~"many", ~"key" => ~"none"},
        ?assert(string:length(error_message(call(~"view_state", Args))) < 10_000)
    end).

view_state_lists_an_id_that_is_no_text(_Config) ->
    with_live_view(arizona_many_keys, #{id => 7}, fun(_Pid) ->
        {reply, Text, _} = call(~"view_state", #{}),
        ?assertMatch({_, _}, binary:match(Text, ~"7 (arizona_many_keys)")),
        ?assertMatch({reply, _, _}, call(~"view_state", #{~"view_id" => ~"7"}))
    end).

%% Two ids of one page may read the same as text. They are in one process, so no
%% `pid` could tell them apart: the root is read.
view_state_same_text_in_one_process(_Config) ->
    with_live_view(arizona_many_keys, #{id => twin, child => ~"twin"}, fun(_Pid) ->
        {reply, Text, _} = call(~"view_state", #{~"view_id" => ~"twin"}),
        ?assertMatch({_, _}, binary:match(Text, ~"arizona_many_keys"))
    end).

view_state_reads_one_key(_Config) ->
    Long = binary:copy(~"x", 10_000),
    with_live_view(#{title => Long}, fun(_Pid) ->
        {reply, Text, _} = call(~"view_state", #{~"view_id" => ~"page", ~"key" => ~"title"}),
        %% Whole, where the listing of every binding cuts it.
        ?assertMatch({_, _}, binary:match(Text, Long)),
        ?assertEqual(nomatch, binary:match(Text, ~"connected")),
        %% A child view's binding is read the same way.
        {reply, Child, _} = call(~"view_state", #{~"view_id" => ~"counter", ~"key" => ~"count"}),
        ?assertMatch({_, _}, binary:match(Child, ~"count"))
    end).

%% A binding key may be a binary: it is listed as a term and read by that text.
view_state_reads_a_key_as_listed(_Config) ->
    with_live_view(arizona_crashable, #{status => ~"fine"}, fun(_Pid) ->
        {reply, Text, _} = call(~"view_state", #{~"view_id" => ~"crashable"}),
        [_, Keys] = binary:split(Text, ~"[keys: "),
        Key = ~"<<\"locale\">>",
        ?assertMatch({_, _}, binary:match(Keys, Key)),
        Args = #{~"view_id" => ~"crashable", ~"key" => Key},
        {reply, Alone, _} = call(~"view_state", Args),
        ?assertMatch({_, _}, binary:match(Alone, ~"none")),
        ?assertEqual(nomatch, binary:match(Alone, ~"fine"))
    end).

view_state_reports_unknown_key(_Config) ->
    with_live_view(fun(_Pid) ->
        %% A name no atom has, so the lookup cannot mint one either.
        Key = unseen_name(~"no_such_key"),
        {error, Message, _} = call(~"view_state", #{~"view_id" => ~"page", ~"key" => Key}),
        ?assertMatch({_, _}, binary:match(Message, Key)),
        ?assertMatch({_, _}, binary:match(Message, ~"title")),
        ?assertError(badarg, binary_to_existing_atom(Key))
    end).

view_state_pid_and_key_need_a_view_id(_Config) ->
    ?assertEqual(
        ~"pid needs a view_id",
        error_message(call(~"view_state", #{~"pid" => pid_text(self())}))
    ),
    ?assertEqual(
        ~"key needs a view_id",
        error_message(call(~"view_state", #{~"key" => ~"title"}))
    ).

view_state_rejects_non_string_pid_and_key(_Config) ->
    [
        ?assertEqual(
            <<Arg/binary, " must be a string, got: 7">>,
            error_message(call(~"view_state", #{~"view_id" => ~"page", Arg => 7}))
        )
     || Arg <- [~"pid", ~"key"]
    ].

app_info_reports_version(_Config) ->
    {reply, Text, _} = call(~"app_info", #{}),
    ?assertMatch({_, _}, binary:match(Text, ~"arizona")),
    ?assertMatch({_, _}, binary:match(Text, ~"OTP")).

%% --------------------------------------------------------------------
%% eval
%% --------------------------------------------------------------------

eval_returns_value(_Config) ->
    ?assertMatch({reply, ~"3", _}, call(~"eval", #{~"code" => ~"1 + 2."})).

eval_appends_dot(_Config) ->
    %% Code without a trailing dot still evaluates.
    ?assertMatch({reply, ~"3", _}, call(~"eval", #{~"code" => ~"1 + 2"})).

eval_bindings_persist(_Config) ->
    {reply, _, State1} = call(~"eval", #{~"code" => ~"X = 41."}, state()),
    ?assertMatch({reply, ~"42", _}, call(~"eval", #{~"code" => ~"X + 1."}, State1)).

eval_error_is_in_band(_Config) ->
    ?assertMatch({error, Bin, _} when is_binary(Bin), call(~"eval", #{~"code" => ~"1 +."})).

%% A crash in a function the code calls: the frames name its file and line.
eval_failure_names_the_line(_Config) ->
    Code = ~"arizona_crashable:mount(#{crash_on_mount => true}).",
    {error, Message, _} = call(~"eval", #{~"code" => Code}),
    ?assertMatch({_, _}, binary:match(Message, ~"error: crash_on_mount")),
    ?assertMatch({match, _}, re:run(Message, ~"arizona_crashable\\.erl:[0-9]+")),
    %% What does not parse never ran, so it has no stack to show.
    {error, Parse, _} = call(~"eval", #{~"code" => ~"1 +."}),
    ?assertEqual(nomatch, binary:match(Parse, ~"arizona_dev_mcp")).

eval_result_is_utf8(_Config) ->
    %% A correctly-encoded binary comes back as valid UTF-8. Emitted as latin1 it
    %% would be the lone byte 0xE1, which `json:encode/1` rejects on the response
    %% path -- closing the connection instead of replying.
    Code = ~"unicode:characters_to_binary([225]).",
    ?assertMatch({reply, ~"<<\"á\"/utf8>>", _}, call(~"eval", #{~"code" => Code})).

eval_result_utf8_over_crash_band(_Config) ->
    %% `~tp` renders a codepoint as a string character when it is =< 255
    %% (`io:printable_range()` defaults to latin1), so 128..255 is the whole band
    %% that used to emit a bare high byte. Every one of them must survive the
    %% encoder that the response path runs the result through.
    lists:foreach(
        fun(Codepoint) ->
            ListCode = <<"[", (integer_to_binary(Codepoint))/binary, "].">>,
            BinCode = <<"<<", (integer_to_binary(Codepoint))/binary, ">>.">>,
            {reply, ListText, _} = call(~"eval", #{~"code" => ListCode}),
            {reply, BinText, _} = call(~"eval", #{~"code" => BinCode}),
            ?assertMatch(<<_/binary>>, encode_json(ListText)),
            ?assertMatch(<<_/binary>>, encode_json(BinText))
        end,
        lists:seq(128, 255)
    ).

eval_source_is_decoded_as_utf8(_Config) ->
    %% The request body is UTF-8. Scanned as bytes, each non-ASCII character of a
    %% string literal is double-encoded: `byte_size(~"Diário")` answers 9, not 7.
    Code = ~"byte_size(~\"Diário\").",
    ?assertMatch({reply, ~"7", _}, call(~"eval", #{~"code" => Code})).

eval_source_roundtrips_non_ascii(_Config) ->
    %% End to end: a non-ASCII literal in, the same literal out.
    ?assertMatch({reply, ~"<<\"Diário\"/utf8>>", _}, call(~"eval", #{~"code" => ~"~\"Diário\"."})).

%% --------------------------------------------------------------------
%% render_component
%% --------------------------------------------------------------------

render_component_stateful(_Config) ->
    Args = #{~"module" => ~"arizona_counter", ~"bindings" => #{~"id" => ~"c1", ~"count" => 7}},
    {reply, Html, _} = call(~"render_component", Args),
    ?assertMatch({_, _}, binary:match(Html, ~"Count")).

render_component_stateless(_Config) ->
    Bindings = #{~"title" => ~"Hi", ~"inner_content" => ~"<p>Body</p>"},
    Args = #{~"module" => ~"arizona_layout", ~"bindings" => Bindings},
    {reply, Html, _} = call(~"render_component", Args),
    ?assertMatch({_, _}, binary:match(Html, ~"Body")).

render_component_other(_Config) ->
    Args = #{~"module" => ~"arizona_pubsub", ~"bindings" => #{}},
    ?assertMatch({error, Bin, _} when is_binary(Bin), call(~"render_component", Args)).

render_component_bad_bindings(_Config) ->
    %% A layout without inner_content fails to render; the try/catch makes it in-band.
    Args = #{~"module" => ~"arizona_layout", ~"bindings" => #{~"title" => ~"Hi"}},
    ?assertMatch({error, Bin, _} when is_binary(Bin), call(~"render_component", Args)).

%% The reason alone sends the agent searching: the frames name file and line.
render_component_failure_names_the_line(_Config) ->
    Args = #{~"module" => ~"arizona_crashable", ~"bindings" => #{~"crash_on_mount" => true}},
    {error, Message, _} = call(~"render_component", Args),
    ?assertMatch({_, _}, binary:match(Message, ~"render failed: error: crash_on_mount")),
    ?assertMatch({match, _}, re:run(Message, ~"arizona_crashable\\.erl:[0-9]+")).

%% A slot that fails outside its template's code has no frame there: only the
%% reason names the template line, and the missing key. A guard: the report must not
%% take the reason's place.
render_component_failure_names_the_template_line(_Config) ->
    Args = #{~"module" => ~"arizona_layout", ~"bindings" => #{~"title" => ~"Hi"}},
    {error, Message, _} = call(~"render_component", Args),
    ?assertMatch({match, _}, re:run(Message, ~"{arizona_layout,[0-9]+}")),
    ?assertMatch({_, _}, binary:match(Message, ~"inner_content")).

render_component_unknown_key(_Config) ->
    %% A binding key that isn't an existing atom is rejected in-band (no atom leak).
    Args = #{~"module" => ~"arizona_counter", ~"bindings" => #{~"no_such_binding_xyzzy" => 1}},
    ?assertMatch({error, Bin, _} when is_binary(Bin), call(~"render_component", Args)).

%% --------------------------------------------------------------------
%% argument validation
%% --------------------------------------------------------------------

%% An input schema is advice to the client, not a check the transport runs: a
%% call can omit a required argument. It answers in-band naming the argument,
%% rather than crashing into an opaque -32603.
missing_required_argument_is_in_band(_Config) ->
    Expected = [
        {~"describe_component", ~"missing required argument: module"},
        {~"get_docs", ~"missing required argument: module"},
        {~"get_source_location", ~"missing required argument: module"},
        {~"render_component", ~"missing required argument: module"},
        {~"eval", ~"missing required argument: code"}
    ],
    ?assertEqual(Expected, [{Tool, error_message(call(Tool, #{}))} || {Tool, _} <- Expected]).

mistyped_argument_is_in_band(_Config) ->
    Expected = [
        {~"describe_component", #{~"module" => 42}, ~"module must be a string, got: 42"},
        {
            ~"get_docs",
            #{~"module" => ~"lists", ~"function" => 42},
            ~"function must be a string, got: 42"
        },
        {
            ~"get_source_location",
            #{~"module" => ~"lists", ~"function" => 42},
            ~"function must be a string, got: 42"
        },
        {
            ~"render_component",
            #{~"module" => ~"arizona_counter", ~"bindings" => [1]},
            ~"bindings must be an object, got: [1]"
        },
        {~"eval", #{~"code" => 1}, ~"code must be a string, got: 1"}
    ],
    ?assertEqual(
        Expected,
        [{Tool, Args, error_message(call(Tool, Args))} || {Tool, Args, _} <- Expected]
    ).

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

error_message({error, Message, _State}) ->
    Message.

state() ->
    {ok, _Info, _Caps, State} = arizona_dev_mcp:init(#{}),
    State.

ctx() ->
    #{token => undefined, to => undefined}.

%% A live view exists only while something holds it: start_link/4 links it to the
%% calling process, so it dies with the test case and cannot leak into the next.
with_live_view(Fun) ->
    with_live_view(#{}, Fun).

with_live_view(Bindings, Fun) ->
    with_live_view(arizona_page, Bindings#{id => ~"page"}, Fun).

with_live_view(Handler, Bindings, Fun) ->
    {ok, Pid} = arizona_live:start_link(Handler, Bindings, self(), []),
    _ = arizona_live:mount_and_render(Pid),
    try
        Fun(Pid)
    after
        arizona_live:stop(Pid)
    end.

pid_text(Pid) ->
    list_to_binary(pid_to_list(Pid)).

%% --------------------------------------------------------------------
%% send_event
%% --------------------------------------------------------------------

send_event_changes_the_page(_Config) ->
    with_live_view(arizona_traced, #{}, fun(Page) ->
        {reply, Text, _} = send_event(~"traced", ~"inc"),
        has(Text, [pid_text(Page), ~"set_title", ~"text"]),
        ?assertMatch(#{bindings := #{count := 1}}, arizona_live:view_state(Page)),
        %% What the reply names is on its way to the browser.
        ?assertMatch([{arizona_push, ~"traced", [_ | _], [_], _, _}], pushes())
    end).

send_event_reaches_a_child(_Config) ->
    with_live_view(arizona_traced, #{child => ~"kid"}, fun(Page) ->
        {reply, Text, _} = send_event(~"kid", ~"inc"),
        has(Text, [~"in view kid"]),
        ?assertMatch(
            #{bindings := #{count := 0}, views := #{~"kid" := #{bindings := #{count := 1}}}},
            arizona_live:view_state(Page)
        )
    end).

send_event_says_when_nothing_is_sent(_Config) ->
    with_live_view(arizona_traced, #{}, fun(_Page) ->
        {reply, Text, _} = send_event(~"traced", ~"reset"),
        has(Text, [~"itself sent nothing to the page", ~"?send"]),
        ?assertEqual([], pushes())
    end).

send_event_tells_a_crash(_Config) ->
    _ = unlinked_page(),
    {error, Boom, _} = send_event(~"traced", ~"boom"),
    has(Boom, [~"ended before it answered", ~"boom_in_a_slot", ~"arizona_traced.erl:"]),
    %% A reason that reads like the tool's own timeout.
    _ = unlinked_page(),
    {error, Timeout, _} = send_event(~"traced", ~"timeout_exit"),
    has(Timeout, [~"ended before it answered", ~"timeout"]).

send_event_tells_a_refusal(_Config) ->
    Page = unlinked_page(),
    {reply, Loud, _} = send_event(~"traced", ~"refused"),
    has(Loud, [~"an on_event hook halted it", ~"the handler didn't run", ~"reload"]),
    {reply, Quiet, _} = send_event(~"traced", ~"refused_quietly"),
    has(Quiet, [~"an on_event hook halted it"]),
    ok = arizona_live:stop(Page).

%% The handler ran, and the page's socket closes on what it can't write.
send_event_tells_what_can_not_be_sent(_Config) ->
    Page = unlinked_page(),
    {error, Text, _} = send_event(~"traced", ~"not_text"),
    has(Text, [~"handled the event", ~"can't be written as JSON", ~"UTF-8"]),
    {error, NoList, _} = send_event(~"traced", ~"no_list"),
    has(NoList, [~"can't be written as JSON"]),
    ok = arizona_live:stop(Page).

send_event_tells_a_page_that_ends_after_it(_Config) ->
    _ = unlinked_page(),
    {error, Text, _} = send_event(~"traced", ~"leave"),
    has(Text, [~"handled the event", ~"Then the page ended", ~"{shutdown,disconnect}"]).

send_event_waits_as_long_as_told(_Config) ->
    Page = unlinked_page(),
    {error, Text, _} = call(~"send_event", #{
        ~"view_id" => ~"traced", ~"event" => ~"wait", ~"timeout_ms" => 50
    }),
    has(Text, [~"no answer", ~"in 50 ms; the handler goes on"]),
    _ = Page ! go_on,
    ?assertMatch(#{bindings := #{count := 100}}, arizona_live:view_state(Page)),
    ok = arizona_live:stop(Page).

send_event_takes_an_id_as_the_page_spells_it(_Config) ->
    with_live_view(arizona_traced, #{child => ~"k\0d"}, fun(Page) ->
        {reply, _, _} = send_event(~"k\x{FFFD}d", ~"inc"),
        ?assertMatch(
            #{views := #{~"k\0d" := #{bindings := #{count := 1}}}}, arizona_live:view_state(Page)
        )
    end).

%% One whose end is not the testcase's, with a hook that refuses some events.
unlinked_page() ->
    {ok, Page} = arizona_live:start_link(arizona_traced, #{}, self(), []),
    true = erlang:unlink(Page),
    _ = arizona_live:navigate(Page, arizona_traced, #{}, [], [{arizona_traced, refuse}]),
    Page.

send_event_needs_a_view_that_is_there(_Config) ->
    {error, None, _} = send_event(~"traced", ~"inc"),
    has(None, [~"no live view", ~"traced"]),
    with_live_view(arizona_traced, #{}, fun(Page) ->
        with_live_view(arizona_traced, #{}, fun(Other) ->
            {error, Several, _} = send_event(~"traced", ~"inc"),
            has(Several, [pid_text(Page), pid_text(Other), ~"pass one as \"pid\""]),
            {reply, _, _} = call(~"send_event", #{
                ~"view_id" => ~"traced", ~"event" => ~"inc", ~"pid" => pid_text(Other)
            }),
            ?assertMatch(#{bindings := #{count := 0}}, arizona_live:view_state(Page)),
            ?assertMatch(#{bindings := #{count := 1}}, arizona_live:view_state(Other))
        end)
    end).

send_event_checks_its_arguments(_Config) ->
    {error, NoEvent, _} = call(~"send_event", #{~"view_id" => ~"traced"}),
    has(NoEvent, [~"missing required argument: event"]),
    {error, NoView, _} = call(~"send_event", #{~"event" => ~"inc"}),
    has(NoView, [~"missing required argument: view_id"]),
    {error, Payload, _} = call(~"send_event", #{
        ~"view_id" => ~"traced", ~"event" => ~"inc", ~"payload" => [1]
    }),
    has(Payload, [~"payload must be an object"]),
    {error, Timeout, _} = call(~"send_event", #{
        ~"view_id" => ~"traced", ~"event" => ~"inc", ~"timeout_ms" => 5_000_000_000
    }),
    has(Timeout, [~"timeout_ms can be at most 50000"]).

%% --------------------------------------------------------------------
%% explain_template
%% --------------------------------------------------------------------

explain_template_names_each_slot(_Config) ->
    {reply, Text, _} = explain(#{~"module" => ~"arizona_explained"}),
    has(Text, [
        ~"attribute class  reads kind",
        ~"reads count  = 0",
        ~"reads count, label, open  a template:",
        ~"reads items, suffix  each over a list of 2",
        ~"the component arizona_explained:badge",
        ~"reads text  = <<\"L\">>",
        ~"reads count  the live view kid (arizona_counter)",
        ~"?local note, the browser's",
        ~"rendered once (az-nodiff",
        ~"arizona_explained:30"
    ]),
    {reply, Closed, _} = explain(#{
        ~"module" => ~"arizona_explained", ~"bindings" => #{~"open" => false, ~"items" => []}
    }),
    has(Closed, [~"= <<\"closed\">>", ~"each over a list of 0"]).

%% A mark says that a change of the binding is not sent, and a slot without one sends it: the
%% live diff is asked about each template.
explain_template_marks_what_the_diff_does_not_send(_Config) ->
    Bindings = arizona_explained_cases:bindings(),
    lists:foreach(
        fun({Name, Render, Marked, {Key, Value}}) ->
            Text = arizona_dev_template:explain(view, Render, Bindings),
            ?assertEqual({Name, Marked}, {Name, marked(Text)}, Text),
            {_, Old, Views} = arizona_render:render(Render(Bindings), #{}),
            New = Render(Bindings#{Key := Value}),
            {Ops, _, _} = arizona_diff:diff(New, Old, Views, #{Key => Value}),
            ?assertEqual({Name, lists:member(Key, Marked)}, {Name, Ops =:= []})
        end,
        arizona_explained_cases:cases()
    ).

%% The bindings named by the marks.
marked(Text) ->
    lists:usort([
        binary_to_existing_atom(Key)
     || <<"  ! ", Mark/binary>> <- binary:split(Text, ~"\n", [global]),
        Key <- binary:split(lists:last(binary:split(Mark, ~"unseen: ")), ~", ", [global])
    ]).

explain_template_marks_the_page(_Config) ->
    {reply, Text, _} = explain(#{~"module" => ~"arizona_explained"}),
    [_, Frozen, Helper | _] = binary:split(
        Text, [~"arizona_explained:31", ~"arizona_explained:32"], [
            global
        ]
    ),
    has(Frozen, [~"! uses what it doesn't read", ~"count"]),
    has(Helper, [~"! uses what it doesn't read", ~"label"]),
    ?assertEqual([count, label], marked(Text)).

explain_template_of_a_component(_Config) ->
    {reply, Text, _} = explain(#{
        ~"module" => ~"arizona_explained_badge", ~"bindings" => #{~"text" => ~"T"}
    }),
    has(Text, [~"its page renders it again", ~"reads nothing  = <<\"T\">>"]),
    ?assertEqual([], marked(Text)).

explain_template_runs_the_first_item(_Config) ->
    Explain = fun(Render) ->
        arizona_dev_template:explain(view, Render, arizona_explained_cases:bindings())
    end,
    Sources = Explain(fun arizona_explained_cases:sources/1),
    has(Sources, [
        ~"each over a stream of 2", ~"<<\"s1\">>", ~"each over a map of 2", ~"m1", ~"reads a"
    ]),
    ?assertEqual(nomatch, binary:match(Sources, [~"s2", ~"m2"])).

explain_template_ends(_Config) ->
    Bindings = arizona_explained_cases:bindings(),
    Endless = arizona_dev_template:explain(
        view, fun arizona_explained_cases:endless/1, Bindings
    ),
    has(Endless, [~"..."]),
    {error, Greedy, _} = explain(#{
        ~"module" => ~"arizona_explained", ~"bindings" => #{~"fail" => ~"greedy"}
    }),
    has(Greedy, [~"took more than 30 seconds or 256 MB"]).

%% The time is no binding's doing, and the slot beside it is told as ever.
explain_template_tells_a_clock_apart(_Config) ->
    Text = arizona_dev_template:explain(
        view, fun arizona_explained_cases:clock/1, arizona_explained_cases:bindings()
    ),
    ?assertEqual(2, length(binary:matches(Text, ~"comes out different each time it runs"))),
    ?assertEqual([a], marked(Text)).

%% A layout is rendered once, so it has nothing to mark.
explain_template_of_a_layout(_Config) ->
    {reply, Text, _} = explain(#{
        ~"module" => ~"arizona_layout", ~"bindings" => #{~"title" => ~"T"}
    }),
    has(Text, [~"rendered once (az-nodiff, or a layout)"]),
    ?assertEqual(nomatch, binary:match(Text, [~"a component:", ~"! "])).

%% A large state is no fault of the template.
explain_template_bears_a_large_state(_Config) ->
    Rows = [#{id => N, text => ~"n", quantity => 1} || N <- lists:seq(1, 50_000)],
    with_live_view(arizona_explained, #{items => Rows}, fun(_Page) ->
        {reply, Text, _} = explain(#{~"view_id" => ~"explained"}),
        has(Text, [~"each over a list of 50000"])
    end).

explain_template_says_what_it_can_not_tell(_Config) ->
    Bindings = arizona_explained_cases:bindings(),
    Head = arizona_dev_template:explain(view, fun arizona_explained_cases:head/1, Bindings),
    has(Head, [~"reads a", ~"can't tell what uses n"]),
    NoAddress = arizona_dev_template:explain(
        view, fun arizona_explained_cases:no_address/1, Bindings
    ),
    has(NoAddress, [~"! it has no address, so a change stays unseen: a"]).

explain_template_of_a_live_view(_Config) ->
    ok = with_live_view(arizona_traced, #{}, fun(Page) ->
        {reply, _, _} = send_event(~"traced", ~"inc"),
        {reply, Text, _} = explain(#{~"view_id" => ~"traced"}),
        has(Text, [pid_text(Page), ~"reads count  = 1"])
    end),
    %% It is taken as its page holds it, which is connected; a module has no page.
    ok = with_live_view(arizona_explained, #{}, fun(_Page) ->
        {reply, Live, _} = explain(#{~"view_id" => ~"explained"}),
        ?assertEqual(nomatch, binary:match(Live, ~"offline"))
    end),
    {reply, Module, _} = explain(#{~"module" => ~"arizona_explained"}),
    has(Module, [~"offline"]),
    {error, Gone, _} = explain(#{~"view_id" => ~"traced"}),
    has(Gone, [~"no live view"]).

%% One slot that fails leaves the others readable.
explain_template_tells_a_failure(_Config) ->
    {reply, Text, _} = explain(#{
        ~"module" => ~"arizona_explained", ~"bindings" => #{~"fail" => true}
    }),
    has(Text, [~"failed: ", ~"no_such_binding", ~"reads count  = 0"]),
    {error, Render, _} = explain(#{~"module" => ~"arizona_wizard"}),
    has(Render, [~"render failed: ", ~"step"]).

explain_template_is_bounded(_Config) ->
    {reply, Text, _} = explain(#{
        ~"module" => ~"arizona_handmade", ~"bindings" => #{~"slots" => 1_000}
    }),
    has(Text, [~"more lines)"]),
    ?assert(length(binary:split(Text, ~"\n", [global])) < 210).

explain_template_checks_its_arguments(_Config) ->
    lists:foreach(
        fun({Args, Expected}) ->
            {error, Text, _} = explain(Args),
            has(Text, [Expected])
        end,
        [
            {#{}, ~"missing required argument: module"},
            {#{~"module" => ~"lists"}, ~"is not a renderable component"},
            {#{~"module" => ~"arizona_page", ~"view_id" => ~"page"}, ~"not both"},
            {#{~"view_id" => ~"page", ~"bindings" => #{}}, ~"bindings needs a module"},
            {#{~"view_id" => 1}, ~"view_id must be a string"},
            {#{~"pid" => ~"<0.1.0>"}, ~"pid needs a view_id"}
        ]
    ).

%% --------------------------------------------------------------------
%% render_route
%% --------------------------------------------------------------------

render_route_shows_the_page(_Config) ->
    serve([{live, ~"/u/:name", arizona_root_counter, #{bindings => #{count => 7}}}]),
    {reply, Text, _} = render_route(~"/u/ada?tab=1"),
    has(Text, [
        ~"GET /u/ada?tab=1",
        ~"live /u/:name -> arizona_root_counter, on host_http",
        ~"arizona_middleware:check_origin  went on",
        ~"answer: 200",
        ~"content-type: text/html",
        ~">7<"
    ]).

render_route_names_the_step_that_stopped_it(_Config) ->
    Go = fun(Req, Bindings) -> {cont, Req, Bindings} end,
    Gate = {arizona_members_auth, require_login},
    serve([{live, ~"/in", arizona_root_counter, #{middlewares => [Go, Gate, Go]}}]),
    {reply, Text, _} = render_route(~"/in"),
    has(Text, [
        ~"arizona_members_auth:require_login  halted",
        ~"answer: 302",
        ~"location: /login",
        ~"body: empty"
    ]),
    %% The one after it never ran, and the one before is named too.
    ?assertEqual(2, length(binary:matches(Text, ~"went on"))).

render_route_asks_as_the_given_visitor(_Config) ->
    Tell = fun(Req0, Bindings) ->
        {ok, User} = arizona_req:get_session(Req0, ~"user"),
        {[{~"theme", Theme}], _} = arizona_req:cookies(Req0),
        {#{~"x-extra" := ~"yes"}, _} = arizona_req:headers(Req0),
        {[{~"tab", Tab}], _} = arizona_req:params(Req0),
        Seen = iolist_to_binary([User, $/, Theme, $/, Tab]),
        {cont, Req0, Bindings#{count => Seen}}
    end,
    serve([
        {live, ~"/in", arizona_root_counter, #{
            middlewares => [{arizona_middleware, fetch_session}, Tell]
        }}
    ]),
    {reply, Text, _} = call(~"render_route", #{
        ~"path" => ~"/in?tab=two",
        ~"session" => #{~"user" => ~"ada"},
        ~"cookies" => #{~"theme" => ~"dark"},
        ~"headers" => #{~"X-Extra" => ~"yes"}
    }),
    has(Text, [~"answer: 200", ~">ada/dark/two<"]).

render_route_tells_a_crash(_Config) ->
    Boom = fun(_Req, _Bindings) -> error(boom_in_a_step) end,
    serve([
        {live, ~"/step", arizona_root_counter, #{middlewares => [Boom]}},
        {live, ~"/page", arizona_wizard, #{}}
    ]),
    {reply, Step, _} = render_route(~"/step"),
    has(Step, [~"  crashed", ~"answer: 500", ~"boom_in_a_step", ~"arizona_dev_mcp_SUITE.erl:"]),
    {reply, Page, _} = render_route(~"/page"),
    has(Page, [~"check_origin  went on", ~"answer: 500", ~"step", ~"arizona_wizard.erl:"]).

render_route_names_a_route_that_is_no_page(_Config) ->
    serve([
        {get, ~"/file", arizona_download_controller, #{}},
        {post, ~"/save", arizona_session_controller, #{}},
        {grpc, [chat_service], #{}}
    ]),
    {error, Get, _} = render_route(~"/file"),
    has(Get, [~"no page at /file", ~"controller route /file"]),
    {error, Post, _} = render_route(~"/save"),
    has(Post, [~"host_http has a route for POST only"]),
    {error, None, _} = render_route(~"/nowhere"),
    has(None, [~"no route matches"]).

render_route_redirects_as_declared(_Config) ->
    serve([{live, ~"/docs", arizona_root_counter, #{}}]),
    {reply, Text, _} = render_route(~"/docs/?a=1"),
    has(Text, [~"steps: none ran", ~"answer: 308", ~"location: /docs?a=1"]).

render_route_picks_a_listener(_Config) ->
    serve([{live, ~"/here", arizona_root_counter, #{}}]),
    Ask = fun(Listener) ->
        call(~"render_route", #{~"path" => ~"/here", ~"listener" => Listener})
    end,
    ?assertMatch({reply, _, _}, Ask(~"host_http")),
    ?assertMatch({error, <<"no page at", _/binary>>, _}, Ask(~"arizona_http")),
    {error, Unknown, _} = Ask(~"nope"),
    has(Unknown, [~"no listener nope", ~"host_http"]).

%% Without MCP sessions a tool runs in the process of the HTTP request, which a server uses
%% again. So the page's code runs in another.
render_route_leaves_nothing_behind(_Config) ->
    Join = fun(Bindings) ->
        ok = arizona_pubsub:subscribe(asked_page, self()),
        _ = self() ! left_over,
        Bindings
    end,
    serve([{live, ~"/p", arizona_root_counter, #{on_mount => [Join]}}]),
    %% The mark of the tool's own log lines stays, as of any tool.
    ok = arizona_dev_log:mark_self(),
    {dictionary, Before} = process_info(self(), dictionary),
    {{200, [], Text}, _} = arizona_request_scope:action(fun() ->
        {reply, Answer, _} = render_route(~"/p"),
        {{200, [], Answer}, arizona_test:request()}
    end),
    has(Text, [~"answer: 200"]),
    ?assertEqual([], arizona_pubsub:subscribers(asked_page)),
    ?assertEqual({dictionary, Before}, process_info(self(), dictionary)),
    ?assertEqual({messages, []}, process_info(self(), messages)).

%% The session given to it was put into the store for the one request, which may end early.
render_route_drops_the_session_it_stored(_Config) ->
    {ok, Store} = arizona_session_store_ets:start_link(),
    ok = application:set_env(arizona, session_store, arizona_session_store_ets),
    ok = application:set_env(arizona, secret_key, binary:copy(~"k", 32)),
    Tell = fun(Req, Bindings) ->
        {cont, Req, Bindings#{count => arizona_req:get_session(Req, ~"user", none)}}
    end,
    Die = fun(_Req, _Bindings) -> exit(self(), kill) end,
    Route = fun(Path, Step) ->
        {live, Path, arizona_root_counter, #{
            middlewares => [{arizona_middleware, fetch_session}, Step]
        }}
    end,
    Ask = fun(Path) ->
        call(~"render_route", #{~"path" => Path, ~"session" => #{~"user" => ~"ada"}})
    end,
    Emptied = fun() -> ets:info(arizona_session_store_ets, size) =:= 0 end,
    try
        serve([Route(~"/in", Tell), Route(~"/die", Die)]),
        {reply, Text, _} = Ask(~"/in"),
        has(Text, [~">ada<"]),
        ok = wait_until(Emptied),
        {error, _, _} = Ask(~"/die"),
        ok = wait_until(Emptied)
    after
        ok = application:unset_env(arizona, session_store),
        ok = application:unset_env(arizona, secret_key),
        ok = gen_server:stop(Store)
    end.

%% No store runs: what it answers is told, whatever class of error it is.
render_route_tells_a_store_that_is_gone(_Config) ->
    ok = application:set_env(arizona, session_store, arizona_gone_session_store),
    try
        serve([{live, ~"/in", arizona_root_counter, #{}}]),
        {error, Text, _} = call(~"render_route", #{
            ~"path" => ~"/in", ~"session" => #{~"user" => ~"ada"}
        }),
        has(Text, [~"noproc"])
    after
        ok = application:unset_env(arizona, session_store)
    end.

render_route_asks_over_the_given_scheme(_Config) ->
    Tell = fun(Req, Bindings) -> {cont, Req, Bindings#{count => arizona_req:scheme(Req)}} end,
    serve([{live, ~"/s", arizona_root_counter, #{middlewares => [Tell]}}]),
    {reply, Plain, _} = render_route(~"/s"),
    has(Plain, [~">http<"]),
    {reply, Secure, _} = call(~"render_route", #{~"path" => ~"/s", ~"scheme" => ~"https"}),
    has(Secure, [~">https<"]).

render_route_names_a_wrong_step(_Config) ->
    serve([
        {live, ~"/atom", arizona_root_counter, #{middlewares => [just_atom]}},
        {live, ~"/result", arizona_root_counter, #{middlewares => [fun(_, _) -> ok end]}}
    ]),
    {reply, Atom, _} = render_route(~"/atom"),
    has(Atom, [~"  just_atom  crashed", ~"answer: 500"]),
    {reply, Result, _} = render_route(~"/result"),
    has(Result, [~"returned neither cont nor halt", ~"answer: 500"]).

%% The listener's own rules hold: with a reload route a value that isn't UTF-8 is a crash.
%% What can't be shown as text is told, and a long page is cut.
render_route_shows_any_page_as_text(_Config) ->
    Bytes = #{bindings => #{count => <<255>>}},
    Header = fun(Req, Bindings) ->
        {cont, arizona_req:put_resp_header(Req, ~"x-odd", <<255>>), Bindings}
    end,
    Routes = [
        {live, ~"/bytes", arizona_root_counter, Bytes#{middlewares => [Header]}},
        %% Three bytes a character, so that the cut goes through one.
        {live, ~"/long", arizona_root_counter, #{
            bindings => #{count => binary:copy(~"€", 3_000_000)}
        }}
    ],
    serve(Routes),
    {reply, Unchecked, _} = render_route(~"/bytes"),
    has(Unchecked, [~"answer: 200", ~"x-odd: <<\"ÿ\">>", ~"bytes that are not UTF-8"]),
    ?assertEqual(nomatch, binary:match(Unchecked, ~"x-request-id")),
    {reply, Long, _} = render_route(~"/long"),
    has(Long, [~"more bytes)"]),
    ?assert(byte_size(Long) < 21_000),
    serve([{reload, ~"/reload", #{}} | Routes]),
    {reply, Checked, _} = render_route(~"/bytes"),
    has(Checked, [~"answer: 500", ~"UTF-8", ~"arizona_root_counter"]).

render_route_asks_the_first_listener_with_the_page(_Config) ->
    ok = arizona_server_registry:listener_down(arizona_http),
    Page = {live, ~"/here", arizona_root_counter, #{}},
    Up = fun(Name, Routes) ->
        ok = arizona_server_registry:listener_up(arizona_fake_server, Name, Routes)
    end,
    ok = Up(listener_a, [{get, ~"/here", arizona_download_controller, #{}}]),
    ok = Up(listener_b, [Page]),
    ok = Up(listener_c, [Page]),
    try
        {reply, Text, _} = render_route(~"/here"),
        has(Text, [~"on listener_b"])
    after
        [
            ok = arizona_server_registry:listener_down(Name)
         || Name <- [listener_a, listener_b, listener_c]
        ]
    end.

render_route_checks_its_arguments(_Config) ->
    lists:foreach(
        fun({Args, Expected}) ->
            {error, Text, _} = call(~"render_route", Args),
            has(Text, [Expected])
        end,
        [
            {#{}, ~"missing required argument: path"},
            {#{~"path" => ~"/mcp", ~"session" => 1}, ~"session must be an object"},
            {#{~"path" => ~"no-slash"}, ~"no page at"},
            {#{~"path" => ~"/here?a=1#part"}, ~"leave out the part from #"},
            {#{~"path" => ~"/", ~"scheme" => ~"ftp"}, ~"scheme must be http or https"},
            {#{~"path" => ~"/", ~"headers" => #{~"cookie" => ~"a=b"}}, ~"headers"},
            {#{~"path" => ~"/", ~"cookies" => #{~"a" => 1}}, ~"cookies"}
        ]
    ).

%% --------------------------------------------------------------------
%% check_pages
%% --------------------------------------------------------------------

check_pages_tells_what_is_wrong(_Config) ->
    Gate = {arizona_members_auth, require_login},
    Connects = #{bindings => #{crash_on_connect => true}},
    {reply, Text, _} = check([
        {live, ~"/fine", arizona_root_counter, #{}},
        {live, ~"/also-fine", arizona_about, #{}},
        {live, ~"/gated", arizona_root_counter, #{middlewares => [Gate]}},
        {live, ~"/broken", arizona_wizard, #{}},
        {live, ~"/broken-too", arizona_wizard, #{}},
        {live, ~"/connects", arizona_crashable, Connects},
        {live, ~"/stale", arizona_traced, #{}},
        {live, ~"/u/:id", arizona_root_counter, #{}},
        {live, ~"/files/*rest", arizona_root_counter, #{}},
        {post, ~"/save", arizona_session_controller, #{}},
        {grpc, [chat_service], #{}}
    ]),
    has(Text, [
        ~"7 pages asked, 3 failed\n",
        ~"\n/gated  302  arizona_root_counter  to /login  stopped by arizona_members_auth:require",
        %% One crash on two pages is told once.
        ~"\n500: /broken, /broken-too\n",
        ~"arizona_wizard.erl:",
        ~"\ncrashes as it connects: /connects\n",
        ~"arizona_crashable.erl:",
        ~"\n200: /fine, /also-fine, /stale\n",
        ~"arizona_traced:29  count  on /stale\n",
        ~"(give it in paths): /u/:id, /files/*rest\n"
    ]),
    ?assertEqual(1, length(binary:matches(Text, ~"\n500: "))),
    ?assertEqual(nomatch, binary:match(Text, [~"/save", ~"grpc", ~"want of time"])).

%% The page is mounted in a live process, so it fares there as with a browser.
check_pages_mounts_as_a_browser_does(_Config) ->
    Mode = fun(Mode) -> #{bindings => #{mode => Mode, test => self()}} end,
    {reply, Text, _} = check([
        {live, ~"/plain", arizona_checked, Mode(plain)},
        {live, ~"/message", arizona_checked, Mode(own_message)},
        {live, ~"/hook", arizona_checked, #{on_mount => [{arizona_checked, note}]}},
        {live, ~"/twice", arizona_checked, Mode(same_id_twice)},
        {live, ~"/dictionary", arizona_checked, Mode(own_dictionary)},
        {live, ~"/counted", arizona_checked, Mode(counted)},
        {live, ~"/left", arizona_checked, Mode(left)},
        {live, ~"/later", arizona_checked, Mode(later_message)},
        {live, ~"/ends", arizona_checked, Mode(ends_itself)},
        {live, ~"/part", arizona_checked, Mode(part_fails)},
        {live, ~"/greedy", arizona_checked, Mode(greedy)}
    ]),
    has(Text, [
        ~"11 pages asked, 6 failed\n",
        ~"crashes as it is left: /left\n",
        ~"boom_in_unmount",
        ~"crashes as it connects: /part\n",
        ~"no_database",
        ~"crashes as it connects: /message, /hook, /later\n",
        ~"boom_in_a_message",
        ~"crashes as it connects: /twice\n",
        ~"/greedy  200, but its live process took too much memory",
        ~"200: /plain, /dictionary, /counted, /ends\n"
    ]),
    ?assertEqual(nomatch, binary:match(Text, ~"noproc")),
    %% Once for the answer and once live, and that one is left again.
    Seen = [
        receive
            Message -> Message
        after 5_000 -> nothing
        end
     || _ <- [1, 2, 3]
    ],
    ?assertEqual([{mounted, false}, {mounted, true}, unmounted], Seen).

%% A page that a step stopped is not mounted, whatever status the step gave, and a stop is no
%% failure.
check_pages_leaves_a_stopped_page_alone(_Config) ->
    Stop = fun(Status) ->
        #{
            bindings => #{mode => counted, test => self()},
            middlewares => [fun(Req, _) -> {halt, arizona_req:put_resp_status(Req, Status)} end]
        }
    end,
    {reply, Text, _} = check([
        {live, ~"/ok", arizona_checked, Stop(200)},
        {live, ~"/later", arizona_checked, Stop(503)}
    ]),
    has(Text, [
        ~"2 pages asked, 0 failed\n",
        ~"/ok  200  arizona_checked  stopped by ",
        ~"/later  503  arizona_checked  stopped by "
    ]),
    ?assertEqual({messages, []}, process_info(self(), messages)).

%% What the page is mounted with is what the steps made of the route's bindings.
check_pages_mounts_with_what_the_steps_made(_Config) ->
    Step = fun(Req, Bindings) -> {cont, Req, Bindings#{mode => own_message}} end,
    {reply, Text, _} = check([
        {live, ~"/stepped", arizona_checked, #{
            bindings => #{mode => plain}, middlewares => [Step]
        }}
    ]),
    has(Text, [~"crashes as it connects: /stepped"]).

check_pages_looks_into_child_views(_Config) ->
    {reply, Text, _} = check([
        {live, ~"/a", arizona_traced, #{}},
        {live, ~"/b", arizona_checked, #{bindings => #{mode => with_child}}},
        {live, ~"/c", arizona_checked, #{bindings => #{mode => unsure}}}
    ]),
    has(Text, [
        ~"arizona_traced:29  count  on /a, /b\n",
        ~"can't tell what a change reaches (explain_template says why): /c\n"
    ]),
    ?assertEqual(1, length(binary:matches(Text, ~"arizona_traced:29"))).

check_pages_asks_the_given_paths(_Config) ->
    serve([
        {live, ~"/u/:id", arizona_root_counter, #{}}, {live, ~"/other", arizona_root_counter, #{}}
    ]),
    {reply, Text, _} = call(~"check_pages", #{~"paths" => [~"/u/7?tab=1", ~"/nowhere"]}),
    has(Text, [~"2 pages asked, 1 failed", ~"200: /u/7?tab=1"]),
    has(Text, [~"failed: /nowhere\n", ~"no page at"]),
    ?assertEqual(nomatch, binary:match(Text, ~"/other")),
    {error, Wrong, _} = call(~"check_pages", #{~"paths" => ~"/u/7"}),
    has(Wrong, [~"paths must be a list of strings"]),
    {error, One, _} = call(~"check_pages", #{~"path" => ~"/u/7"}),
    has(One, [~"takes paths"]).

%% A route's path as it is declared need not be one a browser sends.
check_pages_asks_a_path_as_a_browser_does(_Config) ->
    {reply, Text, _} = check([
        {live, ~"/sp ace", arizona_root_counter, #{}},
        {live, <<"/caf", 233>>, arizona_root_counter, #{}},
        {live, ~"/50%25", arizona_root_counter, #{}}
    ]),
    has(Text, [~"3 pages asked, 0 failed", ~"200: /sp%20ace, /caf%E9, /50%25\n"]).

check_pages_names_the_listener(_Config) ->
    ok = arizona_server_registry:listener_down(arizona_http),
    ok = arizona_server_registry:listener_up(arizona_fake_server, arizona_http, [
        {live, ~"/", arizona_wizard, #{}}
    ]),
    serve([{live, ~"/", arizona_root_counter, #{}}]),
    {reply, Text, _} = call(~"check_pages", #{}),
    has(Text, [~"500: / on arizona_http\n", ~"200: / on host_http\n"]).

check_pages_asks_as_the_given_visitor(_Config) ->
    In = fun(Req, Bindings) ->
        case {arizona_req:get_session(Req, ~"user"), arizona_req:scheme(Req)} of
            {{ok, User}, https} -> {cont, Req, Bindings#{count => User}};
            _ -> {halt, arizona_req:redirect(Req, ~"/login")}
        end
    end,
    serve([
        {live, ~"/in", arizona_root_counter, #{
            middlewares => [{arizona_middleware, fetch_session}, In]
        }}
    ]),
    Ask = fun(Args) -> call(~"check_pages", Args#{~"listener" => ~"host_http"}) end,
    {reply, Out, _} = Ask(#{}),
    has(Out, [~"/in  302"]),
    {reply, Signed, _} = Ask(#{~"session" => #{~"user" => ~"ada"}, ~"scheme" => ~"https"}),
    has(Signed, [~"200: /in"]).

%% One page that ends its process, and the others are still told.
check_pages_stops_a_page(_Config) ->
    Die = fun(_Req, _Bindings) -> exit(self(), kill) end,
    {reply, Text, _} = check([
        {live, ~"/dies", arizona_root_counter, #{middlewares => [Die]}},
        {live, ~"/fine", arizona_root_counter, #{}}
    ]),
    has(Text, [~"2 pages asked, 1 failed", ~"200: /fine"]),
    has(Text, [~"failed: /dies\n", ~"the page took more than 8 seconds"]),
    Hang = fun() -> timer:sleep(infinity) end,
    {error, Stopped} = arizona_dev_apart:run(~"waiting", 20, Hang),
    has(Stopped, [~"waiting took more than"]),
    ?assertEqual(
        [a, b, c, d, not_begun],
        arizona_dev_apart:run_all(
            [
                fun() ->
                    timer:sleep(5),
                    Answer
                end
             || Answer <- [a, b, c, d, e]
            ],
            1
        )
    ).

%% What an owner started is gone with it, even at work that never ends.
check_pages_guards_what_it_started(_Config) ->
    _ = ct:timetrap({seconds, 30}),
    Test = self(),
    {Owner, _} = spawn_monitor(fun() ->
        Busy = spawn(fun() ->
            _ = process_flag(trap_exit, true),
            timer:sleep(infinity)
        end),
        ok = arizona_dev_apart:guard(Busy),
        Test ! {busy, Busy},
        timer:sleep(infinity)
    end),
    Busy =
        receive
            {busy, Pid} -> Pid
        after 5_000 -> ct:fail(not_started)
        end,
    true = exit(Owner, kill),
    ok = wait_until(fun() -> not is_process_alive(Busy) end).

check_pages_is_bounded(_Config) ->
    {reply, Text, _} = check([
        {live, <<"/page-", (integer_to_binary(N))/binary>>, arizona_root_counter, #{
            middlewares => [{arizona_members_auth, require_login}]
        }}
     || N <- lists:seq(1, 600)
    ]),
    has(Text, [~"600 pages asked, 0 failed", ~"cut here"]),
    ?assert(byte_size(Text) < 31_000),
    {reply, Fine, _} = check([
        {live, <<"/page-", (integer_to_binary(N))/binary>>, arizona_root_counter, #{}}
     || N <- lists:seq(1, 400)
    ]),
    has(Fine, [~"... (400 in all)\n"]),
    ?assert(byte_size(Fine) < 3_000).

%% The pages of this repo's test server, which is the largest app there is here.
check_pages_finds_the_repos_own(_Config) ->
    {reply, Text, _} = call(~"check_pages", #{~"listener" => ~"arizona_http"}),
    has(Text, [~"500: /json/crash", ~"crashes as it connects: /crash-on-connect", ~"/chat/:room"]),
    ?assertEqual(nomatch, binary:match(Text, ~"want of time")).

check(Routes) ->
    serve(Routes),
    call(~"check_pages", #{~"listener" => ~"host_http"}).

render_route(Path) ->
    call(~"render_route", #{~"path" => Path}).

serve(Routes) ->
    ok = arizona_server_registry:listener_up(arizona_fake_server, host_http, Routes).

explain(Args) ->
    call(~"explain_template", Args).

send_event(ViewId, Event) ->
    call(~"send_event", #{~"view_id" => ViewId, ~"event" => Event}).

has(Text, Parts) ->
    ?assertEqual([], [Part || Part <- Parts, binary:match(Text, Part) =:= nomatch], Text).

%% What the page sent to its transport, which the testcase stands for.
pushes() ->
    receive
        {arizona_push, _, _, _, _, _} = Push -> [Push | pushes()]
    after 0 -> []
    end.

%% A name that is no atom in this node, a repeated run of the suite in one node
%% included.
unseen_name(Prefix) ->
    Name = <<Prefix/binary, "_", (integer_to_binary(erlang:system_time()))/binary>>,
    ?assertError(badarg, binary_to_existing_atom(Name)),
    Name.

call(Tool, Args) ->
    call(Tool, Args, state()).

call(Tool, Args, State) ->
    arizona_dev_mcp:handle_tool(Tool, Args, ctx(), State).

call_all(ArgsList) ->
    Calls = [spawn_monitor(fun() -> exit({done, call(~"view_state", A)}) end) || A <- ArgsList],
    [
        receive
            {'DOWN', Ref, process, Pid, Reason} ->
                {done, Answer} = Reason,
                Answer
        after 30_000 -> ct:fail({no_answer, Pid})
        end
     || {Pid, Ref} <- Calls
    ].

%% The exact step the response path takes with a tool's reply, and the one that
%% used to raise -- taking the connection with it -- on a latin1 binary.
encode_json(Term) ->
    iolist_to_binary(json:encode(Term)).

%% --- stale-module fixtures (the arizona_reloader_SUITE consistency pattern) ---

%% Under the run's priv_dir: a unique_integer is unique per node only, and two
%% fresh CT nodes (parallel worktrees) hand out the same ones. One per testcase,
%% so a case whose `after` never ran (a timetrap kill) leaves nothing the other
%% case's strict make_dir trips on.
tmp_dir(TC, Config) ->
    Dir = filename:join(proplists:get_value(priv_dir, Config), atom_to_list(TC)),
    ok = file:make_dir(Dir),
    Dir.

%% Compile Src to a real .beam under Dir and load it from that path, so
%% code:which/1 returns a readable beam (what the staleness check reads).
compile_and_load(Name, Src, Dir) ->
    Erl = filename:join(Dir, atom_to_list(Name) ++ ".erl"),
    ok = file:write_file(Erl, Src),
    {ok, Name, Bin} = compile:file(Erl, [binary, return_errors]),
    Beam = filename:join(Dir, atom_to_list(Name) ++ ".beam"),
    ok = file:write_file(Beam, Bin),
    _ = code:purge(Name),
    {module, Name} = code:load_binary(Name, Beam, Bin),
    {Name, Beam}.

compile_only(Name, Src, Dir) ->
    Erl = filename:join(Dir, atom_to_list(Name) ++ ".erl"),
    ok = file:write_file(Erl, Src),
    {ok, Name, Bin} = compile:file(Erl, [binary, return_errors]),
    Bin.

versioned_src(Name, Value) ->
    io_lib:format(
        "-module(~p).\n"
        "-export([value/0]).\n"
        "value() -> ~b.\n",
        [Name, Value]
    ).

%% Compile a module in a node of its own: compiling it here would create the atom
%% whose absence the case is about. `lists:foreach/2` drops the compiler's answer,
%% which names the module and would bring the atom back.
compile_elsewhere(Name, Dir) ->
    Src = [~"-module(", Name, ~").\n-export([value/0]).\nvalue() -> 1.\n"],
    File = <<Name/binary, ".erl">>,
    ok = file:write_file(filename:join(Dir, File), Src),
    {ok, Peer, _Node} = peer:start_link(#{connection => standard_io}),
    try
        ok = peer:call(Peer, file, set_cwd, [Dir]),
        ok = peer:call(Peer, lists, foreach, [fun compile:file/1, [binary_to_list(File)]])
    after
        peer:stop(Peer)
    end.
