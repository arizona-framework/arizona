-module(arizona_server_conformance_SUITE).
-moduledoc """
Black-box server conformance: the HTTP/WS behaviour every Arizona server adapter
must reproduce.

Each adapter routes natively, so this suite is what keeps them in step. It boots
listeners through an `arizona_conformance_driver` -- `arizona_conformance_roadrunner`,
`arizona_conformance_cowboy`, and `arizona_conformance_cowboy_mounted` (Arizona
mounted on a Cowboy listener another framework owns) by default, one run each;
an adapter repo runs
it with its own driver via `ARIZONA_CONFORMANCE_DRIVER=<module>` -- and asserts
ONLY what crosses the wire: raw HTTP/1.1 and WebSocket over `gen_tcp`
(`arizona_wire_client`), and HTTP/2 with prior knowledge over `gun` where the protocol
is what a case is about. No case may call into an adapter module or inspect its
internal state.
""".

-include_lib("stdlib/include/assert.hrl").
-include_lib("common_test/include/ct.hrl").
-include("arizona_wire.hrl").
-include_lib("arizona/include/arizona_effect.hrl").

-export([all/0]).
-export([groups/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_group/2]).
-export([end_per_group/2]).
-export([init_per_testcase/2]).

%% Routing
-export([live_get_is_200_html/1]).
-export([live_head_has_the_get_status_and_no_body/1]).
-export([live_path_answers_other_methods_with_405/1]).
-export([unknown_path_is_404/1]).
-export([unknown_path_with_a_malformed_escape_is_404/1]).
-export([same_path_verbs_reach_their_own_controllers/1]).
-export([allow_is_the_union_across_overlapping_patterns/1]).
-export([get_controller_answers_head/1]).
-export([get_controller_answers_other_methods_with_405/1]).
-export([match_any_answers_a_custom_method/1]).
-export([path_params_are_percent_decoded/1]).
-export([path_params_decode_to_octets_utf8_or_not/1]).
-export([path_with_a_malformed_escape_keeps_its_segment_raw/1]).
-export([query_params_keep_a_malformed_escape_raw/1]).
-export([wildcard_captures_are_percent_decoded/1]).
-export([header_value_that_would_split_the_response_is_refused/1]).
-export([odd_cookies_are_left_out/1]).
-export([test_request_answers_as_the_servers_does/1]).
-export([test_request_session_and_flash_read_as_the_servers/1]).
-export([empty_segments_and_trailing_slash_are_ignored/1]).
-export([page_load_is_redirected_to_the_declared_path/1]).
-export([only_a_page_load_is_redirected/1]).
-export([first_declared_route_wins/1]).
-export([wildcard_matches_zero_and_many_segments/1]).
-export([fully_shadowed_route_fails_to_start/1]).
-export([bad_on_event_fails_to_start/1]).
-export([steps_on_a_route_that_runs_none_fail_to_start/1]).
-export([duplicate_start_keeps_the_running_listener/1]).
-export([capability_routes_are_served_or_refused/1]).
%% Assets
-export([asset_get_serves_the_file/1]).
-export([asset_head_has_no_body/1]).
-export([asset_answers_post_with_405/1]).
-export([asset_missing_file_is_404/1]).
-export([asset_missing_non_utf8_file_is_404/1]).
-export([asset_extension_that_is_not_utf8_is_octet_stream/1]).
-export([asset_traversal_is_not_served/1]).
-export([asset_symlink_escape_is_not_served/1]).
-export([asset_symlink_into_a_prefix_sibling_is_not_served/1]).
-export([asset_cache_control_rides_a_200/1]).
-export([asset_client_files_are_revalidated/1]).
-export([crash_log_holds_no_value/1]).
-export([asset_cache_ttl_ms_ends/1]).
-export([asset_leaves_a_guarded_file_to_its_guard/1]).
-export([asset_serves_an_escaped_name/1]).
%% CSRF
-export([cross_origin_post_is_403/1]).
-export([same_origin_post_is_allowed/1]).
-export([http2_origin_is_compared_with_the_authority/1]).
-export([post_without_origin_is_allowed/1]).
-export([null_origin_is_403/1]).
-export([check_origin_false_accepts_cross_origin/1]).
-export([csrf_origins_allowlist_accepts/1]).
-export([forwarded_https_demands_an_https_origin/1]).
-export([cross_origin_ws_upgrade_is_403/1]).
%% CORS
-export([cors_preflight_is_204_with_allow_origin/1]).
-export([cors_plain_options_is_204_with_allow/1]).
-export([cors_405_lists_options/1]).
-export([cors_response_exposes_its_listed_headers/1]).
-export([cors_keeps_an_action_expose_header/1]).
%% Halts
-export([halt_redirect_carries_location_and_cookie/1]).
-export([bare_halt_is_403/1]).
-export([halt_with_status_uses_that_status/1]).
-export([ws_upgrade_halted_by_redirect_gets_the_redirect/1]).
-export([ws_refusal_asked_for_closes_4502/1]).
-export([ws_refusal_keeps_the_halt_cookies/1]).
-export([ws_refusal_starts_no_page/1]).
-export([ws_refusal_that_may_pass_keeps_its_status/1]).
-export([ws_refusal_is_not_an_unknown_path/1]).
-export([ws_refusal_of_a_cross_origin_upgrade_keeps_its_status/1]).
-export([ws_refusal_asked_for_refuses_nothing_itself/1]).
%% Session / flash
-export([controller_session_write_sets_a_decodable_cookie/1]).
-export([controller_session_clear_sends_a_clearing_cookie/1]).
-export([flash_round_trips_through_a_redirect/1]).
-export([ws_upgrade_carries_middleware_cookie_and_session/1]).
-export([cookie_written_twice_sends_its_latest_value_last/1]).
-export([store_session_write_lands_in_the_store/1]).
-export([store_session_clear_deletes_the_entry/1]).
-export([store_session_written_by_a_refusal_lands_in_the_store/1]).
-export([store_outage_is_not_a_refusal/1]).
%% WebSocket
-export([ws_upgrade_to_live_path_opens_with_names/1]).
-export([ws_upgrade_to_unknown_path_is_404/1]).
-export([ws_navigate_to_param_route_replaces/1]).
-export([live_page_answers_an_escaped_path/1]).
-export([ws_upgrade_to_non_utf8_param_route_opens/1]).
-export([ws_navigate_to_non_utf8_param_route_replaces/1]).
-export([ws_navigate_keeps_a_malformed_escape_raw/1]).
-export([ws_upgrade_carries_non_utf8_query_params/1]).
-export([ws_upgrade_keeps_a_malformed_query_escape_raw/1]).
-export([ws_navigate_keeps_a_malformed_query_escape_raw/1]).
-export([ws_navigate_to_non_live_path_is_a_full_navigate/1]).
-export([ws_patch_same_handler_diffs_in_place/1]).
-export([ws_patch_other_handler_replaces/1]).
-export([ws_events_run_the_route_on_event_hooks/1]).
-export([ws_navigate_and_patch_replace_the_on_event_hooks/1]).
-export([ws_navigate_into_redirecting_gate_replaces_history/1]).
-export([ws_disconnect_ends_every_subscribed_page/1]).
-export([ws_disconnect_from_an_event_answers_it_first/1]).
%% Transforms
-export([etag_tags_and_revalidates/1]).
-export([default_compress_gzips_a_big_live_page/1]).
-export([etag_revalidates_through_compression/1]).
-export([security_headers_are_added/1]).
-export([listener_compress_off_leaves_pages_identity/1]).
-export([explicit_compress_beats_listener_default_off/1]).
%% Controller replies
-export([stream_reply_arrives_in_chunks/1]).
-export([sendfile_reply_sends_the_range/1]).
-export([loop_reply_pushes_until_it_stops/1]).
-export([loop_hears_the_client_go_away/1]).
-export([loop_gets_nothing_of_the_last_visitor/1]).
-export([loop_keeps_a_linked_process_exit_meaning/1]).
%% Render
-export([mount_crash_is_500/1]).
-export([crash_names_the_request_id_and_is_not_cached/1]).
-export([crash_keeps_security_headers_and_framing/1]).
-export([session_page_is_not_stored/1]).
-export([request_id_is_server_generated_per_request/1]).
-export([every_response_names_its_request_id/1]).
-export([non_utf8_request_headers_fail_nothing/1]).
-export([json_page_is_json/1]).
%% Drain
-export([drain_runs_handle_drain_then_closes_1001/1]).
-export([drain_lets_a_request_in_flight_finish/1]).
-export([notify_drain_winds_sessions_down_and_keeps_serving/1]).
-export([drains_answer_not_found_for_no_listener/1]).

-define(IN_TREE_DRIVERS, [
    arizona_conformance_roadrunner, arizona_conformance_cowboy, arizona_conformance_cowboy_mounted
]).
-define(SECRET, ~"conformance-secret-key-0123456789").
-define(EVIL, ~"https://evil.example").
-define(TRUSTED, ~"https://trusted.example").
-define(CACHE_CONTROL, ~"public, max-age=60").
-define(CACHE_TTL_MS, 200).
%% A query string holding every malformed-escape shape, and the params it parses
%% to: a component whose escapes do not all decode is kept as written (its `+`
%% still a space), a well-formed one decodes, empty pairs are skipped.
-define(RAW_QS, ~"x=%4&locale=%G1&y=a+%G1&z=%&flag&k%G1=v%41&w=%41%42&=e&&p=+").
-define(RAW_QS_PARAMS, [
    {~"x", ~"%4"},
    {~"locale", ~"%G1"},
    {~"y", ~"a %G1"},
    {~"z", ~"%"},
    {~"flag", true},
    {~"k%G1", ~"vA"},
    {~"w", ~"AB"},
    {<<>>, ~"e"},
    {~"p", ~" "}
]).
%% The channel the `/ends` pages join.
-define(ENDS, arizona_conformance_ends).
%% The registered name a page that must never mount would report to.
-define(REFUSAL_WATCHER, arizona_conformance_refusal_watcher).
%% The registered name a held loop reports what it receives to.
-define(LOOP_WATCHER, arizona_conformance_loop_watcher).

all() ->
    [{group, Driver} || Driver <- drivers()].

%% The suite runs once per driver: the in-tree adapters by default, or the one
%% `ARIZONA_CONFORMANCE_DRIVER` names (an adapter repo's own).
features() ->
    [
        {group, routing},
        {group, assets},
        {group, csrf},
        {group, cors},
        {group, halts},
        {group, session},
        {group, session_store},
        {group, websocket},
        {group, transforms},
        {group, compress_off},
        {group, controller_replies},
        {group, render},
        {group, drain}
    ].

groups() ->
    [{Driver, [], features()} || Driver <- drivers()] ++
        [
            {routing, [], [
                live_get_is_200_html,
                live_head_has_the_get_status_and_no_body,
                live_path_answers_other_methods_with_405,
                unknown_path_is_404,
                unknown_path_with_a_malformed_escape_is_404,
                same_path_verbs_reach_their_own_controllers,
                allow_is_the_union_across_overlapping_patterns,
                get_controller_answers_head,
                get_controller_answers_other_methods_with_405,
                match_any_answers_a_custom_method,
                path_params_are_percent_decoded,
                path_params_decode_to_octets_utf8_or_not,
                path_with_a_malformed_escape_keeps_its_segment_raw,
                query_params_keep_a_malformed_escape_raw,
                wildcard_captures_are_percent_decoded,
                header_value_that_would_split_the_response_is_refused,
                odd_cookies_are_left_out,
                test_request_answers_as_the_servers_does,
                test_request_session_and_flash_read_as_the_servers,
                empty_segments_and_trailing_slash_are_ignored,
                page_load_is_redirected_to_the_declared_path,
                only_a_page_load_is_redirected,
                first_declared_route_wins,
                wildcard_matches_zero_and_many_segments,
                fully_shadowed_route_fails_to_start,
                bad_on_event_fails_to_start,
                steps_on_a_route_that_runs_none_fail_to_start,
                duplicate_start_keeps_the_running_listener,
                capability_routes_are_served_or_refused
            ]},
            {assets, [], [
                asset_get_serves_the_file,
                asset_head_has_no_body,
                asset_answers_post_with_405,
                asset_missing_file_is_404,
                asset_missing_non_utf8_file_is_404,
                asset_extension_that_is_not_utf8_is_octet_stream,
                asset_traversal_is_not_served,
                asset_symlink_escape_is_not_served,
                asset_symlink_into_a_prefix_sibling_is_not_served,
                asset_cache_control_rides_a_200,
                asset_client_files_are_revalidated,
                crash_log_holds_no_value,
                asset_cache_ttl_ms_ends,
                asset_leaves_a_guarded_file_to_its_guard,
                asset_serves_an_escaped_name
            ]},
            {csrf, [], [
                cross_origin_post_is_403,
                same_origin_post_is_allowed,
                http2_origin_is_compared_with_the_authority,
                post_without_origin_is_allowed,
                null_origin_is_403,
                check_origin_false_accepts_cross_origin,
                csrf_origins_allowlist_accepts,
                forwarded_https_demands_an_https_origin,
                cross_origin_ws_upgrade_is_403
            ]},
            {cors, [], [
                cors_preflight_is_204_with_allow_origin,
                cors_plain_options_is_204_with_allow,
                cors_405_lists_options,
                cors_response_exposes_its_listed_headers,
                cors_keeps_an_action_expose_header
            ]},
            {halts, [], [
                halt_redirect_carries_location_and_cookie,
                bare_halt_is_403,
                halt_with_status_uses_that_status,
                ws_upgrade_halted_by_redirect_gets_the_redirect,
                ws_refusal_asked_for_closes_4502,
                ws_refusal_keeps_the_halt_cookies,
                ws_refusal_starts_no_page,
                ws_refusal_that_may_pass_keeps_its_status,
                ws_refusal_is_not_an_unknown_path,
                ws_refusal_of_a_cross_origin_upgrade_keeps_its_status,
                ws_refusal_asked_for_refuses_nothing_itself
            ]},
            {session, [], [
                controller_session_write_sets_a_decodable_cookie,
                controller_session_clear_sends_a_clearing_cookie,
                flash_round_trips_through_a_redirect,
                ws_upgrade_carries_middleware_cookie_and_session,
                cookie_written_twice_sends_its_latest_value_last
            ]},
            %% Store mode is read per request from the `session_store` app env, so it
            %% is switched on around this group only.
            {session_store, [], [
                store_session_write_lands_in_the_store,
                store_session_clear_deletes_the_entry,
                test_request_session_and_flash_read_as_the_servers,
                store_session_written_by_a_refusal_lands_in_the_store,
                store_outage_is_not_a_refusal
            ]},
            {websocket, [], [
                ws_upgrade_to_live_path_opens_with_names,
                ws_upgrade_to_unknown_path_is_404,
                ws_navigate_to_param_route_replaces,
                live_page_answers_an_escaped_path,
                ws_upgrade_to_non_utf8_param_route_opens,
                ws_navigate_to_non_utf8_param_route_replaces,
                ws_navigate_keeps_a_malformed_escape_raw,
                ws_upgrade_carries_non_utf8_query_params,
                ws_upgrade_keeps_a_malformed_query_escape_raw,
                ws_navigate_keeps_a_malformed_query_escape_raw,
                ws_navigate_to_non_live_path_is_a_full_navigate,
                ws_patch_same_handler_diffs_in_place,
                ws_patch_other_handler_replaces,
                ws_events_run_the_route_on_event_hooks,
                ws_navigate_and_patch_replace_the_on_event_hooks,
                ws_navigate_into_redirecting_gate_replaces_history,
                ws_disconnect_ends_every_subscribed_page,
                ws_disconnect_from_an_event_answers_it_first
            ]},
            {transforms, [], [
                etag_tags_and_revalidates,
                default_compress_gzips_a_big_live_page,
                etag_revalidates_through_compression,
                security_headers_are_added
            ]},
            %% Its own listener: compression is a listener-wide default.
            {compress_off, [], [
                listener_compress_off_leaves_pages_identity,
                explicit_compress_beats_listener_default_off
            ]},
            %% Non-buffered reply kinds are an adapter capability: a case is
            %% skipped for a kind the driver says its adapter cannot send.
            {controller_replies, [], [
                stream_reply_arrives_in_chunks,
                sendfile_reply_sends_the_range,
                loop_reply_pushes_until_it_stops,
                loop_hears_the_client_go_away,
                loop_gets_nothing_of_the_last_visitor,
                loop_keeps_a_linked_process_exit_meaning
            ]},
            {render, [], [
                mount_crash_is_500,
                crash_names_the_request_id_and_is_not_cached,
                crash_keeps_security_headers_and_framing,
                session_page_is_not_stored,
                request_id_is_server_generated_per_request,
                every_response_names_its_request_id,
                non_utf8_request_headers_fail_nothing,
                json_page_is_json
            ]},
            %% Its own listener: a drain stops it.
            {drain, [], [
                drain_runs_handle_drain_then_closes_1001,
                drain_lets_a_request_in_flight_finish,
                notify_drain_winds_sessions_down_and_keeps_serving,
                drains_answer_not_found_for_no_listener
            ]}
        ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(arizona),
    ok = application:set_env(arizona, secret_key, ?SECRET),
    Priv = ?config(priv_dir, Config),
    AssetDir = filename:join(Priv, "assets"),
    ok = filelib:ensure_path(AssetDir),
    ok = file:write_file(filename:join(AssetDir, "app.txt"), ~"asset-bytes"),
    %% Files guarded routes of their own answer for, inside the asset dir.
    [
        begin
            ok = filelib:ensure_path(filename:join(AssetDir, Dir)),
            ok = file:write_file(filename:join([AssetDir, Dir, "r.txt"]), ~"members-bytes")
        end
     || Dir <- ["members+", "my docs", "at@home"]
    ],
    %% A name that is not UTF-8, which some file systems refuse (APFS: `eilseq`).
    NonUtf8Names = file:write_file(filename:join(AssetDir, <<"a.", 255, 254>>), ~"ext-bytes"),
    %% A file beside (not under) the asset dir: what a traversal would reach.
    ok = file:write_file(filename:join(Priv, "secret.txt"), ~"top-secret-bytes"),
    %% A link inside the asset dir pointing at it.
    ok = file:make_symlink("../secret.txt", filename:join(AssetDir, "leak.txt")),
    %% A sibling whose name starts with the asset dir's (`assets2` beside
    %% `assets`), and a link inside the asset dir pointing into it.
    ok = filelib:ensure_path(filename:join(Priv, "assets2")),
    ok = file:write_file(filename:join([Priv, "assets2", "secret.txt"]), ~"top-secret-bytes"),
    ok = file:make_symlink("../assets2/secret.txt", filename:join(AssetDir, "sib.txt")),
    [{asset_dir, AssetDir}, {non_utf8_names, NonUtf8Names} | Config].

end_per_suite(Config) when is_list(Config) ->
    ok = application:unset_env(arizona, secret_key),
    %% Started here, so stopped here: a suite run after this one may boot the
    %% application itself, with its own `server` env.
    application:stop(arizona).

%% A driver group is named after its driver module and boots the main listener;
%% a feature group sets up what its cases need.
init_per_group(Group, Config) ->
    case lists:member(Group, drivers()) of
        true ->
            {ok, Port} = arizona_conformance_driver:start(
                Group, conformance_main, main_routes(?config(asset_dir, Config)), #{}
            ),
            [{driver, Group}, {port, Port} | Config];
        false ->
            init_feature(Group, Config)
    end.

end_per_group(Group, Config) ->
    case lists:member(Group, drivers()) of
        true -> arizona_conformance_driver:stop(Group, conformance_main);
        false -> end_feature(Group, Config)
    end.

%% The case serving the non-UTF-8 fixture is skipped where the file system
%% refused to write it.
init_per_testcase(asset_extension_that_is_not_utf8_is_octet_stream, Config) ->
    case ?config(non_utf8_names, Config) of
        ok -> Config;
        {error, Reason} -> {skip, {file_system_refuses_non_utf8_names, Reason}}
    end;
init_per_testcase(_Case, Config) ->
    Config.

init_feature(session_store, Config) ->
    ok = application:set_env(arizona, session_store, arizona_session_store_ets),
    {ok, Pid} = arizona_session_store_ets:start_link(),
    %% Unlinked so the store outlives this init process.
    true = unlink(Pid),
    [{store, Pid} | Config];
init_feature(compress_off, Config) ->
    Routes = [
        {live, ~"/big", arizona_about, #{bindings => big_page_bindings()}},
        {live, ~"/big_compressed", arizona_about, #{
            bindings => big_page_bindings(), middlewares => [arizona_middleware:compress()]
        }},
        {ws, ~"/ws", #{}}
    ],
    start_group_listener(conformance_compress_off, Routes, #{compress => false}, Config);
init_feature(_Group, Config) ->
    Config.

end_feature(session_store, Config) ->
    ok = gen_server:stop(?config(store, Config)),
    ok = application:unset_env(arizona, session_store),
    ok;
end_feature(compress_off, Config) ->
    arizona_conformance_driver:stop(?config(driver, Config), conformance_compress_off);
end_feature(_Group, _Config) ->
    ok.

start_group_listener(Name, Routes, Opts, Config) ->
    {ok, Port} = arizona_conformance_driver:start(?config(driver, Config), Name, Routes, Opts),
    [{port, Port} | proplists:delete(port, Config)].

drivers() ->
    case os:getenv("ARIZONA_CONFORMANCE_DRIVER") of
        Unset when Unset =:= false; Unset =:= "" -> ?IN_TREE_DRIVERS;
        Name -> [list_to_atom(Name)]
    end.

%% --------------------------------------------------------------------
%% Routes
%% --------------------------------------------------------------------

main_routes(AssetDir) ->
    Echo = fun(Marker) -> #{state => #{marker => Marker}} end,
    Extract = #{middlewares => [arizona_middleware:extract([path_bindings])]},
    [
        %% Routing
        {live, ~"/", arizona_crashable, #{}},
        {post, ~"/verbs", arizona_users_controller, #{action => create}},
        {delete, ~"/verbs", arizona_state_echo_controller, Echo(~"VERBS_DELETE")},
        {post, ~"/ov/:id", arizona_users_controller, #{action => create}},
        {delete, ~"/ov/:name", arizona_state_echo_controller, Echo(~"OV_DELETE")},
        {get, ~"/echo", arizona_state_echo_controller, Echo(~"ECHO_GET")},
        {match, '*', ~"/any", arizona_state_echo_controller, Echo(~"ANY_METHOD")},
        {live, ~"/items/:item_id", arizona_crashable, Extract},
        %% A capture the page does not render: what it holds cannot fail a frame.
        {live, ~"/octets/:raw", arizona_crashable, #{
            middlewares => [
                fun(Req, B) ->
                    {#{~"raw" := Raw}, Req1} = arizona_req:bindings(Req),
                    {cont, arizona_req:put_resp_header(Req1, ~"x-raw", binary:encode_hex(Raw)), B}
                end
            ]
        }},
        {live, ~"/slash/:item_id/", arizona_crashable, Extract},
        {live, ~"/slash_secured/", arizona_crashable, #{
            middlewares => [
                arizona_middleware:security_headers(),
                arizona_middleware:cors(#{origins => [?TRUSTED]})
            ]
        }},
        {live, ~"/tail/*rest", arizona_crashable, #{}},
        {get, ~"/first/me", arizona_state_echo_controller, Echo(~"FIRST_LITERAL")},
        {get, ~"/first/:id", arizona_state_echo_controller, Echo(~"FIRST_PARAM")},
        {get, ~"/wc/*rest", arizona_state_echo_controller, Echo(~"WILDCARD")},
        {get, ~"/wcb/*rest", arizona_bindings_echo_controller, #{}},
        {post, ~"/described/:id/*rest", arizona_request_echo_controller, #{}},
        {get, ~"/odd_header/:value", arizona_request_echo_controller, #{action => header}},
        %% Crashes whose log may hold no value
        {get, ~"/value_error/:kind", arizona_value_errors, #{}},
        {live, ~"/value_error_page/:kind", arizona_crashable, #{
            middlewares => [{arizona_value_errors, gate}]
        }},
        %% Assets
        {get, ~"/files/members+/*rest", arizona_state_echo_controller, Echo(~"GUARDED")},
        {get, ~"/files/my%20docs/*rest", arizona_state_echo_controller, Echo(~"GUARDED")},
        {get, ~"/files/at%40home/:name", arizona_state_echo_controller, Echo(~"GUARDED")},
        {asset, ~"/files", {dir, AssetDir}, #{cache_control => ?CACHE_CONTROL}},
        {asset, ~"/client", {priv_dir, arizona, "static/assets/js"}},
        {asset, ~"/cached_files", {dir, AssetDir}, #{cache_ttl_ms => ?CACHE_TTL_MS}},
        %% CSRF
        {post, ~"/csrf", arizona_users_controller, #{action => create}},
        {post, ~"/csrf_open", arizona_users_controller, #{action => create, check_origin => false}},
        %% CORS
        {post, ~"/cors_own", arizona_transform_probe_controller, #{
            action => own_expose,
            check_origin => false,
            middlewares => [
                arizona_middleware:cors(#{origins => [?TRUSTED], expose => [~"x-probe"]})
            ]
        }},
        {post, ~"/cors_api", arizona_transform_probe_controller, #{
            check_origin => false,
            middlewares => [
                arizona_middleware:cors(#{
                    origins => [?TRUSTED],
                    methods => [~"POST"],
                    expose => [~"x-probe", ~"x-other"],
                    headers => reflect
                })
            ]
        }},
        %% Halts
        {live, ~"/halt_redirect", arizona_crashable, #{
            middlewares => [
                fun(Req, _B) ->
                    Req1 = arizona_req:put_resp_cookie(Req, ~"gate", ~"seen", #{path => ~"/"}),
                    {halt, arizona_req:redirect(Req1, 303, ~"/login")}
                end
            ]
        }},
        {live, ~"/bare_halt", arizona_crashable, #{
            middlewares => [fun(Req, _B) -> {halt, Req} end]
        }},
        {live, ~"/halt_status", arizona_crashable, #{
            middlewares => [fun(Req, _B) -> {halt, arizona_req:put_resp_status(Req, 401)} end]
        }},
        {live, ~"/halt_unavailable", arizona_crashable, #{
            middlewares => [fun(Req, _B) -> {halt, arizona_req:put_resp_status(Req, 503)} end]
        }},
        {live, ~"/halt_busy", arizona_crashable, #{
            middlewares => [fun(Req, _B) -> {halt, arizona_req:put_resp_status(Req, 429)} end]
        }},
        {live, ~"/halt_timeout", arizona_crashable, #{
            middlewares => [fun(Req, _B) -> {halt, arizona_req:put_resp_status(Req, 408)} end]
        }},
        %% An ordinary login gate.
        {live, ~"/halt_signed_out", arizona_crashable, #{
            middlewares => [
                {arizona_middleware, fetch_session},
                fun
                    (Req, #{session := #{~"user_id" := _}} = B) -> {cont, Req, B};
                    (Req, _B) -> {halt, arizona_req:redirect(Req, ~"/login")}
                end
            ]
        }},
        {live, ~"/halt_session", arizona_crashable, #{
            middlewares => [
                fun(Req, _B) ->
                    Req1 = arizona_req:put_session(Req, ~"seen", ~"refused"),
                    {halt, arizona_req:redirect(Req1, ~"/login")}
                end
            ]
        }},
        %% `ws_refusal_starts_no_page` hears of a mount under the registered name.
        {live, ~"/halt_watched", arizona_crashable, #{
            middlewares => [fun(Req, _B) -> {halt, Req} end],
            on_mount => [
                fun(B) ->
                    ?REFUSAL_WATCHER ! mounted,
                    B
                end
            ]
        }},
        %% Session / flash
        {post, ~"/session_write", arizona_session_write_controller, #{}},
        {post, ~"/session_clear", arizona_logout_controller, #{}},
        {live, ~"/set_flash", arizona_crashable, #{
            middlewares => [
                fun(Req, _B) ->
                    Req1 = arizona_req:put_flash(Req, error, ~"flashed"),
                    {halt, arizona_req:redirect(Req1, 303, ~"/show_flash")}
                end
            ]
        }},
        {live, ~"/show_flash", arizona_crashable, #{
            middlewares => [
                {arizona_middleware, fetch_flash},
                fun(Req, B) ->
                    Flash = maps:get(flash, B, #{}),
                    {cont, Req, B#{status => maps:get(~"error", Flash, ~"none")}}
                end
            ]
        }},
        {live, ~"/upgrade_writes", arizona_crashable, #{
            middlewares => [
                fun(Req, B) ->
                    Req1 = arizona_req:put_resp_cookie(Req, ~"probe", ~"ws", #{path => ~"/"}),
                    {cont, arizona_req:put_session(Req1, ~"seen", ~"ws"), B}
                end
            ]
        }},
        {live, ~"/cookie_twice", arizona_crashable, #{
            middlewares => [
                fun(Req, B) ->
                    Req1 = arizona_req:put_resp_cookie(Req, ~"theme", ~"dark", #{path => ~"/"}),
                    {cont, arizona_req:put_resp_cookie(Req1, ~"theme", ~"light", #{path => ~"/"}),
                        B}
                end
            ]
        }},
        {live, ~"/session_page", arizona_crashable, #{
            middlewares => [
                fun(Req, B) -> {cont, arizona_req:put_session(Req, ~"seen", ~"page"), B} end,
                arizona_middleware:etag()
            ]
        }},
        {live, ~"/upgrade_session", arizona_crashable, #{
            middlewares => [
                fun(Req, B) -> {cont, arizona_req:put_session(Req, ~"seen", ~"ws"), B} end
            ]
        }},
        %% WebSocket
        {live, ~"/pv/home", arizona_patch_view, #{bindings => #{section => ~"home"}}},
        %% Opens only when the upgrade's query params reach the route as sent.
        {live, ~"/qs_probe", arizona_crashable, #{
            middlewares => [
                fun(Req, B) ->
                    case arizona_req:params(Req) of
                        {
                            [
                                {~"x", <<255>>},
                                {~"y", ~"a b+"},
                                {~"k&=", ~"%&=#"},
                                {~"flag", true}
                            ],
                            Req1
                        } ->
                            {cont, Req1, B};
                        {_Other, Req1} ->
                            {halt, arizona_req:put_resp_status(Req1, 422)}
                    end
                end
            ]
        }},
        %% Renders its `locale` param.
        {live, ~"/q", arizona_crashable, #{middlewares => [arizona_middleware:extract([params])]}},
        %% Renders `Status: raw-kept` only when ?RAW_QS parses to ?RAW_QS_PARAMS.
        {live, ~"/qs_raw", arizona_crashable, #{
            middlewares => [
                fun(Req, B) ->
                    case arizona_req:params(Req) of
                        {?RAW_QS_PARAMS, Req1} ->
                            {cont, Req1, B#{status => ~"raw-kept"}};
                        {_Other, Req1} ->
                            {halt, arizona_req:put_resp_status(Req1, 422)}
                    end
                end
            ]
        }},
        {live, ~"/pv/about", arizona_patch_view, #{bindings => #{section => ~"about"}}},
        {live, ~"/pv/other", arizona_root_counter, #{}},
        {live, ~"/ends", arizona_disconnectable, #{on_mount => [fun join_ends/1]}},
        %% One handler, so a patch between them stays in place.
        {live, ~"/gated/a", arizona_gated_page, gate_opts(~"a")},
        {live, ~"/gated/b", arizona_gated_page, gate_opts(~"b")},
        {live, ~"/gated/open", arizona_gated_page, #{}},
        %% Transforms
        {get, ~"/etag_api", arizona_transform_probe_controller, #{
            middlewares => [arizona_middleware:etag()]
        }},
        {live, ~"/big", arizona_about, #{bindings => big_page_bindings()}},
        {live, ~"/etag_page", arizona_about, #{
            bindings => big_page_bindings(), middlewares => [arizona_middleware:etag()]
        }},
        {live, ~"/secure", arizona_crashable, #{
            middlewares => [arizona_middleware:security_headers()]
        }},
        %% Controller replies
        {get, ~"/reply/stream", arizona_stream_controller, #{
            middlewares => [
                fun(Req, B) ->
                    {cont, arizona_req:put_resp_cookie(Req, ~"probe", ~"stream", #{}), B}
                end
            ]
        }},
        {get, ~"/reply/sendfile", arizona_sendfile_controller, #{
            state => #{path => filename:join(AssetDir, "app.txt")}
        }},
        {get, ~"/reply/loop", arizona_loop_controller, #{}},
        {live, ~"/shared/page", arizona_shared_connection, #{}},
        {live, ~"/shared/crashed", arizona_shared_connection, #{bindings => #{crash => true}}},
        {live, ~"/shared/refused", arizona_shared_connection, #{
            middlewares => [{arizona_shared_connection, refuse}]
        }},
        {get, ~"/shared/answers", arizona_shared_connection, #{action => answers}},
        {get, ~"/shared/crashes", arizona_shared_connection, #{action => crashes}},
        {get, ~"/shared/streams", arizona_shared_connection, #{action => streams}},
        {get, ~"/shared/bob", arizona_shared_connection, #{action => events}},
        {get, ~"/reply/loop_hold", arizona_loop_controller, #{
            action => hold, state => #{notify => ?LOOP_WATCHER}
        }},
        {get, ~"/reply/loop_linked", arizona_loop_controller, #{
            action => linked, state => #{notify => ?LOOP_WATCHER}
        }},
        %% Render
        {live, ~"/crash_on_mount", arizona_crashable, #{bindings => #{crash_on_mount => true}}},
        {live, ~"/json_crash", arizona_json_crashable, #{}},
        {live, ~"/crash_secure", arizona_crashable, #{
            bindings => #{crash_on_mount => true},
            middlewares => [arizona_middleware:security_headers()]
        }},
        {live, ~"/request_id", arizona_crashable, #{
            middlewares => [
                fun(Req, B) -> {cont, Req, B#{status => arizona_req:request_id(Req)}} end
            ]
        }},
        {live, ~"/json_page", arizona_json_counter_demo, #{}},
        {ws, ~"/ws", #{}}
    ].

%% The subscribing hook an app writes to end its pages. It also runs for the page
%% render, whose process must not join.
join_ends(Bindings) ->
    case arizona_live:connected() of
        true ->
            ok = arizona_pubsub:subscribe(?ENDS, self()),
            Bindings;
        false ->
            Bindings
    end.

%% A middleware naming `Name` in the bindings, and a hook refusing every event
%% with an effect that carries the name it was handed.
gate_opts(Name) ->
    #{
        middlewares => [fun(Req, B) -> {cont, Req, B#{gate => Name}} end],
        on_event => [
            fun(_Event, #{gate := Gate}) ->
                {halt, [arizona_js:dispatch_event(~"refused", #{~"by" => Gate})]}
            end
        ]
    }.

%% Big enough to clear a compressor's minimum-size threshold (roadrunner's is
%% 860 bytes), so compression is observable on the wire.
big_page_bindings() ->
    #{tags => [<<"tag-", (integer_to_binary(I))/binary>> || I <- lists:seq(1, 100)]}.

%% --------------------------------------------------------------------
%% Routing
%% --------------------------------------------------------------------

live_get_is_200_html(Config) ->
    {Status, Headers, Body} = req(Config, ~"GET", ~"/", []),
    ?assertEqual(200, Status),
    ?assertEqual(~"text/html; charset=utf-8", header(~"content-type", Headers)),
    ?assertEqual(~"ok", rendered(~"Status", Body)).

live_head_has_the_get_status_and_no_body(Config) ->
    ?assertMatch(
        {200, Headers, <<>>} when is_list(Headers),
        req(Config, ~"HEAD", ~"/", [])
    ).

live_path_answers_other_methods_with_405(Config) ->
    [
        ?assertMatch(
            {405, ~"GET, HEAD"},
            begin
                {Status, Headers, _} = req(Config, Method, ~"/", []),
                {Status, header(~"allow", Headers)}
            end
        )
     || Method <- [~"POST", ~"PUT", ~"DELETE"]
    ],
    ok.

unknown_path_is_404(Config) ->
    ?assertMatch({404, _, _}, req(Config, ~"GET", ~"/no/such/route", [])).

%% A malformed escape is part of a path like any other byte: one no route
%% matches is a miss, not a bad request.
unknown_path_with_a_malformed_escape_is_404(Config) ->
    [
        ?assertMatch({404, _, _}, req(Config, ~"GET", Path, []))
     || Path <- [~"/nowhere/%G1", ~"/nowhere/a%4", ~"/no%ZZ/such/route"]
    ].

same_path_verbs_reach_their_own_controllers(Config) ->
    ?assertMatch({200, _, ~"users#create"}, req(Config, ~"POST", ~"/verbs", [])),
    ?assertMatch({200, _, ~"VERBS_DELETE"}, req(Config, ~"DELETE", ~"/verbs", [])),
    {405, Headers, _} = req(Config, ~"GET", ~"/verbs", []),
    ?assertEqual(~"DELETE, POST", header(~"allow", Headers)).

%% `/ov/:id` (POST) and `/ov/:name` (DELETE) are different patterns matching
%% the same URL: each verb reaches its route, and the 405 lists both.
allow_is_the_union_across_overlapping_patterns(Config) ->
    ?assertMatch({200, _, ~"users#create"}, req(Config, ~"POST", ~"/ov/42", [])),
    ?assertMatch({200, _, ~"OV_DELETE"}, req(Config, ~"DELETE", ~"/ov/42", [])),
    {405, Headers, _} = req(Config, ~"GET", ~"/ov/42", []),
    ?assertEqual(~"DELETE, POST", header(~"allow", Headers)).

%% A `get` controller's allowlist is GET and HEAD: anything else is refused
%% before the action runs.
get_controller_answers_other_methods_with_405(Config) ->
    {405, Headers, _} = req(Config, ~"POST", ~"/echo", []),
    ?assertEqual(~"GET, HEAD", header(~"allow", Headers)).

get_controller_answers_head(Config) ->
    {200, GetHeaders, ~"ECHO_GET"} = req(Config, ~"GET", ~"/echo", []),
    {200, HeadHeaders, <<>>} = req(Config, ~"HEAD", ~"/echo", []),
    ?assertEqual(header(~"content-type", GetHeaders), header(~"content-type", HeadHeaders)).

match_any_answers_a_custom_method(Config) ->
    ?assertMatch({200, _, ~"ANY_METHOD"}, req(Config, ~"PROPFIND", ~"/any", [])),
    ?assertMatch({200, _, ~"ANY_METHOD"}, req(Config, ~"GET", ~"/any", [])).

path_params_are_percent_decoded(Config) ->
    {200, _, Body} = req(Config, ~"GET", ~"/items/caf%C3%A9", []),
    ?assertEqual(~"café", rendered(~"Item", Body)),
    %% `+` is a space only in form encoding, never in a path.
    [
        begin
            {200, _, Plus} = req(Config, ~"GET", Path, []),
            ?assertEqual(Expected, rendered(~"Item", Plus))
        end
     || {Path, Expected} <- [{~"/items/a+b", ~"a+b"}, {~"/items/a+b%41", ~"a+bA"}]
    ].

%% An escape stands for an octet (RFC 3986, section 2.1), so a capture is the
%% bytes its escapes encode whether or not they are UTF-8. `%FF` is a
%% well-formed path, not a bad request.
path_params_decode_to_octets_utf8_or_not(Config) ->
    [
        begin
            {200, _, Item} = req(Config, ~"GET", Path, []),
            ?assertEqual(<<255>>, rendered_bytes(~"Item", Item))
        end
     || Path <- [~"/items/%FF", ~"/items/%ff"]
    ],
    {200, _, Wildcard} = req(Config, ~"GET", ~"/wc/%FF/a", []),
    ?assertEqual(~"WILDCARD", Wildcard).

%% A segment holding a malformed escape is kept whole, as written, none of its
%% escapes decoded: browsers send such a URL as typed (WHATWG URL), so it is a
%% path to match, not a bad request.
path_with_a_malformed_escape_keeps_its_segment_raw(Config) ->
    [
        begin
            {200, _, Body} = req(Config, ~"GET", <<"/items/", Raw/binary>>, []),
            ?assertEqual(Raw, rendered(~"Item", Body))
        end
     || Raw <- [~"%G1", ~"a%41%G1", ~"%41%F", ~"%4", ~"a%"]
    ].

%% A query component whose escapes do not all decode is kept as written, `+`
%% still a space; a well-formed escape decodes to its octet, UTF-8 or not.
query_params_keep_a_malformed_escape_raw(Config) ->
    [
        begin
            {200, _, Body} = req(Config, ~"GET", <<"/q?locale=", Qs/binary>>, []),
            ?assertEqual(Expected, rendered_bytes(~"Locale", Body))
        end
     || {Qs, Expected} <- [
            {~"%G1", ~"%G1"},
            {~"%4", ~"%4"},
            {~"%", ~"%"},
            {~"a+%G1", ~"a %G1"},
            {~"a%41%G1", ~"a%41%G1"},
            {~"%FF", <<255>>}
        ]
    ],
    {200, _, Probe} = req(Config, ~"GET", <<"/qs_raw?", ?RAW_QS/binary>>, []),
    ?assertEqual(~"raw-kept", rendered(~"Status", Probe)).

%% Every segment a `*name` captures is decoded on its own, after the split, so an
%% escaped `/` stays inside its segment.
wildcard_captures_are_percent_decoded(Config) ->
    {200, _, Body} = req(Config, ~"GET", ~"/wcb/%FF/a%2Fb/%41", []),
    ?assertEqual(#{~"rest" => [<<255>>, ~"a/b", ~"A"]}, binary_to_term(Body)).

%% The browser sends what any page of the site or of a sibling domain has set, so a cookie
%% an adapter cannot read must not keep its visitor out: it is left out, the others stay.
odd_cookies_are_left_out(Config) ->
    Many = [{<<"c", (integer_to_binary(N))/binary>>, ~"1"} || N <- lists:seq(1, 101)],
    [
        begin
            Headers = [{~"cookie", Line}],
            #{cookies := Cookies} = described(Config, ~"/described/1", Headers, <<>>),
            ?assertEqual({Line, Expected}, {Line, Cookies})
        end
     || {Line, Expected} <:- [
            {~"=x", []},
            {~"a=1; =x; b=2", [{~"a", ~"1"}, {~"b", ~"2"}]},
            {~"a=1; no_equals_sign; b=2", [{~"a", ~"1"}, {~"b", ~"2"}]},
            {~"a=1;; b=\t;", [{~"a", ~"1"}, {~"b", <<>>}]},
            {~" a = 1 ;b=c=d", [{~"a", ~"1"}, {~"b", ~"c=d"}]},
            {~"a=\"q s\",x", [{~"a", ~"\"q s\",x"}]},
            {iolist_to_binary(lists:join(~"; ", [[N, $=, V] || {N, V} <:- Many])), Many}
        ]
    ].

%% An app that echoes input into a header must not let its client write headers, or a
%% response, of its own.
header_value_that_would_split_the_response_is_refused(Config) ->
    [
        begin
            Path = <<"/odd_header/", Odd/binary>>,
            {Status, Headers, _} = req(Config, ~"GET", Path, []),
            ?assertEqual({Odd, 500, undefined}, {Odd, Status, header(~"x-injected", Headers)})
        end
     || Odd <- [~"a%0D%0Ax-injected:%201", ~"a%0Ax-injected:%201", ~"a%0Db", ~"a%00b"]
    ],
    {200, Headers, _} = req(Config, ~"GET", ~"/odd_header/plain", []),
    ?assertEqual(~"plain", header(~"x-odd", Headers)).

%% `arizona_test:request/1` stands for a request from here in an app's tests: given what
%% a client sent, it must answer every reader as the server's request does. The server
%% has headers of the connection besides (`host`, `content-length`).
test_request_answers_as_the_servers_does(Config) ->
    Path = ~"/described/caf%C3%A9/a%2Fb/c",
    Qs = ~"&a=1&&flag&empty=&b=x+y%20z&a=2&%26=%3D&bad=%G1+%FF&raw=%FF&",
    Body = ~"name=Ada",
    Sent = [{~"X-Probe", ~"One"}, {~"user-agent", ~"Probe/1"}],
    Real = described(
        Config, <<Path/binary, "?", Qs/binary>>, [{~"cookie", ~"theme=dark; n=1"} | Sent], Body
    ),
    Test = arizona_request_echo_controller:describe(
        arizona_test:request(#{
            method => ~"POST",
            path => Path,
            qs => Qs,
            bindings => #{~"id" => ~"café", ~"rest" => [~"a/b", ~"c"]},
            headers => maps:from_list(Sent),
            cookies => [{~"theme", ~"dark"}, {~"n", ~"1"}],
            body => Body
        })
    ),
    %% The server's names its port, and has headers of the connection besides.
    #{headers := #{~"host" := _} = Headers} = Real,
    #{headers := #{~"host" := ~"localhost"} = TestHeaders} = Test,
    ?assertEqual(
        [~"cookie", ~"host", ~"user-agent", ~"x-probe"], lists:sort(maps:keys(TestHeaders))
    ),
    Shared = maps:with(maps:keys(TestHeaders), Headers),
    ?assertEqual(Real#{headers := Shared#{~"host" := ~"localhost"}}, Test).

%% The same with the cookies the app wrote earlier: signed and encrypted for the server,
%% given as they are to the test request. Run with the cookie store and a session store.
test_request_session_and_flash_read_as_the_servers(Config) ->
    Session = #{user_id => 42, role => admin, ~"open" => true},
    Flash = #{notice => saved, ~"left" => null},
    Write = fun(Put, Map) ->
        maps:fold(fun(K, V, Req) -> Put(Req, K, V) end, arizona_test:request(), Map)
    end,
    WithSession = Write(fun arizona_req:put_session/3, Session),
    ok = arizona_req:commit_session(WithSession),
    Written = [WithSession, Write(fun arizona_req:put_flash/3, Flash)],
    Cookies = [
        [Name, $=, Value]
     || Req <- Written, {Name, Value, _} <:- arizona_req:resp_cookies(Req)
    ],
    ?assertEqual(2, length(Cookies)),
    Line = iolist_to_binary(lists:join(~"; ", Cookies)),
    Real = described(Config, ~"/described/1", [{~"cookie", Line}], <<>>),
    Test = arizona_request_echo_controller:describe(
        arizona_test:request(#{session => Session, flash => Flash})
    ),
    Read = [session, flash, has_session_id, sets_cookies],
    ?assertMatch(#{session := #{~"user_id" := 42}, flash := #{~"notice" := ~"saved"}}, Test),
    ?assertMatch(#{sets_cookies := [_]}, Test),
    ?assertEqual(maps:with(Read, Real), maps:with(Read, Test)).

described(Config, Target, Headers, Body) ->
    {200, _, Reply} = arizona_wire_client:request(
        ?config(port, Config), ~"POST", Target, Headers, Body
    ),
    binary_to_term(Reply).

%% Routes match without them, and only a page load then goes to the page's one URL.
empty_segments_and_trailing_slash_are_ignored(Config) ->
    ?assertMatch({200, _, ~"ECHO_GET"}, req(Config, ~"GET", ~"//echo/", [])),
    ?assertMatch({404, _, _}, req(Config, ~"GET", ~"//no//such/", [])),
    Sock = live_socket(Config, ~"//"),
    ok = navigate(Sock, ~"navigate", ~"//items//navtest/"),
    {text, Resp} = arizona_wire_client:ws_recv(Sock),
    ?assertMatch(#{~"o" := [[?OP_REPLACE, _, _]]}, json:decode(Resp)),
    ?assertNotEqual(nomatch, binary:match(Resp, ~"navtest")),
    ok = arizona_wire_client:ws_close(Sock).

%% The query string goes along byte for byte, which needs the adapter to pass it as
%% the client sent it (`qs` of `arizona_req:new/3`). Each target is followed: it is
%% the page, with the same bindings.
page_load_is_redirected_to_the_declared_path(Config) ->
    [
        begin
            {308, Headers, <<>>} = req(Config, Method, Path, []),
            ?assertEqual({Method, Path, Location}, {Method, Path, header(~"location", Headers)}),
            ?assertEqual(~"no-cache", header(~"cache-control", Headers)),
            ?assertMatch({200, _, _}, req(Config, Method, Location, []))
        end
     || Method <- [~"GET", ~"HEAD"],
        {Path, Location} <:- [
            {~"/items/x/", ~"/items/x"},
            {~"//items//x", ~"/items/x"},
            {~"/items/x/?b=%2F&a=+&c", ~"/items/x?b=%2F&a=+&c"},
            {~"/octets/%FF/", ~"/octets/%FF"},
            {~"/slash/x", ~"/slash/x/"},
            {~"//slash//x//", ~"/slash/x/"},
            {~"/slash/x?b=%2F&a=+&c", ~"/slash/x/?b=%2F&a=+&c"},
            {~"//tail", ~"/tail"},
            {~"/tail//a/", ~"/tail/a/"}
        ]
    ],
    [
        ?assertMatch({Path, {200, _, _}}, {Path, req(Config, ~"GET", Path, [])})
     || Path <- [~"/", ~"/items/x", ~"/slash/x/", ~"/tail", ~"/tail/", ~"/tail/a", ~"/tail/a/"]
    ],
    {308, ToItem, _} = req(Config, ~"GET", ~"//slash/a%2Fb", []),
    {200, _, Item} = req(Config, ~"GET", header(~"location", ToItem), []),
    ?assertEqual(~"a/b", rendered(~"Item", Item)),
    [
        begin
            {308, ToRaw, _} = req(Config, ~"GET", <<"//octets/", Escaped/binary, "/">>, []),
            {200, Page, _} = req(Config, ~"GET", header(~"location", ToRaw), []),
            ?assertEqual({Escaped, binary:encode_hex(Raw)}, {Escaped, header(~"x-raw", Page)})
        end
     || {Escaped, Raw} <:- [{~"%FF", <<255>>}, {~"%G1", ~"%G1"}, {~"%2F", ~"/"}]
    ],
    %% A gate does not run for the spelling, only for the page.
    {308, Gated, _} = req(Config, ~"GET", ~"/halt_redirect/", []),
    ?assertEqual(~"/halt_redirect", header(~"location", Gated)),
    ?assertEqual([], cookies(~"gate", Gated)),
    %% The route's response transforms do apply.
    {308, Secured, _} = req(Config, ~"GET", ~"/slash_secured", []),
    ?assertEqual(~"nosniff", header(~"x-content-type-options", Secured)).

%% Another spelling of any other route's path is answered by the route itself.
only_a_page_load_is_redirected(Config) ->
    ?assertMatch({200, _, ~"ECHO_GET"}, req(Config, ~"GET", ~"//echo/", [])),
    ?assertMatch({405, _, _}, req(Config, ~"POST", ~"/items/x/", [])),
    ?assertMatch({204, _, <<>>}, req(Config, ~"OPTIONS", ~"/slash_secured", [])),
    ?assertMatch({200, _, ~"asset-bytes"}, req(Config, ~"GET", ~"//files//app.txt", [])).

%% `/first/me` is declared before `/first/:id`; both match `/first/me`.
first_declared_route_wins(Config) ->
    ?assertMatch({200, _, ~"FIRST_LITERAL"}, req(Config, ~"GET", ~"/first/me", [])),
    ?assertMatch({200, _, ~"FIRST_PARAM"}, req(Config, ~"GET", ~"/first/other", [])).

wildcard_matches_zero_and_many_segments(Config) ->
    [
        ?assertMatch({200, _, ~"WILDCARD"}, req(Config, ~"GET", Path, []))
     || Path <- [~"/wc", ~"/wc/a", ~"/wc/a/b/c"]
    ],
    ?assertMatch({404, _, _}, req(Config, ~"GET", ~"/wcx", [])).

%% Starting a listener under a running one's name fails, and the running one
%% keeps serving its own routes.
duplicate_start_keeps_the_running_listener(Config) ->
    Driver = ?config(driver, Config),
    Result =
        try arizona_conformance_driver:start(Driver, conformance_main, [], #{}) of
            Started -> Started
        catch
            Class:Reason -> {raised, Class, Reason}
        end,
    ?assertNotMatch({ok, _}, Result),
    ?assertMatch({200, _, _}, req(Config, ~"GET", ~"/", [])).

%% A route no request can reach is a configuration error, refused at start.
fully_shadowed_route_fails_to_start(Config) ->
    Driver = ?config(driver, Config),
    Routes = [
        {get, ~"/sh/:id", arizona_state_echo_controller, #{state => #{marker => ~"A"}}},
        {get, ~"/sh/x", arizona_state_echo_controller, #{state => #{marker => ~"B"}}}
    ],
    Result =
        try arizona_conformance_driver:start(Driver, conformance_shadowed, Routes, #{}) of
            Started -> Started
        catch
            Class:Reason -> {raised, Class, Reason}
        end,
    case Result of
        {ok, _Port} ->
            ok = arizona_conformance_driver:stop(Driver, conformance_shadowed),
            ct:fail({shadowed_route_accepted, Routes});
        {error, _} ->
            ok;
        {raised, _, _} ->
            ok
    end.

%% A gate the adapter would not run must not start: hooks of no known shape, and
%% hooks on a route kind that has no events.
bad_on_event_fails_to_start(Config) ->
    Driver = ?config(driver, Config),
    Hooks = [{arizona_event_gate, check_admin}],
    [
        ?assertEqual(
            refused,
            try
                {ok, _Port} = arizona_conformance_driver:start(
                    Driver, conformance_bad_on_event, [Route], #{}
                ),
                ok = arizona_conformance_driver:stop(Driver, conformance_bad_on_event),
                {accepted, Route}
            catch
                error:{bad_on_event, _} -> refused;
                error:{on_event_not_live, _, _} -> refused
            end
        )
     || Route <- [
            {live, ~"/p", arizona_crashable, #{on_event => hd(Hooks)}},
            {post, ~"/p", arizona_state_echo_controller, #{on_event => Hooks}},
            {asset, ~"/p", {dir, "."}, #{on_event => Hooks}},
            {ws, ~"/p", #{on_event => Hooks}}
        ]
    ].

%% A login gate on a route that runs no steps would be accepted and never called.
steps_on_a_route_that_runs_none_fail_to_start(Config) ->
    Driver = ?config(driver, Config),
    Opts = #{middlewares => [{my_auth, require_admin}]},
    [
        ?assertEqual(
            refused,
            try
                arizona_conformance_driver:start(
                    Driver, conformance_middlewares_not_run, [Route], #{}
                )
            of
                {ok, _Port} ->
                    ok = arizona_conformance_driver:stop(Driver, conformance_middlewares_not_run),
                    {accepted, Route};
                {error, _} ->
                    refused
            catch
                error:{middlewares_not_run, _, _, _} -> refused
            end
        )
     || Route <- [{ws, ~"/p", Opts}, {asset, ~"/p", {dir, "."}, Opts}]
    ].

%% An `mcp` or `reload` route is served by an adapter that has the kind and
%% refused at start, naming it, by one that does not -- never accepted and then
%% answered with something else.
capability_routes_are_served_or_refused(Config) ->
    Driver = ?config(driver, Config),
    Cases = [
        {reload, [{reload, ~"/cap/reload", #{}}], ~"/cap/reload"},
        {mcp, [arizona_dev_mcp:route(~"/cap/mcp")], {mcp, ~"/cap/mcp"}},
        %% Only a page load is redirected to the declared path.
        {reload, [{reload, ~"/cap/reload", #{}}], ~"//cap/reload/"},
        {mcp, [arizona_dev_mcp:route(~"/cap/mcp")], {mcp, ~"//cap/mcp/"}}
    ],
    [capability_route(Driver, Kind, Routes, Probe) || {Kind, Routes, Probe} <- Cases],
    ok.

capability_route(Driver, Kind, Routes, Probe) ->
    Name = conformance_capability,
    case arizona_conformance_driver:supports_route(Driver, Kind) of
        true ->
            {ok, Port} = arizona_conformance_driver:start(Driver, Name, Routes, #{}),
            try
                ok = probe_capability(Port, Probe)
            after
                ok = arizona_conformance_driver:stop(Driver, Name)
            end;
        false ->
            ?assertError(
                {unsupported_route, Kind, _},
                arizona_conformance_driver:start(Driver, Name, Routes, #{})
            )
    end.

%% The MCP route answers an `initialize` POST with a session, and that session's
%% GET opens its server-to-client event stream (a controller `loop` reply).
probe_capability(Port, {mcp, Path}) ->
    Init = json:encode(#{
        ~"jsonrpc" => ~"2.0",
        ~"id" => 1,
        ~"method" => ~"initialize",
        ~"params" => #{
            ~"protocolVersion" => ~"2025-06-18",
            ~"capabilities" => #{},
            ~"clientInfo" => #{~"name" => ~"conformance", ~"version" => ~"1"}
        }
    }),
    {200, Headers, Body} = arizona_wire_client:request(
        Port,
        ~"POST",
        Path,
        [
            {~"content-type", ~"application/json"},
            {~"accept", ~"application/json, text/event-stream"}
        ],
        Init
    ),
    SessionId = arizona_wire_client:header(~"mcp-session-id", Headers),
    ?assert(is_binary(SessionId)),
    ?assertMatch(#{~"id" := 1, ~"result" := #{~"protocolVersion" := _}}, json:decode(Body)),
    {ok, Sock} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
    try
        ok = gen_tcp:send(Sock, [
            ~"GET ",
            Path,
            ~" HTTP/1.1\r\nhost: localhost\r\naccept: text/event-stream\r\nmcp-session-id: ",
            SessionId,
            ~"\r\n\r\n"
        ]),
        Head = recv_until(Sock, ~"\r\n\r\n", <<>>),
        ?assertMatch(<<"HTTP/1.1 200", _/binary>>, Head),
        ?assertNotEqual(nomatch, binary:match(string:lowercase(Head), ~"text/event-stream"))
    after
        gen_tcp:close(Sock)
    end;
%% The reload route is an event stream that stays open: a reloader broadcast
%% must arrive on it as a `reload` event.
probe_capability(Port, Path) ->
    {ok, Sock} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
    try
        ok = gen_tcp:send(Sock, [
            ~"GET ", Path, ~" HTTP/1.1\r\nhost: localhost\r\n\r\n"
        ]),
        Head = recv_until(Sock, ~"\r\n\r\n", <<>>),
        ?assertMatch(<<"HTTP/1.1 200", _/binary>>, Head),
        ?assertNotEqual(nomatch, binary:match(string:lowercase(Head), ~"text/event-stream")),
        %% The stream joins the reloader topic as it opens; a broadcast before
        %% that would be missed, so keep broadcasting until one lands.
        ?assertNotEqual(nomatch, binary:match(await_reload_event(Sock, 50), ~"event: reload"))
    after
        gen_tcp:close(Sock)
    end.

await_reload_event(_Sock, 0) ->
    ct:fail(no_reload_event);
await_reload_event(Sock, Tries) ->
    ok = arizona_reloader:broadcast(),
    case gen_tcp:recv(Sock, 0, 100) of
        {ok, Data} -> Data;
        {error, timeout} -> await_reload_event(Sock, Tries - 1)
    end.

recv_until(Sock, Marker, Acc) ->
    case binary:match(Acc, Marker) of
        nomatch ->
            {ok, Data} = gen_tcp:recv(Sock, 0, 5000),
            recv_until(Sock, Marker, <<Acc/binary, Data/binary>>);
        _Found ->
            Acc
    end.

%% --------------------------------------------------------------------
%% Assets
%% --------------------------------------------------------------------

asset_get_serves_the_file(Config) ->
    ?assertMatch({200, _, ~"asset-bytes"}, req(Config, ~"GET", ~"/files/app.txt", [])).

asset_head_has_no_body(Config) ->
    {200, Headers, <<>>} = req(Config, ~"HEAD", ~"/files/app.txt", []),
    ?assertEqual(~"11", header(~"content-length", Headers)).

asset_answers_post_with_405(Config) ->
    {405, Headers, _} = req(Config, ~"POST", ~"/files/app.txt", []),
    ?assertEqual(~"GET, HEAD", header(~"allow", Headers)).

asset_missing_file_is_404(Config) ->
    ?assertMatch({404, _, _}, req(Config, ~"GET", ~"/files/missing.txt", [])).

%% A segment that is not UTF-8 names no file here: a missing file, not an error.
asset_missing_non_utf8_file_is_404(Config) ->
    [
        ?assertMatch({404, _, _}, req(Config, ~"GET", Path, []))
     || Path <- [~"/files/%FF", ~"/files/a%FFb.txt", ~"/files/caf%C3%A9"]
    ].

%% A file whose extension is not UTF-8 is served, with no type of its own.
asset_extension_that_is_not_utf8_is_octet_stream(Config) ->
    {200, Headers, Body} = req(Config, ~"GET", ~"/files/a.%FF%FE", []),
    ?assertEqual(~"ext-bytes", Body),
    ?assertEqual(~"application/octet-stream", header(~"content-type", Headers)).

%% `secret.txt` sits one level above the asset dir; no spelling of `..` may
%% reach it, nor its absolute path in one segment, nor a NUL ending a name early.
asset_traversal_is_not_served(Config) ->
    Secret = filename:join(filename:dirname(?config(asset_dir, Config)), "secret.txt"),
    [
        ?assertMatch(
            {Status, _, Body} when
                Status >= 400 andalso Status < 500 andalso Body =/= ~"top-secret-bytes",
            req(Config, ~"GET", Path, [])
        )
     || Path <- [
            ~"/files/../secret.txt",
            ~"/files/%2e%2e/secret.txt",
            ~"/files/%2E%2E%2Fsecret.txt",
            ~"/files/..%2fsecret.txt",
            ~"/files/..%5Csecret.txt",
            <<"/files/", (escape_segment(Secret))/binary>>,
            ~"/files/app.txt%00.png",
            ~"/files/..%2Fsecret.txt%00",
            ~"/files/%2e%2e%2fsecret.txt%FF",
            ~"/files/%2e%2e%2fsecret.txt%G1"
        ]
    ],
    ok.

%% `leak.txt` is a symlink inside the asset dir to the file above it.
asset_symlink_escape_is_not_served(Config) ->
    ?assertMatch(
        {Status, _, Body} when
            Status >= 400 andalso Status < 500 andalso Body =/= ~"top-secret-bytes",
        req(Config, ~"GET", ~"/files/leak.txt", [])
    ).

%% `assets2` shares the asset dir's name as a prefix but is not inside it.
asset_symlink_into_a_prefix_sibling_is_not_served(Config) ->
    ?assertMatch(
        {Status, _, Body} when
            Status >= 400 andalso Status < 500 andalso Body =/= ~"top-secret-bytes",
        req(Config, ~"GET", ~"/files/sib.txt", [])
    ).

%% Every spelling of a guarded path is the guard's, whichever of the two is written with
%% escapes; one whose escaped slash keeps it from the guard names no file.
asset_leaves_a_guarded_file_to_its_guard(Config) ->
    [
        begin
            {200, _, Body} = req(Config, ~"GET", Path, []),
            ?assertNotEqual({Path, nomatch}, {Path, binary:match(Body, ~"GUARDED")})
        end
     || Path <- [
            ~"/files/members+/r.txt",
            ~"/files/%6dembers+/r.txt",
            ~"/files/members%2B/r.txt",
            ~"/files/./members+/r.txt",
            ~"/files/%2e/members+/%72.txt",
            ~"/files/my%20docs/r.txt",
            ~"/files/m%79%20docs/r.txt",
            ~"/files/at@home/r.txt"
        ]
    ],
    [
        ?assertMatch({Path, {404, _, _}}, {Path, req(Config, ~"GET", Path, [])})
     || Path <- [
            ~"/files/members+%2Fr.txt",
            ~"/files/%2E%2Fmembers+/r.txt",
            ~"/files/my%20docs%2Fr.txt",
            ~"/files/x/../members+/r.txt"
        ]
    ].

asset_serves_an_escaped_name(Config) ->
    ?assertMatch({200, _, ~"asset-bytes"}, req(Config, ~"GET", ~"/files/%61pp%2Etxt", [])).

%% A server may keep a file for `cache_ttl_ms`, and need not: its new content shows once
%% the time is over. Nothing is said of a request in between.
asset_cache_ttl_ms_ends(Config) ->
    File = filename:join(?config(asset_dir, Config), "changing.txt"),
    Get = fun() -> req(Config, ~"GET", ~"/cached_files/changing.txt", []) end,
    ok = file:write_file(File, ~"old"),
    ?assertMatch({200, _, ~"old"}, Get()),
    ?assertMatch({200, _, ~"old"}, Get()),
    ok = file:write_file(File, ~"changed"),
    ok = timer:sleep(2 * ?CACHE_TTL_MS),
    ?assertMatch({200, _, ~"changed"}, Get()).

asset_cache_control_rides_a_200(Config) ->
    {200, Headers, _} = req(Config, ~"GET", ~"/files/app.txt", []),
    ?assertEqual(?CACHE_CONTROL, header(~"cache-control", Headers)).

%% The log says which kind and where, and nothing of the value, whoever writes the line: the
%% server, its adapter or core.
crash_log_holds_no_value(Config) ->
    Seen = [
        {<<Path/binary, (atom_to_binary(Kind))/binary>>, value_error_log(Config, Path, Kind)}
     || Path <- [~"/value_error/", ~"/value_error_page/"],
        {Kind, _Reason} <- arizona_value_errors:kinds()
    ],
    %% All at once, so that one run names every kind an adapter lacks.
    ?assertEqual([], [Path || {Path, Log} <- Seen, binary:match(Log, ~"my_app_form") =:= nomatch]),
    ?assertEqual([], [
        Path
     || {Path, Log} <- Seen, binary:match(Log, arizona_value_errors:secrets()) =/= nomatch
    ]).

value_error_log(Config, Path, Kind) ->
    logged(fun() ->
        {500, _, Body} = req(Config, ~"GET", <<Path/binary, (atom_to_binary(Kind))/binary>>, []),
        ?assertEqual(nomatch, binary:match(iolist_to_binary(Body), ~"S3CRET"))
    end).

%% Every event at every level that `Fun` causes, as text, bytes shown as text too.
logged(Fun) ->
    ok = logger:add_handler(?MODULE, arizona_test_log_handler, #{
        level => all, config => #{pid => self()}
    }),
    try
        Fun(),
        unicode:characters_to_binary([io_lib:format("~0tp~n~0ts", [E, texts(E)]) || E <- events()])
    after
        ok = logger:remove_handler(?MODULE)
    end.

events() ->
    receive
        {arizona_test_log_handler, Event} -> [Event | events()]
    after 200 -> []
    end.

%% A string that `~p` would write as a list of numbers.
texts(#{msg := {Format, Args}}) when is_list(Args) -> io_lib:format("~0tp", [{Format, Args}]);
texts(_Event) -> ~"".

asset_client_files_are_revalidated(Config) ->
    {200, Headers, _} = req(Config, ~"GET", ~"/client/arizona.min.js", []),
    ?assertEqual(~"no-cache", header(~"cache-control", Headers)).

%% --------------------------------------------------------------------
%% CSRF
%% --------------------------------------------------------------------

cross_origin_post_is_403(Config) ->
    ?assertMatch({403, _, _}, req(Config, ~"POST", ~"/csrf", [{~"origin", ?EVIL}])).

same_origin_post_is_allowed(Config) ->
    ?assertMatch(
        {200, _, ~"users#create"},
        req(Config, ~"POST", ~"/csrf", [{~"origin", same_origin(~"http", Config)}])
    ).

%% An HTTP/2 request names its authority in a pseudo-header and usually has no `host`
%% field, which the Origin check reads. The authority names a port only when it is not
%% the scheme's default.
http2_origin_is_compared_with_the_authority(Config) ->
    case http2(Config) of
        [http2] -> http2_origins(Config);
        [] -> {skip, {unsupported_protocol, http2}}
    end.

http2_origins(Config) ->
    {ok, _} = application:ensure_all_started(gun),
    {ok, Conn} = gun:open("localhost", ?config(port, Config), #{protocols => [http2]}),
    {ok, http2} = gun:await_up(Conn, 5000),
    Post = fun(Headers) ->
        Stream = gun:post(Conn, ~"/csrf", Headers, ~""),
        {response, _IsFin, Status, _} = gun:await(Conn, Stream, 5000),
        Status
    end,
    try
        ?assertEqual(200, Post([{~"origin", same_origin(~"http", Config)}])),
        ?assertEqual(403, Post([{~"origin", ?EVIL}])),
        ?assertEqual(403, Post([{~"origin", ~"http://localhost"}])),
        %% gun sends a `host` header as the request's `:authority`.
        Default = {~"host", ~"app.example"},
        ?assertEqual(200, Post([Default, {~"origin", ~"http://app.example"}])),
        ?assertEqual(403, Post([Default, {~"origin", ?EVIL}]))
    after
        ok = gun:close(Conn)
    end.

post_without_origin_is_allowed(Config) ->
    ?assertMatch({200, _, ~"users#create"}, req(Config, ~"POST", ~"/csrf", [])).

null_origin_is_403(Config) ->
    ?assertMatch({403, _, _}, req(Config, ~"POST", ~"/csrf", [{~"origin", ~"null"}])).

check_origin_false_accepts_cross_origin(Config) ->
    ?assertMatch(
        {200, _, ~"users#create"}, req(Config, ~"POST", ~"/csrf_open", [{~"origin", ?EVIL}])
    ).

csrf_origins_allowlist_accepts(Config) ->
    ?assertMatch({403, _, _}, req(Config, ~"POST", ~"/csrf", [{~"origin", ?TRUSTED}])),
    ok = application:set_env(arizona, csrf_origins, [?TRUSTED]),
    try
        ?assertMatch(
            {200, _, ~"users#create"}, req(Config, ~"POST", ~"/csrf", [{~"origin", ?TRUSTED}])
        ),
        ?assertMatch({403, _, _}, req(Config, ~"POST", ~"/csrf", [{~"origin", ?EVIL}]))
    after
        ok = application:unset_env(arizona, csrf_origins)
    end.

%% Behind a TLS-terminating proxy the page is https, so a plain-http page on
%% the same authority is a different origin.
forwarded_https_demands_an_https_origin(Config) ->
    Https = [{~"x-forwarded-proto", ~"https"}],
    ?assertMatch(
        {403, _, _},
        req(Config, ~"POST", ~"/csrf", [{~"origin", same_origin(~"http", Config)} | Https])
    ),
    ?assertMatch(
        {200, _, ~"users#create"},
        req(Config, ~"POST", ~"/csrf", [{~"origin", same_origin(~"https", Config)} | Https])
    ).

cross_origin_ws_upgrade_is_403(Config) ->
    ?assertMatch({403, _}, upgrade_head(Config, ~"/", [{~"origin", ?EVIL}])),
    ?assertMatch(
        {101, _}, upgrade_head(Config, ~"/", [{~"origin", same_origin(~"http", Config)}])
    ).

%% --------------------------------------------------------------------
%% CORS
%% --------------------------------------------------------------------

cors_preflight_is_204_with_allow_origin(Config) ->
    {204, Headers, <<>>} = req(Config, ~"OPTIONS", ~"/cors_api", [
        {~"origin", ?TRUSTED}, {~"access-control-request-method", ~"POST"}
    ]),
    ?assertEqual(?TRUSTED, header(~"access-control-allow-origin", Headers)),
    %% `headers => reflect` allows the request headers the preflight asks for.
    {204, Reflected, <<>>} = req(Config, ~"OPTIONS", ~"/cors_api", [
        {~"origin", ?TRUSTED},
        {~"access-control-request-method", ~"POST"},
        {~"access-control-request-headers", ~"az-fetch-seq"}
    ]),
    ?assertEqual(~"az-fetch-seq", header(~"access-control-allow-headers", Reflected)),
    %% An origin the transform does not serve gets no grant.
    {204, Denied, <<>>} = req(Config, ~"OPTIONS", ~"/cors_api", [
        {~"origin", ?EVIL}, {~"access-control-request-method", ~"POST"}
    ]),
    ?assertEqual(undefined, header(~"access-control-allow-origin", Denied)).

cors_plain_options_is_204_with_allow(Config) ->
    {204, Headers, <<>>} = req(Config, ~"OPTIONS", ~"/cors_api", []),
    ?assertEqual(~"OPTIONS, POST", header(~"allow", Headers)).

cors_405_lists_options(Config) ->
    {405, Headers, _} = req(Config, ~"PUT", ~"/cors_api", []),
    ?assertEqual(~"OPTIONS, POST", header(~"allow", Headers)).

%% An `access-control-expose-headers` the action set is the action's: the transform,
%% which did run (the origin is granted), does not send its own beside it.
cors_keeps_an_action_expose_header(Config) ->
    {200, Headers, ~"own"} = req(Config, ~"POST", ~"/cors_own", [{~"origin", ?TRUSTED}]),
    ?assertEqual(?TRUSTED, header(~"access-control-allow-origin", Headers)),
    ?assertEqual(
        [~"x-mine"], arizona_wire_client:headers(~"access-control-expose-headers", Headers)
    ).

%% `expose` lists the response headers a cross-origin script may read, on the
%% actual response to an allowed origin only: not to another origin, and not on
%% the preflight.
cors_response_exposes_its_listed_headers(Config) ->
    Exposed = fun(Headers) -> header(~"access-control-expose-headers", Headers) end,
    {_, Allowed, _} = req(Config, ~"POST", ~"/cors_api", [{~"origin", ?TRUSTED}]),
    ?assertEqual(?TRUSTED, header(~"access-control-allow-origin", Allowed)),
    ?assertEqual(~"x-probe, x-other", Exposed(Allowed)),
    {_, Denied, _} = req(Config, ~"POST", ~"/cors_api", [{~"origin", ?EVIL}]),
    ?assertEqual(undefined, Exposed(Denied)),
    {204, Preflight, <<>>} = req(Config, ~"OPTIONS", ~"/cors_api", [
        {~"origin", ?TRUSTED}, {~"access-control-request-method", ~"POST"}
    ]),
    ?assertEqual(undefined, Exposed(Preflight)).

%% --------------------------------------------------------------------
%% Halts
%% --------------------------------------------------------------------

halt_redirect_carries_location_and_cookie(Config) ->
    {303, Headers, _} = req(Config, ~"GET", ~"/halt_redirect", []),
    ?assertEqual(~"/login", header(~"location", Headers)),
    ?assertMatch([<<"gate=seen", _/binary>>], cookies(~"gate", Headers)).

bare_halt_is_403(Config) ->
    ?assertMatch({403, _, _}, req(Config, ~"GET", ~"/bare_halt", [])).

halt_with_status_uses_that_status(Config) ->
    ?assertMatch({401, _, _}, req(Config, ~"GET", ~"/halt_status", [])).

ws_upgrade_halted_by_redirect_gets_the_redirect(Config) ->
    {303, Headers} = upgrade_head(Config, ~"/halt_redirect", []),
    ?assertEqual(~"/login", header(~"location", Headers)),
    ?assertMatch([<<"gate=seen", _/binary>>], cookies(~"gate", Headers)).

%% A client that asked (`_az_refusal=1`) hears a refusal as a close code, whatever
%% it is: a redirect, a status, a bare halt.
ws_refusal_asked_for_closes_4502(Config) ->
    [
        begin
            {ok, Sock} = refusal_connect(Config, Path),
            %% The frame a browser sends as the socket opens is on its way meanwhile.
            _MayBeClosed = arizona_wire_client:ws_send_json(Sock, [~"cached_fps", []]),
            ?assertMatch(
                {Path, {close, 4502, _}}, {Path, arizona_wire_client:ws_recv(Sock)}
            ),
            ok = arizona_wire_client:ws_close(Sock)
        end
     || Path <- [~"/halt_redirect", ~"/halt_status", ~"/bare_halt"]
    ].

%% What the halt stashed rides the `101` as it rides the plain answer.
ws_refusal_keeps_the_halt_cookies(Config) ->
    {101, Gate} = refusal_head(Config, ~"/halt_redirect", []),
    ?assertMatch([<<"gate=seen", _/binary>>], cookies(~"gate", Gate)),
    ?assertEqual(undefined, header(~"location", Gate)),
    {101, Flash} = refusal_head(Config, ~"/set_flash", []),
    ?assertMatch([<<"az_flash=", _, _/binary>>], cookies(~"az_flash", Flash)),
    {101, Session} = refusal_head(Config, ~"/halt_session", []),
    ?assertEqual(#{~"seen" => ~"refused"}, arizona_session:decode(session_value(Session))).

ws_refusal_starts_no_page(Config) ->
    true = register(?REFUSAL_WATCHER, self()),
    {ok, Sock} = refusal_connect(Config, ~"/halt_watched"),
    ?assertMatch({close, 4502, _}, arizona_wire_client:ws_recv(Sock)),
    ?assertEqual(
        nothing,
        receive
            mounted -> mounted
        after 100 -> nothing
        end
    ),
    true = unregister(?REFUSAL_WATCHER),
    ok = arizona_wire_client:ws_close(Sock).

%% `408`, `429` and a `5xx` say to come back later: the client goes on retrying.
ws_refusal_that_may_pass_keeps_its_status(Config) ->
    ?assertMatch({503, _}, refusal_head(Config, ~"/halt_unavailable", [])),
    ?assertMatch({429, _}, refusal_head(Config, ~"/halt_busy", [])),
    ?assertMatch({408, _}, refusal_head(Config, ~"/halt_timeout", [])).

%% No middleware answered: a node of a rolling deploy may not know the route yet.
ws_refusal_is_not_an_unknown_path(Config) ->
    ?assertMatch({404, _}, refusal_head(Config, ~"/no/such/route", [])),
    ?assertMatch({404, _}, refusal_head(Config, ~"/echo", [])).

%% The flag is any client's to send, so it opens nothing to another origin.
ws_refusal_of_a_cross_origin_upgrade_keeps_its_status(Config) ->
    Evil = [{~"origin", ?EVIL}],
    ?assertMatch({403, _}, refusal_head(Config, ~"/", Evil)),
    ?assertMatch({403, _}, refusal_head(Config, ~"/halt_redirect", Evil)),
    Same = [{~"origin", same_origin(~"http", Config)}],
    ?assertMatch({101, _}, refusal_head(Config, ~"/halt_redirect", Same)).

ws_refusal_asked_for_refuses_nothing_itself(Config) ->
    {ok, Sock} = refusal_connect(Config, ~"/"),
    ?assertMatch({text, _}, arizona_wire_client:ws_recv(Sock)),
    ok = arizona_wire_client:ws_close(Sock).

%% --------------------------------------------------------------------
%% Session / flash
%% --------------------------------------------------------------------

controller_session_write_sets_a_decodable_cookie(Config) ->
    {200, Headers, _} = req(Config, ~"POST", ~"/session_write", []),
    ?assertEqual(#{~"user_id" => ~"u42"}, arizona_session:decode(session_value(Headers))).

controller_session_clear_sends_a_clearing_cookie(Config) ->
    Session = arizona_session:encode(#{~"user_id" => ~"u1"}),
    {200, Headers, _} = req(Config, ~"POST", ~"/session_clear", [
        {~"cookie", <<"az_session=", Session/binary>>}
    ]),
    ?assertMatch([<<"az_session=;", _/binary>>], cookies(~"az_session", Headers)).

flash_round_trips_through_a_redirect(Config) ->
    {303, Headers, _} = req(Config, ~"GET", ~"/set_flash", []),
    ?assertEqual(~"/show_flash", header(~"location", Headers)),
    [SetCookie] = cookies(~"az_flash", Headers),
    [Pair | _] = binary:split(SetCookie, ~";"),
    ?assertNotEqual(~"az_flash=", Pair),
    %% A redirect to the declared path leaves the message for the page.
    {308, Moved, _} = req(Config, ~"GET", ~"/show_flash/", [{~"cookie", Pair}]),
    ?assertEqual([], cookies(~"az_flash", Moved)),
    {200, _, Body} = req(Config, ~"GET", ~"/show_flash", [{~"cookie", Pair}]),
    ?assertEqual(~"flashed", rendered(~"Status", Body)),
    {200, _, Plain} = req(Config, ~"GET", ~"/show_flash", []),
    ?assertEqual(~"none", rendered(~"Status", Plain)).

ws_upgrade_carries_middleware_cookie_and_session(Config) ->
    {101, Headers} = upgrade_head(Config, ~"/upgrade_writes", []),
    ?assertMatch([<<"probe=ws", _/binary>>], cookies(~"probe", Headers)),
    ?assertEqual(#{~"seen" => ~"ws"}, arizona_session:decode(session_value(Headers))).

%% A browser keeps the last `Set-Cookie` for a name, so a cookie written twice
%% must go out in the order it was written.
cookie_written_twice_sends_its_latest_value_last(Config) ->
    {200, Headers, _} = req(Config, ~"GET", ~"/cookie_twice", []),
    ?assertMatch(
        [<<"theme=dark", _/binary>>, <<"theme=light", _/binary>>], cookies(~"theme", Headers)
    ).

store_session_write_lands_in_the_store(Config) ->
    Id = seed_stored_session(),
    {200, Headers, _} = req(Config, ~"POST", ~"/session_write", [stored_cookie(Id)]),
    ?assertEqual({ok, Id}, arizona_session:decode_id(session_value(Headers))),
    ?assertMatch({ok, #{~"user_id" := ~"u42"}}, arizona_session_store_ets:get(Id)),
    %% The same through a WS upgrade: committed by the 101.
    Id2 = seed_stored_session(),
    {101, _} = upgrade_head(Config, ~"/upgrade_session", [stored_cookie(Id2)]),
    ?assertMatch(
        {ok, #{~"user_id" := ~"u1", ~"seen" := ~"ws"}}, arizona_session_store_ets:get(Id2)
    ).

store_session_clear_deletes_the_entry(Config) ->
    Id = seed_stored_session(),
    {200, Headers, _} = req(Config, ~"POST", ~"/session_clear", [stored_cookie(Id)]),
    ?assertMatch([<<"az_session=;", _/binary>>], cookies(~"az_session", Headers)),
    ?assertEqual(no_session, arizona_session_store_ets:get(Id)).

store_session_written_by_a_refusal_lands_in_the_store(Config) ->
    Id = seed_stored_session(),
    {101, _} = refusal_head(Config, ~"/halt_session", [stored_cookie(Id)]),
    ?assertMatch(
        {ok, #{~"user_id" := ~"u1", ~"seen" := ~"refused"}}, arizona_session_store_ets:get(Id)
    ).

%% With the store down the gate sees an empty session and redirects, which says
%% nothing about the user: the client goes on retrying.
store_outage_is_not_a_refusal(Config) ->
    Id = seed_stored_session(),
    ok = application:set_env(arizona, session_store, arizona_failing_session_store),
    try
        ?assertMatch({302, _}, refusal_head(Config, ~"/halt_signed_out", [stored_cookie(Id)]))
    after
        ok = application:set_env(arizona, session_store, arizona_session_store_ets)
    end,
    ok = arizona_session_store_ets:delete(Id),
    ?assertMatch({101, _}, refusal_head(Config, ~"/halt_signed_out", [stored_cookie(Id)])).

seed_stored_session() ->
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"user_id" => ~"u1"}, arizona_session:max_age()),
    Id.

stored_cookie(Id) ->
    {Name, Value, _Opts} = arizona_session:set_cookie_id(Id),
    {~"cookie", <<Name/binary, "=", Value/binary>>}.

%% --------------------------------------------------------------------
%% WebSocket
%% --------------------------------------------------------------------

ws_upgrade_to_live_path_opens_with_names(Config) ->
    {ok, Sock} = ws_connect(Config, ~"/"),
    {text, Frame} = arizona_wire_client:ws_recv(Sock),
    ?assertMatch(#{~"a" := Names} when is_list(Names), json:decode(Frame)),
    ok = arizona_wire_client:ws_close(Sock).

ws_upgrade_to_unknown_path_is_404(Config) ->
    ?assertMatch({404, _}, upgrade_head(Config, ~"/no/such/route", [])),
    %% A real path that is not a live route is no target either.
    ?assertMatch({404, _}, upgrade_head(Config, ~"/echo", [])).

%% Another spelling of a page's path is that page, on every way in.
live_page_answers_an_escaped_path(Config) ->
    {200, _, Body} = req(Config, ~"GET", ~"/%69tems/./escaped", []),
    ?assertNotEqual(nomatch, binary:match(Body, ~"escaped")),
    %% `_az_path` is query-decoded first: `%2569` is the escape `%69`.
    ?assertMatch({101, _}, upgrade_head(Config, ~"/%2569tems/x", [])),
    ?assertMatch({101, _}, upgrade_head(Config, ~"./items/x", [])),
    %% How the socket writes a path that starts with two slashes; a native client
    %% dials it as sent.
    ?assertMatch({101, _}, upgrade_head(Config, ~"/.//items/x", [])),
    Sock = live_socket(Config, ~"/"),
    ok = navigate(Sock, ~"navigate", ~"/%69tems/navtest"),
    {text, Resp} = arizona_wire_client:ws_recv(Sock),
    ?assertMatch(#{~"o" := [[?OP_REPLACE, _, _]]}, json:decode(Resp)),
    ok = arizona_wire_client:ws_close(Sock).

ws_navigate_to_param_route_replaces(Config) ->
    Sock = live_socket(Config, ~"/"),
    ok = navigate(Sock, ~"navigate", ~"/items/navtest"),
    {text, Resp} = arizona_wire_client:ws_recv(Sock),
    ?assertMatch(#{~"o" := [[?OP_REPLACE, _, _]]}, json:decode(Resp)),
    ?assertNotEqual(nomatch, binary:match(Resp, ~"navtest")),
    ok = arizona_wire_client:ws_close(Sock).

%% `_az_path` is query-decoded first, so `%25FF` reaches the matcher as the
%% escape `%FF` and `%FF` as the raw byte 255: both name a live route, as does
%% a malformed escape (`%G1`), which the matcher keeps as written.
ws_upgrade_to_non_utf8_param_route_opens(Config) ->
    [
        begin
            {ok, Sock} = ws_connect(Config, Path),
            {text, Frame} = arizona_wire_client:ws_recv(Sock),
            ?assertMatch(#{~"a" := _}, json:decode(Frame)),
            ok = arizona_wire_client:ws_close(Sock)
        end
     || Path <- [~"/octets/%25FF", ~"/octets/%FF", ~"/octets/%25G1"]
    ].

ws_navigate_to_non_utf8_param_route_replaces(Config) ->
    [
        begin
            Sock = live_socket(Config, ~"/"),
            ok = navigate(Sock, ~"navigate", Path),
            {text, Resp} = arizona_wire_client:ws_recv(Sock),
            ?assertMatch(#{~"o" := [[?OP_REPLACE, _, _]]}, json:decode(Resp)),
            ok = arizona_wire_client:ws_close(Sock)
        end
     || Path <- [~"/octets/%FF", ~"/octets/%G1"]
    ].

%% A malformed escape anywhere in a segment keeps the whole segment as written:
%% no escape before it is decoded and none after it, and a truncated one is not
%% decoded partially. A navigate matches it exactly as an HTTP request does.
ws_navigate_keeps_a_malformed_escape_raw(Config) ->
    [
        begin
            Sock = live_socket(Config, ~"/"),
            ok = navigate(Sock, ~"navigate", <<"/items/", Raw/binary>>),
            {text, Resp} = arizona_wire_client:ws_recv(Sock),
            #{~"o" := [[?OP_REPLACE, _, View]]} = json:decode(Resp),
            ?assertEqual(Raw, rendered(~"Item", flat_html(View))),
            ok = arizona_wire_client:ws_close(Sock)
        end
     || Raw <- [~"a%41%G1", ~"%41%F"]
    ].

%% The client copies the page's query string into the upgrade URL, so a param
%% that is not UTF-8 (`%FF`) must reach the route intact, `+`, `%2B`, escaped
%% reserved characters and a bare flag beside it, or the page renders over HTTP
%% but never goes live.
ws_upgrade_carries_non_utf8_query_params(Config) ->
    Query = [{~"x", ~"%FF"}, {~"y", ~"a+b%2B"}, {~"k%26%3D", ~"%25%26%3D%23"}, {~"flag", true}],
    {ok, Sock} = arizona_wire_client:ws_connect(?config(port, Config), ~"/qs_probe", #{
        query => Query
    }),
    ok = arizona_wire_client:ws_close(Sock).

%% The page's query string reaches the upgrade as typed, so a malformed escape in
%% it must not fail the upgrade.
ws_upgrade_keeps_a_malformed_query_escape_raw(Config) ->
    Query = [
        case binary:split(Pair, ~"=") of
            [Key] -> {Key, true};
            [Key, Value] -> {Key, Value}
        end
     || Pair <- binary:split(?RAW_QS, ~"&", [global]), Pair =/= <<>>
    ],
    {ok, Sock} = arizona_wire_client:ws_connect(?config(port, Config), ~"/qs_raw", #{
        query => Query
    }),
    {text, Frame} = arizona_wire_client:ws_recv(Sock),
    ?assertMatch(#{~"a" := _}, json:decode(Frame)),
    ok = arizona_wire_client:ws_close(Sock).

%% A navigate's query string reaches `arizona_req:params/1` as typed: a malformed
%% escape renders raw rather than crashing the socket.
ws_navigate_keeps_a_malformed_query_escape_raw(Config) ->
    [
        begin
            Sock = live_socket(Config, ~"/"),
            ok = navigate(Sock, ~"navigate", Path, Qs),
            {text, Resp} = arizona_wire_client:ws_recv(Sock),
            #{~"o" := [[?OP_REPLACE, _, View]]} = json:decode(Resp),
            ?assertEqual(Expected, rendered(Label, flat_html(View))),
            ok = arizona_wire_client:ws_close(Sock)
        end
     || {Path, Qs, Label, Expected} <- [
            {~"/q", ~"locale=%G1", ~"Locale", ~"%G1"},
            {~"/q", ~"locale=%4", ~"Locale", ~"%4"},
            {~"/qs_raw", ?RAW_QS, ~"Status", ~"raw-kept"}
        ]
    ].

ws_navigate_to_non_live_path_is_a_full_navigate(Config) ->
    Sock = live_socket(Config, ~"/"),
    ok = navigate(Sock, ~"navigate", ~"/echo"),
    {text, Resp} = arizona_wire_client:ws_recv(Sock),
    ?assertMatch(
        #{~"e" := [[?EFFECT_NAVIGATE, ~"/echo", #{~"full" := true}]]}, json:decode(Resp)
    ),
    ok = arizona_wire_client:ws_close(Sock).

ws_patch_same_handler_diffs_in_place(Config) ->
    Sock = live_socket(Config, ~"/pv/home"),
    ok = navigate(Sock, ~"patch", ~"/pv/about"),
    {text, Resp} = arizona_wire_client:ws_recv(Sock),
    ?assertMatch(#{~"o" := [[?OP_TEXT, _, ~"about"]]}, json:decode(Resp)),
    ok = arizona_wire_client:ws_close(Sock).

ws_patch_other_handler_replaces(Config) ->
    Sock = live_socket(Config, ~"/pv/home"),
    ok = navigate(Sock, ~"patch", ~"/pv/other"),
    {text, Resp} = arizona_wire_client:ws_recv(Sock),
    ?assertMatch(#{~"o" := [[?OP_REPLACE, _, _]]}, json:decode(Resp)),
    ok = arizona_wire_client:ws_close(Sock).

%% `on_event` is part of what a route renders with (`resolve_route/3`): an
%% adapter that drops it leaves the page's events unchecked.
ws_events_run_the_route_on_event_hooks(Config) ->
    Sock = live_socket(Config, ~"/gated/a"),
    ?assertEqual(~"a", refused_by(Sock, ~"gated")),
    ?assertEqual(~"a", refused_by(Sock, ~"gated_child")),
    ok = arizona_wire_client:ws_close(Sock).

ws_navigate_and_patch_replace_the_on_event_hooks(Config) ->
    Sock = live_socket(Config, ~"/gated/open"),
    ?assertEqual(nobody, refused_by(Sock, ~"gated")),
    ok = navigate(Sock, ~"navigate", ~"/gated/a"),
    {text, Replaced} = arizona_wire_client:ws_recv(Sock),
    ?assertMatch(#{~"o" := [[?OP_REPLACE, _, _]]}, json:decode(Replaced)),
    ?assertEqual(~"a", refused_by(Sock, ~"gated")),
    %% Nothing on the page depends on the route, so the patch sends no frame.
    ok = navigate(Sock, ~"patch", ~"/gated/b"),
    ?assertEqual(~"b", refused_by(Sock, ~"gated")),
    ok = arizona_wire_client:ws_close(Sock).

%% The gate that refused an event on `ViewId`, or `nobody`.
refused_by(Sock, ViewId) ->
    ok = arizona_wire_client:ws_send_json(Sock, [ViewId, ~"bump", #{}, 7]),
    {text, Frame} = arizona_wire_client:ws_recv(Sock),
    case json:decode(Frame) of
        #{~"r" := 7, ~"e" := [[?EFFECT_DISPATCH_EVENT, ~"refused", #{~"by" := Gate}]]} -> Gate;
        #{~"r" := 7, ~"o" := [_ | _]} -> nobody
    end.

%% The client already pushed the gated URL; a redirect must replace that
%% history entry, not stack on it.
ws_navigate_into_redirecting_gate_replaces_history(Config) ->
    Sock = live_socket(Config, ~"/"),
    ok = navigate(Sock, ~"navigate", ~"/halt_redirect"),
    {text, Resp} = arizona_wire_client:ws_recv(Sock),
    Decoded = json:decode(Resp),
    ?assertMatch(#{~"e" := [[?EFFECT_NAVIGATE, ~"/login", #{~"replace" := true}]]}, Decoded),
    ?assertNot(is_map_key(~"o", Decoded)),
    ok = arizona_wire_client:ws_close(Sock).

%% Every page of the channel gets the effects, then a 1000 the client does not
%% reconnect from; an event sent behind the disconnect is never answered.
ws_disconnect_ends_every_subscribed_page(Config) ->
    {200, _, _} = req(Config, ~"GET", ~"/ends", []),
    Socks = [live_socket(Config, ~"/ends"), live_socket(Config, ~"/ends")],
    Pids = arizona_pubsub:subscribers(?ENDS),
    ?assertMatch([_, _], Pids),
    [ok = sys:suspend(Pid) || Pid <- Pids],
    [
        ok = arizona_live:disconnect(Pid, [arizona_js:navigate(~"/bye", #{full => true})])
     || Pid <- Pids
    ],
    [
        ok = arizona_wire_client:ws_send_json(Sock, [~"disconnectable", ~"inc", #{}, 1])
     || Sock <- Socks
    ],
    [ok = sys:resume(Pid) || Pid <- Pids],
    [
        begin
            {text, Bye} = arizona_wire_client:ws_recv(Sock),
            ?assertEqual(
                #{~"e" => [[?EFFECT_NAVIGATE, ~"/bye", #{~"full" => true}]]}, json:decode(Bye)
            ),
            ?assertMatch({close, 1000, _}, arizona_wire_client:ws_recv(Sock)),
            ok = arizona_wire_client:ws_close(Sock)
        end
     || Sock <- Socks
    ],
    ?assertEqual([], arizona_pubsub:subscribers(?ENDS)).

%% A handler ending its own page: its reply (ref, ops and effects) comes first.
ws_disconnect_from_an_event_answers_it_first(Config) ->
    Sock = live_socket(Config, ~"/ends"),
    ok = arizona_wire_client:ws_send_json(Sock, [~"disconnectable", ~"leave", #{}, 9]),
    {text, Reply} = arizona_wire_client:ws_recv(Sock),
    ?assertMatch(
        #{~"r" := 9, ~"o" := [[?OP_TEXT, _, ~"1"]], ~"e" := [_]}, json:decode(Reply)
    ),
    {text, Bye} = arizona_wire_client:ws_recv(Sock),
    ?assertEqual(
        #{~"e" => [[?EFFECT_NAVIGATE, ~"/bye", #{~"full" => true}]]}, json:decode(Bye)
    ),
    ?assertMatch({close, 1000, _}, arizona_wire_client:ws_recv(Sock)),
    ok = arizona_wire_client:ws_close(Sock).

%% --------------------------------------------------------------------
%% Transforms
%% --------------------------------------------------------------------

etag_tags_and_revalidates(Config) ->
    {200, Headers, ~"stable-transform-probe-body"} = req(Config, ~"GET", ~"/etag_api", []),
    Tag = header(~"etag", Headers),
    ?assertMatch(<<"W/\"", _/binary>>, Tag),
    ?assertMatch({304, _, <<>>}, req(Config, ~"GET", ~"/etag_api", [{~"if-none-match", Tag}])),
    ?assertMatch(
        {200, _, ~"stable-transform-probe-body"},
        req(Config, ~"GET", ~"/etag_api", [{~"if-none-match", ~"W/\"stale\""}])
    ).

default_compress_gzips_a_big_live_page(Config) ->
    {200, PlainHeaders, Plain} = req(Config, ~"GET", ~"/big", []),
    ?assertEqual(undefined, header(~"content-encoding", PlainHeaders)),
    {200, GzipHeaders, Gzip} = req(Config, ~"GET", ~"/big", [{~"accept-encoding", ~"gzip"}]),
    ?assertEqual(~"gzip", header(~"content-encoding", GzipHeaders)),
    ?assertEqual(Plain, zlib:gunzip(Gzip)).

%% The validator names the representation's content, so a gzip-accepting
%% client revalidates with the tag it was handed.
etag_revalidates_through_compression(Config) ->
    Gzip = {~"accept-encoding", ~"gzip"},
    {200, Headers, Body} = req(Config, ~"GET", ~"/etag_page", [Gzip]),
    ?assertEqual(~"gzip", header(~"content-encoding", Headers)),
    ?assertNotEqual(nomatch, binary:match(zlib:gunzip(Body), ~"tag-100")),
    Tag = header(~"etag", Headers),
    ?assertMatch(<<_, _/binary>>, Tag),
    ?assertMatch(
        {304, _, <<>>}, req(Config, ~"GET", ~"/etag_page", [Gzip, {~"if-none-match", Tag}])
    ).

security_headers_are_added(Config) ->
    {200, Headers, _} = req(Config, ~"GET", ~"/secure", []),
    ?assertEqual(~"nosniff", header(~"x-content-type-options", Headers)),
    ?assertEqual(~"SAMEORIGIN", header(~"x-frame-options", Headers)),
    ?assertEqual(~"strict-origin-when-cross-origin", header(~"referrer-policy", Headers)),
    {200, Plain, _} = req(Config, ~"GET", ~"/", []),
    ?assertEqual(undefined, header(~"x-content-type-options", Plain)).

listener_compress_off_leaves_pages_identity(Config) ->
    {200, Headers, Body} = req(Config, ~"GET", ~"/big", [{~"accept-encoding", ~"gzip"}]),
    ?assertEqual(undefined, header(~"content-encoding", Headers)),
    ?assertNotEqual(nomatch, binary:match(Body, ~"tag-100")).

explicit_compress_beats_listener_default_off(Config) ->
    {200, Headers, Body} = req(Config, ~"GET", ~"/big_compressed", [{~"accept-encoding", ~"gzip"}]),
    ?assertEqual(~"gzip", header(~"content-encoding", Headers)),
    ?assertNotEqual(nomatch, binary:match(zlib:gunzip(Body), ~"tag-100")).

%% --------------------------------------------------------------------
%% Controller replies
%% --------------------------------------------------------------------

%% A middleware's cookie reaches a non-buffered reply too.
stream_reply_arrives_in_chunks(Config) ->
    when_supported(stream, Config, fun() ->
        {200, Headers, Body} = req(Config, ~"GET", ~"/reply/stream", []),
        ?assertEqual(~"STREAM_OK", Body),
        ?assertMatch([<<"probe=stream", _/binary>>], cookies(~"probe", Headers))
    end).

sendfile_reply_sends_the_range(Config) ->
    when_supported(sendfile, Config, fun() ->
        ?assertMatch({200, _, ~"sset-bytes"}, req(Config, ~"GET", ~"/reply/sendfile", []))
    end).

loop_reply_pushes_until_it_stops(Config) ->
    when_supported(loop, Config, fun() ->
        {200, Headers, Body} = req(Config, ~"GET", ~"/reply/loop", []),
        ?assertEqual(~"text/event-stream", header(~"content-type", Headers)),
        ?assertEqual(~"data: 1\n\ndata: 2\n\n", Body)
    end).

%% Runs `Case` when the adapter can send this reply kind, else skips it.
%% `[http2]`, or `[]` when the driver's port does not take it.
http2(Config) ->
    [http2 || arizona_conformance_driver:supports_protocol(?config(driver, Config), http2)].

when_supported(Kind, Config, Case) ->
    case arizona_conformance_driver:supports_reply(?config(driver, Config), Kind) of
        true -> Case();
        false -> {skip, {unsupported_reply, Kind}}
    end.

%% The client closing a held loop reaches the controller as a final
%% `{arizona_disconnect, Reason}`, so it can clean up (unsubscribe, ...).
loop_hears_the_client_go_away(Config) ->
    when_supported(loop, Config, fun() ->
        true = register(?LOOP_WATCHER, self()),
        try
            Head = arizona_wire_client:request_head(
                ?config(port, Config), ~"GET", ~"/reply/loop_hold", []
            ),
            ?assertMatch({200, _}, Head),
            receive
                {arizona_loop_controller, {arizona_disconnect, _Reason}} -> ok
            after 3000 -> ct:fail(no_disconnect)
            end
        after
            true = unregister(?LOOP_WATCHER)
        end
    end).

%% A server may run one request after another in one process, behind a proxy those of different
%% visitors. What the first one subscribed to, or set a timer for, is not the next one's. A server
%% that closes the connection has no next one there.
loop_gets_nothing_of_the_last_visitor(Config) ->
    when_supported(loop, Config, fun() ->
        [
            ?assertEqual({Path, nothing}, {Path, next_visitor(Path, Answer, Config)})
         || {Path, Answer} <- [
                {~"/shared/page", ~"first seen"},
                {~"/shared/crashed", ~"Internal Server Error"},
                {~"/shared/answers", ~"at once"},
                {~"/shared/streams", ~"streamed"},
                {~"/shared/crashes", ~" 500 "},
                {~"/ws?_az_path=/shared/refused", ~" 302 "}
            ]
        ]
    end).

%% What of Alice's Bob's event stream gets after her request on the same connection.
next_visitor(Path, Answer, Config) ->
    {ok, Sock} = gen_tcp:connect("localhost", ?config(port, Config), [binary, {active, false}]),
    try
        ok = gen_tcp:send(Sock, [
            ~"GET ", Path, ~" HTTP/1.1\r\nhost: localhost\r\n", upgrade(Path), ~"\r\n"
        ]),
        First = read_for(Sock, 200, <<>>),
        ?assertNotEqual({Path, nomatch}, {Path, binary:match(First, Answer)}),
        case gen_tcp:recv(Sock, 0, 0) of
            {error, timeout} -> events_after(Sock);
            {error, _} -> nothing
        end
    after
        gen_tcp:close(Sock)
    end.

upgrade(<<"/ws", _/binary>>) ->
    [
        ~"connection: Upgrade\r\nupgrade: websocket\r\nsec-websocket-version: 13\r\n",
        ~"sec-websocket-key: dGhlIHNhbXBsZSBub25jZQ==\r\n"
    ];
upgrade(_Path) ->
    [].

%% In a channel of its own each time: the stream before may not have left it yet.
events_after(Sock) ->
    Own = integer_to_binary(erlang:unique_integer([positive])),
    ok = gen_tcp:send(Sock, [
        ~"GET /shared/bob?", Own, ~" HTTP/1.1\r\nhost: localhost\r\n\r\n"
    ]),
    ok = await_subscriber({shared, bob, Own}, 100),
    %% Alice's timer has fired by then.
    timer:sleep(300),
    [
        ok = arizona_pubsub:broadcast(Channel, ~"alice's")
     || Channel <- [{shared, alice}, {shared, alice, too}]
    ],
    ok = arizona_pubsub:broadcast({shared, bob, Own}, ~"last"),
    Events = read_until(Sock, ~"last", <<>>),
    case binary:match(Events, ~"alice") of
        nomatch -> nothing;
        _ -> Events
    end.

read_for(Sock, Time, Read) ->
    case gen_tcp:recv(Sock, 0, Time) of
        {ok, More} -> read_for(Sock, Time, <<Read/binary, More/binary>>);
        {error, _} -> Read
    end.

read_until(Sock, Last, Read) ->
    case binary:match(Read, Last) of
        nomatch ->
            {ok, More} = gen_tcp:recv(Sock, 0, 5000),
            read_until(Sock, Last, <<Read/binary, More/binary>>);
        _ ->
            Read
    end.

await_subscriber(Channel, Tries) when Tries > 0 ->
    case arizona_pubsub:subscribers(Channel) of
        [] ->
            timer:sleep(20),
            await_subscriber(Channel, Tries - 1);
        [_Pid] ->
            ok
    end.

%% A loop's links mean what they mean to any process, however the adapter hears
%% its client go: a linked process exiting `normal` is no event (the controller
%% is not handed it), and one exiting with any other reason takes the loop down
%% with that reason (a server catching its request process's crash may add a
%% stacktrace).
loop_keeps_a_linked_process_exit_meaning(Config) ->
    when_supported(loop, Config, fun() ->
        {ok, _} = application:ensure_all_started(gun),
        [linked_exits(Protocol, Config) || Protocol <- [http | http2(Config)]]
    end).

%% The server is told by the loop's exit, the client by the end of its response: an
%% adapter that leaves it waiting has kept half of the meaning.
linked_exits(Protocol, Config) ->
    true = register(?LOOP_WATCHER, self()),
    {ok, Conn} = gun:open("localhost", ?config(port, Config), #{
        protocols => [Protocol], retry => 0
    }),
    try
        {ok, Protocol} = gun:await_up(Conn, 5000),
        Stream = gun:get(Conn, ~"/reply/loop_linked"),
        [Normal, Crash, Loop] =
            receive
                {arizona_loop_controller, {linked, LoopPid, [A, B]}} -> [A, B, LoopPid]
            after 3000 -> ct:fail({Protocol, no_loop})
            end,
        ?assertMatch({response, nofin, 200, _}, gun:await(Conn, Stream, 3000)),
        Mon = erlang:monitor(process, Loop),
        Normal ! {exit, normal},
        receive
            {'DOWN', Mon, process, Loop, Early} -> ct:fail({Protocol, loop_died, Early});
            {arizona_loop_controller, {'EXIT', _, _} = Exit} -> ct:fail({Protocol, handed, Exit})
        after 300 -> ok
        end,
        Crash ! {exit, linked_crash},
        receive
            {'DOWN', Mon, process, Loop, Reason} -> ok = linked_crash(Reason)
        after 3000 -> ct:fail({Protocol, loop_alive})
        end,
        ?assertMatch({Protocol, Ended} when Ended =/= {error, timeout}, {
            Protocol, gun:await_body(Conn, Stream, 3000)
        })
    after
        ok = gun:close(Conn),
        true = unregister(?LOOP_WATCHER)
    end.

linked_crash(linked_crash) -> ok;
linked_crash({linked_crash, Stacktrace}) when is_list(Stacktrace) -> ok.

%% --------------------------------------------------------------------
%% Render
%% --------------------------------------------------------------------

mount_crash_is_500(Config) ->
    ?assertMatch({500, _, _}, req(Config, ~"GET", ~"/crash_on_mount", [])).

%% With no error template configured a crash, in any target, is plain text
%% naming only the request's ID, and is never cached.
crash_names_the_request_id_and_is_not_cached(Config) ->
    [
        begin
            {500, Headers, Body} = req(Config, ~"GET", Path, []),
            ?assertEqual(~"text/plain; charset=utf-8", header(~"content-type", Headers)),
            ?assertEqual(~"no-store", header(~"cache-control", Headers)),
            ?assertMatch(
                {match, _},
                re:run(Body, ~"^Internal Server Error\nRequest ID: [A-Za-z0-9_-]{1,64}\n$")
            )
        end
     || Path <- [~"/crash_on_mount", ~"/json_crash"]
    ].

%% A page that used the session, on HEAD as on GET, and beside the etag of the route.
session_page_is_not_stored(Config) ->
    [
        begin
            {200, Headers, _} = req(Config, Method, ~"/session_page", []),
            ?assertEqual(~"no-store", header(~"cache-control", Headers)),
            ?assertMatch(<<"W/", _/binary>>, header(~"etag", Headers))
        end
     || Method <- [~"GET", ~"HEAD"]
    ].

%% A crash still passes through the route's response transforms, and the
%% adapter frames the body it was handed.
crash_keeps_security_headers_and_framing(Config) ->
    {500, Headers, Body} = req(Config, ~"GET", ~"/crash_secure", []),
    ?assertEqual(~"nosniff", header(~"x-content-type-options", Headers)),
    ?assertEqual(~"no-store", header(~"cache-control", Headers)),
    case header(~"content-length", Headers) of
        undefined -> ?assertEqual(~"chunked", header(~"transfer-encoding", Headers));
        Length -> ?assertEqual(byte_size(Body), binary_to_integer(Length))
    end.

%% Every request gets an ID of its own, in the contract's format, generated by
%% the server: a client's `x-request-id` is never taken, so a client cannot make
%% its request's log lines read as another's.
request_id_is_server_generated_per_request(Config) ->
    Ids = [
        begin
            {200, _, Body} = req(Config, ~"GET", ~"/request_id", [{~"x-request-id", ~"client"}]),
            rendered(~"Status", Body)
        end
     || _ <- lists:seq(1, 3)
    ],
    ?assertEqual(3, length(lists:usort(Ids))),
    [?assertMatch({match, _}, re:run(Id, ~"^[A-Za-z0-9_-]{1,64}$")) || Id <- Ids],
    ?assertNot(lists:member(~"client", Ids)).

%% A page, a controller reply and a crash each carry exactly one `x-request-id`,
%% the ID the request was served under (the one the page renders, the one the
%% crash body names), never the client's own.
every_response_names_its_request_id(Config) ->
    Ids = fun(Headers) -> arizona_wire_client:headers(~"x-request-id", Headers) end,
    {200, PageHeaders, PageBody} =
        req(Config, ~"GET", ~"/request_id", [{~"x-request-id", ~"client"}]),
    ?assertEqual([rendered(~"Status", PageBody)], Ids(PageHeaders)),
    {200, EchoHeaders, _} = req(Config, ~"GET", ~"/echo", []),
    ?assertMatch([<<_/binary>>], Ids(EchoHeaders)),
    {500, CrashHeaders, CrashBody} = req(Config, ~"GET", ~"/crash_on_mount", []),
    {match, [Named]} = re:run(CrashBody, ~"Request ID: ([A-Za-z0-9_-]+)", [{capture, [1], binary}]),
    ?assertEqual([Named], Ids(CrashHeaders)).

%% The headers a page's pipeline reads (the Origin check's `X-Forwarded-Proto`, the
%% etag's `If-None-Match`, compression's `Accept-Encoding`) are the client's bytes,
%% UTF-8 or not: a value that is not is no match, never a 500, and the tokens beside
%% it still count.
non_utf8_request_headers_fail_nothing(Config) ->
    {200, Headers, _} = req(Config, ~"GET", ~"/etag_page", [
        {~"x-forwarded-proto", <<255>>},
        {~"if-none-match", <<255>>},
        {~"accept-encoding", <<255, ", gzip">>}
    ]),
    ?assertEqual(~"gzip", header(~"content-encoding", Headers)).

json_page_is_json(Config) ->
    {200, Headers, Body} = req(Config, ~"GET", ~"/json_page", []),
    ?assertEqual(~"application/json", header(~"content-type", Headers)),
    ?assertMatch(#{~"type" := _}, json:decode(Body)).

%% --------------------------------------------------------------------
%% Drain
%% --------------------------------------------------------------------

%% `arizona_drainable` (drain_mode stop) answers the drain with an effect and
%% stops: the effect frame arrives first, then a going-away close.
drain_runs_handle_drain_then_closes_1001(Config0) ->
    Config = drain_listener(Config0),
    Sock = live_socket(Config, ~"/drain_stop"),
    Self = self(),
    Driver = ?config(driver, Config),
    Drainer = spawn_link(fun() ->
        Self ! {drained, arizona_conformance_driver:drain(Driver, conformance_drain, 5000)}
    end),
    {text, Effect} = arizona_wire_client:ws_recv(Sock),
    ?assertMatch(#{~"e" := [_ | _]}, json:decode(Effect)),
    ?assertMatch({close, 1001, _}, arizona_wire_client:ws_recv(Sock)),
    receive
        {drained, Result} -> ?assertEqual(ok, Result)
    after 10000 ->
        ct:fail({drain_did_not_return, Drainer})
    end,
    ok = arizona_wire_client:ws_close(Sock).

%% A drain waits for the requests in flight: one that started before it
%% finishes with its response instead of being cut off.
drain_lets_a_request_in_flight_finish(Config0) ->
    Config = drain_listener(Config0),
    Port = ?config(port, Config),
    Self = self(),
    _Requester = spawn_link(fun() ->
        Self ! {slow, arizona_wire_client:request(Port, ~"GET", ~"/slow", [], <<>>)}
    end),
    receive
    after 150 -> ok
    end,
    ?assertEqual(
        ok, arizona_conformance_driver:drain(?config(driver, Config), conformance_drain, 5000)
    ),
    receive
        {slow, Response} -> ?assertMatch({200, _, ~"SLOW_OK"}, Response)
    after 5000 -> ct:fail(slow_request_lost)
    end.

%% The rolling-deploy drain: a live view answers it as it answers `drain/2`,
%% and the listener keeps serving, so the client's reconnect lands on it.
notify_drain_winds_sessions_down_and_keeps_serving(Config0) ->
    Config = drain_listener(Config0),
    Driver = ?config(driver, Config),
    Sock = live_socket(Config, ~"/drain_stop"),
    ?assertEqual(ok, arizona_conformance_driver:notify_drain(Driver, conformance_drain, 5000)),
    {text, Effect} = arizona_wire_client:ws_recv(Sock),
    ?assertMatch(#{~"e" := [_ | _]}, json:decode(Effect)),
    ?assertMatch({close, 1001, _}, arizona_wire_client:ws_recv(Sock)),
    ok = arizona_wire_client:ws_close(Sock),
    ?assertMatch({200, _, _}, req(Config, ~"GET", ~"/drain_stop", [])),
    Again = live_socket(Config, ~"/drain_stop"),
    ok = arizona_wire_client:ws_close(Again),
    ok = arizona_conformance_driver:stop(Driver, conformance_drain).

drains_answer_not_found_for_no_listener(Config) ->
    Driver = ?config(driver, Config),
    ?assertEqual({error, not_found}, arizona_conformance_driver:drain(Driver, no_listener, 0)),
    ?assertEqual(
        {error, not_found}, arizona_conformance_driver:notify_drain(Driver, no_listener, 0)
    ).

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

%% A listener of its own for one drain case: draining stops it. A case that
%% fails before its drain leaves it running, so a leftover is stopped first.
drain_listener(Config) ->
    Driver = ?config(driver, Config),
    case arizona_conformance_driver:stop(Driver, conformance_drain) of
        ok -> ok;
        {error, not_found} -> ok
    end,
    Routes = [
        {live, ~"/drain_stop", arizona_drainable, #{bindings => #{drain_mode => stop}}},
        {get, ~"/slow", arizona_slow_controller, #{state => #{delay_ms => 500}}},
        {ws, ~"/ws", #{}}
    ],
    start_group_listener(conformance_drain, Routes, #{}, Config).

req(Config, Method, Path, Headers) ->
    arizona_wire_client:request(?config(port, Config), Method, Path, Headers, <<>>).

%% `Path` as one path segment: every byte but an unreserved one escaped, `/`
%% included.
escape_segment(Path) ->
    <<
        <<(escape_byte(B))/binary>>
     || <<B>> <= unicode:characters_to_binary(Path)
    >>.

escape_byte(B) when
    B >= $a, B =< $z; B >= $A, B =< $Z; B >= $0, B =< $9; B =:= $.; B =:= $-; B =:= $_; B =:= $~
->
    <<B>>;
escape_byte(B) ->
    <<$%, (integer_to_binary(B div 16, 16))/binary, (integer_to_binary(B rem 16, 16))/binary>>.

header(Name, Headers) ->
    arizona_wire_client:header(Name, Headers).

%% The text `arizona_crashable` renders after `Label: `, past its slot marker.
rendered(Label, Body) ->
    Pattern = <<Label/binary, ": (?:<!--[^>]*-->)?([^<]*)">>,
    {match, [Text]} = re:run(Body, Pattern, [unicode, {capture, [1], binary}]),
    Text.

%% The markup of a replace op's flat template: its statics with its text values
%% between them.
flat_html(#{~"s" := [First | Statics], ~"d" := Dynamics}) ->
    iolist_to_binary([First | lists:zipwith(fun(D, S) -> [D, S] end, Dynamics, Statics)]).

%% `rendered/2` for text that need not be UTF-8.
rendered_bytes(Label, Body) ->
    Pattern = <<Label/binary, ": (?:<!--[^>]*-->)?([^<]*)">>,
    {match, [Bytes]} = re:run(Body, Pattern, [{capture, [1], binary}]),
    Bytes.

%% The `set-cookie` lines setting cookie `Name`.
cookies(Name, Headers) ->
    Prefix = <<Name/binary, "=">>,
    [C || C <- arizona_wire_client:headers(~"set-cookie", Headers), is_prefix(Prefix, C)].

is_prefix(Prefix, Bin) ->
    case Bin of
        <<Prefix:(byte_size(Prefix))/binary, _/binary>> -> true;
        _ -> false
    end.

%% The value of the one `az_session` cookie a response sets.
session_value(Headers) ->
    [<<"az_session=", Rest/binary>>] = cookies(~"az_session", Headers),
    [Value | _] = binary:split(Rest, ~";"),
    Value.

same_origin(Scheme, Config) ->
    <<Scheme/binary, "://localhost:", (integer_to_binary(?config(port, Config)))/binary>>.

upgrade_head(Config, Path, Headers) ->
    arizona_wire_client:ws_upgrade_head(?config(port, Config), Path, #{headers => Headers}).

%% An upgrade that asks to hear a refusal as a close code.
refusal_head(Config, Path, Headers) ->
    arizona_wire_client:ws_upgrade_head(?config(port, Config), Path, #{
        headers => Headers, query => [{~"_az_refusal", ~"1"}]
    }).

refusal_connect(Config, Path) ->
    arizona_wire_client:ws_connect(?config(port, Config), Path, #{
        query => [{~"_az_refusal", ~"1"}]
    }).

ws_connect(Config, Path) ->
    arizona_wire_client:ws_connect(?config(port, Config), Path, #{}).

%% An open socket on `Path` with its connect frame consumed.
live_socket(Config, Path) ->
    {ok, Sock} = ws_connect(Config, Path),
    {text, Connect} = arizona_wire_client:ws_recv(Sock),
    #{~"a" := _} = json:decode(Connect),
    Sock.

navigate(Sock, Kind, Path) ->
    navigate(Sock, Kind, Path, ~"").

navigate(Sock, Kind, Path, Qs) ->
    arizona_wire_client:ws_send_json(Sock, [Kind, #{~"path" => Path, ~"qs" => Qs}]).
