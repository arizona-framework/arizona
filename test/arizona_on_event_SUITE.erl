-module(arizona_on_event_SUITE).
-moduledoc """
A route's `on_event` hooks: in the live process, through `arizona_socket`
(navigate, patch, reconnect), and against real servers over a WebSocket.
""".
-include_lib("stdlib/include/assert.hrl").
-include_lib("common_test/include/ct.hrl").
-include("arizona_wire.hrl").
-include("arizona_effect.hrl").

-export([all/0]).
-export([groups/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_group/2]).
-export([end_per_group/2]).
-export([init_per_testcase/2]).

%% Live process
-export([cont_runs_the_handler/1]).
-export([halt_stops_the_handler_and_returns_its_effects/1]).
-export([hooks_run_in_order_until_the_first_halt/1]).
-export([cont_effects_ship_ahead_of_the_handlers/1]).
-export([halt_drops_the_effects_of_earlier_hooks/1]).
-export([hook_reads_the_bindings_of_the_target_view/1]).
-export([hook_sees_the_event_and_the_middleware_bindings/1]).
-export([module_function_hook_runs/1]).
-export([unknown_view_id_runs_no_hook/1]).
-export([raising_hook_never_runs_the_handler/1]).
-export([other_return_never_runs_the_handler/1]).
-export([bad_return_error_names_hook_and_value/1]).
-export([hooks_do_not_run_for_info_messages/1]).
%% Socket
-export([halt_answers_the_reply_ref/1]).
-export([silent_halt_answers_the_reply_ref/1]).
-export([pushes_go_on_after_a_halt/1]).
-export([navigate_replaces_the_hooks/1]).
-export([same_handler_patch_replaces_the_hooks/1]).
-export([cross_handler_patch_replaces_the_hooks/1]).
-export([patch_to_another_id_replaces_the_hooks/1]).
-export([page_left_on_screen_keeps_its_hooks/1]).
-export([event_ahead_of_a_deferred_resync_is_checked/1]).
-export([raising_hook_closes_crash/1]).
-export([exiting_hook_closes_by_its_reason/1]).
%% Real servers
-export([revoked_role_blocks_the_next_event/1]).
-export([deleted_session_blocks_the_next_event/1]).
-export([signed_out_session_blocks_the_next_event/1]).
-export([session_of_another_user_blocks_the_next_event/1]).
-export([expired_session_blocks_the_next_event/1]).
-export([failing_session_store_blocks_the_next_event/1]).

-define(DRIVERS, [arizona_conformance_roadrunner, arizona_conformance_cowboy]).
-define(LISTENER, arizona_on_event_listener).

all() ->
    [{group, live}, {group, socket} | [{group, Driver} || Driver <- ?DRIVERS]].

groups() ->
    [
        {live, [parallel], [
            cont_runs_the_handler,
            halt_stops_the_handler_and_returns_its_effects,
            hooks_run_in_order_until_the_first_halt,
            cont_effects_ship_ahead_of_the_handlers,
            halt_drops_the_effects_of_earlier_hooks,
            hook_reads_the_bindings_of_the_target_view,
            hook_sees_the_event_and_the_middleware_bindings,
            module_function_hook_runs,
            unknown_view_id_runs_no_hook,
            raising_hook_never_runs_the_handler,
            other_return_never_runs_the_handler,
            bad_return_error_names_hook_and_value,
            hooks_do_not_run_for_info_messages
        ]},
        {socket, [parallel], [
            halt_answers_the_reply_ref,
            silent_halt_answers_the_reply_ref,
            pushes_go_on_after_a_halt,
            navigate_replaces_the_hooks,
            same_handler_patch_replaces_the_hooks,
            cross_handler_patch_replaces_the_hooks,
            patch_to_another_id_replaces_the_hooks,
            page_left_on_screen_keeps_its_hooks,
            event_ahead_of_a_deferred_resync_is_checked,
            raising_hook_closes_crash,
            exiting_hook_closes_by_its_reason
        ]}
        | [{Driver, [], real_server_cases()} || Driver <- ?DRIVERS]
    ].

real_server_cases() ->
    [
        revoked_role_blocks_the_next_event,
        deleted_session_blocks_the_next_event,
        signed_out_session_blocks_the_next_event,
        session_of_another_user_blocks_the_next_event,
        expired_session_blocks_the_next_event,
        failing_session_store_blocks_the_next_event
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(arizona),
    ok = application:set_env(arizona, secret_key, ~"on-event-secret-key-0123456789ab"),
    Config.

end_per_suite(Config) when is_list(Config) ->
    ok = application:unset_env(arizona, secret_key),
    ok = application:stop(arizona).

init_per_group(Group, Config) ->
    case lists:member(Group, ?DRIVERS) of
        true -> init_server(Group, Config);
        false -> Config
    end.

end_per_group(Group, Config) ->
    case lists:member(Group, ?DRIVERS) of
        true ->
            ok = arizona_conformance_driver:stop(Group, ?LISTENER),
            ok = gen_server:stop(?config(store, Config)),
            application:unset_env(arizona, session_store);
        false ->
            ok
    end.

init_server(Driver, Config) ->
    Routes = [
        {live, ~"/secret", arizona_gated_page, #{
            middlewares => [{arizona_event_gate, identify}],
            on_event => [{arizona_event_gate, check_session}, {arizona_event_gate, check_admin}]
        }},
        {ws, ~"/ws", #{}}
    ],
    {ok, Port} = arizona_conformance_driver:start(Driver, ?LISTENER, Routes, #{}),
    {ok, Store} = arizona_session_store_ets:start_link(),
    %% Unlinked so the store outlives this init process.
    true = unlink(Store),
    [{port, Port}, {store, Store} | Config].

init_per_testcase(Case, Config) ->
    case lists:member(Case, real_server_cases()) of
        true ->
            ok = application:set_env(arizona, session_store, arizona_session_store_ets),
            ok = application:set_env(arizona, test_event_gate_roles, #{~"ada" => admin}),
            Config;
        false ->
            Config
    end.

%% --------------------------------------------------------------------
%% Live process
%% --------------------------------------------------------------------

cont_runs_the_handler(Config) when is_list(Config) ->
    Pid = page([fun(_Event, _Bindings) -> {cont, []} end]),
    ?assertMatch(
        {ok, [[?OP_TEXT, _, ~"1"]], [], _},
        arizona_live:handle_event(Pid, ~"gated", ~"bump", #{})
    ),
    ?assertMatch(
        {ok, [[?OP_TEXT, _, ~"1"]], [], _},
        arizona_live:handle_event(Pid, ~"gated_child", ~"bump", #{})
    ).

halt_stops_the_handler_and_returns_its_effects(Config) when is_list(Config) ->
    Denied = arizona_js:reload(),
    Pid = page([fun(_Event, _Bindings) -> {halt, [Denied]} end]),
    Before = arizona_live:view_state(Pid),
    [
        begin
            ?assertMatch({ok, [], [Denied], _}, tell(Pid, ViewId)),
            ?assertMatch(
                {ok, [], [Denied], _}, arizona_live:handle_event(Pid, ViewId, ~"bump", #{})
            )
        end
     || ViewId <- [~"gated", ~"gated_child"]
    ],
    ?assertEqual([], handlers_run()),
    ?assertEqual(Before, arizona_live:view_state(Pid)).

hooks_run_in_order_until_the_first_halt(Config) when is_list(Config) ->
    Self = self(),
    Hook = fun(Name, Result) ->
        fun(_Event, _Bindings) ->
            Self ! {hook, Name},
            Result
        end
    end,
    Second = arizona_js:set_title(~"second"),
    Third = arizona_js:set_title(~"third"),
    Pid = page([
        Hook(first, {cont, []}), Hook(second, {halt, [Second]}), Hook(third, {halt, [Third]})
    ]),
    ?assertMatch({ok, [], [Second], _}, tell(Pid, ~"gated")),
    ?assertEqual([first, second], hooks_run()).

cont_effects_ship_ahead_of_the_handlers(Config) when is_list(Config) ->
    First = arizona_js:set_title(~"first"),
    Second = arizona_js:set_title(~"second"),
    Handler = arizona_js:set_title(~"handler"),
    Pid = page([
        fun(_Event, _Bindings) -> {cont, [First]} end,
        fun(_Event, _Bindings) -> {cont, []} end,
        fun(_Event, _Bindings) -> {cont, [Second]} end
    ]),
    [
        ?assertMatch(
            {ok, [[?OP_TEXT, _, ~"1"]], [First, Second, Handler], _},
            arizona_live:handle_event(Pid, ViewId, ~"bump", #{effects => [Handler]})
        )
     || ViewId <- [~"gated", ~"gated_child"]
    ].

%% They go with an event that runs, and this one does not.
halt_drops_the_effects_of_earlier_hooks(Config) when is_list(Config) ->
    Denied = arizona_js:set_title(~"denied"),
    Pid = page([
        fun(_Event, _Bindings) -> {cont, [arizona_js:set_title(~"saving")]} end,
        fun(_Event, _Bindings) -> {halt, [Denied]} end
    ]),
    [
        ?assertMatch({ok, [], [Denied], _}, tell(Pid, ViewId))
     || ViewId <- [~"gated", ~"gated_child"]
    ],
    ?assertEqual([], handlers_run()).

%% As they are when the event arrives: the first `bump` is let through, the second is
%% refused by the count it left, and each view by its own.
hook_reads_the_bindings_of_the_target_view(Config) when is_list(Config) ->
    Full = arizona_js:set_title(~"full"),
    Pid = page([
        fun
            (#{bindings := #{count := 1}}, _Bindings) -> {halt, [Full]};
            (#{bindings := #{count := 0}}, _Bindings) -> {cont, []}
        end
    ]),
    [
        begin
            ?assertMatch(
                {ok, [[?OP_TEXT, _, ~"1"]], [], _},
                arizona_live:handle_event(Pid, ViewId, ~"bump", #{})
            ),
            ?assertMatch(
                {ok, [], [Full], _}, arizona_live:handle_event(Pid, ViewId, ~"bump", #{})
            )
        end
     || ViewId <- [~"gated", ~"gated_child"]
    ].

%% The second argument is what the middlewares produced, whatever the view did
%% with it: a handler overwriting the same key changes nothing a hook sees.
hook_sees_the_event_and_the_middleware_bindings(Config) when is_list(Config) ->
    Self = self(),
    Hook = fun(Event, Bindings) ->
        Self ! {hook, {Event, Bindings}},
        {cont, []}
    end,
    Initial = #{user => ~"ada", role => ~"member"},
    {ok, Pid} = arizona_live:start_link(arizona_gated_page, Initial, undefined, [], #{
        on_event => [Hook]
    }),
    {ok, ~"gated", _} = arizona_live:mount(Pid),
    Become = #{~"user" => ~"root"},
    {ok, _, _, _} = arizona_live:handle_event(Pid, ~"gated", ~"become", Become),
    ?assertMatch(#{bindings := #{user := ~"root"}}, arizona_live:view_state(Pid)),
    {ok, _, _, _} = arizona_live:handle_event(Pid, ~"gated", ~"bump", #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, ~"gated_child", ~"bump", #{~"n" => 1}),
    ?assertEqual(
        [
            {
                #{
                    view_id => ~"gated",
                    handler => arizona_gated_page,
                    event => ~"become",
                    payload => Become,
                    bindings => #{id => ~"gated", user => ~"ada", count => 0}
                },
                Initial
            },
            {
                #{
                    view_id => ~"gated",
                    handler => arizona_gated_page,
                    event => ~"bump",
                    payload => #{},
                    bindings => #{id => ~"gated", user => ~"root", count => 0}
                },
                Initial
            },
            {
                #{
                    view_id => ~"gated_child",
                    handler => arizona_gated_child,
                    event => ~"bump",
                    payload => #{~"n" => 1},
                    bindings => #{id => ~"gated_child", count => 0}
                },
                Initial
            }
        ],
        hooks_run()
    ).

module_function_hook_runs(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_gated_page, #{user => ~"nobody"}, undefined, [], #{
            on_event => [{arizona_event_gate, check_admin}]
        }
    ),
    {ok, ~"gated", _} = arizona_live:mount(Pid),
    Denied = arizona_js:dispatch_event(~"denied", #{}),
    ?assertMatch({ok, [], [Denied], _}, tell(Pid, ~"gated")),
    ?assertEqual([], handlers_run()).

unknown_view_id_runs_no_hook(Config) when is_list(Config) ->
    Self = self(),
    Pid = page([
        fun(_Event, _Bindings) ->
            Self ! {hook, ran},
            {halt, [arizona_js:reload()]}
        end
    ]),
    ?assertEqual({ok, [], [], {[], []}}, tell(Pid, ~"no_such_view")),
    ?assertEqual([], hooks_run()).

raising_hook_never_runs_the_handler(Config) when is_list(Config) ->
    process_flag(trap_exit, true),
    [
        begin
            Pid = page([fun(_Event, _Bindings) -> error(store_down) end]),
            ?assertExit({{store_down, _}, {gen_server, call, _}}, tell(Pid, ViewId)),
            ?assertEqual([], handlers_run())
        end
     || ViewId <- [~"gated", ~"gated_child"]
    ].

other_return_never_runs_the_handler(Config) when is_list(Config) ->
    process_flag(trap_exit, true),
    [
        begin
            Pid = page([fun(_Event, _Bindings) -> Bad end]),
            %% The value may hold bindings, so the crash names its shape.
            Shape = arizona_error:shape(Bad),
            ?assertExit(
                {{{bad_on_event_return, _, Shape}, _}, {gen_server, call, _}}, tell(Pid, ViewId)
            ),
            ?assertEqual([], handlers_run())
        end
     || Bad <- [
            ok,
            true,
            halt,
            {halt, arizona_js:reload()},
            cont,
            {cont, arizona_js:reload()},
            {cont, #{}},
            {cont, #{}, #{}, []}
        ],
        ViewId <- [~"gated", ~"gated_child"]
    ].

bad_return_error_names_hook_and_value(Config) when is_list(Config) ->
    process_flag(trap_exit, true),
    Pid = page([{maps, merge}]),
    {Reason, Stacktrace} =
        try arizona_live:handle_event(Pid, ~"gated", ~"bump", #{}) of
            Reply -> error({not_raised, Reply})
        catch
            exit:{{R, ST}, {gen_server, call, _}} -> {R, ST}
        end,
    ?assertMatch({bad_on_event_return, {maps, merge}, _}, Reason),
    Message = iolist_to_binary(erl_error:format_exception(error, Reason, Stacktrace)),
    ?assertMatch({match, _}, re:run(Message, ~"on_event hook \\{maps,merge\\} returned")),
    ?assertMatch(
        {match, _}, re:run(Message, ~"must return \\{cont, Effects\\} or \\{halt, Effects\\}")
    ).

hooks_do_not_run_for_info_messages(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(arizona_gated_page, #{}, self(), [], #{
        on_event => [fun(_Event, _Bindings) -> {halt, []} end]
    }),
    {ok, ~"gated", _} = arizona_live:mount(Pid),
    Pid ! {arizona_view, ~"gated", {set_count, 5}},
    ?assertMatch([[?OP_TEXT, _, ~"5"]], pushed_ops()).

%% --------------------------------------------------------------------
%% Socket
%% --------------------------------------------------------------------

halt_answers_the_reply_ref(Config) when is_list(Config) ->
    Socket0 = socket(arizona_gated_page, #{user => ~"ada"}, [gate(~"one")], #{}),
    {reply, Frame, Socket1} = event(~"gated", 7, Socket0),
    ?assertMatch(
        #{~"r" := 7, ~"e" := [[?EFFECT_DISPATCH_EVENT, ~"one", #{~"user" := ~"ada"}]]},
        decode(Frame)
    ),
    ?assertNot(is_map_key(~"o", decode(Frame))),
    {reply, ChildFrame, _Socket2} = event(~"gated_child", 8, Socket1),
    ?assertMatch(#{~"r" := 8, ~"e" := [_]}, decode(ChildFrame)).

silent_halt_answers_the_reply_ref(Config) when is_list(Config) ->
    Hook = fun(_Event, _Bindings) -> {halt, []} end,
    Socket0 = socket(arizona_gated_page, #{}, [Hook], #{}),
    {reply, Frame, _Socket1} = event(~"gated", 7, Socket0),
    ?assertEqual(#{~"r" => 7}, decode(Frame)).

%% A halt refuses the event, not the page.
pushes_go_on_after_a_halt(Config) when is_list(Config) ->
    Socket0 = socket(arizona_gated_page, #{}, [gate(~"one")], #{}),
    {reply, _, Socket1} = event(~"gated", 7, Socket0),
    arizona_socket:live_pid(Socket1) ! {arizona_view, ~"gated", {set_count, 5}},
    receive
        {arizona_push, _, _, _, _, _} = Push ->
            {reply, Frame, _Socket2} = arizona_socket:handle_info(Push, Socket1),
            ?assertMatch(#{~"o" := [[?OP_TEXT, _, ~"5"]]}, decode(Frame))
    after 5000 -> error(no_push)
    end.

navigate_replaces_the_hooks(Config) when is_list(Config) ->
    Socket0 = socket(arizona_gated_page, #{user => ~"ada"}, [gate(~"one")], #{
        ~"/two" => gated(~"two", ~"bob"),
        ~"/open" => {arizona_gated_page, #{}},
        ~"/anonymous" => {arizona_gated_page, #{on_event => [gate(~"three")]}}
    }),
    ?assertEqual({~"one", ~"ada"}, denied_by(~"gated", Socket0)),
    %% The new page's mount is handed the old root's bindings; its hooks are not.
    Anonymous = go(~"navigate", ~"/anonymous", Socket0),
    ?assertMatch(
        #{bindings := #{user := ~"ada"}},
        arizona_live:view_state(arizona_socket:live_pid(Anonymous))
    ),
    ?assertEqual({~"three", null}, denied_by(~"gated", Anonymous)),
    Socket1 = go(~"navigate", ~"/two", Anonymous),
    ?assertEqual({~"two", ~"bob"}, denied_by(~"gated", Socket1)),
    ?assertEqual({~"two", ~"bob"}, denied_by(~"gated_child", Socket1)),
    Socket2 = go(~"navigate", ~"/open", Socket1),
    ?assertEqual(handled, denied_by(~"gated", Socket2)),
    Socket3 = go(~"navigate", ~"/two", Socket2),
    ?assertEqual({~"two", ~"bob"}, denied_by(~"gated", Socket3)).

%% Two routes may share a handler under different hooks: the view stays, the
%% hooks do not.
same_handler_patch_replaces_the_hooks(Config) when is_list(Config) ->
    Socket0 = socket(arizona_gated_page, #{user => ~"ada"}, [gate(~"one")], #{
        ~"/two" => gated(~"two", ~"bob"),
        ~"/open" => {arizona_gated_page, #{}}
    }),
    Pid = arizona_socket:live_pid(Socket0),
    Socket1 = go(~"patch", ~"/two", Socket0),
    ?assertEqual({~"two", ~"bob"}, denied_by(~"gated", Socket1)),
    ?assertEqual({~"two", ~"bob"}, denied_by(~"gated_child", Socket1)),
    Socket2 = go(~"patch", ~"/open", Socket1),
    ?assertEqual(handled, denied_by(~"gated", Socket2)),
    Socket3 = go(~"patch", ~"/two", Socket2),
    ?assertEqual({~"two", ~"bob"}, denied_by(~"gated", Socket3)),
    ?assertEqual(Pid, arizona_socket:live_pid(Socket3)).

cross_handler_patch_replaces_the_hooks(Config) when is_list(Config) ->
    Socket0 = socket(arizona_root_counter, #{}, [], #{~"/two" => gated(~"two", ~"bob")}),
    ?assertEqual(handled, denied_by(~"counter", Socket0)),
    Socket1 = go(~"patch", ~"/two", Socket0),
    ?assertEqual({~"two", ~"bob"}, denied_by(~"gated", Socket1)).

%% A same-handler patch whose bindings name another view id is served as a
%% replace.
patch_to_another_id_replaces_the_hooks(Config) when is_list(Config) ->
    {Handler, Opts} = gated(~"two", ~"bob"),
    Socket0 = socket(arizona_gated_page, #{user => ~"ada"}, [gate(~"one")], #{
        ~"/two" => {Handler, Opts#{bindings => #{id => ~"other"}}}
    }),
    Socket1 = go(~"patch", ~"/two", Socket0),
    ?assertEqual({~"two", ~"bob"}, denied_by(~"other", Socket1)).

%% A navigation that puts no page on screen: refused by its own middleware,
%% served as a full load (another layout, no such route), or failed.
page_left_on_screen_keeps_its_hooks(Config) when is_list(Config) ->
    Open = arizona_gated_page,
    Halt = fun(Req, _Bindings) -> {halt, arizona_req:redirect(Req, ~"/login")} end,
    Raise = fun(_Req, _Bindings) -> error(middleware_down) end,
    Routes = #{
        ~"/halted" => {Open, #{middlewares => [Halt]}},
        ~"/layout" => {Open, #{layouts => [{arizona_layout, render}]}},
        ~"/failed" => {Open, #{middlewares => [Raise]}}
    },
    [
        begin
            Socket0 = socket(Open, #{user => ~"ada"}, [gate(~"one")], Routes),
            {reply, Frame, Socket1} = arizona_socket:handle_in(nav(Kind, Path), Socket0),
            ?assertMatch(#{~"e" := [[?EFFECT_NAVIGATE, _, _]]}, decode(Frame)),
            ?assertEqual({~"one", ~"ada"}, denied_by(~"gated", Socket1))
        end
     || Kind <- [~"navigate", ~"patch"],
        Path <- [~"/halted", ~"/layout", ~"/failed", ~"/missing"]
    ].

%% A reconnect that waits for the client's `cached_fps` has not mounted its
%% page yet. An event that beats it is checked as any other, against the
%% bindings the upgrade's middlewares produced, and answered after the resync.
event_ahead_of_a_deferred_resync_is_checked(Config) when is_list(Config) ->
    Self = self(),
    Hook = fun(#{view_id := ViewId}, Bindings) ->
        Self ! {hook, {ViewId, Bindings}},
        {halt, [arizona_js:reload()]}
    end,
    Upgrade = #{user => ~"ada"},
    {reply, _, Socket0} = arizona_socket:init(
        arizona_gated_page, Upgrade, arizona_req_test_adapter:new(), #{
            reconnect => true, fps_follow => true, on_event => [Hook]
        }
    ),
    {reply_many, [Resync, Answer], _Socket1} = event(~"gated", 7, Socket0),
    ?assertMatch(#{~"o" := [[?OP_REPLACE, ~"gated", _]]}, decode(Resync)),
    ?assertEqual(#{~"r" => 7, ~"e" => [[?EFFECT_RELOAD]]}, decode(Answer)),
    ?assertEqual([{~"gated", Upgrade}], hooks_run()).

raising_hook_closes_crash(Config) when is_list(Config) ->
    ?assertEqual(4500, close_code(fun(_Event, _Bindings) -> error(store_down) end)),
    %% Naming no function is found at the first event, and refuses it the same way.
    ?assertEqual(4500, close_code({arizona_event_gate, no_such_hook})).

exiting_hook_closes_by_its_reason(Config) when is_list(Config) ->
    [
        ?assertEqual({Reason, Code}, {Reason, close_code(fun(_, _) -> exit(Reason) end)})
     || {Reason, Code} <- [
            {normal, 1000},
            {shutdown, 1000},
            {{shutdown, revoked}, 1000},
            {{shutdown, drain}, 1001},
            {revoked, 4500}
        ]
    ].

%% --------------------------------------------------------------------
%% Real servers
%% --------------------------------------------------------------------

%% Each case mounts the page while the access is good, runs an event on the root
%% and on the child, takes the access away on the server, and asserts the next
%% event of each is refused before its handler: no op, only the hook's effects.

revoked_role_blocks_the_next_event(Config) ->
    {Sock, _Id} = signed_in_page(Config),
    ok = application:set_env(arizona, test_event_gate_roles, #{~"ada" => member}),
    Denied = [[?EFFECT_DISPATCH_EVENT, ~"denied", #{}]],
    ?assertEqual({Denied, Denied}, refused(Sock)),
    %% The hook lists this event as safe, so it still runs.
    ?assertMatch(#{~"o" := [[?OP_TEXT, _, ~"eve"]]}, ws_event(Sock, ~"gated", ~"become")),
    ok = arizona_wire_client:ws_close(Sock).

deleted_session_blocks_the_next_event(Config) ->
    {Sock, Id} = signed_in_page(Config),
    ok = arizona_session_store_ets:delete(Id),
    ?assertEqual({[[?EFFECT_RELOAD]], [[?EFFECT_RELOAD]]}, refused(Sock)),
    ok = arizona_wire_client:ws_close(Sock).

%% Signed out by dropping the user alone: the session stays, and the middleware refuses it.
signed_out_session_blocks_the_next_event(Config) ->
    session_replaced_by(#{~"cart" => 1}, Config).

%% The page keeps the user it was opened for, so it must not act for the new one.
session_of_another_user_blocks_the_next_event(Config) ->
    session_replaced_by(#{~"user_id" => ~"eve"}, Config).

session_replaced_by(Session, Config) ->
    {Sock, Id} = signed_in_page(Config),
    ok = arizona_session_store_ets:put(Id, Session, arizona_session:max_age()),
    ?assertEqual({[[?EFFECT_RELOAD]], [[?EFFECT_RELOAD]]}, refused(Sock)),
    ok = arizona_wire_client:ws_close(Sock).

expired_session_blocks_the_next_event(Config) ->
    {Sock, Id} = signed_in_page(Config),
    {ok, Session} = arizona_session_store_ets:get(Id),
    %% The row past its deadline, as it stands before any sweep reaps it.
    Past = erlang:system_time(second) - 1,
    true = ets:insert(arizona_session_store_ets, {Id, Session, Past}),
    ?assertEqual({[[?EFFECT_RELOAD]], [[?EFFECT_RELOAD]]}, refused(Sock)),
    ok = arizona_wire_client:ws_close(Sock).

failing_session_store_blocks_the_next_event(Config) ->
    {Sock, _Id} = signed_in_page(Config),
    ok = application:set_env(arizona, session_store, arizona_failing_session_store),
    ?assertEqual({[[?EFFECT_RELOAD]], [[?EFFECT_RELOAD]]}, refused(Sock)),
    ok = arizona_wire_client:ws_close(Sock).

signed_in_page(Config) ->
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"user_id" => ~"ada"}, arizona_session:max_age()),
    {Name, Value, _Opts} = arizona_session:set_cookie_id(Id),
    Cookie = {~"cookie", <<Name/binary, "=", Value/binary>>},
    {ok, Sock} = arizona_wire_client:ws_connect(
        ?config(port, Config), ~"/secret", #{headers => [Cookie]}
    ),
    {text, Connect} = arizona_wire_client:ws_recv(Sock),
    #{~"a" := _} = json:decode(Connect),
    #{~"o" := [[?OP_TEXT, _, ~"1"]]} = ws_event(Sock, ~"gated", ~"bump"),
    #{~"o" := [[?OP_TEXT, _, ~"1"]]} = ws_event(Sock, ~"gated_child", ~"bump"),
    {Sock, Id}.

%% The effects the root's and the child's next `bump` are answered with. The
%% frame must hold nothing else: an op would mean the handler ran.
refused(Sock) ->
    [Root, Child] = [
        begin
            Frame = ws_event(Sock, ViewId, ~"bump"),
            ?assertEqual([~"e", ~"r"], lists:sort(maps:keys(Frame))),
            maps:get(~"e", Frame)
        end
     || ViewId <- [~"gated", ~"gated_child"]
    ],
    {Root, Child}.

ws_event(Sock, ViewId, Event) ->
    ok = arizona_wire_client:ws_send_json(Sock, [ViewId, Event, #{~"user" => ~"eve"}, 7]),
    {text, Frame} = arizona_wire_client:ws_recv(Sock),
    #{~"r" := 7} = json:decode(Frame).

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

%% A mounted page behind `Hooks`.
page(Hooks) ->
    {ok, Pid} = arizona_live:start_link(arizona_gated_page, #{}, undefined, [], #{
        on_event => Hooks
    }),
    {ok, ~"gated", _} = arizona_live:mount(Pid),
    Pid.

%% An event whose handler reports to this process that it ran.
tell(Pid, ViewId) ->
    arizona_live:handle_event(Pid, ViewId, ~"tell", #{notify => self()}).

%% The live process reports before it replies (or exits), so what it sent is here
%% by the time a call into it returns.
handlers_run() ->
    receive
        {handler_ran, Handler} -> [Handler | handlers_run()]
    after 0 -> []
    end.

hooks_run() ->
    receive
        {hook, What} -> [What | hooks_run()]
    after 0 -> []
    end.

pushed_ops() ->
    receive
        {arizona_push, _, Ops, _, _, _} -> Ops
    after 5000 -> error(no_push)
    end.

%% A hook refusing every event with an effect naming itself and the user the
%% middlewares identified.
gate(Name) ->
    fun(_Event, Bindings) ->
        User = maps:get(user, Bindings, null),
        {halt, [arizona_js:dispatch_event(Name, #{~"user" => User})]}
    end.

%% A route whose middleware identifies `User` and whose hook is `gate(Name)`.
gated(Name, User) ->
    Identify = fun(Req, Bindings) -> {cont, Req, Bindings#{user => User}} end,
    {arizona_gated_page, #{middlewares => [Identify], on_event => [gate(Name)]}}.

socket(Handler, Bindings, Hooks, Routes) ->
    Req = arizona_req_test_adapter:new(#{routes => Routes, headers => #{}}),
    {reply, _, Socket} = arizona_socket:init(Handler, Bindings, Req, #{on_event => Hooks}),
    Socket.

%% What the socket closes with when `Hook` ends the live process on an event. No
%% frame precedes the close: the event was not handled.
close_code(Hook) ->
    Socket0 = socket(arizona_gated_page, #{}, [Hook], #{}),
    Pid = arizona_socket:live_pid(Socket0),
    {ok, Socket1} = event(~"gated", 7, Socket0),
    receive
        {'EXIT', Pid, _} = Exit ->
            {close, Code, _, _} = arizona_socket:handle_info(Exit, Socket1),
            Code
    after 5000 -> error(no_exit)
    end.

%% Which hook, for which user, answers an event on `ViewId`; `handled` when the
%% handler does.
denied_by(ViewId, Socket) ->
    {reply, Frame, _Socket1} = event(ViewId, 7, Socket),
    case decode(Frame) of
        #{~"e" := [[?EFFECT_DISPATCH_EVENT, Name, #{~"user" := User}]]} -> {Name, User};
        #{~"o" := [_ | _]} -> handled
    end.

event(~"counter", Ref, Socket) ->
    event_frame([~"counter", ~"inc", #{}, Ref], Socket);
event(ViewId, Ref, Socket) ->
    event_frame([ViewId, ~"bump", #{}, Ref], Socket).

event_frame(Frame, Socket) ->
    arizona_socket:handle_in(iolist_to_binary(json:encode(Frame)), Socket).

%% A navigation that puts its page on screen, by a replace or in place.
go(Kind, Path, Socket0) ->
    {reply, Frame, Socket} = arizona_socket:handle_in(nav(Kind, Path), Socket0),
    #{~"r" := 3} = Reply = decode(Frame),
    ?assertNot(is_map_key(~"e", Reply)),
    Socket.

nav(Kind, Path) ->
    iolist_to_binary(json:encode([Kind, #{~"path" => Path, ~"qs" => ~""}, 3])).

decode(Frame) ->
    json:decode(iolist_to_binary(Frame)).
