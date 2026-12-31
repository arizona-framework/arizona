-module(arizona_agent_guide_SUITE).
-moduledoc """
Holds `priv/agents.md` to the code: an example that is wrong would teach every
agent the same mistake. Each `erlang` block is either a whole module, which is
compiled, or terms, which are read as a config file reads them.
""".
-include_lib("stdlib/include/assert.hrl").

-export([all/0, init_per_suite/1, end_per_suite/1]).
-export([
    page_adds_and_removes/1,
    page_renders_in_its_layout/1,
    own_test_example_passes/1,
    slot_without_a_read_never_updates/1,
    clock_ticks_only_when_connected/1,
    routes_compile/1,
    every_field_is_saved/1,
    account_shows_who_is_in/1,
    dev_script_follows_the_reloader/1,
    script_names_the_hook/1,
    component_tells_its_page/1,
    form_checks_and_keeps_what_was_sent/1,
    everybody_in_the_room_hears/1,
    patch_shows_the_other_record/1,
    menu_stays_in_the_browser/1,
    chart_gets_its_points/1,
    login_writes_the_session/1,
    logout_clears_it/1,
    page_is_guarded/1,
    production_config_resolves/1,
    reloader_rule_is_valid/1,
    request_reaches_mount_through_a_step/1,
    location_kinds_are_as_told/1,
    named_macros_exist/1,
    compile_errors_exist/1,
    named_functions_exist/1,
    named_tools_exist/1
]).

all() ->
    [
        page_adds_and_removes,
        page_renders_in_its_layout,
        own_test_example_passes,
        slot_without_a_read_never_updates,
        clock_ticks_only_when_connected,
        routes_compile,
        every_field_is_saved,
        account_shows_who_is_in,
        dev_script_follows_the_reloader,
        script_names_the_hook,
        component_tells_its_page,
        form_checks_and_keeps_what_was_sent,
        everybody_in_the_room_hears,
        patch_shows_the_other_record,
        menu_stays_in_the_browser,
        chart_gets_its_points,
        login_writes_the_session,
        logout_clears_it,
        page_is_guarded,
        production_config_resolves,
        reloader_rule_is_valid,
        request_reaches_mount_through_a_step,
        location_kinds_are_as_told,
        named_macros_exist,
        compile_errors_exist,
        named_functions_exist,
        named_tools_exist
    ].

init_per_suite(Config) ->
    ok = application:set_env(arizona, secret_key, ~"0123456789abcdef0123456789abcdef"),
    {ok, _} = application:ensure_all_started(arizona),
    {ok, Guide} = file:read_file(filename:join(code:priv_dir(arizona), "agents.md")),
    {Modules, Terms} = lists:partition(fun is_module/1, erlang_blocks(Guide)),
    Dir = filename:join(proplists:get_value(priv_dir, Config), "guide"),
    ok = file:make_dir(Dir),
    Compiled = [compile_block(Block, Dir) || Block <- Modules],
    [{guide, Guide}, {modules, Compiled}, {terms, [read_terms(T, Dir) || T <- Terms]} | Config].

end_per_suite(Config) ->
    [
        begin
            true = code:delete(Module),
            code:purge(Module)
        end
     || Module <- proplists:get_value(modules, Config)
    ],
    ok = application:stop(arizona),
    application:unset_env(arizona, secret_key).

page_adds_and_removes(Config) when is_list(Config) ->
    with_view(todo_page, fun(Pid) ->
        {ok, [[_, _, ~"1" | _]], [], _} =
            arizona_live:handle_event(Pid, ~"page", ~"add", #{~"text" => ~"Milk"}),
        #{bindings := #{todos := Todos}} = arizona_live:view_state(Pid),
        ?assertMatch([#{text := ~"Milk"}], arizona_stream:to_list(Todos)),
        {ok, [_], [], _} = arizona_live:handle_event(Pid, ~"page", ~"remove", #{~"id" => 1}),
        #{bindings := #{todos := Left}} = arizona_live:view_state(Pid),
        ?assertEqual([], arizona_stream:to_list(Left))
    end).

page_renders_in_its_layout(Config) when is_list(Config) ->
    Html = iolist_to_binary(
        arizona_render:render_view_to_iolist(todo_page, #{layouts => [{todo_layout, render}]})
    ),
    [
        ?assertMatch({_, _}, binary:match(Html, Part))
     || Part <- [~"<!DOCTYPE html>", ~"Todos</title>", ~"<h1", ~"connect('/ws')"]
    ].

own_test_example_passes(Config) when is_list(Config) ->
    ok = call_guide(todo_page_tests, adds_a_todo_test, []).

%% The guide's first warning, on both sides: the two wrong slots stay, the right
%% one is the only op.
slot_without_a_read_never_updates(Config) when is_list(Config) ->
    with_view(guide_frozen, fun(Pid) ->
        {ok, Ops, [], _} = arizona_live:handle_event(Pid, ~"frozen", ~"inc", #{}),
        ?assertMatch([[_, _, ~"1"]], Ops)
    end).

clock_ticks_only_when_connected(Config) when is_list(Config) ->
    %% The whole map: a foreign key must not come along.
    ?assertEqual(
        {#{id => ~"clock", zone => ~"UTC", ticks => 0}, #{}},
        call_guide(guide_clock, mount, [#{foreign => 1}])
    ),
    %% Not armed: the tick itself would come only after a second.
    ?assertEqual(undefined, get('$arizona_timers')),
    %% Mounted in a live process it ticks, and the tick updates the page.
    with_view(guide_clock, fun(Pid) ->
        receive
            {arizona_push, ~"clock", [[_, _, ~"1"]], [], _, _} -> ok
        after 10_000 -> ct:fail({no_tick, arizona_live:view_state(Pid)})
        end
    end).

routes_compile(Config) ->
    [[[{arizona, [{server, #{routes := Routes}}]}]], Rebar | _] = terms(Config),
    ?assertMatch([{live, _, todo_page, _}, {ws, _, _}, {asset, _, _}], Routes),
    ?assertMatch([{deps, [arizona, arizona_roadrunner]}, {shell, [_ | _]}], Rebar),
    [_, {shell, Shell}] = Rebar,
    ?assertMatch(
        #{
            config := "config/sys.config",
            apps := [todo],
            app_reload_blacklist := [roadrunner, arizona_roadrunner, arizona]
        },
        maps:from_list(Shell)
    ),
    [Login] = [Block || [[{live, _, login_page, _} | _] = Block] <- terms(Config)],
    ?assertMatch([_, {post, _, my_auth, _}, {post, _, my_auth, _}, {live, _, _, _}], Login),
    ?assertEqual([], [Route || Route <- Routes ++ Login, not is_atom(arizona_route:kind(Route))]),
    %% The literal route is what the mount helper builds.
    [Mcp] = [Route || [{mcp, _, _, _} = Route] <- terms(Config)],
    ?assertEqual(arizona_dev_mcp:route(~"/mcp"), Mcp).

component_tells_its_page(Config) when is_list(Config) ->
    with_view(book_page, fun(Pid) ->
        {ok, [[_, _, ~"4"]], [], _} = arizona_live:handle_event(Pid, ~"stars", ~"more", #{}),
        #{bindings := #{rating := 4}, views := #{~"stars" := #{bindings := #{stars := 4}}}} =
            arizona_live:view_state(Pid),
        receive
            {arizona_push, ~"book", [_], [], _, _} -> ok
        after 5_000 -> ct:fail(the_page_did_not_change)
        end
    end).

%% The payloads are what the client's `formFields` sends for such a form.
every_field_is_saved(Config) when is_list(Config) ->
    with_view(settings_page, fun(Pid) ->
        Save = fun(Sent) ->
            {ok, _, [], _} = arizona_live:handle_event(Pid, ~"settings", ~"save", Sent),
            maps:get(bindings, arizona_live:view_state(Pid))
        end,
        Sent = #{~"plan" => ~"paid", ~"days[]" => [], ~"about" => ~"Hi"},
        ?assertMatch(
            #{plan := ~"paid", news := false, days := [], about := ~"Hi"}, Save(Sent)
        ),
        ?assertMatch(
            #{news := true, days := [~"tue"]},
            Save(Sent#{~"news" => ~"on", ~"days[]" => [~"tue"]})
        ),
        %% The form has a field for each name the handler reads, and shows what was saved.
        {ok, Html, _} = arizona_live:render_current(Pid),
        [
            ?assertMatch({_, _}, binary:match(Html, <<"name=\"", Name/binary, "\"">>))
         || Name <- [~"plan", ~"news", ~"days[]", ~"about"]
        ],
        Checked = fun(Field) ->
            {match, [[Input]]} = re:run(Html, <<"<input[^>]*", Field/binary, "[^>]*>">>, [global]),
            {Start, Length} = Input,
            binary:match(Html, ~" checked", [{scope, {Start, Length}}]) =/= nomatch
        end,
        ?assertEqual(
            [true, false, true],
            [Checked(Field) || Field <- [~"name=\"news\"", ~"value=\"mon\"", ~"value=\"tue\""]]
        )
    end).

account_shows_who_is_in(Config) when is_list(Config) ->
    Opts = #{bindings => #{user_id => 7}},
    Html = iolist_to_binary(arizona_render:render_view_to_iolist(account_page, Opts)),
    ?assertMatch({_, _}, binary:match(Html, ~"/logout")).

dev_script_follows_the_reloader(Config) when is_list(Config) ->
    Render = fun() ->
        iolist_to_binary(arizona_render:render_to_iolist(call_guide(dev_script, render, [#{}])))
    end,
    ?assertEqual(nomatch, binary:match(Render(), ~"<script")),
    ok = application:set_env(arizona, reloader, #{enabled => true, rules => []}),
    try
        ?assertMatch({_, _}, binary:match(Render(), ~"connect('/dev/reload')"))
    after
        application:unset_env(arizona, reloader)
    end.

%% The chart's element and the script name one hook, and the script the events.
script_names_the_hook(Config) ->
    {match, [[Script]]} = re:run(guide(Config), ~"(?ms)^```js\n(.*?)^```$", [
        global, {capture, all_but_first, binary}
    ]),
    Html = iolist_to_binary(arizona_render:render_view_to_iolist(chart_page, #{})),
    ?assertMatch({_, _}, binary:match(Html, ~"az-nodiff=")),
    {match, [Hook]} = re:run(Html, ~"az-hook=\"(\\w+)\"", [{capture, all_but_first, binary}]),
    [
        ?assertMatch({_, _}, binary:match(Script, Part))
     || Part <- [<<"hooks.", Hook/binary, " = {">>, ~"'chart:points'", ~"'ready'", ~"'picked'"]
    ].

form_checks_and_keeps_what_was_sent(Config) when is_list(Config) ->
    with_view(signup_page, fun(Pid) ->
        Sent = #{~"email" => ~"ada"},
        {ok, _, [], _} = arizona_live:handle_event(Pid, ~"signup", ~"check", Sent),
        #{bindings := Checked} = arizona_live:view_state(Pid),
        ?assertMatch(#{email := ~"ada", error := <<_, _/binary>>, done := false}, Checked),
        {ok, _, [], _} = arizona_live:handle_event(Pid, ~"signup", ~"save", Sent),
        ?assertMatch(#{bindings := #{done := false}}, arizona_live:view_state(Pid)),
        Good = #{~"email" => ~"ada@example.com"},
        {ok, _, [], _} = arizona_live:handle_event(Pid, ~"signup", ~"save", Good),
        ?assertMatch(#{bindings := #{done := true, error := ~""}}, arizona_live:view_state(Pid))
    end).

everybody_in_the_room_hears(Config) when is_list(Config) ->
    with_view(room_page, fun(Pid1) ->
        with_view(room_page, fun(Pid2) ->
            Say = #{~"text" => ~"Hello"},
            {ok, [], [], _} = arizona_live:handle_event(Pid1, ~"room", ~"say", Say),
            [
                ?assertMatch(#{bindings := #{said := ~"Hello"}}, arizona_live:view_state(Pid))
             || Pid <- [Pid1, Pid2]
            ],
            %% A navigation keeps the process, and the next page must not hear the room.
            _ = arizona_live:navigate(Pid2, menu_page, #{}),
            ?assertEqual([Pid1], arizona_pubsub:subscribers(room))
        end)
    end).

patch_shows_the_other_record(Config) when is_list(Config) ->
    with_view(user_page, fun(Pid) ->
        _ = arizona_live:patch(Pid, #{~"id" => ~"2"}, []),
        ?assertMatch(#{bindings := #{user := ~"2"}}, arizona_live:view_state(Pid))
    end).

menu_stays_in_the_browser(Config) when is_list(Config) ->
    Html = iolist_to_binary(arizona_render:render_view_to_iolist(menu_page, #{})),
    ?assertMatch({_, _}, binary:match(Html, ~"az-local")),
    ?assertEqual(nomatch, binary:match(Html, ~"<dialog open")).

chart_gets_its_points(Config) when is_list(Config) ->
    with_view(chart_page, fun(Pid) ->
        {ok, [], [Effect], _} = arizona_live:handle_event(Pid, ~"chart", ~"ready", #{}),
        ?assertEqual(
            arizona_js:dispatch_event(~"chart:points", #{~"points" => [1, 2, 3]}), Effect
        ),
        {ok, [[_, _, ~"2"]], [], _} =
            arizona_live:handle_event(Pid, ~"chart", ~"picked", #{~"point" => 2})
    end).

login_writes_the_session(Config) when is_list(Config) ->
    Ask = fun(Password) ->
        Body = <<"name=ada&password=", Password/binary>>,
        Req = arizona_test:request(#{
            method => ~"POST", path => ~"/login", body => Body, session => #{old => 1}
        }),
        call_guide(my_auth, login, [Req, #{state => #{}, bindings => #{}}])
    end,
    {{200, _, _} = Reply, In} = Ask(~"right"),
    %% In full: the open socket does not see the new cookie.
    ?assertEqual(
        arizona_controller:reply_effects([arizona_js:navigate(~"/account", #{full => true})]),
        Reply
    ),
    ?assertEqual(#{~"user_id" => 7}, arizona_req:session(In)),
    {{422, _, _}, Out} = Ask(~"wrong"),
    ?assertNot(is_map_key(~"user_id", arizona_req:session(Out))).

logout_clears_it(Config) when is_list(Config) ->
    Req = arizona_test:request(#{method => ~"POST", session => #{user_id => 7}}),
    {{200, _, _}, Out} = call_guide(my_auth, logout, [Req, #{state => #{}, bindings => #{}}]),
    ?assertEqual(#{}, arizona_req:session(Out)).

page_is_guarded(Config) ->
    [[#{middlewares := Steps}]] = [
        [Opts || {live, ~"/account", _, Opts} <- Block]
     || [[{live, _, login_page, _} | _] = Block] <- terms(Config)
    ],
    {halt, Halted} = arizona_middleware:apply_middlewares(Steps, arizona_test:request(), #{}),
    ?assertEqual({302, ~"/login"}, arizona_req:halted_redirect(Halted)),
    Known = arizona_test:request(#{session => #{user_id => 7}}),
    ?assertMatch(
        {cont, _, #{user_id := 7}}, arizona_middleware:apply_middlewares(Steps, Known, #{})
    ).

%% Only `server` is resolved at the start. The key is read when it is first needed.
production_config_resolves(Config) ->
    [Settings] = [S || [[{arizona, [{secret_key, Key} | _] = S}]] <- terms(Config), is_tuple(Key)],
    #{secret_key := KeyRef, server := Server} = maps:from_list(Settings),
    true = os:unsetenv("SECRET_KEY"),
    ?assertMatch(#{transport_opts := [{port, 8080}]}, arizona_config:resolve(Server)),
    ?assertError(_, arizona_config:resolve(KeyRef)),
    true = os:putenv("SECRET_KEY", "0123456789abcdef0123456789abcdef"),
    try
        ?assertEqual(~"0123456789abcdef0123456789abcdef", arizona_config:resolve(KeyRef))
    after
        os:unsetenv("SECRET_KEY")
    end.

reloader_rule_is_valid(Config) ->
    [#{rules := [Rule]} = Reloader] = [R || [{reloader, R}] <- terms(Config)],
    #{directory := "src", patterns := [Pattern], callback := Callback} = Rule,
    ?assertEqual(arizona_watcher_fs, maps:get(watcher, Reloader)),
    ?assertEqual(match, re:run("src/a.erl", Pattern, [{capture, none}])),
    ?assertEqual(fun arizona_reloader:reload_erl/1, Callback).

request_reaches_mount_through_a_step(Config) when is_list(Config) ->
    Req = arizona_test:request(#{
        path => ~"/users/7", bindings => #{~"id" => ~"7"}, qs => ~"tab=2"
    }),
    ?assertMatch(
        {cont, _, #{~"id" := ~"7", params := [{~"tab", ~"2"}]}},
        arizona_middleware:apply_middlewares([{todo_steps, params}], Req, #{})
    ).

%% The code answers so, and the guide's sentence names just these answers.
location_kinds_are_as_told(Config) ->
    [_, Told] = binary:split(guide(Config), ~"`arizona_req:location_kind/1`"),
    [Sentence, _] = binary:split(Told, ~"\n- "),
    Urls = [~"/a", ~"https://a.example", ~"javascript:a", ~"mailto:a@b.example", ~"tel:1"],
    Kinds = [arizona_req:location_kind(Url) || Url <- Urls],
    ?assertEqual([local, external, unsafe, unsafe, unsafe], Kinds),
    ?assertEqual(
        [
            ~"local",
            ~"external",
            ~"unsafe",
            ~"javascript:",
            ~"mailto:",
            ~"tel:",
            ~"unsafe",
            ~"local"
        ],
        code_spans(Sentence)
    ).

%% The `assert` ones are the standard library's.
named_macros_exist(Config) ->
    {match, Used} = re:run(guide(Config), ~"\\?(?!assert)([a-z_]+)", [
        global, {capture, all_but_first, binary}
    ]),
    Headers = filelib:wildcard(filename:join([code:lib_dir(arizona), "include", "*.hrl"])),
    Text = [element(2, {ok, _} = file:read_file(File)) || File <- Headers],
    {match, Defined} = re:run(Text, ~"-define\\(([a-z_]+)", [
        global, {capture, all_but_first, binary}
    ]),
    ?assertEqual([], lists:usort(lists:append(Used)) -- lists:append(Defined)).

compile_errors_exist(Config) ->
    [_, Section] = binary:split(guide(Config), ~"## Compile errors"),
    [Table, _] = binary:split(Section, ~"\n## "),
    Rows = [Row || <<"| `", _/binary>> = Row <- binary:split(Table, ~"\n", [global])],
    Names = [Name || Row <- Rows, Name <- code_spans(hd(binary:split(Row, ~" | ")))],
    ?assert(length(Names) > 5),
    Atoms = atoms(arizona_parse_transform),
    ?assertEqual([], [N || N <- [~"latin1_binary_literal" | Names], not lists:member(N, Atoms)]).

named_functions_exist(Config) ->
    {ok, Named} = re:compile(~"^(arizona_[a-z_]+):([a-z_]+)/([0-9,]+)$"),
    Calls = [
        {binary_to_atom(M), binary_to_atom(F), binary_to_integer(A)}
     || Span <- code_spans(guide(Config)),
        {match, [M, F, As]} <- [re:run(Span, Named, [{capture, all_but_first, binary}])],
        A <- binary:split(As, ~",", [global])
    ],
    ?assert(length(Calls) > 5),
    ?assertEqual(
        [],
        [
            {M, F, A}
         || {M, F, A} <- Calls,
            {module, M} =/= code:ensure_loaded(M) orelse not erlang:function_exported(M, F, A)
        ]
    ).

named_tools_exist(Config) ->
    [_, Section] = binary:split(guide(Config), ~"| Question | Tool |"),
    [Table, _] = binary:split(Section, ~"\n\n"),
    %% A span with a space is a shell command.
    Named = [Span || Span <- code_spans(Table), binary:match(Span, ~" ") =:= nomatch],
    ?assert(length(Named) > 4),
    {ok, _, _, State} = arizona_dev_mcp:init(#{}),
    Tools = [Name || #{name := Name} <- arizona_dev_mcp:tools(State)],
    ?assertEqual([], Named -- Tools).

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

%% The modules exist only once the suite has compiled them.
call_guide(Module, Function, Args) ->
    apply(Module, Function, Args).

guide(Config) ->
    proplists:get_value(guide, Config).

terms(Config) ->
    proplists:get_value(terms, Config).

with_view(Handler, Fun) ->
    {ok, Pid} = arizona_live:start_link(Handler, #{}, self(), []),
    _ = arizona_live:mount_and_render(Pid),
    try
        Fun(Pid)
    after
        arizona_live:stop(Pid)
    end.

erlang_blocks(Guide) ->
    {match, Blocks} = re:run(Guide, ~"(?ms)^```erlang\n(.*?)^```$", [
        global, {capture, all_but_first, binary}
    ]),
    [Block || [Block] <:- Blocks].

%% Inline code only: a fence's own backticks and what it holds are left out.
code_spans(Text) ->
    Prose = re:replace(Text, ~"(?ms)^```.*?^```$", ~"", [global, {return, binary}]),
    case re:run(Prose, ~"`([^`\n]+)`", [global, {capture, all_but_first, binary}]) of
        {match, Spans} -> [Span || [Span] <:- Spans];
        nomatch -> []
    end.

is_module(<<"-module(", _/binary>>) -> true;
is_module(_Block) -> false.

compile_block(Block, Dir) ->
    {match, [Name]} = re:run(Block, ~"^-module\\((\\w+)\\)", [{capture, all_but_first, list}]),
    File = filename:join(Dir, Name ++ ".erl"),
    ok = file:write_file(File, Block),
    {ok, Module, Beam} = compile:file(File, [binary, return_errors, warnings_as_errors, report]),
    {module, Module} = code:load_binary(Module, File, Beam),
    Module.

read_terms(Block, Dir) ->
    File = filename:join(Dir, "terms.config"),
    ok = file:write_file(File, Block),
    {ok, Terms} = file:consult(File),
    Terms.

atoms(Module) ->
    %% The file, not `code:which/1`, which names none for a cover-compiled module.
    Beam = filename:join([code:lib_dir(arizona), "ebin", atom_to_list(Module)]),
    {ok, {Module, [{atoms, Atoms}]}} = beam_lib:chunks(Beam, [atoms]),
    [atom_to_binary(Atom) || {_, Atom} <:- Atoms].
