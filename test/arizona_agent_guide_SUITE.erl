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
        request_reaches_mount_through_a_step,
        location_kinds_are_as_told,
        named_macros_exist,
        compile_errors_exist,
        named_functions_exist,
        named_tools_exist
    ].

init_per_suite(Config) ->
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
    ok = application:stop(arizona).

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
    [[[{arizona, [{server, #{routes := Routes}}]}]], Rebar, [Mcp]] = proplists:get_value(
        terms, Config
    ),
    ?assertMatch([{live, _, todo_page, _}, {ws, _, _}, {asset, _, _}], Routes),
    ?assertMatch([{deps, [arizona, arizona_roadrunner]}, {shell, [_ | _]}], Rebar),
    [_, {shell, Shell}] = Rebar,
    ?assertMatch(
        #{config := "config/sys.config", apps := [todo], app_reload_blacklist := [roadrunner]},
        maps:from_list(Shell)
    ),
    %% The literal route is what the mount helper builds.
    ?assertEqual(arizona_dev_mcp:route(~"/mcp"), Mcp).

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
        [~"local", ~"external", ~"unsafe", ~"javascript:", ~"mailto:", ~"tel:"],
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
    Named = code_spans(Table),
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
