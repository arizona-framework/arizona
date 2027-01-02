-module(arizona_checked).
-moduledoc """
A page for the dev MCP's `check_pages`. It reads all it uses, and its `mode` is what it does
apart from that, much of it seen only by a page that is opened.
""".
-include("arizona_stateful.hrl").
-export([mount/1, render/1, handle_info/2, unmount/1]).
-export([note/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    Mode = maps:get(mode, Bindings, plain),
    ok = on_mount(Mode, maps:get(test, Bindings, undefined)),
    {
        #{
            id => ~"checked",
            title => ~"T",
            mode => Mode,
            rows => [],
            test => maps:get(test, Bindings, undefined)
        },
        #{}
    }.

on_mount(own_message, _Test) ->
    ?connected andalso ?send(~"checked", boom),
    ok;
on_mount(later_message, _Test) ->
    ?connected andalso ?send(~"checked", again),
    ok;
on_mount(part_fails, _Test) ->
    ?connected andalso exit({shutdown, {failed_to_start_child, part, no_database}}),
    ok;
on_mount(ends_itself, _Test) ->
    ?connected andalso ?send(~"checked", leave),
    ok;
on_mount(own_dictionary, _Test) ->
    undefined = erlang:put(arizona_checked, true),
    ok;
on_mount(greedy, _Test) ->
    ?connected andalso grow([]),
    ok;
on_mount(counted, Test) ->
    _ = Test ! {mounted, ?connected},
    ok;
on_mount(_Mode, _Test) ->
    ok.

grow(List) -> grow([List | List]).

%% `unsure`: a slot that is another each time it runs, so what it uses can't be told.
-spec render(az:bindings()) -> az:template().
render(#{mode := unsure} = Bindings) ->
    ?html({main, [{id, ?get(id)}], [another_number()]});
render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {h1, [], [?get(title)]},
            case ?get(mode) of
                same_id_twice ->
                    [
                        {p, [], [?stateful(arizona_counter, #{id => ~"one", count => 0})]},
                        {p, [], [?stateful(arizona_counter, #{id => ~"one", count => 0})]}
                    ];
                _ ->
                    ~""
            end,
            ?stateful(arizona_checked_rows, #{
                id => ~"rows",
                list => ?each(fun(#{name := Name}) -> {li, [], [Name]} end, ?get(rows))
            }),
            case ?get(mode) of
                with_child -> ?stateful(arizona_traced, #{id => ~"within"});
                _ -> ~""
            end
        ]}
    ).

another_number() ->
    erlang:unique_integer().

-spec handle_info(term(), az:bindings()) -> az:handle_info_ret().
handle_info(again, Bindings) ->
    _ = ?send(boom),
    {Bindings, #{}, []};
handle_info(leave, Bindings) ->
    ok = arizona_live:disconnect(self(), []),
    {Bindings, #{}, []};
handle_info(boom, _Bindings) ->
    error(boom_in_a_message).

-spec unmount(az:bindings()) -> ok.
unmount(#{mode := left}) ->
    error(boom_in_unmount);
unmount(#{mode := counted, test := Test}) ->
    _ = Test ! unmounted,
    ok;
unmount(_Bindings) ->
    ok.

%% An `on_mount` hook.
-spec note(az:bindings()) -> az:bindings().
note(Bindings) ->
    Bindings#{mode => own_message}.
