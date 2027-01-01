-module(arizona_explained).
-moduledoc """
A page with a slot of each kind for the dev MCP's `explain_template`, two of them written so
that a change never reaches them.
""".
-include("arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).
-export([badge/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {
        #{
            id => maps:get(id, Bindings, ~"explained"),
            count => 0,
            label => ~"L",
            kind => ~"k",
            open => maps:get(open, Bindings, true),
            items => maps:get(items, Bindings, [#{text => ~"one"}, #{text => ~"two"}]),
            suffix => ~"!",
            fail => maps:get(fail, Bindings, false)
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {'div', [{id, ?get(id)}, {class, [~"k-", ?get(kind)]}], [
            {p, [], [?get(count)]},
            {p, [], [arizona_explained_frozen(maps:get(count, Bindings))]},
            {p, [], [helper(Bindings)]},
            {p, [], [arizona_lowercase(~"CONSTANT")]},
            case ?get(open) of
                true -> {b, [{title, ?get(label)}], [?get(count)]};
                false -> ~"closed"
            end,
            ?each(fun(#{text := Text}) -> {li, [], [Text, ?get(suffix)]} end, ?get(items)),
            ?stateless(fun badge/1, #{text => ?get(label)}),
            ?stateful(arizona_counter, #{id => ~"kid", count => ?get(count)}),
            {i, [], [?local(~"note", ~"n")]},
            ?html({u, [az_nodiff], [?get(label)]}),
            case ?get(fail) of
                true -> ?get(no_such_binding);
                ~"greedy" -> length(grow([]));
                false -> ~""
            end,
            case ?connected of
                true -> ?get(label);
                false -> ~"offline"
            end
        ]}
    ).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(_Event, _Payload, Bindings) ->
    {Bindings, #{}, []}.

-spec badge(az:bindings()) -> az:template().
badge(Bindings) ->
    ?html({em, [], [?get(text)]}).

grow(List) -> grow([List | List]).

%% Read outside `?get`, so the slot depends on nothing.
arizona_explained_frozen(Count) -> Count.

arizona_lowercase(Text) -> string:lowercase(Text).

%% A statement before the template keeps it a call, whose reads are the template's alone.
helper(Bindings) ->
    Title = ~"T",
    ?html({span, [{title, Title}], [?get(label)]}).
