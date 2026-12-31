-module(arizona_removed_binding).
-moduledoc """
A view that removes a binding it shows. It is its own child, given an id as `child`.
""".
-include("arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {
        #{
            id => maps:get(id, Bindings, ~"root"),
            child => maps:get(child, Bindings, none),
            note => ~"here",
            other => 0
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {'div', [{id, ?get(id)}, {title, ?get(note, ~"gone")}], [
            {p, [], [?get(note, ~"gone")]},
            {p, [], [?get(other)]},
            case ?get(child) of
                none -> ~"";
                Id -> ?stateful(?MODULE, #{id => Id})
            end
        ]}
    ).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"drop", _Payload, Bindings) ->
    {maps:remove(note, Bindings), #{}, []};
handle_event(~"other", _Payload, #{other := N} = Bindings) ->
    {Bindings#{other => N + 1}, #{}, []}.
