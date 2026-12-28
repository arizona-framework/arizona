-module(arizona_child_ids_kid).
-include("arizona_stateful.hrl").
-export([mount/1]).
-export([render/1]).
-export([handle_event/3]).
-export([handle_info/2]).
-export([unmount/1]).

%% The child of `arizona_child_ids`: reports its mounts and unmounts to `notify`, keeps
%% a count of its own, arms a timer on request, and renders a child in turn when its
%% `inner` prop names one.

-spec mount(az:bindings()) -> az:mount_ret().
mount(#{id := Id, v := V, notify := Notify} = Props) ->
    Notify ! {mounted, Id},
    {
        #{
            id => Id,
            v => V,
            notify => Notify,
            inner => maps:get(inner, Props, undefined),
            count => 0
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {'div', [{id, ?get(id)}], [
            {i, [], [?get(v)]},
            {b, [], [?get(count)]},
            case ?get(inner) of
                undefined ->
                    ~"";
                {Id, V} ->
                    ?stateful(arizona_child_ids_kid, #{id => Id, v => V, notify => ?get(notify)})
            end
        ]}
    ).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"inc", _Payload, Bindings) ->
    {Bindings#{count => ?get(count) + 1}, #{}, []};
handle_event(~"arm", _Payload, Bindings) ->
    ?send_after(60_000, late),
    {Bindings, #{}, []};
handle_event(~"inner", #{kid := Kid}, Bindings) ->
    {Bindings#{inner => Kid}, #{}, []}.

-spec handle_info(term(), az:bindings()) -> az:handle_info_ret().
handle_info(late, Bindings) ->
    {Bindings, #{}, []}.

-spec unmount(az:bindings()) -> ok.
unmount(#{id := Id, notify := Notify}) ->
    Notify ! {unmounted, Id},
    ok.
