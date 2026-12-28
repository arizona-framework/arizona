-module(arizona_child_ids_nodiff).
-include("arizona_stateful.hrl").
-export([mount/1]).
-export([render/1]).
-export([unmount/1]).

%% The child of `arizona_child_ids` whose own root is az-nodiff.

-spec mount(az:bindings()) -> az:mount_ret().
mount(#{id := Id, v := V, notify := Notify}) ->
    Notify ! {mounted, Id},
    {#{id => Id, v => V, notify => Notify}, #{}}.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html({'div', [{id, ?get(id)}, 'az-nodiff'], [?get(v)]}).

-spec unmount(az:bindings()) -> ok.
unmount(#{id := Id, notify := Notify}) ->
    Notify ! {unmounted, Id},
    ok.
