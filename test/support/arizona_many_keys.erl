-module(arizona_many_keys).
-moduledoc """
Keeps every binding it is given, for tools that list a view's bindings, and
holds a child view when given its id as `child`.
""".
-include("arizona_stateful.hrl").
-export([mount/1, render/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {maps:merge(#{id => ~"many"}, Bindings), #{}}.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {'div', [{id, ?get(id)}], [
            case ?get(child, none) of
                none -> ~"";
                Id -> ?stateful(arizona_counter, #{id => Id, count => 0})
            end
        ]}
    ).
