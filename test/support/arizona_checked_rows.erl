-module(arizona_checked_rows).
-moduledoc """
A view that is given its list ready made, by `arizona_checked`.
""".
-include("arizona_stateful.hrl").
-export([mount/1, render/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(#{id := Id, list := List}) ->
    {#{id => Id, list => List}, #{}}.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html({ul, [{id, ?get(id)}], [?get(list)]}).
