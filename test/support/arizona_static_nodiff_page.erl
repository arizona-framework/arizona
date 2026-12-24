-module(arizona_static_nodiff_page).
%% A page whose root is az-nodiff.
-include("arizona_stateful.hrl").
-export([mount/1, render/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(_Bindings) ->
    {#{id => ~"page"}, #{}}.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html({'div', [{id, ?get(id)}, az_nodiff, {class, ~"doc"}], [~"text"]}).
