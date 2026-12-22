-module(arizona_gated_child).
-moduledoc """
**TEST FIXTURE.** The child view `arizona_gated_page` embeds, for `on_event` hooks.
""".
-include("arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {#{id => maps:get(id, Bindings), count => 0}, #{}}.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html({section, [{id, ?get(id)}], [{p, [], [?get(count)]}]}).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"bump", _Payload, Bindings) ->
    {Bindings#{count => maps:get(count, Bindings) + 1}, #{}, []};
handle_event(~"tell", #{notify := Pid}, Bindings) ->
    Pid ! {handler_ran, ?MODULE},
    {Bindings, #{}, []}.
