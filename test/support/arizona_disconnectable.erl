-module(arizona_disconnectable).
-moduledoc """
**TEST FIXTURE.** A counter whose `leave` event ends its own page with
`arizona_live:disconnect/2`, and which reports its unmount to the `notify`
binding when a suite passes one.
""".
-include("arizona_stateful.hrl").
-export([mount/1]).
-export([render/1]).
-export([handle_event/3]).
-export([unmount/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {
        #{
            id => ~"disconnectable",
            count => 0,
            notify => maps:get(notify, Bindings, undefined)
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html({'div', [{id, ?get(id)}], [?get(count)]}).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"inc", _Payload, #{count := Count} = Bindings) ->
    {Bindings#{count => Count + 1}, #{}, []};
handle_event(~"leave", _Payload, #{count := Count} = Bindings) ->
    ok = arizona_live:disconnect(self(), [arizona_js:navigate(~"/bye", #{full => true})]),
    {Bindings#{count => Count + 1}, #{}, [arizona_js:set_title(~"Leaving")]}.

-spec unmount(az:bindings()) -> ok.
unmount(#{notify := undefined}) ->
    ok;
unmount(#{id := Id, notify := Notify}) ->
    Notify ! {unmounted, Id},
    ok.
