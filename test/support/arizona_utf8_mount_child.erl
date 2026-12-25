-module(arizona_utf8_mount_child).
-include("arizona_stateful.hrl").
-export([mount/1]).
-export([render/1]).
-export([handle_event/3]).

%% Fixture: the `?stateful` child of arizona_utf8_mount_page, reporting its
%% `mount/1` to the `notify` pid in its props. Its `break` event corrupts its value.

-spec mount(az:bindings()) -> az:mount_ret().
mount(Props) ->
    maps:get(notify, Props) ! {mounted, ?MODULE},
    {#{id => maps:get(id, Props), text => maps:get(text, Props)}, #{}}.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html({section, [{id, ?get(id)}], [{em, [], [?get(text)]}]}).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"break", _Payload, Bindings) ->
    {Bindings#{text => arizona_non_utf8_view:latin1()}, #{}, []}.
