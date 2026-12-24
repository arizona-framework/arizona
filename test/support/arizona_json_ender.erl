-module(arizona_json_ender).
-include("arizona_stateful.hrl").
-export([mount/1]).
-export([render/1]).
-export([handle_event/3]).

%% A `?json` view that ends its own page on `end` (`arizona_live:disconnect/2`), so
%% a client sees a deliberate `1000` close of a socket that connected.

-spec mount(az:bindings()) -> az:mount_ret().
mount(_Bindings) ->
    {#{id => ~"ender"}, #{}}.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?json({'Text', [{id, ?get(id)}], [~"live"]}).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"end", _Payload, Bindings) ->
    ok = arizona_live:disconnect(self(), []),
    {Bindings, #{}, []}.
