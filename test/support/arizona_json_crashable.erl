-module(arizona_json_crashable).
-include("arizona_stateful.hrl").
-export([mount/1]).
-export([render/1]).

%% A `?json` view whose mount crashes, so its crash is answered in its own backend.

-spec mount(az:bindings()) -> no_return().
mount(_Bindings) ->
    error(json_crash_on_mount).

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?json({'Text', [{id, ?get(id)}], []}).
