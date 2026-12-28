-module(arizona_view_ids_kid).
-include("arizona_stateful.hrl").
-export([mount/1]).
-export([render/1]).
-export([handle_event/3]).

%% The child view of `arizona_view_ids`: a count, its own button, and a `?local`.

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {#{id => maps:get(id, Bindings), count => 0}, #{}}.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {'div', [{id, ?get(id)}, {class, ~"kid"}], [
            {span, [{class, ~"count"}], [?get(count)]},
            {span, [{class, ~"local"}], [?local(~"mark", ~"-")]},
            {button, [{class, ~"inc"}, {az_click, arizona_js:push_event(~"inc")}], [~"+"]},
            {button, [{class, ~"set"}, {az_click, arizona_js:set(?get(id), ~"mark", ~"set")}], [
                ~"set"
            ]}
        ]}
    ).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"inc", _Payload, Bindings) ->
    {Bindings#{count => ?get(count) + 1}, #{}, []}.
