-module(arizona_session_gate).
-moduledoc """
**TEST FIXTURE.** A counter behind the `on_event` hook of
`arizona_session_gate_controller`. The count is the user's, kept on the server, so a
page mounted later shows whether a refused click reached `handle_event/3`. Drives
`e2e/parallel/arizona_session_gate.spec.js`.
""".
-include("arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    User = maps:get(user, Bindings),
    {
        #{
            id => ~"page",
            title => maps:get(title, Bindings),
            user => User,
            count => arizona_session_gate_controller:count(User)
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {h1, [], [?get(title)]},
            {p, [{id, ~"count"}], [?get(count)]},
            {button, [{id, ~"inc"}, {az_click, arizona_js:push_event(~"inc")}], [~"+"]}
        ]}
    ).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"inc", _Payload, Bindings) ->
    Count = arizona_session_gate_controller:increment(maps:get(user, Bindings)),
    {Bindings#{count => Count}, #{}, []}.
