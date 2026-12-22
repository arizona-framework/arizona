-module(arizona_gated_page).
-moduledoc """
**TEST FIXTURE.** A route view with an embedded child (`arizona_gated_child`),
for `on_event` hooks. `tell` reports that the handler ran, so a suite can prove
it did not; `become` overwrites the `user` binding the route's middlewares set.
""".
-include("arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3, handle_info/2]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {
        #{
            id => maps:get(id, Bindings, ~"gated"),
            user => maps:get(user, Bindings, ~"none"),
            count => 0
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {p, [], [?get(user)]},
            {p, [], [?get(count)]},
            ?stateful(arizona_gated_child, #{id => ~"gated_child"})
        ]}
    ).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"bump", Payload, Bindings) ->
    Effects = maps:get(effects, Payload, []),
    {Bindings#{count => maps:get(count, Bindings) + 1}, #{}, Effects};
handle_event(~"become", #{~"user" := User}, Bindings) ->
    {Bindings#{user => User}, #{}, []};
handle_event(~"tell", #{notify := Pid}, Bindings) ->
    Pid ! {handler_ran, ?MODULE},
    {Bindings, #{}, []}.

-spec handle_info(term(), az:bindings()) -> az:handle_info_ret().
handle_info({set_count, N}, Bindings) ->
    {Bindings#{count => N}, #{}, []}.
