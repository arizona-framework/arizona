-module(arizona_traced).
-moduledoc """
A page for the dev MCP's `trace_view`, with a slot of each kind and events that change
something, nothing, or crash. It is its own child.
""".
-include("arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3, handle_info/2, handle_drain/2]).
-export([refuse/2, add_effect/2]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {
        #{
            id => maps:get(id, Bindings, ~"traced"),
            child => maps:get(child, Bindings, none),
            count => 0,
            label => ~"L",
            boom => false,
            zap => []
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {'div', [{id, ?get(id)}, {class, ?get(label)}], [
            {p, [], [?get(count)]},
            {p, [], [arizona_dev_mcp_frozen(maps:get(count, Bindings))]},
            {p, [], [?local(~"note", ?get(count))]},
            zap(?get(zap)),
            case ?get(boom) of
                true -> error(boom_in_a_slot);
                false -> ~""
            end,
            case ?get(child) of
                none -> ~"";
                Id -> ?stateful(?MODULE, #{id => Id, count => ?get(given, 0)})
            end
        ]}
    ).

%% The name is made here, so that only the render can prove it.
zap([]) ->
    ~"";
zap(Command) ->
    #{
        s => [~"<i", ~"></i>"],
        d => [{~"zap", {attr, ~"az-traced-zap", fun() -> Command end}}],
        f => ~"zap",
        backend => arizona_html
    }.

%% Not through `?get`, so the slot reads nothing.
arizona_dev_mcp_frozen(Count) -> Count.

%% `no_list` returns a wrong list on purpose.
-dialyzer({no_improper_lists, handle_event/3}).
-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"inc", _Payload, #{count := Count} = Bindings) ->
    {Bindings#{count => Count + 1}, #{}, [arizona_js:set_title(~"Up")]};
handle_event(~"reset", _Payload, Bindings) ->
    {Bindings, #{label => ~"later"}, []};
handle_event(~"odd_effect", _Payload, Bindings) ->
    {Bindings, #{}, [{arizona_effect, [99, x]}]};
handle_event(~"no_list", _Payload, Bindings) ->
    {Bindings, #{}, [arizona_js:reload() | arizona_js:reload()]};
handle_event(~"noisy", _Payload, Bindings) ->
    {Bindings, #{}, [arizona_js:set_title(binary:copy(~"t", 500)) || _ <- lists:seq(1, 30)]};
handle_event(~"odd_exit", _Payload, _Bindings) ->
    exit({data, [{1, 2, 3, 4}]});
handle_event(~"to_child", _Payload, Bindings) ->
    {Bindings#{given => 1}, #{}, []};
handle_event(~"new_command", _Payload, Bindings) ->
    {Bindings#{zap => arizona_js:push_event(~"inc")}, #{}, []};
handle_event(~"not_text", _Payload, Bindings) ->
    {Bindings#{label => <<255>>}, #{}, []};
handle_event(~"leave", _Payload, Bindings) ->
    ok = arizona_live:disconnect(self(), []),
    {Bindings, #{}, []};
handle_event(~"timeout_exit", _Payload, _Bindings) ->
    exit(timeout);
handle_event(~"wait", _Payload, Bindings) ->
    receive
        go_on -> {Bindings#{count => 100}, #{}, []}
    after 10_000 -> error(nobody_said_go_on)
    end;
handle_event(~"boom", _Payload, Bindings) ->
    {Bindings#{boom => true}, #{}, []}.

-spec handle_info(term(), az:bindings()) -> az:handle_info_ret().
handle_info(tick, #{count := Count} = Bindings) ->
    {Bindings#{count => Count + 1}, #{}, []}.

-spec handle_drain(integer(), az:bindings()) -> arizona_stateful:handle_drain_ret().
handle_drain(_Deadline, Bindings) ->
    {Bindings#{label => ~"draining"}, #{}, []}.

%% `on_event` hooks.
-spec refuse(map(), map()) -> {cont | halt, [arizona_effect:cmd()]}.
refuse(#{event := ~"refused"}, _Bindings) -> {halt, [arizona_js:reload()]};
refuse(#{event := ~"refused_quietly"}, _Bindings) -> {halt, []};
refuse(_Event, _Bindings) -> {cont, []}.

-spec add_effect(map(), map()) -> {cont, [arizona_effect:cmd()]}.
add_effect(_Event, _Bindings) -> {cont, [arizona_js:reload()]}.
