-module(arizona_child_ids).
-include("arizona_stateful.hrl").
-export([mount/1]).
-export([render/1]).
-export([handle_event/3]).

%% One `?stateful` child in every place a slot can hold one, the id and the `v` prop
%% of each a binding of its own (`{Id, V}` under the place's name), so a test can put
%% another view in one place while the rest of the page stays as it is.

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {
        #{
            id => maps:get(id, Bindings, ~"page"),
            notify => maps:get(notify, Bindings, undefined),
            direct => {~"direct", ~"1"},
            branch => {~"branch", ~"1"},
            nested => {~"nested", ~"1"},
            stateless => {~"stateless", ~"1"},
            grandchild => {~"grandchild", ~"1"},
            nodiff => {~"nodiff", ~"1"},
            list => [{~"list", ~"1"}],
            stream => stream({~"stream", ~"1"}),
            inner_stream => stream({~"inner_stream", ~"1"})
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {section, [], [~"a ", kid(?get(direct), ?get(notify)), ~" z"]},
            {section, [], [
                case ?get(branch) of
                    none -> ~"";
                    Kid -> kid(Kid, ?get(notify))
                end
            ]},
            case ?get(nested) of
                none -> ~"";
                _ -> {section, [], [{p, [], [kid(?get(nested), ?get(notify))]}]}
            end,
            ?stateless(fun card/1, #{kid => ?get(stateless), notify => ?get(notify)}),
            ?stateful(arizona_child_ids_kid, #{
                id => ~"holder", v => ~"-", notify => ?get(notify), inner => ?get(grandchild)
            }),
            {section, [], [
                ?stateful(arizona_child_ids_nodiff, #{
                    id => element(1, ?get(nodiff)),
                    v => element(2, ?get(nodiff)),
                    notify => ?get(notify)
                })
            ]},
            {ul, [], [
                ?each(fun(Kid) -> {li, [], [kid(Kid, ?get(notify))]} end, ?get(list))
            ]},
            {ul, [], [
                ?each(
                    fun(Item, Key) ->
                        {li, [{az_key, Key}], [kid(maps:get(kid, Item), ?get(notify))]}
                    end,
                    ?get(stream)
                )
            ]},
            ?stateless(fun rows/1, #{items => ?get(inner_stream), notify => ?get(notify)})
        ]}
    ).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"put", #{place := list, kid := Kid}, Bindings) ->
    {Bindings#{list => [Kid]}, #{}, []};
handle_event(~"put", #{place := Place, kid := Kid}, Bindings) when
    Place =:= stream; Place =:= inner_stream
->
    #{Place := Stream} = Bindings,
    {Bindings#{Place => arizona_stream:update(Stream, ~"row", item(Kid))}, #{}, []};
handle_event(~"put", #{place := Place, kid := Kid}, Bindings) ->
    {Bindings#{Place => Kid}, #{}, []}.

kid({Id, V}, Notify) ->
    ?stateful(arizona_child_ids_kid, #{id => Id, v => V, notify => Notify}).

card(Bindings) ->
    ?html({section, [], [{b, [], [~"card"]}, kid(?get(kid), ?get(notify))]}).

rows(Bindings) ->
    ?html(
        {ul, [], [
            ?each(
                fun(Item, Key) ->
                    {li, [{az_key, Key}], [kid(maps:get(kid, Item), ?get(notify))]}
                end,
                ?get(items)
            )
        ]}
    ).

stream(Kid) -> arizona_stream:new(fun(#{key := Key}) -> Key end, [item(Kid)]).

item(Kid) -> #{key => ~"row", kid => Kid}.
