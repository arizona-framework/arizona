-module(arizona_handmade).
-moduledoc """
A view whose template is written by hand, so its slots carry no source line, with as many
slots as it is told.
""".
-behaviour(arizona_stateful).
-export([mount/1, render/1, handle_event/3]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {
        #{
            id => ~"handmade",
            count => 0,
            text => ~"",
            slots => maps:get(slots, Bindings, 1),
            reads => maps:get(reads, Bindings, 0)
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(#{slots := N} = Bindings) ->
    Count = fun() ->
        _ = [az:get({key, K}, Bindings, none) || K <- lists:seq(1, az:get(reads, Bindings))],
        <<(integer_to_binary(az:get(count, Bindings)))/binary, (az:get(text, Bindings))/binary>>
    end,
    Title = fun() -> az:get(id, Bindings) end,
    #{
        s => [~"<div az-view az=\"t\""] ++ lists:duplicate(N + 1, ~"") ++ [~"</div>"],
        %% The second has no address, so the diff never updates it.
        d =>
            [{~"t", {attr, ~"title", Title}}, {undefined, Count}] ++
            [{integer_to_binary(Az), Count} || Az <- lists:seq(0, N - 1)],
        f => ~"handmade",
        backend => arizona_html
    }.

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"inc", _Payload, #{count := Count} = Bindings) ->
    {Bindings#{count => Count + 1}, #{}, []};
handle_event(<<"noisy", _/binary>>, _Payload, #{count := Count} = Bindings) ->
    Long = binary:copy(~"t", 500),
    {
        maps:merge(
            Bindings#{count => Count + 1, text => Long},
            #{<<"key", (integer_to_binary(N))/binary>> => N || N <- lists:seq(1, 200)}
        ),
        #{},
        [arizona_js:set_title(Long) || _ <- lists:seq(1, 30)]
    };
handle_event(<<"boom", _/binary>>, _Payload, _Bindings) ->
    error({boom_of_a_handler, lists:duplicate(100, binary:copy(~"b", 100))}).
