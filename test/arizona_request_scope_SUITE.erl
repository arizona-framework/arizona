-module(arizona_request_scope_SUITE).
-moduledoc """
What a request subscribed to, and a page's timers, end with its answer.
""".
-include_lib("stdlib/include/assert.hrl").

-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).

-export([page_ends_what_it_started/1]).
-export([action_ends_its_subscription/1]).
-export([loop_keeps_its_subscription/1]).
-export([stream_keeps_it_until_its_fun_returned/1]).
-export([upgrade_keeps_what_a_refusal_ends/1]).

all() ->
    [
        page_ends_what_it_started,
        action_ends_its_subscription,
        loop_keeps_its_subscription,
        stream_keeps_it_until_its_fun_returned,
        upgrade_keeps_what_a_refusal_ends
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(arizona),
    Config.

end_per_suite(Config) when is_list(Config) ->
    ok = application:stop(arizona).

%% A message works while the page is rendered, and one it left already is no trouble.
page_ends_what_it_started(Config) when is_list(Config) ->
    Page = fun() ->
        ok = subscribe(),
        ok = arizona_pubsub:subscribe(left, self()),
        ok = arizona_pubsub:unsubscribe(left, self()),
        Timer = arizona_live:send_after(~"page", 60000, tick),
        _ = arizona_live:send(~"page", tick),
        ok = arizona_pubsub:broadcast(topic, now),
        receive
            now -> Timer
        after 1000 -> error(no_message)
        end
    end,
    ?assertEqual(false, erlang:read_timer(arizona_request_scope:page(Page))),
    ?assertNot(is_subscribed()),
    ?assertEqual({messages, []}, process_info(self(), messages)),
    ?assertError(
        crash,
        arizona_request_scope:page(fun() ->
            ok = subscribe(),
            error(crash)
        end)
    ),
    ?assertNot(is_subscribed()).

action_ends_its_subscription(Config) when is_list(Config) ->
    ?assertMatch({{200, [], ~"ok"}, _}, action({200, [], ~"ok"})),
    ?assertNot(is_subscribed()),
    ?assertError(
        crash,
        arizona_request_scope:action(fun() ->
            ok = subscribe(),
            error(crash)
        end)
    ),
    ?assertNot(is_subscribed()).

loop_keeps_its_subscription(Config) when is_list(Config) ->
    ?assertMatch({{loop, 200, [], state}, _}, action({loop, 200, [], state})),
    ?assert(is_subscribed()),
    ok = arizona_pubsub:unsubscribe(topic, self()).

stream_keeps_it_until_its_fun_returned(Config) when is_list(Config) ->
    Stream = fun(Send) ->
        ok = arizona_pubsub:subscribe(another, self()),
        Send(is_subscribed())
    end,
    {{stream, 200, [], Scoped}, _} = action({stream, 200, [], Stream}),
    ?assert(is_subscribed()),
    ?assert(Scoped(fun(Subscribed) -> Subscribed end)),
    ?assertNot(is_subscribed()),
    ?assertEqual([], arizona_pubsub:subscribers(another)).

upgrade_keeps_what_a_refusal_ends(Config) when is_list(Config) ->
    Req = arizona_test:request(#{}),
    [
        begin
            Answered = arizona_request_scope:upgrade(fun() ->
                ok = subscribe(),
                Answer
            end),
            ?assertEqual({Answer, Keeps}, {Answered, is_subscribed()})
        end
     || {Answer, Keeps} <- [
            {{reply, 302, [], raw}, false}, {{upgrade, [], #{refused => true, req => Req}}, true}
        ]
    ],
    ok = arizona_pubsub:unsubscribe(topic, self()).

action(Reply) ->
    arizona_request_scope:action(fun() ->
        ok = subscribe(),
        {Reply, arizona_test:request(#{})}
    end).

subscribe() ->
    arizona_pubsub:subscribe(topic, self()).

is_subscribed() ->
    lists:member(self(), arizona_pubsub:subscribers(topic)).
