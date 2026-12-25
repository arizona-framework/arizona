-module(arizona_pubsub_SUITE).
-include_lib("stdlib/include/assert.hrl").
-export([
    all/0,
    groups/0,
    init_per_suite/1,
    end_per_suite/1,
    end_per_testcase/2
]).
-export([
    join_leave/1,
    broadcast/1,
    broadcast_from/1,
    multiple_subscribers/1,
    cross_group_isolation/1,
    empty_group/1,
    subscriber_cleanup/1,
    message_ordering/1,
    duplicate_join/1,
    raced_join_delivers_per_membership/1,
    raced_join_unsubscribe_clears_all/1,
    monitor_reports_join_and_leave/1
]).

all() ->
    [{group, tests}].

groups() ->
    [
        {tests, [sequence], [
            join_leave,
            broadcast,
            broadcast_from,
            multiple_subscribers,
            cross_group_isolation,
            empty_group,
            subscriber_cleanup,
            message_ordering,
            duplicate_join,
            raced_join_delivers_per_membership,
            raced_join_unsubscribe_clears_all,
            monitor_reports_join_and_leave
        ]}
    ].

%% A scope left running after the suite holds the registered name, so a later
%% suite starting the arizona app fails with `{already_started, Pid}` from
%% `arizona_sup`. Stop only a scope this suite started.
init_per_suite(Config) ->
    Pubsub =
        case erlang:whereis(arizona_pubsub) of
            undefined ->
                {ok, Pid} = pg:start_link(arizona_pubsub),
                true = unlink(Pid),
                Pid;
            _Running ->
                already_running
        end,
    [{pubsub, Pubsub} | Config].

end_per_suite(Config) when is_list(Config) ->
    case proplists:get_value(pubsub, Config) of
        already_running -> ok;
        Pid -> ok = gen_server:stop(Pid)
    end.

end_per_testcase(_TC, _Config) ->
    %% Clean up: leave all groups this process may have joined.
    lists:foreach(
        fun(Group) ->
            case lists:member(self(), arizona_pubsub:subscribers(Group)) of
                true -> arizona_pubsub:unsubscribe(Group, self());
                false -> ok
            end
        end,
        [test_group, group_a, group_b, order_group]
    ),
    _ = flush(),
    ok.

join_leave(Config) when is_list(Config) ->
    ?assertEqual([], arizona_pubsub:subscribers(test_group)),
    ok = arizona_pubsub:subscribe(test_group, self()),
    ?assert(lists:member(self(), arizona_pubsub:subscribers(test_group))),
    ok = arizona_pubsub:unsubscribe(test_group, self()),
    ?assertNot(lists:member(self(), arizona_pubsub:subscribers(test_group))).

broadcast(Config) when is_list(Config) ->
    ok = arizona_pubsub:subscribe(test_group, self()),
    ok = arizona_pubsub:broadcast(test_group, hello),
    receive
        hello -> ok
    after 1000 -> ct:fail(timeout)
    end.

broadcast_from(Config) when is_list(Config) ->
    Self = self(),
    %% Every other subscriber still gets the message; it reports what it received.
    Subscriber = fun() ->
        Pid = spawn_link(fun() ->
            ok = arizona_pubsub:subscribe(test_group, self()),
            Self ! {ready, self()},
            receive
                Msg -> Self ! {self(), Msg}
            after 5000 -> exit(timeout)
            end
        end),
        ok = await({ready, Pid}),
        Pid
    end,
    %% One before the sender and one after, so skipping it must not end the send.
    Before = Subscriber(),
    ok = arizona_pubsub:subscribe(test_group, self()),
    After = Subscriber(),
    Others = [Before, After],
    ok = arizona_pubsub:broadcast_from(self(), test_group, excluded),
    [ok, ok] = [await({Pid, excluded}) || Pid <- Others],
    timer:sleep(50),
    ?assertEqual([], flush()).

multiple_subscribers(Config) when is_list(Config) ->
    Self = self(),
    Pids = [
        spawn_link(fun() ->
            ok = arizona_pubsub:subscribe(test_group, self()),
            Self ! {joined, self()},
            receive
                msg -> Self ! {got, self()}
            after 5000 -> exit(timeout)
            end
        end)
     || _ <- [1, 2, 3]
    ],
    [
        receive
            {joined, P} -> ok
        after 1000 -> ct:fail({join_timeout, P})
        end
     || P <- Pids
    ],
    ok = arizona_pubsub:broadcast(test_group, msg),
    Received = [
        receive
            {got, P} -> P
        after 1000 -> ct:fail({timeout, P})
        end
     || P <- Pids
    ],
    ?assertEqual(lists:sort(Pids), lists:sort(Received)).

cross_group_isolation(Config) when is_list(Config) ->
    ok = arizona_pubsub:subscribe(group_a, self()),
    ok = arizona_pubsub:broadcast(group_b, leaked),
    timer:sleep(50),
    ?assertEqual([], flush()).

empty_group(Config) when is_list(Config) ->
    ?assertEqual(ok, arizona_pubsub:broadcast(test_group, nobody_here)).

subscriber_cleanup(Config) when is_list(Config) ->
    Pid = spawn(fun() ->
        receive
            stop -> ok
        after 5000 -> exit(timeout)
        end
    end),
    ok = arizona_pubsub:subscribe(test_group, Pid),
    ?assert(lists:member(Pid, arizona_pubsub:subscribers(test_group))),
    exit(Pid, kill),
    timer:sleep(50),
    ?assertNot(lists:member(Pid, arizona_pubsub:subscribers(test_group))).

message_ordering(Config) when is_list(Config) ->
    ok = arizona_pubsub:subscribe(order_group, self()),
    ok = arizona_pubsub:broadcast(order_group, 1),
    ok = arizona_pubsub:broadcast(order_group, 2),
    ok = arizona_pubsub:broadcast(order_group, 3),
    receive
        1 -> ok
    after 1000 -> ct:fail(timeout)
    end,
    receive
        2 -> ok
    after 1000 -> ct:fail(timeout)
    end,
    receive
        3 -> ok
    after 1000 -> ct:fail(timeout)
    end.

duplicate_join(Config) when is_list(Config) ->
    ok = arizona_pubsub:subscribe(test_group, self()),
    {error, already_joined} = arizona_pubsub:subscribe(test_group, self()),
    Count = length([
        P
     || P <- arizona_pubsub:subscribers(test_group),
        P =:= self()
    ]),
    ?assertEqual(1, Count),
    ok = arizona_pubsub:broadcast(test_group, dup_msg),
    receive
        dup_msg -> ok
    after 1000 -> ct:fail(timeout)
    end,
    timer:sleep(50),
    %% Should have received exactly one copy.
    ?assertEqual([], flush()).

%% `subscribe/2` reads membership then joins, so two concurrent subscribes of the
%% same pid can both reach `pg` (which has no atomic join-if-absent) and leave it
%% holding two memberships for one subscriber. That state is what these two cases
%% construct directly -- joining twice through `pg` is exactly what the race
%% produces. `broadcast/2` deliberately iterates the raw membership list (no
%% per-message usort -- sorting every broadcast to dedupe a state that requires
%% two concurrent subscribes of the SAME pid is pure fan-out overhead), so this
%% pathological state delivers one copy per membership; `subscribers/1` still
%% reports the pid once and `unsubscribe/2` clears every membership.
raced_join_delivers_per_membership(Config) when is_list(Config) ->
    ok = pg:join(arizona_pubsub, test_group, [self(), self()]),
    ?assertEqual([self(), self()], pg:get_members(arizona_pubsub, test_group)),
    ?assertEqual([self()], arizona_pubsub:subscribers(test_group)),
    ok = arizona_pubsub:broadcast(test_group, raced),
    receive
        raced -> ok
    after 1000 -> ct:fail(timeout)
    end,
    timer:sleep(50),
    %% One copy per pg membership: the double-joined state yields a second copy.
    ?assertEqual([raced], flush()),
    ok = arizona_pubsub:unsubscribe(test_group, self()),
    ok = arizona_pubsub:broadcast(test_group, after_clear),
    timer:sleep(50),
    ?assertEqual([], flush()).

raced_join_unsubscribe_clears_all(Config) when is_list(Config) ->
    ok = pg:join(arizona_pubsub, test_group, [self(), self()]),
    ok = arizona_pubsub:unsubscribe(test_group, self()),
    ?assertEqual([], pg:get_members(arizona_pubsub, test_group)),
    ?assertEqual({error, not_joined}, arizona_pubsub:unsubscribe(test_group, self())),
    ok = arizona_pubsub:broadcast(test_group, after_unsubscribe),
    timer:sleep(50),
    ?assertEqual([], flush()).

monitor_reports_join_and_leave(Config) when is_list(Config) ->
    Channel = monitor_test_channel,
    {Ref, _Members} = arizona_pubsub:monitor(Channel),
    Self = self(),
    Helper = spawn(fun() ->
        ok = arizona_pubsub:subscribe(Channel, self()),
        Self ! ready,
        receive
            stop -> ok
        after 5000 -> exit(timeout)
        end
    end),
    receive
        ready -> ok
    after 1000 -> ct:fail(helper_not_ready)
    end,
    %% A subscriber joining fires a join with its pid.
    receive
        {Ref, join, Channel, [Helper]} -> ok
    after 1000 -> ct:fail(no_join)
    end,
    %% The subscriber leaving (here, its process exiting) fires a leave.
    Helper ! stop,
    receive
        {Ref, leave, Channel, [Helper]} -> ok
    after 1000 -> ct:fail(no_leave)
    end.

%% Helpers

await(Msg) ->
    receive
        Msg -> ok
    after 1000 -> ct:fail({not_received, Msg})
    end.

flush() ->
    receive
        Msg -> [Msg | flush()]
    after 0 -> []
    end.
