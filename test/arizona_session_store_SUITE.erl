-module(arizona_session_store_SUITE).
-include_lib("stdlib/include/assert.hrl").

%% The ETS store's table, named after its module.
-define(STORE_TABLE, arizona_session_store_ets).

-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([end_per_testcase/2]).

-export([ets_put_get_round_trips/1]).
-export([ets_get_missing_is_no_session/1]).
-export([ets_delete_removes/1]).
-export([ets_update_replaces_a_stored_session/1]).
-export([ets_update_never_stores_a_missing_one/1]).
-export([ets_get_lazy_expires/1]).
-export([ets_expiry_drop_spares_refreshed_row/1]).
-export([ets_expiry_drop_removes_still_expired_row/1]).
-export([ets_sweep_reaps_expired/1]).
-export([req_resp_cookies_is_pure_getter/1]).
-export([req_transport_flush_commits_store_write/1]).
-export([controller_refused_reply_commits_nothing/1]).
-export([unsendable_cookie_commits_nothing/1]).
-export([req_put_session_persists_to_store/1]).
-export([req_session_id_available_after_write/1]).
-export([req_read_session_from_store/1]).
-export([req_put_session_merges_onto_stored/1]).
-export([req_write_never_restores_a_revoked_session/1]).
-export([req_write_during_store_outage_never_restores_a_revoked_session/1]).
-export([req_dropped_write_sends_no_cookie/1]).
-export([req_dropped_write_keeps_a_rotated_login/1]).
-export([req_write_during_store_outage_leaves_the_session_alone/1]).
-export([req_emptying_a_revoked_session_sends_no_cookie/1]).
-export([req_unread_write_error_names_the_remedy/1]).
-export([req_rotation_stores_the_fresh_id/1]).
-export([viewer_mark_is_the_stored_sessions/1]).
-export([connect_frames_carry_the_viewer_mark/1]).
-export([req_clear_session_deletes_from_store/1]).
-export([req_clear_session_without_read_deletes_from_store/1]).
-export([req_login_rotation_without_read_drops_incoming_entry/1]).
-export([req_login_rotation_mints_fresh_id/1]).
-export([req_repeated_rotation_drops_incoming_entry/1]).
-export([req_rotation_then_clear_to_empty_drops_incoming_entry/1]).
-export([req_clear_then_put_without_read_mints_fresh_id/1]).
-export([req_revocation_empties_session/1]).
-export([req_revocation_records_no_error/1]).
-export([req_store_failure_is_observable/1]).
-export([req_clear_session_during_store_outage_still_revokes/1]).
-export([req_tampered_cookie_records_no_error/1]).
-export([req_cookie_mode_records_no_error/1]).
-export([req_store_failure_survives_put_session/1]).
-export([req_store_failure_undefined_reason_is_tagged/1]).

-define(SECRET, ~"test-secret-key-0123456789abcdef").

%% Sequential: sets the `secret_key`/`session_store` app env and owns the ETS store
%% process for the whole suite.
all() ->
    [
        ets_put_get_round_trips,
        ets_get_missing_is_no_session,
        ets_delete_removes,
        ets_update_replaces_a_stored_session,
        ets_update_never_stores_a_missing_one,
        ets_get_lazy_expires,
        ets_expiry_drop_spares_refreshed_row,
        ets_expiry_drop_removes_still_expired_row,
        ets_sweep_reaps_expired,
        req_resp_cookies_is_pure_getter,
        req_transport_flush_commits_store_write,
        controller_refused_reply_commits_nothing,
        unsendable_cookie_commits_nothing,
        req_put_session_persists_to_store,
        req_session_id_available_after_write,
        req_read_session_from_store,
        req_put_session_merges_onto_stored,
        req_write_never_restores_a_revoked_session,
        req_write_during_store_outage_never_restores_a_revoked_session,
        req_dropped_write_sends_no_cookie,
        req_dropped_write_keeps_a_rotated_login,
        req_write_during_store_outage_leaves_the_session_alone,
        req_emptying_a_revoked_session_sends_no_cookie,
        req_unread_write_error_names_the_remedy,
        req_rotation_stores_the_fresh_id,
        viewer_mark_is_the_stored_sessions,
        connect_frames_carry_the_viewer_mark,
        req_clear_session_deletes_from_store,
        req_clear_session_without_read_deletes_from_store,
        req_login_rotation_without_read_drops_incoming_entry,
        req_login_rotation_mints_fresh_id,
        req_repeated_rotation_drops_incoming_entry,
        req_rotation_then_clear_to_empty_drops_incoming_entry,
        req_clear_then_put_without_read_mints_fresh_id,
        req_revocation_empties_session,
        req_revocation_records_no_error,
        req_store_failure_is_observable,
        req_clear_session_during_store_outage_still_revokes,
        req_tampered_cookie_records_no_error,
        req_cookie_mode_records_no_error,
        req_store_failure_survives_put_session,
        req_store_failure_undefined_reason_is_tagged
    ].

init_per_suite(Config) ->
    application:set_env(arizona, secret_key, ?SECRET),
    application:set_env(arizona, session_store, arizona_session_store_ets),
    {ok, Pid} = arizona_session_store_ets:start_link(),
    %% Unlink so the store (and its ETS table) outlives the init_per_suite process and
    %% is reachable from the per-testcase processes.
    true = unlink(Pid),
    [{store, Pid} | Config].

end_per_suite(Config) ->
    ok = gen_server:stop(proplists:get_value(store, Config)),
    application:unset_env(arizona, session_store),
    application:unset_env(arizona, secret_key),
    ok.

%% Restore the ETS store after each case: a case that swaps in a different backend (e.g.
%% the failing store) or tunes its reason must not leak into the next sequential case,
%% even on failure.
end_per_testcase(_Case, _Config) ->
    application:set_env(arizona, session_store, arizona_session_store_ets),
    application:unset_env(arizona, test_failing_store_reason),
    ok.

%% --------------------------------------------------------------------
%% ETS store impl
%% --------------------------------------------------------------------

ets_put_get_round_trips(Config) when is_list(Config) ->
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"u" => ~"1"}, 3600),
    ?assertEqual({ok, #{~"u" => ~"1"}}, arizona_session_store_ets:get(Id)).

ets_get_missing_is_no_session(Config) when is_list(Config) ->
    ?assertEqual(no_session, arizona_session_store_ets:get(~"no-such-id")).

ets_delete_removes(Config) when is_list(Config) ->
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"u" => ~"1"}, 3600),
    ok = arizona_session_store_ets:delete(Id),
    ?assertEqual(no_session, arizona_session_store_ets:get(Id)).

ets_update_replaces_a_stored_session(Config) when is_list(Config) ->
    Id = arizona_session:new_id(),
    Expiry = fun() -> ets:lookup_element(?STORE_TABLE, Id, 3) end,
    ok = arizona_session_store_ets:put(Id, #{~"a" => 1}, 60),
    Short = Expiry(),
    ?assertEqual(ok, arizona_session_store_ets:update(Id, #{~"b" => 2}, 3600)),
    ?assertEqual({ok, #{~"b" => 2}}, arizona_session_store_ets:get(Id)),
    ?assert(Expiry() > Short).

ets_update_never_stores_a_missing_one(Config) when is_list(Config) ->
    ?assertEqual(no_session, arizona_session_store_ets:update(~"gone", #{~"a" => 1}, 3600)),
    ?assertEqual([], ets:lookup(?STORE_TABLE, ~"gone")).

ets_get_lazy_expires(Config) when is_list(Config) ->
    %% A row past its deadline reads as error and is dropped on access.
    Past = erlang:system_time(second) - 1,
    true = ets:insert(arizona_session_store_ets, {~"expired", #{~"a" => 1}, Past}),
    ?assertEqual(no_session, arizona_session_store_ets:get(~"expired")),
    ?assertEqual([], ets:lookup(arizona_session_store_ets, ~"expired")).

%% `get/1` captures `Now` before its lookup, so a `put/3` landing in between leaves
%% a fresh row behind an already-taken expired branch. Calling the drop with that
%% older `Now` reproduces the interleaving deterministically: the row is no longer
%% expired, so nothing may be removed. An unconditional delete-by-key would drop
%% the freshly written row and silently log the user out.
ets_expiry_drop_spares_refreshed_row(Config) when is_list(Config) ->
    Now = erlang:system_time(second),
    ok = arizona_session_store_ets:put(~"refreshed", #{~"a" => 1}, 3600),
    ok = arizona_session_store_ets:drop_if_expired(~"refreshed", Now),
    ?assertEqual({ok, #{~"a" => 1}}, arizona_session_store_ets:get(~"refreshed")).

%% The guard still drops a row that remains expired as of the captured `Now`.
ets_expiry_drop_removes_still_expired_row(Config) when is_list(Config) ->
    Past = erlang:system_time(second) - 1,
    true = ets:insert(arizona_session_store_ets, {~"drop-me", #{}, Past}),
    ok = arizona_session_store_ets:drop_if_expired(~"drop-me", erlang:system_time(second)),
    ?assertEqual([], ets:lookup(arizona_session_store_ets, ~"drop-me")).

ets_sweep_reaps_expired(Config) when is_list(Config) ->
    Past = erlang:system_time(second) - 1,
    true = ets:insert(arizona_session_store_ets, {~"stale", #{}, Past}),
    arizona_session_store_ets ! sweep,
    %% A sync call drains the mailbox past the (FIFO) sweep message.
    ok = gen_server:call(arizona_session_store_ets, sync),
    ?assertEqual([], ets:lookup(arizona_session_store_ets, ~"stale")).

%% --------------------------------------------------------------------
%% arizona_req in store mode
%% --------------------------------------------------------------------

req_resp_cookies_is_pure_getter(Config) when is_list(Config) ->
    %% resp_cookies/1 is documented as a getter, so it must BUILD the Set-Cookie
    %% without committing the store write -- it used to put/delete as a side
    %% effect of being read. The commit is the explicit commit_session/1 the
    %% transports call at response flush.
    Req0 = arizona_req_test_adapter:new(#{cookies => []}),
    Req1 = arizona_req:put_session(Req0, user_id, ~"42"),
    [{~"az_session", Value, _Opts}] = arizona_req:resp_cookies(Req1),
    {ok, Id} = arizona_session:decode_id(Value),
    ?assertEqual(no_session, arizona_session_store_ets:get(Id)),
    ok = arizona_req:commit_session(Req1),
    ?assertEqual({ok, #{~"user_id" => ~"42"}}, arizona_session_store_ets:get(Id)),
    %% Idempotent: a second commit repeats the same write.
    ok = arizona_req:commit_session(Req1),
    ?assertEqual({ok, #{~"user_id" => ~"42"}}, arizona_session_store_ets:get(Id)).

req_transport_flush_commits_store_write(Config) when is_list(Config) ->
    %% The flush is the commit point: flushing a response
    %% both serializes the session Set-Cookie onto it and commits the store
    %% write -- so a handler that crashes before a response is flushed leaves
    %% the store untouched (commit-on-success).
    Req0 = arizona_req_test_adapter:new(#{cookies => []}),
    Req1 = arizona_req:put_session(Req0, user_id, ~"42"),
    Headers = arizona_req:flush(Req1),
    {~"set-cookie", SetCookie} = lists:keyfind(~"set-cookie", 1, Headers),
    [~"az_session", Value | _] = binary:split(iolist_to_binary(SetCookie), [~"=", ~";"], [
        global
    ]),
    {ok, Id} = arizona_session:decode_id(Value),
    ?assertEqual({ok, #{~"user_id" => ~"42"}}, arizona_session_store_ets:get(Id)).

%% A controller reply the adapter cannot send is refused before the flush, so
%% the session the action wrote never reaches the store.
controller_refused_reply_commits_nothing(Config) when is_list(Config) ->
    Route = #{
        handler => arizona_bad_reply_controller, action => handle, state => #{}, middlewares => []
    },
    Req = arizona_req_test_adapter:new(#{cookies => []}),
    Before = ets:tab2list(?STORE_TABLE),
    ?assertError(
        {bad_reply, not_a_reply}, arizona_controller:dispatch(Route, Req, arizona_roadrunner_server)
    ),
    ?assertEqual(Before, ets:tab2list(?STORE_TABLE)),
    %% So is a reply whose header no adapter could send.
    ?assertError(
        {bad_reply_header, _},
        arizona_controller:dispatch(Route#{action => bad_header}, Req, arizona_roadrunner_server)
    ),
    ?assertEqual(Before, ets:tab2list(?STORE_TABLE)),
    %% A well-formed reply the adapter cannot send is refused just as early.
    Loop = Route#{handler => arizona_loop_controller, action => write_then_loop},
    ?assertError(
        {unsupported_reply, loop, arizona_fake_server},
        arizona_controller:dispatch(Loop, Req, arizona_fake_server)
    ),
    ?assertEqual(Before, ets:tab2list(?STORE_TABLE)).

%% A cookie that cannot be serialized fails the response; it must fail it
%% before the session write reaches the store, not after.
unsendable_cookie_commits_nothing(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{cookies => []}),
    Req1 = arizona_req:put_session(Req0, user_id, ~"42"),
    Req2 = arizona_req:put_resp_cookie(Req1, ~"pref", ~"a;b", #{}),
    Before = ets:tab2list(?STORE_TABLE),
    ?assertError({invalid_cookie_value, ~"a;b"}, arizona_req:flush(Req2)),
    ?assertEqual(Before, ets:tab2list(?STORE_TABLE)).

req_put_session_persists_to_store(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{cookies => []}),
    Req1 = arizona_req:put_session(Req0, user_id, ~"42"),
    %% The cookie carries the signed id; the store holds the map, committed at
    %% response flush (commit_session/1 -- the transports' flush step).
    [{~"az_session", Value, _Opts}] = arizona_req:resp_cookies(Req1),
    ok = arizona_req:commit_session(Req1),
    {ok, Id} = arizona_session:decode_id(Value),
    ?assertEqual({ok, #{~"user_id" => ~"42"}}, arizona_session_store_ets:get(Id)).

req_session_id_available_after_write(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{cookies => []}),
    Req1 = arizona_req:put_session(Req0, user_id, ~"42"),
    %% The id is minted eagerly on the write, so an app can record it for revocation.
    Id = arizona_req:session_id(Req1),
    ?assert(is_binary(Id)),
    [{~"az_session", Value, _}] = arizona_req:resp_cookies(Req1),
    ?assertEqual({ok, Id}, arizona_session:decode_id(Value)).

req_read_session_from_store(Config) when is_list(Config) ->
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"user_id" => ~"7"}, 3600),
    Req0 = arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode_id(Id)}]
    }),
    {Session, Req1} = arizona_req:read_session(Req0),
    ?assertEqual(#{~"user_id" => ~"7"}, Session),
    ?assertEqual(Id, arizona_req:session_id(Req1)).

req_put_session_merges_onto_stored(Config) when is_list(Config) ->
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"a" => 1}, 3600),
    Req0 = arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode_id(Id)}]
    }),
    Req1 = arizona_req:put_session(Req0, b, 2),
    [{~"az_session", Value, _}] = arizona_req:resp_cookies(Req1),
    ok = arizona_req:commit_session(Req1),
    %% Same id reused; the store holds the merged map.
    ?assertEqual({ok, Id}, arizona_session:decode_id(Value)),
    ?assertEqual({ok, #{~"a" => 1, ~"b" => 2}}, arizona_session_store_ets:get(Id)).

%% The request read the session before it was revoked and writes it after.
req_write_never_restores_a_revoked_session(Config) when is_list(Config) ->
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"user_id" => ~"7"}, 3600),
    Req0 = arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode_id(Id)}]
    }),
    Req1 = arizona_req:put_session(Req0, theme, ~"dark"),
    ok = arizona_session_store_ets:delete(Id),
    ?assertEqual(no_session, arizona_req:commit_session(Req1)),
    ?assertEqual(no_session, arizona_session_store_ets:get(Id)).

req_write_during_store_outage_never_restores_a_revoked_session(Config) when is_list(Config) ->
    application:set_env(arizona, session_store, arizona_failing_session_store),
    Id = arizona_session:new_id(),
    Req0 = arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode_id(Id)}]
    }),
    Req1 = arizona_req:put_session(Req0, theme, ~"dark"),
    ?assertError({session_unread, store_unreachable}, arizona_req:flush(Req1)),
    ?assertEqual(no_session, arizona_session_store_ets:get(Id)).

%% The other lines still go out.
req_dropped_write_sends_no_cookie(Config) when is_list(Config) ->
    Id = stored_session(#{~"user_id" => ~"7"}),
    Req0 = arizona_req:put_session(req_with_session(Id), theme, ~"dark"),
    Req1 = arizona_req:put_resp_header(Req0, ~"x-kept", ~"1"),
    ok = arizona_session_store_ets:delete(Id),
    ?assertMatch([{~"x-kept", ~"1"}, {~"x-request-id", _}], arizona_req:flush(Req1)).

%% One tab rotates the login while a request of another is under way. The browser keeps the
%% last cookie it gets, so the late answer must not name the replaced session.
req_dropped_write_keeps_a_rotated_login(Config) when is_list(Config) ->
    Id = stored_session(#{~"user_id" => ~"7"}),
    Late = arizona_req:put_session(req_with_session(Id), theme, ~"dark"),
    Rotated = arizona_req:put_session(
        arizona_req:clear_session(req_with_session(Id)), user_id, ~"7"
    ),
    ?assertMatch([{~"set-cookie", _}, {~"x-request-id", _}], arizona_req:flush(Rotated)),
    ?assertMatch([{~"x-request-id", _}], arizona_req:flush(Late)),
    ?assertEqual(
        {ok, #{~"user_id" => ~"7"}},
        arizona_session_store_ets:get(arizona_req:session_id(Rotated))
    ).

%% What could not be read cannot be merged onto, and the session is still live, so the
%% response fails rather than report a write that never happened.
req_write_during_store_outage_leaves_the_session_alone(Config) when is_list(Config) ->
    Session = #{~"user_id" => ~"7", ~"cart" => 3},
    Id = stored_session(Session),
    application:set_env(arizona, session_store, arizona_failing_session_store),
    Unread = {session_unread, store_unreachable},
    Put = arizona_req:put_session(req_with_session(Id), theme, ~"dark"),
    ?assertError(Unread, arizona_req:flush(Put)),
    %% Nothing read, so removing a key leaves nothing: not a logout.
    Delete = arizona_req:delete_session(req_with_session(Id), cart),
    ?assertError(Unread, arizona_req:flush(Delete)),
    ?assertEqual({ok, Session}, arizona_session_store_ets:get(Id)),
    %% A login that rotates needs nothing of the old one.
    Login = arizona_req:put_session(
        arizona_req:clear_session(req_with_session(Id)), user_id, ~"8"
    ),
    ?assertMatch([{~"set-cookie", _}, {~"x-request-id", _}], arizona_req:flush(Login)),
    ?assertEqual(no_session, arizona_session_store_ets:get(Id)),
    ?assertEqual(
        {ok, #{~"user_id" => ~"8"}},
        arizona_session_store_ets:get(arizona_req:session_id(Login))
    ).

%% Removing its last key empties a session, which clears the cookie: that one is a write to
%% a session too, not a logout.
req_emptying_a_revoked_session_sends_no_cookie(Config) when is_list(Config) ->
    Emptied = fun(Id) ->
        arizona_req:delete_session(req_with_session(Id), theme)
    end,
    Live = stored_session(#{~"theme" => ~"dark"}),
    ?assertMatch(
        [{~"set-cookie", <<"az_session=;", _/binary>>}, {~"x-request-id", _}],
        arizona_req:flush(Emptied(Live))
    ),
    ?assertEqual(no_session, arizona_session_store_ets:get(Live)),
    Revoked = stored_session(#{~"theme" => ~"dark"}),
    Req = Emptied(Revoked),
    ok = arizona_session_store_ets:delete(Revoked),
    ?assertMatch([{~"x-request-id", _}], arizona_req:flush(Req)),
    ?assertEqual(no_session, arizona_session_store_ets:get(Revoked)).

req_unread_write_error_names_the_remedy(Config) when is_list(Config) ->
    Id = stored_session(#{~"user_id" => ~"7"}),
    application:set_env(arizona, session_store, arizona_failing_session_store),
    Req = arizona_req:put_session(req_with_session(Id), theme, ~"dark"),
    {Reason, Stack} =
        try arizona_req:flush(Req) of
            Lines -> error({not_raised, Lines})
        catch
            error:{session_unread, _} = Unread:ST -> {Unread, ST}
        end,
    %% An arity, not arguments, which would put the session in the crash log.
    ?assertMatch([{arizona_req, _, Arity, _} | _] when is_integer(Arity), Stack),
    Text = iolist_to_binary(erl_error:format_exception(error, Reason, Stack)),
    [
        ?assertMatch({_, _}, binary:match(Text, Part))
     || Part <- [~"read_session/1", ~"session_error/1", ~"store_unreachable"]
    ],
    %% What it says: the error shows once the session is read.
    Fresh = req_with_session(Id),
    ?assertEqual(undefined, arizona_req:session_error(Fresh)),
    {#{}, Read} = arizona_req:read_session(Fresh),
    ?assertEqual({error, store_unreachable}, arizona_req:session_error(Read)).

stored_session(Session) ->
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, Session, 3600),
    Id.

req_with_session(Id) ->
    arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode_id(Id)}]
    }).

%% The fresh id has no entry yet, unlike the one the request came with.
req_rotation_stores_the_fresh_id(Config) when is_list(Config) ->
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"user_id" => ~"7"}, 3600),
    Req0 = arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode_id(Id)}]
    }),
    {_Session, Req1} = arizona_req:read_session(Req0),
    Req2 = arizona_req:put_session(arizona_req:clear_session(Req1), user_id, ~"8"),
    ok = arizona_req:commit_session(Req2),
    FreshId = arizona_req:session_id(Req2),
    ?assertNotEqual(Id, FreshId),
    ?assertEqual({ok, #{~"user_id" => ~"8"}}, arizona_session_store_ets:get(FreshId)),
    ?assertEqual(no_session, arizona_session_store_ets:get(Id)).

%% By the session's ID, which the client has in its signed cookie, so the store is not
%% asked: an outage changes nothing about whose page it is.
viewer_mark_is_the_stored_sessions(Config) when is_list(Config) ->
    Id = stored_session(#{~"user_id" => ~"7"}),
    Unread = req_with_session(Id),
    Mark = arizona_req:viewer_mark(Unread),
    ?assertMatch(<<_:22/binary>>, Mark),
    ?assertEqual(nomatch, binary:match(Mark, Id)),
    {_, Read} = arizona_req:read_session(Unread),
    ?assertEqual(Mark, arizona_req:viewer_mark(Read)),
    ?assertEqual(Mark, arizona_req:viewer_mark(arizona_req:put_session(Read, theme, 1))),
    Rotated = arizona_req:put_session(arizona_req:clear_session(Read), user_id, ~"7"),
    ?assertNotEqual(Mark, arizona_req:viewer_mark(Rotated)),
    application:set_env(arizona, session_store, arizona_failing_session_store),
    ?assertEqual(Mark, arizona_req:viewer_mark(Unread)),
    {_, Failed} = arizona_req:read_session(Unread),
    ?assertEqual(Mark, arizona_req:viewer_mark(Failed)).

%% A first connect, a reconnect, a deferred resync: each names whose page it is, says that
%% it is nobody's, or leaves the key out when that cannot be told.
connect_frames_carry_the_viewer_mark(Config) when is_list(Config) ->
    Req = arizona_req:put_viewer(arizona_req_test_adapter:new(#{}), {login, 7}),
    Frames = fun(Of) ->
        [
            json:decode(iolist_to_binary(Frame))
         || Opts <- [#{}, #{reconnect => true}, #{reconnect => true, fps_follow => true}],
            {reply, Frame, _Socket} <- [arizona_socket:init(arizona_root_counter, #{}, Of, Opts)]
        ]
    end,
    Mark = arizona_req:viewer_mark(Req),
    ?assertMatch(
        [
            #{~"u" := Mark, ~"i" := _, ~"a" := _},
            #{~"u" := Mark, ~"i" := _, ~"a" := _, ~"o" := [_ | _]},
            #{~"u" := Mark, ~"i" := _, ~"a" := _}
        ],
        Frames(Req)
    ),
    Nobody = arizona_req_test_adapter:new(#{}),
    [?assertMatch(#{~"u" := <<>>}, F) || F <- Frames(Nobody)],
    %% A session that no mark could be read of: here the cookie cannot be.
    Unreadable = arizona_req_test_adapter:new(#{cookies => unreadable}),
    [?assertNot(is_map_key(~"u", F)) || F <- Frames(Unreadable)].

req_clear_session_deletes_from_store(Config) when is_list(Config) ->
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"user_id" => ~"7"}, 3600),
    Req0 = arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode_id(Id)}]
    }),
    {_, Req1} = arizona_req:read_session(Req0),
    Req2 = arizona_req:clear_session(Req1),
    [{~"az_session", <<>>, Opts}] = arizona_req:resp_cookies(Req2),
    ok = arizona_req:commit_session(Req2),
    ?assertEqual(0, maps:get(max_age, Opts)),
    ?assertEqual(no_session, arizona_session_store_ets:get(Id)).

req_clear_session_without_read_deletes_from_store(Config) when is_list(Config) ->
    %% Logout revocation must not depend on the request having read the session
    %% first: a controller-style flow calling only clear_session (no
    %% fetch_session middleware, no get_session/read_session) used to clear just
    %% the client cookie, leaving the store entry -- and any captured signed-id
    %% cookie -- live until TTL, defeating store mode's headline revocation
    %% property. clear_session now resolves the incoming cookie's id itself, so
    %% the flush drops the entry.
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"user_id" => ~"7"}, 3600),
    Req0 = arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode_id(Id)}]
    }),
    Req1 = arizona_req:clear_session(Req0),
    [{~"az_session", <<>>, _Opts}] = arizona_req:resp_cookies(Req1),
    ok = arizona_req:commit_session(Req1),
    ?assertEqual(no_session, arizona_session_store_ets:get(Id)).

req_login_rotation_without_read_drops_incoming_entry(Config) when is_list(Config) ->
    %% The same resolution feeds the fixation defense: a rotation
    %% (clear_session then put_session) with NO prior read still lands under a
    %% fresh id and drops the pre-login (possibly attacker-planted) entry.
    IncomingId = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(IncomingId, #{}, 3600),
    Req0 = arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode_id(IncomingId)}]
    }),
    Req1 = arizona_req:clear_session(Req0),
    Req2 = arizona_req:put_session(Req1, user_id, ~"42"),
    [{~"az_session", Value, _}] = arizona_req:resp_cookies(Req2),
    ok = arizona_req:commit_session(Req2),
    {ok, OutId} = arizona_session:decode_id(Value),
    ?assertNotEqual(IncomingId, OutId),
    ?assertEqual({ok, #{~"user_id" => ~"42"}}, arizona_session_store_ets:get(OutId)),
    ?assertEqual(no_session, arizona_session_store_ets:get(IncomingId)).

%% Session fixation defense: the login rotation pattern (read the incoming id,
%% clear_session, then put_session the new identity) must land the authenticated
%% session under a FRESH id -- never the incoming (possibly attacker-planted) one
%% -- and drop the pre-login entry.
req_login_rotation_mints_fresh_id(Config) when is_list(Config) ->
    IncomingId = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(IncomingId, #{}, 3600),
    Req0 = arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode_id(IncomingId)}]
    }),
    {_, Req1} = arizona_req:read_session(Req0),
    Req2 = arizona_req:clear_session(Req1),
    Req3 = arizona_req:put_session(Req2, user_id, ~"42"),
    [{~"az_session", Value, _}] = arizona_req:resp_cookies(Req3),
    ok = arizona_req:commit_session(Req3),
    {ok, OutId} = arizona_session:decode_id(Value),
    %% Rotated to a fresh id, and the cookie carries it.
    ?assertNotEqual(IncomingId, OutId),
    ?assertEqual(OutId, arizona_req:session_id(Req3)),
    %% The authenticated session lives under the fresh id; the incoming id is gone.
    ?assertEqual({ok, #{~"user_id" => ~"42"}}, arizona_session_store_ets:get(OutId)),
    ?assertEqual(no_session, arizona_session_store_ets:get(IncomingId)).

%% Two rotations in one request (a login helper that rotates, called by a flow
%% that already did) must still drop the INCOMING entry. The second rotation used
%% to record the first one's fresh id -- never stored, the store write happens
%% once at flush -- as the id to drop, leaving the pre-login entry resolvable.
req_repeated_rotation_drops_incoming_entry(Config) when is_list(Config) ->
    IncomingId = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(IncomingId, #{~"pre" => ~"login"}, 3600),
    Req0 = arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode_id(IncomingId)}]
    }),
    Req1 = arizona_req:put_session(arizona_req:clear_session(Req0), user_id, ~"42"),
    FirstId = arizona_req:session_id(Req1),
    Req2 = arizona_req:put_session(arizona_req:clear_session(Req1), user_id, ~"42"),
    [{~"az_session", Value, _}] = arizona_req:resp_cookies(Req2),
    ok = arizona_req:commit_session(Req2),
    {ok, OutId} = arizona_session:decode_id(Value),
    %% Each rotation minted its own id; only the last one is stored.
    ?assertNotEqual(IncomingId, OutId),
    ?assertNotEqual(FirstId, OutId),
    ?assertEqual({ok, #{~"user_id" => ~"42"}}, arizona_session_store_ets:get(OutId)),
    ?assertEqual(no_session, arizona_session_store_ets:get(FirstId)),
    ?assertEqual(no_session, arizona_session_store_ets:get(IncomingId)).

%% A rotation followed by a logout written back to empty -- clear_session, then a
%% delete_session that re-enters the reset rotation -- must still clear the
%% cookie and drop the INCOMING entry, not just the never-stored rotation ids.
req_rotation_then_clear_to_empty_drops_incoming_entry(Config) when is_list(Config) ->
    IncomingId = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(IncomingId, #{~"pre" => ~"login"}, 3600),
    Req0 = arizona_req_test_adapter:new(#{
        cookies => [{~"az_session", arizona_session:encode_id(IncomingId)}]
    }),
    Req1 = arizona_req:put_session(arizona_req:clear_session(Req0), user_id, ~"42"),
    Req2 = arizona_req:delete_session(arizona_req:clear_session(Req1), user_id),
    ?assertEqual(#{}, arizona_req:session(Req2)),
    ?assertMatch([{~"az_session", <<>>, #{max_age := 0}}], arizona_req:resp_cookies(Req2)),
    ok = arizona_req:commit_session(Req2),
    ?assertEqual(no_session, arizona_session_store_ets:get(IncomingId)).

%% Regression (crash): clear_session then put_session with NO prior read used to
%% crash at response flush ({badkey, session_id}) because no id was minted. It now
%% mints a fresh id and persists the session.
req_clear_then_put_without_read_mints_fresh_id(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{cookies => []}),
    Req1 = arizona_req:clear_session(Req0),
    Req2 = arizona_req:put_session(Req1, user_id, ~"42"),
    [{~"az_session", Value, _}] = arizona_req:resp_cookies(Req2),
    ok = arizona_req:commit_session(Req2),
    {ok, OutId} = arizona_session:decode_id(Value),
    ?assertEqual(OutId, arizona_req:session_id(Req2)),
    ?assertEqual({ok, #{~"user_id" => ~"42"}}, arizona_session_store_ets:get(OutId)).

req_revocation_empties_session(Config) when is_list(Config) ->
    %% Revoking the store entry out of band logs the session out on the next read.
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"user_id" => ~"7"}, 3600),
    Cookie = arizona_session:encode_id(Id),
    ok = arizona_session_store_ets:delete(Id),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Cookie}]}),
    {Session, _Req1} = arizona_req:read_session(Req0),
    ?assertEqual(#{}, Session).

req_revocation_records_no_error(Config) when is_list(Config) ->
    %% Genuine absence (a revoked/expired id) is not a failure: session_error stays undefined,
    %% so an app can tell a signed-out request from a store outage.
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"user_id" => ~"7"}, 3600),
    Cookie = arizona_session:encode_id(Id),
    ok = arizona_session_store_ets:delete(Id),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Cookie}]}),
    {Session, Req1} = arizona_req:read_session(Req0),
    ?assertEqual(#{}, Session),
    ?assertEqual(undefined, arizona_req:session_error(Req1)).

req_store_failure_is_observable(Config) when is_list(Config) ->
    %% A store *failure* (backend unreachable) reads as an empty session -- a failed read
    %% must never grant access -- but records the reason so an app can observe the outage,
    %% distinct from a signed-out request. end_per_testcase restores the ETS store.
    application:set_env(arizona, session_store, arizona_failing_session_store),
    Id = arizona_session:new_id(),
    Cookie = arizona_session:encode_id(Id),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Cookie}]}),
    {Session, Req1} = arizona_req:read_session(Req0),
    ?assertEqual(#{}, Session),
    %% The id is validly signed, so it IS kept (it lets a logout revoke during
    %% the outage) -- keeping it grants no data, as the misses below prove.
    ?assertEqual(Id, arizona_req:session_id(Req1)),
    ?assertEqual({error, store_unreachable}, arizona_req:session_error(Req1)),
    %% Public-API proof the failed read grants nothing: get_session misses too.
    ?assertEqual(error, arizona_req:get_session(Req1, user_id)),
    ?assertEqual(default, arizona_req:get_session(Req1, user_id, default)).

req_clear_session_during_store_outage_still_revokes(Config) when is_list(Config) ->
    %% A transient read outage must not turn logout into a client-only clear:
    %% the incoming id is validly signed even when the entry read fails, so
    %% the flush's cleared leg still deletes the entry (the fixture forwards
    %% writes to the real ETS table; only its reads fail).
    Id = arizona_session:new_id(),
    ok = arizona_session_store_ets:put(Id, #{~"user" => ~"u1"}, 60),
    application:set_env(arizona, session_store, arizona_failing_session_store),
    Cookie = arizona_session:encode_id(Id),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Cookie}]}),
    Req1 = arizona_req:clear_session(Req0),
    ?assertMatch([{_, <<>>, _}], arizona_req:resp_cookies(Req1)),
    ok = arizona_req:commit_session(Req1),
    application:set_env(arizona, session_store, arizona_session_store_ets),
    ?assertEqual(no_session, arizona_session_store_ets:get(Id)).

req_tampered_cookie_records_no_error(Config) when is_list(Config) ->
    %% A tampered/forged signed id fails decode before the store is ever consulted: it is a
    %% signed-out request (client-supplied bad credential), NOT an outage -- session_error
    %% stays undefined. This is the central invariant: a bad cookie is absence, not failure.
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", ~"not-a-valid-id"}]}),
    {Session, Req1} = arizona_req:read_session(Req0),
    ?assertEqual(#{}, Session),
    ?assertEqual(undefined, arizona_req:session_error(Req1)).

req_cookie_mode_records_no_error(Config) when is_list(Config) ->
    %% Cookie mode (no store) never sets session_error: the read path that could fail only
    %% exists in store mode.
    application:unset_env(arizona, session_store),
    Cookie = arizona_session:encode(#{~"user_id" => ~"7"}),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Cookie}]}),
    {Session, Req1} = arizona_req:read_session(Req0),
    ?assertEqual(#{~"user_id" => ~"7"}, Session),
    ?assertEqual(undefined, arizona_req:session_error(Req1)).

req_store_failure_survives_put_session(Config) when is_list(Config) ->
    %% session_error records a fact about this request's read; a later write does not retract
    %% it (the read genuinely failed), and the write mints a fresh id since the failed read
    %% stashed none.
    application:set_env(arizona, session_store, arizona_failing_session_store),
    Cookie = arizona_session:encode_id(arizona_session:new_id()),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Cookie}]}),
    {_Session, Req1} = arizona_req:read_session(Req0),
    Req2 = arizona_req:put_session(Req1, user_id, ~"42"),
    ?assertEqual({error, store_unreachable}, arizona_req:session_error(Req2)),
    ?assert(is_binary(arizona_req:session_id(Req2))).

req_store_failure_undefined_reason_is_tagged(Config) when is_list(Config) ->
    %% The `{error, _}` wrapper keeps a real outage whose reason is the atom `undefined`
    %% distinct from the no-error sentinel -- the reason tagging exists to prevent.
    application:set_env(arizona, session_store, arizona_failing_session_store),
    application:set_env(arizona, test_failing_store_reason, undefined),
    Cookie = arizona_session:encode_id(arizona_session:new_id()),
    Req0 = arizona_req_test_adapter:new(#{cookies => [{~"az_session", Cookie}]}),
    {_Session, Req1} = arizona_req:read_session(Req0),
    ?assertEqual({error, undefined}, arizona_req:session_error(Req1)),
    ?assertNotEqual(undefined, arizona_req:session_error(Req1)).
