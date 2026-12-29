-module(arizona_session_gate_controller).
-moduledoc """
**TEST FIXTURE.** An app's own session records behind the cookie session, which
carries only a record's id: the endpoints that sign in, rotate and revoke, and the
`/session-gate` route's middleware and `on_event` hook, which both look the record
up. `revoke/2` sends no cookie, as a sign-out from elsewhere does. The table is
created by `init/0`, from the test server's long-lived process.
""".

-export([init/0]).
-export([sign_in/2]).
-export([rotate/2]).
-export([revoke/2]).
-export([require_session/2]).
-export([check_session/2]).
-export([count/1]).
-export([increment/1]).

-define(TABLE, ?MODULE).

-spec init() -> ok.
init() ->
    ?TABLE = ets:new(?TABLE, [named_table, public, set]),
    ok.

-spec sign_in(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
sign_in(Req0, _Ctx) ->
    {ok, Body, Req} = arizona_req:body(Req0),
    User = proplists:get_value(~"user", uri_string:dissect_query(Body)),
    {arizona_controller:reply_effects([]), new_session(User, arizona_req:clear_session(Req))}.

-spec rotate(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
rotate(Req0, _Ctx) ->
    {{ok, Id, User}, Req} = read(Req0),
    true = ets:delete(?TABLE, {session, Id}),
    {arizona_controller:reply_effects([]), new_session(User, Req)}.

-spec revoke(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
revoke(Req0, _Ctx) ->
    {{ok, Id, _User}, Req} = read(Req0),
    true = ets:delete(?TABLE, {session, Id}),
    {arizona_controller:reply_effects([]), Req}.

-spec require_session(arizona_req:request(), map()) -> arizona_middleware:middleware_result().
require_session(Req0, Bindings) ->
    case read(Req0) of
        {{ok, Id, User}, Req} -> {cont, Req, Bindings#{session_id => Id, user => User}};
        {error, Req} -> {halt, arizona_req:redirect(Req, ~"/login")}
    end.

-spec check_session(az:event(), az:bindings()) -> az:on_event_ret().
check_session(_Event, #{session_id := Id}) ->
    case user(Id) of
        {ok, _User} -> {cont, []};
        error -> {halt, [arizona_js:reload()]}
    end.

-spec count(User :: binary()) -> non_neg_integer().
count(User) ->
    ets:lookup_element(?TABLE, {count, User}, 2, 0).

-spec increment(User :: binary()) -> pos_integer().
increment(User) ->
    ets:update_counter(?TABLE, {count, User}, 1, {{count, User}, 0}).

new_session(User, Req) ->
    Id = arizona_session:new_id(),
    true = ets:insert(?TABLE, {{session, Id}, User}),
    arizona_req:put_session(Req, record_id, Id).

%% The record the request's cookie names.
read(Req0) ->
    {_Session, Req} = arizona_req:read_session(Req0),
    case arizona_req:get_session(Req, record_id) of
        {ok, Id} ->
            case user(Id) of
                {ok, User} -> {{ok, Id, User}, Req};
                error -> {error, Req}
            end;
        error ->
            {error, Req}
    end.

user(Id) ->
    case ets:lookup(?TABLE, {session, Id}) of
        [{_, User}] -> {ok, User};
        [] -> error
    end.
