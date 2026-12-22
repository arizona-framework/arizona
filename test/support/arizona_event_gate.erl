-module(arizona_event_gate).
-moduledoc """
**TEST FIXTURE.** An app's own gate, in the shape the docs recommend: a route
middleware identifies the session, and an `on_event` hook checks it again before
every event that is not listed as safe.

The live roles are the `test_event_gate_roles` app env (`#{User => Role}`),
standing in for a database.
""".

-export([identify/2]).
-export([check_session/2]).
-export([check_admin/2]).

-spec identify(arizona_req:request(), map()) -> arizona_middleware:middleware_result().
identify(Req0, Bindings) ->
    {_Session, Req} = arizona_req:read_session(Req0),
    case arizona_req:get_session(Req, user_id) of
        {ok, User} ->
            {cont, Req, Bindings#{user => User, session_id => arizona_req:session_id(Req)}};
        error ->
            {halt, arizona_req:redirect(Req, ~"/login")}
    end.

-spec check_session(arizona_live:event(), map()) -> arizona_live:on_event_result().
check_session(#{event := ~"become"}, _Bindings) ->
    cont;
check_session(_Event, #{session_id := Id}) ->
    {ok, Store} = application:get_env(arizona, session_store),
    case Store:get(Id) of
        {ok, _Session} -> cont;
        no_session -> {halt, [arizona_js:reload()]};
        {error, _Reason} -> {halt, [arizona_js:reload()]}
    end.

-spec check_admin(arizona_live:event(), map()) -> arizona_live:on_event_result().
check_admin(#{event := ~"become"}, _Bindings) ->
    cont;
check_admin(_Event, #{user := User}) ->
    case application:get_env(arizona, test_event_gate_roles, #{}) of
        #{User := admin} -> cont;
        #{} -> {halt, [arizona_js:dispatch_event(~"denied", #{})]}
    end.
