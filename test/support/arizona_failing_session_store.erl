-module(arizona_failing_session_store).
-moduledoc """
**TEST FIXTURE.** An `arizona_session_store` whose read always fails, standing in for a
backend with a fallible transport (a database outage, a connection-pool timeout). `get/1`
answers `{error, Reason}` so tests can assert that a store failure is observable via
`arizona_req:session_error/1`, distinct from a genuinely absent session. `Reason` is the
`test_failing_store_reason` app env (default `store_unreachable`), so a test can also drive
the `{error, undefined}` case that the tagged return keeps distinct from the no-error
sentinel. Writes forward to the supervised `arizona_session_store_ets` table, so a test can
seed state and observe that a write-side operation (a logout's delete) still lands during a
read outage.
""".

-behaviour(arizona_session_store).

%% `get/1` is the store API, not the `erlang:get/1` BIF.
-compile({no_auto_import, [get/1]}).

-export([get/1]).
-export([put/3]).
-export([update/3]).
-export([delete/1]).

-spec get(Id) -> {error, term()} when Id :: binary().
get(_Id) ->
    {error, application:get_env(arizona, test_failing_store_reason, store_unreachable)}.

-spec put(Id, Session, TtlSecs) -> ok when
    Id :: binary(),
    Session :: arizona_req:session(),
    TtlSecs :: pos_integer().
put(Id, Session, TtlSecs) ->
    arizona_session_store_ets:put(Id, Session, TtlSecs).

-spec update(Id, Session, TtlSecs) -> ok | no_session when
    Id :: binary(),
    Session :: arizona_req:session(),
    TtlSecs :: pos_integer().
update(Id, Session, TtlSecs) ->
    arizona_session_store_ets:update(Id, Session, TtlSecs).

-spec delete(Id) -> ok when Id :: binary().
delete(Id) ->
    arizona_session_store_ets:delete(Id).
