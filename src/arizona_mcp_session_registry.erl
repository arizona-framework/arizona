-module(arizona_mcp_session_registry).
-moduledoc """
Lookup layer mapping an `Mcp-Session-Id` to its session process.

A thin, process-free API over a public named ETS table owned by
`arizona_mcp_sup` (created once in the supervisor's `init/1`, before any
session starts, so it outlives every session). Lookups are lock-free
concurrent reads straight from the roadrunner connection process -- no
message passing on the request hot path.

Sessions add themselves on start and remove themselves on terminate; a
`lookup/1,2` that finds a dead pid (a session that crashed without running
`terminate/2`) sweeps the stale row and reports `error`.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([create_table/0]).
-export([add/3]).
-export([remove/1]).
-export([lookup/1]).
-export([lookup/2]).
-export([count/1]).

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

-define(TABLE, arizona_mcp_sessions).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Create the registry table. Called once by `arizona_mcp_sup:init/1`; the
supervisor process owns the table so it survives session churn.
""".
-spec create_table() -> ok.
create_table() ->
    _ = ets:new(?TABLE, [named_table, public, {read_concurrency, true}]),
    ok.

-doc """
Record a session id -> pid mapping, tagged with its route key (the route that
opened it and what its path captured), which `lookup/2` finds it by and `count/1`
counts by. Called from the session's `init/1`.
""".
-spec add(SessionId, Pid, RouteKey) -> ok when
    SessionId :: binary(),
    Pid :: pid(),
    RouteKey :: arizona_mcp_handler:route_key().
add(SessionId, Pid, RouteKey) ->
    true = ets:insert(?TABLE, {SessionId, Pid, RouteKey}),
    ok.

-doc "Drop a session id mapping. Called from the session's `terminate/2`.".
-spec remove(SessionId) -> ok when
    SessionId :: binary().
remove(SessionId) ->
    true = ets:delete(?TABLE, SessionId),
    ok.

-doc """
Resolve a session id to its live process. Returns `error` for an unknown
id, or for a stale row whose process has died (sweeping the row). For the app's
own code, which is trusted with the ids it holds; a client's request goes through
`lookup/2`.
""".
-spec lookup(SessionId) -> {ok, pid()} | error when
    SessionId :: binary().
lookup(SessionId) ->
    case ets:lookup(?TABLE, SessionId) of
        [{_, Pid, _RouteKey}] ->
            case is_process_alive(Pid) of
                true ->
                    {ok, Pid};
                false ->
                    ok = remove(SessionId),
                    error
            end;
        [] ->
            error
    end.

-doc """
Like `lookup/1`, for a session the route `RouteKey` opened only: `error` for one
opened through another route, or through the same route under other captured path
values, since the gate the request passed is not the one guarding that session.
""".
-spec lookup(SessionId, RouteKey) -> {ok, pid()} | error when
    SessionId :: binary(),
    RouteKey :: arizona_mcp_handler:route_key().
lookup(SessionId, RouteKey) ->
    case ets:lookup(?TABLE, SessionId) of
        [{_, _Pid, RouteKey}] -> lookup(SessionId);
        _ -> error
    end.

-doc """
Count the live sessions opened on `Route` (a route key's first element),
whatever its path captured, for the per-route `max_sessions` cap. Two listeners
serving the very same route, options included, share one count. Dead pids found
on the way (sessions killed without running `terminate/2`) are swept, mirroring
`lookup/1`'s lazy sweep -- a crashed session's client never presents its id
again, so without this sweep its stale row would consume `max_sessions`
capacity forever. The count is still approximate under a burst of concurrent
`initialize`s -- acceptable for a soft capacity limit.

The scan is linear in the table, so an `initialize` on a capped route pays
roughly one microsecond per 15 live sessions -- bounded by the cap the operator
chose, and only on routes that set one. A cached per-route counter would make
it constant-time but could not self-heal: a session killed without running
`terminate/2` would leak an increment and lock its route out for good, where a
stale row is swept here or the next time its id is looked up.
""".
-spec count(Route) -> non_neg_integer() when
    Route :: term().
count(Route) ->
    %% `const`, since a route's options may hold what a match pattern reads as a
    %% variable or a wildcard.
    Guard = {'=:=', '$3', {const, Route}},
    Rows = ets:select(?TABLE, [{{'$1', '$2', {'$3', '_'}}, [Guard], [{{'$1', '$2'}}]}]),
    Dead = [Id || {Id, Pid} <:- Rows, not is_process_alive(Pid)],
    ok = lists:foreach(fun remove/1, Dead),
    length(Rows) - length(Dead).
