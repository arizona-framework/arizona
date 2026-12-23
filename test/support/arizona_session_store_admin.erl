-module(arizona_session_store_admin).
-moduledoc """
**TEST FIXTURE -- DO NOT EXPOSE IN PRODUCTION.** Unauthenticated handler that
switches the server's session store: `store=ets` (the table is started on first
use), `store=failing` (its reads fail, an outage) or `store=none` (the cookie
store, as the e2e server starts). Server-wide, so for the sequential specs only.
""".

-export([handle/2]).

-spec handle(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
handle(Req0, _Ctx) ->
    {Qs, Req} = arizona_req:params(Req0),
    ok = use(proplists:get_value(~"store", Qs)),
    {{204, [], <<>>}, Req}.

use(~"none") ->
    application:unset_env(arizona, session_store);
use(~"failing") ->
    application:set_env(arizona, session_store, arizona_failing_session_store);
use(~"ets") ->
    case arizona_session_store_ets:start_link() of
        %% It outlives this request.
        {ok, Pid} -> true = unlink(Pid);
        {error, {already_started, _}} -> true
    end,
    application:set_env(arizona, session_store, arizona_session_store_ets).
