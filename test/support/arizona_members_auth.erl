-module(arizona_members_auth).
-moduledoc """
**TEST FIXTURE.** The app side of `arizona_live:disconnect/2`, as documented under
"Ending live pages" in `docs/architecture.md`: logins kept on the server (the
session cookie carries only a login's id), the middleware that checks them, the
`on_mount` hook that subscribes a page to its login and its user, and the `ban`
and `logout` actions that end pages. The table is created by `init/0`, from the
test server's long-lived process. Unauthenticated `login` and `ban`: never outside
a test.
""".

-export([init/0]).
-export([no_store/2]).
-export([require_login/2]).
-export([require_login_flash/2]).
-export([ban_on_arrival/2]).
-export([join_pages/1]).
-export([end_login_pages/1]).
-export([record_event/1]).
-export([new_login/1]).
-export([ban_user/1]).
-export([login/2]).
-export([logout/2]).
-export([ban/2]).

%% `{{login, Id}, User}` per valid login, `{{events, User}, N}` per user.
-define(TABLE, ?MODULE).
%% Longer than any logout response takes to reach the browser.
-define(LOGOUT_FALLBACK_MS, 5000).

-spec init() -> ok.
init() ->
    ?TABLE = ets:new(?TABLE, [named_table, public, set]),
    ok.

%% Middleware: Back to a page of a login that ended must ask the server again.
-spec no_store(arizona_req:request(), az:bindings()) -> arizona_middleware:middleware_result().
no_store(Req, Bindings) ->
    {cont, arizona_req:put_resp_header(Req, ~"cache-control", ~"no-store"), Bindings}.

%% Middleware: the login the session names must still be valid on the server.
-spec require_login(arizona_req:request(), az:bindings()) ->
    arizona_middleware:middleware_result().
require_login(Req, #{session := #{~"login" := Login}} = Bindings) ->
    case ets:lookup(?TABLE, {login, Login}) of
        [{_, User}] -> {cont, Req, Bindings#{auth => #{login => Login, user => User}}};
        [] -> {halt, arizona_req:redirect(Req, ~"/login")}
    end;
require_login(Req, _Bindings) ->
    {halt, arizona_req:redirect(Req, ~"/login")}.

%% Middleware: `require_login/2`, whose refusal says why in a flash.
-spec require_login_flash(arizona_req:request(), az:bindings()) ->
    arizona_middleware:middleware_result().
require_login_flash(Req, Bindings) ->
    case require_login(Req, Bindings) of
        {halt, HaltReq} -> {halt, arizona_req:put_flash(HaltReq, error, ~"Your login ended.")};
        Cont -> Cont
    end.

%% Middleware: bans the user as the navigate that runs it is under way, so the page
%% ends with that navigate still owed its reply.
-spec ban_on_arrival(arizona_req:request(), az:bindings()) ->
    arizona_middleware:middleware_result().
ban_on_arrival(Req, #{auth := #{user := User}} = Bindings) ->
    ok = ban_user(User),
    {cont, Req, Bindings}.

%% `on_mount` hook. `auth` is the middleware's key alone: no view returns it.
-spec join_pages(az:bindings()) -> az:bindings().
join_pages(#{auth := #{login := Login, user := User}} = Bindings) ->
    case arizona_live:connected() of
        true ->
            ok = join({login_pages, Login}),
            ok = join({user_pages, User}),
            %% A login revoked since the middleware read it was ended before this
            %% page joined, so nothing else would end this one.
            [{_, User}] = ets:lookup(?TABLE, {login, Login}),
            Bindings;
        false ->
            Bindings
    end.

%% A navigate keeps the process, so it may be joined already.
join(Channel) ->
    case arizona_pubsub:subscribe(Channel, self()) of
        ok -> ok;
        {error, already_joined} -> ok
    end.

-spec end_login_pages(binary()) -> ok.
end_login_pages(Login) ->
    end_pages({login_pages, Login}, ~"/login").

end_pages(Channel, Url) ->
    Effects = [arizona_js:navigate(Url, #{full => true})],
    lists:foreach(
        fun(Pid) -> ok = arizona_live:disconnect(Pid, Effects) end,
        arizona_pubsub:subscribers(Channel)
    ).

-spec record_event(binary()) -> ok.
record_event(User) ->
    N = ets:update_counter(?TABLE, {events, User}, 1, {{events, User}, 0}),
    true = N > 0,
    ok.

-spec new_login(binary()) -> binary().
new_login(User) ->
    Login = binary:encode_hex(crypto:strong_rand_bytes(16)),
    true = ets:insert(?TABLE, {{login, Login}, User}),
    Login.

%% Revoked first: the pages load `/login` or not, no login of the user's is valid.
-spec ban_user(binary()) -> ok.
ban_user(User) ->
    true = ets:match_delete(?TABLE, {{login, '_'}, User}),
    end_pages({user_pages, User}, ~"/login?reason=banned").

-spec login(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
login(Req0, _Ctx) ->
    {User, Req1} = user_param(Req0),
    %% Cleared first: nothing of the session from before the login stays.
    Req2 = arizona_req:clear_session(Req1),
    {{204, [], <<>>}, arizona_req:put_session(Req2, ~"login", new_login(User))}.

%% The pages end from `logged_out`, once the browser has this response and its
%% cookie; the timer ends them when that event never comes. The delay stands for a
%% slow response: ending the pages here would have the calling one load `/login`
%% meanwhile, cancelling this response and keeping the cookie.
-spec logout(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
logout(Req, #{bindings := #{auth := #{login := Login}}, state := #{delay_ms := Ms}}) ->
    true = ets:delete(?TABLE, {login, Login}),
    {ok, _TRef} = timer:apply_after(?LOGOUT_FALLBACK_MS, ?MODULE, end_login_pages, [Login]),
    ok = timer:sleep(Ms),
    Reply = arizona_controller:reply_effects([arizona_js:push_event(~"logged_out")]),
    {Reply, arizona_req:clear_session(Req)}.

%% Answers how many events the user's pages ran, for a test to compare later.
-spec ban(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
ban(Req0, _Ctx) ->
    {User, Req1} = user_param(Req0),
    ok = ban_user(User),
    Events = ets:lookup_element(?TABLE, {events, User}, 2, 0),
    {{200, [{~"content-type", ~"text/plain"}], integer_to_binary(Events)}, Req1}.

user_param(Req0) ->
    {Params, Req1} = arizona_req:params(Req0),
    {proplists:get_value(~"user", Params), Req1}.
