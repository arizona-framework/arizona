-module(arizona_fetch_latest_controller).
-moduledoc """
**TEST FIXTURE.** The endpoints `arizona_fetch_latest` fetches. Each answers after
`delay_ms` (route `state`), so a repeat is raised while the first request is still in
flight, with an effect dispatching a DOM event that carries what it answered and the
request's place in its page's order (`arizona_req:fetch_seq/1`, `none` when it has
none). `save/2` also logs each request under the `token` its body carries, as
`Value:Seq`, and marks the token `overlap` when a request arrives while another for
it is still being handled; `log/2` answers that log. `hold/2` makes `save/2` keep its
answer for a token until `release/2` (or a 10s timeout), so a test can act while a
request is surely still running on the server. The table is created by `init/0`,
from the test server's long-lived process. Drives
`e2e/parallel/arizona_fetch_latest.spec.js`.
""".

-export([init/0]).
-export([search/2]).
-export([save/2]).
-export([log/2]).
-export([hold/2]).
-export([release/2]).

-define(TABLE, ?MODULE).
-define(HOLD_POLL_MS, 10).
-define(HOLD_TRIES, 1000).

-spec init() -> ok.
init() ->
    ?TABLE = ets:new(?TABLE, [named_table, public, set]),
    ok.

-spec search(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
search(Req0, #{state := #{delay_ms := Ms}}) ->
    {Qs, Req1} = arizona_req:params(Req0),
    {Seq, Req2} = seq(Req1),
    ok = timer:sleep(Ms),
    Q = proplists:get_value(~"q", Qs),
    Effect = arizona_js:dispatch_event(~"searched", #{q => Q, seq => Seq}),
    {arizona_controller:reply_effects([Effect]), Req2}.

-spec save(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
save(Req0, #{state := #{delay_ms := Ms}}) ->
    {ok, Body, Req1} = arizona_req:body(Req0),
    {Seq, Req2} = seq(Req1),
    Fields = uri_string:dissect_query(Body),
    Token = proplists:get_value(~"token", Fields),
    Value = proplists:get_value(~"value", Fields),
    Active = ets:update_counter(?TABLE, {active, Token}, 1, {{active, Token}, 0}),
    Entry = <<Value/binary, ":", Seq/binary>>,
    Overlap = Active > 1,
    Log =
        case ets:lookup(?TABLE, {log, Token}) of
            [{_, Entries}] -> Entries;
            [] -> []
        end,
    true = ets:insert(?TABLE, {{log, Token}, Log ++ [Entry] ++ [~"overlap" || Overlap]}),
    ok = timer:sleep(Ms),
    ok = await_release(Token, ?HOLD_TRIES),
    _Remaining = ets:update_counter(?TABLE, {active, Token}, -1),
    Effect = arizona_js:dispatch_event(~"saved", #{value => Value, seq => Seq}),
    {arizona_controller:reply_effects([Effect]), Req2}.

-spec log(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
log(Req0, _Ctx) ->
    {Token, Req1} = token(Req0),
    Entries =
        case ets:lookup(?TABLE, {log, Token}) of
            [{_, Log}] -> Log;
            [] -> []
        end,
    {{200, [{~"content-type", ~"text/plain"}], lists:join(~",", Entries)}, Req1}.

-spec hold(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
hold(Req0, _Ctx) ->
    {Token, Req1} = token(Req0),
    true = ets:insert(?TABLE, {{hold, Token}}),
    {{204, [], <<>>}, Req1}.

-spec release(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
release(Req0, _Ctx) ->
    {Token, Req1} = token(Req0),
    true = ets:delete(?TABLE, {hold, Token}),
    {{204, [], <<>>}, Req1}.

-spec token(Req) -> {binary(), Req} when Req :: arizona_req:request().
token(Req0) ->
    {Qs, Req1} = arizona_req:params(Req0),
    {proplists:get_value(~"token", Qs), Req1}.

%% Bounded, so a test that never releases cannot keep a handler running for good.
-spec await_release(binary(), non_neg_integer()) -> ok.
await_release(Token, Tries) ->
    case ets:member(?TABLE, {hold, Token}) of
        false ->
            ok;
        true when Tries > 0 ->
            ok = timer:sleep(?HOLD_POLL_MS),
            await_release(Token, Tries - 1);
        true ->
            error({hold_not_released, Token})
    end.

-spec seq(Req) -> {binary(), Req} when Req :: arizona_req:request().
seq(Req0) ->
    %% Read as sent, not required: a request without one says so in the log.
    case arizona_req:fetch_seq(Req0) of
        {{ok, {_Page, Seq}}, Req1} -> {integer_to_binary(Seq), Req1};
        {error, Req1} -> {~"none", Req1}
    end.
