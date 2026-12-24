-module(arizona_own_request_id_controller).
-moduledoc """
**TEST FIXTURE.** Actions that set `x-request-id` in their own reply headers, in
a case `arizona_controller:dispatch/3` must replace with the request's ID: a
buffered reply and a stream. `odd/2` stashes a header name that is not UTF-8,
which no comparison may fail on (a reply's own headers are checked up front).
""".

-export([handle/2]).
-export([stream/2]).
-export([odd/2]).

-spec handle(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
handle(Req, _Ctx) ->
    {{200, [{~"x-request-id", ~"mine"}, {~"x-app", ~"1"}], ~"body"}, Req}.

-spec stream(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
stream(Req, _Ctx) ->
    Reply =
        {stream, 200, [{~"x-request-id", ~"mine"}, {~"content-type", ~"text/plain"}], fun(Send) ->
            ok = Send(~"STREAM_OK", fin)
        end},
    {Reply, Req}.

-spec odd(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
odd(Req, _Ctx) ->
    {{200, [{~"x-v", ~"v"}], ~"body"}, arizona_req:put_resp_header(Req, <<255>>, ~"s")}.
