-module(arizona_slow_page).
-moduledoc """
**TEST FIXTURE.** A plain page the server takes `ms` milliseconds (default `4000`)
to answer, for a link or a native form POST the browser is waiting on. Names the
method it answered.
""".

-export([handle/2]).

-spec handle(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
handle(Req0, _Ctx) ->
    {Qs, Req} = arizona_req:params(Req0),
    ok = timer:sleep(binary_to_integer(proplists:get_value(~"ms", Qs, ~"4000"))),
    Body = [~"<!doctype html><h1>Answered ", arizona_req:method(Req), ~"</h1>"],
    {{200, [{~"content-type", ~"text/html"}], Body}, Req}.
