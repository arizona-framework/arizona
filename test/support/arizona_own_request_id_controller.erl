-module(arizona_own_request_id_controller).
-moduledoc """
**TEST FIXTURE.** An action that sets `x-request-id` in its own reply headers, in
a case `arizona_controller:dispatch/3` must replace with the request's ID.
""".

-export([handle/2]).

-spec handle(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
handle(Req, _Ctx) ->
    {{200, [{~"X-Request-ID", ~"mine"}, {~"x-app", ~"1"}], ~"body"}, Req}.
