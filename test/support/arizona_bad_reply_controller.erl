-module(arizona_bad_reply_controller).
-moduledoc """
**TEST FIXTURE.** Actions whose reply `arizona_controller:dispatch/3` must refuse:
a term that is no reply kind, a `{loop, ...}` from a module with no
`handle_info/3`, a reply with a malformed header, one whose headers are no list,
and one with a status no response carries. Each writes the session first, so a
refusal that came after the flush would have committed it.
""".

-export([handle/2]).
-export([loop/2]).
-export([bad_header/2]).
-export([bad_headers/2]).
-export([bad_status/2]).

-spec handle(Req, Ctx) -> {not_a_reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context().
handle(Req, _Ctx) ->
    {not_a_reply, arizona_req:put_session(Req, ~"k", ~"v")}.

-spec loop(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
loop(Req, _Ctx) ->
    {{loop, 200, [], state}, arizona_req:put_session(Req, ~"k", ~"v")}.

-spec bad_header(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: term().
bad_header(Req, _Ctx) ->
    {
        {200, [{~"x-ok", ~"1"}, {~"x-bad", not_iodata}], <<>>},
        arizona_req:put_session(Req, ~"k", ~"v")
    }.

-spec bad_headers(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: term().
bad_headers(Req, _Ctx) ->
    {{200, #{~"x-a" => ~"1"}, <<>>}, arizona_req:put_session(Req, ~"k", ~"v")}.

-spec bad_status(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: term().
bad_status(Req, _Ctx) ->
    {{600, [], <<>>}, arizona_req:put_session(Req, ~"k", ~"v")}.
