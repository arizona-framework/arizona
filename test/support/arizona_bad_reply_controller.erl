-module(arizona_bad_reply_controller).
-moduledoc """
**TEST FIXTURE.** Actions whose reply `arizona_controller:dispatch/3` must refuse:
a term that is no reply kind, a `{loop, ...}` from a module with no
`handle_info/3`, a reply with a malformed header, one whose headers are no list,
one with a status no response carries, a header value carrying a CR LF, an
uppercase header name, a stream reply with a bad header and an improper header
list. Each writes the session first, so a
refusal that came after the flush would have committed it.
""".

-export([handle/2]).
-export([loop/2]).
-export([bad_header/2]).
-export([bad_headers/2]).
-export([bad_status/2]).
-export([header_injection/2]).
-export([uppercase_header/2]).
-export([bad_stream_header/2]).
-export([improper_headers/2]).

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

-spec header_injection(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: term().
header_injection(Req, _Ctx) ->
    Header = {~"x-bad", ~"a\r\nset-cookie: evil=1"},
    {{200, [Header], <<>>}, arizona_req:put_session(Req, ~"k", ~"v")}.

-spec uppercase_header(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: term().
uppercase_header(Req, _Ctx) ->
    {{200, [{~"X-Bad", ~"1"}], <<>>}, arizona_req:put_session(Req, ~"k", ~"v")}.

-spec bad_stream_header(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: term().
bad_stream_header(Req, _Ctx) ->
    Reply = {stream, 200, [{~"x-bad", not_iodata}], fun(_Send) -> ok end},
    {Reply, arizona_req:put_session(Req, ~"k", ~"v")}.

-spec improper_headers(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: term().
improper_headers(Req, _Ctx) ->
    %% Built on purpose: a list whose tail is no list.
    Headers = lists:append([{~"x-a", ~"1"}], tail),
    {{200, Headers, <<>>}, arizona_req:put_session(Req, ~"k", ~"v")}.
