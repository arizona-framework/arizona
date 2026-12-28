-module(arizona_request_echo_controller).
-moduledoc """
**TEST FIXTURE.** Returns everything a request answers about itself as the response
body, in the external term format: a capture need not be UTF-8.
""".

-export([handle/2]).
-export([header/2]).
-export([describe/1]).

-spec handle(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
handle(Req, _Ctx) ->
    Headers = [{~"content-type", ~"application/octet-stream"}],
    {{200, Headers, term_to_binary(describe(Req))}, Req}.

%% The path's `value` in a response header, as it is.
-spec header(Req, Ctx) -> {Reply, Req} when
    Req :: arizona_req:request(),
    Ctx :: arizona_controller:context(),
    Reply :: arizona_controller:reply().
header(Req0, _Ctx) ->
    {#{~"value" := Value}, Req} = arizona_req:bindings(Req0),
    {{200, [{~"x-odd", Value}], ~"ok"}, Req}.

-doc "What each reader of `arizona_req` returns for `Req`, by its name.".
-spec describe(Req) -> #{atom() => term()} when Req :: arizona_req:request().
describe(Req0) ->
    {Bindings, Req1} = arizona_req:bindings(Req0),
    {Params, Req2} = arizona_req:params(Req1),
    {Cookies, Req3} = arizona_req:cookies(Req2),
    {Headers, Req4} = arizona_req:headers(Req3),
    {Session, Req5} = arizona_req:read_session(Req4),
    {Flash, Req6} = arizona_req:consume_flash(Req5),
    {UserAgent, Req7} = arizona_req:user_agent(Req6),
    {ClientScheme, Req8} = arizona_req:client_scheme(Req7),
    {ok, Body, Req} = arizona_req:body(Req8),
    {Ip, Port} = arizona_req:peer(Req),
    #{
        method => arizona_req:method(Req),
        path => arizona_req:path(Req),
        qs => arizona_req:qs(Req),
        scheme => arizona_req:scheme(Req),
        bindings => Bindings,
        params => Params,
        cookies => Cookies,
        headers => Headers,
        session => Session,
        flash => Flash,
        user_agent => UserAgent,
        client_scheme => ClientScheme,
        %% The client's port is the system's choice.
        peer => {Ip, is_integer(Port)},
        %% An ID differs from request to request.
        has_session_id => is_binary(arizona_req:session_id(Req)),
        %% What the response will do to the cookies read above.
        sets_cookies => [{Name, Value} || {Name, Value, _} <:- arizona_req:resp_cookies(Req)],
        body => Body
    }.
