-module(arizona_req_test_adapter).
-moduledoc """
Stub adapter used by `arizona_req_SUITE` and as the canonical Req for
every `arizona_live:start_link` call site in the live/stream suites.

Backing `raw` value is a map carrying pre-computed values; each
`arizona_req` callback is a simple map lookup. `read_body/1` also marks
the raw map so tests can assert the updated raw is threaded through, and
fails with the raw value's `body_error` when it carries one.

`resolve_route/3` looks up a `routes` map on the raw value
(`#{Path => {Handler, RouteOpts}}`), keeping the query string it was handed
as `resolved_qs` on the request it returns; useful for exercising the optional
`arizona_req` callback wiring at the unit-test layer without spinning
up a real listener.
""".
-behaviour(arizona_req).

-export([new/0]).
-export([new/1]).
-export([parse_bindings/1]).
-export([parse_params/1]).
-export([parse_cookies/1]).
-export([parse_headers/1]).
-export([read_body/1]).
-export([scheme/1]).
-export([resolve_route/3]).

new() ->
    new(#{}).

new(Raw) ->
    arizona_req:new(?MODULE, Raw, #{
        method => ~"GET",
        path => maps:get(path, Raw, ~"/"),
        qs => maps:get(qs, Raw, <<>>),
        request_id => request_id(Raw)
    }).

%% A case naming its own ID sets `request_id` in the raw value, which a navigate
%% rebuild reads back, as a real adapter keeps one ID for a session.
request_id(#{request_id := Id}) -> Id;
request_id(#{}) -> ~"test-request".

parse_bindings(#{bindings := Bindings}) -> Bindings.

parse_params(#{params := Params}) -> Params;
%% A request resolve_route/3 returned: its query string, as a real adapter parses it.
parse_params(#{resolved_qs := Qs}) -> uri_string:dissect_query(Qs).

parse_cookies(#{cookies := Cookies}) -> Cookies;
parse_cookies(#{}) -> [].

parse_headers(#{headers := Headers}) -> Headers.

read_body(#{body_error := Reason}) -> {error, Reason};
read_body(#{body := Body} = Raw) -> {ok, Body, Raw#{body_read => true}}.

%% Most raw values in the suites are plain-HTTP fixtures that never state a
%% scheme; a case exercising the TLS branch sets `scheme => https` explicitly.
scheme(Raw) ->
    case Raw of
        #{scheme := Scheme} -> Scheme;
        #{} -> http
    end.

resolve_route(Path, Qs, #{routes := Routes} = Raw) ->
    case Routes of
        #{Path := {Handler, RouteOpts}} ->
            NavReq = arizona_req:new(?MODULE, Raw#{resolved_qs => Qs}, #{
                method => ~"GET", path => Path, qs => Qs, request_id => request_id(Raw)
            }),
            {ok, Handler, RouteOpts, NavReq};
        #{} ->
            error
    end.
