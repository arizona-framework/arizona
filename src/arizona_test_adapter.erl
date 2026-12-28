-module(arizona_test_adapter).
-moduledoc false.
%% The server behind a request of `arizona_test:request/1`: the raw request is the
%% checked map of its fields, each already in the form a server's adapter returns.
%% The conformance suite holds the two against each other.
-behaviour(arizona_req).

%% --------------------------------------------------------------------
%% Behaviour (arizona_req) exports
%% --------------------------------------------------------------------

-export([parse_bindings/1]).
-export([parse_params/1]).
-export([parse_cookies/1]).
-export([parse_headers/1]).
-export([read_body/1]).
-export([scheme/1]).
-export([peer/1]).

%% --------------------------------------------------------------------
%% Behaviour (arizona_req) callbacks
%% --------------------------------------------------------------------

-spec parse_bindings(Raw) -> arizona_req:bindings() when Raw :: map().
parse_bindings(#{bindings := Bindings}) -> Bindings.

-spec parse_params(Raw) -> arizona_req:params() when Raw :: map().
parse_params(#{qs := Qs}) -> [param(Pair) || Pair <- binary:split(Qs, ~"&", [global, trim_all])].

-spec parse_cookies(Raw) -> arizona_req:cookies() when Raw :: map().
parse_cookies(#{cookies := Cookies}) -> Cookies.

-spec parse_headers(Raw) -> arizona_req:headers() when Raw :: map().
parse_headers(#{headers := Headers, cookies := []}) ->
    Headers;
parse_headers(#{headers := Headers, cookies := Cookies}) ->
    Line = lists:join(~"; ", [[Name, $=, Value] || {Name, Value} <:- Cookies]),
    Headers#{~"cookie" => iolist_to_binary(Line)}.

-spec read_body(Raw) -> {ok, arizona_req:body(), Raw} | {error, arizona_req:body_error()} when
    Raw :: map().
read_body(#{body := {error, _Reason} = Error}) -> Error;
read_body(#{body := Body} = Raw) -> {ok, Body, Raw}.

-spec scheme(Raw) -> arizona_req:scheme() when Raw :: map().
scheme(#{scheme := Scheme}) -> Scheme.

-spec peer(Raw) -> {inet:ip_address(), inet:port_number()} when Raw :: map().
peer(#{peer := Peer}) -> Peer.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

param(Pair) ->
    case binary:split(Pair, ~"=") of
        [Key] -> {decode(Key), true};
        [Key, Value] -> {decode(Key), decode(Value)}
    end.

%% An escape that does not decode is kept as written, as every adapter keeps it.
decode(Component) ->
    arizona_route_table:decode_segment(binary:replace(Component, ~"+", ~" ", [global])).
