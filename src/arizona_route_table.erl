-module(arizona_route_table).
-moduledoc """
A compiled Arizona route list and its matcher: the routing contract in
`docs/adapters.md`, for an adapter whose server's router cannot express it.

A router with no method dimension can neither dispatch a path to several
routes by verb nor build a `405`'s `Allow` set. An adapter whose router cannot
express the contract matches here, so every adapter routes by the same rules.
A server whose router does express them (roadrunner) keeps its own.

`compile/3` turns a route list into an ordered table, refusing what the contract
refuses: a route kind the adapter lacks (`c:arizona_server:capabilities/0`), a
`*name` followed by more segments, and a route the earlier ones fully shadow.
`match/3`: declaration order, first match wins. A path is split at each `/` and its
segments percent-decoded, a route's literals alike, so every spelling of a path
(`/%61dmin`, `/admin`) meets the same route; empty and `.` segments are ignored.
`:name` captures one segment and `*name` the rest, as the octets their escapes encode
(a segment with a malformed escape is kept as written); a path whose matching
routes all refuse the method answers `method_not_allowed` with the union of
their methods.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([compile/3]).
-export([match/3]).
-export([allow/2]).
-export([format_error/2]).
-export([decode_segment/1]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% Called by the server adapters, which live in their own packages.
-ignore_xref([compile/3]).
-ignore_xref([match/3]).
-ignore_xref([allow/2]).
%% Called by `erl_error` via the `error_info` annotation, not directly.
-ignore_xref([format_error/2]).

%% --------------------------------------------------------------------
%% Types exports
%% --------------------------------------------------------------------

-export_type([table/0]).
-export_type([entry/0]).
-export_type([segment/0]).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

-nominal segment() :: {literal, binary()} | {param, binary()} | {wildcard, binary()}.

-nominal entry() :: #{
    route := arizona_route:route(),
    kind := arizona_route:kind(),
    pattern := [segment()],
    methods := arizona_route:methods(),
    %% `OPTIONS` was added only so a CORS transform sees the preflight; a plain
    %% `OPTIONS` is then answered by the adapter, never the route.
    cors_options := boolean(),
    transforms := [arizona_middleware:http_transform()],
    %% What the route is served with, computed once: `arizona_route:live/2` for
    %% a page, `arizona_route:controller/1` for a controller, the directory for
    %% an asset, the route options for the rest.
    target := term()
}.

-nominal table() :: [entry()].

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Compiles `Routes` for the adapter `Adapter`. Raises `arizona_route:unsupported/2`
for a route kind `Adapter` lacks, `{invalid_route_path, Path, wildcard_not_last}`
for a `*name` followed by more segments, and `{unreachable_route, Pos, Path, By}`
for a route the earlier ones fully shadow.
""".
-spec compile(Routes, BuildOpts, Adapter) -> table() when
    Routes :: [arizona_route:route()],
    BuildOpts :: arizona_route:build_opts(),
    Adapter :: module().
compile(Routes, BuildOpts, Adapter) ->
    #{routes := Supported} = arizona_server_registry:capabilities(Adapter),
    Table = [entry(Route, BuildOpts, Supported, Adapter) || Route <- Routes],
    ok = check_shadowing(lists:zip(lists:seq(1, length(Table)), Table)),
    Table.

-doc """
Matches a request. `{ok, Entry, Bindings}` for the first route matching both
path and method, `{method_not_allowed, Allow}` when routes match the path but none
allows the method, `not_found` otherwise.
""".
-spec match(Method, Path, Table) ->
    {ok, entry(), #{binary() => binary() | [binary()]}}
    | {method_not_allowed, [binary()]}
    | not_found
when
    Method :: binary(),
    Path :: binary(),
    Table :: table().
match(Method, Path, Table) ->
    match(Method, segments(Path), Table, none).

-doc """
The `Allow` set a `405` on `Path` would carry, or `[]` when a route matching
it answers every method (no set can enumerate that).
""".
-spec allow(Path, Table) -> [binary()] when
    Path :: binary(),
    Table :: table().
allow(Path, Table) ->
    Segments = segments(Path),
    Methods = [
        M
     || #{pattern := P, methods := M} <- Table, match_pattern(P, Segments, #{}) =/= nomatch
    ],
    case lists:member(any, Methods) of
        true -> [];
        false -> lists:usort(lists:append(Methods))
    end.

-doc "Renders this module's route-compilation errors.".
-spec format_error(Reason, Stacktrace) -> ErrorInfo when
    Reason :: term(),
    Stacktrace :: [tuple()],
    ErrorInfo :: #{general := iolist()}.
format_error({invalid_route_path, Path, wildcard_not_last}, [{_M, _F, _Args, _Info} | _]) ->
    #{
        general => io_lib:format(
            "route ~ts has a segment after its *wildcard, which consumes the rest "
            "of the path, so the route could never match.",
            [Path]
        )
    };
format_error({unreachable_route, Pos, Path, By}, _ST) ->
    #{
        general => io_lib:format(
            "route #~b (~ts) can never be reached: the routes before it (~tp) "
            "already answer every request it would. Routes match in declaration "
            "order; list the more specific one first.",
            [Pos, Path, By]
        )
    }.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

entry(Route, BuildOpts, Supported, Adapter) ->
    Kind = arizona_route:kind(Route),
    ok = check_supported(Kind, Supported, Adapter),
    Transforms = arizona_route:transforms(Route, BuildOpts),
    {Methods, CorsOptions} = open_cors_options(arizona_route:methods(Route), Transforms),
    #{
        route => Route,
        kind => Kind,
        pattern => pattern(route_path(Route)),
        methods => Methods,
        cors_options => CorsOptions,
        transforms => Transforms,
        target => target(Kind, Route, BuildOpts)
    }.

check_supported(Kind, Supported, Adapter) when Kind =:= mcp; Kind =:= reload ->
    case lists:member(Kind, Supported) of
        true -> ok;
        false -> arizona_route:unsupported(Kind, Adapter)
    end;
check_supported(_Kind, _Supported, _Adapter) ->
    ok.

target(live, Route, BuildOpts) ->
    arizona_route:live(Route, BuildOpts);
target(Kind, Route, _BuildOpts) when Kind =:= controller; Kind =:= mcp; Kind =:= reload ->
    arizona_route:controller(Route);
target(asset, Route, _BuildOpts) ->
    arizona_route:asset_dir(Route);
target(_Kind, Route, _BuildOpts) ->
    element(tuple_size(Route), Route).

%% An asset route serves everything under its prefix.
route_path({asset, Path, _Source}) -> <<Path/binary, "/*path">>;
route_path({asset, Path, _Source, _Opts}) -> <<Path/binary, "/*path">>;
route_path(Route) -> arizona_route:path(Route).

open_cors_options(any, _Transforms) ->
    {any, false};
open_cors_options(Methods, Transforms) ->
    HasCors = lists:any(fun({http_transform, T}) -> is_cors(T) end, Transforms),
    case HasCors andalso not lists:member(~"OPTIONS", Methods) of
        true -> {Methods ++ [~"OPTIONS"], true};
        false -> {Methods, false}
    end.

is_cors({cors, _Config}) -> true;
is_cors(_Transform) -> false.

pattern(Path) ->
    Pattern = [segment(S) || S <- raw_segments(Path), decode_segment(S) =/= ~"."],
    case lists:dropwhile(fun(S) -> element(1, S) =/= wildcard end, Pattern) of
        [] -> Pattern;
        [_Wildcard] -> Pattern;
        [_Wildcard | _Rest] -> invalid_path(Path)
    end.

invalid_path(Path) ->
    erlang:error({invalid_route_path, Path, wildcard_not_last}, [Path], [
        {error_info, #{module => ?MODULE}}
    ]).

segment(<<":", Name/binary>>) -> {param, Name};
segment(<<"*", Name/binary>>) -> {wildcard, Name};
segment(Literal) -> {literal, decode_segment(Literal)}.

%% A request path's segments, decoded. A `..` is kept, for the handler to refuse, and a
%% decoded `/` stays inside its segment. Most paths hold no `%` and no `.`.
segments(Path) ->
    Raw = raw_segments(Path),
    case binary:match(Path, [~"%", ~"."]) of
        nomatch -> Raw;
        _Found -> [S || R <- Raw, S <- [decode_segment(R)], S =/= ~"."]
    end.

raw_segments(Path) ->
    binary:split(Path, ~"/", [global, trim_all]).

match(_Method, _Segments, [], none) ->
    not_found;
match(_Method, _Segments, [], Allow) ->
    {method_not_allowed, lists:usort(Allow)};
match(Method, Segments, [#{pattern := Pattern, methods := Methods} = Entry | Rest], Allow) ->
    case match_pattern(Pattern, Segments, #{}) of
        nomatch ->
            match(Method, Segments, Rest, Allow);
        {ok, Bindings} ->
            case allows(Method, Methods) of
                true -> {ok, Entry, Bindings};
                false -> match(Method, Segments, Rest, add_allow(Methods, Allow))
            end
    end.

allows(_Method, any) -> true;
allows(Method, Methods) -> lists:member(Method, Methods).

add_allow(Methods, none) -> Methods;
add_allow(Methods, Allow) -> Methods ++ Allow.

match_pattern([], [], Bindings) ->
    {ok, Bindings};
match_pattern([{wildcard, Name}], Segments, Bindings) ->
    {ok, Bindings#{Name => Segments}};
match_pattern([{literal, S} | Pattern], [S | Segments], Bindings) ->
    match_pattern(Pattern, Segments, Bindings);
match_pattern([{param, Name} | Pattern], [S | Segments], Bindings) ->
    match_pattern(Pattern, Segments, Bindings#{Name => S});
match_pattern(_Pattern, _Segments, _Bindings) ->
    nomatch.

%% To the octets the escapes encode, UTF-8 or not, with `+` kept (no form encoding); a
%% malformed escape keeps the segment raw rather than failing a match on
%% client-controlled input.
%% `uri_string:percent_decode/1` is no fit: it refuses a result that is not
%% UTF-8 by design, and on a binary it throws that error instead of returning
%% it (erlang/otp#11654, fixed by erlang/otp#11657), so `%FF` crashed the request.
-doc false.
-spec decode_segment(binary()) -> binary().
decode_segment(Segment) ->
    case binary:match(Segment, ~"%") of
        nomatch -> Segment;
        _Escape -> unescape(Segment, Segment, <<>>)
    end.

unescape(<<>>, _Segment, Acc) ->
    Acc;
unescape(<<$%, High, Low, Rest/binary>>, Segment, Acc) ->
    case {hex(High), hex(Low)} of
        {H, L} when is_integer(H), is_integer(L) ->
            unescape(Rest, Segment, <<Acc/binary, (H * 16 + L)>>);
        _NotHex ->
            Segment
    end;
unescape(<<$%, _Truncated/binary>>, Segment, _Acc) ->
    Segment;
unescape(<<Byte, Rest/binary>>, Segment, Acc) ->
    unescape(Rest, Segment, <<Acc/binary, Byte>>).

hex(C) when C >= $0, C =< $9 -> C - $0;
hex(C) when C >= $a, C =< $f -> C - $a + 10;
hex(C) when C >= $A, C =< $F -> C - $A + 10;
hex(_C) -> error.

%% A route the earlier ones answer in full, on every path and method it could
%% match, is dead: refuse the table rather than 404 at runtime.
check_shadowing(Numbered) ->
    lists:foreach(
        fun({Pos, #{pattern := Pattern, methods := Methods, route := Route}}) ->
            case shadowed_by([E || {P, _} = E <- Numbered, P < Pos], Pattern, Methods) of
                reachable ->
                    ok;
                {shadowed, By} ->
                    erlang:error(
                        {unreachable_route, Pos, route_path(Route), By},
                        none,
                        [{error_info, #{module => ?MODULE}}]
                    )
            end
        end,
        Numbered
    ).

shadowed_by([], _Later, _Uncovered) ->
    reachable;
shadowed_by(
    [{Pos, #{pattern := Earlier, methods := EarlierMethods, route := Route}} | Rest],
    Later,
    Uncovered
) ->
    case covers(Earlier, Later) of
        false ->
            shadowed_by(Rest, Later, Uncovered);
        true ->
            case take_methods(EarlierMethods, Uncovered) of
                [] ->
                    {shadowed, [{Pos, route_path(Route)}]};
                Uncovered ->
                    shadowed_by(Rest, Later, Uncovered);
                Narrowed ->
                    case shadowed_by(Rest, Later, Narrowed) of
                        reachable -> reachable;
                        {shadowed, By} -> {shadowed, [{Pos, route_path(Route)} | By]}
                    end
            end
    end.

%% What the later route can still answer once an earlier, path-covering one has
%% taken its methods. An earlier route answering any method leaves nothing; a
%% later one answering any method is never exhausted by finite allowlists.
take_methods(any, _Uncovered) -> [];
take_methods(_Methods, any) -> any;
take_methods(Methods, Uncovered) -> Uncovered -- Methods.

%% Does `Earlier` match every path `Later` matches?
covers([{wildcard, _}], _Later) -> true;
covers([{literal, S} | Earlier], [{literal, S} | Later]) -> covers(Earlier, Later);
covers([{param, _} | Earlier], [{literal, _} | Later]) -> covers(Earlier, Later);
covers([{param, _} | Earlier], [{param, _} | Later]) -> covers(Earlier, Later);
covers([], []) -> true;
covers(_Earlier, _Later) -> false.
