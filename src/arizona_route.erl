-module(arizona_route).
-moduledoc """
The kinds of route an Arizona route list holds, independent of any server.

An `arizona_server` adapter compiles each route into its server's own routing.
`kind/1` names what a route is, so an adapter dispatches on one atom instead of
re-matching every tuple shape, and refuses a route it cannot serve with
`unsupported/2` -- at route compilation, before a request could reach it, the
way `arizona_controller:dispatch/3` refuses a reply kind the adapter cannot send.

| Kind | Route |
|------|-------|
| `live` | `{live, Path, Handler, Opts}` |
| `ws` | `{ws, Path, Opts}` |
| `asset` | `{asset, Path, Source}`, `{asset, Path, Source, Opts}` |
| `controller` | `{Verb, Path, Handler, Opts}`, `{match, Spec, Path, Handler, Opts}` |
| `mcp` | `{mcp, Path, Handler, Opts}` |
| `reload` | `{reload, Path, Opts}` |

`live`, `ws`, `asset`, and `controller` are what an application is built from,
and every adapter serves them. `mcp` (the Model Context Protocol endpoint) and
`reload` (the dev hot-reload event stream) are capabilities.

`t:route/0` is the type of these shapes. An adapter may serve route shapes of
its own beside them; it matches them before calling `kind/1`, which refuses
them as `unknown_route`.

## Route rules

What a route means does not depend on the server, so the rules live here and
every adapter's router compiles from them rather than restating them:

- `methods/1` -- the method allowlist (`GET` implies `HEAD`; `'*'` is any).
- `steps/1` -- the request pipeline, with the CSRF `check_origin` step first
  unless the route opts out (`check_origin => false`).
- `transforms/2` -- the HTTP response transforms, validated, with compression
  outermost and on by default for pages and assets.
- `live/2`, `controller/1`, `asset_dir/1` -- what each kind is served with.

Only a `live` route has events, so only it takes `on_event`: `kind/1` refuses the
key on any other, and `live/2` a value that is no list of hooks. Only `live` and
`controller` routes run a pipeline, so `kind/1` refuses a step among the
`middlewares` of any other, and on a `ws` route a response transform too.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([kind/1]).
-export([path/1]).
-export([methods/1]).
-export([steps/1]).
-export([transforms/2]).
-export([live/2]).
-export([build_opts/2]).
-export([controller/1]).
-export([asset_dir/1]).
-export([unsupported/2]).
-export([format_error/2]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% For adapters whose server lacks a route kind; roadrunner serves them all.
-ignore_xref([unsupported/2]).
%% Public for an adapter that compiles the pipeline itself; `live/2` and
%% `controller/1` call it in-tree.
-ignore_xref([steps/1]).
%% Called by `erl_error` via the `error_info` annotation, not directly.
-ignore_xref([format_error/2]).
%% Called by the server adapters, which live in their own packages.
-ignore_xref([build_opts/2]).

%% --------------------------------------------------------------------
%% Types exports
%% --------------------------------------------------------------------

-export_type([route/0]).
-export_type([path/0]).
-export_type([asset_source/0]).
-export_type([asset_opts/0]).
-export_type([verb/0]).
-export_type([method_spec/0]).
-export_type([controller_opts/0]).
-export_type([kind/0]).
-export_type([methods/0]).
-export_type([build_opts/0]).
-export_type([trailing_slash/0]).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

%% A route of an Arizona route list. An adapter may serve shapes of its own
%% beside these; it matches them before calling `kind/1`, which refuses them.
-nominal route() ::
    {live, path(), module(), arizona_live:route_opts()}
    | {ws, path(), map()}
    | {asset, path(), asset_source()}
    | {asset, path(), asset_source(), asset_opts()}
    | {verb(), path(), module(), controller_opts()}
    | {match, method_spec(), path(), module(), controller_opts()}
    | {mcp, path(), module(), arizona_mcp_handler:route_opts()}
    | {reload, path(), map()}.

%% A path pattern: literal segments, `:name` binding one segment, and a last
%% `*name` binding the rest.
-nominal path() :: binary().

%% Where an `{asset, ...}` route's files live: a directory path, or a
%% sub-path under an application's `priv` directory.
-nominal asset_source() ::
    {dir, file:filename_all()}
    | {priv_dir, atom(), file:filename_all()}.

%% Options for an `{asset, ...}` route. `cache_control` sets a `Cache-Control`
%% header (verbatim) on every cacheable static response; off by default, but for
%% Arizona's own files (`{priv_dir, arizona, ...}`), which an adapter sends with
%% `no-cache`: their names stay the same, so a browser would go on with the client of the
%% last version. A year with `immutable` is only for content-hashed names
%% (`~"public, max-age=31536000, immutable"`).
-nominal asset_opts() :: #{
    cache_control => binary(),
    %% How many milliseconds the server may go on with what it last read of a file
    %% (`infinity`: until it restarts), so that a request need not go to the disk. Off
    %% unless given. For files that do not change while the node runs: one that is
    %% replaced within that time may be answered with its old content, or with a body
    %% that does not fit its length. What a server makes of it is its adapter's:
    %% `arizona_roadrunner` keeps small files in memory (its README names the version it
    %% needs), `arizona_cowboy` reads each request's file from the disk and ignores it.
    cache_ttl_ms => non_neg_integer() | infinity,
    %% HTTP response transforms only (`arizona_middleware:cors/1`, ...): an
    %% asset route runs no Arizona pipeline, so a request-to-bindings step
    %% here has nothing to run it and route compilation fails loudly.
    middlewares => [arizona_middleware:http_transform()]
}.

%% The verb tag a controller route may start with, sugar for a single-method
%% allowlist. Custom or multi-method routes go through `{match, Spec, ...}`.
-nominal verb() :: get | post | put | patch | delete | head | options.

%% The method argument of a `{match, ...}` route: a single verb, a list of
%% verbs, or the atom `'*'` for any method. A verb is an atom, uppercased (any
%% atom works, e.g. `move` -> `~"MOVE"`), or a custom uppercase method binary
%% (`~"PROPFIND"`).
-nominal method_spec() :: atom() | binary() | [atom() | binary()].

-nominal controller_opts() :: #{
    %% State handed to the controller action, as its context's `state`.
    state => term(),
    %% Controller action function: dispatched as Handler:Action/2 (default `handle`).
    action => atom(),
    %% Arizona pipeline steps and HTTP response transforms, split by `steps/1`
    %% and `transforms/2`.
    middlewares => [arizona_middleware:middleware()],
    %% CSRF Origin check is on by default; set false to opt this route out.
    check_origin => boolean(),
    _ => term()
}.

%% How a live route's path ends, as declared. `as_sent`: it ends in a `*name`, which
%% stands for any path, so it declares no ending.
-nominal trailing_slash() :: always | never | as_sent.

-nominal kind() :: live | ws | asset | controller | mcp | reload.

%% A route's method allowlist: uppercase method binaries, or `any`.
-nominal methods() :: [binary()] | any.

%% Listener-wide choices a route is compiled with, built by build_opts/2:
%% `compress` (default `true`) turns the default compression of pages and assets
%% on or off, `error_template` (unset by default) names the template a live route
%% renders on a crash, and `reload_url` (set only on a listener serving a
%% `{reload, Path, _}` route) gives the listener's live routes the reloader's
%% features.
-nominal build_opts() :: #{
    compress => boolean(),
    error_template => {module(), atom()},
    reload_url => binary(),
    _ => term()
}.

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
The kind of `Route`. Raises `{unknown_route, Route}` for a term that is no
route: a route list is plain data a `sys.config` can spell by hand, so a typo
lands here rather than at a constructor, and so does one whose options are no map. This
error and the ones below name options and never show their values.

Raises `{on_event_not_live, Kind, Path}` for an `on_event` option on a route that
is not `live`: nothing would run those hooks. Raises `{middlewares_not_run, Kind,
Path, Entries}` for `middlewares` entries the route would never run, for the same
reason (an access check there would never happen): any entry on a `ws` route, and a
step on an `asset`, `mcp` or `reload` one. Raises `{bad_middlewares, Path, Value}` for
`middlewares` that is no list, and `{bad_cache_ttl_ms, Path, Value}` for a
`cache_ttl_ms` of an `asset` route that is neither a non-negative integer nor `infinity`.
""".
-spec kind(Route) -> kind() when
    Route :: term().
kind(Route) ->
    Kind = shape(Route),
    ok = check_on_event_kind(Kind, Route),
    ok = check_middlewares(Kind, Route),
    ok = check_cache_ttl_ms(Kind, Route),
    Kind.

shape({live, Path, _Handler, Opts}) when is_binary(Path), is_map(Opts) ->
    live;
shape({ws, Path, Opts}) when is_binary(Path), is_map(Opts) ->
    ws;
shape({asset, Path, _Source}) when is_binary(Path) ->
    asset;
shape({asset, Path, _Source, Opts}) when is_binary(Path), is_map(Opts) ->
    asset;
shape({match, _Spec, Path, _Handler, Opts}) when is_binary(Path), is_map(Opts) ->
    controller;
shape({mcp, Path, _Handler, Opts}) when is_binary(Path), is_map(Opts) ->
    mcp;
shape({reload, Path, Opts}) when is_binary(Path), is_map(Opts) ->
    reload;
shape({Verb, Path, _Handler, Opts} = Route) when
    is_atom(Verb), is_binary(Path), is_map(Opts)
->
    case lists:member(Verb, [get, post, put, patch, delete, head, options]) of
        true -> controller;
        false -> unknown_route(Route)
    end;
shape(Route) ->
    unknown_route(Route).

-doc "The path pattern of `Route`.".
-spec path(Route) -> binary() when
    Route :: route().
path(Route) ->
    route_path(kind(Route), Route).

-doc """
The method allowlist of `Route`. A page or asset answers `GET` and `HEAD`; a
controller its declared verbs, uppercased, `HEAD` added beside `GET`; a
`{match, '*', ...}` controller and the `ws` and `mcp` kinds `any`; a `reload`
route is an event stream, `GET` and `HEAD`.
`'*'` inside a method list raises `wildcard_in_method_list`: there it would
match no real method.
""".
-spec methods(Route) -> methods() when
    Route :: route().
methods(Route) ->
    case kind(Route) of
        Kind when Kind =:= live; Kind =:= asset; Kind =:= reload -> [~"GET", ~"HEAD"];
        controller -> controller_methods(Route);
        _Other -> any
    end.

-doc """
The request pipeline of a `live` or `controller` route: its `middlewares`
steps, in order, behind the CSRF `check_origin` step unless the route sets
`check_origin => false`. HTTP response transforms are not steps
(`transforms/2`).
""".
-spec steps(Route) -> [arizona_middleware:middleware()] when
    Route :: route().
steps(Route) ->
    Opts = opts(Route),
    Steps = [M || M <- maps:get(middlewares, Opts, []), not is_transform(M)],
    case Opts of
        #{check_origin := false} -> Steps;
        #{} -> [{arizona_middleware, check_origin} | Steps]
    end.

-doc """
The HTTP response transforms of `Route`, in the order they wrap the exchange
(first outermost). Each is validated, raising `{unknown_http_transform, T}` for
a hand-spelled typo. Compression is outermost wherever it is written, so an
etag always hashes the uncompressed body; a `live` or `asset` route also gets
it by default unless `BuildOpts` sets `compress => false` (an explicit
`arizona_middleware:compress()` on the route still applies).
""".
-spec transforms(Route, BuildOpts) -> [arizona_middleware:http_transform()] when
    Route :: route(),
    BuildOpts :: build_opts().
transforms(Route, BuildOpts) ->
    Kind = kind(Route),
    Middlewares = maps:get(middlewares, opts(Route), []),
    Transforms = [check_transform(M) || M <- Middlewares, is_transform(M)],
    Compress = {http_transform, compress},
    Others = [T || T <- Transforms, T =/= Compress],
    case
        lists:member(Compress, Transforms) orelse
            (default_compressed(Kind) andalso maps:get(compress, BuildOpts, true))
    of
        true -> [Compress | Others];
        false -> Others
    end.

-doc """
What a `live` route renders with: its handler, `bindings`, `on_mount`,
`on_event`, `layouts`, the pipeline `steps/1`, `trailing_slash` (how the path was
declared to end, which `arizona_http:reply/3` redirects to), and from the listener's
`build_opts/2` its `error_template` when set and its `reload_url` when the
listener serves a reload route. An adapter's `c:arizona_req:resolve_route/3`
returns these, minus `handler`, as the route options. Raises `{bad_on_event,
OnEvent}` for an `on_event` that is not a list of hooks, each a 2-arity fun or a
`{Module, Function}` pair.
""".
-spec live(Route, BuildOpts) -> Live when
    Route :: route(),
    BuildOpts :: build_opts(),
    Live :: #{
        handler := module(),
        bindings := map(),
        on_mount := arizona_live:on_mount(),
        on_event := arizona_live:on_event(),
        layouts := [arizona_render:layout()],
        middlewares := [arizona_middleware:middleware()],
        trailing_slash := trailing_slash(),
        error_template => {module(), atom()},
        reload_url => binary()
    }.
live({live, Path, Handler, Opts} = Route, BuildOpts) ->
    Live = #{
        handler => Handler,
        layouts => maps:get(layouts, Opts, []),
        bindings => maps:get(bindings, Opts, #{}),
        on_mount => maps:get(on_mount, Opts, []),
        on_event => check_on_event(maps:get(on_event, Opts, [])),
        middlewares => steps(Route),
        trailing_slash => trailing_slash(Path)
    },
    maps:merge(Live, maps:with([error_template, reload_url], BuildOpts)).

-doc """
The `build_opts()` a listener compiles its routes with, from its `Routes` and its
own options: `compress` (default `true`), `error_template` when the options set
it, and `reload_url` when `Routes` holds a `{reload, Path, _}` route (the last one,
as the server registry picks it). Every adapter builds them here, so the
listener option set lives in one place and the reloader's features are decided
per listener: a listener without a reload route gets none of them, whatever else
the node runs.

An adapter calls it once per listener start, so it logs one warning naming the
development features the listener has on, if any: the dev MCP (`arizona_dev_mcp`),
a reload route, or core's crash report as the `error_template`. Raises `routes_not_a_list`
for `Routes` that is no list.
""".
-spec build_opts(Routes, ListenerOpts) -> build_opts() when
    Routes :: [route()],
    ListenerOpts :: map().
build_opts(Routes, ListenerOpts) ->
    is_proper_list(Routes) orelse raise(routes_not_a_list),
    ok = warn_dev_features(dev_features(Routes, ListenerOpts)),
    Base = maps:merge(
        #{compress => maps:get(compress, ListenerOpts, true)},
        maps:with([error_template], ListenerOpts)
    ),
    case [Path || {reload, Path, _Opts} <- Routes] of
        [] -> Base;
        Paths -> Base#{reload_url => lists:last(Paths)}
    end.

warn_dev_features([]) ->
    ok;
warn_dev_features(Features) ->
    logger:warning(
        "Starting a listener with development features on, not for production: ~ts",
        [lists:join("; ", Features)]
    ).

%% Only core's own crash report is told apart: any other `error_template` may be an
%% app's production page.
dev_features(Routes, ListenerOpts) ->
    [
        io_lib:format("the dev MCP at ~ts, which runs code in this node", [Path])
     || {mcp, Path, arizona_dev_mcp, _Opts} <- Routes, is_binary(Path)
    ] ++
        [
            io_lib:format("the reload route at ~ts", [Path])
         || {reload, Path, _Opts} <- Routes, is_binary(Path)
        ] ++
        [
            io_lib:format("~ts as error_template, which shows every visitor a crash", [Module])
         || #{error_template := {Module, _Function}} <- [ListenerOpts],
            lists:member(Module, [arizona_error_template, arizona_error_page])
        ].

-doc """
What a `controller` route runs: the `arizona_controller:route()` that
`arizona_controller:dispatch/3` takes. The `mcp` and `reload` kinds are
controllers too, behind no pipeline: `arizona_mcp_handler` gates its own
requests (origin, peer, auth hook) and answers its own `405`, with the route's
handler module and declared path folded into its state, which so names the route
its sessions belong to; `arizona_reload_controller` is a dev
endpoint the page it serves opens itself.
""".
-spec controller(Route) -> arizona_controller:route() when
    Route :: route().
controller({mcp, Path, Handler, Opts}) ->
    #{
        handler => arizona_mcp_handler,
        action => handle,
        state => Opts#{handler => Handler, path => Path},
        middlewares => []
    };
controller({reload, _Path, _Opts}) ->
    #{handler => arizona_reload_controller, action => handle, state => #{}, middlewares => []};
controller(Route) ->
    controller = kind(Route),
    Opts = opts(Route),
    #{
        handler => controller_handler(Route),
        action => maps:get(action, Opts, handle),
        state => maps:get(state, Opts, #{}),
        middlewares => steps(Route)
    }.

-doc "The directory an `asset` route serves, a `priv_dir` source resolved.".
-spec asset_dir(Route) -> file:filename_all() when
    Route :: route().
asset_dir(Route) ->
    asset = kind(Route),
    case element(3, Route) of
        {dir, Dir} -> Dir;
        {priv_dir, App, SubDir} -> filename:join(code:priv_dir(App), SubDir)
    end.

-doc """
Raises `{unsupported_route, Kind, Adapter}`: what an adapter does, while
compiling its routes, with a route kind its server cannot serve -- so the
listener refuses to start instead of answering that path with something else.
""".
-spec unsupported(Kind, Adapter) -> no_return() when
    Kind :: kind(),
    Adapter :: module().
unsupported(Kind, Adapter) ->
    erlang:error({unsupported_route, Kind, Adapter}, [Kind, Adapter], [
        {error_info, #{module => ?MODULE}}
    ]).

-doc """
Renders this module's errors. Picked up by `erl_error` via the `error_info`
annotation.
""".
-spec format_error(Reason, Stacktrace) -> ErrorInfo when
    Reason :: term(),
    Stacktrace :: [tuple()],
    ErrorInfo :: #{general := iolist()}.
format_error({unknown_route, Route}, [{_M, _F, _Args, _Info} | _]) ->
    #{
        general => io_lib:format(
            "~0tp is not a route. A route is {live, Path, Handler, Opts}, "
            "{ws, Path, Opts}, {asset, Path, Source[, Opts]}, "
            "{Verb, Path, Handler, Opts} (get, post, put, patch, delete, head, "
            "options), {match, Spec, Path, Handler, Opts}, {mcp, Path, Handler, "
            "Opts}, or {reload, Path, Opts}, with Path a binary and Opts a map -- "
            "or a route your server adapter defines.",
            [Route]
        )
    };
format_error({invalid_cors_opt, config, Value}, _ST) ->
    #{
        general => io_lib:format(
            "the cors transform's policy is ~0tp, not a map. A cors policy is a map with "
            "`origins` (`any`, a list of binaries, or a 1-arity fun) and optionally the "
            "other keys `arizona_middleware:cors/1` documents.",
            [Value]
        )
    };
format_error({invalid_cors_opt, credentials, true}, _ST) ->
    #{
        general =>
            "the cors transform's `credentials` is true while its `origins` is `any`. Every "
            "site could then read this route's responses, and send it requests, as the "
            "signed-in user, which is why browsers refuse the `*` origin with credentials. "
            "List the origins to trust (`origins => [~\"https://app.example\"]`) or decide "
            "each one with a 1-arity fun, or drop `credentials`."
    };
format_error({invalid_cors_opt, Key, Value}, _ST) ->
    #{
        general => io_lib:format(
            "the cors transform's ~ts is ~0tp. A cors policy is a map with `origins` (`any`, "
            "a list of binaries, or a 1-arity fun) and optionally `methods`, `expose` (lists "
            "of binaries), `headers` (a list of binaries or `reflect`), `credentials` (a "
            "boolean) and `max_age` (seconds, a non-negative integer).",
            [Key, Value]
        )
    };
format_error(routes_not_a_list, _ST) ->
    #{general => "the listener's `routes` must be a list of routes"};
format_error({unknown_http_transform, Unknown}, _ST) ->
    #{
        general => io_lib:format(
            "~tp is not an HTTP response transform. The valid terms are "
            "{http_transform, etag | compress | security_headers | "
            "{cors, Config} | {security_headers, Config}} -- built by the "
            "arizona_middleware constructors, or spelled literally in a "
            "sys.config route.",
            [Unknown]
        )
    };
format_error({middlewares_not_run, Kind, Path, Entries}, _ST) ->
    #{
        general => io_lib:format(
            "the ~s route ~ts would never run these `middlewares` entries: ~0tp. ~s",
            [Kind, Path, Entries, not_run_advice(Kind)]
        )
    };
format_error({bad_middlewares, Path, Middlewares}, _ST) ->
    #{
        general => io_lib:format(
            "the `middlewares` of the route ~ts must be a list, not ~0tp. A single "
            "middleware goes in a list too.",
            [Path, Middlewares]
        )
    };
format_error({bad_cache_ttl_ms, Path, Value}, _ST) ->
    #{
        general => io_lib:format(
            "the `cache_ttl_ms` of the asset route ~ts must be a number of milliseconds "
            "(a non-negative integer) or `infinity`, not ~0tp",
            [Path, Value]
        )
    };
format_error({bad_on_event, OnEvent}, _ST) ->
    #{
        general => io_lib:format(
            "~0tp is not a route's on_event. on_event must be a list of hooks, each "
            "a fun((Event, Bindings) -> {cont | halt, Effects}) "
            "or a {Module, Function} naming one.",
            [OnEvent]
        )
    };
format_error({on_event_not_live, Kind, Path}, _ST) ->
    #{
        general => io_lib:format(
            "the ~s route ~ts sets on_event, but only a live route takes on_event. ~s",
            [Kind, Path, on_event_advice(Kind)]
        )
    };
format_error(wildcard_in_method_list, _ST) ->
    #{
        general =>
            "'*' (any method) is only valid as the whole method spec: "
            "{match, '*', Path, Handler, Opts}. Inside a method list -- or "
            "spelled as the binary ~\"*\" -- it would match no real method; "
            "list explicit verbs, or use '*' alone."
    };
format_error({unsupported_route, Kind, Adapter}, _ST) ->
    #{
        general => io_lib:format(
            "the ~s server adapter cannot serve a ~s route. Drop the route, or "
            "serve it through an adapter that has it.",
            [Adapter, Kind]
        )
    }.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

%% Its options by name: a route's `state` may hold anything.
unknown_route(Route0) ->
    Route = named_options(Route0),
    erlang:error({unknown_route, Route}, [Route], [{error_info, #{module => ?MODULE}}]).

named_options(Route) when tuple_size(Route) >= 3 ->
    {Parts, [Last]} = lists:split(tuple_size(Route) - 1, tuple_to_list(Route)),
    list_to_tuple([named_part(Part) || Part <- Parts] ++ [named(Last)]);
named_options(Route) when is_tuple(Route) ->
    Route;
named_options(Route) ->
    named(Route).

%% A path or a directory shows, also one written as a string, the common mistake.
named_part(Part) when is_map(Part) ->
    named(Part);
named_part([First | _] = Part) when not is_integer(First) ->
    named(Part);
named_part(Part) ->
    Part.

%% What stands where an option was expected, without the values it holds.
named([First | _] = List) when not is_integer(First) ->
    case is_proper_list(List) of
        true -> [arizona_error:shape(Element) || Element <- List];
        false -> arizona_error:shape(List)
    end;
named([]) ->
    [];
named(Number) when is_number(Number) ->
    Number;
named(Term) ->
    arizona_error:shape(Term).

route_path(controller, {match, _Spec, Path, _Handler, _Opts}) -> Path;
route_path(_Kind, Route) -> element(2, Route).

%% Read off the tuple, not through opts/1: a hand-written route may hold anything
%% where its options go.
check_on_event_kind(live, _Route) ->
    ok;
check_on_event_kind(Kind, Route) ->
    case element(tuple_size(Route), Route) of
        #{on_event := _} ->
            erlang:error({on_event_not_live, Kind, route_path(Kind, Route)}, none, [
                {error_info, #{module => ?MODULE}}
            ]);
        _Opts ->
            ok
    end.

on_event_advice(ws) ->
    "The events a ws route carries are checked by the on_event hooks of the live "
    "routes it serves: set them there.";
on_event_advice(controller) ->
    "A controller has no events: check its requests in middlewares.";
on_event_advice(_Kind) ->
    "This route has no events: drop the option.".

%% A page and a controller run everything their `middlewares` hold, a `ws` route
%% nothing, the rest only response transforms. An entry that would never run is
%% refused: a login gate there would be accepted and never called.
check_middlewares(Kind, Route) ->
    case element(tuple_size(Route), Route) of
        #{middlewares := Middlewares} ->
            Path = route_path(Kind, Route),
            is_proper_list(Middlewares) orelse
                raise({bad_middlewares, Path, named(Middlewares)}),
            case not_run(Kind, Middlewares) of
                [] -> ok;
                Entries -> raise({middlewares_not_run, Kind, Path, named(Entries)})
            end;
        _Opts ->
            ok
    end.

check_cache_ttl_ms(asset, Route) ->
    case opts(Route) of
        #{cache_ttl_ms := infinity} -> ok;
        #{cache_ttl_ms := Ms} when is_integer(Ms), Ms >= 0 -> ok;
        #{cache_ttl_ms := Bad} -> raise({bad_cache_ttl_ms, element(2, Route), named(Bad)});
        #{} -> ok
    end;
check_cache_ttl_ms(_Kind, _Route) ->
    ok.

not_run(Kind, _Middlewares) when Kind =:= live; Kind =:= controller -> [];
not_run(ws, Middlewares) -> Middlewares;
not_run(_Kind, Middlewares) -> [M || M <- Middlewares, not is_transform(M)].

is_proper_list([]) -> true;
is_proper_list([_ | Rest]) -> is_proper_list(Rest);
is_proper_list(_Other) -> false.

-spec raise(term()) -> no_return().
raise(Reason) ->
    erlang:error(Reason, none, [{error_info, #{module => ?MODULE}}]).

not_run_advice(ws) ->
    "A ws route runs none; its socket runs the steps of the live routes it serves: "
    "set them there. To let a page of another origin connect, use csrf_origins.";
not_run_advice(asset) ->
    "It takes HTTP response transforms ({http_transform, _}) only: serve files that "
    "need a check from a controller route.";
not_run_advice(mcp) ->
    "It takes HTTP response transforms ({http_transform, _}) only: check its requests "
    "with the route's auth option.";
not_run_advice(reload) ->
    "It takes HTTP response transforms ({http_transform, _}) only: drop the entries.".

trailing_slash(Path) ->
    case binary:split(Path, ~"/", [global, trim_all]) of
        [] ->
            never;
        Segments ->
            case {lists:last(Segments), binary:last(Path)} of
                {<<"*", _/binary>>, _} -> as_sent;
                {_, $/} -> always;
                {_, _} -> never
            end
    end.

check_on_event(OnEvent) ->
    case is_hook_list(OnEvent) of
        true ->
            OnEvent;
        false ->
            erlang:error({bad_on_event, named(OnEvent)}, none, [{error_info, #{module => ?MODULE}}])
    end.

is_hook_list([]) -> true;
is_hook_list([Hook | Rest]) -> is_hook(Hook) andalso is_hook_list(Rest);
is_hook_list(_Other) -> false.

is_hook({Mod, Fun}) -> is_atom(Mod) andalso is_atom(Fun);
is_hook(Hook) -> is_function(Hook, 2).

opts({live, _Path, _Handler, Opts}) -> Opts;
opts({asset, _Path, _Source}) -> #{};
opts({asset, _Path, _Source, Opts}) -> Opts;
opts({match, _Spec, _Path, _Handler, Opts}) -> Opts;
opts({_Verb, _Path, _Handler, Opts}) -> Opts;
opts({_Kind, _Path, Opts}) -> Opts.

controller_handler({match, _Spec, _Path, Handler, _Opts}) -> Handler;
controller_handler({_Verb, _Path, Handler, _Opts}) -> Handler.

controller_methods({match, '*', _Path, _Handler, _Opts}) ->
    any;
controller_methods({match, Methods, _Path, _Handler, _Opts}) when is_list(Methods) ->
    with_head([method_bin(M) || M <- Methods]);
controller_methods({match, Method, _Path, _Handler, _Opts}) ->
    with_head([method_bin(Method)]);
controller_methods({Verb, _Path, _Handler, _Opts}) ->
    with_head([method_bin(Verb)]).

%% `'*'` is any method only as the whole spec; anywhere else it would silently
%% become the literal method `*`, which no request carries.
method_bin('*') ->
    erlang:error(wildcard_in_method_list, ['*'], [{error_info, #{module => ?MODULE}}]);
method_bin(~"*") ->
    erlang:error(wildcard_in_method_list, [~"*"], [{error_info, #{module => ?MODULE}}]);
method_bin(M) when is_atom(M) -> upper(atom_to_binary(M, utf8));
method_bin(M) when is_binary(M) -> upper(M).

%% HTTP methods are case-sensitive and conventionally uppercase.
upper(Bin) -> iolist_to_binary(string:uppercase(Bin)).

%% HEAD is a bodyless GET, so a GET allowlist answers HEAD too.
with_head(Methods) ->
    case lists:member(~"GET", Methods) andalso not lists:member(~"HEAD", Methods) of
        true -> Methods ++ [~"HEAD"];
        false -> Methods
    end.

is_transform({http_transform, _}) -> true;
is_transform(_) -> false.

check_transform({http_transform, T} = Transform) when
    T =:= etag; T =:= compress; T =:= security_headers
->
    Transform;
check_transform({http_transform, {cors, Config}} = Transform) ->
    ok = check_cors(Config),
    Transform;
check_transform({http_transform, {security_headers, _Config}} = Transform) ->
    Transform;
check_transform({http_transform, Unknown}) ->
    erlang:error({unknown_http_transform, named(Unknown)}, none, [
        {error_info, #{module => ?MODULE}}
    ]).

%% The same rules every adapter applies, so a policy one adapter would refuse at
%% startup is refused here, at route compilation, on all of them: a bad value fails
%% loudly once rather than quietly on each request.
check_cors(#{origins := Origins} = Config) ->
    ok = check_cors_opt(origins, Origins, fun cors_origins/1),
    ok = check_cors_opt(methods, maps:get(methods, Config, []), fun is_binaries/1),
    ok = check_cors_opt(headers, maps:get(headers, Config, []), fun cors_headers/1),
    ok = check_cors_opt(expose, maps:get(expose, Config, []), fun is_binaries/1),
    ok = check_cors_opt(credentials, maps:get(credentials, Config, false), fun is_boolean/1),
    ok = check_cors_opt(max_age, maps:get(max_age, Config, 0), fun is_max_age/1),
    check_cors_credentials(Config);
check_cors(Config) when is_map(Config) ->
    invalid_cors_opt(origins, undefined);
check_cors(Config) ->
    invalid_cors_opt(config, Config).

%% An adapter could only honour this pair by echoing every `Origin` back, which grants
%% any site what the browser's rule against `*` with credentials withholds.
check_cors_credentials(#{origins := any, credentials := true}) ->
    invalid_cors_opt(credentials, true);
check_cors_credentials(_Config) ->
    ok.

check_cors_opt(Key, Value, Valid) ->
    case Valid(Value) of
        true -> ok;
        false -> invalid_cors_opt(Key, Value)
    end.

cors_origins(any) -> true;
cors_origins(Fun) when is_function(Fun, 1) -> true;
cors_origins(Origins) -> is_binaries(Origins).

cors_headers(reflect) -> true;
cors_headers(Headers) -> is_binaries(Headers).

is_binaries(List) when is_list(List) -> lists:all(fun is_binary/1, List);
is_binaries(_Other) -> false.

is_max_age(Seconds) -> is_integer(Seconds) andalso Seconds >= 0.

invalid_cors_opt(Key, Value) ->
    erlang:error({invalid_cors_opt, Key, Value}, none, [{error_info, #{module => ?MODULE}}]).

%% Pages and assets are what compression pays off on; a controller, a
%% WebSocket upgrade, and the event streams are left alone.
default_compressed(live) -> true;
default_compressed(asset) -> true;
default_compressed(_Kind) -> false.
