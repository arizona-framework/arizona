-module(arizona_http).
-moduledoc """
Shared HTTP render pipeline for transport adapters that serve an
Arizona view as the page response.

Runs route middlewares against an already-wrapped
`arizona_req:request()`, then dispatches to
`arizona_render:render_view/2` and returns either a halt
signal (middleware refused to continue), the rendered page body,
or a crash/error page body. The caller is responsible for wrapping
the native request beforehand and translating the result into its
transport's native reply shape.

## Flow

`reply/3` first redirects a path spelled another way than its route was declared.
`render/3` never does; it is the rest:

1. Run `arizona_middleware:apply_middlewares/3` with the route's `bindings`.
2. On `{halt, HaltReq}` -- return `{halt, HaltReq}` unchanged; the
   caller decodes the stashed redirect (`arizona_req:halted_redirect/1`)
   or status and ships the reply (a `403` when the middleware stashed
   neither).
3. On `{cont, Req1, Bindings1}` -- call
   `arizona_render:render_view/2` with the route's `layout`/`on_mount`.
   Return `{ok, 200, ContentType, Page, Req1}` or, on crash or a stashed
   hot-reload error, `{error, 500, ContentType, ErrorPage, Req1}` (the
   threaded req carries any response headers/cookies for the transport to
   flush). `ContentType` is the rendered document's media type, answered by
   its render backend, so a `?json` route serves JSON and an HTML one HTML.

## The page of a session

A page whose request used the session is sent with `cache-control: no-store`: its session was
read and held something, or was written or cleared, or could not be read from its store.
Without it, Back after a logout shows the page from the browser's cache and no middleware is
asked. A `cache-control` a middleware stashed (`arizona_req:put_resp_header/3`) is sent instead.
The same holds for a page whose user a middleware named (`arizona_req:put_viewer/2`). It covers
the pages of live routes: a controller and a halt set their own.

## The 500

A crash in a middleware, in the render, or in the flush that commits the
session answers `500` with `cache-control: no-store` (replacing a stashed one).
It is logged with the request's ID (`arizona_req:request_id/1`), in the line's
text and in the process's logger metadata, and the body names the same ID.

With no listener `error_template` the body is plain text: `Internal Server Error`
and a `Request ID:` line, never the crash. A page comes only from an explicit
`error_template` (a `{Module, Function}`, any render target), handed the route's
bindings, `request_id`, and `error_info`: the crash (class, reason, stacktrace),
`handler`, `backend`, and `reload_url` when the listener serves a reload route.
Anything it renders reaches every visitor: showing the crash is the choice of
whoever names the template. `arizona_error_template` is the framework's crash
report, answering in the crashed route's render backend.

A template that crashes, or returns neither a template nor `{ContentType, Body}`,
is logged and answered with that same plain text.

A listener serving a `{reload, Path, _}` route (`arizona_route:build_opts/2`)
gets the reloader's features: the page renders with every value checked for
UTF-8, so a bad one is located at its template line, and a compile error the
reloader holds answers every page, through the same template.

A flush crash answers with no stashed cookie or header, since the flush that
would send them is what failed. A session a middleware wrote before the render
crashed is committed with the 500: only a middleware that succeeded wrote it.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([render/3]).
-export([reply/3]).
-export([format_error/2]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% Called by the server adapters, which live in their own packages.
-ignore_xref([reply/3]).
%% The step under `reply/3`, kept public for an adapter that frames its own reply.
-ignore_xref([render/3]).
-ignore_xref([format_error/2]).

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

%% The 500 served when no template renders one: the status line and request ID.
-define(TEXT_TYPE, ~"text/plain; charset=utf-8").

%% --------------------------------------------------------------------
%% Types exports
%% --------------------------------------------------------------------

-export_type([error_info/0]).
-export_type([result/0]).
-export_type([reply/0]).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

%% What an error template is handed under `error_info`. `backend` is the route's
%% render backend, `undefined` when its handler records none or several;
%% `reload_url` is present when the listener serves a reload route.
-nominal error_info() :: #{
    class := error | exit | throw,
    reason := term(),
    stacktrace := erlang:stacktrace(),
    handler := module(),
    backend := module() | undefined,
    reload_url => binary()
}.

-nominal result() ::
    {halt, arizona_req:request()}
    | {ok, arizona_req:resp_status(), ContentType :: binary(), iolist(), arizona_req:request()}
    | {error, 500, ContentType :: binary(), iodata(), arizona_req:request()}.

%% A page response as plain data: status, header lines in send order, body, and
%% the threaded request (its raw value is what the adapter hands back to its
%% server).
-nominal reply() ::
    {arizona_req:resp_status(), [{binary(), binary()}], iodata(), arizona_req:request()}.

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Runs the full render pipeline for `Handler` against an already-wrapped
`arizona_req:request()`.
""".
-spec render(Handler, ArzReq, Opts) -> result() when
    Handler :: module(),
    ArzReq :: arizona_req:request(),
    Opts :: arizona_live:route_opts().
render(Handler, ArzReq, Opts) ->
    %% The request's ID rides in the logger metadata of the process serving it, so
    %% every log line of the request carries it, a crash report this module does
    %% not write included. `update`, so the adapter's own keys stay.
    ok = logger:update_process_metadata(#{request_id => arizona_req:request_id(ArzReq)}),
    Bindings = maps:get(bindings, Opts, #{}),
    Middlewares = maps:get(middlewares, Opts, []),
    case middlewares(Middlewares, ArzReq, Bindings) of
        {halt, HaltReq} ->
            %% Leave the halt intact -- the transport decodes the stashed
            %% redirect (and any response headers/cookies) off the req.
            {halt, HaltReq};
        {cont, ArzReq1, Bindings1} ->
            %% Thread the req so the transport can flush response headers/cookies
            %% a middleware stashed before rendering.
            do_render(Handler, ArzReq1, Bindings1, Opts);
        {crashed, Class, Reason, Stacktrace} ->
            %% A middleware crash is a page crash to the user: the same 500.
            crashed(Class, Reason, Stacktrace, {Handler, Bindings, ArzReq}, Opts)
    end.

-doc """
`render/3` folded into the response a server adapter sends: a halt becomes its
`arizona_req:halt_reply/1` (empty body), a rendered page (or its error page)
gets `arizona_req:flush/1`'s lines then its `content-type`. Either way the
session is committed and the header lines are in send order, so the adapter
only adds its own framing (a `content-length`) and replies.

A request whose path has repeated slashes, or ends in a slash when the route was
declared without one or the reverse, is answered with a `308` to the form without
them, its query string kept, before any middleware runs. `Opts` must hold the
`trailing_slash` of `arizona_route:live/2`; a route ending in a `*name` declares no
ending, so there only repeated slashes redirect.
""".
-spec reply(Handler, ArzReq, Opts) -> reply() when
    Handler :: module(),
    ArzReq :: arizona_req:request(),
    Opts :: arizona_live:route_opts().
reply(Handler, ArzReq, Opts) ->
    case standard_location(ArzReq, Opts) of
        standard ->
            arizona_request_scope:page(fun() -> serve(Handler, ArzReq, Opts) end);
        {redirect, Location} ->
            %% Not reused unchecked: a browser that kept it would loop once the route is
            %% declared the other way.
            Fresh = arizona_req:put_resp_header(ArzReq, ~"cache-control", ~"no-cache"),
            halted(Handler, arizona_req:redirect(Fresh, 308, Location), Opts)
    end.

-doc """
Renders this module's errors. Picked up by `erl_error` via the `error_info`
annotation.
""".
-spec format_error(Reason, Stacktrace) -> ErrorInfo when
    Reason :: term(),
    Stacktrace :: [tuple()],
    ErrorInfo :: #{general := iolist()}.
format_error({error_template_bad_return, {Mod, Fun}, Value}, _Stacktrace) ->
    #{
        general => io_lib:format(
            "the error template ~ts:~ts/1 returned ~0tp. An error template returns a "
            "template built by a render target (`?html`, `?json`, ...), whose backend "
            "names the response's media type, or `{ContentType, Body}`: a binary media "
            "type of 1 to 256 printable ASCII bytes and an iodata body.",
            [Mod, Fun, Value]
        )
    }.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

%% Split as the router splits (`arizona_route_table`), escapes kept as sent, so the
%% target matches the same route.
standard_location(ArzReq, #{trailing_slash := Ending}) ->
    Path = arizona_req:path(ArzReq),
    case is_standard(Path, Ending) of
        true ->
            standard;
        false ->
            Segments = binary:split(Path, ~"/", [global, trim_all]),
            case is_read_as_sent(Path, Segments) of
                true ->
                    {redirect, with_qs(location(Path, Segments, Ending), arizona_req:qs(ArzReq))};
                false ->
                    standard
            end
    end.

is_standard(~"/", _Ending) -> true;
is_standard(<<>>, _Ending) -> true;
is_standard(Path, Ending) -> ends_as(Path, Ending) andalso binary:match(Path, ~"//") =:= nomatch.

ends_as(_Path, as_sent) -> true;
ends_as(Path, always) -> binary:last(Path) =:= $/;
ends_as(Path, never) -> binary:last(Path) =/= $/.

location(_Path, [], _Ending) ->
    ~"/";
location(Path, Segments, Ending) ->
    Slash =
        case Ending of
            always -> ~"/";
            never -> <<>>;
            as_sent -> [$/ || binary:last(Path) =:= $/]
        end,
    iolist_to_binary([[[$/, Segment] || Segment <- Segments], Slash]).

%% Whether a client given these segments as a location asks for them. It resolves a
%% dot segment, reads a backslash as a slash (`/\host` is another host), drops tabs and
%% newlines and ends the path at a `#`, so such a path, which no browser sends, is
%% served where it is.
is_read_as_sent(Path, Segments) ->
    not lists:any(fun is_dot_segment/1, Segments) andalso
        <<<<C>> || <<C>> <= Path, C =< 32 orelse C =:= $\\ orelse C =:= $#>> =:= <<>>.

%% Bytes, not characters: a path need not be UTF-8.
is_dot_segment(Segment) -> dots(Segment, 0).

dots(<<>>, Count) -> Count =< 2;
dots(<<$., Rest/binary>>, Count) -> dots(Rest, Count + 1);
dots(<<"%2", E, Rest/binary>>, Count) when E =:= $e; E =:= $E -> dots(Rest, Count + 1);
dots(_Segment, _Count) -> false.

with_qs(Location, <<>>) -> Location;
with_qs(Location, Qs) -> <<Location/binary, "?", Qs/binary>>.

serve(Handler, ArzReq, Opts) ->
    %% Both flushes commit the session, which can raise (a store failure, a
    %% session too large for its cookie): that is a page crash too.
    case render(Handler, ArzReq, Opts) of
        {halt, HaltReq} ->
            halted(Handler, HaltReq, Opts);
        {Outcome, Status, ContentType, Body, ArzReq1} when Outcome =:= ok; Outcome =:= error ->
            flushed(
                fun() ->
                    Lines = arizona_req:flush(ArzReq1),
                    {Status, Lines ++ [{~"content-type", ContentType}], Body, ArzReq1}
                end,
                {Handler, ArzReq1},
                Opts
            )
    end.

halted(Handler, HaltReq, Opts) ->
    flushed(
        fun() ->
            {Status, Headers} = arizona_req:halt_reply(HaltReq),
            {Status, Headers, <<>>, HaltReq}
        end,
        {Handler, HaltReq},
        Opts
    ).

%% Whether the listener serves a `{reload, Path, _}` route:
%% `arizona_route:build_opts/2` baked its path into the route's opts, so it is
%% decided per listener, and a listener with none on a node that runs the
%% reloader gets none of its features.
reloader(#{reload_url := _}) -> true;
reloader(#{}) -> false.

do_render(H, ArzReq, Bindings, Opts) ->
    %% A compile error the reloader holds is node-wide, so only a listener serving
    %% a reload route answers it; another renders the page as it is loaded.
    case compile_errors(Opts) of
        undefined ->
            try
                RenderOpts = #{
                    bindings => Bindings,
                    layouts => maps:get(layouts, Opts, []),
                    on_mount => maps:get(on_mount, Opts, [])
                },
                {Backend, Page} = render_view(H, RenderOpts, Opts),
                %% A view or middleware may stash a non-200 status (e.g. 401)
                %% while still rendering a body; default to 200.
                OkStatus =
                    case arizona_req:resp_status(ArzReq) of
                        undefined -> 200;
                        Status -> Status
                    end,
                {ok, OkStatus, Backend:content_type(), Page, session_no_store(ArzReq)}
            catch
                Class:Reason:Stacktrace ->
                    crashed(Class, Reason, Stacktrace, {H, Bindings, ArzReq}, Opts)
            end;
        Errors ->
            crashed(error, {compile_error, Errors}, [], {H, Bindings, ArzReq}, Opts)
    end.

%% On the request, so an adapter framing its own reply from render/3 sends it too.
session_no_store(ArzReq) ->
    case arizona_req:has_used_session(ArzReq) andalso not has_cache_rule(ArzReq) of
        true -> arizona_req:put_resp_header(ArzReq, ~"cache-control", ~"no-store");
        false -> ArzReq
    end.

has_cache_rule(ArzReq) ->
    lists:any(
        fun(Header) -> arizona_req:is_header(Header, ~"cache-control") end,
        arizona_req:resp_headers(ArzReq)
    ).

compile_errors(Opts) ->
    case reloader(Opts) andalso arizona_reloader:get_error() of
        #{errors := Errors} -> Errors;
        _NoneOrNoReloader -> undefined
    end.

%% arizona catches the crash here, before the adapter's own crash logger would
%% ever see it, so without this the exception is swallowed and the operator gets
%% no record of the 500. The ID is in the line's text too, since a default
%% `logger_formatter` prints no metadata, and the event says so
%% (`request_id_in_text`) so `arizona_log_formatter` prints it once. The 500 is
%% never cached: a cache would keep serving the crash after the fix, under an ID
%% no log line is about. Its `cache-control` replaces one a middleware stashed for
%% the page that never rendered, and rides on the request, so an adapter framing
%% its own reply from render/3 sends it too.
crashed(Class, Reason, Stacktrace, {Handler, Bindings, ArzReq}, Opts) ->
    ok = log_crash(ArzReq, Class, Reason, Stacktrace),
    {ErrorType, ErrorBody} = error_body(
        Class, Reason, Stacktrace, {Handler, Bindings, ArzReq}, Opts
    ),
    NoStore = arizona_req:put_resp_header(
        arizona_req:delete_resp_header(ArzReq, ~"cache-control"), ~"cache-control", ~"no-store"
    ),
    {error, 500, ErrorType, ErrorBody, NoStore}.

middlewares(Middlewares, ArzReq, Bindings) ->
    try
        arizona_middleware:apply_middlewares(Middlewares, ArzReq, Bindings)
    catch
        Class:Reason:Stacktrace -> {crashed, Class, Reason, Stacktrace}
    end.

%% A flush that raised cannot be retried, so this 500 carries no cookie or
%% header the request stashed: only its own.
flushed(Reply, {Handler, ArzReq}, Opts) ->
    try
        Reply()
    catch
        Class:Reason:Stacktrace ->
            Bindings = maps:get(bindings, Opts, #{}),
            {error, 500, ErrorType, ErrorBody, _NoStore} =
                crashed(Class, Reason, Stacktrace, {Handler, Bindings, ArzReq}, Opts),
            {500,
                [
                    {~"cache-control", ~"no-store"},
                    {~"content-type", ErrorType},
                    {~"x-request-id", arizona_req:request_id(ArzReq)}
                ],
                ErrorBody, ArzReq}
    end.

log_crash(ArzReq, Class, Reason0, Stacktrace0) ->
    {Reason, Stacktrace} = arizona_error:loggable(Reason0, Stacktrace0),
    logger:error(
        "request_id=~ts ~s: ~p~n~p",
        [arizona_req:request_id(ArzReq), Class, Reason, Stacktrace],
        #{request_id_in_text => true}
    ).

%% The page carries the `az-*` names proven for it (`arizona_event_attrs:embed/2`):
%% the socket's connect frame delivers them a round trip after the open, and a
%% click or an HTTP-form submit in between runs only under a proven name.
%%
%% The page is served as UTF-8, and a binary value is emitted as the bytes it
%% holds -- checking each one was measured too costly for every render. On a
%% listener serving a reload route the page renders with every value checked
%% instead (arizona_utf8:render_view/2, same output, one mount), so a bad one is
%% raised at its template line into the catch above and reaches the error template.
render_view(H, #{layouts := Layouts} = RenderOpts, Opts) ->
    Roots = [H | [Mod || {Mod, _Fun} <:- Layouts]],
    arizona_event_attrs:embed(Roots, fun() ->
        case reloader(Opts) of
            false -> arizona_render:render_view(H, RenderOpts);
            true -> arizona_utf8:render_view(H, RenderOpts)
        end
    end).

%% With no listener `error_template` there is no page: plain text naming the ID.
%% A template is handed the route's bindings, `request_id` and the whole crash:
%% what it shows is the choice of whoever named it. One that crashes, or returns
%% neither a template nor a valid `{ContentType, Body}`, is logged and answered
%% with the same plain text, never the crash.
error_body(Class, Reason, Stacktrace, {Handler, Bindings, ArzReq}, Opts) ->
    Id = arizona_req:request_id(ArzReq),
    case Opts of
        #{error_template := Template} ->
            ErrorInfo = error_info(Class, Reason, Stacktrace, Handler, Opts),
            try
                answer(Template, Bindings#{request_id => Id, error_info => ErrorInfo})
            catch
                TemplateClass:TemplateReason:TemplateStacktrace ->
                    ok = log_template_crash(
                        Id, Template, TemplateClass, TemplateReason, TemplateStacktrace
                    ),
                    {?TEXT_TYPE, arizona_error:error_text(Id)}
            end;
        #{} ->
            {?TEXT_TYPE, arizona_error:error_text(Id)}
    end.

error_info(Class, Reason, Stacktrace, Handler, Opts) ->
    ErrorInfo = #{
        class => Class,
        reason => Reason,
        stacktrace => Stacktrace,
        handler => Handler,
        backend => backend(Handler)
    },
    case Opts of
        #{reload_url := ReloadUrl} -> ErrorInfo#{reload_url => ReloadUrl};
        #{} -> ErrorInfo
    end.

%% The render backend the parse transform recorded on the handler
%% (`-arizona_targets`), read now because the crash may precede any template. A
%% handler that is not loaded (its first compile failed, an embedded node that
%% never loaded it) or records none or several answers `undefined`.
backend(Handler) ->
    try
        {module, Handler} = code:ensure_loaded(Handler),
        proplists:append_values(arizona_targets, Handler:module_info(attributes))
    of
        [Backend] -> Backend;
        _NoneOrSeveral -> undefined
    catch
        _:_ -> undefined
    end.

answer({Mod, Fun} = Template, Bindings) ->
    case Mod:Fun(Bindings) of
        #{backend := Backend} = Tmpl ->
            {Backend:content_type(), arizona_render:render_to_iolist(Tmpl)};
        {ContentType, Body} = Pair ->
            case is_content_type(ContentType) andalso is_iodata(Body) of
                true -> Pair;
                false -> bad_return(Template, Pair)
            end;
        Other ->
            bad_return(Template, Other)
    end.

%% It becomes a response header as is: printable ASCII only, so no CR/LF can end
%% the header early.
is_content_type(ContentType) when
    is_binary(ContentType), byte_size(ContentType) >= 1, byte_size(ContentType) =< 256
->
    lists:all(fun(Byte) -> Byte >= 16#20 andalso Byte =< 16#7E end, binary_to_list(ContentType));
is_content_type(_ContentType) ->
    false.

is_iodata(Body) ->
    try iolist_size(Body) of
        _Size -> true
    catch
        error:badarg -> false
    end.

bad_return(Template, Value) ->
    erlang:error({error_template_bad_return, Template, Value}, none, [
        {error_info, #{module => ?MODULE}}
    ]).

log_template_crash(Id, {Mod, Fun}, Class, Reason0, Stacktrace0) ->
    {Reason, Stacktrace} = arizona_error:loggable(Reason0, Stacktrace0),
    logger:error(
        "request_id=~ts the error template ~ts:~ts/1 crashed; serving plain text~n~ts",
        [Id, Mod, Fun, erl_error:format_exception(Class, Reason, Stacktrace)],
        #{request_id_in_text => true}
    ).
