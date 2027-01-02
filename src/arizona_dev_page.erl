-module(arizona_dev_page).
-moduledoc """
Asks a page of this node by its path for the dev MCP's `render_route` tool, and tells what
became of the request: the route that took it, each middleware step and whether it went on,
the answer, and a crash with its stack.

## How

No HTTP request is made. The path is matched by the rules every adapter routes by
(`arizona_route_table`), a request is built as `arizona_test:request/1` builds one, and
`arizona_http:reply/3` answers it, as it does for a server. So the page is the real one and
what it does is done: its middlewares and `mount/1` run, and a session it starts in a store
stays there. The one it is given is taken out again. What the server adds is missing:
response transforms such as `cors/1` or `security_headers/1`, and routes of a shape only the
adapter knows. And there is no server's request for a page that asks for one
(`arizona_req:raw/1`).

It is to be called in a process of its own, as the page's code runs in it.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([get/2]).
-export([ask/2]).
-export([paths/1]).
-export([step_name/1]).
-export([crash/1]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% Reached as data: the `error_template` of the pages asked here.
-ignore_xref([crash/1]).

%% --------------------------------------------------------------------
%% Types exports
%% --------------------------------------------------------------------

-export_type([asked/0]).
-export_type([answer/0]).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

-nominal asked() :: #{
    %% With its query string.
    path := binary(),
    session => #{binary() => term()},
    headers => #{binary() => binary()},
    cookies => #{binary() => binary()},
    scheme => arizona_req:scheme()
}.

-nominal answer() :: #{
    listener := atom(),
    %% The route's own path, and what it renders with.
    route := binary(),
    handler := module(),
    on_mount := arizona_live:on_mount(),
    %% In the order they ran.
    steps := [{Step :: term(), went_on | halted | crashed | bad_return}],
    %% What the page is mounted with: what the last step made of the route's.
    bindings := map(),
    status := arizona_req:resp_status(),
    headers := [{binary(), binary()}],
    body := iodata()
}.

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

-define(MAX_BODY, 20_000).
-define(STEPS, '$arizona_dev_page_steps').

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Asks the first of `Listeners` that has a page for the path. The text tells the request's
way, and its answer.
""".
-spec get(Asked, Listeners) -> {ok, binary()} | {error, binary()} when
    Asked :: asked(),
    Listeners :: [{Name :: atom(), Routes :: [term()]}].
get(Asked, Listeners) ->
    maybe
        {ok, Answer} ?= ask(Asked, Listeners),
        {ok, text(told(Asked, Answer))}
    end.

-doc "As `get/2`, for a caller that tells it in its own way.".
-spec ask(Asked, Listeners) -> {ok, answer()} | {error, binary()} when
    Asked :: asked(),
    Listeners :: [{Name :: atom(), Routes :: [term()]}].
ask(#{path := Target} = Asked, Listeners) ->
    case binary:split(Target, ~"#") of
        [_, _Fragment] ->
            {error, text([~"leave out the part from # on, which a browser never sends: ", Target])};
        [_] ->
            ask(Asked, Target, Listeners)
    end.

-doc "The paths of the pages among `Routes`, as declared.".
-spec paths(Routes :: [term()]) -> [binary()].
paths(Routes) ->
    [arizona_route:path(Route) || Route <- Routes, core_kind(Route) =:= live].

-doc "The crash itself, in place of the listener's error page.".
-spec crash(#{error_info := arizona_http:error_info(), _ => _}) -> {binary(), binary()}.
crash(#{error_info := #{class := Class, reason := Reason, stacktrace := Stacktrace}}) ->
    {~"text/plain; charset=utf-8", arizona_error:format_text(Class, Reason, Stacktrace)}.

%% --------------------------------------------------------------------
%% Internal functions -- routing
%% --------------------------------------------------------------------

ask(Asked, Target, Listeners) ->
    {Path, Qs} =
        case binary:split(Target, ~"?") of
            [P, Q] -> {P, Q};
            [P] -> {P, <<>>}
        end,
    case find(Path, Listeners, []) of
        {ok, Name, Entry, Captured} ->
            answer(Asked, {Path, Qs, Captured}, Name, Entry);
        {none, Others} ->
            {error, text([~"no page at ", Path, ~": ", Others])}
    end.

find(_Path, [], []) ->
    {none, ~"no route matches. list_routes lists them."};
find(_Path, [], Others) ->
    {none, lists:join(~" ", lists:reverse(Others))};
find(Path, [{Name, Routes} | Rest], Others) ->
    case arizona_route_table:match(~"GET", Path, table(Routes)) of
        {ok, #{kind := live} = Entry, Captured} ->
            {ok, Name, Entry, Captured};
        {ok, #{kind := Kind, route := Route}, _Captured} ->
            Other = f("~tp answers it with the ~tp route ~ts; ask that one over HTTP.", [
                Name, Kind, arizona_route:path(Route)
            ]),
            find(Path, Rest, [Other | Others]);
        {method_not_allowed, Allow} ->
            Other = f("~tp has a route for ~ts only.", [Name, lists:join(~", ", Allow)]),
            find(Path, Rest, [Other | Others]);
        not_found ->
            find(Path, Rest, Others)
    end.

%% Each route on its own, as the server has checked them together. The crash is told as
%% text, whatever page the listener shows for one.
table(Routes) ->
    Reload = #{reload_url => Path || {reload, Path, _Opts} <- Routes},
    BuildOpts = Reload#{error_template => {?MODULE, crash}},
    [
        Entry
     || Route <- Routes,
        core_kind(Route) =/= none,
        Entry <- arizona_route_table:compile([Route], BuildOpts, ?MODULE)
    ].

%% `none` for a route of a shape only the adapter knows.
core_kind(Route) ->
    try
        arizona_route:kind(Route)
    catch
        error:_ -> none
    end.

%% --------------------------------------------------------------------
%% Internal functions -- request
%% --------------------------------------------------------------------

answer(Asked, {Path, Qs, Captured}, Name, #{route := Route, target := Live}) ->
    try
        arizona_test:request(
            maps:merge(#{path => Path, qs => Qs, bindings => Captured}, given(Asked))
        )
    of
        Request ->
            ok = drop_session_after(Request),
            Answer = reply(Request, Live),
            {ok, Answer#{listener => Name, route => arizona_route:path(Route)}}
    catch
        Class:Reason:Stacktrace ->
            {error, arizona_error:format_reason(Class, Reason, Stacktrace)}
    end.

given(Asked) ->
    Given = maps:with([session, headers, scheme], Asked),
    case Asked of
        #{cookies := Cookies} -> Given#{cookies => maps:to_list(Cookies)};
        #{} -> Given
    end.

reply(Request, #{handler := Handler, middlewares := Steps, bindings := Bindings0} = Live) ->
    _ = erlang:put(?STEPS, {[], Bindings0}),
    Watched = Live#{middlewares := [watched(Step) || Step <- Steps]},
    {Status, Headers, Body, _Request} =
        arizona_http:reply(Handler, Request, maps:remove(handler, Watched)),
    {Ran, Bindings} = erlang:get(?STEPS),
    #{
        handler => Handler,
        on_mount => maps:get(on_mount, Live),
        steps => lists:reverse(Ran),
        bindings => Bindings,
        status => Status,
        headers => Headers,
        body => Body
    }.

%% A step, noting how it ended. One that crashes leaves the note it began with.
watched(Step) ->
    fun(Request, Bindings) ->
        {Before, _} = erlang:get(?STEPS),
        _ = erlang:put(?STEPS, {[{Step, crashed} | Before], Bindings}),
        Result = step(Step, Request, Bindings),
        {Outcome, After} = outcome(Result, Bindings),
        _ = erlang:put(?STEPS, {[{Step, Outcome} | Before], After}),
        Result
    end.

step({Module, Function}, Request, Bindings) -> Module:Function(Request, Bindings);
step(Fun, Request, Bindings) -> Fun(Request, Bindings).

outcome({cont, _Request, Bindings}, _Before) -> {went_on, Bindings};
outcome({halt, _Request}, Before) -> {halted, Before};
outcome(_Bad, Before) -> {bad_return, Before}.

%% With a session store the one given to the request was put there for it, and would stay a
%% valid login. It is taken out by another process, as this one may be stopped.
drop_session_after(Request) ->
    Store = arizona_config:get_env(session_store, undefined),
    case arizona_req:stored_session_id(Request) of
        undefined ->
            ok;
        Id ->
            Page = self(),
            _ = spawn(fun() ->
                Ref = erlang:monitor(process, Page),
                receive
                    {'DOWN', Ref, process, Page, _} -> Store:delete(Id)
                after infinity -> ok
                end
            end),
            ok
    end.

%% --------------------------------------------------------------------
%% Internal functions -- text
%% --------------------------------------------------------------------

told(#{path := Path}, #{listener := Name, route := Route, handler := Handler} = Answer) ->
    #{steps := Steps, status := Status, headers := Headers, body := Body} = Answer,
    [
        f("GET ~ts~nroute: live ~ts -> ~tp, on ~tp~n", [Path, Route, Handler, Name]),
        steps(Steps),
        head(Status, Headers),
        body(Body)
    ].

steps([]) ->
    ~"steps: none ran\n";
steps(Steps) ->
    [
        ~"steps:\n"
        | [
            [~"  ", step_name(Step), ~"  ", outcome_text(Outcome), $\n]
         || {Step, Outcome} <:- Steps
        ]
    ].

outcome_text(went_on) -> ~"went on";
outcome_text(halted) -> ~"halted: the page was not rendered";
outcome_text(crashed) -> ~"crashed";
outcome_text(bad_return) -> ~"returned neither cont nor halt".

-doc false.
-spec step_name(Step :: term()) -> unicode:chardata().
step_name({Module, Function}) ->
    f("~tp:~tp", [Module, Function]);
step_name(Fun) when is_function(Fun) ->
    {module, Module} = erlang:fun_info(Fun, module),
    {name, Name} = erlang:fun_info(Fun, name),
    f("~tp:~tp", [Module, Name]);
step_name(NoStep) ->
    f("~0tP", [NoStep, 20]).

head(Status, Headers) ->
    [
        f("answer: ~b~n", [Status])
        | [
            [~"  ", Name, ~": ", arizona_dev_tracer:name(Value), $\n]
         || {Name, Value} <:- Headers, Name =/= ~"x-request-id"
        ]
    ].

%% Cut as a binary: as a list of characters a large page would take many times its size.
body(Body0) ->
    Body = iolist_to_binary(Body0),
    case unicode:characters_to_binary(Body) of
        <<>> ->
            ~"body: empty\n";
        Body when byte_size(Body) > ?MAX_BODY ->
            Start = whole(binary:part(Body, 0, ?MAX_BODY)),
            [~"body:\n", Start, f("~n(~b more bytes)~n", [byte_size(Body) - byte_size(Start)])];
        Body ->
            [~"body:\n", Body, $\n];
        _NotText ->
            f("body: ~b bytes that are not UTF-8~n", [byte_size(Body)])
    end.

%% Without a character that the cut went through.
whole(Part) ->
    case unicode:characters_to_binary(Part) of
        {incomplete, Whole, _Rest} -> Whole;
        Part -> Part
    end.

f(Format, Args) ->
    io_lib:format(Format, Args).

text(Chardata) ->
    <<Text/binary>> = unicode:characters_to_binary(Chardata),
    Text.
