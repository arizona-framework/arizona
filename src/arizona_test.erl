-module(arizona_test).
-moduledoc """
What an app needs to test itself, with no server and no browser.

`request/0,1` builds a request, for testing whatever takes one: a middleware, such
as a login check, or a controller action. A test names only what it is about; the
rest has a default, and stays valid when a later Arizona needs more of a request.

```erlang
visitor_is_sent_to_login(Config) when is_list(Config) ->
    Req = arizona_test:request(#{path => ~"/account"}),
    {halt, Halted} = my_auth:check_session(Req, #{session => #{}}),
    ?assertEqual({302, ~"/login"}, arizona_req:halted_redirect(Halted)).

user_gets_in(Config) when is_list(Config) ->
    Req0 = arizona_test:request(#{path => ~"/account", session => #{user_id => 42}}),
    Steps = [{arizona_middleware, fetch_session}, {my_auth, check_session}],
    ?assertMatch(
        {cont, _Req, #{user := #{id := 42}}},
        arizona_middleware:apply_middlewares(Steps, Req0, #{})
    ).
```

The second test runs the steps as the route lists them, so it also covers their order.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([request/0]).
-export([request/1]).
-export([format_error/2]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% Called by the tests of an app.
-ignore_xref([request/0]).
-ignore_xref([request/1]).
-ignore_xref([format_error/2]).

%% --------------------------------------------------------------------
%% Types exports
%% --------------------------------------------------------------------

-export_type([request_fields/0]).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

-nominal request_fields() :: #{
    %% `~"GET"` unless given.
    method => arizona_req:method(),
    %% Without the query string, `~"/"` unless given.
    path => arizona_req:path(),
    %% Without its `?`, empty unless given. `arizona_req:params/1` parses it.
    qs => arizona_req:qs(),
    %% What the route's path captures (`:id`, `*rest`), under binary keys.
    bindings => arizona_req:bindings(),
    %% Names in any case; read back in lowercase, as from a server. `host` is
    %% `~"localhost"` unless given. Cookies go in `cookies`, which makes the header.
    headers => arizona_req:headers(),
    cookies => arizona_req:cookies(),
    %% `{error, Reason}` is what reading it then answers, such as `{error, too_large}`.
    body => iodata() | {error, arizona_req:body_error()},
    %% The session the visitor comes with, as the app wrote it.
    %% With a session store, `{error, Reason}` is a store that cannot be read.
    session => #{atom() | binary() => term()} | {error, term()},
    %% The flash the previous response left, as the app wrote it.
    flash => #{atom() | binary() => term()},
    %% The connection's own, `http` unless given.
    scheme => arizona_req:scheme(),
    %% The client's address, `{{127, 0, 0, 1}, 50000}` unless given.
    peer => {inet:ip_address(), inet:port_number()},
    %% `~"test"` unless given.
    request_id => binary()
}.

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

-define(DEFAULTS, #{
    method => ~"GET",
    path => ~"/",
    qs => <<>>,
    bindings => #{},
    headers => #{},
    cookies => [],
    body => <<>>,
    scheme => http,
    peer => {{127, 0, 0, 1}, 50000},
    request_id => ~"test"
}).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc "A `GET` of `/` from a visitor with no session. See `request/1`.".
-spec request() -> arizona_req:request().
request() ->
    request(#{}).

-doc """
A request holding `Fields`, with defaults for the rest (`t:request_fields/0`).

`session` and `flash` are what the app stored earlier, and neither needs a
`secret_key` or a cookie to be read; writing one (`arizona_req:put_session/3`) needs
the key as in the app. No cookie is made of them: `arizona_req:cookies/1` and the
`cookie` header hold only `cookies`, and a given `session` or `flash` wins over its
cookie there. An empty one is none. As in the app:

- the request shows them only once it read them, through `{arizona_middleware,
  fetch_session}` or `fetch_flash`; one with no `session` or `flash` reads its cookies
- keys are binaries, and a flash and a session in the cookie store (the default) went
  through JSON, so an atom value other than `true`, `false` and `null` is a binary
- with a `session_store` configured the session is really put into that store, which must
  be running, under an ID of its own (`arizona_req:session_id/1`), so a write, a logout
  and a revocation reach it. Give what the app writes at a login, in case its store
  returns something else than it takes

`arizona_req:raw/1` is no server's request here. Code that hands it to a function of the
server (`roadrunner_req`, `cowboy_req`) needs a request the adapter's own `new/1` built.

Raises `{unknown_request_fields, Names}` for a field it does not know, so a
misspelled one cannot pass for its default, and `{bad_request_field, Name, Value}`
for a value no server would hand over. A `request_id` is checked as every request's
(`{bad_request_id, Value}`, see `arizona_req:new/3`).
""".
-spec request(Fields) -> arizona_req:request() when
    Fields :: request_fields().
request(Given) when is_map(Given) ->
    case maps:keys(Given) -- field_names() of
        [] -> build(maps:merge(?DEFAULTS, Given));
        Unknown -> raise({unknown_request_fields, lists:sort(Unknown)})
    end.

-doc """
Formats `arizona_test` runtime errors into a human-readable message. Picked up by
`erl_error:format_exception/3` via the `error_info` annotation attached at the raise site.
""".
-spec format_error(Reason, Stacktrace) -> ErrorInfo when
    Reason :: term(),
    Stacktrace :: [tuple()],
    ErrorInfo :: #{general := iolist()}.
format_error({unknown_request_fields, Names}, _ST) ->
    #{
        general => io_lib:format(
            "a test request has no ~ts. Its fields are ~ts.",
            [names(Names, ~" or "), names(field_names(), ~", ")]
        )
    };
format_error({bad_request_field, Name, Value}, _ST) ->
    #{general => io_lib:format("`~ts` is ~ts, not ~0tp", [Name, expected(Name), Value])}.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

%% `session` and `flash` have no default: a request without one reads its cookies.
field_names() ->
    lists:sort([session, flash | maps:keys(?DEFAULTS)]).

build(#{headers := Headers, body := Body} = Fields0) ->
    ok = maps:foreach(fun check/2, Fields0),
    Fields = Fields0#{
        headers := maps:merge(
            #{~"host" => ~"localhost"},
            #{
                arizona_ascii:lowercase(Name) => iolist_to_binary(Value)
             || Name := Value <- Headers
            }
        ),
        body := body(Body)
    },
    Opts = maps:with([method, path, qs, request_id], Fields),
    Req = arizona_req:new(arizona_test_adapter, Fields, Opts),
    arizona_req:with_stored(Req, maps:merge(session(Fields), flash(Fields))).

body({error, _Reason} = Error) -> Error;
body(Body) -> iolist_to_binary(Body).

%% With a session store the cookie holds the ID alone, and so does the request. An empty
%% session or flash is none: the app never stores one.
session(#{session := Session0}) when map_size(Session0) > 0 ->
    Session = written(Session0),
    case arizona_config:get_env(session_store, undefined) of
        undefined ->
            #{session => through_json(Session)};
        Store ->
            Id = arizona_session:new_id(),
            ok = Store:put(Id, Session, arizona_session:max_age()),
            #{session_id => Id}
    end;
session(#{session := {error, _Reason} = Error}) ->
    #{session_id => arizona_session:new_id(), session_error => Error};
session(_Fields) ->
    #{}.

flash(#{flash := Flash}) when map_size(Flash) > 0 ->
    #{flash => through_json(written(Flash))};
flash(_Fields) ->
    #{}.

%% Under the keys `put_session/3` and `put_flash/3` write.
written(Map) ->
    #{arizona_session:key(Key) => Value || Key := Value <- Map}.

through_json(Map) ->
    json:decode(iolist_to_binary(json:encode(Map))).

check(Name, Value) ->
    case is_valid(Name, Value) of
        true -> ok;
        false -> raise({bad_request_field, Name, Value})
    end.

is_valid(method, Method) -> is_method(Method);
is_valid(path, Path) -> is_path(Path);
is_valid(qs, Qs) -> is_qs(Qs);
is_valid(bindings, Bindings) -> is_map_of(Bindings, fun is_binary/1, fun is_capture/1);
is_valid(headers, Headers) -> are_headers(Headers);
is_valid(cookies, Cookies) -> is_list_of(Cookies, fun is_cookie/1);
is_valid(body, Body) -> is_body(Body);
is_valid(session, Session) -> is_session(Session);
is_valid(flash, Flash) -> are_stored_keys(Flash) andalso is_json(Flash);
is_valid(scheme, Scheme) -> Scheme =:= http orelse Scheme =:= https;
is_valid(peer, Peer) -> is_peer(Peer);
%% Checked by `arizona_req:new/3`, which every request goes through.
is_valid(request_id, _Id) -> true.

%% What a request line can hold: no space, control character or, in a method,
%% lowercase letter.
is_method(Method) when is_binary(Method), Method =/= <<>> ->
    [] =:= [C || <<C>> <= Method, C =< $\s orelse C >= 127 orelse (C >= $a andalso C =< $z)];
is_method(_Method) ->
    false.

is_path(<<"/", _/binary>> = Path) ->
    [] =:= [C || <<C>> <= Path, C =< $\s orelse C =:= 127 orelse C =:= $? orelse C =:= $#];
is_path(_Path) ->
    false.

is_qs(<<"?", _/binary>>) ->
    false;
is_qs(Qs) when is_binary(Qs) ->
    [] =:= [C || <<C>> <= Qs, C =< $\s orelse C =:= 127 orelse C =:= $#];
is_qs(_Qs) ->
    false.

%% A name twice, in another case, would lose one value; a server joins the two.
are_headers(Headers) ->
    is_map_of(Headers, fun is_header_name/1, fun is_header_value/1) andalso
        map_size(#{arizona_ascii:lowercase(Name) => true || Name := _ <- Headers}) =:=
            map_size(Headers).

is_body({error, Reason}) ->
    lists:member(Reason, [too_large, trailers_too_large, timeout, invalid]);
is_body(Body) ->
    is_iodata(Body).

%% A store keeps any term, the cookie what JSON holds. Only a store can fail to be read.
is_session(Session) ->
    case {arizona_config:get_env(session_store, undefined), Session} of
        {undefined, _} -> are_stored_keys(Session) andalso is_json(Session);
        {_Store, {error, _Reason}} -> true;
        {_Store, _} -> are_stored_keys(Session)
    end.

is_peer({Ip, Port}) ->
    inet:is_ip_address(Ip) andalso is_integer(Port) andalso Port >= 0 andalso Port =< 65535;
is_peer(_Peer) ->
    false.

is_map_of(Map, IsKey, IsValue) ->
    is_map(Map) andalso lists:all(IsKey, maps:keys(Map)) andalso
        lists:all(IsValue, maps:values(Map)).

%% Not `lists:all/2`, which raises on an improper list.
is_list_of([Item | Rest], IsItem) -> IsItem(Item) andalso is_list_of(Rest, IsItem);
is_list_of([], _IsItem) -> true;
is_list_of(_Other, _IsItem) -> false.

%% `:name` captures one segment, `*name` a list of them.
is_capture(Value) ->
    is_binary(Value) orelse is_list_of(Value, fun is_binary/1).

is_header_name(Name0) when is_binary(Name0) ->
    Name = arizona_ascii:lowercase(Name0),
    Name =/= <<>> andalso Name =/= ~"cookie" andalso
        [] =:= [C || <<C>> <= Name, C =< $\s orelse C >= 127 orelse C =:= $:];
is_header_name(_Name) ->
    false.

is_header_value(Value) ->
    is_iodata(Value) andalso
        is_line(binary:replace(iolist_to_binary(Value), ~"\t", ~" ", [global])).

%% What a client can send as `Name=Value` between two `;`.
is_cookie({Name, Value}) when is_binary(Name), Name =/= <<>>, is_binary(Value) ->
    is_cookie_text(Name) andalso is_cookie_text(Value) andalso
        binary:match(Name, ~"=") =:= nomatch;
is_cookie(_Cookie) ->
    false.

is_cookie_text(Text) ->
    is_line(Text) andalso binary:match(Text, ~";") =:= nomatch andalso
        arizona_ascii:trim(Text) =:= Text.

%% One line of a request, with no control character.
is_line(Text) ->
    [] =:= [C || <<C>> <= Text, C < $\s orelse C =:= 127].

are_stored_keys(Map) when is_map(Map) ->
    Keys = maps:keys(Map),
    lists:all(fun(Key) -> is_atom(Key) orelse is_binary(Key) end, Keys) andalso
        length(lists:usort([arizona_session:key(Key) || Key <- Keys])) =:= length(Keys);
are_stored_keys(_Other) ->
    false.

is_json(Map) ->
    try json:encode(Map) of
        _ -> true
    catch
        error:_ -> false
    end.

is_iodata(Value) ->
    try iolist_size(Value) of
        _ -> true
    catch
        error:badarg -> false
    end.

expected(method) ->
    "an uppercase binary such as ~\"POST\"";
expected(path) ->
    "a binary that starts with `/`, as a client sends it: no query string (`qs` takes it), "
    "a space as `%20`";
expected(qs) ->
    "the query string as a client sends it: a binary without its `?`, a space as `%20` or `+`";
expected(bindings) ->
    "a map such as #{~\"id\" => ~\"42\"}: binary keys, each value a binary, or a list of "
    "binaries for a `*rest`";
expected(headers) ->
    "a map of binary names to iodata of one line, each name once and in no other case "
    "besides; `cookies` takes the cookies";
expected(cookies) ->
    "a list of {Name, Value} binaries, one pair a cookie: no `;`, no space around them, and no "
    "`=` in a name";
expected(body) ->
    "iodata, or {error, Reason} with a reason of `t:arizona_req:body_error/0`";
expected(flash) ->
    "a map as the app writes it: atom or binary keys, none twice, and values JSON can hold";
expected(session) ->
    "a map as the app writes it: atom or binary keys, none twice, and values JSON can hold "
    "(with a session store, any values, or {error, Reason} for one that cannot be read)";
expected(scheme) ->
    "`http` or `https`";
expected(peer) ->
    "the client's {IpAddress, Port}".

names(Names, Separator) ->
    lists:join(Separator, [io_lib:format("`~0tp`", [Name]) || Name <- Names]).

raise(Reason) ->
    erlang:error(Reason, none, [{error_info, #{module => ?MODULE}}]).
