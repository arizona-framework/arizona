-module(arizona_crash).
-moduledoc """
What a server adapter may let its server log of a crash in a request.

The server answers a crash of the app's code and logs it, with the reason and the stack trace.
Both can hold the request, and with it the visitor's cookies, their headers and what they typed.
So an adapter catches the crash, asks `loggable/4`, and raises again what that gives, with the
same class. `docs/adapters.md` shows how.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([loggable/4]).

%% The adapters call it.
-ignore_xref([loggable/4]).

%% `limit_list/3` and `limit_map/4` take the same steps through different containers.
-elvis([{elvis_style, dont_repeat_yourself, disable}]).

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

-define(HIDDEN, redacted).
%% What a log line holds at most of a term.
-define(MAX_DEPTH, 20).
-define(IS_VALUE_KIND(Kind),
    (Kind =:= badmatch orelse Kind =:= case_clause orelse Kind =:= try_clause orelse
        Kind =:= else_clause orelse Kind =:= badmap orelse Kind =:= badrecord orelse
        Kind =:= bad_generator orelse Kind =:= bad_generators orelse
        Kind =:= bad_filter orelse Kind =:= nocatch)
).
%% The longest name of a header or a cookie that is looked at.
-define(MAX_NAME, 32).
-define(MAX_ITEMS, 1000).
-define(MAX_INTEGER, (1 bsl 1024)).
%% What `erl_error` makes its explanation from.
-define(ERROR_INFO, [module, function]).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
The reason and the stack trace of a crash as they may be logged.

Taken out are requests, with what was read from them beside, cookies and authorization headers,
the arguments of calls, the values in what Arizona raises, and those that Erlang and Elixir put
into an error by themselves, as in `{badmatch, Value}`. What the app raises stays otherwise, as it
says what went wrong. Both are cut to a depth of 20 and 1000 elements, what is thrown only when it
is too deep to print.

With `server_hides => true` the values of Erlang's own errors stay, for a server that hides them in
its log itself and gives its events the whole.

It hides whatever `arizona_error:shows_values/0` says: ask that first.
""".
-spec loggable(Class, Reason, Stacktrace, Opts) -> {term(), erlang:stacktrace()} when
    Class :: error | exit | throw,
    Reason :: term(),
    Stacktrace :: erlang:stacktrace(),
    Opts :: #{server_hides => boolean()}.
loggable(Class, Reason, Stacktrace, Opts) ->
    %% An app may raise anything, and a crash here would show what it was given.
    try
        Loggable = reason(Reason, Stacktrace, maps:get(server_hides, Opts, false)),
        {cut(Class, Loggable), stack(Reason, Stacktrace)}
    catch
        _:_ -> {shape(Reason), []}
    end.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

%% What is thrown is the app's own word, so it is cut only when it is too deep to print.
cut(throw, Thrown) ->
    case is_deeper(Thrown, ?MAX_DEPTH) of
        true -> limit(Thrown);
        false -> Thrown
    end;
cut(_Class, Reason) ->
    limit(Reason).

without_args([Frame | Rest]) ->
    [frame(Frame) | without_args(Rest)];
without_args(_End) ->
    [].

is_deeper([_ | _], 0) ->
    true;
is_deeper([Head | Tail], Depth) ->
    is_deeper(Head, Depth - 1) orelse is_deeper(Tail, Depth);
is_deeper(Tuple, Depth) when is_tuple(Tuple) -> is_deeper(tuple_to_list(Tuple), Depth);
is_deeper(#{} = Map, Depth) ->
    is_deeper(maps:keys(Map), Depth) orelse is_deeper(maps:values(Map), Depth);
is_deeper(_Term, _Depth) ->
    false.

reason(Reason, Stacktrace, Hides) ->
    case raised_by(Stacktrace) of
        %% It checks the action's reply: its form is wrong, so that is what to show.
        arizona_controller -> outline(Reason);
        arizona -> values(hide(element(1, arizona_error:loggable(Reason, Stacktrace))), Hides);
        app -> values(hide(app_reason(Reason, Stacktrace)), Hides)
    end.

%% What the app's session store raises can hold the session Arizona gave it: `arizona_req`
%% calls the app's code for nothing else.
app_reason(Reason, Stacktrace) ->
    Core = [
        Module
     || {Module, _, _, _} <- Stacktrace, application:get_application(Module) =:= {ok, arizona}
    ],
    case Core of
        [arizona_req | _] -> element(1, arizona_error:loggable(Reason, Stacktrace));
        _ -> Reason
    end.

%% By the first frame that is not a library call: a failed `maps:get` is its caller's.
raised_by([{arizona_controller, _Function, _Args, _Location} | _]) ->
    arizona_controller;
raised_by(Stacktrace) ->
    raised_below(Stacktrace).

%% A library call right above the controller is the last one of the action.
raised_below([{arizona_controller, _Function, _Args, _Location} | _]) ->
    app;
raised_below([{Module, _Function, _Args, _Location} | Rest]) ->
    case code:which(Module) =:= preloaded orelse application:get_application(Module) of
        true ->
            raised_below(Rest);
        {ok, Library} when Library =:= kernel; Library =:= stdlib; Library =:= crypto ->
            raised_below(Rest);
        {ok, arizona} ->
            arizona;
        _App ->
            app
    end;
raised_below(_NoFrame) ->
    app.

%% `arizona_error:loggable/2` keeps the arguments that Arizona's own messages are made
%% from, such as the missing key, with the values taken out.
stack(Reason, Stacktrace) ->
    {_Reason, Loggable} = arizona_error:loggable(Reason, Stacktrace),
    [
        case Frame of
            {Module, Function, Args, Location} ->
                {Module, Function, limit(Args), location(Location)};
            _ ->
                frame(Frame)
        end
     || Frame <- Loggable
    ].

frame({Module, Function, Args, Location}) when is_list(Args) ->
    {Module, Function, length(Args), location(Location)};
frame({Module, Function, Arity, Location}) ->
    {Module, Function, Arity, location(Location)};
frame({Fun, Args, Location}) when is_list(Args) ->
    {Fun, length(Args), location(Location)};
frame(Frame) ->
    Frame.

location(Location) ->
    [
        case Entry of
            {error_info, #{cause := Cause} = Info} ->
                {error_info, (maps:with(?ERROR_INFO, Info))#{cause => cause(Cause)}};
            {error_info, #{} = Info} ->
                {error_info, maps:with(?ERROR_INFO, Info)};
            _ ->
                Entry
        end
     || Entry <- Location
    ].

%% A binary built of something else has the value that did not fit in its cause. An atom says
%% which kind of error it is.
cause({Segment, Type, Error, _Value}) -> {Segment, Type, Error, ?HIDDEN};
cause(Cause) when is_atom(Cause) -> Cause;
cause(_Cause) -> none.

%% `Term` with `redacted` for each request in it, Arizona's, Cowboy's or Roadrunner's, and for
%% the arguments of each call.
hide(#{} = Map) ->
    case {is_request(Map), holds_request(maps:values(Map))} of
        {true, _} -> ?HIDDEN;
        {false, true} -> #{hide(Key) => beside_request(Value) || Key := Value <- Map};
        {false, false} -> #{hide(Key) => hide_value(Key, Value) || Key := Value <- Map}
    end;
%% What `json:encode/1` raises for a value it cannot write.
hide({unsupported_type, _Value}) ->
    {unsupported_type, ?HIDDEN};
hide({badkey, Key}) ->
    {badkey, hide(missing_key(Key))};
%% Elixir's `map.key` brings the map along.
hide({badkey, Key, _Value}) ->
    {badkey, hide(missing_key(Key)), ?HIDDEN};
hide({badarity, {Fun, Args}}) when is_integer(length(Args)) ->
    {badarity, {Fun, length(Args)}};
%% A failed call: its arguments are the message. Its function has just run, so it is
%% loaded, unlike what an app's own `{error, invalid, ["why"]}` would name.
hide({Module, Function, Args} = Tuple) when
    is_atom(Module), is_atom(Function), is_integer(length(Args))
->
    case erlang:function_exported(Module, Function, length(Args)) of
        true -> {Module, Function, call_args(Module, Args)};
        false -> hide_elements(Tuple)
    end;
hide(Tuple) when is_tuple(Tuple) ->
    hide_elements(Tuple);
%% The reason of another process that crashed has its stack trace.
hide([Head | Tail] = List) ->
    case {is_tuple(Head) andalso is_stacktrace(List), holds_request(List)} of
        {true, _} -> without_args(List);
        {false, true} -> list_beside_request(List);
        {false, false} -> [hide(Head) | hide_tail(Tail)]
    end;
hide(Term) ->
    Term.

%% The key that was missing, when it reads like a name (`user_id`, `Content-Type`): it can
%% also be what was looked up, such as a session's token. Random text of 128 bits is longer.
missing_key(Key) when is_binary(Key) ->
    Name = ~"^[A-Z]?[a-z]+([A-Z][a-z]+|[-_.][A-Z]?[a-z]+)*$",
    case byte_size(Key) =< 20 andalso re:run(Key, Name, [{capture, none}, dollar_endonly]) of
        match -> Key;
        _ -> ?HIDDEN
    end;
%% A phone's, or a customer's.
missing_key(Key) when is_number(Key) ->
    ?HIDDEN;
missing_key(Key) when is_tuple(Key) ->
    list_to_tuple([missing_key(Element) || Element <- tuple_to_list(Key)]);
missing_key(Key) when is_list(Key); is_map(Key); is_bitstring(Key) ->
    ?HIDDEN;
missing_key(Key) ->
    Key.

%% A server that did not answer is named.
call_args(Module, [Server | Args]) when
    Module =:= gen_server; Module =:= gen_statem; Module =:= gen_event
->
    [server(Server) | [?HIDDEN || _ <- Args]];
%% A list, by which Roadrunner tells a call, and looks at the reason beside it.
call_args(_Module, Args) ->
    [?HIDDEN || _ <- Args].

server(Server) when is_atom(Server); is_pid(Server) -> Server;
server({Name, Node} = Server) when is_atom(Name), is_atom(Node) -> Server;
server(_Server) -> ?HIDDEN.

hide_tail([Head | Tail]) -> [hide(Head) | hide_tail(Tail)];
hide_tail(Tail) -> hide(Tail).

hide_elements(Tuple) ->
    Elements = tuple_to_list(Tuple),
    case {holds_request(Elements), Elements} of
        {true, _} -> beside_request(Tuple);
        {false, [Name, Value]} -> {hide(Name), hide_value(Name, Value)};
        {false, _} -> list_to_tuple([hide(Element) || Element <- Elements])
    end.

%% `Term` without the values that Erlang and Elixir put into an error by themselves, however
%% deep: a match on a form that lacks one field holds all that was typed. A server that `Hides`
%% them itself does not know them all.
values({Kind, Value}, _Hides) when Kind =:= with_clause; Kind =:= badfun; Kind =:= bad_action ->
    {Kind, shape(Value)};
values({Kind, Value}, false) when ?IS_VALUE_KIND(Kind) ->
    {Kind, shape(Value)};
%% A process that ends with `badarg` has its stacktrace there.
values({badarg, Value}, false) ->
    case is_list(Value) andalso is_stacktrace(Value) of
        true -> {badarg, values(Value, false)};
        false -> {badarg, shape(Value)}
    end;
%% `Value and ...`.
values({badbool, Operator, Value}, false) ->
    {badbool, Operator, shape(Value)};
%% `%User{Value | ...}`.
values({badstruct, Struct, Value}, _Hides) ->
    {badstruct, Struct, shape(Value)};
values(#{'__exception__' := true} = Exception, false) ->
    arizona_error:elixir_exception(Exception);
values({Kind, Value}, Hides) ->
    case not Hides andalso arizona_error:is_bad_return(Kind) of
        true -> {Kind, shape(Value)};
        false -> {values(Kind, Hides), values(Value, Hides)}
    end;
values(Tuple, Hides) when is_tuple(Tuple) ->
    list_to_tuple([values(Element, Hides) || Element <- tuple_to_list(Tuple)]);
values(#{} = Map, Hides) ->
    #{values(Key, Hides) => values(Value, Hides) || Key := Value <- Map};
values([Head | Tail], Hides) ->
    [values(Head, Hides) | values(Tail, Hides)];
values(Term, _Hides) ->
    Term.

%% The atoms, the form of a tuple and the names of a map that read like one, since a map can be
%% keyed by e-mails or tokens.
shape(Term) when is_atom(Term); is_function(Term); Term =:= [] ->
    Term;
shape(Tuple) when is_tuple(Tuple) ->
    list_to_tuple([shape(Element) || Element <- tuple_to_list(Tuple)]);
shape(#{} = Map) ->
    #{missing_key(Name) => ?HIDDEN || Name := _Value <- Map};
shape(_Term) ->
    ?HIDDEN.

hide_value(Name, Value) ->
    case is_credential(Name) of
        true -> beside_request(Value);
        false -> hide(Value)
    end.

%% Arizona's, also with keys taken out of it, or the server's: Cowboy and Roadrunner both give
%% one a method, headers and a version, which an app's own call to another service has not.
is_request(#{adapter := Adapter, method := Method}) ->
    is_atom(Adapter) andalso is_binary(Method);
is_request(#{method := Method, headers := _, version := _}) ->
    is_binary(Method);
is_request(_Term) ->
    false.

%% `arizona_req:cookies/1`, `body/1` and others return what they read with the request, and a
%% failed match on that holds both. Words of the app and numbers stay.
beside_request(Term) when is_atom(Term); is_number(Term); Term =:= [] ->
    Term;
beside_request(Tuple) when is_tuple(Tuple) ->
    list_to_tuple([beside_request(Element) || Element <- tuple_to_list(Tuple)]);
beside_request(_Term) ->
    ?HIDDEN.

list_beside_request([Head | Tail]) -> [beside_request(Head) | list_beside_request(Tail)];
list_beside_request(Tail) -> beside_request(Tail).

holds_request([Head | Tail]) -> is_request(Head) orelse holds_request(Tail);
holds_request(Tail) -> is_request(Tail).

%% The headers and the cookies that sign a visitor in, by the names they come with.
is_credential(Name) when is_atom(Name) ->
    is_credential(atom_to_binary(Name));
is_credential([First | _] = Name) when is_integer(First), is_integer(length(Name)) ->
    length(Name) =< ?MAX_NAME andalso lists:all(fun is_byte/1, Name) andalso
        is_credential(list_to_binary(Name));
is_credential(Name) when is_binary(Name), byte_size(Name) =< ?MAX_NAME ->
    lists:member(<<<<(lower(Char))>> || <<Char>> <= Name>>, [
        ~"cookie",
        ~"cookies",
        ~"set-cookie",
        ~"authorization",
        ~"proxy-authorization",
        ~"az_session",
        ~"__host-az_session",
        ~"az_flash",
        ~"__host-az_flash"
    ]);
is_credential(_Name) ->
    false.

is_byte(Char) -> is_integer(Char) andalso Char >= 0 andalso Char =< 255.

lower(Char) when Char >= $A, Char =< $Z -> Char + 32;
lower(Char) -> Char.

is_stacktrace([]) ->
    true;
is_stacktrace([{Module, Function, Args, Location} | Rest]) when
    is_atom(Module), is_atom(Function), is_integer(length(Location))
->
    is_args(Args) andalso lists:all(fun is_location/1, Location) andalso is_stacktrace(Rest);
is_stacktrace(_Other) ->
    false.

is_args(Arity) when is_integer(Arity) -> true;
is_args(Args) when is_integer(length(Args)) -> true;
is_args(_Other) -> false.

is_location({file, _File}) -> true;
is_location({line, _Line}) -> true;
is_location({error_info, _Info}) -> true;
is_location(_Entry) -> false.

%% The form of a reply: its numbers and atoms, the names of its headers, and `redacted` for
%% the rest.
outline({bad_reply_header, Header}) ->
    {bad_reply_header, outline_header(Header)};
outline(Tuple) when is_tuple(Tuple) ->
    list_to_tuple([outline(Element) || Element <- tuple_to_list(Tuple)]);
outline([Head | Tail]) when is_tuple(Head) ->
    [outline_header(Head) | outline(Tail)];
outline([_ | _]) ->
    ?HIDDEN;
outline(Bitstring) when is_bitstring(Bitstring) ->
    ?HIDDEN;
outline(#{}) ->
    ?HIDDEN;
outline(Term) ->
    Term.

outline_header({Name, Value}) when is_binary(Name) -> {Name, outline(Value)};
outline_header(Header) -> outline(Header).

%% `Term` as deep and as large as a log line needs it, with `'...'` where it is cut. A match
%% that fails on what a client sent keeps it whole, and `~p` indents each level: the time and
%% the text grow with the square of the depth.
limit(Term) ->
    {Limited, _Left} = limit(Term, ?MAX_DEPTH, ?MAX_ITEMS),
    Limited.

%% More digits than any number of an app has.
limit(Integer, _Depth, Left) when is_integer(Integer), abs(Integer) > ?MAX_INTEGER ->
    {'...', Left};
limit(<<Head:?MAX_ITEMS/binary, _, _/bitstring>>, _Depth, Left) ->
    {<<Head/binary, "...">>, Left};
limit(Term, Depth, Left) when Depth =:= 0; Left =:= 0 ->
    case is_compound(Term) of
        true -> {'...', Left};
        false -> {Term, Left}
    end;
limit([_ | _] = List, Depth, Left) ->
    limit_list(List, Depth - 1, Left);
limit(Tuple, Depth, Left0) when is_tuple(Tuple) ->
    {List, Left} = limit_list(tuple_to_list(Tuple), Depth - 1, Left0),
    {list_to_tuple(List), Left};
limit(Map, Depth, Left) when is_map(Map) ->
    limit_map(maps:next(maps:iterator(Map)), Depth - 1, Left, #{});
limit(Term, _Depth, Left) ->
    {Term, Left}.

is_compound([_ | _]) -> true;
is_compound({}) -> false;
is_compound(Tuple) when is_tuple(Tuple) -> true;
is_compound(#{} = Map) -> map_size(Map) > 0;
is_compound(_Term) -> false.

limit_list([], _Depth, Left) ->
    {[], Left};
limit_list([_ | _], _Depth, 0) ->
    {['...'], 0};
limit_list([Head0 | Tail0], Depth, Left0) ->
    {Head, Left1} = limit(Head0, Depth, Left0 - 1),
    {Tail, Left} = limit_list(Tail0, Depth, Left1),
    {[Head | Tail], Left};
limit_list(ImproperTail, Depth, Left) ->
    limit(ImproperTail, Depth, Left).

limit_map(none, _Depth, Left, Acc) ->
    {Acc, Left};
limit_map(_Next, _Depth, 0, Acc) ->
    {Acc#{'...' => '...'}, 0};
limit_map({Key0, Value0, Iterator}, Depth, Left0, Acc) ->
    {Key, Left1} = limit(Key0, Depth, Left0 - 1),
    {Value, Left} = limit(Value0, Depth, Left1),
    limit_map(maps:next(Iterator), Depth, Left, Acc#{Key => Value}).
