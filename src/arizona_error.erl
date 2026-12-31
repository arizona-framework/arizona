-module(arizona_error).
-moduledoc """
Helpers for error reporting.

Utilities consumed across the framework:

- `did_you_mean/2` -- "did you mean?" suggestion for `format_error/2`
  clauses that report a missing key. Used by
  `arizona_template:format_error/2` and `arizona_stream:format_error/2`.
- `raise_or_propagate/6` -- the catch-clause helper that lets a
  dispatcher re-tag a failure originating at the user's exact callback
  while propagating any other failure untouched. Used by every
  `arizona_stateful:call_*` wrapper.
- `format_title/3`, `format_reason/3`, `format_fun_name/2`, `format_loc/1`
  -- format-neutral crash formatting (location title, reason summary,
  `{compile_error, _}` and `{arizona_loc, ...}` reasons, stack frames), shared
  by the plain-text crash report (`format_text/3`) and any rich error page.
- `error_text/1`, `crash_text/2` -- the plain-text 500 bodies: the request ID
  alone, and the crash report with it.
- `loggable/2`, `shape/1`, `clip/1`, `shows_values/0` -- a crash as it may be logged:
  the values of bindings, payloads and call arguments left out, unless the dev
  reloader is on. `reraise_loggable/3` and `hide_values/0` keep them out of the reports
  OTP writes for a process that crashes.
""".

-export([did_you_mean/2]).
-export([raise_or_propagate/6]).
-export([format_text/3]).
-export([error_text/1]).
-export([crash_text/2]).
-export([format_title/3]).
-export([format_reason/3]).
-export([format_fun_name/2]).
-export([format_loc/1]).
-export([loggable/2]).
-export([elixir_exception/1]).
-export([is_bad_return/1]).
-export([reraise_loggable/3]).
-export([with_loggable_crash/1]).
-export([rethrow_loggable/2]).
-export([hide_values/0]).
-export([shows_values/0]).
-export([shape/1]).
-export([clip/1]).
-ignore_xref([did_you_mean/2]).
-ignore_xref([raise_or_propagate/6]).
%% The plain-text crash report, public for an error template that wants it.
-ignore_xref([format_text/3]).

%% `limit_list/3` and `limit_map/4` take the same steps through different containers.
-elvis([{elvis_style, dont_repeat_yourself, disable}]).

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

%% Ceiling on the edit distance a suggestion may have, whatever the target's
%% length. A typo is one or two edits; beyond that it is a different word, and
%% letting the budget grow with the key (the old `Len div 4`) suggested keys 25%
%% different for a long one.
-define(MAX_DISTANCE, 2).

%% For a value that is left out. `'...'` is where a term is cut, as in Erlang's own output.
-define(HIDDEN, redacted).
%% What a log line holds at most of a term.
-define(MAX_DEPTH, 20).
-define(IS_VALUE_KIND(Kind),
    (Kind =:= badmatch orelse Kind =:= case_clause orelse Kind =:= try_clause orelse
        Kind =:= else_clause orelse Kind =:= with_clause orelse Kind =:= badmap orelse
        Kind =:= badfun orelse
        Kind =:= badrecord orelse Kind =:= bad_generator orelse Kind =:= bad_generators orelse
        Kind =:= bad_filter orelse Kind =:= nocatch)
).
%% The longest name of a header or a cookie that is looked at.
-define(MAX_NAME, 32).
-define(MAX_ITEMS, 1000).
-define(MAX_INTEGER, (1 bsl 1024)).

-doc """
Returns the candidate closest to `Target` by Levenshtein edit distance, or
`undefined` when nothing is close enough.

The threshold is **at most half the target's length, and never more than
`?MAX_DISTANCE` edits**, so a very short key must match almost exactly: a
one-character key has no near miss at all (every other one is 100% different),
and a two-character key tolerates one edit but not two. A key of four bytes or
more gets the flat typo budget, which still suggests `counter` for `count`.
""".
-spec did_you_mean(Target, Candidates) -> Match | undefined when
    Target :: term(),
    Candidates :: [term()],
    Match :: term().
did_you_mean(_Target, []) ->
    undefined;
did_you_mean(Target, Candidates) ->
    TargetBin = to_bin(Target),
    Threshold = min(byte_size(TargetBin) div 2, ?MAX_DISTANCE),
    Scored = [{distance(TargetBin, to_bin(C)), C} || C <- Candidates],
    case lists:sort(Scored) of
        [{D, Match} | _] when D =< Threshold, D > 0 -> Match;
        _ -> undefined
    end.

-doc """
Catch-clause helper for dispatchers that wrap a user callback.

When the top stack frame is the user's exact callback (`Mod:Fn/Arity`),
raises `Reason` with an `error_info` annotation pointing at
`FormatErrorMod` -- the module that exports the matching `format_error/2`
clause. Otherwise propagates `error:OrigReason` with the original
stacktrace untouched.

The arity is part of the match, not decoration: a callback whose body calls
a same-named function of a different arity (`?MODULE:handle(Req, Opts)`
from inside `handle/1`) leaves a top frame naming that other function, and
re-tagging it would report the running callback as the missing one.

The `FormatErrorMod` parameter exists because this helper lives in
`arizona_error` but is called from various dispatcher modules; the
`error_info` annotation must point at whichever module owns the format
clauses for `Reason`.
""".
-spec raise_or_propagate(OrigReason, Stacktrace, MFA, Reason, ErrorArgs, FormatErrorMod) ->
    no_return()
when
    OrigReason :: term(),
    Stacktrace :: [tuple()],
    MFA :: {module(), atom(), arity()},
    Reason :: term(),
    ErrorArgs :: [term()],
    FormatErrorMod :: module().
%% The top frame of an `undef` or `function_clause` always carries the call's
%% argument list (a deeper frame is the one that degrades to a bare arity), so
%% the arity check is `length(Args)`.
raise_or_propagate(
    _OrigReason, [{Mod, Fn, Args, _} | _], {Mod, Fn, Arity}, Reason, ErrorArgs, FormatErrorMod
) when
    length(Args) =:= Arity
->
    erlang:error(Reason, ErrorArgs, [{error_info, #{module => FormatErrorMod}}]);
raise_or_propagate(OrigReason, ST, _MFA, _Reason, _ErrorArgs, _FormatErrorMod) ->
    erlang:raise(error, OrigReason, ST).

-doc """
The plain-text 500 body naming only `RequestId`: `Internal Server Error` and a
`Request ID:` line, never the crash. What `arizona_http` answers when the listener
sets no `error_template`, or when the one it sets crashes.
""".
-spec error_text(RequestId) -> binary() when
    RequestId :: binary().
error_text(Id) ->
    <<"Internal Server Error\nRequest ID: ", Id/binary, "\n">>.

-doc """
The plain-text crash report (`format_text/3`) followed by a `Request ID:` line:
what `arizona_error_template` answers for a route whose backend cannot be told,
and what a backend answering plain text renders.
""".
-spec crash_text(RequestId, ErrorInfo) -> binary() when
    RequestId :: binary(),
    ErrorInfo :: #{
        class := error | exit | throw,
        reason := term(),
        stacktrace := erlang:stacktrace(),
        _ => _
    }.
crash_text(Id, #{class := Class, reason := Reason, stacktrace := Stacktrace}) ->
    <<(format_text(Class, Reason, Stacktrace))/binary, "Request ID: ", Id/binary, "\n">>.

-doc """
A plain-text crash report: the title, the reason and one line per stack frame.
""".
-spec format_text(Class, Reason, Stacktrace) -> binary() when
    Class :: error | exit | throw,
    Reason :: term(),
    Stacktrace :: erlang:stacktrace().
format_text(Class, Reason, Stacktrace) ->
    unicode:characters_to_binary([
        format_title(Class, Reason, Stacktrace),
        "\n\n",
        format_reason(Class, Reason, Stacktrace),
        "\n",
        [text_frame(Frame) || Frame <- Stacktrace],
        "\n"
    ]).

%% Title is just a short location -- the body shows the full reason.
%%
%% Strategy:
%%
%% 1. `compile_error` -- "Compilation Error". The reloader's diagnostics come
%%    without a stacktrace. With one it is an app's own reason, of any shape.
%% 2. Otherwise, walk the stacktrace for the deepest user frame --
%%    skipping `arizona_*` (framework) and any OTP/stdlib module.
%%    That's the user's nearest call site, the line they actually want
%%    to look at.
%% 3. If the whole stack is framework/OTP, fall back to the top frame.
%% 4. If the stack is empty, fall back to `arizona_loc`'s captured
%%    location (when the reason is wrapped) or the bare class.
%%
%% Note: `arizona_loc` captures the *lexical* location of a template
%% dynamic, which for layouts is the outer dynamic's call site, not
%% the inner crash site. The stack tells the truth, so prefer it.
-doc """
A one-line title for a crash: the source location the developer wants to look
at (`Module:Line`), or `Compilation Error` for a hot-reload compile failure.
""".
-spec format_title(Class, Reason, Stacktrace) -> binary() when
    Class :: error | exit | throw,
    Reason :: term(),
    Stacktrace :: erlang:stacktrace().
format_title(_Class, {compile_error, _Errors}, []) ->
    ~"Compilation Error";
format_title(Class, {arizona_loc, {LocMod, _}, _} = Reason, Stacktrace) ->
    %% `arizona_loc` names the template module by construction, so prefer a frame
    %% from THAT module over the generic "first non-framework" walk. Two shapes the
    %% generic walk gets wrong: an app module named `arizona_*` (every fixture in
    %% test/support) is dropped as framework and the title falls back to the
    %% wrapper's own -- outer -- line; and a value that fails AFTER its closure
    %% returned (`bad_template_value` from a map in a slot) has no template frame
    %% left on the stack, so the walk keeps going and names the CALLER, which on a
    %% live server is a roadrunner internal.
    case strict_user_frame(Stacktrace) of
        {ok, Mod, Line} ->
            %% A genuine user frame is the most precise answer -- keep it, so a
            %% crash inside a helper module still names that module's line.
            fmt_mod_line(Mod, Line);
        error ->
            case frame_from(LocMod, Stacktrace) of
                {ok, Line} -> fmt_mod_line(LocMod, Line);
                error -> fallback_title(Class, Reason)
            end
    end;
format_title(Class, Reason, Stacktrace) ->
    format_title_generic(Class, Reason, Stacktrace).

%% A compile failed but no diagnostics survived: `arizona_reloader` recovers
%% structured errors by recompiling the files the watcher reported, so a failure
%% anywhere else -- a dependency, or a file outside this wave -- collects nothing.
%% rebar's own return is `{throw, rebar_abort}`, which carries no diagnostics
%% either, and the real output went to the console. Say that, rather than render
%% an empty box that reads as a bug in the error page.
-doc """
The crash's full summary: the `format_error/2` sentence or the shell-style
exception line, a per-file diagnostic list for `{compile_error, Errors}`, with
an `{arizona_loc, Loc, Reason}` wrapper stripped first.
""".
-spec format_reason(Class, Reason, Stacktrace) -> binary() when
    Class :: error | exit | throw,
    Reason :: term(),
    Stacktrace :: erlang:stacktrace().
format_reason(_Class, {compile_error, []}, []) ->
    unicode:characters_to_binary([
        "The compile failed, but none of the files that changed reproduce the error,\n",
        "so there is nothing to show here.\n\n",
        "The failure is in a file this reload did not compile -- a dependency, or a\n",
        "file the watcher did not report. Its diagnostics went to the console running\n",
        "the server; read them there."
    ]);
format_reason(_Class, {compile_error, Errors}, []) ->
    unicode:characters_to_binary(
        lists:join("\n\n", [format_file_errors(F, Es) || {F, Es} <:- Errors])
    );
format_reason(Class, {arizona_loc, _Loc, Reason}, Stacktrace) ->
    format_reason(Class, Reason, Stacktrace);
format_reason(Class, Reason, Stacktrace) ->
    %% Body shows the full summary -- title is just the location, so
    %% there's no repetition. Falls back to `~0tp` for plain reasons
    %% without any erl_error-format output.
    case error_summary(Class, Reason, Stacktrace) of
        [] -> unicode:characters_to_binary(io_lib:format("~0tp", [Reason]));
        Summary -> unicode:characters_to_binary(Summary)
    end.

%% Rewrites OTP-mangled fun names for readability.
%%
%%   '-render/1-fun-1-'/N         -> "render/1 (anonymous fun)"
%%   '-render_ssr_val/1-lc$^0/1-0-'/N -> "render_ssr_val/1 (list comprehension)"
%%   '-render/1-mc$^0/1-0-'/N         -> "render/1 (map comprehension)"
%%   <plain Fn>/N                  -> "Fn/N"
-doc """
A stack frame's function name, with compiler-generated names (funs and
comprehensions) rewritten to the function that holds them.
""".
-spec format_fun_name(Fun, Arity) -> binary() when
    Fun :: atom(),
    Arity :: arity() | [term()].
format_fun_name(Fn, A) ->
    Arity = arity(A),
    Name = atom_to_list(Fn),
    case prettify_mangled(Name) of
        {Outer, Suffix} ->
            unicode:characters_to_binary([Outer, " (", Suffix, ")"]);
        plain ->
            unicode:characters_to_binary([Name, "/", integer_to_list(Arity)])
    end.

-doc """
A stack frame's `File:Line`, relative to the working directory, or `<<>>` when
the frame carries no file.
""".
-spec format_loc(Info) -> binary() when
    Info :: [{atom(), term()}].
format_loc(Info) ->
    File = proplists:get_value(file, Info, ""),
    Line = proplists:get_value(line, Info, 0),
    case File of
        "" -> <<>>;
        _ -> unicode:characters_to_binary([relative_path(File), ":", integer_to_list(Line)])
    end.

-doc """
A crash's reason and stacktrace as they may be logged.

Bindings, event payloads and call arguments hold what users type and what the
session carries, so a log line naming them would store passwords and tokens in
plain text. When the crash is Arizona's -- a reason it raises, or a match or a call
that fails in its code, as on a callback returning the wrong shape -- the reason keeps
its names (the handler, the event, the binding keys, the view's `id`) and loses its
values (`shape/1`). Every stack frame keeps its arity instead of its arguments.

What an app raises, throws or exits with in its own words is the app's and is kept. What
Erlang puts into an error by itself is not, wherever it was raised: `{badmatch, Value}`,
`{case_clause, Value}`, `{badmap, Value}` and the like keep the atoms, the form of a tuple
and the names of a map that read like one, so `{badmatch, {error, enoent}}` stays as it
is. Hidden as well are what `json:encode/1` could not write, a missing key that does not
read like a name, what a session store raises, a request with what was read from it beside
it, and a cookie or authorization header.

Both are cut at a depth of 20 and at 1000 elements, with `'...'` where. A failed match on
an event's payload holds all of what the client sent, and printing it with `~p` takes the
square of its depth.

With `{log, #{redact => false}}` in the `arizona` env, or the dev reloader on
(`arizona_reloader:enabled/0`) and no `redact` set, both are returned whole.
""".
-spec loggable(Reason, Stacktrace) -> {term(), erlang:stacktrace()} when
    Reason :: term(),
    Stacktrace :: erlang:stacktrace().
loggable(Reason, Stacktrace) ->
    case shows_values() of
        true ->
            {Reason, Stacktrace};
        false ->
            %% An app may raise or exit with anything, and a crash here would replace
            %% the one being logged.
            try
                Loggable = without_requests(loggable_reason(Reason, Stacktrace)),
                {limit(Loggable), loggable_stack(Reason, Stacktrace)}
            catch
                _:_ -> {shape(Reason), []}
            end
    end.

-doc """
Re-raises a crash with what may be logged of it (`loggable/2`). For a process's
callbacks: gen_server and proc_lib print the reason and the stacktrace, and the exit
reason carries both to whoever is linked or asked for the stop.
""".
-spec reraise_loggable(Class, Reason, Stacktrace) -> no_return() when
    Class :: error | exit,
    Reason :: term(),
    Stacktrace :: erlang:stacktrace().
reraise_loggable(Class, Reason0, Stacktrace0) ->
    {Reason, Stacktrace} = loggable(Reason0, Stacktrace0),
    erlang:raise(Class, Reason, Stacktrace).

-doc """
Runs `Fun`, whose crash is re-raised with what may be logged of it (`reraise_loggable/3`).
What `Fun` throws passes.
""".
-spec with_loggable_crash(fun(() -> Result)) -> Result.
with_loggable_crash(Fun) ->
    try
        Fun()
    catch
        error:Reason:Stacktrace -> reraise_loggable(error, Reason, Stacktrace);
        exit:Reason:Stacktrace -> reraise_loggable(exit, Reason, Stacktrace)
    end.

-doc """
Rethrows what the gen_server callback `Callback` threw. OTP takes it for the callback's
return value, and stops the process when it is none, with the value in the reason: that one
exits here, with what may be logged of it.
""".
-spec rethrow_loggable(Callback, Value) -> no_return() when
    Callback :: handle_call | handle_cast | handle_continue | handle_info,
    Value :: term().
rethrow_loggable(Callback, Value0) ->
    case returned(Callback, Value0) of
        {ok, Return} ->
            throw(Return);
        error ->
            {Value, []} = loggable(Value0, []),
            erlang:raise(exit, {bad_return_value, Value}, [])
    end.

%% What OTP takes for the callback's return value, the reason of a stop as it may be logged.
returned(_Callback, {noreply, _State} = Return) ->
    {ok, Return};
returned(_Callback, {noreply, _State, Action} = Return) ->
    returned_action(Action, Return);
returned(handle_call, {reply, _Reply, _State} = Return) ->
    {ok, Return};
returned(handle_call, {reply, _Reply, _State, Action} = Return) ->
    returned_action(Action, Return);
returned(_Callback, {stop, Reason0, State}) ->
    {Reason, []} = loggable(Reason0, []),
    {ok, {stop, Reason, State}};
returned(handle_call, {stop, Reason0, Reply, State}) ->
    {Reason, []} = loggable(Reason0, []),
    {ok, {stop, Reason, Reply, State}};
returned(_Callback, _Value) ->
    error.

returned_action(Action, Return) when
    Action =:= hibernate;
    Action =:= infinity;
    is_integer(Action), Action >= 0;
    element(1, Action) =:= continue;
    element(1, Action) =:= timeout;
    element(1, Action) =:= hibernate
->
    {ok, Return};
returned_action(_Action, _Return) ->
    error.

%% Internal use only -- whether OTP names with `Kind` what a callback returned wrongly, and puts
%% that beside it. The process ends with it, and so does who called it. `arizona_crash` shares it.
-doc false.
-spec is_bad_return(term()) -> boolean().
is_bad_return(Kind) ->
    lists:member(Kind, [
        %% gen_server, and a supervisor's or an application's start
        bad_return_value,
        bad_action,
        bad_return,
        %% gen_statem
        bad_return_from_init,
        bad_return_from_callback_mode,
        bad_return_from_state_function,
        bad_action_from_state_function,
        bad_reply_action_from_state_function,
        bad_state_enter_return_from_state_function,
        bad_state_enter_action_from_state_function
    ]).

%% Internal use only -- an exception of Elixir's as it may be logged. `arizona_crash` shares it.
-doc false.
-spec elixir_exception(map()) -> map().
elixir_exception(#{'__exception__' := true} = Exception) ->
    maps:map(fun exception_field/2, Exception).

-doc """
Keeps the calling process's mailbox and dictionary out of the crash report proc_lib may
write as it ends, unless the dev reloader is on. Only for a process that is ending: its
queued messages are dropped.
""".
-spec hide_values() -> ok.
hide_values() ->
    case shows_values() of
        true ->
            ok;
        false ->
            %% A sensitive process shows neither; set this late, it hides nothing from a
            %% running one. The mailbox is emptied too, since under
            %% `error_logger_format_depth` proc_lib receives the messages instead of
            %% asking for them.
            _Previous = process_flag(sensitive, true),
            {message_queue_len, Queued} = process_info(self(), message_queue_len),
            drop_messages(Queued)
    end.

-doc """
Whether a log line may hold values: with `{log, #{redact => false}}` in the `arizona` env, or with
the dev reloader on and no `redact` set (see `loggable/2`).
""".
-spec shows_values() -> boolean().
shows_values() ->
    %% Asked while a crash is handled, which a bad `log` or `reloader` env must not replace.
    try
        case arizona_config:get_env(log, #{}) of
            #{redact := Redact} -> not Redact;
            #{} -> arizona_reloader:enabled()
        end
    catch
        _:_ -> false
    end.

-doc """
`Term` without its values: an atom or a fun as it is, a map with its keys and its
`id`, a tuple with its elements shaped likewise, anything else `redacted`.
""".
-spec shape(Term) -> term() when
    Term :: term().
shape(Term) ->
    limit(shaped(Term)).

shaped(Term) when is_atom(Term); is_function(Term); Term =:= [] ->
    Term;
shaped(Term) when is_map(Term) ->
    #{K => shape_value(K, V) || K := V <- Term};
shaped(Term) when is_tuple(Term) ->
    list_to_tuple([shaped(E) || E <- tuple_to_list(Term)]);
shaped(_Term) ->
    ?HIDDEN.

-doc """
The first bytes of a client's string, which can be as long as a frame. Print it with
`~0tp`: raw, a newline in it forges a log line.
""".
-spec clip(Text) -> Text when
    Text :: term().
clip(<<Head:100/binary, _, _/binary>>) -> <<Head/binary, "...">>;
clip(Text) -> limit(Text).

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

%% Only as many as were queued: a busy sender must not keep the process alive.
drop_messages(0) ->
    ok;
drop_messages(N) ->
    receive
        _Message -> drop_messages(N - 1)
    after 0 -> ok
    end.

shape_value(id, Id) when is_binary(Id); is_atom(Id) -> clip(Id);
shape_value(_Key, _Value) -> ?HIDDEN.

loggable_reason({arizona_loc, Loc, Reason}, Stacktrace) ->
    {arizona_loc, Loc, loggable_reason(Reason, Stacktrace)};
%% These name what a developer looks for beside the shapes.
loggable_reason({unhandled_event, Mod, Event, Bindings}, _Stacktrace) ->
    {unhandled_event, Mod, clip(Event), shape(Bindings)};
loggable_reason({unknown_view, ViewId, Msg}, _Stacktrace) ->
    {unknown_view, clip(ViewId), shape(Msg)};
loggable_reason({duplicate_view_id, ViewId, First, Second}, _Stacktrace) ->
    {duplicate_view_id, clip(ViewId), First, Second};
loggable_reason({unhandled_drain, Mod, Deadline, Bindings}, _Stacktrace) ->
    {unhandled_drain, Mod, Deadline, shape(Bindings)};
loggable_reason({env_invalid_value, Var, _Value, Type}, _Stacktrace) ->
    {env_invalid_value, Var, ?HIDDEN, Type};
%% By name: a nested value fills the stacktrace with `json`, so nothing there tells whose
%% it is.
loggable_reason({unsupported_type, Value}, _Stacktrace) ->
    {unsupported_type, shape(Value)};
loggable_reason({badkey, Key}, _Stacktrace) ->
    {badkey, missing_key(Key)};
%% Elixir's `map.key` brings the map along.
loggable_reason({badkey, Key, _Value}, _Stacktrace) ->
    {badkey, missing_key(Key), ?HIDDEN};
%% What Erlang puts there by itself, wherever it was raised: a match on a form that lacks one
%% field holds all that was typed.
loggable_reason({Kind, Value}, _Stacktrace) when ?IS_VALUE_KIND(Kind) ->
    {Kind, outline(without_requests(Value))};
loggable_reason({badarity, {Fun, Args}}, _Stacktrace) when is_integer(length(Args)) ->
    {badarity, {Fun, length(Args)}};
%% Elixir's `%User{Value | ...}`.
loggable_reason({badstruct, Struct, Value}, _Stacktrace) ->
    {badstruct, Struct, outline(Value)};
%% From a function that `erpc` called.
loggable_reason({exception, Reason, Stacktrace}, _Outer) when is_integer(length(Stacktrace)) ->
    {exception, loggable_reason(Reason, Stacktrace), loggable_stack(Reason, Stacktrace)};
%% Elixir's `Value and ...`.
loggable_reason({badbool, Operator, Value}, _Stacktrace) ->
    {badbool, Operator, outline(Value)};
loggable_reason({markup_in_raw_text, Tag, Value}, _Stacktrace) ->
    {markup_in_raw_text, Tag, shape(Value)};
%% These hold an arity, a byte and its offset, a size, a key or a setting: nobody's data.
loggable_reason(Reason, _Stacktrace) when
    element(1, Reason) =:= missing_callback;
    element(1, Reason) =:= missing_action;
    element(1, Reason) =:= non_utf8_render;
    element(1, Reason) =:= env_not_set;
    element(1, Reason) =:= session_too_large;
    element(1, Reason) =:= not_storable;
    element(1, Reason) =:= secret_key_previous_invalid;
    element(1, Reason) =:= invalid_csrf_origin
->
    Reason;
%% A process's exit reason: the crash with its stacktrace.
loggable_reason({Reason, [{Mod, Fun, _Args, Info} | _] = Stacktrace}, _Outer) when
    is_atom(Mod), is_atom(Fun), is_list(Info)
->
    {loggable_reason(Reason, Stacktrace), loggable_stack(Reason, Stacktrace)};
%% After the clause above: a process that ends with `badarg` has its stacktrace there.
loggable_reason({badarg, Value}, _Stacktrace) ->
    {badarg, outline(without_requests(Value))};
%% A failed `gen_server:call`: its arguments are the message.
loggable_reason({Reason, {Mod, Fun, Args}}, Stacktrace) when
    Reason =/= shutdown, is_atom(Mod), is_atom(Fun), is_list(Args)
->
    %% Its function has just run, so it is loaded, unlike what an app's own
    %% `{badmatch, {error, invalid, ["why"]}}` would name.
    Arity = arity_of(Args),
    case erlang:function_exported(Mod, Fun, Arity) of
        true -> {loggable_reason(Reason, Stacktrace), {Mod, Fun, Arity}};
        false -> by_origin({Reason, {Mod, Fun, Args}}, Stacktrace)
    end;
loggable_reason(Reason, Stacktrace) ->
    by_origin(Reason, Stacktrace).

%% Its message is the text of who raised it. The other fields can hold what it was raised for, such
%% as the map that lacks a key.
exception_field(_Field, Atom) when is_atom(Atom) -> Atom;
exception_field(message, Message) when is_binary(Message) -> Message;
exception_field(key, Key) -> missing_key(Key);
exception_field(_Field, #{'__exception__' := true} = Cause) -> elixir_exception(Cause);
exception_field(_Field, Value) -> outline(without_requests(Value)).

%% What is left of a value nobody chose to show: its atoms, a tuple's form, and the names of a
%% map that read like one, since a map can be keyed by e-mails or tokens.
outline(Term) when is_atom(Term); is_function(Term); Term =:= [] ->
    Term;
outline(Tuple) when is_tuple(Tuple) ->
    list_to_tuple([outline(Element) || Element <- tuple_to_list(Tuple)]);
outline(#{} = Map) ->
    #{missing_key(Name) => ?HIDDEN || Name := _Value <- Map};
outline(_Term) ->
    ?HIDDEN.

by_origin({Kind, Value} = Reason, Stacktrace) when is_atom(Kind) ->
    case is_bad_return(Kind) of
        true -> {Kind, outline(without_requests(Value))};
        false -> shape_if_arizonas(Reason, Stacktrace)
    end;
by_origin(Reason, Stacktrace) ->
    shape_if_arizonas(Reason, Stacktrace).

shape_if_arizonas(Reason, Stacktrace) ->
    case
        (is_tuple(Reason) andalso raised_by_arizona(Stacktrace)) orelse
            raised_by_session_store(Stacktrace)
    of
        true -> shape(Reason);
        false -> Reason
    end.

%% What the app's session store raises: Arizona gave it the session, and a database's client
%% may put what it was given into its error. The app's code is called from this module for
%% nothing else.
raised_by_session_store([]) ->
    false;
raised_by_session_store([{Mod, _Fun, _Args, _Info} | Rest]) ->
    case is_core_module(Mod) of
        true -> Mod =:= arizona_req;
        false -> raised_by_session_store(Rest)
    end.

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

%% A request holds the visitor's cookies and headers, and the app's own error can hold the
%% request: a middleware's failed `{ok, _} = Request`, `throw({refused, Request})`. Arizona's
%% is told by its keys, and the server's below it by what each server gives one.
without_requests(#{'__exception__' := true} = Exception) ->
    elixir_exception(Exception);
without_requests(Map) when is_map(Map) ->
    case {is_request(Map), holds_request(maps:values(Map))} of
        {true, _} -> ?HIDDEN;
        {false, true} -> #{without_requests(K) => beside_request(V) || K := V <- Map};
        {false, false} -> #{without_requests(K) => without_requests(K, V) || K := V <- Map}
    end;
without_requests(Tuple) when is_tuple(Tuple) ->
    Elements = tuple_to_list(Tuple),
    case {holds_request(Elements), Elements} of
        {true, _} -> beside_request(Tuple);
        {false, [Name, Value]} -> {without_requests(Name), without_requests(Name, Value)};
        {false, _} -> list_to_tuple([without_requests(Element) || Element <- Elements])
    end;
without_requests([_ | _] = List) ->
    case holds_request(List) of
        true -> list_beside_request(List);
        false -> list_without_requests(List)
    end;
without_requests(Term) ->
    Term.

without_requests(Name, Value) ->
    case is_credential(Name) of
        true -> beside_request(Value);
        false -> without_requests(Value)
    end.

list_without_requests([Head | Tail]) -> [without_requests(Head) | list_without_requests(Tail)];
list_without_requests(Tail) -> without_requests(Tail).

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

%% By the first frame that is not a library call: a failed `maps:get` is its caller's.
raised_by_arizona([]) ->
    false;
raised_by_arizona([{Mod, _Fun, _Args, _Info} | Rest]) ->
    is_core_module(Mod) orelse (is_library_module(Mod) andalso raised_by_arizona(Rest)).

%% By application, not by `is_otp_module/1`: a release that ships its own ERTS holds
%% the app's modules under `code:root_dir()` too.
is_library_module(Mod) ->
    code:which(Mod) =:= preloaded orelse
        case application:get_application(Mod) of
            {ok, App} -> lists:member(App, [kernel, stdlib, crypto]);
            undefined -> false
        end.

%% By the application's own list, since an app may name its modules `arizona_*` too.
is_core_module(Mod) ->
    case application:get_key(arizona, modules) of
        {ok, [_ | _] = Mods} -> lists:member(Mod, Mods);
        _NotListed -> is_arizona_module(Mod)
    end.

loggable_stack({arizona_loc, _Loc, Reason}, Stacktrace) ->
    loggable_stack(Reason, Stacktrace);
loggable_stack(Reason, Stacktrace) ->
    [loggable_frame(Reason, Frame) || Frame <- Stacktrace].

%% The frame a `format_error/2` of Arizona's reads keeps the arguments' shape, since
%% the sentence is made from it: a missing binding's names the key and those it had.
loggable_frame(Reason, {Mod, Fun, Args, Info0}) ->
    Info = loggable_info(Info0),
    case proplists:get_value(error_info, Info0) of
        #{module := Formatter} when is_list(Args) ->
            case is_arizona_module(Formatter) of
                true -> {Mod, Fun, loggable_args(Reason, Args), Info};
                false -> {Mod, Fun, arity_of(Args), Info}
            end;
        _NoFormatter when is_list(Args) ->
            {Mod, Fun, arity_of(Args), Info};
        _NoArgs ->
            {Mod, Fun, Args, Info}
    end;
loggable_frame(_Reason, Frame) ->
    Frame.

loggable_info(Info) ->
    [
        case Entry of
            {error_info, #{cause := Cause} = ErrorInfo} ->
                {error_info, ErrorInfo#{cause := loggable_cause(Cause)}};
            _ ->
                Entry
        end
     || Entry <- Info
    ].

% A binary built of something else has the value that did not fit in its cause.
loggable_cause({Segment, Type, Error, _Value}) ->
    {Segment, Type, Error, ?HIDDEN};
loggable_cause(Cause) ->
    limit(without_requests(Cause)).

loggable_args(missing_binding, [Key | Args]) -> [limit(Key) | [shape(A) || A <- Args]];
loggable_args(_Reason, Args) -> [shape(A) || A <- Args].

%% An app's exit reason may only look like a call, with an improper list in it.
arity_of(Args) ->
    try
        length(Args)
    catch
        error:badarg -> 0
    end.

text_frame({Mod, Fun, Arity, Info}) ->
    Loc =
        case format_loc(Info) of
            <<>> -> [];
            Path -> [" ", Path]
        end,
    ["\n  ", atom_to_binary(Mod), ":", format_fun_name(Fun, Arity), Loc].

format_title_generic(Class, Reason, Stacktrace) ->
    case first_user_frame(Stacktrace) of
        none ->
            fallback_title(Class, Reason);
        {Mod, _Fn, _A, Info} ->
            case proplists:get_value(line, Info) of
                undefined -> fallback_title(Class, Reason);
                Line -> fmt_mod_line(Mod, Line)
            end
    end.

%% Like `first_user_frame/1` but with no framework fallback: `error` when every
%% frame is framework or OTP. That happens when the value failed AFTER its closure
%% returned (a map reaching `to_bin/1`), leaving no template frame at all -- there
%% the lexical `arizona_loc` is the only real answer, and the generic walk's
%% topmost-frame fallback would name an arizona internal instead.
strict_user_frame([]) ->
    error;
strict_user_frame(Stack) ->
    case lists:dropwhile(fun is_framework_frame/1, Stack) of
        [] ->
            error;
        [{Mod, _Fn, _A, Info} | _] ->
            case proplists:get_value(line, Info) of
                undefined -> error;
                Line -> {ok, Mod, Line}
            end
    end.

%% The topmost line from `Mod`, or `error` when it has no frame carrying one.
frame_from(_Mod, []) ->
    error;
frame_from(Mod, [{Mod, _Fn, _A, Info} | Rest]) ->
    case proplists:get_value(line, Info) of
        undefined -> frame_from(Mod, Rest);
        Line -> {ok, Line}
    end;
frame_from(Mod, [_Frame | Rest]) ->
    frame_from(Mod, Rest).

fallback_title(_Class, {arizona_loc, {Mod, Line}, _}) ->
    fmt_mod_line(Mod, Line);
fallback_title(Class, _Reason) ->
    unicode:characters_to_binary(io_lib:format("~ts", [Class])).

fmt_mod_line(Mod, Line) ->
    unicode:characters_to_binary(io_lib:format("~ts:~b", [Mod, Line])).

%% Returns the first stack frame whose module is not framework or OTP,
%% the topmost frame when the whole stack is framework/OTP, or `none`
%% when the stack is empty.
first_user_frame([]) ->
    none;
first_user_frame([Top | _] = Stack) ->
    case lists:dropwhile(fun is_framework_frame/1, Stack) of
        [] -> Top;
        [User | _] -> User
    end.

is_framework_frame({Mod, _Fn, _A, _Info}) ->
    is_arizona_module(Mod) orelse is_otp_module(Mod).

is_arizona_module(Mod) ->
    case atom_to_list(Mod) of
        "arizona_" ++ _ -> true;
        _ -> false
    end.

%% True for OTP/stdlib modules. Detected via `code:which/1`:
%% built-ins are `preloaded`, stdlib lives under `code:root_dir()`.
%% User modules and dependencies (e.g. arizona itself when checked out)
%% live elsewhere and return false here.
is_otp_module(Mod) ->
    case code:which(Mod) of
        preloaded ->
            true;
        Path when is_list(Path) ->
            string:prefix(Path, code:root_dir() ++ "/") =/= nomatch;
        _ ->
            false
    end.

prettify_mangled([$- | Rest]) ->
    prettify_mangled_body(Rest, [
        {"-fun-", "anonymous fun"},
        {"-lc$", "list comprehension"},
        {"-mc$", "map comprehension"}
    ]);
prettify_mangled(_) ->
    plain.

prettify_mangled_body(_Rest, []) ->
    plain;
prettify_mangled_body(Rest, [{Sep, Suffix} | More]) ->
    case string:split(Rest, Sep) of
        [Outer, _Tail] when Outer =/= Rest -> {Outer, Suffix};
        _ -> prettify_mangled_body(Rest, More)
    end.

%% Use erl_error:format_exception to get the rich, shell-style summary.
%% Output for an error_info-annotated raise looks like:
%%   "exception error: missing_binding\n
%%      in function  arizona_template:get/2\n
%%         called as arizona_template:get(missing_key, #{a => 1})\n
%%         *** binding missing_key not found. Available bindings: ...\n
%%      in call from ..."
%% The format_error/2 sentence lands on the `*** ` line, nested under
%% the failing function's frame -- prefer it when present. For errors
%% without error_info (plain badmatch, etc.) the top "exception <class>: "
%% line already carries the useful message, so we fall back to that.
error_summary(Class, Reason, Stacktrace) ->
    try
        Flat = lists:flatten(erl_error:format_exception(Class, Reason, Stacktrace)),
        extract_summary(Flat)
    catch
        _:_ ->
            io_lib:format("~w:~0tp", [Class, Reason])
    end.

%% Prefer the format_error/2 annotation line when erl_error attached one.
%% Otherwise take the top "exception <class>: ..." line up to the first
%% stack frame.
extract_summary(Flat) ->
    case extract_format_error_line(Flat) of
        nomatch -> extract_top_line(Flat);
        Line -> Line
    end.

%% erl_error indents the format_error/2 annotation with 5 spaces under
%% "called as ...". Find that marker, skip it, take the rest of the line.
extract_format_error_line(Flat) ->
    Marker = "\n     *** ",
    case string:find(Flat, Marker) of
        nomatch ->
            nomatch;
        Found ->
            AfterMarker = string:slice(Found, length(Marker)),
            take_until_newline(AfterMarker, [])
    end.

take_until_newline([$\n | _], Acc) -> lists:reverse(Acc);
take_until_newline([C | Rest], Acc) -> take_until_newline(Rest, [C | Acc]);
take_until_newline([], Acc) -> lists:reverse(Acc).

extract_top_line("exception " ++ Rest) ->
    skip_class(Rest);
extract_top_line(Other) ->
    Other.

skip_class([$:, $\s | Rest]) ->
    take_summary(Rest, []);
skip_class([_ | Rest]) ->
    skip_class(Rest);
skip_class([]) ->
    [].

%% "\n  in " marks start of stack frames -- stop here.
take_summary([$\n | Rest], Acc) ->
    Trimmed = skip_spaces(Rest),
    case Trimmed of
        [$i, $n, $\s | _] -> lists:reverse(Acc);
        _ -> take_summary(Trimmed, [$\s | Acc])
    end;
take_summary([C | Rest], Acc) ->
    take_summary(Rest, [C | Acc]);
take_summary([], Acc) ->
    lists:reverse(Acc).

skip_spaces([$\s | Rest]) -> skip_spaces(Rest);
skip_spaces(Other) -> Other.

format_file_errors(File, Errors) ->
    [File, ":\n", lists:join("\n", [format_one_error(E) || E <- Errors])].

%% The compiler reports `none` for a diagnostic tied to no line -- an undefined
%% or crashing parse transform -- which `erl_anno:line/1` rejects.
format_one_error({none, Mod, Reason}) ->
    io_lib:format("  ~ts", [Mod:format_error(Reason)]);
format_one_error({Location, Mod, Reason}) ->
    Line = erl_anno:line(Location),
    Msg = Mod:format_error(Reason),
    io_lib:format("  line ~b: ~ts", [Line, Msg]).

%% Trims the cwd prefix from absolute paths so frames render as e.g.
%% `src/arizona_template.erl:153` instead of
%% `/home/.../arizona_template.erl:153`. Falls through unchanged when
%% cwd lookup fails or the path is already relative / outside cwd.
relative_path(File) ->
    case file:get_cwd() of
        {ok, Cwd} ->
            case string:prefix(File, Cwd ++ "/") of
                nomatch -> File;
                Rel -> Rel
            end;
        _ ->
            File
    end.

arity(A) when is_list(A) -> length(A);
arity(N) when is_integer(N) -> N.

to_bin(B) when is_binary(B) -> B;
to_bin(A) when is_atom(A) -> atom_to_binary(A);
to_bin(I) when is_integer(I) -> integer_to_binary(I);
to_bin(T) -> unicode:characters_to_binary(io_lib:format("~0tp", [T])).

%% Iterative two-row Levenshtein over byte sequences. O(N*M) time, O(min(N,M))
%% space. Sufficient for short identifier keys, never called on hot paths.
distance(A, B) ->
    distance_rows(binary_to_list(A), binary_to_list(B)).

distance_rows([], B) ->
    length(B);
distance_rows(A, []) ->
    length(A);
distance_rows([A | As], B) ->
    Prev = lists:seq(0, length(B)),
    Final = step_row([A | As], B, Prev),
    lists:last(Final).

step_row([], _B, Prev) ->
    Prev;
step_row([A | As], B, Prev) ->
    [First | _] = Prev,
    Curr = build_row(B, Prev, A, [First + 1]),
    step_row(As, B, lists:reverse(Curr)).

build_row([], _Prev, _A, Acc) ->
    Acc;
build_row([B | Bs], [P0, P1 | Rest], A, [Last | _] = Acc) ->
    Cost =
        case A =:= B of
            true -> 0;
            false -> 1
        end,
    Min = min(min(Last + 1, P1 + 1), P0 + Cost),
    build_row(Bs, [P1 | Rest], A, [Min | Acc]).
