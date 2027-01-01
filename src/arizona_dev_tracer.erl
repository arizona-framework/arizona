-module(arizona_dev_tracer).
-moduledoc """
Records what each event did to one live page, for the dev MCP's `trace_view` tool.

It answers why a page did not change though its state did: which bindings an event
changed, which slots read them, the ops the diff made, and what the process died of.

## How

An OTP trace session (`trace:session_create/3`) on the page's process. Nothing
is added to `arizona_live`, so without a trace no page pays anything, and other
tracers on the node are not disturbed. During one the node's other pages pay a
little for each event, as OTP's breakpoints are in the code they share. Each
match spec sends only what is shown, never the bindings or the rendered page,
which can be large.

The traced functions are private to `arizona_live`, `arizona_diff` and
`arizona_eval`. A renamed one would leave the record silently empty, so `init/1`
refuses to start when a pattern matches no function.

## Lifetime

Started by `arizona_dev_trace`, which it is linked to. When the page's process ends,
the events stay until they are read. It stops by itself after five minutes without a
read, and is killed when it holds more memory than a development tool should: the
owner knows and tells either.
""".

-behaviour(gen_server).

-include("arizona_effect.hrl").
-include("arizona_wire.hrl").

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([start_link/1]).
-export([read/2]).
-export([stop/1]).
-export([sent_text/2]).
-export([crash_text/1]).
%% Text helpers, for `arizona_dev_template` too.
-export([line/1]).
-export([keys/1]).
-export([name/1]).

%% --------------------------------------------------------------------
%% Ignore elvis warnings
%% --------------------------------------------------------------------

%% `patterns/0` is a table, one row for each traced function.
-elvis([{elvis_style, dont_repeat_yourself, disable}]).

%% --------------------------------------------------------------------
%% gen_server callback exports
%% --------------------------------------------------------------------

-export([init/1]).
-export([handle_call/3]).
-export([handle_cast/2]).
-export([handle_info/2]).
-export([format_status/1]).

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

-define(MAX_EVENTS, 50).
%% Characters of each part of an event's text. Every part has a limit of its own, so none
%% pushes out another, and the whole is bounded by them.
-define(MAX_CRASH, 1_200).
-define(MAX_PAYLOAD, 500).
-define(MAX_CHANGED, 300).
-define(MAX_LINE, 100).
%% As many effects and ops are listed, and as many slots that read a changed binding, and
%% others.
-define(MAX_DONE, 10).
-define(MAX_LISTED, 20).
-define(IDLE_MS, 300_000).
%% In words, 64 MB.
-define(MAX_HEAP, 8_000_000).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

-type kind() :: slot | local.
-type slot() :: {
    kind(),
    Az :: binary() | undefined,
    Attr :: binary() | undefined,
    Loc :: term(),
    Reads :: map(),
    Changed :: [term()]
}.
%% The first ones, and how many there are.
-type some(Item) :: {[Item], non_neg_integer()}.
-type slots() ::
    {some(slot()), some(slot()), AnyChanged :: boolean()} | none_compared | not_diffed.
-type event() :: #{
    what := {event, binary(), map()} | {message, term()} | patch | drain | mount | ended,
    handler := module(),
    view => term(),
    unhandled => true,
    resets => map(),
    slots => [slot()],
    effects => list(),
    hook_effects => list(),
    halted => true,
    ops => list(),
    crash => term()
}.

-record(state, {
    page :: pid(),
    %% Kept while tracing: OTP ends a session whose handle is collected.
    trace :: trace:session() | undefined,
    %% Newest first. What happened is kept as text, which is short: a payload can be large,
    %% and one cut from a decoded request holds on to all of it. Of the slots the ones to
    %% show are kept, and become text when they are read.
    events = [] :: [{pos_integer(), Head :: binary(), slots()}],
    seq = 0 :: non_neg_integer(),
    open :: event() | undefined,
    ended = false :: boolean(),
    %% What the next answer says about a code reload.
    note = <<>> :: iodata(),
    %% Readers waiting for the trace messages under way.
    readers = #{} :: #{reference() => {gen_server:from(), non_neg_integer()}},
    idle :: reference()
}).

-type state() :: #state{}.

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Starts tracing the live process `Page`. `{error, page_ended}` when it is gone,
`{error, {untraceable, MFAs}}` when a function to trace does not exist.
""".
-spec start_link(Page) -> {ok, pid()} | {error, term()} when
    Page :: pid().
start_link(Page) ->
    gen_server:start_link(?MODULE, Page, []).

-doc """
The events after `Since` as text, and whether the page's process has ended. After an
answer that says so the tracer stops.
""".
-spec read(Tracer, Since) -> {ok, Text, Ended} when
    Tracer :: pid(),
    Since :: non_neg_integer(),
    Text :: binary(),
    Ended :: boolean().
read(Tracer, Since) ->
    gen_server:call(Tracer, {read, Since}, 30_000).

-doc "Ends the trace.".
-spec stop(Tracer) -> ok when
    Tracer :: pid().
stop(Tracer) ->
    gen_server:cast(Tracer, stop).

-doc """
The lines that name what an event sent to the page, as a trace has them.
""".
-spec sent_text(Effects, Ops) -> binary() when
    Effects :: term(),
    Ops :: [list()].
sent_text(Effects, Ops) ->
    Sent = #{effects => Effects, ops => Ops},
    text(indented(effects(~"effects:", effects, Sent) ++ ops(Sent))).

-doc """
The reason a page's process ended, as a trace has it: the sentence, file and line.
""".
-spec crash_text(Reason) -> binary() when
    Reason :: term().
crash_text(Reason) ->
    text(indented(crash(Reason))).

%% --------------------------------------------------------------------
%% gen_server callbacks
%% --------------------------------------------------------------------

-spec init(pid()) -> {ok, state()} | {error, term()}.
init(Page) ->
    _ = process_flag(max_heap_size, #{
        size => ?MAX_HEAP, kill => true, error_logger => false
    }),
    _ = erlang:monitor(process, Page),
    Trace = trace:session_create(?MODULE, self(), []),
    maybe
        [] ?= untraceable(Trace),
        true ?= trace_page(Trace, Page),
        {ok, #state{page = Page, trace = Trace, idle = idle_timer()}}
    else
        false -> {error, page_ended};
        Missing -> {error, {untraceable, Missing}}
    end.

-spec handle_call({read, non_neg_integer()}, gen_server:from(), state()) ->
    {noreply, state()} | {stop, term(), term(), state()}.
handle_call(Request, From, State) ->
    arizona_error:with_loggable_crash(fun() -> do_handle_call(Request, From, State) end).

-spec handle_cast(stop, state()) -> {stop, term(), state()}.
handle_cast(stop, State) ->
    {stop, {shutdown, stopped}, State}.

-spec handle_info(term(), state()) -> {noreply, state()} | {stop, term(), state()}.
handle_info(Info, State) ->
    arizona_error:with_loggable_crash(fun() -> do_handle_info(Info, State) end).

%% The events hold payloads. A crash report shows them only where every crash does
%% (`arizona_error:shows_values/0`), which is so while a dev MCP route is mounted.
-spec format_status(gen_server:format_status()) -> gen_server:format_status().
format_status(Status) ->
    maps:map(
        fun
            (state, #state{page = Page, seq = Seq}) -> #{page => Page, events => Seq};
            (message, _) -> '...';
            (log, _) -> [];
            (_, Value) -> Value
        end,
        Status
    ).

%% --------------------------------------------------------------------
%% Internal functions -- messages
%% --------------------------------------------------------------------

do_handle_call({read, Since}, _From, #state{ended = true} = State) ->
    {stop, {shutdown, read}, {ok, answer(Since, State), true}, State};
do_handle_call({read, Since}, From, State0) ->
    %% What the page did before this call is on its way: wait for it.
    #state{trace = Trace, page = Page, readers = Readers, idle = Idle} =
        State = retrace(State0),
    _ = erlang:cancel_timer(Idle),
    Ref = trace:delivered(Trace, Page),
    {noreply, State#state{readers = Readers#{Ref => {From, Since}}, idle = idle_timer()}}.

do_handle_info({trace, _Page, call, _MFA, Message}, State) ->
    {noreply, traced(Message, State)};
do_handle_info({trace, _Page, return_from, {arizona_live, run_on_event, _}, Return}, State) ->
    {noreply, hooked(Return, State)};
do_handle_info({trace, _Page, return_from, {arizona_eval, _, _}, Effects}, State) ->
    {noreply, add(#{effects => Effects}, State)};
do_handle_info({trace_delivered, _Page, Ref}, #state{readers = Readers} = State) ->
    case Readers of
        #{Ref := {From, Since}} ->
            gen_server:reply(From, {ok, answer(Since, State), false}),
            {noreply, State#state{readers = maps:remove(Ref, Readers), note = <<>>}};
        #{} ->
            {noreply, State}
    end;
do_handle_info({'DOWN', _Ref, process, Page, Reason}, #state{page = Page} = State0) ->
    #state{readers = Readers, trace = Trace} = State = ended(Reason, State0),
    _ = trace:session_destroy(Trace),
    Ended = State#state{trace = undefined, readers = #{}, ended = true},
    case maps:values(Readers) of
        [] ->
            {noreply, Ended};
        Waiting ->
            [gen_server:reply(From, {ok, answer(Since, Ended), true}) || {From, Since} <:- Waiting],
            {stop, {shutdown, read}, Ended}
    end;
do_handle_info({timeout, Idle, idle}, #state{idle = Idle} = State) ->
    {stop, {shutdown, idle}, State};
do_handle_info(_Info, State) ->
    {noreply, State}.

%% --------------------------------------------------------------------
%% Internal functions -- tracing
%% --------------------------------------------------------------------

idle_timer() ->
    erlang:start_timer(?IDLE_MS, self(), idle).

trace_page(Trace, Page) ->
    try trace:process(Trace, Page, true, [call, arity]) of
        1 -> true
    catch
        error:badarg -> false
    end.

%% Sets each pattern not in place and names the functions that do not exist.
untraceable(Trace) ->
    [
        MFA
     || {{Module, _, _} = MFA, MatchSpec} <:- patterns(),
        %% `arizona_diff` is not loaded before the first diff.
        {module, _} <- [code:ensure_loaded(Module)],
        not is_traced(Trace, MFA),
        trace:function(Trace, MFA, MatchSpec, [local]) =/= 1
    ].

is_traced(Trace, MFA) ->
    trace:info(Trace, MFA, traced) =:= {traced, local}.

%% A reloaded module has lost its patterns, without a word from OTP.
retrace(#state{trace = Trace} = State) ->
    case [MFA || {MFA, _} <:- patterns(), not is_traced(Trace, MFA)] of
        [] ->
            State;
        [_ | _] ->
            Gone = [f(", ~tp:~tp/~b is gone", [M, F, A]) || {M, F, A} <:- untraceable(Trace)],
            State#state{
                note = [
                    ~"(the code was reloaded: what happened since the last read may be missing",
                    Gone,
                    ~")\n"
                ]
            }
    end.

patterns() ->
    [
        pattern({arizona_live, run_on_event, 6}, ['$1', '$2', '$3', '$4', '_', '_'], [
            {message, {{event, '$1', '$2', '$3', '$4'}}}, {return_trace}
        ]),
        pattern({arizona_stateful, call_handle_info, 3}, ['$1', '$2', '$3'], [
            {message, {{info, '$1', '$2', {map_get, id, '$3'}}}}
        ]),
        pattern(
            {arizona_live, process_root_change, 6},
            ['$1', '$2', '$3', '$4', '_', '_'],
            [{message, {{change, '$1', '$2', {map_get, id, '$3'}, '$4'}}}]
        ),
        pattern(
            {arizona_live, process_child_change, 8},
            ['$1', '$2', '_', '$4', '_', '$6', '_', '_'],
            [{message, {{change, '$1', '$2', '$6', '$4'}}}]
        ),
        pattern({arizona_live, do_mount, 4}, ['$1', '_', '_', '_'], [{message, {{mount, '$1'}}}]),
        pattern({arizona_live, dedup_fps_if_noted, 2}, ['$1', '_'], [{message, {{ops, '$1'}}}]),
        pattern({arizona_eval, drain_update_effects, 0}, [], [{return_trace}]),
        {{arizona_diff, diff_dynamics_v, 5}, slot_patterns()}
    ].

pattern(MFA, Args, Actions) ->
    {MFA, [{Args, [], Actions}]}.

%% One message for each top-level slot, from the heads of the lists the diff walks. The
%% first clause that fits is taken. A `?local` comes first, as in the diff, which skips it
%% whatever it read.
%% A template written by hand may carry no line.
-dialyzer({no_improper_lists, slot_patterns/0}).
slot_patterns() ->
    [
        {
            [[Def | '_'], [{'$1', '$5'} | '_'], ['$2' | '_'], '$3', '_'],
            Guards,
            [{message, {{slot, Kind, '$1', Attr, Loc, '$2', '$3'}}}]
        }
     || {Kind, Guards} <:- [
            {local, [{is_map, '$5'}, {is_map_key, az_local, '$5'}]},
            {slot, []}
        ],
        {Def, Attr, Loc} <:- [
            {{'_', {attr, '$6', '_'}, '$4'}, '$6', '$4'},
            {{'_', '_', '$4'}, undefined, '$4'},
            {{'_', {attr, '$6', '_'}}, '$6', undefined},
            {{'_', '_'}, undefined, undefined}
        ]
    ].

%% --------------------------------------------------------------------
%% Internal functions -- recording
%% --------------------------------------------------------------------

traced({event, View, Handler, Event, Payload}, State) ->
    open(#{what => {event, Event, Payload}, view => View, handler => Handler}, State);
traced({info, Handler, Message, View}, State) ->
    Event = #{what => {message, Message}, view => View, handler => Handler},
    case erlang:function_exported(Handler, handle_info, 2) of
        true -> open(Event, State);
        %% Nothing more comes of it.
        false -> close(open(Event#{unhandled => true}, State))
    end;
traced({change, Callback, _Handler, _View, Resets}, State) when
    Callback =:= handle_event; Callback =:= handle_info
->
    add(#{resets => Resets}, State);
traced({change, Callback, Handler, View, Resets}, State) ->
    open(#{what => cause(Callback), view => View, handler => Handler, resets => Resets}, State);
traced({slot, Kind, Az, Attr, Loc, Reads, Changed}, #state{open = #{} = Open} = State) ->
    Slots = maps:get(slots, Open, []),
    add(#{slots => [{Kind, Az, Attr, Loc, Reads, Changed} | Slots]}, State);
traced({ops, Ops}, State) ->
    close(add(#{ops => Ops}, State));
traced({mount, Handler}, State) ->
    close(open(#{what => mount, handler => Handler}, State));
%% A slot of an event that was under way as the trace began, and the call of
%% `drain_update_effects/0`, whose return alone is wanted.
traced(_Message, State) ->
    State.

cause(handle_drain) -> drain;
%% `handle_update/3`, or the merge that stands in for it.
cause(_Update) -> patch.

hooked({halt, Effects}, State) ->
    close(add(#{halted => true, effects => Effects}, State));
hooked({cont, Effects}, State) ->
    add(#{hook_effects => Effects}, State);
hooked(_BadReturn, State) ->
    State.

%% An event before that never came to its end is recorded as far as it went.
open(Event, State0) ->
    State = close(State0),
    State#state{open = Event}.

add(_Fields, #state{open = undefined} = State) ->
    State;
add(Fields, #state{open = Open} = State) ->
    State#state{open = maps:merge(Open, Fields)}.

close(#state{open = undefined} = State) ->
    State;
close(#state{open = Event, seq = Seq0, events = Events} = State) ->
    Seq = Seq0 + 1,
    State#state{
        open = undefined,
        seq = Seq,
        events = lists:sublist([{Seq, head(Event), slots(Event)} | Events], ?MAX_EVENTS)
    }.

%% The reason goes to what was under way. A page that was only closed has none.
ended(Reason, #state{open = undefined} = State) ->
    close(State#state{open = #{what => ended, handler => undefined, crash => Reason}});
ended(Reason, State) ->
    close(add(#{crash => Reason}, State)).

%% --------------------------------------------------------------------
%% Internal functions -- text
%% --------------------------------------------------------------------

%% An event still open is told, but keeps no number: it is read whole next time. A cursor
%% above the count is from a trace before, and hides nothing.
answer(Since0, #state{events = Events, seq = Seq, open = Open, note = Note}) ->
    Since =
        case Since0 > Seq of
            true -> 0;
            false -> Since0
        end,
    New = lists:reverse([E || {N, _, _} = E <- Events, N > Since]),
    Texts =
        [[$#, integer_to_binary(N), $\s, Head, slots_text(Slots)] || {N, Head, Slots} <:- New] ++
            [[under_way(Open), head(Open), slots_text(slots(Open))] || Open =/= undefined],
    iolist_to_binary([
        Note,
        case Texts of
            [] -> ~"(no event)\n";
            [_ | _] -> Texts
        end,
        io_lib:format("[cursor: ~b -- pass as \"since\" to read only newer events]", [Seq])
    ]).

%% Nothing tells the end of a message that changed nothing.
under_way(#{what := {message, _}}) -> ~"now, or done without a render: ";
under_way(_Event) -> ~"now: ".

head(Event) ->
    text([title(Event), $\n, indented(lines(Event))]).

slots(#{slots := [{_, _, _, _, _, Changed} | _] = Reversed}) ->
    {Readers, Others} = lists:partition(fun reads_changed/1, lists:reverse(Reversed)),
    {first_slots(Readers), first_slots(Others), Changed =/= []};
slots(#{ops := _}) ->
    none_compared;
slots(_Event) ->
    not_diffed.

%% Without the changed keys, of which each slot has its own copy, and with no more of what
%% it reads than fits into a line.
first_slots(Slots) ->
    {First, Count} = first(?MAX_LISTED, Slots),
    {[{K, Az, Attr, Loc, some_reads(Reads), []} || {K, Az, Attr, Loc, Reads, _} <:- First], Count}.

some_reads(Reads) when map_size(Reads) =< ?MAX_LINE div 2 -> Reads;
some_reads(Reads) -> maps:with(lists:sublist(lists:sort(maps:keys(Reads)), ?MAX_LINE div 2), Reads).

first(Max, List) ->
    {lists:sublist(List, Max), length(List)}.

slots_text(Slots) ->
    text(indented(slot_lines(Slots))).

text(Chardata) ->
    <<Text/binary>> = unicode:characters_to_binary(Chardata),
    Text.

indented(Lines) ->
    [["  ", Line, $\n] || Line <- Lines].

%% By code points: a letter can carry any number of marks.
cut(Max, Chardata, Mark) ->
    Text = text(Chardata),
    case unicode:characters_to_list(Text) of
        Long when length(Long) > Max ->
            {Start, _} = lists:split(Max, Long),
            text([Start, Mark]);
        _ ->
            Text
    end.

title(#{what := {event, Name, _}} = Event) ->
    [line(f("event ~0tP", [Name, 20])), ~" on ", view(Event)];
title(#{what := {message, _}} = Event) ->
    [~"message to ", view(Event)];
title(#{what := patch} = Event) ->
    [~"patch of ", view(Event)];
title(#{what := drain} = Event) ->
    [~"drain of ", view(Event)];
title(#{what := mount, handler := Handler}) ->
    f("mount of ~tp, the page is a new one", [Handler]);
title(#{what := ended}) ->
    ~"the page's process ended".

view(#{view := View, handler := Handler}) ->
    line(f("~0tP (~tp)", [View, 20, Handler])).

lines(Event) ->
    lists:append([
        [Line || #{crash := Reason} <- [Event], Line <- [~"the process ended:" | crash(Reason)]],
        given(Event),
        [~"the handler has no handle_info/2" || is_map_key(unhandled, Event)],
        [~"refused by an on_event hook, the handler didn't run" || is_map_key(halted, Event)],
        changed(Event),
        [
            line([~"reset after the render, so not on the page: ", f("~0tP", [Resets, 30])])
         || #{resets := Resets} <- [Event], map_size(Resets) > 0
        ],
        effects(~"effects of the hooks:", hook_effects, Event),
        effects(~"effects:", effects, Event),
        ops(Event)
    ]).

-doc false.
-spec line(unicode:chardata()) -> binary().
line(Chardata) ->
    cut(?MAX_LINE, Chardata, ~"...").

%% A crash with its stack reads as the error page has it: the sentence, file and line.
crash({Reason, [{Module, Function, _, Info} | _] = Stacktrace}) when
    is_atom(Module), is_atom(Function), is_list(Info)
->
    Report = cut(?MAX_CRASH, arizona_error:format_text(error, Reason, Stacktrace), ~"..."),
    [[~"  ", Line] || Line <- binary:split(Report, ~"\n", [global, trim_all])];
crash(Reason) ->
    [[~"  ", cut(?MAX_CRASH, f("~0tP", [Reason, 40]), ~"...")]].

given(#{what := {event, _, Payload}}) -> [[~"payload: ", given_text(Payload)]];
given(#{what := {message, Message}}) -> [[~"message: ", given_text(Message)]];
given(_Event) -> [].

given_text(Term) ->
    cut(?MAX_PAYLOAD, f("~0tP", [Term, 40]), ~"...").

changed(#{slots := [{_, _, _, _, _, Changed} | _]}) ->
    [[~"changed: ", cut(?MAX_CHANGED, keys(Changed), ~"...")]];
changed(_Event) ->
    [].

slot_lines({{_, Count} = Readers, Others, AnyChanged}) ->
    lists:append([
        [~"no slot of the view's own template reads it" || Count =:= 0, AnyChanged],
        listed(~"slots that read it:", fun slot_text/1, Readers),
        listed(~"other slots:", fun slot_text/1, Others)
    ]);
slot_lines(none_compared) ->
    [~"no slot was compared: there is none, the root is az-nodiff, or the code was reloaded"];
slot_lines(not_diffed) ->
    [].

listed(_Label, _Line, {[], 0}) ->
    [];
listed(Label, Line, {First, Count}) ->
    [Label | [[~"  ", line(Line(E))] || E <- First]] ++
        [f("  (~b more)", [Count - length(First)]) || Count > length(First)].

reads_changed({slot, Az, _Attr, _Loc, Reads, Changed}) when Az =/= undefined ->
    lists:any(fun(Key) -> is_map_key(Key, Reads) end, Changed);
reads_changed(_Skipped) ->
    false.

slot_text({Kind, Az, Attr, Loc, Reads, _Changed}) ->
    [
        [[name(Az), ~"  "] || Az =/= undefined],
        [f("~tp:~tp  ", [Module, Line]) || {Module, Line} <- [Loc]],
        [[~"attribute ", name(Attr), ~"  "] || Attr =/= undefined],
        case Kind of
            local -> ~"?local, the browser's";
            %% The diff has no address to patch it at, and leaves it.
            slot when Az =:= undefined -> ~"rendered once";
            slot when map_size(Reads) =:= 0 -> ~"reads nothing";
            slot -> [~"reads ", keys(maps:keys(Reads))]
        end
    ].

%% An az, a view id or an attribute's name: text as it is, anything else as a term.
-doc false.
-spec name(term()) -> unicode:chardata().
name(Name) when is_binary(Name) ->
    case unicode:characters_to_binary(Name) of
        Name -> Name;
        _NotText -> f("~0tp", [Name])
    end;
name(Name) ->
    f("~0tp", [Name]).

-doc false.
-spec keys([term()]) -> unicode:chardata().
keys([]) -> ~"nothing";
keys(Keys) -> lists:join(~", ", [f("~0tp", [Key]) || Key <- lists:sort(Keys)]).

%% A handler can return anything here, and what is wrong is worth seeing.
effects(Label, Key, Event) ->
    case Event of
        #{Key := Effects} ->
            try length(Effects) of
                _ -> listed(Label, fun effect/1, first(?MAX_DONE, Effects))
            catch
                error:badarg -> [[Label, ~" not a list: ", line(f("~0tP", [Effects, 20]))]]
            end;
        #{} ->
            []
    end.

effect({arizona_effect, [Code | Args]}) -> f("~ts~0tP", [effect_name(Code), Args, 20]);
effect(Other) -> f("~0tP", [Other, 20]).

%% What the diff made of it. A crash after it, in a component's `unmount/1`, means that
%% they were not sent.
ops(#{ops := []}) -> [~"ops: none"];
ops(#{ops := Ops}) -> listed(~"ops:", fun op_text/1, first(?MAX_DONE, all_ops(~"", Ops)));
ops(_Event) -> [].

%% `[ViewId, Ops]` holds a child view's.
all_ops(In, Ops) ->
    lists:append([
        case Op of
            [ViewId, ChildOps] when is_binary(ViewId), is_list(ChildOps) ->
                all_ops([~" in view ", name(ViewId)], ChildOps);
            [_Code, _Az | _] ->
                [{In, Op}]
        end
     || Op <- Ops
    ]).

op_text({In, [Code, Az | Rest]}) ->
    [op_name(Code), $\s, name(Az), In, f(" ~0tP", [Rest, 20])].

op_name(?OP_TEXT) -> ~"text";
op_name(?OP_SET_ATTR) -> ~"set attribute";
op_name(?OP_REM_ATTR) -> ~"remove attribute";
op_name(?OP_REMOVE_NODE) -> ~"remove element";
op_name(?OP_INSERT) -> ~"insert item";
op_name(?OP_REMOVE) -> ~"remove item";
op_name(?OP_ITEM_PATCH) -> ~"patch item";
op_name(?OP_REPLACE) -> ~"replace view";
op_name(?OP_MOVE) -> ~"move item";
op_name(?OP_LIST_PATCH) -> ~"patch list";
op_name(Code) -> f("op ~0tp", [Code]).

%% As the builders of `arizona_js` are called.
effect_name(Code) ->
    case effect_names() of
        #{Code := Name} -> Name;
        #{} -> f("unknown effect ~0tp", [Code])
    end.

effect_names() ->
    #{
        ?EFFECT_PUSH_EVENT => ~"push_event",
        ?EFFECT_TOGGLE => ~"toggle",
        ?EFFECT_SHOW => ~"show",
        ?EFFECT_HIDE => ~"hide",
        ?EFFECT_ADD_CLASS => ~"add_class",
        ?EFFECT_REMOVE_CLASS => ~"remove_class",
        ?EFFECT_TOGGLE_CLASS => ~"toggle_class",
        ?EFFECT_SET_ATTR => ~"set_attr",
        ?EFFECT_REMOVE_ATTR => ~"remove_attr",
        ?EFFECT_DISPATCH_EVENT => ~"dispatch_event",
        ?EFFECT_NAVIGATE => ~"navigate",
        ?EFFECT_FOCUS => ~"focus",
        ?EFFECT_BLUR => ~"blur",
        ?EFFECT_SCROLL_TO => ~"scroll_to",
        ?EFFECT_SET_TITLE => ~"set_title",
        ?EFFECT_RELOAD => ~"reload",
        ?EFFECT_ON_KEY => ~"on_key",
        ?EFFECT_SET_LOCAL => ~"set_local",
        ?EFFECT_REQUEST_PIP => ~"request_pip",
        ?EFFECT_EXIT_PIP => ~"exit_pip",
        ?EFFECT_TRANSITION => ~"transition",
        ?EFFECT_TOGGLE_ATTR => ~"toggle_attr",
        ?EFFECT_FETCH => ~"fetch",
        ?EFFECT_OS => ~"os",
        ?EFFECT_PATCH => ~"patch",
        ?EFFECT_RESET_FORM => ~"reset_form",
        ?EFFECT_SELECT => ~"select",
        ?EFFECT_COPY_TO_CLIPBOARD => ~"copy_to_clipboard",
        ?EFFECT_SHOW_MODAL => ~"show_modal",
        ?EFFECT_CLOSE_MODAL => ~"close_modal"
    }.

f(Format, Args) ->
    io_lib:format(Format, Args).
