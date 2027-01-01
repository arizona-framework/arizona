-module(arizona_dev_trace).
-moduledoc """
Starts, finds and ends the traces of the dev MCP's `trace_view` tool.

A tool call runs in a process of its own, so a trace that spans calls belongs to the
MCP session. This process starts each one (`arizona_dev_tracer`), so two calls at once
cannot start two, and ends it with its session.

A trace is kept by its page's process, with the view ids it was asked for: once the
page has crashed, its id leads only to the process that replaced it. A tracer that ended
without being read leaves its reason here, for the next call to tell.
""".

-behaviour(gen_server).

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([start_link/0]).
-export([find/3]).
-export([start/3]).
-export([read/3]).
-export([stop/2]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% Referenced only by `arizona_sup`'s child spec (an MFA tuple, not a call).
-ignore_xref([start_link/0]).

%% --------------------------------------------------------------------
%% gen_server callback exports
%% --------------------------------------------------------------------

-export([init/1]).
-export([handle_call/3]).
-export([handle_cast/2]).
-export([handle_info/2]).

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

%% Each call is answered at once. A tracer, which may be busy, is asked by the caller.
-define(CALL_MS, 5_000).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

-type key() :: {Session :: pid(), Page :: pid()}.
-type trace() :: #{
    tracer := pid(),
    session_monitor := reference(),
    view_ids := [binary()],
    lost => term()
}.

-record(state, {traces = #{} :: #{key() => trace()}}).

-type state() :: #state{}.

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc "Starts the process under the well-known name `arizona_dev_trace`.".
-spec start_link() -> gen_server:start_ret().
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, none, []).

-doc """
The page this session traces under `ViewId`, or the one of those that `PidText` names.
`{several, PidTexts}` when it traces more than one.
""".
-spec find(Session, ViewId, PidText) -> {ok, pid()} | {several, [binary()]} | none when
    Session :: pid(),
    ViewId :: binary(),
    PidText :: binary() | undefined.
find(Session, ViewId, PidText) ->
    gen_server:call(?MODULE, {find, Session, ViewId, PidText}, ?CALL_MS).

-doc "Traces `Page`. Does nothing more when the session traces it already.".
-spec start(Session, ViewId, Page) -> ok | {error, term()} when
    Session :: pid(),
    ViewId :: binary(),
    Page :: pid().
start(Session, ViewId, Page) ->
    gen_server:call(?MODULE, {start, Session, ViewId, Page}, ?CALL_MS).

-doc """
The events after `Since` as text, and whether the page has ended, which ends its trace.
`{lost, Reason}` when the trace ended before: `idle`, or what its process died of.
""".
-spec read(Session, Page, Since) -> {ok, binary(), boolean()} | {lost, term()} when
    Session :: pid(),
    Page :: pid(),
    Since :: non_neg_integer().
read(Session, Page, Since) ->
    case gen_server:call(?MODULE, {tracer, Session, Page}, ?CALL_MS) of
        {ok, Tracer} ->
            try arizona_dev_tracer:read(Tracer, Since) of
                {ok, Text, false} ->
                    {ok, Text, false};
                {ok, Text, true} ->
                    %% Forgotten before the answer, so that the next call starts anew.
                    ok = drop_ended(Session, Page, Tracer),
                    {ok, Text, true}
            catch
                %% It ended meanwhile, or had for another reader.
                exit:{Reason, {gen_server, call, _}} ->
                    lost_while_read(Reason, Session, Page, Tracer)
            end;
        {lost, Reason} ->
            {lost, Reason}
    end.

-doc "Ends the session's trace of `Page`.".
-spec stop(Session, Page) -> ok when
    Session :: pid(),
    Page :: pid().
stop(Session, Page) ->
    gen_server:call(?MODULE, {forget, Session, Page}, ?CALL_MS).

%% --------------------------------------------------------------------
%% gen_server callbacks
%% --------------------------------------------------------------------

-spec init(none) -> {ok, state()}.
init(none) ->
    %% The tracers are linked: they end with this process, and their end is told to it.
    false = process_flag(trap_exit, true),
    {ok, #state{}}.

-spec handle_call(term(), gen_server:from(), state()) -> {reply, term(), state()}.
handle_call({find, Session, ViewId, PidText}, _From, #state{traces = Traces} = State) ->
    Pages = [
        Page
     || {S, Page} := #{view_ids := ViewIds} <- Traces,
        S =:= Session,
        lists:member(ViewId, ViewIds),
        PidText =:= undefined orelse PidText =:= text(Page)
    ],
    Reply =
        case Pages of
            [] -> none;
            [Page] -> {ok, Page};
            _ -> {several, [text(Page) || Page <- lists:sort(Pages)]}
        end,
    {reply, Reply, State};
handle_call({start, Session, ViewId, Page}, _From, #state{traces = Traces0} = State) ->
    Key = {Session, Page},
    case Traces0 of
        #{Key := #{view_ids := ViewIds} = Trace} when not is_map_key(lost, Trace) ->
            Named = Trace#{view_ids := lists:usort([ViewId | ViewIds])},
            {reply, ok, State#state{traces = Traces0#{Key := Named}}};
        #{} ->
            %% One that was lost, and is asked for by another view of the page now.
            Traces = drop(Key, Traces0),
            case arizona_dev_tracer:start_link(Page) of
                {ok, Tracer} ->
                    Monitor = erlang:monitor(process, Session),
                    {reply, ok, State#state{
                        traces = Traces#{
                            Key => #{
                                tracer => Tracer,
                                session_monitor => Monitor,
                                view_ids => [ViewId]
                            }
                        }
                    }};
                {error, Reason} ->
                    {reply, {error, Reason}, State}
            end
    end;
handle_call({tracer, Session, Page}, _From, #state{traces = Traces} = State) ->
    Key = {Session, Page},
    case Traces of
        #{Key := #{lost := Reason}} ->
            {reply, {lost, Reason}, State#state{traces = drop(Key, Traces)}};
        #{Key := #{tracer := Tracer}} ->
            {reply, {ok, Tracer}, State};
        #{} ->
            {reply, {lost, stopped}, State}
    end;
handle_call({forget, Session, Page}, _From, #state{traces = Traces} = State) ->
    {reply, ok, State#state{traces = forget({Session, Page}, Traces)}};
%% Its reader saw this tracer end, or waited too long for it, so it is told to end. Another
%% call may have started a new one since.
handle_call({drop, Session, Page, Tracer}, _From, #state{traces = Traces} = State) ->
    Key = {Session, Page},
    case Traces of
        #{Key := #{tracer := Tracer}} -> {reply, ok, State#state{traces = forget(Key, Traces)}};
        #{} -> {reply, ok, State}
    end.

-spec handle_cast(term(), state()) -> {noreply, state()}.
handle_cast(_Message, State) ->
    {noreply, State}.

-spec handle_info(term(), state()) -> {noreply, state()}.
handle_info({'EXIT', Tracer, Reason}, #state{traces = Traces} = State) ->
    case [Key || Key := #{tracer := T} <- Traces, T =:= Tracer] of
        [Key] -> {noreply, State#state{traces = tracer_ended(Reason, Key, Traces)}};
        %% Forgotten before.
        [] -> {noreply, State}
    end;
handle_info({'DOWN', _Ref, process, Session, _Reason}, #state{traces = Traces} = State) ->
    Keys = [Key || {S, _} = Key := _ <- Traces, S =:= Session],
    {noreply, State#state{traces = lists:foldl(fun forget/2, Traces, Keys)}};
handle_info(_Info, State) ->
    {noreply, State}.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

%% Gone before it was asked. Mostly another reader had its end, else the owner knows why.
lost_while_read(noproc, Session, Page, Tracer) ->
    case gen_server:call(?MODULE, {tracer, Session, Page}, ?CALL_MS) of
        {lost, Reason} when Reason =/= stopped ->
            {lost, Reason};
        _ForgottenOrNew ->
            ok = drop_ended(Session, Page, Tracer),
            {lost, read}
    end;
lost_while_read(Reason, Session, Page, Tracer) ->
    ok = drop_ended(Session, Page, Tracer),
    {lost, plain_reason(Reason)}.

drop_ended(Session, Page, Tracer) ->
    gen_server:call(?MODULE, {drop, Session, Page, Tracer}, ?CALL_MS).

%% Read to its end: nothing is left to tell.
tracer_ended({shutdown, read}, Key, Traces) ->
    drop(Key, Traces);
tracer_ended(Reason, Key, Traces) ->
    #{Key := Trace} = Traces,
    Traces#{Key := Trace#{lost => plain_reason(Reason)}}.

plain_reason({shutdown, Reason}) -> Reason;
plain_reason(killed) -> used_too_much_memory;
plain_reason(Reason) -> Reason.

forget(Key, Traces) ->
    case Traces of
        #{Key := #{tracer := Tracer}} ->
            ok = arizona_dev_tracer:stop(Tracer),
            drop(Key, Traces);
        #{} ->
            Traces
    end.

drop(Key, Traces) ->
    case Traces of
        #{Key := #{session_monitor := Monitor}} ->
            true = erlang:demonitor(Monitor, [flush]),
            maps:remove(Key, Traces);
        #{} ->
            Traces
    end.

text(Pid) ->
    list_to_binary(pid_to_list(Pid)).
