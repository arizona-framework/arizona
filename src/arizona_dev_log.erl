-module(arizona_dev_log).
-moduledoc """
A bounded in-memory log buffer for the dev MCP's `get_logs` tool.

An agent driving a dev node over MCP has no terminal. Every other diagnostic
is reachable -- routes, docs, source locations, reloader state, arbitrary
`eval` -- but runtime log output goes to `logger_std_h`, which in a default dev
config writes to stdout and nowhere else. So the one artifact that names the
module and line of a crash is the one an agent cannot read, and a live process
dying on every interaction reads back as a healthy app.

This module closes that: a `logger` handler that keeps the last
1024 formatted events in a fixed-size ETS ring, queried by
`arizona_dev_mcp`'s `get_logs` tool.

## Ownership and lifetime

Split in two, because the two halves want different lifetimes and different
gates:

- The **table** is created by `arizona_sup:init/1` (`create_table/0`) so it is
  owned by a process that spans the node's lifetime, the same reason the
  reloader's beam-facts cache lives there. An empty table costs nothing.
- The **handler** is installed (`install/0`) as a listener that serves the dev MCP
  route comes up, so only an app that mounts it pays the per-event write.
  A production node that never mounts `/mcp` captures nothing. It is removed
  again by `arizona_app:prep_stop/1` (`uninstall/0`), before the table's owner
  goes down.

The consequence worth knowing: capture starts with that listener, not at boot.
Call `install/0` from your own dev boot code, after Arizona started, if you need
what is logged between the two.

## Level

The handler sets no level of its own, and deliberately does not touch the
primary logger level. It cannot: `logger` applies the primary level *before*
consulting any handler, so a handler asking for `debug` under a `notice`
primary still receives nothing below `notice`. Raising the primary level to
widen capture would change the running system's behaviour in order to observe
it. So the buffer holds whatever the app's own configuration already allows,
and `tail/1` filters at read time. Crash reports are `error`, which passes any
sane primary level, so the case this exists for is unaffected.

## Self-exclusion

Output produced by the MCP's own tool calls is skipped, so an agent reading
`get_logs` after an `eval` sees the app's behaviour rather than its own.
`arizona_dev_mcp` marks the calling process via `mark_self/0` and `log/2` drops
events carrying that metadata. Marking is per-process and `logger` metadata is
not inherited, so a process the tool call *spawns* is still captured -- which is
usually what you want, since that is where a crash surfaces.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([create_table/0]).
-export([install/0]).
-export([uninstall/0]).
-export([mark_self/0]).
-export([tail/1]).

%% --------------------------------------------------------------------
%% logger handler callback exports
%% --------------------------------------------------------------------

-export([log/2]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% Called by `logger`, never from this project.
-ignore_xref([log/2]).

%% --------------------------------------------------------------------
%% Types exports
%% --------------------------------------------------------------------

-export_type([opts/0]).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

-nominal opts() :: #{
    count => pos_integer(),
    level => logger:level(),
    grep => binary(),
    since => non_neg_integer()
}.

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

-define(FORMAT, #{
    template => [
        time, " ", level, ": ", {request_id, ["request_id=", request_id, " "], []}, msg, "\n"
    ]
}).
-define(TABLE, ?MODULE).
%% Bounded is the point: the cost of capture has to be a constant, not a
%% function of uptime.
-define(SIZE, 1024).
-define(DEFAULT_COUNT, 50).
%% Metadata key marking an event as the MCP's own tool-call output.
-define(SKIP, arizona_dev_log_skip).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Creates the ring table. Called from `arizona_sup:init/1` so the supervisor owns
it and it outlives the short-lived processes that read and write it.
""".
-spec create_table() -> ok.
create_table() ->
    ?TABLE = ets:new(?TABLE, [named_table, public, {write_concurrency, true}]),
    true = ets:insert(?TABLE, {seq, 0}),
    ok.

-doc """
Installs the `logger` handler. Idempotent, so every listener and MCP session can
call it without checking whether an earlier one already did.

Does nothing without the table (`create_table/0`), so on a node where Arizona has
not started: the handler writes on every log event, and `logger` would remove it
again, with a report, at the first one.
""".
-spec install() -> ok.
install() ->
    case ets:whereis(?TABLE) of
        undefined ->
            ok;
        _ ->
            case logger:add_handler(?TABLE, ?MODULE, #{}) of
                ok -> ok;
                {error, {already_exist, _}} -> ok
            end
    end.

-doc """
Removes the handler. Called from `arizona_app:prep_stop/1`, before the
supervision tree that owns the table goes down -- otherwise the next log event
during shutdown writes to a dead table, and `logger` removes the handler for
crashing rather than because it was asked to. Tolerates not being installed,
which is the ordinary case for an app that never mounts the dev MCP route.
""".
-spec uninstall() -> ok.
uninstall() ->
    case logger:remove_handler(?TABLE) of
        ok -> ok;
        {error, {not_found, _}} -> ok
    end.

-doc """
Marks the calling process so its log output is kept out of the buffer. Called
by `arizona_dev_mcp` before dispatching a tool, so an agent does not read back
its own `eval` output as if it were the app's behaviour.
""".
-spec mark_self() -> ok.
mark_self() ->
    logger:update_process_metadata(#{?SKIP => true}).

-doc """
The buffered events, oldest first, after filtering, plus a cursor.

`count` (default 50) takes from the newest end. `level` keeps events at least as
severe as the one given. `grep` keeps events matching a case-insensitive regular
expression. A malformed `grep` answers `{error, _}` rather than raising, so the
tool can report it in-band.

`since` keeps only events newer than a cursor from an earlier call, which is what
makes a repeated read cheap: an agent polling after each action would otherwise
re-read the same entries every time and have to spot the new ones by eye.

The returned cursor is the newest sequence **observed by this call**, before
`level`/`grep` filtering, so passing it back skips everything this call could have
seen rather than only what it returned. Deriving it from the rows actually read
(rather than the live counter) is what keeps a concurrent write from being either
skipped or repeated.
""".
-spec tail(Opts) -> {ok, [binary()], Cursor} | {error, binary()} when
    Opts :: opts(),
    Cursor :: non_neg_integer().
tail(Opts) ->
    case compile_grep(maps:get(grep, Opts, undefined)) of
        {ok, Re} ->
            Count = maps:get(count, Opts, ?DEFAULT_COUNT),
            Level = maps:get(level, Opts, undefined),
            Since = maps:get(since, Opts, 0),
            %% Only the 4-tuples are entries; the counter row is `{seq, N}`.
            Rows = lists:keysort(2, ets:match_object(?TABLE, {'_', '_', '_', '_'})),
            Matching = [
                Bin
             || {_Slot, Seq, EventLevel, Bin} <- Rows,
                Seq > Since,
                level_at_least(EventLevel, Level),
                matches(Bin, Re)
            ],
            {ok, last(Matching, Count), newest_seq(Rows, Since)};
        {error, Reason} ->
            {error, Reason}
    end.

%% --------------------------------------------------------------------
%% logger handler Callbacks
%% --------------------------------------------------------------------

-spec log(LogEvent, Config) -> ok when
    LogEvent :: logger:log_event(),
    Config :: logger:handler_config().
log(#{meta := #{?SKIP := true}}, _Config) ->
    ok;
log(#{level := Level} = LogEvent, _Config) ->
    %% Formatted at write time so the buffer holds plain binaries: a read is
    %% then just a filter, and nothing in the event (pids, refs, a report's
    %% closure over process state) is retained past the moment it was logged.
    Bin = format(LogEvent),
    %% Claiming the sequence and filling the slot are two steps, so two writers
    %% exactly ?SIZE apart can land out of order and leave the older one in the
    %% slot. Reads sort by sequence, so ordering still holds -- the cost is one
    %% stale entry in a buffer that is lossy by construction anyway.
    Seq = ets:update_counter(?TABLE, seq, 1),
    true = ets:insert(?TABLE, {Seq rem ?SIZE, Seq, Level, Bin}),
    ok.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

%% `logger_formatter` (through `arizona_log_formatter`) renders both string and report
%% events -- the latter being the crash reports this buffer exists to capture. The
%% template names `request_id`, so a crash report core does not write (a live
%% process's, an adapter's) shows the ID the user was shown; `arizona_log_formatter` prints
%% it as text, and once on core's own lines. Left multi-line on purpose: a
%% flattened stacktrace is the part an agent most needs to read.
format(LogEvent) ->
    case unicode:characters_to_binary(arizona_log_formatter:format(LogEvent, ?FORMAT)) of
        Bin when is_binary(Bin) ->
            Bin;
        %% Degrade rather than raise. A handler that crashes is removed by
        %% `logger`, which would silently end capture for the life of the node --
        %% the worst failure mode for the one tool an agent reaches for when
        %% something is already wrong. Keep the part that did convert, and say so
        %% in-band; the reply is also JSON-encoded downstream, where a bare high
        %% byte closes the connection instead of answering.
        {error, Converted, _Rest} ->
            <<Converted/binary, " ... [truncated: undecodable log event]\n">>;
        {incomplete, Converted, _Rest} ->
            <<Converted/binary, " ... [truncated: incomplete log event]\n">>
    end.

compile_grep(undefined) ->
    {ok, undefined};
compile_grep(Pattern) ->
    case re:compile(Pattern, [caseless, unicode]) of
        {ok, Re} ->
            {ok, Re};
        {error, {Reason, At}} ->
            {error,
                iolist_to_binary(
                    io_lib:format("invalid grep pattern at ~p: ~ts", [At, Reason])
                )}
    end.

matches(_Bin, undefined) ->
    true;
matches(Bin, Re) ->
    re:run(Bin, Re, [{capture, none}]) =:= match.

level_at_least(_EventLevel, undefined) ->
    true;
level_at_least(EventLevel, Level) ->
    logger:compare_levels(EventLevel, Level) =/= lt.

%% Rows are sorted, so the newest sequence is the last one. An empty buffer
%% carries the caller's cursor forward rather than resetting it to 0, which would
%% replay everything on the next call.
newest_seq([], Since) ->
    Since;
newest_seq(Rows, _Since) ->
    {_Slot, Seq, _Level, _Bin} = lists:last(Rows),
    Seq.

last(List, Count) ->
    lists:nthtail(max(0, length(List) - Count), List).
