-module(arizona_dev_apart).
-moduledoc """
Runs an app's code for the dev MCP's tools in a process of its own. What the code subscribes
to or leaves behind ends with that process, and so does code that never does: it is stopped
after a time, or when it takes too much memory.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([run/3]).
-export([run_all/2]).
-export([guard/1]).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

-export_type([fun_apart/0]).

-type fun_apart() :: fun(() -> {ok, term()} | {error, binary()}).

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

-define(MAX_WORDS, 32_000_000).
%% As many at a time, as each may take that memory.
-define(AT_ONCE, 4).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
What `Fun` returns, or an error that says why it was stopped, after `Ms` milliseconds at most.
`Doing` names it there.
""".
-spec run(Doing, Ms, fun_apart()) -> {ok, term()} | {error, binary()} when
    Doing :: unicode:chardata(),
    Ms :: pos_integer().
run(Doing, Ms, Fun) ->
    {Pid, Ref} = spawn_monitor(fun() ->
        %% Its own timer, which stops it also when the caller is gone.
        {ok, _Timer} = timer:kill_after(Ms),
        _ = process_flag(max_heap_size, #{
            size => ?MAX_WORDS, kill => true, error_logger => false
        }),
        ok = arizona_dev_log:mark_self(),
        exit({answer, Fun()})
    end),
    receive
        {'DOWN', Ref, process, Pid, {answer, Answer}} ->
            Answer;
        {'DOWN', Ref, process, Pid, killed} ->
            {error,
                text(
                    "~ts took more than ~b seconds or ~b MB, the state it was given included, "
                    "and was stopped",
                    [Doing, Ms div 1000, ?MAX_WORDS * erlang:system_info(wordsize) div 1_000_000]
                )};
        {'DOWN', Ref, process, Pid, Ended} ->
            {error, text("~ts ended early: ~0tP", [Doing, Ended, 20])}
    after infinity -> {error, ~"unreachable"}
    end.

-doc """
What each returns, a few run at a time. Those not begun after `Within` milliseconds are
`not_begun`. None is stopped here: each is to run the app's code by `run/3`.
""".
-spec run_all([fun(() -> Answer)], Within) -> [Answer | not_begun] when
    Answer :: term(),
    Within :: pos_integer().
run_all(Funs, Within) ->
    run_until(Funs, erlang:monotonic_time(millisecond) + Within).

-doc """
Keeps a process that the caller started for the app's code within the limits of the caller's
own: it is ended when it takes too much memory, and when the caller is gone, whatever it is
at.
""".
-spec guard(Pid :: pid()) -> ok.
guard(Pid) ->
    Owner = self(),
    _ = spawn(fun() ->
        Ref = erlang:monitor(process, Pid),
        OwnerRef = erlang:monitor(process, Owner),
        watch(Pid, Ref, OwnerRef)
    end),
    ok.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

run_until([], _Deadline) ->
    [];
run_until(Funs, Deadline) ->
    case erlang:monotonic_time(millisecond) < Deadline of
        true ->
            {Now, Later} = lists:split(min(?AT_ONCE, length(Funs)), Funs),
            Running = [spawn_monitor(fun() -> exit({answer, Fun()}) end) || Fun <- Now],
            Answers = [
                receive
                    {'DOWN', Ref, process, Pid, {answer, Answer}} -> Answer
                after infinity -> not_begun
                end
             || {Pid, Ref} <:- Running
            ],
            Answers ++ run_until(Later, Deadline);
        false ->
            [not_begun || _ <- Funs]
    end.

watch(Pid, Ref, OwnerRef) ->
    receive
        {'DOWN', Ref, process, Pid, _} -> ok;
        {'DOWN', OwnerRef, process, _, _} -> exit(Pid, kill)
    after 20 ->
        Words = erlang:system_info(wordsize),
        case erlang:process_info(Pid, memory) of
            {memory, Bytes} when Bytes > ?MAX_WORDS * Words -> exit(Pid, kill);
            _ -> watch(Pid, Ref, OwnerRef)
        end
    end.

text(Format, Args) ->
    <<Text/binary>> = unicode:characters_to_binary(io_lib:format(Format, Args)),
    Text.
