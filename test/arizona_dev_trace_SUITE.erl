-module(arizona_dev_trace_SUITE).
-moduledoc "The dev MCP's `trace_view`, through the tool as an agent calls it.".
-include_lib("stdlib/include/assert.hrl").

%% Called in the node of `in_a_node_of_its_own/1`.
-export([run_here/1]).
-export([all/0, init_per_suite/1, end_per_suite/1, init_per_testcase/2, end_per_testcase/2]).
-export([
    every_pattern_is_met/1,
    event_shows_what_changed_and_who_read_it/1,
    child_event_names_the_child/1,
    sent_event_is_traced/1,
    refused_event_is_told/1,
    reset_is_told_as_not_on_the_page/1,
    event_that_changes_nothing_says_so/1,
    since_reads_only_what_is_newer/1,
    crash_is_read_after_the_page_is_gone/1,
    crash_in_a_child_names_it/1,
    navigation_starts_a_new_page/1,
    patch_is_told/1,
    two_tabs_need_a_pid/1,
    two_calls_start_one_trace/1,
    two_sessions_trace_side_by_side/1,
    stop_ends_it/1,
    session_end_ends_it/1,
    idle_trace_is_told_as_ended/1,
    killed_trace_is_told_as_lost/1,
    reloaded_code_is_traced_again/1,
    handle_survives_a_collection/1,
    needs_a_session/1,
    unknown_view/1,
    big_state_is_never_sent/1,
    crash_report_hides_the_events/1,
    hook_effects_are_told/1,
    drain_is_told/1,
    removed_binding_is_told/1,
    unhandled_message_is_done_with/1,
    odd_names_do_not_end_the_trace/1,
    template_without_lines_is_read/1,
    long_lists_are_cut_after_what_matters/1,
    event_text_is_bounded/1,
    burst_is_kept_up_with/1,
    extreme_names_are_cut/1,
    reads_of_a_slot_are_cut/1,
    waiting_reader_hears_of_the_end/1,
    given_up_tracer_is_ended/1,
    unknown_call_hides_the_payload/1,
    wrong_returns_are_shown/1,
    only_the_last_events_are_kept/1,
    payloads_are_not_kept/1,
    too_much_memory_ends_it/1,
    missing_function_is_refused/1,
    read_puts_the_idle_end_off/1,
    session_monitor_is_taken_back/1,
    old_cursor_hides_nothing/1,
    lost_trace_is_replaced_under_another_id/1,
    late_reader_leaves_the_next_trace/1,
    crash_in_the_text_hides_the_payload/1
]).

all() ->
    [
        every_pattern_is_met,
        event_shows_what_changed_and_who_read_it,
        child_event_names_the_child,
        sent_event_is_traced,
        refused_event_is_told,
        reset_is_told_as_not_on_the_page,
        event_that_changes_nothing_says_so,
        since_reads_only_what_is_newer,
        crash_is_read_after_the_page_is_gone,
        crash_in_a_child_names_it,
        navigation_starts_a_new_page,
        patch_is_told,
        two_tabs_need_a_pid,
        two_calls_start_one_trace,
        two_sessions_trace_side_by_side,
        stop_ends_it,
        session_end_ends_it,
        idle_trace_is_told_as_ended,
        killed_trace_is_told_as_lost,
        reloaded_code_is_traced_again,
        handle_survives_a_collection,
        needs_a_session,
        unknown_view,
        big_state_is_never_sent,
        crash_report_hides_the_events,
        hook_effects_are_told,
        drain_is_told,
        removed_binding_is_told,
        unhandled_message_is_done_with,
        odd_names_do_not_end_the_trace,
        template_without_lines_is_read,
        long_lists_are_cut_after_what_matters,
        event_text_is_bounded,
        burst_is_kept_up_with,
        extreme_names_are_cut,
        reads_of_a_slot_are_cut,
        waiting_reader_hears_of_the_end,
        given_up_tracer_is_ended,
        unknown_call_hides_the_payload,
        wrong_returns_are_shown,
        only_the_last_events_are_kept,
        payloads_are_not_kept,
        too_much_memory_ends_it,
        missing_function_is_refused,
        read_puts_the_idle_end_off,
        session_monitor_is_taken_back,
        old_cursor_hides_nothing,
        lost_trace_is_replaced_under_another_id,
        late_reader_leaves_the_next_trace,
        crash_in_the_text_hides_the_payload
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(arizona),
    Config.

end_per_suite(Config) when is_list(Config) ->
    ok = application:stop(arizona).

%% The testcase's process stands for the page's transport, and dies with it unless it
%% traps exits: some pages crash here.
init_per_testcase(Case, Config) when is_atom(Case) ->
    Session = spawn(fun() ->
        receive
            stop -> ok
        after infinity -> ok
        end
    end),
    [{session, Session} | Config].

end_per_testcase(Case, Config) when is_atom(Case) ->
    true = exit(proplists:get_value(session, Config), kill),
    ok.

%% --------------------------------------------------------------------
%% Cases
%% --------------------------------------------------------------------

%% The traced functions are private: renaming one, or moving an argument, must not leave
%% the record silently poorer. A root's event and a message to a child meet them all.
every_pattern_is_met(Config) ->
    Page = page(#{child => ~"kid"}),
    ok = begin_trace(Config, ~"traced"),
    _ = event(Page, ~"traced", ~"inc"),
    Page ! {arizona_view, ~"kid", tick},
    Text = read(Config, ~"traced"),
    [Event, Message] = events(Text),
    has(Event, [
        ~"event <<\"inc\">> on <<\"traced\">> (arizona_traced)",
        ~"payload: #{}",
        ~"changed: count",
        ~"effects:\n    set_title",
        ~"text "
    ]),
    has(Message, [~"message to <<\"kid\">> (arizona_traced)", ~"message: tick", ~"changed: count"]).

event_shows_what_changed_and_who_read_it(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    _ = event(Page, ~"traced", ~"inc"),
    [Event] = events(read(Config, ~"traced")),
    [Readers, Others] = binary:split(after_text(Event, ~"slots that read it:"), ~"other slots:"),
    %% The one slot that reads `count`. The `?local` read it too, and is never updated.
    ?assertEqual(1, count(Readers, ~"reads count")),
    ?assertMatch({match, _}, re:run(Readers, ~"arizona_traced:[0-9]+  reads count")),
    has(Others, [
        ~"attribute id  reads id",
        ~"attribute class  reads label",
        ~"reads nothing",
        ~"?local, the browser's"
    ]).

sent_event_is_traced(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    Ctx = #{token => undefined, to => undefined, session => undefined},
    Send = fun(Event) ->
        Args = #{~"view_id" => ~"traced", ~"event" => Event, ~"payload" => #{~"by" => ~"tool"}},
        {reply, _, _} = arizona_dev_mcp:handle_tool(~"send_event", Args, Ctx, #{})
    end,
    _ = Send(~"inc"),
    _ = Send(~"refused"),
    ?assertMatch(#{bindings := #{count := 1}}, arizona_live:view_state(Page)),
    [Inc, Refused] = events(read(Config, ~"traced")),
    has(Inc, [~"changed: count", ~"tool"]),
    has(Refused, [~"refused by an on_event hook"]).

child_event_names_the_child(Config) ->
    Page = page(#{child => ~"kid"}),
    %% Asked for by the child's id: the trace is of the page's process.
    ok = begin_trace(Config, ~"kid"),
    _ = event(Page, ~"kid", ~"inc"),
    [Event] = events(read(Config, ~"kid")),
    has(Event, [~"on <<\"kid\">>", ~"changed: count"]).

refused_event_is_told(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    _ = event(Page, ~"traced", ~"refused"),
    [Event] = events(read(Config, ~"traced")),
    has(Event, [~"refused by an on_event hook", ~"effects:\n    reload"]),
    ?assertEqual(nomatch, binary:match(Event, ~"changed")).

reset_is_told_as_not_on_the_page(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    _ = event(Page, ~"traced", ~"reset"),
    [Event] = events(read(Config, ~"traced")),
    has(Event, [~"changed: nothing", ~"not on the page: #{label =>", ~"ops: none"]).

event_that_changes_nothing_says_so(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    ?assertMatch({match, _}, re:run(read(Config, ~"traced"), ~"^\\(no event\\)")),
    {ok, [], [], _} = event(Page, ~"traced", ~"reset"),
    ?assertMatch([_], events(read(Config, ~"traced"))).

since_reads_only_what_is_newer(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    _ = event(Page, ~"traced", ~"inc"),
    First = read(Config, ~"traced"),
    {match, [Cursor]} = re:run(First, ~"\\[cursor: ([0-9]+) ", [{capture, all_but_first, binary}]),
    _ = event(Page, ~"traced", ~"reset"),
    Args = #{~"view_id" => ~"traced", ~"since" => binary_to_integer(Cursor)},
    {reply, Second, _} = call(Config, Args),
    ?assertMatch([<<"#2 event <<\"reset\">>", _/binary>>], events(Second)),
    %% Nothing was dropped: without a cursor both are there.
    ?assertMatch([_, _], events(read(Config, ~"traced"))).

%% The end is the thing most worth reading, and by then the id leads elsewhere.
crash_is_read_after_the_page_is_gone(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    ok = crash(Page, ~"traced", ~"boom"),
    Next = page(#{}),
    Text = read(Config, ~"traced"),
    [Event] = events(Text),
    has(Event, [~"event <<\"boom\">>", ~"the process ended:", ~"boom_in_a_slot"]),
    ?assertMatch({match, _}, re:run(Event, ~"arizona_traced\\.erl:[0-9]+")),
    has(Text, [~"That page is gone"]),
    %% The next call is about the page that replaced it.
    {reply, Started, _} = call(Config, #{~"view_id" => ~"traced"}),
    has(Started, [~"tracing", text(Next)]).

crash_in_a_child_names_it(Config) ->
    Page = page(#{child => ~"kid"}),
    ok = begin_trace(Config, ~"traced"),
    ok = crash(Page, ~"kid", ~"boom"),
    [Event] = events(read(Config, ~"traced")),
    has(Event, [~"event <<\"boom\">> on <<\"kid\">>", ~"boom_in_a_slot"]).

navigation_starts_a_new_page(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    _ = arizona_live:navigate(Page, arizona_about, #{}),
    has(read(Config, ~"traced"), [~"mount of arizona_about"]).

patch_is_told(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    _ = arizona_live:patch(Page, #{label => ~"New"}, []),
    [Event] = events(read(Config, ~"traced")),
    has(Event, [~"patch of <<\"traced\">>", ~"changed: label"]).

two_tabs_need_a_pid(Config) ->
    Pages = [page(#{}), page(#{})],
    {error, Message, _} = call(Config, #{~"view_id" => ~"traced"}),
    has(Message, [text(Page) || Page <- Pages]),
    ok = lists:foreach(
        fun(Page) ->
            {reply, _, _} = call(Config, #{~"view_id" => ~"traced", ~"pid" => text(Page)})
        end,
        Pages
    ),
    %% Both are traced now, so the id alone does not say which to read either.
    ?assertMatch({error, _, _}, call(Config, #{~"view_id" => ~"traced"})),
    [First, Second] = Pages,
    _ = event(First, ~"traced", ~"inc"),
    Read = fun(Page) ->
        {reply, Text, _} = call(Config, #{~"view_id" => ~"traced", ~"pid" => text(Page)}),
        events(Text)
    end,
    ?assertMatch([_], Read(First)),
    ?assertEqual([], Read(Second)).

two_calls_start_one_trace(Config) ->
    Page = page(#{}),
    Session = proplists:get_value(session, Config),
    Before = length(tracers()),
    Calls = [
        spawn_monitor(fun() -> ok = arizona_dev_trace:start(Session, ~"traced", Page) end)
     || _ <- [1, 2]
    ],
    [
        receive
            {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(normal, Reason)
        after 5_000 -> ct:fail(no_answer)
        end
     || {Pid, Ref} <- Calls
    ],
    ?assertEqual(Before + 1, length(tracers())).

two_sessions_trace_side_by_side(Config) ->
    Page = page(#{}),
    Other = [{session, self()}],
    ok = begin_trace(Config, ~"traced"),
    ok = begin_trace(Other, ~"traced"),
    _ = event(Page, ~"traced", ~"inc"),
    ?assertMatch([_], events(read(Config, ~"traced"))),
    {reply, ~"trace ended", _} = call(Config, #{~"view_id" => ~"traced", ~"stop" => true}),
    _ = event(Page, ~"traced", ~"inc"),
    ?assertMatch([_, _], events(read(Other, ~"traced"))),
    ok = arizona_dev_trace:stop(self(), Page).

stop_ends_it(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    [Tracer] = tracers_of(Page),
    Ref = erlang:monitor(process, Tracer),
    Stop = #{~"view_id" => ~"traced", ~"stop" => true},
    {reply, ~"trace ended", _} = call(Config, Stop),
    receive
        {'DOWN', Ref, process, Tracer, Reason} -> ?assertEqual({shutdown, stopped}, Reason)
    after 5_000 -> ct:fail(still_tracing)
    end,
    ?assertMatch({error, ~"no trace of that view", _}, call(Config, Stop)).

session_end_ends_it(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    [Tracer] = tracers_of(Page),
    Ref = erlang:monitor(process, Tracer),
    proplists:get_value(session, Config) ! stop,
    receive
        {'DOWN', Ref, process, Tracer, _} -> ok
    after 5_000 -> ct:fail(still_tracing)
    end,
    %% The page itself goes on.
    {ok, _, _, _} = event(Page, ~"traced", ~"inc"),
    ok.

idle_trace_is_told_as_ended(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    [Tracer] = tracers_of(Page),
    %% The timer's own message, five minutes early.
    ok = lose(Tracer, fun() -> [Tracer ! {timeout, Ref, idle} || Ref <- timers(Tracer)] end),
    has(read(Config, ~"traced"), [~"five minutes without a read"]),
    has(read(Config, ~"traced"), [~"tracing"]).

killed_trace_is_told_as_lost(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    [Tracer] = tracers_of(Page),
    ok = lose(Tracer, fun() -> exit(Tracer, kill) end),
    {error, Message, _} = call(Config, #{~"view_id" => ~"traced"}),
    has(Message, [~"used_too_much_memory"]),
    has(read(Config, ~"traced"), [~"tracing"]).

%% OTP drops the patterns of a reloaded module without a word. In a node of its own, as this
%% one may hold the module cover-compiled.
reloaded_code_is_traced_again(Config) when is_list(Config) ->
    in_a_node_of_its_own(reloads_code).

reloads_code() ->
    Config = [{session, self()}],
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    {arizona_diff, Beam, _} = code:get_object_code(arizona_diff),
    ok = load_diff(Beam),
    has(read(Config, ~"traced"), [~"the code was reloaded"]),
    _ = event(Page, ~"traced", ~"inc"),
    Text = read(Config, ~"traced"),
    has(Text, [~"changed: count"]),
    ?assertEqual(nomatch, binary:match(Text, ~"the code was reloaded")),
    ok = load_diff(empty_diff()),
    has(read(Config, ~"traced"), [~"arizona_diff:diff_dynamics_v/5 is gone"]).

%% OTP ends a trace session whose handle is collected.
handle_survives_a_collection(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    [Tracer] = tracers_of(Page),
    true = erlang:garbage_collect(Tracer),
    _ = event(Page, ~"traced", ~"inc"),
    ?assertMatch([_], events(read(Config, ~"traced"))).

needs_a_session(Config) when is_list(Config) ->
    {error, Message, _} = call([{session, undefined}], #{~"view_id" => ~"traced"}),
    has(Message, [~"sessions => true"]).

unknown_view(Config) ->
    {error, Message, _} = call(Config, #{~"view_id" => ~"no-such-view"}),
    has(Message, [~"no live view", ~"list them"]),
    {error, Missing, _} = call(Config, #{}),
    has(Missing, [~"missing required argument: view_id"]),
    {error, Mistyped, _} = call(Config, #{~"view_id" => ~"traced", ~"since" => ~"1"}),
    has(Mistyped, [~"since must be a non-negative integer"]).

%% A page can hold a large state. None of it crosses to the tracer.
big_state_is_never_sent(Config) ->
    Rows = [#{id => N, name => ~"row", age => N} || N <- lists:seq(10, 20_000)],
    Stream = arizona_stream:new(fun(#{id := Id}) -> Id end, Rows),
    Page = page(arizona_datatable, #{rows => Stream}),
    ok = begin_trace(Config, ~"page"),
    [Tracer] = tracers_of(Page),
    ok = sys:suspend(Tracer),
    _ = event(Page, ~"page", ~"add_row"),
    {messages, Messages} = erlang:process_info(Tracer, messages),
    ?assert(length(Messages) > 3),
    ?assert(erts_debug:flat_size(Messages) < 2_000),
    ok = sys:resume(Tracer).

crash_report_hides_the_events(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    {ok, _, _, _} = arizona_live:handle_event(
        Page, ~"traced", ~"inc", #{~"password" => ~"hunter2-secret"}
    ),
    has(read(Config, ~"traced"), [~"hunter2-secret"]),
    [Tracer] = tracers_of(Page),
    Status = io_lib:format("~tp", [sys:get_status(Tracer)]),
    ?assertEqual(nomatch, string:find(Status, "hunter2-secret")).

hook_effects_are_told(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    _ = event(Page, ~"traced", ~"reset"),
    _ = arizona_live:navigate(Page, arizona_traced, #{}, [], [{arizona_traced, add_effect}]),
    _ = event(Page, ~"traced", ~"inc"),
    Text = read(Config, ~"traced"),
    has(Text, [~"effects of the hooks:\n    reload", ~"effects:\n    set_title"]).

drain_is_told(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    Page ! {arizona_drain, erlang:monotonic_time(millisecond) + 60_000},
    has(read(Config, ~"traced"), [~"drain of <<\"traced\">>", ~"changed: label"]).

%% A key that the handler took away changed what its readers show.
removed_binding_is_told(Config) ->
    Page = page(arizona_removed_binding, #{}),
    ok = begin_trace(Config, ~"root"),
    _ = event(Page, ~"root", ~"drop"),
    [Event] = events(read(Config, ~"root")),
    has(Event, [~"changed: note", ~"attribute title  reads note"]).

%% A handler without `handle_info/2` drops a message. What ends the page later is not that
%% message's doing.
unhandled_message_is_done_with(Config) ->
    Page = page(arizona_no_info_root, #{}),
    ok = begin_trace(Config, ~"noinfo"),
    Page ! hello,
    [Message] = events(read(Config, ~"noinfo")),
    has(Message, [~"message: hello", ~"the handler has no handle_info/2"]),
    ok = lose_page(Page),
    [_, End] = events(read(Config, ~"noinfo")),
    has(End, [~"the page's process ended", ~"stopped_by_the_test"]).

%% An id that is no text, an effect that does not exist: the kind of mistake this is for.
odd_names_do_not_end_the_trace(Config) ->
    Page = page(#{child => <<255, "kid">>}),
    ok = begin_trace(Config, ~"traced"),
    {ok, _, [_], _} = event(Page, ~"traced", ~"odd_effect"),
    _ = event(Page, ~"traced", ~"to_child"),
    Text = read(Config, ~"traced"),
    ?assertMatch([_, _], events(Text)),
    ?assertEqual(Text, unicode:characters_to_binary(Text)),
    has(Text, [~"unknown effect 99", ~"in view <<\""]).

template_without_lines_is_read(Config) ->
    Page = page(arizona_handmade, #{}),
    ok = begin_trace(Config, ~"handmade"),
    _ = event(Page, ~"handmade", ~"inc"),
    [Event] = events(read(Config, ~"handmade")),
    has(Event, [
        ~"changed: count",
        ~"slots that read it:\n    0  reads count",
        ~"attribute title  reads",
        ~"    rendered once"
    ]).

%% However much there is of anything else, what the process died of is there.
long_lists_are_cut_after_what_matters(Config) ->
    Page = page(arizona_handmade, #{slots => 300}),
    ok = begin_trace(Config, ~"handmade"),
    _ = event(Page, ~"handmade", ~"inc"),
    [Event] = events(read(Config, ~"handmade")),
    has(Event, [~"ops:", ~"(290 more)", ~"(280 more)"]),
    Fields = #{integer_to_binary(N) => binary:copy(~"x", 1_000) || N <- lists:seq(1, 25)},
    ok = crash(Page, ~"handmade", ~"boom", Fields),
    [_, Crash] = events(read(Config, ~"handmade")),
    has(Crash, [~"the process ended:", ~"boom_of_a_handler", ~"payload: "]).

%% Each part of an event's text has its limit: the name, the payload, the changed keys, a
%% line, the lines of a list and the crash. So none takes the room of another.
event_text_is_bounded(Config) ->
    Page = page(arizona_handmade, #{slots => 300}),
    ok = begin_trace(Config, ~"handmade"),
    Name = <<"noisy", (binary:copy(~"n", 5_000))/binary>>,
    Big = #{~"n" => lists:seq(1, 10_000), ~"big" => 1 bsl 100_000},
    {ok, _, _, _} = arizona_live:handle_event(Page, ~"handmade", Name, Big),
    [Event] = events(read(Config, ~"handmade")),
    [Title | Lines] = lines(Event),
    ?assert(string:length(Title) =< 220),
    ?assertMatch(
        [<<"  payload: ", _/binary>>, <<"  changed: ", _/binary>>],
        [L || L <- Lines, string:length(L) > 110]
    ),
    [Payload, Changed | _] = Lines,
    ?assert(string:length(Payload) =< 520),
    ?assert(string:length(Changed) =< 320),
    has(Event, [~"effects:", ~"(20 more)", ~"ops:", ~"(290 more)", ~"(280 more)"]),
    has(Event, [~"slots that read it:"]),
    ok = crash(Page, ~"handmade", <<"boom", Name/binary>>, Big),
    [_, Crash] = events(read(Config, ~"handmade")),
    has(Crash, [~"the process ended:", ~"boom_of_a_handler", ~"payload: "]),
    ?assert(string:length(Crash) =< 2_100).

%% Events come faster than anyone reads, on a page with many slots: they are recorded, and
%% no more is kept of them than is shown.
burst_is_kept_up_with(Config) ->
    [
        begin
            Page = page(arizona_handmade, #{slots => Slots}),
            Args = #{~"view_id" => ~"handmade", ~"pid" => text(Page)},
            {reply, _, _} = call(Config, Args),
            _ = [event(Page, ~"handmade", ~"inc") || _ <- lists:seq(1, Count)],
            {reply, Text, _} = call(Config, Args),
            Events = events(Text),
            ?assertEqual(50, length(Events)),
            has(lists:last(Events), [<<"#", (integer_to_binary(Count))/binary, " ">>])
        end
     || {Slots, Count} <:- [{100, 1_500}, {3_000, 60}]
    ].

%% Names that no page of ours would have, but any client can send: written in full before
%% they are cut they would take the tracer's memory, and a mark is a character as well.
extreme_names_are_cut(Config) ->
    Marks = <<"e", (binary:copy(~"\x{301}", 20_000))/binary>>,
    Page = page(#{child => Marks}),
    ok = begin_trace(Config, ~"traced"),
    ok = crash(Page, ~"traced", binary:copy(~"n", 2_000_000)),
    Next = page(#{child => Marks}),
    [Named] = events(read(Config, ~"traced")),
    has(Named, [~"event <<\"nnn", ~"the process ended:"]),
    ok = begin_trace(Config, ~"traced"),
    _ = event(Next, ~"traced", ~"to_child"),
    [Marked] = events(read(Config, ~"traced")),
    has(Marked, [~" in view e"]),
    ?assert(length(unicode:characters_to_list(Marked)) < 3_000).

%% A slot can read any number of keys, and the last events keep their slots.
reads_of_a_slot_are_cut(Config) ->
    Page = page(arizona_handmade, #{reads => 5_000}),
    ok = begin_trace(Config, ~"handmade"),
    [Tracer] = tracers_of(Page),
    %% Each is recorded before the next, so that only what is kept counts.
    ok = lists:foreach(
        fun(_) ->
            _ = event(Page, ~"handmade", ~"inc"),
            read(Config, ~"handmade")
        end,
        lists:seq(1, 60)
    ),
    ?assertEqual(50, length(events(read(Config, ~"handmade")))),
    true = erlang:garbage_collect(Tracer),
    {total_heap_size, Words} = erlang:process_info(Tracer, total_heap_size),
    ?assert(Words < 200_000).

%% The page ends while a read waits for what is under way: the read has its answer, and
%% with it the trace is at its end.
waiting_reader_hears_of_the_end(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    _ = event(Page, ~"traced", ~"inc"),
    [Tracer] = tracers_of(Page),
    Ended = erlang:monitor(process, Tracer),
    ok = sys:suspend(Tracer),
    {Reader, Ref} = spawn_monitor(fun() -> exit({read, arizona_dev_tracer:read(Tracer, 0)}) end),
    ok = wait_until(fun() ->
        holds(Tracer, fun
            ({'$gen_call', _, {read, 0}}) -> true;
            (_) -> false
        end)
    end),
    ok = lose_page(Page),
    ok = wait_until(fun() ->
        holds(Tracer, fun
            ({'DOWN', _, process, P, _}) -> P =:= Page;
            (_) -> false
        end)
    end),
    ok = sys:resume(Tracer),
    receive
        {'DOWN', Ref, process, Reader, Read} ->
            {read, {ok, Text, true}} = Read,
            has(Text, [~"event <<\"inc\">>", ~"stopped_by_the_test"])
    after 5_000 -> ct:fail(no_answer)
    end,
    receive
        {'DOWN', Ended, process, Tracer, Reason} -> ?assertEqual({shutdown, read}, Reason)
    after 5_000 -> ct:fail(still_tracing)
    end.

%% A read that gave up must not leave a tracer that nobody knows.
given_up_tracer_is_ended(Config) ->
    Page = page(#{}),
    Session = proplists:get_value(session, Config),
    ok = begin_trace(Config, ~"traced"),
    [Tracer] = tracers_of(Page),
    ok = lose(Tracer, fun() ->
        ok = gen_server:call(arizona_dev_trace, {drop, Session, Page, Tracer}, 5_000)
    end),
    has(read(Config, ~"traced"), [~"tracing"]).

%% A call it doesn't know fails with its state in the stack, payloads included. No dev MCP
%% route is mounted here, so the log hides values.
unknown_call_hides_the_payload(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    {ok, _, _, _} = arizona_live:handle_event(
        Page, ~"traced", ~"inc", #{~"password" => ~"hunter2-secret"}
    ),
    _ = read(Config, ~"traced"),
    [Tracer] = tracers_of(Page),
    ok = arizona_dev_log:install(),
    ok = lose(Tracer, fun() -> ?assertExit(_, gen_server:call(Tracer, nonsense, 5_000)) end),
    {ok, Entries, _} = arizona_dev_log:tail(#{count => 1000}),
    ?assertEqual(nomatch, binary:match(iolist_to_binary(Entries), ~"hunter2-secret")).

%% What is no list of effects, and a reason that only looks like a stack.
wrong_returns_are_shown(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    ok =
        try event(Page, ~"traced", ~"no_list") of
            _ -> ok
        catch
            exit:_ -> ok
        end,
    has(read(Config, ~"traced"), [~"effects: not a list:"]),
    Next = page(#{child => ~"kid"}),
    ok = begin_trace([{session, self()}], ~"kid"),
    ok = crash(Next, ~"kid", ~"odd_exit"),
    has(read([{session, self()}], ~"kid"), [~"the process ended:", ~"{data,[{1,2,3,4}]}"]).

only_the_last_events_are_kept(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    _ = [event(Page, ~"traced", ~"reset") || _ <- lists:seq(1, 53)],
    Events = events(read(Config, ~"traced")),
    ?assertEqual(50, length(Events)),
    ?assertMatch(<<"#4 ", _/binary>>, hd(Events)).

%% An event is kept as its text, so a payload is let go: not even a small part of a large
%% request holds on to it.
payloads_are_not_kept(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    [Tracer] = tracers_of(Page),
    Send = fun(N) ->
        <<Part:100/binary, _/binary>> = binary:copy(<<N>>, 5_000_000),
        _ = arizona_live:handle_event(Page, ~"traced", ~"reset", #{~"part" => Part})
    end,
    ok = lists:foreach(Send, lists:seq(1, 20)),
    ?assertEqual(20, length(events(read(Config, ~"traced")))),
    true = erlang:garbage_collect(Tracer),
    {binary, Held} = erlang:process_info(Tracer, binary),
    ?assert(lists:sum([Size || {_, Size, _} <:- Held]) < 5_000_000).

too_much_memory_ends_it(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    [Tracer] = tracers_of(Page),
    Big = #{~"big" => lists:seq(1, 5_000_000)},
    ok = lose(Tracer, fun() ->
        arizona_live:handle_event(Page, ~"traced", ~"reset", Big)
    end),
    {error, Message, _} = call(Config, #{~"view_id" => ~"traced"}),
    has(Message, [~"used_too_much_memory"]).

%% The traced functions are private. One that is gone is said at the start, not found out
%% from a record that stays empty.
missing_function_is_refused(Config) when is_list(Config) ->
    in_a_node_of_its_own(misses_a_function).

misses_a_function() ->
    _ = page(#{}),
    ok = load_diff(empty_diff()),
    {error, Message, _} = call([{session, self()}], #{~"view_id" => ~"traced"}),
    has(Message, [~"can't trace", ~"diff_dynamics_v"]).

read_puts_the_idle_end_off(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    [Tracer] = tracers_of(Page),
    Old = timers(Tracer),
    _ = read(Config, ~"traced"),
    _ = [Tracer ! {timeout, Ref, idle} || Ref <- Old],
    has(read(Config, ~"traced"), [~"(no event)"]).

session_monitor_is_taken_back(Config) ->
    Page = page(#{}),
    Session = proplists:get_value(session, Config),
    {monitored_by, Before} = erlang:process_info(Session, monitored_by),
    [
        begin
            ok = arizona_dev_trace:start(Session, ~"traced", Page),
            ok = arizona_dev_trace:stop(Session, Page)
        end
     || _ <- lists:seq(1, 5)
    ],
    ?assertEqual({monitored_by, Before}, erlang:process_info(Session, monitored_by)).

old_cursor_hides_nothing(Config) ->
    Page = page(#{}),
    {reply, Started, _} = call(Config, #{~"view_id" => ~"traced"}),
    has(Started, [~"[cursor: 0 "]),
    _ = event(Page, ~"traced", ~"inc"),
    {reply, Text, _} = call(Config, #{~"view_id" => ~"traced", ~"since" => 9}),
    ?assertMatch([_], events(Text)).

%% The page's process is one, whichever of its views is named.
lost_trace_is_replaced_under_another_id(Config) ->
    Page = page(#{child => ~"kid"}),
    Session = proplists:get_value(session, Config),
    ok = begin_trace(Config, ~"traced"),
    {monitored_by, Before} = erlang:process_info(Session, monitored_by),
    [Tracer] = tracers_of(Page),
    ok = lose(Tracer, fun() -> exit(Tracer, kill) end),
    ok = begin_trace(Config, ~"kid"),
    ?assertEqual({monitored_by, Before}, erlang:process_info(Session, monitored_by)).

%% A reader that saw its tracer end must not end the one another call has started since.
late_reader_leaves_the_next_trace(Config) ->
    Page = page(#{}),
    Session = proplists:get_value(session, Config),
    ok = begin_trace(Config, ~"traced"),
    ok = gen_server:call(arizona_dev_trace, {drop, Session, Page, self()}, 5_000),
    _ = event(Page, ~"traced", ~"inc"),
    ?assertMatch([_], events(read(Config, ~"traced"))).

%% A fault of the tracer's own is logged without what it held, where the log hides values.
crash_in_the_text_hides_the_payload(Config) ->
    Page = page(#{}),
    ok = begin_trace(Config, ~"traced"),
    {ok, _, _, _} = arizona_live:handle_event(
        Page, ~"traced", ~"inc", #{~"password" => ~"hunter2-secret"}
    ),
    _ = read(Config, ~"traced"),
    [Tracer] = tracers_of(Page),
    ok = arizona_dev_log:install(),
    %% A message no trace sends: the ops are no list, so writing them as text fails, and
    %% Erlang puts what they are into the error.
    ok = lose(Tracer, fun() ->
        Tracer ! {trace, Page, call, mfa, {event, ~"traced", arizona_traced, ~"inc", #{}}},
        Tracer ! {trace, Page, call, mfa, {ops, ~"hunter2-secret"}}
    end),
    {ok, Entries, _} = arizona_dev_log:tail(#{count => 1000}),
    Log = iolist_to_binary(Entries),
    ?assertMatch({_, _}, binary:match(Log, ~"arizona_dev_tracer")),
    ?assertEqual(nomatch, binary:match(Log, ~"hunter2-secret")).

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

page(Bindings) ->
    page(arizona_traced, Bindings).

%% Unlinked, so that a crash of the page is not the testcase's. Its transport is this
%% process, whose end ends it.
page(Handler, Bindings) ->
    {ok, Page} = arizona_live:start_link(Handler, Bindings, self(), []),
    true = erlang:unlink(Page),
    _ = arizona_live:navigate(Page, Handler, Bindings, [], [{arizona_traced, refuse}]),
    Page.

event(Page, ViewId, Event) ->
    arizona_live:handle_event(Page, ViewId, Event, #{}).

crash(Page, ViewId, Event) ->
    crash(Page, ViewId, Event, #{}).

crash(Page, ViewId, Event, Payload) ->
    Ref = erlang:monitor(process, Page),
    ?assertExit(_, arizona_live:handle_event(Page, ViewId, Event, Payload)),
    receive
        {'DOWN', Ref, process, Page, _} -> ok
    after 5_000 -> ct:fail(still_alive)
    end.

call(Config, Args) ->
    Ctx = #{token => undefined, to => undefined, session => proplists:get_value(session, Config)},
    arizona_dev_mcp:handle_tool(~"trace_view", Args, Ctx, #{}).

begin_trace(Config, ViewId) ->
    has(read(Config, ViewId), [~"tracing"]).

read(Config, ViewId) ->
    {reply, Text, _} = call(Config, #{~"view_id" => ViewId}),
    Text.

%% Each event's own lines.
events(Text) ->
    case
        re:run(Text, ~"(?ms)^#[0-9]+ .*?(?=^#[0-9]|^\\[cursor)", [global, {capture, all, binary}])
    of
        {match, Found} -> [Event || [Event] <:- Found];
        nomatch -> []
    end.

has(Text, Parts) ->
    ?assertEqual([], [Part || Part <- Parts, binary:match(Text, Part) =:= nomatch], Text),
    ok.

after_text(Text, Start) ->
    [_, Rest] = binary:split(Text, Start),
    Rest.

count(Text, Part) ->
    length(binary:matches(Text, Part)).

text(Pid) ->
    list_to_binary(pid_to_list(Pid)).

tracers() ->
    {links, Links} = erlang:process_info(whereis(arizona_dev_trace), links),
    [Pid || Pid <- Links, is_pid(Pid), Pid =/= whereis(arizona_sup)].

tracers_of(Page) ->
    {monitored_by, Pids} = erlang:process_info(Page, monitored_by),
    [Pid || Pid <- tracers(), lists:member(Pid, Pids)].

%% Its end is told to `arizona_dev_trace` by an exit signal. A call after the monitor's
%% message finds it handled, since the link was there before.
lose(Tracer, Fun) ->
    Ref = erlang:monitor(process, Tracer),
    _ = Fun(),
    receive
        {'DOWN', Ref, process, Tracer, _} -> ok
    after 5_000 -> ct:fail(still_tracing)
    end,
    ok = wait_until(fun() -> not lists:member(Tracer, tracers()) end).

in_a_node_of_its_own(Case) ->
    %% Each `-pa` puts its path ahead of the ones before.
    Paths = lists:append([["-pa", Path] || Path <- lists:reverse(code:get_path())]),
    {ok, Peer, _} = peer:start_link(#{connection => standard_io, args => Paths}),
    try
        ok = peer:call(Peer, ?MODULE, run_here, [Case], 60_000)
    after
        peer:stop(Peer)
    end.

run_here(Case) ->
    {ok, _} = application:ensure_all_started(arizona),
    case Case of
        reloads_code -> reloads_code();
        misses_a_function -> misses_a_function()
    end.

load_diff(Beam) ->
    _ = code:purge(arizona_diff),
    {module, arizona_diff} = code:load_binary(arizona_diff, "arizona_diff.erl", Beam),
    ok.

empty_diff() ->
    Line = erl_anno:new(1),
    {ok, arizona_diff, Beam} = compile:forms([
        {attribute, Line, module, arizona_diff}, {attribute, Line, export, []}
    ]),
    Beam.

holds(Pid, Is) ->
    {messages, Messages} = erlang:process_info(Pid, messages),
    lists:any(Is, Messages).

lines(Text) ->
    binary:split(Text, ~"\n", [global]).

timers(Tracer) ->
    [Ref || Ref <- tuple_to_list(sys:get_state(Tracer)), is_reference(Ref)].

lose_page(Page) ->
    Ref = erlang:monitor(process, Page),
    true = exit(Page, stopped_by_the_test),
    receive
        {'DOWN', Ref, process, Page, _} -> ok
    after 5_000 -> ct:fail(still_alive)
    end.

wait_until(Fun) ->
    case Fun() of
        true -> ok;
        false -> wait_until(Fun)
    end.
