-module(arizona_dev_check).
-moduledoc """
Asks every page of this node for the dev MCP's `check_pages` tool, and tells in one answer
which crash, which a middleware step stops, and which slots a change doesn't reach.

Each page is asked as `arizona_dev_page` does. One that is rendered is then mounted in a live
process, as its WebSocket would, with this process for the socket: so one that crashes only
then is told too, up to the messages it sends itself as it mounts. Its view and the views
within are looked at as `arizona_dev_template` does, and the process is stopped, which runs
`unmount/1`.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([pages/3]).

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

%% The time for a page to answer, and again for its live process, and the time within which
%% the last is begun: together less than the minute an MCP request has.
-define(PART_MS, 8_000).
-define(WITHIN_MS, 40_000).
-define(MAX_CRASH, 1_500).
-define(MAX_LIST, 2_000).
-define(MAX_TEXT, 30_000).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Asks the pages of `Listeners`, each as `Asked` says but for its path: those of `Paths`, or
with `all` every page whose path has no parameter.
""".
-spec pages(Asked, Listeners, Paths) -> {ok, binary()} when
    Asked :: map(),
    Listeners :: [{Name :: atom(), Routes :: [term()]}],
    Paths :: all | [binary()].
pages(Asked, Listeners, Paths) ->
    {ToAsk, Open} = to_ask(Listeners, Paths),
    Answers = arizona_dev_apart:run_all(
        [fun() -> page(Asked#{path => Path}, Among) end || {_, Path, Among} <:- ToAsk],
        ?WITHIN_MS
    ),
    Checked = [{Shown, Answer} || {{Shown, _, _}, Answer} <:- lists:zip(ToAsk, Answers)],
    Told = [
        summary(Checked),
        crashes(Checked),
        [told(Shown, Answer) || {Shown, Answer} <:- Checked],
        unread([{Shown, Unread} || {Shown, #{unread := Unread}} <- Checked]),
        listed(~"can't tell what a change reaches (explain_template says why): ", [
            Shown
         || {Shown, #{is_unsure := true}} <- Checked
        ]),
        listed(~"200: ", [Shown || {Shown, Answer} <:- Checked, kind(Answer) =:= fine]),
        listed(~"not asked, as the path takes a value (give it in paths): ", Open),
        listed(~"not asked for want of time (give them in paths): ", [
            Shown
         || {Shown, not_begun} <- Checked
        ])
    ],
    {ok, cut(?MAX_TEXT, Told, ~"\n(cut here: ask fewer with paths)\n")}.

%% --------------------------------------------------------------------
%% Internal functions -- asking
%% --------------------------------------------------------------------

%% As `{Shown, Path, Listeners}`, the listener named where there are several.
to_ask(Listeners, all) ->
    Pages = [
        {is_plain(Declared), shown(Path, Name, Listeners), Path, [Listener]}
     || {Name, Routes} = Listener <:- Listeners,
        Declared <- arizona_dev_page:paths(Routes),
        Path <- [escape(Declared)]
    ],
    {
        [{Shown, Path, Among} || {true, Shown, Path, Among} <- Pages],
        [Shown || {false, Shown, _, _} <- Pages]
    };
to_ask(Listeners, Paths) ->
    {[{arizona_dev_tracer:name(Path), Path, Listeners} || Path <- Paths], []}.

shown(Path, _Name, [_]) -> Path;
shown(Path, Name, _Several) -> <<Path/binary, " on ", (atom_to_binary(Name))/binary>>.

is_plain(Path) ->
    [] =:=
        [S || <<C, _/binary>> = S <- binary:split(Path, ~"/", [global]), C =:= $: orelse C =:= $*].

%% A declared path as a browser sends it. What is escaped there stays so.
escape(Path) ->
    <<<<(escape_byte(C))/binary>> || <<C>> <= Path>>.

escape_byte(C) when C =< $\s; C >= 127 ->
    <<$%, (binary:encode_hex(<<C>>))/binary>>;
escape_byte(C) ->
    case lists:member(C, "?#\"<>\\^`{|}") of
        true -> <<$%, (binary:encode_hex(<<C>>))/binary>>;
        false -> <<C>>
    end.

%% Each part in a process of its own, as what the first leaves behind would meet the second.
page(Asked, Listeners) ->
    Ask = fun() -> arizona_dev_page:ask(Asked, Listeners) end,
    case arizona_dev_apart:run(~"the page", ?PART_MS, fun() -> short(Ask()) end) of
        {ok, #{status := Status, stopped := none} = Page} when Status >= 200, Status < 300 ->
            case arizona_dev_apart:run(~"its live process", ?PART_MS, fun() -> live(Page) end) of
                {ok, Live} -> maps:merge(Page, Live);
                {error, Message} -> Page#{unjudged => Message}
            end;
        {ok, Page} ->
            Page;
        {error, Message} ->
            #{failed => Message}
    end.

%% Without the page, which can be large, but for a crash.
short({ok, #{steps := Steps, status := Status, headers := Headers, body := Body} = Page}) ->
    Short = (maps:with([handler, on_mount, bindings, status], Page))#{
        stopped => hd([Step || {Step, halted} <- Steps] ++ [none]),
        locations => [To || {~"location", To} <- Headers]
    },
    case Short of
        #{stopped := none} when Status >= 500 -> {ok, Short#{crash => iolist_to_binary(Body)}};
        #{} -> {ok, Short}
    end;
short({error, Message}) ->
    {error, Message}.

%% The page in a live process, whose transport this one is. It is asked for its state behind
%% the messages it sent itself as it mounted.
live(#{handler := Handler, on_mount := OnMount, bindings := Bindings}) ->
    _ = process_flag(trap_exit, true),
    {ok, Live} = arizona_live:start_link(Handler, Bindings, self(), OnMount),
    ok = arizona_dev_apart:guard(Live),
    try arizona_live:mount(Live) of
        {ok, _ViewId, _Observed} -> mounted(Live, Handler)
    catch
        exit:_ -> ended(Live, mounting)
    end.

mounted(Live, Handler) ->
    try
        #{bindings := Root, views := Views} = state(Live),
        Within = [{H, B} || _ := #{handler := H, bindings := B} <- Views],
        Found = arizona_utf8:with_connection(Live, fun() ->
            [found(H, B) || {H, B} <:- [{Handler, Root} | Within]]
        end),
        %% Once more behind what came meanwhile, so that an end from here on is of the leaving.
        #{} = state(Live),
        #{
            unread => lists:usort(lists:append([Unread || {Unread, _} <:- Found])),
            is_unsure => lists:any(fun({_, IsUnsure}) -> IsUnsure end, Found)
        }
    of
        Looked -> {ok, maps:merge(Looked, left(Live))}
    catch
        exit:_ -> ended(Live, mounted)
    end.

%% The time a page has is this process's own, longer than the one of a call.
state(Live) ->
    try
        arizona_live:view_state(Live)
    catch
        exit:{timeout, _} -> state(Live)
    end.

%% Closed as by a browser that goes: `unmount/1` runs, and can crash.
left(Live) ->
    try arizona_live:stop(Live) of
        ok -> #{}
    catch
        exit:_ ->
            case ended(Live, leaving) of
                {ok, Crash} -> Crash;
                {error, Message} -> #{unjudged => Message}
            end
    end.

%% By the process's own reason: a call to one that is gone has none.
ended(Live, When) ->
    receive
        {'EXIT', Live, killed} ->
            {error, ~"its live process took too much memory, and was stopped"};
        {'EXIT', Live, Reason} ->
            case {When, is_meant(Reason)} of
                %% Whatever the reason, a browser's socket closes as on a crash.
                {mounting, _} -> {ok, #{crash_live => arizona_dev_tracer:crash_text(Reason)}};
                {_, true} -> {ok, #{}};
                {mounted, false} -> {ok, #{crash_live => arizona_dev_tracer:crash_text(Reason)}};
                {leaving, false} -> {ok, #{crash_left => arizona_dev_tracer:crash_text(Reason)}}
            end
    after infinity -> {ok, #{}}
    end.

%% How a page ends that ends itself, as by `arizona_live:disconnect/2`.
is_meant(normal) -> true;
is_meant(shutdown) -> true;
is_meant({shutdown, _}) -> true;
is_meant(_Reason) -> false.

%% A fault in looking is no fault of the page.
found(Handler, Bindings) ->
    Render = fun(Given) -> arizona_stateful:call_render(Handler, Given) end,
    try
        arizona_dev_template:unread(Render, Bindings)
    catch
        _:_ -> {[], true}
    end.

%% --------------------------------------------------------------------
%% Internal functions -- text
%% --------------------------------------------------------------------

kind(not_begun) -> not_begun;
kind(#{failed := _}) -> failed;
kind(#{crash := _}) -> failed;
kind(#{crash_live := _}) -> failed;
kind(#{crash_left := _}) -> failed;
kind(#{unjudged := _}) -> unjudged;
kind(#{status := 200, stopped := none}) -> fine;
kind(#{}) -> other.

summary(Checked) ->
    Kinds = [kind(Answer) || {_, Answer} <:- Checked],
    f("~b pages asked, ~b failed~n", [
        length([K || K <- Kinds, K =/= not_begun]), length([K || K <- Kinds, K =:= failed])
    ]).

%% Each crash once, with the pages it is on.
crashes(Checked) ->
    Crashes = [{crash(Answer), Shown} || {Shown, Answer} <:- Checked, kind(Answer) =:= failed],
    [
        [
            listed([Title, ~": "], [Shown || {C, Shown} <:- Crashes, C =:= Crash]),
            first_lines(Text)
        ]
     || {Title, Text} = Crash <:- lists:usort([C || {C, _} <:- Crashes])
    ].

crash(#{failed := Message}) -> {~"failed", Message};
crash(#{crash := Text}) -> {~"500", Text};
crash(#{crash_live := Text}) -> {~"crashes as it connects", Text};
crash(#{crash_left := Text}) -> {~"crashes as it is left", Text}.

%% The sentence and the frames next to it.
first_lines(Text) ->
    Lines = binary:split(cut(?MAX_CRASH, Text, ~"..."), ~"\n", [global, trim_all]),
    [[~"    ", string:trim(Line), $\n] || Line <- lists:sublist(Lines, 6)].

told(Shown, Answer) ->
    case kind(Answer) of
        unjudged ->
            #{status := Status, unjudged := Message} = Answer,
            f("~ts  ~b, but ~ts~n", [Shown, Status, Message]);
        other ->
            #{status := Status, handler := Handler, stopped := Step, locations := To} = Answer,
            [
                f("~ts  ~b  ~tp", [Shown, Status, Handler]),
                [[~"  to ", arizona_dev_tracer:name(Location)] || Location <- To],
                [[~"  stopped by ", arizona_dev_page:step_name(Step)] || Step =/= none],
                $\n
            ];
        _ToldElsewhere ->
            []
    end.

%% Each once, as one view can be on many pages.
unread(Pages) ->
    Found = lists:usort(lists:append([Unread || {_, Unread} <:- Pages])),
    [
        ~"slots that use a binding they don't read with ?get, so a change of it stays unseen:\n"
     || Found =/= []
    ] ++ [unread_line(Slot, Pages) || Slot <- Found].

unread_line({Loc, Attr, Keys} = Slot, Pages) ->
    listed(
        [
            ~"  ",
            arizona_dev_template:title(Loc, Attr),
            arizona_dev_tracer:line(arizona_dev_tracer:keys(Keys)),
            ~"  on "
        ],
        [Shown || {Shown, Unread} <:- Pages, lists:member(Slot, Unread)]
    ).

listed(_Label, []) ->
    [];
listed(Label, Paths) ->
    Mark = f("... (~b in all)", [length(Paths)]),
    [Label, cut(?MAX_LIST, lists:join(~", ", Paths), Mark), $\n].

f(Format, Args) ->
    io_lib:format(Format, Args).

cut(Max, Chardata, Mark) ->
    <<Text/binary>> = unicode:characters_to_binary(Chardata),
    case byte_size(Text) > Max of
        true -> unicode:characters_to_binary([whole(binary:part(Text, 0, Max)), Mark]);
        false -> Text
    end.

%% Without a character that the cut went through.
whole(Part) ->
    case unicode:characters_to_binary(Part) of
        {incomplete, Whole, _Rest} -> Whole;
        Part -> Part
    end.
