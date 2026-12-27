-module(arizona_utf8_SUITE).
-include_lib("stdlib/include/assert.hrl").

%% Every render target writes UTF-8, but a binary is emitted as the bytes it
%% holds, and checking each one on the render path was measured too expensive.
%% The contract is enforced where it costs nothing: a compile-time warning for the
%% usual source (a non-ASCII `<<"...">>` that is not a folded template static), a
%% named `non_utf8_render` where a JSON encoder already refused the bytes, and on a
%% listener serving a reload route a once-per-response check that locates the
%% template line.

-define(RELOAD_URL, ~"/arizona/reload").

-export([names_the_byte_when_the_scan_is_paused/1]).
-export([all/0]).
-export([groups/0]).
-export([warns_latin1_literal_outside_template_statics/1]).
-export([warns_latin1_literal_in_unfolded_list/1]).
-export([warns_latin1_literal_once/1]).
-export([no_warning_for_utf8_ascii_or_byte_literals/1]).
-export([folded_statics_render_utf8_at_ssr_and_in_diff/1]).
-export([json_ssr_names_non_utf8_at_its_line/1]).
-export([json_command_prop_names_non_utf8/1]).
-export([refuse_renames_only_the_encoder_utf8_error/1]).
-export([chardata_wrapping_non_utf8_binary/1]).
-export([format_error_names_the_byte_and_the_fix/1]).
-export([to_bin_matches_the_classify_first_reference/1]).
-export([escape_classifies_a_value_once/1]).
-export([unchecked_http_serves_bytes_as_they_are/1]).
-export([checked_render_locates_every_shape/1]).
-export([reload_http_serves_the_located_crash_report/1]).
-export([reload_http_passes_valid_utf8/1]).
-export([reload_http_mounts_once/1]).
-export([checked_render_matches_unchecked_bytes/1]).
-export([effect_command_names_non_utf8/1]).
-export([checked_child_restricted_key_error_matches_unchecked/1]).
-export([connect_frame_failure_log_names_the_view/1]).
-export([socket_frame_failure_is_named/1]).
-export([reload_socket_frame_failure_is_located/1]).
-export([layout_value_is_refused_with_its_place_in_the_document/1]).
-export([locate_live_without_a_live_process_keeps_the_error/1]).
-export([reload_socket_child_failure_is_located_in_the_child/1]).
-export([reload_socket_failure_no_view_holds_keeps_the_error/1]).

all() ->
    [{group, contract}, {group, global}].

groups() ->
    [
        {contract, [parallel], [
            names_the_byte_when_the_scan_is_paused,
            warns_latin1_literal_outside_template_statics,
            warns_latin1_literal_in_unfolded_list,
            warns_latin1_literal_once,
            no_warning_for_utf8_ascii_or_byte_literals,
            folded_statics_render_utf8_at_ssr_and_in_diff,
            json_ssr_names_non_utf8_at_its_line,
            json_command_prop_names_non_utf8,
            refuse_renames_only_the_encoder_utf8_error,
            chardata_wrapping_non_utf8_binary,
            format_error_names_the_byte_and_the_fix,
            to_bin_matches_the_classify_first_reference,
            effect_command_names_non_utf8,
            checked_child_restricted_key_error_matches_unchecked
        ]},
        %% Sequential: these toggle the reload signal (the `arizona_reload_url`
        %% persistent_term), set a global call-count trace pattern, or add a
        %% logger handler.
        {global, [], [
            escape_classifies_a_value_once,
            unchecked_http_serves_bytes_as_they_are,
            checked_render_locates_every_shape,
            reload_http_serves_the_located_crash_report,
            reload_http_passes_valid_utf8,
            reload_http_mounts_once,
            checked_render_matches_unchecked_bytes,
            socket_frame_failure_is_named,
            connect_frame_failure_log_names_the_view,
            reload_socket_frame_failure_is_located,
            layout_value_is_refused_with_its_place_in_the_document,
            locate_live_without_a_live_process_keeps_the_error,
            reload_socket_child_failure_is_located_in_the_child,
            reload_socket_failure_no_view_holds_keeps_the_error
        ]}
    ].

-define(VIEW, arizona_non_utf8_view).

%% `unicode:characters_to_binary/1` hands back what follows the bad byte as a list when the
%% scheduler pauses it there, which spending most of the process's time slice first brings
%% about: at some point of the sweep the slice ends within the scan.
names_the_byte_when_the_scan_is_paused(Config) when is_list(Config) ->
    Bin = <<(binary:copy(~"a", 63))/binary, 193, 32>>,
    Spend = fun(Reductions) -> erlang:yield() andalso erlang:bump_reductions(Reductions) end,
    Sweep = lists:seq(3900, 4000),
    ?assert(
        lists:any(
            fun(Spent) ->
                true = Spend(Spent),
                is_list(element(3, unicode:characters_to_binary(Bin)))
            end,
            Sweep
        )
    ),
    [
        ?assertError({non_utf8_render, 193, 63}, begin
            true = Spend(Spent),
            arizona_utf8:refuse(Bin, unexpected_end, [])
        end)
     || Spent <- Sweep
    ].

%% --------------------------------------------------------------------
%% Compile time
%% --------------------------------------------------------------------

%% The literal lines marked `warn` hold a bare non-ASCII `<<"...">>` whose bytes
%% reach the output (or a comparison) as Latin-1: outside any template, a `?get`
%% default, a conditional branch value, a hoisted variable inlined into a slot, a
%% `?raw` payload, a `?stateless` prop. The folded statics on the line marked
%% `static` are not warned about: the transform encodes those as UTF-8.
warns_latin1_literal_outside_template_statics(Config) when is_list(Config) ->
    Lines = [
        ~"-module(arizona_utf8_warn_probe).",
        ~"-include(\"arizona_stateful.hrl\").",
        ~"-export([mount/1, render/1, handle_event/3, title/0]).",
        ~"mount(Bindings) ->",
        ~"    {#{id => maps:get(id, Bindings, ~\"w\"), t => <<\"Ação\">>}, #{}}. %% warn",
        ~"render(Bindings) ->",
        ~"    Hoisted = <<\"içado\">>, %% warn",
        ~"    ?html({'div', [{id, ?get(id)}], [",
        ~"        {p, [{title, <<\"atributo é\">>}], [<<\"café\">>]}, %% static",
        ~"        {p, [], [?get(x, <<\"padrão\">>)]}, %% warn",
        ~"        case ?get(y, a) of a -> <<\"ramo é\">>; _ -> ~\"\" end, %% warn",
        ~"        Hoisted,",
        ~"        ?raw(<<\"<b>é</b>\">>), %% warn",
        ~"        ?stateless(fun child/1, #{t => <<\"prop é\">>}) %% warn",
        ~"    ]}).",
        ~"child(Bindings) -> ?html({i, [], [?get(t)]}).",
        ~"handle_event(_E, _P, B) -> {B#{t => <<\"novo ü\">>}, #{}, []}. %% warn",
        ~"title() -> <<\"Ação\">>. %% warn"
    ],
    {ok, Warnings} = compile_probe(Config, Lines),
    ?assertEqual(marked_lines(Lines, ~"%% warn"), warned_lines(Warnings)),
    Msg = arizona_parse_transform:format_error(latin1_binary_literal),
    [
        ?assertNotEqual(nomatch, string:find(Msg, Part), Part)
     || Part <- [
            "non-ASCII binary literal is encoded as latin1; write ~\"...\" or <<\"...\"/utf8>>",
            "<<16#89, \"PNG\">>",
            "<<\"\\351\":8>>"
        ]
    ],
    %% The bytes the warning's own spellings stand for: \x89 P N G \r \n \x1a \n.
    ?assertEqual(<<"\x89PNG\r\n\x1a\n">>, <<16#89, "PNG\r\n", 16#1A, "\n">>),
    %% Written as escaped strings they still warn: the warning has no opt-out, and
    %% its text is what names the spellings that do not.
    Bytes = [
        ~"-module(arizona_utf8_bytes_probe).",
        ~"-include(\"arizona_stateless.hrl\").",
        ~"-export([png/0, e/0]).",
        ~"png() -> <<\"\\x89PNG\\r\\n\\x1a\\n\">>. %% warn",
        ~"e() -> <<\"\\351\">>. %% warn"
    ],
    {ok, BytesWarnings} = compile_probe(Config, Bytes),
    ?assertEqual(marked_lines(Bytes, ~"%% warn"), warned_lines(BytesWarnings)).

%% A literal list folds only as a whole. Probing one walks its binaries before a
%% later dynamic (or the raw-text rule) gives up on it, and that probe must not
%% count them as folded: the list stays a runtime value carrying Latin-1 bytes.
%% The lines marked `static` fold whole, or (holding a `?raw` block) compile as a
%% fragment whose binaries are template statics, and stay unwarned.
warns_latin1_literal_in_unfolded_list(Config) when is_list(Config) ->
    Lines = [
        ~"-module(arizona_utf8_list_probe).",
        ~"-include(\"arizona_stateless.hrl\").",
        ~"-export([render/1]).",
        ~"render(Bindings) ->",
        ~"    ?html({'div', [], [",
        ~"        {p, [], [[<<\"café \">>, ?get(x)]]}, %% warn",
        ~"        {p, [], [[?get(x), <<\"café \">>]]}, %% warn",
        ~"        {p, [], [[<<\"café \">>, ?raw(?get(x))]]}, %% static",
        ~"        {p, [{title, [<<\"atributo é\">>, ?get(x)]}], []}, %% warn",
        ~"        {p, [{title, [<<\"atributo é\">>, ?raw(?get(x))]}], []}, %% warn",
        ~"        {title, [], [[<<\"título é\">>, ~\"x\"]]}, %% warn",
        ~"        {p, [], [[<<\"lista é \">>, ~\"x\"]]}, %% static",
        ~"        {p, [{title, [<<\"atributo é \">>, ~\"x\"]}], []} %% static",
        ~"    ]})."
    ],
    {ok, Warnings} = compile_probe(Config, Lines),
    ?assertEqual(marked_lines(Lines, ~"%% warn"), warned_lines(Warnings)).

%% A module may name the transform beside the header that already does, so the
%% compiler runs it twice: the second run leaves the module as the first built it,
%% so each literal warns once and the compile-time attributes are written once.
warns_latin1_literal_once(Config) when is_list(Config) ->
    Lines = [
        ~"-module(arizona_utf8_twice_probe).",
        ~"-compile({parse_transform, arizona_parse_transform}).",
        ~"-include(\"arizona_stateless.hrl\").",
        ~"-export([render/1]).",
        ~"render(Bindings) ->",
        ~"    ?html({p, [{id, ?get(id)}, {az_click, arizona_js:push_event(~\"go\")}],",
        ~"        [?raw(<<\"é\">>)]}). %% warn"
    ],
    {ok, Warnings} = compile_probe(Config, Lines),
    ?assertEqual(
        marked_lines(Lines, ~"%% warn"),
        [L || {_File, Ws} <- Warnings, {{L, _Col}, _Mod, latin1_binary_literal} <- Ws]
    ),
    {ok, Mod, Bin} = compile_probe_binary(Config, "arizona_utf8_twice_probe"),
    {ok, {Mod, [{attributes, Attrs}]}} = beam_lib:chunks(Bin, [attributes]),
    ?assertEqual([[~"az-click"]], proplists:get_all_values(arizona_az_attrs, Attrs)).

no_warning_for_utf8_ascii_or_byte_literals(Config) when is_list(Config) ->
    Lines = [
        ~"-module(arizona_utf8_clean_probe).",
        ~"-include(\"arizona_stateless.hrl\").",
        ~"-export([render/1, data/0]).",
        ~"render(Bindings) ->",
        ~"    ?html({p, [{title, <<\"é\">>}], [<<\"café\">>, ?get(x, ~\"padrão\"),",
        ~"        <<\"utf é\"/utf8>>, <<\"ascii\">>, ~\"\"\"",
        ~"        triple é",
        ~"        \"\"\"]}).",
        ~"data() -> {~\"é\", ~b\"é\", <<\"é\"/utf8>>, <<\"ascii\">>,",
        ~"    <<233>>, <<\"a\", 16#E9>>, \"é\",",
        ~"    <<16#89, \"PNG\\r\\n\", 16#1A, \"\\n\">>, <<\"\\351\":8>>, <<\"é\":8>>}."
    ],
    ?assertEqual({ok, []}, compile_probe(Config, Lines)).

%% A non-ASCII literal that is a template static is folded as UTF-8 text, in
%% content and attribute values, and in a conditional branch's static content, so
%% it renders UTF-8 at SSR and ships UTF-8 in the diff. A charlist is chardata.
folded_statics_render_utf8_at_ssr_and_in_diff(Config) when is_list(Config) ->
    View = arizona_utf8_static_view,
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(View, #{bindings => #{open => true}})
    ),
    ?assert(is_binary(unicode:characters_to_binary(HTML))),
    [
        ?assertNotEqual(nomatch, binary:match(HTML, Part), Part)
     || Part <- [
            ~"title=\"atributo é\"",
            ~"café",
            ~"title=\"lista é\"",
            ~"ação",
            ~"class=\"ramo ü\"",
            ~"aberto ü"
        ]
    ],
    {ok, Pid} = arizona_live:start_link(View, #{}, undefined, []),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, ~"u8s", ~"open", #{}),
    Frame = iolist_to_binary(json:encode(Ops)),
    ?assertNotEqual(nomatch, binary:match(Frame, ~"aberto ü")),
    ?assertNotEqual(nomatch, binary:match(Frame, ~"ramo ü")),
    ok = gen_server:stop(Pid).

%% --------------------------------------------------------------------
%% Free renames on the failure paths
%% --------------------------------------------------------------------

%% `?json` escapes through the JSON encoder, which already refuses the bytes;
%% the refusal used to surface as the encoder's `unexpected_end`.
json_ssr_names_non_utf8_at_its_line(Config) when is_list(Config) ->
    Line = line_of(~"?get(label)"),
    [
        ?assertEqual(
            {Key, {arizona_loc, {?VIEW, Line}, {non_utf8_render, 16#E9, 3}}},
            {Key, raised(fun() -> arizona_render:render_to_iolist(?VIEW:json(Bindings)) end)}
        )
     || {Key, Bindings} <- [
            {text, #{label => ~"ok", text => latin1()}},
            {label, #{label => latin1(), text => ~"ok"}}
        ]
    ].

%% A command prop is a structured JSON value; the string nested in its payload
%% gets the same name.
json_command_prop_names_non_utf8(Config) when is_list(Config) ->
    ?assertEqual(
        {arizona_loc, {?VIEW, line_of(~"?get(cmd)")}, {non_utf8_render, 16#E9, 3}},
        raised(fun() -> arizona_render:render_to_iolist(?VIEW:json_cmd(#{cmd => latin1()})) end)
    ),
    ?assertError(
        {non_utf8_render, 16#E9, 3},
        arizona_json:render_attr(
            ~"on_tap", arizona_android:push_event(~"go", #{~"v" => [latin1()]})
        )
    ).

refuse_renames_only_the_encoder_utf8_error(Config) when is_list(Config) ->
    Term = #{~"o" => [[1, ~"az", <<"a", 255, "b">>]]},
    {Reason, ST} = caught(fun() -> json:encode(Term) end),
    ?assertError({non_utf8_render, 255, 1}, arizona_utf8:refuse(Term, Reason, ST)),
    %% Another failure keeps its own reason, even beside bad bytes.
    ?assertError(boom, arizona_utf8:refuse(Term, boom, [])),
    %% The encoder's reason with no bad bytes to name is not renamed either.
    ?assertError(unexpected_end, arizona_utf8:refuse(#{~"k" => ~"ok"}, unexpected_end, [])).

%% A list wrapping non-UTF-8 bytes is the same mistake as the binary alone, so it
%% gets the same name; an integer that is not a code point keeps
%% `bad_template_value`.
chardata_wrapping_non_utf8_binary(Config) when is_list(Config) ->
    ?assertError({non_utf8_render, 16#E9, 5}, arizona_template:to_bin([~"ab", latin1()])),
    ?assertError({bad_template_value, [$a, 16#110000]}, arizona_template:to_bin([$a, 16#110000])),
    ?assertEqual(~"日本 é", arizona_template:to_bin([~"日本", " é"])).

format_error_names_the_byte_and_the_fix(Config) when is_list(Config) ->
    {Reason, ST} =
        try
            arizona_utf8:refuse(latin1(), unexpected_end, [])
        catch
            error:R:S -> {R, S}
        end,
    ?assertEqual({non_utf8_render, 16#E9, 3}, Reason),
    [{arizona_utf8, _Fun, [Value], Info} | _] = ST,
    ?assertEqual(latin1(), Value),
    ?assertEqual(#{module => arizona_utf8}, proplists:get_value(error_info, Info)),
    Located = {arizona_loc, {my_view, 12}, Reason},
    Parts = [
        ~"not valid UTF-8",
        ~"16#E9 at offset 3",
        ~"<<99,97,102,233>>",
        ~"~\"...\"",
        ~"/utf8",
        ~"unicode:characters_to_binary"
    ],
    Missing = [
        {R, Part}
     || R <- [Reason, Located],
        Formatted <- [unicode:characters_to_binary(erl_error:format_exception(error, R, ST))],
        Part <- Parts,
        binary:match(Formatted, Part) =:= nomatch
    ],
    ?assertEqual([], Missing),
    LocatedMsg = unicode:characters_to_binary(erl_error:format_exception(error, Located, ST)),
    ?assertNotEqual(nomatch, binary:match(LocatedMsg, ~"my_view:12")).

%% --------------------------------------------------------------------
%% One classification per escaped value
%% --------------------------------------------------------------------

%% to_bin/1 matches the trusted shapes in its clause heads instead of asking
%% classify_trusted/1; for every shape its answer is the one the classify-first
%% implementation gave, and so is escape_value/2's on every backend.
to_bin_matches_the_classify_first_reference(Config) when is_list(Config) ->
    Inputs = [
        ~"é<&>",
        <<>>,
        42,
        -1,
        1.5,
        foo,
        true,
        {arizona_esc, "x<"},
        {arizona_esc, {arizona_raw, ~"<i>"}},
        {arizona_raw, "<b>é</b>"},
        {arizona_raw, {arizona_raw, ~"a"}},
        {arizona_raw, 7},
        arizona_js:toggle(~"#m"),
        [arizona_js:toggle(~"#a"), arizona_js:hide(~"#b")],
        "café",
        [~"a", "b", $c, [~"日本"]],
        [~"a-", true],
        [1114112],
        [],
        make_ref(),
        {x},
        #{}
    ],
    [
        ?assertEqual(
            {V, outcome(fun reference_to_bin/1, V)}, {V, outcome(fun arizona_template:to_bin/1, V)}
        )
     || V <- Inputs
    ],
    [
        ?assertEqual(
            {B, V, outcome(fun(X) -> reference_escape_value(B, X) end, V)},
            {B, V, outcome(fun(X) -> arizona_template:escape_value(B, X) end, V)}
        )
     || B <- [arizona_html, arizona_text_backend, arizona_json], V <- Inputs
    ].

%% On main, escaping a list value classified it twice: escape_value/2 asked, then
%% to_bin/1 asked again. A rendered attribute value took the same detour.
escape_classifies_a_value_once(Config) when is_list(Config) ->
    MFA = {arizona_template, classify_trusted, 1},
    1 = erlang:trace_pattern(MFA, true, [local, call_count]),
    try
        Count = fun(Fun) ->
            1 = erlang:trace_pattern(MFA, restart, [local, call_count]),
            ?assert(is_binary(Fun())),
            {call_count, N} = erlang:trace_info(MFA, call_count),
            N
        end,
        ?assertEqual(1, Count(fun() -> arizona_template:escape_value(arizona_html, "café") end)),
        ?assertEqual(1, Count(fun() -> arizona_html:render_attr(~"title", "café") end)),
        ?assertEqual(0, Count(fun() -> arizona_template:escape_marked(arizona_html, "café") end))
    after
        erlang:trace_pattern(MFA, false, [local, call_count])
    end.

%% --------------------------------------------------------------------
%% The reloader's boundary check (HTTP)
%% --------------------------------------------------------------------

%% A listener serving no reload route runs none of the check: the bytes are served
%% as they are.
unchecked_http_serves_bytes_as_they_are(Config) when is_list(Config) ->
    persistent_term:erase(arizona_reload_url),
    Req = arizona_req_test_adapter:new(#{}),
    {ok, 200, _Type, Page, _} = arizona_http:render(?VIEW, Req, #{
        bindings => #{content => latin1()}
    }),
    ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Page), latin1())).

checked_render_locates_every_shape(Config) when is_list(Config) ->
    [
        ?assertEqual(
            {Key, {arizona_loc, {?VIEW, line_of(Needle)}, {non_utf8_render, 16#E9, 3}}},
            {Key,
                raised(fun() ->
                    arizona_utf8:render_view(?VIEW, #{bindings => bad_bindings(Key)})
                end)}
        )
     || {Key, Needle} <- [
            {content, ~"?get(content)"},
            {attr, ~"?get(attr)"},
            {raw, ~"?get(raw))"},
            {raw_attr, ~"?get(raw_attr)"},
            {items, ~"?get(items)"},
            {pairs, ~"?get(pairs)"},
            {local, ~"?get(local)"},
            {option, ~"[?get(caption)]"},
            {child, ~"{em, [], [?get(text)]}"}
        ]
    ],
    %% A `?stateful` child's value, located in the child's own template.
    ?assertEqual(
        {arizona_loc, {arizona_utf8_mount_child, line_of(arizona_utf8_mount_child, ~"?get(text)")},
            {non_utf8_render, 16#E9, 3}},
        raised(fun() ->
            arizona_utf8:render_view(arizona_utf8_mount_page, #{
                bindings => #{notify => self(), child_text => latin1()}
            })
        end)
    ).

%% The checked render renders the page once, values checked as they render, so a
%% failing page's mount/1 and its stateful child's run exactly once, as in an
%% unchecked render -- a re-render to locate the bytes would run their side effects
%% twice.
reload_http_mounts_once(Config) when is_list(Config) ->
    Page = {mounted, arizona_utf8_mount_page},
    Child = {mounted, arizona_utf8_mount_child},
    with_reload_url(fun() ->
        [
            begin
                Req = arizona_req_test_adapter:new(#{}),
                Result = arizona_http:render(arizona_utf8_mount_page, Req, #{
                    bindings => Bindings#{notify => self()},
                    reload_url => ?RELOAD_URL
                }),
                ?assertEqual({Bindings, Status}, {Bindings, element(2, Result)}),
                ?assertEqual({Bindings, Mounts}, {Bindings, drain_mounts()})
            end
         || {Bindings, Status, Mounts} <- [
                %% The page's own slot fails first, so the child is never reached.
                {#{text => latin1()}, 500, [Page]},
                {#{child_text => latin1()}, 500, [Page, Child]},
                {#{}, 200, [Page, Child]}
            ]
        ]
    end).

%% Checking the values changes nothing they render to: the stand-in for a stateful
%% child still mounts it and marks it a view boundary.
checked_render_matches_unchecked_bytes(Config) when is_list(Config) ->
    [
        ?assertEqual(
            {Mod, iolist_to_binary(element(2, arizona_render:render_view(Mod, Opts)))},
            {Mod, iolist_to_binary(element(2, arizona_utf8:render_view(Mod, Opts)))}
        )
     || {Mod, Opts} <- [
            {?VIEW, #{}},
            {arizona_utf8_mount_page, #{bindings => #{notify => self()}}},
            {arizona_utf8_static_view, #{bindings => #{open => true}}}
        ]
    ],
    ?assertEqual(
        [{mounted, arizona_utf8_mount_page}, {mounted, arizona_utf8_mount_child}] ++
            [{mounted, arizona_utf8_mount_page}, {mounted, arizona_utf8_mount_child}],
        drain_mounts()
    ).

reload_http_serves_the_located_crash_report(Config) when is_list(Config) ->
    with_reload_url(fun() ->
        Req = arizona_req_test_adapter:new(#{}),
        {error, 500, _Type, Body, _} = arizona_http:render(?VIEW, Req, #{
            bindings => #{content => latin1()},
            reload_url => ?RELOAD_URL,
            error_template => {arizona_error_template, render}
        }),
        Bin = iolist_to_binary(Body),
        ?assertNotEqual(nomatch, binary:match(Bin, ~"not valid UTF-8")),
        ?assertNotEqual(nomatch, binary:match(Bin, ~"unicode:characters_to_binary"))
    end).

reload_http_passes_valid_utf8(Config) when is_list(Config) ->
    with_reload_url(fun() ->
        Req = arizona_req_test_adapter:new(#{}),
        {ok, 200, _Type, Page, _} = arizona_http:render(?VIEW, Req, #{reload_url => ?RELOAD_URL}),
        ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Page), ~"日本"))
    end).

%% --------------------------------------------------------------------
%% WebSocket frames
%% --------------------------------------------------------------------

%% The diff ships values raw, so the socket's JSON encoder is the first to see
%% them. Its refusal is renamed and the session closes 4500 as before.
socket_frame_failure_is_named(Config) when is_list(Config) ->
    persistent_term:erase(arizona_reload_url),
    [
        ?assertEqual({Key, {non_utf8_render, 16#E9, 3}}, {Key, socket_crash_reason(Key)})
     || Key <- [~"content", ~"effect", ~"live"]
    ].

%% With the reload signal set the live views are rendered again to name the
%% template line.
reload_socket_frame_failure_is_located(Config) when is_list(Config) ->
    with_reload_url(fun() ->
        [
            ?assertEqual(
                {Key, {arizona_loc, {?VIEW, line_of(Needle)}, {non_utf8_render, 16#E9, 3}}},
                {Key, socket_crash_reason(Key)}
            )
         || {Key, Needle} <- [
                {~"content", ~"?get(content)"},
                {~"attr", ~"?get(attr)"},
                {~"items", ~"?get(items)"},
                {~"pairs", ~"?get(pairs)"},
                {~"option", ~"[?get(caption)]"},
                {~"child", ~"{em, [], [?get(text)]}"},
                {~"effect", ~"?get(effect)"},
                %% Rendered only when connected: the re-render must see the live
                %% process's connection state, not the socket process's. A value
                %% from a conditional is located at the conditional's slot.
                {~"live", ~"case ?connected of"}
            ]
        ]
    end).

%% The page's own slots are clean; the child's bindings hold the bytes, so the line is the
%% child's.
reload_socket_child_failure_is_located_in_the_child(Config) when is_list(Config) ->
    Child = arizona_utf8_mount_child,
    ok = with_reload_url(fun() ->
        ?assertEqual(
            {arizona_loc, {Child, line_of(Child, ~"?get(text)")}, {non_utf8_render, 16#E9, 3}},
            socket_crash_reason(arizona_utf8_mount_page, #{notify => self()}, ~"mc", ~"text")
        )
    end),
    _ = drain_mounts(),
    ok.

%% An effect a handler returned carries the bytes: every view renders clean, so no
%% template line is blamed.
reload_socket_failure_no_view_holds_keeps_the_error(Config) when is_list(Config) ->
    with_reload_url(fun() ->
        ?assertEqual({non_utf8_render, 16#E9, 3}, socket_crash_reason(~"title_effect"))
    end).

%% The live process may be gone, or never have started, by the time its frame is refused:
%% locating is best effort, so the failure comes back as it was, and the caller's own
%% connection state is left alone.
locate_live_without_a_live_process_keeps_the_error(Config) when is_list(Config) ->
    Failure = {{non_utf8_render, 16#E9, 3}, [{m, f, 0, []}]},
    {Reason, ST} = Failure,
    {Dead, Ref} = spawn_monitor(fun() -> ok end),
    ok =
        receive
            {'DOWN', Ref, process, Dead, normal} -> ok
        after 5000 -> ct:fail(still_alive)
        end,
    ok = with_reload_url(fun() ->
        ?assertEqual(Failure, arizona_utf8:locate_live(Reason, ST, undefined)),
        _ = put('$arizona_connected', kept),
        ?assertEqual(Failure, arizona_utf8:locate_live(Reason, ST, Dead)),
        ?assertEqual(kept, erase('$arizona_connected'))
    end).

%% A layout's value is no slot of the page, so it is caught in the finished document: the
%% offset is the document's, and the message shows the bytes around it.
layout_value_is_refused_with_its_place_in_the_document(Config) when is_list(Config) ->
    Opts = #{bindings => #{shell => latin1()}, layouts => [{?VIEW, layout}]},
    Doc = iolist_to_binary(element(2, arizona_render:render_view(?VIEW, Opts))),
    {Offset, 1} = binary:match(Doc, <<16#E9>>),
    {Reason, ST} = caught(fun() -> arizona_utf8:render_view(?VIEW, Opts) end),
    ?assertEqual({non_utf8_render, 16#E9, Offset}, Reason),
    #{general := Msg} = arizona_utf8:format_error(Reason, ST),
    Around = binary_part(Doc, max(0, Offset - 16), 32),
    Shown = iolist_to_binary(io_lib:format(" in ~w. ", [Around])),
    ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Msg), Shown)),
    %% A long value is cut, and a failure whose raising call holds no binary shows none.
    Long = <<(binary:copy(~"a", 40))/binary, 16#E9>>,
    {LongReason, LongST} =
        try
            arizona_utf8:refuse(Long, unexpected_end, [])
        catch
            error:R:S -> {R, S}
        end,
    #{general := LongMsg} = arizona_utf8:format_error(LongReason, LongST),
    ?assertNotEqual(nomatch, binary:match(iolist_to_binary(LongMsg), ~",97,97>>...")),
    #{general := NoPreview} = arizona_utf8:format_error(LongReason, []),
    ?assertNotEqual(nomatch, binary:match(iolist_to_binary(NoPreview), ~"at offset 40. A bare")).

%% A reconnect's connect frame is encoded inside init/4, before the socket holds a
%% live pid to locate the line from; the log still names the view.
connect_frame_failure_log_names_the_view(Config) when is_list(Config) ->
    persistent_term:erase(arizona_reload_url),
    HandlerId = arizona_utf8_suite_init_log,
    ok = logger:add_handler(HandlerId, arizona_test_log_handler, #{
        level => error, config => #{pid => self()}
    }),
    try
        Req = arizona_req_test_adapter:new(),
        ?assertMatch(
            {close, 4501, ~"test-request", _},
            arizona_socket:init(?VIEW, #{content => latin1()}, Req, #{reconnect => true})
        ),
        Text =
            receive
                {arizona_test_log_handler, #{msg := {Format, Args}}} ->
                    unicode:characters_to_binary(io_lib:format(Format, Args))
            after 1000 -> error(no_crash_log)
            end,
        [
            ?assertNotEqual(nomatch, binary:match(Text, Part), Part)
         || Part <- [atom_to_binary(?VIEW), ~"non_utf8_render", ~"not valid UTF-8"]
        ]
    after
        ok = logger:remove_handler(HandlerId)
    end.

%% --------------------------------------------------------------------
%% Effect commands
%% --------------------------------------------------------------------

%% An effect command is JSON-encoded where it is rendered (an attribute at SSR, an
%% op value); a string argument that is not UTF-8 is named like any other refusal.
effect_command_names_non_utf8(Config) when is_list(Config) ->
    Cmd = arizona_js:push_event(~"x", #{v => <<233>>}),
    ?assertError({non_utf8_render, 233, 0}, arizona_effect:encode_json(Cmd)),
    ?assertError({non_utf8_render, 233, 0}, arizona_html:render_attr(~"az-click", Cmd)),
    ?assertEqual(
        {arizona_loc, {?VIEW, line_of(~"?get(effect)")}, {non_utf8_render, 16#E9, 3}},
        raised(fun() ->
            arizona_render:render_view_to_iolist(?VIEW, #{bindings => #{effect => latin1()}})
        end)
    ).

%% The checked render stands in for a stateful child's handler; a child that rewrites
%% its restricted `id` must fail exactly as it does unchecked, naming the child.
checked_child_restricted_key_error_matches_unchecked(Config) when is_list(Config) ->
    Page = arizona_utf8_rekey_page,
    Unchecked = caught(fun() -> arizona_render:render_view(Page, #{}) end),
    Checked = caught(fun() -> arizona_utf8:render_view(Page, #{}) end),
    ?assertMatch({{arizona_loc, {Page, _}, restricted_key_modified}, _}, Unchecked),
    ?assertEqual(element(1, Unchecked), element(1, Checked)),
    [UncheckedTop | _] = element(2, Unchecked),
    [CheckedTop | _] = element(2, Checked),
    ?assertMatch(
        {arizona_eval, _, [id, arizona_utf8_rekey_child, mount], _}, UncheckedTop
    ),
    ?assertEqual(UncheckedTop, CheckedTop).

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

latin1() ->
    ?VIEW:latin1().

bad_bindings(items) -> #{items => [~"ok", latin1()]};
bad_bindings(pairs) -> #{pairs => #{~"k" => latin1()}};
bad_bindings(Key) -> #{Key => latin1()}.

raised(Fun) ->
    try Fun() of
        Result -> error({no_crash, Result})
    catch
        error:Reason -> Reason
    end.

caught(Fun) ->
    try Fun() of
        Result -> error({no_crash, Result})
    catch
        error:Reason:ST -> {Reason, ST}
    end.

outcome(Fun, V) ->
    try Fun(V) of
        Bin -> {ok, Bin}
    catch
        error:Reason -> {error, Reason}
    end.

%% to_bin/1 as it was before it matched the trusted shapes itself. A float is
%% formatted by the real to_bin/1: this reference pins the shape matching, and
%% the float format has its own tests. An effect command is not text, so both
%% refuse it as content.
reference_to_bin(V) when is_binary(V) -> V;
reference_to_bin(V) when is_integer(V) -> integer_to_binary(V);
reference_to_bin(V) when is_float(V) -> arizona_template:to_bin(V);
reference_to_bin(V) when is_atom(V) -> atom_to_binary(V);
reference_to_bin({arizona_esc, V}) ->
    reference_to_bin(V);
reference_to_bin(V0) ->
    case arizona_template:classify_trusted(V0) of
        {raw, V} ->
            reference_to_bin(V);
        {effect, Cmd} ->
            error({effect_in_content, Cmd});
        value when is_list(V0) ->
            try unicode:characters_to_binary(V0) of
                Bin when is_binary(Bin) -> Bin;
                _ -> error({bad_template_value, V0})
            catch
                error:badarg -> error({bad_template_value, V0})
            end;
        value ->
            error({bad_template_value, V0})
    end.

reference_escape_value(Backend, V0) ->
    case arizona_template:classify_trusted(V0) of
        {raw, V} -> reference_to_bin(V);
        {effect, Cmd} -> error({effect_in_content, Cmd});
        value -> Backend:escape(reference_to_bin(V0))
    end.

line_of(Needle) ->
    line_of(?VIEW, Needle).

line_of(Mod, Needle) ->
    Source = proplists:get_value(source, Mod:module_info(compile)),
    {ok, Src} = file:read_file(Source),
    Lines = binary:split(Src, ~"\n", [global]),
    [Line | _] = [
        N
     || {N, L} <- lists:zip(lists:seq(1, length(Lines)), Lines), binary:match(L, Needle) =/= nomatch
    ],
    Line.

marked_lines(Lines, Marker) ->
    [
        N
     || {N, L} <- lists:zip(lists:seq(1, length(Lines)), Lines), binary:match(L, Marker) =/= nomatch
    ].

warned_lines(Warnings) ->
    lists:usort([
        L
     || {_File, Ws} <- Warnings, {{L, _Col}, arizona_parse_transform, latin1_binary_literal} <- Ws
    ]).

compile_probe(Config, Lines) ->
    Dir = proplists:get_value(priv_dir, Config),
    [ModLine | _] = Lines,
    {match, [Name]} = re:run(ModLine, "-module\\((\\w+)\\)", [{capture, all_but_first, list}]),
    File = filename:join(Dir, Name ++ ".erl"),
    ok = file:write_file(File, lists:join(~"\n", Lines)),
    Include = filename:join(code:lib_dir(arizona), "include"),
    case compile:file(File, [binary, return, {i, Include}]) of
        {ok, _Mod, _Bin, Warnings} -> {ok, Warnings};
        Error -> Error
    end.

%% The beam of a probe compile_probe/2 wrote.
compile_probe_binary(Config, Name) ->
    File = filename:join(proplists:get_value(priv_dir, Config), Name ++ ".erl"),
    Include = filename:join(code:lib_dir(arizona), "include"),
    {ok, Mod, Bin, _Warnings} = compile:file(File, [binary, return, {i, Include}]),
    {ok, Mod, Bin}.

drain_mounts() ->
    receive
        {mounted, _} = Mounted -> [Mounted | drain_mounts()]
    after 0 -> []
    end.

%% The node-wide reload signal still drives the socket's located log
%% (arizona_utf8:locate_live/3); an HTTP render reads its route's own `reload_url`.
with_reload_url(Fun) ->
    persistent_term:put(arizona_reload_url, ?RELOAD_URL),
    try
        Fun()
    after
        persistent_term:erase(arizona_reload_url)
    end.

%% The reason the socket logs when the frame for `break`ing `Key` fails to encode.
socket_crash_reason(Key) ->
    socket_crash_reason(?VIEW, #{}, ~"nu8", Key).

socket_crash_reason(View, InitBindings, ViewId, Key) ->
    HandlerId = arizona_utf8_suite_log,
    ok = logger:add_handler(HandlerId, arizona_test_log_handler, #{
        level => error, config => #{pid => self()}
    }),
    try
        Req = arizona_req_test_adapter:new(),
        {reply, _, Socket0} = arizona_socket:init(View, InitBindings, Req, #{}),
        Frame = iolist_to_binary(json:encode([ViewId, ~"break", #{~"key" => Key}])),
        ?assertMatch({close, 4500, ~"test-request", _}, arizona_socket:handle_in(Frame, Socket0)),
        receive
            {arizona_test_log_handler, #{msg := {_Format, [_RequestId, Reason | _]}}} -> Reason
        after 1000 -> error(no_crash_log)
        end
    after
        ok = logger:remove_handler(HandlerId)
    end.
