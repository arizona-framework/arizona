-module(arizona_static_SUITE).
-include_lib("stdlib/include/assert.hrl").
%% Feeds generate/2 a spec whose Opts violates opts() on purpose.
-dialyzer({nowarn_function, collects_non_map_spec_opts/1}).
-dialyzer({nowarn_function, collection_collects_non_map_opts/1}).
%% Hands embed_attrs/2 an improper iolist on purpose, a shape iodata allows.
-dialyzer({nowarn_function, html_embed_reads_the_end_of_any_iolist/1}).

-export([all/0]).
-export([groups/0]).
-export([init_per_testcase/2]).

-export([writes_file_and_returns_path/1]).
-export([applies_bindings/1]).
-export([applies_layout/1]).
-export([creates_nested_dirs/1]).
-export([applies_on_mount/1]).
-export([multiple_specs_return_all_paths/1]).
-export([default_opts_apply_to_every_spec/1]).
-export([spec_opts_override_defaults/1]).
-export([collects_failures/1]).
-export([failure_carries_render_location/1]).
-export([failed_entries_cover_every_spec_shape/1]).
-export([collects_write_errors/1]).
-export([collects_non_map_spec_opts/1]).
-export([embeds_compile_time_proven_attrs/1]).
-export([embeds_render_time_proven_attrs/1]).
-export([page_without_events_embeds_no_attrs/1]).
-export([page_without_body_gets_the_names_after_it/1]).
-export([html_embed_never_searches_the_document/1]).
-export([html_embed_reads_the_end_of_any_iolist/1]).
-export([layout_dropping_or_repeating_the_page/1]).
-export([target_decides_how_a_document_carries_names/1]).
-export([target_without_embed_attrs_embeds_nothing/1]).
-export([pages_with_one_shell_carry_one_hash/1]).
-export([shell_hash_tells_where_the_view_sits/1]).
-export([shell_hash_covers_all_but_the_head/1]).
-export([page_without_one_view_carries_no_shell/1]).
-export([page_with_an_unmarked_root_carries_no_shell/1]).
-export([target_without_embed_static_page_gets_the_document/1]).
-export([leaves_the_collector_disarmed/1]).
-export([names_are_the_bodys_last_child/1]).
-export([body_close_in_content_does_not_move_the_names/1]).
-export([content_after_the_body_gets_the_names_after_it/1]).
-export([names_go_before_the_last_of_two_bodies/1]).
-export([nested_layouts_put_the_names_in_the_outermost_body/1]).
-export([body_from_a_helper_a_component_or_nodiff/1]).
-export([document_not_ending_in_body_gets_names_after/1]).
-export([page_rendering_its_own_body/1]).
-export([raw_attr_quote_stays_in_the_value/1]).
-export([collection_writes_a_page_per_file/1]).
-export([collection_hands_pages_to_every_page/1]).
-export([collection_bindings_precedence/1]).
-export([collection_match_selects_files/1]).
-export([collection_takes_a_module_function_loader/1]).
-export([collection_collects_load_failures/1]).
-export([collection_refuses_files_naming_one_page/1]).
-export([collection_reports_an_unreadable_dir/1]).
-export([collection_collects_non_map_opts/1]).
-export([collection_quotes_the_url_path/1]).
-export([collection_reads_a_priv_dir/1]).
-export([collection_skips_dot_names/1]).
-export([collection_reports_a_bad_match/1]).
-export([collection_orders_many_files/1]).
-export([collection_collects_every_loader_exit/1]).
-export([collection_reads_native_file_names/1]).
-export([a_file_is_written_once/1]).

%% The `{Module, Function}` loader of a collection.
-export([load_term/1]).
-export([load_name/1]).

all() ->
    [{group, generate}].

groups() ->
    [
        {generate, [parallel], [
            writes_file_and_returns_path,
            applies_bindings,
            applies_layout,
            creates_nested_dirs,
            applies_on_mount,
            multiple_specs_return_all_paths,
            default_opts_apply_to_every_spec,
            spec_opts_override_defaults,
            collects_failures,
            failure_carries_render_location,
            failed_entries_cover_every_spec_shape,
            collects_write_errors,
            collects_non_map_spec_opts,
            embeds_compile_time_proven_attrs,
            embeds_render_time_proven_attrs,
            page_without_events_embeds_no_attrs,
            page_without_body_gets_the_names_after_it,
            html_embed_never_searches_the_document,
            html_embed_reads_the_end_of_any_iolist,
            layout_dropping_or_repeating_the_page,
            target_decides_how_a_document_carries_names,
            target_without_embed_attrs_embeds_nothing,
            pages_with_one_shell_carry_one_hash,
            shell_hash_tells_where_the_view_sits,
            shell_hash_covers_all_but_the_head,
            page_without_one_view_carries_no_shell,
            page_with_an_unmarked_root_carries_no_shell,
            target_without_embed_static_page_gets_the_document,
            leaves_the_collector_disarmed,
            names_are_the_bodys_last_child,
            body_close_in_content_does_not_move_the_names,
            content_after_the_body_gets_the_names_after_it,
            names_go_before_the_last_of_two_bodies,
            nested_layouts_put_the_names_in_the_outermost_body,
            body_from_a_helper_a_component_or_nodiff,
            document_not_ending_in_body_gets_names_after,
            page_rendering_its_own_body,
            raw_attr_quote_stays_in_the_value,
            collection_writes_a_page_per_file,
            collection_hands_pages_to_every_page,
            collection_bindings_precedence,
            collection_match_selects_files,
            collection_takes_a_module_function_loader,
            collection_collects_load_failures,
            collection_refuses_files_naming_one_page,
            collection_reports_an_unreadable_dir,
            collection_collects_non_map_opts,
            collection_quotes_the_url_path,
            collection_reads_a_priv_dir,
            collection_skips_dot_names,
            collection_reports_a_bad_match,
            collection_orders_many_files,
            collection_collects_every_loader_exit,
            collection_reads_native_file_names,
            a_file_is_written_once
        ]}
    ].

%% The cases run side by side: each writes under a directory of its own.
init_per_testcase(Case, Config) ->
    [{case_dir, filename:join(proplists:get_value(priv_dir, Config), Case)} | Config].

%% A `"` in a literal `?raw` attribute value would end the value; the page holds it
%% as `&quot;`, the author's `"` as text.
raw_attr_quote_stays_in_the_value(Config) when is_list(Config) ->
    Dir = subdir(Config, "raw_attr_quote"),
    {[Out], []} = arizona_static:generate(Dir, [{arizona_static_raw_attr_page, ~"index.html"}]),
    ?assertMatch(
        {_, _},
        binary:match(read(Out), ~"title=\"a&quot;bv\" data-r=\"c&quot;d\"")
    ).

writes_file_and_returns_path(Config) when is_list(Config) ->
    Dir = subdir(Config, "writes"),
    {[Out], []} = arizona_static:generate(Dir, [{arizona_static_page, ~"index.html"}]),
    ?assert(filelib:is_regular(Out)),
    Content = read(Out),
    ?assertMatch({_, _}, binary:match(Content, ~"static_page")),
    ?assertMatch({_, _}, binary:match(Content, ~"Static")).

applies_bindings(Config) when is_list(Config) ->
    Dir = subdir(Config, "bindings"),
    {[Out], []} = arizona_static:generate(
        Dir, [{arizona_static_page, ~"index.html", #{bindings => #{title => ~"Hello"}}}]
    ),
    ?assertMatch({_, _}, binary:match(read(Out), ~"Hello")).

applies_layout(Config) when is_list(Config) ->
    Dir = subdir(Config, "layout"),
    {[Out], []} = arizona_static:generate(
        Dir, [{arizona_static_page, ~"index.html", #{layouts => [{arizona_layout, render}]}}]
    ),
    Content = read(Out),
    ?assertMatch({_, _}, binary:match(Content, ~"<!DOCTYPE html>")),
    ?assertMatch({_, _}, binary:match(Content, ~"static_page")).

creates_nested_dirs(Config) when is_list(Config) ->
    Dir = subdir(Config, "nested"),
    {[Out], []} = arizona_static:generate(Dir, [{arizona_static_page, ~"deep/page.html"}]),
    ?assert(filelib:is_regular(Out)).

applies_on_mount(Config) when is_list(Config) ->
    Dir = subdir(Config, "on_mount"),
    Hook = fun(B) -> B#{title => ~"FromHook"} end,
    {[Out], []} = arizona_static:generate(
        Dir, [{arizona_static_page, ~"index.html", #{on_mount => [Hook]}}]
    ),
    ?assertMatch({_, _}, binary:match(read(Out), ~"FromHook")).

multiple_specs_return_all_paths(Config) when is_list(Config) ->
    Dir = subdir(Config, "batch"),
    {[A, B], []} = arizona_static:generate(Dir, [
        {arizona_static_page, ~"a.html"},
        {arizona_static_page, ~"sub/b.html", #{bindings => #{title => ~"Bee"}}}
    ]),
    ?assert(filelib:is_regular(A)),
    ?assertMatch({_, _}, binary:match(read(B), ~"Bee")).

default_opts_apply_to_every_spec(Config) when is_list(Config) ->
    Dir = subdir(Config, "defaults"),
    {[P1, P2], []} = arizona_static:generate(
        Dir,
        [{arizona_static_page, ~"a.html"}, {arizona_static_page, ~"b.html"}],
        #{layouts => [{arizona_layout, render}]}
    ),
    %% the shared layout wraps both pages
    ?assertMatch({_, _}, binary:match(read(P1), ~"<!DOCTYPE html>")),
    ?assertMatch({_, _}, binary:match(read(P2), ~"<!DOCTYPE html>")).

spec_opts_override_defaults(Config) when is_list(Config) ->
    Dir = subdir(Config, "override"),
    {[Out], []} = arizona_static:generate(
        Dir,
        [{arizona_static_page, ~"index.html", #{bindings => #{title => ~"Override"}}}],
        #{bindings => #{title => ~"Default"}}
    ),
    Content = read(Out),
    ?assertMatch({_, _}, binary:match(Content, ~"Override")),
    ?assertEqual(nomatch, binary:match(Content, ~"Default")).

collects_failures(Config) when is_list(Config) ->
    Dir = subdir(Config, "failures"),
    %% A good spec is written; a spec whose handler does not exist is collected
    %% in Failed (its `mount/1` raises `undef`) without stopping the batch.
    {[Good], [{BadSpec, Failure}]} = arizona_static:generate(Dir, [
        {arizona_static_page, ~"ok.html"},
        {nonexistent_handler, ~"bad.html"}
    ]),
    ?assert(filelib:is_regular(Good)),
    ?assertEqual({nonexistent_handler, ~"bad.html"}, BadSpec),
    %% Class AND stacktrace, not a bare `undef`: one failing page in a 200-page
    %% build has to say what and where, so the entry keeps the whole exception.
    ?assertMatch(
        {error, undef, [{nonexistent_handler, mount, [_Bindings], _Info} | _]}, Failure
    ),
    ?assertNot(filelib:is_regular(filename:join(Dir, "bad.html"))).

failure_carries_render_location(Config) when is_list(Config) ->
    Dir = subdir(Config, "failure_location"),
    %% A render-time crash: the `arizona_loc` wrapper `arizona_render` attaches
    %% (the template module + line that produced the bad value) must survive
    %% into the `Failed` entry, alongside the frame that raised.
    {[], [{_BadSpec, Failure}]} = arizona_static:generate(Dir, [
        {arizona_static_page, ~"bad.html", #{bindings => #{title => [<<255>>]}}}
    ]),
    ?assertMatch(
        {error, {arizona_loc, {arizona_static_page, _Line}, {non_utf8_render, 255, 0}}, [
            {arizona_template, to_bin, _Args, _Info} | _
        ]},
        Failure
    ).

failed_entries_cover_every_spec_shape(Config) when is_list(Config) ->
    Dir = subdir(Config, "every_shape"),
    Collide = filename:join(Dir, "collide"),
    ok = filelib:ensure_dir(Collide),
    ok = file:write_file(Collide, <<>>),
    %% One batch with every failing shape at once: a crashing 2-tuple spec, a
    %% crashing 3-tuple spec, and a write error. `Failed` must hold all three --
    %% a reporter that matches the SPEC shape or a single failure kind drops the
    %% ones it does not match and silently under-reports a broken build.
    {[Good], Failed} = arizona_static:generate(Dir, [
        {arizona_static_page, ~"ok.html"},
        {nonexistent_handler, ~"crash2.html"},
        {arizona_static_page, ~"crash3.html", #{bindings => #{title => [<<255>>]}}},
        {arizona_static_page, ~"collide/page.html"}
    ]),
    ?assert(filelib:is_regular(Good)),
    ?assertEqual(3, length(Failed)),
    %% The pair shape the documented reporter destructures, for every entry...
    Outfiles = [element(2, Spec) || {Spec, _Failure} <:- Failed],
    ?assertEqual([~"crash2.html", ~"crash3.html", ~"collide/page.html"], Outfiles),
    %% ...and each failure is one of the two documented kinds.
    ?assertMatch(
        [{error, undef, [_ | _]}, {error, {arizona_loc, _, _}, [_ | _]}, {error, _Posix}],
        [Failure || {_Spec, Failure} <:- Failed]
    ).

collects_write_errors(Config) when is_list(Config) ->
    Dir = subdir(Config, "write_errors"),
    %% Put a regular file where a spec needs a parent directory: filelib:ensure_dir
    %% *returns* {error, _} (it does not raise), so this exercises generate's
    %% error-return path -- distinct from a handler crash, which is caught. The
    %% batch still continues and the other spec is written.
    Collide = filename:join(Dir, "collide"),
    ok = filelib:ensure_dir(Collide),
    ok = file:write_file(Collide, <<>>),
    {[Good], [{BadSpec, _Reason}]} = arizona_static:generate(Dir, [
        {arizona_static_page, ~"ok.html"},
        {arizona_static_page, ~"collide/page.html"}
    ]),
    ?assert(filelib:is_regular(Good)),
    ?assertEqual({arizona_static_page, ~"collide/page.html"}, BadSpec),
    ?assertNot(filelib:is_regular(filename:join(Dir, "collide/page.html"))).

collects_non_map_spec_opts(Config) when is_list(Config) ->
    Dir = subdir(Config, "non_map_opts"),
    %% A 3-tuple spec is well-formed, so a non-map Opts in it is a per-page
    %% failure like any other: collected, with the specs around it still written
    %% and returned rather than lost to a batch-wide crash.
    {[First, Last], [{BadSpec, Failure}]} = arizona_static:generate(Dir, [
        {arizona_static_page, ~"first.html"},
        {arizona_static_page, ~"bad.html", not_a_map},
        {arizona_static_page, ~"last.html"}
    ]),
    ?assert(filelib:is_regular(First)),
    ?assert(filelib:is_regular(Last)),
    ?assertEqual({arizona_static_page, ~"bad.html", not_a_map}, BadSpec),
    ?assertMatch({error, {badmap, not_a_map}, [_ | _]}, Failure),
    ?assertNot(filelib:is_regular(filename:join(Dir, "bad.html"))).

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

%% The static client delegates exactly the names the page carries: a counter's
%% `az-click` is proven by the compiler and lands as the body's last child.
embeds_compile_time_proven_attrs(Config) when is_list(Config) ->
    Content = generate_with_layout(Config, "proven_compile", arizona_counter),
    ?assertEqual([~"az-click"], embedded_attrs(Content)),
    ?assert(ends_with(Content, <<(embed(~"[\"az-click\"]"))/binary, "</body></html>">>)).

%% A command built at render time is invisible to the compiler: only the armed
%% collector proves `az-dblclick`.
embeds_render_time_proven_attrs(Config) when is_list(Config) ->
    Content = generate_with_layout(Config, "proven_render", arizona_static_runtime_cmd),
    ?assertEqual([~"az-dblclick"], embedded_attrs(Content)).

%% A page with no names still carries an empty set: the client reads the last
%% embed, and without one that is an element the page content holds.
page_without_events_embeds_no_attrs(Config) when is_list(Config) ->
    Content = generate_with_layout(Config, "no_events", arizona_static_page),
    ?assertEqual([], embedded_attrs(Content)).

%% A page with no `</body>` (no layout) is a body's content to the parser, so the
%% names follow it like any other page's, which stays exactly what rendering
%% produced.
page_without_body_gets_the_names_after_it(Config) when is_list(Config) ->
    Dir = subdir(Config, "no_body"),
    {[Out], []} = arizona_static:generate(Dir, [{arizona_counter, ~"index.html"}]),
    Content = read(Out),
    Page = iolist_to_binary(arizona_render:render_view_to_iolist(arizona_counter, #{})),
    ?assertMatch(<<Page:(byte_size(Page))/binary, "<script", _/binary>>, Content),
    ?assertEqual([~"az-click"], embedded_attrs(Content)).

%% How a document carries the names is its target's: HTML puts a script before
%% the `</body>` that ends the document, else after the document; a JSON document
%% is one value, left whole.
target_decides_how_a_document_carries_names(Config) when is_list(Config) ->
    Names = [~"az-click"],
    Script = embed(~"[\"az-click\"]"),
    Html = fun(Doc) -> iolist_to_binary(arizona_html:embed_attrs(Doc, Names)) end,
    ?assertEqual(
        <<"<html><body><p>x</p>", Script/binary, "</body></html>">>,
        Html(~"<html><body><p>x</p></body></html>")
    ),
    %% Case and whitespace after `</body>` as the parser reads them.
    ?assertEqual(
        <<"<HTML><BODY><p>x</p>", Script/binary, "</BODY>\n</HTML>\n">>,
        Html(~"<HTML><BODY><p>x</p></BODY>\n</HTML>\n")
    ),
    ?assertEqual(
        <<"<body><p>x</p>", Script/binary, "</Body> \t\r\n">>,
        Html(~"<body><p>x</p></Body> \t\r\n")
    ),
    %% No `</body>` at the end: a fragment, or content after it.
    ?assertEqual(<<"<p>x</p>", Script/binary>>, Html(~"<p>x</p>")),
    ?assertEqual(
        <<"<body><p>x</p></body><!-- c --></html>", Script/binary>>,
        Html(~"<body><p>x</p></body><!-- c --></html>")
    ),
    ?assertEqual(
        <<"<body></body></html></html>", Script/binary>>,
        Html(~"<body></body></html></html>")
    ),
    ?assertEqual(<<"<body></body x>", Script/binary>>, Html(~"<body></body x>")),
    Json = ~"{\"type\":\"Text\",\"children\":[\"</body>\"]}",
    ?assertEqual(Json, iolist_to_binary(arizona_json:embed_attrs(Json, Names))).

%% The end of the document is read from the right of the iolist, whatever its
%% shape: `</body></html>` split across leaves, nested lists, a byte, an improper
%% tail, a document shorter than the window, and a page longer than it.
html_embed_reads_the_end_of_any_iolist(Config) when is_list(Config) ->
    Script = embed(~"[]"),
    Html = fun(Doc) -> iolist_to_binary(arizona_html:embed_attrs(Doc, [])) end,
    Expected = <<"<body><p>x</p>", Script/binary, "</body></html>">>,
    [
        ?assertEqual(Expected, Html(Doc))
     || Doc <- [
            [~"<body><p>x</p></bo", ~"dy></ht", ~"ml>"],
            [[~"<body>", [~"<p>x</p><", [$/, ~"body>"]]], [], [[~"</html", $>]]],
            [~"<body><p>x</p></body></ht" | ~"ml>"],
            [~"<body><p>x</p>", [], ~"</body>", [[]], ~"</html>", []]
        ]
    ],
    Long = binary:copy(~"<p>x</p>", 1000),
    ?assertEqual(
        <<"<body>", Long/binary, Script/binary, "</body>">>,
        Html([~"<body>", Long, ~"</", ~"body>"])
    ),
    ?assertEqual(Script, Html(<<>>)),
    ?assertEqual(<<Script/binary, "</body>">>, Html("</body>")),
    %% Whitespace past the window: the `</body>` is not at the end it reads.
    Spaces = binary:copy(~" ", 64),
    ?assertEqual(
        <<"<body></body>", Spaces/binary, Script/binary>>,
        Html([~"<body></body>", Spaces])
    ).

%% `embed_attrs/2` is optional: a target without it has no client script to
%% read the names, so its page is written exactly as rendered.
target_without_embed_attrs_embeds_nothing(Config) when is_list(Config) ->
    Dir = subdir(Config, "no_embed_attrs"),
    Mod = arizona_text_page:load(),
    {[Out], []} = arizona_static:generate(Dir, [{Mod, ~"index.txt"}]),
    Page = iolist_to_binary(arizona_render:render_view_to_iolist(Mod, #{})),
    ?assertEqual(Page, read(Out)).

%% Only the end of the document is read: a `</body>` anywhere before it -- text,
%% a data island -- is never cut into.
html_embed_never_searches_the_document(Config) when is_list(Config) ->
    Script = embed(~"[\"az-click\"]"),
    Island = ~"<main></main><script type=\"application/json\">{\"s\":\"</body>\"}</script>",
    ?assertEqual(
        <<Island/binary, Script/binary>>,
        iolist_to_binary(arizona_html:embed_attrs(Island, [~"az-click"]))
    ),
    Mid = ~"<body><p></body></p><p>x</p></body></html>",
    ?assertEqual(
        <<"<body><p></body></p><p>x</p>", Script/binary, "</body></html>">>,
        iolist_to_binary(arizona_html:embed_attrs(Mid, [~"az-click"]))
    ).

%% The client swaps between two pages when their hashes match: a page's own title and
%% content do not change it, something the layout shows of the page does.
pages_with_one_shell_carry_one_hash(Config) when is_list(Config) ->
    Shells = fun(Fun) ->
        Opts = #{layouts => [{arizona_static_nav_layout, Fun}]},
        {Written, []} = arizona_static:generate(
            subdir(Config, atom_to_list(Fun)),
            [
                {arizona_static_nav_page, <<Title/binary, ".html">>, #{
                    bindings => #{title => Title}
                }}
             || Title <- [~"one", ~"two"]
            ],
            Opts
        ),
        [shell(read(File)) || File <- Written]
    end,
    ?assertMatch([<<_:32/binary>> = Shell, Shell], Shells(render)),
    [One, Two] = Shells(marks_page),
    ?assertNotEqual(One, Two).

shell_hash_tells_where_the_view_sits(Config) when is_list(Config) ->
    [First, Last] = [
        shell(
            generate_in(Config, atom_to_list(Fun), arizona_static_page, [
                {arizona_static_nav_layout, Fun}
            ])
        )
     || Fun <- [view_first, view_last]
    ],
    ?assertNotEqual(First, Last).

%% Only what is surely the document's head is left out.
shell_hash_covers_all_but_the_head(Config) when is_list(Config) ->
    Around = fun(Before, After) ->
        View = ~"<p az=\"0\" az-view id=\"v\"></p>",
        shell(iolist_to_binary(arizona_html:embed_static_page({Before, View, After}, [])))
    end,
    ?assertNotEqual(Around(~"<main>", ~"</main>a"), Around(~"<main>", ~"</main>b")),
    Shell = fun(Before) -> Around(Before, ~"</body>") end,
    Same = fun(A, B) -> Shell(A) =:= Shell(B) end,
    ?assert(
        Same(
            ~"<!DOCTYPE html><html><head><title>a</title></head><body>",
            ~"<!DOCTYPE html><html><head><title>b</title></head><body>"
        )
    ),
    ?assert(Same(~"<HTML>\n<HEAD a='1'>a</HEAD><body>", ~"<HTML>\n<HEAD a='1'>b</HEAD><body>")),
    ?assertNot(Same(~"<html lang=\"a\"><head></head>", ~"<html lang=\"b\"><head></head>")),
    ?assertNot(Same(~"<html><head></head><body a>", ~"<html><head></head><body b>")),
    %% A `<header>`, and a head shown inside the body.
    ?assertNot(Same(~"<html><header>a</header></head>", ~"<html><header>b</header></head>")),
    ?assertNot(
        Same(
            ~"<html><body><textarea><head>a</head></textarea>",
            ~"<html><body><textarea><head>b</head></textarea>"
        )
    ),
    %% One that never closes is not cut at all.
    ?assertNot(Same(~"<html><head>a", ~"<html><head>b")).

%% A layout that drops or repeats the page has no one view to swap; one that has no
%% layout is all view. Each is written as rendered, but for the embed.
page_without_one_view_carries_no_shell(Config) when is_list(Config) ->
    [
        begin
            Layouts = [{arizona_doc_tail_layout, Fun}],
            Content = generate_in(Config, atom_to_list(Fun), arizona_counter, Layouts),
            Page = iolist_to_binary(
                arizona_render:render_view_to_iolist(arizona_counter, #{layouts => Layouts})
            ),
            ?assertEqual(<<Page/binary, (embed(~"[\"az-click\"]"))/binary>>, Content)
        end
     || Fun <- [twice, ignore]
    ],
    Bare = generate_in(Config, "bare", arizona_counter, []),
    ?assertMatch(<<_:32/binary>>, shell(Bare)).

%% The client swaps the element marked `az-view`. A root a local helper returns is not
%% marked, though a child in it is: that page must load.
page_with_an_unmarked_root_carries_no_shell(Config) when is_list(Config) ->
    Dir = subdir(Config, "unmarked"),
    {[Helper, Nodiff], []} = arizona_static:generate(Dir, [
        {arizona_static_helper_page, ~"helper.html"},
        {arizona_static_nodiff_page, ~"nodiff.html"}
    ]),
    Content = read(Helper),
    ?assertMatch({_, _}, binary:match(Content, ~"az-view")),
    ?assertEqual(nomatch, binary:match(Content, ~"data-shell")),
    ?assertMatch(<<_:32/binary>>, shell(read(Nodiff))),
    %% Text naming the marker is no marker.
    Fake = ~"<p title=\" az-view \"><i az-view></i></p>",
    Embedded = iolist_to_binary(arizona_html:embed_static_page({<<>>, Fake, <<>>}, [])),
    ?assertEqual(nomatch, binary:match(Embedded, ~"data-shell")).

%% A target may embed names and know no swap: its callback gets the whole document.
target_without_embed_static_page_gets_the_document(Config) when is_list(Config) ->
    Dir = subdir(Config, "json"),
    {[Out], []} = arizona_static:generate(Dir, [
        {arizona_json_counter, ~"index.json", #{layouts => [{arizona_json_layout, render}]}}
    ]),
    Page = arizona_render:render_view_to_iolist(arizona_json_counter, #{
        layouts => [{arizona_json_layout, render}]
    }),
    ?assertEqual(iolist_to_binary(Page), read(Out)).

%% The collector is armed for each page's render only, so the caller's process is
%% not left recording what it renders later.
leaves_the_collector_disarmed(Config) when is_list(Config) ->
    _Content = generate_with_layout(Config, "disarmed", arizona_counter),
    ok = arizona_event_attrs:observe_attr(~"az-later"),
    ?assertEqual({[], []}, arizona_event_attrs:drain()).

%% The embed is the body's last child, in a valid document: no parse-error
%% recovery places it.
names_are_the_bodys_last_child(Config) when is_list(Config) ->
    Content = generate_in(Config, "last_child", arizona_counter, [
        {arizona_doc_tail_layout, plain}
    ]),
    ?assertMatch(<<"<!DOCTYPE html><html><head></head><body>", _/binary>>, Content),
    ?assert(ends_with(Content, <<"</div>", (embed(~"[\"az-click\"]"))/binary, "</body></html>">>)),
    ?assertEqual(1, embed_count(Content)).

%% `</body>` in text, a comment, a raw-text or RCDATA element or `?raw` markup
%% before the end is never read: only the document's last bytes are.
body_close_in_content_does_not_move_the_names(Config) when is_list(Config) ->
    Content = generate_in(Config, "decoys", arizona_counter, [{arizona_doc_tail_layout, decoys}]),
    ?assert(ends_with(Content, <<"</div>", (embed(~"[\"az-click\"]"))/binary, "</body></html>">>)),
    ?assertEqual(1, embed_count(Content)).

%% Content after `</body>` is placed after the embed by the parser, so the embed
%% goes after the whole document instead and stays the last one -- even when that
%% content is a forged embed.
content_after_the_body_gets_the_names_after_it(Config) when is_list(Config) ->
    Content = generate_in(Config, "after_body", arizona_counter, [
        {arizona_doc_tail_layout, after_body}
    ]),
    ?assert(ends_with(Content, <<"[]</script></html>", (embed(~"[\"az-click\"]"))/binary>>)),
    ?assertEqual([~"az-click"], last_embedded_attrs(Content)).

%% A second body's content reaches the parser's body after the first one closes,
%% and the `</body>` ending the document is still the one the names go before:
%% nothing follows them.
names_go_before_the_last_of_two_bodies(Config) when is_list(Config) ->
    Content = generate_in(Config, "two_bodies", arizona_counter, [
        {arizona_doc_tail_layout, two_bodies}
    ]),
    ?assert(
        ends_with(
            Content, <<"<body>second", (embed(~"[\"az-click\"]"))/binary, "</body></html>">>
        )
    ),
    ?assertEqual(1, embed_count(Content)).

%% The outermost layout's `</body>` ends the document; an inner layout's own body
%% is not read.
nested_layouts_put_the_names_in_the_outermost_body(Config) when is_list(Config) ->
    Script = embed(~"[\"az-click\"]"),
    Section = generate_in(Config, "nested_section", arizona_counter, [
        {arizona_doc_tail_layout, plain}, {arizona_doc_tail_layout, section}
    ]),
    ?assert(ends_with(Section, <<"</div></section>", Script/binary, "</body></html>">>)),
    Inner = generate_in(Config, "nested_body", arizona_counter, [
        {arizona_doc_tail_layout, plain}, {arizona_doc_tail_layout, inner_body}
    ]),
    ?assert(ends_with(Inner, <<"</div></main></body>", Script/binary, "</body></html>">>)),
    ?assertEqual(1, embed_count(Inner)).

%% However the body was written -- an inlined helper, a `?stateless` component,
%% an az-nodiff root -- only the bytes it renders are read.
body_from_a_helper_a_component_or_nodiff(Config) when is_list(Config) ->
    Script = embed(~"[\"az-click\"]"),
    [
        ?assert(
            ends_with(
                generate_in(Config, Name, arizona_counter, [Layout]),
                <<Before/binary, Script/binary, "</body></html>">>
            )
        )
     || {Name, Layout, Before} <- [
            {"helper_body", {arizona_doc_tail_layout, helper_body}, ~"</div>"},
            %% The component's page prop is a content slot, so its markers close first.
            {"stateless_body", {arizona_doc_tail_layout, stateless_body}, ~"</div><!--/az-->"},
            {"nodiff_body", {arizona_doc_tail_layout, nodiff_body}, ~"</div>"}
        ]
    ].

%% A document that does not end with `</body>` gets the names after it, wherever
%% a `<body>` sits inside it (here in `<svg>`).
document_not_ending_in_body_gets_names_after(Config) when is_list(Config) ->
    Content = generate_in(Config, "svg_body", arizona_counter, [
        {arizona_doc_tail_layout, svg_body}
    ]),
    ?assert(ends_with(Content, <<"</div></main>", (embed(~"[\"az-click\"]"))/binary>>)).

%% A page rendering the whole document itself gets the names in its body too.
page_rendering_its_own_body(Config) when is_list(Config) ->
    Content = generate_in(Config, "own_body", arizona_doc_tail_page, []),
    ?assert(
        ends_with(Content, <<"</button>", (embed(~"[\"az-click\"]"))/binary, "</body></html>">>)
    ).

%% A layout that drops the page or renders it twice changes nothing: the end of
%% the document is read, so the names go before the last `</body>` once, or after
%% a document with none, and the page stays valid UTF-8.
layout_dropping_or_repeating_the_page(Config) when is_list(Config) ->
    Script = embed(~"[\"az-click\"]"),
    Twice = generate_in(Config, "twice", arizona_doc_tail_page, [{arizona_doc_tail_layout, twice}]),
    %% The page itself on a failure: which names it holds depends on what ran before.
    ?assertEqual({true, Twice}, {
        ends_with(Twice, <<"</button>", Script/binary, "</body></html>">>), Twice
    }),
    ?assertEqual(1, embed_count(Twice)),
    ?assertEqual(Twice, unicode:characters_to_binary(Twice)),
    Ignore = generate_in(Config, "ignore", arizona_doc_tail_page, [
        {arizona_doc_tail_layout, ignore}
    ]),
    ?assertEqual(<<"<p>x</p>", Script/binary>>, Ignore).

%% Each file is one page, at the directory its path names; an `index` file is its
%% directory's own page.
collection_writes_a_page_per_file(Config) when is_list(Config) ->
    Src = collection_src(Config, "per_file", [
        {~"index.term", ~"Home"}, {~"docs/index.term", ~"Docs"}, {~"docs/forms.term", ~"Forms"}
    ]),
    Out = subdir(Config, "per_file_out"),
    {Written, []} = arizona_static:generate(Out, [collection(Src)]),
    ?assertEqual(
        [
            filename:join(Out, ~"docs/forms/index.html"),
            filename:join(Out, ~"docs/index.html"),
            filename:join(Out, ~"index.html")
        ],
        Written
    ),
    ?assertEqual(
        [{~"/docs/forms/", ~"Forms"}, {~"/docs/", ~"Docs"}, {~"/", ~"Home"}],
        [{page_path(File), page_title(File)} || File <- Written]
    ).

%% Every page lists the whole collection, itself included, in file path order.
collection_hands_pages_to_every_page(Config) when is_list(Config) ->
    Src = collection_src(Config, "pages", [
        {~"b.term", ~"B"}, {~"a.term", ~"A"}, {~"c/d.term", ~"D"}
    ]),
    {[_, _, _] = Written, []} = arizona_static:generate(subdir(Config, "pages_out"), [
        collection(Src)
    ]),
    Links = [[~"/a/", ~"A"], [~"/b/", ~"B"], [~"/c/d/", ~"D"]],
    [?assertEqual(Links, page_links(File)) || File <- Written].

%% The spec's bindings reach every page, a file's own override them, and `path`
%% and `pages` override both.
collection_bindings_precedence(Config) when is_list(Config) ->
    Src = collection_src(Config, "precedence", [{~"a.term", ~"FromFile"}]),
    Load = fun(File) -> (load_term(File))#{path => ~"loader", pages => loader} end,
    {[Out], []} = arizona_static:generate(
        subdir(Config, "precedence_out"),
        [
            {arizona_static_collection_page, #{dir => Src, match => ~"*", load => Load}, #{
                bindings => #{title => ~"FromSpec", site => ~"Shared", path => ~"spec"}
            }}
        ],
        #{layouts => [{arizona_layout, render}]}
    ),
    Content = read(Out),
    ?assertEqual(~"FromFile", page_title(Out)),
    ?assertEqual(~"/a/", page_path(Out)),
    ?assertEqual([[~"/a/", ~"FromFile"]], page_links(Out)),
    ?assertMatch({_, _}, binary:match(Content, ~"data-site=\"Shared\"")),
    %% `DefaultOpts` reaches a collection's pages too.
    ?assertMatch({_, _}, binary:match(Content, ~"<!DOCTYPE html>")).

%% `match` selects below `dir`, and the page keeps its path below `dir`.
collection_match_selects_files(Config) when is_list(Config) ->
    Src = collection_src(Config, "match", [
        {~"docs/a.term", ~"A"}, {~"docs/a.txt", ~"Text"}, {~"blog/b.term", ~"B"}
    ]),
    Out = subdir(Config, "match_out"),
    {Handler, Collection} = collection(Src),
    ?assertEqual(
        {[filename:join(Out, ~"docs/a/index.html")], []},
        arizona_static:generate(Out, [{Handler, Collection#{match => ~"docs/**/*.term"}}])
    ),
    ?assertEqual(
        {[], []},
        arizona_static:generate(Out, [{Handler, Collection#{match => "*.none"}}])
    ).

collection_takes_a_module_function_loader(Config) when is_list(Config) ->
    Src = collection_src(Config, "mf", [{~"a.term", ~"A"}]),
    {[Out], []} = arizona_static:generate(subdir(Config, "mf_out"), [
        {arizona_static_collection_page, #{
            dir => Src, match => ~"*", load => {?MODULE, load_term}
        }}
    ]),
    ?assertEqual(~"A", page_title(Out)).

%% `dir` takes an asset route's `{priv_dir, App, Path}`, and `load` a binary path
%% whatever the spec's own strings are.
collection_reads_a_priv_dir(Config) when is_list(Config) ->
    Load = fun(File) when is_binary(File) -> #{title => filename:basename(File)} end,
    [
        ?assertMatch(
            {[Out], []} when is_binary(Out),
            arizona_static:generate(subdir(Config, "priv_out"), [
                {arizona_static_collection_page, #{dir => Dir, match => Match, load => Load}}
            ]),
            {Dir, Match}
        )
     || {Dir, Match} <:- [
            {{priv_dir, arizona, ~"static/assets/js"}, ~"arizona-static.min.js"},
            {{priv_dir, arizona, "static/assets/js"}, "arizona-static.min.js"},
            {filename:join(code:priv_dir(arizona), "static/assets/js"), "arizona-static.min.js"}
        ]
    ],
    ?assertEqual(
        ~"arizona-static.min.js",
        page_title(filename:join(subdir(Config, "priv_out"), "arizona-static.min/index.html"))
    ).

%% A file that does not load is one failed page: the others are written, without it
%% in their `pages`, and the entry names the page and keeps the exception.
collection_collects_load_failures(Config) when is_list(Config) ->
    Src = collection_src(Config, "load_failure", [{~"good.term", ~"Good"}]),
    ok = file:write_file(filename:join(Src, ~"bad.term"), ~"not a term"),
    Opts = #{bindings => #{site => ~"S"}},
    {Handler, Collection} = collection(Src),
    {[Good, Last], [{BadSpec, Failure}]} = arizona_static:generate(
        subdir(Config, "load_failure_out"),
        [{Handler, Collection, Opts}, {arizona_static_page, ~"last.html"}]
    ),
    ?assertEqual([[~"/good/", ~"Good"]], page_links(Good)),
    ?assert(filelib:is_regular(Last)),
    ?assertEqual({Handler, ~"bad/index.html", Opts}, BadSpec),
    ?assertMatch({error, {badmatch, {error, _}}, [{?MODULE, load_term, 1, _} | _]}, Failure).

%% Neither file wins: which one would depend on the order they are read in.
collection_refuses_files_naming_one_page(Config) when is_list(Config) ->
    Src = collection_src(Config, "duplicate", [
        {~"a.term", ~"A"}, {~"a/index.term", ~"AIndex"}, {~"b.term", ~"B"}
    ]),
    Out = subdir(Config, "duplicate_out"),
    {[B], Failed} = arizona_static:generate(Out, [collection(Src)]),
    ?assertEqual([[~"/b/", ~"B"]], page_links(B)),
    ?assertEqual(
        [
            {
                {arizona_static_collection_page, ~"a/index.html", #{}},
                {error, {duplicate_outfile, [~"a.term", ~"a/index.term"]}}
            }
        ],
        Failed
    ),
    ?assertNot(filelib:is_regular(filename:join(Out, ~"a/index.html"))).

%% A mistyped `dir` would otherwise build a site with the pages silently missing.
collection_reports_an_unreadable_dir(Config) when is_list(Config) ->
    Spec = collection(subdir(Config, "no_such_dir")),
    ?assertEqual(
        {[], [{Spec, {error, enoent}}]},
        arizona_static:generate(subdir(Config, "no_dir_out"), [Spec])
    ),
    Unknown = collection({priv_dir, no_such_app, ~"pages"}),
    ?assertEqual(
        {[], [{Unknown, {error, bad_name}}]},
        arizona_static:generate(subdir(Config, "no_dir_out"), [Unknown])
    ).

collection_collects_non_map_opts(Config) when is_list(Config) ->
    Src = collection_src(Config, "bad_opts", [{~"a.term", ~"A"}]),
    {Handler, Collection} = collection(Src),
    ?assertMatch(
        {[], [{{Handler, ~"a/index.html", not_a_map}, {error, {badmap, not_a_map}, [_ | _]}}]},
        arizona_static:generate(subdir(Config, "bad_opts_out"), [{Handler, Collection, not_a_map}])
    ).

%% The file keeps its name on disk; only the URL is encoded, segment by segment.
collection_quotes_the_url_path(Config) when is_list(Config) ->
    Src = collection_src(Config, "quoted", [{~"my docs/c# v1.2.term", ~"C"}]),
    Out = subdir(Config, "quoted_out"),
    {[File], []} = arizona_static:generate(Out, [collection(Src)]),
    ?assertEqual(filename:join(Out, ~"my docs/c# v1.2/index.html"), File),
    ?assertEqual(~"/my%20docs/c%23%20v1.2/", page_path(File)).

%% A `.gitkeep`, a `.DS_Store` or an editor's own directory is no page.
collection_skips_dot_names(Config) when is_list(Config) ->
    Src = collection_src(Config, "dots", [
        {~"a.term", ~"A"}, {~".hidden.term", ~"H"}, {~"docs/.x.term", ~"X"}, {~".git/b.term", ~"B"}
    ]),
    ok = file:write_file(filename:join(Src, ~".gitkeep"), <<>>),
    {Handler, Collection} = collection(Src),
    Out = subdir(Config, "dots_out"),
    ?assertEqual(
        {[filename:join(Out, ~"a/index.html")], []},
        arizona_static:generate(Out, [{Handler, Collection#{match => ~"**"}}])
    ).

%% Discovery fails the collection alone: the specs around it are written.
collection_reports_a_bad_match(Config) when is_list(Config) ->
    Src = collection_src(Config, "bad_match", [{~"a.term", ~"A"}]),
    {Handler, Collection} = collection(Src),
    [
        begin
            Spec = {Handler, Collection#{match => Match}},
            {[_, _], [{Failed, Failure}]} = arizona_static:generate(
                subdir(Config, "bad_match_" ++ integer_to_list(N)),
                [{arizona_static_page, ~"first.html"}, Spec, {arizona_static_page, ~"last.html"}]
            ),
            ?assertEqual(Spec, Failed),
            case Expected of
                raised -> ?assertMatch({error, _, [_ | _]}, Failure, Match);
                Error -> ?assertEqual(Error, Failure)
            end
        end
     || {N, {Match, Expected}} <:- lists:enumerate([
            {~"{x", raised},
            {~"", raised},
            {<<16#E9, "*">>, raised},
            {~"../*.term", {error, {unsafe_match, "../*.term"}}},
            {~"/tmp/*.term", {error, {unsafe_match, "/tmp/*.term"}}}
        ])
    ].

%% Past 32 files a map of them no longer iterates in key order.
collection_orders_many_files(Config) when is_list(Config) ->
    Names = [integer_to_binary(N) || N <- lists:seq(100, 150)],
    Src = collection_src(Config, "many", [{<<N/binary, ".term">>, N} || N <- Names]),
    {[First | _] = Written, []} = arizona_static:generate(subdir(Config, "many_out"), [
        collection(Src)
    ]),
    ?assertEqual(Names, [page_title(File) || File <- Written]),
    ?assertEqual(Names, [Title || [_Href, Title] <:- page_links(First)]).

collection_collects_every_loader_exit(Config) when is_list(Config) ->
    Src = collection_src(Config, "exits", [
        {~"error.term", ~"E"}, {~"exit.term", ~"X"}, {~"good.term", ~"G"}, {~"throw.term", ~"T"}
    ]),
    Load = fun(File) ->
        case filename:basename(File, ~".term") of
            ~"good" -> load_term(File);
            Class -> erlang:raise(binary_to_existing_atom(Class), stop, [])
        end
    end,
    {Handler, Collection} = collection(Src),
    {[_Good], Failed} = arizona_static:generate(subdir(Config, "exits_out"), [
        {Handler, Collection#{load => Load}}
    ]),
    ?assertMatch(
        [{error, stop, _}, {exit, stop, _}, {throw, stop, _}],
        [Failure || {_Spec, Failure} <:- Failed]
    ).

%% The name's bytes reach the loader and the output whatever encoding the node reads
%% file names in: `LC_ALL=C` makes it Latin-1, so this runs in a node of its own.
collection_reads_native_file_names(Config) when is_list(Config) ->
    Out = subdir(Config, "native_out"),
    Src = subdir(Config, "native_src"),
    File = filename:join(unicode:characters_to_binary(Src), ~"São.term"),
    ok = filelib:ensure_dir(File),
    ok = file:write_file(File, <<>>),
    [
        begin
            {ok, Peer, _Node} = peer:start(#{
                connection => standard_io,
                args => ["-pa" | code:get_path()] ++ Flag
            }),
            ?assertEqual(Encoding, peer:call(Peer, file, native_name_encoding, [])),
            Spec =
                {arizona_static_collection_page, #{
                    dir => Src, match => ~"São*", load => {?MODULE, load_name}
                }},
            {[Written], []} = peer:call(Peer, arizona_static, generate, [Out, [Spec]]),
            ok = peer:stop(Peer),
            ?assertEqual(~"São", filename:basename(filename:dirname(Written))),
            ?assertEqual(~"São.term", page_title(filename:join(Out, ~"São/index.html"))),
            ?assertEqual(~"/S%C3%A3o/", page_path(filename:join(Out, ~"São/index.html")))
        end
     || {Flag, Encoding} <:- [{["+fnl"], latin1}, {["+fnu"], utf8}]
    ].

%% Neither a collection's page nor a spec's own replaces a page the batch wrote.
a_file_is_written_once(Config) when is_list(Config) ->
    Src = collection_src(Config, "once", [{~"index.term", ~"FromFile"}]),
    Home = {arizona_static_page, "index.html", #{bindings => #{title => ~"Home"}}},
    {Handler, Collection} = collection(Src),
    Page = {Handler, ~"index.html", #{}},
    Out1 = subdir(Config, "once_1"),
    File1 = filename:join(Out1, "index.html"),
    ?assertEqual(
        {[File1], [{Page, {error, {already_written, filename:join(Out1, ~"index.html")}}}]},
        arizona_static:generate(Out1, [Home, {Handler, Collection}])
    ),
    ?assertMatch({_, _}, binary:match(read(File1), ~"Home")),
    Out2 = subdir(Config, "once_2"),
    {[File2], [{Home, {error, {already_written, _}}}]} = arizona_static:generate(Out2, [
        {Handler, Collection}, Home
    ]),
    ?assertEqual(~"FromFile", page_title(File2)),
    %% However the path is spelled.
    {[_], Aliases} = arizona_static:generate(subdir(Config, "once_3"), [
        {arizona_static_page, Outfile}
     || Outfile <- ["a.html", ~"./a.html", "sub/../a.html", ~"x/y/../.././a.html"]
    ]),
    ?assertMatch(
        [
            {error, {already_written, _}},
            {error, {already_written, _}},
            {error, {already_written, _}}
        ],
        [Failure || {_Spec, Failure} <:- Aliases]
    ).

load_name(File) ->
    {ok, <<>>} = file:read_file(File),
    #{title => filename:basename(File)}.

collection(Src) ->
    {arizona_static_collection_page, #{dir => Src, match => ~"**/*.term", load => fun load_term/1}}.

load_term(File) ->
    {ok, [Bindings]} = file:consult(File),
    Bindings.

collection_src(Config, Name, Files) ->
    Src = subdir(Config, Name ++ "_src"),
    [ok = write_term(filename:join(Src, File), Title) || {File, Title} <:- Files],
    Src.

write_term(File, Title) ->
    ok = filelib:ensure_dir(File),
    file:write_file(File, io_lib:format("~p.~n", [#{title => Title}])).

page_path(File) ->
    capture_one(File, ~"data-path=\"([^\"]*)\"").

page_title(File) ->
    capture_one(File, ~"<h1>([^<]*)</h1>").

capture_one(File, Regex) ->
    {match, [Value]} = re:run(read(File), Regex, [{capture, all_but_first, binary}]),
    Value.

page_links(File) ->
    {match, Links} = re:run(
        read(File), ~"<a href=\"([^\"]*)\">([^<]*)</a>", [global, {capture, all_but_first, binary}]
    ),
    Links.

generate_in(Config, Name, Handler, Layouts) ->
    Dir = subdir(Config, Name),
    {[Out], []} = arizona_static:generate(Dir, [{Handler, ~"index.html", #{layouts => Layouts}}]),
    read(Out).

embed(Json) ->
    <<"<script type=\"application/json\" id=\"arizona-attrs\">", Json/binary, "</script>">>.

embed_count(Content) ->
    length(binary:matches(Content, ~"id=\"arizona-attrs\"")).

last_embedded_attrs(Content) ->
    {match, Jsons} = re:run(
        Content,
        ~"<script type=\"application/json\" id=\"arizona-attrs\"[^>]*>(.*?)</script>",
        [global, {capture, all_but_first, binary}]
    ),
    [Json] = lists:last(Jsons),
    json:decode(Json).

%% The page's shell hash aside.
ends_with(Bin0, Suffix) ->
    Bin = re:replace(Bin0, ~" data-shell=\"[^\"]*\"", <<>>, [global, {return, binary}]),
    Size = byte_size(Bin) - byte_size(Suffix),
    Size >= 0 andalso binary:part(Bin, Size, byte_size(Suffix)) =:= Suffix.

generate_with_layout(Config, Name, Handler) ->
    Dir = subdir(Config, Name),
    {[Out], []} = arizona_static:generate(
        Dir, [{Handler, ~"index.html", #{layouts => [{arizona_layout, render}]}}]
    ),
    read(Out).

embedded_attrs(Content) ->
    {match, [Json]} = re:run(
        Content,
        ~"<script type=\"application/json\" id=\"arizona-attrs\"[^>]*>(.*?)</script>",
        [{capture, all_but_first, binary}]
    ),
    json:decode(Json).

%% The page's shell hash, by the element carrying the names.
shell(Content) ->
    {match, [Shell]} = re:run(
        Content,
        ~"id=\"arizona-attrs\" data-shell=\"([^\"]*)\"",
        [{capture, all_but_first, binary}]
    ),
    Shell.

subdir(Config, Name) ->
    filename:join(proplists:get_value(case_dir, Config), Name).

read(Path) ->
    {ok, Bin} = file:read_file(Path),
    Bin.
