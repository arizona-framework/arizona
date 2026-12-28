-module(arizona_render_SUITE).
-include_lib("stdlib/include/assert.hrl").
-include_lib("common_test/include/ct.hrl").
-include("arizona_wire.hrl").
-dialyzer({nowarn_function, fingerprint_absent_when_no_f/1}).
%% These two feed `zip_list_fp/2` / `zip_stream_fp/3` a template that violates
%% `each_template()` on purpose -- that the call now has no success typing IS the
%% assertion, so dialyzer's "will never return" is the expected reading.
-dialyzer({nowarn_function, zip_list_fp_requires_fingerprint/1}).
-dialyzer({nowarn_function, zip_stream_fp_requires_fingerprint/1}).

-export([all/0, groups/0]).
-export([
    effect_in_content_ssr_refused/1,
    effect_in_content_live_refused/1,
    effect_in_content_fingerprint_refused/1,
    effect_in_content_message_names_fix/1,
    to_bin_rejects_non_chardata_list/1,
    render_float_any_magnitude/1,
    diff4_nodiff_shortcircuit/1,
    diff_nodiff_shortcircuit/1,
    error_page_arizona_loc/1,
    error_page_empty_stacktrace/1,
    error_page_error_summaries/1,
    error_page_compile_error_locations/1,
    error_page_escapes_unsafe_chars/1,
    error_page_format_reason_unwraps_loc/1,
    error_page_title_is_user_frame_location/1,
    error_page_format_error_sentence_in_body/1,
    error_page_title_falls_back_to_arizona_loc/1,
    error_page_typical_crash/1,
    error_page_undef/1,
    fingerprint_absent_when_no_f/1,
    fingerprint_payload_with_f/1,
    fingerprint_payload_without_f/1,
    template_without_f_updates_as_markup/1,
    fingerprint_payload_local_slots/1,
    fingerprint_payload_local_content_escaped/1,
    fingerprint_propagated_in_diff/1,
    fingerprint_propagated_in_render2/1,
    fingerprint_propagated_in_render/1,
    no_diff_render/1,
    no_diff_render_with_views/1,
    no_diff_ssr_nested/1,
    render_attr/1,
    render_snapshot_matches_render/1,
    snapshot_observes_like_render/1,
    snapshot_observes_window_and_local/1,
    snapshot_html_matches_render_unprinted/1,
    fingerprint_payload_cross_target_child_raises/1,
    static_attr_escaped/1,
    nav_flash_in_attribute_refused/1,
    nested_command_list_renders_flat/1,
    escape_clean_value_not_rebuilt/1,
    escape_matches_reference/1,
    cr_and_nul_render_as_the_page_holds_them/1,
    textarea_keeps_a_leading_newline/1,
    raw_text_breakout_neutralized/1,
    raw_text_breakout_neutralized_for_chardata/1,
    raw_text_breakout_neutralized_for_atom/1,
    raw_text_static_lead_neutralized/1,
    raw_text_static_trail_neutralized/1,
    raw_text_partial_sequence_at_slot_edge/1,
    raw_text_value_end_completed_by_static/1,
    raw_text_tag_name_needs_delimiter/1,
    json_script_holds_no_markup/1,
    json_script_static_lead_neutralized/1,
    json_script_static_reference_neutralized/1,
    json_script_types/1,
    raw_text_empty_slot_hides_no_static/1,
    raw_text_longest_end_tag_neutralized/1,
    rawtext_elements_markerless/1,
    rawtext_elements_diff_through_element/1,
    noscript_content_is_ordinary_html/1,
    rawtext_element_static_lead_neutralized/1,
    render_nested_sd/1,
    render_nodiff_layout_location_success/1,
    render_nodiff_layout_location_wrapping/1,
    render_nodiff_snapshot/1,
    render_ssr_nested_3tuple_dyn_az/1,
    render_ssr_nested_failure_preserves_deepest_loc/1,
    render_text/1,
    repeated_stateless_distinct_az/1,
    repeated_stateless_diff_targets_each/1,
    nested_stateless_scoped/1,
    each_in_stateless_distinct_containers/1,
    stateful_inside_stateless_ssr_matches_live/1,
    stateless_descriptor_from_conditional_live/1,
    stateful_descriptor_from_conditional_live/1,
    conditional_root_child_toggle_on/1,
    conditional_root_child_toggle_off/1,
    conditional_root_child_branch_change/1,
    descriptor_root_nested_anchor/1,
    ssr_stateful_child_rejects_restricted_id/1,
    stateful_child_rejects_dropped_id/1,
    ssr_root_rejects_restricted_id/1,
    render_to_iolist_nodiff_multi/1,
    render_to_iolist_nodiff_static/1,
    render_to_iolist_nodiff/1,
    render_v_nodiff_snapshot/1,
    render_with_views_no_children/1,
    resolve_id_binary/1,
    resolve_id_template/1,
    ssr_about_page/1,
    ssr_counter_custom_id/1,
    ssr_counter/1,
    ssr_cross_target_child_raises/1,
    ssr_cross_target_layout_raises/1,
    ssr_same_target_json_layout/1,
    ssr_multi_root_json_layout_raises/1,
    ssr_nested_multi_root_json_layout_raises/1,
    ssr_multi_root_inner_json_layout_renders/1,
    ssr_backendless_layout_keeps_page_target/1,
    ssr_backendless_page_in_layout/1,
    ssr_backendless_page_without_target_raises/1,
    ssr_counter_with_bindings/1,
    ssr_each_map/1,
    nested_each_render/1,
    ssr_layouts_empty_list/1,
    ssr_layouts_nest_outer_first/1,
    ssr_layout_splices_non_utf8_page_unchanged/1,
    ssr_layout_splice_adds_no_privileged_tag/1,
    ssr_layout_rejects_stateful/1,
    ssr_layout_rejects_stateful_via_stateless/1,
    ssr_layout_stateful_guard_leaves_no_residue/1,
    ssr_inner_content_from_case_branch_unescaped/1,
    ssr_inner_content_as_stateless_prop_unescaped/1,
    ssr_inner_content_macro_marks_layout_nodiff/1,
    ssr_inner_content_rejects_attribute_value/1,
    ssr_inner_content_rejects_being_measured/1,
    ssr_inner_content_renders_through_raw/1,
    ssr_inner_content_beside_text_in_one_slot/1,
    ssr_inner_content_rejects_runtime_list/1,
    ssr_invalid_chardata_user_value_still_errors/1,
    ssr_escaped_values_match_live/1,
    ssr_escaped_scalars_exact/1,
    ssr_item_value_crash_location/1,
    ssr_top_value_crash_location/1,
    ssr_attr_crash_location/1,
    render_crash_location/1,
    ssr_stateful_in_each_items_matches_live/1,
    ssr_page_with_child/1,
    ssr_nested_local/1,
    ssr_local_app/1,
    ssr_local_init_escaped/1,
    ssr_marker_az_shape/1,
    zip_nested_element/1,
    zip_nested_sd/1,
    zip_static_only/1,
    zip_text_slot/1,
    zip_list_fp_requires_fingerprint/1,
    zip_stream_fp_requires_fingerprint/1
]).

all() ->
    [
        {group, zip},
        {group, render},
        {group, ssr},
        {group, fingerprint},
        {group, error_page},
        {group, nodiff},
        {group, root_dynamic_anchor},
        {group, effect_in_content}
    ].

groups() ->
    [
        {effect_in_content, [parallel], [
            effect_in_content_ssr_refused,
            effect_in_content_live_refused,
            effect_in_content_fingerprint_refused,
            effect_in_content_message_names_fix
        ]},
        {zip, [parallel], [
            zip_static_only,
            zip_text_slot,
            zip_nested_sd,
            zip_nested_element
        ]},
        {root_dynamic_anchor, [parallel], [
            conditional_root_child_toggle_on,
            conditional_root_child_toggle_off,
            conditional_root_child_branch_change,
            descriptor_root_nested_anchor
        ]},
        {render, [parallel], [
            render_text,
            render_attr,
            render_float_any_magnitude,
            static_attr_escaped,
            nav_flash_in_attribute_refused,
            nested_command_list_renders_flat,
            escape_clean_value_not_rebuilt,
            escape_matches_reference,
            cr_and_nul_render_as_the_page_holds_them,
            textarea_keeps_a_leading_newline,
            raw_text_breakout_neutralized,
            raw_text_breakout_neutralized_for_chardata,
            to_bin_rejects_non_chardata_list,
            raw_text_breakout_neutralized_for_atom,
            raw_text_static_lead_neutralized,
            raw_text_static_trail_neutralized,
            raw_text_partial_sequence_at_slot_edge,
            raw_text_value_end_completed_by_static,
            raw_text_tag_name_needs_delimiter,
            json_script_holds_no_markup,
            json_script_static_lead_neutralized,
            json_script_static_reference_neutralized,
            json_script_types,
            raw_text_empty_slot_hides_no_static,
            raw_text_longest_end_tag_neutralized,
            rawtext_elements_markerless,
            rawtext_elements_diff_through_element,
            noscript_content_is_ordinary_html,
            rawtext_element_static_lead_neutralized,
            render_nested_sd,
            render_with_views_no_children,
            repeated_stateless_distinct_az,
            repeated_stateless_diff_targets_each,
            nested_stateless_scoped,
            each_in_stateless_distinct_containers,
            stateful_inside_stateless_ssr_matches_live,
            stateless_descriptor_from_conditional_live,
            stateful_descriptor_from_conditional_live,
            ssr_stateful_child_rejects_restricted_id,
            stateful_child_rejects_dropped_id,
            ssr_root_rejects_restricted_id
        ]},
        {ssr, [parallel], [
            ssr_counter,
            ssr_cross_target_child_raises,
            fingerprint_payload_cross_target_child_raises,
            render_snapshot_matches_render,
            snapshot_observes_like_render,
            snapshot_observes_window_and_local,
            snapshot_html_matches_render_unprinted,
            ssr_cross_target_layout_raises,
            ssr_same_target_json_layout,
            ssr_multi_root_json_layout_raises,
            ssr_nested_multi_root_json_layout_raises,
            ssr_multi_root_inner_json_layout_renders,
            ssr_backendless_layout_keeps_page_target,
            ssr_backendless_page_in_layout,
            ssr_backendless_page_without_target_raises,
            ssr_counter_with_bindings,
            ssr_counter_custom_id,
            ssr_page_with_child,
            ssr_nested_local,
            ssr_local_app,
            ssr_local_init_escaped,
            ssr_marker_az_shape,
            ssr_about_page,
            ssr_each_map,
            nested_each_render,
            ssr_layouts_nest_outer_first,
            ssr_layouts_empty_list,
            ssr_layout_splices_non_utf8_page_unchanged,
            ssr_layout_splice_adds_no_privileged_tag,
            ssr_layout_rejects_stateful,
            ssr_layout_rejects_stateful_via_stateless,
            ssr_layout_stateful_guard_leaves_no_residue,
            ssr_inner_content_from_case_branch_unescaped,
            ssr_inner_content_as_stateless_prop_unescaped,
            ssr_inner_content_macro_marks_layout_nodiff,
            ssr_inner_content_rejects_attribute_value,
            ssr_inner_content_rejects_being_measured,
            ssr_inner_content_renders_through_raw,
            ssr_inner_content_beside_text_in_one_slot,
            ssr_inner_content_rejects_runtime_list,
            ssr_invalid_chardata_user_value_still_errors,
            ssr_escaped_values_match_live,
            ssr_escaped_scalars_exact,
            ssr_item_value_crash_location,
            ssr_top_value_crash_location,
            ssr_attr_crash_location,
            render_crash_location,
            ssr_stateful_in_each_items_matches_live,
            resolve_id_binary,
            resolve_id_template
        ]},
        {fingerprint, [parallel], [
            fingerprint_payload_with_f,
            fingerprint_payload_without_f,
            template_without_f_updates_as_markup,
            fingerprint_payload_local_slots,
            fingerprint_payload_local_content_escaped,
            fingerprint_propagated_in_render,
            fingerprint_propagated_in_render2,
            fingerprint_propagated_in_diff,
            fingerprint_absent_when_no_f,
            zip_list_fp_requires_fingerprint,
            zip_stream_fp_requires_fingerprint
        ]},
        {error_page, [parallel], [
            error_page_typical_crash,
            error_page_empty_stacktrace,
            error_page_undef,
            error_page_escapes_unsafe_chars,
            error_page_arizona_loc,
            render_nodiff_layout_location_wrapping,
            render_nodiff_layout_location_success,
            render_ssr_nested_3tuple_dyn_az,
            render_ssr_nested_failure_preserves_deepest_loc,
            error_page_format_reason_unwraps_loc,
            error_page_title_is_user_frame_location,
            error_page_format_error_sentence_in_body,
            error_page_title_falls_back_to_arizona_loc,
            error_page_error_summaries,
            error_page_compile_error_locations
        ]},
        {nodiff, [parallel], [
            no_diff_render,
            no_diff_render_with_views,
            no_diff_ssr_nested,
            render_to_iolist_nodiff,
            render_to_iolist_nodiff_multi,
            render_to_iolist_nodiff_static,
            render_nodiff_snapshot,
            render_v_nodiff_snapshot,
            diff_nodiff_shortcircuit,
            diff4_nodiff_shortcircuit
        ]}
    ].

%% =============================================================================
%% 1. zip tests
%% =============================================================================

zip_static_only(Config) when is_list(Config) ->
    ?assertEqual([<<"Hello!">>], arizona_render:zip([<<"Hello!">>], [])).

zip_text_slot(Config) when is_list(Config) ->
    ?assertEqual(
        <<"<p>Hello, World!</p>">>,
        iolist_to_binary(
            arizona_render:zip(
                [<<"<p>Hello, ">>, <<"!</p>">>],
                [<<"World">>]
            )
        )
    ).

zip_nested_sd(Config) when is_list(Config) ->
    ?assertEqual(
        <<"<div class=\"foo bar\">ok</div>">>,
        iolist_to_binary(
            arizona_render:zip(
                [<<"<div class=\"">>, <<"\">ok</div>">>],
                [#{s => [<<"foo ">>, <<>>], d => [{<<"i">>, <<"bar">>}]}]
            )
        )
    ).

zip_nested_element(Config) when is_list(Config) ->
    ?assertEqual(
        <<"<div><b>bold</b></div>">>,
        iolist_to_binary(
            arizona_render:zip(
                [<<"<div>">>, <<"</div>">>],
                [#{s => [<<"<b>">>, <<"</b>">>], d => [{<<"i">>, <<"bold">>}]}]
            )
        )
    ).

%% =============================================================================
%% 2. render tests (render/1 -- no views, no dep tracking)
%% =============================================================================

render_text(Config) when is_list(Config) ->
    T = #{
        s => [<<"<p az=\"0\">">>, <<"</p>">>],
        d => [{<<"0">>, fun() -> <<"hello">> end}],
        f => <<"test">>
    },
    {HTML, Snap} = arizona_render:render(T),
    ?assertEqual(<<"<p az=\"0\">hello</p>">>, iolist_to_binary(HTML)),
    ?assertEqual(
        #{s => [<<"<p az=\"0\">">>, <<"</p>">>], d => [{<<"0">>, <<"hello">>}], f => <<"test">>},
        Snap
    ).

%% A float renders at any magnitude in its shortest round-trip form. A fixed
%% decimal count raised `badarg` once the integer part grew long (~1e244), killing
%% the whole render, and rounded small values away to "0.0".
render_float_any_magnitude(Config) when is_list(Config) ->
    T = #{
        s => [<<"<p az=\"0\">">>, <<"</p><i az=\"1\"">>, <<"></i>">>],
        d => [
            {<<"0">>, fun() -> 1.0e300 end},
            {<<"1">>, {attr, <<"data-v">>, fun() -> -1.0e-11 end}}
        ],
        f => <<"test">>,
        backend => arizona_html
    },
    {HTML, _Snap} = arizona_render:render(T),
    ?assertEqual(
        <<"<p az=\"0\">1.0e300</p><i az=\"1\" data-v=\"-1.0e-11\"></i>">>,
        iolist_to_binary(HTML)
    ),
    ?assertEqual(~"1.0e300", arizona_json:wire_attr(~"label", 1.0e300)).

render_attr(Config) when is_list(Config) ->
    T = #{
        s => [<<"<div az=\"0\"">>, <<">ok</div>">>],
        d => [{<<"0">>, {attr, <<"class">>, fun() -> <<"active">> end}}],
        f => <<"test">>,
        backend => arizona_html
    },
    {HTML, Snap} = arizona_render:render(T),
    ?assertEqual(<<"<div az=\"0\" class=\"active\">ok</div>">>, iolist_to_binary(HTML)),
    ?assertEqual(
        #{
            s => [<<"<div az=\"0\"">>, <<">ok</div>">>],
            d => [{<<"0">>, {attr, <<"class">>, <<"active">>}}],
            f => <<"test">>,
            backend => arizona_html
        },
        Snap
    ).

%% P4: a static attribute value is HTML-escaped at compile time (a literal `"`
%% would otherwise terminate the attribute), matching the dynamic-value boundary
%% and escaping exactly once -- a folded effect command (pre-escaped by
%% arizona_effect:encode/1) is not double-escaped.
static_attr_escaped(Config) when is_list(Config) ->
    T = arizona_static_attr_escape:render(#{dyn => ~"p&q"}),
    {HTML0, _Snap} = arizona_render:render(T),
    HTML = iolist_to_binary(HTML0),
    %% Static attribute values entity-escaped (regression: were emitted verbatim).
    ?assertNotEqual(nomatch, binary:match(HTML, ~"title=\"say &quot;hi&quot; &amp; &lt;b&gt;\"")),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"data-x=\"a&amp;b\"")),
    %% A raw `"`/`<` never survives into the markup unescaped.
    ?assertEqual(nomatch, binary:match(HTML, ~"say \"hi\"")),
    %% Dynamic attribute value escaped exactly once (no double `&amp;amp;`).
    ?assertNotEqual(nomatch, binary:match(HTML, ~"data-dyn=\"p&amp;q\"")),
    ?assertEqual(nomatch, binary:match(HTML, ~"&amp;amp;")),
    %% Folded effect command: escaped once by encode/1, emitted verbatim (not re-escaped).
    ?assertNotEqual(nomatch, binary:match(HTML, ~"az-click=\"[0,&quot;inc&quot;]\"")).

%% A navigate/patch `flash` is carried in-process by the socket, for an effect a
%% live handler returns. Rendered into an event attribute, nothing carries it: the
%% browser would navigate without it, losing the message silently and exposing its
%% content in the markup. Refused at render, inside a wrapper too.
nav_flash_in_attribute_refused(Config) when is_list(Config) ->
    Flash = #{~"info" => ~"Saved"},
    Nav = arizona_js:navigate(~"/x", #{flash => Flash}),
    Refused = [
        Nav,
        arizona_js:patch(~"/x", #{flash => Flash}),
        [arizona_js:push_event(~"a"), Nav],
        arizona_js:on_key(enter, Nav),
        arizona_js:transition([Nav]),
        arizona_js:fetch(~"/f", #{on_error => [Nav]})
    ],
    [
        ?assertMatch(
            {flash_outside_live_effect, _}, render_refusal(#{cmd => Cmd})
        )
     || Cmd <- Refused
    ],
    {HTML, _Snap} = arizona_render:render(
        arizona_command_attr:render(#{cmd => arizona_js:navigate(~"/x", #{replace => true})})
    ),
    ?assertNotEqual(nomatch, binary:match(iolist_to_binary(HTML), ~"az-click=\"[10,")).

render_refusal(Bindings) ->
    try arizona_render:render(arizona_command_attr:render(Bindings)) of
        {HTML, _Snap} -> {rendered, iolist_to_binary(HTML)}
    catch
        error:{arizona_loc, _Loc, Reason} -> Reason;
        error:Reason -> Reason
    end.

%% A command list item may itself be a list of commands, or `[]` for none -- the
%% shape a conditional command takes. The list renders as the flat command list
%% it denotes, whichever position the nested or empty item holds, and a list that
%% holds no command at all renders an empty value, which the client skips.
nested_command_list_renders_flat(Config) when is_list(Config) ->
    On = render_bin(arizona_nested_commands:render(#{on => true})),
    Off = render_bin(arizona_nested_commands:render(#{on => false})),
    ?assertNotEqual(
        nomatch,
        binary:match(On, ~"az-click=\"[[0,&quot;x&quot;],[3,&quot;#a&quot;],[2,&quot;#b&quot;]]\"")
    ),
    ?assertNotEqual(nomatch, binary:match(Off, ~"az-click=\"[[0,&quot;x&quot;]]\"")),
    ?assertNotEqual(
        nomatch, binary:match(On, ~"az-dblclick=\"[[3,&quot;#a&quot;],[0,&quot;y&quot;]]\"")
    ),
    ?assertNotEqual(nomatch, binary:match(Off, ~"az-dblclick=\"[[0,&quot;y&quot;]]\"")),
    ?assertNotEqual(nomatch, binary:match(On, ~"az-mouseenter=\"[[3,&quot;#a&quot;]]\"")),
    ?assertNotEqual(nomatch, binary:match(Off, ~"az-mouseenter=\"\"")),
    ?assertNotEqual(
        nomatch, binary:match(Off, ~"az-keyup=\"[[0,&quot;k&quot;],[3,&quot;#k&quot;]]\"")
    ).

render_bin(Template) ->
    {HTML, _Snap} = arizona_render:render(Template),
    iolist_to_binary(HTML).

%% Escaping runs on every dynamic scalar, and almost every value carries no
%% metacharacter at all. A clean value must come back as the *same term* -- term
%% identity is the observable proof that escape/1 short-circuits on the scan
%% instead of rebuilding the binary byte by byte into a fresh accumulator. The
%% escaping itself is unchanged, including a metacharacter at either end and
%% multi-byte UTF-8 either side of one.
escape_clean_value_not_rebuilt(Config) when is_list(Config) ->
    Clean = ~"The quick brown fox jumps over the lazy dog",
    ?assertEqual(Clean, arizona_html:escape(Clean)),
    ?assert(erts_debug:same(Clean, arizona_html:escape(Clean))),
    Utf8 = <<"olá, açúcar e café"/utf8>>,
    ?assert(erts_debug:same(Utf8, arizona_html:escape(Utf8))),
    Empty = <<>>,
    ?assert(erts_debug:same(Empty, arizona_html:escape(Empty))),
    %% All five metacharacters still become their entities.
    ?assertEqual(~"&amp;&lt;&gt;&quot;&#39;", arizona_html:escape(~"&<>\"'")),
    %% First byte, last byte, and a long clean prefix before the first one.
    ?assertEqual(~"&lt;tail", arizona_html:escape(~"<tail")),
    ?assertEqual(~"head&gt;", arizona_html:escape(~"head>")),
    ?assertEqual(
        ~"a long clean prefix &amp; a suffix",
        arizona_html:escape(~"a long clean prefix & a suffix")
    ),
    %% UTF-8 continuation bytes are never mistaken for a metacharacter.
    ?assertEqual(<<"café &amp; tea"/utf8>>, arizona_html:escape(<<"café & tea"/utf8>>)),
    %% A value that does need escaping is a new term, not the input.
    Dirty = ~"a & b",
    ?assertNot(erts_debug:same(Dirty, arizona_html:escape(Dirty))).

%% escape/1 scans 8 and 4 bytes at a time, hands a short tail to the append loop
%% and copies long clean runs as slices, so each of those boundaries is crossed
%% here against a byte-at-a-time reference: every byte value at every offset of a
%% chunk, clean runs either side of the tail and run thresholds, dense and
%% UTF-8-heavy values, and 500 seeded random ones.
escape_matches_reference(Config) when is_list(Config) ->
    Filler = fun(N) -> binary:copy(~"x", N) end,
    EveryByte = [
        <<(Filler(Off))/binary, B, (Filler(40 - Off))/binary>>
     || B <- lists:seq(0, 255), Off <- lists:seq(0, 17)
    ],
    Lens = lists:seq(0, 20) ++ [31, 32, 33, 63, 64, 65, 200],
    Gaps = [
        <<(Filler(A))/binary, M, (Filler(G))/binary, N, (Filler(T))/binary>>
     || A <- [0, 1, 3, 4, 7, 8, 9, 64],
        G <- Lens,
        T <- [0, 1, 2, 3, 15, 16, 17, 40],
        {M, N} <- [{$&, $<}, {$", $'}, {$>, $&}]
    ],
    Dense = [binary:copy(~"<a&b>\"c'", K) || K <- [1, 2, 5, 40]],
    Utf8 = [
        <<"日本語 & ü → 'x' <y> 😀"/utf8>>,
        <<"😀😀😀😀&😀😀😀😀😀😀😀😀😀😀😀😀\"é"/utf8>>,
        unicode:characters_to_binary(
            lists:duplicate(30, 16#3042) ++ "&" ++ lists:duplicate(30, 16#E9)
        )
    ],
    Alphabet = <<"abcXYZ09 &<>\"'=;:\n\t"/utf8, 0, 127, 128, 195, 169, 240, 159, 152, 128>>,
    Random = random_values(500, Alphabet, rand:seed_s(exsss, {17, 29, 43})),
    Inputs = EveryByte ++ Gaps ++ Dense ++ Utf8 ++ Random,
    ?assertEqual([], [I || I <- Inputs, arizona_html:escape(I) =/= reference_escape(I)]).

%% The parser turns a CR byte (alone or before a LF) into a LF and a NUL into U+FFFD
%% (or drops it, in body text) before anything reads the page, while a live update
%% writes its value through the DOM untouched. So an escaped value writes a CR as a
%% reference, which the parser decodes to the CR itself, and a NUL, which no HTML
%% can hold, as U+FFFD: the page then holds what the client's live write holds.
cr_and_nul_render_as_the_page_holds_them(Config) when is_list(Config) ->
    Fffd = <<16#FFFD/utf8>>,
    ?assertEqual(~"a&#13;b", arizona_html:escape(~"a\rb")),
    ?assertEqual(~"a&#13;\nb", arizona_html:escape(~"a\r\nb")),
    ?assertEqual(<<"a", Fffd/binary, "b">>, arizona_html:escape(<<"a", 0, "b">>)),
    ?assertEqual(~"&lt;&#13;&amp;", arizona_html:escape(~"<\r&")),
    Cr = render_bin(arizona_cr_nul:render(#{t => ~"a\r\nb"})),
    ?assertNotEqual(nomatch, binary:match(Cr, ~" title=\"a&#13;\nb\""), Cr),
    ?assertNotEqual(nomatch, binary:match(Cr, ~"-->a&#13;\nb<!--"), Cr),
    ?assertNotEqual(nomatch, binary:match(Cr, ~" value=\"a&#13;\nb\""), Cr),
    ?assertNotEqual(nomatch, binary:match(Cr, ~">\na&#13;\nb</textarea>"), Cr),
    %% The `?local` initial and its static affix both keep their CR.
    ?assertNotEqual(nomatch, binary:match(Cr, ~" title=\"x&#13;\ny\""), Cr),
    ?assertNotEqual(nomatch, binary:match(Cr, ~" value=\"x&#13;\ny\""), Cr),
    ?assertEqual(nomatch, binary:match(Cr, ~"\r"), Cr),
    Nul = render_bin(arizona_cr_nul:render(#{t => <<"a", 0, "b">>})),
    ?assertNotEqual(nomatch, binary:match(Nul, <<" title=\"a", Fffd/binary, "b\"">>), Nul),
    ?assertNotEqual(nomatch, binary:match(Nul, <<"-->a", Fffd/binary, "b<!--">>), Nul),
    ?assertNotEqual(nomatch, binary:match(Nul, <<">\na", Fffd/binary, "b</textarea>">>), Nul),
    ?assertEqual(nomatch, binary:match(Nul, <<0>>), Nul),
    %% The live diff ships the value itself (the client writes it, see
    %% arizona-escape.test.js); a re-rendered textarea's content is markup, escaped
    %% as the page is.
    {_, Snap0, V0} = arizona_render:render(arizona_cr_nul:render(#{t => ~"i"}), #{}),
    {Ops, _, _} = arizona_diff:diff(
        arizona_cr_nul:render(#{t => ~"a\r\nb"}), Snap0, V0, #{t => true}
    ),
    ?assertMatch(
        [
            [?OP_SET_ATTR, _, ~"title", ~"a\r\nb"],
            [?OP_TEXT, _, ~"a\r\nb"],
            [?OP_SET_ATTR, _, ~"value", ~"a\r\nb"],
            [?OP_TEXT, _, #{~"d" := [~"a&#13;\nb"]}]
        ],
        Ops
    ).

%% The parser drops a newline right after a `<textarea>` start tag (a reference to one
%% included), while a live update writes the content through the DOM, keeping it. So
%% the start tag is followed by a newline of its own, the one the parser drops, and a
%% value starting with one keeps it on the page as in a live update.
textarea_keeps_a_leading_newline(Config) when is_list(Config) ->
    HTML = render_bin(arizona_cr_nul:render(#{t => ~"\nX"})),
    ?assertNotEqual(nomatch, binary:match(HTML, ~" az-ctl=\"content\">\n\nX</textarea>"), HTML),
    Empty = render_bin(arizona_cr_nul:render(#{t => <<>>})),
    ?assertNotEqual(nomatch, binary:match(Empty, ~" az-ctl=\"content\">\n</textarea>"), Empty),
    {_, Snap0, V0} = arizona_render:render(arizona_cr_nul:render(#{t => ~"i"}), #{}),
    {Ops, _, _} = arizona_diff:diff(arizona_cr_nul:render(#{t => ~"\nX"}), Snap0, V0, #{t => true}),
    ?assertMatch([_, _, _, [?OP_TEXT, _, #{~"d" := [~"\nX"], ~"s" := [<<>>, <<>>]}]], Ops),
    %% An SVG `textArea` is foreign content: the parser drops no newline after it.
    Svg = render_bin(arizona_cr_nul:svg(#{t => ~"\nX"})),
    ?assertMatch({match, _}, re:run(Svg, ~"<textArea[^>]*><!--az:[^>]*-->\nX<"), Svg),
    %% It is no HTML form control either: no `az-ctl`.
    ?assertEqual(nomatch, binary:match(Svg, ~"az-ctl"), Svg),
    %% An SVG `desc` or `title` parses its content as HTML again: a textarea there is an
    %% HTML one, RCDATA (no markers inside), and gets the newline and its `az-ctl`.
    Desc = render_bin(arizona_cr_nul:svg_desc(#{t => ~"\nX"})),
    ?assertEqual(
        {match, [[~"desc"], [~"title"]]},
        re:run(
            Desc,
            ~"<(desc|title)><textarea az=\"[^\"]*\" az-ctl=\"content\">\n\nX</textarea>",
            [global, {capture, all_but_first, binary}]
        ),
        Desc
    ).

%% Seeded values over `Alphabet`, the rand state threaded explicitly so the
%% process-global state is left alone.
random_values(0, _Alphabet, _State) ->
    [];
random_values(N, Alphabet, State0) ->
    {Len, State1} = rand:uniform_s(300, State0),
    {Value, State} = random_value(Len, Alphabet, State1, <<>>),
    [Value | random_values(N - 1, Alphabet, State)].

random_value(0, _Alphabet, State, Acc) ->
    {Acc, State};
random_value(Len, Alphabet, State0, Acc) ->
    {I, State} = rand:uniform_s(byte_size(Alphabet), State0),
    random_value(Len - 1, Alphabet, State, <<Acc/binary, (binary:at(Alphabet, I - 1))>>).

reference_escape(Bin) ->
    <<<<(reference_entity(C))/binary>> || <<C>> <= Bin>>.

reference_entity($&) -> ~"&amp;";
reference_entity($<) -> ~"&lt;";
reference_entity($>) -> ~"&gt;";
reference_entity($") -> ~"&quot;";
reference_entity($') -> ~"&#39;";
reference_entity($\r) -> ~"&#13;";
reference_entity(0) -> <<16#FFFD/utf8>>;
reference_entity(C) -> <<C>>.

%% P9: a dynamic value in a raw-text element (<script>) renders verbatim, but a
%% `</script>` in the value would break out into HTML parsing. The backend's
%% neutralize_raw_text/4 neutralizes the close tag (inserting a backslash), transparently for
%% JSON, while a benign value is left byte-for-byte unchanged.
raw_text_breakout_neutralized(Config) when is_list(Config) ->
    Payload = ~"{\"x\":\"</script><img src=x onerror=alert(1)>\"}",
    Hostile = iolist_to_binary(
        element(1, arizona_render:render(arizona_raw_text_script:render(#{json => Payload})))
    ),
    %% The literal close-tag breakout no longer appears -- it is broken with a backslash.
    ?assertEqual(nomatch, binary:match(Hostile, ~"</script><img")),
    ?assertNotEqual(nomatch, binary:match(Hostile, ~"<\\/script><img")),
    %% Case-insensitive: `</STYLE` is neutralized too.
    Styleish = iolist_to_binary(
        element(1, arizona_render:render(arizona_raw_text_script:render(#{json => ~"a</STYLE>b"})))
    ),
    ?assertEqual(nomatch, binary:match(Styleish, ~"</STYLE>")),
    ?assertNotEqual(nomatch, binary:match(Styleish, ~"<\\/STYLE>")),
    %% A benign value passes through byte-for-byte (no false neutralization, no escaping).
    Benign = iolist_to_binary(
        element(1, arizona_render:render(arizona_raw_text_script:render(#{json => ~"{\"a\":1<2}"})))
    ),
    ?assertNotEqual(nomatch, binary:match(Benign, ~"{\"a\":1<2}")),
    %% The double-escape breakout, which neutralizing only the close tag misses:
    %% `<!--` puts the tokenizer in script-data-escaped state and a following
    %% `<script` in script-data-double-escaped, where the element's OWN
    %% `</script>` no longer closes it -- the rest of the document (the Arizona
    %% bootstrap script included) is swallowed and the view never connects.
    %% Neither half may survive into the emitted bytes.
    Nasty = ~"<!--<script>alert(1)</script>",
    Double = render_json_script(json:encode(#{~"x" => Nasty})),
    %% Exactly one open and one close tag -- the element's own. The payload's are gone.
    ?assertEqual(1, length(binary:matches(Double, ~"<script"))),
    ?assertEqual(1, length(binary:matches(Double, ~"</script>"))),
    ?assertEqual([], binary:matches(Double, ~"<!--")),
    %% ...and the rewrite stays transparent for the documented use: the emitted
    %% bytes are still the same JSON value, so a legitimate blob that happens to
    %% carry those sequences is neutralized without being corrupted.
    ?assertEqual(#{~"x" => Nasty}, json:decode(script_content(Double))),
    %% Tag names match case-insensitively, as the HTML tokenizer does. `<!--`
    %% and `<script` become `\u003c` rather than the close tag's `<\` because
    %% `\!`/`\s` are not valid JSON escapes while `\u003c` is (and both decode
    %% back to `<` in a JSON or JavaScript string).
    ?assertEqual(~"\\u003c!--", arizona_html:neutralize_raw_text(script, <<>>, <<>>, ~"<!--")),
    ?assertEqual(
        ~"\\u003cSCRIPT>", arizona_html:neutralize_raw_text(script, <<>>, <<>>, ~"<SCRIPT>")
    ),
    %% A lone `<` that begins none of those sequences is still left alone.
    ?assertEqual(~"a < b <!x", arizona_html:neutralize_raw_text(script, <<>>, <<>>, ~"a < b <!x")),
    %% The tag picks the policy: <style> is RAWTEXT, so the script-data rewrites do
    %% not apply there (they would defend nothing and corrupt the CSS), while its
    %% own close tag still does.
    ?assertEqual(
        ~"<!--<script>", arizona_html:neutralize_raw_text(style, <<>>, <<>>, ~"<!--<script>")
    ),
    ?assertEqual(
        ~"a<\\/style>b", arizona_html:neutralize_raw_text(style, <<>>, <<>>, ~"a</style>b")
    ).

%% Render the raw-text fixture and keep only the <script> element's content, so a
%% breakout that survived would truncate the slice and fail the caller's decode.
%% Split on the open tag's closing `>` rather than a literal attribute list: a
%% raw-text element holding a dynamic now carries an `az`, and the point of these
%% tests is the CONTENT's neutralization, not the tag's attributes.
script_content(HTML) ->
    [_Before, Rest0] = binary:split(HTML, ~"<script"),
    [_OpenTagAttrs, Rest] = binary:split(Rest0, ~">"),
    [Content, _After] = binary:split(Rest, ~"</script>"),
    Content.

%% Bind the value EXACTLY as produced -- no iolist_to_binary. `json:encode/1` returns
%% iodata, and `?raw(json:encode(Data))` is the remedy the compile error and both doc
%% files hand the author, so the neutralizer has to meet it in that shape.
render_json_script(Json) ->
    Template = arizona_raw_text_script:render(#{json => Json}),
    iolist_to_binary(element(1, arizona_render:render(Template))).

%% The documented remedy is `?raw(json:encode(Data))`, and json:encode/1 returns
%% IODATA, not a binary. A neutralizer that only matches binaries would wave the
%% breakout straight through on the one form the framework tells users to write.
%% Charlists and nested iolists must behave identically to the flat binary.
raw_text_breakout_neutralized_for_chardata(Config) when is_list(Config) ->
    Nasty = ~"</script><img src=x onerror=alert(1)>",
    Encoded = json:encode(#{~"a" => Nasty}),
    ?assertNot(is_binary(Encoded)),
    HTML = render_json_script(Encoded),
    %% The payload's close tag is gone; only the element's own remains.
    ?assertEqual(nomatch, binary:match(HTML, ~"</script><img")),
    ?assertEqual(1, length(binary:matches(HTML, ~"</script>"))),
    %% ...and the value still round-trips as the same JSON it was.
    ?assertEqual(#{~"a" => Nasty}, json:decode(script_content(HTML))),
    %% Byte-identical to the flat-binary path -- iodata is not a second policy.
    ?assertEqual(render_json_script(iolist_to_binary(Encoded)), HTML),
    %% A charlist and a deeply nested iolist neutralize the same way.
    ?assertEqual(
        ~"a<\\/script>b", arizona_html:neutralize_raw_text(script, <<>>, <<>>, "a</script>b")
    ),
    ?assertEqual(
        ~"a<\\/script>b",
        arizona_html:neutralize_raw_text(script, <<>>, <<>>, [~"a", [~"</scr", "ipt>"], ~"b"])
    ),
    %% Through the ?raw opt-out, which is the only shape a script slot can carry.
    ?assertEqual(
        {arizona_raw, ~"x<\\/script>"},
        arizona_html:neutralize_raw_text(script, <<>>, <<>>, {arizona_raw, ["x", ~"</script>"]})
    ),
    %% Chardata that will not decode (invalid UTF-8) is named by to_bin/1, called
    %% here so the error is raised inside the slot's located evaluation.
    Undecodable = [<<255>>],
    ?assertError(
        {non_utf8_render, 255, 0}, arizona_html:neutralize_raw_text(script, <<>>, <<>>, Undecodable)
    ).

%% The template's own static text sits right beside a slot, so the `<` that starts
%% a breakout can be the STATIC's last byte while the value supplies the rest. A
%% check confined to the `<` inside the value misses that with a single slot: the
%% value's first byte is what has to change, escaped so it decodes back to itself.
raw_text_static_lead_neutralized(Config) when is_list(Config) ->
    Lead = fun(V) -> script_content(render_raw_text(lead, V)) end,
    Nasty = ~"/script><img src=x onerror=alert(1)>",
    LeadHTML = render_raw_text(lead, Nasty),
    ?assertEqual(nomatch, binary:match(LeadHTML, ~"</script><img")),
    ?assertEqual(1, length(binary:matches(LeadHTML, ~"</script>"))),
    ?assertEqual(~"var s = '<\\u002fscript><img src=x onerror=alert(1)>';", Lead(Nasty)),
    %% Same on the render-once path, where the content is not folded.
    ?assertEqual(
        ~"var s = '<\\u002fscript><img src=x onerror=alert(1)>';",
        script_content(render_raw_text(lead_nodiff, Nasty))
    ),
    %% The script-data openers, completed by the value after a static `<`.
    ?assertEqual(~"var s = '<\\u0021--';", Lead(~"!--")),
    ?assertEqual(~"var s = '<\\u0073cript>';", Lead(~"script>")),
    %% A partial opener in the static (`</`, or the whole `</script` name) is
    %% completed by the value's first byte just the same -- even a lone delimiter.
    ?assertEqual(
        ~"h += '</\\u0053TYLE x';", script_content(render_raw_text(lead_close, ~"STYLE x"))
    ),
    ?assertEqual(~"h += '</script\\u003e';", script_content(render_raw_text(lead_name, ~">"))),
    %% Nothing to complete: left byte for byte. `/scripts` and the static-supplied
    %% `'` after `/script` are not tag-name delimiters, so no end tag forms.
    ?assertEqual(~"var s = '</x';", Lead(~"/x")),
    ?assertEqual(~"var s = '</scripts';", Lead(~"/scripts")),
    ?assertEqual(~"var s = '</script';", Lead(~"/script")),
    ?assertEqual(~"h += '</scripts';", script_content(render_raw_text(lead_name, ~"s"))),
    %% <style> is RAWTEXT: only the close tag matters, broken with a CSS escape
    %% (`\2f ` is `/` to a CSS parser), and `<!--` is left as the CSS token it is.
    Style = render_raw_text(style_lead, ~"/style>body{}"),
    ?assertEqual(1, length(binary:matches(Style, ~"</style>"))),
    ?assertEqual(~"a::after{content:'<\\2f style>body{}'}", style_content(Style)),
    ?assertEqual(~"a::after{content:'<!--'}", style_content(render_raw_text(style_lead, ~"!--"))).

%% The other side: a value ending in a partial sequence that the FOLLOWING static
%% completes (`</scr` + `ipt>`) is neutralized at the value's own `<`.
raw_text_static_trail_neutralized(Config) when is_list(Config) ->
    HTML = render_raw_text(trail, ~"x</scr"),
    ?assertEqual(1, length(binary:matches(HTML, ~"</script>"))),
    ?assertEqual(~"h = 'x<\\/script>';", script_content(HTML)),
    %% `</s` + `ipt>` spells no tag: untouched.
    ?assertEqual(~"h = 'x</sipt>';", script_content(render_raw_text(trail, ~"x</s"))).

%% Where another slot follows (or precedes) a value, the bytes on the other side are
%% unknown when the value is checked, so a value ENDING in a strict prefix of a
%% breakout sequence (`<`, `</scr`, `<!`, `<scr`) is neutralized as if the rest
%% followed. Without that, one attacker-controlled slot beside a constant one, or
%% two slots split across a static, reassemble a close tag or the double escape.
raw_text_partial_sequence_at_slot_edge(Config) when is_list(Config) ->
    Img = ~"<img src=x onerror=alert(1)>",
    Nasty = <<"/script>", Img/binary>>,
    Contained = fun(HTML) ->
        ?assertEqual(nomatch, binary:match(HTML, <<"</script>", Img/binary>>)),
        ?assertEqual(1, length(binary:matches(HTML, ~"</script>")))
    end,
    %% A constant `?raw` ending in `<`, then the attacker's slot.
    Const = render_raw_text(const_lead, Nasty),
    Contained(Const),
    ?assertEqual(<<"var s='\\u003c/script>", Img/binary, "';">>, script_content(Const)),
    %% Same through a conditional `?raw`.
    Contained(render_script(cond_lead, #{m => a, v => Nasty})),
    %% Two slots split by a static byte: `</scr` + `i` + `pt>`.
    Split = render_script(split, #{a => ~"</scr", b => <<"pt>", Img/binary>>}),
    Contained(Split),
    ?assertEqual(<<"x='<\\/script>", Img/binary, "';">>, script_content(Split)),
    %% A static `<`, then `/scr`, then `ipt>` in the next slot.
    Two = render_script(lead_two, #{a => ~"/scr", b => <<"ipt>", Img/binary>>}),
    Contained(Two),
    ?assertEqual(<<"x='<\\u002fscript>", Img/binary, "';">>, script_content(Two)),
    %% Three slots reaching the double escape (`<!` / `--<scr` / `ipt>`), which
    %% would swallow the rest of the document.
    Three = render_script(three, #{a => ~"<!", b => ~"--<scr", c => ~"ipt>"}),
    ?assertEqual([], binary:matches(Three, ~"<!--")),
    ?assertEqual(1, length(binary:matches(Three, ~"<script"))),
    ?assertEqual(~"x='\\u003c!--\\u003cscript>';", script_content(Three)),
    %% <style>: a constant `<`, then `/style>...`.
    Style = render_raw_text(style_const_lead, <<"/style>", Img/binary>>),
    ?assertEqual(nomatch, binary:match(Style, <<"</style>", Img/binary>>)),
    ?assertEqual(<<"a{content:'<\\/style>", Img/binary, "'}">>, style_content(Style)).

%% A value ending in `<` or `<!` that the static after it completes is caught at the
%% value's own `<`.
raw_text_value_end_completed_by_static(Config) when is_list(Config) ->
    Bang = render_raw_text(trail_static, ~"<!"),
    ?assertEqual([], binary:matches(Bang, ~"<!--")),
    ?assertEqual(~"x='\\u003c!--<script>'", script_content(Bang)),
    ?assertEqual(~"x='<--<script>'", script_content(render_raw_text(trail_static, ~"<"))),
    %% Nothing to complete: untouched.
    ?assertEqual(~"x='a<b--<script>'", script_content(render_raw_text(trail_static, ~"a<b"))).

render_script(Fun, Bindings) ->
    iolist_to_binary(element(1, arizona_render:render(arizona_raw_text_script:Fun(Bindings)))).

%% The tokenizer reads `script`/`style` as a tag name only when whitespace (tab, LF,
%% FF, CR -- which preprocessing turns into LF -- or space), `/` or `>` follows it.
%% Matching the bare prefix rewrote ordinary JavaScript into a syntax error
%% (`i<scripts.length` became `i<\scripts.length`).
raw_text_tag_name_needs_delimiter(Config) when is_list(Config) ->
    Content = fun(V) -> script_content(render_json_script(V)) end,
    Loop = ~"for(var i=0;i<scripts.length;i++){}",
    ?assertEqual(Loop, Content(Loop)),
    ?assertEqual(~"a</scripts.b", Content(~"a</scripts.b")),
    ?assertEqual(~"a</styles", Content(~"a</styles")),
    ?assertEqual(~"a<scriptx", Content(~"a<scriptx")),
    %% Every delimiter still forms the tag, and so does the end of the value -- the
    %% element's end or another slot may supply the delimiter.
    [
        ?assertEqual(<<"a<\\/script", D/binary, "b">>, Content(<<"a</script", D/binary, "b">>))
     || D <- [~"\t", ~"\n", ~"\f", ~"\r", ~" ", ~"/", ~">"]
    ],
    ?assertEqual(~"a<\\/SCRIPT", Content(~"a</SCRIPT")),
    ?assertEqual(~"a\\u003cscript b", Content(~"a<script b")),
    ?assertEqual(~"a\\u003cscript", Content(~"a<script")).

render_raw_text(Fun, V) ->
    iolist_to_binary(element(1, arizona_render:render(arizona_raw_text_script:Fun(#{v => V})))).

style_content(HTML) ->
    [_Before, Rest0] = binary:split(HTML, ~"<style"),
    [_OpenTagAttrs, Rest] = binary:split(Rest0, ~">"),
    [Content, _After] = binary:split(Rest, ~"</style>"),
    Content.

%% `<xmp>`, `<iframe>`, `<noembed>` and `<noframes>` are RAWTEXT to the HTML parser,
%% exactly like `<style>`: a comment marker or an entity in their content is literal
%% text. A slot there must therefore be markerless and verbatim, and a value must not
%% close the element -- whose end tag is its OWN name, not `</script`/`</style`.
rawtext_elements_markerless(Config) when is_list(Config) ->
    [
        begin
            HTML = render_rawtext_element(Fun, ~"a&b"),
            ?assertEqual(nomatch, binary:match(HTML, [~"<!--az:", ~"&amp;"])),
            ?assertNotEqual(nomatch, binary:match(HTML, <<">a&b</", Name/binary, ">">>)),
            Upper = string:uppercase(Name),
            Hostile = render_rawtext_element(
                Fun, <<"</", Upper/binary, "><img src=x onerror=alert(1)>">>
            ),
            ?assertEqual(nomatch, binary:match(Hostile, <<"</", Upper/binary, "><img">>)),
            ?assertEqual(1, length(binary:matches(Hostile, <<"</", Name/binary, ">">>)))
        end
     || {Fun, Name} <- rawtext_elements()
    ].

%% A JSON script's content may be parsed as markup (its component renders inside an
%% `<svg>`), so its values hold no `<`, which would start an element, and no `&`, whose
%% references would decode into the JSON. The page, a live page's first render and its
%% diffs, and a generated file all carry them so, wherever the script is written.
json_script_holds_no_markup(Config) ->
    Data = #{~"a" => ~"<img src=x onerror=alert(1)></script><!--", ~"b" => ~"&quot;,&amp;"},
    Islands = fun(HTML) ->
        [
            begin
                [_Tag, Rest] = binary:split(Element, ~">"),
                [Content, _After] = binary:split(Rest, ~"</script>"),
                ?assertEqual(nomatch, binary:match(Content, [~"<", ~"&"])),
                json:decode(Content)
            end
         || Element <- tl(binary:split(HTML, ~"<script", [global]))
        ]
    end,
    Opts = #{bindings => #{data => Data}},
    SSR = iolist_to_binary(arizona_render:render_view_to_iolist(arizona_json_island, Opts)),
    ?assertEqual([Data, Data, Data], Islands(SSR)),

    Dir = filename:join(?config(priv_dir, Config), "json_script"),
    {[Out], []} = arizona_static:generate(Dir, [
        {arizona_json_island, ~"index.html", #{bindings => #{data => Data}}}
    ]),
    {ok, Page} = file:read_file(Out),
    %% The last one is the page's own list of event names.
    ?assertEqual([Data, Data, Data], lists:sublist(Islands(Page), 3)),

    {ok, Pid} = arizona_live:start_link(arizona_json_island, #{data => Data}, undefined, []),
    {ok, ~"island", Payload, _Observed} = arizona_live:mount_and_render(Pid),
    Live = iolist_to_binary(json:encode(Payload)),
    ?assertEqual(nomatch, binary:match(Live, [~"<img", ~"&quot;"])),
    ?assertEqual(3, length(binary:matches(Live, ~"u003cimg"))),

    Next = Data#{~"c" => ~"<b>"},
    {ok, Ops, _, _} = arizona_live:handle_event(Pid, ~"island", ~"set", Next),
    %% One op per script, each the script's whole content.
    ?assertEqual(3, length(Ops)),
    [
        begin
            ?assertEqual(nomatch, binary:match(Json, [~"<", ~"&"])),
            ?assertEqual(Next, json:decode(Json))
        end
     || [?OP_TEXT, _Az, #{~"d" := [Json]}] <:- Ops
    ].

%% The `<` may be the static text's: any byte that would start a tag or a comment after
%% it is escaped, and one that would not is left as it is.
json_script_static_lead_neutralized(Config) when is_list(Config) ->
    Lead = fun(V) ->
        script_content(
            iolist_to_binary(
                element(1, arizona_render:render(arizona_json_island:lead(#{v => V})))
            )
        )
    end,
    ?assertEqual(~"\"<\\u0069mg src=x>\"", Lead(~"img src=x>")),
    ?assertEqual(~"\"<\\u002fscript>\"", Lead(~"/script>")),
    ?assertEqual(~"\"<\\u0021--\"", Lead(~"!--")),
    ?assertEqual(~"\"<\\u003fx\"", Lead(~"?x")),
    ?assertEqual(~"\"< 1\"", Lead(~" 1")),
    ?assertEqual(~"\"<\"", Lead(<<>>)).

%% A `&` ending the static text begins a character reference where the content is parsed
%% as markup, so a value cannot carry it on, nor through an empty slot between.
json_script_static_reference_neutralized(Config) when is_list(Config) ->
    Ref = fun(A, V) ->
        script_content(
            iolist_to_binary(
                element(1, arizona_render:render(arizona_json_island:lead_ref(#{a => A, v => V})))
            )
        )
    end,
    Attack = ~"quot;,\"x\":\"1",
    ?assertEqual(~"{\"u\":\"a&\\u0071uot;,\"x\":\"1\"}", Ref(<<>>, Attack)),
    ?assertEqual(~"{\"u\":\"a&\\u0071uot;\"}", Ref(~"quot;", <<>>)),
    ?assertEqual(~"{\"u\":\"a&\\u0023x22;\"}", Ref(<<>>, ~"#x22;")),
    ?assertEqual(~"{\"u\":\"a&\\u0071uo\\u0074;\"}", Ref(~"quo", ~"t;")),
    ?assertEqual(~"{\"u\":\"a&\\u00334\"}", Ref(<<>>, 34)),
    ?assertEqual(~"{\"u\":\"a&=b\"}", Ref(<<>>, ~"=b")).

%% A slot may be empty, or become empty while its neighbour stays as it was, so a value
%% is safe beside the static text before it from the start: on the page, a live render,
%% and in both directions of a diff, which ships the neighbour's value unchanged.
raw_text_empty_slot_hides_no_static(Config) when is_list(Config) ->
    Img = ~"><img src=x onerror=alert(1)>",
    [
        begin
            Value = <<Nasty/binary, Img/binary>>,
            Tmpl = fun(A) -> arizona_raw_text_script:Fun(#{a => A, v => Value}) end,
            Closed = fun(HTML) -> length(binary:matches(HTML, <<"</", Name/binary, ">">>)) end,
            ?assertEqual(1, Closed(iolist_to_binary(element(1, arizona_render:render(Tmpl(~"")))))),
            {HTML, Snap, _Views} = arizona_render:render(Tmpl(From), #{}),
            ?assertEqual({Fun, From, 1}, {Fun, From, Closed(iolist_to_binary(HTML))}),
            {Ops, _} = arizona_diff:diff(Tmpl(To), Snap),
            ?assertEqual({Fun, To, []}, {Fun, To, [Op || Op <- Ops, Closed(zip_op(Op)) =/= 0]})
        end
     || {Fun, Name, Nasty} <- [
            {gap_script, ~"script", ~"/script"},
            {gap_json, ~"script", ~"/script"},
            {gap_style, ~"style", ~"/style"},
            {gap_title, ~"title", ~"/title"},
            {gap_textarea, ~"textarea", ~"/textarea"},
            {gap_xmp, ~"xmp", ~"/xmp"},
            {gap_static, ~"script", ~"pt"},
            {gap_nodiff, ~"script", ~"/script"}
        ],
        {From, To} <- [{~"a", ~""}, {~"", ~"a"}]
    ],
    %% The markup start a JSON script also guards.
    ?assertEqual(
        ~"\"<\\u0069mg src=x>\"",
        script_content(render_script(gap_json, #{a => ~"", v => ~"img src=x>"}))
    ).

%% `</textarea` is longer than the other end tags: the value alone may hold all of it
%% after a static `<`, whatever static follows, or only the byte that ends its name.
raw_text_longest_end_tag_neutralized(Config) when is_list(Config) ->
    [
        ?assertEqual(1, length(binary:matches(render_raw_text(Fun, V), ~"</textarea>")))
     || {Fun, V} <- [{textarea_lead, ~"/textarea><b>"}, {textarea_name, ~"><b>"}]
    ].

%% The content an op ships: its text, or its template with the values in place.
zip_op([?OP_TEXT, _Az, #{~"s" := [S | Statics], ~"d" := Dynamics}]) ->
    iolist_to_binary([S | lists:zipwith(fun(D, After) -> [D, After] end, Dynamics, Statics)]);
zip_op([?OP_TEXT, _Az, Text]) when is_binary(Text) ->
    Text.

%% Which scripts hold JSON. Any other keeps the script rule, where a `<` may be an
%% operator.
json_script_types(Config) when is_list(Config) ->
    Format = fun(Type) -> arizona_html:data_format(script, #{~"type" => Type}) end,
    [
        ?assertEqual(json, Format(Type))
     || Type <- [
            ~"application/json",
            ~" Application/JSON ; charset=utf-8",
            ~"\r\n\t\fapplication/json\r\n",
            ~"text/json",
            ~"application/ld+json",
            ~"importmap",
            ~"speculationrules"
        ]
    ],
    [
        ?assertEqual(none, Format(Type))
     || Type <- [~"", ~"module", ~"text/javascript", ~"text/x-template", ~"+json", ~"json"]
    ],
    ?assertEqual(json, arizona_html:data_format(~"SCRIPT", #{~"TYPE" => ~"application/json"})),
    ?assertEqual(none, arizona_html:data_format(script, #{})),
    ?assertEqual(none, arizona_html:data_format(style, #{~"type" => ~"application/json"})).

%% Markerless does not mean frozen: like `<style>`, the content folds into one nested
%% template at the element's own `az`, so a change re-renders that element's content.
rawtext_elements_diff_through_element(Config) when is_list(Config) ->
    [
        begin
            T0 = arizona_raw_text_elements:Fun(#{v => ~"a"}),
            {HTML0, Snap0, _V0} = arizona_render:render(T0, #{}),
            {Ops, _Snap1} = arizona_diff:diff(arizona_raw_text_elements:Fun(#{v => ~"b"}), Snap0),
            ?assertMatch([[?OP_TEXT, _, #{~"d" := [~"b"]}]], Ops),
            [[?OP_TEXT, Az, _Payload]] = Ops,
            %% The target is the element itself, not a marker inside it.
            ?assertNotEqual(
                nomatch,
                binary:match(
                    iolist_to_binary(HTML0), <<"<", Name/binary, " az=\"", Az/binary, "\"">>
                )
            )
        end
     || {Fun, Name} <- rawtext_elements()
    ].

%% The static-neighbour rule reaches the other RAWTEXT elements too: a static `<`
%% then a value `/xmp>...` closes an `<xmp>`. Nothing decodes there, so the break is
%% a backslash, which an `<xmp>` shows; `</script>` cannot close an `<xmp>`, so it is
%% left alone rather than given a visible backslash for nothing.
rawtext_element_static_lead_neutralized(Config) when is_list(Config) ->
    Img = ~"<img src=x onerror=alert(1)>",
    HTML = render_rawtext_element(xmp_lead, <<"/xmp>", Img/binary>>),
    ?assertEqual(nomatch, binary:match(HTML, <<"</xmp>", Img/binary>>)),
    ?assertEqual(1, length(binary:matches(HTML, ~"</xmp>"))),
    ?assertNotEqual(nomatch, binary:match(HTML, <<">a<\\/xmp>", Img/binary, "</xmp>">>)),
    Cross = render_rawtext_element(xmp, ~"a</script>b</style>"),
    ?assertNotEqual(nomatch, binary:match(Cross, ~">a</script>b</style></xmp>")).

%% `<noscript>` stays ordinary content. It is RAWTEXT only where scripting is on, and
%% there it is never displayed; it is shown only where scripting is off, which parses
%% it as HTML -- markers are comments, entities decode, and no live view ever connects
%% to patch it. Raw-text treatment would force `?raw` on its values and splice them,
%% unescaped, into the HTML that audience parses.
noscript_content_is_ordinary_html(Config) when is_list(Config) ->
    HTML = render_rawtext_element(noscript, ~"a<b"),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"a&lt;b")),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"<!--az:")).

rawtext_elements() ->
    [{xmp, ~"xmp"}, {iframe, ~"iframe"}, {noembed, ~"noembed"}, {noframes, ~"noframes"}].

render_rawtext_element(Fun, V) ->
    iolist_to_binary(
        element(1, arizona_render:render(arizona_raw_text_elements:Fun(#{v => V})))
    ).

%% A list value is text (chardata). An atom inside one -- a boolean interpolated into
%% an attribute, `[~"a-", ?get(on)]` -- is not text, so it is refused as a
%% `bad_template_value` like any other unsupported value, on every backend, instead of
%% a bare `badarg` from the decoder.
to_bin_rejects_non_chardata_list(Config) when is_list(Config) ->
    ?assertError({bad_template_value, [~"a-", true]}, arizona_template:to_bin([~"a-", true])),
    ?assertError({bad_template_value, [~"a-", on]}, arizona_template:to_bin([~"a-", on])),
    ?assertError(
        {bad_template_value, [~"a-", false]}, arizona_html:render_attr(~"class", [~"a-", false])
    ),
    ?assertError(
        {bad_template_value, [~"a-", true]}, arizona_json:render_attr(~"label", [~"a-", true])
    ),
    ?assertEqual(~"a-b", arizona_template:to_bin([~"a-", "b"])).

%% An ATOM carries bytes too: to_bin/1 renders it via atom_to_binary, so an
%% attacker-influenced atom in a `?raw` script slot is a real breakout. It is the
%% one to_bin-able shape the binary/chardata clauses missed -- integers and floats
%% stringify to digits, and an effect command's JSON is HTML-escaped by
%% arizona_effect:encode/1, so neither can carry `<`.
raw_text_breakout_neutralized_for_atom(Config) when is_list(Config) ->
    Nasty = '</script><img src=x onerror=alert(1)>',
    %% The shape that makes it dangerous: the atom's bytes reach the output.
    ?assertEqual(~"</script><img src=x onerror=alert(1)>", arizona_template:to_bin(Nasty)),
    %% Neutralized, and normalized to the binary it would have rendered as.
    ?assertEqual(
        ~"<\\/script><img src=x onerror=alert(1)>",
        arizona_html:neutralize_raw_text(script, <<>>, <<>>, Nasty)
    ),
    HTML = render_json_script(Nasty),
    ?assertEqual(nomatch, binary:match(HTML, ~"</script><img")),
    ?assertEqual(1, length(binary:matches(HTML, ~"</script>"))),
    %% Byte-identical to binding the same bytes as a binary -- an atom is not a
    %% second policy, exactly as chardata is not.
    ?assertEqual(render_json_script(atom_to_binary(Nasty)), HTML),
    %% The script-data half folds case and is tag-gated the same way.
    ?assertEqual(
        ~"\\u003c!--\\u003cscript>",
        arizona_html:neutralize_raw_text(script, <<>>, <<>>, '<!--<script>')
    ),
    ?assertEqual(
        ~"<!--<script>", arizona_html:neutralize_raw_text(style, <<>>, <<>>, '<!--<script>')
    ),
    %% Shapes that cannot carry a metacharacter are still passed straight through.
    ?assertEqual(123, arizona_html:neutralize_raw_text(script, <<>>, <<>>, 123)),
    ?assertEqual(1.5, arizona_html:neutralize_raw_text(script, <<>>, <<>>, 1.5)).

render_nested_sd(Config) when is_list(Config) ->
    T = #{
        s => [<<"<p az=\"0\">">>, <<"</p>">>],
        d => [
            {<<"0">>, #{
                s => [<<"a ">>, <<>>], d => [{<<"i">>, fun() -> <<"b">> end}], f => <<"test">>
            }}
        ],
        f => <<"test">>
    },
    {HTML, Snap} = arizona_render:render(T),
    ?assertEqual(<<"<p az=\"0\">a b</p>">>, iolist_to_binary(HTML)),
    %% The nested sub-template is namespaced by content slot `0` (scope_slot), so
    %% its inner az becomes `0-i` and its fingerprint `0-test`.
    ?assertEqual(
        #{
            s => [<<"<p az=\"0\">">>, <<"</p>">>],
            d => [
                {<<"0">>, #{s => [<<"a ">>, <<>>], d => [{<<"0-i">>, <<"b">>}], f => <<"0-test">>}}
            ],
            f => <<"test">>
        },
        Snap
    ).

%% =============================================================================
%% 3. SSR tests -- render_to_iolist
%% =============================================================================

%% A `?html` child inside a `?json` parent used to render silently, splicing
%% HTML bytes into the JSON envelope and producing a frame no client can parse.
%% The compile-time `cross_target_nesting` guard only sees targets nested in ONE
%% template, so a child module slips past it -- and its message used to recommend
%% exactly that route. Caught at render instead. Templates are built by hand here
%% because this suite is not parse-transformed.
ssr_cross_target_child_raises(Config) when is_list(Config) ->
    HtmlChild = #{
        s => [<<"<div>">>, <<"</div>">>],
        d => [{<<"0">>, <<"x">>}],
        f => <<"child">>,
        backend => arizona_html
    },
    NativeParent = #{
        s => [<<"{\"type\":\"Column\",\"children\":[">>, <<"]}">>],
        d => [{<<"0">>, fun() -> #{callback => fun(_) -> HtmlChild end, props => #{}} end}],
        f => <<"parent">>,
        backend => arizona_json
    },
    ?assertError(
        {cross_target_child, arizona_json, arizona_html},
        arizona_render:render(NativeParent, #{})
    ).

%% A live mount that ships the fingerprint payload renders no document. The
%% payload is the only render left there, so it must make the same check.
fingerprint_payload_cross_target_child_raises(Config) when is_list(Config) ->
    HtmlChild = #{
        s => [<<"<div>">>, <<"</div>">>],
        d => [{<<"0">>, <<"x">>}],
        f => <<"child">>,
        backend => arizona_html
    },
    NativeParent = #{
        s => [<<"{\"type\":\"Column\",\"children\":[">>, <<"]}">>],
        d => [{<<"0">>, fun() -> #{callback => fun(_) -> HtmlChild end, props => #{}} end}],
        f => <<"parent">>,
        backend => arizona_json
    },
    {Snap, _Views} = arizona_render:render_snapshot(NativeParent, #{}),
    ?assertError(
        {cross_target_child, arizona_json, arizona_html},
        arizona_render:fingerprint_payload(Snap)
    ),
    %% A nested template without a fingerprint takes the payload's flat-zip
    %% clause, which makes the same check.
    UnprintedChild = maps:remove(f, HtmlChild),
    UnprintedParent = NativeParent#{
        d => [{<<"0">>, fun() -> #{callback => fun(_) -> UnprintedChild end, props => #{}} end}]
    },
    {UnprintedSnap, _} = arizona_render:render_snapshot(UnprintedParent, #{}),
    ?assertError(
        {cross_target_child, arizona_json, arizona_html},
        arizona_render:fingerprint_payload(UnprintedSnap)
    ).

%% render_snapshot/2 is render/2 without the document, and snapshot_html/1
%% rebuilds that document byte for byte, across targets, streams, plain-list
%% each, nested stateful children and nodiff.
render_snapshot_matches_render(Config) when is_list(Config) ->
    lists:foreach(
        fun(H) ->
            {B, _Resets} = arizona_stateful:call_mount(H, #{}),
            Tmpl = arizona_stateful:call_render(H, B),
            {HTML, Snap, Views} = arizona_render:render(Tmpl, #{}),
            ?assertEqual({Snap, Views}, arizona_render:render_snapshot(Tmpl, #{}), H),
            ?assertEqual(
                iolist_to_binary(HTML),
                iolist_to_binary(arizona_render:snapshot_html(Snap)),
                H
            )
        end,
        snapshot_fixtures()
    ).

%% A snapshot with no fingerprint gets its document from snapshot_html/1 on a
%% reconnect or navigate (page_content/1), so the rebuild must match render/2
%% for a nodiff root with dynamic attributes and an escaped value. The
%% template type requires `f`, so the snapshot is stripped instead.
snapshot_html_matches_render_unprinted(Config) when is_list(Config) ->
    {B, _Resets} = arizona_stateful:call_mount(arizona_opaque_events, #{title => ~"<x> & \"y\""}),
    Tmpl = (arizona_stateful:call_render(arizona_opaque_events, B))#{diff => false},
    {HTML, Snap, _Views} = arizona_render:render(Tmpl, #{}),
    Unprinted = maps:remove(f, Snap),
    Doc = iolist_to_binary(arizona_render:snapshot_html(Unprinted)),
    ?assertEqual(iolist_to_binary(HTML), Doc),
    ?assertNotEqual(nomatch, binary:match(Doc, ~"&lt;x&gt; &amp; &quot;y&quot;")).

%% The connect frame declares the command attributes the mount observed, and
%% every mount renders the snapshot only: evaluating it (arizona_eval) is what
%% observes them, so it must declare exactly what the document render would have.
%% Swept over every stateful fixture that mounts and renders with no bindings,
%% which covers nested templates, plain-list and stream eaches, child views,
%% az-nodiff elements and opaque dynamic commands.
snapshot_observes_like_render(Config) when is_list(Config) ->
    %% Unarmed, the collector drops every observation and both sides drain
    %% `{[], []}`, which would hide a snapshot that observes nothing.
    ok = arizona_event_attrs:arm(),
    Observed = [{H, O} || H <- stateful_fixtures(), {ok, O} <- [observe_both(H)]],
    lists:foreach(
        fun({H, {ByRender, BySnapshot}}) -> ?assertEqual(ByRender, BySnapshot, H) end,
        Observed
    ),
    ?assertMatch(
        {[_ | _], _},
        element(1, proplists:get_value(arizona_opaque_events, Observed))
    ),
    ?assertMatch(
        {[~"az-focusin", ~"az-keyup", ~"az-wheel"], _},
        element(1, proplists:get_value(arizona_opaque_nested, Observed))
    ),
    %% Guards against a sweep that silently skips most fixtures.
    ?assert(length(Observed) >= 50, length(Observed)).

%% A stream evaluates its visible window only, so a command on a hidden item is
%% never declared; a `?local` attribute whose init is a command is.
snapshot_observes_window_and_local(Config) when is_list(Config) ->
    ok = arizona_event_attrs:arm(),
    {ok, {ByRender, BySnapshot}} = observe_both(arizona_observe_shapes),
    ?assertEqual(ByRender, BySnapshot),
    ?assertMatch({[~"az-blur"], _}, BySnapshot).

%% `{ok, {ByRender, BySnapshot}}`, or `skip` for a fixture that cannot mount and
%% render bare. Once render/2 succeeds, render_snapshot/2 must too.
observe_both(H) ->
    case render_bare(H) of
        {ok, Tmpl, ByRender} ->
            {_Snap, _Views} = arizona_render:render_snapshot(Tmpl, #{}),
            {ok, {ByRender, arizona_event_attrs:drain()}};
        skip ->
            skip
    end.

render_bare(H) ->
    try
        {B, _Resets} = arizona_stateful:call_mount(H, #{}),
        Tmpl = arizona_stateful:call_render(H, B),
        {_, _} = arizona_event_attrs:drain(),
        {_HTML, _Snap, _Views} = arizona_render:render(Tmpl, #{}),
        {ok, Tmpl, arizona_event_attrs:drain()}
    catch
        _:_ ->
            {_, _} = arizona_event_attrs:drain(),
            skip
    end.

stateful_fixtures() ->
    Dir = filename:dirname(code:which(arizona_counter)),
    Mods = [
        list_to_atom(filename:basename(F, ".beam"))
     || F <- filelib:wildcard(filename:join(Dir, "arizona_*.beam"))
    ],
    [M || M <- Mods, is_stateful(M)].

is_stateful(M) ->
    Attrs = M:module_info(attributes),
    lists:member(arizona_stateful, proplists:get_value(behaviour, Attrs, [])).

snapshot_fixtures() ->
    [
        arizona_counter,
        arizona_page,
        arizona_todo,
        arizona_datatable,
        arizona_stream_with_child,
        arizona_mixed_children,
        arizona_opaque_events,
        arizona_json_parent,
        arizona_json_stream_child,
        arizona_json_list
    ].

%% The page reaches a layout as a backendless template, so the nested-template
%% check above never sees a layout of one target wrapping a page of another.
%% Refused at the layout boundary instead, in both directions.
ssr_cross_target_layout_raises(Config) when is_list(Config) ->
    ?assertError(
        {cross_target_layout, arizona_layout, render, arizona_html, arizona_json},
        arizona_render:render_view_to_iolist(
            arizona_json_counter_demo, #{layouts => [{arizona_layout, render}]}
        )
    ),
    ?assertError(
        {cross_target_layout, arizona_json_layout, render, arizona_json, arizona_html},
        arizona_render:render_view_to_iolist(
            arizona_counter, #{layouts => [{arizona_json_layout, render}]}
        )
    ).

%% A JSON document is one JSON node; a layout with several top-level nodes
%% would serve them comma-joined, which no client parses. A layer that adds no
%% node of its own (backendless, or `?json([?inner_content])`) leaves the
%% fragment as the document root, so it is refused through those too.
ssr_multi_root_json_layout_raises(Config) when is_list(Config) ->
    Reason = {multi_root_layout, arizona_json_multi_root_layout, render, arizona_json},
    ?assertError(
        Reason,
        arizona_render:render_view(
            arizona_json_counter_demo,
            #{layouts => [{arizona_json_multi_root_layout, render}]}
        )
    ),
    ?assertError(
        Reason,
        arizona_render:render_view(
            arizona_json_counter_demo,
            #{
                layouts => [
                    {arizona_passthrough_layout, render}, {arizona_json_multi_root_layout, render}
                ]
            }
        )
    ),
    ?assertError(
        Reason,
        arizona_render:render_view(
            arizona_json_counter_demo,
            #{
                layouts => [
                    {arizona_json_passthrough_layout, render},
                    {arizona_json_multi_root_layout, render}
                ]
            }
        )
    ),
    #{general := Msg} = arizona_render:format_error(Reason, []),
    ?assertMatch(
        {_, _},
        binary:match(
            unicode:characters_to_binary(Msg), ~"arizona_json_multi_root_layout:render/1"
        )
    ).

%% The same nodes one literal list deeper still make a two-node document root.
ssr_nested_multi_root_json_layout_raises(Config) when is_list(Config) ->
    ?assertError(
        {multi_root_layout, arizona_json_nested_multi_root_layout, render, arizona_json},
        arizona_render:render_view(
            arizona_json_counter_demo,
            #{layouts => [{arizona_json_nested_multi_root_layout, render}]}
        )
    ).

%% Only the document root must be one node. Wrapped by a single-root layout, a
%% multi-root one is just that layout's children.
ssr_multi_root_inner_json_layout_renders(Config) when is_list(Config) ->
    {Backend, Doc} = arizona_render:render_view(
        arizona_json_counter_demo,
        #{
            layouts => [
                {arizona_json_layout, render}, {arizona_json_multi_root_layout, render}
            ]
        }
    ),
    ?assertEqual(arizona_json, Backend),
    ?assertMatch(
        #{
            ~"type" := ~"Column",
            ~"children" := [#{~"type" := ~"Banner"}, #{~"id" := ~"json_counter"}]
        },
        json:decode(iolist_to_binary(Doc))
    ),
    %% A layer that adds no node over a single-root page is still one node.
    {_, Passed} = arizona_render:render_view(
        arizona_json_counter_demo, #{layouts => [{arizona_json_passthrough_layout, render}]}
    ),
    ?assertMatch(#{~"id" := ~"json_counter"}, json:decode(iolist_to_binary(Passed))).

ssr_same_target_json_layout(Config) when is_list(Config) ->
    Doc = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_json_counter_demo, #{layouts => [{arizona_json_layout, render}]}
        )
    ),
    ?assertMatch(
        #{~"type" := ~"Column", ~"children" := [#{~"type" := ~"Column"}]}, json:decode(Doc)
    ).

%% A layout returning `?inner_content` bare records no backend, so it is not a
%% mismatch and the document keeps the page's target and media type.
ssr_backendless_layout_keeps_page_target(Config) when is_list(Config) ->
    {Backend, Doc} = arizona_render:render_view(
        arizona_json_counter_demo, #{layouts => [{arizona_passthrough_layout, render}]}
    ),
    ?assertEqual(arizona_json, Backend),
    ?assertMatch(#{~"type" := ~"Column"}, json:decode(iolist_to_binary(Doc))).

%% A hand-built page records no backend either; any layout may wrap it.
ssr_backendless_page_in_layout(Config) when is_list(Config) ->
    {Backend, Doc} = arizona_render:render_view(
        arizona_backendless_page, #{layouts => [{arizona_layout, render}]}
    ),
    ?assertEqual(arizona_html, Backend),
    ?assertNotEqual(
        nomatch, binary:match(iolist_to_binary(Doc), ~"<p id=\"backendless\">plain</p>")
    ).

%% With no layout either, nothing names the document's target: refused, not
%% served as some default.
ssr_backendless_page_without_target_raises(Config) when is_list(Config) ->
    Reason = {no_render_target, arizona_backendless_page},
    ?assertError(Reason, arizona_render:render_view(arizona_backendless_page, #{})),
    #{general := Msg} = arizona_render:format_error(Reason, []),
    ?assertMatch(
        {_, _},
        binary:match(unicode:characters_to_binary(Msg), ~"arizona_backendless_page:render/1")
    ).

ssr_counter(Config) when is_list(Config) ->
    HTML = iolist_to_binary(arizona_render:render_to_iolist(arizona_counter, #{})),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"0<!--/az-->">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-click=\"[0,&quot;inc&quot;]\"">>)).

ssr_counter_with_bindings(Config) when is_list(Config) ->
    HTML = iolist_to_binary(
        arizona_render:render_to_iolist(arizona_counter, #{bindings => #{count => 5}})
    ),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"5<!--/az-->">>)).

ssr_counter_custom_id(Config) when is_list(Config) ->
    HTML = iolist_to_binary(
        arizona_render:render_to_iolist(
            arizona_counter,
            #{bindings => #{id => <<"c2">>, count => 99}}
        )
    ),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"99<!--/az-->">>)).

ssr_page_with_child(Config) when is_list(Config) ->
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_page,
            #{bindings => #{title => <<"Welcome">>}, layouts => [{arizona_layout, render}]}
        )
    ),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"<!DOCTYPE html>">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"<title>Welcome</title>">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-view id=\"page\"">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"Welcome<!--/az-->">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-view id=\"counter\"">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-view id=\"counter2\"">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-view id=\"counter3\"">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"42<!--/az-->">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"Connecting...<!--/az-->">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-navigate">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"connect('/ws')">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"</html>">>)).

%% A ?local inside nested stateful children renders end to end: each child gets
%% its own az-view + id (so its ?local is scoped to the child), and both the
%% children's and the parent's ?local slots render their SSR initial + descriptor.
%% Regression: a content ?local seeded from a binding must be HTML-escaped at SSR
%% (matching the client's text-node semantics), like a normal content value and
%% like the attribute-?local path -- otherwise user data reaching the init is an
%% XSS vector. Both slots here are seeded from the same hostile payload.
ssr_local_init_escaped(Config) when is_list(Config) ->
    Payload = <<"<img src=x onerror=alert(1)>">>,
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_local_xss, #{bindings => #{payload => Payload}}
        )
    ),
    %% No raw markup anywhere -- neither the content nor the attribute local.
    ?assertEqual(nomatch, binary:match(HTML, <<"<img src=x">>)),
    %% The content ?local renders its escaped init between its slot markers.
    ?assertNotEqual(
        nomatch, binary:match(HTML, <<"&lt;img src=x onerror=alert(1)&gt;<!--/az-->">>)
    ),
    %% The attribute ?local stays escaped too.
    ?assertNotEqual(
        nomatch, binary:match(HTML, <<"title=\"&lt;img src=x onerror=alert(1)&gt;\"">>)
    ).

%% Cross-language contract: every `<!--az:X-->` slot marker SSR emits must be a
%% run of `-`-joined upper-case alphanumeric segments, optionally suffixed
%% `:<slot>`. The doctrine is `arizona_html:scope_static/3`'s -- a framework
%% marker must be tellable from user-authored bytes -- and the web client's
%% `MARKER_OPEN` is the same expression: its slot walkers track marker NESTING
%% depth, so they must tell a framework opener from a decoy comment that stored
%% HTML (a `?raw` CMS payload) happens to carry. A server change that emitted a
%% marker outside this shape would make the client stop counting it as an opener
%% and under-walk the slot, so pin the shape here rather than in the client alone.
%%
%% The base unit is `<Fp>-<id>`, but markers are NOT simply those concatenated:
%% `arizona_template:scope_slot/2` namespaces a slot's value by the slot az made
%% colon-free, so a slot that is not the FIRST content slot of its element
%% contributes a bare numeric segment (`<Fp>-0:1` -> the prefix `<Fp>-0-1`).
%% Pinning strict `<Fp>-<id>` alternation is what let that shape ship unnoticed:
%% the client rejected it, read a nested closer as the slot's own, and left
%% cleared content stranded outside the slot for the next fill to duplicate.
%% `arizona_repeated_stateless` is the smallest fixture that emits it, so it is
%% in the list below to keep the gap closed.
%%
%% One segment per repetition, deliberately, not the exact grammar: a fingerprint
%% can be all digits, so `<Fp>-<id>` pairs each optionally followed by a slot
%% number is an ambiguous tiling of `-1-1...` and a regex for it backtracks
%% exponentially on a non-matching numeric run -- reachable from `?raw` stored
%% HTML on the client side.
%%
%% Covers the nesting-bearing fixtures: layouts, stateful children, inlined
%% stateless children, `?local` slots, streams among siblings, multi-slot
%% elements, and a stateless child in a non-first content slot.
ssr_marker_az_shape(Config) when is_list(Config) ->
    {ok, Re} = re:compile(<<"^[0-9A-Z]+(-[0-9A-Z]+)+(:[0-9]+)?$">>),
    Pages = [
        {arizona_page, #{bindings => #{title => <<"T">>}, layouts => [{arizona_layout, render}]}},
        {arizona_mixed_children, #{}},
        {arizona_local_nested, #{bindings => #{title => <<"N">>}}},
        {arizona_stream_siblings, #{}},
        {arizona_datatable, #{}},
        {arizona_repeated_stateless, #{}},
        {arizona_slot_swap, #{}}
    ],
    Markers = lists:flatmap(fun page_markers/1, Pages),
    %% The fixtures really do carry markers (a silent [] would pass vacuously).
    ?assert(length(Markers) >= 20),
    Bad = [M || M <- Markers, re:run(M, Re) =:= nomatch],
    ?assertEqual([], Bad).

page_markers({Mod, Opts}) ->
    HTML = iolist_to_binary(arizona_render:render_view_to_iolist(Mod, Opts)),
    case re:run(HTML, <<"<!--az:(.*?)-->">>, [global, {capture, all_but_first, binary}]) of
        {match, Matches} -> [M || [M] <- Matches];
        nomatch -> []
    end.

ssr_nested_local(Config) when is_list(Config) ->
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_local_nested,
            #{bindings => #{title => <<"Nested">>}, layouts => [{arizona_layout, render}]}
        )
    ),
    %% Both stateful children render with their own az-view + id.
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-view id=\"child_a\"">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-view id=\"child_b\"">>)),
    %% Each child's ?local("note") renders its SSR initial inside an az-local element.
    ?assertNotEqual(nomatch, binary:match(HTML, <<"untouched<!--/az-->">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-local=">>)),
    %% The parent's ?local("pnote") renders too.
    ?assertNotEqual(nomatch, binary:match(HTML, <<"parent<!--/az-->">>)),
    %% Children show the parent-propagated initial label.
    ?assertNotEqual(nomatch, binary:match(HTML, <<"v1<!--/az-->">>)).

%% The fully client-only app renders: nested stateful widgets (own az-view + id),
%% a stateless tab bar, and interpolated/content ?local slots, all with their SSR
%% initials -- the page is interactive purely via client-owned slots.
ssr_local_app(Config) when is_list(Config) ->
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_local_app,
            #{bindings => #{title => <<"App">>}, layouts => [{arizona_layout, render}]}
        )
    ),
    %% Nested stateful widgets each render with their own az-view + id.
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-view id=\"widget_a\"">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-view id=\"widget_b\"">>)),
    %% Stateless tab bar + the theme wrapper render their initial ?local values.
    ?assertNotEqual(nomatch, binary:match(HTML, <<"data-active=\"home\"">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"class=\"app theme-light\"">>)),
    %% Each widget's status ?local renders its initial (interpolated class).
    ?assertNotEqual(nomatch, binary:match(HTML, <<"status status-idle">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-local=">>)).

ssr_layouts_nest_outer_first(Config) when is_list(Config) ->
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_about,
            #{
                bindings => #{title => <<"Nested">>},
                layouts => [{arizona_outer_layout, render}, {arizona_inner_layout, render}]
            }
        )
    ),
    {OuterOpenAt, _} = binary:match(HTML, <<"<outer>">>),
    {InnerOpenAt, _} = binary:match(HTML, <<"<inner>">>),
    {InnerCloseAt, _} = binary:match(HTML, <<"</inner>">>),
    {OuterCloseAt, _} = binary:match(HTML, <<"</outer>">>),
    ?assert(OuterOpenAt < InnerOpenAt),
    ?assert(InnerCloseAt < OuterCloseAt),
    ?assert(InnerOpenAt < InnerCloseAt).

ssr_layout_rejects_stateful(Config) when is_list(Config) ->
    %% A layout renders once at SSR and never joins the live view tree, so a
    %% ?stateful inside one is mounted, rendered and then discarded. Its az-view
    %% marker would still reach the DOM and name a view the server never
    %% registered, and the client reads that marker to pick an event target --
    %% so every event under it would be dropped with no diagnostic. Refuse.
    ?assertError(
        {arizona_loc, _, {stateful_in_layout, arizona_stateful_layout, render, arizona_counter}},
        arizona_render:render_view_to_iolist(
            arizona_about,
            #{
                bindings => #{title => <<"Reject">>},
                layouts => [{arizona_stateful_layout, render}]
            }
        )
    ).

ssr_layout_rejects_stateful_via_stateless(Config) when is_list(Config) ->
    %% Reached through a ?stateless in its own compile unit, so the layout's
    %% nodiff flag never sees the ?stateful. Only a render-time guard catches
    %% this, which is why the check cannot live in the parse transform.
    ?assertError(
        {arizona_loc, _,
            {stateful_in_layout, arizona_stateful_layout_indirect, render, arizona_counter}},
        arizona_render:render_view_to_iolist(
            arizona_about,
            #{
                bindings => #{title => <<"Reject">>},
                layouts => [{arizona_stateful_layout_indirect, render}]
            }
        )
    ).

ssr_layout_stateful_guard_leaves_no_residue(Config) when is_list(Config) ->
    %% The guard is scoped to the layout layer only. A page's OWN stateful
    %% children are rendered before the layout wraps them, so they must be
    %% unaffected -- including right after a rejection, which exercises the
    %% cleanup on the raising path.
    ?assertError(
        {arizona_loc, _, {stateful_in_layout, _, _, _}},
        arizona_render:render_view_to_iolist(
            arizona_about,
            #{
                bindings => #{title => <<"Reject">>},
                layouts => [{arizona_stateful_layout, render}]
            }
        )
    ),
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_page,
            #{bindings => #{title => <<"After">>}, layouts => [{arizona_layout, render}]}
        )
    ),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-view id=\"counter\"">>)).

ssr_layouts_empty_list(Config) when is_list(Config) ->
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_about,
            #{bindings => #{title => <<"Bare">>}, layouts => []}
        )
    ),
    ?assertEqual(nomatch, binary:match(HTML, <<"<!DOCTYPE html>">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-view id=\"about-page\"">>)).

ssr_layout_splices_non_utf8_page_unchanged(Config) when is_list(Config) ->
    %% By the time a layout wraps it, the page is framework-produced iodata, not
    %% a user value -- so wrapping must splice it, never re-decode it as
    %% chardata. It used to go through `to_bin/1`'s list clause
    %% (`unicode:characters_to_binary/1`), which copies and full-UTF-8-validates
    %% the whole page once per layer and turned a single non-UTF-8 byte anywhere
    %% on it into `{bad_template_value, <the entire page>}` blamed on the
    %% (innocent) layout -- while the identical page rendered WITHOUT a layout
    %% was fine. Same bytes, layout or not.
    Opts = #{bindings => #{title => <<255>>}},
    Bare = iolist_to_binary(arizona_render:render_view_to_iolist(arizona_static_page, Opts)),
    Wrapped = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_static_page, Opts#{layouts => [{arizona_outer_layout, render}]}
        )
    ),
    ?assertEqual(<<"<outer>", Bare/binary, "</outer>">>, Wrapped).

ssr_layout_splice_adds_no_privileged_tag(Config) when is_list(Config) ->
    %% Splicing the page must not mint a tagged tuple that a *binding* could
    %% also carry: the escaping content slot only escapes when the value renders
    %% to a binary, so a tuple the renderer unwraps to raw output is an escape
    %% bypass reachable from user data. An unrecognized tagged tuple in a
    %% content slot fails closed, `arizona_rendered` (the tag this splice once
    %% used) included.
    ?assertError(
        {arizona_loc, _, {bad_template_value, {arizona_rendered, _}}},
        arizona_render:render_view_to_iolist(arizona_static_page, #{
            bindings => #{title => {arizona_rendered, ~"<script>alert(1)</script>"}}
        })
    ).

ssr_inner_content_from_case_branch_unescaped(Config) when is_list(Config) ->
    %% A layout that returns the page from a `case` tail lands it in a VALUE
    %% slot, which escapes whatever renders to a binary. As iodata the page did
    %% render to a binary, so the whole thing came out entity-escaped
    %% (`&lt;div az=&quot;...`) -- markup on the page, not a page. An opaque
    %% nested template renders as itself.
    HTML = layout_html(arizona_inner_content_layouts, branch),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"<b><div az=")),
    ?assertEqual(nomatch, binary:match(HTML, ~"&lt;div")),
    %% The page's own dynamic is still escaped -- only the page's markup is not.
    ?assertNotEqual(nomatch, binary:match(HTML, ~"PAGE&lt;&amp;&gt;")).

ssr_inner_content_as_stateless_prop_unescaped(Config) when is_list(Config) ->
    %% Same story one level down: handed to a stateless child as a prop, the
    %% page came back escaped inside the child's slot.
    HTML = layout_html(arizona_inner_content_layouts, prop),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"<div az=")),
    ?assertEqual(nomatch, binary:match(HTML, ~"&lt;div")),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"PAGE&lt;&amp;&gt;")).

ssr_inner_content_macro_marks_layout_nodiff(Config) when is_list(Config) ->
    %% Why the docs say to use the macro and not `maps:get(inner_content, B)`:
    %% the parse transform recognizes `?inner_content` as a block, and that is
    %% what marks the whole layout az-nodiff (rendered once at SSR, never
    %% diffed, so no `az` targets). A raw `maps:get` is invisible to it, so the
    %% layout keeps a diffable value slot -- visible as an extra marker pair
    %% wrapping the page, on top of the page's own.
    ?assertEqual(1, marker_count(layout_html(arizona_inner_content_layouts, branch))),
    ?assertEqual(2, marker_count(layout_html(arizona_inner_content_layouts, maps_get))).

marker_count(HTML) ->
    length(binary:matches(HTML, ~"<!--az:")).

ssr_inner_content_rejects_attribute_value(Config) when is_list(Config) ->
    %% A rendered page inside an attribute has no meaning, and the opaque value
    %% says so instead of emitting an escaped page as an attribute: the error
    %% carries the whole page, which is the documented cost of that placement, and
    %% is located at the attribute like any other attribute crash.
    Line = arizona_inner_content_layouts:attr_line(),
    ?assertError(
        {arizona_loc, {arizona_inner_content_layouts, Line},
            {bad_template_value, #{s := [_Page], d := []}}},
        layout_html(arizona_inner_content_layouts, attr)
    ).

ssr_inner_content_rejects_being_measured(Config) when is_list(Config) ->
    %% Not iodata: `iolist_size/1` (and anything else expecting iodata) raises.
    ?assertError(badarg, layout_html(arizona_inner_content_layouts, measure)).

ssr_inner_content_renders_through_raw(Config) when is_list(Config) ->
    %% `?raw(?inner_content)` is redundant -- a content slot already splices the page
    %% unescaped -- so it renders the page exactly as the bare `?inner_content` does.
    HTML = layout_html(arizona_inner_content_layouts, raw),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"<r><div az=")),
    ?assertEqual(nomatch, binary:match(HTML, ~"&lt;div")),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"PAGE&lt;&amp;&gt;")).

ssr_inner_content_beside_text_in_one_slot(Config) when is_list(Config) ->
    %% A content-slot list holding the page compiles as a fragment, so the page
    %% gets its own slot beside the static text instead of being forced through a
    %% chardata list: the text is spliced as written, the page's markup unescaped
    %% and its own dynamic still escaped.
    HTML = layout_html(arizona_inner_content_layouts, sibling),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"<s><hr><div az=")),
    ?assertEqual(nomatch, binary:match(HTML, ~"&lt;div")),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"PAGE&lt;&amp;&gt;")).

ssr_inner_content_rejects_runtime_list(Config) when is_list(Config) ->
    %% A list built at runtime is opaque to the template, so the slot is text and
    %% the opaque page inside it is refused by name, located at the layout.
    ?assertError(
        {arizona_loc, {arizona_inner_content_layouts, _}, {bad_template_value, [_, #{s := _}]}},
        layout_html(arizona_inner_content_layouts, runtime_sibling)
    ).

%% Renders arizona_static_page under one layout function, with a title carrying
%% characters that must stay escaped, so a test can tell page markup (spliced)
%% from page content (escaped) apart in the output.
layout_html(Mod, Fun) ->
    iolist_to_binary(
        arizona_render:render_view_to_iolist(arizona_static_page, #{
            bindings => #{title => ~"PAGE<&>"},
            layouts => [{Mod, Fun}]
        })
    ).

ssr_invalid_chardata_user_value_still_errors(Config) when is_list(Config) ->
    %% The other half of the same boundary: `to_bin/1`'s list clause stays in
    %% force for a genuine USER value, so a binding that is not valid chardata
    %% still fails loudly rather than emitting mojibake -- named for the cause,
    %% bytes that are not UTF-8.
    ?assertError(
        {arizona_loc, _, {non_utf8_render, 255, 0}},
        arizona_render:render_view_to_iolist(
            arizona_static_page, #{bindings => #{title => [<<255>>]}}
        )
    ).

%% SSR escapes a binary or integer content value directly, skipping the escape
%% marker the live render builds. Every fixture value shape -- scalars, a helper
%% `?raw`, a nested template, a `?stateless` child, an effect, a helper `?local` --
%% at the top level and as list, stream and map `?each` item content, diffable and
%% az-nodiff, must still render byte for byte as the live path renders it.
ssr_escaped_values_match_live(Config) when is_list(Config) ->
    Values = arizona_ssr_values:values(),
    [
        begin
            Bindings = #{v => V, items => Values},
            SSR = iolist_to_binary(
                arizona_render:render_to_iolist(arizona_ssr_values:F(Bindings))
            ),
            {Live, _Snap} = arizona_render:render(arizona_ssr_values:F(Bindings)),
            ?assertEqual({F, V, iolist_to_binary(Live)}, {F, V, SSR})
        end
     || F <- [render, render_nodiff, render_stream, render_map], V <- Values
    ].

ssr_escaped_scalars_exact(Config) when is_list(Config) ->
    Tmpl = arizona_ssr_values:render_nodiff(#{
        v => ~"<&\"'>", items => [~"<&\"'>", 5, -3]
    }),
    #{f := F} = Tmpl,
    ?assertEqual(
        <<
            "<div az-nodiff=\"",
            F/binary,
            "\"><p>&lt;&amp;&quot;&#39;&gt;</p>"
            "<ul><li>&lt;&amp;&quot;&#39;&gt;</li><li>5</li><li>-3</li></ul></div>"
        >>,
        iolist_to_binary(arizona_render:render_to_iolist(Tmpl))
    ).

%% A crash inside a value is located at the slot that crashed, whether the value sits
%% in a list item, a stream item or a top-level slot -- not at the enclosing `?each`.
ssr_item_value_crash_location(Config) when is_list(Config) ->
    Line = arizona_ssr_values:crash_line(),
    ?assertError(
        {arizona_loc, {arizona_ssr_values, Line}, {boom, 7}},
        arizona_render:render_to_iolist(
            arizona_ssr_values:render_item_crash(#{items => [7]})
        )
    ),
    ?assertError(
        {arizona_loc, {arizona_ssr_values, Line}, {boom, 7}},
        arizona_render:render_to_iolist(
            arizona_ssr_values:render_stream_item_crash(#{items => [7]})
        )
    ).

ssr_top_value_crash_location(Config) when is_list(Config) ->
    Line = arizona_ssr_values:crash_line(),
    ?assertError(
        {arizona_loc, {arizona_ssr_values, Line}, {boom, 1}},
        arizona_render:render_to_iolist(arizona_ssr_values:render_top_crash(#{v => 1}))
    ).

%% A crash inside an attribute value is located at the attribute's line, top-level
%% and in a list item alike.
ssr_attr_crash_location(Config) when is_list(Config) ->
    TopLine = arizona_ssr_values:top_attr_crash_line(),
    ?assertError(
        {arizona_loc, {arizona_ssr_values, TopLine}, {boom, 1}},
        arizona_render:render_to_iolist(arizona_ssr_values:render_top_attr_crash(#{v => 1}))
    ),
    ItemLine = arizona_ssr_values:item_attr_crash_line(),
    ?assertError(
        {arizona_loc, {arizona_ssr_values, ItemLine}, {boom, 7}},
        arizona_render:render_to_iolist(
            arizona_ssr_values:render_item_attr_crash(#{items => [7]})
        )
    ).

%% The snapshot render (`render/1`, no view tracking) locates a slot crash as the
%% SSR walk does.
render_crash_location(Config) when is_list(Config) ->
    {Bindings, _Resets} = arizona_live_crash:mount(#{attr => ~"bad"}),
    Line = arizona_live_crash:line(attr),
    ?assertError(
        {arizona_loc, {arizona_live_crash, Line}, {boom, ~"bad"}},
        arizona_render:render(arizona_live_crash:render(Bindings))
    ).

%% A `?stateful` child in an `?each` item -- plain list or stream -- server-renders
%% as the live first render does, view boundary and all.
ssr_stateful_in_each_items_matches_live(Config) when is_list(Config) ->
    [
        begin
            {Bindings, _Resets} = arizona_stateful:call_mount(H, #{}),
            {Live, _Snap, _Views} = arizona_render:render(
                arizona_stateful:call_render(H, Bindings), #{}
            ),
            SSR = iolist_to_binary(arizona_render:render_view_to_iolist(H, #{})),
            ?assertEqual({H, iolist_to_binary(Live)}, {H, SSR}),
            %% The root and at least one child view.
            ?assertMatch([_, _ | _], binary:matches(SSR, ~" az-view"))
        end
     || H <- [arizona_ssr_list_child, arizona_stream_with_child, arizona_stream_item_child]
    ].

ssr_each_map(Config) when is_list(Config) ->
    HTML = iolist_to_binary(arizona_render:render_to_iolist(arizona_each_map, #{})),
    %% Both map entries (order not guaranteed) should render as <li>key: value</li>.
    ?assertNotEqual(nomatch, binary:match(HTML, <<"<li">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"a<!--/az-->">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"b<!--/az-->">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"1<!--/az-->">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"2<!--/az-->">>)).

%% each-in-each (arizona_bench_nested_each): an outer ?each over sections, each section
%% wrapping an inner ?each over its items. Grounds the synthetic nested-fingerprint tests
%% in a real two-level nested render.
nested_each_render(Config) when is_list(Config) ->
    %% Uses the fixture's default 10x10 sections (mount-provided).
    HTML = iolist_to_binary(
        arizona_render:render_to_iolist(arizona_bench_nested_each, #{})
    ),
    %% Outer each renders section titles; inner each renders each section's items.
    ?assertNotEqual(nomatch, binary:match(HTML, ~"Section 1")),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"Section 10")),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"Item 1-1")),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"Item 10-10")),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"class=\"section\"")),
    ?assertNotEqual(nomatch, binary:match(HTML, ~"<ul")).

%% =============================================================================
%% 4. resolve_id tests
%% =============================================================================

resolve_id_binary(Config) when is_list(Config) ->
    ?assertEqual(<<"foo">>, arizona_render:resolve_id(<<"foo">>)).

resolve_id_template(Config) when is_list(Config) ->
    Tmpl = #{s => [<<"hello">>], d => [], f => <<"test">>},
    ?assertEqual(<<"hello">>, arizona_render:resolve_id(Tmpl)).

%% =============================================================================
%% 5. render/2 no children
%% =============================================================================

render_with_views_no_children(Config) when is_list(Config) ->
    Tmpl = #{
        s => [<<"<p az=\"0\">">>, <<"</p>">>],
        d => [{<<"0">>, fun() -> <<"hello">> end}],
        f => <<"test">>
    },
    {HTML, Snap, Views} = arizona_render:render(Tmpl, #{}),
    ?assertEqual(<<"<p az=\"0\">hello</p>">>, iolist_to_binary(HTML)),
    ?assertEqual(#{}, Views),
    ?assert(maps:is_key(deps, Snap)).

%% Regression: a view that renders the SAME stateless render function twice must
%% give each instance a DISTINCT az id -- otherwise every diff op resolves (via
%% querySelector first-match) onto the first DOM instance. Each card's inner
%% `<span class="card">` az must be namespaced by its enclosing slot az.
repeated_stateless_distinct_az(Config) when is_list(Config) ->
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(arizona_repeated_stateless, #{
            bindings => #{a => <<"AAA">>, b => <<"BBB">>}
        })
    ),
    %% Both cards render their labels.
    ?assertNotEqual(nomatch, binary:match(HTML, <<"AAA">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"BBB">>)),
    %% Every card az id appears exactly once (no shared/duplicated diff targets).
    CardAzIds = card_az_ids(HTML),
    ?assertEqual(lists:sort(CardAzIds), lists:usort(CardAzIds)),
    %% There are two card spans, so two distinct card az ids.
    ?assertEqual(2, length(CardAzIds)),
    %% The ids carry no bare-colon-then-content that would trip the client's
    %% first-colon slot-suffix fallback: the slot prefix is colon-free.
    lists:foreach(
        fun(Az) -> ?assertEqual(nomatch, binary:match(Az, <<":">>)) end,
        CardAzIds
    ).

%% Regression: diffing a change to only one instance must emit an op whose target
%% is that instance's az -- and the two instances' targets must differ.
repeated_stateless_diff_targets_each(Config) when is_list(Config) ->
    B0 = #{id => <<"panel">>, a => <<"AAA">>, b => <<"BBB">>},
    Tmpl0 = arizona_repeated_stateless:render(B0),
    {_HTML, Snap, _V} = arizona_render:render(Tmpl0, #{}),
    %% Change only card A's label.
    {OpsA, _} = arizona_diff:diff(arizona_repeated_stateless:render(B0#{a => <<"AAA2">>}), Snap),
    %% Change only card B's label.
    {OpsB, _} = arizona_diff:diff(arizona_repeated_stateless:render(B0#{b => <<"BBB2">>}), Snap),
    [[_, TargetA, <<"AAA2">>]] = OpsA,
    [[_, TargetB, <<"BBB2">>]] = OpsB,
    %% Each op targets its own instance, and the two targets are distinct.
    ?assertNotEqual(TargetA, TargetB).

%% Regression: a `?stateful` child nested inside a `?stateless` component keeps
%% its own view-id boundary -- its inner az ids must stay unscoped so the SSR
%% HTML (which the client reuses on connect) matches the live snapshot the diff
%% targets. If the SSR path scoped them, the child's ops would miss the DOM and
%% its updates would be silently dropped.
stateful_inside_stateless_ssr_matches_live(Config) when is_list(Config) ->
    Tmpl = arizona_stateless_stateful_nest:page(#{id => <<"host">>}),
    SSR = iolist_to_binary(arizona_render:render_to_iolist(Tmpl)),
    {HTML, _Snap, _Views} = arizona_render:render(Tmpl, #{}),
    Live = iolist_to_binary(HTML),
    ?assertEqual(Live, SSR),
    %% The stateful child's own element renders (its view-id boundary is intact).
    ?assertNotEqual(nomatch, binary:match(SSR, <<"az-view id=\"c1\"">>)).

%% Regression (#602 regression): a `?stateless` descriptor returned from a
%% conditional-tail content slot must render structurally on the LIVE path,
%% exactly as on SSR -- not be escaped as a scalar and crash in `to_bin/1` with
%% `bad_template_value`. The SSR-only path always passed, so this test must
%% exercise `render/2` (the live render) and the diff, not just SSR.
stateless_descriptor_from_conditional_live(Config) when is_list(Config) ->
    B = #{user => <<"ada">>},
    Tmpl = arizona_conditional_descriptor:stateless_nav(B),
    SSR = iolist_to_binary(arizona_render:render_to_iolist(Tmpl)),
    %% Live render must not crash and must match the SSR bytes.
    {HTML, Snap, _Views} = arizona_render:render(Tmpl, #{}),
    ?assertEqual(SSR, iolist_to_binary(HTML)),
    %% The menu child rendered structurally, namespaced by the enclosing slot az.
    ?assertNotEqual(nomatch, binary:match(SSR, <<"class=\"menu\"">>)),
    ?assertNotEqual(nomatch, binary:match(SSR, <<"ada">>)),
    %% A diff changing the menu's inner value patches its scoped inner az.
    {Ops, _} = arizona_diff:diff(
        arizona_conditional_descriptor:stateless_nav(#{user => <<"bob">>}), Snap
    ),
    ?assertMatch([[_Code, _Target, <<"bob">>]], Ops),
    %% Switching to the anonymous branch re-renders the slot in place.
    {Ops2, _} = arizona_diff:diff(
        arizona_conditional_descriptor:stateless_nav(#{user => undefined}), Snap
    ),
    ?assertMatch([[_Code, _Target, #{<<"s">> := [_ | _]}]], Ops2).

%% Regression: a `?stateful` descriptor returned from a conditional-tail content
%% slot renders structurally on both paths. It never regressed (a stateful child
%% snapshot is a plain map, which `mark_esc` passes through), but the idiom is
%% documented, so pin it -- and confirm the fix for the stateless case did not
%% disturb it.
stateful_descriptor_from_conditional_live(Config) when is_list(Config) ->
    B = #{user => <<"ada">>},
    Tmpl = arizona_conditional_descriptor:stateful_nav(B),
    SSR = iolist_to_binary(arizona_render:render_to_iolist(Tmpl)),
    {HTML, _Snap, Views} = arizona_render:render(Tmpl, #{}),
    ?assertEqual(SSR, iolist_to_binary(HTML)),
    %% The stateful child keeps its own view-id boundary and spawns a child view.
    ?assertNotEqual(nomatch, binary:match(SSR, <<"az-view id=\"c1\"">>)),
    ?assert(maps:is_key(<<"c1">>, Views)).

%% =============================================================================
%% Root-slot anchoring: a template whose WHOLE body is a bare dynamic
%% =============================================================================
%% A `?stateless` child whose whole template is a bare conditional (or a root
%% child descriptor) compiles to a template with no enclosing element. Its root
%% slot must still be marker-anchored in the compiled statics: without the
%% anchor, SSR renders no `<!--az:X-->` for the slot, so BOTH branch toggles
%% emit ops targeting an az that exists nowhere in the DOM -- the client
%% resolves markers by exact comment match and drops the op, and the banner
%% neither appears nor disappears. The load-bearing assertion (missed by the
%% older regression tests) is that the diff op's TARGET exists in the SSR HTML.

%% Hidden -> visible: the wholesale branch op must target a marker SSR anchored.
conditional_root_child_toggle_on(Config) when is_list(Config) ->
    T0 = arizona_conditional_root:page(#{notice => none}),
    SSR0 = iolist_to_binary(arizona_render:render_to_iolist(T0)),
    {HTML0, Snap0, _V0} = arizona_render:render(T0, #{}),
    ?assertEqual(SSR0, iolist_to_binary(HTML0)),
    {Ops, _Snap1} = arizona_diff:diff(
        arizona_conditional_root:page(#{notice => <<"ALERT">>}), Snap0
    ),
    ?assertMatch([[?OP_TEXT, _, #{<<"d">> := [<<"ALERT">>]}]], Ops),
    [[?OP_TEXT, Az, _Payload]] = Ops,
    ?assertNotEqual(nomatch, binary:match(SSR0, <<"<!--az:", Az/binary, "-->">>)).

%% Visible -> hidden: the empty-branch op must target that same anchored marker
%% (the visible-branch SSR carries it too -- only the marker CONTENT differs).
conditional_root_child_toggle_off(Config) when is_list(Config) ->
    T0 = arizona_conditional_root:page(#{notice => <<"ALERT">>}),
    SSR0 = iolist_to_binary(arizona_render:render_to_iolist(T0)),
    {HTML0, Snap0, _V0} = arizona_render:render(T0, #{}),
    ?assertEqual(SSR0, iolist_to_binary(HTML0)),
    ?assertNotEqual(nomatch, binary:match(SSR0, <<"class=\"notice\"">>)),
    {Ops, _Snap1} = arizona_diff:diff(
        arizona_conditional_root:page(#{notice => none}), Snap0
    ),
    ?assertMatch([[?OP_TEXT, _, <<>>]], Ops),
    [[?OP_TEXT, Az, <<>>]] = Ops,
    ?assertNotEqual(nomatch, binary:match(SSR0, <<"<!--az:", Az/binary, "-->">>)).

%% Visible -> other visible: the same-branch fine-grained diff keeps patching
%% the inner element slot, whose marker SSR always anchored.
conditional_root_child_branch_change(Config) when is_list(Config) ->
    T0 = arizona_conditional_root:page(#{notice => <<"ALERT">>}),
    SSR0 = iolist_to_binary(arizona_render:render_to_iolist(T0)),
    {_HTML0, Snap0, _V0} = arizona_render:render(T0, #{}),
    {Ops, _Snap1} = arizona_diff:diff(
        arizona_conditional_root:page(#{notice => <<"WARNING">>}), Snap0
    ),
    ?assertMatch([[?OP_TEXT, _, <<"WARNING">>]], Ops),
    [[?OP_TEXT, Az, _]] = Ops,
    ?assertNotEqual(nomatch, binary:match(SSR0, <<"<!--az:", Az/binary, "-->">>)).

%% Two root slots deep: a child whose whole template is another child's
%% descriptor, whose whole template is a bare conditional. Each root slot gets
%% its own nested anchor, so the deep toggle op targets a marker SSR rendered.
descriptor_root_nested_anchor(Config) when is_list(Config) ->
    T0 = arizona_conditional_root:nested_page(#{hint => none}),
    SSR0 = iolist_to_binary(arizona_render:render_to_iolist(T0)),
    {HTML0, Snap0, _V0} = arizona_render:render(T0, #{}),
    ?assertEqual(SSR0, iolist_to_binary(HTML0)),
    {Ops, _Snap1} = arizona_diff:diff(
        arizona_conditional_root:nested_page(#{hint => <<"deep">>}), Snap0
    ),
    ?assertMatch([[?OP_TEXT, _, #{<<"d">> := [<<"deep">>]}]], Ops),
    [[?OP_TEXT, Az, _]] = Ops,
    ?assertNotEqual(nomatch, binary:match(SSR0, <<"<!--az:", Az/binary, "-->">>)),
    %% And SSR/live byte equality holds for the visible shape too.
    TV = arizona_conditional_root:nested_page(#{hint => <<"deep">>}),
    {HTMLV, _SnapV, _VV} = arizona_render:render(TV, #{}),
    ?assertEqual(
        iolist_to_binary(arizona_render:render_to_iolist(TV)),
        iolist_to_binary(HTMLV)
    ).

%% Regression: a `?stateful` child whose `mount/1` rewrites the framework-owned
%% `id` binding must be rejected on the SSR path too, not only on the live path.
%% The live render already crashes with `restricted_key_modified` (via
%% `arizona_eval:fresh_mount_stateful`); before the fix the SSR path skipped the
%% check, so a broken handler SSRed cleanly and only blew up at WS connect. Both
%% paths must now fail the same way.
ssr_stateful_child_rejects_restricted_id(Config) when is_list(Config) ->
    Tmpl = arizona_restricted_id_child:host(),
    %% Both paths enforce it identically, and both locate the raise at the slot
    %% that mounted the child, so the reason is `arizona_loc`-wrapped.
    ?assertError(
        {arizona_loc, _, restricted_key_modified},
        arizona_render:render(Tmpl, #{})
    ),
    ?assertError(
        {arizona_loc, _, restricted_key_modified},
        iolist_to_binary(arizona_render:render_to_iolist(Tmpl))
    ).

%% Regression: a `?stateful` child whose `mount/1` drops the framework-owned
%% `id` (rather than rewriting it) makes the same mistake, and both paths must
%% name it `restricted_key_modified` instead of crashing on a bare `case_clause`.
stateful_child_rejects_dropped_id(Config) when is_list(Config) ->
    Tmpl = arizona_dropped_id_child:host(),
    ?assertError(
        {arizona_loc, _, restricted_key_modified},
        arizona_render:render(Tmpl, #{})
    ),
    ?assertError(
        {arizona_loc, _, restricted_key_modified},
        iolist_to_binary(arizona_render:render_to_iolist(Tmpl))
    ).

%% A route root's `mount/1` that changes or drops the `id` its bindings carried
%% must fail the HTTP render the way the WebSocket mount does, rather than SSR
%% cleanly (changed) or surface as an unrelated `missing_binding` (dropped).
ssr_root_rejects_restricted_id(Config) when is_list(Config) ->
    [
        ?assertEqual(
            {Mode, {error, restricted_key_modified}},
            {Mode,
                ssr_raised(fun() ->
                    arizona_render:render_view_to_iolist(arizona_restricted_id_root, #{
                        bindings => #{id => ~"rroot", mode => Mode}
                    })
                end)}
        )
     || Mode <- [change, drop]
    ],
    ?assertEqual(
        {error, restricted_key_modified},
        ssr_raised(fun() ->
            arizona_render:render_to_iolist(arizona_restricted_id_root, #{
                bindings => #{id => ~"rroot", mode => change}
            })
        end)
    ).

ssr_raised(Fun) ->
    try Fun() of
        Page -> {rendered, iolist_to_binary(Page)}
    catch
        Class:Reason -> {Class, Reason}
    end.

%% Regression: a repeated stateless whose body has an inline conditional, a
%% client-owned `?local`, and a nested stateless grandchild. With no `?each`,
%% every scoped az across the whole subtree of both instances is distinct, the
%% SSR matches the live snapshot, and a change to one instance hits targets
%% disjoint from the other.
nested_stateless_scoped(Config) when is_list(Config) ->
    B0 = #{id => <<"host">>, x => <<"X">>, y => <<"Y">>, flag => true},
    Tmpl = arizona_nested_stateless:render(B0),
    SSR = iolist_to_binary(arizona_render:render_to_iolist(Tmpl)),
    {HTML, Snap, _Views} = arizona_render:render(Tmpl, #{}),
    ?assertEqual(iolist_to_binary(HTML), SSR),
    Ids = all_az_ids(SSR),
    ?assertEqual(lists:sort(Ids), lists:usort(Ids)),
    TA = diff_targets(arizona_nested_stateless:render(B0#{x => <<"X2">>}), Snap),
    TB = diff_targets(arizona_nested_stateless:render(B0#{y => <<"Y2">>}), Snap),
    ?assertNotEqual([], TA),
    ?assertNotEqual([], TB),
    ?assertEqual([], [T || T <- TA, lists:member(T, TB)]).

%% Regression: a repeated stateless whose body holds an `?each`. The each
%% CONTAINER is scoped per instance (distinct `<ul>` az), while item ids stay
%% container-relative; a diff routes container ops to the right instance.
each_in_stateless_distinct_containers(Config) when is_list(Config) ->
    B0 = #{id => <<"host">>, xs => [<<"x1">>, <<"x2">>], ys => [<<"y1">>]},
    Tmpl = arizona_each_in_stateless:render(B0),
    SSR = iolist_to_binary(arizona_render:render_to_iolist(Tmpl)),
    {HTML, Snap, _Views} = arizona_render:render(Tmpl, #{}),
    ?assertEqual(iolist_to_binary(HTML), SSR),
    Containers = ul_az_ids(SSR),
    ?assertEqual(2, length(Containers)),
    ?assertEqual(lists:sort(Containers), lists:usort(Containers)),
    %% Growing card A's list re-renders both eaches wholesale (plain diff, no
    %% dep-skip), but to DISTINCT container targets -- pre-fix both collided.
    Targets = diff_targets(
        arizona_each_in_stateless:render(B0#{xs => [<<"x1">>, <<"x2">>, <<"x3">>]}), Snap
    ),
    ?assertEqual(lists:sort(Containers), lists:usort(Targets)).

%% Pull every `az="..."` id off a `<span class="card">` element in the SSR HTML.
card_az_ids(HTML) ->
    Parts = binary:split(HTML, <<"<span az=\"">>, [global]),
    [
        Az
     || Part <- tl(Parts),
        {P, _} <- [binary:match(Part, <<"\"">>)],
        <<Az:P/binary, Rest/binary>> <- [Part],
        binary:match(Rest, <<"class=\"card\"">>) =/= nomatch
    ].

%% Every `az="..."` id in the HTML, in document order.
all_az_ids(HTML) ->
    [
        Az
     || Part <- tl(binary:split(HTML, <<"az=\"">>, [global])),
        {P, _} <- [binary:match(Part, <<"\"">>)],
        <<Az:P/binary, _/binary>> <- [Part]
    ].

%% Every `<ul az="...">` container id in the HTML.
ul_az_ids(HTML) ->
    [
        Az
     || Part <- tl(binary:split(HTML, <<"<ul az=\"">>, [global])),
        {P, _} <- [binary:match(Part, <<"\"">>)],
        <<Az:P/binary, _/binary>> <- [Part]
    ].

%% Diff `Tmpl` against `Snap` and collect the op targets (op = [Code, Target|_]).
diff_targets(Tmpl, Snap) ->
    {Ops, _} = arizona_diff:diff(Tmpl, Snap),
    [Target || [_Code, Target | _] <- Ops].

%% =============================================================================
%% 6. SSR about page
%% =============================================================================

ssr_about_page(Config) when is_list(Config) ->
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_about,
            #{bindings => #{title => <<"About">>}, layouts => [{arizona_layout, render}]}
        )
    ),
    ?assertMatch({_, _}, binary:match(HTML, <<"<title>About</title>">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-view id=\"about-page\"">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"About">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-hook=\"Tick\"">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"0<!--/az-->">>)).

%% =============================================================================
%% 7. Fingerprint payload/render tests
%% =============================================================================

fingerprint_payload_with_f(Config) when is_list(Config) ->
    Snap = #{s => [<<"a">>, <<"b">>], d => [{<<"0">>, <<"val">>}], f => <<"fp1">>},
    Result = arizona_render:fingerprint_payload(Snap),
    ?assertEqual(
        #{
            <<"f">> => <<"fp1">>,
            <<"s">> => [<<"a">>, <<"b">>],
            <<"d">> => [<<"val">>]
        },
        Result
    ).

%% A template built by hand (a loader's, not the transform's) has no fingerprint. Its
%% update is tagged as markup: the client writes a bare string into a text node.
template_without_f_updates_as_markup(Config) when is_list(Config) ->
    ?assertEqual(
        #{~"raw" => ~"<b>x</b>"},
        arizona_render:zip_or_fp(#{s => [~"<b>", ~"</b>"], d => [{~"0", ~"x"}]})
    ).

fingerprint_payload_without_f(Config) when is_list(Config) ->
    Snap = #{s => [<<"a">>, <<"b">>], d => [{<<"0">>, <<"val">>}]},
    Result = arizona_render:fingerprint_payload(Snap),
    ?assertEqual(<<"avalb">>, Result).

%% A ?local slot inside a fingerprinted snapshot (e.g. a nested stateless/stateful
%% child) is unwrapped by render_fp_val's az_local clauses: an attribute target
%% becomes the rendered attribute, a boolean false vanishes, content renders its
%% value. The slot is wire-rendered once and never diffed thereafter.
%% The fingerprint wire payload (the live-mount surface) must also escape a
%% content ?local's init -- the client innerHTMLs the mount payload, so a raw
%% splice here is an XSS vector too.
fingerprint_payload_local_content_escaped(Config) when is_list(Config) ->
    Snap = #{
        s => [<<"<span>">>, <<"</span>">>],
        d => [{<<"0">>, #{diff => false, az_local => ~"content", v => <<"<img src=x>">>}}],
        f => <<"fp_local_content">>,
        backend => arizona_html
    },
    ?assertEqual(
        #{
            <<"f">> => <<"fp_local_content">>,
            <<"s">> => [<<"<span>">>, <<"</span>">>],
            <<"d">> => [<<"&lt;img src=x&gt;">>]
        },
        arizona_render:fingerprint_payload(Snap)
    ).

fingerprint_payload_local_slots(Config) when is_list(Config) ->
    Snap = #{
        s => [<<"<div">>, <<"><dialog">>, <<"><span>">>, <<"</span></dialog></div>">>],
        d => [
            {<<"0">>, #{
                diff => false, az_local => ~"tab", target => {attr, ~"data-active"}, v => ~"home"
            }},
            {<<"1">>, #{diff => false, az_local => ~"open", target => {attr, ~"open"}, v => false}},
            {<<"2">>, #{diff => false, az_local => ~"title", v => ~"hi"}}
        ],
        f => <<"fp_local">>,
        backend => arizona_html
    },
    ?assertEqual(
        #{
            <<"f">> => <<"fp_local">>,
            <<"s">> => [<<"<div">>, <<"><dialog">>, <<"><span>">>, <<"</span></dialog></div>">>],
            <<"d">> => [<<" data-active=\"home\"">>, <<>>, <<"hi">>]
        },
        arizona_render:fingerprint_payload(Snap)
    ).

fingerprint_propagated_in_render(Config) when is_list(Config) ->
    Tmpl = #{
        s => [<<"<p>">>, <<"</p>">>],
        d => [{<<"0">>, fun() -> <<"hi">> end}],
        f => <<"fp_test">>
    },
    {_HTML, Snap} = arizona_render:render(Tmpl),
    ?assertEqual(<<"fp_test">>, maps:get(f, Snap)).

fingerprint_propagated_in_render2(Config) when is_list(Config) ->
    Tmpl = #{
        s => [<<"<p>">>, <<"</p>">>],
        d => [{<<"0">>, fun() -> <<"hi">> end}],
        f => <<"fp2">>
    },
    {_HTML, Snap, _Views} = arizona_render:render(Tmpl, #{}),
    ?assertEqual(<<"fp2">>, maps:get(f, Snap)).

fingerprint_propagated_in_diff(Config) when is_list(Config) ->
    Tmpl = #{
        s => [<<"<p>">>, <<"</p>">>],
        d => [{<<"0">>, fun() -> <<"hi">> end}],
        f => <<"fp3">>
    },
    {_HTML, Snap0, V0} = arizona_render:render(Tmpl, #{}),
    ?assertEqual(<<"fp3">>, maps:get(f, Snap0)),
    {_Ops, Snap1, _V1} = arizona_diff:diff(Tmpl, Snap0, V0, #{}),
    ?assertEqual(<<"fp3">>, maps:get(f, Snap1)).

fingerprint_absent_when_no_f(Config) when is_list(Config) ->
    Tmpl = #{
        s => [<<"<p>">>, <<"</p>">>],
        d => [{<<"0">>, fun() -> <<"hi">> end}]
    },
    {_HTML, Snap} = arizona_render:render(Tmpl),
    ?assertNot(maps:is_key(f, Snap)).

%% `zip_list_fp/2` and `zip_stream_fp/3` produce ONLY the fingerprinted wire map.
%% Both used to carry a second clause that zipped an `f`-less template into a flat
%% HTML BINARY, and that fallback was silently wrong rather than merely unused: all
%% four callers hand the result straight to `[?OP_TEXT, Az, Payload]`, and the client
%% picks text-vs-markup by payload type alone (`isHtml = typeof op[2] !== 'string'`).
%% A binary is a string on the wire, so the whole list/stream would have been written
%% into a text node and rendered as visibly escaped markup, with nothing raising on
%% either side. `each_template()` declares `f` and `t` required, so a compiled
%% template always carries them; a malformed one must now fail at the match.
zip_list_fp_requires_fingerprint(Config) when is_list(Config) ->
    Items = [[{<<"0">>, <<"A">>, #{}}], [{<<"0">>, <<"B">>, #{}}]],
    Statics = [<<"<li>">>, <<"</li>">>],
    Good = #{t => 0, s => Statics, d => fun(_) -> [] end, f => <<"item_fp">>},
    ?assertEqual(
        #{
            <<"t">> => 0,
            <<"f">> => <<"item_fp">>,
            <<"s">> => Statics,
            <<"d">> => [[<<"A">>], [<<"B">>]]
        },
        arizona_render:zip_list_fp(Good, Items)
    ),
    NoFp = #{t => 0, s => Statics, d => fun(_) -> [] end},
    ?assertError(function_clause, arizona_render:zip_list_fp(NoFp, Items)),
    NoT = #{s => Statics, d => fun(_) -> [] end, f => <<"item_fp">>},
    ?assertError(function_clause, arizona_render:zip_list_fp(NoT, Items)).

zip_stream_fp_requires_fingerprint(Config) when is_list(Config) ->
    Items = #{1 => [{<<"0">>, <<"A">>, #{}}], 2 => [{<<"0">>, <<"B">>, #{}}]},
    Order = [2, 1],
    Statics = [<<"<li>">>, <<"</li>">>],
    Good = #{t => 0, s => Statics, d => fun(_, _) -> [] end, f => <<"item_fp">>},
    ?assertEqual(
        #{
            <<"t">> => 0,
            <<"f">> => <<"item_fp">>,
            <<"s">> => Statics,
            <<"d">> => [[<<"B">>], [<<"A">>]]
        },
        arizona_render:zip_stream_fp(Good, Items, Order)
    ),
    NoFp = #{t => 0, s => Statics, d => fun(_, _) -> [] end},
    ?assertError(function_clause, arizona_render:zip_stream_fp(NoFp, Items, Order)),
    NoT = #{s => Statics, d => fun(_, _) -> [] end, f => <<"item_fp">>},
    ?assertError(function_clause, arizona_render:zip_stream_fp(NoT, Items, Order)).

%% =============================================================================
%% 8. Error page + render_ssr_one tests
%% =============================================================================

error_page_typical_crash(Config) when is_list(Config) ->
    Bindings = #{
        class => error,
        reason => badarg,
        stacktrace => [
            {my_mod, my_fun, 2, [{file, "src/my_mod.erl"}, {line, 42}]},
            {other_mod, call, 1, [{file, "src/other_mod.erl"}, {line, 10}]}
        ]
    },
    Result = iolist_to_binary(
        arizona_render:render_to_iolist(
            arizona_error_page:render(#{
                request_id => ~"r1",
                error_info => Bindings#{
                    handler => h, backend => arizona_html, reload_url => ~"/r"
                }
            })
        )
    ),
    ?assertMatch({match, _}, re:run(Result, <<"<h1">>)),
    ?assertMatch({match, _}, re:run(Result, <<"bad argument">>)),
    ?assertMatch({match, _}, re:run(Result, <<"my_mod">>)),
    ?assertMatch({match, _}, re:run(Result, <<"my_fun/2">>)),
    ?assertMatch({match, _}, re:run(Result, <<"src/my_mod\\.erl:42">>)).

error_page_empty_stacktrace(Config) when is_list(Config) ->
    Bindings = #{
        class => error,
        reason => some_reason,
        stacktrace => []
    },
    Result = iolist_to_binary(
        arizona_render:render_to_iolist(
            arizona_error_page:render(#{
                request_id => ~"r1",
                error_info => Bindings#{
                    handler => h, backend => arizona_html, reload_url => ~"/r"
                }
            })
        )
    ),
    ?assertMatch({match, _}, re:run(Result, <<"<h1">>)),
    ?assertMatch({match, _}, re:run(Result, <<"id=\"stacktrace\"">>)).

error_page_undef(Config) when is_list(Config) ->
    Bindings = #{
        class => error,
        reason => {undef, [{missing_mod, missing_fun, [arg1], []}]},
        stacktrace => [{missing_mod, missing_fun, [arg1], []}]
    },
    Result = iolist_to_binary(
        arizona_render:render_to_iolist(
            arizona_error_page:render(#{
                request_id => ~"r1",
                error_info => Bindings#{
                    handler => h, backend => arizona_html, reload_url => ~"/r"
                }
            })
        )
    ),
    ?assertMatch({match, _}, re:run(Result, <<"missing_mod">>)).

error_page_escapes_unsafe_chars(Config) when is_list(Config) ->
    Bindings = #{
        class => error,
        reason => <<"<script>alert('xss')</script>">>,
        stacktrace => [{mod, fn, 0, []}]
    },
    Result = iolist_to_binary(
        arizona_render:render_to_iolist(
            arizona_error_page:render(#{
                request_id => ~"r1",
                error_info => Bindings#{
                    handler => h, backend => arizona_html, reload_url => ~"/r"
                }
            })
        )
    ),
    %% The page's one real `<script>` is its own reload script; the reason's is escaped.
    ?assertEqual(nomatch, re:run(Result, <<"<script>alert">>)),
    ?assertMatch({match, _}, re:run(Result, <<"&lt;script&gt;">>)).

error_page_arizona_loc(Config) when is_list(Config) ->
    %% Empty stack -> title falls back to arizona_loc's captured location.
    %% (When the stack has a user frame, the frame wins; that's covered
    %% in error_page_typical_crash and the format_error tests below.)
    Bindings = #{
        class => error,
        reason => {arizona_loc, {my_handler, 42}, {bad_template_value, {}}},
        stacktrace => []
    },
    Result = iolist_to_binary(
        arizona_render:render_to_iolist(
            arizona_error_page:render(#{
                request_id => ~"r1",
                error_info => Bindings#{
                    handler => h, backend => arizona_html, reload_url => ~"/r"
                }
            })
        )
    ),
    ?assertMatch({match, _}, re:run(Result, <<"my_handler:42">>)),
    ?assertMatch({match, _}, re:run(Result, <<"bad_template_value">>)).

render_nodiff_layout_location_wrapping(Config) when is_list(Config) ->
    Layout = #{
        s => [<<"<html>">>, <<"</html>">>],
        d => [{undefined, fun() -> error(boom) end, {my_layout, 5}}],
        f => <<"test">>,
        diff => false
    },
    ?assertError(
        {arizona_loc, {my_layout, 5}, boom},
        arizona_render:render_to_iolist(Layout)
    ).

render_nodiff_layout_location_success(Config) when is_list(Config) ->
    Layout = #{
        s => [<<"<title>">>, <<"</title>">>],
        d => [{undefined, fun() -> <<"Hello">> end, {my_layout, 10}}],
        f => <<"test">>,
        diff => false
    },
    ?assertEqual(
        <<"<title>Hello</title>">>,
        iolist_to_binary(arizona_render:render_to_iolist(Layout))
    ).

render_ssr_nested_3tuple_dyn_az(Config) when is_list(Config) ->
    Inner = #{
        s => [<<"<b>">>, <<"</b>">>],
        d => [{<<"i">>, fun() -> <<"bold">> end, {inner_mod, 3}}],
        f => <<"test">>
    },
    Outer = #{
        s => [<<"<div>">>, <<"</div>">>],
        d => [{<<"0">>, Inner, {outer_mod, 1}}],
        f => <<"test">>
    },
    Result = iolist_to_binary(arizona_render:render_to_iolist(Outer)),
    ?assertEqual(<<"<div><b>bold</b></div>">>, Result).

%% Nested failures must surface the DEEPEST arizona_loc (the one closest to the
%% actual bug) rather than wrapping it again at each enclosing render frame.
render_ssr_nested_failure_preserves_deepest_loc(Config) when is_list(Config) ->
    Inner = #{
        s => [<<"<b>">>, <<"</b>">>],
        d => [{<<"i">>, fun() -> erlang:error({badkey, oops}) end, {inner_mod, 42}}],
        f => <<"test">>
    },
    Outer = #{
        s => [<<"<div>">>, <<"</div>">>],
        d => [{<<"0">>, Inner, {outer_mod, 7}}],
        f => <<"test">>
    },
    ?assertError(
        {arizona_loc, {inner_mod, 42}, {badkey, oops}},
        iolist_to_binary(arizona_render:render_to_iolist(Outer))
    ).

%% =============================================================================
%% 9. diff => false (nodiff) render tests
%% =============================================================================

no_diff_render(Config) when is_list(Config) ->
    %% render/1 fully evaluates template with diff => false; snapshot preserves flag
    T = #{
        s => [<<"<div az=\"0\">">>, <<"</div>">>],
        d => [{<<"0">>, fun() -> <<"hello">> end}],
        diff => false,
        f => <<"test">>
    },
    {HTML, Snap} = arizona_render:render(T),
    ?assertEqual(<<"<div az=\"0\">hello</div>">>, iolist_to_binary(HTML)),
    ?assertEqual(false, maps:get(diff, Snap)).

no_diff_render_with_views(Config) when is_list(Config) ->
    %% render/2 preserves diff => false in nested snapshot
    T = #{
        s => [<<"<div az=\"0\">">>, <<"</div>">>],
        d => [
            {<<"0">>, #{
                s => [<<"<p>">>, <<"</p>">>],
                d => [{<<"i">>, fun() -> <<"content">> end}],
                diff => false,
                f => <<"test">>
            }}
        ],
        f => <<"test">>
    },
    {HTML, Snap, _Views} = arizona_render:render(T, #{}),
    ?assertEqual(<<"<div az=\"0\"><p>content</p></div>">>, iolist_to_binary(HTML)),
    [{<<"0">>, NestedSnap}] = maps:get(d, Snap),
    ?assertEqual(false, maps:get(diff, NestedSnap)).

no_diff_ssr_nested(Config) when is_list(Config) ->
    %% render/1 on a template with a nested diff => false sub-template
    %% verifies HTML is correct and snapshot propagates the flag
    T = #{
        s => [<<"<div az=\"0\">">>, <<" ">>, <<"</div>">>],
        d => [
            {<<"0">>, fun() -> <<"title">> end},
            {<<"1">>, #{
                s => [<<"<p>">>, <<"</p>">>],
                d => [{<<"i">>, fun() -> <<"frozen">> end}],
                diff => false,
                f => <<"test">>
            }}
        ],
        f => <<"test">>
    },
    {HTML, Snap} = arizona_render:render(T),
    ?assertEqual(<<"<div az=\"0\">title <p>frozen</p></div>">>, iolist_to_binary(HTML)),
    %% Top-level snapshot has no diff flag (only inner nested does)
    ?assertEqual(error, maps:find(diff, Snap)),
    %% Nested sub-template snapshot preserves diff => false
    [{<<"0">>, <<"title">>}, {<<"1">>, NestedSnap}] = maps:get(d, Snap),
    ?assertEqual(false, maps:get(diff, NestedSnap)),
    %% Nested dynamics are evaluated; the inner az is namespaced by content slot
    %% `1` (scope_slot), so it reads back as `1-i`.
    [{<<"1-i">>, <<"frozen">>}] = maps:get(d, NestedSnap).

error_page_format_reason_unwraps_loc(Config) when is_list(Config) ->
    %% Top frame has no line -> title falls back to arizona_loc; body
    %% still renders the unwrapped reason via erl_error ("bad argument").
    Bindings = #{
        class => error,
        reason => {arizona_loc, {handler_mod, 10}, badarg},
        stacktrace => [{m, f, 0, []}]
    },
    Result = iolist_to_binary(
        arizona_render:render_to_iolist(
            arizona_error_page:render(#{
                request_id => ~"r1",
                error_info => Bindings#{
                    handler => h, backend => arizona_html, reload_url => ~"/r"
                }
            })
        )
    ),
    ?assertMatch({match, _}, re:run(Result, <<"bad argument">>)),
    ?assertMatch({match, _}, re:run(Result, <<"handler_mod:10">>)).

%% --- format_error/2 sentence surfaces in the crash report ---

error_page_title_is_user_frame_location(Config) when is_list(Config) ->
    %% Title surfaces the user's nearest call site -- the first stack
    %% frame outside arizona_* and OTP. Here a user view's render fun
    %% calls arizona_template:get/2 which raises; the user wants to see
    %% their own line, not the framework frame.
    Bindings = #{
        class => error,
        reason => missing_binding,
        stacktrace => [
            {arizona_template, get, [missing_key, #{a => 1, b => 2}], [
                {file, "src/arizona_template.erl"},
                {line, 153},
                {error_info, #{module => arizona_template}}
            ]},
            {asobi_user_view, render, 1, [
                {file, "src/asobi_user_view.erl"},
                {line, 42}
            ]}
        ]
    },
    Result = iolist_to_binary(
        arizona_render:render_to_iolist(
            arizona_error_page:render(#{
                request_id => ~"r1",
                error_info => Bindings#{
                    handler => h, backend => arizona_html, reload_url => ~"/r"
                }
            })
        )
    ),
    Title = slice_between(Result, <<"<h1">>, <<"</h1>">>),
    %% User frame wins: title shows asobi_user_view:42, not arizona_template:153.
    ?assertNotEqual(nomatch, binary:match(Title, <<"asobi_user_view:42">>)),
    ?assertEqual(nomatch, binary:match(Title, <<"arizona_template">>)),
    %% format_error sentence stays out of the title (it's in the body).
    ?assertEqual(nomatch, binary:match(Title, <<"binding missing_key not found">>)).

error_page_format_error_sentence_in_body(Config) when is_list(Config) ->
    %% Same setup; the reason `<pre>` carries the FULL format_error
    %% sentence including the detail clauses the title trims out.
    Bindings = error_info_for_missing_binding(),
    Result = iolist_to_binary(
        arizona_render:render_to_iolist(
            arizona_error_page:render(#{
                request_id => ~"r1",
                error_info => Bindings#{
                    handler => h, backend => arizona_html, reload_url => ~"/r"
                }
            })
        )
    ),
    Body = slice_between(Result, <<"<pre">>, <<"</pre>">>),
    ?assertNotEqual(nomatch, binary:match(Body, <<"binding missing_key not found">>)),
    ?assertNotEqual(nomatch, binary:match(Body, <<"Available bindings:">>)),
    ?assertNotEqual(nomatch, binary:match(Body, <<"Use arizona_template">>)).

error_page_title_falls_back_to_arizona_loc(Config) when is_list(Config) ->
    %% When the whole stack is framework/OTP and frames carry no line
    %% the user can navigate to, the title falls back to arizona_loc's
    %% captured location. The format_error sentence stays in the body.
    Bindings = #{
        class => error,
        reason => {arizona_loc, {my_view, 17}, missing_binding},
        stacktrace => [
            {arizona_template, get, [missing_key, #{a => 1}], [
                {error_info, #{module => arizona_template}}
            ]}
        ]
    },
    Result = iolist_to_binary(
        arizona_render:render_to_iolist(
            arizona_error_page:render(#{
                request_id => ~"r1",
                error_info => Bindings#{
                    handler => h, backend => arizona_html, reload_url => ~"/r"
                }
            })
        )
    ),
    Title = slice_between(Result, <<"<h1">>, <<"</h1>">>),
    ?assertNotEqual(nomatch, binary:match(Title, <<"my_view:17">>)),
    ?assertEqual(nomatch, binary:match(Title, <<"binding missing_key not found">>)),
    Body = slice_between(Result, <<"<pre">>, <<"</pre>">>),
    ?assertNotEqual(nomatch, binary:match(Body, <<"binding missing_key not found">>)).

%% Builds an `error_info` map mirroring what arizona_template:get/2 raises
%% when a binding is absent: reason = atom, top stack frame carries the
%% args + an `error_info` annotation pointing at arizona_template (which
%% has the format_error/2 clause).
error_info_for_missing_binding() ->
    Bindings = #{a => 1, b => 2},
    Stack = [
        {arizona_template, get, [missing_key, Bindings], [
            {file, "src/arizona_template.erl"},
            {line, 153},
            {error_info, #{module => arizona_template}}
        ]}
    ],
    #{class => error, reason => missing_binding, stacktrace => Stack}.

%% Returns the substring between `Open` and the next `Close` after it.
%% The opening tag itself plus any attributes are included up to the
%% matching close. Used to scope assertions to a particular HTML element
%% in test rendered output.
slice_between(Bin, Open, Close) ->
    [_, Tail] = binary:split(Bin, Open),
    [Inner | _] = binary:split(Tail, Close),
    Inner.

error_page_error_summaries(Config) when is_list(Config) ->
    Base = #{stacktrace => [{m, f, 0, []}]},
    RenderError = fun(EI) ->
        iolist_to_binary(
            arizona_render:render_to_iolist(
                arizona_error_page:render(#{
                    request_id => ~"r1",
                    error_info => EI#{
                        handler => h, backend => arizona_html, reload_url => ~"/r"
                    }
                })
            )
        )
    end,
    FunctionClause = RenderError(Base#{class => error, reason => function_clause}),
    ?assertMatch({match, _}, re:run(FunctionClause, <<"function_clause">>)),
    Badmatch = RenderError(Base#{class => error, reason => {badmatch, foo}}),
    ?assertMatch({match, _}, re:run(Badmatch, <<"no match of right hand side">>)),
    CaseClause = RenderError(Base#{class => error, reason => {case_clause, bar}}),
    ?assertMatch({match, _}, re:run(CaseClause, <<"no case clause matching">>)),
    Badarg = RenderError(Base#{class => error, reason => badarg}),
    ?assertMatch({match, _}, re:run(Badarg, <<"bad argument">>)).

%% The compiler reports an undefined (or crashing) parse transform with location
%% `none`; the page must render it beside line-only and `{Line, Col}` diagnostics
%% instead of crashing exactly when it is needed.
error_page_compile_error_locations(Config) when is_list(Config) ->
    File = filename:join(proplists:get_value(priv_dir, Config), "error_page_none_loc.erl"),
    ok = file:write_file(
        File, ~"-module(error_page_none_loc).\n-compile({parse_transform, error_page_no_pt}).\n"
    ),
    {error, [{_, PtErrors}], _} = compile:file(File, [return_errors, binary]),
    ?assertMatch([{none, compile, {undef_parse_transform, error_page_no_pt}}], PtErrors),
    Errors = [
        {File, PtErrors},
        {"src/b.erl", [{7, erl_lint, {unbound_var, 'Y'}}, {{9, 3}, erl_lint, {unbound_var, 'Z'}}]}
    ],
    EI = #{class => error, reason => {compile_error, Errors}, stacktrace => []},
    Result = iolist_to_binary(
        arizona_render:render_to_iolist(
            arizona_error_page:render(#{
                request_id => ~"r1",
                error_info => EI#{
                    handler => h, backend => arizona_html, reload_url => ~"/r"
                }
            })
        )
    ),
    ?assertMatch({match, _}, re:run(Result, ~"error_page_no_pt")),
    ?assertMatch({match, _}, re:run(Result, ~"line 7: variable &#39;Y&#39; is unbound")),
    ?assertMatch({match, _}, re:run(Result, ~"line 9: variable &#39;Z&#39; is unbound")).

%% =============================================================================
%% 11. Unified layout (nodiff) render tests
%% =============================================================================

%% render_to_iolist/1 with undefined Az dynamics -- evaluates correctly.
render_to_iolist_nodiff(Config) when is_list(Config) ->
    Tmpl = #{
        s => [<<"<html><title>">>, <<"</title></html>">>],
        d => [{undefined, fun() -> <<"Hello">> end, {my_layout, 1}}],
        f => <<"abc">>,
        diff => false
    },
    ?assertEqual(
        <<"<html><title>Hello</title></html>">>,
        iolist_to_binary(arizona_render:render_to_iolist(Tmpl))
    ).

%% render_to_iolist/1 with multiple undefined Az dynamics.
render_to_iolist_nodiff_multi(Config) when is_list(Config) ->
    Tmpl = #{
        s => [<<"<head>">>, <<"</head><body>">>, <<"</body>">>],
        d => [
            {undefined, fun() -> <<"Title">> end, {my_layout, 1}},
            {undefined, fun() -> <<"Content">> end, {my_layout, 2}}
        ],
        f => <<"abc">>,
        diff => false
    },
    ?assertEqual(
        <<"<head>Title</head><body>Content</body>">>,
        iolist_to_binary(arizona_render:render_to_iolist(Tmpl))
    ).

%% render_to_iolist/1 with static-only nodiff template.
render_to_iolist_nodiff_static(Config) when is_list(Config) ->
    Tmpl = #{
        s => [<<"<p>Hello</p>">>],
        d => [],
        f => <<"abc">>,
        diff => false
    },
    ?assertEqual(
        <<"<p>Hello</p>">>,
        iolist_to_binary(arizona_render:render_to_iolist(Tmpl))
    ).

%% render/1 on nodiff template -- snapshot preserves diff => false and undefined Az.
render_nodiff_snapshot(Config) when is_list(Config) ->
    Tmpl = #{
        s => [<<"<p>">>, <<"</p>">>],
        d => [{undefined, fun() -> <<"hi">> end, {m, 1}}],
        f => <<"xyz">>,
        diff => false
    },
    {HTML, Snap} = arizona_render:render(Tmpl),
    ?assertEqual(<<"<p>hi</p>">>, iolist_to_binary(HTML)),
    ?assertEqual([{undefined, <<"hi">>}], maps:get(d, Snap)),
    ?assertEqual(false, maps:get(diff, Snap)),
    ?assertEqual(<<"xyz">>, maps:get(f, Snap)).

%% render/2 on nodiff template -- snapshot has deps and preserves diff => false.
render_v_nodiff_snapshot(Config) when is_list(Config) ->
    Tmpl = #{
        s => [<<"<p>">>, <<"</p>">>],
        d => [{undefined, fun() -> <<"hi">> end, {m, 1}}],
        f => <<"xyz">>,
        diff => false
    },
    {HTML, Snap, Views} = arizona_render:render(Tmpl, #{}),
    ?assertEqual(<<"<p>hi</p>">>, iolist_to_binary(HTML)),
    ?assertEqual([{undefined, <<"hi">>}], maps:get(d, Snap)),
    ?assertEqual(false, maps:get(diff, Snap)),
    ?assertEqual(#{}, Views).

%% diff/2 short-circuits on nodiff template -- no ops, snapshot unchanged.
diff_nodiff_shortcircuit(Config) when is_list(Config) ->
    OldSnap = #{
        s => [<<"<p>">>, <<"</p>">>],
        d => [{undefined, <<"old">>}],
        f => <<"xyz">>,
        diff => false
    },
    NewTmpl = #{
        s => [<<"<p>">>, <<"</p>">>],
        d => [{undefined, fun() -> <<"new">> end, {m, 1}}],
        f => <<"xyz">>,
        diff => false
    },
    {Ops, Snap} = arizona_diff:diff(NewTmpl, OldSnap),
    ?assertEqual([], Ops),
    ?assertEqual(OldSnap, Snap).

%% diff/4 short-circuits on nodiff -- dynamics never evaluated.
diff4_nodiff_shortcircuit(Config) when is_list(Config) ->
    OldSnap = #{
        s => [<<"<p>">>, <<"</p>">>],
        d => [{undefined, <<"old">>}],
        deps => [#{x => true}],
        f => <<"xyz">>,
        diff => false
    },
    NewTmpl = #{
        s => [<<"<p>">>, <<"</p>">>],
        d => [{undefined, fun() -> error(should_not_be_called) end, {m, 1}}],
        f => <<"xyz">>,
        diff => false
    },
    {Ops, Snap, Views} = arizona_diff:diff(NewTmpl, OldSnap, #{}, #{x => true}),
    ?assertEqual([], Ops),
    ?assertEqual(OldSnap, Snap),
    ?assertEqual(#{}, Views).

%% --------------------------------------------------------------------
%% An effect command in content is refused
%% --------------------------------------------------------------------

%% A command is not text: no client runs one from a content slot. The SSR walk
%% refuses it at the slot that holds it, on every content path, for a command, a
%% command list and a list leading with a conditional's empty item.
effect_in_content_ssr_refused(Config) when is_list(Config) ->
    [
        ?assertEqual(
            {F, Cmd, {arizona_loc, {arizona_effect_content, effect_line(F)}, refused(F, Cmd)}},
            {F, Cmd, raised(fun() -> arizona_render:render_to_iolist(effect_template(F, Cmd)) end)}
        )
     || F <- effect_paths(), Cmd <- effect_cmds()
    ].

%% The live render (view tracking and dependency capture, as a mount evaluates)
%% refuses it inside the slot's located evaluation too. A command after text in a
%% list is the exception: an escaped value is converted only at output, where the
%% location is gone, so finding it there would cost every list value a walk.
effect_in_content_live_refused(Config) when is_list(Config) ->
    [
        ?assertEqual(
            {F, Cmd, live_refused(F, Cmd)},
            {F, Cmd, raised(fun() -> arizona_render:render(effect_template(F, Cmd), #{}) end)}
        )
     || F <- effect_paths(), Cmd <- effect_cmds()
    ].

live_refused(text_list, Cmd) ->
    refused(text_list, Cmd);
live_refused(F, Cmd) ->
    {arizona_loc, {arizona_effect_content, effect_line(F)}, refused(F, Cmd)}.

%% The fingerprint payload converts a content value itself. Evaluation refuses a
%% command before a snapshot can hold one, so this pins the conversion's own refusal.
effect_in_content_fingerprint_refused(Config) when is_list(Config) ->
    Cmd = arizona_js:hide(~"#x"),
    [
        ?assertError(
            {effect_in_content, Cmd},
            arizona_render:fingerprint_payload(#{
                s => [~"<p>", ~"</p>"], d => [{~"0", Value}], f => ~"fp"
            })
        )
     || Value <- [{arizona_esc, Cmd}, #{az_local => ~"k", v => Cmd}, Cmd]
    ].

%% The message says what is wrong and how to fix it, located at the slot.
effect_in_content_message_names_fix(Config) when is_list(Config) ->
    Cmd = arizona_js:hide(~"#x"),
    {Reason, ST} =
        try arizona_render:render(effect_template(text, Cmd), #{}) of
            _ -> error(expected_effect_in_content)
        catch
            error:R:S -> {R, S}
        end,
    ?assertMatch({arizona_loc, _, {effect_in_content, Cmd}}, Reason),
    Msg = unicode:characters_to_binary(erl_error:format_exception(error, Reason, ST)),
    [
        ?assertNotEqual(nomatch, binary:match(Msg, Part), Part)
     || Part <- [
            ~"not content",
            ~"event attribute",
            ~"return it from a handler",
            ~"arizona_effect:encode_json(Cmd)",
            iolist_to_binary(["arizona_effect_content:", integer_to_list(effect_line(text))])
        ]
    ].

effect_paths() ->
    [text, nodiff, raw, local, text_list, item, script, json].

effect_cmds() ->
    Hide = arizona_js:hide(~"#x"),
    [Hide, [Hide, arizona_js:show(~"#y")], [[], Hide]].

effect_template(item, Cmd) ->
    arizona_effect_content:item(#{items => [Cmd]});
effect_template(F, Cmd) ->
    arizona_effect_content:F(#{v => Cmd}).

%% What the refusal names: the command, or the text list holding it.
refused(text_list, Cmd) -> {effect_in_content, [~"a: ", Cmd]};
refused(_F, Cmd) -> {effect_in_content, Cmd}.

%% Each fixture template sits on its function's one line.
effect_line(F) ->
    Source = proplists:get_value(source, arizona_effect_content:module_info(compile)),
    {ok, Src} = file:read_file(Source),
    Head = <<(atom_to_binary(F))/binary, "(Bindings) ->">>,
    [Line] = [
        N
     || {N, L} <- lists:enumerate(binary:split(Src, ~"\n", [global])),
        binary:match(L, Head) =:= {0, byte_size(Head)}
    ],
    Line.

raised(Fun) ->
    try Fun() of
        Result -> error({expected_error, Result})
    catch
        error:Reason -> Reason
    end.
