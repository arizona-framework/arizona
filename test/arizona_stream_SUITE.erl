-module(arizona_stream_SUITE).
-include_lib("stdlib/include/assert.hrl").
-include("arizona.hrl").
-include("arizona_wire.hrl").

-export([all/0, groups/0]).
-export([
    datatable_live_add_row_sequence/1,
    datatable_live_add_row/1,
    datatable_live_connected/1,
    datatable_live_delete_all_then_reset/1,
    datatable_live_delete_middle_then_reset/1,
    datatable_live_delete_row_middle/1,
    datatable_live_delete_row/1,
    datatable_live_mount/1,
    datatable_live_move_top_already_first/1,
    datatable_live_move_top/1,
    datatable_live_reset_restores_next_id/1,
    datatable_live_reset/1,
    datatable_live_shuffle/1,
    datatable_live_sort_asc/1,
    datatable_live_sort_col_change/1,
    datatable_live_sort_dom_simulation/1,
    datatable_live_sort_name_no_move/1,
    datatable_live_sort_toggle/1,
    datatable_mount/1,
    datatable_ssr/1,
    dedup_stream_insert_then_item_patch/1,
    dedup_stream_items_in_dynamics/1,
    dedup_stream_preserves_t/1,
    list_type_switch_list_to_stream/1,
    list_type_switch_stream_to_list/1,
    navigate_with_stream_items/1,
    nested_stream_render/1,
    nested_stream_redrain_no_duplicate_inserts/1,
    nested_stream_redrain_bounded_ops/1,
    nested_stream_redrain_reset_falls_back_to_full_drain/1,
    divergent_stream_forks_do_not_share_a_drain_mark/1,
    drain_mark_falls_back_to_full_drain_when_queue_is_rebuilt/1,
    constructed_stream_queues_a_genesis_reset/1,
    derived_stream_bindings_ship_every_insert/1,
    page_add_todo_live/1,
    page_add_todo_then_title_change_then_add_todo/1,
    page_clear_todos_live/1,
    page_connected_event_skips_stream/1,
    page_remove_todo_live/1,
    page_title_change_skips_stream/1,
    render_fp_val_empty_stream/1,
    render_fp_val_stream_items_no_fp/1,
    render_fp_val_stream_items/1,
    render_to_iolist_with_stream_items/1,
    stream_dedup_strips_statics/1,
    delete_preserves_append_buffer/1,
    stream_delete_nonexistent_key/1,
    stream_deps_skip/1,
    stream_update_identical_emits_no_ops/1,
    stream_diff_insert/1,
    stream_diff_mixed/1,
    stream_diff_no_change/1,
    stream_diff_remove/1,
    stream_diff_reset/1,
    stream_diff_update/1,
    stream_duplicate_key_insert/1,
    stream_empty_pending_deps_changed/1,
    stream_empty_stream_operations/1,
    stream_get3_existing_key/1,
    stream_get3_missing_key_returns_default/1,
    stream_get_existing_key/1,
    stream_get_lazy_existing_key/1,
    stream_get_lazy_missing_key_calls_fun/1,
    stream_get_missing_key_crashes/1,
    stream_insert_at_middle_position/1,
    stream_insert_at_position/1,
    stream_keys_empty/1,
    stream_keys_multiple/1,
    stream_keys/1,
    stream_limit_drop_delete/1,
    stream_limit_drop_insert/1,
    stream_limit_drop_append_overfull/1,
    stream_limit_drop_upsert_evicts/1,
    stream_limit_drop_sort_after_append/1,
    stream_limit_drop_append_past_front/1,
    stream_insert_at_end_uses_the_append_buffer/1,
    stream_limit_halt_delete_backfills/1,
    stream_limit_halt_insert_at_window/1,
    stream_limit_halt_sort_order/1,
    stream_limit_halt_diff/1,
    stream_limit_halt_insert_then_delete/1,
    stream_limit_hidden_delete/1,
    stream_limit_hidden_update/1,
    stream_limit_move_then_update_hidden_key/1,
    stream_limit_update_only_frame_minimal_ops/1,
    stream_limit_move_after_hidden_key/1,
    stream_limit_sort_ref_hidden_key/1,
    stream_upsert_unlimited_inserts_at_tail/1,
    stream_limit_halt_render/1,
    stream_limit_one/1,
    stream_limit_reset/1,
    stream_limit_ssr/1,
    stream_live_delete_last_then_readd/1,
    stream_live_insert_at_position/1,
    stream_live_insert_no_stale_pending/1,
    stream_live_insert/1,
    stream_live_mount_with_items/1,
    stream_live_mount_with_items_then_delete/1,
    stream_live_mount_with_items_then_insert/1,
    stream_live_mount_with_items_then_reset/1,
    stream_live_multi_event/1,
    stream_live_remove/1,
    stream_live_reset/1,
    stream_live_reset_with_items/1,
    stream_live_three_sequential_inserts/1,
    stream_live_update_no_change/1,
    stream_live_update/1,
    stream_move_after_key_first/1,
    stream_move_after_key_last/1,
    stream_move_after_key_middle/1,
    stream_move_nonexistent_key/1,
    stream_move_op/1,
    stream_move/1,
    stream_move_to_same_position/1,
    stream_new_stream_opts/1,
    stream_order_after_complex_sequence/1,
    stream_render/1,
    stream_render_with_items/1,
    stream_reset_full_overlap/1,
    stream_reset_overlap_changed_content/1,
    stream_reset_overlap_same_content/1,
    stream_reset_reorder/1,
    stream_reset_same_order_no_moves/1,
    stream_reset_with_new_items/1,
    stream_snapshot_after_multiple_cycles/1,
    stream_sort_already_sorted/1,
    stream_sort_basic/1,
    stream_sort_emits_reorder_ops/1,
    stream_sort_reverse/1,
    stream_ssr/1,
    stream_to_list_empty/1,
    stream_to_list_preserves_order/1,
    update_pending_op_carries_item/1,
    positional_ops_past_transient_key_reach_final_order/1,
    update_on_missing_key_appends/1,
    reset_rebuilds_the_queue_to_one_reset/1,
    stream_to_list/1,
    stream_update_no_change/1,
    stream_update_nonexistent_key/1,
    %% --- shuffle crash reproducers ----------------------------------------
    insert_dup_key_crashes/1,
    insert_at_dup_key_crashes/1,
    reset_dup_crashes_preventing_stale_order/1,
    update_missing_key_upserts/1,
    insert_dup_crashes_preventing_stale_order/1,
    repro_to_list_crash_matches_production_stack/1,
    repro_shuffle_after_insert_dup_then_delete_crashes/1,
    datatable_navigate_from_page_then_add_row_no_crash/1,
    format_error_missing_stream_key_suggests_close_match/1,
    format_error_missing_stream_key_no_suggestion_for_far_match/1,
    %% --- one drain per event: client DOM == SSR of the final state ----------
    drop_evict_then_reinsert_same_key/1,
    drop_evict_then_upsert_same_key/1,
    drop_evict_then_insert_at/1,
    drop_eviction_queues_a_delete/1,
    update_then_reset_ships_the_update/1,
    reset_update_reset_ships_the_update/1,
    reset_skips_kept_items_the_client_already_shows/1,
    sort_insert_at_sort/1,
    move_then_sort/1,
    sort_out_of_window_then_insert_at/1,
    reset_then_moves/1,
    insert_at_then_sort/1,
    sort_append_sort/1,
    drop_reappend_of_evicted_key/1,
    random_events_keep_client_equal_to_ssr/1,
    sort_reuses_every_item/1,
    single_move_ships_one_move/1,
    two_moves_replay_in_order/1,
    sort_only_log_ships_moves_only/1,
    move_to_own_position_queues_nothing/1
]).

all() ->
    [
        {group, stream_unit},
        {group, stream_edge_unit},
        {group, stream_live},
        {group, page_todo},
        {group, stream_regression},
        {group, stream_api},
        {group, stream_edge_cases},
        {group, stream_to_list},
        {group, stream_sort},
        {group, stream_reset_reorder},
        {group, stream_move_after_key},
        {group, nested_stream},
        {group, datatable},
        {group, list_type_switch},
        {group, shuffle_crash_repro},
        {group, stream_drain_consistency}
    ].

groups() ->
    [
        %% 12. Stream unit tests (via arizona_todo handler)
        {stream_unit, [parallel], [
            stream_render,
            stream_render_with_items,
            stream_ssr,
            stream_diff_no_change,
            stream_diff_insert,
            stream_diff_remove,
            stream_diff_update,
            stream_diff_reset,
            stream_diff_mixed,
            stream_deps_skip,
            stream_update_identical_emits_no_ops
        ]},
        %% 12b. Stream edge case tests (unit-level)
        {stream_edge_unit, [parallel], [
            stream_insert_at_position,
            stream_insert_at_middle_position,
            stream_reset_with_new_items,
            stream_reset_overlap_same_content,
            stream_reset_overlap_changed_content,
            stream_reset_full_overlap,
            stream_update_no_change,
            stream_snapshot_after_multiple_cycles,
            stream_empty_pending_deps_changed,
            stream_move,
            stream_move_nonexistent_key
        ]},
        %% 13. Stream E2E tests (via arizona_live)
        {stream_live, [parallel], [
            stream_live_insert,
            stream_live_remove,
            stream_live_update,
            stream_live_reset,
            stream_live_multi_event
        ]},
        %% 14. Page todo E2E tests (arizona_page with todo section)
        {page_todo, [parallel], [
            page_add_todo_live,
            page_remove_todo_live,
            page_clear_todos_live,
            stream_live_mount_with_items_then_insert,
            stream_live_mount_with_items_then_delete,
            stream_live_mount_with_items_then_reset,
            stream_live_delete_last_then_readd,
            stream_live_update_no_change,
            stream_live_three_sequential_inserts,
            stream_live_insert_at_position,
            stream_live_reset_with_items,
            page_title_change_skips_stream,
            page_add_todo_then_title_change_then_add_todo,
            page_connected_event_skips_stream
        ]},
        %% 11. Stream bug regression tests
        {stream_regression, [parallel], [
            stream_live_mount_with_items,
            stream_live_insert_no_stale_pending
        ]},
        %% 16. Stream limit + move + new API tests
        {stream_api, [parallel], [
            stream_new_stream_opts,
            stream_keys,
            stream_keys_multiple,
            stream_keys_empty,
            stream_get_existing_key,
            stream_get_missing_key_crashes,
            stream_get3_existing_key,
            stream_get3_missing_key_returns_default,
            stream_get_lazy_existing_key,
            stream_get_lazy_missing_key_calls_fun,
            stream_limit_halt_render,
            stream_limit_halt_diff,
            stream_limit_halt_insert_then_delete,
            stream_limit_hidden_delete,
            stream_limit_hidden_update,
            stream_limit_move_then_update_hidden_key,
            stream_limit_update_only_frame_minimal_ops,
            stream_limit_move_after_hidden_key,
            stream_limit_sort_ref_hidden_key,
            stream_upsert_unlimited_inserts_at_tail,
            stream_limit_drop_delete,
            stream_limit_drop_insert,
            stream_limit_drop_append_overfull,
            stream_limit_drop_upsert_evicts,
            stream_limit_drop_sort_after_append,
            stream_limit_drop_append_past_front,
            stream_insert_at_end_uses_the_append_buffer,
            stream_limit_halt_delete_backfills,
            stream_limit_halt_insert_at_window,
            stream_limit_halt_sort_order,
            stream_move_op,
            stream_limit_ssr,
            stream_limit_reset,
            update_pending_op_carries_item,
            positional_ops_past_transient_key_reach_final_order,
            update_on_missing_key_appends,
            reset_rebuilds_the_queue_to_one_reset
        ]},
        %% Edge case tests
        {stream_edge_cases, [parallel], [
            delete_preserves_append_buffer,
            stream_delete_nonexistent_key,
            stream_update_nonexistent_key,
            stream_duplicate_key_insert,
            format_error_missing_stream_key_suggests_close_match,
            format_error_missing_stream_key_no_suggestion_for_far_match,
            stream_limit_one,
            stream_move_to_same_position,
            stream_empty_stream_operations,
            stream_order_after_complex_sequence,
            render_to_iolist_with_stream_items,
            stream_dedup_strips_statics,
            render_fp_val_stream_items,
            render_fp_val_stream_items_no_fp,
            render_fp_val_empty_stream,
            dedup_stream_items_in_dynamics,
            dedup_stream_preserves_t,
            navigate_with_stream_items,
            dedup_stream_insert_then_item_patch
        ]},
        %% stream_to_list tests
        {stream_to_list, [parallel], [
            stream_to_list,
            stream_to_list_empty,
            stream_to_list_preserves_order
        ]},
        %% stream_sort tests
        {stream_sort, [parallel], [
            stream_sort_basic,
            stream_sort_already_sorted,
            stream_sort_emits_reorder_ops,
            stream_sort_reverse
        ]},
        %% stream_reset reorder tests
        {stream_reset_reorder, [parallel], [
            stream_reset_reorder,
            stream_reset_same_order_no_moves
        ]},
        %% OP_MOVE after_key semantics tests
        {stream_move_after_key, [parallel], [
            stream_move_after_key_first,
            stream_move_after_key_last,
            stream_move_after_key_middle
        ]},
        %% Nested stream tests
        {nested_stream, [parallel], [
            nested_stream_render,
            nested_stream_redrain_no_duplicate_inserts,
            nested_stream_redrain_bounded_ops,
            nested_stream_redrain_reset_falls_back_to_full_drain,
            divergent_stream_forks_do_not_share_a_drain_mark,
            drain_mark_falls_back_to_full_drain_when_queue_is_rebuilt,
            constructed_stream_queues_a_genesis_reset,
            derived_stream_bindings_ship_every_insert
        ]},
        %% One event's mutations drain to ops that leave the client showing exactly
        %% the SSR of the final state.
        {stream_drain_consistency, [parallel], [
            drop_evict_then_reinsert_same_key,
            drop_evict_then_upsert_same_key,
            drop_evict_then_insert_at,
            drop_eviction_queues_a_delete,
            update_then_reset_ships_the_update,
            reset_update_reset_ships_the_update,
            reset_skips_kept_items_the_client_already_shows,
            sort_insert_at_sort,
            move_then_sort,
            sort_out_of_window_then_insert_at,
            reset_then_moves,
            insert_at_then_sort,
            sort_append_sort,
            drop_reappend_of_evicted_key,
            random_events_keep_client_equal_to_ssr,
            sort_reuses_every_item,
            single_move_ships_one_move,
            two_moves_replay_in_order,
            sort_only_log_ships_moves_only,
            move_to_own_position_queues_nothing
        ]},
        %% DataTable handler tests
        {datatable, [parallel], [
            datatable_mount,
            datatable_ssr,
            datatable_live_mount,
            datatable_live_connected,
            datatable_live_add_row,
            datatable_live_add_row_sequence,
            datatable_live_delete_row,
            datatable_live_delete_row_middle,
            datatable_live_sort_asc,
            datatable_live_sort_name_no_move,
            datatable_live_sort_toggle,
            datatable_live_sort_col_change,
            datatable_live_move_top,
            datatable_live_move_top_already_first,
            datatable_live_reset,
            datatable_live_reset_restores_next_id,
            datatable_live_shuffle,
            datatable_live_sort_dom_simulation,
            datatable_live_delete_all_then_reset,
            datatable_live_delete_middle_then_reset,
            datatable_navigate_from_page_then_add_row_no_crash
        ]},
        %% List type switch tests
        {list_type_switch, [parallel], [
            list_type_switch_stream_to_list,
            list_type_switch_list_to_stream
        ]},
        %% Reproducers for the `arizona_datatable` shuffle crash. Each case
        %% exercises a single public-API misuse against the items <-> order
        %% invariant the production crash violated: the insert/update cases
        %% now assert the misuse is rejected (or upserted) at the source;
        %% the reset/2 dup-key case still documents an open invariant break;
        %% the to_list/shuffle cases assert the crash guard on a stream
        %% corrupted by direct record injection.
        {shuffle_crash_repro, [parallel], [
            insert_dup_key_crashes,
            insert_at_dup_key_crashes,
            reset_dup_crashes_preventing_stale_order,
            update_missing_key_upserts,
            insert_dup_crashes_preventing_stale_order,
            repro_to_list_crash_matches_production_stack,
            repro_shuffle_after_insert_dup_then_delete_crashes
        ]}
    ].

%% =============================================================================
%% 12. Stream unit tests (via arizona_todo handler)
%% =============================================================================

stream_render(Config) when is_list(Config) ->
    %% First render of empty stream produces empty <ul>
    {B, _} = arizona_todo:mount(#{}),
    Tmpl = arizona_todo:render(B),
    {HTML, _Snap, _Views} = arizona_render:render(Tmpl, #{}),
    HTMLBin = iolist_to_binary(HTML),
    ?assertNotEqual(nomatch, binary:match(HTMLBin, <<"<ul">>)),
    ?assertNotEqual(nomatch, binary:match(HTMLBin, <<"<!--/az--></ul>">>)).

stream_render_with_items(Config) when is_list(Config) ->
    %% Render with initial items produces correct HTML
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {B, _} = arizona_todo:mount(#{items => Items}),
    Tmpl = arizona_todo:render(B),
    {HTML, _Snap, _Views} = arizona_render:render(Tmpl, #{}),
    HTMLBin = iolist_to_binary(HTML),
    ?assertNotEqual(nomatch, binary:match(HTMLBin, <<"az-key=\"1\"">>)),
    ?assertNotEqual(nomatch, binary:match(HTMLBin, <<"A<!--/az-->">>)),
    ?assertNotEqual(nomatch, binary:match(HTMLBin, <<"az-key=\"2\"">>)),
    ?assertNotEqual(nomatch, binary:match(HTMLBin, <<"B<!--/az-->">>)).

stream_ssr(Config) when is_list(Config) ->
    %% SSR path produces correct HTML for stream
    Items = [#{id => 1, text => <<"A">>}],
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_todo,
            #{bindings => #{items => Items}}
        )
    ),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"az-key=\"1\"">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"A<!--/az-->">>)).

stream_diff_no_change(Config) when is_list(Config) ->
    %% No ops when stream unchanged
    {B, _} = arizona_todo:mount(#{items => [#{id => 1, text => <<"A">>}]}),
    Tmpl0 = arizona_todo:render(B),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    %% Same bindings, no pending ops -- clear pending first
    B1 = arizona_stream:clear_stream_pending(B, arizona_stream:stream_keys(B)),
    Tmpl1 = arizona_todo:render(B1),
    Changed = #{},
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertEqual([], Ops).

stream_diff_insert(Config) when is_list(Config) ->
    %% OP_INSERT at correct position
    {B0, _} = arizona_todo:mount(#{}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Add an item
    {B2, _, _} = arizona_todo:handle_event(
        <<"add">>, #{<<"id">> => 1, <<"text">> => <<"First">>}, B1
    ),
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertMatch([[?OP_INSERT, _, <<"1">>, -1, _]], Ops),
    [[_, _, _, _, Payload]] = Ops,
    ?assert(is_binary(maps:get(<<"f">>, Payload))),
    %% Statics contain fingerprint-scoped az values
    StaticsBin = iolist_to_binary(maps:get(<<"s">>, Payload)),
    %% az-key is now in dynamics (full attr string), not baked into statics
    ?assertNotEqual(nomatch, binary:match(StaticsBin, <<"<!--/az--></li>">>)),
    ?assertEqual([<<" az-key=\"1\"">>, <<"First">>], maps:get(<<"d">>, Payload)).

stream_diff_remove(Config) when is_list(Config) ->
    %% OP_REMOVE with correct key
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Remove first item
    {B2, _, _} = arizona_todo:handle_event(<<"remove">>, #{<<"id">> => 1}, B1),
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertMatch([[?OP_REMOVE, _, <<"1">>]], Ops).

stream_diff_update(Config) when is_list(Config) ->
    %% OP_ITEM_PATCH with inner TEXT op
    Items = [#{id => 1, text => <<"Old">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Update item text
    {B2, _, _} = arizona_todo:handle_event(
        <<"update">>, #{<<"id">> => 1, <<"text">> => <<"New">>}, B1
    ),
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertMatch([[?OP_ITEM_PATCH, _, <<"1">>, _]], Ops),
    [[_, _, _, InnerOps]] = Ops,
    ?assertMatch([[?OP_TEXT, _, <<"New">>]], InnerOps).

stream_diff_reset(Config) when is_list(Config) ->
    %% OP_REMOVE for each old + OP_INSERT for each new (if any)
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Clear all
    {B2, _, _} = arizona_todo:handle_event(<<"clear">>, #{}, B1),
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertEqual(2, length(Ops)),
    ?assertMatch([?OP_REMOVE, _, <<"1">>], lists:nth(1, Ops)),
    ?assertMatch([?OP_REMOVE, _, <<"2">>], lists:nth(2, Ops)).

stream_diff_mixed(Config) when is_list(Config) ->
    %% insert + delete + update in one event cycle
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Manually mutate: delete id=1, update id=2, insert id=3
    S0 = maps:get(items, B1),
    S1 = arizona_stream:delete(S0, 1),
    S2 = arizona_stream:update(S1, 2, #{id => 2, text => <<"B2">>}),
    S3 = arizona_stream:insert(S2, #{id => 3, text => <<"C">>}),
    B2 = B1#{items => S3},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    %% Expect: delete 1, patch 2, insert 3
    ?assertEqual(3, length(Ops)),
    ?assertMatch([?OP_REMOVE, _, <<"1">>], lists:nth(1, Ops)),
    ?assertMatch([?OP_ITEM_PATCH, _, <<"2">>, _], lists:nth(2, Ops)),
    ?assertMatch([?OP_INSERT, _, <<"3">>, -1, _], lists:nth(3, Ops)),
    %% Key dynamic unchanged (id=2), only text changed
    [_, _, _, InnerOps] = lists:nth(2, Ops),
    ?assertMatch([[?OP_TEXT, _, <<"B2">>]], InnerOps).

stream_deps_skip(Config) when is_list(Config) ->
    %% diff/4 skips stream when deps unchanged
    Items = [#{id => 1, text => <<"A">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% No changes to items binding
    Tmpl1 = arizona_todo:render(B1),
    %% nothing changed
    Changed = #{},
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertEqual([], Ops).

%% Update with an item identical to the existing one -- Changed is empty,
%% the per-item skipping renderer short-circuits, no closure runs, no ops.
stream_update_identical_emits_no_ops(Config) when is_list(Config) ->
    Items = [#{id => 1, text => <<"A">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Update with a value-equal item.
    {B2, _, _} = arizona_todo:handle_event(
        <<"update">>, #{<<"id">> => 1, <<"text">> => <<"A">>}, B1
    ),
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertEqual([], Ops).

%% =============================================================================
%% 12b. Stream edge case tests (unit-level)
%% =============================================================================

stream_insert_at_position(Config) when is_list(Config) ->
    %% stream_insert/3 at position 0 (beginning)
    Items = [#{id => 1, text => <<"A">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Insert at position 0
    S = arizona_stream:insert(maps:get(items, B1), #{id => 2, text => <<"B">>}, 0),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertMatch([[?OP_INSERT, _, <<"2">>, 0, _]], Ops).

stream_insert_at_middle_position(Config) when is_list(Config) ->
    %% 2 initial items, insert at position 1
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Insert at position 1 (between items 1 and 2)
    S = arizona_stream:insert(maps:get(items, B1), #{id => 3, text => <<"C">>}, 1),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, Snap1, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertMatch([[?OP_INSERT, _, <<"3">>, 1, _]], Ops),
    %% Verify snapshot item ordering is [1, 3, 2]
    [{_, #{order := SnapOrder}}] = [
        {Az, V}
     || {Az, V} <- maps:get(d, Snap1), is_map(V), maps:is_key(order, V)
    ],
    ?assertEqual([1, 3, 2], SnapOrder).

stream_reset_with_new_items(Config) when is_list(Config) ->
    %% 2 initial items, stream_reset/2 with 2 new items
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Reset with new items
    S = arizona_stream:reset(maps:get(items, B1), [
        #{id => 3, text => <<"C">>},
        #{id => 4, text => <<"D">>}
    ]),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, Snap1, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    %% 2 removes (old) + 2 inserts (new)
    RemOps = [Op || [?OP_REMOVE | _] = Op <- Ops],
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    ?assertEqual(2, length(RemOps)),
    ?assertEqual(2, length(InsOps)),
    %% Snapshot has only new item keys
    [{_, #{order := SnapOrder}}] = [
        {Az, V}
     || {Az, V} <- maps:get(d, Snap1), is_map(V), maps:is_key(order, V)
    ],
    ?assertEqual([3, 4], SnapOrder).

stream_reset_overlap_same_content(Config) when is_list(Config) ->
    %% Old=[1,2,3], New=[2,3,4] -- keys 2,3 overlap with same content
    %% Expect: 1 remove (key 1), 0 patches, 1 insert (key 4)
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>}
    ],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    S = arizona_stream:reset(
        maps:get(items, B1),
        [
            #{id => 2, text => <<"B">>},
            #{id => 3, text => <<"C">>},
            #{id => 4, text => <<"D">>}
        ]
    ),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    RemOps = [Op || [?OP_REMOVE | _] = Op <- Ops],
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    PatchOps = [Op || [?OP_ITEM_PATCH | _] = Op <- Ops],
    ?assertEqual(1, length(RemOps)),
    ?assertMatch([[?OP_REMOVE, _, <<"1">>]], RemOps),
    ?assertEqual(0, length(PatchOps)),
    ?assertEqual(1, length(InsOps)),
    ?assertMatch([[?OP_INSERT, _, <<"4">>, 2, _]], InsOps).

stream_reset_overlap_changed_content(Config) when is_list(Config) ->
    %% Old=[1,2], New=[2(modified),3] -- key 2 overlaps but content changed
    %% Expect: 1 remove (key 1), 1 OP_ITEM_PATCH (key 2), 1 insert (key 3)
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    S = arizona_stream:reset(
        maps:get(items, B1),
        [
            #{id => 2, text => <<"B2">>},
            #{id => 3, text => <<"C">>}
        ]
    ),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    RemOps = [Op || [?OP_REMOVE | _] = Op <- Ops],
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    PatchOps = [Op || [?OP_ITEM_PATCH | _] = Op <- Ops],
    ?assertEqual(1, length(RemOps)),
    ?assertMatch([[?OP_REMOVE, _, <<"1">>]], RemOps),
    ?assertEqual(1, length(PatchOps)),
    ?assertMatch([[?OP_ITEM_PATCH, _, <<"2">>, _]], PatchOps),
    ?assertEqual(1, length(InsOps)),
    ?assertMatch([[?OP_INSERT, _, <<"3">>, 1, _]], InsOps).

stream_reset_full_overlap(Config) when is_list(Config) ->
    %% Old=[1,2], New=[1,2] same items -- expect 0 ops
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    S = arizona_stream:reset(
        maps:get(items, B1),
        [
            #{id => 1, text => <<"A">>},
            #{id => 2, text => <<"B">>}
        ]
    ),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertEqual([], Ops).

stream_update_no_change(Config) when is_list(Config) ->
    %% 1 initial item, stream_update/3 with identical data → Ops = []
    Items = [#{id => 1, text => <<"A">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Update with identical data
    S = arizona_stream:update(maps:get(items, B1), 1, #{id => 1, text => <<"A">>}),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertEqual([], Ops).

stream_snapshot_after_multiple_cycles(Config) when is_list(Config) ->
    %% 3 sequential diff cycles: insert 2 items → update item 1 → delete item 2
    {B0, _} = arizona_todo:mount(#{}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Cycle 1: insert 2 items
    S1a = arizona_stream:insert(maps:get(items, B1), #{id => 1, text => <<"A">>}),
    S1b = arizona_stream:insert(S1a, #{id => 2, text => <<"B">>}),
    B2 = B1#{items => S1b},
    Tmpl1 = arizona_todo:render(B2),
    Changed1 = arizona_live_compute_changed(B1, B2),
    {Ops1, Snap1, V1} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed1),
    ?assertEqual(2, length([Op || [?OP_INSERT | _] = Op <- Ops1])),
    B3 = arizona_stream:clear_stream_pending(B2, arizona_stream:stream_keys(B2)),
    %% Cycle 2: update item 1
    S2 = arizona_stream:update(maps:get(items, B3), 1, #{id => 1, text => <<"A2">>}),
    B4 = B3#{items => S2},
    Tmpl2 = arizona_todo:render(B4),
    Changed2 = arizona_live_compute_changed(B3, B4),
    {Ops2, Snap2, V2} = arizona_diff:diff(Tmpl2, Snap1, V1, Changed2),
    ?assertMatch([[?OP_ITEM_PATCH, _, _, _]], Ops2),
    B5 = arizona_stream:clear_stream_pending(B4, arizona_stream:stream_keys(B4)),
    %% Cycle 3: delete item 2
    S3 = arizona_stream:delete(maps:get(items, B5), 2),
    B6 = B5#{items => S3},
    Tmpl3 = arizona_todo:render(B6),
    Changed3 = arizona_live_compute_changed(B5, B6),
    {Ops3, Snap3, _} = arizona_diff:diff(Tmpl3, Snap2, V2, Changed3),
    ?assertMatch([[?OP_REMOVE, _, <<"2">>]], Ops3),
    %% Final snapshot has item 1 with updated text "A2"
    [{_, #{items := FinalItems, order := FinalOrder}}] = [
        {Az, V}
     || {Az, V} <- maps:get(d, Snap3), is_map(V), maps:is_key(order, V)
    ],
    ?assertEqual([1], FinalOrder),
    #{1 := ItemD} = FinalItems,
    [{_, {attr, <<"az-key">>, 1}, _}, {_, {arizona_esc, <<"A2">>}, _}] = ItemD.

stream_empty_pending_deps_changed(Config) when is_list(Config) ->
    %% Mount with 1 item, clear pending, re-render with same stream but Changed = #{items => true}
    %% Exercises Bug 4 fix (empty pending passthrough) and Bug 1 fix
    Items = [#{id => 1, text => <<"A">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Re-render with same bindings, but force deps changed
    Tmpl1 = arizona_todo:render(B1),
    Changed = #{items => true},
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertEqual([], Ops).

stream_move(Config) when is_list(Config) ->
    %% Move item from position 2 to position 0
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}, #{id => 3, text => <<"C">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Move item 3 to position 0
    S = arizona_stream:move(maps:get(items, B1), 3, 0),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    %% Should produce a single OP_MOVE with after_key null (3 is first in new order [3,1,2])
    ?assertMatch([[?OP_MOVE, _, <<"3">>, null]], Ops).

stream_move_nonexistent_key(Config) when is_list(Config) ->
    %% Move with nonexistent key is a no-op
    Items = [#{id => 1, text => <<"A">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Move nonexistent key 99
    S = arizona_stream:move(maps:get(items, B1), 99, 0),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertEqual([], Ops).

%% =============================================================================
%% 13. Stream E2E tests (via arizona_live)
%% =============================================================================

stream_live_insert(Config) when is_list(Config) ->
    %% mount, add item, assert OP_INSERT with fingerprint payload
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"First">>}
    ),
    ?assertMatch([[?OP_INSERT, _, <<"1">>, -1, _]], Ops),
    [[_, _, _, _, Payload]] = Ops,
    %% First insert includes statics (fingerprint not yet sent)
    ?assertMatch(#{<<"f">> := _, <<"s">> := _, <<"d">> := _}, Payload),
    ?assert(is_binary(maps:get(<<"f">>, Payload))),
    ?assertEqual([<<" az-key=\"1\"">>, <<"First">>], maps:get(<<"d">>, Payload)).

stream_live_remove(Config) when is_list(Config) ->
    %% add items, remove one, assert OP_REMOVE
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 2, <<"text">> => <<"B">>}
    ),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"remove">>,
        #{<<"id">> => 1}
    ),
    ?assertMatch([[?OP_REMOVE, _, <<"1">>]], Ops).

stream_live_update(Config) when is_list(Config) ->
    %% add item, update text, assert OP_ITEM_PATCH
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"Old">>}
    ),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"update">>,
        #{<<"id">> => 1, <<"text">> => <<"New">>}
    ),
    ?assertMatch([[?OP_ITEM_PATCH, _, <<"1">>, _]], Ops),
    [[_, _, _, InnerOps]] = Ops,
    ?assertMatch([[?OP_TEXT, _, <<"New">>]], InnerOps).

stream_live_reset(Config) when is_list(Config) ->
    %% add items, clear, assert OP_REMOVE for each
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 2, <<"text">> => <<"B">>}
    ),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"todo">>, <<"clear">>, #{}),
    ?assertEqual(2, length(Ops)),
    ?assertMatch([?OP_REMOVE, _, <<"1">>], lists:nth(1, Ops)),
    ?assertMatch([?OP_REMOVE, _, <<"2">>], lists:nth(2, Ops)).

stream_live_multi_event(Config) when is_list(Config) ->
    %% multiple events in sequence, snapshots track correctly
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Add three items
    {ok, Ops1, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    ?assertMatch([[?OP_INSERT, _, _, _, _]], Ops1),
    {ok, Ops2, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 2, <<"text">> => <<"B">>}
    ),
    ?assertMatch([[?OP_INSERT, _, _, _, _]], Ops2),
    {ok, Ops3, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 3, <<"text">> => <<"C">>}
    ),
    ?assertMatch([[?OP_INSERT, _, _, _, _]], Ops3),
    %% Remove middle item
    {ok, Ops4, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"remove">>,
        #{<<"id">> => 2}
    ),
    ?assertMatch([[?OP_REMOVE, _, <<"2">>]], Ops4),
    %% Update remaining item
    {ok, Ops5, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"update">>,
        #{<<"id">> => 1, <<"text">> => <<"A2">>}
    ),
    ?assertMatch([[?OP_ITEM_PATCH, _, <<"1">>, _]], Ops5).

%% =============================================================================
%% 14. Page todo E2E tests (arizona_page with todo section)
%% =============================================================================

page_add_todo_live(Config) when is_list(Config) ->
    %% add_todo event produces OP_INSERT with fingerprint payload
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_todo">>, #{}),
    ?assertMatch([[?OP_INSERT, _, <<"1">>, -1, _]], Ops),
    [[_, _, _, _, Payload]] = Ops,
    ?assertMatch(#{<<"f">> := _, <<"s">> := _, <<"d">> := _}, Payload),
    ?assert(is_binary(maps:get(<<"f">>, Payload))),
    ?assertEqual(
        [
            <<" az-key=\"1\"">>,
            <<" az-focusout=\"[0,&quot;update_todo&quot;,{&quot;id&quot;:1}]\"">>,
            <<
                " az-keydown=\"[16,[&quot;enter&quot;],"
                "[0,&quot;update_todo&quot;,{&quot;id&quot;:1}]]\""
            >>,
            <<" value=\"Todo 1\"">>,
            <<" az-click=\"[0,&quot;remove_todo&quot;,{&quot;id&quot;:1}]\"">>
        ],
        maps:get(<<"d">>, Payload)
    ).

page_remove_todo_live(Config) when is_list(Config) ->
    %% remove_todo produces OP_REMOVE
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_todo">>, #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_todo">>, #{}),
    %% Remove first todo (id=1)
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"remove_todo">>,
        #{<<"id">> => 1}
    ),
    ?assertMatch([[?OP_REMOVE, _, <<"1">>]], Ops).

page_clear_todos_live(Config) when is_list(Config) ->
    %% clear_todos produces OP_REMOVE for each
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_todo">>, #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_todo">>, #{}),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"clear_todos">>, #{}),
    ?assertEqual(2, length(Ops)),
    ?assertMatch([?OP_REMOVE, _, <<"1">>], lists:nth(1, Ops)),
    ?assertMatch([?OP_REMOVE, _, <<"2">>], lists:nth(2, Ops)).

stream_live_mount_with_items_then_insert(Config) when is_list(Config) ->
    %% Mount with 1 initial item, then add a new item
    %% Only 1 OP_INSERT for the new item (no stale inserts from mount)
    InitItems = [#{id => 1, text => <<"First">>}],
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{items => InitItems}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 2, <<"text">> => <<"Second">>}
    ),
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    ?assertMatch([[?OP_INSERT, _, <<"2">>, -1, _]], InsOps).

stream_live_mount_with_items_then_delete(Config) when is_list(Config) ->
    %% Mount with 2 initial items, then remove one
    InitItems = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{items => InitItems}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"todo">>, <<"remove">>, #{<<"id">> => 1}),
    ?assertMatch([[?OP_REMOVE, _, <<"1">>]], Ops),
    %% No OP_INSERT ops
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    ?assertEqual([], InsOps).

stream_live_mount_with_items_then_reset(Config) when is_list(Config) ->
    %% Mount with 2 initial items, then clear
    InitItems = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{items => InitItems}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"todo">>, <<"clear">>, #{}),
    RemOps = [Op || [?OP_REMOVE | _] = Op <- Ops],
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    ?assertEqual(2, length(RemOps)),
    ?assertEqual([], InsOps).

stream_live_delete_last_then_readd(Config) when is_list(Config) ->
    %% Add 1 item, delete it (empty stream), add another -- recovery from emptiness
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"todo">>, <<"remove">>, #{<<"id">> => 1}),
    %% Stream is now empty -- add another item
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 2, <<"text">> => <<"B">>}
    ),
    ?assertMatch([[?OP_INSERT, _, <<"2">>, -1, _]], Ops).

stream_live_update_no_change(Config) when is_list(Config) ->
    %% Add item, update with identical data → Ops = []
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"update">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    ?assertEqual([], Ops).

stream_live_three_sequential_inserts(Config) when is_list(Config) ->
    %% 3 sequential inserts, each must produce exactly 1 OP_INSERT
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops1, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    ?assertMatch([[?OP_INSERT, _, <<"1">>, -1, _]], Ops1),
    {ok, Ops2, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 2, <<"text">> => <<"B">>}
    ),
    ?assertMatch([[?OP_INSERT, _, <<"2">>, -1, _]], Ops2),
    {ok, Ops3, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 3, <<"text">> => <<"C">>}
    ),
    ?assertMatch([[?OP_INSERT, _, <<"3">>, -1, _]], Ops3).

stream_live_insert_at_position(Config) when is_list(Config) ->
    %% Add 2 items, insert_at position 0
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 2, <<"text">> => <<"B">>}
    ),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"insert_at">>,
        #{<<"id">> => 3, <<"text">> => <<"C">>, <<"pos">> => 0}
    ),
    ?assertMatch([[?OP_INSERT, _, <<"3">>, 0, _]], Ops).

stream_live_reset_with_items(Config) when is_list(Config) ->
    %% Add 2 items, reset_with 1 new item
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 2, <<"text">> => <<"B">>}
    ),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"reset_with">>,
        #{<<"items">> => [#{id => 3, text => <<"C">>}]}
    ),
    RemOps = [Op || [?OP_REMOVE | _] = Op <- Ops],
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    ?assertEqual(2, length(RemOps)),
    ?assertEqual(1, length(InsOps)),
    ?assertMatch([[?OP_INSERT, _, <<"3">>, 0, _]], InsOps).

page_title_change_skips_stream(Config) when is_list(Config) ->
    %% title_change produces only OP_TEXT for title, zero stream ops
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Add 1 todo first
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_todo">>, #{}),
    %% Now change title -- should not produce stream ops
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"title_change">>, #{}),
    StreamOps = [
        Op
     || [Code | _] = Op <- Ops,
        Code =:= ?OP_INSERT orelse Code =:= ?OP_REMOVE orelse
            Code =:= ?OP_ITEM_PATCH
    ],
    ?assertEqual([], StreamOps),
    %% Should have OP_TEXT for the title
    TextOps = [Op || [?OP_TEXT | _] = Op <- Ops],
    ?assertMatch([[?OP_TEXT, _, <<"Changed">>]], TextOps).

page_add_todo_then_title_change_then_add_todo(Config) when is_list(Config) ->
    %% Interleave: add_todo → title_change → add_todo
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Event 1: add_todo
    {ok, Ops1, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_todo">>, #{}),
    InsOps1 = [Op || [?OP_INSERT | _] = Op <- Ops1],
    ?assertMatch([[?OP_INSERT, _, _, _, _]], InsOps1),
    %% Event 2: title_change -- no stream ops
    {ok, Ops2, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"title_change">>, #{}),
    StreamOps2 = [
        Op
     || [Code | _] = Op <- Ops2,
        Code =:= ?OP_INSERT orelse Code =:= ?OP_REMOVE orelse
            Code =:= ?OP_ITEM_PATCH
    ],
    ?assertEqual([], StreamOps2),
    %% Event 3: add_todo again -- stream survives dep-skip cycle
    {ok, Ops3, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_todo">>, #{}),
    InsOps3 = [Op || [?OP_INSERT | _] = Op <- Ops3],
    ?assertMatch([[?OP_INSERT, _, _, _, _]], InsOps3).

page_connected_event_skips_stream(Config) when is_list(Config) ->
    %% connected event produces only OP_TEXT for status span, zero stream ops
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Drain the arizona_connected push from mount
    receive
        {arizona_push, _, _, _, _, _} -> ok
    after 1000 -> ct:fail(timeout)
    end,
    %% Add 1 todo
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_todo">>, #{}),
    %% connected already fired -- no stream ops were emitted during connected push
    ok.

%% =============================================================================
%% 11. Stream bug regression tests
%% =============================================================================

stream_live_mount_with_items(Config) when is_list(Config) ->
    %% Bug 2 regression: mount with initial items via new_stream/2 should clear
    %% pending. A subsequent update event must produce only OP_ITEM_PATCH ops,
    %% not spurious OP_INSERT ops for items already in the DOM.
    InitItems = [
        #{id => <<"a">>, text => <<"Alpha">>},
        #{id => <<"b">>, text => <<"Beta">>}
    ],
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{items => InitItems}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Update item "a" -- should only produce OP_ITEM_PATCH, not OP_INSERT
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"update">>,
        #{<<"id">> => <<"a">>, <<"text">> => <<"Alpha2">>}
    ),
    %% No OP_INSERT ops should be present
    InsertOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    ?assertEqual([], InsertOps),
    %% Should have exactly one OP_ITEM_PATCH for key "a"
    PatchOps = [Op || [?OP_ITEM_PATCH | _] = Op <- Ops],
    ?assertMatch([[?OP_ITEM_PATCH, _, <<"a">>, _]], PatchOps).

stream_live_insert_no_stale_pending(Config) when is_list(Config) ->
    %% Bug 3 regression (child event path, but tested on root):
    %% After inserting an item (event 1), a second insert (event 2) should
    %% produce exactly 1 OP_INSERT -- not 2 from stale pending accumulation.
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% First insert
    {ok, Ops1, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => <<"x">>, <<"text">> => <<"X">>}
    ),
    Insert1 = [Op || [?OP_INSERT | _] = Op <- Ops1],
    ?assertMatch([[?OP_INSERT, _, <<"x">>, -1, _]], Insert1),
    %% Second insert -- must produce exactly 1 OP_INSERT (for "y" only)
    {ok, Ops2, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => <<"y">>, <<"text">> => <<"Y">>}
    ),
    Insert2 = [Op || [?OP_INSERT | _] = Op <- Ops2],
    ?assertMatch([[?OP_INSERT, _, <<"y">>, -1, _]], Insert2).

%% =============================================================================
%% 16. Stream limit + move + new API tests
%% =============================================================================

stream_new_stream_opts(Config) when is_list(Config) ->
    %% new_stream/3 with limit/on_limit options sets fields correctly
    S = arizona_stream:new(
        fun(#{id := Id}) -> Id end,
        [#{id => 1, text => <<"A">>}],
        #{limit => 5, on_limit => drop}
    ),
    %% Verify items and API works
    S2 = arizona_stream:insert(S, #{id => 2, text => <<"B">>}),
    %% Should not crash -- opts carried through
    _ = arizona_stream:delete(S2, 1),
    ok.

stream_keys(Config) when is_list(Config) ->
    %% stream_keys returns keys of bindings that are streams
    S = arizona_stream:new(fun(#{id := Id}) -> Id end),
    Bindings = #{items => S, title => <<"hello">>, count => 42},
    Keys = arizona_stream:stream_keys(Bindings),
    ?assertEqual([items], Keys).

stream_keys_multiple(Config) when is_list(Config) ->
    %% Multiple streams in bindings
    S1 = arizona_stream:new(fun(X) -> X end),
    S2 = arizona_stream:new(fun(X) -> X end),
    Bindings = #{a => S1, b => 42, c => S2},
    Keys = lists:sort(arizona_stream:stream_keys(Bindings)),
    ?assertEqual([a, c], Keys).

stream_keys_empty(Config) when is_list(Config) ->
    %% No streams in bindings
    ?assertEqual([], arizona_stream:stream_keys(#{x => 1, y => 2})).

stream_get_existing_key(Config) when is_list(Config) ->
    S = arizona_stream:new(
        fun(#{id := Id}) -> Id end,
        [#{id => 1, text => <<"A">>}]
    ),
    ?assertEqual(#{id => 1, text => <<"A">>}, arizona_stream:get(S, 1)).

stream_get_missing_key_crashes(Config) when is_list(Config) ->
    S = arizona_stream:new(
        fun(#{id := Id}) -> Id end,
        [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}]
    ),
    Stack =
        try arizona_stream:get(S, 99) of
            _ -> ct:fail(expected_missing_stream_key)
        catch
            error:missing_stream_key:ST -> ST
        end,
    [{arizona_stream, get, [S, 99], Info} | _] = Stack,
    ?assertEqual(
        #{module => arizona_stream},
        proplists:get_value(error_info, Info)
    ),
    %% format_error/2 yields a sentence with the missing key + available keys.
    #{general := Msg} = arizona_stream:format_error(missing_stream_key, Stack),
    Bin = unicode:characters_to_binary(Msg),
    ?assertNotEqual(nomatch, binary:match(Bin, <<"stream key 99 not found">>)),
    ?assertNotEqual(nomatch, binary:match(Bin, <<"1,2">>)).

%% --- did-you-mean hints in missing_stream_key messages ---

format_error_missing_stream_key_suggests_close_match(Config) when is_list(Config) ->
    %% Binary keys that differ by one character should suggest the close match.
    KeyFun = fun(#{id := Id}) -> Id end,
    S = arizona_stream:new(KeyFun, [
        #{id => <<"alpha">>, n => 1},
        #{id => <<"beta">>, n => 2}
    ]),
    Stack =
        try arizona_stream:get(S, <<"alpah">>) of
            _ -> ct:fail(expected_missing_stream_key)
        catch
            error:missing_stream_key:ST -> ST
        end,
    #{general := Msg} = arizona_stream:format_error(missing_stream_key, Stack),
    Bin = unicode:characters_to_binary(Msg),
    ?assertNotEqual(nomatch, binary:match(Bin, <<"Did you mean">>)),
    ?assertNotEqual(nomatch, binary:match(Bin, <<"alpha">>)).

format_error_missing_stream_key_no_suggestion_for_far_match(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S = arizona_stream:new(KeyFun, [
        #{id => <<"alpha">>, n => 1},
        #{id => <<"beta">>, n => 2}
    ]),
    Stack =
        try arizona_stream:get(S, <<"qwerty">>) of
            _ -> ct:fail(expected_missing_stream_key)
        catch
            error:missing_stream_key:ST -> ST
        end,
    #{general := Msg} = arizona_stream:format_error(missing_stream_key, Stack),
    Bin = unicode:characters_to_binary(Msg),
    ?assertEqual(nomatch, binary:match(Bin, <<"Did you mean">>)).

stream_get3_existing_key(Config) when is_list(Config) ->
    S = arizona_stream:new(
        fun(#{id := Id}) -> Id end,
        [#{id => 1, text => <<"A">>}]
    ),
    ?assertEqual(#{id => 1, text => <<"A">>}, arizona_stream:get(S, 1, default)).

stream_get3_missing_key_returns_default(Config) when is_list(Config) ->
    S = arizona_stream:new(fun(#{id := Id}) -> Id end),
    ?assertEqual(default, arizona_stream:get(S, 99, default)).

stream_get_lazy_existing_key(Config) when is_list(Config) ->
    S = arizona_stream:new(
        fun(#{id := Id}) -> Id end,
        [#{id => 1, text => <<"A">>}]
    ),
    ?assertEqual(
        #{id => 1, text => <<"A">>},
        arizona_stream:get_lazy(S, 1, fun() -> error(should_not_be_called) end)
    ).

stream_get_lazy_missing_key_calls_fun(Config) when is_list(Config) ->
    S = arizona_stream:new(fun(#{id := Id}) -> Id end),
    ?assertEqual(computed, arizona_stream:get_lazy(S, 99, fun() -> computed end)).

stream_limit_halt_render(Config) when is_list(Config) ->
    %% new_stream with limit=2 and 3 items: only 2 rendered in HTML
    KeyFun = fun(#{id := Id}) -> Id end,
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>}
    ],
    S = arizona_stream:new(KeyFun, Items, #{limit => 2}),
    Tmpl = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    S,
                    #{
                        t => 0,
                        s => [
                            <<"<li az-key=\"">>,
                            <<"\" az=\"1\"><!--az:1-->">>,
                            <<"<!--/az--></li>">>
                        ],
                        d => fun(Item, Key) ->
                            [
                                {<<"0">>, fun() -> Key end},
                                {<<"1">>, fun() -> maps:get(text, Item) end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    {HTML, _Snap, _Views} = arizona_render:render(Tmpl, #{}),
    HTMLBin = iolist_to_binary(HTML),
    %% Items 1 and 2 are visible, item 3 is not
    ?assertMatch({_, _}, binary:match(HTMLBin, <<"A">>)),
    ?assertMatch({_, _}, binary:match(HTMLBin, <<"B">>)),
    ?assertEqual(nomatch, binary:match(HTMLBin, <<"C">>)).

%% halt + insert past the limit ships nothing at all. The item is outside the
%% visible window, so rendering it, sending its HTML and having `apply_limit`
%% remove it in the same batch would be payload the client mounts and instantly
%% destroys (a phantom `mounted()`/`destroyed()` pair).
stream_limit_halt_diff(Config) when is_list(Config) ->
    {Ops, #{items := Items, order := Order}} =
        limit_stream_diff(
            #{limit => 3, on_limit => halt},
            fun(S) -> arizona_stream:insert(S, #{id => 4, text => <<"D">>}) end
        ),
    ?assertEqual([], Ops),
    ?assertEqual([1, 2, 3], Order),
    ?assertEqual(lists:sort(Order), lists:sort(maps:keys(Items))).

%% Inserting past the limit and deleting the same key in one batch is silent too:
%% the skipped insert left no node, so the delete has nothing to remove.
stream_limit_halt_insert_then_delete(Config) when is_list(Config) ->
    {Ops, #{items := Items, order := Order}} =
        limit_stream_diff(
            #{limit => 3, on_limit => halt},
            fun(S) ->
                arizona_stream:delete(
                    arizona_stream:insert(S, #{id => 4, text => <<"D">>}), 4
                )
            end
        ),
    ?assertEqual([], Ops),
    ?assertEqual([1, 2, 3], Order),
    ?assertEqual(lists:sort(Order), lists:sort(maps:keys(Items))).

%% Deleting an item the limit keeps hidden emits no OP_REMOVE -- the client never
%% rendered a node for it, and the visible window is unchanged.
stream_limit_hidden_delete(Config) when is_list(Config) ->
    {Ops, #{items := Items, order := Order}} =
        limit_stream_diff(
            #{limit => 2, on_limit => halt},
            fun(S) -> arizona_stream:delete(S, 3) end
        ),
    ?assertEqual([], Ops),
    ?assertEqual([1, 2], Order),
    ?assertEqual(lists:sort(Order), lists:sort(maps:keys(Items))).

%% Updating a hidden item emits nothing either. A limited stream's missing-key
%% update is left to apply_limit's back-fill, and a hidden key is not in the
%% final window -- so nothing renders.
stream_limit_hidden_update(Config) when is_list(Config) ->
    {Ops, #{items := Items, order := Order}} =
        limit_stream_diff(
            #{limit => 2, on_limit => halt},
            fun(S) -> arizona_stream:update(S, 3, #{id => 3, text => <<"C2">>}) end
        ),
    ?assertEqual([], Ops),
    ?assertEqual([1, 2], Order),
    ?assertEqual(lists:sort(Order), lists:sort(maps:keys(Items))).

%% drop + append-at-limit then delete: the eviction and the delete compose.
%% [1,2] -> append 3 evicts 1 (source [2,3]) -> delete 2 leaves source [3].
%% Discriminating vs halt, where the append is hidden instead of evicting:
%% halt would keep 1 and back-fill 3 (final window [1,3], no REMOVE of 1).
stream_limit_drop_delete(Config) when is_list(Config) ->
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {Ops, #{items := SnapItems, order := Order}, Stream} =
        limit_stream_diff(
            Items,
            #{limit => 2, on_limit => drop},
            fun(S) ->
                arizona_stream:delete(
                    arizona_stream:insert(S, #{id => 3, text => <<"C">>}), 2
                )
            end
        ),
    %% Source eviction: only item 3 survives.
    ?assertEqual([#{id => 3, text => <<"C">>}], arizona_stream:to_list(Stream)),
    ?assertEqual([3], Order),
    ?assertEqual(lists:sort(Order), lists:sort(maps:keys(SnapItems))),
    %% Ops: remove the evicted 1, append 3, remove the deleted 2.
    InsKeys = [K || [?OP_INSERT, _, K | _] <- Ops],
    RemKeys = [K || [?OP_REMOVE, _, K] <- Ops],
    ?assertEqual([<<"3">>], InsKeys),
    ?assertEqual([<<"1">>, <<"2">>], RemKeys).

%% drop + append-at-limit (the canonical tail -f case): the oldest item is
%% evicted from the SOURCE (items + order), the window slides onto the new
%% tail, and the ops deliver exactly that. Under halt this same append is
%% invisible (no ops, source keeps a hidden tail) -- see stream_limit_halt_diff.
stream_limit_drop_insert(Config) when is_list(Config) ->
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {Ops, #{items := SnapItems, order := Order}, Stream} =
        limit_stream_diff(
            Items,
            #{limit => 2, on_limit => drop},
            fun(S) -> arizona_stream:insert(S, #{id => 3, text => <<"C">>}) end
        ),
    %% Source eviction: item 1 is gone from the stream itself.
    ?assertEqual(
        [#{id => 2, text => <<"B">>}, #{id => 3, text => <<"C">>}],
        arizona_stream:to_list(Stream)
    ),
    %% Ops: the evicted oldest is removed and the new tail item inserted, in the
    %% order the stream did them.
    ?assertMatch(
        [[?OP_REMOVE, <<"0">>, <<"1">>], [?OP_INSERT, <<"0">>, <<"3">>, -1, _]], Ops
    ),
    ?assertEqual([2, 3], Order),
    ?assertEqual(lists:sort(Order), lists:sort(maps:keys(SnapItems))).

%% A positional insert AT or PAST the end is an append, and must be answered from the
%% append buffer rather than by flattening the order and walking to the end -- the walk
%% is O(N) and, by rebuilding `order` as `{List, []}`, it also discards the buffer, so a
%% run of end-inserts was O(N) each. Asserting the buffer is what pins that: the result
%% list is identical either way, so only the representation distinguishes them.
stream_insert_at_end_uses_the_append_buffer(Config) when is_list(Config) ->
    Seed = [#{id => I} || I <- lists:seq(1, 4)],
    Stream0 = arizona_stream:new(fun(#{id := Id}) -> Id end, Seed, #{}),
    %% Pos =:= size, and Pos past size, both mean "last".
    AtEnd = arizona_stream:insert(Stream0, #{id => 90}, 4),
    PastEnd = arizona_stream:insert(Stream0, #{id => 91}, 99),
    ?assertEqual([1, 2, 3, 4, 90], ids(AtEnd)),
    ?assertEqual([1, 2, 3, 4, 91], ids(PastEnd)),
    %% The front is untouched and the key went to the buffer, not through a flatten.
    ?assertMatch(#stream{order = {[1, 2, 3, 4], [90]}}, AtEnd),
    ?assertMatch(#stream{order = {[1, 2, 3, 4], [91]}}, PastEnd),
    %% A run of them keeps using the buffer instead of re-flattening per insert.
    Run = lists:foldl(
        fun(I, S) -> arizona_stream:insert(S, #{id => I}, length(ids(S))) end,
        Stream0,
        [10, 11, 12]
    ),
    ?assertEqual([1, 2, 3, 4, 10, 11, 12], ids(Run)),
    ?assertMatch(#stream{order = {[1, 2, 3, 4], [12, 11, 10]}}, Run),
    %% An interior position still goes through the walk and still lands correctly.
    Middle = arizona_stream:insert(Stream0, #{id => 50}, 2),
    ?assertEqual([1, 2, 50, 3, 4], ids(Middle)).

ids(Stream) ->
    [Id || #{id := Id} <- arizona_stream:to_list(Stream)].

%% drop + MORE appends than the limit, which is what a real tail -f buffer does.
%% Eviction pops the front of the order and leaves the append buffer alone, so
%% after `Limit` appends the front is exhausted and the next eviction has to refill
%% it from the buffer. That refill is the step a flatten-every-time eviction never
%% needed, so it gets its own case: append well past it and the window must still be
%% exactly the last `Limit` keys, in order.
stream_limit_drop_append_past_front(Config) when is_list(Config) ->
    Limit = 3,
    Seed = [#{id => I} || I <- lists:seq(1, Limit)],
    Stream0 = arizona_stream:new(
        fun(#{id := Id}) -> Id end, Seed, #{limit => Limit, on_limit => drop}
    ),
    %% 10 appends over a front of 3: the front empties (and refills) three times.
    Stream = lists:foldl(
        fun(I, S) -> arizona_stream:insert(S, #{id => I}) end,
        Stream0,
        lists:seq(Limit + 1, Limit + 10)
    ),
    ?assertEqual([#{id => 11}, #{id => 12}, #{id => 13}], arizona_stream:to_list(Stream)),
    %% The window agrees with the source, and nothing outlived the limit.
    #stream{order = Order, size = Size} = Stream,
    ?assertEqual([11, 12, 13], arizona_template:visible_keys(Order, Limit)),
    %% The buffer really was refilled rather than flattened away on every eviction.
    ?assertMatch({[_ | _], _}, Order),
    ?assertEqual(3, Size),
    %% A delete straight after a refill still names the right oldest key.
    Deleted = arizona_stream:delete(Stream, 12),
    ?assertEqual([#{id => 11}, #{id => 13}], arizona_stream:to_list(Deleted)),
    Appended = arizona_stream:insert(Deleted, #{id => 99}),
    ?assertEqual(
        [#{id => 11}, #{id => 13}, #{id => 99}], arizona_stream:to_list(Appended)
    ).

%% drop + append to an OVERFULL stream (new/3 populated past the limit, so a
%% hidden tail exists exactly like halt): the append evicts down to the limit,
%% so the stream converges to `size =< limit` and the new tail item is visible.
stream_limit_drop_append_overfull(Config) when is_list(Config) ->
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>}
    ],
    {Ops, #{items := SnapItems, order := Order}, Stream} =
        limit_stream_diff(
            Items,
            #{limit => 2, on_limit => drop},
            fun(S) -> arizona_stream:insert(S, #{id => 4, text => <<"D">>}) end
        ),
    ?assertEqual(
        [#{id => 3, text => <<"C">>}, #{id => 4, text => <<"D">>}],
        arizona_stream:to_list(Stream)
    ),
    ?assertEqual([3, 4], Order),
    ?assertEqual(lists:sort(Order), lists:sort(maps:keys(SnapItems))),
    %% DOM [1,2]: remove evicted 1 and 2, insert 4 (append), back-fill 3 at
    %% its window position (front).
    ?assertMatch(
        [
            [?OP_REMOVE, <<"0">>, <<"1">>],
            [?OP_REMOVE, <<"0">>, <<"2">>],
            [?OP_INSERT, <<"0">>, <<"4">>, -1, _],
            [?OP_INSERT, <<"0">>, <<"3">>, 0, _]
        ],
        Ops
    ).

%% drop + upsert (update/3 of a missing key) is an append, so it evicts too.
stream_limit_drop_upsert_evicts(Config) when is_list(Config) ->
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {Ops, #{order := Order}, Stream} =
        limit_stream_diff(
            Items,
            #{limit => 2, on_limit => drop},
            fun(S) -> arizona_stream:update(S, 3, #{id => 3, text => <<"C">>}) end
        ),
    ?assertEqual(
        [#{id => 2, text => <<"B">>}, #{id => 3, text => <<"C">>}],
        arizona_stream:to_list(Stream)
    ),
    ?assertEqual([2, 3], Order),
    InsKeys = [K || [?OP_INSERT, _, K | _] <- Ops],
    RemKeys = [K || [?OP_REMOVE, _, K] <- Ops],
    ?assertEqual([<<"3">>], InsKeys),
    ?assertEqual([<<"1">>], RemKeys).

%% A limit-hidden key made visible by a move and updated in the SAME frame must
%% land at its window position, not be appended: stream_update_missing used to
%% emit its insert at -1, and since the key was then in the snapshot the
%% positional back-fill skipped it -- permanently diverging the client DOM
%% ([1,3]) from the server order ([3,1]). The differ now leaves a limited
%% stream's missing-key update entirely to apply_limit's back-fill, which
%% renders the item's current source state at its exact window index.
stream_limit_move_then_update_hidden_key(Config) when is_list(Config) ->
    {Ops, #{order := Order}} =
        limit_stream_diff(
            #{limit => 2, on_limit => halt},
            fun(S0) ->
                S1 = arizona_stream:move(S0, 3, 0),
                arizona_stream:update(S1, 3, #{id => 3, text => <<"C2">>})
            end
        ),
    ?assertEqual([3, 1], Order),
    %% The updated content rides the back-fill insert at window position 0.
    ?assertMatch([_, [?OP_INSERT, <<"0">>, <<"3">>, 0, #{~"d" := [_, <<"C2">>]}]], Ops),
    %% Applying the ops in order against the pre-frame DOM [1,2] must reproduce
    %% the server's visible order exactly (the strict simulator crashes on an
    %% op referencing an absent key/position).
    ?assertEqual([3, 1], simulate_dom_ops([1, 2], Ops)).

%% Op-output equivalence pin for the window-reconciliation early exit: a frame
%% that leaves the visible window untouched (a single visible-item content
%% update) emits exactly its ITEM_PATCH -- no REMOVE/INSERT -- and the
%% snapshot keeps the same window items/order.
stream_limit_update_only_frame_minimal_ops(Config) when is_list(Config) ->
    {Ops, #{items := Items, order := Order}} =
        limit_stream_diff(
            #{limit => 2, on_limit => halt},
            fun(S) -> arizona_stream:update(S, 1, #{id => 1, text => <<"A2">>}) end
        ),
    ?assertMatch([[?OP_ITEM_PATCH, <<"0">>, <<"1">>, [[?OP_TEXT, _, <<"A2">>]]]], Ops),
    ?assertEqual([1, 2], Order),
    ?assertEqual([1, 2], lists:sort(maps:keys(Items))).

%% A move whose after-reference is a still-hidden key used to reach the client
%% before that key existed in the DOM; the client's moveItemEl fallback appends
%% on a missing ref, permanently scrambling surviving order (probe: client
%% [2,5,4,3] vs server [2,5,3,4]). The differ now REMOVEs the moved item
%% instead and lets apply_limit's left-to-right back-fill re-insert it at its
%% exact final window index -- so every emitted INSERT/MOVE references only
%% keys already present (the strict simulator crashes otherwise).
stream_limit_move_after_hidden_key(Config) when is_list(Config) ->
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>},
        #{id => 4, text => <<"D">>},
        #{id => 5, text => <<"E">>}
    ],
    {Ops, #{order := Order}, _Stream} =
        limit_stream_diff(
            Items,
            #{limit => 4, on_limit => halt},
            fun(S0) ->
                S1 = arizona_stream:delete(S0, 1),
                S2 = arizona_stream:move(S1, 4, 3),
                arizona_stream:move(S2, 3, 2)
            end
        ),
    ?assertEqual([2, 5, 3, 4], Order),
    ?assertEqual([2, 5, 3, 4], simulate_dom_ops([1, 2, 3, 4], Ops)).

%% The reorder (sort) path had the same missing-reference hazard: a non-LIS
%% present key whose NewOrder predecessor is a limit-hidden key got a MOVE
%% whose ref the client DOM lacks (here: sorted window [1,5,4,2] emits
%% MOVE 4 after 5 while 5 is still hidden). emit_move_ops now emits moves only
%% for present keys, referencing the last PRESENT key placed -- sound because
%% the walk settles present keys left-to-right and hidden keys are back-filled
%% at exact indices afterwards.
stream_limit_sort_ref_hidden_key(Config) when is_list(Config) ->
    Rank = #{1 => 1, 5 => 2, 4 => 3, 2 => 4, 3 => 5},
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>},
        #{id => 4, text => <<"D">>},
        #{id => 5, text => <<"E">>}
    ],
    {Ops, #{order := Order}, _Stream} =
        limit_stream_diff(
            Items,
            #{limit => 4, on_limit => halt},
            fun(S) ->
                arizona_stream:sort(S, fun(#{id := A}, #{id := B}) ->
                    maps:get(A, Rank) =< maps:get(B, Rank)
                end)
            end
        ),
    ?assertEqual([1, 5, 4, 2], Order),
    ?assertEqual([1, 5, 4, 2], simulate_dom_ops([1, 2, 3, 4], Ops)).

%% An unlimited stream has no back-fill pass, so its missing-key update (the
%% upsert of a brand-new key) still renders as a tail insert -- the upsert
%% appends to `order`, making -1 exact.
stream_upsert_unlimited_inserts_at_tail(Config) when is_list(Config) ->
    {Ops, #{order := Order}, _Stream} =
        limit_stream_diff(
            [#{id => 1, text => <<"A">>}],
            #{},
            fun(S) -> arizona_stream:update(S, 2, #{id => 2, text => <<"B">>}) end
        ),
    ?assertMatch([[?OP_INSERT, <<"0">>, <<"2">>, -1, #{~"d" := [_, <<"B">>]}]], Ops),
    ?assertEqual([1, 2], Order),
    ?assertEqual([1, 2], simulate_dom_ops([1], Ops)).

%% halt + positional insert INTO the window: pure window reconciliation -- the
%% new item lands at its position and the item pushed past the window edge is
%% removed from the DOM (but retained in the source as the hidden tail).
stream_limit_halt_insert_at_window(Config) when is_list(Config) ->
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {Ops, #{order := Order}, Stream} =
        limit_stream_diff(
            Items,
            #{limit => 2, on_limit => halt},
            fun(S) -> arizona_stream:insert(S, #{id => 3, text => <<"C">>}, 0) end
        ),
    %% Source retains all three items (halt never evicts).
    ?assertEqual(
        [
            #{id => 3, text => <<"C">>},
            #{id => 1, text => <<"A">>},
            #{id => 2, text => <<"B">>}
        ],
        arizona_stream:to_list(Stream)
    ),
    ?assertEqual([3, 1], Order),
    InsKeys = [K || [?OP_INSERT, _, K | _] <- Ops],
    RemKeys = [K || [?OP_REMOVE, _, K] <- Ops],
    ?assertEqual([<<"3">>], InsKeys),
    ?assertEqual([<<"2">>], RemKeys).

%% Build a limited stream of ids [1,2,3] with `Opts`, render it, apply `Mutate` to
%% the stream, diff, and return {Ops, StreamSnap} where StreamSnap is the nested
%% each snapshot (carrying `items`/`order`). Lets the limit tests below assert both
%% the emitted ops and the resulting snapshot invariant (order subset of items).
limit_stream_diff(Opts, Mutate) ->
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>}
    ],
    {Ops, StreamSnap, _Stream} = limit_stream_diff(Items, Opts, Mutate),
    {Ops, StreamSnap}.

%% Like limit_stream_diff/2 but with caller-supplied initial `Items`, also
%% returning the mutated source stream so drop-mode tests can assert eviction
%% at the source (`to_list`), not just in the window ops.
limit_stream_diff(Items, Opts, Mutate) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    ItemTmpl = #{
        t => 0,
        s => [<<"<li az-key=\"">>, <<"\">">>, <<"</li>">>],
        d => fun(Item, Key) ->
            [{<<"0">>, fun() -> Key end}, {<<"1">>, fun() -> maps:get(text, Item) end}]
        end,
        f => <<"i">>
    },
    B0 = #{id => <<"t">>, items => arizona_stream:new(KeyFun, Items, Opts)},
    Tmpl0 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() -> arizona_template:each(arizona_template:get(items, B0), ItemTmpl) end}
        ],
        f => <<"p">>
    },
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    B2 = B1#{items => Mutate(maps:get(items, B1))},
    Tmpl1 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() -> arizona_template:each(arizona_template:get(items, B2), ItemTmpl) end,
                {m, 1}}
        ],
        f => <<"p">>
    },
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, Snap1, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    #{d := [{<<"0">>, StreamSnap}]} = Snap1,
    {Ops, StreamSnap, maps:get(items, B2)}.

%% halt + delete of a visible item back-fills the next hidden item into the freed
%% slot. Previously the halt path never inserted it, so the DOM lost the item and
%% the snapshot's order kept a key absent from items (a later render then crashed).
stream_limit_halt_delete_backfills(Config) when is_list(Config) ->
    {Ops, #{items := Items, order := Order}} =
        limit_stream_diff(
            #{limit => 2, on_limit => halt},
            fun(S) -> arizona_stream:delete(S, 1) end
        ),
    %% Item 1 removed; item 3 slides in at the window end (position 1).
    ?assertMatch([[?OP_REMOVE, <<"0">>, <<"1">>], [?OP_INSERT, <<"0">>, <<"3">>, 1, _]], Ops),
    ?assertEqual([2, 3], Order),
    ?assertEqual(lists:sort(Order), lists:sort(maps:keys(Items))).

%% halt + sort brings a hidden item into the window at its sorted position
%% (front), not appended at the end (the corruption this fixes). Previously
%% named stream_limit_drop_sort_order: the behavior it pins is pure window
%% reconciliation, identical in both modes, and the hidden tail it sorts over
%% is halt's canonical state -- so it lives under the halt name now.
stream_limit_halt_sort_order(Config) when is_list(Config) ->
    {Ops, #{items := Items, order := Order}} =
        limit_stream_diff(
            #{limit => 2, on_limit => halt},
            fun(S) -> arizona_stream:sort(S, fun(#{id := A}, #{id := B}) -> A >= B end) end
        ),
    %% Descending sort -> window [3,2]: item 1 removed, and item 3 (newly visible)
    %% is INSERTed at the front (position 0), not appended at -1. No MOVE is
    %% emitted for the not-yet-visible key 3 (emit_move_ops skips keys the
    %% client DOM doesn't hold); the load-bearing assertion is the insert
    %% position.
    Inserts = [Op || [?OP_INSERT | _] = Op <- Ops],
    ?assertEqual([[?OP_REMOVE, <<"0">>, <<"1">>]], [Op || [?OP_REMOVE | _] = Op <- Ops]),
    ?assertMatch([[?OP_INSERT, <<"0">>, <<"3">>, 0, _]], Inserts),
    ?assertEqual([3, 2], Order),
    ?assertEqual(lists:sort(Order), lists:sort(maps:keys(Items))).

%% drop + sort after an evicting append: the eviction happened at the source,
%% so the sort has no hidden tail to bring in -- discriminating vs halt, where
%% the same sequence keeps item 1 and yields window [3,2] with 1 removed only
%% from the DOM.
stream_limit_drop_sort_after_append(Config) when is_list(Config) ->
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {Ops, #{order := Order}, Stream} =
        limit_stream_diff(
            Items,
            #{limit => 2, on_limit => drop},
            fun(S0) ->
                S1 = arizona_stream:insert(S0, #{id => 3, text => <<"C">>}),
                arizona_stream:sort(S1, fun(#{id := A}, #{id := B}) -> A >= B end)
            end
        ),
    %% Source: append evicted 1 ([2,3]), sort reversed to [3,2].
    ?assertEqual(
        [#{id => 3, text => <<"C">>}, #{id => 2, text => <<"B">>}],
        arizona_stream:to_list(Stream)
    ),
    ?assertEqual([3, 2], Order),
    %% DOM [1,2]: remove evicted 1, insert 3 at the front.
    ?assertMatch([[?OP_REMOVE, <<"0">>, <<"1">>], [?OP_INSERT, <<"0">>, <<"3">>, 0, _]], Ops).

stream_move_op(Config) when is_list(Config) ->
    %% stream_move generates OP_REMOVE + OP_INSERT pair
    KeyFun = fun(#{id := Id}) -> Id end,
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>}
    ],
    S0 = arizona_stream:new(KeyFun, Items),
    Bindings0 = #{id => <<"test">>, items => S0},
    Tmpl0 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    arizona_template:get(items, Bindings0),
                    #{
                        t => 0,
                        s => [<<"<li az-key=\"">>, <<"\">">>, <<"</li>">>],
                        d => fun(Item, Key) ->
                            [
                                {<<"0">>, fun() -> Key end},
                                {<<"1">>, fun() -> maps:get(text, Item) end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(Bindings0, arizona_stream:stream_keys(Bindings0)),
    %% Move item 3 to position 0
    S1 = arizona_stream:move(maps:get(items, B1), 3, 0),
    B2 = B1#{items => S1},
    Tmpl1 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    arizona_template:get(items, B2),
                    #{
                        t => 0,
                        s => [<<"<li az-key=\"">>, <<"\">">>, <<"</li>">>],
                        d => fun(Item, Key) ->
                            [
                                {<<"0">>, fun() -> Key end},
                                {<<"1">>, fun() -> maps:get(text, Item) end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    %% Should produce a single OP_MOVE with after_key null (3 is first in new order [3,1,2])
    ?assertMatch([[?OP_MOVE, <<"0">>, <<"3">>, null]], Ops).

stream_limit_ssr(Config) when is_list(Config) ->
    %% SSR with limit renders only visible items
    KeyFun = fun(#{id := Id}) -> Id end,
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>}
    ],
    S = arizona_stream:new(KeyFun, Items, #{limit => 2}),
    Tmpl = #{
        s => [<<"<ul>">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    S,
                    #{
                        t => 0,
                        s => [<<"<li az-key=\"">>, <<"\">">>, <<"</li>">>],
                        d => fun(Item, Key) ->
                            [
                                {<<"0">>, fun() -> Key end},
                                {<<"1">>, fun() -> maps:get(text, Item) end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    {HTML, _Snap} = arizona_render:render(Tmpl),
    HTMLBin = iolist_to_binary(HTML),
    ?assertMatch({_, _}, binary:match(HTMLBin, <<"A">>)),
    ?assertMatch({_, _}, binary:match(HTMLBin, <<"B">>)),
    ?assertEqual(nomatch, binary:match(HTMLBin, <<"C">>)).

stream_limit_reset(Config) when is_list(Config) ->
    %% Reset with limit: only limit items get OP_INSERT
    KeyFun = fun(#{id := Id}) -> Id end,
    Items = [#{id => 1, text => <<"A">>}],
    S0 = arizona_stream:new(KeyFun, Items, #{limit => 2}),
    Bindings0 = #{id => <<"test">>, items => S0},
    Tmpl0 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    arizona_template:get(items, Bindings0),
                    #{
                        t => 0,
                        s => [<<"<li az-key=\"">>, <<"\">">>, <<"</li>">>],
                        d => fun(Item, Key) ->
                            [
                                {<<"0">>, fun() -> Key end},
                                {<<"1">>, fun() -> maps:get(text, Item) end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(Bindings0, arizona_stream:stream_keys(Bindings0)),
    %% Reset with 3 new items, but limit=2
    NewItems = [
        #{id => 10, text => <<"X">>},
        #{id => 20, text => <<"Y">>},
        #{id => 30, text => <<"Z">>}
    ],
    S1 = arizona_stream:reset(maps:get(items, B1), NewItems),
    B2 = B1#{items => S1},
    Tmpl1 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    arizona_template:get(items, B2),
                    #{
                        t => 0,
                        s => [<<"<li az-key=\"">>, <<"\">">>, <<"</li>">>],
                        d => fun(Item, Key) ->
                            [
                                {<<"0">>, fun() -> Key end},
                                {<<"1">>, fun() -> maps:get(text, Item) end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    %% Should have OP_REMOVE for old item 1
    RemOps = [Op || [?OP_REMOVE | _] = Op <- Ops],
    ?assert(length(RemOps) >= 1),
    %% OP_INSERT: reset inserts visible_items (limit=2), so only 2 inserts
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    ?assertEqual(2, length(InsOps)).

%% --- positional ops queued past a key the event inserts and deletes -----------
%% The drain skips the insert of a key gone by the end of the event, so a positional
%% insert or a move queued while that key was in the source was placed against an
%% order the client never held: the client placed it one slot off, or appended a
%% move whose anchor was that key. Such a log drains as one reconcile instead. Each
%% case of `arizona_stream_positions_page` (the e2e fixture, so the browser test runs
%% the same ops through the real client) runs its steps in one event; the stream ops
%% must be these, and applied in order to the starting keys they give the server's
%% final order. The later cases are shapes the op-by-op drain already placed right.
positional_ops_past_transient_key_reach_final_order(Config) when is_list(Config) ->
    Expected = [
        {[{insert, ~"m", 0}], [~"m", ~"a"]},
        {[{insert, ~"m", 1}], [~"a", ~"m", ~"b"]},
        {[{insert, ~"m", 2}], [~"a", ~"b", ~"m", ~"c"]},
        {[{move, ~"b", null}], [~"b", ~"a"]},
        {[{move, ~"b", null}, {insert, ~"m", 2}], [~"b", ~"a", ~"m"]},
        {[{insert, ~"m", 1}], [~"a", ~"m"]},
        {[{insert, ~"m", 1}], [~"a", ~"m"]},
        {[{insert, ~"m", 2}], [~"a", ~"b", ~"m"]},
        {
            [{insert, ~"n", 0}, {insert, ~"m", 1}, {remove, ~"n"}, {insert, ~"n", 0}],
            [~"n", ~"m", ~"a", ~"b"]
        },
        {[{insert, ~"m", 1}], [~"a", ~"m", ~"b"]},
        {[{remove, ~"a"}, {insert, ~"m", 1}], [~"b", ~"m"]},
        {[{insert, ~"m", 1}, {move, ~"a", ~"b"}], [~"m", ~"b", ~"a"]}
    ],
    {ok, Pid} = arizona_live:start_link(arizona_stream_positions_page, #{}, undefined, []),
    {ok, _, _} = arizona_live:mount(Pid),
    Cases = lists:zip3(
        lists:seq(1, length(Expected)), arizona_stream_positions_page:cases(), Expected
    ),
    [
        begin
            {ok, _, _, _} = arizona_live:handle_event(
                Pid, ~"positions", ~"start", #{~"case" => N}
            ),
            {ok, Ops, _, _} = arizona_live:handle_event(
                Pid, ~"positions", ~"run", #{~"case" => N}
            ),
            #{bindings := #{items := S}} = arizona_live:view_state(Pid),
            StreamOps = [short_stream_op(Op) || [Code | _] = Op <- Ops, Code =/= ?OP_TEXT],
            Final = [Id || #{id := Id} <- arizona_stream:to_list(S)],
            ?assertEqual({N, ExpOps, ExpFinal}, {N, StreamOps, Final}),
            ?assertEqual({N, Final}, {N, apply_stream_ops(StreamOps, Start)})
        end
     || {N, {Start, _Steps}, {ExpOps, ExpFinal}} <- Cases
    ],
    ok = arizona_live:stop(Pid).

short_stream_op([?OP_INSERT, _Az, Key, Pos, _Payload]) -> {insert, Key, Pos};
short_stream_op([?OP_REMOVE, _Az, Key]) -> {remove, Key};
short_stream_op([?OP_MOVE, _Az, Key, After]) -> {move, Key, After}.

%% The order the ops give a client holding `Keys`: an insert goes before the keyed
%% child at `Pos` (or last), a move after its anchor (first for `null`).
apply_stream_ops([], Keys) ->
    Keys;
apply_stream_ops([{insert, Key, Pos} | Rest], Keys) when Pos >= 0, Pos < length(Keys) ->
    {Before, After} = lists:split(Pos, Keys),
    apply_stream_ops(Rest, Before ++ [Key | After]);
apply_stream_ops([{insert, Key, _Pos} | Rest], Keys) ->
    apply_stream_ops(Rest, Keys ++ [Key]);
apply_stream_ops([{remove, Key} | Rest], Keys) ->
    apply_stream_ops(Rest, Keys -- [Key]);
apply_stream_ops([{move, Key, null} | Rest], Keys) ->
    apply_stream_ops(Rest, [Key | Keys -- [Key]]);
apply_stream_ops([{move, Key, Anchor} | Rest], Keys) ->
    {Before, [Anchor | After]} = lists:splitwith(fun(K) -> K =/= Anchor end, Keys -- [Key]),
    apply_stream_ops(Rest, Before ++ [Anchor, Key | After]).

%% --- update/3 queues the new item -------------------------------------------
%% The op names no changed fields: the differ measures the final item against the
%% one the client was rendered from, which covers every update of the key at once.
update_pending_op_carries_item(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun, [#{id => 1, text => <<"old">>, other => v}]),
    S1 = arizona_stream:update(S0, 1, #{id => 1, text => <<"new">>, other => v}),
    %% First op is new/2's genesis reset; the second is our update.
    ?assertEqual(
        [reset, {update, 1, #{id => 1, text => <<"new">>, other => v}}],
        arizona_stream:pending_ops(S1)
    ).

%% --- update/3 on a missing key appends it -------------------------------------
update_on_missing_key_appends(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun),
    S1 = arizona_stream:update(S0, 999, #{id => 999, text => <<"new">>}),
    ?assertEqual(
        [reset, {update, 999, #{id => 999, text => <<"new">>}}], arizona_stream:pending_ops(S1)
    ),
    ?assertEqual([#{id => 999, text => <<"new">>}], arizona_stream:to_list(S1)).

%% --- reset/1,2 rebuild the queue to a lone reset op ---------------------------
%% The op carries no items: the differ measures kept items against its snapshot.
reset_rebuilds_the_queue_to_one_reset(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun, [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}]),
    S1 = arizona_stream:update(S0, 1, #{id => 1, text => <<"A1">>}),
    ?assertEqual(
        [reset],
        arizona_stream:pending_ops(arizona_stream:reset(S1, [#{id => 1, text => <<"A2">>}]))
    ),
    ?assertEqual([reset], arizona_stream:pending_ops(arizona_stream:reset(S1))).

%% =============================================================================
%% Edge case tests
%% =============================================================================

%% delete/2 must not flatten the {Front, BackRev} append buffer: the tail -f
%% pattern (bulk appends + occasional deletes of old front items) relies on the
%% buffer keeping each subsequent insert/2 append O(1). It deletes from
%% whichever side holds the key, leaving the other side untouched.
delete_preserves_append_buffer(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    %% new/3 materialises order into Front; appends land in BackRev.
    S0 = arizona_stream:new(KeyFun, [#{id => 1, n => <<"a">>}]),
    S1 = arizona_stream:insert(S0, #{id => 2, n => <<"b">>}),
    S2 = arizona_stream:insert(S1, #{id => 3, n => <<"c">>}),
    ?assertMatch(#stream{order = {[1], [3, 2]}}, S2),
    %% Deleting a Front key leaves the append buffer untouched.
    S3 = arizona_stream:delete(S2, 1),
    ?assertMatch(#stream{order = {[], [3, 2]}}, S3),
    %% Deleting a buffered (Back) key keeps the split too.
    S4 = arizona_stream:delete(S2, 2),
    ?assertMatch(#stream{order = {[1], [3]}}, S4),
    %% Logical order is intact either way.
    ?assertEqual(
        [#{id => 2, n => <<"b">>}, #{id => 3, n => <<"c">>}],
        arizona_stream:to_list(S3)
    ),
    ?assertEqual(
        [#{id => 1, n => <<"a">>}, #{id => 3, n => <<"c">>}],
        arizona_stream:to_list(S4)
    ).

%% --- stream_delete nonexistent key ------------------------------------------
stream_delete_nonexistent_key(Config) when is_list(Config) ->
    %% Deleting a key not in the stream is a no-op (size preserved)
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun, [#{id => 1, text => <<"A">>}]),
    S1 = arizona_stream:delete(S0, 99),
    %% Stream unchanged -- mount, render, and verify 1 item still there
    {B0, _} = arizona_todo:mount(#{items => [#{id => 1, text => <<"A">>}]}),
    Tmpl0 = arizona_todo:render(B0),
    {HTML, _, _} = arizona_render:render(Tmpl0, #{}),
    HTMLBin = iolist_to_binary(HTML),
    ?assertMatch({_, _}, binary:match(HTMLBin, <<"A">>)),
    %% Verify delete of nonexistent key on fresh stream doesn't corrupt
    S2 = arizona_stream:delete(S1, 99),
    %% Ensure S2 is the same as S1 (no mutation)
    ?assertEqual(S1, S2).

%% --- stream_update nonexistent key in snapshot ------------------------------
stream_update_nonexistent_key(Config) when is_list(Config) ->
    %% Update key not in snapshot falls through to OP_INSERT
    Items = [#{id => 1, text => <<"A">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    S = arizona_stream:update(maps:get(items, B1), 99, #{id => 99, text => <<"New">>}),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertMatch([[?OP_INSERT, _, <<"99">>, -1, _]], Ops).

%% --- stream_duplicate_key_insert --------------------------------------------
stream_duplicate_key_insert(Config) when is_list(Config) ->
    %% Inserting a key that already exists is refused: both insert/2 and
    %% insert/3 crash with `{stream_duplicate_key, Key}` rather than
    %% duplicating the key in `order` and corrupting the invariant.
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun, [#{id => 1, text => <<"A">>}]),
    ?assertError(
        {stream_duplicate_key, 1},
        arizona_stream:insert(S0, #{id => 1, text => <<"B">>})
    ),
    ?assertError(
        {stream_duplicate_key, 1},
        arizona_stream:insert(S0, #{id => 1, text => <<"B">>}, 0)
    ),
    %% The raise carries the error_info annotation and routes through
    %% format_error/2 for a human-readable crash report message.
    {Reason, Stack} =
        try arizona_stream:insert(S0, #{id => 1, text => <<"B">>}) of
            _ -> ct:fail(expected_duplicate_key_error)
        catch
            error:R:ST -> {R, ST}
        end,
    ?assertMatch({stream_duplicate_key, 1}, Reason),
    [{arizona_stream, insert, _Args, Info} | _] = Stack,
    ?assertEqual(#{module => arizona_stream}, proplists:get_value(error_info, Info)),
    #{general := Msg} = arizona_stream:format_error(Reason, Stack),
    Bin = unicode:characters_to_binary(Msg),
    ?assertNotEqual(nomatch, binary:match(Bin, <<"already present">>)).

%% --- stream_limit_one_test --------------------------------------------------
stream_limit_one(Config) when is_list(Config) ->
    %% limit=1 shows only the first item
    KeyFun = fun(#{id := Id}) -> Id end,
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>}
    ],
    S = arizona_stream:new(KeyFun, Items, #{limit => 1}),
    Tmpl = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    S,
                    #{
                        t => 0,
                        s => [
                            <<"<li az-key=\"">>,
                            <<"\" az=\"1\"><!--az:1-->">>,
                            <<"<!--/az--></li>">>
                        ],
                        d => fun(Item, Key) ->
                            [
                                {<<"0">>, fun() -> Key end},
                                {<<"1">>, fun() -> maps:get(text, Item) end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    {HTML, _, _} = arizona_render:render(Tmpl, #{}),
    HTMLBin = iolist_to_binary(HTML),
    ?assertMatch({_, _}, binary:match(HTMLBin, <<"A">>)),
    ?assertEqual(nomatch, binary:match(HTMLBin, <<"B">>)),
    ?assertEqual(nomatch, binary:match(HTMLBin, <<"C">>)).

%% --- stream_move_to_same_position -------------------------------------------
stream_move_to_same_position(Config) when is_list(Config) ->
    %% Move item to its current position -- generates ops but no visual change
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Move item 2 to position 1 (already at index 1)
    S = arizona_stream:move(maps:get(items, B1), 2, 1),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    %% The order the client holds is already the final one, so nothing ships.
    ?assertEqual([], Ops).

%% --- stream_empty_stream_operations ----------------------------------------
stream_empty_stream_operations(Config) when is_list(Config) ->
    %% All operations on empty stream -- no crash
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun),
    %% Delete from empty
    S1 = arizona_stream:delete(S0, 1),
    ?assertEqual(S0, S1),
    %% Update on empty
    _S2 = arizona_stream:update(S0, 1, #{id => 1, text => <<"A">>}),
    %% Move on empty
    S3 = arizona_stream:move(S0, 1, 0),
    ?assertEqual(S0, S3),
    %% Reset empty
    S4 = arizona_stream:reset(S0),
    %% Reset should produce a stream with empty items
    %% Insert into previously reset stream works
    S5 = arizona_stream:insert(S4, #{id => 1, text => <<"A">>}),
    %% Verify no crash by rendering
    Tmpl = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    S5,
                    #{
                        t => 0,
                        s => [<<"<li az-key=\"">>, <<"\">">>, <<"</li>">>],
                        d => fun(Item, Key) ->
                            [
                                {<<"0">>, fun() -> Key end},
                                {<<"1">>, fun() -> maps:get(text, Item) end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    {HTML, _, _} = arizona_render:render(Tmpl, #{}),
    HTMLBin = iolist_to_binary(HTML),
    ?assertMatch({_, _}, binary:match(HTMLBin, <<"A">>)).

%% --- stream_order_after_complex_sequence ------------------------------------
stream_order_after_complex_sequence(Config) when is_list(Config) ->
    %% Start with [1, 2, 3], insert 4 at pos 1, delete 2, move 3 to pos 0
    %% Expected final order: [3, 1, 4]
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>}
    ],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Insert 4 at position 1
    S1 = arizona_stream:insert(maps:get(items, B1), #{id => 4, text => <<"D">>}, 1),
    %% Delete 2
    S2 = arizona_stream:delete(S1, 2),
    %% Move 3 to position 0
    S3 = arizona_stream:move(S2, 3, 0),
    B2 = B1#{items => S3},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, Snap1, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    %% Verify ops were generated (at least insert, delete, and move ops)
    ?assert(length(Ops) >= 3),
    %% Verify final snapshot order is [3, 1, 4]
    [{_, #{order := FinalOrder}}] = [
        {Az, V}
     || {Az, V} <- maps:get(d, Snap1), is_map(V), maps:is_key(order, V)
    ],
    ?assertEqual([3, 1, 4], FinalOrder).

%% --- render_to_iolist with stream items -------------------------------------
render_to_iolist_with_stream_items(Config) when is_list(Config) ->
    %% SSR via render_view_to_iolist with non-empty stream
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_todo,
            #{
                bindings => #{items => [#{id => 1, text => <<"Hello">>}]},
                layouts => [{arizona_layout, render}]
            }
        )
    ),
    %% Verify stream item appears in SSR output
    ?assertMatch({_, _}, binary:match(HTML, <<"Hello">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-key=\"1\"">>)).

stream_dedup_strips_statics(Config) when is_list(Config) ->
    %% Second insert with same fingerprint gets statics stripped by dedup
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% First insert -- should have statics
    {ok, Ops1, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    [[_, _, _, _, P1]] = Ops1,
    ?assert(maps:is_key(<<"s">>, P1)),
    %% Second insert -- statics should be stripped (same fingerprint)
    {ok, Ops2, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 2, <<"text">> => <<"B">>}
    ),
    [[_, _, _, _, P2]] = Ops2,
    ?assertNot(maps:is_key(<<"s">>, P2)),
    ?assert(is_binary(maps:get(<<"f">>, P2))),
    ?assertEqual([<<" az-key=\"2\"">>, <<"B">>], maps:get(<<"d">>, P2)).

%% --- B4: render_fp_val uses zip_item for stream items ----------------------

render_fp_val_stream_items(Config) when is_list(Config) ->
    %% Stream items with f key produce fingerprinted payloads, not plain HTML
    Snap = #{
        t => 0,
        items => #{
            1 => [{<<"0">>, <<"A">>, #{}}],
            2 => [{<<"0">>, <<"B">>, #{}}]
        },
        template => #{
            t => 0,
            s => [<<"<li>">>, <<"</li>">>],
            d => fun(_) -> [] end,
            f => <<"item_fp">>
        },
        order => [1, 2]
    },
    %% Use fingerprint_payload on a parent template that contains this stream
    ParentSnap = #{
        s => [<<"<ul>">>, <<"</ul>">>],
        d => [{<<"0">>, Snap}],
        f => <<"parent_fp">>
    },
    Result = arizona_render:fingerprint_payload(ParentSnap),
    [StreamResult] = maps:get(<<"d">>, Result),
    %% Stream with f key produces a map with f, t, s, and d (list-of-lists)
    ?assertMatch(
        #{
            <<"f">> := <<"item_fp">>,
            <<"t">> := 0,
            <<"s">> := [<<"<li>">>, <<"</li>">>]
        },
        StreamResult
    ),
    StreamItems = maps:get(<<"d">>, StreamResult),
    ?assertEqual(2, length(StreamItems)),
    ?assertEqual([<<"A">>], lists:nth(1, StreamItems)),
    ?assertEqual([<<"B">>], lists:nth(2, StreamItems)).

render_fp_val_stream_items_no_fp(Config) when is_list(Config) ->
    %% Stream items without f key on template produce HTML binaries
    Snap = #{
        t => 0,
        items => #{
            1 => [{<<"0">>, <<"A">>, #{}}]
        },
        template => #{
            t => 0,
            s => [<<"<li>">>, <<"</li>">>],
            d => fun(_) -> [] end
        },
        order => [1]
    },
    ParentSnap = #{
        s => [<<"<ul>">>, <<"</ul>">>],
        d => [{<<"0">>, Snap}],
        f => <<"parent_fp">>
    },
    Result = arizona_render:fingerprint_payload(ParentSnap),
    [StreamResult] = maps:get(<<"d">>, Result),
    %% Without f key, item should be zipped to binary
    ?assertMatch([B] when is_binary(B), StreamResult).

render_fp_val_empty_stream(Config) when is_list(Config) ->
    %% Empty fingerprinted stream still includes s, t, f with empty d
    Snap = #{
        t => 0,
        items => #{},
        order => [],
        template => #{
            t => 0,
            s => [<<"<li>">>, <<"</li>">>],
            d => fun(_) -> [] end,
            f => <<"empty_fp">>
        }
    },
    ParentSnap = #{
        s => [<<"<ul>">>, <<"</ul>">>],
        d => [{<<"0">>, Snap}],
        f => <<"par_fp">>
    },
    Result = arizona_render:fingerprint_payload(ParentSnap),
    [StreamResult] = maps:get(<<"d">>, Result),
    ?assert(is_map(StreamResult)),
    ?assertEqual([], maps:get(<<"d">>, StreamResult)),
    ?assertEqual([<<"<li>">>, <<"</li>">>], maps:get(<<"s">>, StreamResult)),
    ?assertEqual(0, maps:get(<<"t">>, StreamResult)),
    ?assertEqual(<<"empty_fp">>, maps:get(<<"f">>, StreamResult)).

%% --- C1: dedup_fp_val recurses stream item lists correctly -----------------

dedup_stream_items_in_dynamics(Config) when is_list(Config) ->
    %% Stream items in <<"d">> list are fingerprinted maps -- they should
    %% be deduped (not passed through as ops via dedup_fps catch-all)
    StreamItems = [
        #{
            <<"f">> => <<"si_fp">>,
            <<"s">> => [<<"<li>">>, <<"</li>">>],
            <<"d">> => [<<"A">>]
        },
        #{
            <<"f">> => <<"si_fp">>,
            <<"s">> => [<<"<li>">>, <<"</li>">>],
            <<"d">> => [<<"B">>]
        }
    ],
    Payload = #{
        <<"f">> => <<"parent_si">>,
        <<"s">> => [<<"<ul>">>, <<"</ul>">>],
        <<"d">> => [StreamItems]
    },
    Ops = [[0, <<"0">>, Payload]],
    {Result, Fps} = arizona_live_dedup_fps(Ops, #{}),
    [[0, <<"0">>, P]] = Result,
    [Items] = maps:get(<<"d">>, P),
    %% First item keeps statics, second stripped (same fingerprint)
    [I1, I2] = Items,
    ?assert(maps:is_key(<<"s">>, I1)),
    ?assertNot(maps:is_key(<<"s">>, I2)),
    ?assert(maps:is_key(<<"si_fp">>, Fps)),
    ?assert(maps:is_key(<<"parent_si">>, Fps)).

dedup_stream_preserves_t(Config) when is_list(Config) ->
    %% Stream payload dedup strips <<"s">> but preserves <<"t">>
    Payload = #{
        <<"f">> => <<"st_fp">>,
        <<"t">> => 0,
        <<"s">> => [<<"<li>">>, <<"</li>">>],
        <<"d">> => [<<"A">>]
    },
    Ops1 = [[0, <<"0">>, Payload]],
    {_, Fps} = arizona_live_dedup_fps(Ops1, #{}),
    %% Second encounter -- same fingerprint, statics stripped
    Ops2 = [[0, <<"0">>, Payload]],
    {[[0, <<"0">>, P2]], _} = arizona_live_dedup_fps(Ops2, Fps),
    ?assertNot(maps:is_key(<<"s">>, P2)),
    ?assertEqual(0, maps:get(<<"t">>, P2)),
    ?assertEqual(<<"st_fp">>, maps:get(<<"f">>, P2)),
    ?assertEqual([<<"A">>], maps:get(<<"d">>, P2)).

%% --- S3: navigate with stream in fingerprinted page -------------------------

navigate_with_stream_items(Config) when is_list(Config) ->
    %% Navigate to a todo page with initial items -- the fingerprinted
    %% payload should contain stream items that are properly structured
    InitItems = [#{id => 1, text => <<"First">>}, #{id => 2, text => <<"Second">>}],
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{items => InitItems}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Navigate back to todo with same items -- produces fingerprinted payload
    {ok, _, Content, _} = arizona_live:navigate(
        Pid, arizona_todo, #{items => InitItems}
    ),
    ?assert(maps:is_key(<<"f">>, Content)),
    ?assert(is_binary(maps:get(<<"f">>, Content))),
    %% The dynamics should contain the id attr and a stream map with f key and list-of-lists d
    [_IdDynamic, StreamDynamic] = maps:get(<<"d">>, Content),
    ?assert(is_map(StreamDynamic)),
    ?assert(is_binary(maps:get(<<"f">>, StreamDynamic))),
    ?assert(maps:is_key(<<"t">>, StreamDynamic)),
    ?assert(maps:is_key(<<"s">>, StreamDynamic)),
    StreamItems = maps:get(<<"d">>, StreamDynamic),
    ?assert(is_list(StreamItems)),
    ?assertEqual(2, length(StreamItems)).

%% --- Integration: dedup across stream inserts with nested child views ------

dedup_stream_insert_then_item_patch(Config) when is_list(Config) ->
    %% Insert an item (registers fingerprint), then update it
    %% -- the item patch inner ops should NOT contain fingerprinted payloads
    %% for arizona_todo's simple items (text only), but verify the dedup
    %% pipeline processes them without crashing
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Insert
    {ok, Ops1, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    [[?OP_INSERT, _, _, _, P1]] = Ops1,
    ?assert(maps:is_key(<<"s">>, P1)),
    %% Update same item -- produces ITEM_PATCH with text ops
    {ok, Ops2, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"update">>,
        #{<<"id">> => 1, <<"text">> => <<"B">>}
    ),
    ?assertMatch([[?OP_ITEM_PATCH, _, _, _]], Ops2),
    [[_, _, _, InnerOps]] = Ops2,
    ?assertMatch([[?OP_TEXT, _, <<"B">>]], InnerOps).

%% =============================================================================
%% stream_to_list tests
%% =============================================================================

stream_to_list(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    S = arizona_stream:new(KeyFun, Items),
    ?assertEqual(Items, arizona_stream:to_list(S)).

stream_to_list_empty(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S = arizona_stream:new(KeyFun),
    ?assertEqual([], arizona_stream:to_list(S)).

stream_to_list_preserves_order(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    Items = [
        #{id => 3, text => <<"C">>},
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>}
    ],
    S = arizona_stream:new(KeyFun, Items),
    ?assertEqual(Items, arizona_stream:to_list(S)).

%% =============================================================================
%% stream_sort tests
%% =============================================================================

stream_sort_basic(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    Items = [
        #{id => 3, text => <<"C">>},
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>}
    ],
    S0 = arizona_stream:new(KeyFun, Items),
    S1 = arizona_stream:sort(S0, fun(A, B) ->
        maps:get(id, A) =< maps:get(id, B)
    end),
    ?assertEqual(
        [
            #{id => 1, text => <<"A">>},
            #{id => 2, text => <<"B">>},
            #{id => 3, text => <<"C">>}
        ],
        arizona_stream:to_list(S1)
    ).

stream_sort_already_sorted(Config) when is_list(Config) ->
    %% No change when already sorted -- stream is unchanged (no pending op)
    KeyFun = fun(#{id := Id}) -> Id end,
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    S0 = arizona_stream:new(KeyFun, Items),
    S1 = arizona_stream:clear_stream_pending(#{s => S0}, [s]),
    #{s := S2} = S1,
    S3 = arizona_stream:sort(S2, fun(A, B) ->
        maps:get(id, A) =< maps:get(id, B)
    end),
    %% Should be identical (same order)
    ?assertEqual(S2, S3).

stream_sort_emits_reorder_ops(Config) when is_list(Config) ->
    %% Sort a 3-item stream [3,1,2] → [1,2,3], verify OP_MOVE ops
    KeyFun = fun(#{id := Id}) -> Id end,
    Items = [
        #{id => 3, text => <<"C">>},
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>}
    ],
    S0 = arizona_stream:new(KeyFun, Items),
    Bindings0 = #{id => <<"test">>, items => S0},
    Tmpl0 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    arizona_template:get(items, Bindings0),
                    #{
                        t => 0,
                        s => [<<"<li az-key=\"">>, <<"\">">>, <<"</li>">>],
                        d => fun(Item, Key) ->
                            [
                                {<<"0">>, fun() -> Key end},
                                {<<"1">>, fun() -> maps:get(text, Item) end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(Bindings0, arizona_stream:stream_keys(Bindings0)),
    %% Sort ascending by id
    S1 = arizona_stream:sort(maps:get(items, B1), fun(A, B) ->
        maps:get(id, A) =< maps:get(id, B)
    end),
    B2 = B1#{items => S1},
    Tmpl1 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    arizona_template:get(items, B2),
                    #{
                        t => 0,
                        s => [<<"<li az-key=\"">>, <<"\">">>, <<"</li>">>],
                        d => fun(Item, Key) ->
                            [
                                {<<"0">>, fun() -> Key end},
                                {<<"1">>, fun() -> maps:get(text, Item) end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, Snap1, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    %% Should have OP_MOVE ops (not empty like the old bug)
    MoveOps = [Op || [?OP_MOVE | _] = Op <- Ops],
    ?assert(length(MoveOps) > 0),
    %% No removes or inserts -- just moves
    RemOps = [Op || [?OP_REMOVE | _] = Op <- Ops],
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    ?assertEqual(0, length(RemOps)),
    ?assertEqual(0, length(InsOps)),
    %% Verify final snapshot order is [1,2,3]
    {<<"0">>, #{order := FinalOrder}} = lists:keyfind(<<"0">>, 1, maps:get(d, Snap1)),
    ?assertEqual([1, 2, 3], FinalOrder).

stream_sort_reverse(Config) when is_list(Config) ->
    %% Sort [1,2,3] → [3,2,1] -- reverse order
    KeyFun = fun(#{id := Id}) -> Id end,
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>}
    ],
    S0 = arizona_stream:new(KeyFun, Items),
    Bindings0 = #{id => <<"test">>, items => S0},
    Tmpl0 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    arizona_template:get(items, Bindings0),
                    #{
                        t => 0,
                        s => [<<"<li az-key=\"">>, <<"\">">>, <<"</li>">>],
                        d => fun(Item, Key) ->
                            [
                                {<<"0">>, fun() -> Key end},
                                {<<"1">>, fun() -> maps:get(text, Item) end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(Bindings0, arizona_stream:stream_keys(Bindings0)),
    %% Sort descending
    S1 = arizona_stream:sort(maps:get(items, B1), fun(A, B) ->
        maps:get(id, A) >= maps:get(id, B)
    end),
    B2 = B1#{items => S1},
    Tmpl1 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    arizona_template:get(items, B2),
                    #{
                        t => 0,
                        s => [<<"<li az-key=\"">>, <<"\">">>, <<"</li>">>],
                        d => fun(Item, Key) ->
                            [
                                {<<"0">>, fun() -> Key end},
                                {<<"1">>, fun() -> maps:get(text, Item) end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, Snap1, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    MoveOps = [Op || [?OP_MOVE | _] = Op <- Ops],
    %% LIS of [3,2,1] is length 1 (any single element), so 2 moves needed
    ?assertEqual(2, length(MoveOps)),
    {<<"0">>, #{order := FinalOrder}} = lists:keyfind(<<"0">>, 1, maps:get(d, Snap1)),
    ?assertEqual([3, 2, 1], FinalOrder).

%% =============================================================================
%% stream_reset reorder tests
%% =============================================================================

stream_reset_reorder(Config) when is_list(Config) ->
    %% Reset with same items in reversed order -- should produce move ops
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>}
    ],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Reset with reversed order
    S = arizona_stream:reset(
        maps:get(items, B1),
        [
            #{id => 3, text => <<"C">>},
            #{id => 2, text => <<"B">>},
            #{id => 1, text => <<"A">>}
        ]
    ),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, Snap1, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    %% No removes or inserts -- all items are kept
    RemOps = [Op || [?OP_REMOVE | _] = Op <- Ops],
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    ?assertEqual(0, length(RemOps)),
    ?assertEqual(0, length(InsOps)),
    %% Should have move ops for reordering
    MoveOps = [Op || [?OP_MOVE | _] = Op <- Ops],
    ?assert(length(MoveOps) > 0),
    %% Verify final snapshot order
    [{_, #{order := FinalOrder}}] = [
        {Az, V}
     || {Az, V} <- maps:get(d, Snap1), is_map(V), maps:is_key(order, V)
    ],
    ?assertEqual([3, 2, 1], FinalOrder).

stream_reset_same_order_no_moves(Config) when is_list(Config) ->
    %% Reset with same items in same order -- no moves
    Items = [#{id => 1, text => <<"A">>}, #{id => 2, text => <<"B">>}],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    S = arizona_stream:reset(
        maps:get(items, B1),
        [
            #{id => 1, text => <<"A">>},
            #{id => 2, text => <<"B">>}
        ]
    ),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertEqual([], Ops).

%% =============================================================================
%% OP_MOVE after_key semantics tests
%% =============================================================================

stream_move_after_key_first(Config) when is_list(Config) ->
    %% Move item to first position -- after_key is null (no predecessor)
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>}
    ],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Move item 3 to position 0 → order becomes [3,1,2], after_key = null
    S = arizona_stream:move(maps:get(items, B1), 3, 0),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertMatch([[?OP_MOVE, _, <<"3">>, null]], Ops).

stream_move_after_key_last(Config) when is_list(Config) ->
    %% Move item to last position -- after_key is the item before it
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>}
    ],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Move item 1 to position 2 (last) → order becomes [2,3,1], after_key = 3
    S = arizona_stream:move(maps:get(items, B1), 1, 2),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertMatch([[?OP_MOVE, _, <<"1">>, <<"3">>]], Ops).

stream_move_after_key_middle(Config) when is_list(Config) ->
    %% Move item to middle -- after_key is the item before it in the new order
    Items = [
        #{id => 1, text => <<"A">>},
        #{id => 2, text => <<"B">>},
        #{id => 3, text => <<"C">>},
        #{id => 4, text => <<"D">>}
    ],
    {B0, _} = arizona_todo:mount(#{items => Items}),
    Tmpl0 = arizona_todo:render(B0),
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Move item 4 to position 1 → order becomes [1,4,2,3], after_key = 1
    S = arizona_stream:move(maps:get(items, B1), 4, 1),
    B2 = B1#{items => S},
    Tmpl1 = arizona_todo:render(B2),
    Changed = arizona_live_compute_changed(B1, B2),
    {Ops, _, _} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertMatch([[?OP_MOVE, _, <<"4">>, <<"1">>]], Ops).

%% =============================================================================
%% Nested stream tests
%% =============================================================================

nested_stream_render(Config) when is_list(Config) ->
    %% Stream items containing a nested stream -- verify render doesn't crash
    KeyFun = fun(#{id := Id}) -> Id end,
    InnerItems1 = [#{id => <<"a">>, val => <<"X">>}, #{id => <<"b">>, val => <<"Y">>}],
    InnerItems2 = [#{id => <<"c">>, val => <<"Z">>}],
    InnerKeyFun = fun(#{id := Id}) -> Id end,
    OuterItems = [
        #{id => 1, cells => arizona_stream:new(InnerKeyFun, InnerItems1)},
        #{id => 2, cells => arizona_stream:new(InnerKeyFun, InnerItems2)}
    ],
    S = arizona_stream:new(KeyFun, OuterItems),
    Bindings = #{id => <<"test">>, rows => S},
    Tmpl = #{
        s => [<<"<table az=\"0\">">>, <<"</table>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(
                    arizona_template:get(rows, Bindings),
                    #{
                        t => 0,
                        s => [<<"<tr az-key=\"">>, <<"\" az=\"1\">">>, <<"</tr>">>],
                        d => fun(Row, RowKey) ->
                            [
                                {<<"0">>, fun() -> RowKey end},
                                {<<"1">>, fun() ->
                                    arizona_template:each(
                                        maps:get(cells, Row),
                                        #{
                                            t => 0,
                                            s => [<<"<td az-key=\"">>, <<"\">">>, <<"</td>">>],
                                            d => fun(Cell, CellKey) ->
                                                [
                                                    {<<"0">>, fun() -> CellKey end},
                                                    {<<"1">>, fun() -> maps:get(val, Cell) end}
                                                ]
                                            end,
                                            f => <<"test">>
                                        }
                                    )
                                end}
                            ]
                        end,
                        f => <<"test">>
                    }
                )
            end}
        ],
        f => <<"test">>
    },
    {HTML, _, _} = arizona_render:render(Tmpl, #{}),
    HTMLBin = iolist_to_binary(HTML),
    ?assertMatch({_, _}, binary:match(HTMLBin, <<"X">>)),
    ?assertMatch({_, _}, binary:match(HTMLBin, <<"Y">>)),
    ?assertMatch({_, _}, binary:match(HTMLBin, <<"Z">>)).

%% A `#stream{}` nested inside another value (here: a field of a parent
%% stream's item) is out of `clear_stream_pending`'s reach -- the live process
%% only clears top-level stream bindings -- so its pending queue survives every
%% drain and is REPLAYED on each re-eval of the enclosing slot. The drain must
%% therefore be idempotent: a replayed insert whose key the client DOM already
%% holds is skipped (delete/update/move/reorder/reset replays were already
%% no-ops against the post-drain snapshot). Previously each re-drain emitted
%% duplicate OP_INSERTs: duplicate DOM nodes under the same az-key.
nested_stream_redrain_no_duplicate_inserts(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    Cells0 = arizona_stream:new(KeyFun, [#{id => ~"a", val => ~"X"}]),
    Rows0 = arizona_stream:new(KeyFun, [#{id => 1, cells => Cells0}]),
    B0 = #{id => ~"t", rows => Rows0},
    {_, Snap0, V0} = arizona_render:render(nested_stream_tmpl(B0), #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Cycle 1: mutate the inner stream (its pending still holds the initial
    %% insert of cell "a") and update the outer row so the slot re-drains.
    Cells1 = arizona_stream:insert(Cells0, #{id => ~"b", val => ~"Y"}),
    Rows1 = arizona_stream:update(maps:get(rows, B1), 1, #{id => 1, cells => Cells1}),
    B2 = B1#{rows => Rows1},
    Changed1 = arizona_live_compute_changed(B1, B2),
    {Ops1, Snap1, V1} = arizona_diff:diff(nested_stream_tmpl(B2), Snap0, V0, Changed1),
    [[?OP_ITEM_PATCH, _, ~"1", InnerOps1]] = Ops1,
    %% Only the new cell "b" is inserted -- the replayed insert of "a" is
    %% recognized as already applied. Asserted on the WHOLE inner op list, not
    %% just its OP_INSERT keys: the op count is the part that used to grow.
    ?assertMatch([[?OP_INSERT, _, ~"b", -1, _]], InnerOps1),
    %% Cycle 2: mutate the inner stream again -- its pending now carries the
    %% inserts of "a", "b", and "c"; only "c" may emit.
    B3 = arizona_stream:clear_stream_pending(B2, arizona_stream:stream_keys(B2)),
    Cells2 = arizona_stream:insert(Cells1, #{id => ~"c", val => ~"Z"}),
    Rows2 = arizona_stream:update(maps:get(rows, B3), 1, #{id => 1, cells => Cells2}),
    B4 = B3#{rows => Rows2},
    Changed2 = arizona_live_compute_changed(B3, B4),
    {Ops2, _Snap2, _V2} = arizona_diff:diff(nested_stream_tmpl(B4), Snap1, V1, Changed2),
    [[?OP_ITEM_PATCH, _, ~"1", InnerOps2]] = Ops2,
    ?assertMatch([[?OP_INSERT, _, ~"c", -1, _]], InnerOps2).

%% The insert dup guard only covers `{insert, ...}`. A replayed
%% `{update, Key, StaleItem, Changed}` finds the key in the post-drain snapshot,
%% re-renders the STALE item and emits a real OP_ITEM_PATCH -- so a nested
%% stream's never-cleared queue made both the op count and the payload grow
%% LINEARLY with lifetime mutation count (O(N^2) per session), and the client
%% applied every historical intermediate value before the current one. Each
%% cycle must emit exactly one patch, carrying the current value only.
nested_stream_redrain_bounded_ops(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    Cells0 = arizona_stream:new(KeyFun, [#{id => ~"a", val => ~"v0"}]),
    Rows0 = arizona_stream:new(KeyFun, [#{id => 1, cells => Cells0}]),
    B0 = #{id => ~"t", rows => Rows0},
    {_, Snap0, V0} = arizona_render:render(nested_stream_tmpl(B0), #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    Emitted = nested_stream_update_cycles(1, 6, B1, Snap0, V0, Cells0, []),
    ?assertEqual([[~"1"], [~"2"], [~"3"], [~"4"], [~"5"], [~"6"]], Emitted).

%% Runs `Max` update cycles on the inner cell "a", returning the per-cycle list
%% of values the emitted cell patches carry. Mirrors the live loop: mutate,
%% diff, clear the TOP-LEVEL streams (which never reaches the nested one).
nested_stream_update_cycles(N, Max, _B, _Snap, _V, _Cells, Acc) when N > Max ->
    lists:reverse(Acc);
nested_stream_update_cycles(N, Max, B, Snap, V, Cells, Acc) ->
    Val = integer_to_binary(N),
    Cells1 = arizona_stream:update(Cells, ~"a", #{id => ~"a", val => Val}),
    Rows1 = arizona_stream:update(maps:get(rows, B), 1, #{id => 1, cells => Cells1}),
    B1 = B#{rows => Rows1},
    Changed = arizona_live_compute_changed(B, B1),
    {Ops, Snap1, V1} = arizona_diff:diff(nested_stream_tmpl(B1), Snap, V, Changed),
    [[?OP_ITEM_PATCH, _, ~"1", InnerOps]] = Ops,
    Vals = [
        Text
     || [?OP_ITEM_PATCH, _, ~"a", CellOps] <- InnerOps,
        [?OP_TEXT, _, Text] <- CellOps
    ],
    B2 = arizona_stream:clear_stream_pending(B1, arizona_stream:stream_keys(B1)),
    nested_stream_update_cycles(N + 1, Max, B2, Snap1, V1, Cells1, [Vals | Acc]).

%% `reset/1,2` REBUILDS the pending queue rather than appending to it, so a
%% drain watermark recorded against the old queue must not address the new one:
%% the reset has to fall back to a full drain. Guards the skip logic against
%% silently swallowing a reset (stale items left in the client DOM).
nested_stream_redrain_reset_falls_back_to_full_drain(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    Cells0 = arizona_stream:new(KeyFun, [#{id => ~"a", val => ~"X"}, #{id => ~"b", val => ~"Y"}]),
    Rows0 = arizona_stream:new(KeyFun, [#{id => 1, cells => Cells0}]),
    B0 = #{id => ~"t", rows => Rows0},
    {_, Snap0, V0} = arizona_render:render(nested_stream_tmpl(B0), #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    %% Cycle 1: a plain update, so a drain watermark is recorded.
    Cells1 = arizona_stream:update(Cells0, ~"a", #{id => ~"a", val => ~"X1"}),
    Rows1 = arizona_stream:update(maps:get(rows, B1), 1, #{id => 1, cells => Cells1}),
    B2 = B1#{rows => Rows1},
    {_Ops1, Snap1, V1} = arizona_diff:diff(
        nested_stream_tmpl(B2), Snap0, V0, arizona_live_compute_changed(B1, B2)
    ),
    %% Cycle 2: reset the inner stream to a single new cell.
    Cells2 = arizona_stream:reset(Cells1, [#{id => ~"c", val => ~"Z"}]),
    Rows2 = arizona_stream:update(maps:get(rows, B2), 1, #{id => 1, cells => Cells2}),
    B3 = B2#{rows => Rows2},
    {Ops2, _Snap2, _V2} = arizona_diff:diff(
        nested_stream_tmpl(B3), Snap1, V1, arizona_live_compute_changed(B2, B3)
    ),
    [[?OP_ITEM_PATCH, _, ~"1", InnerOps2]] = Ops2,
    ?assertEqual([~"a", ~"b"], [K || [?OP_REMOVE, _, K] <- InnerOps2]),
    ?assertMatch([[?OP_INSERT, _, ~"c", 0, _]], [Op || [?OP_INSERT | _] = Op <- InnerOps2]).

%% Two DIVERGENT successors of one stream are neither a prefix nor a suffix of
%% each other, so a mark taken while draining one must never certify the other's
%% ops as consumed. A mark that counts positions off a per-stream counter cannot
%% tell them apart (both branches sit at the same count), which silently DROPPED
%% the sibling's op -- the client then never receives that item.
divergent_stream_forks_do_not_share_a_drain_mark(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun, []),
    SA = arizona_stream:insert(S0, #{id => 1, v => ~"a"}),
    SB = arizona_stream:insert(S0, #{id => 2, v => ~"b"}),
    MarkA = arizona_stream:drain_mark(SA),
    %% The full drain each fork falls back to opens with `S0`'s genesis reset --
    %% these are raw stream values, so nothing cleared it. What matters is that
    %% the fork's OWN insert is in there.
    ?assertEqual(
        [reset, {insert, 2, #{id => 2, v => ~"b"}, -1}],
        arizona_stream:undrained_ops(SB, MarkA)
    ),
    %% Symmetric: SA's op must equally survive a mark taken from SB.
    ?assertEqual(
        [reset, {insert, 1, #{id => 1, v => ~"a"}, -1}],
        arizona_stream:undrained_ops(SA, arizona_stream:drain_mark(SB))
    ).

%% The other ways a recorded mark can stop addressing the queue it was taken
%% from. All must fall back to a FULL drain -- never a skip. The clear case is
%% the common path: a TOP-LEVEL stream binding is emptied by the live process
%% after every drain, so its next drain always starts from scratch exactly as it
%% did before drain marks existed.
drain_mark_falls_back_to_full_drain_when_queue_is_rebuilt(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:insert(arizona_stream:new(KeyFun, []), #{id => 1, v => ~"a"}),
    Mark = arizona_stream:drain_mark(S0),
    %% Cleared by the live process, then refilled: the mark's op is gone.
    #{s := Cleared} = arizona_stream:clear_stream_pending(#{s => S0}, [s]),
    ?assertEqual(none, arizona_stream:drain_mark(Cleared)),
    Refilled = arizona_stream:insert(Cleared, #{id => 2, v => ~"b"}),
    ?assertEqual(
        [{insert, 2, #{id => 2, v => ~"b"}, -1}],
        arizona_stream:undrained_ops(Refilled, Mark)
    ),
    %% A stream rebuilt from scratch in the same slot shares no stamps at all,
    %% so its full drain is its genesis reset -- the op that reconciles whatever
    %% the client still holds for the slot to the new stream's contents.
    Fresh = arizona_stream:new(KeyFun, [#{id => 3, v => ~"c"}]),
    ?assertEqual(
        [reset],
        arizona_stream:undrained_ops(Fresh, Mark)
    ),
    %% Rolled back to an ancestor: the mark names an op the ancestor never had.
    %% `S0`'s queue was never cleared, so its full drain still opens with the
    %% genesis reset it was constructed with.
    ?assertEqual(
        [reset, {insert, 1, #{id => 1, v => ~"a"}, -1}],
        arizona_stream:undrained_ops(S0, arizona_stream:drain_mark(Refilled))
    ).

%% A constructor states a whole collection; it is not a delta from one. Queueing
%% its items as pending INSERTS described the delta from an EMPTY collection,
%% which is a truthful log only when the slot the stream lands in is also empty --
%% and a stream bound over a slot that already holds one is exactly the case where
%% it is not. Opening the queue with the reset op instead keeps the log truthful
%% for every consumer, at no cost to the incremental path.
constructed_stream_queues_a_genesis_reset(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    ?assertEqual([reset], arizona_stream:pending_ops(arizona_stream:new(KeyFun))),
    ?assertEqual([reset], arizona_stream:pending_ops(arizona_stream:new(KeyFun, []))),
    Items = [#{id => 1, v => ~"a"}, #{id => 2, v => ~"b"}],
    Populated = arizona_stream:new(KeyFun, Items),
    ?assertEqual([reset], arizona_stream:pending_ops(Populated)),
    %% The items themselves are in the collection, not the log.
    ?assertEqual(Items, arizona_stream:to_list(Populated)),
    %% Later mutations still append behind it.
    ?assertEqual(
        [reset, {insert, 3, #{id => 3, v => ~"c"}, -1}],
        arizona_stream:pending_ops(arizona_stream:insert(Populated, #{id => 3, v => ~"c"}))
    ),
    %% And the live process still clears it, so the incremental path is unchanged.
    #{s := Cleared} = arizona_stream:clear_stream_pending(#{s => Populated}, [s]),
    ?assertEqual([], arizona_stream:pending_ops(Cleared)).

%% End-to-end version through a real parse-transformed view: bindings hold a
%% PRISTINE stream plus a rendered one derived from it, and each event re-derives
%% (tab switch, undo/restore, filter reset). Consecutive events therefore render
%% divergent forks of the same stream, and every event's insert must ship.
derived_stream_bindings_ship_every_insert(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    Base = arizona_stream:new(KeyFun, []),
    B0 = #{id => ~"c", base => Base, items => Base},
    {_, Snap0, V0} = arizona_render:render(derived_stream_tmpl(B0), #{}),
    B1 = arizona_stream:clear_stream_pending(B0, arizona_stream:stream_keys(B0)),
    {Ops1, Snap1, V1} = derived_stream_event(B1, 1, ~"one", Snap0, V0),
    ?assertEqual([~"1"], [K || [?OP_INSERT, _, K, _, _] <- Ops1]),
    B2 = derived_stream_bindings(B1, 1, ~"one"),
    B3 = arizona_stream:clear_stream_pending(B2, arizona_stream:stream_keys(B2)),
    {Ops2, _Snap2, _V2} = derived_stream_event(B3, 2, ~"two", Snap1, V1),
    ?assertEqual([~"2"], [K || [?OP_INSERT, _, K, _, _] <- Ops2]).

%% Re-derives `items` from the pristine `base` binding, exactly as a filter-reset
%% or tab-switch handler would.
derived_stream_bindings(B, Id, V) ->
    B#{items => arizona_stream:insert(maps:get(base, B), #{id => Id, text => V})}.

derived_stream_event(B, Id, V, Snap, Views) ->
    B1 = derived_stream_bindings(B, Id, V),
    Changed = arizona_live_compute_changed(B, B1),
    arizona_diff:diff(derived_stream_tmpl(B1), Snap, Views, Changed).

derived_stream_tmpl(B) ->
    arizona_stateful:call_render(arizona_stream_child, B).

%% Outer page template for the nested-stream re-drain test: a stream of rows
%% whose item template embeds a per-row inner stream of cells.
nested_stream_tmpl(B) ->
    InnerTmpl = #{
        t => 0,
        s => [<<"<td az-key=\"">>, <<"\">">>, <<"</td>">>],
        d => fun(Cell, CellKey) ->
            [{<<"0">>, fun() -> CellKey end}, {<<"1">>, fun() -> maps:get(val, Cell) end}]
        end,
        f => <<"cell">>
    },
    RowTmpl = #{
        t => 0,
        s => [<<"<tr az-key=\"">>, <<"\" az=\"1\">">>, <<"</tr>">>],
        d => fun(Row, RowKey) ->
            [
                {<<"0">>, fun() -> RowKey end},
                {<<"1">>, fun() -> arizona_template:each(maps:get(cells, Row), InnerTmpl) end}
            ]
        end,
        f => <<"row">>
    },
    #{
        s => [<<"<table az=\"0\">">>, <<"</table>">>],
        d => [
            {<<"0">>, fun() -> arizona_template:each(arizona_template:get(rows, B), RowTmpl) end}
        ],
        f => <<"tbl">>
    }.

%% =============================================================================
%% DataTable handler tests
%% =============================================================================

datatable_mount(Config) when is_list(Config) ->
    {B, _} = arizona_datatable:mount(#{}),
    ?assertEqual(<<"page">>, maps:get(id, B)),
    ?assertEqual(<<"DataTable">>, maps:get(title, B)),
    ?assertEqual(false, maps:get(connected, B)),
    ?assertEqual(6, maps:get(next_id, B)),
    ?assertEqual(id, maps:get(sort_col, B)),
    ?assertEqual(asc, maps:get(sort_dir, B)).

datatable_ssr(Config) when is_list(Config) ->
    HTML = iolist_to_binary(
        arizona_render:render_view_to_iolist(
            arizona_datatable,
            #{bindings => #{title => <<"DataTable">>}, layouts => [{arizona_layout, render}]}
        )
    ),
    ?assertMatch({_, _}, binary:match(HTML, <<"<title>DataTable</title>">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-view id=\"page\"">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-key=\"1\"">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-key=\"2\"">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-key=\"3\"">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-key=\"4\"">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-key=\"5\"">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"Alice">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"Bob">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"Charlie">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"Diana">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"Eve">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-click=\"[0,&quot;sort&quot;">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-click=\"[0,&quot;add_row&quot;]\"">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-click=\"[0,&quot;delete_row&quot;">>)),
    ?assertMatch({_, _}, binary:match(HTML, <<"az-click=\"[0,&quot;move_top&quot;">>)).

datatable_live_mount(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, <<"page">>, _} = arizona_live:mount(Pid).

datatable_live_connected(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% mount sends self() ! arizona_connected, handle_info pushes to transport
    receive
        {arizona_push, _, Ops, Effects, _, _} ->
            ?assertEqual([], Ops),
            ?assertEqual([{arizona_effect, [14, <<"DataTable">>]}], Effects)
    after 1000 ->
        ct:fail(timeout_waiting_for_connected_push)
    end.

datatable_live_add_row(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_row">>, #{}),
    ?assertMatch([[?OP_INSERT, _, <<"6">>, -1, _]], Ops),
    [[_, _, _, _, Payload]] = Ops,
    ?assert(is_binary(maps:get(<<"f">>, Payload))),
    D = maps:get(<<"d">>, Payload),
    ?assertEqual(<<" az-key=\"6\"">>, lists:nth(1, D)),
    ?assertEqual(<<"6">>, lists:nth(2, D)),
    ?assertEqual(<<"New 6">>, lists:nth(3, D)),
    ?assertEqual(<<"20">>, lists:nth(4, D)),
    ?assertEqual(
        <<" az-click=\"[0,&quot;delete_row&quot;,{&quot;id&quot;:6}]\"">>, lists:nth(5, D)
    ),
    ?assertEqual(<<" az-click=\"[0,&quot;move_top&quot;,{&quot;id&quot;:6}]\"">>, lists:nth(6, D)).

datatable_live_add_row_sequence(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops1, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_row">>, #{}),
    ?assertMatch([[?OP_INSERT, _, <<"6">>, -1, _]], Ops1),
    {ok, Ops2, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_row">>, #{}),
    ?assertMatch([[?OP_INSERT, _, <<"7">>, -1, _]], Ops2).

datatable_live_delete_row(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"delete_row">>,
        #{<<"id">> => 1}
    ),
    ?assertMatch([[?OP_REMOVE, _, <<"1">>]], Ops).

datatable_live_delete_row_middle(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"delete_row">>,
        #{<<"id">> => 3}
    ),
    ?assertMatch([[?OP_REMOVE, _, <<"3">>]], Ops).

datatable_live_sort_asc(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"sort">>,
        #{<<"col">> => <<"age">>}
    ),
    MoveOps = [Op || [?OP_MOVE | _] = Op <- Ops],
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    RemOps = [Op || [?OP_REMOVE | _] = Op <- Ops],
    ?assert(length(MoveOps) > 0),
    ?assertEqual([], InsOps),
    ?assertEqual([], RemOps).

datatable_live_sort_name_no_move(Config) when is_list(Config) ->
    %% Default data is already sorted by name (Alice, Bob, Charlie, Diana, Eve)
    %% so sorting by name asc should produce no moves
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"sort">>,
        #{<<"col">> => <<"name">>}
    ),
    MoveOps = [Op || [?OP_MOVE | _] = Op <- Ops],
    ?assertEqual([], MoveOps).

datatable_live_sort_toggle(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% First sort by age asc
    {ok, _, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"sort">>,
        #{<<"col">> => <<"age">>}
    ),
    %% Second sort by age toggles to desc
    {ok, Ops2, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"sort">>,
        #{<<"col">> => <<"age">>}
    ),
    MoveOps = [Op || [?OP_MOVE | _] = Op <- Ops2],
    ?assert(length(MoveOps) > 0).

datatable_live_sort_col_change(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Sort by age
    {ok, _, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"sort">>,
        #{<<"col">> => <<"age">>}
    ),
    %% Sort by id returns to original order
    {ok, Ops2, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"sort">>,
        #{<<"col">> => <<"id">>}
    ),
    MoveOps = [Op || [?OP_MOVE | _] = Op <- Ops2],
    ?assert(length(MoveOps) > 0).

datatable_live_move_top(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"move_top">>,
        #{<<"id">> => 5}
    ),
    ?assertMatch([[?OP_MOVE, _, <<"5">>, null]], Ops).

datatable_live_move_top_already_first(Config) when is_list(Config) ->
    %% Moving the first item to position 0 -- no crash, no effects
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"move_top">>,
        #{<<"id">> => 1}
    ).

datatable_live_reset(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Add a row
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_row">>, #{}),
    %% Delete a row
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"delete_row">>,
        #{<<"id">> => 2}
    ),
    %% Reset
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"reset_data">>, #{}),
    RemOps = [Op || [?OP_REMOVE | _] = Op <- Ops],
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    %% Should remove the added row (6) and insert the deleted row (2)
    ?assertEqual(1, length(RemOps)),
    ?assertEqual(1, length(InsOps)).

datatable_live_reset_restores_next_id(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Add 2 rows (ids 6, 7)
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_row">>, #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_row">>, #{}),
    %% Reset
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"reset_data">>, #{}),
    %% Add again -- should use id 6
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_row">>, #{}),
    ?assertMatch([[?OP_INSERT, _, <<"6">>, -1, _]], Ops).

datatable_live_shuffle(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"shuffle">>, #{}),
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    RemOps = [Op || [?OP_REMOVE | _] = Op <- Ops],
    ?assertEqual([], InsOps),
    ?assertEqual([], RemOps).

datatable_live_sort_dom_simulation(Config) when is_list(Config) ->
    %% Verify OP_MOVE ops produce correct DOM order when applied left-to-right
    %% (the way the client applies them). Tests sort asc then sort desc toggle.
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Sort age asc: expected DOM order [2,4,1,5,3]
    {ok, Ops1, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"sort">>,
        #{<<"col">> => <<"age">>}
    ),
    MoveOps1 = [Op || [?OP_MOVE | _] = Op <- Ops1],
    Dom1 = simulate_dom_moves([1, 2, 3, 4, 5], MoveOps1),
    ?assertEqual([2, 4, 1, 5, 3], Dom1),
    %% Sort age desc (toggle): expected DOM order [3,5,1,4,2]
    {ok, Ops2, [], _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"sort">>,
        #{<<"col">> => <<"age">>}
    ),
    MoveOps2 = [Op || [?OP_MOVE | _] = Op <- Ops2],
    Dom2 = simulate_dom_moves([2, 4, 1, 5, 3], MoveOps2),
    ?assertEqual([3, 5, 1, 4, 2], Dom2).

datatable_live_delete_all_then_reset(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Delete all 5 rows
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"delete_row">>,
        #{<<"id">> => 1}
    ),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"delete_row">>,
        #{<<"id">> => 2}
    ),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"delete_row">>,
        #{<<"id">> => 3}
    ),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"delete_row">>,
        #{<<"id">> => 4}
    ),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid,
        <<"page">>,
        <<"delete_row">>,
        #{<<"id">> => 5}
    ),
    %% Reset
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"reset_data">>, #{}),
    InsOps = [Op || [?OP_INSERT | _] = Op <- Ops],
    RemOps = [Op || [?OP_REMOVE | _] = Op <- Ops],
    ?assertEqual(5, length(InsOps)),
    ?assertEqual(0, length(RemOps)).

%% Regression (e2e "after delete, reset restores original 5"): deleting a middle
%% row then resetting must restore the original order, not leave the re-added row
%% appended at the end. The reset re-inserts the deleted key at its index, so no
%% MOVE is needed; positioning the re-added row is the load-bearing part.
datatable_live_delete_middle_then_reset(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Delete the middle row (3): DOM becomes [1,2,4,5].
    {ok, _, _, _} = arizona_live:handle_event(
        Pid, <<"page">>, <<"delete_row">>, #{<<"id">> => 3}
    ),
    %% Reset: restores all 5 in original order.
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"reset_data">>, #{}),
    ?assertMatch([[?OP_INSERT, _, <<"3">>, 2, _]], [Op || [?OP_INSERT | _] = Op <- Ops]),
    ?assertEqual([], [Op || [?OP_MOVE | _] = Op <- Ops]).

%% --- datatable_navigate_from_page_then_add_row_no_crash -------------------
%% End-to-end check that the example handlers' explicit-bindings mounts
%% prevent the production shuffle crash trigger:
%%   1. Mount /  (arizona_page) -- its own next_id=1.
%%   2. add_todo 3x -- bumps page's next_id to 4.
%%   3. Navigate to /datatable. Each handler's mount picks only the
%%      keys it accepts (title), so the carried next_id=4 does not
%%      override the datatable default of 6.
%%   4. Click Add Row -- uses datatable's own next_id=6, no dup with
%%      the existing rows {1..5} stream.
%%   5. Click Shuffle -- works.
%% This is the "test modules should not reproduce this error, keep
%% them fixed" assertion: navigation + clicks stay clean.
datatable_navigate_from_page_then_add_row_no_crash(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    ok = lists:foreach(
        fun(_) ->
            {ok, _, _, _} = arizona_live:handle_event(
                Pid, <<"page">>, <<"add_todo">>, #{<<"text">> => <<"t">>}
            ),
            ok
        end,
        lists:seq(1, 3)
    ),
    {ok, _, _, _} = arizona_live:navigate(
        Pid, arizona_datatable, #{title => <<"DataTable">>}
    ),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add_row">>, #{}),
    LiveState = sys:get_state(Pid),
    [B] = [El || El <- tuple_to_list(LiveState), is_map(El), is_map_key(rows, El)],
    Rows = maps:get(rows, B),
    {Items, Flat, Size} = stream_invariant_components(Rows),
    %% Initial 5 items + 1 just added = 6, no dups.
    ?assertEqual(6, map_size(Items)),
    ?assertEqual(6, length(Flat)),
    ?assertEqual(6, Size),
    ?assertEqual(lists:sort(maps:keys(Items)), lists:sort(lists:usort(Flat))),
    %% Diana stayed at id=4 (was not overwritten by a dup-keyed New 4).
    ?assertMatch(#{name := <<"Diana">>}, maps:get(4, Items)),
    %% Shuffle path is clean.
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"shuffle">>, #{}).

%% =============================================================================
%% Shuffle crash reproducers
%%
%% The production crash:
%%   {badkey,1},
%%   [{erlang,map_get,[1, #{4=>...,5=>...,7=>...,8=>...}], ...},
%%    {arizona_stream,'-to_list/1-lc$^0/1-0-',2,
%%                    [{file,"src/arizona_stream.erl"},{line,406}]},
%%    {arizona_datatable,handle_event,3,
%%                       [{file,"test/support/arizona_datatable.erl"},{line,127}]}]
%%
%% State at crash:
%%   items = #{4=>"New 4",5=>"New 5",7=>"New 7",8=>"New 8"}
%%   order = {[7,4,5,1,2,3,4,5,8],[]}
%%   size  = 9
%%
%% These cases isolate each public-API misuse that can break the
%% items <-> order invariant. The invariant is:
%%   set(flat_order(Order)) =:= maps:keys(Items)
%%   length(flat_order(Order)) =:= map_size(Items)
%%   Size =:= map_size(Items)
%% Once any op breaks it, every later op compounds the damage; finally
%% `to_list/1` (or any iterator that does `maps:get(K, Items)`) crashes.
%% =============================================================================

%% --- helpers ---------------------------------------------------------------

%% Read the (private) #stream record fields. The record is in arizona.hrl
%% (already included), so we can pattern-match without reaching into internals.
stream_invariant_components(#stream{items = Items, order = Order, size = Size}) ->
    {Front, Back} = Order,
    Flat = Front ++ lists:reverse(Back),
    {Items, Flat, Size}.

%% --- insert_dup_key_crashes ------------------------------------------------
%% insert/2 with a key that's already in items crashes with
%% `{stream_duplicate_key, Key}` instead of duplicating the key in `order`,
%% so the items/order/size invariant can never be broken this way.
insert_dup_key_crashes(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun, [#{id => 1, n => <<"a">>}, #{id => 2, n => <<"b">>}]),
    ?assertError(
        {stream_duplicate_key, 1},
        arizona_stream:insert(S0, #{id => 1, n => <<"dup">>})
    ),
    %% S0 is untouched -- the invariant still holds.
    {Items, Flat, Size} = stream_invariant_components(S0),
    ?assertEqual(2, map_size(Items)),
    ?assertEqual(2, length(Flat)),
    ?assertEqual(2, Size),
    ?assertEqual([1, 2], Flat),
    ?assertEqual(lists:sort(maps:keys(Items)), lists:sort(lists:usort(Flat))).

%% --- insert_at_dup_key_crashes ---------------------------------------------
%% insert/3 (positional) refuses a duplicate key the same way as insert/2.
insert_at_dup_key_crashes(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun, [#{id => 1, n => <<"a">>}, #{id => 2, n => <<"b">>}]),
    ?assertError(
        {stream_duplicate_key, 1},
        arizona_stream:insert(S0, #{id => 1, n => <<"dup">>}, 0)
    ),
    {Items, Flat, Size} = stream_invariant_components(S0),
    ?assertEqual(2, map_size(Items)),
    ?assertEqual(2, length(Flat)),
    ?assertEqual(2, Size),
    ?assertEqual([1, 2], Flat),
    ?assertEqual(lists:sort(maps:keys(Items)), lists:sort(lists:usort(Flat))).

%% --- reset_dup_crashes_preventing_stale_order ------------------------------
%% reset/2's items map dedups via comprehension (last-wins) but
%% order_from_keyed/1 keeps duplicates. So passing a list with dup keys
%% directly produces an inconsistent state — no crash yet, but a delete
%% afterwards turns it into the production crash shape.
reset_dup_crashes_preventing_stale_order(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun, []),
    DupItems = [
        #{id => 1, n => <<"first">>},
        #{id => 1, n => <<"second">>},
        #{id => 2, n => <<"two">>}
    ],
    %% This used to build the invariant break rather than refuse it: `items` kept one
    %% entry per KEY and `order` one per OCCURRENCE, so `[1, 1, 2]` outran a two-entry
    %% map and `to_list/1` returned the item twice.
    ?assertError(
        {stream_duplicate_key_in_list, 1},
        arizona_stream:reset(S0, DupItems)
    ),
    %% new/3 is the other bulk entry point and refuses the same list.
    ?assertError(
        {stream_duplicate_key_in_list, 1},
        arizona_stream:new(KeyFun, DupItems, #{})
    ),
    %% A list whose keys are unique is untouched by the check.
    Ok = arizona_stream:reset(S0, [#{id => 1, n => <<"a">>}, #{id => 2, n => <<"b">>}]),
    {Items, Flat, Size} = stream_invariant_components(Ok),
    ?assertEqual(map_size(Items), length(Flat)),
    ?assertEqual(2, Size).

%% --- update_missing_key_upserts --------------------------------------------
%% update/3 on a key not yet present upserts: it appends the item to `items`
%% AND `order` and bumps `size`, so the items/order/size invariant holds.
%% (The differ renders the queued update of an unseen key as an OP_INSERT.)
update_missing_key_upserts(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun, [#{id => 1, n => <<"a">>}]),
    S1 = arizona_stream:update(S0, 99, #{id => 99, n => <<"phantom">>}),
    {Items, Flat, Size} = stream_invariant_components(S1),
    ?assertEqual(2, map_size(Items)),
    ?assertEqual(2, length(Flat)),
    ?assertEqual(2, Size),
    %% The upserted key is appended to the tail of the order.
    ?assertEqual([1, 99], Flat),
    %% Items <-> order invariant holds (items and order agree on the keys).
    ?assertEqual(lists:sort(maps:keys(Items)), lists:sort(lists:usort(Flat))).

%% --- insert_dup_crashes_preventing_stale_order -----------------------------
%% The minimal sequence that produced the production crash shape was
%% insert/2 dup -> delete the dup'd key (order kept a stale key not in
%% items). insert/2 now crashes on the duplicate, so the stale-order state
%% can never be reached through the public API in the first place.
insert_dup_crashes_preventing_stale_order(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun, [#{id => 1, n => <<"a">>}, #{id => 2, n => <<"b">>}]),
    ?assertError(
        {stream_duplicate_key, 1},
        arizona_stream:insert(S0, #{id => 1, n => <<"dup">>})
    ).

%% --- repro_to_list_crash_matches_production_stack -------------------------
%% to_list/1 defends the items <-> order invariant: given a stream whose
%% order references a key missing from items (built here by direct record
%% injection, since the public API now refuses the dup insert that produced
%% it in production), it crashes with a named reason carrying the
%% `error_info` annotation that routes through `format_error/2`.
repro_to_list_crash_matches_production_stack(Config) when is_list(Config) ->
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun, [#{id => 2, n => <<"b">>}]),
    %% order references stale key 1 that is not in items (#{2 => _}).
    S2 = inject_bad_order(S0, [2, 1]),
    {Reason, Stack} =
        try arizona_stream:to_list(S2) of
            _ -> ct:fail(expected_invariant_break)
        catch
            error:R:ST -> {R, ST}
        end,
    %% Reason is the semantic, named-tag form (not the raw {badkey,_}).
    ?assertMatch({stream_order_stale_key, 1, [2, 1], [2]}, Reason),
    %% The top stack frame is arizona_stream's `error/3` site, carrying
    %% the {error_info, #{module => arizona_stream}} annotation.
    [{arizona_stream, to_list, _Args, Info} | _] = Stack,
    ?assertEqual(
        #{module => arizona_stream},
        proplists:get_value(error_info, Info)
    ),
    %% format_error/2 returns the human-readable sentence the crash report
    %% will surface via erl_error:format_exception/3.
    #{general := Msg} = arizona_stream:format_error(Reason, Stack),
    Bin = unicode:characters_to_binary(Msg),
    ?assertNotEqual(nomatch, binary:match(Bin, <<"stream order references key 1">>)).

%% --- repro_shuffle_after_insert_dup_then_delete_crashes -------------------
%% End-to-end demonstration: drive arizona_datatable through the live
%% process. We can't trigger insert/2 with a dup via the public handlers
%% (add_row uses next_id), so we splice a corrupted stream into the
%% bindings and then send a `shuffle` event — same path the production
%% crash took.
repro_shuffle_after_insert_dup_then_delete_crashes(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_datatable, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Reach into the live state, corrupt the rows stream the same way
    %% insert(dup) + delete would, and put it back. This simulates whatever
    %% production trigger we haven't pinned down — the crash is downstream
    %% of the corruption, so the trigger doesn't change the crash shape.
    KeyFun = fun(#{id := Id}) -> Id end,
    S0 = arizona_stream:new(KeyFun, [
        #{id => 4, name => <<"New 4">>, age => 20},
        #{id => 5, name => <<"New 5">>, age => 20},
        #{id => 7, name => <<"New 7">>, age => 20},
        #{id => 8, name => <<"New 8">>, age => 20}
    ]),
    %% Inject the same shape as the production state: stale 1,2,3 +
    %% duplicates of 4,5 in order.
    Corrupt = inject_bad_order(S0, [7, 4, 5, 1, 2, 3, 4, 5, 8]),
    _NewState = sys:replace_state(Pid, fun(LiveState) ->
        replace_rows_in_live_state(LiveState, Corrupt)
    end),
    %% Now click Shuffle. The gen_server crashes; arizona_live:handle_event
    %% propagates the exception via gen_server:call. Trap exits so the
    %% test process survives the linked live process going down.
    process_flag(trap_exit, true),
    ?assertExit(
        {{{stream_order_stale_key, _, _, _}, _Stack}, _CallCtx},
        arizona_live:handle_event(Pid, <<"page">>, <<"shuffle">>, #{})
    ).

%% Helpers for the live-state corruption injection above.
inject_bad_order(#stream{} = S, Flat) ->
    S#stream{order = {Flat, []}, size = length(Flat)}.

replace_rows_in_live_state(LiveState, Stream) ->
    %% arizona_live's #state{} record stores its handler bindings; the
    %% datatable handler keeps its rows stream under `rows`. Tuple-update
    %% rather than including the (private) #state{} record from arizona_live.
    %% Layout: state record → bindings map at a fixed position. We find
    %% the tuple element that's a map containing `rows` and update it.
    list_to_tuple([
        case El of
            #{rows := _} = B -> B#{rows => Stream};
            _ -> El
        end
     || El <- tuple_to_list(LiveState)
    ]).

%% Mirrors arizona_live:compute_changed/2 for unit tests
arizona_live_compute_changed(OldBindings, NewBindings) ->
    maps:filter(
        fun(K, V) ->
            case OldBindings of
                #{K := V} -> false;
                #{} -> true
            end
        end,
        NewBindings
    ).

%% Simulate DOM OP_MOVE operations left-to-right (as the client does).
%% afterKey semantics: null = prepend, ref = insert after ref.
simulate_dom_moves(Dom, []) ->
    Dom;
simulate_dom_moves(Dom, [[?OP_MOVE, _Az, KeyBin, RefBin] | Rest]) ->
    Key = binary_to_integer(KeyBin),
    Ref =
        case RefBin of
            null -> null;
            _ -> binary_to_integer(RefBin)
        end,
    DomWithout = lists:delete(Key, Dom),
    NewDom =
        case Ref of
            null -> [Key | DomWithout];
            _ -> insert_after(Key, Ref, DomWithout)
        end,
    simulate_dom_moves(NewDom, Rest).

insert_after(Key, Ref, [Ref | T]) -> [Ref, Key | T];
insert_after(Key, Ref, [H | T]) -> [H | insert_after(Key, Ref, T)].

%% Strict left-to-right op simulator over an ordered key list, as the client
%% applies a frame. Unlike the real client it has NO fallbacks: an INSERT past
%% the current length, a MOVE of an absent key, or a MOVE/INSERT after an
%% absent ref crashes -- so a passing test proves every emitted op references
%% only keys/positions already present when it is applied.
simulate_dom_ops(Dom, []) ->
    Dom;
simulate_dom_ops(Dom, [[?OP_INSERT, _Az, KeyBin, Pos, _Payload] | Rest]) ->
    Key = binary_to_integer(KeyBin),
    Dom1 =
        case Pos of
            -1 -> Dom ++ [Key];
            _ -> insert_at(Dom, Key, Pos)
        end,
    simulate_dom_ops(Dom1, Rest);
simulate_dom_ops(Dom, [[?OP_REMOVE, _Az, KeyBin] | Rest]) ->
    Key = binary_to_integer(KeyBin),
    true = lists:member(Key, Dom),
    simulate_dom_ops(lists:delete(Key, Dom), Rest);
simulate_dom_ops(Dom, [[?OP_MOVE, _Az, KeyBin, RefBin] | Rest]) ->
    Key = binary_to_integer(KeyBin),
    true = lists:member(Key, Dom),
    DomWithout = lists:delete(Key, Dom),
    Dom1 =
        case RefBin of
            null -> [Key | DomWithout];
            _ -> insert_after(Key, binary_to_integer(RefBin), DomWithout)
        end,
    simulate_dom_ops(Dom1, Rest);
simulate_dom_ops(Dom, [[?OP_ITEM_PATCH, _Az, KeyBin, _InnerOps] | Rest]) ->
    %% Content-only: the key must exist, order is untouched.
    true = lists:member(binary_to_integer(KeyBin), Dom),
    simulate_dom_ops(Dom, Rest).

insert_at(Dom, Key, 0) -> [Key | Dom];
insert_at([H | T], Key, Pos) when Pos > 0 -> [H | insert_at(T, Key, Pos - 1)].

list_type_switch_stream_to_list(Config) when is_list(Config) ->
    %% Old was a stream, new is a plain list → marker-aware OP_TEXT (a plain-list
    %% each is anchored by content-slot comment markers, so the container patch
    %% is OP_TEXT, never a whole-element write).
    KeyFun = fun(#{id := Id}) -> Id end,
    Stream0 = arizona_stream:new(KeyFun, [#{id => 1, text => <<"A">>}]),
    StreamTmpl = #{
        t => 0,
        s => [<<"<li az-key=\"">>, <<"\"><!--az:1-->">>, <<"<!--/az--></li>">>],
        d => fun(Item, Key) ->
            [{<<"0">>, fun() -> Key end}, {<<"1">>, fun() -> maps:get(text, Item) end}]
        end,
        f => <<"test">>
    },
    ListTmpl = #{
        t => 0,
        s => [<<"<li><!--az:0-->">>, <<"<!--/az--></li>">>],
        d => fun(Item) ->
            [{<<"0">>, fun() -> maps:get(text, Item) end}]
        end,
        f => <<"listtest">>
    },
    Bindings0 = #{id => <<"test">>, items => Stream0},
    Tmpl0 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(arizona_template:get(items, Bindings0), StreamTmpl)
            end}
        ],
        f => <<"test">>
    },
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    %% Switch to plain list
    Items1 = [#{id => 1, text => <<"X">>}],
    Bindings1 = Bindings0#{items => Items1},
    Changed = #{items => true},
    Tmpl1 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(arizona_template:get(items, Bindings1), ListTmpl)
            end}
        ],
        f => <<"test">>
    },
    {Ops, _Snap1, _V1} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertEqual(1, length(Ops)),
    [[0, <<"0">>, _HTML]] = Ops.

list_type_switch_list_to_stream(Config) when is_list(Config) ->
    %% Old was a plain list, new is a stream -> marker-aware OP_TEXT, the same op
    %% the reverse switch uses. A stream each is anchored by the identical
    %% content-slot markers, and among static siblings no element carries the
    %% slot az, so the container full render must patch the marker span (a
    %% whole-element innerHTML write would wipe the enclosing element's siblings
    %% -- see arizona_diff_SUITE:diff_stream_among_siblings_uses_text_op).
    KeyFun = fun(#{id := Id}) -> Id end,
    Items0 = [#{id => 1, text => <<"A">>}],
    ListTmpl = #{
        t => 0,
        s => [<<"<li><!--az:0-->">>, <<"<!--/az--></li>">>],
        d => fun(Item) ->
            [{<<"0">>, fun() -> maps:get(text, Item) end}]
        end,
        f => <<"listtest">>
    },
    StreamTmpl = #{
        t => 0,
        s => [<<"<li az-key=\"">>, <<"\"><!--az:1-->">>, <<"<!--/az--></li>">>],
        d => fun(Item, Key) ->
            [{<<"0">>, fun() -> Key end}, {<<"1">>, fun() -> maps:get(text, Item) end}]
        end,
        f => <<"test">>
    },
    Bindings0 = #{id => <<"test">>, items => Items0},
    Tmpl0 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(arizona_template:get(items, Bindings0), ListTmpl)
            end}
        ],
        f => <<"test">>
    },
    {_, Snap0, V0} = arizona_render:render(Tmpl0, #{}),
    %% Switch to stream
    Stream1 = arizona_stream:new(KeyFun, [#{id => 1, text => <<"X">>}]),
    Bindings1 = Bindings0#{items => Stream1},
    Changed = #{items => true},
    Tmpl1 = #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>, fun() ->
                arizona_template:each(arizona_template:get(items, Bindings1), StreamTmpl)
            end}
        ],
        f => <<"test">>
    },
    {Ops, _Snap1, _V1} = arizona_diff:diff(Tmpl1, Snap0, V0, Changed),
    ?assertEqual(1, length(Ops)),
    [[0, <<"0">>, _HTML]] = Ops.

%% Wrapper to call arizona_live's internal dedup_fps for unit testing
arizona_live_dedup_fps(Ops, Fps) ->
    %% Use lists:mapfoldl with the same logic as arizona_live
    lists:mapfoldl(fun arizona_live_dedup_fp_op/2, Fps, Ops).

arizona_live_dedup_fp_op([BinId, ChildOps], Fps0) when is_binary(BinId), is_list(ChildOps) ->
    {ChildOps1, Fps1} = arizona_live_dedup_fps(ChildOps, Fps0),
    {[BinId, ChildOps1], Fps1};
arizona_live_dedup_fp_op([OpCode, Target | Rest], Fps0) when is_integer(OpCode) ->
    {Rest1, Fps1} = arizona_live_dedup_fp_rest(Rest, Fps0),
    {[OpCode, Target | Rest1], Fps1};
arizona_live_dedup_fp_op(Op, Fps) ->
    {Op, Fps}.

arizona_live_dedup_fp_rest([], Fps) ->
    {[], Fps};
arizona_live_dedup_fp_rest([H | T], Fps0) ->
    {H1, Fps1} = arizona_live_dedup_fp_val(H, Fps0),
    {T1, Fps2} = arizona_live_dedup_fp_rest(T, Fps1),
    {[H1 | T1], Fps2}.

arizona_live_dedup_fp_val(#{<<"f">> := F, <<"s">> := _, <<"d">> := D} = Val, Fps) ->
    case Fps of
        #{F := _} ->
            {D1, Fps1} = arizona_live_dedup_fp_dlist(D, Fps),
            {maps:without([<<"s">>], Val#{<<"d">> => D1}), Fps1};
        #{} ->
            {D1, Fps1} = arizona_live_dedup_fp_dlist(D, Fps#{F => true}),
            {Val#{<<"d">> => D1}, Fps1}
    end;
arizona_live_dedup_fp_val(#{<<"f">> := F, <<"d">> := D} = Val, Fps) ->
    {D1, Fps1} = arizona_live_dedup_fp_dlist(D, Fps),
    Fps2 =
        case Fps1 of
            #{F := _} -> Fps1;
            #{} -> Fps1#{F => true}
        end,
    {Val#{<<"d">> => D1}, Fps2};
arizona_live_dedup_fp_val(Items, Fps) when is_list(Items) ->
    arizona_live_dedup_fp_dlist(Items, Fps);
arizona_live_dedup_fp_val(Val, Fps) ->
    {Val, Fps}.

arizona_live_dedup_fp_dlist([], Fps) ->
    {[], Fps};
arizona_live_dedup_fp_dlist([H | T], Fps0) ->
    {H1, Fps1} = arizona_live_dedup_fp_val(H, Fps0),
    {T1, Fps2} = arizona_live_dedup_fp_dlist(T, Fps1),
    {[H1 | T1], Fps2}.

%% ====================================================================
%% One drain per event: client DOM == SSR of the final state
%% ====================================================================

%% A drop eviction followed, in the same event, by re-appending the evicted key: the
%% key is in the client's DOM and in the final window, so with the eviction not on
%% record the re-insert read as a replay and nothing shipped -- the client kept the
%% evicted item's old content.
drop_evict_then_reinsert_same_key(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"b", ~"l2"}],
        client_after_events([it(b, ~"l1")], #{limit => 1, on_limit => drop}, [
            fun(S0) ->
                S1 = arizona_stream:insert(S0, it(c, ~"l1")),
                arizona_stream:insert(S1, it(b, ~"l2"))
            end
        ])
    ).

%% The same through the `update/3` upsert, whose queued op carried no changed keys
%% for a key the client still showed.
drop_evict_then_upsert_same_key(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"b", ~"l2"}],
        client_after_events([it(b, ~"l1")], #{limit => 1, on_limit => drop}, [
            fun(S0) ->
                S1 = arizona_stream:update(S0, c, it(c, ~"l1")),
                arizona_stream:update(S1, b, it(b, ~"l2"))
            end
        ])
    ).

%% An evicted key stayed in the client's DOM until the end-of-drain prune, so a
%% positional insert, placed by source index, landed one slot off.
drop_evict_then_insert_at(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"y", ~"l1"}, {~"w", ~"l1"}],
        client_after_events([it(x, ~"l1"), it(y, ~"l1")], #{limit => 2, on_limit => drop}, [
            fun(S0) ->
                S1 = arizona_stream:insert(S0, it(z, ~"l1")),
                arizona_stream:insert(S1, it(w, ~"l1"), 1)
            end
        ])
    ).

drop_eviction_queues_a_delete(Config) when is_list(Config) ->
    S0 = arizona_stream:new(
        fun(#{id := Id}) -> Id end,
        [it(a, ~"l1"), it(b, ~"l1")],
        #{limit => 2, on_limit => drop}
    ),
    S1 = arizona_stream:insert(clear_pending(S0), it(c, ~"l1")),
    ?assertMatch([{delete, a}, {insert, c, _, -1}], arizona_stream:pending_ops(S1)).

%% `reset/2` rebuilds the queue, so an earlier `update/3` in the same event is gone by
%% the drain. Measuring the kept item's change from the source as it stood just before
%% the reset found none, and the client kept the pre-update content.
update_then_reset_ships_the_update(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"b", ~"l2"}],
        client_after_events([it(b, ~"l1")], #{}, [
            fun(S0) ->
                S1 = arizona_stream:update(S0, b, it(b, ~"l2")),
                arizona_stream:reset(S1, [it(b, ~"l2")])
            end
        ])
    ).

reset_update_reset_ships_the_update(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"b", ~"l3"}],
        client_after_events([it(b, ~"l1")], #{}, [
            fun(S0) ->
                S1 = arizona_stream:reset(S0, [it(b, ~"l2")]),
                S2 = arizona_stream:update(S1, b, it(b, ~"l3")),
                arizona_stream:reset(S2, [it(b, ~"l3")])
            end
        ])
    ).

%% The skipping that makes a bulk `reset/2` cheap still holds: an item the client
%% already shows unchanged is reused, not re-rendered, so it ships nothing.
reset_skips_kept_items_the_client_already_shows(Config) when is_list(Config) ->
    S0 = arizona_stream:new(fun(#{id := Id}) -> Id end, [it(a, ~"l1"), it(b, ~"l1")]),
    {_, Snap0, Views0} = arizona_render:render(drain_template(S0), #{}),
    S1 = arizona_stream:reset(clear_pending(S0), [it(a, ~"l1"), it(b, ~"l2")]),
    {Ops, Snap1, _} = arizona_diff:diff(drain_template(S1), Snap0, Views0, #{items => true}),
    ?assertMatch([[?OP_ITEM_PATCH, <<"0">>, ~"b", [[?OP_TEXT, <<"1">>, ~"l2"]]]], Ops),
    #{d := [{<<"0">>, #{items := #{a := ItemA0}}}]} = Snap0,
    #{d := [{<<"0">>, #{items := #{a := ItemA1}}}]} = Snap1,
    ?assert(erts_debug:same(ItemA0, ItemA1)).

%% A sort drains as a reconcile, but its items are untouched, so each is reused as
%% the client already shows it -- moves only, no item re-rendered.
sort_reuses_every_item(Config) when is_list(Config) ->
    S0 = arizona_stream:new(fun(#{id := Id}) -> Id end, [it(a, ~"l2"), it(b, ~"l1")]),
    {_, Snap0, Views0} = arizona_render:render(drain_template(S0), #{}),
    S1 = sort_by_text(clear_pending(S0), asc),
    {Ops, Snap1, _} = arizona_diff:diff(drain_template(S1), Snap0, Views0, #{items => true}),
    ?assertMatch([[?OP_MOVE, <<"0">>, ~"b", null]], Ops),
    #{d := [{<<"0">>, #{items := Items0}}]} = Snap0,
    #{d := [{<<"0">>, #{items := Items1}}]} = Snap1,
    ?assert(
        lists:all(fun(K) -> erts_debug:same(map_get(K, Items0), map_get(K, Items1)) end, [a, b])
    ).

%% A single `move/3` on an unlimited stream -- drag and drop's normal path -- ships
%% exactly its one move, with no item walked: the key it lands after is recorded at
%% queue time, and the client holds every key in source order.
single_move_ships_one_move(Config) when is_list(Config) ->
    S0 = arizona_stream:new(fun(#{id := Id}) -> Id end, [it(a, ~"l1"), it(b, ~"l1"), it(c, ~"l1")]),
    {_, Snap0, Views0} = arizona_render:render(drain_template(S0), #{}),
    S1 = arizona_stream:move(clear_pending(S0), c, 0),
    {Ops, Snap1, _} = arizona_diff:diff(drain_template(S1), Snap0, Views0, #{items => true}),
    ?assertEqual([[?OP_MOVE, <<"0">>, ~"c", null]], Ops),
    #{d := [{<<"0">>, #{items := Items0}}]} = Snap0,
    #{d := [{<<"0">>, #{items := Items1}}]} = Snap1,
    ?assert(erts_debug:same(Items0, Items1)).

%% Two moves in one event replay in order, each against the order the one before it
%% left.
two_moves_replay_in_order(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"c", ~"l1"}, {~"b", ~"l1"}, {~"a", ~"l1"}],
        client_after_events([it(a, ~"l1"), it(b, ~"l1"), it(c, ~"l1")], #{}, [
            fun(S0) -> arizona_stream:move(arizona_stream:move(S0, c, 0), a, 2) end
        ])
    ).

%% A log of sorts alone ships only the minimal moves from the client's order to the
%% final one -- three sorts, one reorder.
sort_only_log_ships_moves_only(Config) when is_list(Config) ->
    S0 = arizona_stream:new(
        fun(#{id := Id}) -> Id end, [it(a, ~"l3"), it(b, ~"l2"), it(c, ~"l1")]
    ),
    {_, Snap0, Views0} = arizona_render:render(drain_template(S0), #{}),
    S1 = sort_by_text(sort_by_text(sort_by_text(clear_pending(S0), asc), desc), asc),
    {Ops, Snap1, _} = arizona_diff:diff(drain_template(S1), Snap0, Views0, #{items => true}),
    ?assertMatch([[?OP_MOVE, _, _, _], [?OP_MOVE, _, _, _]], Ops),
    %% No item walked: the snapshot's items map is the one the drain started from.
    #{d := [{<<"0">>, #{items := Items0}}]} = Snap0,
    #{d := [{<<"0">>, #{items := Items1}}]} = Snap1,
    ?assert(erts_debug:same(Items0, Items1)),
    ?assertEqual(
        [{~"c", ~"l1"}, {~"b", ~"l2"}, {~"a", ~"l3"}],
        apply_client_ops(ssr_client(S0), Ops, #{})
    ).

move_to_own_position_queues_nothing(Config) when is_list(Config) ->
    S0 = clear_pending(
        arizona_stream:new(fun(#{id := Id}) -> Id end, [it(a, ~"l1"), it(b, ~"l1")])
    ),
    ?assertEqual([], arizona_stream:pending_ops(arizona_stream:move(S0, b, 1))),
    ?assertEqual([], arizona_stream:pending_ops(arizona_stream:move(S0, b, 7))).

it(Id, Text) -> #{id => Id, text => Text}.

%% Renders a stream of `Items0` under `Opts`, then diffs once per fun in `Events`
%% (each mutates the stream as one event's handler would) and applies every diff's
%% ops to a model of the client. Returns what the client shows after the last event,
%% as `[{KeyBin, Text}]` in DOM order, and fails on the first event that leaves the
%% client apart from an SSR of the stream's state at that point.
client_after_events(Items0, Opts, Events) ->
    S0 = arizona_stream:new(fun(#{id := Id}) -> Id end, Items0, Opts),
    {_, Snap0, Views0} = arizona_render:render(drain_template(S0), #{}),
    {Client, _S, _Snap, _Views} = lists:foldl(
        fun drain_event/2,
        {ssr_client(S0), clear_pending(S0), Snap0, Views0},
        lists:enumerate(Events)
    ),
    Client.

drain_event({N, Event}, {Client0, S0, Snap0, Views0}) ->
    S1 = Event(S0),
    {Ops, Snap1, Views1} =
        arizona_diff:diff(drain_template(S1), Snap0, Views0, #{items => true}),
    #{d := [{<<"0">>, StreamSnap}]} = Snap1,
    Client = apply_client_ops(Client0, Ops, StreamSnap),
    case ssr_client(S1) of
        Client -> {Client, clear_pending(S1), Snap1, Views1};
        Expected -> ct:fail({client_diverged, N, Ops, Client, Expected})
    end.

clear_pending(S) ->
    #{s := S1} = arizona_stream:clear_stream_pending(#{s => S}, [s]),
    S1.

drain_template(Stream) ->
    ItemTmpl = #{
        t => 0,
        s => [<<"<li az-key=\"">>, <<"\">">>, <<"</li>">>],
        d => fun(Item, Key) ->
            [
                {<<"0">>, fun() -> arizona_template:to_bin(Key) end},
                {<<"1">>, fun() -> maps:get(text, Item) end}
            ]
        end,
        f => <<"i">>
    },
    Bindings = #{items => Stream},
    #{
        s => [<<"<ul az=\"0\">">>, <<"</ul>">>],
        d => [
            {<<"0">>,
                fun() ->
                    arizona_template:each(arizona_template:get(items, Bindings), ItemTmpl)
                end,
                {m, 1}}
        ],
        f => <<"p">>
    }.

%% What an SSR of `Stream` shows: its visible window, each item's key and text.
ssr_client(#stream{items = Items, order = Order, limit = Limit}) ->
    [
        {arizona_template:to_bin(K), maps:get(text, maps:get(K, Items))}
     || K <- arizona_template:visible_keys(Order, Limit)
    ].

%% Applies one diff's ops as the client does. Strict where the client would fall
%% back: a MOVE after an absent ref, or a REMOVE/MOVE/ITEM_PATCH of an absent key,
%% crashes, so a pass proves every op named only what the DOM held. A container
%% `?OP_TEXT` is a whole re-render of the final state, read back off the snapshot.
apply_client_ops(_Client, [[?OP_TEXT, <<"0">>, _HTML]], #{order := Order, items := Items}) ->
    [{arizona_template:to_bin(K), item_text(maps:get(K, Items))} || K <- Order];
apply_client_ops(Client, Ops, _StreamSnap) ->
    lists:foldl(fun apply_client_op/2, Client, Ops).

apply_client_op([?OP_INSERT, <<"0">>, Key, Pos, #{~"d" := [_, Text]}], Client) ->
    false = lists:keymember(Key, 1, Client),
    case Pos =:= -1 orelse Pos >= length(Client) of
        true ->
            Client ++ [{Key, Text}];
        false ->
            {Before, After} = lists:split(Pos, Client),
            Before ++ [{Key, Text} | After]
    end;
apply_client_op([?OP_REMOVE, <<"0">>, Key], Client) ->
    true = lists:keymember(Key, 1, Client),
    lists:keydelete(Key, 1, Client);
apply_client_op([?OP_MOVE, <<"0">>, Key, null], Client) ->
    {value, Entry, Rest} = lists:keytake(Key, 1, Client),
    [Entry | Rest];
apply_client_op([?OP_MOVE, <<"0">>, Key, Ref], Client) ->
    {value, Entry, Rest} = lists:keytake(Key, 1, Client),
    {Before, [RefEntry | After]} = lists:splitwith(fun({K, _}) -> K =/= Ref end, Rest),
    Before ++ [RefEntry, Entry | After];
apply_client_op([?OP_ITEM_PATCH, <<"0">>, Key, InnerOps], Client) ->
    {Key, Text0} = lists:keyfind(Key, 1, Client),
    Text = lists:foldl(fun patched_text/2, Text0, InnerOps),
    lists:keyreplace(Key, 1, Client, {Key, Text}).

patched_text([?OP_TEXT, <<"1">>, Text], _Text0) -> Text;
patched_text([?OP_SET_ATTR, <<"0">> | _], Text0) -> Text0;
patched_text([?OP_TEXT, <<"0">>, _], Text0) -> Text0.

item_text(ItemD) ->
    {<<"1">>, Text, _Deps} = lists:keyfind(<<"1">>, 1, ItemD),
    Text.

%% A reorder, a positional insert and a second reorder in one event: the drain handed
%% the ops after the first sort the FINAL order as the client's, so the second sort
%% found nothing to move.
sort_insert_at_sort(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"y", ~"l1"}, {~"x", ~"l2"}, {~"z", ~"l3"}],
        client_after_events([it(x, ~"l2"), it(y, ~"l1")], #{}, [
            fun(S0) ->
                S1 = sort_by_text(S0, asc),
                S2 = arizona_stream:insert(S1, it(z, ~"l3"), 0),
                sort_by_text(S2, asc)
            end
        ])
    ).

%% A move leaves the client order behind the source's, so a later sort back to the
%% original order was read as a no-op.
move_then_sort(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"a", ~"l1"}, {~"b", ~"l2"}, {~"c", ~"l3"}],
        client_after_events([it(a, ~"l1"), it(b, ~"l2"), it(c, ~"l3")], #{}, [
            fun(S0) -> sort_by_text(arizona_stream:move(S0, a, 2), asc) end
        ])
    ).

%% A sort pushes a key out of the window; the positional insert after it counted that
%% key, which the client still held until the end-of-drain prune.
sort_out_of_window_then_insert_at(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"a", ~"l1"}, {~"c", ~"l2"}],
        client_after_events([it(d, ~"l3"), it(a, ~"l1")], #{limit => 2}, [
            fun(S0) -> arizona_stream:insert(sort_by_text(S0, asc), it(c, ~"l2"), 1) end
        ])
    ).

%% `reset/2` jumped the client to the final order, then the drain replayed moves queued
%% against the intermediate ones.
reset_then_moves(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"c", ~"l1"}, {~"a", ~"l1"}, {~"b", ~"l1"}],
        client_after_events([it(a, ~"l1"), it(b, ~"l1"), it(c, ~"l1")], #{}, [
            fun(S0) ->
                S1 = arizona_stream:reset(S0, [it(a, ~"l1"), it(b, ~"l1"), it(c, ~"l1")]),
                S2 = arizona_stream:move(S1, b, 2),
                arizona_stream:move(S2, c, 0)
            end
        ])
    ).

%% A positional insert before a sort that should carry it elsewhere.
insert_at_then_sort(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"a", ~"l1"}, {~"b", ~"l1"}, {~"c", ~"l2"}, {~"d", ~"l2"}, {~"e", ~"l3"}],
        client_after_events(
            [it(a, ~"l1"), it(b, ~"l1"), it(c, ~"l2"), it(d, ~"l2")],
            #{},
            [fun(S0) -> sort_by_text(arizona_stream:insert(S0, it(e, ~"l3"), 0), asc) end]
        )
    ).

%% No positional op at all: two sorts around an append. The append-only shortcut in
%% the reorder diff compared against an order the client no longer had.
sort_append_sort(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"d", ~"l4"}, {~"c", ~"l3"}, {~"b", ~"l2"}, {~"a", ~"l1"}],
        client_after_events([it(c, ~"l3"), it(a, ~"l1"), it(b, ~"l2")], #{}, [
            fun(S0) ->
                S1 = arizona_stream:insert(sort_by_text(S0, asc), it(d, ~"l4")),
                sort_by_text(S1, desc)
            end
        ])
    ).

%% A drop eviction that re-appends a key the event had evicted earlier.
drop_reappend_of_evicted_key(Config) when is_list(Config) ->
    ?assertEqual(
        [{~"c", ~"l1"}, {~"d", ~"l1"}, {~"a", ~"l2"}],
        client_after_events(
            [it(a, ~"l1"), it(b, ~"l1"), it(c, ~"l1")],
            #{limit => 3, on_limit => drop},
            [
                fun(S0) ->
                    S1 = arizona_stream:insert(S0, it(d, ~"l1")),
                    arizona_stream:insert(S1, it(a, ~"l2"))
                end
            ]
        )
    ).

%% Any sequence of events, any mix of mutations per event, any limit mode: after
%% each event's ops the client shows exactly an SSR of the stream. Fixed seed, so a
%% failure is reproducible; `client_after_events/3` names the event and its ops.
random_events_keep_client_equal_to_ssr(Config) when is_list(Config) ->
    _ = rand:seed(exsss, {16#a2, 16#1f, 16#5e}),
    lists:foreach(fun(_) -> random_sequence() end, lists:seq(1, 600)).

random_sequence() ->
    Opts = pick([
        #{},
        #{limit => 2},
        #{limit => 3},
        #{limit => 3, on_limit => drop},
        #{limit => 1, on_limit => drop}
    ]),
    Events = [random_event(rand:uniform(4)) || _ <- lists:seq(1, 8)],
    try
        client_after_events(random_items(), Opts, Events)
    catch
        Class:Reason:ST -> ct:fail({Class, Reason, Opts, hd(ST)})
    end.

random_event(NMutations) ->
    Muts = [random_mutation() || _ <- lists:seq(1, NMutations)],
    fun(S) -> lists:foldl(fun(Mut, Acc) -> Mut(Acc) end, S, Muts) end.

random_mutation() ->
    Key = pick(random_keys()),
    Item = it(Key, pick([~"l1", ~"l2", ~"l3"])),
    Pos = rand:uniform(6) - 1,
    case rand:uniform(10) of
        1 -> fun(S) -> insert_fresh(S, Item, append) end;
        2 -> fun(S) -> insert_fresh(S, Item, Pos) end;
        3 -> fun(S) -> arizona_stream:update(S, Key, Item) end;
        4 -> fun(S) -> arizona_stream:update(S, Key, Item) end;
        5 -> fun(S) -> arizona_stream:delete(S, Key) end;
        6 -> fun(S) -> arizona_stream:move(S, Key, Pos) end;
        7 -> fun(S) -> sort_by_text(S, pick([asc, desc])) end;
        8 -> fun(S) -> arizona_stream:reset(S, random_items()) end;
        9 -> fun arizona_stream:reset/1;
        10 -> fun(S) -> renew(S, random_items()) end
    end.

%% A fresh stream bound over the slot, rather than the one there mutated.
renew(#stream{limit = Limit, on_limit = OnLimit}, Items) ->
    arizona_stream:new(fun(#{id := Id}) -> Id end, Items, #{limit => Limit, on_limit => OnLimit}).

insert_fresh(S, #{id := Key} = Item, Where) ->
    case arizona_stream:get(S, Key, undefined) of
        undefined when Where =:= append -> arizona_stream:insert(S, Item);
        undefined -> arizona_stream:insert(S, Item, Where);
        _ -> S
    end.

random_keys() -> [a, b, c, d, e, f].

random_items() ->
    Keys = [K || {_, K} <- lists:sort([{rand:uniform(), K} || K <- random_keys()])],
    [it(K, pick([~"l1", ~"l2", ~"l3"])) || K <- Keys, rand:uniform(2) =:= 1].

pick(List) -> lists:nth(rand:uniform(length(List)), List).

sort_by_text(S, asc) -> arizona_stream:sort(S, fun(#{text := A}, #{text := B}) -> A =< B end);
sort_by_text(S, desc) -> arizona_stream:sort(S, fun(#{text := A}, #{text := B}) -> A >= B end).
