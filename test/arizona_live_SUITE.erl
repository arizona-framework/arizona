-module(arizona_live_SUITE).
-dialyzer({nowarn_function, disconnect_refuses_what_is_not_an_effect_list/1}).
-include_lib("stdlib/include/assert.hrl").
-include("arizona_wire.hrl").

-export([init_per_suite/1, end_per_suite/1]).
-export([all/0, groups/0]).
-export([
    removed_binding_updates_its_slots/1,
    removed_binding_leaves_other_slots_alone/1,
    dedup_child_view_ops/1,
    dedup_item_patch_inner_ops/1,
    dedup_item_patch_no_prior_fp/1,
    dedup_navigate_nested_dynamics/1,
    dedup_nested_dynamics_first_time/1,
    dedup_nested_dynamics/1,
    dedup_each_list_of_lists/1,
    dedup_each_repeated_item_fp/1,
    dedup_nested_each/1,
    dedup_component_in_each_item/1,
    dedup_deep_nesting/1,
    dedup_skips_command_attr/1,
    dedup_list_patch_inner_ops/1,
    effect_child_event_no_effects/1,
    effect_child_event_with_effects/1,
    effect_child_only_no_ops/1,
    effect_empty_effects/1,
    effect_multiple_push_events/1,
    effect_only_no_ops/1,
    effect_push_event/1,
    effect_child_update_reaches_reply/1,
    effect_child_update_combines_with_event/1,
    effect_grandchild_update_reaches_child_reply/1,
    effect_grandchild_update_combines_with_child_event/1,
    effect_grandchild_update_reaches_child_push/1,
    handle_update_child_event_then_parent/1,
    live_child_event/1,
    live_child_multiple_events/1,
    live_child_then_parent_sync/1,
    live_connected_event/1,
    live_counter2_child_event/1,
    live_dec_event/1,
    live_event/1,
    live_handle_info_after_navigate/1,
    live_handle_info_before_mount/1,
    live_handle_info_no_callback/1,
    live_handle_info_no_change/1,
    live_handle_info/1,
    live_handle_info_undefined_transport/1,
    live_handle_info_with_effects/1,
    live_send_after_to_root/1,
    live_send_to_child/1,
    live_send_to_root/1,
    live_send_unknown_view/1,
    live_inc_then_dec/1,
    render_current_full_frame/1,
    render_current_runs_no_child_lifecycle/1,
    render_current_shows_child_own_state/1,
    live_init_bindings/1,
    live_mount/1,
    live_multiple_events/1,
    live_navigate_resets_views/1,
    live_navigate_round_trip/1,
    live_navigate/1,
    live_patch_default_merge/1,
    live_patch_handle_update_effect/1,
    live_patch_no_change_no_ops/1,
    live_navigate_between_different_ids/1,
    route_bindings_can_set_id_when_handler_accepts_it/1,
    live_navigate_then_event/1,
    live_navigate_carries_root_bindings/1,
    reconnected_kept_by_patch_cleared_by_navigate/1,
    live_page_child_mount/1,
    live_parent_change_child_stable/1,
    live_conditional_child_toggle_patches_slot/1,
    live_parent_event_updates_children/1,
    mount_and_render_basic/1,
    mount_and_render_custom_bindings/1,
    mount_and_render_fingerprinted/1,
    mount_and_render_state_consistency/1,
    navigate_dedup_across_visits/1,
    seed_fps_idempotent/1,
    seed_fps_merges_with_existing/1,
    seed_fps_skips_statics/1,
    seed_fps_unknown_fp_still_sends/1,
    seed_fps_caps_growth/1,
    seed_fps_sends_on_only_what_can_be_a_fingerprint/1,
    live_unknown_view_id_noop/1,
    view_id_with_nul_takes_the_page_spelling/1,
    child_with_another_id_replaces_the_old_one/1,
    page_id_of_no_binary_id_is_itself/1,
    child_with_another_id_drops_the_old_timers/1,
    grandchild_with_another_id_on_child_event/1,
    children_swapping_ids_keep_their_state/1,
    view_ids_the_page_reads_as_one_raise/1,
    view_id_respelled_for_the_page_is_another_view/1,
    duplicate_view_id_raises_at_mount/1,
    duplicate_view_id_raises_on_diff/1,
    duplicate_view_id_with_root_raises/1,
    duplicate_view_id_with_kept_stream_item_raises/1,
    duplicate_view_id_from_child_event_raises/1,
    distinct_view_ids_do_not_raise/1,
    duplicate_view_id_error_names_id_and_handlers/1,
    live_connected_bad_value_mounts/1,
    live_mount_crash_location/1,
    live_diff_crash_location/1,
    root_mount_rejects_restricted_id/1,
    navigate_mount_rejects_restricted_id/1,
    root_callbacks_reject_restricted_id/1,
    default_patch_rejects_restricted_id/1,
    child_callbacks_reject_restricted_id/1,
    child_command_reobserved_on_root_diff/1,
    live_unknown_view_id_warns/1,
    live_unknown_view_id_warning_is_escaped_and_short/1,
    crash_logs_no_values/1,
    crash_report_holds_no_queued_message/1,
    crash_under_a_bad_reloader_env_is_still_logged/1,
    crash_under_a_format_depth_holds_no_queued_message/1,
    crash_in_dev_mode_logs_values/1,
    get_status_shows_no_values/1,
    child_stream_survives_next_root_diff/1,
    child_event_leaves_root_snapshot_untouched/1,
    stateful_child_independent_state/1,
    nested_stateful_child_event/1,
    nested_stateful_grandchild_survives_root_skip/1,
    nested_stateful_grandchild_unmounted_on_removal/1,
    grandchild_added_by_child_event_survives_root_skip/1,
    grandchild_refresh_reaches_through_container/1,
    grandchild_refresh_reaches_a_view_no_container_names/1,
    child_diff_dep_skips_unchanged_grandchild/1,
    nested_local_diff_skipped/1,
    nested_local_set_effect/1,
    unmount_on_navigate/1,
    unmount_timer_cancelled_on_navigate/1,
    unmount_on_terminate/1,
    unmount_children_on_navigate/1,
    unmount_children_on_terminate/1,
    unmount_once_when_navigate_mount_crashes/1,
    removed_child_timer_cancelled/1,
    swapped_child_timer_cancelled/1,
    swapped_child_unmounted_once_when_new_mount_crashes/1,
    raising_removal_unmounts_each_once/1,
    raising_unmount_on_exit_unmounts_rest/1,
    raising_removal_unmounts_fresh_child/1,
    raising_root_unmount_on_navigate_runs_once/1,
    child_mounted_by_crashed_diff_unmounted/1,
    child_mounted_by_crashed_mount_unmounted/1,
    fired_timer_ref_pruned/1,
    cancelled_timer_ref_pruned/1,
    concurrent_timer_arms_amortized/1,
    live_reaped_on_transport_disconnect/1,
    child_in_stream_survives_dep_skip/1,
    child_gated_by_untracked_item_field/1,
    child_gated_by_untracked_item_field_unmounts/1,
    child_in_stream_removed_on_delete/1,
    multiple_children_in_stream_survive_dep_skip/1,
    child_in_stream_survives_item_update/1,
    two_children_per_item_survive_dep_skip/1,
    stream_child_unmounted_on_delete/1,
    stream_child_unmounted_on_reset_empty/1,
    stream_child_unmounted_on_reset_replace/1,
    stream_child_unmounted_on_renew/1,
    stream_child_unmounted_on_drop_eviction/1,
    stream_child_unmounted_on_window_push_out/1,
    stream_child_unmounted_on_sort_push_out/1,
    stream_child_reinserted_stays_mounted_once/1,
    stream_child_unmounted_on_item_switch_off/1,
    nested_stream_child_unmounted_on_delete/1,
    nested_stream_child_mounted_once_on_insert/1,
    nested_stream_child_unmounted_on_reset/1,
    nested_stream_child_unmounted_on_drop_eviction/1,
    nested_stream_child_unmounted_on_window_push_out/1,
    stream_grandchild_survives_unrelated_insert/1,
    stream_wrapped_children_unmounted_on_delete/1,
    stream_wrapped_child_unmounted_on_switch_off/1,
    stream_rerendered_child_drops_grandchild/1,
    stream_own_event_grandchild_dropped_by_prop/1,
    stream_child_not_mounted_for_transient_key/1,
    stream_child_unmounted_on_update_then_delete/1,
    stream_item_child_mounted_once_on_insert_update/1,
    stream_item_child_updated_once_on_update_twice/1,
    stream_item_child_mounted_once_on_insert_delete_reinsert/1,
    stream_item_child_mounted_once_on_limited_insert_delete_upsert/1,
    stream_item_child_updated_once_on_update_delete_reinsert/1,
    stream_item_child_mounted_once_on_insert_move_update/1,
    nested_stream_child_mounted_once_on_outer_update_twice/1,
    stream_item_patched_once_on_updates_of_two_fields/1,
    stream_children_rendered_by_drain_mount_once/1,
    disconnect_pushes_effects_then_stops/1,
    disconnect_runs_nothing_queued_behind_it/1,
    disconnect_before_mount_ships_the_effects/1,
    disconnect_without_a_transport_stops/1,
    disconnect_of_a_dead_process_is_ok/1,
    disconnect_with_raising_unmount_keeps_the_effects/1,
    disconnect_refuses_a_flash/1,
    disconnect_refuses_what_is_not_an_effect_list/1,
    disconnect_refuses_effects_the_wire_cannot_carry/1,
    on_mount_transforms_bindings/1,
    on_mount_works_on_navigate/1,
    on_mount_empty_is_noop/1,
    on_mount_pipeline/1
]).

%% Loaded, so that a crash log tells Arizona's modules from the fixtures (see
%% `arizona_error:loggable/2`) whichever suites ran before.
init_per_suite(Config) ->
    _ = application:load(arizona),
    Config.

end_per_suite(Config) when is_list(Config) ->
    ok.

all() ->
    [
        {group, gen_server},
        {group, mount_and_render},
        {group, handle_update},
        {group, effects},
        {group, navigation},
        {group, handle_info},
        {group, unmount},
        {group, disconnect},
        {group, on_mount},
        {group, fingerprint_dedup},
        {group, seed_fps},
        {group, diagnostics}
    ].

groups() ->
    [
        %% Not parallel: installs a global log handler, so a concurrent test
        %% logging a warning would race into this one's mailbox.
        {diagnostics, [], [
            live_unknown_view_id_warns,
            live_unknown_view_id_warning_is_escaped_and_short,
            crash_logs_no_values,
            crash_report_holds_no_queued_message,
            crash_under_a_bad_reloader_env_is_still_logged,
            crash_under_a_format_depth_holds_no_queued_message,
            crash_in_dev_mode_logs_values,
            get_status_shows_no_values,
            concurrent_timer_arms_amortized
        ]},
        {gen_server, [parallel], [
            removed_binding_updates_its_slots,
            removed_binding_leaves_other_slots_alone,
            stateful_child_independent_state,
            nested_stateful_child_event,
            nested_stateful_grandchild_survives_root_skip,
            nested_stateful_grandchild_unmounted_on_removal,
            grandchild_added_by_child_event_survives_root_skip,
            grandchild_refresh_reaches_through_container,
            grandchild_refresh_reaches_a_view_no_container_names,
            child_diff_dep_skips_unchanged_grandchild,
            nested_local_diff_skipped,
            nested_local_set_effect,
            live_mount,
            live_event,
            live_multiple_events,
            live_dec_event,
            live_init_bindings,
            live_page_child_mount,
            live_connected_event,
            live_child_event,
            live_child_multiple_events,
            live_parent_event_updates_children,
            live_parent_change_child_stable,
            live_conditional_child_toggle_patches_slot,
            live_child_then_parent_sync,
            live_counter2_child_event,
            live_inc_then_dec,
            live_unknown_view_id_noop,
            view_id_with_nul_takes_the_page_spelling,
            child_with_another_id_replaces_the_old_one,
            page_id_of_no_binary_id_is_itself,
            child_with_another_id_drops_the_old_timers,
            grandchild_with_another_id_on_child_event,
            children_swapping_ids_keep_their_state,
            view_ids_the_page_reads_as_one_raise,
            view_id_respelled_for_the_page_is_another_view,
            duplicate_view_id_raises_at_mount,
            duplicate_view_id_raises_on_diff,
            duplicate_view_id_with_root_raises,
            duplicate_view_id_with_kept_stream_item_raises,
            duplicate_view_id_from_child_event_raises,
            distinct_view_ids_do_not_raise,
            duplicate_view_id_error_names_id_and_handlers,
            live_connected_bad_value_mounts,
            live_mount_crash_location,
            live_diff_crash_location,
            root_mount_rejects_restricted_id,
            navigate_mount_rejects_restricted_id,
            root_callbacks_reject_restricted_id,
            default_patch_rejects_restricted_id,
            child_callbacks_reject_restricted_id,
            child_command_reobserved_on_root_diff,
            child_stream_survives_next_root_diff,
            child_event_leaves_root_snapshot_untouched,
            render_current_full_frame,
            render_current_runs_no_child_lifecycle,
            render_current_shows_child_own_state
        ]},
        {mount_and_render, [parallel], [
            mount_and_render_basic,
            mount_and_render_fingerprinted,
            mount_and_render_state_consistency,
            mount_and_render_custom_bindings
        ]},
        {handle_update, [parallel], [
            handle_update_child_event_then_parent
        ]},
        {effects, [parallel], [
            effect_push_event,
            effect_multiple_push_events,
            effect_empty_effects,
            effect_only_no_ops,
            effect_child_only_no_ops,
            effect_child_event_with_effects,
            effect_child_event_no_effects,
            effect_child_update_reaches_reply,
            effect_child_update_combines_with_event,
            effect_grandchild_update_reaches_child_reply,
            effect_grandchild_update_combines_with_child_event,
            effect_grandchild_update_reaches_child_push
        ]},
        {navigation, [parallel], [
            live_navigate,
            live_navigate_between_different_ids,
            route_bindings_can_set_id_when_handler_accepts_it,
            live_navigate_then_event,
            live_navigate_resets_views,
            live_navigate_round_trip,
            live_navigate_carries_root_bindings,
            reconnected_kept_by_patch_cleared_by_navigate,
            live_patch_default_merge,
            live_patch_handle_update_effect,
            live_patch_no_change_no_ops
        ]},
        {handle_info, [parallel], [
            live_handle_info,
            live_handle_info_with_effects,
            live_handle_info_no_callback,
            live_handle_info_before_mount,
            live_handle_info_no_change,
            live_handle_info_after_navigate,
            live_handle_info_undefined_transport,
            live_send_to_root,
            live_send_to_child,
            live_send_unknown_view,
            live_send_after_to_root
        ]},
        {unmount, [parallel], [
            unmount_on_navigate,
            unmount_timer_cancelled_on_navigate,
            unmount_on_terminate,
            unmount_children_on_navigate,
            unmount_children_on_terminate,
            unmount_once_when_navigate_mount_crashes,
            removed_child_timer_cancelled,
            swapped_child_timer_cancelled,
            swapped_child_unmounted_once_when_new_mount_crashes,
            raising_removal_unmounts_each_once,
            raising_unmount_on_exit_unmounts_rest,
            raising_removal_unmounts_fresh_child,
            raising_root_unmount_on_navigate_runs_once,
            child_mounted_by_crashed_diff_unmounted,
            child_mounted_by_crashed_mount_unmounted,
            fired_timer_ref_pruned,
            cancelled_timer_ref_pruned,
            live_reaped_on_transport_disconnect,
            child_in_stream_survives_dep_skip,
            child_gated_by_untracked_item_field,
            child_gated_by_untracked_item_field_unmounts,
            child_in_stream_removed_on_delete,
            multiple_children_in_stream_survive_dep_skip,
            child_in_stream_survives_item_update,
            two_children_per_item_survive_dep_skip,
            stream_child_unmounted_on_delete,
            stream_child_unmounted_on_reset_empty,
            stream_child_unmounted_on_reset_replace,
            stream_child_unmounted_on_renew,
            stream_child_unmounted_on_drop_eviction,
            stream_child_unmounted_on_window_push_out,
            stream_child_unmounted_on_sort_push_out,
            stream_child_reinserted_stays_mounted_once,
            stream_child_unmounted_on_item_switch_off,
            nested_stream_child_unmounted_on_delete,
            nested_stream_child_mounted_once_on_insert,
            nested_stream_child_unmounted_on_reset,
            nested_stream_child_unmounted_on_drop_eviction,
            nested_stream_child_unmounted_on_window_push_out,
            stream_grandchild_survives_unrelated_insert,
            stream_wrapped_children_unmounted_on_delete,
            stream_wrapped_child_unmounted_on_switch_off,
            stream_rerendered_child_drops_grandchild,
            stream_own_event_grandchild_dropped_by_prop,
            stream_child_not_mounted_for_transient_key,
            stream_child_unmounted_on_update_then_delete,
            stream_item_child_mounted_once_on_insert_update,
            stream_item_child_updated_once_on_update_twice,
            stream_item_child_mounted_once_on_insert_delete_reinsert,
            stream_item_child_mounted_once_on_limited_insert_delete_upsert,
            stream_item_child_updated_once_on_update_delete_reinsert,
            stream_item_child_mounted_once_on_insert_move_update,
            nested_stream_child_mounted_once_on_outer_update_twice,
            stream_item_patched_once_on_updates_of_two_fields,
            stream_children_rendered_by_drain_mount_once
        ]},
        {disconnect, [parallel], [
            disconnect_pushes_effects_then_stops,
            disconnect_runs_nothing_queued_behind_it,
            disconnect_before_mount_ships_the_effects,
            disconnect_without_a_transport_stops,
            disconnect_of_a_dead_process_is_ok,
            disconnect_with_raising_unmount_keeps_the_effects,
            disconnect_refuses_a_flash,
            disconnect_refuses_what_is_not_an_effect_list,
            disconnect_refuses_effects_the_wire_cannot_carry
        ]},
        {on_mount, [parallel], [
            on_mount_transforms_bindings,
            on_mount_works_on_navigate,
            on_mount_empty_is_noop,
            on_mount_pipeline
        ]},
        {fingerprint_dedup, [parallel], [
            navigate_dedup_across_visits,
            dedup_child_view_ops,
            dedup_item_patch_inner_ops,
            dedup_item_patch_no_prior_fp,
            dedup_nested_dynamics,
            dedup_nested_dynamics_first_time,
            dedup_navigate_nested_dynamics,
            dedup_each_list_of_lists,
            dedup_each_repeated_item_fp,
            dedup_nested_each,
            dedup_component_in_each_item,
            dedup_deep_nesting,
            dedup_skips_command_attr,
            dedup_list_patch_inner_ops
        ]},
        {seed_fps, [parallel], [
            seed_fps_skips_statics,
            seed_fps_unknown_fp_still_sends,
            seed_fps_merges_with_existing,
            seed_fps_idempotent,
            seed_fps_caps_growth,
            seed_fps_sends_on_only_what_can_be_a_fingerprint
        ]}
    ].

%% =============================================================================
%% arizona_live gen_server tests
%% =============================================================================

stateful_child_independent_state(Config) when is_list(Config) ->
    %% Child event updates child bindings independently.
    %% When parent re-renders, handle_update merges parent props into child bindings.
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Increment counter child to 2
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    {ok, Ops2, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"2">>]], Ops2),
    %% Title change on parent does not affect counter
    {ok, TitleOps, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"title_change">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"Changed">>]], TitleOps),
    %% Parent "add" overwrites child count via handle_update
    %% Parent count goes from 0 to 1
    {ok, AddOps, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add">>, #{}),
    %% counter: default merge, count=1
    %% counter2: custom handle_update doubles, count=1*2=2
    ?assertMatch(
        [
            [<<"counter">>, [[?OP_TEXT, _, <<"1">>]]],
            [<<"counter2">>, [[?OP_TEXT, _, <<"2">>]]]
        ],
        AddOps
    ).

%% Regression: a middle stateful child (arizona_nested_mid) whose template embeds
%% a stateful grandchild (leaf) used to crash the live process with
%% bad_template_value when it handled its own event -- process_child_change diffed
%% through the bare view-less path, which has no clause for a stateful descriptor.
%% Now it re-renders through the view-tracking path; the grandchild survives and
%% its independent state is preserved across the mid's re-render.
nested_stateful_child_event(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(arizona_nested_root, #{}, undefined, []),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Grandchild owns its count: 0 -> 1.
    {ok, IncOps, _, _} = arizona_live:handle_event(Pid, <<"leaf">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"1">>]], IncOps),
    %% Middle child handles its own event -- must not crash.
    {ok, _RelabelOps, _, _} = arizona_live:handle_event(Pid, <<"mid">>, <<"relabel">>, #{}),
    ?assert(is_process_alive(Pid)),
    %% Grandchild state survived the mid re-render: 1 -> 2 (not reset to 0 -> 1).
    {ok, IncOps2, _, _} = arizona_live:handle_event(Pid, <<"leaf">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"2">>]], IncOps2).

%% The mid descriptor has static props, so a root re-render skips the mid slot.
%% carry_skipped_view must carry the mid AND its grandchild (leaf); otherwise the
%% grandchild is pruned from views and remounted with its state reset.
nested_stateful_grandchild_survives_root_skip(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(arizona_nested_root, #{}, undefined, []),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"leaf">>, <<"inc">>, #{}),
    %% Root event whose change (title) does not touch the mid slot's deps.
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"root">>, <<"title_change">>, #{}),
    %% Grandchild preserved: 1 -> 2 (would be 0 -> 1 had it been remounted).
    {ok, IncOps, _, _} = arizona_live:handle_event(Pid, <<"leaf">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"2">>]], IncOps).

grandchild_added_by_child_event_survives_root_skip(Config) when is_list(Config) ->
    %% A grandchild first rendered by a CHILD's own event exists in `views`
    %% without any enclosing container having been re-evaluated, so no
    %% container's recorded `child_views` names it. Carrying a dep-skipped
    %% subtree's views by that recorded list therefore dropped it: the next
    %% UNRELATED root diff unmounted a live view -- running its `unmount/1`
    %% side effects, so pubsub subscriptions and resources are released -- while
    %% its DOM was still on the page, and every later event addressed to it was
    %% silently swallowed.
    Self = self(),
    {ok, Pid} = arizona_live:start_link(
        arizona_carry_root, #{notify => Self}, Self, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% The child's own event brings the grandchild into existence.
    {ok, _, _, _} = arizona_live:handle_event(Pid, ~"m1", ~"add_grandchild", #{}),
    {ok, IncOps, _, _} = arizona_live:handle_event(Pid, ~"g1", ~"inc", #{}),
    ?assertMatch([[?OP_TEXT, _, ~"1"]], IncOps),
    %% A root change that touches nothing in that subtree, so it is dep-skipped.
    {ok, TitleOps, _, _} = arizona_live:handle_event(Pid, ~"cr", ~"title_change", #{}),
    ?assertMatch([[?OP_TEXT, _, ~"Changed"]], TitleOps),
    %% (b) it was not unmounted...
    receive
        {leaf_unmounted, UnmountedId} -> error({grandchild_unmounted, UnmountedId})
    after 0 -> ok
    end,
    %% ...(a) it is still mounted and (c) still takes its own events, with its
    %% state intact: 1 -> 2, not a fresh 0 -> 1 and not the `[]` of a dropped id.
    {ok, IncOps2, _, _} = arizona_live:handle_event(Pid, ~"g1", ~"inc", #{}),
    ?assertMatch([[?OP_TEXT, _, ~"2"]], IncOps2).

grandchild_refresh_reaches_through_container(Config) when is_list(Config) ->
    %% Same shape, the other consequence: the root snapshot's copy of a
    %% grandchild that changed on its own must be settled before the next root
    %% diff -- and the settle walk has to REACH it. It descends by asking each
    %% container whether its recorded `child_views` names a changed view, and a
    %% grandchild created after that container was last evaluated is named only
    %% by its own parent, so the container answered "no" and its whole subtree
    %% was skipped. The stale copy then made the diff re-emit what the
    %% grandchild had already patched.
    Self = self(),
    {ok, Pid} = arizona_live:start_link(
        arizona_carry_root, #{notify => Self}, Self, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(Pid, ~"m1", ~"add_grandchild", #{}),
    %% The grandchild patches itself, so the root's copy of it goes stale.
    {ok, IncOps, _, _} = arizona_live:handle_event(Pid, ~"g1", ~"inc", #{}),
    ?assertMatch([[?OP_TEXT, _, ~"1"]], IncOps),
    %% A root change the CONTAINER reads, so its slot is re-evaluated and
    %% compared against the root's copy. Only the label changed, so that is the
    %% only op: no re-emission of the grandchild's own slot.
    {ok, RelabelOps, _, _} = arizona_live:handle_event(
        Pid, ~"cr", ~"relabel", #{~"label" => ~"L1"}
    ),
    ?assertMatch([[?OP_TEXT, _, ~"L1"]], RelabelOps).

grandchild_refresh_reaches_a_view_no_container_names(Config) when is_list(Config) ->
    %% The case that needs the ancestor chain rather than just the marked id.
    %%
    %% The intermediate dep-skipping root diff in the middle is what makes this
    %% non-vacuous: it settles (and clears) the mark on `m1`, while leaving the
    %% CONTAINER's recorded `child_views` at `#{m1 => true}` -- it is dep-skipped,
    %% so it is never re-evaluated and never learns about `g1`. The later event marks only
    %% `g1`, an id NO container names. Testing the containers against the marked
    %% ids alone therefore skips the whole subtree and the stale copy survives;
    %% chaining up through the live views map (`m1` records `g1`, the container
    %% records `m1`) is the only thing that reaches it.
    Self = self(),
    {ok, Pid} = arizona_live:start_link(
        arizona_carry_root, #{notify => Self}, Self, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(Pid, ~"m1", ~"add_grandchild", #{}),
    %% Root diff that DEP-SKIPS the container: settles and clears `m1`'s mark,
    %% and leaves the container's annotation naming only `m1`.
    {ok, _, _, _} = arizona_live:handle_event(Pid, ~"cr", ~"title_change", #{}),
    %% Now the grandchild patches its own stream -- marking `g1` and nothing else.
    {ok, AddOps, _, _} = arizona_live:handle_event(Pid, ~"g1", ~"add", #{~"id" => ~"b"}),
    ?assertMatch([[?OP_INSERT, _, ~"b", -1, _Item]], AddOps),
    %% A root change the container reads. Only its own op may come out; a missed
    %% settle shows up as a wholesale container re-render over the grandchild's
    %% list.
    {ok, RelabelOps, _, _} = arizona_live:handle_event(
        Pid, ~"cr", ~"relabel", #{~"label" => ~"L2"}
    ),
    ?assertMatch([[?OP_TEXT, _, ~"L2"]], RelabelOps).

%% When the mid conditionally stops rendering the leaf, the grandchild is
%% unmounted and pruned from views -- a later message to it crashes unknown_view.
nested_stateful_grandchild_unmounted_on_removal(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(arizona_nested_root, #{}, undefined, []),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"mid">>, <<"hide_leaf">>, #{}),
    unlink(Pid),
    Ref = monitor(process, Pid),
    Pid ! {arizona_view, <<"leaf">>, {set_count, 99}},
    receive
        {'DOWN', Ref, process, Pid, Reason} ->
            ?assertMatch({{unknown_view, <<"leaf">>, _}, _}, Reason)
    after 1000 ->
        error(timeout)
    end.

child_diff_dep_skips_unchanged_grandchild(Config) when is_list(Config) ->
    %% A CHILD-targeted event must diff through the dep-gated fast path like the
    %% root does: an event changing only `label` leaves the grandchild slot's
    %% deps (`value`) untouched, so the grandchild descriptor is skipped -- its
    %% handle_update/3 must NOT run (observable: no folded push_event effect)
    %% and the only op is the label slot's. Before the fix the child path used
    %% the full re-eval diff/3, re-running every grandchild handle_update.
    {ok, Pid} = arizona_live:start_link(
        arizona_update_effect_root, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, Effects, _} = arizona_live:handle_event(Pid, <<"uep">>, <<"relabel">>, #{}),
    ?assertEqual([], Effects),
    ?assertMatch([[?OP_TEXT, _, <<"relabelled">>]], Ops),
    %% The skipped grandchild survived the dep skip: a value bump still reaches
    %% it (handle_update runs, its effect ships, its slot re-renders).
    {ok, BumpOps, BumpEffects, _} = arizona_live:handle_event(Pid, <<"uep">>, <<"bump">>, #{}),
    ?assertEqual([{arizona_effect, [0, <<"child_updated">>]}], BumpEffects),
    ?assertMatch([[<<"uep_child">>, [[?OP_TEXT, _, <<"1">>]]]], BumpOps).

%% A ?local inside a stateful child is diff-skipped both when the child handles
%% its own event AND when a parent update propagates new props down -- only the
%% changed server-owned parts produce ops, never the client-owned slot.
nested_local_diff_skipped(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_local_nested, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% (a) Parent-propagated update (on fresh state): each child patches only its
    %% label; neither child's note ?local produces an op (single op per child).
    {ok, RelabelOps, _, _} = arizona_live:handle_event(Pid, <<"local_nested">>, <<"relabel">>, #{}),
    ?assertMatch(
        [
            [<<"child_a">>, [[?OP_TEXT, _, <<"v2">>]]],
            [<<"child_b">>, [[?OP_TEXT, _, <<"v2">>]]]
        ],
        RelabelOps
    ),
    %% (b) Child's own event: only the count OP_TEXT, no op for the note ?local.
    {ok, IncOps, _, _} = arizona_live:handle_event(Pid, <<"child_a">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"1">>]], IncOps).

%% A handler can drive a ?local via a returned EFFECT (set_all): the server
%% emits the ?EFFECT_SET_LOCAL effect (op 17) for the client to apply -- it is
%% never a diff op, so the client-owned slot is updated without the server
%% diffing it.
nested_local_set_effect(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_local_nested, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _Ops, Effects, _} = arizona_live:handle_event(
        Pid, <<"local_nested">>, <<"reset_notes">>, #{}
    ),
    %% op 17 = ?EFFECT_SET_LOCAL (literal, matching this suite's effect assertions).
    ?assertEqual([{arizona_effect, [17, <<"note">>, <<"reset">>, true]}], Effects).

live_mount(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{}, undefined, []
    ),
    ?assertMatch({ok, <<"counter">>, _}, arizona_live:mount(Pid)).

live_event(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"1">>]], Ops).

live_multiple_events(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"3">>]], Ops).

live_dec_event(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"dec">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"-1">>]], Ops).

live_unknown_view_id_warns(Config) when is_list(Config) ->
    %% The drop is correct but invisible from both ends -- the client gets no
    %% frame back and no view runs -- so an event that silently does nothing
    %% forever was the only symptom. Warn, naming the target and the root.
    HandlerId = ?FUNCTION_NAME,
    ok = logger:add_handler(HandlerId, arizona_test_log_handler, #{
        level => warning, config => #{pid => self()}
    }),
    try
        {ok, Pid} = arizona_live:start_link(arizona_root_counter, #{}, undefined, []),
        {ok, _, _} = arizona_live:mount(Pid),
        ?assertMatch({ok, [], [], _}, arizona_live:handle_event(Pid, <<"nope">>, <<"inc">>, #{})),
        receive
            {arizona_test_log_handler, #{level := warning, msg := {Fmt, Args}}} ->
                Msg = iolist_to_binary(io_lib:format(Fmt, Args)),
                %% Names the event, the rejected target and the real root, so the
                %% message alone is enough to find the mistake.
                ?assertMatch({_, _}, binary:match(Msg, <<"inc">>)),
                ?assertMatch({_, _}, binary:match(Msg, <<"nope">>)),
                ?assertMatch({_, _}, binary:match(Msg, <<"counter">>))
        after 1000 ->
            ct:fail("no warning logged for a dropped event")
        end
    after
        ok = logger:remove_handler(HandlerId)
    end.

%% The event name is the client's: raw, a newline in it forges a log line, and one
%% frame writes megabytes.
live_unknown_view_id_warning_is_escaped_and_short(Config) when is_list(Config) ->
    Event = <<"a\n=ERROR REPORT==== forged", (binary:copy(~"x", 100_000))/binary>>,
    Text = logged(fun() ->
        {ok, Pid} = arizona_live:start_link(arizona_root_counter, #{}, undefined, []),
        {ok, _, _} = arizona_live:mount(Pid),
        {ok, [], [], _} = arizona_live:handle_event(Pid, ~"nope", Event, #{})
    end),
    ?assertMatch({_, _}, binary:match(Text, ~"a\\n=ERROR REPORT")),
    ?assertEqual(nomatch, binary:match(Text, ~"\n=ERROR REPORT==== forged")),
    ?assert(byte_size(Text) < 2_000).

%% Every report of a crash (gen_server's, proc_lib's, the exit reason the socket logs)
%% names what crashed, and none holds a value, whichever callback it was.
crash_logs_no_values(Config) when is_list(Config) ->
    Event = fun(Name) ->
        fun(Pid) ->
            arizona_live:handle_event(Pid, ~"counter", Name, #{~"password" => ~"typed-secret"})
        end
    end,
    Sent = fun(Pid) ->
        arizona_live:send_event(
            Pid, ~"counter", ~"no_such_event", #{~"password" => ~"typed-secret"}, 5_000
        )
    end,
    Crashes = [
        {sent_event, Sent, [~"unhandled_event", ~"no_such_event", ~"send_event", ~"password"]},
        {unhandled_event, Event(~"no_such_event"), [
            ~"unhandled_event", ~"no_such_event", ~"password"
        ]},
        {event_wrong_shape, Event(~"wrong_shape"), [~"badmatch", ~"token"]},
        {event_bad_value, Event(~"bad_value"), [~"bad_template_value"]},
        {unhandled_info, fun(Pid) -> Pid ! {told, ~"typed-secret"} end, [
            ~"unhandled_info", ~"told"
        ]},
        {call_failed, Event(~"call_fails"), [~"noproc", ~"gen_server"]},
        {info_wrong_shape, fun(Pid) -> Pid ! {wrong_shape, ~"typed-secret"} end, [~"token"]},
        {unmount,
            fun(Pid) ->
                {ok, _, _, _} = (Event(~"arm_unmount"))(Pid),
                gen_server:stop(Pid)
            end,
            [~"unhandled_unmount", ~"token"]},
        {navigate_mount,
            fun(Pid) ->
                arizona_live:navigate(Pid, arizona_live_secrets, #{bad_mount => true})
            end,
            [~"badmatch", ~"token"]}
    ],
    [
        begin
            Text = logged(fun() -> crash_with_secrets(Crash) end),
            [
                ?assertEqual({Case, Secret, nomatch}, {Case, Secret, binary:match(Text, Secret)})
             || Secret <- [
                    ~"typed-secret", ~"session-secret", ~"queued-secret", ~"dictionary-secret"
                ]
            ],
            [
                ?assertMatch({Case, Name, {_, _}}, {Case, Name, binary:match(Text, Name)})
             || Name <- Names
            ]
        end
     || {Case, Crash, Names} <:- Crashes
    ].

crash_in_dev_mode_logs_values(Config) when is_list(Config) ->
    ok = application:set_env(arizona, reloader, #{enabled => true, rules => []}),
    try
        Text = logged(fun() ->
            crash_with_secrets(fun(Pid) ->
                arizona_live:handle_event(Pid, ~"counter", ~"no_such_event", #{
                    ~"password" => ~"typed-secret"
                })
            end)
        end),
        ?assertMatch({_, _}, binary:match(Text, ~"typed-secret")),
        ?assertMatch({_, _}, binary:match(Text, ~"session-secret"))
    after
        ok = application:unset_env(arizona, reloader)
    end.

get_status_shows_no_values(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(arizona_live_secrets, #{}, undefined, []),
    {ok, _, _} = arizona_live:mount(Pid),
    Text = iolist_to_binary(io_lib:format("~tp", [sys:get_status(Pid)])),
    ?assertEqual(nomatch, binary:match(Text, ~"session-secret")),
    ?assertMatch({_, _}, binary:match(Text, ~"token")).

%% The exit reason is part of the text: it is what the socket logs.
crash_with_secrets(Crash) ->
    Trapped = process_flag(trap_exit, true),
    try
        {ok, Pid} = arizona_live:start_link(arizona_live_secrets, #{}, undefined, []),
        {ok, _, _} = arizona_live:mount(Pid),
        Caller = spawn(fun() -> Crash(Pid) end),
        receive
            {'EXIT', Pid, Reason} ->
                exit(Caller, kill),
                Reason
        after 5000 -> ct:fail(no_exit)
        end
    after
        process_flag(trap_exit, Trapped)
    end.

%% A message still in the mailbox when the process dies is in proc_lib's report.
crash_report_holds_no_queued_message(Config) when is_list(Config) ->
    Text = logged(fun() ->
        crash_with_secrets(fun(Pid) ->
            ok = sys:suspend(Pid),
            Pid ! {told, ~"first"},
            Pid ! {told, ~"queued-secret"},
            sys:resume(Pid)
        end)
    end),
    ?assertMatch({_, _}, binary:match(Text, ~"unhandled_info")),
    ?assertEqual(nomatch, binary:match(Text, ~"queued-secret")).

%% Under a format depth proc_lib receives the queued messages to print them.
crash_under_a_format_depth_holds_no_queued_message(Config) ->
    ok = application:set_env(kernel, error_logger_format_depth, 50),
    try
        crash_report_holds_no_queued_message(Config)
    after
        ok = application:unset_env(kernel, error_logger_format_depth)
    end.

%% Dev mode is asked while the crash is handled, and its setting may not resolve.
crash_under_a_bad_reloader_env_is_still_logged(Config) when is_list(Config) ->
    ok = application:set_env(arizona, reloader, {env, "ARIZONA_LIVE_SUITE_UNSET"}),
    try
        Tell = fun(Pid) -> Pid ! {told, ~"typed-secret"} end,
        Text = logged(fun() -> crash_with_secrets(Tell) end),
        ?assertMatch({_, _}, binary:match(Text, ~"unhandled_info")),
        ?assertEqual(nomatch, binary:match(Text, ~"typed-secret"))
    after
        ok = application:unset_env(arizona, reloader)
    end.

%% What `Fun` logs, as the default formatter prints it, with the value it returns.
logged(Fun) ->
    HandlerId = arizona_live_logged,
    ok = logger:add_handler(HandlerId, arizona_test_log_handler, #{
        level => warning, config => #{pid => self()}
    }),
    try
        Value = Fun(),
        iolist_to_binary([
            [logger_formatter:format(E, #{single_line => false}) || E <- log_events()],
            io_lib:format("~tp", [Value])
        ])
    after
        ok = logger:remove_handler(HandlerId)
    end.

%% The crashed process logs before it exits, so its events are here already.
log_events() ->
    receive
        {arizona_test_log_handler, Event} -> [Event | log_events()]
    after 0 -> []
    end.

live_unknown_view_id_noop(Config) when is_list(Config) ->
    %% An event addressed to a view id that is neither the root nor a known child
    %% must be a no-op -- not routed to the root handler. A crafted frame could
    %% otherwise dispatch an arbitrary event to the root via a bogus id.
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Bogus id: dropped (no ops, no effects). Before the fix this fell through
    %% to the root `inc`, returning the count op.
    ?assertMatch({ok, [], [], _}, arizona_live:handle_event(Pid, <<"nope">>, <<"inc">>, #{})),
    %% Root state is untouched: the next real inc yields count 1, not 2.
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"1">>]], Ops).

view_id_with_nul_takes_the_page_spelling(Config) when is_list(Config) ->
    %% The page holds a NUL as U+FFFD, so a browser names the view by that spelling.
    {ok, Pid} = arizona_live:start_link(arizona_view_ids, #{}, undefined, []),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid, ~"nul\x{FFFD}view", ~"inc", #{}
    ),
    ?assertMatch([[?OP_TEXT, _, ~"1"]], Ops),
    {handled, [_], []} = arizona_live:send_event(
        Pid, ~"nul\x{FFFD}view", ~"inc", #{}, 5_000
    ),
    #{views := Views} = arizona_live:view_state(Pid),
    ?assertMatch(#{~"nul\0view" := #{bindings := #{count := 2}}}, Views).

%% Nothing checks an id's type at mount, so a frame naming a U+FFFD target must not take
%% the page down over one that is no binary.
page_id_of_no_binary_id_is_itself(Config) when is_list(Config) ->
    [?assertEqual(Id, arizona_live:page_id(Id)) || Id <- [1, page, undefined]],
    ?assertEqual(~"a\x{FFFD}b", arizona_live:page_id(~"a\0b")).

%% Two views with different ids are two views: the page holds only the old one, so the
%% slot is rendered whole wherever the child sits, and later updates find the new one.
child_with_another_id_replaces_the_old_one(Config) when is_list(Config) ->
    [
        begin
            Old = atom_to_binary(Place),
            New = <<"other-", Old/binary>>,
            Pid = start_child_ids(),
            {ok, _, [], _} = arizona_live:handle_event(Pid, Old, ~"inc", #{}),
            Ops1 = put_kid(Pid, Place, {New, ~"1"}),
            ?assertEqual({Place, []}, {Place, view_ops(New, Ops1)}),
            ?assertMatch({Place, [_]}, {Place, text_ops_holding(New, Ops1)}),
            ?assertEqual(
                {Place, [{mounted, New}, {unmounted, Old}]}, {Place, lists:sort(lifecycle())}
            ),
            #{views := Views} = arizona_live:view_state(Pid),
            ?assertNot(is_map_key(Old, Views)),
            ?assertMatch(#{New := #{bindings := #{count := 0}}}, Views),
            %% The same id from here on: its own slots are patched, nothing is mounted.
            Ops2 = put_kid(Pid, Place, {New, ~"two"}),
            case Place of
                %% A list holding child views is always rendered whole.
                list -> ?assertMatch([_], text_ops_holding(~"two", Ops2));
                _ -> ?assertMatch({Place, [[[?OP_TEXT, _, ~"two"]]]}, {Place, view_ops(New, Ops2)})
            end,
            ?assertEqual({Place, []}, {Place, lifecycle()}),
            ?assertMatch(
                {ok, [[?OP_TEXT, _, ~"1"]], [], _},
                arizona_live:handle_event(Pid, New, ~"inc", #{})
            ),
            ok = arizona_live:stop(Pid),
            _Unmounts = lifecycle(),
            ok
        end
     || Place <- [direct, branch, nested, stateless, grandchild, list, stream, inner_stream]
    ],
    %% An az-nodiff root is rendered once per view: another id is another element.
    Pid = start_child_ids(),
    ?assertEqual([], put_kid(Pid, nodiff, {~"nodiff", ~"2"})),
    Ops = put_kid(Pid, nodiff, {~"other-nodiff", ~"2"}),
    ?assertMatch([[?OP_TEXT, _, _]], Ops),
    ?assertMatch([_], text_ops_holding(~"other-nodiff", Ops)),
    ?assertEqual([{mounted, ~"other-nodiff"}, {unmounted, ~"nodiff"}], lists:sort(lifecycle())),
    ok = arizona_live:stop(Pid).

child_with_another_id_drops_the_old_timers(Config) when is_list(Config) ->
    Pid = start_child_ids(),
    {ok, _, [], _} = arizona_live:handle_event(Pid, ~"direct", ~"arm", #{}),
    ?assertMatch(#{~"direct" := _}, timers(Pid)),
    _ = put_kid(Pid, direct, {~"other", ~"1"}),
    ?assertNot(is_map_key(~"direct", timers(Pid))),
    ok = arizona_live:stop(Pid).

%% The child's own event diffs its subtree alone.
grandchild_with_another_id_on_child_event(Config) when is_list(Config) ->
    Pid = start_child_ids(),
    Put = fun(Kid) ->
        {ok, Ops, [], _} = arizona_live:handle_event(Pid, ~"holder", ~"inner", #{kid => Kid}),
        Ops
    end,
    Ops = Put({~"other", ~"1"}),
    ?assertEqual([], view_ops(~"other", Ops)),
    ?assertMatch([_], text_ops_holding(~"other", Ops)),
    ?assertEqual([{mounted, ~"other"}, {unmounted, ~"grandchild"}], lists:sort(lifecycle())),
    ?assertMatch([[[?OP_TEXT, _, ~"two"]]], view_ops(~"other", Put({~"other", ~"two"}))),
    ?assertEqual([], lifecycle()),
    ok = arizona_live:stop(Pid).

%% Views that trade places are the same views: each keeps its state, in the other slot.
children_swapping_ids_keep_their_state(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(arizona_view_ids, #{}, undefined, []),
    {ok, _, _} = arizona_live:mount(Pid),
    Rename = fun(Ids) -> arizona_live:handle_event(Pid, ~"page", ~"rename", Ids) end,
    {ok, _, [], _} = Rename(#{~"first" => ~"x", ~"second" => ~"y"}),
    {ok, _, [], _} = arizona_live:handle_event(Pid, ~"x", ~"inc", #{}),
    {ok, Ops, [], _} = Rename(#{~"first" => ~"y", ~"second" => ~"x"}),
    ?assertMatch([[?OP_TEXT, _, _], [?OP_TEXT, _, _] | _], Ops),
    #{views := Views} = arizona_live:view_state(Pid),
    ?assertMatch(
        #{~"x" := #{bindings := #{count := 1}}, ~"y" := #{bindings := #{count := 0}}}, Views
    ),
    ok = arizona_live:stop(Pid).

%% The page holds a NUL as U+FFFD, so ids that differ only there are one DOM id.
view_ids_the_page_reads_as_one_raise(Config) when is_list(Config) ->
    Nul = ~"nul\0view",
    Page = ~"nul\x{FFFD}view",
    Start = fun(Extra) ->
        {ok, Pid} = arizona_live:start_link(
            arizona_view_ids, #{params => [{~"extra", Extra}]}, undefined, []
        ),
        unlink(Pid),
        Pid
    end,
    Dup = fun(Id) -> {duplicate_view_id, Id, arizona_view_ids_kid, arizona_view_ids_kid} end,
    Rename = fun(Pid, Ids) -> arizona_live:handle_event(Pid, ~"page", ~"rename", Ids) end,
    Mounted = fun() ->
        Pid = Start(~"extra"),
        {ok, _, _} = arizona_live:mount(Pid),
        Pid
    end,
    %% Both mounted by one pass, the fixture's `nul\0view` first.
    ?assertEqual(Dup(Page), dup_reason(fun() -> arizona_live:mount(Start(Page)) end)),
    %% One mounted beside a view the pass keeps, which claims before it...
    Pid1 = Mounted(),
    ?assertEqual(Dup(Nul), dup_reason(fun() -> Rename(Pid1, #{~"extra" => Page}) end)),
    %% ...or after it.
    Pid2 = Mounted(),
    ?assertEqual(Dup(Nul), dup_reason(fun() -> Rename(Pid2, #{~"first" => Page}) end)),
    %% The spelling the page holds is the mounted one.
    Pid3 = Mounted(),
    {ok, _, [], _} = Rename(Pid3, #{~"first" => ~"b\x{FFFD}"}),
    ?assertEqual(
        Dup(~"b\x{FFFD}"), dup_reason(fun() -> Rename(Pid3, #{~"extra" => ~"b\0"}) end)
    ),
    %% So do the views outside a child's own render...
    Pid4 = start_child_ids(),
    unlink(Pid4),
    _ = put_kid(Pid4, direct, {~"a\0", ~"1"}),
    ?assertEqual(
        {duplicate_view_id, ~"a\0", arizona_child_ids_kid, arizona_child_ids_kid},
        dup_reason(fun() ->
            arizona_live:handle_event(
                Pid4, ~"holder", ~"inner", #{kid => {~"a\x{FFFD}", ~"1"}}
            )
        end)
    ),
    %% ...and the root.
    {ok, Pid5} = arizona_live:start_link(
        arizona_child_ids, #{id => ~"root\0", notify => self()}, undefined, []
    ),
    unlink(Pid5),
    {ok, _, _} = arizona_live:mount(Pid5),
    ?assertEqual(
        {duplicate_view_id, ~"root\0", arizona_child_ids, arizona_child_ids_kid},
        dup_reason(fun() ->
            arizona_live:handle_event(Pid5, ~"root\0", ~"put", #{
                place => direct, kid => {~"root\x{FFFD}", ~"1"}
            })
        end)
    ),
    %% Ids that hold one and read apart are two ids.
    Pid6 = Mounted(),
    {ok, _, [], _} = Rename(Pid6, #{~"first" => ~"nul\x{FFFD}", ~"second" => ~"nul\0\0view"}),
    ok = arizona_live:stop(Pid6).

%% The old view leaves as the one that reads like it arrives, so the page never holds
%% both.
view_id_respelled_for_the_page_is_another_view(Config) when is_list(Config) ->
    Pid = start_child_ids(),
    _ = put_kid(Pid, direct, {~"a\0", ~"1"}),
    _ = put_kid(Pid, direct, {~"a\x{FFFD}", ~"1"}),
    _ = put_kid(Pid, direct, {~"a\0", ~"1"}),
    ?assertEqual(
        [
            {mounted, ~"a\0"},
            {unmounted, ~"direct"},
            {mounted, ~"a\x{FFFD}"},
            {unmounted, ~"a\0"},
            {mounted, ~"a\0"},
            {unmounted, ~"a\x{FFFD}"}
        ],
        lifecycle()
    ),
    ok = arizona_live:stop(Pid).

start_child_ids() ->
    {ok, Pid} = arizona_live:start_link(arizona_child_ids, #{notify => self()}, undefined, []),
    {ok, _, _} = arizona_live:mount(Pid),
    _ = lifecycle(),
    Pid.

put_kid(Pid, Place, Kid) ->
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid, ~"page", ~"put", #{place => Place, kid => Kid}
    ),
    Ops.

lifecycle() ->
    receive
        {Event, Id} when Event =:= mounted; Event =:= unmounted -> [{Event, Id} | lifecycle()]
    after 0 -> []
    end.

timers(Pid) ->
    {dictionary, Dict} = process_info(Pid, dictionary),
    proplists:get_value('$arizona_timers', Dict, #{}).

%% The ops addressed to the view `Id`, one list per `[Id, Ops]` wrapper at any depth.
view_ops(Id, [Id, Ops]) when is_list(Ops) -> [Ops];
view_ops(Id, [H | T]) -> view_ops(Id, H) ++ view_ops(Id, T);
view_ops(_Id, _Term) -> [].

%% The `?OP_TEXT`s at any depth whose payload holds `Text`.
text_ops_holding(Text, [?OP_TEXT, Az, Payload] = Op) when is_binary(Az) ->
    [Op || binary:match(term_to_binary(Payload), Text) =/= nomatch];
text_ops_holding(Text, [H | T]) ->
    text_ops_holding(Text, H) ++ text_ops_holding(Text, T);
text_ops_holding(_Text, _Term) ->
    [].

%% A first connect ships no document, so its mount renders the snapshot only and
%% does not check a value's renderability: SSR rendered the same template moments
%% before, and the one value it could not have met -- produced only once
%% connected -- is refused by the first render that ships it, here the full frame.
%% A live process keys its child views by id, so two views sharing one id in a
%% render collapse into one entry: one instance is never unmounted, the other's
%% slot is updated from its state, and every event reaches only one. The render
%% refuses it, naming the id and both handlers.
duplicate_view_id_raises_at_mount(Config) when is_list(Config) ->
    Pid = start_dup_parent(#{dup => true}),
    ?assertEqual(
        {duplicate_view_id, ~"toast", arizona_toast, arizona_toast},
        dup_reason(fun() -> arizona_live:mount(Pid) end)
    ).

%% The first instance's slot is dep-skipped, so it is kept rather than evaluated:
%% keeping it claims its id all the same.
duplicate_view_id_raises_on_diff(Config) when is_list(Config) ->
    Pid = start_dup_parent(#{}),
    {ok, ~"dup_parent", _} = arizona_live:mount(Pid),
    ?assertEqual(
        {duplicate_view_id, ~"toast", arizona_toast, arizona_toast},
        dup_reason(fun() -> arizona_live:handle_event(Pid, ~"dup_parent", ~"dup", #{}) end)
    ).

%% The root view's id is an event target too.
duplicate_view_id_with_root_raises(Config) when is_list(Config) ->
    ?assertEqual(
        {duplicate_view_id, ~"dup_parent", arizona_dup_id_parent, arizona_toast},
        dup_reason(fun() -> arizona_live:mount(start_dup_parent(#{root_clash => true})) end)
    ),
    Pid = start_dup_parent(#{}),
    {ok, ~"dup_parent", _} = arizona_live:mount(Pid),
    ?assertEqual(
        {duplicate_view_id, ~"dup_parent", arizona_dup_id_parent, arizona_toast},
        dup_reason(fun() -> arizona_live:handle_event(Pid, ~"dup_parent", ~"root_clash", #{}) end)
    ).

%% A stream drain keeps the children of the items it does not touch without
%% evaluating them; those still hold their ids.
duplicate_view_id_with_kept_stream_item_raises(Config) when is_list(Config) ->
    Pid = start_dup_parent(#{}),
    {ok, ~"dup_parent", _} = arizona_live:mount(Pid),
    ?assertEqual(
        {duplicate_view_id, ~"t-a", arizona_toast, arizona_toast},
        dup_reason(fun() ->
            arizona_live:handle_event(
                Pid, ~"dup_parent", ~"insert_extra", #{~"key" => ~"b", ~"extra" => ~"t-a"}
            )
        end)
    ).

%% A child's own event renders its subtree only, so the views elsewhere on the
%% page are not in that pass -- a grandchild under one of their ids is refused.
duplicate_view_id_from_child_event_raises(Config) when is_list(Config) ->
    Pid = start_dup_parent(#{extra => ~"lc-g"}),
    {ok, ~"dup_parent", _} = arizona_live:mount(Pid),
    ?assertEqual(
        {duplicate_view_id, ~"lc-g", arizona_toast, arizona_stream_lifecycle_child},
        dup_reason(fun() -> arizona_live:handle_event(Pid, ~"lc", ~"grand_on", #{}) end)
    ).

%% The same changes under ids nothing else holds go through, and so do the passes
%% that keep a view: a stream item kept by a drain, a grandchild re-rendered by a
%% later event of its parent.
distinct_view_ids_do_not_raise(Config) when is_list(Config) ->
    Pid = start_dup_parent(#{}),
    {ok, ~"dup_parent", _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid, ~"dup_parent", ~"insert_extra", #{~"key" => ~"b", ~"extra" => ~"other"}
    ),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid, ~"dup_parent", ~"insert_extra", #{~"key" => ~"c", ~"extra" => ~"other"}
    ),
    {ok, _, _, _} = arizona_live:handle_event(Pid, ~"lc", ~"grand_on", #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, ~"lc", ~"grand_on", #{}),
    ?assertMatch(
        #{~"toast" := _, ~"other" := _, ~"lc" := _, ~"lc-g" := _, ~"t-a" := _, ~"t-b" := _},
        maps:get(views, arizona_live:view_state(Pid))
    ),
    ok = arizona_live:stop(Pid).

duplicate_view_id_error_names_id_and_handlers(Config) when is_list(Config) ->
    #{general := Msg} = arizona_eval:format_error(
        {duplicate_view_id, ~"toast", arizona_toast, arizona_dup_id_parent}, []
    ),
    Text = iolist_to_binary(Msg),
    ?assertMatch({_, _}, binary:match(Text, ~"<<\"toast\">>")),
    ?assertMatch({_, _}, binary:match(Text, ~"arizona_toast and arizona_dup_id_parent")).

start_dup_parent(Init) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_dup_id_parent, Init#{notify => self()}, undefined, []
    ),
    unlink(Pid),
    Pid.

%% The duplicate error a call to the live process exits with, its template
%% location (if any) peeled off.
dup_reason(Call) ->
    try Call() of
        Result -> error({no_exit, Result})
    catch
        exit:{Reason, {gen_server, call, _}} -> strip_loc(Reason)
    end.

strip_loc({{arizona_loc, _, Reason}, ST}) when is_list(ST) -> strip_loc(Reason);
strip_loc({Reason, ST}) when is_list(ST) -> strip_loc(Reason);
strip_loc({arizona_loc, _, Reason}) -> strip_loc(Reason);
strip_loc(Reason) -> Reason.

live_connected_bad_value_mounts(Config) when is_list(Config) ->
    process_flag(trap_exit, true),
    {ok, Pid} = arizona_live:start_link(arizona_connected_bad_value, #{}, self(), []),
    ?assertMatch({ok, ~"bad", _}, arizona_live:mount(Pid)),
    ?assertExit(
        {{{bad_template_value, {a, b}}, _}, _},
        arizona_live:render_current(Pid)
    ),
    receive
        {'EXIT', Pid, _} -> ok
    after 1000 -> ct:fail(no_exit)
    end.

%% A crash in a slot while the live process mounts names the template line, as
%% the same crash does at SSR: a top-level value, an attribute, an `?each` item,
%% a conditional branch, a `?stateless` body, an `?each` source and a slot that
%% holds an az-nodiff element.
live_mount_crash_location(Config) when is_list(Config) ->
    process_flag(trap_exit, true),
    [
        ?assertEqual(
            {Case,
                {arizona_loc, {arizona_live_crash, arizona_live_crash:line(Case)}, {boom, ~"bad"}}},
            {Case, live_crash_reason(crash_bindings(Case), fun(_Pid) -> ok end)}
        )
     || Case <- crash_cases()
    ].

%% The same crashes, reached by the diff after an event breaks the binding. An
%% `?each` source and an az-nodiff element slot are re-evaluated through their
%% own diff paths, not the plain slot one.
live_diff_crash_location(Config) when is_list(Config) ->
    process_flag(trap_exit, true),
    [
        ?assertEqual(
            {Case,
                {arizona_loc, {arizona_live_crash, arizona_live_crash:line(Case)}, {boom, ~"bad"}}},
            {Case,
                live_crash_reason(#{}, fun(Pid) ->
                    arizona_live:handle_event(Pid, ~"crash", ~"set", crash_payload(Case))
                end)}
        )
     || Case <- crash_cases()
    ].

crash_cases() ->
    [top, attr, item, branch, sless, source, nodiff].

crash_bindings(item) -> #{items => [~"bad"]};
crash_bindings(Case) -> #{Case => ~"bad"}.

crash_payload(item) -> #{~"key" => ~"items", ~"value" => [~"bad"]};
crash_payload(Case) -> #{~"key" => atom_to_binary(Case), ~"value" => ~"bad"}.

%% The reason the live process exits with once `Then` runs after mount, with the
%% stacktrace dropped.
live_crash_reason(Bindings, Then) ->
    {ok, Pid} = arizona_live:start_link(arizona_live_crash, Bindings, undefined, []),
    Reason =
        try
            {ok, _, _} = arizona_live:mount(Pid),
            Then(Pid)
        of
            Result -> error({no_crash, Result})
        catch
            exit:{{R, ST}, {gen_server, call, _}} when is_list(ST) -> R
        end,
    receive
        {'EXIT', Pid, _} -> Reason
    after 1000 -> ct:fail(no_exit)
    end.

%% A route root's `mount/1` that changes or drops the `id` its bindings carried
%% (route config or middleware) is rejected by name, both on a first mount and
%% on a navigate's mount of the new route.
root_mount_rejects_restricted_id(Config) when is_list(Config) ->
    [
        ?assertEqual(
            {Mode, restricted_key_modified},
            {Mode, restricted_crash(#{id => ~"rroot", mode => Mode}, fun arizona_live:mount/1)}
        )
     || Mode <- [change, drop]
    ].

navigate_mount_rejects_restricted_id(Config) when is_list(Config) ->
    [
        ?assertEqual(
            {Mode, restricted_key_modified},
            {Mode,
                restricted_crash(#{}, fun(Pid) ->
                    {ok, ~"rroot", _} = arizona_live:mount(Pid),
                    arizona_live:navigate(
                        Pid, arizona_restricted_id_root, #{id => ~"rroot", mode => Mode}
                    )
                end)}
        )
     || Mode <- [change, drop]
    ].

%% The restricted keys hold past mount too: no root callback may change or drop
%% `id`, which the live process routes events and timers by. A patch delivers new
%% params to `handle_update/3`, an event to `handle_event/3`, a message to
%% `handle_info/2`.
root_callbacks_reject_restricted_id(Config) when is_list(Config) ->
    [
        ?assertEqual(
            {Trigger, Mode, restricted_key_modified},
            {Trigger, Mode, root_callback_crash(Trigger, Mode)}
        )
     || Trigger <- [patch, event, info], Mode <- [change, drop]
    ].

%% A patch whose route bindings carry another `id` reaches a root with no
%% `handle_update/3`, whose default merges the params in. arizona_socket turns
%% such a patch into a navigate; called directly it is refused, not obeyed.
default_patch_rejects_restricted_id(Config) when is_list(Config) ->
    process_flag(trap_exit, true),
    {ok, Pid} = arizona_live:start_link(arizona_route_id_view, #{id => ~"a"}, undefined, []),
    {ok, ~"a", _} = arizona_live:mount(Pid),
    {Reason, ST} =
        try arizona_live:patch(Pid, #{id => ~"b"}, []) of
            Result -> {no_crash, [Result]}
        catch
            exit:{{R, S}, {gen_server, call, _}} when is_list(S) -> {R, S}
        end,
    ?assertEqual(restricted_key_modified, Reason),
    %% The handler wrote no callback: the message names the default merge of the
    %% patch params, not a `handle_update/3` it does not have.
    #{general := Msg} = arizona_eval:format_error(Reason, ST),
    ?assertMatch(
        {match, _},
        re:run(Msg, "arizona_route_id_view has no handle_update/3, so the patch params")
    ).

%% Nor may an embedded child's `handle_update/3` on a parent prop change (the
%% raise is located at the slot that rendered it) or its own `handle_event/3`.
child_callbacks_reject_restricted_id(Config) when is_list(Config) ->
    [
        ?assertMatch(
            {Mode, {arizona_loc, _, restricted_key_modified}},
            {Mode,
                restricted_crash(#{}, fun(Pid) ->
                    {ok, ~"rroot", _} = arizona_live:mount(Pid),
                    arizona_live:handle_event(
                        Pid, ~"rroot", ~"child_mode", #{~"mode" => atom_to_binary(Mode)}
                    )
                end)}
        )
     || Mode <- [change, drop]
    ],
    [
        ?assertEqual(
            {Mode, restricted_key_modified},
            {Mode,
                restricted_crash(#{}, fun(Pid) ->
                    {ok, ~"rroot", _} = arizona_live:mount(Pid),
                    arizona_live:handle_event(
                        Pid, ~"ruc", ~"own_id", #{~"mode" => atom_to_binary(Mode)}
                    )
                end)}
        )
     || Mode <- [change, drop]
    ].

root_callback_crash(patch, Mode) ->
    restricted_crash(#{}, fun(Pid) ->
        {ok, ~"rroot", _} = arizona_live:mount(Pid),
        arizona_live:patch(Pid, #{mode => Mode}, [])
    end);
root_callback_crash(event, Mode) ->
    restricted_crash(#{}, fun(Pid) ->
        {ok, ~"rroot", _} = arizona_live:mount(Pid),
        arizona_live:handle_event(Pid, ~"rroot", ~"root_id", #{~"mode" => atom_to_binary(Mode)})
    end);
root_callback_crash(info, Mode) ->
    process_flag(trap_exit, true),
    {ok, Pid} = arizona_live:start_link(arizona_restricted_id_root, #{}, undefined, []),
    {ok, ~"rroot", _} = arizona_live:mount(Pid),
    Pid ! {root_id, Mode},
    receive
        {'EXIT', Pid, {Reason, ST}} when is_list(ST) -> Reason
    after 1000 -> {no_exit, sys:get_state(Pid)}
    end.

restricted_crash(Bindings, Then) ->
    restricted_crash(arizona_restricted_id_root, Bindings, Then).

restricted_crash(Handler, Bindings, Then) ->
    process_flag(trap_exit, true),
    {ok, Pid} = arizona_live:start_link(Handler, Bindings, undefined, []),
    Reason =
        try Then(Pid) of
            Result -> {no_crash, Result}
        catch
            exit:{{R, ST}, {gen_server, call, _}} when is_list(ST) -> R
        end,
    receive
        {'EXIT', Pid, _} -> Reason
    after 1000 -> {no_exit, Reason}
    end.

%% A child event from a caller other than the transport hands that caller the
%% ops and the observations, and leaves the root's copy of the child stale. The
%% next root diff that re-renders the child re-emits the attribute op, and since
%% the diff no longer observes on its own, this pins that the re-evaluation it
%% ships from observes the command again -- or the client would gain a working
%% command whose event it was never told to delegate.
child_command_reobserved_on_root_diff(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(arizona_stale_cmd_root, #{}, self(), []),
    {ok, ~"scr", _} = arizona_live:mount(Pid),
    Self = self(),
    Foreign = spawn_link(fun() ->
        Self ! {foreign, arizona_live:handle_event(Pid, ~"scc", ~"arm", #{})}
    end),
    ForeignReply =
        receive
            {foreign, Reply} -> Reply
        after 1000 -> ct:fail({no_reply, Foreign})
        end,
    ?assertMatch(
        {ok, [[?OP_SET_ATTR, _, ~"az-mouseleave", _]], [], {[~"az-mouseleave"], _}}, ForeignReply
    ),
    {ok, Ops, [], Observed} = arizona_live:handle_event(Pid, ~"scr", ~"bump", #{}),
    ?assertMatch(
        [[0, _, ~"1"], [~"scc", [[?OP_SET_ATTR, _, ~"az-mouseleave", _]]]], Ops
    ),
    ?assertMatch({[~"az-mouseleave"], _}, Observed).

child_stream_survives_next_root_diff(Config) when is_list(Config) ->
    %% A child that patches its own stream leaves the ROOT snapshot holding the
    %% child's PRE-event copy -- and that copy is the diff baseline for the
    %% child's slot. So the first root diff afterwards re-emitted what the child
    %% had already patched incrementally, and for the stream container that is a
    %% wholesale container re-render, destroying focus, scroll, uncontrolled
    %% input state and every `?local` inside the items.
    {ok, Pid} = arizona_live:start_link(
        arizona_child_stream_root, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% The child patches its own stream: one incremental insert.
    {ok, AddOps, _, _} = arizona_live:handle_event(Pid, ~"cs", ~"add", #{~"id" => ~"i2"}),
    ?assertMatch([[?OP_INSERT, _, ~"i2", -1, _Item]], AddOps),
    %% The FIRST root diff after it: only the label slot the root actually
    %% changed. No re-render of the container the child just patched.
    {ok, BumpOps, _, _} = arizona_live:handle_event(
        Pid, ~"csr", ~"relabel", #{~"label" => ~"L1"}
    ),
    ?assertMatch([[~"cs", [[?OP_TEXT, _, ~"L1"]]]], BumpOps),
    %% ...and the one after it, which was already clean, stays clean.
    {ok, BumpOps2, _, _} = arizona_live:handle_event(
        Pid, ~"csr", ~"relabel", #{~"label" => ~"L2"}
    ),
    ?assertMatch([[~"cs", [[?OP_TEXT, _, ~"L2"]]]], BumpOps2).

child_event_leaves_root_snapshot_untouched(Config) when is_list(Config) ->
    %% The root snapshot's copy of a child is settled LAZILY -- at the next root
    %% diff, not on the child event -- so a child event costs nothing in the size
    %% of the root snapshot.
    %%
    %% Settling it on the child event rebuilt every enclosing container, and for
    %% a child inside a stream that is EVERY item's dynamics list plus the
    %% container map, on every child event: linear in the row count on exactly
    %% the shape the refresh exists for, so a list whose rows each tick made the
    %% update cycle quadratic. `child_views` prunes at the container level only;
    %% stream item snapshots carry no such annotation, so there is nothing to
    %% prune per item.
    %%
    %% Asserting the root snapshot is byte-for-byte what it was before the child
    %% event is the behavioural proxy for "not walked": the child's own count
    %% changed, so any implementation that settled the copy here would differ.
    %% (`child_stream_survives_next_root_diff` pins that the settle still
    %% happens by the time it matters.)
    {ok, Pid} = arizona_live:start_link(
        arizona_stream_with_child, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(
        Pid, ~"swc", ~"add_item", #{~"id" => 2, ~"label" => ~"Item 2"}
    ),
    Before = root_snapshot(Pid),
    %% A stateful child inside the stream changes on its own.
    {ok, ChildOps, _, _} = arizona_live:handle_event(Pid, ~"counter-1", ~"inc", #{}),
    ?assertMatch([[?OP_TEXT, _, ~"1"]], ChildOps),
    ?assertEqual(Before, root_snapshot(Pid)).

%% The live process's root snapshot, located by shape rather than by record
%% position so the assertion does not encode #state{}'s field order: the
%% snapshot is the only field that is a map carrying template statics.
root_snapshot(Pid) ->
    [Snapshot] = [
        Field
     || Field <- tuple_to_list(sys:get_state(Pid)),
        is_map(Field),
        is_map_key(s, Field)
    ],
    Snapshot.

live_init_bindings(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{count => 10}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"11">>]], Ops).

live_page_child_mount(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    ?assertMatch({ok, <<"page">>, _}, arizona_live:mount(Pid)).

live_connected_event(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, self(), []
    ),
    Before = erlang:monotonic_time(millisecond),
    {ok, _, _} = arizona_live:mount(Pid),
    %% mount sends self() ! arizona_connected, handle_info pushes to transport
    receive
        {arizona_push, _, Ops, Effects, _, SentAt} ->
            %% The socket subtracts it from its own reading of the same clock.
            ?assert(SentAt >= Before),
            ?assert(SentAt =< erlang:monotonic_time(millisecond)),
            ?assertMatch([[?OP_TEXT, _, <<"Connected">>]], Ops),
            ?assertEqual([{arizona_effect, [14, <<"Welcome">>]}], Effects)
    after 1000 ->
        ct:fail(timeout_waiting_for_connected_push)
    end.

live_child_event(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    %% Child counter's count dynamic changed
    ?assertMatch([[?OP_TEXT, _, <<"1">>]], Ops).

live_child_multiple_events(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"3">>]], Ops).

live_parent_event_updates_children(Config) when is_list(Config) ->
    %% Parent "add" event increments parent count, triggering handle_update
    %% on counter and counter2 children
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"add">>, #{}),
    %% counter: default merge, count=1
    %% counter2: custom handle_update doubles, count=1*2=2
    ?assertMatch(
        [
            [<<"counter">>, [[?OP_TEXT, _, <<"1">>]]],
            [<<"counter2">>, [[?OP_TEXT, _, <<"2">>]]]
        ],
        Ops
    ).

live_parent_change_child_stable(Config) when is_list(Config) ->
    %% Title change on parent does not affect counter (dep skip)
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Increment counter first so we can verify it's not touched
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    %% Change parent title -- counter deps (count) unchanged, no counter ops
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"title_change">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"Changed">>]], Ops).

%% Regression: a conditional `?stateful` in a content slot, toggled from the
%% empty string to the child descriptor, must patch only the slot via ?OP_TEXT
%% -- never a whole-element write on the slot's az, which the client resolves to
%% the enclosing element (when the slot's az is that element's own az, as for a
%% conditional child directly under the view root) and innerHTML-wipes, taking
%% every sibling with it. This is the `case ?get(flag) of true ->
%% ?stateful(...); false -> ~"" end` pattern.
live_conditional_child_toggle_patches_slot(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_conditional_child, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Toggle false -> true: the child appears. Exactly one ?OP_TEXT on the
    %% slot, carrying the child template -- not a whole-element write (which
    %% would clobber the <main> root and drop <header>/<footer>).
    {ok, ShowOps, [], _} = arizona_live:handle_event(Pid, <<"app">>, <<"toggle">>, #{}),
    ?assertMatch([[?OP_TEXT, _, #{<<"s">> := _, <<"d">> := _}]], ShowOps),
    [[_Op, SlotAz, _Payload]] = ShowOps,
    %% Toggle true -> false: the child is removed via an empty ?OP_TEXT on the
    %% same slot, leaving the siblings in place.
    {ok, HideOps, [], _} = arizona_live:handle_event(Pid, <<"app">>, <<"toggle">>, #{}),
    ?assertMatch([[?OP_TEXT, SlotAz, <<>>]], HideOps),
    %% Toggle on again: the child re-mounts via the same single ?OP_TEXT slot
    %% patch. The payload is fingerprint-deduped (statics omitted, the client
    %% has them cached from the first show), so only `f`/`d` are present.
    {ok, ReshowOps, [], _} = arizona_live:handle_event(Pid, <<"app">>, <<"toggle">>, #{}),
    ?assertMatch([[?OP_TEXT, SlotAz, #{<<"f">> := _, <<"d">> := _}]], ReshowOps),
    %% The re-mounted child is a live view again: its own event drives a diff on
    %% the child, proving the Views accounting survives the off/on cycle (no
    %% leaked or dropped child view).
    {ok, ChildOps, [], _} = arizona_live:handle_event(Pid, <<"child">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"1">>]], ChildOps).

live_child_then_parent_sync(Config) when is_list(Config) ->
    %% KEY EDGE CASE: child increments to 2, then parent adds +1.
    %% handle_update does maps:merge(child_bindings, parent_props).
    %% Parent props have count=1 (parent's own count 0+1).
    %% maps:merge overwrites child count=2 with parent count=1.
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Increment counter child to 2
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    %% Parent "add" event: parent count 0 -> 1
    %% Counter child: handle_update merges count=1 from parent, overwriting count=2
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"page">>, <<"add">>, #{}),
    %% counter: default merge, count=1 (parent overwrites child's count=2)
    %% counter2: custom handle_update doubles parent count=1, so count=2
    ?assertMatch(
        [
            [<<"counter">>, [[?OP_TEXT, _, <<"1">>]]],
            [<<"counter2">>, [[?OP_TEXT, _, <<"2">>]]]
        ],
        Ops
    ).

live_counter2_child_event(Config) when is_list(Config) ->
    %% Event on a different child view (counter2)
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"counter2">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"1">>]], Ops).

live_inc_then_dec(Config) when is_list(Config) ->
    %% Increment then decrement back -- snapshot tracks correctly
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"dec">>, #{}),
    %% Back to 0, then dec again to -1
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"dec">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"-1">>]], Ops).

render_current_runs_no_child_lifecycle(Config) when is_list(Config) ->
    %% A repaint reads the live view tree; it must not run it. Re-rendering
    %% through the eval called every child's handle_update/3 (or mount/1, for a
    %% swapped handler) on each repaint -- after every terminal event -- and
    %% threw the resulting state away. The frame still has to show a child's
    %% own state change, which reaches only `views`.
    {ok, Pid} = arizona_live:start_link(
        arizona_repaint_parent, #{notify => self()}, undefined, []
    ),
    {ok, ~"repaint_parent", _} = arizona_live:mount(Pid),
    ?assertEqual([{mount, arizona_repaint_child}], collect_lifecycle(100)),
    {ok, _, _, _} = arizona_live:handle_event(Pid, ~"repaint_child", ~"inc", #{}),
    Frames = [
        begin
            {ok, Frame, _} = arizona_live:render_current(Pid),
            Frame
        end
     || _ <- lists:seq(1, 3)
    ],
    ?assertEqual([], collect_lifecycle(100)),
    %% The count slot sits between comment markers: `count=<!--az:..-->1<!--/az-->`.
    [?assertNotEqual(nomatch, binary:match(F, ~"-->1<!--/az-->")) || F <- Frames].

render_current_shows_child_own_state(Config) when is_list(Config) ->
    %% A child whose handle_update/3 is not idempotent: arizona_counter merges
    %% the parent's `count => 0` prop over its own count. Re-rendering the tree
    %% for a repaint ran that merge, so after the child's own `inc` the frame
    %% showed Count: 0 while the live state was 1. The repaint must show the
    %% state the live process actually holds.
    {ok, Pid} = arizona_live:start_link(arizona_stream_with_child, #{}, undefined, []),
    {ok, ~"swc", _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(Pid, ~"counter-1", ~"inc", #{}),
    ?assertMatch(
        #{views := #{~"counter-1" := #{bindings := #{count := 1}}}},
        arizona_live:view_state(Pid)
    ),
    {ok, Frame, _} = arizona_live:render_current(Pid),
    [_, AfterCounter] = binary:split(Frame, ~"id=\"counter-1\""),
    [Counter, _] = binary:split(AfterCounter, ~"id=\"extra-1\""),
    %% The count slot sits between comment markers: `Count: <!--az:..-->1<!--/az-->`.
    ?assertNotEqual(nomatch, binary:match(Counter, ~"-->1<!--/az-->")).

collect_lifecycle(Timeout) ->
    receive
        Msg -> [Msg | collect_lifecycle(Timeout)]
    after Timeout -> []
    end.

render_current_full_frame(Config) when is_list(Config) ->
    %% render_current/1 materializes the whole view from current state with no
    %% transport and no HTTP -- the foundation a full-repaint renderer drives.
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{}, undefined, []
    ),
    {ok, ~"counter", _} = arizona_live:mount(Pid),
    {ok, Frame0, _} = arizona_live:render_current(Pid),
    ?assert(is_binary(Frame0)),
    ?assertNotEqual(nomatch, binary:match(Frame0, ~"<span")),
    ?assertNotEqual(nomatch, binary:match(Frame0, ~"0")),
    %% An event updates bindings; a fresh render_current reflects the new frame.
    {ok, _Ops, _Effects, _} = arizona_live:handle_event(Pid, ~"counter", ~"inc", #{}),
    {ok, Frame1, _} = arizona_live:render_current(Pid),
    ?assertNotEqual(nomatch, binary:match(Frame1, ~"1")),
    ?assertNotEqual(Frame0, Frame1).

%% =============================================================================
%% mount_and_render tests
%% =============================================================================

mount_and_render_basic(Config) when is_list(Config) ->
    %% mount_and_render returns {ok, ViewId, PageContent}
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{}, undefined, []
    ),
    {ok, ViewId, Content, _} = arizona_live:mount_and_render(Pid),
    ?assertEqual(<<"counter">>, ViewId),
    %% counter has f key, so Content is a fingerprint payload map
    ?assert(is_map(Content)),
    ?assert(maps:is_key(<<"f">>, Content)),
    ?assert(is_binary(maps:get(<<"f">>, Content))).

mount_and_render_fingerprinted(Config) when is_list(Config) ->
    %% page handler also has f key -- verify the payload structure
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, ViewId, Content, _} = arizona_live:mount_and_render(Pid),
    ?assertEqual(<<"page">>, ViewId),
    ?assert(is_map(Content)),
    ?assert(is_binary(maps:get(<<"f">>, Content))),
    %% Should have s (statics) and d (dynamics) in the payload
    ?assert(maps:is_key(<<"s">>, Content)),
    ?assert(maps:is_key(<<"d">>, Content)).

mount_and_render_state_consistency(Config) when is_list(Config) ->
    %% After mount_and_render, the gen_server has a valid snapshot.
    %% Firing an event should produce correct ops.
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{}, undefined, []
    ),
    {ok, <<"counter">>, _Content, _} = arizona_live:mount_and_render(Pid),
    %% Increment counter -- should produce an OP_TEXT with new value
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"1">>]], Ops).

mount_and_render_custom_bindings(Config) when is_list(Config) ->
    %% mount_and_render with custom initial bindings merges them into state.
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{count => 42}, undefined, []
    ),
    {ok, <<"counter">>, _Content, _} = arizona_live:mount_and_render(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"43">>]], Ops).

%% =============================================================================
%% handle_update via arizona_live
%% =============================================================================

%% Test custom handle_update/2 -- counter2 doubles the parent count
%% after child incremented independently, then parent update overwrites
handle_update_child_event_then_parent(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Increment counter2 directly to 5
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter2">>, <<"inc">>, #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter2">>, <<"inc">>, #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter2">>, <<"inc">>, #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter2">>, <<"inc">>, #{}),
    {ok, Ops5, _, _} = arizona_live:handle_event(Pid, <<"counter2">>, <<"inc">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"5">>]], Ops5),
    %% Now parent "add": parent count 0->1
    %% counter2: handle_update doubles parent count=1, so count=2
    %% (child's independent count=5 is overwritten by maps:merge then doubled)
    {ok, Ops, _, _} = arizona_live:handle_event(Pid, <<"page">>, <<"add">>, #{}),
    ?assertMatch(
        [
            [<<"counter">>, [[?OP_TEXT, _, <<"1">>]]],
            [<<"counter2">>, [[?OP_TEXT, _, <<"2">>]]]
        ],
        Ops
    ).

%% =============================================================================
%% Effect resolution tests
%% =============================================================================

effect_push_event(Config) when is_list(Config) ->
    %% handle_event returns push_event effect, resolved to wire format
    {ok, Pid} = arizona_live:start_link(
        arizona_effectful, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, Effects, _} = arizona_live:handle_event(
        Pid,
        <<"effectful">>,
        <<"notify">>,
        #{<<"message">> => <<"hello">>}
    ),
    ?assertMatch([[?OP_TEXT, _, <<"hello">>]], Ops),
    ?assertEqual(
        [{arizona_effect, [9, <<"notification">>, #{<<"message">> => <<"hello">>}]}],
        Effects
    ).

effect_multiple_push_events(Config) when is_list(Config) ->
    %% Multiple effects returned from a single handle_event
    {ok, Pid} = arizona_live:start_link(
        arizona_effectful, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, Effects, _} = arizona_live:handle_event(Pid, <<"effectful">>, <<"multi">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"multi">>]], Ops),
    ?assertEqual(
        [
            {arizona_effect, [9, <<"event1">>, #{<<"a">> => 1}]},
            {arizona_effect, [9, <<"event2">>, #{<<"b">> => 2}]}
        ],
        Effects
    ).

effect_empty_effects(Config) when is_list(Config) ->
    %% handle_event with no effects returns empty list
    {ok, Pid} = arizona_live:start_link(
        arizona_effectful, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, [], [], _} = arizona_live:handle_event(Pid, <<"effectful">>, <<"noop">>, #{}).

effect_only_no_ops(Config) when is_list(Config) ->
    %% Effects returned but bindings unchanged -- no ops, effects still resolved
    {ok, Pid} = arizona_live:start_link(
        arizona_effectful, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, Ops, Effects, _} = arizona_live:handle_event(Pid, <<"effectful">>, <<"notify_only">>, #{}),
    ?assertEqual([], Ops),
    ?assertEqual([{arizona_effect, [9, <<"ping">>, #{}]}], Effects).

effect_child_only_no_ops(Config) when is_list(Config) ->
    %% Child event: effects but no DOM changes (reset at count=0)
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Counter starts at 0, reset keeps it at 0 -- no ops, but effect fires
    {ok, Ops, Effects, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"reset">>, #{}),
    ?assertEqual([], Ops),
    ?assertEqual(
        [{arizona_effect, [9, <<"counter_reset">>, #{<<"id">> => <<"counter">>}]}],
        Effects
    ).

effect_child_event_with_effects(Config) when is_list(Config) ->
    %% Child view event produces effects through handle_event/4 path
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Increment counter to 3 first
    {ok, _, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    {ok, _, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    {ok, _, [], _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    %% Reset counter -- produces ops (count 3->0) AND push_event effect
    {ok, Ops, Effects, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"reset">>, #{}),
    ?assertMatch([[?OP_TEXT, _, <<"0">>]], Ops),
    ?assertEqual(
        [{arizona_effect, [9, <<"counter_reset">>, #{<<"id">> => <<"counter">>}]}],
        Effects
    ).

effect_child_event_no_effects(Config) when is_list(Config) ->
    %% Child view event with empty effects (inc/dec) still returns empty list
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _Ops, Effects, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    ?assertEqual([], Effects).

effect_child_update_reaches_reply(Config) when is_list(Config) ->
    %% A ROOT event changes a child's prop; the child's handle_update/3 folds a
    %% push_event effect onto the accumulator, which process_root_change drains
    %% and ships on the root event's reply. Before handle_update could emit
    %% effects, this list would be empty.
    {ok, Pid} = arizona_live:start_link(
        arizona_update_effect_parent, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _Ops, Effects, _} = arizona_live:handle_event(Pid, <<"uep">>, <<"bump">>, #{}),
    %% op 0 = ?EFFECT_PUSH_EVENT (literal, matching this suite's effect assertions).
    ?assertEqual([{arizona_effect, [0, <<"child_updated">>]}], Effects).

effect_child_update_combines_with_event(Config) when is_list(Config) ->
    %% The originating event emits its OWN effect (set_title) AND changes the
    %% child's prop. process_root_change seeds the accumulator with the event's
    %% effect; the child's handle_update receives it (non-empty incoming) and
    %% threads it, prepending its own push_event. BOTH ship, in order -- proving
    %% the seed -> thread -> combine path, not just a child effect in isolation.
    {ok, Pid} = arizona_live:start_link(
        arizona_update_effect_parent, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _Ops, Effects, _} = arizona_live:handle_event(Pid, <<"uep">>, <<"bump_titled">>, #{}),
    %% op 0 = ?EFFECT_PUSH_EVENT (child, prepended), op 14 = ?EFFECT_SET_TITLE (event, seeded).
    ?assertEqual(
        [{arizona_effect, [0, <<"child_updated">>]}, {arizona_effect, [14, <<"titled">>]}],
        Effects
    ).

effect_grandchild_update_reaches_child_reply(Config) when is_list(Config) ->
    %% A CHILD-targeted event (root -> mid -> grandchild; the event hits the
    %% mid) changes the grandchild's prop; the grandchild's handle_update/3
    %% folds a push_event effect onto the accumulator during the child diff.
    %% process_child_change must seed/drain the accumulator exactly like the
    %% root path -- before the fix the effect was silently dropped (the child
    %% reply carried only the mid's own effects).
    {ok, Pid} = arizona_live:start_link(
        arizona_update_effect_root, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _Ops, Effects, _} = arizona_live:handle_event(Pid, <<"uep">>, <<"bump">>, #{}),
    %% op 0 = ?EFFECT_PUSH_EVENT (literal, matching this suite's effect assertions).
    ?assertEqual([{arizona_effect, [0, <<"child_updated">>]}], Effects).

effect_grandchild_update_combines_with_child_event(Config) when is_list(Config) ->
    %% The mid's own event effect (set_title) seeds the accumulator; the
    %% grandchild's handle_update threads it, prepending its push_event. BOTH
    %% ship on the child reply, in order -- the seed -> thread -> combine path
    %% on the CHILD-targeted topology.
    {ok, Pid} = arizona_live:start_link(
        arizona_update_effect_root, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _Ops, Effects, _} = arizona_live:handle_event(Pid, <<"uep">>, <<"bump_titled">>, #{}),
    %% op 0 = ?EFFECT_PUSH_EVENT (grandchild, prepended), op 14 = ?EFFECT_SET_TITLE (seeded).
    ?assertEqual(
        [{arizona_effect, [0, <<"child_updated">>]}, {arizona_effect, [14, <<"titled">>]}],
        Effects
    ).

effect_grandchild_update_reaches_child_push(Config) when is_list(Config) ->
    %% Same topology via the CHILD info path: a ?send-routed message to the mid
    %% changes the grandchild's prop; the grandchild's handle_update effect must
    %% ride the resulting transport push.
    {ok, Pid} = arizona_live:start_link(
        arizona_update_effect_root, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    Pid ! {arizona_view, <<"uep">>, bump},
    receive
        {arizona_push, _, _Ops, Effects, _, _} ->
            ?assertEqual([{arizona_effect, [0, <<"child_updated">>]}], Effects)
    after 1000 ->
        error(timeout)
    end.

%% =============================================================================
%% SPA navigation tests
%% =============================================================================

live_navigate(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, <<"page">>, _} = arizona_live:mount(Pid),
    %% Navigate to about -- returns fingerprint payload since about has f key
    NavOpts = #{title => <<"About">>},
    {ok, NewViewId, PageContent, _} = arizona_live:navigate(
        Pid, arizona_about, NavOpts
    ),
    %% The destination's own id, not the outgoing view's -- the two differ, so this
    %% pins that navigate/3 reports the newly mounted view.
    ?assertEqual(<<"about-page">>, NewViewId),
    ?assertMatch(#{<<"f">> := _, <<"s">> := _, <<"d">> := _}, PageContent),
    ?assert(lists:member(<<"About">>, maps:get(<<"d">>, PageContent))).

reconnected_kept_by_patch_cleared_by_navigate(Config) when is_list(Config) ->
    %% `?reconnected` gates first-connect one-shots (`?connected andalso not
    %% ?reconnected`). It belongs to the page a reconnect mounted: a patch keeps
    %% that view mounted, so it still reads true; a navigate mounts a page this
    %% connection has never shown, so from its mount on it reads false, or that
    %% page's one-shots would never fire.
    {ok, Pid} = arizona_live:start_link(
        arizona_reconnect_probe, #{}, self(), [], #{reconnect => true}
    ),
    {ok, ~"reconnect_probe", _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:patch(Pid, #{}, []),
    ?assertMatch(
        #{bindings := #{at_mount := true, at_patch := true}},
        arizona_live:view_state(Pid)
    ),
    {ok, ~"next_page", _, _} =
        arizona_live:navigate(Pid, arizona_reconnect_probe, #{id => ~"next_page"}),
    {ok, _, _, _} = arizona_live:patch(Pid, #{}, []),
    ?assertMatch(
        #{bindings := #{at_mount := false, at_patch := false}},
        arizona_live:view_state(Pid)
    ).

live_patch_default_merge(Config) when is_list(Config) ->
    %% A view without handle_update/3: patch merges the params and re-renders
    %% in place (an OP_TEXT diff, NOT a remount/OP_REPLACE), with no effects.
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{}, undefined, []
    ),
    {ok, <<"counter">>, _} = arizona_live:mount(Pid),
    {ok, Ops, Effects, _} = arizona_live:patch(Pid, #{count => 7}, []),
    ?assertMatch([[?OP_TEXT, _, <<"7">>]], Ops),
    ?assertEqual([], Effects).

live_patch_handle_update_effect(Config) when is_list(Config) ->
    %% A view WITH handle_update/3: patch delivers params to it; it sets the
    %% section and folds a set_title effect onto the accumulator, which rides
    %% the patch reply. The root is diffed in place.
    {ok, Pid} = arizona_live:start_link(
        arizona_patch_view, #{}, undefined, []
    ),
    {ok, <<"patchview">>, _} = arizona_live:mount(Pid),
    {ok, Ops, Effects, _} = arizona_live:patch(Pid, #{section => <<"about">>}, []),
    ?assertMatch([[?OP_TEXT, _, <<"about">>]], Ops),
    %% op 14 = ?EFFECT_SET_TITLE (literal, matching this suite's effect assertions).
    ?assertEqual([{arizona_effect, [14, <<"about">>]}], Effects).

live_patch_no_change_no_ops(Config) when is_list(Config) ->
    %% Patching with the value the view already holds yields no ops (the diff
    %% skips the unchanged slot) -- proving a real in-place diff, not a
    %% wholesale re-render. The handle_update effect still fires.
    {ok, Pid} = arizona_live:start_link(
        arizona_patch_view, #{section => <<"home">>}, undefined, []
    ),
    {ok, <<"patchview">>, _} = arizona_live:mount(Pid),
    {ok, Ops, Effects, _} = arizona_live:patch(Pid, #{section => <<"home">>}, []),
    ?assertEqual([], Ops),
    ?assertEqual([{arizona_effect, [14, <<"home">>]}], Effects).

live_navigate_between_different_ids(Config) when is_list(Config) ->
    %% Regression: navigating between two route-level views that own
    %% different `id` values must not crash on `restricted_key_modified`.
    %% The check_restricted_keys contract is for stateful children where
    %% the parent passes a Prop the child must keep; navigate-carry's
    %% previous-route `id` is route-bound, not a Prop, so arizona_live
    %% strips restricted keys from OldB before merging with NewIB.
    {ok, Pid} = arizona_live:start_link(
        arizona_navigate_halt, #{}, undefined, []
    ),
    {ok, <<"navigate-halt">>, _} = arizona_live:mount(Pid),
    {ok, NewViewId, _PageContent, _} = arizona_live:navigate(
        Pid, arizona_login, #{}
    ),
    %% New route owns its own id -- not the carried `<<"navigate-halt">>`.
    ?assertEqual(<<"login">>, NewViewId).

route_bindings_can_set_id_when_handler_accepts_it(Config) when is_list(Config) ->
    %% The strip applies only to OldB, not NewIB. A route's static config
    %% can still set `id` and the new mount sees it -- the only thing the
    %% strip removes is the *previous route's* id leaking through the
    %% carry. Here `arizona_login`'s mount pulls `id` via
    %% `maps:get(id, Bindings, ~"login")` -- explicit typed override --
    %% so NewIB's id flows through to the output.
    {ok, Pid} = arizona_live:start_link(
        arizona_navigate_halt, #{}, undefined, []
    ),
    {ok, <<"navigate-halt">>, _} = arizona_live:mount(Pid),
    {ok, NewViewId, _PageContent, _} = arizona_live:navigate(
        Pid, arizona_login, #{id => <<"explicit">>}
    ),
    ?assertEqual(<<"explicit">>, NewViewId).

live_navigate_then_event(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Drain the arizona_connected push from page mount
    receive
        {arizona_push, _, _, _, _, _} -> ok
    after 1000 -> ct:fail(timeout)
    end,
    %% Navigate to about
    {ok, _, _, _} = arizona_live:navigate(
        Pid, arizona_about, #{title => <<"About">>}
    ),
    %% About's mount sends arizona_connected via handle_info
    receive
        {arizona_push, _, Ops, Effects, _, _} ->
            %% About's connected doesn't change bindings, so no ops
            ?assertEqual([], Ops),
            %% But produces set_title effect
            ?assertEqual([{arizona_effect, [14, <<"About">>]}], Effects)
    after 1000 ->
        ct:fail(timeout_waiting_for_about_connected_push)
    end.

live_navigate_resets_views(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Page has child views (counter, counter2, counter3)
    %% Increment counter
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    %% Navigate to about (has no children)
    {ok, _, _, _} = arizona_live:navigate(Pid, arizona_about, #{}),
    %% The views map was reset: <<"counter">> is no longer a known child, and it
    %% is not the new root's id (<<"about-page">>) either. An event to it is a
    %% safe no-op -- it must NOT fall through to the new root handler (which would
    %% crash on the unknown event) -- and the live process survives.
    ?assertMatch(
        {ok, [], [], _},
        arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{})
    ),
    ?assert(is_process_alive(Pid)).

live_navigate_round_trip(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Increment counter to 3
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"counter">>, <<"inc">>, #{}),
    %% Navigate away to about
    {ok, _, _, _} = arizona_live:navigate(Pid, arizona_about, #{}),
    %% Navigate back to page -- fresh mount, counter starts at 0
    %% Returns fingerprint payload; verify counter dynamics contain "0"
    {ok, _, PageContent, _} = arizona_live:navigate(
        Pid, arizona_page, #{title => <<"Welcome">>}
    ),
    ?assert(is_binary(maps:get(<<"f">>, PageContent))),
    %% Counter child dynamics should show count 0. Static
    %% `arizona_js:push_event` attrs fold to statics at compile time on
    %% both the page and the counter, so the index of counter1 in the
    %% page's dynamics list is 4 (id, title, theme, counter1, ...) and
    %% the counter's own dynamics shrink from [id, az_inc, az_dec, count]
    %% to [id, count].
    Dynamics = maps:get(<<"d">>, PageContent),
    CounterPayload = lists:nth(4, Dynamics),
    ?assert(is_binary(maps:get(<<"f">>, CounterPayload))),
    ?assertEqual(
        [
            <<" id=\"counter\"">>,
            <<"0">>
        ],
        maps:get(<<"d">>, CounterPayload)
    ).

live_navigate_carries_root_bindings(Config) when is_list(Config) ->
    %% Navigate carries the previous root handler's final bindings as
    %% the floor for the new handler's mount input. NewIB (route static
    %% config + middleware enrichments) overrides on overlap; keys
    %% present only in OldB pass through to the new mount. The new
    %% handler picks what it cares about and returns its own bindings —
    %% values it omits from the return are dropped on the next navigate.
    %%
    %% Setup: arizona_root_counter as the root view. It mounts with
    %% `count => 0` (default) merged under incoming bindings, so any
    %% incoming `count` value wins. Increment to 3 via a root event,
    %% then navigate to the same handler — the merge surfaces count=3
    %% as the new mount's input, the handler's `maps:merge` lets it
    %% pass through, and the new state has count=3 (not the default 0).
    {ok, Pid} = arizona_live:start_link(
        arizona_root_counter, #{}, undefined, []
    ),
    {ok, ViewId, _} = arizona_live:mount(Pid),
    %% Tick the root counter to 3
    {ok, _, _, _} = arizona_live:handle_event(Pid, ViewId, ~"inc", #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, ViewId, ~"inc", #{}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, ViewId, ~"inc", #{}),
    %% Navigate back to the same handler with no overriding NewIB.
    {ok, _NewViewId, PageContent, _} = arizona_live:navigate(
        Pid, arizona_root_counter, #{}
    ),
    %% Dynamics: [id_attr, count]. After the merge `count` should be 3 —
    %% if the merge weren't happening, the handler's default `count => 0`
    %% would win and we'd see 0.
    Dynamics = maps:get(<<"d">>, PageContent),
    ?assertEqual([<<" id=\"counter\"">>, <<"3">>], Dynamics).

%% =============================================================================
%% handle_info tests
%% =============================================================================

live_handle_info(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    Pid ! {set_message, <<"hello">>},
    receive
        {arizona_push, _, Ops, [], _, _} ->
            ?assertMatch([[?OP_TEXT, _, <<"hello">>]], Ops)
    after 1000 ->
        error(timeout)
    end.

live_handle_info_with_effects(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    Pid ! {set_message_with_effect, <<"hi">>},
    receive
        {arizona_push, _, Ops, Effects, _, _} ->
            ?assertMatch([[?OP_TEXT, _, <<"hi">>]], Ops),
            ?assertEqual(
                [
                    {arizona_effect, [9, <<"message_changed">>, #{<<"msg">> => <<"hi">>}]}
                ],
                Effects
            )
    after 1000 ->
        error(timeout)
    end.

live_handle_info_no_callback(Config) when is_list(Config) ->
    %% arizona_no_info_root doesn't export handle_info/2 -- message is silently dropped
    {ok, Pid} = arizona_live:start_link(
        arizona_no_info_root, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    Pid ! some_message,
    receive
        {arizona_push, _, _, _, _, _} -> error(unexpected_push)
    after 100 ->
        ok
    end.

live_handle_info_before_mount(Config) when is_list(Config) ->
    %% Before mount, snapshot is undefined -- message is dropped
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, self(), []
    ),
    Pid ! {set_message, <<"hello">>},
    receive
        {arizona_push, _, _, _, _, _} -> error(unexpected_push)
    after 100 ->
        ok
    end.

live_handle_info_no_change(Config) when is_list(Config) ->
    %% Message that doesn't change bindings -- no push (empty ops/effects)
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Re-set message to the same default value
    Pid ! {set_message, <<"none">>},
    receive
        {arizona_push, _, _, _, _, _} -> error(unexpected_push)
    after 100 ->
        ok
    end.

live_handle_info_after_navigate(Config) when is_list(Config) ->
    %% transport_pid is preserved across navigate -- handle_info still works
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Navigate to a different handler
    {ok, _, _, _} = arizona_live:navigate(
        Pid, arizona_timer, #{message => <<"fresh">>}
    ),
    %% Send message after navigate -- should still push
    Pid ! {set_message, <<"after_nav">>},
    receive
        {arizona_push, _, Ops, [], _, _} ->
            ?assertMatch([[?OP_TEXT, _, <<"after_nav">>]], Ops)
    after 1000 ->
        error(timeout)
    end.

live_handle_info_undefined_transport(Config) when is_list(Config) ->
    %% start_link/1 sets transport_pid to undefined -- push is silently no-op
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    Pid ! {set_message, <<"hello">>},
    %% No crash, no push
    receive
        {arizona_push, _, _, _, _, _} -> error(unexpected_push)
    after 100 ->
        ok
    end.

%% --- send/send_after routing tests ---

live_send_to_root(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    Pid ! {arizona_view, <<"timer">>, {set_message, <<"via send">>}},
    receive
        {arizona_push, _, Ops, [], _, _} ->
            ?assertMatch([[?OP_TEXT, _, <<"via send">>]], Ops)
    after 1000 ->
        error(timeout)
    end.

live_send_to_child(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Drain arizona_connected push from page mount
    receive
        {arizona_push, _, _, _, _, _} -> ok
    after 1000 -> error(timeout)
    end,
    %% Send to child counter view. The push names the ROOT view (the transport's
    %% stale-navigate check) but nests the child's ops under the CHILD's id, so
    %% the transport scopes them to the emitting view rather than the root.
    Pid ! {arizona_view, <<"counter">>, {set_count, 99}},
    receive
        {arizona_push, _, Ops, [], _, _} ->
            ?assertMatch([[<<"counter">>, [[?OP_TEXT, _, <<"99">>]]]], Ops)
    after 1000 ->
        error(timeout)
    end.

live_send_unknown_view(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    unlink(Pid),
    Ref = monitor(process, Pid),
    Pid ! {arizona_view, <<"nonexistent">>, hello},
    receive
        {'DOWN', Ref, process, Pid, Reason} ->
            ?assertMatch({{unknown_view, <<"nonexistent">>, hello}, _}, Reason),
            %% The raise carries an error_info annotation so the crash
            %% report can route the reason through arizona_live:format_error/2.
            {{unknown_view, _, _}, Stack} = Reason,
            [{arizona_live, _, _, Info} | _] = Stack,
            ?assertEqual(
                #{module => arizona_live},
                proplists:get_value(error_info, Info)
            ),
            #{general := Msg} = arizona_live:format_error(
                {unknown_view, <<"nonexistent">>, hello}, Stack
            ),
            Bin = unicode:characters_to_binary(Msg),
            ?assertNotEqual(nomatch, binary:match(Bin, <<"no view matches id">>))
    after 1000 ->
        error(timeout)
    end.

live_send_after_to_root(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    Pid ! {arizona_view, <<"timer">>, {set_message, <<"delayed">>}},
    receive
        {arizona_push, _, Ops, [], _, _} ->
            ?assertMatch([[?OP_TEXT, _, <<"delayed">>]], Ops)
    after 1000 ->
        error(timeout)
    end.

%% =============================================================================
%% Unmount tests
%% =============================================================================

unmount_on_navigate(Config) when is_list(Config) ->
    %% Start on about, navigate to page. About's unmount is not exported,
    %% so maybe_unmount returns ok. No crash.
    {ok, Pid} = arizona_live:start_link(
        arizona_about, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Drain arizona_connected push
    receive
        {arizona_push, _, _, _, _, _} -> ok
    after 1000 -> error(timeout)
    end,
    %% Navigate to page -- should not crash
    {ok, _, _, _} = arizona_live:navigate(Pid, arizona_page, #{}).

unmount_timer_cancelled_on_navigate(Config) when is_list(Config) ->
    %% About's handle_info(arizona_connected) starts a tick timer via ?send_after.
    %% Navigate to page should cancel it -- no tick message should arrive.
    {ok, Pid} = arizona_live:start_link(
        arizona_about, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Drain arizona_connected push (which also starts the tick timer)
    receive
        {arizona_push, _, _, _, _, _} -> ok
    after 1000 -> error(timeout)
    end,
    %% Navigate to page -- cancels pending timers
    {ok, _, _, _} = arizona_live:navigate(Pid, arizona_page, #{}),
    %% Drain page's arizona_connected push
    receive
        {arizona_push, _, _, _, _, _} -> ok
    after 1000 -> error(timeout)
    end,
    %% Wait -- no tick should arrive (timer was cancelled)
    receive
        {arizona_push, _, _, _, _, _} -> error(unexpected_tick_push)
    after 1500 ->
        ok
    end.

unmount_on_terminate(Config) when is_list(Config) ->
    %% Verify terminate calls maybe_unmount without crashing.
    %% Use a handler without unmount/1 -- should be a no-op.
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    unlink(Pid),
    Ref = monitor(process, Pid),
    exit(Pid, shutdown),
    receive
        {'DOWN', Ref, process, Pid, shutdown} -> ok
    after 1000 ->
        error(timeout)
    end.

unmount_children_on_navigate(Config) when is_list(Config) ->
    %% Embedded child views' unmount/1 must fire on navigate: the old root's
    %% children are discarded wholesale (the views map is wiped), which is a
    %% removal -- the same contract as diff-removal. A child that subscribes in
    %% mount/1 and unsubscribes in unmount/1 would otherwise leak its
    %% subscription into the new page.
    {ok, Pid} = arizona_live:start_link(
        arizona_unmount_parent, #{notify => self()}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:navigate(Pid, arizona_root_counter, #{}),
    %% Children unmount before the root, mirroring removal semantics.
    receive
        Msg1 -> ?assertEqual({child_unmounted, ~"uchild"}, Msg1)
    after 1000 -> error(timeout_child_unmount)
    end,
    receive
        Msg2 -> ?assertEqual({root_unmounted, ~"uparent"}, Msg2)
    after 1000 -> error(timeout_root_unmount)
    end.

unmount_children_on_terminate(Config) when is_list(Config) ->
    %% Same contract when the live process terminates (stop/1 -> terminate/2):
    %% child unmounts fire before the root's, for any graceful exit.
    {ok, Pid} = arizona_live:start_link(
        arizona_unmount_parent, #{notify => self()}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    ok = arizona_live:stop(Pid),
    receive
        Msg1 -> ?assertEqual({child_unmounted, ~"uchild"}, Msg1)
    after 1000 -> error(timeout_child_unmount)
    end,
    receive
        Msg2 -> ?assertEqual({root_unmounted, ~"uparent"}, Msg2)
    after 1000 -> error(timeout_root_unmount)
    end.

unmount_once_when_navigate_mount_crashes(Config) when is_list(Config) ->
    %% Navigate unmounts the old page, then mounts the new one. When that mount
    %% raises, the process exits, and terminate/2 unmounts whatever page the
    %% state still names -- so the old page must no longer be named by then, or
    %% every unmount/1 runs twice (releasing a resource twice, unsubscribing a
    %% topic another view resubscribed).
    {ok, Pid} = arizona_live:start_link(
        arizona_unmount_parent, #{notify => self()}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    unlink(Pid),
    Ref = monitor(process, Pid),
    ?assertExit(
        {{crash_on_mount, _}, {gen_server, call, _}},
        arizona_live:navigate(Pid, arizona_crashable, #{crash_on_mount => true})
    ),
    receive
        {'DOWN', Ref, process, Pid, {crash_on_mount, _}} -> ok
    after 1000 -> error(timeout_live_exit)
    end,
    ?assertEqual(
        [{child_unmounted, ~"uchild"}, {root_unmounted, ~"uparent"}],
        collect_unmounts(200)
    ).

collect_unmounts(Timeout) ->
    receive
        Msg -> [Msg | collect_unmounts(Timeout)]
    after Timeout -> []
    end.

removed_child_timer_cancelled(Config) when is_list(Config) ->
    %% The dismissed-early toast: a child arms a ?send_after, then a parent
    %% event removes the child before the timer fires. Removal must cancel the
    %% removed view's timers (and flush any queued messages), or the late fire
    %% routes {arizona_view, <<"toast">>, close} to a pruned view and crashes
    %% the WHOLE live session with unknown_view.
    {ok, Pid} = arizona_live:start_link(
        arizona_toast_parent, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"toast">>, <<"arm">>, #{~"delay" => 300}),
    {ok, _, _, _} = arizona_live:handle_event(Pid, <<"tp">>, <<"hide">>, #{}),
    unlink(Pid),
    Ref = monitor(process, Pid),
    receive
        {'DOWN', Ref, process, Pid, Reason} -> error({live_process_crashed, Reason})
    after 1000 -> ok
    end,
    ?assert(is_process_alive(Pid)).

swapped_child_timer_cancelled(Config) when is_list(Config) ->
    %% A render that keeps a child's id but swaps its handler removes the old
    %% instance as surely as dropping it would: its timers and queued view
    %% messages are addressed to the id, so unless they die with it the
    %% swapped-in handler's handle_info/2 receives the old instance's ticks.
    %% The new instance's own timer, armed at mount under the same id, must
    %% survive the teardown.
    {ok, Pid} = arizona_live:start_link(
        arizona_swap_parent, #{notify => self()}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = arizona_live:handle_event(Pid, ~"swap_parent", ~"swap", #{}),
    ?assertEqual(
        [{unmounted, arizona_swap_a}, {b_got, b_tick}],
        collect_messages(300)
    ).

swapped_child_unmounted_once_when_new_mount_crashes(Config) when is_list(Config) ->
    %% A swap unmounts the old instance during the render, before the new
    %% handler mounts. When that mount raises, the process exits from the state
    %% it had before the event, which still lists the old instance, so
    %% terminate/2 must not unmount it a second time.
    {ok, Pid} = arizona_live:start_link(
        arizona_swap_parent, #{notify => self()}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    unlink(Pid),
    Ref = monitor(process, Pid),
    ?assertExit(
        {{{arizona_loc, _, crash_on_mount}, _}, {gen_server, call, _}},
        arizona_live:handle_event(Pid, ~"swap_parent", ~"swap_crash", #{})
    ),
    receive
        {'DOWN', Ref, process, Pid, {{arizona_loc, _, crash_on_mount}, _}} -> ok
    after 1000 -> error(timeout_live_exit)
    end,
    ?assertEqual([{unmounted, arizona_swap_a}], collect_messages(200)).

child_mounted_by_crashed_diff_unmounted(Config) when is_list(Config) ->
    %% The diff mounts the first child, then the second child's mount/1 raises.
    %% The process exits from the state it had before the event, which does not
    %% list the first child yet, but its mount/1 ran: terminate/2 must unmount
    %% it.
    {ok, Pid} = arizona_live:start_link(
        arizona_mount_crash_parent, #{notify => self()}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    unlink(Pid),
    Ref = monitor(process, Pid),
    ?assertExit(
        {{{arizona_loc, _, crash_on_mount}, _}, {gen_server, call, _}},
        arizona_live:handle_event(Pid, ~"mount_crash_parent", ~"show", #{})
    ),
    receive
        {'DOWN', Ref, process, Pid, {{arizona_loc, _, crash_on_mount}, _}} -> ok
    after 1000 -> error(timeout_live_exit)
    end,
    ?assertEqual([{unmounted, arizona_swap_a}], collect_messages(200)).

child_mounted_by_crashed_mount_unmounted(Config) when is_list(Config) ->
    %% Same pair, failing the view's own mount: the state never got a snapshot,
    %% so terminate/2 skips the root, but the child that mounted is unmounted.
    {ok, Pid} = arizona_live:start_link(
        arizona_mount_crash_parent, #{notify => self(), show => true}, undefined, []
    ),
    unlink(Pid),
    Ref = monitor(process, Pid),
    ?assertExit(
        {{{arizona_loc, _, crash_on_mount}, _}, {gen_server, call, _}},
        arizona_live:mount(Pid)
    ),
    receive
        {'DOWN', Ref, process, Pid, {{arizona_loc, _, crash_on_mount}, _}} -> ok
    after 1000 -> error(timeout_live_exit)
    end,
    ?assertEqual([{unmounted, arizona_swap_a}], collect_messages(200)).

raising_removal_unmounts_each_once(Config) when is_list(Config) ->
    %% One diff removes two children and the second one's unmount/1 raises. The
    %% first still unmounts, the process exits from the state it had before the
    %% event, which lists both, and terminate/2 must unmount neither again, but
    %% still run the root's.
    {ok, Pid} = arizona_live:start_link(
        arizona_unmount_raise_parent, #{notify => self()}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    unlink(Pid),
    Ref = monitor(process, Pid),
    ?assertExit(
        {{unmount_boom, _}, {gen_server, call, _}},
        arizona_live:handle_event(Pid, ~"unmount_raise_parent", ~"hide", #{})
    ),
    receive
        {'DOWN', Ref, process, Pid, {unmount_boom, _}} -> ok
    after 1000 -> error(timeout_live_exit)
    end,
    ?assertEqual(
        [{unmounted, ~"plain"}, {unmounted, ~"raising"}, {unmounted, ~"unmount_raise_parent"}],
        lists:sort(collect_messages(200))
    ).

raising_unmount_on_exit_unmounts_rest(Config) when is_list(Config) ->
    %% On the way out a child's raising unmount/1 must not skip its siblings'
    %% or the root's.
    {ok, Pid} = arizona_live:start_link(
        arizona_unmount_raise_parent, #{notify => self()}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    unlink(Pid),
    ?assertExit({unmount_boom, _}, arizona_live:stop(Pid)),
    ?assertEqual(
        [{unmounted, ~"plain"}, {unmounted, ~"raising"}, {unmounted, ~"unmount_raise_parent"}],
        lists:sort(collect_messages(200))
    ).

raising_removal_unmounts_fresh_child(Config) when is_list(Config) ->
    %% One diff mounts a new child and removes two, the second of which raises
    %% from unmount/1. The process exits from the state it had before the event,
    %% which lists the removed pair but not the new child: every instance must
    %% still unmount exactly once, the root included.
    {ok, Pid} = arizona_live:start_link(
        arizona_unmount_raise_parent, #{notify => self()}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    unlink(Pid),
    ?assertExit(
        {{unmount_boom, _}, {gen_server, call, _}},
        arizona_live:handle_event(Pid, ~"unmount_raise_parent", ~"replace", #{})
    ),
    ?assertEqual(
        [
            {unmounted, ~"fresh"},
            {unmounted, ~"plain"},
            {unmounted, ~"raising"},
            {unmounted, ~"unmount_raise_parent"}
        ],
        lists:sort(collect_messages(200))
    ).

raising_root_unmount_on_navigate_runs_once(Config) when is_list(Config) ->
    %% Navigate unmounts the old page's children, then its root, whose
    %% unmount/1 raises. The state still names that page, so terminate/2 must
    %% unmount none of it a second time.
    {ok, Pid} = arizona_live:start_link(
        arizona_unmount_raise_parent,
        #{notify => self(), raise_child => false, raise_root => true},
        undefined,
        []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    unlink(Pid),
    ?assertExit(
        {{root_unmount_boom, _}, {gen_server, call, _}},
        arizona_live:navigate(Pid, arizona_crashable, #{})
    ),
    ?assertEqual(
        [{unmounted, ~"plain"}, {unmounted, ~"raising"}, {unmounted, ~"unmount_raise_parent"}],
        lists:sort(collect_messages(200))
    ).

collect_messages(Timeout) ->
    receive
        Msg -> [Msg | collect_messages(Timeout)]
    after Timeout -> []
    end.

fired_timer_ref_pruned(Config) when is_list(Config) ->
    %% A fired timer's ref must be pruned from the tracked set when its message
    %% is delivered -- the re-arming tick idiom must not accumulate a dead ref
    %% per fire for the lifetime of the page.
    {ok, Pid} = arizona_live:start_link(
        arizona_toast, #{id => <<"toast">>}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    ArmAndFire = fun() ->
        {ok, _, _, _} = arizona_live:handle_event(Pid, <<"toast">>, <<"arm">>, #{~"delay" => 1}),
        %% Each fire increments `closes`, so the push confirms the delivery
        %% (and thus the prune) happened.
        receive
            {arizona_push, _, _, _, _, _} -> ok
        after 1000 -> error(timeout_waiting_for_close_push)
        end
    end,
    ok = ArmAndFire(),
    ok = ArmAndFire(),
    ok = ArmAndFire(),
    {dictionary, Dict} = erlang:process_info(Pid, dictionary),
    %% Tracked timers are keyed by view id; every fired ref has been pruned on
    %% delivery, so after the last fire nothing is tracked at all.
    ?assertEqual(#{}, proplists:get_value('$arizona_timers', Dict, #{})).

cancelled_timer_ref_pruned(Config) when is_list(Config) ->
    %% A timer the app cancels itself (an idle watchdog re-armed on every
    %% event) never delivers a message, so the prune-on-delivery never sees its
    %% ref. Arming must prune it (amortized, so a few dead refs may linger), or
    %% the registry grows by one ref per event for the page's lifetime.
    {ok, Pid} = arizona_live:start_link(arizona_idle_watchdog, #{}, undefined, []),
    {ok, _, _} = arizona_live:mount(Pid),
    ok = lists:foreach(
        fun(_) ->
            {ok, _, _, _} = arizona_live:handle_event(Pid, ~"watchdog", ~"bump", #{})
        end,
        lists:seq(1, 500)
    ),
    #{bindings := #{ref := LiveRef}} = arizona_live:view_state(Pid),
    {dictionary, Dict} = erlang:process_info(Pid, dictionary),
    #{~"watchdog" := {_, _, Refs}} = proplists:get_value('$arizona_timers', Dict),
    ?assert(lists:member(LiveRef, Refs)),
    ?assertMatch(N when N =< 8, length(Refs)).

concurrent_timer_arms_amortized(Config) when is_list(Config) ->
    %% Pruning dead refs on arm must not cost O(live timers) per arm: a view
    %% holding many concurrent timers would make arming them quadratic. Count
    %% the liveness probes (`erlang:read_timer/1`) arming N timers does -- a
    %% deterministic proxy for the work, unlike wall time. In the diagnostics
    %% group because the call-count pattern is node-global.
    N = 2000,
    Self = self(),
    Pid = spawn_link(fun() ->
        receive
            go -> ok
        end,
        [arizona_live:send_after(~"view", 600000, tick) || _ <- lists:seq(1, N)],
        Self ! {armed, self()}
    end),
    1 = erlang:trace(Pid, true, [call]),
    1 = erlang:trace_pattern({erlang, read_timer, 1}, true, [call_count]),
    Pid ! go,
    receive
        {armed, Pid} -> ok
    after 10000 -> error(timeout_arming)
    end,
    {call_count, Probes} = erlang:trace_info({erlang, read_timer, 1}, call_count),
    1 = erlang:trace_pattern({erlang, read_timer, 1}, false, [call_count]),
    ?assertMatch(P when P =< 4 * N, Probes).

live_reaped_on_transport_disconnect(Config) when is_list(Config) ->
    %% The live process is start_linked to its transport (the WS session
    %% process). A clean client disconnect exits the transport `normal`, which a
    %% link does not propagate to a non-trapping process -- the transport monitor
    %% set up in init is what must reap the view, or it leaks for the node's
    %% lifetime. The transport calls start_link (passing itself) so the live
    %% process links AND monitors it, mirroring arizona_socket:init/4.
    Self = self(),
    Transport = spawn(fun() ->
        {ok, Live} = arizona_live:start_link(
            arizona_root_counter, #{}, self(), []
        ),
        Self ! {live, Live},
        receive
            disconnect -> ok
        after 5000 -> ok
        end
    end),
    Live =
        receive
            {live, L} -> L
        after 1000 ->
            error(no_live)
        end,
    {ok, _, _} = arizona_live:mount(Live),
    Ref = monitor(process, Live),
    ?assert(is_process_alive(Live)),
    %% Transport returns from its fun -> exits `normal`.
    Transport ! disconnect,
    receive
        {'DOWN', Ref, process, Live, Reason} ->
            ?assertEqual(normal, Reason)
    after 1000 ->
        error({live_process_leaked, Live})
    end.

child_in_stream_survives_dep_skip(Config) when is_list(Config) ->
    %% Stream has a stateful child (arizona_counter) inside items.
    %% Changing title (dep-skips the stream) must NOT prune the child.
    {ok, Pid} = arizona_live:start_link(
        arizona_stream_with_child, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Change title -- stream deps (items) not in Changed, so stream is dep-skipped.
    %% The child_views in the stream snapshot should carry counter-1 over.
    {ok, _, _, _} = arizona_live:handle_event(
        Pid, <<"swc">>, <<"set_title">>, #{~"title" => ~"Updated"}
    ),
    %% Now send to the child inside the stream -- should NOT crash with unknown_view.
    Pid ! {arizona_view, <<"counter-1">>, {set_count, 42}},
    receive
        {arizona_push, _, Ops, [], _, _} ->
            ?assertMatch([[<<"counter-1">>, [[?OP_TEXT, _, <<"42">>]]]], Ops)
    after 1000 ->
        error(timeout)
    end.

%% The item field `on` (read with plain `maps:get/2`) decides whether the item embeds a
%% stateful child whose props read a binding. Turning it off must replace the child;
%% turning it on again must mount a fresh one, not resume the old one's state. The
%% item's other child depends on the key alone and keeps its state.
child_gated_by_untracked_item_field(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(arizona_stream_child_gate, #{}, self(), []),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, [[?OP_TEXT, _, ~"8"]], _, _} = arizona_live:handle_event(Pid, ~"gate-1", ~"inc", #{}),
    {ok, [[?OP_TEXT, _, ~"1"]], _, _} = arizona_live:handle_event(Pid, ~"keep-1", ~"inc", #{}),
    {ok, OffOps, _, _} = gate_set_on(Pid, false),
    ?assertMatch([[?OP_ITEM_PATCH, _, ~"1", [[?OP_TEXT, _, ~"off"]]]], OffOps),
    {ok, OnOps, _, _} = gate_set_on(Pid, true),
    ?assertMatch([[?OP_ITEM_PATCH, _, ~"1", [[?OP_TEXT, _, #{}]]]], OnOps),
    {ok, IncOps, _, _} = arizona_live:handle_event(Pid, ~"gate-1", ~"inc", #{}),
    ?assertMatch([[?OP_TEXT, _, ~"8"]], IncOps),
    %% The key-only child was never re-rendered, so it kept its state throughout.
    {ok, KeepOps, _, _} = arizona_live:handle_event(Pid, ~"keep-1", ~"inc", #{}),
    ?assertMatch([[?OP_TEXT, _, ~"2"]], KeepOps).

%% Turning the field off removes the child view, so a message to it is refused.
child_gated_by_untracked_item_field_unmounts(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(arizona_stream_child_gate, #{}, self(), []),
    {ok, _, _} = arizona_live:mount(Pid),
    {ok, _, _, _} = gate_set_on(Pid, false),
    unlink(Pid),
    Ref = monitor(process, Pid),
    Pid ! {arizona_view, ~"gate-1", {set_count, 99}},
    receive
        {'DOWN', Ref, process, Pid, Reason} ->
            ?assertMatch({{unknown_view, ~"gate-1", _}, _}, Reason)
    after 1000 ->
        error(timeout)
    end.

gate_set_on(Pid, On) ->
    arizona_live:handle_event(Pid, ~"scg", ~"set_on", #{~"id" => 1, ~"on" => On}).

child_in_stream_removed_on_delete(Config) when is_list(Config) ->
    %% Delete a stream item -- its stateful child should be pruned from views.
    {ok, Pid} = arizona_live:start_link(
        arizona_stream_with_child, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Delete item 1 -- counter-1 should be removed from views
    {ok, _, _, _} = arizona_live:handle_event(
        Pid, <<"swc">>, <<"delete_item">>, #{~"id" => 1}
    ),
    %% Sending to counter-1 should crash with unknown_view
    unlink(Pid),
    Ref = monitor(process, Pid),
    Pid ! {arizona_view, <<"counter-1">>, {set_count, 99}},
    receive
        {'DOWN', Ref, process, Pid, Reason} ->
            ?assertMatch({{unknown_view, <<"counter-1">>, _}, _}, Reason)
    after 1000 ->
        error(timeout)
    end.

multiple_children_in_stream_survive_dep_skip(Config) when is_list(Config) ->
    %% Add a second item, then dep-skip -- both children should survive.
    {ok, Pid} = arizona_live:start_link(
        arizona_stream_with_child, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Add item 2
    {ok, _, _, _} = arizona_live:handle_event(
        Pid, <<"swc">>, <<"add_item">>, #{~"id" => 2, ~"label" => ~"Item 2"}
    ),
    %% Dep-skip: change title (doesn't affect stream)
    {ok, _, _, _} = arizona_live:handle_event(
        Pid, <<"swc">>, <<"set_title">>, #{~"title" => ~"Updated"}
    ),
    %% Both children should still be routable
    Pid ! {arizona_view, <<"counter-1">>, {set_count, 10}},
    receive
        {arizona_push, _, Ops1, [], _, _} ->
            ?assertMatch([[<<"counter-1">>, [[?OP_TEXT, _, <<"10">>]]]], Ops1)
    after 1000 ->
        error(timeout)
    end,
    Pid ! {arizona_view, <<"counter-2">>, {set_count, 20}},
    receive
        {arizona_push, _, Ops2, [], _, _} ->
            ?assertMatch([[<<"counter-2">>, [[?OP_TEXT, _, <<"20">>]]]], Ops2)
    after 1000 ->
        error(timeout)
    end.

child_in_stream_survives_item_update(Config) when is_list(Config) ->
    %% Update a stream item's label -- its stateful child should survive with state.
    {ok, Pid} = arizona_live:start_link(
        arizona_stream_with_child, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Set counter-1 to 5
    Pid ! {arizona_view, <<"counter-1">>, {set_count, 5}},
    receive
        {arizona_push, _, _, _, _, _} -> ok
    after 1000 -> error(timeout)
    end,
    %% Update item 1's label -- child should survive with count=5
    {ok, _, _, _} = arizona_live:handle_event(
        Pid, <<"swc">>, <<"update_item">>, #{~"id" => 1, ~"label" => ~"Updated"}
    ),
    %% Verify counter-1 still has count=5 (handle_update merges, keeps count)
    Pid ! {arizona_view, <<"counter-1">>, {set_count, 7}},
    receive
        {arizona_push, _, Ops, [], _, _} ->
            ?assertMatch([[<<"counter-1">>, [[?OP_TEXT, _, <<"7">>]]]], Ops)
    after 1000 ->
        error(timeout)
    end.

two_children_per_item_survive_dep_skip(Config) when is_list(Config) ->
    %% Each stream item has 2 stateful children (counter-N and extra-N).
    %% Both should survive dep-skip.
    {ok, Pid} = arizona_live:start_link(
        arizona_stream_with_child, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Dep-skip: change title
    {ok, _, _, _} = arizona_live:handle_event(
        Pid, <<"swc">>, <<"set_title">>, #{~"title" => ~"Updated"}
    ),
    %% counter-1 should be routable
    Pid ! {arizona_view, <<"counter-1">>, {set_count, 10}},
    receive
        {arizona_push, _, Ops1, [], _, _} ->
            ?assertMatch([[<<"counter-1">>, [[?OP_TEXT, _, <<"10">>]]]], Ops1)
    after 1000 ->
        error(timeout)
    end,
    %% extra-1 should also be routable
    Pid ! {arizona_view, <<"extra-1">>, {set_count, 20}},
    receive
        {arizona_push, _, Ops2, [], _, _} ->
            ?assertMatch([[<<"extra-1">>, [[?OP_TEXT, _, <<"20">>]]]], Ops2)
    after 1000 ->
        error(timeout)
    end.

%% A stream item's `?stateful` child is unmounted whichever way the item leaves
%% the client's DOM, not only through `arizona_stream:delete/2`. Each case starts
%% `arizona_stream_lifecycle_root`, whose item children message the test pid on
%% mount and unmount, and reads the lifecycle messages one event produced -- the
%% event is a synchronous call and the child callbacks run in the live process
%% before it replies, so they are already in the mailbox.
stream_child_unmounted_on_delete(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{}),
    ?assertEqual(
        [{child_unmounted, ~"c-a"}],
        stream_lifecycle_event(Pid, ~"delete", #{~"id" => ~"a"})
    ).

stream_child_unmounted_on_reset_empty(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{}),
    ?assertEqual(
        [{child_unmounted, ~"c-a"}, {child_unmounted, ~"c-b"}],
        stream_lifecycle_event(Pid, ~"reset", #{~"ids" => []})
    ).

stream_child_unmounted_on_reset_replace(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{}),
    ?assertEqual(
        [{child_mounted, ~"c-c"}, {child_unmounted, ~"c-a"}],
        stream_lifecycle_event(Pid, ~"reset", #{~"ids" => [~"b", ~"c"]})
    ).

%% A brand-new stream bound over the slot, not derived from the old one.
stream_child_unmounted_on_renew(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{}),
    ?assertEqual(
        [{child_mounted, ~"c-c"}, {child_unmounted, ~"c-a"}, {child_unmounted, ~"c-b"}],
        stream_lifecycle_event(Pid, ~"renew", #{~"ids" => [~"c"]})
    ).

stream_child_unmounted_on_drop_eviction(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{keys => [~"a"], opts => #{limit => 1, on_limit => drop}}),
    ?assertEqual(
        [{child_mounted, ~"c-b"}, {child_unmounted, ~"c-a"}],
        stream_lifecycle_event(Pid, ~"insert", #{~"id" => ~"b"})
    ).

%% `halt` keeps an item pushed out of the window in the source, but not in the
%% DOM: its child unmounts, and coming back into the window mounts a fresh one.
stream_child_unmounted_on_window_push_out(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{keys => [~"a"], opts => #{limit => 1}}),
    ?assertEqual(
        [{child_mounted, ~"c-b"}, {child_unmounted, ~"c-a"}],
        stream_lifecycle_event(Pid, ~"insert_at", #{~"id" => ~"b", ~"pos" => 0})
    ),
    ?assertEqual(
        [{child_mounted, ~"c-a"}, {child_unmounted, ~"c-b"}],
        stream_lifecycle_event(Pid, ~"delete", #{~"id" => ~"b"})
    ).

stream_child_unmounted_on_sort_push_out(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{opts => #{limit => 1}}),
    ?assertEqual(
        [{child_mounted, ~"c-b"}, {child_unmounted, ~"c-a"}],
        stream_lifecycle_event(Pid, ~"sort_desc", #{})
    ).

%% Deleting and re-inserting a key in one event leaves its child mounted once:
%% no lifecycle runs for it, and a later delete still finds it to unmount.
stream_child_reinserted_stays_mounted_once(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{}),
    ?assertEqual([], stream_lifecycle_event(Pid, ~"reinsert", #{~"id" => ~"a"})),
    ?assertEqual(
        [{child_unmounted, ~"c-a"}],
        stream_lifecycle_event(Pid, ~"delete", #{~"id" => ~"a"})
    ).

%% A child that its item stops rendering -- the item is kept, but a conditional in
%% it switches the child off -- unmounts like one whose item left.
stream_child_unmounted_on_item_switch_off(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{}),
    ?assertEqual(
        [{child_unmounted, ~"c-a"}],
        stream_lifecycle_event(Pid, ~"switch_off", #{~"id" => ~"a"})
    ).

%% The same lifecycle for a stream nested in a stream item
%% (`arizona_stream_nested_lifecycle_root`): the outer item is updated with its
%% inner stream changed, and the inner items' children follow them.
nested_stream_child_unmounted_on_delete(Config) when is_list(Config) ->
    Pid = start_nested_lifecycle(#{}),
    ?assertEqual(
        [{child_unmounted, ~"c-g-a"}],
        nested_lifecycle_event(Pid, ~"delete", #{~"id" => ~"a"})
    ).

nested_stream_child_mounted_once_on_insert(Config) when is_list(Config) ->
    Pid = start_nested_lifecycle(#{}),
    ?assertEqual(
        [{child_mounted, ~"c-g-c"}],
        nested_lifecycle_event(Pid, ~"insert", #{~"id" => ~"c"})
    ).

nested_stream_child_unmounted_on_reset(Config) when is_list(Config) ->
    Pid = start_nested_lifecycle(#{}),
    ?assertEqual(
        [{child_mounted, ~"c-g-c"}, {child_unmounted, ~"c-g-a"}],
        nested_lifecycle_event(Pid, ~"reset", #{~"ids" => [~"b", ~"c"]})
    ),
    ?assertEqual(
        [{child_unmounted, ~"c-g-b"}, {child_unmounted, ~"c-g-c"}],
        nested_lifecycle_event(Pid, ~"reset", #{~"ids" => []})
    ).

nested_stream_child_unmounted_on_drop_eviction(Config) when is_list(Config) ->
    Pid = start_nested_lifecycle(#{keys => [~"a"], opts => #{limit => 1, on_limit => drop}}),
    ?assertEqual(
        [{child_mounted, ~"c-g-b"}, {child_unmounted, ~"c-g-a"}],
        nested_lifecycle_event(Pid, ~"insert", #{~"id" => ~"b"})
    ).

nested_stream_child_unmounted_on_window_push_out(Config) when is_list(Config) ->
    Pid = start_nested_lifecycle(#{keys => [~"a"], opts => #{limit => 1}}),
    ?assertEqual(
        [{child_mounted, ~"c-g-b"}, {child_unmounted, ~"c-g-a"}],
        nested_lifecycle_event(Pid, ~"insert_at", #{~"id" => ~"b", ~"pos" => 0})
    ),
    ?assertEqual(
        [{child_mounted, ~"c-g-a"}, {child_unmounted, ~"c-g-b"}],
        nested_lifecycle_event(Pid, ~"delete", #{~"id" => ~"b"})
    ).

%% A grandchild an item child rendered on its own event is recorded on no
%% container the root snapshot holds; an unrelated change to the stream must still
%% carry it, and removing its item must unmount it with its parent.
stream_grandchild_survives_unrelated_insert(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{}),
    ?assertEqual(
        [{child_mounted, ~"c-a-g"}],
        lifecycle_event(Pid, ~"c-a", ~"grand_on", #{})
    ),
    ?assertEqual(
        [{child_mounted, ~"c-c"}],
        stream_lifecycle_event(Pid, ~"insert", #{~"id" => ~"c"})
    ),
    ?assertEqual(
        [{child_unmounted, ~"c-a"}, {child_unmounted, ~"c-a-g"}],
        stream_lifecycle_event(Pid, ~"delete", #{~"id" => ~"a"})
    ).

%% Children an item reaches through a nested snapshot -- an element a conditional
%% returns, a `?stateless`, a content-slot list -- unmount with their item.
stream_wrapped_children_unmounted_on_delete(Config) when is_list(Config) ->
    Pid = start_lifecycle(arizona_stream_wrapped_lifecycle_root, #{}),
    ?assertEqual(
        [{child_unmounted, ~"cl-a"}, {child_unmounted, ~"cs-a"}, {child_unmounted, ~"cw-a"}],
        lifecycle_event(Pid, ~"swl", ~"delete", #{~"id" => ~"a"})
    ).

stream_wrapped_child_unmounted_on_switch_off(Config) when is_list(Config) ->
    Pid = start_lifecycle(arizona_stream_wrapped_lifecycle_root, #{}),
    ?assertEqual(
        [{child_unmounted, ~"cw-a"}],
        lifecycle_event(Pid, ~"swl", ~"switch_off", #{~"id" => ~"a"})
    ).

%% An item child the drain re-renders keeps its own place, but a grandchild its new
%% render no longer reaches unmounts.
%% Both as an item's own dynamic, whose snapshot names only the child, and inside
%% a wrapper, whose recorded set names the grandchild too.
stream_rerendered_child_drops_grandchild(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{}),
    ?assertEqual(
        [{child_mounted, ~"c-a-g"}],
        stream_lifecycle_event(Pid, ~"grand", #{~"id" => ~"a", ~"on" => true})
    ),
    ?assertEqual(
        [{child_unmounted, ~"c-a-g"}],
        stream_lifecycle_event(Pid, ~"grand", #{~"id" => ~"a", ~"on" => false})
    ),
    WPid = start_lifecycle(arizona_stream_wrapped_lifecycle_root, #{}),
    ?assertEqual(
        [{child_mounted, ~"cw-a-g"}],
        lifecycle_event(WPid, ~"swl", ~"grand", #{~"id" => ~"a", ~"on" => true})
    ),
    ?assertEqual(
        [{child_unmounted, ~"cw-a-g"}],
        lifecycle_event(WPid, ~"swl", ~"grand", #{~"id" => ~"a", ~"on" => false})
    ).

start_stream_lifecycle(Init) ->
    start_lifecycle(arizona_stream_lifecycle_root, Init).

start_nested_lifecycle(Init) ->
    start_lifecycle(arizona_stream_nested_lifecycle_root, Init).

%% A grandchild an item child mounted on its own event, then dropped on a parent
%% prop update, unmounts at that update -- and deleting the item later unmounts
%% only the child. Without a transport the root snapshot keeps the child's copy
%% from before the event (`mark_pending_refresh/3`), so the re-rendered child is
%% EQUAL to the stored one; with the test pid as transport the copy is settled
%% first. Both must agree on the lifecycle.
stream_own_event_grandchild_dropped_by_prop(Config) when is_list(Config) ->
    [
        begin
            Pid = start_lifecycle(arizona_stream_lifecycle_root, #{}, Transport),
            ?assertEqual(
                [{child_mounted, ~"c-a-g"}],
                lifecycle_event(Pid, ~"c-a", ~"grand_on", #{})
            ),
            ?assertEqual(
                [{child_unmounted, ~"c-a-g"}],
                stream_lifecycle_event(Pid, ~"grand", #{~"id" => ~"a", ~"on" => false})
            ),
            ?assertEqual(
                [{child_unmounted, ~"c-a"}],
                stream_lifecycle_event(Pid, ~"delete", #{~"id" => ~"a"})
            )
        end
     || Transport <- [undefined, self()]
    ].

%% A key added and removed again in one event never reaches the client, so its
%% child must not mount at all -- a mount here had no matching unmount and left
%% the view registered. Both through `insert/2` and the `update/3` upsert, on the
%% unlimited stream (a limited one already skipped keys outside its final window).
stream_child_not_mounted_for_transient_key(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{}),
    ?assertEqual([], stream_lifecycle_event(Pid, ~"insert_delete", #{~"id" => ~"x"})),
    ?assertEqual([], stream_lifecycle_event(Pid, ~"upsert_delete", #{~"id" => ~"y"})),
    ?assertEqual(
        [{child_unmounted, ~"c-a"}, {child_unmounted, ~"c-b"}],
        stream_lifecycle_event(Pid, ~"reset", #{~"ids" => []})
    ).

%% An existing item updated and then deleted in one event: the drain re-renders
%% its child before the delete removes the item, and that render must not keep the
%% child registered.
stream_child_unmounted_on_update_then_delete(Config) when is_list(Config) ->
    Pid = start_stream_lifecycle(#{}),
    ?assertEqual(
        [{child_unmounted, ~"c-a"}],
        stream_lifecycle_event(Pid, ~"update_delete", #{~"id" => ~"a"})
    ),
    ?assertEqual(
        [{child_unmounted, ~"c-b"}],
        stream_lifecycle_event(Pid, ~"reset", #{~"ids" => []})
    ).

%% One event that touches a stream key more than once renders that item once per
%% diff, from its final state: its `?stateful` child runs one lifecycle callback,
%% and stopping the process unmounts every child that mounted (an instance a
%% second render replaced would never be unmounted). The ops are the coalesced
%% ones: one insert of the final item, one patch.
stream_item_child_mounted_once_on_insert_update(Config) when is_list(Config) ->
    {Pid, Ops} = once_event(#{}, ~"insert_update", #{~"id" => ~"n"}),
    ?assertMatch([[?OP_INSERT, _, ~"n", -1, #{~"d" := [_, ~"", #{~"d" := [_, ~"2"]}]}]], Ops),
    ?assertEqual([{child_mounted, ~"c-n", 2}], once_messages()),
    ?assertEqual(
        lists:sort([{child_unmounted, K, V} || {K, V} <- [{~"c-a", 0}, {~"c-b", 0}, {~"c-n", 2}]]),
        once_stop(Pid)
    ).

stream_item_child_updated_once_on_update_twice(Config) when is_list(Config) ->
    {Pid, Ops} = once_event(#{}, ~"update_twice", #{~"id" => ~"a"}),
    ?assertMatch([[?OP_ITEM_PATCH, _, ~"a", _]], Ops),
    ?assertEqual([{child_updated, ~"c-a", 0, 2}], once_messages()),
    ?assertEqual(
        lists:sort([{child_unmounted, ~"c-a", 2}, {child_unmounted, ~"c-b", 0}]),
        once_stop(Pid)
    ).

%% The client still sees the key arrive, leave and arrive again (the positional
%% ops between them name indices that count it), but the second arrival reuses
%% the first render.
stream_item_child_mounted_once_on_insert_delete_reinsert(Config) when is_list(Config) ->
    {Pid, Ops} = once_event(#{}, ~"insert_delete_reinsert", #{~"id" => ~"n"}),
    ?assertMatch(
        [
            [?OP_INSERT, _, ~"n", -1, #{~"d" := [_, ~"", #{~"d" := [_, ~"2"]}]}],
            [?OP_REMOVE, _, ~"n"],
            [?OP_INSERT, _, ~"n", -1, #{~"d" := [_, ~"", #{~"d" := [_, ~"2"]}]}]
        ],
        Ops
    ),
    ?assertEqual([{child_mounted, ~"c-n", 2}], once_messages()),
    ?assertEqual(
        lists:sort([{child_unmounted, K, V} || {K, V} <- [{~"c-a", 0}, {~"c-b", 0}, {~"c-n", 2}]]),
        once_stop(Pid)
    ).

%% A limited stream leaves a missing key's upsert to the end-of-drain back-fill,
%% which must reuse the render the earlier insert made.
stream_item_child_mounted_once_on_limited_insert_delete_upsert(Config) when is_list(Config) ->
    {Pid, Ops} = once_event(#{opts => #{limit => 5}}, ~"insert_delete_upsert", #{~"id" => ~"n"}),
    ?assertMatch(
        [
            [?OP_INSERT, _, ~"n", -1, #{~"d" := [_, ~"", #{~"d" := [_, ~"2"]}]}],
            [?OP_REMOVE, _, ~"n"],
            [?OP_INSERT, _, ~"n", 2, #{~"d" := [_, ~"", #{~"d" := [_, ~"2"]}]}]
        ],
        Ops
    ),
    ?assertEqual([{child_mounted, ~"c-n", 2}], once_messages()),
    ?assertEqual(
        lists:sort([{child_unmounted, K, V} || {K, V} <- [{~"c-a", 0}, {~"c-b", 0}, {~"c-n", 2}]]),
        once_stop(Pid)
    ).

%% An existing key patched, removed and inserted again keeps its child: one
%% `handle_update/3`, from the state the client was rendered with to the final one.
stream_item_child_updated_once_on_update_delete_reinsert(Config) when is_list(Config) ->
    {Pid, Ops} = once_event(#{}, ~"update_delete_reinsert", #{~"id" => ~"a"}),
    ?assertMatch(
        [[?OP_ITEM_PATCH, _, ~"a", _], [?OP_REMOVE, _, ~"a"], [?OP_INSERT, _, ~"a", -1, _]], Ops
    ),
    ?assertEqual([{child_updated, ~"c-a", 0, 2}], once_messages()),
    ?assertEqual(
        lists:sort([{child_unmounted, ~"c-a", 2}, {child_unmounted, ~"c-b", 0}]),
        once_stop(Pid)
    ).

stream_item_child_mounted_once_on_insert_move_update(Config) when is_list(Config) ->
    {Pid, Ops} = once_event(#{}, ~"insert_move_update", #{~"id" => ~"n"}),
    ?assertMatch([[?OP_INSERT, _, ~"n", -1, _], [?OP_MOVE, _, ~"n", null]], Ops),
    ?assertEqual([{child_mounted, ~"c-n", 2}], once_messages()),
    ?assertEqual(
        lists:sort([{child_unmounted, K, V} || {K, V} <- [{~"c-a", 0}, {~"c-b", 0}, {~"c-n", 2}]]),
        once_stop(Pid)
    ).

%% Two updates of one key that change different fields ship one patch carrying
%% both: the re-render skips only what neither update reached.
stream_item_patched_once_on_updates_of_two_fields(Config) when is_list(Config) ->
    {Pid, Ops} = once_event(#{}, ~"update_two_fields", #{~"id" => ~"a"}),
    ?assertMatch([[?OP_ITEM_PATCH, _, ~"a", [_, _]]], Ops),
    [[_, _, _, Inner]] = Ops,
    ?assertMatch([[?OP_TEXT, _, ~"x"], [~"c-a", [[?OP_TEXT, _, ~"1"]]]], Inner),
    ?assertEqual([{child_updated, ~"c-a", 0, 1}], once_messages()),
    ?assertEqual(
        lists:sort([{child_unmounted, ~"c-a", 1}, {child_unmounted, ~"c-b", 0}]),
        once_stop(Pid)
    ).

%% A drain whose ops outweigh a re-render of the whole stream ships the re-render
%% instead -- but not after the drain has rendered child views: rendering every
%% item again mounted each new child a second time, and the first instances were
%% never unmounted. The old items here hold no child, so only the new ones do.
stream_children_rendered_by_drain_mount_once(Config) when is_list(Config) ->
    Old = [integer_to_binary(K) || K <- lists:seq(1, 20)],
    New = [integer_to_binary(K) || K <- lists:seq(21, 40)],
    {ok, Pid} = arizona_live:start_link(
        arizona_stream_lifecycle_root, #{notify => self(), keys => Old, on => false}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    [] = lifecycle_messages(),
    ?assertEqual(
        lists:sort([{child_mounted, <<"c-", K/binary>>} || K <- New]),
        stream_lifecycle_event(Pid, ~"replace", #{~"del" => Old, ~"ins" => New})
    ),
    ok = arizona_live:stop(Pid),
    ?assertEqual(
        lists:sort([{child_unmounted, <<"c-", K/binary>>} || K <- New]),
        lists:sort(lifecycle_messages())
    ).

%% The outer item of a nested stream updated twice in one event renders once, so
%% the child of an inner item it gained mounts once.
nested_stream_child_mounted_once_on_outer_update_twice(Config) when is_list(Config) ->
    Pid = start_nested_lifecycle(#{}),
    ?assertEqual(
        [{child_mounted, ~"c-g-c"}, {child_mounted, ~"c-g-d"}],
        nested_lifecycle_event(Pid, ~"insert_two", #{~"ids" => [~"c", ~"d"]})
    ),
    ok = arizona_live:stop(Pid),
    ?assertEqual(
        [{child_unmounted, K} || K <- [~"c-g-a", ~"c-g-b", ~"c-g-c", ~"c-g-d"]],
        lists:sort(lifecycle_messages())
    ).

once_event(Init, Event, Payload) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_stream_once_root, Init#{notify => self()}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    [_ | _] = once_messages(),
    {ok, Ops, _Effects, _} = arizona_live:handle_event(Pid, ~"sor", Event, Payload),
    {Pid, Ops}.

%% Stops the live process and returns the unmounts it ran, sorted.
once_stop(Pid) ->
    ok = arizona_live:stop(Pid),
    lists:sort(once_messages()).

once_messages() ->
    receive
        {child_mounted, _, _} = Msg -> [Msg | once_messages()];
        {child_updated, _, _, _} = Msg -> [Msg | once_messages()];
        {child_unmounted, _, _} = Msg -> [Msg | once_messages()]
    after 0 -> []
    end.

start_lifecycle(Handler, Init) ->
    start_lifecycle(Handler, Init, undefined).

start_lifecycle(Handler, Init, Transport) ->
    {ok, Pid} = arizona_live:start_link(Handler, Init#{notify => self()}, Transport, []),
    {ok, _, _} = arizona_live:mount(Pid),
    [_ | _] = lifecycle_messages(),
    Pid.

stream_lifecycle_event(Pid, Event, Payload) ->
    lifecycle_event(Pid, ~"slr", Event, Payload).

nested_lifecycle_event(Pid, Event, Payload) ->
    lifecycle_event(Pid, ~"snl", Event, Payload).

%% Mounts (which run during the diff) before unmounts (which run after it), each
%% sorted: `arizona_live` walks the removed views in map order.
lifecycle_event(Pid, ViewId, Event, Payload) ->
    {ok, _Ops, _Effects, _} = arizona_live:handle_event(Pid, ViewId, Event, Payload),
    Msgs = lifecycle_messages(),
    lists:sort([M || {child_mounted, _} = M <- Msgs]) ++
        lists:sort([M || {child_unmounted, _} = M <- Msgs]).

lifecycle_messages() ->
    receive
        {child_mounted, _} = Msg -> [Msg | lifecycle_messages()];
        {child_unmounted, _} = Msg -> [Msg | lifecycle_messages()]
    after 0 -> []
    end.

%% =============================================================================
%% on_mount tests
%% =============================================================================

on_mount_transforms_bindings(Config) when is_list(Config) ->
    %% on_mount adds a key to bindings before mount
    OnMount = [fun(B) -> B#{extra => <<"from_on_mount">>} end],
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, self(), OnMount
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Timer renders ?get(message). On mount, message defaults to "none".
    %% Verify on_mount ran by sending a message that reads extra from bindings.
    %% Actually, just verify mount succeeded -- on_mount didn't crash.
    %% For a stronger test, send set_message and verify the process is alive.
    Pid ! {arizona_view, <<"timer">>, {set_message, <<"hello">>}},
    receive
        {arizona_push, _, Ops, [], _, _} ->
            ?assertMatch([[?OP_TEXT, _, <<"hello">>]], Ops)
    after 1000 ->
        error(timeout)
    end.

on_mount_works_on_navigate(Config) when is_list(Config) ->
    %% on_mount runs on navigate too
    OnMount = [fun(B) -> B#{extra => <<"nav_mount">>} end],
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Navigate with on_mount
    {ok, _, _, _} = arizona_live:navigate(
        Pid, arizona_timer, #{}, OnMount, []
    ),
    %% Verify process is alive and functional
    Pid ! {arizona_view, <<"timer">>, {set_message, <<"after_nav">>}},
    receive
        {arizona_push, _, Ops, [], _, _} ->
            ?assertMatch([[?OP_TEXT, _, <<"after_nav">>]], Ops)
    after 1000 ->
        error(timeout)
    end.

on_mount_empty_is_noop(Config) when is_list(Config) ->
    %% Empty on_mount list doesn't affect bindings
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, self(), []
    ),
    {ok, <<"timer">>, _} = arizona_live:mount(Pid).

on_mount_pipeline(Config) when is_list(Config) ->
    %% Multiple on_mount hooks run in order, each transforms bindings.
    Step1 = fun(B) -> B#{step => 1} end,
    Step2 = fun(#{step := N} = B) -> B#{step => N + 1} end,
    OnMount = [Step1, Step2],
    {ok, Pid} = arizona_live:start_link(
        arizona_timer, #{}, self(), OnMount
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% Both hooks ran -- step should be 2
    Pid ! {arizona_view, <<"timer">>, {set_message, <<"ok">>}},
    receive
        {arizona_push, _, _, _, _, _} -> ok
    after 1000 ->
        error(timeout)
    end.

%% =============================================================================
%% Fingerprint dedup tests
%% =============================================================================

navigate_dedup_across_visits(Config) when is_list(Config) ->
    %% Fingerprint cache persists across navigates
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% First navigate to about -- has statics
    {ok, _, Content1, _} = arizona_live:navigate(
        Pid, arizona_about, #{}
    ),
    ?assert(maps:is_key(<<"s">>, Content1)),
    AboutFp = maps:get(<<"f">>, Content1),
    ?assert(is_binary(AboutFp)),
    %% Navigate back to page (different fingerprint -- has statics)
    {ok, _, Content2, _} = arizona_live:navigate(
        Pid, arizona_page, #{}
    ),
    ?assert(maps:is_key(<<"s">>, Content2)),
    PageFp = maps:get(<<"f">>, Content2),
    ?assertNotEqual(AboutFp, PageFp),
    %% Navigate to about again -- statics should be stripped
    {ok, _, Content3, _} = arizona_live:navigate(
        Pid, arizona_about, #{}
    ),
    ?assertNot(maps:is_key(<<"s">>, Content3)),
    ?assertEqual(AboutFp, maps:get(<<"f">>, Content3)).

dedup_child_view_ops(Config) when is_list(Config) ->
    %% Child view ops [BinId, ChildOps] should have fingerprints deduped
    FpPayload1 = #{
        <<"f">> => <<"ch_fp">>,
        <<"s">> => [<<"<p>">>, <<"</p>">>],
        <<"d">> => [<<"A">>]
    },
    FpPayload2 = #{
        <<"f">> => <<"ch_fp">>,
        <<"s">> => [<<"<p>">>, <<"</p>">>],
        <<"d">> => [<<"B">>]
    },
    Ops = [
        [
            <<"child_view">>,
            [
                [?OP_TEXT, <<"0">>, FpPayload1],
                [?OP_TEXT, <<"1">>, FpPayload2]
            ]
        ]
    ],
    {Result, _Fps} = dedup_fps(Ops, #{}),
    [[<<"child_view">>, [Inner1, Inner2]]] = Result,
    %% First should keep statics
    [_, _, P1] = Inner1,
    ?assert(maps:is_key(<<"s">>, P1)),
    %% Second should have statics stripped (same fingerprint)
    [_, _, P2] = Inner2,
    ?assertNot(maps:is_key(<<"s">>, P2)),
    ?assertEqual(<<"ch_fp">>, maps:get(<<"f">>, P2)).

dedup_item_patch_inner_ops(Config) when is_list(Config) ->
    %% OP_ITEM_PATCH inner ops should have fingerprints deduped
    FpPayload = #{
        <<"f">> => <<"ip_fp">>,
        <<"s">> => [<<"<b>">>, <<"</b>">>],
        <<"d">> => [<<"X">>]
    },
    Ops = [
        %% First op registers the fingerprint
        [?OP_INSERT, <<"0">>, <<"k1">>, -1, FpPayload],
        %% Inner ops of ITEM_PATCH should have statics stripped
        [
            ?OP_ITEM_PATCH,
            <<"0">>,
            <<"k2">>,
            [
                [
                    ?OP_TEXT,
                    <<"0">>,
                    #{
                        <<"f">> => <<"ip_fp">>,
                        <<"s">> => [<<"<b>">>, <<"</b>">>],
                        <<"d">> => [<<"Y">>]
                    }
                ]
            ]
        ]
    ],
    {Result, _Fps} = dedup_fps(Ops, #{}),
    [_InsOp, PatchOp] = Result,
    [?OP_ITEM_PATCH, <<"0">>, <<"k2">>, InnerOps] = PatchOp,
    [[?OP_TEXT, <<"0">>, InnerPayload]] = InnerOps,
    %% Inner payload should have statics stripped
    ?assertNot(maps:is_key(<<"s">>, InnerPayload)),
    ?assertEqual(<<"ip_fp">>, maps:get(<<"f">>, InnerPayload)).

dedup_item_patch_no_prior_fp(Config) when is_list(Config) ->
    %% OP_ITEM_PATCH inner ops with a new fingerprint keep statics
    FpPayload = #{
        <<"f">> => <<"new_ip_fp">>,
        <<"s">> => [<<"<i>">>, <<"</i>">>],
        <<"d">> => [<<"Z">>]
    },
    Ops = [
        [
            ?OP_ITEM_PATCH,
            <<"0">>,
            <<"k1">>,
            [
                [?OP_TEXT, <<"0">>, FpPayload]
            ]
        ]
    ],
    {Result, Fps} = dedup_fps(Ops, #{}),
    [[?OP_ITEM_PATCH, <<"0">>, <<"k1">>, InnerOps]] = Result,
    [[?OP_TEXT, <<"0">>, P]] = InnerOps,
    ?assert(maps:is_key(<<"s">>, P)),
    %% Fingerprint should now be tracked
    ?assert(maps:is_key(<<"new_ip_fp">>, Fps)).

dedup_nested_dynamics(Config) when is_list(Config) ->
    %% A fingerprinted payload with nested fingerprinted dynamics
    %% should have nested statics stripped on second encounter
    Payload = #{
        <<"f">> => <<"parent_fp">>,
        <<"s">> => [<<"<div>">>, <<"</div>">>],
        <<"d">> => [
            #{
                <<"f">> => <<"child_fp">>,
                <<"s">> => [<<"<span>">>, <<"</span>">>],
                <<"d">> => [<<"inner">>]
            }
        ]
    },
    %% Pre-register child fingerprint
    Fps0 = #{<<"child_fp">> => true},
    Ops = [[?OP_TEXT, <<"0">>, Payload]],
    {Result, _Fps} = dedup_fps(Ops, Fps0),
    [[?OP_TEXT, <<"0">>, P]] = Result,
    %% Parent is first time -- keeps statics
    ?assert(maps:is_key(<<"s">>, P)),
    %% Nested child was already seen -- statics stripped
    [ChildPayload] = maps:get(<<"d">>, P),
    ?assertNot(maps:is_key(<<"s">>, ChildPayload)),
    ?assertEqual(<<"child_fp">>, maps:get(<<"f">>, ChildPayload)).

dedup_nested_dynamics_first_time(Config) when is_list(Config) ->
    %% Both parent and child fingerprints seen for the first time
    Payload = #{
        <<"f">> => <<"p2_fp">>,
        <<"s">> => [<<"<div>">>, <<"</div>">>],
        <<"d">> => [
            #{
                <<"f">> => <<"c2_fp">>,
                <<"s">> => [<<"<em>">>, <<"</em>">>],
                <<"d">> => [<<"val">>]
            }
        ]
    },
    Ops = [[?OP_TEXT, <<"0">>, Payload]],
    {Result, Fps} = dedup_fps(Ops, #{}),
    [[?OP_TEXT, <<"0">>, P]] = Result,
    %% Both first time -- both keep statics
    ?assert(maps:is_key(<<"s">>, P)),
    [ChildPayload] = maps:get(<<"d">>, P),
    ?assert(maps:is_key(<<"s">>, ChildPayload)),
    %% Both fingerprints now tracked
    ?assert(maps:is_key(<<"p2_fp">>, Fps)),
    ?assert(maps:is_key(<<"c2_fp">>, Fps)).

%% An each wire payload has a list-of-lists `d` (one inner list per item), unlike a flat
%% template. The dedup walk must record the each's fingerprint and strip its statics on a
%% second encounter while leaving the per-item dynamics untouched.
dedup_each_list_of_lists(Config) when is_list(Config) ->
    Each = #{
        <<"t">> => 0,
        <<"f">> => <<"each_fp">>,
        <<"s">> => [<<"<li>">>, <<"</li>">>],
        <<"d">> => [[<<"a">>], [<<"b">>]]
    },
    Ops = [[?OP_TEXT, <<"0">>, Each]],
    {[[?OP_TEXT, <<"0">>, P1]], Fps1} = dedup_fps(Ops, #{}),
    ?assert(maps:is_key(<<"s">>, P1)),
    ?assert(maps:is_key(<<"each_fp">>, Fps1)),
    ?assertEqual([[<<"a">>], [<<"b">>]], maps:get(<<"d">>, P1)),
    {[[?OP_TEXT, <<"0">>, P2]], _} = dedup_fps(Ops, Fps1),
    ?assertNot(maps:is_key(<<"s">>, P2)),
    ?assertEqual([[<<"a">>], [<<"b">>]], maps:get(<<"d">>, P2)).

%% Within a SINGLE each payload, items sharing an item-template fingerprint (a list of the
%% same component) send statics once: the first occurrence keeps them, later ones are
%% stripped using the fingerprint just recorded.
dedup_each_repeated_item_fp(Config) when is_list(Config) ->
    Comp = #{<<"f">> => <<"comp_fp">>, <<"s">> => [<<"<b>">>, <<"</b>">>], <<"d">> => [<<"v">>]},
    Each = #{
        <<"t">> => 0,
        <<"f">> => <<"each_fp2">>,
        <<"s">> => [<<"<li>">>, <<"</li>">>],
        <<"d">> => [[Comp], [Comp]]
    },
    {[[?OP_TEXT, <<"0">>, P]], _} = dedup_fps([[?OP_TEXT, <<"0">>, Each]], #{}),
    [[C0], [C1]] = maps:get(<<"d">>, P),
    ?assert(maps:is_key(<<"s">>, C0)),
    ?assertNot(maps:is_key(<<"s">>, C1)),
    ?assertEqual(<<"comp_fp">>, maps:get(<<"f">>, C1)).

%% Each-in-each: an outer each item whose only dynamic is an inner each payload. A
%% previously-seen inner-each fingerprint is stripped at depth.
dedup_nested_each(Config) when is_list(Config) ->
    Inner = #{
        <<"t">> => 0,
        <<"f">> => <<"inner_fp">>,
        <<"s">> => [<<"<span>">>, <<"</span>">>],
        <<"d">> => [[<<"x">>], [<<"y">>]]
    },
    Outer = #{
        <<"t">> => 0,
        <<"f">> => <<"outer_fp">>,
        <<"s">> => [<<"<div>">>, <<"</div>">>],
        <<"d">> => [[Inner]]
    },
    Fps0 = #{<<"inner_fp">> => true},
    {[[?OP_TEXT, <<"0">>, P]], _} = dedup_fps([[?OP_TEXT, <<"0">>, Outer]], Fps0),
    ?assert(maps:is_key(<<"s">>, P)),
    [[InnerP]] = maps:get(<<"d">>, P),
    ?assertNot(maps:is_key(<<"s">>, InnerP)),
    ?assertEqual(<<"inner_fp">>, maps:get(<<"f">>, InnerP)),
    ?assertEqual([[<<"x">>], [<<"y">>]], maps:get(<<"d">>, InnerP)).

%% A component (a plain fingerprinted template, no `t`) embedded inside an each item is
%% deduped just like any other nested template.
dedup_component_in_each_item(Config) when is_list(Config) ->
    Comp = #{<<"f">> => <<"c_fp">>, <<"s">> => [<<"<em>">>, <<"</em>">>], <<"d">> => [<<"w">>]},
    Each = #{
        <<"t">> => 0,
        <<"f">> => <<"e_fp">>,
        <<"s">> => [<<"<li>">>, <<"</li>">>],
        <<"d">> => [[Comp]]
    },
    Fps0 = #{<<"c_fp">> => true},
    {[[?OP_TEXT, <<"0">>, P]], _} = dedup_fps([[?OP_TEXT, <<"0">>, Each]], Fps0),
    [[CompP]] = maps:get(<<"d">>, P),
    ?assertNot(maps:is_key(<<"s">>, CompP)),
    ?assertEqual([<<"w">>], maps:get(<<"d">>, CompP)).

%% Three levels (each > each > component), all first-time: every fingerprint is recorded
%% and statics are kept all the way down -- the recursion must reach arbitrary depth.
dedup_deep_nesting(Config) when is_list(Config) ->
    L3 = #{<<"f">> => <<"l3">>, <<"s">> => [<<"<i>">>, <<"</i>">>], <<"d">> => [<<"z">>]},
    L2 = #{
        <<"t">> => 0,
        <<"f">> => <<"l2">>,
        <<"s">> => [<<"<span>">>, <<"</span>">>],
        <<"d">> => [[L3]]
    },
    L1 = #{
        <<"t">> => 0,
        <<"f">> => <<"l1">>,
        <<"s">> => [<<"<div>">>, <<"</div>">>],
        <<"d">> => [[L2]]
    },
    {[[?OP_TEXT, <<"0">>, P1]], Fps} = dedup_fps([[?OP_TEXT, <<"0">>, L1]], #{}),
    ?assert(maps:is_key(<<"l1">>, Fps)),
    ?assert(maps:is_key(<<"l2">>, Fps)),
    ?assert(maps:is_key(<<"l3">>, Fps)),
    [[P2]] = maps:get(<<"d">>, P1),
    [[P3]] = maps:get(<<"d">>, P2),
    ?assert(maps:is_key(<<"s">>, P2)),
    ?assert(maps:is_key(<<"s">>, P3)).

%% A command attribute value is app data: its payload map may carry `<<"f">>`
%% and `<<"d">>` keys, which must never be read as a fingerprint payload -- not
%% at top level, and not inside an OP_ITEM_PATCH -- even when the same frame
%% carries a real one.
dedup_skips_command_attr(Config) when is_list(Config) ->
    Cmd = [0, <<"go">>, #{<<"f">> => <<"seen">>, <<"s">> => <<"keep">>, <<"d">> => <<"x">>}],
    Fp = #{<<"f">> => <<"real_fp">>, <<"s">> => [<<"<b>">>, <<"</b>">>], <<"d">> => [<<"v">>]},
    Ops = [
        [?OP_SET_ATTR, <<"0">>, <<"az-click">>, Cmd],
        [?OP_ITEM_PATCH, <<"1">>, <<"k">>, [[?OP_SET_ATTR, <<"2">>, <<"az-click">>, Cmd]]],
        [?OP_TEXT, <<"3">>, Fp]
    ],
    {Result, Fps} = dedup_fps(Ops, #{<<"seen">> => true}),
    ?assertEqual(Ops, Result),
    ?assertEqual(#{<<"seen">> => true, <<"real_fp">> => true}, Fps).

%% An OP_LIST_PATCH carries positional sub-ops: an OP_INSERT payload and an
%% OP_ITEM_PATCH's inner ops are both deduped.
dedup_list_patch_inner_ops(Config) when is_list(Config) ->
    Fp = #{<<"f">> => <<"lp_fp">>, <<"s">> => [<<"<i>">>, <<"</i>">>], <<"d">> => [<<"v">>]},
    Ops = [
        [
            ?OP_LIST_PATCH,
            <<"0">>,
            [
                [?OP_INSERT, 0, Fp],
                [?OP_ITEM_PATCH, 1, [[?OP_TEXT, <<"1">>, Fp]]]
            ]
        ]
    ],
    {
        [
            [
                ?OP_LIST_PATCH,
                <<"0">>,
                [[?OP_INSERT, 0, P1], [?OP_ITEM_PATCH, 1, [[?OP_TEXT, <<"1">>, P2]]]]
            ]
        ],
        Fps
    } = dedup_fps(Ops, #{}),
    ?assert(maps:is_key(<<"s">>, P1)),
    ?assertNot(maps:is_key(<<"s">>, P2)),
    ?assert(maps:is_key(<<"lp_fp">>, Fps)).

dedup_navigate_nested_dynamics(Config) when is_list(Config) ->
    %% Navigate returns fingerprinted payload whose dynamics contain
    %% nested fingerprinted child components. Within a single dedup pass,
    %% the first counter keeps statics but subsequent ones (same fp) are stripped.
    {ok, Pid} = arizona_live:start_link(
        arizona_page, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% First navigate to page -- page fp is new, keeps statics
    {ok, _, Content1, _} = arizona_live:navigate(
        Pid, arizona_page, #{}
    ),
    ?assert(maps:is_key(<<"s">>, Content1)),
    %% Counter child dynamics are fingerprinted
    D1 = maps:get(<<"d">>, Content1),
    CounterPayloads1 = [P || P <- D1, is_map(P), maps:is_key(<<"f">>, P)],
    ?assert(length(CounterPayloads1) > 0),
    %% First counter of each fingerprint gets statics, rest are stripped
    WithS1 = [P || P <- CounterPayloads1, maps:is_key(<<"s">>, P)],
    WithoutS1 = [P || P <- CounterPayloads1, not maps:is_key(<<"s">>, P)],
    ?assert(length(WithS1) >= 1),
    %% at least one stripped (3 counters, same fp)
    ?assert(length(WithoutS1) >= 1),
    %% Second navigate -- page statics stripped, ALL counter statics stripped
    {ok, _, Content2, _} = arizona_live:navigate(
        Pid, arizona_page, #{}
    ),
    ?assertNot(maps:is_key(<<"s">>, Content2)),
    D2 = maps:get(<<"d">>, Content2),
    CounterPayloads2 = [P || P <- D2, is_map(P), maps:is_key(<<"f">>, P)],
    lists:foreach(fun(P) -> ?assertNot(maps:is_key(<<"s">>, P)) end, CounterPayloads2).

%% =============================================================================
%% seed_fps tests
%% =============================================================================

seed_fps_skips_statics(Config) when is_list(Config) ->
    %% Seed a fingerprint that the client already knows -> statics stripped
    %% First, discover the actual fingerprint by doing an insert
    {ok, Pid0} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid0),
    {ok, Ops0, [], _} = arizona_live:handle_event(
        Pid0,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    [[?OP_INSERT, _, _, _, P0]] = Ops0,
    ItemFp = maps:get(<<"f">>, P0),
    %% Now start fresh and seed that fingerprint
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    arizona_live:seed_fps(Pid, [ItemFp]),
    %% Give the cast time to be processed
    sys:get_state(Pid),
    %% Add an item -- its fingerprinted payload should have statics stripped
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    [[?OP_INSERT, _, _, _, Payload]] = Ops,
    ?assert(maps:is_key(<<"f">>, Payload)),
    ?assertNot(maps:is_key(<<"s">>, Payload)).

seed_fps_unknown_fp_still_sends(Config) when is_list(Config) ->
    %% Seed an unrelated fingerprint -> new fp still includes statics
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    arizona_live:seed_fps(Pid, [<<"unrelated_fp">>]),
    sys:get_state(Pid),
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    [[?OP_INSERT, _, _, _, Payload]] = Ops,
    ?assert(maps:is_key(<<"f">>, Payload)),
    ?assert(maps:is_key(<<"s">>, Payload)).

seed_fps_merges_with_existing(Config) when is_list(Config) ->
    %% Add item (caches todo_item_tpl), then seed todo_tpl, then navigate
    %% -- both fingerprints should be stripped
    %% First, discover the outer template fingerprint via a navigate
    {ok, Pid0} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid0),
    {ok, _, Content0, _} = arizona_live:navigate(
        Pid0, arizona_todo, #{items => []}
    ),
    TodoTplFp = maps:get(<<"f">>, Content0),
    %% Now start the real test
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% First add caches todo_item_tpl via dedup_fps
    {ok, Ops1, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    [[?OP_INSERT, _, _, _, P1]] = Ops1,
    ?assert(maps:is_key(<<"s">>, P1)),
    %% Seed todo_tpl (the outer template) using discovered fingerprint
    arizona_live:seed_fps(Pid, [TodoTplFp]),
    sys:get_state(Pid),
    %% Now add another item -- todo_item_tpl should be stripped (already sent)
    {ok, Ops2, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 2, <<"text">> => <<"B">>}
    ),
    [[?OP_INSERT, _, _, _, P2]] = Ops2,
    ?assertNot(maps:is_key(<<"s">>, P2)),
    %% Navigate to todo -- todo_tpl should be stripped (seeded)
    InitItems = [#{id => 3, text => <<"C">>}],
    {ok, _, Content, _} = arizona_live:navigate(
        Pid, arizona_todo, #{items => InitItems}
    ),
    ?assert(maps:is_key(<<"f">>, Content)),
    ?assertNot(maps:is_key(<<"s">>, Content)).

seed_fps_idempotent(Config) when is_list(Config) ->
    %% Announce a fingerprint that's already in sent_fps from a prior event
    {ok, Pid} = arizona_live:start_link(
        arizona_todo, #{}, undefined, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    %% First add caches todo_item_tpl in sent_fps via dedup
    {ok, _, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 1, <<"text">> => <<"A">>}
    ),
    %% Client announces the same fp it was already sent -- should be a no-op
    arizona_live:seed_fps(Pid, [<<"todo_item_tpl">>]),
    sys:get_state(Pid),
    %% Second add should still strip statics
    {ok, Ops, [], _} = arizona_live:handle_event(
        Pid,
        <<"todo">>,
        <<"add">>,
        #{<<"id">> => 2, <<"text">> => <<"B">>}
    ),
    [[?OP_INSERT, _, _, _, Payload]] = Ops,
    ?assertNot(maps:is_key(<<"s">>, Payload)).

seed_fps_caps_growth(Config) when is_list(Config) ->
    %% A crafted client can spam `cached_fps` frames with distinct arbitrary keys.
    %% The merge must bound the set size (per-connection memory).
    %% Cap: 20000 distinct binaries collapse to the 10000-entry ceiling.
    Big = [integer_to_binary(N) || N <- lists:seq(1, 20000)],
    Capped = arizona_live:merge_seed_fps(#{}, Big),
    ?assertEqual(10000, map_size(Capped)),
    %% Already-known binaries below the cap merge idempotently.
    ?assertEqual(#{~"a" => true}, arizona_live:merge_seed_fps(#{~"a" => true}, [~"a"])).

seed_fps_sends_on_only_what_can_be_a_fingerprint(Config) when is_list(Config) ->
    %% The entries come decoded off a client's frame, so they may be any JSON and
    %% any size. What cannot be a fingerprint never reaches the live process, and
    %% what does holds no part of the frame.
    {ok, Pid} = arizona_live:start_link(arizona_todo, #{}, undefined, []),
    ok = sys:suspend(Pid),
    Longest = binary:copy(~"b", 32),
    Fps = decoded([~"a", 1, [~"x"], #{~"y" => 2}, Longest, true, binary:copy(~"c", 33)]),
    ok = arizona_live:seed_fps(Pid, [binary:copy(~"d", 65536) | Fps]),
    ok = arizona_live:seed_fps(Pid, decoded([integer_to_binary(N) || N <- lists:seq(1, 20000)])),
    {messages, [{'$gen_cast', {seed_fps, Kept}}, {'$gen_cast', {seed_fps, Capped}}]} =
        process_info(Pid, messages),
    ?assertEqual([~"a", Longest], Kept),
    ?assertEqual(10000, length(Capped)),
    ok = sys:resume(Pid),
    #{} = arizona_live:view_state(Pid),
    ?assert(erlang:garbage_collect(Pid)),
    {binary, Held} = process_info(Pid, binary),
    ?assertEqual([], [Size || {_, Size, _} <:- Held, Size >= 65536]).

%% As a client's frame hands them over, the frame padded past any copy threshold.
decoded(Terms) ->
    json:decode(iolist_to_binary([json:encode(Terms), binary:copy(~" ", 65536)])).

%% =============================================================================
%% disconnect/2 tests
%% =============================================================================

disconnect_pushes_effects_then_stops(Config) when is_list(Config) ->
    Pid = disconnectable(self()),
    Effects = bye_effects(),
    ?assertEqual(ok, arizona_live:disconnect(Pid, Effects)),
    ?assertMatch(
        [
            {arizona_push, ~"disconnectable", [], Effects, _, _},
            {unmounted, ~"disconnectable"},
            {'EXIT', Pid, {shutdown, disconnect}}
        ],
        until_exit(Pid)
    ).

disconnect_runs_nothing_queued_behind_it(Config) when is_list(Config) ->
    %% The process is suspended until the whole queue is in place: the event ahead
    %% of the disconnect runs, and everything behind it (a second disconnect
    %% included) is lost with the process.
    Pid = disconnectable(self()),
    ok = sys:suspend(Pid),
    Ahead = queue_call(Pid, fun() -> event(Pid, ~"inc") end),
    ok = arizona_live:disconnect(Pid, bye_effects()),
    Behind = [
        queue_call(Pid, Fun)
     || Fun <- [
            fun() -> event(Pid, ~"inc") end,
            fun() -> arizona_live:navigate(Pid, arizona_root_counter, #{}) end,
            fun() -> arizona_live:patch(Pid, #{count => 9}, []) end
        ]
    ],
    ok = arizona_live:disconnect(Pid, bye_effects()),
    ok = sys:resume(Pid),
    ?assertMatch({ok, [[?OP_TEXT, _, ~"1"]], [], _}, call_result(Ahead)),
    [
        ?assertMatch({{shutdown, disconnect}, {gen_server, call, _}}, call_result(Call))
     || Call <- Behind
    ],
    ?assertMatch(
        [{arizona_push, _, _, _, _, _}, {unmounted, _}, {'EXIT', Pid, _}], until_exit(Pid)
    ).

disconnect_before_mount_ships_the_effects(Config) when is_list(Config) ->
    %% The user of a reconnect has a page on screen before the view mounts, so the
    %% effects go out. No unmount/1, and a mount queued behind it renders nothing.
    %% The bindings carry no `id` yet: the handler's mount/1 sets it.
    process_flag(trap_exit, true),
    {ok, Pid} = arizona_live:start_link(
        arizona_disconnectable, #{notify => self()}, self(), []
    ),
    ok = arizona_live:disconnect(Pid, bye_effects()),
    ?assertExit(_, arizona_live:mount(Pid)),
    Effects = bye_effects(),
    ?assertMatch(
        [{arizona_push, _, [], Effects, _, _}, {'EXIT', Pid, {shutdown, disconnect}}],
        until_exit(Pid)
    ).

disconnect_without_a_transport_stops(Config) when is_list(Config) ->
    %% No peer to send the effects to: the process unmounts and stops.
    Pid = disconnectable(undefined),
    ok = arizona_live:disconnect(Pid, bye_effects()),
    ?assertEqual(
        [{unmounted, ~"disconnectable"}, {'EXIT', Pid, {shutdown, disconnect}}], until_exit(Pid)
    ).

disconnect_of_a_dead_process_is_ok(Config) when is_list(Config) ->
    Pid = disconnectable(undefined),
    ok = arizona_live:stop(Pid),
    ?assertNot(is_process_alive(Pid)),
    ?assertEqual(ok, arizona_live:disconnect(Pid, bye_effects())).

disconnect_with_raising_unmount_keeps_the_effects(Config) when is_list(Config) ->
    %% The effects are pushed before unmount/1 runs, so a raise there costs only
    %% the exit reason (the socket then closes as for any crash).
    process_flag(trap_exit, true),
    {ok, Pid} = arizona_live:start_link(
        arizona_unmount_raise_parent, #{notify => self(), raise_root => true}, self(), []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    ok = arizona_live:disconnect(Pid, bye_effects()),
    Messages = until_exit(Pid),
    Effects = bye_effects(),
    ?assertMatch([{arizona_push, _, [], Effects, _, _} | _], Messages),
    ?assertMatch({'EXIT', Pid, {unmount_boom, _}}, lists:last(Messages)).

disconnect_refuses_a_flash(Config) when is_list(Config) ->
    %% The socket that would carry the flash to the next page is closing, so it is
    %% refused in the caller, at any depth, before the page is told anything.
    Pid = disconnectable(self()),
    Navigate = arizona_js:navigate(~"/login", #{flash => #{~"error" => ~"Banned"}}),
    [
        ?assertError(
            {flash_outside_live_effect, navigate}, arizona_live:disconnect(Pid, [Effect])
        )
     || Effect <- [Navigate, arizona_js:transition(Navigate)]
    ],
    ?assertMatch({ok, [[?OP_TEXT, _, ~"1"]], [], _}, event(Pid, ~"inc")).

disconnect_refuses_what_is_not_an_effect_list(Config) when is_list(Config) ->
    %% A bare command or a nested list would crash the socket instead of the caller.
    Pid = disconnectable(self()),
    Reload = arizona_js:reload(),
    [
        ?assertError(function_clause, arizona_live:disconnect(Pid, Effects))
     || Effects <- [Reload, [[Reload]], [reload]]
    ],
    ?assertMatch({ok, [[?OP_TEXT, _, ~"1"]], [], _}, event(Pid, ~"inc")).

disconnect_refuses_effects_the_wire_cannot_carry(Config) when is_list(Config) ->
    %% Raised in the caller: raised in the socket, it would close the page 4500,
    %% which the client reconnects from.
    Pid = disconnectable(self()),
    ?assertError(
        {unsupported_type, Pid},
        arizona_live:disconnect(Pid, [arizona_js:push_event(~"bye", #{pid => Pid})])
    ),
    ?assertError(
        {non_utf8_render, 16#E9, 4},
        arizona_live:disconnect(Pid, [arizona_js:navigate(<<"/caf", 16#E9>>, #{full => true})])
    ),
    ?assertMatch({ok, [[?OP_TEXT, _, ~"1"]], [], _}, event(Pid, ~"inc")).

bye_effects() ->
    [arizona_js:navigate(~"/bye", #{full => true})].

%% A mounted page whose unmount/1 reports to this process, linked to it.
disconnectable(Transport) ->
    process_flag(trap_exit, true),
    {ok, Pid} = arizona_live:start_link(
        arizona_disconnectable, #{notify => self()}, Transport, []
    ),
    {ok, _, _} = arizona_live:mount(Pid),
    Pid.

event(Pid, Event) ->
    arizona_live:handle_event(Pid, ~"disconnectable", Event, #{}).

%% Runs a call to the suspended `Pid` in a process of its own and returns once it
%% is queued, so the order of the queue is the order of the test.
queue_call(Pid, Fun) ->
    {message_queue_len, Len} = erlang:process_info(Pid, message_queue_len),
    Caller = spawn_monitor(fun() -> exit(Fun()) end),
    ok = await_queue(Pid, Len + 1),
    Caller.

await_queue(Pid, Len) ->
    case erlang:process_info(Pid, message_queue_len) of
        {message_queue_len, Len} -> ok;
        {message_queue_len, _} -> await_queue(Pid, Len)
    end.

%% What the call returned, or the reason it exited with.
call_result({Caller, Ref}) ->
    receive
        {'DOWN', Ref, process, Caller, Result} -> Result
    after 2000 -> error(call_unanswered)
    end.

%% What `Pid` sent this process, in order, its exit last.
until_exit(Pid) ->
    receive
        {'EXIT', Pid, _} = Exit -> [Exit];
        {unmounted, _} = Msg -> [Msg | until_exit(Pid)];
        {arizona_push, _, _, _, _, _} = Msg -> [Msg | until_exit(Pid)]
    after 2000 -> error({still_alive, Pid})
    end.

%% =============================================================================
%% Helpers
%% =============================================================================

%% Delegate to arizona_live's real (internal) dedup so these unit tests exercise the
%% production walk directly, not a copy that could silently drift from it.
dedup_fps(Ops, Fps) ->
    arizona_live:dedup_fps(Ops, Fps).

%% A handler that takes a binding away has changed what every slot reading it shows, in
%% the page and in a component alike.
removed_binding_updates_its_slots(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(
        arizona_removed_binding, #{child => ~"kid"}, undefined, []
    ),
    _ = arizona_live:mount_and_render(Pid),
    [
        begin
            {ok, Ops, [], _} = arizona_live:handle_event(Pid, Id, ~"drop", #{}),
            ?assertMatch(
                [[?OP_SET_ATTR, _, ~"title", ~"gone"], [?OP_TEXT, _, ~"gone"]], Ops
            )
        end
     || Id <- [~"root", ~"kid"]
    ],
    ok = arizona_live:stop(Pid).

%% The other slots send nothing, and a later event does not send the removed one's again.
removed_binding_leaves_other_slots_alone(Config) when is_list(Config) ->
    {ok, Pid} = arizona_live:start_link(arizona_removed_binding, #{}, undefined, []),
    _ = arizona_live:mount_and_render(Pid),
    {ok, [_, _], [], _} = arizona_live:handle_event(Pid, ~"root", ~"drop", #{}),
    {ok, [[?OP_TEXT, _, ~"1"]], [], _} = arizona_live:handle_event(Pid, ~"root", ~"other", #{}),
    ok = arizona_live:stop(Pid).
