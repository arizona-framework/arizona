-module(arizona_text_backend).
-moduledoc false.
-behaviour(arizona_renderer).

%% A render target the framework does not ship, named by backend in a template
%% (`arizona_template:target(arizona_text_backend, Elems)`) and compiled as the
%% target `text`. It writes elements as `[tag attrs]...[/tag]`,
%% so its output is told apart from HTML at a glance, and it answers the capability
%% callbacks the way a frame-repainting target does: no live root, no keyed item
%% ops, no list patch, no `?local`, repeatable attributes. It leaves out the
%% optional `embed_attrs/2`, as `arizona_terminal` does.

-export([name/1]).
-export([element_open/1]).
-export([az_attr/1]).
-export([element_open_end/2]).
-export([element_void_close/0]).
-export([element_close/1]).
-export([attr/2]).
-export([attr_bool/2]).
-export([attr_command/2]).
-export([attr_dynamic_prefix/1]).
-export([children_sep/0]).
-export([each_items/1]).
-export([text_child/1]).
-export([content_slot_az/2]).
-export([content_slot_open/1]).
-export([content_slot_close/0]).
-export([is_void/1]).
-export([raw_text_kind/2]).
-export([data_format/2]).
-export([content_context/2]).
-export([neutralize_raw_text/4]).
-export([scope_static/3]).
-export([supports_list_patch/0]).
-export([target/0]).
-export([supports_live_root/0]).
-export([content_type/0]).
-export([error_template/1]).
-export([supports_local/0]).
-export([single_root_document/0]).
-export([supports_nodiff_keep/0]).
-export([supports_keyed_item_ops/0]).
-export([format_error/1]).
-export([implied_attrs/2]).
-export([boolean_attrs/0]).
-export([attr_names/0]).
-export([escape/1]).
-export([render_attr/2]).
-export([wire_escape/1]).
-export([wire_attr/2]).

name(Bin) when is_binary(Bin) -> Bin;
name(Atom) -> atom_to_binary(Atom).

element_open(TagName) -> <<"[", TagName/binary>>.

az_attr(_Az) -> <<>>.

element_open_end(_Tag, _Context) -> ~"]".

element_void_close() -> ~"/]".

element_close(TagName) -> <<"[/", TagName/binary, "]">>.

attr(Name, Value) -> <<" ", Name/binary, "=", Value/binary>>.

attr_bool(Name, true) -> <<" ", Name/binary>>;
attr_bool(_Name, false) -> <<>>.

-spec attr_command(binary(), term()) -> no_return().
attr_command(Name, _Cmd) -> reject(Name).

-spec attr_dynamic_prefix(binary()) -> no_return().
attr_dynamic_prefix(Name) -> reject(Name).

children_sep() -> <<>>.

each_items(Items) -> Items.

text_child(Text) -> Text.

content_slot_az(ElemAz, Slot) -> <<ElemAz/binary, "t", (integer_to_binary(Slot))/binary>>.

content_slot_open(_Az) -> <<>>.

content_slot_close() -> <<>>.

is_void(br) -> true;
is_void(~"br") -> true;
is_void(_Tag) -> false.

raw_text_kind(_Tag, _Context) -> none.

data_format(_Tag, _LiteralAttrs) -> none.

content_context(_Tag, Parent) -> Parent.

neutralize_raw_text(_Tag, _Before, _After, Value) -> Value.

scope_static(_Fp, _Prefix, Static) -> Static.

supports_list_patch() -> false.

target() -> text.

supports_live_root() -> false.

content_type() -> ~"text/plain; charset=utf-8".

error_template(#{request_id := Id, error_info := ErrorInfo}) ->
    {content_type(), arizona_error:crash_text(Id, ErrorInfo)}.

supports_local() -> false.

single_root_document() -> false.

supports_nodiff_keep() -> false.

supports_keyed_item_ops() -> false.

%% The reasons this target's other answers let reach it: no raw text, no `?local`,
%% no keyed item ops, no selection roles.
format_error(improper_template_list) -> "text: a template list must be proper";
format_error(computed_element_tag) -> "text: a tag must be a literal atom";
format_error(element_in_comprehension) -> "text: use ?each for a list of elements";
format_error(each_body_not_element) -> "text: an ?each item must be an element";
format_error(each_stream_body_not_element) -> "text: a stream item must be an element";
format_error(each_named_fun_multi_clause) -> "text: one clause per ?each callback";
format_error(each_named_fun_undefined) -> "text: the ?each callback is undefined";
format_error(each_remote_fun_ref) -> "text: the ?each callback must be local";
format_error(local_unsupported) -> "text: ?local is not supported";
format_error(local_orphaned) -> "text: ?local outside an element";
format_error(nodiff_value) -> "text: az-nodiff takes no value";
format_error(nested_nodiff) -> "text: az-nodiff on a nested element";
format_error(effect_in_content) -> "text: a command is not content";
format_error(each_stream_body_control_flow) -> "text: a stream item must be one element";
format_error(stream_each_multi_root) -> "text: a stream item has one root";
format_error({stateful_in_layout, _Mod, _Fun, _Handler}) -> "text: no ?stateful in a layout".

implied_attrs(_Tag, _Names) -> [].

boolean_attrs() -> presence.

attr_names() -> repeatable.

escape(Bin) -> binary:replace(Bin, ~"[", ~"\\[", [global]).

-spec render_attr(binary(), term()) -> no_return().
render_attr(Name, _Value) -> reject(Name).

wire_escape(Bin) -> escape(Bin).

-spec wire_attr(binary(), term()) -> no_return().
wire_attr(Name, _Value) -> reject(Name).

-spec reject(binary()) -> no_return().
reject(Name) ->
    erlang:error({arizona_render_reject, <<"no dynamic attributes here: ", Name/binary>>}).
