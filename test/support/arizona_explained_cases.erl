-module(arizona_explained_cases).
-moduledoc """
Templates for the dev MCP's `explain_template`, each with what it should be marked for and a
change that tells whether that is right: a change of a marked binding sends nothing, one of
any other sends something.
""".
-include("arizona_stateless.hrl").
-export([bindings/0, cases/0]).
-export([clock/1, endless/1, head/1, sources/1, no_address/1]).

-spec bindings() -> az:bindings().
bindings() ->
    #{
        id => ~"x",
        a => ~"a",
        b => ~"b",
        n => 3,
        flag => true,
        user => #{name => ~"N"},
        xs => [~"1", ~"2"],
        items => [#{text => ~"one"}],
        mode => edit,
        error => undefined,
        empty => [],
        nothing => #{},
        answer => {ok, ~"v"},
        rows => arizona_stream:new(fun(Row) -> Row end, [~"r1", ~"r2"]),
        command => arizona_js:push_event(~"go")
    }.

-spec cases() -> [{atom(), fun((map()) -> map()), Marked :: [atom()], {atom(), term()}}].
cases() ->
    [
        %% Marked, and rightly: the change is not sent.
        {helper_given_all, fun helper_given_all/1, [a], {a, ~"new"}},
        {one_read_one_not, fun one_read_one_not/1, [b], {b, ~"new"}},
        {component_given_all, fun component_given_all/1, [a, b], {b, ~"new"}},
        {component_given_more, fun component_given_more/1, [b], {b, ~"new"}},
        {unread_in_an_item, fun unread_in_an_item/1, [a], {a, ~"new"}},
        {helper_in_an_item, fun helper_in_an_item/1, [a], {a, ~"new"}},
        {unread_source, fun unread_source/1, [xs], {xs, [~"3"]}},
        {unread_attribute_part, fun unread_attribute_part/1, [b], {b, ~"new"}},
        {unread_in_a_branch, fun unread_in_a_branch/1, [b], {b, ~"new"}},
        {unread_by_a_child_view, fun unread_by_a_child_view/1, [n], {n, 4}},
        {destructured, fun destructured/1, [user], {user, #{name => ~"new"}}},
        {choice_of_once, fun choice_of_once/1, [flag], {flag, false}},
        {unread_raw, fun unread_raw/1, [a], {a, ~"new"}},
        {unread_select_value, fun unread_select_value/1, [a], {a, ~"2"}},
        %% Taken in the function's head, or in its body, where the render fails without them.
        {atom_in_the_head, fun atom_in_the_head/1, [mode], {mode, view}},
        {empty_list_in_the_head, fun empty_list_in_the_head/1, [empty], {empty, [~"1"]}},
        {empty_map_in_the_head, fun empty_map_in_the_head/1, [nothing], {nothing, #{a => 1}}},
        {tuple_in_the_head, fun tuple_in_the_head/1, [answer], {answer, {ok, ~"new"}}},
        {stream_in_the_head, fun stream_in_the_head/1, [rows],
            {rows, arizona_stream:new(fun(Row) -> Row end, [~"r3"])}},
        {undefined_in_the_body, fun undefined_in_the_body/1, [error], {error, ~"new"}},
        {undefined_by_default, fun undefined_by_default/1, [error], {error, ~"new"}},
        {boolean_by_default, fun boolean_by_default/1, [flag], {flag, false}},
        {key_of_once, fun key_of_once/1, [n], {n, 4}},
        {length_alone, fun length_alone/1, [xs], {xs, [~"1"]}},
        {length_in_the_head, fun length_in_the_head/1, [xs], {xs, [~"1"]}},
        %% Another value makes no difference here, its absence does.
        {threshold, fun threshold/1, [n], {n, 0}},
        %% Not marked: the change is sent.
        {helper_given_a_part, fun helper_given_a_part/1, [], {user, #{name => ~"new"}}},
        {helper_given_with, fun helper_given_with/1, [], {a, ~"new"}},
        {item_field, fun item_field/1, [], {items, [#{text => ~"two"}]}},
        {hoisted, fun hoisted/1, [], {a, ~"new"}},
        {lazy, fun lazy/1, [], {b, ~"new"}},
        {local_beside_it, fun local_beside_it/1, [], {b, ~"new"}},
        %% A view's id can't change.
        {id_taken, fun id_taken/1, [], {b, ~"new"}}
    ].

helper_given_all(Bindings) ->
    ?html({'div', [], [card_a(Bindings)]}).

one_read_one_not(Bindings) ->
    ?html({'div', [], [<<(?get(a))/binary, (maps:get(b, Bindings))/binary>>]}).

helper_given_a_part(Bindings) ->
    ?html({'div', [], [card(?get(user))]}).

helper_given_with(Bindings) ->
    ?html({'div', [], [card_a(?with([a]))]}).

atom_in_the_head(#{mode := Mode} = _Bindings) ->
    ?html({'div', [], [atom_to_binary(Mode)]}).

empty_list_in_the_head(#{empty := Empty} = _Bindings) ->
    ?html({'div', [], [length(Empty)]}).

empty_map_in_the_head(#{nothing := Nothing} = _Bindings) ->
    ?html({'div', [], [map_size(Nothing)]}).

tuple_in_the_head(#{answer := {ok, Value}} = _Bindings) ->
    ?html({'div', [], [Value]}).

stream_in_the_head(#{rows := Rows} = _Bindings) ->
    ?html({ul, [], [?each(fun(Row, Key) -> {li, [{az_key, Key}], [Row]} end, Rows)]}).

undefined_in_the_body(Bindings) ->
    Shown = error_text(maps:get(error, Bindings)),
    ?html({'div', [], [Shown]}).

undefined_by_default(Bindings) ->
    ?html({'div', [], [error_text(maps:get(error, Bindings, undefined))]}).

error_text(undefined) -> ~"fine";
error_text(Text) -> Text.

boolean_by_default(Bindings) ->
    ?html({'div', [{hidden, maps:get(flag, Bindings, true)}], []}).

key_of_once(Bindings) ->
    ?html({'div', [], [?html({p, [az_nodiff, {az_key, maps:get(n, Bindings)}], [?get(a)]})]}).

length_alone(Bindings) ->
    ?html({'div', [], [length(maps:get(xs, Bindings))]}).

length_in_the_head(#{xs := Xs} = _Bindings) ->
    ?html({'div', [], [length(Xs)]}).

threshold(Bindings) ->
    ?html({'div', [{hidden, maps:get(n, Bindings) < 1}], []}).

id_taken(Bindings) ->
    ?html({'div', [{id, maps:get(id, Bindings)}], [?get(b)]}).

%% A `?local` keeps what the browser made of it, and is no slot to mark.
local_beside_it(Bindings) ->
    ?html(
        {'div', [], [
            ?local(~"note", maps:get(a, Bindings)),
            case ?get(flag) of
                true -> {p, [], [?local(~"within", maps:get(a, Bindings)), ?get(b)]};
                false -> ~""
            end
        ]}
    ).

lazy(Bindings) ->
    ?html({'div', [], [?get_lazy(none, fun() -> ?get(b) end)]}).

%% A statement before the template keeps these calls: they are not inlined.
card(Bindings) ->
    Title = ~"t",
    ?html({p, [{title, Title}], [?get(name)]}).

card_a(Bindings) ->
    Title = ~"t",
    ?html({p, [{title, Title}], [?get(a)]}).

badge(Bindings) ->
    ?html({em, [], [?get(a), ?get(b)]}).

component_given_all(Bindings) ->
    ?html({'div', [], [?stateless(fun badge/1, Bindings)]}).

component_given_more(Bindings) ->
    ?html({'div', [], [?stateless(fun badge/1, Bindings#{a => ?get(a)})]}).

unread_in_an_item(Bindings) ->
    ?html({ul, [], [?each(fun(X) -> {li, [], [X, maps:get(a, Bindings)]} end, ?get(xs))]}).

helper_in_an_item(Bindings) ->
    ?html({ul, [], [?each(fun(X) -> {li, [], [X, card_a(Bindings)]} end, ?get(xs))]}).

unread_source(Bindings) ->
    ?html({ul, [], [?each(fun(X) -> {li, [], [X]} end, maps:get(xs, Bindings))]}).

unread_attribute_part(Bindings) ->
    ?html({'div', [{class, [~"k-", ?get(a), maps:get(b, Bindings)]}], []}).

unread_in_a_branch(Bindings) ->
    ?html(
        {'div', [], [
            case ?get(flag) of
                true -> {p, [], [maps:get(b, Bindings)]};
                false -> ~""
            end
        ]}
    ).

unread_by_a_child_view(Bindings) ->
    ?html({'div', [], [?stateful(arizona_counter, #{id => ~"c", count => maps:get(n, Bindings)})]}).

destructured(Bindings) ->
    #{name := Name} = ?get(user),
    ?html({'div', [], [Name]}).

choice_of_once(Bindings) ->
    ?html(
        {'div', [], [
            case maps:get(flag, Bindings) of
                true -> {p, [az_nodiff], [~"1"]};
                false -> {b, [az_nodiff], [~"2"]}
            end
        ]}
    ).

unread_raw(Bindings) ->
    ?html({'div', [], [?raw(maps:get(a, Bindings))]}).

unread_select_value(Bindings) ->
    ?html(
        {select, [{value, maps:get(a, Bindings)}], [
            {option, [{value, ~"a"}], [~"A"]}, {option, [{value, ~"2"}], [~"B"]}
        ]}
    ).

item_field(Bindings) ->
    ?html(
        {'div', [], [
            case ?get(flag) of
                true ->
                    {ul, [], [
                        ?each(
                            fun(Item) -> {li, [], [arizona_template:get(text, Item)]} end,
                            ?get(items)
                        )
                    ]};
                false ->
                    ~""
            end
        ]}
    ).

%% A value made here of nothing that can change, used in two slots, and one of a binding.
hoisted(Bindings) ->
    Label = string:uppercase(~"label"),
    A = ?get(a),
    ?html({'div', [{title, Label}], [Label, A, ?raw(~"<hr>")]}).

-spec clock(az:bindings()) -> az:template().
clock(Bindings) ->
    Field = now_text(),
    ?html(
        {'div', [], [
            {p, [], [now_text()]},
            {p, [], [maps:get(a, Bindings)]},
            {label, [{for, Field}], [~"made in the body"]}
        ]}
    ).

now_text() -> integer_to_binary(erlang:unique_integer()).

-spec endless(az:bindings()) -> az:template().
endless(Bindings) ->
    Title = ~"t",
    ?html({'div', [{title, Title}], [endless(Bindings)]}).

%% Without `n`, or with another one, there is no template at all.
-spec head(az:bindings()) -> az:template().
head(#{n := 3} = Bindings) ->
    ?html({'div', [], [?get(a)]}).

-spec sources(az:bindings()) -> az:template().
sources(Bindings) ->
    Stream = arizona_stream:new(fun(X) -> X end, [~"s1", ~"s2"], #{limit => 1}),
    ?html(
        {'div', [], [
            {ul, [], [?each(fun(X, Key) -> {li, [{az_key, Key}], [X]} end, Stream)]},
            {ol, [], [
                ?each(fun(V, K) -> {li, [], [K, V, ?get(a)]} end, #{k2 => ~"m2", k1 => ~"m1"})
            ]}
        ]}
    ).

-spec no_address(az:bindings()) -> az:template().
no_address(Bindings) ->
    #{
        s => [~"<p>", ~"</p>"],
        d => [{undefined, fun() -> az:get(a, Bindings) end}],
        f => ~"no_address",
        backend => arizona_html
    }.
