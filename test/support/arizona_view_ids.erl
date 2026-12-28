-module(arizona_view_ids).
-include("arizona_stateful.hrl").
-export([mount/1]).
-export([render/1]).
-export([handle_event/3]).

%% Child view ids and stream keys an app takes from its users. `extra` (a query
%% param) is the id of the last child, so a test can name one after another view's
%% patch target (`balance:<Az>`); `note` shares its id with an element of the app that
%% comes first; the third child's id and a stream key hold a NUL, which the page
%% holds as U+FFFD; another key holds a CR and a LF, which it keeps. The first two
%% children change id while the page is live: `rename` gives them the ids of its payload.

-spec mount(az:bindings()) -> az:mount_ret().
mount(Init) ->
    Items = [
        #{id => ~"a", label => ~"a"},
        #{id => ~"n\0ul", label => ~"nul"},
        #{id => ~"c\r\nr", label => ~"cr"}
    ],
    {
        #{
            id => ~"page",
            first => ~"first",
            second => ~"second",
            extra => proplists:get_value(~"extra", maps:get(params, Init, []), ~"extra"),
            items => arizona_stream:new(fun key_of/1, Items)
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {p, [{id, ~"note"}, {class, ~"app"}], [~"an element of the app"]},
            {section, [], [?stateful(arizona_view_ids_kid, #{id => ?get(first)})]},
            {section, [], [?stateful(arizona_view_ids_kid, #{id => ?get(second)})]},
            {section, [], [?stateful(arizona_view_ids_kid, #{id => ~"balance"})]},
            {section, [], [?stateful(arizona_view_ids_kid, #{id => ~"note"})]},
            {section, [], [?stateful(arizona_view_ids_kid, #{id => ~"nul\0view"})]},
            {section, [], [?stateful(arizona_view_ids_kid, #{id => ?get(extra)})]},
            {button,
                [
                    {id, ~"rename"},
                    {az_click, arizona_js:push_event(~"rename", #{~"first" => ~"renamed"})}
                ],
                [~"rename"]},
            {button,
                [
                    {id, ~"swap"},
                    {az_click,
                        arizona_js:push_event(~"rename", #{
                            ~"first" => ?get(second), ~"second" => ?get(first)
                        })}
                ],
                [~"swap"]},
            {button, [{id, ~"patch"}, {az_click, arizona_js:push_event(~"patch")}], [~"patch"]},
            {button, [{id, ~"move"}, {az_click, arizona_js:push_event(~"move")}], [~"move"]},
            {button, [{id, ~"after"}, {az_click, arizona_js:push_event(~"after")}], [~"after"]},
            {button, [{id, ~"remove"}, {az_click, arizona_js:push_event(~"remove")}], [~"remove"]},
            {button, [{id, ~"insert"}, {az_click, arizona_js:push_event(~"insert")}], [~"insert"]},
            {ul, [{id, ~"items"}], [
                ?each(
                    fun(Item, Key) ->
                        {li, [{az_key, Key}], [arizona_template:get(label, Item)]}
                    end,
                    ?get(items)
                )
            ]}
        ]}
    ).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"rename", Ids, Bindings) ->
    {
        Bindings#{
            first => maps:get(~"first", Ids, ?get(first)),
            second => maps:get(~"second", Ids, ?get(second)),
            extra => maps:get(~"extra", Ids, ?get(extra))
        },
        #{},
        []
    };
handle_event(Event, _Payload, Bindings) ->
    {Bindings#{items => change(Event, ?get(items))}, #{}, []}.

change(~"patch", Items0) ->
    Items = arizona_stream:update(Items0, ~"n\0ul", #{id => ~"n\0ul", label => ~"nul 2"}),
    arizona_stream:update(Items, ~"c\r\nr", #{id => ~"c\r\nr", label => ~"cr 2"});
change(~"move", Items) ->
    arizona_stream:move(Items, ~"n\0ul", 0);
change(~"after", Items) ->
    %% The op names the NUL key as the item to place `a` after.
    arizona_stream:move(Items, ~"a", 1);
change(~"remove", Items) ->
    arizona_stream:delete(arizona_stream:delete(Items, ~"n\0ul"), ~"c\r\nr");
change(~"insert", Items) ->
    arizona_stream:insert(Items, #{id => ~"n\0ul", label => ~"back"}).

key_of(#{id := Id}) -> Id.
