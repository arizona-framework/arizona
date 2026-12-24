-module(arizona_static_helper_page).
%% A page whose root is a local helper's, so the compiler marks only its child.
-include("arizona_stateful.hrl").
-export([mount/1, render/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {
        #{
            id => ~"page",
            title => maps:get(title, Bindings, ~"HELPER"),
            path => maps:get(path, Bindings, ~"/")
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    page(Bindings).

page(Bindings) ->
    ?html(
        {'div', [{id, ?get(id)}], [
            {h1, [], [?get(title)]},
            ?stateful(arizona_static_page, #{id => ~"child_view", title => ?get(title)})
        ]}
    ).
