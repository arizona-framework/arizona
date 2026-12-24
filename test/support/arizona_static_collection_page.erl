-module(arizona_static_collection_page).
-moduledoc """
A page of an `arizona_static` collection: its own title and path, and a
navigation built from every page of the collection.
""".
-include("arizona_stateful.hrl").

-export([mount/1]).
-export([render/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {
        #{
            id => ~"collection_page",
            title => maps:get(title, Bindings),
            site => maps:get(site, Bindings, ~"none"),
            path => maps:get(path, Bindings),
            pages => maps:get(pages, Bindings)
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}, {'data-path', ?get(path)}, {'data-site', ?get(site)}, az_nodiff], [
            {h1, [], [?get(title)]},
            ?each(
                fun(#{title := Title, path := Path}) -> {a, [{href, Path}], [Title]} end,
                ?get(pages)
            )
        ]}
    ).
