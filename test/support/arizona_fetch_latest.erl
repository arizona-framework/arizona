-module(arizona_fetch_latest).
-moduledoc """
**TEST FIXTURE.** Two forms fetching slow `arizona_js:fetch/2` endpoints
(`arizona_fetch_latest_controller`) under `on_repeat => latest`: a GET search, whose
repeat aborts the request in flight, and a POST save, whose repeat is queued behind
it. Each answer dispatches a DOM event the test records, and the save endpoint logs
what it received per `token`, so the test can read which requests reached the
server, in which order, and whether two overlapped. Drives
`e2e/parallel/arizona_fetch_latest.spec.js`.
""".
-include("arizona_stateful.hrl").
-export([mount/1, render/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {#{id => ~"page", title => maps:get(title, Bindings, ~"Latest")}, #{}}.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {h1, [], [?get(title)]},
            {form,
                [
                    {id, ~"search-form"},
                    {method, ~"get"},
                    {az_submit,
                        arizona_js:fetch(~"/fetch-latest/search", #{
                            method => get, on_repeat => latest
                        })}
                ],
                [
                    {input, [{id, ~"search-q"}, {name, ~"q"}, {type, ~"text"}]},
                    {button, [{id, ~"search-submit"}, {type, ~"submit"}], [~"Search"]}
                ]},
            {form,
                [
                    {id, ~"save-form"},
                    {az_submit,
                        arizona_js:fetch(~"/fetch-latest/save", #{
                            method => post, on_repeat => latest
                        })}
                ],
                [
                    {input, [{id, ~"save-token"}, {name, ~"token"}, {type, ~"hidden"}]},
                    {input, [{id, ~"save-value"}, {name, ~"value"}, {type, ~"text"}]},
                    {button, [{id, ~"save-submit"}, {type, ~"submit"}], [~"Save"]}
                ]}
        ]}
    ).
