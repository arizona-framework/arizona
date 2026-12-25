-module(arizona_static_nav_page).
%% A page of the site arizona_static_nav_layout wraps.
-include("arizona_stateful.hrl").
-export([mount/1, render/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    Title = maps:get(title, Bindings),
    {
        #{
            id => ~"page",
            title => Title,
            path => maps:get(path, Bindings, ~"/"),
            head => maps:get(head, Bindings, <<>>),
            markup => maps:get(markup, Bindings, <<>>),
            choice => maps:get(choice, Bindings, ~"1"),
            command => maps:get(command, Bindings, ~"no command")
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {'div', [{id, ?get(id)}], [
            {h1, [], [?get(title)]},
            {p, [{id, ~"hook"}, {az_hook, ~"Probe"}, {data_name, ?get(title)}], []},
            {p, [{id, ~"local"}], [?local(~"word", ~"initial")]},
            {button, [{id, ~"set"}, {az_click, arizona_js:set(~"word", ~"changed")}], [~"set"]},
            %% Proven only by the page whose render makes it a command.
            {button, [{id, ~"dbl"}, {az_dblclick, ?get(command)}], [~"dbl"]},
            {select, [{id, ~"choice"}, {value, ?get(choice)}], [
                ?raw(~"<option value=\"1\">1</option><option value=\"2\">2</option>")
            ]},
            {button, [{id, ~"go"}, {az_click, arizona_js:navigate(~"/b/")}], [~"go"]},
            {button,
                [
                    {id, ~"go-replace"},
                    {az_click, arizona_js:navigate(~"/b/", #{replace => true})}
                ],
                [~"replace"]},
            {button, [{id, ~"go-full"}, {az_click, arizona_js:navigate(~"/b/", #{full => true})}], [
                    ~"full"
                ]},
            {button,
                [
                    {id, ~"go-slide"},
                    {az_click,
                        arizona_js:transition(arizona_js:navigate(~"/b/"), #{types => [~"slide"]})}
                ],
                [~"slide"]},
            {button, [{id, ~"inline"}, {onclick, ~"window.inline = true"}], [~"inline"]},
            {a, [{id, ~"plain"}, {href, ~"/b/"}], [~"plain"]},
            {a, [{id, ~"patch"}, {href, ~"/b/"}, az_patch], [~"patch"]},
            {a, [{id, ~"noscroll"}, {href, ~"/b/"}, az_navigate, az_noscroll], [~"noscroll"]},
            {a, [{id, ~"fade"}, {href, ~"/b/"}, az_navigate, {az_transition, ~"fade"}], [~"fade"]},
            {a, [{id, ~"far"}, {href, ~"/b/#deep"}, az_navigate], [~"far"]},
            {a, [{id, ~"near"}, {href, ~"#deep"}], [~"near"]},
            {'div', [{id, ~"child"}], [
                ?stateful(arizona_static_page, #{id => ~"child_view", title => ?get(title)})
            ]},
            ?raw(?get(markup)),
            {'div', [{style, ~"height: 3000px"}], []},
            {h2, [{id, ~"deep"}], [~"deep"]},
            {'div', [{style, ~"height: 3000px"}], []}
        ]}
    ).
