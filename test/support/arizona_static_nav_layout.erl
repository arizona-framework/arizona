-module(arizona_static_nav_layout).
%% The shell of a generated site whose pages the static client swaps
%% (e2e/parallel/arizona_static_nav.spec.js, arizona_static_SUITE).
-include("arizona_stateless.hrl").
-export([render/1]).
-export([marks_page/1]).
-export([view_first/1]).
-export([view_last/1]).

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html([
        ~"<!DOCTYPE html>",
        {html, [{lang, ~"en"}], [
            {head, [], [
                {meta, [{charset, ~"utf-8"}]},
                {title, [], [?get(title)]},
                %% A tracking pixel: what follows it must still be read as the head.
                {noscript, [], [{img, [{src, ~"/pixel.gif"}]}]},
                {meta, [{name, ~"description"}, {content, [~"About ", ?get(title)]}]},
                {meta, [{property, ~"og:title"}, {content, ?get(title)}]},
                {link, [{rel, ~"canonical"}, {href, ?get(path)}]},
                {script, [{type, ~"application/ld+json"}], [
                    ?raw(json:encode(#{name => ?get(title)}))
                ]},
                {noscript, [], [{style, [], [~"h1 { color: red }"]}]},
                ?raw(?get(head, <<>>))
            ]},
            {body, [], [
                {header, [], [
                    {a, [{id, ~"nav-a"}, {href, ~"/a/"}, az_navigate], [~"A"]},
                    {a, [{id, ~"nav-b"}, {href, ~"/b/"}, az_navigate], [~"B"]},
                    {input, [{id, ~"chrome"}]}
                ]},
                {main, [], [?inner_content]},
                {script, [{type, ~"module"}], [
                    ~"""
                    import * as client from '/js/arizona-static.min.js';
                    window.log = [];
                    const log = (...words) => window.log.push(words.join(' '));
                    client.hooks.Probe = {
                        mounted() { log('mounted', this.el.dataset.name, document.title); },
                        destroyed() { log('destroyed', this.el.dataset.name); },
                    };
                    window.arizona = client;
                    window.stop = client.start();
                    """
                ]}
            ]}
        ]}
    ]).

%% A shell that shows which page it wraps.
-spec marks_page(az:bindings()) -> az:template().
marks_page(Bindings) ->
    ?html([
        ~"<!DOCTYPE html>",
        {html, [], [
            {head, [], [{title, [], [?get(title)]}]},
            {body, [], [{nav, [], [?get(title)]}, ?inner_content]}
        ]}
    ]).

%% The same markup with the view at either end of it.
-spec view_first(az:bindings()) -> az:template().
view_first(Bindings) ->
    ?html([?inner_content, ~"<p>x</p>"]).

-spec view_last(az:bindings()) -> az:template().
view_last(Bindings) ->
    ?html([~"<p>x</p>", ?inner_content]).
