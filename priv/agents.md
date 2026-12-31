# Building an app with Arizona: a guide for coding agents

For agents that write an application **with** Arizona. It holds what is easy to get wrong, above
all what fails without an error. The reference is at <https://hexdocs.pm/arizona>.

## How a page lives

1. The browser asks for a page. Arizona runs the route's middlewares, then the handler's `mount/1`
   and `render/1`, and answers HTML.
2. The page opens a WebSocket. A process starts for it and runs `mount/1` **again**. After a lost
   connection this step happens again.
3. An event reaches `handle_event/3`, which returns new bindings. Arizona renders again and sends
   only the parts whose bindings changed.

The state lives on the server, in the bindings. The browser holds none unless you say so
(`?local`).

## A page

```erlang
-module(todo_page).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).

mount(_Bindings) ->
    Todos = arizona_stream:new(fun(#{id := Id}) -> Id end),
    {#{id => ~"page", title => ~"Todos", next_id => 1, todos => Todos}, #{}}.

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {h1, [], [?get(title)]},
            {form, [{id, ~"add"}, {az_submit, arizona_js:push_event(~"add")}, az_form_reset], [
                {input, [{name, ~"text"}, required]},
                {button, [], [~"Add"]}
            ]},
            {ul, [], [
                ?each(
                    fun(Item, Key) ->
                        {li, [{az_key, Key}], [
                            arizona_template:get(text, Item),
                            {button,
                                [{az_click, arizona_js:push_event(~"remove", #{~"id" => Key})}],
                                [~"Remove"]}
                        ]}
                    end,
                    ?get(todos)
                )
            ]}
        ]}
    ).

handle_event(~"add", #{~"text" := Text}, #{next_id := Id, todos := Todos} = Bindings) ->
    Todos1 = arizona_stream:insert(Todos, #{id => Id, text => Text}),
    {Bindings#{todos => Todos1, next_id => Id + 1}, #{}, []};
handle_event(~"remove", #{~"id" := Id}, #{todos := Todos} = Bindings) ->
    {Bindings#{todos => arizona_stream:delete(Todos, Id)}, #{}, []}.
```

- An element is `{Tag, Attrs, Children}`, or `{Tag, Attrs}` for one without children.
- `az_click`, `az_submit` and any other `az_<event>` take a command from `arizona_js`.
- `mount/1` returns `{Bindings, Resets}`, `handle_event/3` returns `{Bindings, Resets, Effects}`.
  `Resets` is `#{}` unless a binding has to go back to a value after the render. `Effects` is a
  list of `arizona_js` commands for the browser.
- `mount/1` returns an `id`, and the root element carries it. When the route or the parent gives
  an `id`, return that one.
- Payload keys are binaries. A form's event carries its fields by `name`.

The layout around it is stateless. It reads the bindings the page's `mount/1` returned, and
renders once.

```erlang
-module(todo_layout).
-include_lib("arizona/include/arizona_stateless.hrl").
-export([render/1]).

render(Bindings) ->
    ?html([
        ~"<!DOCTYPE html>",
        {html, [{lang, ~"en"}], [
            {head, [], [
                {meta, [{charset, ~"utf-8"}]},
                {title, [], [?get(title, ~"My app")]}
            ]},
            {body, [], [
                ?inner_content,
                {script, [{type, ~"module"}], [
                    ~"""
                    import { connect } from '/assets/arizona.min.js';
                    connect('/ws');
                    """
                ]}
            ]}
        ]}
    ]).
```

And the routes, in `config/sys.config`:

```erlang
[
    {arizona, [
        {server, #{
            adapter => arizona_roadrunner_server,
            routes => [
                {live, ~"/", todo_page, #{layouts => [{todo_layout, render}]}},
                {ws, ~"/ws", #{}},
                {asset, ~"/assets", {priv_dir, arizona, "static/assets/js"}}
            ]
        }}
    ]}
].
```

That file holds terms only, so no function call can stand in it. There a middleware step is a
`{Module, Function}` pair.

Three more things, or the shell starts and nothing listens, without an error. In `rebar.config`
(`todo` is your application's name):

```erlang
{deps, [arizona, arizona_roadrunner]}.
{shell, [
    {config, "config/sys.config"},
    {apps, [todo]},
    {app_reload_blacklist, [roadrunner]}
]}.
```

And in your `.app.src`, `arizona_roadrunner` and `arizona`, in this order, in `applications`. Then
`rebar3 shell` serves the page at <http://localhost:4040>.

`mount/1` gets nothing of the request by itself. For a route `/users/:id`, name a step in its
options, `middlewares => [{todo_steps, params}]`:

```erlang
-module(todo_steps).
-export([params/2]).

params(Req, Bindings) ->
    (arizona_middleware:extract([path_bindings, params]))(Req, Bindings).
```

`mount/1` then finds the path's values under binary keys (`~"id"`) and the query, a list of pairs,
under `params`.

## What fails without an error

### A slot updates only when it reads the binding itself

Each value in a template is a slot. It is computed again when a binding changes that it read
**inside itself**, through `?get`. A slot that reads nothing shows its first value for ever, while
the parts around it update.

```erlang
-module(guide_frozen).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).

mount(_Bindings) ->
    {#{id => ~"frozen", count => 0}, #{}}.

render(#{count := Count} = Bindings) ->
    ?html(
        {'div', [{id, ?get(id)}], [
            %% Wrong, both never update: taken in the function's head, and read without ?get.
            {p, [], [~"head: ", Count]},
            {p, [], [~"maps: ", maps:get(count, Bindings)]},
            %% Right.
            {p, [], [~"get: ", ?get(count)]}
        ]}
    ).

handle_event(~"inc", _Payload, #{count := Count} = Bindings) ->
    {Bindings#{count => Count + 1}, #{}, []}.
```

- `Count = ?get(count)` ahead of `?html` is fine: the read is moved into each slot that uses it.
- `{ok, Count} = ?get(result)` ahead of it is not. Bind the whole value, and take it apart in the
  slot.
- To empty a binding, give it an empty value. A removed key updates nothing.
- Read inside a value with `maps:get/2`: `User = ?get(user)`, then `maps:get(name, User)`.
- Give a component its values as props: `?stateless(fun card/1, #{user => ?get(user)})`.

### `mount/1` runs more than once, and gets keys that are not yours

- It runs for the HTTP answer and again for the WebSocket. Subscribe, start a timer or count a
  visit only when `?connected` is true.
- It runs again after every reconnect: a lost network, a deploy, a crash in a callback. The
  bindings start anew. What has to last, the todos above too, belongs in a database or a process
  of your own, and `mount/1` reads it from there.
- After a navigation, its argument also holds bindings of the page before. Build a new map and
  take what you accept with `maps:get/3`. Don't return the argument and don't merge into it.

```erlang
-module(guide_clock).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1, handle_info/2]).

mount(Given) ->
    Bindings = #{id => ~"clock", zone => maps:get(zone, Given, ~"UTC"), ticks => 0},
    ?connected andalso ?send_after(1000, tick),
    {Bindings, #{}}.

render(Bindings) ->
    ?html({p, [{id, ?get(id)}], [?get(zone), ~": ", ?get(ticks)]}).

handle_info(tick, #{ticks := Ticks} = Bindings) ->
    ?send_after(1000, tick),
    {Bindings#{ticks => Ticks + 1}, #{}, []}.
```

### A field shows its binding again after an event

A field whose `value`, `checked` or `selected` comes from a binding belongs to the server. Once an
event that carried it is answered, it shows the binding again. Store what the user sent, also when
you refuse it.

### The title stays after a navigation

A layout renders once, so the title of the page before stays. `mount/1` can't return effects: when
`?connected`, `?send(title)` to yourself, and return `arizona_js:set_title/1` from
`handle_info/2`.

### A patch doesn't run `mount/1`

`az_patch` keeps the page and its state. The new path values and query reach
`handle_update(Given, Bindings, Effects)`, which returns `{Bindings, Resets, Effects}`. Set again
there what `mount/1` made of them, or the page shows the old record under the new address.

### A message reaches the page, not its components

Every view of a page is in one process. A broadcast or any plain message goes to the page's own
`handle_info/2`, never to a `?stateful` component's. Hand it on as a prop.

### Template code runs zero, one or many times

Make ids, times and random values in `mount/1` or `handle_event/3` and keep them in the bindings.
Don't send messages, write to a database or read the clock in `render/1`.

### A list without keys can't follow its rows

`?each` over a plain list compares by position. Rows that are added, removed or moved, or that
hold a `?stateful` component, belong in an `arizona_stream`, with a two-argument callback and
`az_key` on the row's element. Use keys of one type: `1` and `~"1"` are the same row in the page.

## Compile errors and what they ask for

| Error | Do this |
| --- | --- |
| `each_body_not_element` | Return an element from the `?each` callback: `{li, [], [Value]}` |
| `each_stream_body_not_element` | The same, with the key: `{li, [{az_key, Key}], [Value]}` |
| `each_stream_body_control_flow` | Put the `case` inside the row's element |
| `element_in_comprehension` | Use `?each` where a list comprehension builds elements |
| `computed_element_tag` | Tags are literal. Choose between whole elements with a `case` |
| `helper_multi_clause` | Give the element helper one clause with a `case` in the element |
| `effect_in_content` | A command goes into an `az_<event>` attribute or a handler's effects |
| `template_impure_expr` | Move the send, clock or random value out of the template |
| `dynamic_in_raw_text` | In a `script`: `?raw(json:encode(Data))`. In a `style`: `?raw(Value)` with a value you chose yourself, JSON's quotes break CSS |

`latin1_binary_literal` is a warning: write `~"café"`, not `<<"café">>`.

## Which one to use

| You need | Use |
| --- | --- |
| State on the server, changed by the user | `arizona_js:push_event/1,2` and `handle_event/3` |
| Open or close something in the browser only | `?local` and `arizona_js:set/2`, or `arizona_js:toggle/1` |
| Another page | `{a, [{href, ~"/about"}, az_navigate], [~"About"]}`, or `arizona_js:navigate/1` as an effect. The address goes in `href`, never in `az_navigate` |
| The same page with other parameters, state kept | the same link with `az_patch`, or `arizona_js:patch/1`, and `handle_update/3` |
| A cookie or the session changed (login, logout) | a `post` route and `arizona_js:fetch/2`: a WebSocket can't set cookies |
| Other views or users told | `?subscribe(Topic)`, `arizona_pubsub:broadcast/2` and `handle_info/2`, in the page's own module |
| A part with its own state and events | `?stateful(Module, #{id => ...})` |
| A part with markup only | a local function returning an element, or `?stateless` |

## Safety

- Values in templates are escaped. `?raw` is not: never give it what a user typed. The one
  exception is `?raw(json:encode(Data))` inside a `script`.
- Escaping doesn't check a URL. Before a user's link goes into `href`, `src` or a redirect, look
  at `arizona_req:location_kind/1`: it answers `local`, `external` or `unsafe` (`javascript:`, and
  `mailto:` and `tel:` too).
- Every event can be forged: name, payload and view. Check in `handle_event/3` that this user may
  do this to this record. A hidden button protects nothing.
- Guard a page with `middlewares` on **its** route. They run for the page, the WebSocket and each
  navigation. A rule on the path in a proxy doesn't cover the WebSocket.
- Never change state in a `get` route. The built-in Origin check can't protect it.

## Checking your work

Callbacks are plain functions, so test them without a browser:

```erlang
-module(todo_page_tests).
-include_lib("stdlib/include/assert.hrl").
-export([adds_a_todo_test/0]).

adds_a_todo_test() ->
    {Bindings, _} = todo_page:mount(#{}),
    {#{todos := Todos}, _, []} = todo_page:handle_event(~"add", #{~"text" => ~"Milk"}, Bindings),
    ?assertMatch([#{text := ~"Milk"}], arizona_stream:to_list(Todos)).
```

`rebar3 eunit` runs only functions whose name ends in `_test`, and says nothing about the others.
`arizona_test:request/1` builds a request for testing middlewares and controllers.

For the running app, mount the development MCP server (**never in production**, it runs any code):

```erlang
{mcp, ~"/mcp", arizona_dev_mcp, #{
    sessions => true, max_sessions => 32, allow_remote_access => false
}}.
```

| Question | Tool |
| --- | --- |
| Is my change running? | `reload`: it compiles, loads and names a compile error. `reloader_status` doesn't see an edit that isn't compiled |
| What does the open page hold? | `view_state` |
| Does the component render? | `render_component` |
| Why did it crash? | `get_logs` |
| How is this function used? | `get_docs` |

`view_state` shows the new value and the page an old one? Then the slot doesn't read it: see "A
slot updates only when it reads the binding itself".

The server can't see layout, colours, the browser's console or what a user typed and didn't send.
Use a browser tool beside it.
