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

Two more files. Without `config`, `apps` or the two names in `applications` below, the shell
starts and nothing listens, without an error. In `rebar.config` (`todo` is your application's
name):

```erlang
{deps, [arizona, arizona_roadrunner]}.
{shell, [
    {config, "config/sys.config"},
    {apps, [todo]},
    {app_reload_blacklist, [roadrunner, arizona_roadrunner, arizona]}
]}.
```

The last line keeps rebar3 from loading these again at each compile, which kills the processes that
run them: the listener, and the development tools below in the middle of an answer.

And in your `.app.src`, `arizona_roadrunner` and `arizona`, in this order, in `applications`. Then
`rebar3 shell` serves the page at <http://localhost:4040>.

Your own files, a stylesheet for instance, go into `priv/static` of your application. They need
the route `{asset, ~"/static", {priv_dir, todo, "static"}}`, and in the layout's `head`:
`{link, [{rel, ~"stylesheet"}, {href, ~"/static/app.css"}]}`.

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
the parts around it update. Inside an `?each` row the row's own item needs no `?get`: a changed
item updates its row.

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
- A slot that reads a binding which may be missing needs a default, `?get(note, ~"")`. Without one
  the page crashes, also when a handler removes the key.
- Read inside a value with `maps:get/2`: `User = ?get(user)`, then `maps:get(name, User)`.
- Give a component its values as props: `?stateless(fun card/1, #{user => ?get(user)})`.

### `mount/1` runs more than once, and gets keys that are not yours

- It runs for the HTTP answer and again for the WebSocket. Subscribe or start a timer only when
  `?connected` is true. For what must not happen again on a reconnect, ask
  `?connected andalso not ?reconnected`. It can also be skipped, when the first connection fails,
  so don't use it for what must happen.
- It runs again after every reconnect: a lost network, a deploy, a crash in a callback. The
  bindings start anew. What has to last, the todos above too, belongs in a database or a process
  of your own, started by your application's supervisor, and `mount/1` reads it from there.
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

`az_patch` keeps the page and its state. What the route's `middlewares` put into the bindings,
such as the path values and the query from `todo_steps`, reaches
`handle_update(Given, Bindings, Effects)`, which returns `{Bindings, Resets, Effects}`. Set again
there what `mount/1` made of them, or the page shows the old record under the new address.

### A message reaches the page, not its components

Every view of a page is in one process. A broadcast or any plain message goes to the page's own
`handle_info/2`, never to a `?stateful` component's. Hand it on as a prop.

### `render/1` holds the `?html` itself

Write `?html(...)` in `render/1`. With `render(Bindings) -> page(Bindings).` the root isn't marked
as a view, and a component's events then go to the page around it. Helpers go inside the root
element.

### Template code runs zero, one or many times

Make ids, times and random values in `mount/1` or `handle_event/3` and keep them in the bindings.
Don't send messages, write to a database or read the clock in `render/1`.

### A list without keys can't follow its rows

`?each` over a plain list compares by position. Rows that are added, removed or moved, or that
hold a `?stateful` component, belong in an `arizona_stream`, with a two-argument callback and
`az_key` on the row's element. Use keys of one type: `1` and `~"1"` are the same row in the page.

## Building the common things

### A component

A `?stateful` component has bindings and events of its own. A stateless one is a function from
props to an element.

```erlang
-module(star_rating).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).

mount(#{id := Id, stars := Stars}) ->
    {#{id => Id, stars => Stars}, #{}}.

render(Bindings) ->
    ?html(
        {'div', [{id, ?get(id)}], [
            {button, [{az_click, arizona_js:push_event(~"more")}], [~"More"]},
            {span, [], [?get(stars), ~" stars"]}
        ]}
    ).

handle_event(~"more", _Payload, #{stars := Stars} = Bindings) ->
    ?send(~"book", {rated, Stars + 1}),
    {Bindings#{stars => Stars + 1}, #{}, []}.
```

```erlang
-module(book_page).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1, handle_info/2, badge/1]).

mount(_Bindings) ->
    {#{id => ~"book", rating => 3}, #{}}.

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            ?stateless(fun badge/1, #{rating => ?get(rating)}),
            ?stateful(star_rating, #{id => ~"stars", stars => 3})
        ]}
    ).

badge(Bindings) ->
    ?html({p, [], [~"Rated ", ?get(rating)]}).

handle_info({rated, Rating}, Bindings) ->
    {Bindings#{rating => Rating}, #{}, []}.
```

- Each component on a page needs an `id` of its own.
- `?send(ViewId, Message)` reaches the `handle_info/2` of the view with that id.
- When the page gives a component new props, they are merged into its bindings. All of them, also
  those that didn't change: a start value such as `stars => 3` then overwrites what the component
  counted since. A component that has both exports `handle_update(Props, Bindings, Effects)`,
  takes what it wants, and returns `{Bindings, Resets, Effects}`. Without it, a prop that the page
  stops giving keeps its last value.

### A form that checks its fields

```erlang
-module(signup_page).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).

mount(_Bindings) ->
    {#{id => ~"signup", email => ~"", error => ~"", done => false}, #{}}.

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {form,
                [
                    {id, ~"signup-form"},
                    {az_change, arizona_js:push_event(~"check")},
                    {az_submit, arizona_js:push_event(~"save", #{}, #{on_repeat => drop})}
                ],
                [
                    {input, [{name, ~"email"}, {value, ?get(email)}]},
                    {p, [{role, ~"alert"}], [?get(error)]},
                    {button, [], [~"Sign up"]}
                ]},
            case ?get(done) of
                true -> {p, [], [~"Welcome!"]};
                false -> ~""
            end
        ]}
    ).

handle_event(~"check", #{~"email" := Email}, Bindings) ->
    {Bindings#{email => Email, error => problem(Email)}, #{}, []};
handle_event(~"save", #{~"email" := Email}, Bindings) ->
    case problem(Email) of
        ~"" -> {Bindings#{email => Email, error => ~"", done => true}, #{}, []};
        Problem -> {Bindings#{email => Email, error => Problem}, #{}, []}
    end.

problem(Email) ->
    case binary:match(Email, ~"@") of
        nomatch -> ~"An address has an @";
        _ -> ~""
    end.
```

Check again in the submit: a client can send it without a change before. `on_repeat => drop` sends
no second one while the first waits for its answer. A click after the answer sends again, so the
server must bear a repeat.

### Every kind of field

```erlang
-module(settings_page).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).

mount(_Bindings) ->
    {#{id => ~"settings", plan => ~"free", news => false, days => [~"mon"], about => ~""}, #{}}.

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {form, [{id, ~"settings-form"}, {az_submit, arizona_js:push_event(~"save")}], [
                {select, [{name, ~"plan"}, {value, ?get(plan)}], [
                    {option, [{value, ~"free"}], [~"Free"]},
                    {option, [{value, ~"paid"}], [~"Paid"]}
                ]},
                {input, [{type, ~"checkbox"}, {name, ~"news"}, {checked, ?get(news)}]},
                day(~"mon", ?get(days)),
                day(~"tue", ?get(days)),
                {textarea, [{name, ~"about"}], [?get(about)]},
                {button, [], [~"Save"]}
            ]}
        ]}
    ).

day(Day, Days) ->
    {input, [
        {type, ~"checkbox"}, {name, ~"days[]"}, {value, Day}, {checked, lists:member(Day, Days)}
    ]}.

handle_event(~"save", #{~"plan" := Plan, ~"days[]" := Days, ~"about" := About} = Sent, Bindings) ->
    {
        Bindings#{
            plan => Plan, news => is_map_key(~"news", Sent), days => Days, about => About
        },
        #{},
        []
    }.
```

- A `select` takes the `value` of the option to show.
- A single checkbox that is off isn't in the form's event. One that is on sends its `value`, `on`
  without one.
- A name ending in `[]` is a list in the event, an empty one too. So are several checkboxes with
  one name, and a `select` with `multiple`.
- An `az_change` on a single field sends `value`, and `checked` for a checkbox or a radio button.
  On the form it sends the form's fields, as the submit does. Only the submit adds the `name` and
  `value` of the button that sent it, also when it was sent with Enter.
- File uploads aren't part of Arizona yet.

### Several users on one page

```erlang
-module(room_page).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, unmount/1, render/1, handle_event/3, handle_info/2]).

mount(_Bindings) ->
    ?connected andalso ?subscribe(room),
    {#{id => ~"room", said => ~"Nothing yet"}, #{}}.

unmount(_Bindings) ->
    ?unsubscribe(room).

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {p, [], [?get(said)]},
            {form, [{az_submit, arizona_js:push_event(~"say")}, az_form_reset], [
                {input, [{name, ~"text"}]}
            ]}
        ]}
    ).

handle_event(~"say", #{~"text" := Text}, Bindings) ->
    ok = arizona_pubsub:broadcast(room, {said, Text}),
    {Bindings, #{}, []}.

handle_info({said, Text}, Bindings) ->
    {Bindings#{said => Text}, #{}, []}.
```

- `broadcast/2` reaches the sender too, so the page changes in one place. `broadcast_from/3`
  leaves the sender out.
- `?subscribe` answers `{error, already_joined}` for a process that is in already, so don't match
  it against `ok`.
- Unsubscribe in `unmount/1`. A navigation keeps the process, so the next page would go on getting
  the messages, and crash in a `handle_info/2` that doesn't know them.

### One page for many records

```erlang
-module(user_page).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1, handle_update/3]).

mount(Given) ->
    {#{id => ~"user", user => maps:get(~"id", Given, ~"1")}, #{}}.

handle_update(Given, Bindings, Effects) ->
    {Bindings#{user => maps:get(~"id", Given, ~"1")}, #{}, Effects}.

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {h1, [], [~"User ", ?get(user)]},
            {a, [{href, ~"/users/2"}, az_patch], [~"User 2"]}
        ]}
    ).
```

Its route is `/users/:id`, with a step that hands over the path's values, such as `todo_steps`
above.

### State the browser keeps

A menu, a tab or a dialog needs no server. `?local` names a value that the browser owns:

```erlang
-module(menu_page).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1]).

mount(_Bindings) ->
    {#{id => ~"menu"}, #{}}.

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {button, [{az_click, arizona_js:set(~"open", true)}], [~"Help"]},
            {dialog, [{open, ?local(~"open", false)}], [
                {p, [], [~"Ask us anything."]},
                {button, [{az_click, arizona_js:set(~"open", false)}], [~"Close"]}
            ]}
        ]}
    ).
```

The server doesn't see the value, and an ordinary update leaves it alone. It starts again from its
first value after a reconnect, or when the part around it is rendered anew. A handler can set it
with `arizona_js:set/3`. When the server needs to know it, it is a binding.

### A JavaScript library in a page

The server renders the element once, `az-nodiff` leaves it to the browser, and `az_hook` names the
code that takes it over. `az-nodiff` goes on the root element of a template, here a stateless one:

```erlang
-module(chart_page).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1, plot/1, handle_event/3]).

mount(_Bindings) ->
    {#{id => ~"chart", points => [1, 2, 3], picked => 0}, #{}}.

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            ?stateless(fun plot/1, #{}),
            {p, [], [~"Picked: ", ?get(picked)]}
        ]}
    ).

plot(_Bindings) ->
    ?html({'div', ['az-nodiff', {id, ~"plot"}, {az_hook, ~"Chart"}], [~"Loading"]}).

handle_event(~"ready", _Payload, #{points := Points} = Bindings) ->
    {Bindings, #{}, [arizona_js:dispatch_event(~"chart:points", #{~"points" => Points})]};
handle_event(~"picked", #{~"point" := Point}, Bindings) ->
    {Bindings#{picked => Point}, #{}, []}.
```

In the layout's script, before `connect`:

```js
import { connect, hooks } from '/assets/arizona.min.js';

hooks.Chart = {
    mounted() {
        this.draw = (event) => {
            this.el.textContent = event.detail.points.join(' ');
        };
        document.addEventListener('chart:points', this.draw);
        this.el.addEventListener('click', () => this.pushEvent('picked', { point: 2 }));
        this.pushEvent('ready', {});
    },
    destroyed() {
        document.removeEventListener('chart:points', this.draw);
    },
};
connect('/ws');
```

Data goes to the library with `arizona_js:dispatch_event/2`, a DOM event on `document`, and comes
back with `this.pushEvent`.

### Login, session and logout

The session is an encrypted cookie. A live page reads it. Only an HTTP answer can write it, so
login and logout are `post` routes, and `arizona_js:fetch/2` calls them without a page load.

```erlang
-module(my_auth).
-export([require_user/2, login/2, logout/2]).

%% The step that guards a page. `fetch_session` runs before it.
require_user(Req, #{session := #{~"user_id" := UserId}} = Bindings) ->
    {cont, Req, Bindings#{user_id => UserId}};
require_user(Req, _Bindings) ->
    {halt, arizona_req:redirect(Req, ~"/login")}.

login(Req0, _Context) ->
    {ok, Body, Req} = arizona_req:body(Req0),
    Fields = uri_string:dissect_query(Body),
    Name = proplists:get_value(~"name", Fields),
    Password = proplists:get_value(~"password", Fields),
    %% `my_users` is yours.
    case my_users:check(Name, Password) of
        {ok, UserId} ->
            Fresh = arizona_req:clear_session(Req),
            {go(~"/account"), arizona_req:put_session(Fresh, user_id, UserId)};
        error ->
            {arizona_controller:reply_effects(422, [arizona_js:push_event(~"refused")]), Req}
    end.

logout(Req, _Context) ->
    {go(~"/login"), arizona_req:clear_session(Req)}.

go(Url) ->
    arizona_controller:reply_effects([arizona_js:navigate(Url, #{full => true})]).
```

```erlang
-module(login_page).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).

mount(_Bindings) ->
    {#{id => ~"login", error => ~""}, #{}}.

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {form, [{az_submit, arizona_js:fetch(~"/login", #{on_repeat => drop})}], [
                {input, [{name, ~"name"}]},
                {input, [{name, ~"password"}, {type, ~"password"}]},
                {p, [{role, ~"alert"}], [?get(error)]},
                {button, [], [~"Log in"]}
            ]}
        ]}
    ).

handle_event(~"refused", _Payload, Bindings) ->
    {Bindings#{error => ~"Wrong name or password"}, #{}, []}.
```

The guarded page finds in its bindings what the step put there:

```erlang
-module(account_page).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1]).

mount(#{user_id := UserId}) ->
    {#{id => ~"account", user_id => UserId}, #{}}.

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {p, [], [~"User ", ?get(user_id)]},
            {button, [{az_click, arizona_js:fetch(~"/logout", #{})}], [~"Log out"]}
        ]}
    ).
```

Their routes:

```erlang
[
    {live, ~"/login", login_page, #{layouts => [{todo_layout, render}]}},
    {post, ~"/login", my_auth, #{action => login}},
    {post, ~"/logout", my_auth, #{action => logout}},
    {live, ~"/account", account_page, #{
        layouts => [{todo_layout, render}],
        middlewares => [{arizona_middleware, fetch_session}, {my_auth, require_user}]
    }}
].
```

- **`full => true`** loads the page for real. An open WebSocket doesn't see the new cookie, so a
  navigation without it is sent back to the login.
- **Return the request** that holds the session. A write kept in a variable is lost.
- **Clear before you write**: a login starts with an empty session.
- **The session needs `secret_key`**, in development too:
  `{secret_key, ~"any text of at least 32 characters"}` next to `server`. Without it a login with
  the right password answers `500`, and the page shows nothing.
- **A page that is already open stays open** after a logout in another tab. Ending it takes
  `arizona_live:disconnect/2`, see [Ending live
  pages](https://hexdocs.pm/arizona/architecture.html#ending-live-pages).

### Production settings

```erlang
[
    {arizona, [
        {secret_key, {env, "SECRET_KEY"}},
        {session_secure, true},
        {flash_secure, true},
        {server, #{
            adapter => arizona_roadrunner_server,
            transport_opts => [{port, {env, "PORT", 8080}}],
            routes => []
        }}
    ]}
].
```

`{env, "NAME"}` reads an environment variable, and `{env, "NAME", Default}` falls back. Inside
`server` a missing one stops the start. **`secret_key` is read only when it is first needed**:
without its variable the server starts, and every login that succeeds answers `500`. So log in
with a real account after a deploy. Make a key with `openssl rand -base64 32`.

The two `secure` settings keep the cookies of the session and of a flash, a message for the next
page, to HTTPS. On plain HTTP a login then has no effect. On `localhost` a browser may keep the
cookie all the same, so a test there doesn't show it.

Leave out `arizona_dev_mcp`, `reload` routes and
`error_template => {arizona_error_template, render}`, which shows every visitor the crash. Without
a template a crash answers `Internal Server Error` and an ID that is also in the log.

### Reload on save

In `rebar.config`:

```erlang
{profiles, [
    {dev, [
        {deps, [arizona_watcher_fs]},
        {shell, [{config, "config/dev.config"}]}
    ]}
]}.
```

`config/dev.config` is a copy of `config/sys.config`, which stays as it is, with three additions:
the route `{reload, ~"/dev/reload", #{}}`; in the `server` map
`error_template => {arizona_error_template, render}`, which shows a compile error, or a crash
while a page loads, in the browser and loads the page again once it is mended (a crash in an event
is only in the log); and this next to `server`:

```erlang
{reloader, #{
    enabled => true,
    watcher => arizona_watcher_fs,
    rules => [
        #{
            directory => "src",
            patterns => [".*\\.erl$"],
            callback => fun arizona_reloader:reload_erl/1
        }
    ]
}}.
```

The browser listens with a script that is there only while the reloader is on or the development
MCP server is mounted (see "Checking your work"). Give both the `reload` route, or the browser
logs that `/dev/reload` wasn't found. Put `?stateless(dev_script, render, #{})` at the end of the
layout's `body`:

```erlang
-module(dev_script).
-include_lib("arizona/include/arizona_stateless.hrl").
-export([render/1]).

render(_Bindings) ->
    ?html([
        case arizona_reloader:enabled() of
            true ->
                {script, [{type, ~"module"}], [
                    ~"""
                    import { connect } from '/assets/arizona-reloader.min.js';
                    connect('/dev/reload');
                    """
                ]};
            false ->
                ~""
        end
    ]).
```

Start it with `rebar3 as dev shell`. On Linux the watcher needs `inotifywait`, from the package
`inotify-tools`.

## Compile errors and what they ask for

| Error | Do this |
| --- | --- |
| `each_body_not_element` | Return an element from the `?each` callback: `{li, [], [Value]}` |
| `each_stream_body_not_element` | The same, with the key: `{li, [{az_key, Key}], [Value]}` |
| `each_stream_body_control_flow` | Put the `case` inside the row's element |
| `element_in_comprehension` | Use `?each` where a list comprehension builds elements |
| `computed_element_tag` | Tags are literal. Choose between whole elements with a `case` |
| `helper_multi_clause` | Give the element helper one clause with a `case` in the element |
| `nested_nodiff` | Give the `az-nodiff` element a template of its own, as in the chart above |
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
| A cookie or the session changed (login, logout) | a `post` route and `arizona_js:fetch/2`: an open WebSocket can't set cookies |
| Other views or users told | `?subscribe(Topic)`, `arizona_pubsub:broadcast/2` and `handle_info/2`, in the page's own module |
| A part with its own state and events | `?stateful(Module, #{id => ...})` |
| A part with markup only | a local function returning an element, or `?stateless` |

## Safety

- Values in templates are escaped. `?raw` is not: never give it what a user typed. The one
  exception is `?raw(json:encode(Data))` inside a `script`.
- Escaping doesn't check a URL. Before a user's link goes into `href`, `src` or a redirect, look
  at `arizona_req:location_kind/1`: it answers `local`, `external` or `unsafe` (`javascript:`, and
  `mailto:` and `tel:` too). Refuse `unsafe`. For a redirect take only `local`.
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

`rebar3 eunit` runs only exported functions whose name ends in `_test`, or in `_test_` for a
generator, and says nothing about the others. `arizona_test:request/1` builds a request for
testing middlewares and controllers.

For the running app, mount the development MCP server (**never in production**, it runs any code):

```erlang
{mcp, ~"/mcp", arizona_dev_mcp, #{
    sessions => true, max_sessions => 32, allow_remote_access => false
}}.
```

Connect to it at that path on the app's port. A `.mcp.json` in the project's root
[does it for everybody who works there](https://hexdocs.pm/arizona/mcp.html#connecting-an-agent).

| Question | Tool |
| --- | --- |
| Is my change running? | `reload`: it compiles and loads, and answers a compile error in the project's Erlang files with file and line. For any other it says to read the console running the server. `reloader_status` doesn't see an edit that isn't compiled |
| What does the open page hold? | `view_state` |
| Why didn't the page change? | `trace_view`: call it, raise the event, call it again. It lists what changed and which slot reads it |
| Does the handler do its work? | `send_event`: it raises an event in the open page, which changes as after a click. Give the payload yourself: no form field is added |
| Does the component render? | `render_component` |
| Do all pages still work? | `check_pages`: it asks each and names those that crash, those a middleware step stops, and slots that a change doesn't reach |
| Why does this page redirect or crash? | `render_route`: it names each middleware step and the one that stopped the page. Give it a session to ask as a signed-in user |
| Which slot reads what? | `explain_template`: each slot with its line, marking one that uses a binding it doesn't read, so that a change stays unseen |
| Why did it crash? | `get_logs`: the last 50 entries, more with a higher tail argument. It keeps the last 1024 since the listener came up |
| How is this function used? | `get_docs` |

`view_state` shows the new value and the page an old one? Then the slot may not read it: see "A
slot updates only when it reads the binding itself". Or it is the layout, which renders once, an
`az-nodiff` element, or a field the user is typing in.

The server can't see layout, colours, the browser's console or what a user typed and didn't send.
Use a browser tool beside it.

## More

| About | Read |
| --- | --- |
| Everything in detail | <https://hexdocs.pm/arizona/architecture.html> |
| Pages written to files, without a server | the module docs of `arizona_static` |
| Android and iOS apps from the same server, with `?json` views | <https://hexdocs.pm/arizona/json.html> |
| A desktop window around the page | <https://hexdocs.pm/arizona/os.html> |
| MCP servers, also one of your own | <https://hexdocs.pm/arizona/mcp.html> |
