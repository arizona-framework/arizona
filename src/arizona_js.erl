-module(arizona_js).
-moduledoc """
Builders for **web** (browser/JavaScript) client effects.

Each function returns an `t:arizona_effect:cmd/0` tuple
`{arizona_effect, [OpCode | Args]}` -- the shared wire format every client
command module produces (op codes in `include/arizona_effect.hrl`), encoded by
`arizona_effect:encode/1`. Use them inside web event attributes like `az-click`
or as effects from `handle_event/3`.

Most of these are browser/DOM-only (`toggle`, the class ops, `set_attr`,
`dispatch_event`, ...): they address the DOM by CSS selector or touch
document/window state. `push_event` and `navigate` have portable counterparts
in the per-platform modules (e.g. `arizona_android`) for `?json` views.

## Example

```erlang
{'button', [{az_click, [
    arizona_js:push_event(~"inc"),
    arizona_js:toggle(~"#modal")
]}], [~"Both"]}
```

## Two lifetimes -- attribute vs handler effect

The same builder means different things depending on where it is placed:

- In an **event attribute** (`az_click`, `az_submit`, ...) it is markup. It
  renders at SSR and sits in the DOM, so a purely client-side command
  (`toggle`, the class ops, `set/2,3`) runs on its trigger with no round trip
  at all. `push_event` and `fetch` are the ones that do reach the server.
- Returned from a **handler callback** it is a command sent over the
  WebSocket, so it cannot exist at SSR -- an SSR render is an HTTP response
  with no client attached yet. Which callbacks can return effects, and why
  `mount/1` cannot, is covered by "Resets and effects" in `arizona_stateful`.

## Appearance is rendered, not commanded

A class or attribute derived from state belongs in the template, where the
diff engine owns it:

```erlang
{'div', [{id, ?get(id)}, {class, [~"app ", ?get(tint)]}], [...]}
```

Driving that same class from a handler with `add_class/2` paints the wrong
value on a cold load and only corrects itself once connected -- never, if no
event ever fires. Effects are for imperative one-shots the DOM cannot derive
from state: focus a field, set the title, start a transition, copy to the
clipboard. It is the same reasoning behind there being deliberately no
`set_text`/`set_html` -- writing content from an effect would fight the diff
engine, which is authoritative for what a view shows.

## Selectors

A `Selector` is any CSS selector, and most commands act on every element it matches. So
one built from user data can match more than intended: with
`hide(<<"#item-", Id/binary>>)`, an `Id` of `x, .notice` hides every notice too. Build
selectors from ids the app generates, or refuse one holding anything but letters, digits,
`_` and `-`.
""".
-behaviour(arizona_command_builder).

-include("arizona_effect.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([target/0]).
-export([push_event/1]).
-export([push_event/2]).
-export([push_event/3]).
-export([toggle/1]).
-export([show/1]).
-export([hide/1]).
-export([add_class/2]).
-export([remove_class/2]).
-export([toggle_class/2]).
-export([set_attr/3]).
-export([remove_attr/2]).
-export([toggle_attr/2]).
-export([toggle_attr/4]).
-export([dispatch_event/2]).
-export([navigate/1]).
-export([navigate/2]).
-export([patch/1]).
-export([patch/2]).
-export([fetch/2]).
-export([focus/1]).
-export([blur/1]).
-export([reset_form/1]).
-export([select/1]).
-export([copy_to_clipboard/1]).
-export([show_modal/1]).
-export([close_modal/1]).
-export([scroll_to/1]).
-export([scroll_to/2]).
-export([set_title/1]).
-export([reload/0]).
-export([on_key/2]).
-export([set/2]).
-export([set/3]).
-export([set_all/2]).
-export([request_pip/1]).
-export([request_pip/2]).
-export([exit_pip/1]).
-export([transition/1]).
-export([transition/2]).
-export([format_error/2]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

-ignore_xref([
    format_error/2,
    push_event/1,
    push_event/2,
    push_event/3,
    toggle/1,
    show/1,
    hide/1,
    add_class/2,
    remove_class/2,
    toggle_class/2,
    set_attr/3,
    remove_attr/2,
    toggle_attr/2,
    toggle_attr/4,
    dispatch_event/2,
    navigate/1,
    navigate/2,
    patch/1,
    patch/2,
    fetch/2,
    focus/1,
    blur/1,
    reset_form/1,
    select/1,
    copy_to_clipboard/1,
    show_modal/1,
    close_modal/1,
    scroll_to/1,
    scroll_to/2,
    set_title/1,
    reload/0,
    on_key/2,
    set/2,
    set/3,
    set_all/2,
    request_pip/1,
    request_pip/2,
    exit_pip/1,
    transition/1,
    transition/2
]).

%% --------------------------------------------------------------------
%% Ignore elvis warnings
%% --------------------------------------------------------------------

%% A flat builder facade, one thin function per effect command, so it legitimately
%% exceeds the god-module function count.
-elvis([{elvis_style, no_god_modules, disable}]).

-ifdef(TEST).
%% Inline EUnit tests intentionally repeat command tuples to verify
%% structural equality at different nesting levels.
-elvis([{elvis_style, dont_repeat_yourself, disable}]).
-endif.

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Pushes a named event to the server. The payload is auto-collected from the
**triggering element** itself, not its siblings: a form trigger contributes its
fields (a form submit passes the form), an input/select/textarea trigger its
`value`; any other trigger (e.g. a plain button inside a form) sends an empty
payload. Use `push_event/2` to attach data explicitly.
""".
-spec push_event(Event) -> arizona_effect:cmd() when
    Event :: binary().
push_event(Event) -> arizona_effect:push_event(Event).

-doc """
Pushes a named event with an explicit payload, merged on top of any
auto-collected form data.
""".
-spec push_event(Event, Payload) -> arizona_effect:cmd() when
    Event :: binary(),
    Payload :: map().
push_event(Event, Payload) -> arizona_effect:push_event(Event, Payload).

-doc """
Pushes a named event with an explicit payload (as `push_event/2`) and options:

- `on_repeat` -- what a repeat does while this event's previous send awaits its
  reply. A repeat is the same event name to the same view from the same **holder**:
  the trigger element (for `az_submit` the form), or the whole page for a handler
  effect. `allow` (default) sends it, so a double click runs the handler twice.
  `drop` does not send it and dispatches a bubbling `arizona:event-dropped`
  `CustomEvent` (`detail` `event`, `reason => in_flight`) on the holder, or on
  `document` when the holder is the document root (`<html>`) or detached; only the
  event is dropped, the commands beside it run. A repeat is judged when the event
  is sent, after `az-debounce`/`az-throttle`: a raise a debounce replaced was never
  sent and is no repeat. The guard ends when the reply lands, before the reply's
  effects run (so one may push the event again), or when the socket closes. While a
  `drop` event awaits its reply its holder carries `az-busy`, as it does for a
  `fetch` in flight (never `<html>` or a detached element); an `allow` event marks
  nothing. Use `drop` for submit-like actions a duplicate would repeat (save,
  delete, place an order), never for state sync or search, where the newer event is
  the one that matters. It is a UI guard, not exactly-once delivery: another tab, a
  reconnect or a crafted frame still sends a repeat, so the handler must stay
  idempotent where a duplicate would hurt.

A handler effect built here runs on any client, but only the web client reads
`on_repeat`: in a `?json` view (whose clients track no replies) it is ignored,
which is why `arizona_android` has no `push_event/3`.
""".
-spec push_event(Event, Payload, Opts) -> arizona_effect:cmd() when
    Event :: binary(),
    Payload :: map(),
    Opts :: #{on_repeat => allow | drop}.
push_event(Event, Payload, Opts) -> arizona_effect:push_event(Event, Payload, Opts).

-doc "Toggles the visibility of all elements matching the CSS selector.".
-spec toggle(Selector) -> arizona_effect:cmd() when
    Selector :: binary().
toggle(Sel) -> {arizona_effect, [?EFFECT_TOGGLE, Sel]}.

-doc "Shows all elements matching the CSS selector.".
-spec show(Selector) -> arizona_effect:cmd() when
    Selector :: binary().
show(Sel) -> {arizona_effect, [?EFFECT_SHOW, Sel]}.

-doc "Hides all elements matching the CSS selector.".
-spec hide(Selector) -> arizona_effect:cmd() when
    Selector :: binary().
hide(Sel) -> {arizona_effect, [?EFFECT_HIDE, Sel]}.

-doc "Adds a CSS class to all elements matching the selector.".
-spec add_class(Selector, Class) -> arizona_effect:cmd() when
    Selector :: binary(),
    Class :: binary().
add_class(Sel, Cls) -> {arizona_effect, [?EFFECT_ADD_CLASS, Sel, Cls]}.

-doc "Removes a CSS class from all elements matching the selector.".
-spec remove_class(Selector, Class) -> arizona_effect:cmd() when
    Selector :: binary(),
    Class :: binary().
remove_class(Sel, Cls) -> {arizona_effect, [?EFFECT_REMOVE_CLASS, Sel, Cls]}.

-doc "Toggles a CSS class on all elements matching the selector.".
-spec toggle_class(Selector, Class) -> arizona_effect:cmd() when
    Selector :: binary(),
    Class :: binary().
toggle_class(Sel, Cls) -> {arizona_effect, [?EFFECT_TOGGLE_CLASS, Sel, Cls]}.

-doc """
Sets an attribute on all elements matching the selector.

Under an `az-*` name the value may be a command (or a command list, flattened
like any other): it is written as the array an event attribute holds, and that is
what proves the name to the client, so `set_attr(~"#x", ~"az-select",
arizona_js:push_event(~"pick"))` makes `select` run there. A list holding no
command (`[]`) clears the handler: it is written as `[]`, which runs nothing and
proves nothing; under any other name it is no value. A binary under an `az-*`
name is data, as in a template, and proves nothing: on a page that does not
otherwise use the name, `set_attr(~"#x", ~"az-select", ~"[1,2,3]")` runs nothing.
""".
-spec set_attr(Selector, Attr, Value) -> arizona_effect:cmd() when
    Selector :: binary(),
    Attr :: binary(),
    Value :: binary() | arizona_effect:cmd() | arizona_effect:cmds().
set_attr(Sel, Attr, Val) when not is_binary(Sel); not is_binary(Attr) ->
    erlang:error(target_error(set_attr, Sel, Attr), [Sel, Attr, Val], [
        {error_info, #{module => ?MODULE}}
    ]);
set_attr(Sel, Attr, Val) when is_binary(Val) ->
    {arizona_effect, [?EFFECT_SET_ATTR, Sel, Attr, Val]};
set_attr(Sel, Attr, Val) ->
    case {value_kind(Val, Attr), Attr} of
        {command, <<"az-", _/binary>>} ->
            {arizona_effect, [?EFFECT_SET_ATTR, Sel, Attr, arizona_effect:nest(deferred, Val)]};
        {command, _} ->
            erlang:error(
                {command_needs_az_attr, set_attr, Attr},
                [Sel, Attr, Val],
                [{error_info, #{module => ?MODULE}}]
            );
        {other, _} ->
            erlang:error(
                {not_a_value, set_attr, Attr, Val},
                [Sel, Attr, Val],
                [{error_info, #{module => ?MODULE}}]
            )
    end.

-doc "Removes an attribute from all elements matching the selector.".
-spec remove_attr(Selector, Attr) -> arizona_effect:cmd() when
    Selector :: binary(),
    Attr :: binary().
remove_attr(Sel, Attr) when is_binary(Sel), is_binary(Attr) ->
    {arizona_effect, [?EFFECT_REMOVE_ATTR, Sel, Attr]};
remove_attr(Sel, Attr) ->
    erlang:error(target_error(remove_attr, Sel, Attr), [Sel, Attr], [
        {error_info, #{module => ?MODULE}}
    ]).

-doc """
Toggles the presence of a bare boolean attribute on all elements matching the
selector: removes it if present, otherwise sets it (e.g. `disabled`, `readonly`,
`hidden`, `open`). For toggling between two values, use `toggle_attr/4`.
""".
-spec toggle_attr(Selector, Attr) -> arizona_effect:cmd() when
    Selector :: binary(),
    Attr :: binary().
toggle_attr(Sel, Attr) when is_binary(Sel), is_binary(Attr) ->
    {arizona_effect, [?EFFECT_TOGGLE_ATTR, Sel, Attr]};
toggle_attr(Sel, Attr) ->
    erlang:error(target_error(toggle_attr, Sel, Attr), [Sel, Attr], [
        {error_info, #{module => ?MODULE}}
    ]).

-doc """
Toggles an attribute between two values on all elements matching the selector: sets
`ValueB` when the current value is `ValueA`, otherwise sets `ValueA` (so any
other current value resolves to `ValueA`). Useful for one-button toggles like a
password field's `type` between `password` and `text`.

Under an `az-*` name both values may be commands, as in `set_attr/3`, which
proves the name when the toggle writes one. `[]` is no command, so
`toggle_attr(Sel, ~"az-click", Cmd, [])` turns a handler on and off. Binaries
there are data and prove nothing, and so does the presence toggle of
`toggle_attr/2`. Commands match the current value by what they run, not by their
text: a command and a list of just it (`Cmd`, `[Cmd]`, `[Cmd, []]`) are the same
value.
""".
-spec toggle_attr(Selector, Attr, ValueA, ValueB) -> arizona_effect:cmd() when
    Selector :: binary(),
    Attr :: binary(),
    ValueA :: binary() | arizona_effect:cmd() | arizona_effect:cmds(),
    ValueB :: binary() | arizona_effect:cmd() | arizona_effect:cmds().
toggle_attr(Sel, Attr, A, B) when not is_binary(Sel); not is_binary(Attr) ->
    erlang:error(target_error(toggle_attr, Sel, Attr), [Sel, Attr, A, B], [
        {error_info, #{module => ?MODULE}}
    ]);
toggle_attr(Sel, Attr, A, B) when is_binary(A), is_binary(B) ->
    {arizona_effect, [?EFFECT_TOGGLE_ATTR, Sel, Attr, A, B]};
toggle_attr(Sel, Attr, A, B) ->
    Reason =
        case {value_kind(A, Attr), value_kind(B, Attr), Attr} of
            {command, command, <<"az-", _/binary>>} ->
                ok;
            {command, command, _} ->
                {command_needs_az_attr, toggle_attr, Attr};
            {other, _, _} ->
                {not_a_value, toggle_attr, Attr, A};
            {_, other, _} ->
                {not_a_value, toggle_attr, Attr, B};
            {_, _, _} ->
                {mixed_toggle_values, Attr}
        end,
    case Reason of
        ok ->
            {arizona_effect, [
                ?EFFECT_TOGGLE_ATTR,
                Sel,
                Attr,
                arizona_effect:nest(deferred, A),
                arizona_effect:nest(deferred, B)
            ]};
        _ ->
            erlang:error(Reason, [Sel, Attr, A, B], [{error_info, #{module => ?MODULE}}])
    end.

-doc "Dispatches a custom DOM event with a payload.".
-spec dispatch_event(Name, Payload) -> arizona_effect:cmd() when
    Name :: binary(),
    Payload :: map().
dispatch_event(Name, Payload) -> {arizona_effect, [?EFFECT_DISPATCH_EVENT, Name, Payload]}.

-doc """
Triggers a SPA navigation to `Path`. An `http`/`https` `Path` on another origin
is loaded as a page instead (see `navigate/2`), and that load starts once the
running commands have finished.
""".
-spec navigate(Path) -> arizona_effect:cmd() when
    Path :: binary().
navigate(Path) -> arizona_effect:navigate(Path).

-doc """
Triggers a SPA navigation to `Path` with options.

- `replace` -- use `replaceState` instead of `pushState`.
- `flash` -- a flash map (`#{binary() => term()}`) to show on the page navigated
  to, the live counterpart of `arizona_req:put_flash/3` before a redirect. The
  server strips it from the effect (the browser never sees it) and carries it
  in-process to the target's `flash` binding, so an in-view Post/Redirect/Get
  (`submit -> flash -> navigate`) shows its message just like an HTTP redirect flash.
  Only for an effect a **live handler returns**: the socket is the carrier. In an
  event attribute or a controller response (`arizona_controller:reply_effects/1,2`)
  it raises `flash_outside_live_effect` -- push an event whose handler returns the
  navigate, or set the flash from the controller with `arizona_req:put_flash/3` and
  navigate with `full => true`.
- `full` -- do a real full-page navigation (`location.assign`, or `location.replace`
  with `replace`) instead of a SPA navigation. For a target that is not a live route
  (a controller/asset path, a 404); the framework itself emits this to degrade a
  navigate/patch whose path does not resolve to a live view. A full load among a
  navigation's reply effects (the framework's or the app's own) that names the very
  page the navigation asked for, while the address bar still names it, reloads the
  history entry it pushed instead, keeping its state (lost when the path is not in the
  form its route declares, since the reload is redirected); any other load goes by URL, a
  `fetch/2` response's included (unbounded).
  An `http`/`https` `Path` on another origin is always loaded this way, since
  `pushState` refuses it.
  In a `fetch/2` response a relative `Path` resolves against the URL the response
  came from (after redirects), as an HTTP 3xx `Location` does; anywhere else, against
  the document base. Any other scheme (`javascript:`, `data:`) is never loaded: the
  client drops the effect with a warning, since loading it would run it in the page.
  The load starts once the running commands have finished, so the commands after it
  in the same list run first.
""".
-spec navigate(Path, Opts) -> arizona_effect:cmd() when
    Path :: binary(),
    Opts :: map().
navigate(Path, Opts) -> arizona_effect:navigate(Path, Opts).

-doc """
Triggers an in-place SPA navigation (`patch`) to `Path`: keeps the current
live view mounted and re-renders it via `handle_update/3` instead of
replacing it. The counterpart of `navigate/1`; use it between routes that
share a root view so live chrome survives the navigation.
""".
-spec patch(Path) -> arizona_effect:cmd() when
    Path :: binary().
patch(Path) -> arizona_effect:patch(Path).

-doc """
Triggers an in-place SPA navigation (`patch`) to `Path` with options. Accepts the
same `flash` opt as `navigate/2` (carried in-process to the patched route's `flash`
binding, stripped from the client effect) and its `replace` opt.

An `http`/`https` `Path` on another origin cannot be patched in place: the client
loads it as a page (`location.assign`, or `location.replace` with `replace`), and
that load starts once the running commands have finished. Any other scheme is
dropped with a warning, as for `navigate/2`.
""".
-spec patch(Path, Opts) -> arizona_effect:cmd() when
    Path :: binary(),
    Opts :: map().
patch(Path, Opts) -> arizona_effect:patch(Path, Opts).

-doc """
Issues an HTTP request to `Url` via the browser `fetch()` API, **without** a page
reload, and applies the response. Unlike `push_event` (WebSocket, can't set
cookies) and a plain form POST (full reload), a `fetch` response can carry a real
`Set-Cookie` -- HttpOnly honored, applied natively by the browser -- while the
page stays put. Use it for flows that must rotate a session cookie yet keep the
typed form fields and show inline validation (password change, login, logout).

Composes as a command: as an `az_submit` command the trigger form's fields are the
request body; as an `az_click` command on a non-form element, `body` is sent
instead.

The endpoint is a controller route (e.g. `{post, ...}`) returning the `{"e": [...]}`
effects wire payload -- `arizona_controller:reply_effects/1` for the success leg
(200; a form with `az-form-reset` clears) or `reply_effects/2` with a non-2xx
(e.g. `422`) for a validation error (the typed fields survive). The effects are
applied on **any** status, as if raised by the trigger but with none of its fields:
they go to the view the trigger's own events go to (its `az-target`, else its
enclosing view), and a `fetch` among them posts no form. `on_error` (and
an `arizona:fetch-error` DOM event) runs only when there is no usable effects body
-- a response that is not `application/json`, an empty non-2xx, one a redirect took
to another origin, or a network failure.

The effects run as the app's own, so they are taken only from the origin the request
was sent to: an endpoint that redirects where a request parameter says does not let
another site run commands in the page. A cross-origin endpoint named in `fetch/2`
itself is the app's choice, and its answer is applied.

To re-render the live view, return an `arizona_js:push_event` in the response: the
client relays it over the existing WebSocket and the view re-renders through its
normal `handle_event/3` (no subscription; it targets that view and does not echo
the form fields). Use `arizona_pubsub` from the controller instead to reach
*other* views (broadcast). To send the user elsewhere, return `arizona_js:navigate/1`
(e.g. via `reply_redirect/1`), not an HTTP 3xx -- a fetch-followed redirect can't
drive a SPA navigation. A relative URL in a `full => true` navigate in the response
resolves against the URL the response came from (after redirects), as an HTTP 3xx
`Location` does; every other URL in it resolves against the document base.

**Identity changes need a reload.** The WebSocket is not re-handshaked when the
cookie changes, so a fetch that changes *who* the user is (login/logout) must
`arizona_js:reload/0` (or do a real navigation) for the socket to pick up the new
session -- `push_event`/`navigate` would re-render over the stale one. Rotating the
cookie for the *same* identity (e.g. password change) needs no reload while the old
cookie would still be accepted, as a plain cookie session's is. When it names a
server-side record the rotation replaced (a `session_store` entry, or one of your own)
it does: the socket keeps the old id, so a navigate or an `on_event` hook finds nobody
signed in. A reload covers this page only: the user's other open pages keep the old
identity until they reconnect. `arizona_live:disconnect/2` ends those, but never call it
from the action answering this fetch: this page would load another one and lose the
response and its cookie.

`Opts`:

- `method` -- HTTP method. Default: the trigger form's `method`, else `post`.
- `body` -- request body for a non-form trigger (JSON-encoded); it wins over a
  trigger form's fields. Default: the trigger form's fields as
  `application/x-www-form-urlencoded`. A GET/HEAD has no request body, so either
  payload goes in the query string instead, ahead of any `#fragment`: the form's
  fields as they are, a `body` map one parameter per key (a list repeats its key,
  `null` is left out, a nested map is JSON-encoded). Only the atom `null` is left
  out: any other atom is sent as its name, so `undefined` arrives as the text
  `"undefined"`. A GET `body` that is not a map is not sent, with a console
  warning.
- `headers` -- extra request headers, merged on top. A name starting `az-`, in
  any case, as a binary or an atom, is reserved for the framework
  (`az-fetch-seq`) and raises `{reserved_header, Name}`.
- `credentials` -- cookie/credential mode. Default `same_origin`.
- `on_error` -- a command (or list) run on a non-2xx with no effects body, or a
  network error.
- `keep_alive` -- when `true`, the request completes even if a navigation starts
  right after it (use case: a POST fired just before navigating away); maps to the
  browser's `fetch(url, { keepalive: true })`. Absent or `false` is the current
  behaviour (the navigation cancels an in-flight fetch). The browser caps a
  keepalive request's inflight body at ~64KB.
- `on_repeat` -- what a repeat does while this fetch's previous request is still
  in flight. A repeat is the same method and URL (resolved against the page, its
  fragment and any GET query left out) from the same holder: the form the request posts (no
  explicit `body`), else the trigger element; a server effect's fetch holds the
  whole page. `allow` (default) issues it, so concurrent requests may be
  committed and applied in any order. `drop` does not issue it and dispatches a
  bubbling `arizona:fetch-dropped` `CustomEvent` (`detail` `url`, `method`,
  `reason => in_flight`) on the holder, or on `document` when the holder is the
  document root (`<html>`) or detached. Use `drop` for actions a duplicate would repeat (login,
  delete, place an order), never for state sync (autosave) or search, where the
  newer request matters. Only the fetch is dropped: the commands beside it run.
  `latest` keeps the newest request: a GET or HEAD repeat aborts the older
  request and is issued; any other method is never aborted (it may already have
  reached the server), so the repeat is queued -- built as it is raised, body and
  headers included -- and sent once the request in flight gets a response (any
  status) and its effects or `on_error` ran, a newer repeat replacing the queued
  one. `latest` orders sends, not what the server runs: a request that gets no
  response (a network failure, or the page left, which cancels it) may still be
  running there, so after its `on_error` the queued one is not sent but reported
  by `arizona:fetch-dropped` with `reason => failed` -- a `keep_alive` one
  excepted, which goes out beside it. A repeat `on_error` raises is a new
  request, issued at once. The aborted or
  replaced request runs no effects, no `on_error` and no `arizona:fetch-error`,
  and `arizona:fetch-dropped` reports it with `reason => superseded`. Every
  request issued under `latest` carries an `az-fetch-seq` header,
  `<page>:<n>`, which `arizona_req:fetch_seq/1` reads: a random id of the
  document that sent it (kept across a SPA navigate, a reconnect and a bfcache
  restore, new on a reload or in another tab) and its count of `latest`
  requests, so the endpoint can refuse an older write arriving after a newer one
  -- between two values of one page only, compared atomically with the write,
  and never as authorization. A cross-origin endpoint must list
  `~"az-fetch-seq"` in its `arizona_middleware:cors/1` `headers`, or the
  preflight fails and the request runs `on_error`. `az-form-reset` resets on
  the 2xx of the last request only.
  A queued request whose page was replaced is dropped with a console warning
  and no `arizona:fetch-dropped`, which would reach the new page's listeners
  (so is a superseded or failed one from such a page), and a queued
  `keep_alive` one is sent anyway (at `pagehide` if the page is left first),
  beside the request it was queued behind, so both may reach the server. The
  queue is per holder node: a form a re-render (other than a reconnect resync)
  replaces is a new holder whose submit goes out beside the old request, which
  `az-fetch-seq` orders. A response that lands after the user left but before
  the unload still sends the queued request, and the unload cancels it, as any
  fetch at unload: give a write that must survive `keep_alive`. Use it
  for state sync (autosave, a search box). There is no client timeout: a hung
  request keeps its slot until the browser fails it or the holder is
  re-rendered. Under any value the holder carries an `az-busy` attribute while a
  request it holds is in flight or queued, or a `push_event/3` under `drop` it
  holds awaits its reply (never the document root `<html>` or a detached
  element).

To send the user elsewhere, return an `arizona_js:navigate/1` effect from the
controller (e.g. via `arizona_controller:reply_redirect/1`) rather than an HTTP
3xx -- a fetch-followed redirect can't drive a SPA navigation.
""".
-spec fetch(Url, Opts) -> arizona_effect:cmd() when
    Url :: binary(),
    Opts :: #{
        method => get | post | put | patch | delete,
        body => term(),
        headers => #{binary() | atom() => binary()},
        credentials => same_origin | include | omit,
        on_error => arizona_effect:cmd() | arizona_effect:cmds(),
        keep_alive => boolean(),
        on_repeat => allow | drop | latest
    }.
fetch(Url, #{on_repeat := Repeat} = Opts) when
    Repeat =/= allow, Repeat =/= drop, Repeat =/= latest
->
    erlang:error({bad_on_repeat, Repeat}, [Url, Opts], [{error_info, #{module => ?MODULE}}]);
fetch(Url, #{headers := Headers} = Opts) ->
    case [Name || Name := _ <- Headers, is_reserved_header(Name)] of
        [] ->
            {arizona_effect, [?EFFECT_FETCH, Url, nest_on_error(Opts)]};
        [Name | _] ->
            erlang:error({reserved_header, Name}, [Url, Opts], [
                {error_info, #{module => ?MODULE}}
            ])
    end;
fetch(Url, Opts) ->
    {arizona_effect, [?EFFECT_FETCH, Url, nest_on_error(Opts)]}.

-doc "Focuses the first element matching the selector.".
-spec focus(Selector) -> arizona_effect:cmd() when
    Selector :: binary().
focus(Sel) -> {arizona_effect, [?EFFECT_FOCUS, Sel]}.

-doc "Blurs (removes focus from) the first element matching the selector.".
-spec blur(Selector) -> arizona_effect:cmd() when
    Selector :: binary().
blur(Sel) -> {arizona_effect, [?EFFECT_BLUR, Sel]}.

-doc """
Resets **all** forms matching the selector, clearing the fields the user typed
back to their initial values (`HTMLFormElement.reset`).

Unlike `focus/1`/`blur/1` (first match only), this broadcasts to every match,
like the DOM-mutating selector effects (`toggle`, the class ops, `set_attr`). A
match without a `reset()` method (a non-form element) is a safe no-op.

Where `set_attr(value, ~"")` only rewrites the `value` **attribute** (leaving the
user-typed value **property** untouched, and doing nothing at all for a
`<textarea>` that has no value attribute), this drives the native form reset, so
it clears text inputs and textareas alike. Unlike `az-form-reset` (which fires
only on a successful submit/fetch), it's imperative: usable both as a web event
command (e.g. `{az_click, arizona_js:reset_form(~"#signup")}`) and as a handler
effect from `handle_event/3`.
""".
-spec reset_form(Selector) -> arizona_effect:cmd() when
    Selector :: binary().
reset_form(Sel) -> {arizona_effect, [?EFFECT_RESET_FORM, Sel]}.

-doc """
Selects (highlights) the text of the first element matching the selector, an
`<input>` or `<textarea>`, via `HTMLInputElement.select` -- so a subsequent copy
or overtype acts on the whole field.

Like `focus/1`/`blur/1`/`scroll_to/1` (first match only). A match without a
`select()` method is a safe no-op. Usable both as a web event command
(e.g. `{az_click, arizona_js:select(~"#token")}`) and as a handler effect from
`handle_event/3`.
""".
-spec select(Selector) -> arizona_effect:cmd() when
    Selector :: binary().
select(Sel) -> {arizona_effect, [?EFFECT_SELECT, Sel]}.

-doc """
Copies to the clipboard the text of the first element matching the selector: the
matched element's `value` when it is a field (an `<input>`, `<textarea>`,
`<select>` or `<output>`, or a custom element whose `value` is a string) or else
its `textContent`, written via `navigator.clipboard.writeText`.

Like `focus/1`/`blur/1`/`scroll_to/1` (first match only). The Clipboard API
requires a **secure context** and a **user gesture**, so this is meaningful as an
**event command only** (e.g. `{az_click, arizona_js:copy_to_clipboard(~"#token")}`);
a server-pushed handler effect can't satisfy the gesture requirement. A
missing/blocked clipboard is a safe no-op.
""".
-spec copy_to_clipboard(Selector) -> arizona_effect:cmd() when
    Selector :: binary().
copy_to_clipboard(Sel) -> {arizona_effect, [?EFFECT_COPY_TO_CLIPBOARD, Sel]}.

-doc """
Opens the first `<dialog>` matching the selector as a true modal via
`HTMLDialogElement.showModal` -- placed in the top layer, with a `::backdrop`
and ESC-to-close -- unlike merely setting the `open` attribute (a non-modal
dialog). A non-dialog match is a safe no-op.

Like `focus/1`/`blur/1`/`scroll_to/1` (first match only). Usable both as a web
event command (e.g. `{az_click, arizona_js:show_modal(~"#confirm")}`) and as a
handler effect from `handle_event/3`.
""".
-spec show_modal(Selector) -> arizona_effect:cmd() when
    Selector :: binary().
show_modal(Sel) -> {arizona_effect, [?EFFECT_SHOW_MODAL, Sel]}.

-doc """
Closes the first `<dialog>` matching the selector via `HTMLDialogElement.close`.
A non-dialog match is a safe no-op.

Like `focus/1`/`blur/1`/`scroll_to/1` (first match only). Usable both as a web
event command (e.g. `{az_click, arizona_js:close_modal(~"#confirm")}`) and as a
handler effect from `handle_event/3`.
""".
-spec close_modal(Selector) -> arizona_effect:cmd() when
    Selector :: binary().
close_modal(Sel) -> {arizona_effect, [?EFFECT_CLOSE_MODAL, Sel]}.

-doc "Scrolls smoothly to the first element matching the selector.".
-spec scroll_to(Selector) -> arizona_effect:cmd() when
    Selector :: binary().
scroll_to(Sel) -> {arizona_effect, [?EFFECT_SCROLL_TO, Sel]}.

-doc """
Scrolls to the first element matching the selector with `scrollIntoView`
options (`behavior`, `block`, `inline`).

`Opts` merges onto the `#{behavior => smooth}` default of `scroll_to/1`, so
tuning only the alignment keeps the smooth scroll; pass `#{behavior => auto}`
for an instant jump.
""".
-spec scroll_to(Selector, Opts) -> arizona_effect:cmd() when
    Selector :: binary(),
    Opts :: map().
scroll_to(Sel, Opts) -> {arizona_effect, [?EFFECT_SCROLL_TO, Sel, Opts]}.

-doc "Sets the document title.".
-spec set_title(Title) -> arizona_effect:cmd() when
    Title :: binary().
set_title(Title) -> {arizona_effect, [?EFFECT_SET_TITLE, Title]}.

-doc """
Reloads the current page. The reload starts once the running commands have
finished, and reloads the page the address bar shows then.
""".
-spec reload() -> arizona_effect:cmd().
reload() -> {arizona_effect, [?EFFECT_RELOAD]}.

-doc """
Wraps a command (or list of commands) so it only fires when a key
matching `Key` is pressed. `Key` can be an atom (e.g. `enter`), a
list of atoms (matches any), or a regex pattern as a binary.

Matching is **case-insensitive**: the client lowercases the browser's
`event.key` before comparing, so give keys and patterns in lowercase
(`enter`, `escape`, `arrowdown`). An uppercase name or pattern (`'Enter'`,
`~"^[A-Z]$"`) never matches.
""".
-spec on_key(Key, Cmd) -> arizona_effect:cmd() when
    Key :: atom() | [atom()] | binary(),
    Cmd :: arizona_effect:cmd() | arizona_effect:cmds().
on_key(Key, Cmds) ->
    {arizona_effect, [?EFFECT_ON_KEY, encode_key(Key), arizona_effect:nest(deferred, Cmds)]}.

-doc """
Sets a client-owned slot (`?local`) to `Value` in the **closest view** of the
triggering element, updating every slot with `Key` locally with no server
round-trip. Use inside web event attributes like `az-click`. A list is the picks of a
`multiple` select's `value`.
""".
-spec set(Key, Value) -> arizona_effect:cmd() when
    Key :: binary() | atom(),
    Value :: binary() | boolean() | number() | [binary() | number()].
set(Key, Value) -> {arizona_effect, [?EFFECT_SET_LOCAL, Key, Value]}.

-doc """
Like `set/2` but targets the slot in the view identified by `ViewId`.
""".
-spec set(ViewId, Key, Value) -> arizona_effect:cmd() when
    ViewId :: binary(),
    Key :: binary() | atom(),
    Value :: binary() | boolean() | number() | [binary() | number()].
set(ViewId, Key, Value) -> {arizona_effect, [?EFFECT_SET_LOCAL, Key, Value, ViewId]}.

-doc """
Like `set/2` but updates the slot in **every** view on the page (document-wide).
""".
-spec set_all(Key, Value) -> arizona_effect:cmd() when
    Key :: binary() | atom(),
    Value :: binary() | boolean() | number() | [binary() | number()].
set_all(Key, Value) -> {arizona_effect, [?EFFECT_SET_LOCAL, Key, Value, true]}.

-doc """
Moves the view identified by `ViewId` into a floating Document Picture-in-Picture
window, kept live by the server diff stream. Use inside a web event attribute
(e.g. `az-click`) -- Document PiP requires a user gesture, so it won't open from
a server-pushed handler effect. The window opens at the browser's default size;
use `request_pip/2` to choose a size.
""".
-spec request_pip(ViewId) -> arizona_effect:cmd() when
    ViewId :: binary().
request_pip(ViewId) -> {arizona_effect, [?EFFECT_REQUEST_PIP, ViewId]}.

-doc """
Like `request_pip/1` but with window options. `width`/`height` set the floating
window's initial size in pixels; when omitted the browser picks a default size.
""".
-spec request_pip(ViewId, Opts) -> arizona_effect:cmd() when
    ViewId :: binary(),
    Opts :: #{width => pos_integer(), height => pos_integer()}.
request_pip(ViewId, Opts) -> {arizona_effect, [?EFFECT_REQUEST_PIP, ViewId, Opts]}.

-doc """
Closes the floating Picture-in-Picture window for `ViewId`, moving the view back
inline. No-op if the view isn't popped out.
""".
-spec exit_pip(ViewId) -> arizona_effect:cmd() when
    ViewId :: binary().
exit_pip(ViewId) -> {arizona_effect, [?EFFECT_EXIT_PIP, ViewId]}.

-doc """
Wraps a command (or list of commands) so the DOM change it causes plays inside a
view transition (`document.startViewTransition`). Works for a client-side effect
(e.g. `toggle/1`, animated immediately), a `navigate/1,2` (the page swap
animates), or a `push_event` (the resulting server diff animates). A view
transition is not tied to navigation -- it wraps any DOM change. Equivalent to
`transition/2` with no options.
""".
-spec transition(Cmd) -> arizona_effect:cmd() when
    Cmd :: arizona_effect:cmd() | arizona_effect:cmds().
transition(Cmd) -> transition(Cmd, #{}).

-doc """
Like `transition/1` but with options. `types` is a list of view-transition type
names activated for the transition (matched by `:active-view-transition-type(...)`
CSS), letting one stylesheet pick a different animation per call.
""".
-spec transition(Cmd, Opts) -> arizona_effect:cmd() when
    Cmd :: arizona_effect:cmd() | arizona_effect:cmds(),
    Opts :: #{types => [binary()]}.
transition(Cmds, Opts) ->
    {arizona_effect, [?EFFECT_TRANSITION, Opts, arizona_effect:nest(now, Cmds)]}.

-doc """
Formats the errors this module raises with an `error_info` annotation. Picked up
by `erl_error:format_exception/3`.
""".
-spec format_error(Reason, Stacktrace) -> ErrorInfo when
    Reason :: term(),
    Stacktrace :: [tuple()],
    ErrorInfo :: #{general := iolist()}.
format_error({command_needs_az_attr, Fun, Attr}, _Stacktrace) ->
    #{
        general => io_lib:format(
            "~ts: a command value needs an az-* attribute name, got ~tp: only an az-* "
            "attribute runs a command, anywhere else its JSON is just text",
            [Fun, Attr]
        )
    };
format_error({not_a_value, Fun, Attr, Value}, _Stacktrace) ->
    Hint =
        case cmds_kind(Value) of
            empty -> ": an empty list or charlist is no attribute value (an empty string is <<>>)";
            _ -> ""
        end,
    #{
        general => io_lib:format(
            "~ts: a value must be a binary, or under an az-* name a command, got ~tp "
            "(attribute ~tp)~ts",
            [Fun, Value, Attr, Hint]
        )
    };
format_error({not_a_selector, Fun, Sel}, _Stacktrace) ->
    #{general => io_lib:format("~ts: a selector must be a binary, got ~tp", [Fun, Sel])};
format_error({not_a_name, Fun, Attr}, _Stacktrace) ->
    #{general => io_lib:format("~ts: an attribute name must be a binary, got ~tp", [Fun, Attr])};
format_error({reserved_header, Name}, _Stacktrace) ->
    #{
        general => io_lib:format(
            "fetch: az-* request headers are reserved for the framework (it sends "
            "az-fetch-seq itself), got ~tp",
            [Name]
        )
    };
format_error({bad_on_repeat, Value}, _Stacktrace) ->
    #{general => io_lib:format("fetch: on_repeat must be allow, drop or latest, got ~tp", [Value])};
format_error({mixed_toggle_values, Attr}, _Stacktrace) ->
    #{
        general => io_lib:format(
            "toggle_attr values must both be binaries or both commands (attribute ~tp): "
            "the client could not tell whether the name it writes carries commands",
            [Attr]
        )
    }.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

-spec target_error(Fun, Selector, Attr) -> Reason when
    Fun :: atom(),
    Selector :: term(),
    Attr :: term(),
    Reason :: {not_a_selector, atom(), term()} | {not_a_name, atom(), term()}.
target_error(Fun, Sel, _Attr) when not is_binary(Sel) -> {not_a_selector, Fun, Sel};
target_error(Fun, _Sel, Attr) -> {not_a_name, Fun, Attr}.

%% A command is a command or a command list as arizona_effect flattens it: lists
%% nested to any depth whose leaves are commands, `[]` none. A list flattening to
%% no command (`[]`, `[[]]`, an empty charlist) is a command list under an az-*
%% name, where it clears the handler, and no value anywhere else. Anything else
%% that is not a binary (a charlist, an atom) is no value an attribute can take.
-spec value_kind(Value, Attr) -> binary | command | other when
    Value :: term(),
    Attr :: binary().
value_kind(Value, _Attr) when is_binary(Value) -> binary;
value_kind(Value, Attr) ->
    case {cmds_kind(Value), Attr} of
        {command, _} -> command;
        {empty, <<"az-", _/binary>>} -> command;
        {_, _} -> other
    end.

%% Walked by hand, not with lists:all/2: an improper list would crash there,
%% outside this module, with no error_info. A list's tail is walked as a list
%% only, since a command there (`[P | P]`) is an improper list too.
-spec cmds_kind(Value) -> command | empty | other when
    Value :: term().
cmds_kind({arizona_effect, Cmd}) when is_list(Cmd) -> command;
cmds_kind(Value) -> list_cmds_kind(Value).

-spec list_cmds_kind(Value) -> command | empty | other when
    Value :: term().
list_cmds_kind([]) ->
    empty;
list_cmds_kind([Cmds | Rest]) ->
    case cmds_kind(Cmds) of
        other -> other;
        Kind -> join_cmds_kind(Kind, list_cmds_kind(Rest))
    end;
list_cmds_kind(_) ->
    other.

join_cmds_kind(_, other) -> other;
join_cmds_kind(command, _) -> command;
join_cmds_kind(empty, Kind) -> Kind.

encode_key(Key) when is_atom(Key) -> [Key];
encode_key(Keys) when is_list(Keys) -> Keys;
encode_key(Pattern) when is_binary(Pattern) -> Pattern.

%% `az-*`, in any case: the client stamps its own (`az-fetch-seq`). Matched on
%% bytes, as any name may hold bytes that are not UTF-8; an atom is read as the
%% encoder writes it.
is_reserved_header(Name) when is_atom(Name) ->
    is_reserved_header(atom_to_binary(Name, utf8));
%% Setting bit 5 lowercases an ASCII letter, and only `A`/`a` (`Z`/`z`) end there.
is_reserved_header(<<A, Z, $-, _/binary>>) when A bor 16#20 =:= $a, Z bor 16#20 =:= $z ->
    true;
is_reserved_header(_Name) ->
    false.

%% A fetch's on_error commands run later, if the request fails.
nest_on_error(#{on_error := Cmds} = Opts) ->
    Opts#{on_error => arizona_effect:nest(deferred, Cmds)};
nest_on_error(Opts) ->
    Opts.

%% --------------------------------------------------------------------
%% arizona_command_builder callbacks
%% --------------------------------------------------------------------

-doc false.
-spec target() -> atom() | all.
target() -> html.

-ifdef(TEST).

push_event_test() ->
    {arizona_effect, [?EFFECT_PUSH_EVENT, ~"inc"]} = push_event(~"inc").

push_event_with_payload_test() ->
    {arizona_effect, [?EFFECT_PUSH_EVENT, ~"ev", #{~"k" := ~"v"}]} =
        push_event(~"ev", #{~"k" => ~"v"}).

toggle_test() ->
    {arizona_effect, [?EFFECT_TOGGLE, ~"#m"]} = toggle(~"#m").

dispatch_event_test() ->
    {arizona_effect, [?EFFECT_DISPATCH_EVENT, ~"ev", #{~"x" := 1}]} =
        dispatch_event(~"ev", #{~"x" => 1}).

set_title_test() ->
    {arizona_effect, [?EFFECT_SET_TITLE, ~"T"]} = set_title(~"T").

reload_test() ->
    {arizona_effect, [?EFFECT_RELOAD]} = reload().

set_test() ->
    {arizona_effect, [?EFFECT_SET_LOCAL, ~"k", ~"v"]} = set(~"k", ~"v"),
    %% An atom key is accepted and passed through (json stringifies it on the wire).
    {arizona_effect, [?EFFECT_SET_LOCAL, foo, ~"v"]} = set(foo, ~"v").

set_view_test() ->
    {arizona_effect, [?EFFECT_SET_LOCAL, ~"k", true, ~"view1"]} = set(~"view1", ~"k", true).

set_all_test() ->
    {arizona_effect, [?EFFECT_SET_LOCAL, ~"k", ~"v", true]} = set_all(~"k", ~"v").

request_pip_test() ->
    {arizona_effect, [?EFFECT_REQUEST_PIP, ~"v"]} = request_pip(~"v"),
    {arizona_effect, [?EFFECT_REQUEST_PIP, ~"v", #{width := 440, height := 940}]} =
        request_pip(~"v", #{width => 440, height => 940}).

exit_pip_test() ->
    {arizona_effect, [?EFFECT_EXIT_PIP, ~"v"]} = exit_pip(~"v").

transition_test() ->
    {arizona_effect, [?EFFECT_TRANSITION, #{}, {arizona_effect, now, [?EFFECT_TOGGLE, ~"#m"]}]} =
        transition(toggle(~"#m")).

transition_with_opts_test() ->
    {arizona_effect, [
        ?EFFECT_TRANSITION, #{types := [~"slide"]}, {arizona_effect, now, [?EFFECT_NAVIGATE, ~"/p"]}
    ]} =
        transition(navigate(~"/p"), #{types => [~"slide"]}).

transition_list_test() ->
    {arizona_effect, [
        ?EFFECT_TRANSITION,
        #{},
        {arizona_effect, now, [[?EFFECT_ADD_CLASS, ~"#m", ~"on"], [?EFFECT_TOGGLE, ~"#n"]]}
    ]} =
        transition([add_class(~"#m", ~"on"), toggle(~"#n")]).

fetch_test() ->
    {arizona_effect, [?EFFECT_FETCH, ~"/x", #{method := post}]} =
        fetch(~"/x", #{method => post}).

fetch_keep_alive_test() ->
    %% keep_alive is a plain boolean -- it rides through the Opts map untouched.
    {arizona_effect, [?EFFECT_FETCH, ~"/x", #{keep_alive := true}]} =
        fetch(~"/x", #{keep_alive => true}).

fetch_encode_test() ->
    %% The Opts map rides through json:encode/1 like navigate/2's opts -- no
    %% special encoding in arizona_effect.
    Bin = arizona_effect:encode(fetch(~"/account", #{method => post})),
    ?assertNotEqual(nomatch, binary:match(Bin, ~"[22")),
    ?assertNotEqual(nomatch, binary:match(Bin, ~"/account")),
    ?assertNotEqual(nomatch, binary:match(Bin, ~"method")).

reset_form_test() ->
    {arizona_effect, [?EFFECT_RESET_FORM, ~"#signup"]} = reset_form(~"#signup").

reset_form_encode_test() ->
    %% Round-trips through arizona_effect:encode/1 like any other selector effect.
    Bin = arizona_effect:encode(reset_form(~"#signup")),
    ?assertNotEqual(nomatch, binary:match(Bin, ~"[25")),
    ?assertNotEqual(nomatch, binary:match(Bin, ~"#signup")).

select_test() ->
    {arizona_effect, [?EFFECT_SELECT, ~"#token"]} = select(~"#token").

copy_to_clipboard_test() ->
    {arizona_effect, [?EFFECT_COPY_TO_CLIPBOARD, ~"#token"]} = copy_to_clipboard(~"#token").

copy_to_clipboard_encode_test() ->
    %% Round-trips through arizona_effect:encode/1 like any other selector effect.
    Bin = arizona_effect:encode(copy_to_clipboard(~"#token")),
    ?assertNotEqual(nomatch, binary:match(Bin, ~"[27")),
    ?assertNotEqual(nomatch, binary:match(Bin, ~"#token")).

show_modal_test() ->
    {arizona_effect, [?EFFECT_SHOW_MODAL, ~"#confirm"]} = show_modal(~"#confirm").

close_modal_test() ->
    {arizona_effect, [?EFFECT_CLOSE_MODAL, ~"#confirm"]} = close_modal(~"#confirm").

builders_test() ->
    ?assertEqual({arizona_effect, [?EFFECT_SHOW, ~"#m"]}, show(~"#m")),
    ?assertEqual({arizona_effect, [?EFFECT_HIDE, ~"#m"]}, hide(~"#m")),
    ?assertEqual({arizona_effect, [?EFFECT_ADD_CLASS, ~"#m", ~"c"]}, add_class(~"#m", ~"c")),
    ?assertEqual({arizona_effect, [?EFFECT_REMOVE_CLASS, ~"#m", ~"c"]}, remove_class(~"#m", ~"c")),
    ?assertEqual({arizona_effect, [?EFFECT_TOGGLE_CLASS, ~"#m", ~"c"]}, toggle_class(~"#m", ~"c")),
    ?assertEqual(
        {arizona_effect, [?EFFECT_SET_ATTR, ~"#m", ~"a", ~"v"]}, set_attr(~"#m", ~"a", ~"v")
    ),
    ?assertEqual({arizona_effect, [?EFFECT_REMOVE_ATTR, ~"#m", ~"a"]}, remove_attr(~"#m", ~"a")),
    ?assertEqual(
        {arizona_effect, [?EFFECT_TOGGLE_ATTR, ~"#m", ~"disabled"]}, toggle_attr(~"#m", ~"disabled")
    ),
    ?assertEqual(
        {arizona_effect, [?EFFECT_TOGGLE_ATTR, ~"#m", ~"type", ~"password", ~"text"]},
        toggle_attr(~"#m", ~"type", ~"password", ~"text")
    ),
    ?assertEqual({arizona_effect, [?EFFECT_NAVIGATE, ~"/p"]}, navigate(~"/p")),
    ?assertEqual(
        {arizona_effect, [?EFFECT_NAVIGATE, ~"/p", #{replace => true}]},
        navigate(~"/p", #{replace => true})
    ),
    ?assertEqual({arizona_effect, [?EFFECT_PATCH, ~"/p"]}, patch(~"/p")),
    ?assertEqual(
        {arizona_effect, [?EFFECT_PATCH, ~"/p", #{replace => true}]},
        patch(~"/p", #{replace => true})
    ),
    ?assertEqual({arizona_effect, [?EFFECT_FOCUS, ~"#m"]}, focus(~"#m")),
    ?assertEqual({arizona_effect, [?EFFECT_BLUR, ~"#m"]}, blur(~"#m")),
    ?assertEqual({arizona_effect, [?EFFECT_RESET_FORM, ~"#m"]}, reset_form(~"#m")),
    ?assertEqual({arizona_effect, [?EFFECT_SELECT, ~"#m"]}, select(~"#m")),
    ?assertEqual({arizona_effect, [?EFFECT_COPY_TO_CLIPBOARD, ~"#m"]}, copy_to_clipboard(~"#m")),
    ?assertEqual({arizona_effect, [?EFFECT_SHOW_MODAL, ~"#m"]}, show_modal(~"#m")),
    ?assertEqual({arizona_effect, [?EFFECT_CLOSE_MODAL, ~"#m"]}, close_modal(~"#m")),
    ?assertEqual({arizona_effect, [?EFFECT_SCROLL_TO, ~"#m"]}, scroll_to(~"#m")),
    ?assertEqual(
        {arizona_effect, [?EFFECT_SCROLL_TO, ~"#m", #{behavior => smooth}]},
        scroll_to(~"#m", #{behavior => smooth})
    ).

on_key_atom_test() ->
    {arizona_effect, [
        ?EFFECT_ON_KEY, [enter], {arizona_effect, deferred, [?EFFECT_PUSH_EVENT, ~"x"]}
    ]} =
        on_key(enter, push_event(~"x")).

on_key_list_test() ->
    {arizona_effect, [
        ?EFFECT_ON_KEY, [enter, escape], {arizona_effect, deferred, [?EFFECT_PUSH_EVENT, ~"x"]}
    ]} =
        on_key([enter, escape], push_event(~"x")).

on_key_regex_test() ->
    {arizona_effect, [
        ?EFFECT_ON_KEY, ~"^[a-z]$", {arizona_effect, deferred, [?EFFECT_PUSH_EVENT, ~"x"]}
    ]} =
        on_key(~"^[a-z]$", push_event(~"x")).

on_key_multiple_cmds_test() ->
    {arizona_effect, [
        ?EFFECT_ON_KEY,
        [enter],
        {arizona_effect, deferred, [[?EFFECT_PUSH_EVENT, ~"x"], [?EFFECT_TOGGLE, ~"#m"]]}
    ]} =
        on_key(enter, [push_event(~"x"), toggle(~"#m")]).

on_key_empty_list_test() ->
    {arizona_effect, [?EFFECT_ON_KEY, [], {arizona_effect, deferred, [?EFFECT_PUSH_EVENT, ~"x"]}]} =
        on_key([], push_event(~"x")).

on_key_nested_test() ->
    Inner = on_key(enter, push_event(~"x")),
    {arizona_effect, [
        ?EFFECT_ON_KEY,
        [escape],
        {arizona_effect, deferred, [
            ?EFFECT_ON_KEY, [enter], {arizona_effect, deferred, [?EFFECT_PUSH_EVENT, ~"x"]}
        ]}
    ]} =
        on_key(escape, Inner).

on_key_encode_atom_test() ->
    Bin = arizona_effect:encode(on_key(enter, push_event(~"x"))),
    ?assertNotEqual(nomatch, binary:match(Bin, ~"[16")),
    ?assertNotEqual(nomatch, binary:match(Bin, ~"enter")).

-endif.
