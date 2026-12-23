-module(arizona_error_template).
-moduledoc """
The crash report a listener names to show page crashes:
`error_template => {arizona_error_template, render}` in the `server` map, in a
development config, say. With no `error_template` set, a crash answers plain text
naming only the request ID; nothing shows the crash unless a template is named.

It holds no markup of its own. It hands the crash to the crashed route's render
backend (`error_info`'s `backend`, recorded on the route's handler at compile
time), whose `error_template/1` callback answers in its own target: HTML for an
`?html` route, JSON for a `?json` one, and so on for a backend outside core. With
no backend recorded, more than one, or a handler that is not loaded, it answers
the plain-text crash report (`arizona_error:crash_text/2`).

The backend is handed `request_id` and `error_info` (the whole crash, and
`reload_url` when the listener serves a reload route), never the route's
bindings. Every visitor sees what it renders, so name it only where the crash may
be shown.

A custom `error_template` can delegate to it without naming a backend, e.g. to
show the report only for a request the app trusts:

```erlang
render(Bindings) ->
    case is_internal(Bindings) of
        true -> arizona_error_template:render(Bindings);
        false -> my_branded_page(Bindings)
    end.
```
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([render/1]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% Reached as data: `arizona_http` calls the listener's `{Module, Function}`.
-ignore_xref([render/1]).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Answers the crash in the route's backend, or as the plain-text crash report with
none.
""".
-spec render(Bindings) -> Answer when
    Bindings :: #{request_id := binary(), error_info := arizona_http:error_info(), _ => _},
    Answer :: arizona_template:template() | {binary(), iodata()}.
render(#{request_id := Id, error_info := #{backend := undefined} = ErrorInfo}) ->
    {~"text/plain; charset=utf-8", arizona_error:crash_text(Id, ErrorInfo)};
render(#{request_id := Id, error_info := #{backend := Backend} = ErrorInfo}) ->
    Backend:error_template(#{request_id => Id, error_info => ErrorInfo}).
