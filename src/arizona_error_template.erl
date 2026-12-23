-module(arizona_error_template).
-moduledoc """
The default error template: what a page crash answers when the listener sets no
`error_template`.

It holds no markup of its own. It hands the crash to the crashed route's render
backend (`error_info`'s `backend`, recorded on the route's handler at compile
time), whose `error_template/1` callback answers in its own target: HTML for an
`?html` route, JSON for a `?json` one, and so on for a backend outside core. With
no backend recorded, or more than one, it answers plain text
(`arizona_error:error_text/2`).

The backend is handed only `request_id` and `error_info`, never the route's
bindings, and in production (`dev` false) no `class`, `reason` or `stacktrace`:
the framework's own 500 never shows the crash, whatever a backend prints.

A custom `error_template` can delegate to it without naming a backend, e.g. for
the dev report:

```erlang
render(#{error_info := #{dev := true}} = Bindings) -> arizona_error_template:render(Bindings);
render(Bindings) -> my_branded_page(Bindings).
```
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([render/1]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% Reached as data: `arizona_http` calls the listener's `{Module, Function}`, and
%% this is its default.
-ignore_xref([render/1]).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Answers the crash in the route's backend, or as plain text with none.
""".
-spec render(Bindings) -> Answer when
    Bindings :: #{request_id := binary(), error_info := arizona_http:error_info(), _ => _},
    Answer :: arizona_template:template() | {binary(), iodata()}.
render(#{request_id := Id, error_info := #{backend := undefined} = ErrorInfo}) ->
    {~"text/plain; charset=utf-8", arizona_error:error_text(Id, ErrorInfo)};
render(#{request_id := Id, error_info := #{backend := Backend} = ErrorInfo}) ->
    Backend:error_template(#{request_id => Id, error_info => backend_info(ErrorInfo)}).

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

backend_info(#{dev := true} = ErrorInfo) ->
    ErrorInfo;
backend_info(#{dev := false} = ErrorInfo) ->
    maps:without([class, reason, stacktrace], ErrorInfo).
