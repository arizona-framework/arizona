-module(arizona_error_page).
-moduledoc """
The HTML backend's error template: `arizona_html:error_template/1` delegates here.

A crash on an `?html` route with no listener `error_template` reaches it through
`arizona_error_template`. In dev (`error_info` holding `dev := true`) it renders
a self-contained crash report: the title, the reason and the stack frames styled
for monospace display, the request ID, and a small `EventSource` script on the
listener's `reload_url` so the browser reloads as soon as the dev watcher reports
a successful recompile. In production it renders a plain page naming only the
request ID: the crash would reach every visitor.

## Bindings

- `request_id` -- the request's ID, shown so a report matches the log line.
- `error_info` -- `dev`, `handler`, `backend`, and in dev only `class`, `reason`,
  `stacktrace` and `reload_url`.

## Reason formatting

The title, the reason summary and each stack frame are formatted by
`arizona_error` (`format_title/3`, `format_reason/3`, `format_fun_name/2`,
`format_loc/1`), the same helpers the plain-text dev 500 uses.

A custom error template wanting this report delegates to
`arizona_error_template:render/1`, which reaches it for an `?html` route, rather
than calling it directly.
""".
-include("arizona_stateless.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([render/1]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

-ignore_xref([render/1]).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Renders the crash report in dev and a plain page naming the request ID otherwise.
""".
-spec render(Context) -> arizona_template:template() when
    Context :: arizona_renderer:error_context().
render(#{request_id := RequestId, error_info := #{dev := true} = ErrorInfo}) ->
    crash_report(RequestId, ErrorInfo);
render(#{request_id := RequestId}) ->
    ?html([
        ~"<!DOCTYPE html>",
        {html, [], [
            {head, [], [
                {meta, [{charset, ~"utf-8"}]},
                {title, [], [~"500 -- Server Error"]}
            ]},
            {body, [], [
                {h1, [], [~"Something went wrong"]},
                {p, [], [~"Request ID: ", RequestId]}
            ]}
        ]}
    ]).

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

crash_report(RequestId, ErrorInfo) ->
    #{class := Class, reason := Reason, stacktrace := Stacktrace} = ErrorInfo,
    %% Absent when a custom template delegates the dev report outside a dev listener.
    ReloadUrl = maps:get(reload_url, ErrorInfo, undefined),
    Title = arizona_error:format_title(Class, Reason, Stacktrace),
    ReasonStr = arizona_error:format_reason(Class, Reason, Stacktrace),
    ?html([
        ~"<!DOCTYPE html>",
        {html, [], [
            {head, [], [
                {meta, [{charset, ~"utf-8"}]},
                {title, [], [~"500 -- Server Error"]},
                {style, [],
                    ~"""
                    *{margin:0;padding:0;box-sizing:border-box}
                    body{font-family:monospace;background:#1e1e2e;color:#cdd6f4;padding:2rem}
                    h1{color:#f38ba8;font-size:1.4rem;margin-bottom:1rem}
                    .request-id{color:#9399b2;margin-bottom:1rem}
                    .reason{background:#313244;padding:1rem;border-radius:6px;
                    margin-bottom:1.5rem;overflow-x:auto;white-space:pre-wrap;word-break:break-all}
                    .frame{padding:.5rem 1rem;border-left:2px solid #45475a}
                    .frame+.frame{margin-top:.25rem}
                    .mod{color:#89b4fa}.fun{color:#a6e3a1}.loc{color:#9399b2}
                    """}
            ]},
            {body, [], [
                {h1, [], [Title]},
                {p, [{class, ~"request-id"}], [~"Request ID: ", RequestId]},
                {pre, [{class, ~"reason"}], [ReasonStr]},
                {'div', [{id, ~"stacktrace"}], [
                    ?each(
                        fun({M, F, A, Info}) ->
                            Loc = arizona_error:format_loc(Info),
                            {'div', [{class, ~"frame"}], [
                                {span, [{class, ~"mod"}], [atom_to_binary(M)]},
                                ~":",
                                {span, [{class, ~"fun"}], [arizona_error:format_fun_name(F, A)]},
                                {span, [{class, ~"loc"}], [~" ", Loc]}
                            ]}
                        end,
                        Stacktrace
                    )
                ]},
                ?raw(reload_script(ReloadUrl))
            ]}
        ]}
    ]).

%% Trusted, framework-built markup -- the caller wraps it in `?raw` so the
%% content slot splices it verbatim and the browser sees a real <script> tag
%% rather than escaped text (`?raw` must be the literal call at the template
%% site for the parse transform to recognize the escape opt-out).
reload_script(undefined) ->
    <<>>;
reload_script(Url) ->
    <<"<script>new EventSource('", Url/binary,
        "').addEventListener('reload',function(){location.reload()})</script>">>.

-ifdef(TEST).

render_with_reload_url_test() ->
    ErrorInfo = #{
        dev => true,
        handler => ?MODULE,
        backend => arizona_html,
        class => error,
        reason => badarg,
        stacktrace => [],
        reload_url => <<"/reload">>
    },
    Tmpl = render(#{request_id => <<"r1">>, error_info => ErrorInfo}),
    HTML = iolist_to_binary(arizona_render:render_to_iolist(Tmpl)),
    %% Must be a real <script> tag, not escaped text -- assert the literal
    %% opening tag is present and that no escaped form (&lt;script&gt;) leaked.
    ?assertNotEqual(nomatch, binary:match(HTML, <<"<script>new EventSource('/reload')">>)),
    ?assertEqual(nomatch, binary:match(HTML, <<"&lt;script&gt;">>)).

-endif.
