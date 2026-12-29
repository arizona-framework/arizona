-module(arizona_http_SUITE).
-include_lib("stdlib/include/assert.hrl").

-export([all/0]).
-export([groups/0]).

-export([halt_keeps_redirect_and_cookie/1]).
-export([reply_sends_flush_lines_then_content_type/1]).
-export([reply_turns_a_halt_into_its_halt_reply/1]).
-export([reply_redirects_to_the_declared_path/1]).
-export([reply_serves_a_path_it_must_not_redirect/1]).
-export([reply_redirect_leaves_session_and_flash/1]).
-export([reply_requires_the_declared_ending/1]).
-export([render_threads_cookie/1]).
-export([render_answers_the_targets_content_type/1]).
-export([render_refuses_a_cross_target_layout/1]).
-export([renderers_name_their_content_type/1]).
-export([render_embeds_the_proven_attrs/1]).
-export([render_without_embed_attrs_embeds_nothing/1]).
-export([render_leaves_the_collector_disarmed/1]).
-export([render_puts_the_names_in_the_body/1]).
-export([reload_render_puts_the_names_in_the_body/1]).
-export([unconfigured_crash_answers_plain_text/1]).
-export([report_answers_the_html_crash_report/1]).
-export([report_answers_a_json_route_in_json/1]).
-export([report_without_a_backend_answers_the_crash_text/1]).
-export([listener_template_is_handed_the_crash/1]).
-export([listener_template_answers_in_its_own_target/1]).
-export([template_answer_is_checked/1]).
-export([crashing_template_answers_plain_text/1]).
-export([crash_log_holds_no_binding/1]).
-export([crash_log_holds_no_request/1]).
-export([report_hands_a_backend_the_crash/1]).
-export([backend_without_the_callback_answers_plain_text/1]).
-export([middleware_crash_answers_the_500/1]).
-export([error_reply_is_never_cached/1]).
-export([flush_crash_answers_a_bare_500/1]).
-export([halt_flush_crash_answers_a_bare_500/1]).
-export([render_crash_commits_the_middleware_session/1]).
-export([page_that_used_the_session_is_not_stored/1]).
-export([page_without_a_session_sets_no_cache_rule/1]).
-export([page_keeps_the_cache_rule_of_the_app/1]).
-export([crash_log_carries_the_request_id/1]).
-export([format_error_names_a_unicode_template/1]).
-export([reloader_is_per_listener/1]).
-export([compile_error_answers_only_on_a_reload_listener/1]).

-define(RELOAD_URL, ~"/arizona/reload").
-define(PLAIN, {~"text/plain; charset=utf-8", ~"Internal Server Error\nRequest ID: abc123\n"}).

all() ->
    [{group, render}, {group, error_template}, {group, node_wide}].

groups() ->
    [
        {render, [parallel], [
            halt_keeps_redirect_and_cookie,
            reply_sends_flush_lines_then_content_type,
            reply_turns_a_halt_into_its_halt_reply,
            reply_redirects_to_the_declared_path,
            reply_serves_a_path_it_must_not_redirect,
            reply_requires_the_declared_ending,
            render_threads_cookie,
            render_answers_the_targets_content_type,
            render_refuses_a_cross_target_layout,
            renderers_name_their_content_type,
            render_embeds_the_proven_attrs,
            render_without_embed_attrs_embeds_nothing,
            render_leaves_the_collector_disarmed,
            render_puts_the_names_in_the_body,
            reload_render_puts_the_names_in_the_body
        ]},
        %% The reload route is a route option (`reload_url`), so these share no
        %% global state.
        {error_template, [parallel], [
            unconfigured_crash_answers_plain_text,
            report_answers_the_html_crash_report,
            report_answers_a_json_route_in_json,
            report_without_a_backend_answers_the_crash_text,
            listener_template_is_handed_the_crash,
            listener_template_answers_in_its_own_target,
            report_hands_a_backend_the_crash,
            backend_without_the_callback_answers_plain_text,
            middleware_crash_answers_the_500,
            error_reply_is_never_cached,
            flush_crash_answers_a_bare_500,
            halt_flush_crash_answers_a_bare_500,
            format_error_names_a_unicode_template
        ]},
        %% Sequential and last: these set node-wide state (the reloader's persistent
        %% terms, the app env) that another case would read, or capture the log.
        %% Before OTP 29.2 `logger:remove_handler/1` can drop a handler another
        %% process is adding at that moment, so parallel captures miss events.
        {node_wide, [], [
            template_answer_is_checked,
            crashing_template_answers_plain_text,
            crash_log_holds_no_binding,
            crash_log_holds_no_request,
            crash_log_carries_the_request_id,
            reply_redirect_leaves_session_and_flash,
            render_crash_commits_the_middleware_session,
            page_that_used_the_session_is_not_stored,
            page_without_a_session_sets_no_cache_rule,
            page_keeps_the_cache_rule_of_the_app,
            reloader_is_per_listener,
            compile_error_answers_only_on_a_reload_listener
        ]}
    ].

%% --------------------------------------------------------------------
%% Response stash survives the render pipeline
%% --------------------------------------------------------------------

%% A middleware that halts with a redirect and a stashed cookie. render/3 leaves
%% the halt intact (the transport decodes the redirect), and the cookie rides
%% along on the same request -- this is the login path.
halt_keeps_redirect_and_cookie(Config) when is_list(Config) ->
    Req = arizona_req_test_adapter:new(#{}),
    Mw = [
        fun(R, _B) ->
            R1 = arizona_req:put_resp_cookie(R, ~"session", ~"abc", #{path => ~"/"}),
            {halt, arizona_req:redirect(R1, 303, ~"/")}
        end
    ],
    {halt, HaltReq} = arizona_http:render(arizona_about, Req, #{middlewares => Mw}),
    ?assertEqual({303, ~"/"}, arizona_req:halted_redirect(HaltReq)),
    ?assertEqual(
        [{~"session", ~"abc", #{path => ~"/"}}],
        arizona_req:resp_cookies(HaltReq)
    ).

%% reply/3 is what an adapter sends: the stash in send order, then the page's
%% media type, with the body render/3 produced.
reply_sends_flush_lines_then_content_type(Config) when is_list(Config) ->
    Mw = [
        fun(R, B) ->
            {cont, arizona_req:put_resp_cookie(R, ~"theme", ~"dark", #{path => ~"/"}), B}
        end
    ],
    {200, Headers, Body, _Req} = reply(
        arizona_about, arizona_req_test_adapter:new(#{}), #{middlewares => Mw}
    ),
    ?assertEqual(
        [
            {~"set-cookie", ~"theme=dark; Path=/"},
            {~"x-request-id", ~"test-request"},
            {~"content-type", arizona_html:content_type()}
        ],
        Headers
    ),
    ?assertNotEqual(<<>>, iolist_to_binary(Body)).

reply_turns_a_halt_into_its_halt_reply(Config) when is_list(Config) ->
    Mw = [fun(R, _B) -> {halt, arizona_req:redirect(R, 303, ~"/login")} end],
    ?assertMatch(
        {303, [{~"x-request-id", ~"test-request"}, {~"location", ~"/login"}], <<>>, _},
        reply(arizona_about, arizona_req_test_adapter:new(#{}), #{middlewares => Mw})
    ).

%% The declared ending wins, and repeated slashes always go. The query string goes
%% along byte for byte, and no middleware runs: it does on the request that follows.
reply_redirects_to_the_declared_path(Config) when is_list(Config) ->
    Mw = [fun(_Req, _Bindings) -> error(ran) end],
    [
        ?assertMatch(
            {Ending, Path,
                {308,
                    [
                        {~"cache-control", ~"no-cache"},
                        {~"x-request-id", _},
                        {~"location", Location}
                    ],
                    <<>>, _}},
            {Ending, Path, reply_path(Path, Qs, #{trailing_slash => Ending, middlewares => Mw})}
        )
     || {Ending, Path, Qs, Location} <:- [
            {never, ~"/docs/", <<>>, ~"/docs"},
            {never, ~"//docs", <<>>, ~"/docs"},
            {never, ~"//docs//", <<>>, ~"/docs"},
            {never, ~"///docs///intro//", <<>>, ~"/docs/intro"},
            {always, ~"/docs", <<>>, ~"/docs/"},
            {always, ~"//docs", <<>>, ~"/docs/"},
            {always, ~"//docs//", <<>>, ~"/docs/"},
            {always, ~"/docs/intro", <<>>, ~"/docs/intro/"},
            {as_sent, ~"//w", <<>>, ~"/w"},
            {as_sent, ~"/w//", <<>>, ~"/w/"},
            {as_sent, ~"/w//a/", <<>>, ~"/w/a/"},
            {as_sent, ~"//w/a", <<>>, ~"/w/a"},
            {never, ~"//", <<>>, ~"/"},
            {as_sent, ~"//", <<>>, ~"/"},
            {never, ~"/docs/", ~"a=%2F/&b&a=//", ~"/docs?a=%2F/&b&a=//"},
            {always, ~"/docs", ~"x=/", ~"/docs/?x=/"},
            {never, ~"//a%2Fb/%FF/%G1/", <<>>, ~"/a%2Fb/%FF/%G1"},
            {never, <<"//", 255, "/...">>, <<>>, <<"/", 255, "/...">>},
            %% Not a redirect to that host.
            {never, ~"//evil.example/x", <<>>, ~"/evil.example/x"}
        ]
    ].

%% The other half: a path in the declared form is served, whatever its query holds,
%% and so is one a client given it as a location would read as another path or host.
reply_serves_a_path_it_must_not_redirect(Config) when is_list(Config) ->
    [
        ?assertMatch(
            {Ending, Path, {200, _, _, _}},
            {Ending, Path, reply_path(Path, ~"x=//y/", #{trailing_slash => Ending})}
        )
     || {Endings, Path} <:- [
            {[always, never, as_sent], ~"/"},
            {[always, never, as_sent], <<>>},
            {[never, as_sent], ~"/docs"},
            {[always, as_sent], ~"/docs/"},
            {[never, as_sent], ~"/a%2F%2Fb"},
            {[always, never, as_sent], ~"//\\evil.example"},
            {[always, never, as_sent], ~"//\t/evil.example"},
            {[always, never, as_sent], ~"//\n/evil.example"},
            {[always, never, as_sent], ~"//\r/evil.example"},
            {[always, never, as_sent], ~"//docs/a b"},
            {[always, never, as_sent], ~"//docs/#x"},
            {[always, never, as_sent], ~"/docs//../x"},
            {[always, never, as_sent], ~"/docs//."},
            {[always, never, as_sent], ~"/docs//%2e%2E/x/"},
            {[always, never, as_sent], ~"/docs//.%2E/x"},
            {[always, never, as_sent], ~"/docs//%2e"}
        ],
        Ending <- Endings
    ].

%% A redirect writes nothing: the cookies the request carries stay as they are.
reply_redirect_leaves_session_and_flash(Config) when is_list(Config) ->
    ok = application:set_env(arizona, secret_key, binary:copy(~"k", 32)),
    try
        Session = arizona_session:encode(#{~"user" => 1}),
        Raw = #{
            path => ~"/docs/",
            cookies => [{~"az_session", Session}, {~"az_flash", ~"unread"}]
        },
        {308, Headers, <<>>, _} = reply(
            arizona_about, arizona_req_test_adapter:new(Raw), #{}
        ),
        ?assertNot(lists:keymember(~"set-cookie", 1, Headers))
    after
        application:unset_env(arizona, secret_key)
    end.

%% An adapter that builds its options by hand must say how the path was declared:
%% a guess would redirect to the wrong form.
reply_requires_the_declared_ending(Config) when is_list(Config) ->
    Opts = maps:without([trailing_slash], #{trailing_slash => never}),
    ?assertError(function_clause, reply_path(~"/docs", <<>>, Opts)).

reply_path(Path, Qs, Opts) ->
    arizona_http:reply(
        arizona_about, arizona_req_test_adapter:new(#{path => Path, qs => Qs}), Opts
    ).

%% On a route declared without a trailing slash.
reply(Handler, Req, Opts) ->
    arizona_http:reply(Handler, Req, Opts#{trailing_slash => never}).

%% A middleware that stashes a cookie then continues. The rendered result threads
%% the request out so the transport can flush the cookie onto the page response.
render_threads_cookie(Config) when is_list(Config) ->
    Req = arizona_req_test_adapter:new(#{}),
    Mw = [
        fun(R, B) ->
            R1 = arizona_req:put_resp_cookie(R, ~"theme", ~"dark", #{path => ~"/"}),
            {cont, R1, B}
        end
    ],
    {ok, 200, _ContentType, _Body, ReqOut} = arizona_http:render(arizona_about, Req, #{
        middlewares => Mw
    }),
    ?assertEqual(
        [{~"theme", ~"dark", #{path => ~"/"}}],
        arizona_req:resp_cookies(ReqOut)
    ).

%% A live page carries the names its client may run commands under, known before
%% the socket opens: the compiler's (a counter's `az-click`) and the render's (a
%% command built at runtime, `az-dblclick`), as a static page does.
render_embeds_the_proven_attrs(Config) when is_list(Config) ->
    ?assertEqual([~"az-click"], embedded_attrs(render_in_layout(arizona_counter))),
    ?assertEqual([~"az-dblclick"], embedded_attrs(render_in_layout(arizona_static_runtime_cmd))),
    %% A page with none still carries an empty set: the client reads the last
    %% embed, and without one that is an element the page content holds.
    ?assertEqual([], embedded_attrs(render_in_layout(arizona_static_page))).

%% A target without the optional `embed_attrs/2` has no client script to read
%% the names, so its page is served exactly as rendered.
render_without_embed_attrs_embeds_nothing(Config) when is_list(Config) ->
    Mod = arizona_text_page:load(),
    Req = arizona_req_test_adapter:new(#{}),
    {ok, 200, _Type, Body, _Req} = arizona_http:render(Mod, Req, #{}),
    Page = iolist_to_binary(arizona_render:render_view_to_iolist(Mod, #{})),
    ?assertEqual(Page, iolist_to_binary(Body)).

%% A request process may serve several requests: the collector is armed for one
%% page's render only.
render_leaves_the_collector_disarmed(Config) when is_list(Config) ->
    _Page = render_in_layout(arizona_counter),
    ok = arizona_event_attrs:observe_attr(~"az-later"),
    ?assertEqual({[], []}, arizona_event_attrs:drain()).

%% The live page's embed is its body's last child -- a layout's body, past
%% `</body>` text inside it, or a page's own -- so the document is valid HTML.
render_puts_the_names_in_the_body(Config) when is_list(Config) ->
    ok = assert_names_in_body(#{}).

%% A reload listener renders the page with every value checked, so the document must hold
%% only what the page rendered: it answers 200 with valid UTF-8.
reload_render_puts_the_names_in_the_body(Config) when is_list(Config) ->
    ok = assert_names_in_body(#{reload_url => ?RELOAD_URL}).

assert_names_in_body(Opts) ->
    Req = arizona_req_test_adapter:new(#{}),
    Script = ~"<script type=\"application/json\" id=\"arizona-attrs\">[\"az-click\"]</script>",
    {ok, 200, _, Decoys, _} = arizona_http:render(arizona_counter, Req, Opts#{
        layouts => [{arizona_doc_tail_layout, decoys}]
    }),
    InLayout = <<"</div>", Script/binary, "</body></html>">>,
    ?assertEqual(InLayout, suffix(Decoys, byte_size(InLayout))),
    {ok, 200, _, Own, _} = arizona_http:render(arizona_doc_tail_page, Req, Opts),
    InPage = <<"</button>", Script/binary, "</body></html>">>,
    ?assertEqual(InPage, suffix(Own, byte_size(InPage))),
    [
        ?assertEqual(iolist_to_binary(Body), unicode:characters_to_binary(Body))
     || Body <- [Decoys, Own]
    ],
    ok.

suffix(IoData, Size) ->
    Bin = iolist_to_binary(IoData),
    binary:part(Bin, byte_size(Bin) - Size, Size).

render_in_layout(Handler) ->
    Req = arizona_req_test_adapter:new(#{}),
    {ok, 200, _Type, Body, _Req} = arizona_http:render(Handler, Req, #{
        layouts => [{arizona_layout, render}]
    }),
    iolist_to_binary(Body).

embedded_attrs(Page) ->
    {match, [Json]} = re:run(
        Page,
        ~"<script type=\"application/json\" id=\"arizona-attrs\">(.*?)</script>",
        [{capture, all_but_first, binary}]
    ),
    json:decode(Json).

%% The page is served under the media type of its render target: a `?json` view
%% is a JSON document, an HTML view (bare or in a layout) an HTML one.
render_answers_the_targets_content_type(Config) when is_list(Config) ->
    Req = arizona_req_test_adapter:new(#{}),
    {ok, 200, NativeType, NativeBody, _} =
        arizona_http:render(arizona_json_counter_demo, Req, #{}),
    ?assertEqual(~"application/json", NativeType),
    ?assertMatch(#{~"type" := ~"Column"}, json:decode(iolist_to_binary(NativeBody))),
    {ok, 200, HtmlType, _, _} = arizona_http:render(arizona_about, Req, #{}),
    ?assertEqual(~"text/html; charset=utf-8", HtmlType),
    {ok, 200, LayoutType, _, _} = arizona_http:render(arizona_local_nested, Req, #{
        bindings => #{title => ~"Nested"},
        layouts => [{arizona_layout, render}]
    }),
    ?assertEqual(~"text/html; charset=utf-8", LayoutType).

%% A layout of one target around a page of another would be a document no client
%% parses, so the render refuses it and the request gets the error page.
render_refuses_a_cross_target_layout(Config) when is_list(Config) ->
    Req = arizona_req_test_adapter:new(#{}),
    %% The report answers in the handler's target: JSON for a `?json` view.
    ?assertMatch(
        {error, 500, ~"application/json", _, _},
        arizona_http:render(
            arizona_json_counter_demo,
            Req,
            report(#{
                bindings => #{title => ~"Native"},
                layouts => [{arizona_layout, render}]
            })
        )
    ).

renderers_name_their_content_type(Config) when is_list(Config) ->
    ?assertEqual(~"text/html; charset=utf-8", arizona_html:content_type()),
    ?assertEqual(~"application/json", arizona_json:content_type()).

%% --------------------------------------------------------------------
%% The 500: which template answers, what it is handed, what it may return
%% --------------------------------------------------------------------

%% Opts that crash `arizona_crashable` (an `?html` view) inside the render.
crash_opts() ->
    #{bindings => #{crash_on_mount => true}}.

%% A reload listener's route opts: `arizona_route:build_opts/2` sets `reload_url`
%% on the live routes of a listener serving a `{reload, Path, _}` route.
reload(Opts) ->
    Opts#{reload_url => ?RELOAD_URL}.

%% Route opts naming the framework's crash report as the listener's template.
report(Opts) ->
    Opts#{error_template => {arizona_error_template, render}}.

req(Id) ->
    arizona_req_test_adapter:new(#{request_id => Id}).

render_crash(Handler, Opts) ->
    {error, 500, ContentType, Body, Req} = arizona_http:render(Handler, req(~"abc123"), Opts),
    {ContentType, iolist_to_binary(Body), Req}.

%% With no listener template there is no page: every route's crash, in any
%% target and on a listener serving a reload route too, is plain text naming the
%% request ID and never the crash.
unconfigured_crash_answers_plain_text(Config) when is_list(Config) ->
    Crashes = [
        render_crash(Handler, Opts)
     || Handler <- [arizona_crashable, arizona_json_crashable, arizona_untargeted_crash],
        Opts <- [crash_opts(), reload(crash_opts())]
    ],
    ?assertEqual(lists:duplicate(6, ?PLAIN), [{Type, Body} || {Type, Body, _} <- Crashes]).

%% The report on an `?html` route is the HTML crash report, with the ID; the
%% reload script only on a listener serving a reload route.
report_answers_the_html_crash_report(Config) when is_list(Config) ->
    {ContentType, Body, _} = render_crash(arizona_crashable, report(crash_opts())),
    ?assertEqual(~"text/html; charset=utf-8", ContentType),
    ?assertNotEqual(nomatch, binary:match(Body, ~"<title>500 -- Server Error</title>")),
    ?assertNotEqual(nomatch, binary:match(Body, ~"crash_on_mount")),
    ?assertNotEqual(nomatch, binary:match(Body, ~"abc123")),
    ?assertEqual(nomatch, binary:match(Body, ~"EventSource")),
    {_, Reload, _} = render_crash(arizona_crashable, reload(report(crash_opts()))),
    ?assertNotEqual(nomatch, binary:match(Reload, <<"new EventSource('", ?RELOAD_URL/binary>>)).

%% The report on a `?json` route is one `Text` node holding the crash and the ID.
report_answers_a_json_route_in_json(Config) when is_list(Config) ->
    {ContentType, Body, _} = render_crash(arizona_json_crashable, report(#{})),
    ?assertEqual(~"application/json", ContentType),
    #{~"type" := ~"Text", ~"children" := [Text]} = json:decode(Body),
    ?assertNotEqual(nomatch, binary:match(Text, ~"json_crash_on_mount")),
    ?assertMatch({match, _}, re:run(Text, ~"\nRequest ID: abc123\n$")).

%% A route whose backend cannot be told -- its handler records none, or is not
%% loaded at all -- gets the plain-text crash report: whoever named the report
%% chose to see the crash.
report_without_a_backend_answers_the_crash_text(Config) when is_list(Config) ->
    {~"text/plain; charset=utf-8", Untargeted, _} =
        render_crash(arizona_untargeted_crash, report(#{})),
    ?assertNotEqual(nomatch, binary:match(Untargeted, ~"untargeted_crash_on_mount")),
    ?assertMatch({match, _}, re:run(Untargeted, ~"\nRequest ID: abc123\n$")),
    {~"text/plain; charset=utf-8", NotLoaded, _} =
        render_crash(arizona_http_suite_no_such_handler, report(#{})),
    ?assertNotEqual(nomatch, binary:match(NotLoaded, ~"undef")),
    ?assertMatch({match, _}, re:run(NotLoaded, ~"\nRequest ID: abc123\n$")).

%% The listener's template is handed the route bindings, `request_id` and the
%% whole crash; `reload_url` only on a reload listener. The framework's keys
%% override a same-named binding.
listener_template_is_handed_the_crash(Config) when is_list(Config) ->
    Template = #{error_template => {arizona_capture_error_template, render}},
    Bindings = #{crash_on_mount => true, mine => 1, request_id => ~"spoofed"},
    {~"text/plain; charset=utf-8", ~"captured", _} =
        render_crash(arizona_crashable, Template#{bindings => Bindings}),
    Handed = erase(arizona_capture_error_template),
    ?assertMatch(
        #{
            mine := 1,
            request_id := ~"abc123",
            error_info := #{
                class := error,
                reason := crash_on_mount,
                stacktrace := [_ | _],
                handler := arizona_crashable,
                backend := arizona_html
            }
        },
        Handed
    ),
    ?assertNot(is_map_key(reload_url, maps:get(error_info, Handed))),
    ?assertNot(is_map_key(dev, maps:get(error_info, Handed))),
    {_, _, _} = render_crash(arizona_crashable, reload(Template#{bindings => Bindings})),
    ?assertMatch(
        #{error_info := #{reload_url := ?RELOAD_URL, reason := crash_on_mount}},
        erase(arizona_capture_error_template)
    ).

%% A custom template returning another target's template is served under that
%% target's media type.
listener_template_answers_in_its_own_target(Config) when is_list(Config) ->
    Opts = (crash_opts())#{error_template => {arizona_json_error_template, render}},
    {ContentType, Body, _} = render_crash(arizona_crashable, Opts),
    ?assertEqual(~"application/json", ContentType),
    ?assertMatch(#{~"type" := ~"Text"}, json:decode(Body)).

%% A template's `{ContentType, Body}` answer is served as it is; anything that is
%% neither a template nor a valid pair is logged and answered with plain text.
template_answer_is_checked(Config) when is_list(Config) ->
    Answer = fun(Value) ->
        Opts = #{
            error_template => {arizona_capture_error_template, answer},
            bindings => #{crash_on_mount => true, answer => Value}
        },
        {ContentType, Body, _} = render_crash(arizona_crashable, Opts),
        {ContentType, Body}
    end,
    ?assertEqual({~"text/csv", ~"a,b"}, Answer({~"text/csv", [~"a", ~",b"]})),
    Plain = {~"text/plain; charset=utf-8", ~"Internal Server Error\nRequest ID: abc123\n"},
    {Logs, Results} = with_logs(fun() ->
        [
            Answer(Bad)
         || Bad <- [
                {text_plain, ~"b"},
                {~"text/plain\r\nx-evil: 1", ~"b"},
                {<<"text/", 200, "plain">>, ~"b"},
                {<<>>, ~"b"},
                {binary:copy(~"a", 257), ~"b"},
                {~"text/plain", not_iodata},
                not_a_template,
                {oops, ~"template-secret"}
            ]
        ]
    end),
    ?assertEqual(lists:duplicate(8, Plain), Results),
    ?assertEqual(8, length([L || L <- Logs, binary:match(L, ~"error template") =/= nomatch])),
    ?assertEqual(nomatch, binary:match(iolist_to_binary(Logs), ~"template-secret")).

%% A page crash is logged without the bindings it had.
crash_log_holds_no_binding(Config) when is_list(Config) ->
    {Logs, _} = with_logs(fun() ->
        render_crash(arizona_live_secrets, (crash_opts())#{
            bindings => #{bad_mount => true, session => ~"session-secret"}
        })
    end),
    Text = iolist_to_binary(Logs),
    ?assertMatch({_, _}, binary:match(Text, ~"badmatch")),
    ?assertEqual(nomatch, binary:match(Text, ~"session-secret")).

%% A crashing template is logged and answered with plain text naming the ID,
%% never the crash, on a reload listener too.
crashing_template_answers_plain_text(Config) when is_list(Config) ->
    Opts = (crash_opts())#{error_template => {arizona_capture_error_template, crash}},
    {Logs, Answers} = with_logs(fun() ->
        [render_crash(arizona_crashable, O) || O <- [Opts, reload(Opts)]]
    end),
    ?assertEqual([?PLAIN, ?PLAIN], [{Type, Body} || {Type, Body, _} <- Answers]),
    ?assertEqual(
        2,
        length([
            L
         || L <- Logs,
            binary:match(L, ~"request_id=abc123 the error template") =/= nomatch,
            binary:match(L, ~"template_broke") =/= nomatch
        ])
    ).

%% The report hands a backend `request_id` and the whole `error_info`, never the
%% route's bindings.
report_hands_a_backend_the_crash(Config) when is_list(Config) ->
    ErrorInfo = #{
        class => error,
        reason => secret_reason,
        stacktrace => [{m, f, 0, []}],
        handler => arizona_crashable,
        backend => arizona_capture_backend
    },
    {_, Bin} = arizona_error_template:render(#{
        request_id => ~"abc123", route_binding => 1, error_info => ErrorInfo
    }),
    ?assertEqual(#{request_id => ~"abc123", error_info => ErrorInfo}, binary_to_term(Bin)).

%% A backend with no `error_template/1` (an external one not yet bumped) leaves
%% the 500 to plain text.
backend_without_the_callback_answers_plain_text(Config) when is_list(Config) ->
    ?assertError(
        undef,
        arizona_error_template:render(#{
            request_id => ~"abc123",
            error_info => #{
                class => error,
                reason => r,
                stacktrace => [],
                handler => h,
                backend => lists
            }
        })
    ).

%% The reloader's features are per listener: the node-wide reload signal another
%% listener set gives this one no checked render, a bare `Internal Server Error`
%% (never the crash) when it names no template, and no reload script in its crash
%% report.
reloader_is_per_listener(Config) when is_list(Config) ->
    persistent_term:put(arizona_reload_url, ?RELOAD_URL),
    try
        {ok, 200, _, Page, _} = arizona_http:render(arizona_non_utf8_view, req(~"r"), #{
            bindings => #{content => <<"caf", 16#E9>>}
        }),
        ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Page), <<"caf", 16#E9>>)),
        {Type, Plain, _} = render_crash(arizona_crashable, crash_opts()),
        ?assertEqual(?PLAIN, {Type, Plain}),
        {_, Report, _} = render_crash(arizona_crashable, report(crash_opts())),
        ?assertNotEqual(nomatch, binary:match(Report, ~"crash_on_mount")),
        ?assertEqual(nomatch, binary:match(Report, ~"EventSource"))
    after
        persistent_term:erase(arizona_reload_url)
    end.

%% A middleware crash is a page crash to the user: the same 500, not the
%% adapter's.
middleware_crash_answers_the_500(Config) when is_list(Config) ->
    Opts = #{middlewares => [fun(_Req, _Bindings) -> erlang:error(middleware_broke) end]},
    {500, Headers, Body, _} = reply(arizona_about, req(~"abc123"), Opts),
    ?assertEqual(
        [
            {~"cache-control", ~"no-store"},
            {~"x-request-id", ~"abc123"},
            {~"content-type", ~"text/plain; charset=utf-8"}
        ],
        Headers
    ),
    ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Body), ~"abc123")),
    ?assertEqual(nomatch, binary:match(iolist_to_binary(Body), ~"middleware_broke")).

%% The 500 carries one `cache-control: no-store`, replacing one a middleware
%% stashed in any case, and on the request render/3 returns, so an adapter
%% framing its own reply sends it too.
error_reply_is_never_cached(Config) when is_list(Config) ->
    Mw = fun(R, B) ->
        {cont, arizona_req:put_resp_header(R, ~"Cache-Control", ~"max-age=60"), B}
    end,
    Opts = (crash_opts())#{middlewares => [Mw]},
    {_, _, Req} = render_crash(arizona_crashable, Opts),
    ?assertEqual([{~"cache-control", ~"no-store"}], arizona_req:resp_headers(Req)),
    {500, Headers, _Body, _} = reply(arizona_crashable, req(~"abc123"), Opts),
    ?assertEqual(
        [{~"cache-control", ~"no-store"}],
        [H || {Name, _} = H <- Headers, string:lowercase(Name) =:= ~"cache-control"]
    ).

%% A flush that raises (here a cookie that cannot be serialized; a session store
%% failure is the same) is a page crash too: a 500 carrying none of the
%% request's stash, since the flush that would send it is what failed.
flush_crash_answers_a_bare_500(Config) when is_list(Config) ->
    Mw = fun(R, B) -> {cont, arizona_req:put_resp_cookie(R, ~"bad name", ~"v", #{}), B} end,
    {500, Headers, Body, _} = reply(
        arizona_about, req(~"abc123"), #{middlewares => [Mw]}
    ),
    ?assertEqual(
        [
            {~"cache-control", ~"no-store"},
            {~"content-type", ~"text/plain; charset=utf-8"},
            {~"x-request-id", ~"abc123"}
        ],
        Headers
    ),
    ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Body), ~"abc123")).

%% The same for a halting middleware's flush.
halt_flush_crash_answers_a_bare_500(Config) when is_list(Config) ->
    Mw = fun(R, _B) ->
        R1 = arizona_req:put_resp_cookie(R, ~"bad name", ~"v", #{}),
        {halt, arizona_req:redirect(R1, 303, ~"/")}
    end,
    ?assertMatch(
        {500,
            [
                {~"cache-control", ~"no-store"},
                {~"content-type", ~"text/plain; charset=utf-8"},
                {~"x-request-id", ~"abc123"}
            ],
            _, _},
        reply(arizona_about, req(~"abc123"), #{middlewares => [Mw]})
    ).

%% A session a middleware wrote is committed with the 500 when the render
%% crashes: only a middleware that succeeded wrote it.
render_crash_commits_the_middleware_session(Config) when is_list(Config) ->
    ok = application:set_env(arizona, secret_key, ~"http-suite-secret-key-0123456789ab"),
    try
        Mw = fun(R, B) -> {cont, arizona_req:put_session(R, ~"user", ~"u1"), B} end,
        Req = arizona_req_test_adapter:new(#{request_id => ~"abc123", cookies => []}),
        {500, Headers, _, _} = reply(
            arizona_crashable, Req, (crash_opts())#{middlewares => [Mw]}
        ),
        ?assertMatch([<<"az_session=", _/binary>>], [V || {~"set-cookie", V} <- Headers])
    after
        application:unset_env(arizona, secret_key)
    end.

%% Back would show it from the browser's cache after a logout, asking no middleware.
page_that_used_the_session_is_not_stored(Config) when is_list(Config) ->
    with_secret_key(fun() ->
        SignedIn = session_cookies(#{~"user" => 1}),
        Fetch = {arizona_middleware, fetch_session},
        Used = [
            {read, SignedIn, [Fetch]},
            {written, [], [fun(R, B) -> {cont, arizona_req:put_session(R, user, 1), B} end]},
            {last_key_deleted, SignedIn, [
                fun(R, B) -> {cont, arizona_req:delete_session(R, user), B} end
            ]},
            {cleared, SignedIn, [fun(R, B) -> {cont, arizona_req:clear_session(R), B} end]}
        ],
        [
            ?assertEqual({How, [~"no-store"]}, {How, cache_rules(Cookies, Mw)})
         || {How, Cookies, Mw} <- Used
        ],
        Viewer = fun(V) ->
            fun(R, B) -> {cont, arizona_req:put_viewer(R, V), B} end
        end,
        ?assertEqual([~"no-store"], cache_rules([], [Viewer({login, 7})])),
        ?assertEqual([], cache_rules([], [Viewer(undefined)])),
        %% A session the store failed to read may hold a user all the same.
        Unread = fun(R, B) -> {cont, R#{session_in => #{}, session_error => {error, down}}, B} end,
        ?assertEqual([~"no-store"], cache_rules([], [Unread])),
        %% An adapter that frames the reply of render/3 itself sends it too.
        {ok, 200, _, _, Req} = arizona_http:render(
            arizona_about, page_req(SignedIn), #{middlewares => [Fetch]}
        ),
        ?assertEqual([{~"cache-control", ~"no-store"}], arizona_req:resp_headers(Req))
    end).

%% Nobody is signed in, or nothing on the server looked: the browser may keep the page.
page_without_a_session_sets_no_cache_rule(Config) when is_list(Config) ->
    with_secret_key(fun() ->
        Fetch = {arizona_middleware, fetch_session},
        ?assertEqual([], cache_rules([], [Fetch])),
        ?assertEqual([], cache_rules([{~"az_session", ~"forged"}], [Fetch])),
        ?assertEqual([], cache_rules(session_cookies(#{~"user" => 1}), []))
    end).

page_keeps_the_cache_rule_of_the_app(Config) when is_list(Config) ->
    with_secret_key(fun() ->
        Own = fun(R, B) ->
            {cont, arizona_req:put_resp_header(R, ~"Cache-Control", ~"private, max-age=60"), B}
        end,
        Fetch = {arizona_middleware, fetch_session},
        SignedIn = session_cookies(#{~"user" => 1}),
        [
            ?assertEqual([~"private, max-age=60"], cache_rules(SignedIn, Mw))
         || Mw <- [[Fetch, Own], [Own, Fetch]]
        ]
    end).

with_secret_key(Fun) ->
    ok = application:set_env(arizona, secret_key, ~"http-suite-secret-key-0123456789ab"),
    try
        Fun()
    after
        application:unset_env(arizona, secret_key)
    end.

session_cookies(Session) ->
    [{~"az_session", arizona_session:encode(Session)}].

page_req(Cookies) ->
    arizona_req_test_adapter:new(#{cookies => Cookies}).

cache_rules(Cookies, Middlewares) ->
    {200, Headers, _, _} = reply(
        arizona_about, page_req(Cookies), #{middlewares => Middlewares}
    ),
    [Value || {Name, Value} <- Headers, string:lowercase(Name) =:= ~"cache-control"].

%% The crash line names the request ID in its text (a default formatter prints
%% no metadata), flagged so for `arizona_log_formatter`, and the process carries it.
%% A middleware's failed match on the request, or one it throws, holds the visitor's cookies.
%% Raised with an app's frame: a module of the tests counts as core's, whose reasons keep no
%% value at all.
crash_log_holds_no_request(Config) when is_list(Config) ->
    App = [{my_app_gate, check, 2, []}, {arizona_middleware, apply_middlewares, 3, []}],
    [
        begin
            {Logs, _} = with_logs(fun() ->
                Gate = fun(Req, _B) -> erlang:raise(Class, Reason(with_cookie(Req)), App) end,
                render_crash(arizona_about, (crash_opts())#{middlewares => [Gate]})
            end),
            Text = iolist_to_binary(Logs),
            ?assertMatch({Name, {_, _}}, {Name, binary:match(Text, atom_to_binary(Name))}),
            ?assertMatch({Name, {_, _}}, {Name, binary:match(Text, ~"app's own words")}),
            ?assertEqual({Name, nomatch}, {Name, binary:match(Text, ~"S3CRET")})
        end
     || {Class, Name, Reason} <- [
            {error, told, fun(Req) -> {told, {~"app's own words", {ok, Req}}} end},
            {throw, refused, fun(Req) -> {refused, ~"app's own words", #{req => [Req]}} end},
            {exit, gone, fun(Req) -> {gone, ~"app's own words", [arizona_req:raw(Req)]} end},
            {error, untold, fun(Req) ->
                {untold, [~"app's own words", arizona_req:cookies(Req)]}
            end}
        ]
    ].

%% Its own and its server's, which Cowboy and Roadrunner both give a method and headers.
with_cookie(Req) ->
    Secret = {~"cookie", ~"az_session=S3CRET"},
    Req#{
        raw := #{method => ~"GET", version => {1, 1}, headers => [Secret]},
        cookies => [Secret],
        session_in => #{~"token" => ~"S3CRET"}
    }.

crash_log_carries_the_request_id(Config) when is_list(Config) ->
    {Events, _} = with_events(fun() -> render_crash(arizona_crashable, crash_opts()) end),
    [#{msg := {Format, Args}, meta := Meta}] = [
        E
     || #{msg := {_, A}} = E <- Events, is_list(A), lists:member(crash_on_mount, A)
    ],
    ?assertMatch(#{request_id := ~"abc123", request_id_in_text := true}, Meta),
    Text = unicode:characters_to_binary(io_lib:format(Format, Args)),
    ?assertMatch({match, _}, re:run(Text, ~"^request_id=abc123 ")).

%% A compile error the reloader holds answers every page of a listener serving a
%% reload route with a 500 and a log line naming the ID: plain text with no
%% template, the report naming the error with one. A listener serving no reload
%% route renders on.
compile_error_answers_only_on_a_reload_listener(Config) when is_list(Config) ->
    %% The reloader's own stash (a module failing to compile), set directly.
    persistent_term:put(arizona_compile_error, #{
        "x.erl" => [{"x.erl", [{1, erl_parse, ["oops"]}]}]
    }),
    try
        {Events, {ContentType, Body, _}} = with_events(fun() ->
            render_crash(arizona_about, reload(#{}))
        end),
        ?assertEqual(?PLAIN, {ContentType, Body}),
        {~"text/html; charset=utf-8", Report, _} = render_crash(arizona_about, reload(report(#{}))),
        ?assertNotEqual(nomatch, binary:match(Report, ~"x.erl")),
        ?assertNotEqual(nomatch, binary:match(Report, ~"abc123")),
        ?assert(
            lists:any(
                fun(E) -> binary:match(event_text(E), ~"request_id=abc123 ") =/= nomatch end, Events
            )
        ),
        ?assertMatch({ok, 200, _, _, _}, arizona_http:render(arizona_about, req(~"r"), #{}))
    after
        arizona_reloader:clear_error()
    end.

%% The bad-return explanation names a template whose atoms are outside Latin-1.
format_error_names_a_unicode_template(Config) when is_list(Config) ->
    #{general := Msg} = arizona_http:format_error(
        {error_template_bad_return, {'中', '页'}, x}, [{arizona_http, answer, 2, []}]
    ),
    ?assertNotEqual(nomatch, binary:match(unicode:characters_to_binary(Msg), ~"中:页/1")).

%% Runs `Fun` with this process's error log events captured; returns them (as
%% formatted text when `with_logs/1`) beside its result.
with_events(Fun) ->
    HandlerId = list_to_atom(
        "arizona_http_suite_" ++ integer_to_list(erlang:unique_integer([positive]))
    ),
    ok = logger:add_handler(HandlerId, arizona_test_log_handler, #{
        level => error,
        config => #{pid => self()}
    }),
    try
        Result = Fun(),
        ok = logger:remove_handler(HandlerId),
        {drain_events(), Result}
    after
        _ = logger:remove_handler(HandlerId)
    end.

with_logs(Fun) ->
    {Events, Result} = with_events(Fun),
    {[event_text(E) || E <- Events], Result}.

%% Only this process's events: a handler hears the whole node.
drain_events() ->
    Self = self(),
    receive
        {arizona_test_log_handler, #{meta := #{pid := Self}} = Event} -> [Event | drain_events()];
        {arizona_test_log_handler, _Other} -> drain_events()
    after 0 -> []
    end.

event_text(#{msg := {Format, Args}}) when is_list(Args) ->
    unicode:characters_to_binary(io_lib:format(Format, Args));
event_text(#{msg := Other}) ->
    unicode:characters_to_binary(io_lib:format("~0tp", [Other])).
