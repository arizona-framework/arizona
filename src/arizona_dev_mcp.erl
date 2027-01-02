-module(arizona_dev_mcp).
-moduledoc """
A dev-time MCP server for an Arizona app: it exposes the running node to a coding agent.

Mount it in your **dev** config and point a coding agent (Claude Code, Cursor,
the MCP Inspector, ...) at it; the agent can then introspect and drive the
running app:

```erlang
%% in your dev server's routes:
arizona_dev_mcp:route(~"/mcp")
```

Tools:

- `list_routes` -- the routes of every running listener, by listener name.
- `describe_component` -- a component's kind (stateful/stateless), its exports, and moduledoc.
- `get_docs` -- a module's or function's documentation (EEP-48).
- `get_source_location` -- where a module (or function) is defined.
- `reloader_status` -- the dev reloader's current compile error, if any, plus
  loaded-vs-disk drift: modules whose loaded code differs from their beam on
  disk (a node serving stale code otherwise reads "ok").
- `get_logs` -- recent log output from the running node (`tail`, `level`,
  `grep`). The one diagnostic an agent cannot otherwise reach: it has no
  terminal, so a crash report -- the artifact naming the module and line -- is
  invisible without it. See `arizona_dev_log`.
- `view_state` -- what a live view currently believes: its bindings, by view id
  (omit the id to list the live views, their processes and their child views;
  `pid` picks one when several tabs hold the same id, `key` reads one binding
  with more room; a process too busy to answer is named). The counterpart to
  `get_logs`: that answers what happened, this answers what the view thinks now,
  which is how a slot rendering a stale value gets separated from a slot with no
  dependency.
- `trace_view` -- what each event did to a live page: the bindings it changed, the
  slots that read them, the ops the diff made, and what the process died of. The first call
  starts the trace, the next ones read it. See `arizona_dev_tracer`.
- `send_event` -- raise an event in a live page as its browser would: the handler runs,
  the open page changes, and the reply names what was sent to it or why it crashed. With
  `trace_view` on, the trace shows the event too.
- `app_info` -- Arizona version, OTP release, node, process count.
- `render_component` -- render a component to HTML with given bindings; a failure
  answers the reason and the stack, with file and line where a frame has them.
- `render_route` -- a page by its path, as a browser asks for it: the route, each
  middleware step and where it stopped, the answer, and a crash with its stack. A
  `session` makes the visitor a signed-in one. See `arizona_dev_page`.
- `check_pages` -- every page at once: which crash, which a middleware step stops, and
  which slots a change doesn't reach. See `arizona_dev_check`.
- `explain_template` -- a template's slots, before any event: the line of each, what it
  holds and which bindings it reads, marking a slot that uses one it doesn't read. Of a
  module with given bindings, or of a live view with its own. See `arizona_dev_template`.
- `reload` -- **force a compile+reload sync now** (recompile via `rebar_agent`
  under `rebar3 shell`, then reload any module whose beam on disk differs from
  the loaded code) -- the action to take when `reloader_status` reports drift.
  A compile that fails is answered with file, line and message of each error in
  the project's `.erl` files, and `reloader_status` keeps them until one succeeds.
- `eval` -- **run Erlang in the live node**, with bindings that persist across
  calls. Code that fails while it runs answers the reason and the stack, with file
  and line where a frame has them. Always available (see the safety note below).

One resource, `arizona://guide`: the guide for agents that write an app with
Arizona (`priv/agents.md`), so what an agent reads fits the version it runs. The
`initialize` answer points at it.

`eval` is arbitrary remote code execution, so the dev route is **localhost-only
by default**: `route/1,2` set `allow_remote_access => false`, and the MCP handler
refuses any request whose peer is not a loopback address -- no matter which
interface the server bound. That peer check is the primary guard -- the route
protects itself rather than being gated per tool -- together with the `Origin`
check and keeping this a **dev-only** dependency. Only relax it on a network
you trust, ideally behind an `auth` hook:

```erlang
%% localhost-only (default) -- safe for eval
arizona_dev_mcp:route(~"/mcp")
%% opt in to remote clients (trusted network only)
arizona_dev_mcp:route(~"/mcp", #{allow_remote_access => true, auth => Hook})
```

**Limitation -- the peer check cannot see past a proxy or tunnel.** It trusts the
*immediate TCP peer*, so a same-host reverse proxy or a dev tunnel
(ngrok/cloudflared/port-forward) makes every remote client look like loopback,
and binding the listener to loopback does **not** help (the tunnel connects to
loopback anyway). With no `auth` hook the handler refuses a request the hop marked
as forwarded (`Forwarded`, `X-Forwarded-For`/`-Host`/`-Proto`, `Via`), but one that
adds no such header still passes. Whenever the port is reachable through anything but a direct
local socket, treat the peer check as void and gate `eval` with an `auth` hook (a
shared secret). Binding loopback (`proto_opts => #{ip => {127,0,0,1}}`) only
hardens against a *direct* remote connection, and `proxy_protocol => true` lets a
client spoof the peer outright. Never expose the dev MCP to an untrusted network.

Session mode (`sessions => true`, the default) makes `eval`'s bindings persist
across calls (a REPL the agent drives) and runs a slow `eval`/`render_component`
in the session's worker rather than blocking the session; the default route also
caps concurrent sessions (`max_sessions => 32`) so a client cannot pin unbounded
memory by looping `initialize`.
""".
-behaviour(arizona_mcp).

-export([route/1]).
-export([route/2]).
-export([init/1]).
-export([tools/1]).
-export([handle_tool/4]).
-export([resources/1]).
-export([read_resource/2]).

%% `module_name/1` makes an atom of a module name found on the code path, so the
%% files there bound how many it makes.
-elvis([{elvis_style, no_common_caveats_call, disable}]).

-define(GUIDE_URI, ~"arizona://guide").
%% How long `send_event` waits for the handler, unless told.
-define(EVENT_MS, 15_000).
%% Below the time after which an MCP request itself is given up, a minute by default.
-define(MAX_EVENT_MS, 50_000).
%% What the app's code may take in a process of its own.
-define(APART_MS, 30_000).

%% Mount helpers, called from an app's route config (not from `arizona` itself).
-ignore_xref([route/1]).
-ignore_xref([route/2]).

%% --------------------------------------------------------------------
%% Mount helpers
%% --------------------------------------------------------------------

-doc """
A ready-to-mount dev route. Add `arizona_dev_mcp:route(~"/mcp")` to your **dev**
server's routes. It defaults to `sessions => true` (so a session's `eval`
bindings persist) and `max_sessions => 32` (so a client cannot pin unbounded
memory). A CLI agent (Claude Code, the Inspector's proxy) connects with no extra
config; `origins` stays opt-in (omitted blocks all browser origins, the safe
DNS-rebinding posture). `eval` is always available, and the route is
**localhost-only** (`allow_remote_access => false`) so it stays off the network
-- see the module doc.
""".
-spec route(Path) -> Route when
    Path :: binary(),
    Route :: {mcp, binary(), module(), arizona_mcp_handler:route_opts()}.
route(Path) ->
    route(Path, #{}).

-doc """
Like `route/1`, with extra MCP route opts merged over the defaults:
`#{allow_remote_access => true}` lets non-loopback clients reach the route
(localhost-only by default; trusted networks only -- see the module doc),
`#{origins => [~"http://localhost:5173"]}` also allows a browser client,
`#{auth => Hook}` gates the route, `#{sessions => false}` opts out of session
mode.
""".
-spec route(Path, Opts) -> Route when
    Path :: binary(),
    Opts :: arizona_mcp_handler:route_opts(),
    Route :: {mcp, binary(), module(), arizona_mcp_handler:route_opts()}.
route(Path, Opts) ->
    Defaults = #{sessions => true, max_sessions => 32, allow_remote_access => false},
    {mcp, Path, ?MODULE, maps:merge(Defaults, Opts)}.

%% --------------------------------------------------------------------
%% Behaviour callbacks
%% --------------------------------------------------------------------

init(_InitParams) ->
    %% `eval` is always available; the dev route's localhost-only gate
    %% (`allow_remote_access => false`, enforced by the MCP handler) is what keeps
    %% its RCE off the network, so there is nothing to configure here.
    %%
    %% A listener that serves this route installed the log ring's handler as it came
    %% up. For one whose adapter reported no routes it is installed here.
    ok = arizona_dev_log:install(),
    {ok, #{name => ~"arizona_dev", version => ~"0.1.0", instructions => instructions()},
        #{tools => #{}, resources => #{}}, #{bindings => erl_eval:new_bindings()}}.

%% The file's path beside the resource, for an agent whose client offers no resources.
instructions() ->
    fmt(
        "The running node of an app built with Arizona. Before writing Arizona code, read the "
        "guide: resource ~ts, the same as the file ~ts. After a change to a source file: "
        "`reload`, which compiles and loads it; `reloader_status` alone doesn't see an edit that "
        "isn't compiled. To try the change: `check_pages` for all pages at once, `render_route` "
        "for one by its path, `send_event` for an event in an open page. A page that redirects or "
        "crashes: `render_route`, and `get_logs` for a crash in an open page. A page that shows an "
        "old value: "
        "`explain_template` marks a slot that uses a binding it doesn't read, `view_state` has "
        "what the page holds now, and `trace_view`, called before the event and again after it, "
        "what the event changed. `view_state` with no arguments lists the open pages and their "
        "view ids. This server sees no pixels and no browser console; use a browser tool beside "
        "it.",
        [?GUIDE_URI, guide_file()]
    ).

resources(_State) ->
    [
        #{
            uri => ?GUIDE_URI,
            name => ~"Building an app with Arizona",
            description => ~"How a page lives, what fails without an error, and how to check work",
            mime_type => ~"text/markdown"
        }
    ].

read_resource(?GUIDE_URI, State) ->
    case file:read_file(guide_file()) of
        {ok, Guide} ->
            {reply, Guide, State};
        {error, Reason} ->
            {error, fmt("~ts: ~ts", [guide_file(), file:format_error(Reason)]), State}
    end.

guide_file() ->
    filename:join(code:priv_dir(arizona), "agents.md").

tools(_State) ->
    base_tools() ++ eval_tools().

base_tools() ->
    [
        #{
            name => ~"list_routes",
            description => ~"List the routes this Arizona app serves",
            input_schema => #{type => ~"object", properties => #{}}
        },
        #{
            name => ~"describe_component",
            description => ~"A component's kind (stateful/stateless), its exports, and moduledoc",
            input_schema => module_arg_schema()
        },
        #{
            name => ~"get_docs",
            description => ~"Documentation for a module, or a function within it",
            input_schema => module_function_arg_schema()
        },
        #{
            name => ~"get_source_location",
            description => ~"Where a module (or a function within it) is defined",
            input_schema => module_function_arg_schema()
        },
        #{
            name => ~"reloader_status",
            description =>
                ~"The dev reloader's compile error and any loaded-vs-disk stale modules",
            input_schema => #{type => ~"object", properties => #{}}
        },
        #{
            name => ~"get_logs",
            description =>
                ~"Recent node logs with a cursor for new-only reads; excludes this MCP's output",
            input_schema => #{
                type => ~"object",
                properties => #{
                    tail => #{type => ~"integer"},
                    since => #{type => ~"integer"},
                    level => #{type => ~"string", enum => level_names()},
                    grep => #{type => ~"string"}
                }
            }
        },
        #{
            name => ~"view_state",
            description =>
                ~"What a live view currently believes: its bindings. Omit view_id to list views",
            input_schema => #{
                type => ~"object",
                properties => #{
                    view_id => #{type => ~"string"},
                    pid => #{
                        type => ~"string",
                        description => ~"Which process, when several hold the view_id"
                    },
                    key => #{
                        type => ~"string",
                        description => ~"Read this binding alone, with more room"
                    }
                }
            }
        },
        #{
            name => ~"trace_view",
            description =>
                ~"What each event did to a live page: changed bindings, slots, ops, crash",
            input_schema => #{
                type => ~"object",
                properties => #{
                    view_id => #{type => ~"string"},
                    pid => #{
                        type => ~"string",
                        description => ~"Which process, when several hold the view_id"
                    },
                    since => #{
                        type => ~"integer",
                        description => ~"The cursor of the reply before, for newer events only"
                    },
                    stop => #{type => ~"boolean", description => ~"End the trace"}
                },
                required => [~"view_id"]
            }
        },
        #{
            name => ~"send_event",
            description =>
                ~"Raise an event in a live page, as a click there would. It runs the real handler",
            input_schema => #{
                type => ~"object",
                properties => #{
                    view_id => #{type => ~"string"},
                    event => #{type => ~"string"},
                    payload => #{type => ~"object"},
                    timeout_ms => #{
                        type => ~"integer",
                        description =>
                            ~"How long to wait for the handler: 15000 unless given, at most 50000"
                    },
                    pid => #{
                        type => ~"string",
                        description => ~"Which process, when several hold the view_id"
                    }
                },
                required => [~"view_id", ~"event"]
            }
        },
        #{
            name => ~"app_info",
            description => ~"Arizona version, OTP release, node, and process count",
            input_schema => #{type => ~"object", properties => #{}}
        },
        #{
            name => ~"render_component",
            description => ~"Render a component module to HTML with the given bindings",
            input_schema => #{
                type => ~"object",
                properties => #{
                    module => #{type => ~"string"},
                    bindings => #{type => ~"object"}
                },
                required => [~"module"]
            }
        },
        #{
            name => ~"render_route",
            description =>
                ~"A page by its path: route, each middleware step, the answer, or the crash",
            input_schema => #{
                type => ~"object",
                properties => #{
                    path => #{type => ~"string", description => ~"With its query string"},
                    session => #{
                        type => ~"object",
                        description => ~"The session the visitor comes with"
                    },
                    headers => #{type => ~"object"},
                    cookies => #{type => ~"object"},
                    scheme => #{type => ~"string", enum => [~"http", ~"https"]},
                    listener => #{
                        type => ~"string",
                        description => ~"Which listener, when several serve the path"
                    }
                },
                required => [~"path"]
            }
        },
        #{
            name => ~"check_pages",
            description =>
                ~"Every page at once: crashes, redirects, and slots that a change doesn't reach",
            input_schema => #{
                type => ~"object",
                properties => #{
                    paths => #{
                        type => ~"array",
                        items => #{type => ~"string"},
                        description => ~"Only these; needed for a route with a parameter"
                    },
                    session => #{
                        type => ~"object",
                        description => ~"The session the visitor comes with"
                    },
                    scheme => #{type => ~"string", enum => [~"http", ~"https"]},
                    listener => #{type => ~"string", description => ~"Only this one's pages"}
                }
            }
        },
        #{
            name => ~"explain_template",
            description =>
                ~"A template's slots: line, content, bindings read, and used without being read",
            input_schema => #{
                type => ~"object",
                properties => #{
                    module => #{
                        type => ~"string",
                        description => ~"A component, explained with the given bindings"
                    },
                    bindings => #{type => ~"object"},
                    view_id => #{
                        type => ~"string",
                        description => ~"In place of module: a live view, with the bindings it has"
                    },
                    pid => #{
                        type => ~"string",
                        description => ~"Which process, when several hold the view_id"
                    }
                }
            }
        }
    ].

%% The node-mutating tools. `eval` is arbitrary remote code execution and
%% `reload` swaps running code, but the dev route is localhost-only by default
%% (`allow_remote_access => false`, enforced by the MCP handler), so both are
%% advertised unconditionally alongside the safe introspection tools -- the
%% route-level gate, not a per-tool switch, is what keeps them off the network.
eval_tools() ->
    [
        #{
            name => ~"eval",
            description =>
                ~"Evaluate Erlang in the live node (dev only); bindings persist",
            input_schema => #{
                type => ~"object",
                properties => #{code => #{type => ~"string"}},
                required => [~"code"]
            }
        },
        #{
            name => ~"reload",
            description =>
                ~"Force a compile+reload sync: recompile the project and reload stale modules",
            input_schema => #{type => ~"object", properties => #{}}
        }
    ].

%% One entry point so every tool call is marked before it runs: anything the
%% call logs (an `eval` that prints, a `render_component` that warns) is then
%% skipped by the log ring, and `get_logs` shows the app's behaviour rather than
%% the agent's own. Marking here rather than per-clause is what makes that
%% unmissable when a tool is added.
handle_tool(~"trace_view", Args, Ctx, State) ->
    ok = arizona_dev_log:mark_self(),
    outcome(trace_view(Args, maps:get(session, Ctx, undefined)), State);
handle_tool(Tool, Args, _Ctx, State) ->
    ok = arizona_dev_log:mark_self(),
    dispatch_tool(Tool, Args, State).

dispatch_tool(~"list_routes", _Args, State) ->
    {reply, list_routes(), State};
dispatch_tool(~"describe_component", Args, State) ->
    outcome(with_module(Args, fun describe_component/1), State);
dispatch_tool(~"get_docs", Args, State) ->
    outcome(with_module_function(Args, fun get_docs/2), State);
dispatch_tool(~"get_source_location", Args, State) ->
    outcome(with_module_function(Args, fun get_source_location/2), State);
dispatch_tool(~"reloader_status", _Args, State) ->
    {reply, reloader_status(), State};
dispatch_tool(~"reload", _Args, State) ->
    outcome(reload(), State);
dispatch_tool(~"app_info", _Args, State) ->
    {reply, app_info(), State};
dispatch_tool(~"render_component", Args, State) ->
    case arg(~"bindings", object, #{}, Args) of
        {ok, Bindings} ->
            outcome(with_module(Args, fun(Mod) -> render_component(Mod, Bindings) end), State);
        {error, Message} ->
            {error, Message, State}
    end;
dispatch_tool(~"render_route", Args, State) ->
    outcome(render_route(Args), State);
dispatch_tool(~"check_pages", Args, State) ->
    outcome(check_pages(Args), State);
dispatch_tool(~"explain_template", Args, State) ->
    outcome(explain_template(Args), State);
dispatch_tool(~"eval", Args, #{bindings := Bindings} = State) ->
    maybe
        {ok, Code} ?= arg(~"code", string, required, Args),
        {ok, Value, NewBindings} ?= eval_code(Code, Bindings),
        {reply, format_value(Value), State#{bindings := NewBindings}}
    else
        {error, Message} -> {error, Message, State}
    end;
dispatch_tool(~"get_logs", Args, State) ->
    outcome(get_logs(Args), State);
dispatch_tool(~"view_state", Args, State) ->
    outcome(view_state(Args), State);
dispatch_tool(~"send_event", Args, State) ->
    outcome(send_event(Args), State).

%% --------------------------------------------------------------------
%% Internal functions -- tool implementations
%% --------------------------------------------------------------------

%% The running listeners' routes, so a listener the host started itself (rather
%% than through the `arizona` `server` env) is listed too.
list_routes() ->
    case arizona_server_registry:listeners() of
        Listeners when map_size(Listeners) =:= 0 ->
            ~"(no listeners running)";
        Listeners ->
            iolist_to_binary(
                lists:join($\n, [
                    format_listener(Name, Routes)
                 || {Name, Routes} <- lists:sort(maps:to_list(Listeners))
                ])
            )
    end.

format_listener(Name, []) ->
    fmt("~p: (no routes)", [Name]);
format_listener(Name, Routes) ->
    [fmt("~p:", [Name]) | [[$\n, "  ", format_route(R)] || R <- Routes]].

%% A path is printed as text only when it is one: a listener also reports the
%% route shapes its adapter defines, whose second element may be anything.
format_route({Type, Path, Handler, _Opts}) when is_binary(Path), is_atom(Handler) ->
    fmt("~p ~ts -> ~p", [Type, Path, Handler]);
format_route({Type, Path, _}) when is_binary(Path) ->
    fmt("~p ~ts", [Type, Path]);
format_route(Other) ->
    fmt("~0tp", [Other]).

describe_component(Module) ->
    Exports = lists:join(~", ", [fmt("~p/~p", [F, A]) || {F, A} <- module_exports(Module)]),
    Text = fmt("kind: ~p~nexports: ~ts~n~nmoduledoc:~n~ts", [
        module_kind(Module), Exports, module_docs(Module)
    ]),
    {ok, Text}.

get_docs(Module, undefined) ->
    {ok, module_docs(Module)};
get_docs(Module, FnBin) ->
    case to_existing_atom(FnBin) of
        {ok, Fn} -> {ok, function_docs(Module, Fn)};
        error -> {ok, ~"(no documentation for that function)"}
    end.

get_source_location(Module, undefined) ->
    {ok, source_file(Module)};
get_source_location(Module, FnBin) ->
    case to_existing_atom(FnBin) of
        {ok, Fn} -> {ok, function_location(Module, Fn)};
        error -> {ok, fmt("~ts (no such function ~ts)", [source_file(Module), FnBin])}
    end.

reloader_status() ->
    case arizona_reloader:get_error() of
        undefined -> drift_status();
        #{errors := Errors} -> compile_error_text(Errors)
    end.

%% No compile error: also check for loaded-vs-disk drift. A node serving stale
%% code (a rebuild outside the watcher's eye, a missed wave) otherwise reads
%% "ok" while an agent debugs against code that isn't running. Cheap to ask:
%% the consistency pass caches its beam facts by mtime, so after the first call
%% this is one stat per loaded module.
drift_status() ->
    Candidates = arizona_reloader_consistency:candidate_modules(),
    case arizona_reloader_consistency:stale_modules(Candidates) of
        [] ->
            ~"ok (no compile error, no stale modules)";
        Stale ->
            Lines = [
                fmt("  ~p (loaded vsn ~p, disk vsn ~p)", [Mod, LoadedVsn, DiskVsn])
             || {Mod, LoadedVsn, DiskVsn} <:- Stale
            ],
            iolist_to_binary([
                ~"stale modules -- loaded code differs from the beam on disk;",
                ~" use the reload tool to sync:\n",
                lists:join($\n, Lines)
            ])
    end.

%% Force a compile+reload sync through the reloader's machinery, reporting what
%% happened in agent-readable text.
reload() ->
    case arizona_reloader:sync() of
        {ok, #{agent := AgentUsed, reloaded := Reloaded}} ->
            {ok, format_sync(AgentUsed, Reloaded)};
        {error, #{errors := Errors}} ->
            {error, compile_error_text(Errors)}
    end.

%% File, line and message, or where to look for them, as the error page has it.
compile_error_text(Errors) ->
    <<"compile error\n", (arizona_error:format_reason(error, {compile_error, Errors}, []))/binary>>.

format_sync(AgentUsed, []) ->
    fmt("ok (~ts; nothing else to reload -- loaded code matches the beams on disk)", [
        agent_note(AgentUsed)
    ]);
format_sync(AgentUsed, Reloaded) ->
    Names = lists:join(~", ", [atom_to_binary(Mod) || Mod <- Reloaded]),
    fmt("reloaded from disk: ~ts (~ts)", [iolist_to_binary(Names), agent_note(AgentUsed)]).

agent_note(true) ->
    ~"project recompiled via rebar_agent";
agent_note(false) ->
    ~"no rebar_agent -- not running under rebar3 shell, so sources were not recompiled".

%% The level names, shared between the `get_logs` schema and its validation so
%% the advertised enum and the accepted set cannot drift apart.
level_names() ->
    [
        ~"emergency",
        ~"alert",
        ~"critical",
        ~"error",
        ~"warning",
        ~"notice",
        ~"info",
        ~"debug"
    ].

%% Entries already carry logger_formatter's trailing newline, so they are
%% concatenated rather than joined. An empty result says so in words: an agent
%% reading back "" cannot tell a quiet node from a broken tool.
%%
%% The cursor trails the entries and names the argument that consumes it, because
%% the tool's own output is the only place an agent can learn the value exists. It
%% is emitted even when nothing matched, so a polling loop still advances instead
%% of re-reading the same window every call.
get_logs(Args) ->
    case logs_opts(Args) of
        {ok, Opts} ->
            case arizona_dev_log:tail(Opts) of
                {ok, [], Cursor} -> {ok, with_cursor(~"(no matching log entries)\n", Cursor)};
                {ok, Entries, Cursor} -> {ok, with_cursor(iolist_to_binary(Entries), Cursor)};
                {error, Message} -> {error, Message}
            end;
        {error, Message} ->
            {error, Message}
    end.

with_cursor(Text, Cursor) ->
    fmt("~ts[cursor: ~p -- pass as \"since\" to read only newer entries]", [Text, Cursor]).

%% Every option is checked the same way, and a bad one answers in-band. Silently
%% ignoring the ones that are easy to check would be worse than rejecting them:
%% an agent that sends `"50"` for `tail` would get 50 entries by coincidence and
%% no signal that its argument was dropped.
logs_opts(Args) ->
    case logs_tail_opt(Args, #{}) of
        {ok, WithTail} ->
            case logs_since_opt(Args, WithTail) of
                {ok, WithSince} -> logs_grep_and_level_opts(Args, WithSince);
                {error, Message} -> {error, Message}
            end;
        {error, Message} ->
            {error, Message}
    end.

logs_grep_and_level_opts(Args, Opts) ->
    case logs_grep_opt(Args, Opts) of
        {ok, WithGrep} -> logs_level_opt(Args, WithGrep);
        {error, Message} -> {error, Message}
    end.

logs_since_opt(#{~"since" := Since}, Opts) when is_integer(Since), Since >= 0 ->
    {ok, Opts#{since => Since}};
logs_since_opt(#{~"since" := Since}, _Opts) ->
    {error, fmt("since must be a non-negative integer, got: ~tp", [Since])};
logs_since_opt(#{}, Opts) ->
    {ok, Opts}.

logs_tail_opt(#{~"tail" := Tail}, Opts) when is_integer(Tail), Tail > 0 ->
    {ok, Opts#{count => Tail}};
logs_tail_opt(#{~"tail" := Tail}, _Opts) ->
    {error, fmt("tail must be a positive integer, got: ~tp", [Tail])};
logs_tail_opt(#{}, Opts) ->
    {ok, Opts}.

logs_grep_opt(#{~"grep" := Grep}, Opts) when is_binary(Grep) ->
    {ok, Opts#{grep => Grep}};
logs_grep_opt(#{~"grep" := Grep}, _Opts) ->
    {error, fmt("grep must be a string, got: ~tp", [Grep])};
logs_grep_opt(#{}, Opts) ->
    {ok, Opts}.

logs_level_opt(#{~"level" := Level}, Opts) ->
    case lists:member(Level, level_names()) of
        true ->
            %% Every name in level_names/0 is an existing atom (they are
            %% `logger:level()` values), so this cannot mint one.
            {ok, Opts#{level => binary_to_existing_atom(Level)}};
        false ->
            {error,
                fmt("unknown level ~tp; expected one of: ~ts", [
                    Level, lists:join(", ", level_names())
                ])}
    end;
logs_level_opt(#{}, Opts) ->
    {ok, Opts}.

%% Live views are found by scanning processes rather than through a registry,
%% because none exists: a live process is spawned per WebSocket connection and
%% linked to it, never registered by view id. A dev-only scan is the honest
%% trade -- it adds no production bookkeeping to every connection for the sake of
%% a tool that runs a handful of times in a session.
view_state(Args) ->
    maybe
        {ok, ViewId, PidText} ?= view_args(undefined, Args),
        {ok, Key} ?= arg(~"key", string, undefined, Args),
        view_state(ViewId, PidText, Key)
    end.

view_args(NoViewId, Args) ->
    maybe
        {ok, ViewId} ?= arg(~"view_id", string, NoViewId, Args),
        {ok, PidText} ?= arg(~"pid", string, undefined, Args),
        {ok, ViewId, PidText}
    end.

view_state(undefined, undefined, undefined) ->
    case live_pages(undefined) of
        {[], []} ->
            %% Distinguish "nothing mounted" from a broken tool: a live view
            %% exists only while a browser holds the WebSocket open.
            {ok, ~"(no live views -- a view exists only while a page holds its WebSocket)"};
        {Pages, Silent} ->
            {ok, fmt("~ts~ts", [[summarize_page(Page) || Page <- Pages], silent_note(Silent)])}
    end;
view_state(undefined, undefined, _Key) ->
    {error, ~"key needs a view_id"};
view_state(undefined, _PidText, _Key) ->
    {error, ~"pid needs a view_id"};
view_state(ViewId, PidText, Key) ->
    maybe
        {ok, Found} ?= find_view(ViewId, PidText),
        #{pid_text := Text, view := View, note := Note} = Found,
        read_view(Text, View, Key, Note)
    end.

%% The one live page that holds the view, or an error that says what to ask instead.
find_view(ViewId, PidText) ->
    {Pages, Silent} = live_pages(PidText),
    Note = silent_note(Silent),
    %% The first in each process: two ids there may read the same, one that is no text
    %% included, and no `pid` would tell them apart.
    Found = [
        #{page => Page, pid_text => Text, view => View, note => Note}
     || {Text, Page, Views} <- Pages, {value, View} <- [find_id(ViewId, Views)]
    ],
    case Found of
        [] ->
            {error, no_view_text(ViewId, PidText, Note)};
        [One] ->
            {ok, One};
        _ ->
            %% Two tabs on one page. Either answer alone would pass for the only one.
            {error, several_text(ViewId, [Text || #{pid_text := Text} <:- Found], Note)}
    end.

%% An id with a NUL stands in the page with U+FFFD for it, and a frame names it so.
find_id(ViewId, Views) ->
    case lists:keyfind(ViewId, 1, Views) of
        false -> lists:search(fun({Id, _, _}) -> arizona_live:page_id(Id) =:= ViewId end, Views);
        View -> {value, View}
    end.

%% The first call starts the trace, the next ones read it, `stop` ends it. The trace is
%% asked for before the living pages: after a crash the view's id leads to the process
%% that replaced the one whose end is worth reading.
trace_view(_Args, undefined) ->
    {error, ~"trace_view needs a session: mount the route with sessions => true"};
trace_view(Args, Session) ->
    maybe
        {ok, ViewId, PidText} ?= view_args(required, Args),
        {ok, Since} ?= arg(~"since", integer, 0, Args),
        {ok, Stop} ?= arg(~"stop", boolean, false, Args),
        case arizona_dev_trace:find(Session, ViewId, PidText) of
            {ok, Page} when Stop ->
                ok = arizona_dev_trace:stop(Session, Page),
                {ok, ~"trace ended"};
            none when Stop -> {error, ~"no trace of that view"};
            {ok, Page} ->
                read_trace(Session, Page, Since);
            {several, Pids} ->
                {error, several_text(ViewId, Pids, ~"")};
            none ->
                start_trace(Session, ViewId, PidText)
        end
    end.

read_trace(Session, Page, Since) ->
    case arizona_dev_trace:read(Session, Page, Since) of
        {ok, Text, false} ->
            {ok, Text};
        {ok, Text, true} ->
            {ok,
                <<Text/binary,
                    "\nThat page is gone. Call again to trace the one that replaced it.">>};
        {lost, idle} ->
            {ok, ~"The trace ended after five minutes without a read. Call again to start one."};
        {lost, read} ->
            {ok, ~"The page has ended and another call read its trace. Call again to start one."};
        {lost, Reason} ->
            {error, fmt("The trace was lost (~0tP). Call again to start one.", [Reason, 20])}
    end.

start_trace(Session, ViewId, PidText) ->
    maybe
        {ok, #{page := Page, pid_text := Text}} ?= find_view(ViewId, PidText),
        ok ?= arizona_dev_trace:start(Session, ViewId, Page),
        Target = describe_target(ViewId, Text),
        {ok,
            <<"tracing ", Target/binary, ". Raise an event, then call again to read it.\n",
                "[cursor: 0 -- pass as \"since\" to read only newer events]">>}
    else
        {error, page_ended} -> {error, no_view_text(ViewId, PidText, ~"")};
        {error, Message} when is_binary(Message) -> {error, Message};
        {error, Reason} -> {error, fmt("can't trace: ~0tP", [Reason, 40])}
    end.

send_event(Args) ->
    maybe
        {ok, ViewId, PidText} ?= view_args(required, Args),
        {ok, Event} ?= arg(~"event", string, required, Args),
        {ok, Payload} ?= arg(~"payload", object, #{}, Args),
        {ok, Timeout} ?= event_timeout(Args),
        {ok, #{page := Page, pid_text := Text}} ?= find_view(ViewId, PidText),
        Target = describe_target(ViewId, Text),
        %% From before the event: the reason of a process already gone is lost.
        Ref = erlang:monitor(process, Page),
        try arizona_live:send_event(Page, ViewId, Event, Payload, Timeout) of
            {error, _Gone} -> {error, no_view_text(ViewId, undefined, ~"")};
            {Outcome, Ops, Effects} -> sent(Outcome, Target, {{Page, Ref}, ViewId, Ops, Effects})
        catch
            exit:{Reason, {gen_server, call, _}} ->
                {error, no_answer(Reason, is_process_alive(Page), Target, Timeout)}
        after
            true = erlang:demonitor(Ref, [flush])
        end
    end.

event_timeout(Args) ->
    case arg(~"timeout_ms", integer, ?EVENT_MS, Args) of
        {ok, Timeout} when Timeout > ?MAX_EVENT_MS ->
            {error, fmt("timeout_ms can be at most ~b, got: ~b", [?MAX_EVENT_MS, Timeout])};
        Answer ->
            Answer
    end.

%% What is pushed can still end the page: its socket closes on what it can't encode, and
%% the handler may have told the page to end.
sent(Outcome, Target, {Monitored, ViewId, Ops, Effects}) ->
    What = [Target, outcome_text(Outcome, Ops, Effects)],
    try arizona_socket:check_push(ViewId, Ops, Effects) of
        ok ->
            case ended(Monitored) of
                false ->
                    {ok, fmt("~ts ~ts", What)};
                {true, Reason} ->
                    {error, fmt("~ts ~ts~nThen the page ended:~n~ts", What ++ [Reason])}
            end
    catch
        Class:Reason:Stacktrace ->
            {error,
                fmt(
                    "~ts ~ts~nBut it can't be written as JSON, so the page's socket closes and the "
                    "browser connects again:~n~ts",
                    What ++ [arizona_error:format_reason(Class, Reason, Stacktrace)]
                )}
    end.

outcome_text(refused, _Ops, []) ->
    ~"refused the event: an on_event hook halted it, and the handler didn't run.";
outcome_text(refused, Ops, Effects) ->
    [
        ~"refused the event: an on_event hook halted it, and the handler didn't run. It sent:\n",
        arizona_dev_tracer:sent_text(Effects, Ops)
    ];
outcome_text(handled, [], []) ->
    [
        ~"handled the event, which itself sent nothing to the page: no slot shown changed. ",
        ~"What the handler sent its own process (?send) isn't told here."
    ];
outcome_text(handled, Ops, Effects) ->
    [~"handled the event. Sent to the page:\n", arizona_dev_tracer:sent_text(Effects, Ops)].

%% Asked behind what the handler sent its own process. One that is busy again is alive.
ended({Page, Ref}) ->
    try arizona_live:view_state(Page) of
        #{} -> false
    catch
        exit:{_Reason, _} ->
            case is_process_alive(Page) of
                true ->
                    false;
                false ->
                    receive
                        {'DOWN', Ref, process, Page, Reason} ->
                            {true, arizona_dev_tracer:crash_text(Reason)}
                    after infinity -> false
                    end
            end
    end.

no_answer(timeout, true, Target, Timeout) ->
    fmt("no answer from ~ts in ~b ms; the handler goes on", [Target, Timeout]);
no_answer(Reason, _IsAlive, Target, _Timeout) ->
    fmt(
        "the process of ~ts ended before it answered the event. After a crash the browser connects "
        "again and the page starts anew.~n~ts",
        [Target, arizona_dev_tracer:crash_text(Reason)]
    ).

no_view_text(ViewId, PidText, Note) ->
    fmt("no live view ~ts; call view_state with no arguments to list them~ts", [
        describe_target(ViewId, PidText), Note
    ]).

several_text(ViewId, Pids, Note) ->
    fmt("several processes hold view ~tp: ~ts; pass one as \"pid\"~ts", [
        ViewId, lists:join(", ", Pids), Note
    ]).

describe_target(ViewId, undefined) -> fmt("~tp", [ViewId]);
describe_target(ViewId, PidText) -> fmt("~tp in process ~ts", [ViewId, PidText]).

%% A view stuck in a callback may be the very one looked for.
silent_note([]) -> ~"";
silent_note(Silent) -> fmt("~n[busy, did not answer: ~ts]", [lists:join(", ", Silent)]).

summarize_page({Pid, _, [{Id, Handler, _} | Children]}) ->
    fmt("~ts (~ts) in process ~ts~ts~n", [Id, Handler, Pid, summarize_child_views(Children)]).

summarize_child_views([]) ->
    ~"";
summarize_child_views(Children) ->
    fmt(" -- child views: ~ts", [lists:join(", ", [Id || {Id, _, _} <:- Children])]).

%% Bounded: a binding can hold a whole stream or a large map, and an agent pays
%% for every character of it. The cut falls anywhere in the term, so the keys
%% trail it, naming the argument that reads one of them with more room.
read_view(Pid, {ViewId, Handler, Bindings}, undefined, Note) ->
    {ok,
        fmt(
            "view ~ts (~ts) in process ~ts bindings:~n~ts~n"
            "[keys: ~ts -- pass one as \"key\"]~ts",
            [ViewId, Handler, Pid, format_term(Bindings, 4_000), format_keys(Bindings), Note]
        )};
read_view(Pid, {ViewId, Handler, Bindings}, Key, Note) ->
    case [Value || K := Value <- Bindings, term_text(K) =:= Key] of
        [Value | _] ->
            {ok,
                fmt("view ~ts (~ts) in process ~ts binding ~ts:~n~ts~ts", [
                    ViewId, Handler, Pid, Key, format_term(Value, 20_000), Note
                ])};
        [] ->
            {error,
                fmt("view ~ts in process ~ts has no binding ~ts; it has: ~ts~ts", [
                    ViewId, Pid, Key, format_keys(Bindings), Note
                ])}
    end.

format_term(Term, Limit) ->
    fmt("~tp", [Term], [{chars_limit, Limit}]).

format_keys(Bindings) ->
    Keys = fmt("~ts", [lists:join(", ", lists:sort([term_text(K) || K := _ <- Bindings]))]),
    case string:slice(Keys, 0, 2_000) of
        Keys -> Keys;
        Start -> fmt("~ts... (~b in all)", [Start, map_size(Bindings)])
    end.

%% A binding key or a view id as it is listed, which is also what the arguments take,
%% for one that is neither an atom nor text too.
term_text(Term) when is_atom(Term) -> atom_to_binary(Term);
term_text(Term) -> fmt("~0tp", [Term]).

view_id_text(ViewId) when is_binary(ViewId) -> ViewId;
view_id_text(ViewId) -> term_text(ViewId).

%% The live pages as `{PidText, Pid, [Root | Children]}`, and the live processes that gave no
%% answer. With a pid only that process is asked. It is compared as text, so one that
%% names no process simply matches none.
live_pages(PidText) ->
    Pids = [
        {Text, Pid}
     || Pid <- erlang:processes(),
        is_live(Pid),
        Text <- [fmt("~p", [Pid])],
        PidText =:= undefined orelse PidText =:= Text
    ],
    %% All at once, as each busy one takes the call's whole timeout.
    Asked = [
        {Text, Pid, spawn_monitor(fun() -> exit({views, ask_views(Pid)}) end)}
     || {Text, Pid} <:- Pids
    ],
    Answers = [
        {Text, Pid,
            receive
                {'DOWN', Ref, process, Asker, {views, Answer}} -> Answer;
                {'DOWN', Ref, process, Asker, _Killed} -> gone
            after infinity -> gone
            end}
     || {Text, Pid, {Asker, Ref}} <:- Asked
    ],
    {
        [{Text, Pid, Views} || {Text, Pid, {ok, Views}} <- Answers],
        [Text || {Text, _, silent} <- Answers]
    }.

is_live(Pid) ->
    case erlang:process_info(Pid, dictionary) of
        {dictionary, Dict} ->
            {'$initial_call', {arizona_live, init, 1}} =:= lists:keyfind('$initial_call', 1, Dict);
        undefined ->
            false
    end.

%% A scan races every process it inspects: one can exit before the read, or not have
%% mounted yet and hold no `id`. Neither is worth failing the whole listing for. One
%% busy in a long callback does not answer within the call's timeout, and is told apart.
ask_views(Pid) ->
    try
        %% The view id is the root's `id` binding. `arizona_live` has no
        %% reason to know this tool addresses views by it, so the lookup
        %% belongs here rather than in its reply.
        #{handler := Handler, bindings := #{id := Id} = Bindings, views := Views} =
            arizona_live:view_state(Pid),
        Children = [
            {view_id_text(ChildId), H, B}
         || ChildId := #{handler := H, bindings := B} <- Views
        ],
        {ok, [{view_id_text(Id), Handler, Bindings} | lists:sort(Children)]}
    catch
        exit:{timeout, _} -> silent;
        _:_ -> gone
    end.

app_info() ->
    Vsn =
        case application:get_key(arizona, vsn) of
            {ok, V} -> V;
            undefined -> "unknown"
        end,
    fmt("arizona ~s, OTP ~s, node ~p, ~p processes", [
        Vsn, erlang:system_info(otp_release), node(), erlang:system_info(process_count)
    ]).

%% Render a stateful handler (mount + render) or a stateless template module,
%% guarded so a bad module/binding answers in-band rather than crashing.
render_component(Module, BindingsJson) ->
    case module_kind(Module) of
        other ->
            {error, not_renderable(Module)};
        Kind ->
            try
                {ok, iolist_to_binary(render_html(Kind, Module, to_atom_bindings(BindingsJson)))}
            catch
                Class:Reason:Stacktrace ->
                    {error, <<"render failed: ", (crash_text(Class, Reason, Stacktrace))/binary>>}
            end
    end.

render_route(Args) ->
    maybe
        {ok, Path} ?= arg(~"path", string, required, Args),
        {ok, Headers} ?= arg(~"headers", object, #{}, Args),
        {ok, Cookies} ?= arg(~"cookies", object, #{}, Args),
        {ok, Visitor, Listeners} ?= visitor_args(Args),
        Asked = Visitor#{path => Path, headers => Headers, cookies => Cookies},
        arizona_dev_apart:run([~"asking ", Path], ?APART_MS, fun() ->
            arizona_dev_page:get(Asked, Listeners)
        end)
    end.

check_pages(#{~"path" := _}) ->
    {error, ~"check_pages takes paths, a list"};
check_pages(Args) ->
    maybe
        {ok, Paths} ?= arg(~"paths", strings, all, Args),
        {ok, Visitor, Listeners} ?= visitor_args(Args),
        arizona_dev_check:pages(Visitor, Listeners, Paths)
    end.

%% Who asks, and where.
visitor_args(Args) ->
    maybe
        {ok, Session} ?= arg(~"session", object, #{}, Args),
        {ok, Name} ?= arg(~"listener", string, undefined, Args),
        {ok, Scheme} ?= scheme(Args),
        {ok, Listeners} ?= listeners(Name),
        {ok, #{session => Session, scheme => Scheme}, Listeners}
    end.

scheme(#{~"scheme" := ~"https"}) -> {ok, https};
scheme(#{~"scheme" := ~"http"}) -> {ok, http};
scheme(#{~"scheme" := Other}) -> {error, fmt("scheme must be http or https, got: ~tp", [Other])};
scheme(#{}) -> {ok, http}.

listeners(Name) ->
    All = lists:sort(maps:to_list(arizona_server_registry:listeners())),
    case [Listener || {N, _} = Listener <:- All, Name =:= undefined orelse term_text(N) =:= Name] of
        [] when All =:= [] ->
            {error, ~"(no listeners running)"};
        [] ->
            {error,
                fmt("no listener ~ts; running: ~ts", [
                    Name, lists:join(", ", [term_text(N) || {N, _} <:- All])
                ])};
        Listeners ->
            {ok, Listeners}
    end.

explain_template(#{~"module" := _, ~"view_id" := _}) ->
    {error, ~"give a module or a view_id, not both"};
explain_template(#{~"view_id" := _, ~"bindings" := _}) ->
    {error, ~"a live view is explained with the bindings it has; bindings needs a module"};
explain_template(#{~"view_id" := _} = Args) ->
    maybe
        {ok, ViewId, PidText} ?= view_args(required, Args),
        {ok, #{page := Page, pid_text := Text, view := {_, Handler, Bindings}}} ?=
            find_view(ViewId, PidText),
        Render = fun(B) -> arizona_stateful:call_render(Handler, B) end,
        explain(describe_target(ViewId, Text), Page, fun() -> {view, Render, Bindings} end)
    end;
explain_template(#{~"pid" := _}) ->
    {error, ~"pid needs a view_id"};
explain_template(Args) ->
    maybe
        {ok, Json} ?= arg(~"bindings", object, #{}, Args),
        with_module(Args, fun(Module) -> explain_module(module_kind(Module), Module, Json) end)
    end.

explain_module(other, Module, _Json) ->
    {error, not_renderable(Module)};
explain_module(stateful, Module, Json) ->
    explain(atom_to_binary(Module), undefined, fun() ->
        {Bindings, _Resets} = arizona_stateful:call_mount(Module, to_atom_bindings(Json)),
        {view, fun(B) -> arizona_stateful:call_render(Module, B) end, Bindings}
    end);
explain_module(stateless, Module, Json) ->
    explain(atom_to_binary(Module), undefined, fun() ->
        {component, fun Module:render/1, to_atom_bindings(Json)}
    end).

%% A live view is rendered with what `?connected` and its like say in its page.
explain(Target, undefined, What) ->
    arizona_dev_apart:run([~"explaining ", Target], ?APART_MS, fun() ->
        explained(Target, What)
    end);
explain(Target, Page, What) ->
    arizona_dev_apart:run([~"explaining ", Target], ?APART_MS, fun() ->
        arizona_utf8:with_connection(Page, fun() -> explained(Target, What) end)
    end).

explained(Target, What) ->
    try
        {Kind, Render, Bindings} = What(),
        Text = arizona_dev_template:explain(Kind, Render, Bindings),
        {ok, <<"template of ", Target/binary, ", slot by slot:\n", Text/binary>>}
    catch
        Class:Reason:Stacktrace ->
            {error, <<"render failed: ", (crash_text(Class, Reason, Stacktrace))/binary>>}
    end.

not_renderable(Module) ->
    fmt("~p is not a renderable component (no mount/1 or render/1)", [Module]).

render_html(stateful, Module, Bindings) ->
    arizona_render:render_to_iolist(Module, #{bindings => Bindings});
render_html(stateless, Module, Bindings) ->
    arizona_render:render_to_iolist(Module:render(Bindings)).

%% --------------------------------------------------------------------
%% Internal functions -- helpers
%% --------------------------------------------------------------------

module_arg_schema() ->
    #{type => ~"object", properties => #{module => #{type => ~"string"}}, required => [~"module"]}.

module_function_arg_schema() ->
    #{
        type => ~"object",
        properties => #{module => #{type => ~"string"}, function => #{type => ~"string"}},
        required => [~"module"]
    }.

%% Resolve the `module` argument to a loaded module, then run `Fun`. A missing
%% or mistyped argument, or a name that is no module on the code path, answers
%% in-band rather than crashing.
with_module(Args, Fun) ->
    maybe
        {ok, ModBin} ?= arg(~"module", string, required, Args),
        {ok, Module} ?= known_module(ModBin),
        Fun(Module)
    end.

%% As `with_module/2`, also handing `Fun` the optional `function` argument
%% (`undefined` when absent).
with_module_function(Args, Fun) ->
    maybe
        {ok, FnBin} ?= arg(~"function", string, undefined, Args),
        with_module(Args, fun(Module) -> Fun(Module, FnBin) end)
    end.

known_module(ModBin) ->
    case module_name(ModBin) of
        {ok, Module} ->
            case code:ensure_loaded(Module) of
                {module, Module} -> {ok, Module};
                {error, Reason} -> {error, fmt("module not loaded: ~ts (~p)", [ModBin, Reason])}
            end;
        error ->
            {error, fmt("unknown module: ~ts", [ModBin])}
    end.

%% A module nothing has mentioned yet has no atom, though its beam is on the code
%% path. Only a name found there becomes one, so a typo still mints none.
module_name(ModBin) ->
    case to_existing_atom(ModBin) of
        {ok, Module} ->
            {ok, Module};
        error ->
            Name = unicode:characters_to_list(ModBin),
            case lists:keymember(Name, 1, code:all_available()) of
                true -> {ok, binary_to_atom(ModBin)};
                false -> error
            end
    end.

%% Read a tool argument of the JSON type its schema advertises. The input
%% schema is advice to the client, not a check the transport runs, so an
%% argument can arrive missing or as any JSON value; naming it in-band tells the
%% agent what to fix, where a crash answers an opaque -32603. `IfAbsent` is
%% `required` or the value an omitted optional argument takes.
arg(Key, Type, IfAbsent, Args) ->
    case Args of
        #{Key := Value} ->
            case is_type(Type, Value) of
                true -> {ok, Value};
                false -> {error, fmt("~ts must be ~ts, got: ~tp", [Key, type_name(Type), Value])}
            end;
        #{} when IfAbsent =:= required ->
            {error, fmt("missing required argument: ~ts", [Key])};
        #{} ->
            {ok, IfAbsent}
    end.

is_type(string, Value) -> is_binary(Value);
is_type(strings, Value) -> is_list(Value) andalso lists:all(fun is_binary/1, Value);
is_type(object, Value) -> is_map(Value);
is_type(integer, Value) -> is_integer(Value) andalso Value >= 0;
is_type(boolean, Value) -> is_boolean(Value).

type_name(string) -> ~"a string";
type_name(strings) -> ~"a list of strings";
type_name(object) -> ~"an object";
type_name(integer) -> ~"a non-negative integer";
type_name(boolean) -> ~"a boolean".

%% Resolve a binary to an already-known atom. Returns `error` for an unknown name
%% rather than minting an atom from agent input (atom-table safety).
to_existing_atom(Bin) ->
    try
        {ok, binary_to_existing_atom(Bin, utf8)}
    catch
        error:badarg -> error
    end.

outcome({ok, Reply}, State) ->
    {reply, Reply, State};
outcome({error, Message}, State) ->
    {error, Message, State}.

%% `stateful` if it carries the behaviour or exports `mount/1`; `stateless` if it
%% exports `render/1` but no `mount/1`; otherwise `other` (not a component).
module_kind(Module) ->
    Exports = Module:module_info(exports),
    case
        lists:member(arizona_stateful, behaviours(Module)) orelse lists:member({mount, 1}, Exports)
    of
        true ->
            stateful;
        false ->
            case lists:member({render, 1}, Exports) of
                true -> stateless;
                false -> other
            end
    end.

%% The `behaviour` attribute reads as a list-of-lists, so flatten it.
behaviours(Module) ->
    lists:append(proplists:get_all_values(behaviour, Module:module_info(attributes))).

module_exports(Module) ->
    [{F, A} || {F, A} <- Module:module_info(exports), F =/= module_info].

source_file(Module) ->
    case proplists:get_value(source, Module:module_info(compile)) of
        undefined -> ~"(source unknown)";
        Source -> list_to_binary(Source)
    end.

function_location(Module, Fn) ->
    Source = source_file(Module),
    case function_lines(Module, Fn) of
        [] -> fmt("~ts (no line info for ~p)", [Source, Fn]);
        Lines -> iolist_to_binary([Source, $\n, lists:join($\n, Lines)])
    end.

function_lines(Module, Fn) ->
    case code:get_doc(Module) of
        {ok, {docs_v1, _, _, _, _, _, Docs}} ->
            [
                fmt("  ~p/~p at line ~p", [F, A, doc_line(Anno)])
             || {{function, F, A}, Anno, _, _, _} <- Docs, F =:= Fn
            ];
        {error, _} ->
            []
    end.

%% Doc-chunk annotations are `{Line, Col}` tuples in this build (older/other
%% producers use a `#{line => _}` map or a bare integer); normalize them all.
doc_line(#{line := Line}) -> Line;
doc_line({Line, _Col}) -> Line;
doc_line(Line) when is_integer(Line) -> Line;
doc_line(_) -> undefined.

module_docs(Module) ->
    %% docs_v1 = {docs_v1, Anno, Lang, Format, ModuleDoc, Meta, Docs}.
    case code:get_doc(Module) of
        {ok, {docs_v1, _, _, _, ModuleDoc, _, _}} -> doc_text(ModuleDoc);
        {error, Reason} -> fmt("no docs: ~tp", [Reason])
    end.

function_docs(Module, Fn) ->
    case code:get_doc(Module) of
        {ok, {docs_v1, _, _, _, _, _, Docs}} ->
            case [doc_text(Doc) || {{function, F, _A}, _, _, Doc, _} <- Docs, F =:= Fn] of
                [] -> ~"(no documentation for that function)";
                Texts -> iolist_to_binary(lists:join(~"\n\n", Texts))
            end;
        {error, Reason} ->
            fmt("no docs: ~tp", [Reason])
    end.

doc_text(#{<<"en">> := Doc}) -> Doc;
doc_text(_) -> ~"(no documentation)".

%% Convert a JSON bindings object (binary keys) to the atom keys an Arizona
%% handler reads. `binary_to_existing_atom` keeps an agent from leaking atoms; an
%% unseen key surfaces as an in-band error via the caller's try/catch.
to_atom_bindings(Map) ->
    maps:fold(
        fun(Key, Value, Acc) ->
            try
                Acc#{binary_to_existing_atom(Key, utf8) => Value}
            catch
                error:badarg -> error({unknown_binding_key, Key})
            end
        end,
        #{},
        Map
    ).

%% Scan/parse/eval the code against the session's persistent bindings. Any
%% failure (parse or runtime) comes back as an in-band error, never a crash.
%% `Code` arrives as a UTF-8 binary from JSON, so it is decoded to codepoints
%% before scanning: `binary_to_list/1` would hand `erl_scan` the raw bytes, and
%% every non-ASCII character in a string literal would be double-encoded
%% (`byte_size(~"Diário")` answering 9 rather than 7).
eval_code(Code, Bindings) ->
    try
        {ok, Tokens, _} = erl_scan:string(ensure_dot(unicode:characters_to_list(Code, utf8))),
        {ok, Exprs} = erl_parse:parse_exprs(Tokens),
        Exprs
    of
        Parsed -> eval_exprs(Parsed, Bindings)
    catch
        Class:Reason -> {error, fmt("~p: ~tp", [Class, Reason])}
    end.

eval_exprs(Exprs, Bindings) ->
    try
        {value, Value, NewBindings} = erl_eval:exprs(Exprs, Bindings),
        {ok, Value, NewBindings}
    catch
        Class:Reason:Stacktrace -> {error, crash_text(Class, Reason, Stacktrace)}
    end.

%% The reason as it is, ahead of the report: it names the template line of a failing
%% slot, which no stack frame may hold.
crash_text(Class, Reason, Stacktrace) ->
    Report = arizona_error:format_text(Class, Reason, Stacktrace),
    fmt("~p: ~tp~n~n~ts", [Class, Reason, Report]).

ensure_dot(Str) ->
    case lists:reverse(string:trim(Str)) of
        [$. | _] -> Str;
        _ -> Str ++ "."
    end.

format_value(Value) ->
    fmt("~tp", [Value]).

%% `io_lib:format/2` returns codepoints; encode them as UTF-8. `iolist_to_binary/1`
%% would read each codepoint as a byte, so a term printing as `á` (codepoint 225)
%% became the lone byte `0xE1` -- not valid UTF-8, which `json:encode/1` rejects
%% on the response path, tearing down the connection instead of answering.
%%
%% `unicode:characters_to_binary/1` answers an `{error, _, _}` tuple rather than
%% raising on chardata it cannot encode -- only reachable through a `~ts` whose
%% argument is a malformed chardata list, never through `~tp` or a binary. Fail
%% loudly on it: the MCP transport answers a crash with an in-band `-32603`,
%% while the tuple itself would flow on as if it were the formatted text.
fmt(Format, Args) ->
    fmt(Format, Args, []).

fmt(Format, Args, Opts) ->
    case unicode:characters_to_binary(io_lib:format(Format, Args, Opts)) of
        Bin when is_binary(Bin) -> Bin;
        Error -> error({format_not_encodable, Format, Error})
    end.
