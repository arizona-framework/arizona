-module(arizona_static).
-moduledoc """
Offline static-site generation: render route-level handlers to HTML files.

After the request/transport decoupling, `arizona_render:render_view_to_iolist/2`
renders a handler to HTML with no server, live process, or WebSocket. This
module is the thin batch/file layer over it: mount a handler, render it, and
write the result to disk.

`generate/2,3` renders a list of specs under a base output directory and returns
`{Written, Failed}`: the paths written and `{Spec, Failure}` for any spec that
failed (one failing page does not stop the rest). `generate/3` also takes a
`DefaultOpts` map that each spec's own options override (key-wise), so a shared
layout need not be repeated per page:

```erlang
{Written, Failed} = arizona_static:generate(~"_site", [
    {home_page, ~"index.html"},
    {about_page, ~"about/index.html", #{bindings => #{title => ~"About"}}}
], #{layouts => [{site_layout, render}]}).
```

## Options

`opts()` (per spec, and the `DefaultOpts`) is the offline-relevant subset of
`t:arizona_live:route_opts/0`: `bindings`, `on_mount`, and `layouts`.
`middlewares` does not apply offline (there is no request), nor does `on_event` (a
generated page sends no event); any extra keys are ignored, so a route's opts map
can be pasted in. A spec's own options override `DefaultOpts` key-wise (a map value
like `bindings` is replaced, not deep-merged).

## Collections

A spec whose second element is a map renders one page per file of a directory,
through one handler:

```erlang
arizona_static:generate(~"_site", [
    {home_page, ~"index.html"},
    {docs_page, #{
        dir => {priv_dir, my_app, ~"pages"},
        match => ~"docs/**/*.md",
        load => {my_markdown, load}
    }}
]).
```

- `dir` -- the directory holding the files (required): a path, or
  `{priv_dir, App, Path}` for one in an application's `priv`, as in an `asset`
  route
- `match` -- a `filelib:wildcard/2` pattern below `dir` (required). Only regular
  files count, and a name starting with a dot, a directory's too, is skipped
- `load` -- a `{Module, Function}` or a fun taking a file's path (a binary, `dir`
  included) and returning the page's bindings (required). The file's format is
  the loader's business: `arizona_static` never reads the file

Where a page is written follows from its file's path below `dir`:
`docs/forms.md` becomes `docs/forms/index.html`, and `docs/index.md` becomes
`docs/index.html`. Two files naming one page (`docs/forms.md` and
`docs/forms/index.md`) are a failure, and neither is written.

Each page mounts with the spec's `bindings`, overridden by what `load`
returned, plus two keys of its own that override both:

- `path` -- the page's URL path from the root of the site, percent-encoded
  (`~"/docs/forms/"`)
- `pages` -- the loaded bindings, `path` included, of every page of the
  collection in file path order, the page itself among them: what a navigation
  is built from. A file that failed to load is left out

## Failures

A spec that fails -- a `mount`/`render` crash, a non-map `Opts` in a 3-tuple
spec, a collection's `load` crash, or a write error (a
`filelib:ensure_dir`/`file:write_file` `{error, _}`) -- is collected in `Failed`
rather than stopping the batch; the caller decides what is fatal. A
structurally-malformed spec (not a 2- or 3-tuple, or a collection with no `dir`,
`match` or `load`) still crashes -- that's a caller bug, not a per-page failure.

A page whose file an earlier spec of the batch wrote is a failure too,
`{error, {already_written, Filename}}`, and leaves that file as it is.

A failing page of a collection is reported as `{Handler, Outfile, Opts}`, the
spec that would have written that page, `Opts` being the collection's own. Files
naming one page are reported once, as `{error, {duplicate_outfile, Files}}`. A
`dir` that cannot be read (`{error, enoent}`), an unknown `App`
(`{error, bad_name}`), or a `match` that is no pattern, is absolute or has a
`..` (`{error, {unsafe_match, Match}}`) fails the collection itself, reported as
it was given.

A crash is collected as the whole exception, `{Class, Reason, Stacktrace}` (see
`t:failure/0`), so one bad page in a 200-page build still says *where* it broke
-- the `{arizona_loc, {Module, Line}, _}` wrapper `arizona_render` attaches
included. A write error keeps the `file` module's own `{error, Reason}`, which
the tuple size tells apart from a crash.

Every entry is a `{Spec, Failure}` pair whatever the spec's arity, so report them
by matching that pair and dispatching on the failure -- match the *spec* shape or
one failure kind and the report silently drops every 3-tuple spec or write error
it does not match:

```erlang
{_Written, Failed} = arizona_static:generate(~"_site", Specs),
[report(Spec, Failure) || {Spec, Failure} <:- Failed].

%% `element(2, Spec)` is the Outfile in both `{Handler, Outfile}` and
%% `{Handler, Outfile, Opts}`, or the map of a collection whose `dir` is unreadable.
report(Spec, {Class, Reason, Stacktrace}) ->
    io:format("~tp: ~ts~n", [
        element(2, Spec), erl_error:format_exception(Class, Reason, Stacktrace)
    ]);
report(Spec, {error, Reason}) ->
    io:format("~tp: ~tp~n", [element(2, Spec), Reason]).
```

## Client commands on a static page

A page served as plain files has no server to send events to, but every command
that runs in the browser still works -- `?local` updates, toggles, dialogs, view
transitions, Picture-in-Picture, `copy_to_clipboard`. The layout loads the static
client and calls its `start()` instead of `connect('/ws')`:

```html
<script type="module">
  import { start } from '/arizona-static.min.js';
  start();
</script>
```

A data value under an `az-*` name is never run as a command, so the client only
delegates the event names proven to hold one, exactly as the live socket's
connect frame does. `generate/2,3` therefore hands those names to each page --
the compile-time names of the handler, its layouts and every module
rendered into the page, plus the names whose command was built at render time --
through its render target's optional `embed_attrs/2` callback, an empty set too
(a target without the callback has no client to read them and gets nothing). An
`?html` page embeds them as `<script type="application/json" id="arizona-attrs">`, its body's
last child: before the `</body>` that ends the document (only its last bytes are read, so a
`</body>` earlier in the page never moves it), or after a document that ends otherwise, which the
HTML parser moves into the body. A `?json` document is
written as rendered, its client handed the names by `start({attrs})`. A
`push_event` has no server to reach and is dropped with a warning.

## Navigation

An `az_navigate` link (or `az_patch`, or an `arizona_js:navigate/1,2`,
`patch/1,2` command) to another generated page swaps that page's view in without
a load: the client fetches the file and replaces the view, so what the layout
holds stays as it is -- a playing video, an open menu, a scrolled sidebar. The
title, the `<meta name>`, `<meta property>` and `<meta itemprop>` tags, the
canonical, `alternate`, `prev` and `next` links and the JSON scripts in the head
become the new page's. A link's `az_transition` runs when it is followed, and not
again on Back or Forward.

The page is loaded as usual whenever a swap could show something a load would
not:

- its layouts rendered anything different around the view -- a menu that marks
  the current page does, unless CSS or a hook marks it instead. `generate/2,3`
  hands each page a hash of that markup, the `<head>` left out, through its render
  target's optional `embed_static_page/2` callback
- anything else in its `<head>` is different: a script, a style, an icon. The first
  page's is read as the client starts, so a script that adds any element to it
  before that makes every page load, and so does a tracking pixel (an `<img>` in a
  `<noscript>`) with a title, meta or link after it
- its root element is not written in the handler's `render/1` but returned by a
  helper, which leaves it without the `az-view` the client swaps by
- its view holds a script, which only a load would run
- the answer is not a `200` HTML page: a redirect, a 404 page, a download
- the host sent it with another `Content-Security-Policy` or `Permissions-Policy`
  header than the first page, whose policy stays in force over every swap, or the
  first page's cannot be read again
- the browser has no Navigation API

A script the layout loads runs once, on the first page: set up what a page's
view needs in an `az-hook`, whose `mounted()` runs for every page.

## Caveats

Generated pages are SSR HTML. The client `<script>` lives in your layout, not
here. The output carries the usual `az-view` / `id` markers, which the static
client uses to find a `?local`'s view. A page whose root
element carries `az-nodiff` drops the per-slot `az` attributes and comment
markers from every template nested in it. Three things keep theirs: an element
holding a content `?local` (the client's address for it), templates built inside
a fun other than an `?each` callback, and `?stateful`/`?stateless` children,
which are compiled separately. `generate/2,3` writes
files but does not clean `OutDir`, so a page removed from `Specs` leaves its
previously generated file behind.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([generate/2]).
-export([generate/3]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

-ignore_xref([generate/2]).
-ignore_xref([generate/3]).

%% --------------------------------------------------------------------
%% Types exports
%% --------------------------------------------------------------------

-export_type([spec/0]).
-export_type([collection/0]).
-export_type([loader/0]).
-export_type([opts/0]).
-export_type([failure/0]).

%% --------------------------------------------------------------------
%% Types definitions
%% --------------------------------------------------------------------

-nominal opts() :: #{
    bindings => arizona_template:bindings(),
    on_mount => arizona_live:on_mount(),
    layouts => [arizona_render:layout()]
}.

%% Takes a file's path and returns the bindings of the page it becomes.
-nominal loader() ::
    {module(), atom()}
    | fun((File :: binary()) -> arizona_template:bindings()).

%% One page per file of `dir` that `match` selects.
-nominal collection() :: #{
    dir := file:filename_all() | {priv_dir, atom(), file:filename_all()},
    match := unicode:chardata(),
    load := loader()
}.

%% `Outfile` is relative to the `generate/2,3` `OutDir`.
-nominal spec() ::
    {module(), file:filename_all() | collection()}
    | {module(), file:filename_all() | collection(), opts()}.

%% Why one spec did not produce a file. The 3-tuple is a raised exception kept
%% whole (an `erlang:raise/3`-shaped triple, so a caller can re-raise or hand it
%% to `erl_error:format_exception/3`); the 2-tuple is an error returned rather
%% than raised: the `file` module's, or a collection's `duplicate_outfile`. The
%% shapes are distinguishable by size, which a bare reason was not.
-nominal failure() ::
    {Class :: error | exit | throw, Reason :: term(), Stacktrace :: [tuple()]}
    | {error, Reason :: term()}.

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
Equivalent to `generate(OutDir, Specs, #{})`.
""".
-spec generate(OutDir, Specs) -> {Written, Failed} when
    OutDir :: file:filename_all(),
    Specs :: [spec()],
    Written :: [file:filename_all()],
    Failed :: [{spec(), failure()}].
generate(OutDir, Specs) ->
    generate(OutDir, Specs, #{}).

-doc """
Renders each spec under `OutDir`, writes the HTML files, and returns
`{Written, Failed}` -- the paths written (in `Specs` order) and
`{Spec, t:failure/0}` for any spec that failed. A failing spec is collected
rather than stopping the batch; the caller decides what is fatal.

A spec is `{Handler, Outfile}` or `{Handler, Outfile, Opts}`, where `Outfile`
is joined onto `OutDir` (an absolute `Outfile` bypasses `OutDir`, per standard
`filename:join` behavior, and `..` segments are honoured too, so `~"../x.html"`
lands beside `OutDir`; `Outfile` is the caller's own path, not untrusted input)
and parent directories are created as needed. A `t:collection/0` in place of
`Outfile` renders one page per file (see "Collections" above). A spec's own
`Opts` override `DefaultOpts` key-wise.
""".
-spec generate(OutDir, Specs, DefaultOpts) -> {Written, Failed} when
    OutDir :: file:filename_all(),
    Specs :: [spec()],
    DefaultOpts :: opts(),
    Written :: [file:filename_all()],
    Failed :: [{spec(), failure()}].
generate(OutDir, Specs, DefaultOpts) when is_list(Specs), is_map(DefaultOpts) ->
    {Written, Failed, _Places} = lists:foldl(
        fun(Spec, Acc) ->
            lists:foldl(
                fun(Page, PageAcc) -> generate_page(OutDir, Page, PageAcc) end,
                Acc,
                spec_pages(DefaultOpts, Spec)
            )
        end,
        {[], [], #{}},
        Specs
    ),
    {lists:reverse(Written), lists:reverse(Failed)}.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

%% The pages of a spec, each `{page, Spec, OptsFun}` or already `{failed, Spec, Failure}`.
spec_pages(DefaultOpts, {Handler, Collection} = Spec) when is_map(Collection) ->
    collection_pages(DefaultOpts, Spec, Handler, Collection, #{});
spec_pages(DefaultOpts, {Handler, Collection, Opts} = Spec) when is_map(Collection) ->
    collection_pages(DefaultOpts, Spec, Handler, Collection, Opts);
spec_pages(DefaultOpts, {_Handler, _Outfile} = Spec) ->
    [{page, Spec, fun() -> DefaultOpts end}];
spec_pages(DefaultOpts, {_Handler, _Outfile, Opts} = Spec) ->
    [{page, Spec, fun() -> maps:merge(DefaultOpts, Opts) end}].

%% Every file is loaded before any page renders, since each page is handed all of them.
collection_pages(DefaultOpts, Spec, Handler, Collection, Opts) ->
    #{dir := Source, match := Match, load := Load} = Collection,
    try collection_files(Source, Match) of
        {ok, Dir, Files} ->
            ByOutfile = maps:groups_from_list(fun outfile/1, Files),
            %% Each group keeps the files' order, so sorting the groups restores it.
            Loaded = [load_page(Load, Dir, G) || G <- lists:sort(maps:values(ByOutfile))],
            Pages = [Page || {ok, _Outfile, Page} <- Loaded],
            [loaded_page(DefaultOpts, Handler, Opts, Result, Pages) || Result <- Loaded];
        {error, _Reason} = Error ->
            [{failed, Spec, Error}]
    catch
        Class:Reason:Stacktrace ->
            [{failed, Spec, {Class, Reason, Stacktrace}}]
    end.

%% The files' paths relative to the directory, sorted: a wildcard's own order is per
%% directory level.
collection_files(Source, Match0) ->
    Match = native_list(Match0),
    maybe
        ok ?= check_match(Match),
        {ok, Dir} ?= collection_dir(Source),
        {ok, _Names} ?= file:list_dir(Dir),
        Files = [
            native_binary(Name)
         || Name <- filelib:wildcard(Match, native_list(Dir)), not hidden(Name)
        ],
        {ok, Dir, lists:sort([F || F <- Files, filelib:is_regular(filename:join(Dir, F))])}
    end.

%% A match outside the directory would name a page outside `OutDir`.
check_match(Match) ->
    case filename:pathtype(Match) =:= relative andalso not has_parent(Match) of
        true -> ok;
        false -> {error, {unsafe_match, Match}}
    end.

has_parent(Path) ->
    lists:member("..", filename:split(Path)).

hidden(Name) ->
    lists:any(fun(Segment) -> hd(Segment) =:= $. end, filename:split(Name)).

collection_dir({priv_dir, App, Path}) ->
    case code:priv_dir(App) of
        {error, bad_name} = Error -> Error;
        PrivDir -> {ok, native_binary(filename:join(PrivDir, Path))}
    end;
collection_dir(Dir) ->
    {ok, native_binary(Dir)}.

%% A file name is a list of the characters its bytes hold in the node's file name
%% encoding, which is Latin-1 under `LC_ALL=C`; as a binary it is those bytes.
native_binary(Name) when is_binary(Name) ->
    Name;
native_binary(Name) ->
    unicode:characters_to_binary(Name, unicode, file:native_name_encoding()).

native_list(Name) ->
    unicode:characters_to_list(Name, file:native_name_encoding()).

load_page(Load, Dir, [File]) ->
    Outfile = outfile(File),
    try
        Bindings = call_loader(Load, filename:join(Dir, File)),
        {ok, Outfile, Bindings#{path => url_path(File)}}
    catch
        Class:Reason:Stacktrace ->
            {failed, Outfile, {Class, Reason, Stacktrace}}
    end;
load_page(_Load, _Dir, [File | _] = Files) ->
    {failed, outfile(File), {error, {duplicate_outfile, Files}}}.

call_loader({Module, Function}, File) -> Module:Function(File);
call_loader(Fun, File) -> Fun(File).

loaded_page(DefaultOpts, Handler, Opts, {ok, Outfile, Page}, Pages) ->
    {page, {Handler, Outfile, Opts}, fun() ->
        PageOpts = maps:merge(DefaultOpts, Opts),
        Shared = maps:get(bindings, PageOpts, #{}),
        PageOpts#{bindings => maps:merge(Shared, Page#{pages => Pages})}
    end};
loaded_page(_DefaultOpts, Handler, Opts, {failed, Outfile, Failure}, _Pages) ->
    {failed, {Handler, Outfile, Opts}, Failure}.

%% `docs/forms.md` is the page `docs/forms/`, and `docs/index.md` the page `docs/`.
page_segments(File) ->
    Segments = filename:split(filename:rootname(File)),
    case lists:last(Segments) of
        ~"index" -> lists:droplast(Segments);
        _Name -> Segments
    end.

outfile(File) ->
    filename:join(page_segments(File) ++ [~"index.html"]).

url_path(File) ->
    iolist_to_binary([$/, [[uri_string:quote(Segment), $/] || Segment <- page_segments(File)]]).

%% A raised failure is collected WHOLE -- class, reason, and stacktrace -- so one
%% bad page in a large batch still says what failed and where (including the
%% `{arizona_loc, {Module, Line}, _}` wrapper `arizona_render` attaches). The
%% batch does not stop either way; the 3-tuple also tells a raise apart from a
%% write error's `{error, Reason}`, which the bare-reason shape could not. The
%% opts merge (`OptsFun`) runs inside the `try` too: a non-map `Opts` is one bad page,
%% and raised outside it would abort the batch and lose the paths already written.
generate_page(_OutDir, {failed, Spec, Failure}, {Written, Failed, Places}) ->
    {Written, [{Spec, Failure} | Failed], Places};
generate_page(OutDir, {page, Spec, OptsFun}, {Written, Failed, Places}) ->
    try
        Filename = filename:join(OutDir, element(2, Spec)),
        maybe
            Place = place(Filename),
            ok ?= check_unwritten(Filename, Place, Places),
            ok ?= generate_one(element(1, Spec), Filename, OptsFun()),
            {ok, Filename, Place}
        end
    of
        {ok, File, Taken} -> {[File | Written], Failed, Places#{Taken => true}};
        {error, _Reason} = Error -> {Written, [{Spec, Error} | Failed], Places}
    catch
        Class:Reason:Stacktrace ->
            {Written, [{Spec, {Class, Reason, Stacktrace}} | Failed], Places}
    end.

%% A second page for one file would replace the first and still count as written.
check_unwritten(Filename, Place, Places) when is_map_key(Place, Places) ->
    {error, {already_written, Filename}};
check_unwritten(_Filename, _Place, _Places) ->
    ok.

%% One spelling for every path to a file: absolute, with no `.` or `..` left.
place(Filename) ->
    Segments = filename:split(filename:absname(native_binary(Filename))),
    lists:foldl(
        fun
            (~".", Above) -> Above;
            (~"..", [Root]) -> [Root];
            (~"..", [_Dir | Above]) -> Above;
            (Segment, Above) -> [Segment | Above]
        end,
        [],
        Segments
    ).

generate_one(Handler, Filename, Opts) when is_atom(Handler), is_map(Opts) ->
    maybe
        RenderOpts = maps:with([bindings, on_mount, layouts], Opts),
        Content = render(Handler, RenderOpts),
        ok ?= filelib:ensure_dir(Filename),
        ok ?= file:write_file(Filename, Content),
        ok
    end.

%% The page, carrying the `az-*` attribute names proven to hold commands, for the
%% static client (`arizona-static.js`'s `start()`) to delegate: the names a live
%% page receives on its socket's connect frame (`arizona_event_attrs:embed/2`).
%% The layouts render around a view with a random mark at each end, which is where
%% the document splits into what the layouts wrote and the view.
render(Handler, RenderOpts) ->
    Layouts = [Mod || {Mod, _Fun} <:- maps:get(layouts, RenderOpts, [])],
    Mark = binary:encode_hex(crypto:strong_rand_bytes(16)),
    {_Backend, Doc} = arizona_event_attrs:embed([Handler | Layouts], fun() ->
        {Backend, Marked} = arizona_render:render_view(
            Handler, RenderOpts, fun(View) -> mark_ends(View, Mark) end
        ),
        {Backend, page_parts(binary:split(iolist_to_binary(Marked), Mark, [global]))}
    end),
    Doc.

mark_ends(#{s := [First | Rest]} = View, Mark) ->
    [Last | Init] = lists:reverse([<<Mark/binary, First/binary>> | Rest]),
    View#{s := lists:reverse(Init, [<<Last/binary, Mark/binary>>])}.

%% A layout that drops or repeats the page leaves no one view to split around.
page_parts([Before, View, After]) -> {Before, View, After};
page_parts(Doc) -> Doc.
