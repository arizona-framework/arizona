-module(arizona_renderer).
-moduledoc """
Behaviour for render-target backends.

The parse transform walks the element-tuple form generically -- assigning `az`
indices, building fingerprints, and constructing dynamic closures. The
target-specific *byte emission* (how an element, attribute, or dynamic text
slot is serialized into the `s` statics) is delegated to a backend module
implementing this behaviour. `arizona_html` emits HTML; other backends emit
other formats while reusing the same walker, diff engine, and transport.

A backend refuses what its output cannot express by raising
`erlang:error({arizona_render_reject, Message})` (`Message` a binary) from a callback
the parse transform calls while it compiles a template: `name/1`, `element_open/1`,
`attr/2`, `attr_bool/2`, `attr_command/2` or `attr_dynamic_prefix/1`. The transform
reports it as the compile error `{render_reject, Message}` at the element's or
attribute's line, the message as written. `arizona_html` refuses `<plaintext>` and a
name holding `/ > = " ' <` this way; a terminal target, a tag or style outside its
vocabulary.

A callback a template needs but the backend lacks -- `markup_text/2` when
`supports_local/0` is `true`, `mark_choices/2` when `selection_role/2` is
implemented -- is the compile error `{missing_callback, Backend, {Function, Arity},
Need}`, located where the template needs it.
""".

-doc "Tag or attribute name (an atom or a binary) -> wire name.".
-callback name(tag()) -> binary().

-doc "Start of an element's open tag for the given wire tag name.".
-callback element_open(TagName :: binary()) -> binary().

-doc "The framework-injected `az` diff-target marker for an element.".
-callback az_attr(Az :: binary()) -> binary().

-doc """
End of an element's open tag (after attributes), before children, for the given wire
tag name in `Context`, the content context the element sits in (`content_context/2`
of its parent). HTML follows a `textarea` start tag in HTML content with the newline
its parser drops there, so content starting with one keeps it on the page, as a live
update writes it; foreign content (an SVG `textArea`) drops none.
""".
-callback element_open_end(TagName :: binary(), Context :: content_context()) -> binary().

-doc "Self-close for a void (childless) element.".
-callback element_void_close() -> binary().

-doc "Close tag for the given wire tag name.".
-callback element_close(TagName :: binary()) -> binary().

-doc "A name/value attribute.".
-callback attr(Name :: binary(), Value :: binary()) -> binary().

-doc """
A static boolean attribute: `{Name, true}`, `{Name, false}` or a bare name. A
`presence` backend (`boolean_attrs/0`) renders the bare name for `true` and nothing
for `false`; a `value` backend renders the boolean as the prop's value.
""".
-callback attr_bool(Name :: binary(), Bool :: boolean()) -> binary().

-doc """
An attribute whose value is a compile-time-folded effect command (e.g.
`{az_click, arizona_js:push_event(...)}` on the web, `{on_tap,
arizona_android:push_event(...)}` on JSON). HTML escapes it into the attribute
(`name="[0,&quot;inc&quot;]"`); JSON embeds it as a raw JSON value
(`,"name":[0,"inc"]`). `Cmd` is an `t:arizona_effect:cmd/0` term --
`{arizona_effect, list()}` or a list of them.
""".
-callback attr_command(Name :: binary(), Cmd :: term()) -> binary().

-doc """
Static prefix emitted before a *dynamic* attribute's value. HTML keeps the name
in the dynamic (so this is empty); JSON bakes the prop name into the static
(`,"name":`) so the dynamic carries only the value to stringify.
""".
-callback attr_dynamic_prefix(Name :: binary()) -> binary().

-doc """
Separator emitted before each child after the first (HTML needs none; JSON
needs a comma between array elements).
""".
-callback children_sep() -> binary().

-doc """
Joins an `?each`'s rendered items in the zipped document. HTML and the terminal
concatenate them; JSON emits a JSON array, the nested array its client builds
from the wire and splices into the parent -- which also keeps an empty `?each`
between siblings valid.
""".
-callback each_items(Items :: [iodata()]) -> iodata().

-doc "A static text child (raw text for HTML; a JSON string for the JSON target).".
-callback text_child(Text :: binary()) -> binary().

-doc """
The `az` for a content slot (any dynamic child of an element), given the
element's `az` and the child slot index. HTML reuses the element `az` for slot 0
(the comment marker and the element attribute coexist); JSON needs a distinct
`az` because every node shares one flat registry.
""".
-callback content_slot_az(ElemAz :: binary(), Slot :: non_neg_integer()) -> binary().

-doc "Open marker for a content slot (any dynamic child) with the given `az`.".
-callback content_slot_open(Az :: binary()) -> binary().

-doc "Close marker for a content slot (any dynamic child).".
-callback content_slot_close() -> binary().

-doc "Whether the tag is a void element (no children / self-closing).".
-callback is_void(Tag :: tag()) -> boolean().

-doc """
Raw-text classification of a tag, governing how a dynamic content slot inside it
is emitted.

`none` for ordinary elements: a content slot gets the usual comment-marker diff
target (`<!--az:X-->...<!--/az-->`) and is fully diffable. `raw` for raw-text
elements (`script`, and the RAWTEXT `style`/`xmp`/`iframe`/`noembed`/`noframes`):
the browser never decodes character references or HTML comments there, so the
slot is emitted verbatim and markerless (comment markers would become literal
bytes and corrupt the script/CSS). `escapable` for escapable-raw-text elements
(`textarea`/`title`): character references ARE decoded, so a scalar slot is
HTML-escaped, but it is still markerless. Either way the element carries an `az`
and its whole content folds into one nested template held there, so a value
change re-renders that content (an `az-nodiff` element renders it once).
Non-HTML backends return `none` -- their wire format does not use HTML comment
markers.
""".
-callback raw_text_kind(Tag :: tag(), Context :: content_context()) -> raw_text_kind().

-doc """
The format of the data an element with these attributes holds, or `none` for an element
holding markup, code or text. `LiteralAttrs` are the attributes the template writes with a
literal value, by name (as `name/1` spells it): HTML answers `json` for a `<script>` whose
`type` is a JSON one.

A data element's content is `raw` in every content context (`raw_text_kind/2` is not asked),
and its values reach `neutralize_raw_text/4` with the tag as `{Tag, Format}`. The backend
then writes each so that it reads as the same data however the target parses the element:
a component compiles without knowing where it will render, and inside `<svg>` HTML parses
a script's content as markup.

A backend with no such element answers `none`.
""".
-callback data_format(Tag :: tag(), LiteralAttrs :: #{binary() => binary()}) ->
    none | atom().

-doc """
The element a raw-text value is neutralized for: its tag, with the format `data_format/2`
answered when it holds data.
""".
-type raw_text_tag() :: tag() | {tag(), Format :: atom()}.
-export_type([raw_text_tag/0]).

-doc """
The content context an element's children are parsed in.

Contexts are the backend's own names; `undefined` is a template's root, where the
parse transform starts every template. HTML parses its root as HTML content and
uses `foreign` for the HTML parser's foreign-content mode (inside `<svg>`), where an
element is ordinary parsed content -- comments are comments, so a slot keeps its
markers and stays diffable. The distinction only matters for a tag classified
differently in each: an HTML `<title>` makes comment markers literal text, an SVG
`<title>` does not. HTML returns to HTML content for the children of an SVG
`foreignObject`, `desc` or `title`, the parser's HTML integration points; MathML is
not tracked (its own integration points would be needed), so it stays HTML content.
Backends with no such mode return `Parent` unchanged.
""".
-callback content_context(Tag :: tag(), Parent :: content_context()) -> content_context().

-type content_context() :: atom().
-export_type([content_context/0]).

-doc """
An element tag or attribute name as written in a template.

The **atom** form goes through `name/1`, which a backend may translate -- `?html`
replaces `_` with `-`, so `az_click` needs no quoting. The **binary** form is taken
verbatim, which is the only way to write a name that genuinely contains an
underscore: `'my-widget_v2'` reaches the output as `my-widget-v2`, a different
element, silently. Every tag-keyed callback accepts both and normalises before
classifying, so which form is written never changes how a tag is classified.
""".
-type tag() :: atom() | binary().
-export_type([tag/0]).

-doc """
How a dynamic content slot inside an element must be rendered.

`none` is an ordinary parsed-markup element: the slot is comment-anchored and
diffable. `raw` (`script` and the RAWTEXT elements in HTML) is emitted verbatim, since the browser
decodes no character references there, so escaping would corrupt it. `escapable`
(`textarea`/`title`) escapes a scalar because references ARE decoded, but comments
are still literal, so the slot carries no markers either way. Non-HTML backends
answer `none` for every tag -- their wire format has no comment markers to corrupt.
""".
-type raw_text_kind() :: none | raw | escapable.
-export_type([raw_text_kind/0]).

-doc """
Prefix a static's embedded `az` references with `Prefix`, so a child template
inlined into a parent does not collide on `az` targets.

`Fingerprint` is the fingerprint of the template the static belongs to, and it
is the **anchor**: the parse transform builds every marker from the id it
allocated, so a framework `az` in a compiled static is always `<Fingerprint>-…`.
Match on `<marker-open><Fingerprint>`, never on the marker opener alone -- a
static text child is spliced verbatim (the raw-HTML seam), so ` az="` and
`<!--az:` also occur as ordinary user content in a page that shows markup.
""".
-callback scope_static(Fingerprint :: binary(), Prefix :: binary(), Static :: binary()) ->
    binary().

-doc """
Whether this backend's client supports `?OP_LIST_PATCH` -- positional, per-item
diffing of a single-root plain-list `?each` (vs. a wholesale re-render). When
`true`, the parse transform stamps `single_root => true` on such item templates
so the diff emits per-item patches; when `false`, the each keeps the wholesale
path the client already handles. A backend capability, declared by each backend.
""".
-callback supports_list_patch() -> boolean().

-doc """
This backend's render-target name (`html` for `arizona_html`). A target's macro
names its backend (`?html(Elems)` expands to
`arizona_template:target(arizona_html, Elems)`), and the parse transform calls this
to learn the target's name while it compiles the template. Lets the parse transform recover a
target name from a backend module without hardcoding the module -> name mapping.
""".
-callback target() -> atom().

-doc """
Whether the client addresses a live view's root in this target. When `true`, the
parse transform compiles a live handler's root template live: it requires
`{id, ?get(id)}` on the single root element and injects the view marker there.
When `false` (a target whose transport repaints whole frames instead of patching
addressed nodes), the root compiles like any other template. A backend capability,
declared by each backend.
""".
-callback supports_live_root() -> boolean().

-doc """
The media type of a whole document rendered by this backend, used when a route
serving one of its views answers an HTTP request.
""".
-callback content_type() -> binary().

%% What a backend's error template is handed: the request's ID and the whole
%% crash. `reload_url` is present when the listener serves a reload route.
-type error_context() :: #{
    request_id := binary(),
    error_info := #{
        class := error | exit | throw,
        reason := term(),
        stacktrace := erlang:stacktrace(),
        handler := module(),
        backend := module() | undefined,
        reload_url => binary()
    }
}.
-export_type([error_context/0]).

-doc """
This backend's crash report for a page crash on a route rendering in it, called
by `arizona_error_template`, which a listener names as its `error_template` to show
the crash (in development, say). Returns a template of any target, or
`{ContentType, Body}` for a body built without one: a backend is compiled before
the parse transform runs and is never transformed itself, so it cannot build a
template with its own target macro. It shows the crash: whoever named the report
chose to see it.
""".
-callback error_template(Context :: error_context()) ->
    arizona_template:template() | {binary(), iodata()}.

-doc """
Whether this backend supports the client-owned `?local` slot: one the server
renders once and the client owns from then on, updating it with no round-trip. A
backend capability, declared by each backend; the parse transform rejects `?local`
at compile time when `false`. A backend answering `true` must also implement
`markup_text/2`, which the transform reads the escaped fixed text beside an attribute
`?local` back through: that text is what the page holds, and what the client composes
the attribute with.
""".
-callback supports_local() -> boolean().

-doc """
Whether this backend's client carries an az-nodiff element over a wholesale
re-render of its surroundings -- a reconnect resync or a container `?OP_TEXT` --
when the new render holds the same az-nodiff element. When `true`, the parse transform keeps
the `az-nodiff` directive in the output as a compiler-owned attribute: on a
keepable az-nodiff element its value names the element's identity
(`arizona_template:nodiff_token/3`), which is what the client matches az-nodiff elements by;
on other client-owned roots it is bare, and never kept. When `false` the directive
is stripped. A backend capability, declared by each backend.
""".
-callback supports_nodiff_keep() -> boolean().

-doc """
Static attributes this backend adds to an element because of what its own
attributes imply, given the tag and the wire names of the attributes it carries
(a `false` one excluded: it renders nothing). Emitted after the author's
attributes. HTML gives a method-less `az-submit` form `method="post"`; a backend
with nothing to imply returns `[]`. HTML implies it in any content context: inside
`<svg>` the parser takes everything after a breakout tag (such as `<div>`) up to the
`</svg>` out of foreign content, which the template tree cannot tell (it knows only a
breakout's own descendants are HTML), and an SVG `form` ignores the attribute, so
implying it everywhere is the safe answer.
""".
-callback implied_attrs(Tag :: tag(), AttrNames :: [binary()]) -> [{binary(), binary()}].

-doc """
The part `Tag` plays when one element picks some of its descendants by a value:
`chooser` for the element whose `value` attribute names the pick (`multiple` names
the attribute that makes the value a list), `choice` for a descendant it picks
from, keyed by its own `value` attribute (by its static text when it has none) and
marked picked by its `selected` attribute; `none` for any other tag.

`Context` is the content context the element sits in (`content_context/2` of its
parent): HTML names roles only in HTML content, since a `select` in foreign content
(inside `<svg>`) is no HTML select and its `value` an ordinary attribute.

Optional, for a target whose output has no such attribute: HTML ignores `value` on
`<select>` and loads on the first option, so the parse transform drops the chooser's
`value` and gives each choice a `selected` that tests the choice's value against it
(`arizona_template:chosen/4`). A backend without the callback keeps `value` as an
ordinary attribute. `choice` is the choice's tag name as `name/1` spells it, which
the transform also looks for in compiled markup to refuse a choice it cannot mark.
""".
-callback selection_role(Tag :: tag(), Context :: content_context()) ->
    none
    | {chooser, #{value := binary(), multiple := binary(), choice := binary()}}
    | {choice, #{value := binary(), selected := binary()}}.

-doc """
Marks picked the choices in `Fragment` whose value is one of `Picks`, the texts the
chooser's value picks (`arizona_template:picks/3`), compared as the backend's own
parser would read both. `Fragment` is what
one child of a chooser with a value rendered when the parse transform could not see the
choices in it (a component, a remote helper, a runtime value, raw markup): the
transform wraps such a child (`arizona_template:choices/3`), and the SSR render
(a page served over HTTP, static generation) renders it in place and hands this
callback only its own output, so the page loads on the right choice before any script
runs; a live client applies the chooser's value after. For HTML: `selected` on every
`<option>` in the fragment whose value (its `value`, else its text) is a pick, read as
the parser reads it (newlines and NUL preprocessed, references decoded).

Optional, and required of a backend that implements `selection_role/2`: a chooser's
child that needs it is refused at compile time (`missing_callback`), where it is written.
""".
-callback mark_choices(Fragment :: iodata(), Picks :: [binary()]) -> iodata().

-doc """
The text `Markup` of this backend shows in `Context`, and whether it holds markup
syntax.

In `text`, the text of a choice valued by its text (`selection_role/2`). Read at
compile time for a
static binary in such a choice, which is spliced as markup: `{text, Text}` folds to the
choice's value, while `{markup, _}` (a tag) is left for `mark_choices/2`, since static
markup can end the choice and open others. Read at render time for a value there that
renders markup (a template, a component; `arizona_render:render_markup/2`), whose
`Text` the choice's value takes either way (`arizona_template:choice_text/2`), so the
comparison stays an ordinary attribute that renders, tracks and diffs. For HTML: what
the option's `text` reads, tags and comments left out, character references decoded,
up to what would end the option.

In `attribute`, the text an attribute value written as markup holds once the page is
parsed (always `{text, Text}`): a literal `raw/1` value, spliced into the attribute verbatim.
A choice and a chooser's value compare in this form when either is markup
(`arizona_template:attr_text/2`), so an option valued `?raw(~"a&amp;b")` is the one a
value `a&b` picks, as it is in the page. For HTML: the value preprocessed (newlines
normalized, NUL replaced) and its character references decoded as an attribute
value's are.

Optional, except for a backend whose `supports_local/0` is `true`, which needs it for
the fixed text beside an attribute `?local` (one there is a `missing_callback` compile
error without it). A backend that
implements `selection_role/2` without it cannot compile a
choice whose text holds a value (a `missing_callback` compile error), its static text
holding markup syntax is left for `mark_choices/2`, and a markup value compares as
written, as an escaped one does.
""".
-callback markup_text(Markup :: iodata(), Context :: text | attribute) ->
    {text | markup, binary()}.

-doc """
Whether `Tag`'s `{attr, Name}` (`Name` as `name/1` spells it) or its `content` is a
form control's default whose live state the user edits apart from it: HTML's `value`
on `input`/`select`, `checked` on `input`, `selected` on `option`, and `textarea`
content (a textarea has no `value` attribute: its content is its default). Once the
user edits such a control, a render of the default no longer shows, so the client
must sync the live state itself.

The parse transform marks an element holding a diffable dynamic for one of them with
the attribute `az-ctl` (`attr/2`), after the author's attributes, its value the parts
it renders (`value`, `checked`, `selected`, `content`, lowercased, space-separated):
the client then carries the control's state with an event it raises and, once the
server has answered that event, shows what the server rendered unless the user changed
it since -- for the parts the server renders only.

`Context` is the content context the element sits in (`content_context/2` of its
parent): HTML marks only an element in HTML content, since one in foreign content (an
SVG `textArea`) is no form control.

Optional. A backend without it marks nothing.
""".
-callback controlled(
    Tag :: tag(), Part :: {attr, binary()} | content, Context :: content_context()
) ->
    boolean().

%% `markup_text/2` is required of a backend supporting `?local` (`supports_local/0`).
-optional_callbacks([selection_role/2, mark_choices/2, markup_text/2, controlled/3]).

-doc """
Whether a whole document of this backend must be a single root node. `true` for
JSON, whose document is one JSON value; `false` where a fragment is a valid
document (an HTML doctype beside `<html>`, terminal lines). When `true`, the parse
transform stamps `multi_root => true` on a template whose body is a literal list of
more than one node (at any depth of nested literal lists), and the render refuses
a layout chain whose final document root is so stamped (`multi_root_layout`). A
live view root is already refused at compile time.
""".
-callback single_root_document() -> boolean().

-doc """
Whether this backend's client applies a stream's keyed item ops (remove, move, item
patch), finding each item by the `az-key` on its root. When `true`, the parse
transform stamps `keyless => true` on a 2-arg `?each` item whose root element has no
`az_key`, and `arizona_template:each/2` refuses that template over a stream
(`stream_each_keyless`). `false` for a backend that redraws whole frames and so never
addresses an item.
""".
-callback supports_keyed_item_ops() -> boolean().

-doc """
What a dynamic boolean attribute means on this backend's wire. `presence` (HTML): `true`
renders the bare attribute and `false` removes it. `value`: a boolean is a typed prop
value, sent as JSON `true`/`false` and present in both states, the same shape a static
boolean (`attr_bool/2`) renders. Asked by the parse transform at compile time, which
wraps the attribute expression in an internal boolean tag for a `value` backend.
""".
-callback boolean_attrs() -> presence | value.

-doc """
How attribute names compare on this backend's wire, asked by the parse transform at
compile time to reject an attribute written twice on one element (`duplicate_attr`).
Names are compared after `name/1`. `case_insensitive` (HTML): ASCII case is folded, as
the HTML parser folds it (only A-Z). `case_sensitive`: names compare byte for byte (JSON
object keys). `repeatable`: a repeated attribute is meaningful, so none is rejected (the
terminal's styles are SGR escapes that compose in order).
""".
-callback attr_names() -> case_insensitive | case_sensitive | repeatable.

-doc """
Escape a dynamic value's rendered bytes for this backend's zipped document.
Called at the render boundary on interpolated scalar values
(`arizona_template:escape_value/2`). HTML entity-escapes (`<`, `&`, ...); the
terminal strips control bytes that would inject escape sequences; JSON emits a
JSON string. A `?raw` opt-out is classified out before this callback runs, so it
never sees trusted fragments.
""".
-callback escape(Value :: binary()) -> binary().

-doc """
How an escaped scalar travels in the fingerprint (hydration) payload. A client
that splices the payload as text (the browser) needs exactly `escape/1`'s
output; the native client JSON-encodes each value itself, so it gets the raw
value. The zipped document always uses `escape/1`.
""".
-callback wire_escape(Value :: binary()) -> binary().

-doc """
Make a dynamic value safe to splice into a raw-text element, one whose
`raw_text_kind/2` is not `none`. Every dynamic content value of such an element
goes through this callback; a content `?local` there is a compile error
(`local_in_raw_text`), since raw-text content carries no slot markers. A backend
without raw-text elements returns the value unchanged. It is called for both kinds:

- `raw` (HTML `script` and the RAWTEXT `style`/`xmp`/`iframe`/`noembed`/`noframes`):
  the content is emitted verbatim (the browser decodes nothing there), so entity
  escaping does not apply, yet a value carrying a close-tag sequence (`</script>`)
  would break out of the element into HTML parsing. Only a `?raw` value reaches it
  (the transform refuses an unmarked one); the backend splices it with the
  breakout neutralised.
- `escapable` (HTML `title`/`textarea`, RCDATA): character references decode
  there, so a plain value comes marked for escaping and is HTML-escaped, a `?raw`
  value is spliced with the element's own end tag defused, and a template renders
  its text when it holds no element and is refused (`markup_in_raw_text`) when it
  does.

`Tag` is the enclosing element, because the neutralization a value needs is a
property of *that element's* tokenizer state, not of raw text in general: HTML
reads `<script>` content in the script-data states (which `<!--` and `<script`
move) but `<style>` content as plain RAWTEXT (which only its own close tag ends).
Rewriting the script-data sequences inside a `<style>` would defend nothing and
corrupt valid CSS, so the backend needs the tag to pick the right policy. An element
that holds data (`data_format/2`) comes as `{Tag, Format}`.

`Before` and `After` are the template's static text before and after the slot inside
the same element, its last and first 32 bytes at most. `After` ends at the next
dynamic. `Before` reads on through the dynamics between two statics as if they were
empty, since each may be: `<` then an empty slot then this value is `<` and the value.
Both are `<<>>` where the element has no such text. The tokenizer reads static text and value as one
stream, so a breakout can straddle them -- a static ending in `<` followed by a
value `/script>` -- and only a backend that sees the neighbours can break it.
""".
-callback neutralize_raw_text(
    Tag :: raw_text_tag(), Before :: binary(), After :: binary(), Value :: term()
) -> term().

-doc """
Render a dynamic attribute's evaluated value to this backend's output bytes.

Called at the render boundary for a dynamic attribute (`{attr, Name, Value}`).
HTML emits ` Name="Escaped"` (or a bare/absent name for a boolean value); the
JSON backend bakes the prop name into the static, so it emits just the value
as JSON: a string, an effect command's array, or a typed boolean. Escaping is
governed by the backend (via `escape/1`, through `arizona_template:escape_value/2`,
so a `?raw` opt-out or effect command is classified out first). A backend that
rejects dynamic attributes at compile time (`attr_dynamic_prefix/1`) never has this
callback reached.
""".
-callback render_attr(Name :: binary(), Value :: term()) -> binary().

-doc """
How a dynamic attribute value travels in the fingerprint (hydration) payload --
`render_attr/2`'s counterpart, as `wire_escape/1` is `escape/1`'s. Any JSON value:
the payload is JSON-encoded as a whole, so a JSON effect command travels as its
array.
""".
-callback wire_attr(Name :: binary(), Value :: term()) -> json:encode_value().

-doc """
A request-free page render carrying the `az-*` attribute names (`az-click`, ...)
proven to hold commands (`arizona_event_attrs:embed/2`): a statically generated
document (`arizona_static`), whose client has no server to ask, and an
HTTP-rendered live page, whose client must know them before its socket's connect
frame delivers the same set. Called
for every such page, with an empty list too: the client reads the last embed, so
a page without one would leave it reading an element the page content holds. How
a document carries them is the target's: HTML embeds them as a JSON script
element, the body's last child when the document ends with `</body>` (only its
last bytes are read, never the whole page), else after the document; a target
whose document cannot take extra content (a single JSON value) returns `Doc` as
it is, and its client is handed the names another way (the
connect frame, or `start({attrs})` on a static page). Optional: a target with no
client script to read them (a terminal) leaves it out, and its document is used
as rendered.
""".
-callback embed_attrs(Doc :: iodata(), AttrNames :: [binary()]) -> iodata().

-optional_callbacks([embed_attrs/2]).

-doc """
A document split around its view: what the layouts rendered before it, the view, and
what they rendered after it.
""".
-type page_parts() :: {Before :: iodata(), View :: iodata(), After :: iodata()}.

-export_type([page_parts/0]).

-doc """
`embed_attrs/2` for a page `arizona_static` generates, handed the document split
around its view. A target whose static client swaps one page's view for another's
also embeds what identifies `Before` and `After`, so the client swaps only between
pages with the same markup around the view. What a swap brings along by itself is
the target's to leave out: HTML hashes everything but the `<head>`, and hashes nothing
for a view whose root is not marked as one. Optional: a
target without it gets the whole document in `embed_attrs/2`, as does a page whose
layouts dropped or repeated the view.
""".
-callback embed_static_page(Parts :: page_parts(), AttrNames :: [binary()]) -> iodata().

-optional_callbacks([embed_static_page/2]).

-doc """
This target's wording of an error the core raises while compiling or rendering one
of its templates.

The core names these errors with neutral reasons and leaves the explanation to the
target, since it lives in the target's vocabulary: HTML names `<script>` and the
`az-local` attribute, JSON its `on_tap` props and widget nodes. The parse transform
reports such a compile error under the backend module, so the compiler's
`format_error/1` call lands here; a runtime one is raised with the backend in its
`error_info`, and the core module formatting it asks this callback.

A backend words every reason that can reach it, given its other capability answers:

- Always, at compile time: `computed_element_tag`, `element_in_comprehension`,
  `each_body_not_element`, `each_stream_body_not_element`,
  `each_stream_body_control_flow`, `each_named_fun_multi_clause`,
  `each_named_fun_undefined`, `each_remote_fun_ref`, `improper_template_list`,
  `local_orphaned`, `nodiff_value`,
  `nested_nodiff`, `effect_in_content`; at render time: `stream_each_multi_root` and
  `{stateful_in_layout, Layout, Function, Handler}`.
- `supports_local/0` false: `local_unsupported`.
- `supports_keyed_item_ops/0` true: `stream_each_keyless` (render time).
- A `raw_text_kind/2` other than `none`: `dynamic_in_raw_text`, `local_in_raw_text`,
  `markup_in_raw_text` (compile time) and `{markup_in_raw_text, Element, Value}`
  (render time, raised by the backend's own `neutralize_raw_text/4`).
- `selection_role/2`: `{select_value, {option_selected, Tag, Name, Chooser}}`.
""".
-callback format_error(Reason :: term()) -> unicode:chardata().
