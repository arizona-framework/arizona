-module(arizona_dev_template).
-moduledoc """
Explains a template for the dev MCP's `explain_template` tool: its slots, their lines, what
each holds, which bindings it reads, and which it uses without reading them.

`trace_view` shows that an event changed a binding no slot reads. This finds such a slot
before any event, in a template nothing rendered yet.

## How

Each slot's code is run on its own, under the dependency tracking of a live render, so what
it reads is what the diff would go by with the same bindings. What a slot uses is tried: the
view is rendered again with one binding changed, and with it taken away, and the slots that
come out different use it. One that uses a binding it doesn't read keeps its old value when
that binding alone changes, and is marked.

So a mark is a fact for the bindings given, and no mark is no proof: the code of a branch that
isn't taken doesn't run, and a change that makes no difference shows nothing. A slot that
comes out different by itself, as one that shows the time, is told apart. A `?stateful` child
is named and not mounted, and of an `?each` the first item alone is run.

`render/1` and the slots run twice for each binding, with values the app never gave them. That
is safe for a template, which has no side effects, but one that never ends has to be stopped
by the caller.
""".

-include("arizona.hrl").

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([explain/3]).
-export([unread/2]).
-export([title/2]).

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

-define(MAX_LINES, 200).
-define(MAX_DEPTH, 6).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
The slots of the template `Render` returns for `Bindings`, a line each, those of a template
within one indented below it. In a `view`, a slot that uses a binding it doesn't read is
marked with `!`. A `component` has no such slots: its page renders it again as its props
change.
""".
-spec explain(Kind, Render, Bindings) -> binary() when
    Kind :: view | component,
    Render :: fun((Bindings) -> term()),
    Bindings :: map().
explain(Kind, Render, Bindings) ->
    Template = Render(Bindings),
    Lines = explained(Kind, Template, Render, Bindings),
    {Shown, Rest} = lists:split(min(?MAX_LINES, length(Lines)), Lines),
    unicode:characters_to_binary([
        [[lists:duplicate(2 * Depth, $\s), Line, $\n] || {Depth, Line} <:- Shown],
        [io_lib:format("(~b more lines)~n", [length(Rest)]) || Rest =/= []]
    ]).

-doc """
The slots of a view that `explain/3` marks: where each is, its attribute, and the bindings it
uses and doesn't read. And whether there is anything it can't tell.
""".
-spec unread(Render, Bindings) -> {[{Loc, Attr, Keys}], IsUnsure :: boolean()} when
    Render :: fun((Bindings) -> term()),
    Bindings :: map(),
    Loc :: arizona_template:loc() | undefined,
    Attr :: binary() | undefined,
    Keys :: [term(), ...].
unread(Render, Bindings) ->
    case Render(Bindings) of
        #{s := _, d := Dynamics} = Template when not is_map_key(diff, Template) ->
            {Uses, Untold} = uses(Template, Render, Bindings),
            Unread = [
                {loc(Dynamic), Attr, Keys}
             || {Dynamic, Used} <:- lists:zip(Dynamics, Uses),
                is_list(Used),
                {Attr, Spec} <- [attribute(element(2, Dynamic))],
                {ok, _Value, Reads} <- [run(Spec)],
                [_ | _] = Keys <- [unseen_keys(Reads, element(1, Dynamic), Used)]
            ],
            {Unread, Untold =/= [] orelse lists:member(unsteady, Uses)};
        _RenderedOnce ->
            {[], false}
    end.

-doc false.
-spec title(Loc, Attr) -> unicode:chardata() when
    Loc :: arizona_template:loc() | undefined,
    Attr :: binary() | undefined.
title(Loc, Attr) ->
    [
        [io_lib:format("~tp:~tp  ", [Module, Line]) || {Module, Line} <- [Loc]],
        [[~"attribute ", arizona_dev_tracer:name(Attr), ~"  "] || Attr =/= undefined]
    ].

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

explained(_Kind, #{diff := false} = Template, _Render, _Bindings) ->
    template(Template, 0);
explained(view, #{s := _, d := [_ | _] = Dynamics} = Template, Render, Bindings) ->
    {Uses, Untold} = uses(Template, Render, Bindings),
    lists:append([
        mark(slot(Dynamic, 0), element(1, Dynamic), Used)
     || {Dynamic, Used} <:- lists:zip(Dynamics, Uses)
    ]) ++
        [
            {0, [
                ~"can't tell what uses ",
                arizona_dev_tracer:line(arizona_dev_tracer:keys(Untold)),
                ~": render/1 itself fails on what was tried in its place"
            ]}
         || Untold =/= []
        ];
explained(component, Template, _Render, _Bindings) ->
    [{0, ~"a component: its page renders it again when the props it gets change"}] ++
        template(Template, 0);
explained(view, Template, _Render, _Bindings) ->
    template(Template, 0).

template(#{d := []}, Depth) ->
    [{Depth, ~"no slot: it never changes"}];
template(#{diff := false, d := Dynamics}, Depth) ->
    [
        {Depth, ~"rendered once (az-nodiff, or a layout): no change reaches it"}
        | slots(Dynamics, Depth)
    ];
template(#{d := Dynamics}, Depth) ->
    slots(Dynamics, Depth);
template(Other, Depth) ->
    [{Depth, [~"no template: ", preview(Other)]}].

slots(_Dynamics, Depth) when Depth > ?MAX_DEPTH ->
    [{Depth, ~"..."}];
slots(Dynamics, Depth) ->
    lists:append([Lines || Dynamic <- Dynamics, {_Reads, Lines} <- [slot(Dynamic, Depth)]]).

%% What the slot reads (`failed` when it can't be run), and its lines.
slot({Az, Spec}, Depth) ->
    slot({Az, Spec, undefined}, Depth);
slot({_Az, Spec0, Loc}, Depth) ->
    {Attr, Spec} = attribute(Spec0),
    Title = title(Loc, Attr),
    case run(Spec) of
        {ok, Value, Deps} ->
            {Holds, Below} = holds(Value, Depth),
            Reads = [~"reads ", arizona_dev_tracer:keys(maps:keys(Deps)), ~"  "],
            {Deps, [{Depth, arizona_dev_tracer:line([Title, Reads, Holds])} | Below]};
        {failed, Failure} ->
            {failed, [{Depth, [Title, ~"failed: ", Failure]}]}
    end.

%% A slot with no address is rendered once, whatever it reads.
mark({failed, Lines}, _Az, _Used) ->
    Lines;
mark({_Reads, [Line | Below]}, _Az, unsteady) ->
    [Line, {1, ~"comes out different each time it runs, so what it uses can't be told"} | Below];
mark({Reads, [Line | Below]}, Az, Used) ->
    Unseen = unseen_keys(Reads, Az, Used),
    case {Unseen, Az} of
        {[], _} ->
            [Line | Below];
        {_, undefined} ->
            Text = ~"! it has no address, so a change stays unseen: ",
            [Line, {1, unseen(Text, Unseen)} | Below];
        {_, _} ->
            Text = ~"! uses what it doesn't read with ?get, so a change stays unseen: ",
            [Line, {1, unseen(Text, Unseen)} | Below]
    end.

unseen_keys(Reads, Az, Used) ->
    [Key || Key <- Used, Az =:= undefined orelse not is_map_key(Key, Reads)].

loc({_Az, _Spec, Loc}) -> Loc;
loc({_Az, _Spec}) -> undefined.

unseen(Text, Keys) ->
    [Text, arizona_dev_tracer:line(arizona_dev_tracer:keys(Keys))].

%% --------------------------------------------------------------------
%% Internal functions -- what a slot uses
%% --------------------------------------------------------------------

%% For each slot the bindings that make a difference to it, or `unsteady` for one that comes
%% out different by itself, and the bindings whose change `render/1` itself doesn't bear, so
%% that nothing is known of them. A view's id and the like can't change.
uses(#{s := Statics, d := Dynamics}, Render, Bindings) ->
    Before = outcomes(Dynamics),
    Tried = [
        {Key, tried(Statics, Before, Render, Key, Bindings)}
     || Key <- lists:sort(maps:keys(Bindings) -- arizona_eval:restricted_keys())
    ],
    %% The same bindings once more, last, so that a clock that went on in between is seen.
    Unsteady =
        case differences(Statics, Before, Render, Bindings) of
            [Differs] -> Differs;
            [] -> [true || _ <- Before]
        end,
    {
        [
            case IsUnsteady of
                true -> unsteady;
                false -> [Key || {Key, [_ | _] = Made} <- Tried, lists:nth(N, Made)]
            end
         || {N, IsUnsteady} <:- lists:enumerate(Unsteady)
        ],
        [Key || {Key, untold} <- Tried]
    }.

outcomes(Dynamics) ->
    [outcome(Dynamic, 0) || Dynamic <- Dynamics].

%% Whether each slot came out different with the binding changed, or without it.
tried(Statics, Before, Render, Key, Bindings) ->
    #{Key := Value} = Bindings,
    Changed = [Bindings#{Key := Other} || Other <- [another(Value)], Other =/= Value],
    Variants = [maps:remove(Key, Bindings) | Changed],
    case [D || Variant <- Variants, D <- differences(Statics, Before, Render, Variant)] of
        [] -> untold;
        [One] -> One;
        [One, Other] -> lists:zipwith(fun erlang:'or'/2, One, Other)
    end.

differences(Statics, Before, Render, Variant) ->
    try Render(Variant) of
        #{s := Statics, d := Dynamics} ->
            [lists:zipwith(fun differs/2, Before, outcomes(Dynamics))];
        %% Another root altogether, which the live diff renders anew.
        _Other ->
            [[false || _ <- Before]]
    catch
        _:_ -> []
    end.

%% A value of the same shape that isn't the same. There is none for a pid, a fun or an empty
%% stream, whose items nobody knows.
another(true) ->
    false;
another(false) ->
    true;
another(Value) when is_atom(Value) -> another_value;
another(Value) when is_binary(Value) -> <<Value/binary, "~">>;
another(Value) when is_number(Value) -> Value + 1;
another([]) ->
    [~"~"];
%% One longer too, as a slot may show the length alone.
another([First | _] = Value) ->
    [another(Item) || Item <- proper(Value)] ++ [First];
another(#stream{} = Value) ->
    Value#stream{items = #{}, order = {[], []}, size = 0};
%% `{ok, Value}` and the like keep the name they are told by.
another(Value) when is_tuple(Value), is_atom(element(1, Value)) ->
    [Tag | Rest] = tuple_to_list(Value),
    list_to_tuple([Tag | [another(Item) || Item <- Rest]]);
another(Value) when is_tuple(Value) -> list_to_tuple([another(I) || I <- tuple_to_list(Value)]);
another(Value) when map_size(Value) =:= 0 -> #{another_key => ~"~"};
another(Value) when is_map(Value) -> #{Key => another(Item) || Key := Item <- Value};
another(Value) ->
    Value.

proper([Item | Rest]) -> [Item | proper(Rest)];
proper(_End) -> [].

%% A `?local` is the browser's: a value it was to begin with, or the lack of one, is no
%% difference, wherever in the slot it stands.
differs({local, Key}, {local, Key}) -> false;
differs({local, _Key}, failed) -> false;
differs({Kind, What, Before}, {Kind, What, After}) -> differ(Before, After);
differs(Before, After) -> Before =/= After.

differ([Before | Befores], [After | Afters]) ->
    differs(Before, After) orelse differ(Befores, Afters);
differ(Before, After) ->
    Before =/= After.

%% What the page would hold of the slot, as `{Kind, What, Within}` for one with slots or
%% props in it, and hashes where it can be as large as the state. What is rendered once
%% counts only as far as it is chosen.
outcome(Dynamic, Depth) ->
    {_Attr, Spec} = attribute(element(2, Dynamic)),
    case run(Spec) of
        {ok, Value, _Deps} -> held(Value, Depth);
        {failed, _} -> failed
    end.

held(_Value, Depth) when Depth > ?MAX_DEPTH ->
    deeper;
held(#{az_local := Key}, _Depth) ->
    {local, Key};
held(#{t := ?EACH, source := Source} = Each, Depth) ->
    %% One in a prop was not run before, and its items may not bear the value tried.
    try first_item(Each) of
        Dynamics -> {each, hash(Source), [outcome(D, Depth + 1) || D <- Dynamics]}
    catch
        _:_ -> failed
    end;
held(#{s := Statics, d := _, diff := false} = Once, _Depth) ->
    {once, Statics, hash({maps:get(branch, Once, undefined), maps:get(az_key, Once, undefined)})};
held(#{s := Statics, d := Dynamics}, Depth) ->
    {template, Statics, [outcome(D, Depth + 1) || D <- Dynamics]};
held(#{stateful := Handler, props := Props}, Depth) ->
    Keys = lists:sort(maps:keys(Props)),
    {view, {Handler, Keys}, [held(maps:get(Key, Props), Depth + 1) || Key <- Keys]};
held(#{callback := _} = Component, Depth) ->
    try arizona_template:stateless_template(Component) of
        Template -> held(Template, Depth + 1)
    catch
        _:_ -> failed
    end;
held(Value, _Depth) ->
    hash(Value).

hash(Value) ->
    erlang:phash2(comparable(Value), 1 bsl 32).

%% A fun never equals another.
comparable(#stream{items = Items, order = Order}) ->
    {stream, comparable(Items), Order};
comparable(Value) when is_function(Value) -> a_fun;
comparable([Item | Rest]) ->
    [comparable(Item) | comparable(Rest)];
comparable(Value) when is_tuple(Value) -> {tuple, comparable(tuple_to_list(Value))};
comparable(Value) when is_map(Value) -> #{Key => comparable(Item) || Key := Item <- Value};
comparable(Value) ->
    Value.

%% --------------------------------------------------------------------
%% Internal functions -- what a slot holds
%% --------------------------------------------------------------------

attribute({attr, Name, Spec}) -> {Name, Spec};
attribute(Spec) -> {undefined, Spec}.

%% The slot's own code, and of an `?each` the first item's, whose reads are the slot's too.
%% What it returns is boxed, so that no template or component in it is rendered here.
run(Spec) ->
    Boxed = fun() ->
        Value = value(Spec),
        ok = run_first_item(Value),
        {boxed, Value}
    end,
    try arizona_eval:eval_one_v_flat({undefined, Boxed}, {#{}, #{}}) of
        {undefined, {boxed, Value}, Deps, _Views} -> {ok, Value, Deps}
    catch
        Class:Reason:Stacktrace -> {failed, failure(Class, Reason, Stacktrace)}
    end.

failure(Class, Reason, Stacktrace) ->
    arizona_dev_tracer:line(arizona_error:format_reason(Class, Reason, Stacktrace)).

%% A slot's value as a live render takes it: the wraps that only say how to write it are off.
value({esc, Fun}) when is_function(Fun, 0) -> value(Fun());
value(Fun) when is_function(Fun, 0) -> value(Fun());
value(#{choices := _, child := Child}) -> value(Child);
value({arizona_raw, Value}) when is_map(Value); is_tuple(Value) -> value(Value);
value(Value) -> Value.

run_first_item(#{t := ?EACH} = Each) ->
    _ = [
        run_first_item(value(Spec))
     || Dynamic <- first_item(Each), {_Attr, Spec} <- [attribute(element(2, Dynamic))]
    ],
    ok;
run_first_item(_Value) ->
    ok.

first_item(#{template := #{diff := false}}) -> [];
first_item(#{source := Source, template := #{d := Dynamics}}) -> item(Source, Dynamics).

item([Item | _], Dynamics) ->
    Dynamics(Item);
item(#stream{items = Items, order = Order, limit = Limit}, Dynamics) ->
    case arizona_template:visible_keys(Order, Limit) of
        [Key | _] -> Dynamics(maps:get(Key, Items), Key);
        [] -> []
    end;
item(#{} = Map, Dynamics) ->
    case maps:next(maps:iterator(Map, ordered)) of
        {Key, Value, _} -> Dynamics(Value, Key);
        none -> []
    end;
item([], _Dynamics) ->
    [].

%% What the slot holds, and the lines of the slots within it.
holds(#{t := ?EACH, source := Source} = Each, Depth) ->
    {
        [~"each over ", source(Source)],
        case first_item(Each) of
            [] -> [];
            Dynamics -> [{Depth + 1, ~"the first item:"} | slots(Dynamics, Depth + 2)]
        end
    };
holds(#{s := _, d := []}, _Depth) ->
    {~"markup with no slot", []};
holds(#{s := _, d := _} = Template, Depth) ->
    {~"a template:", template(Template, Depth + 1)};
holds(#{stateful := Handler, props := Props}, _Depth) ->
    Id = maps:get(id, Props, undefined),
    {[~"the live view ", arizona_dev_tracer:name(Id), io_lib:format(" (~tp)", [Handler])], []};
holds(#{callback := Callback} = Component, Depth) ->
    {module, Module} = erlang:fun_info(Callback, module),
    {name, Name} = erlang:fun_info(Callback, name),
    Below =
        try arizona_template:stateless_template(Component) of
            Template -> template(Template, Depth + 1)
        catch
            Class:Reason:Stacktrace ->
                [{Depth + 1, [~"failed: ", failure(Class, Reason, Stacktrace)]}]
        end,
    {io_lib:format("the component ~tp:~tp, by its props:", [Module, Name]), Below};
holds(#{az_local := Key}, _Depth) ->
    {[~"?local ", arizona_dev_tracer:name(Key), ~", the browser's after the first render"], []};
holds(Value, _Depth) ->
    {[~"= ", preview(Value)], []}.

source(#stream{items = Items}) -> io_lib:format("a stream of ~b", [map_size(Items)]);
source(Source) when is_map(Source) -> io_lib:format("a map of ~b", [map_size(Source)]);
source(Source) when is_list(Source) -> io_lib:format("a list of ~b", [length(Source)]).

preview(Value) ->
    io_lib:format("~0tP", [Value, 15]).
