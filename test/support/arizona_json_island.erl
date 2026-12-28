-module(arizona_json_island).
-moduledoc """
Fixture for JSON data islands (`<script type="application/json">`) wherever they render:
in HTML content, written inside an `<svg>`, and in a `?stateless` component placed in one,
which compiles as HTML content while the browser parses its script's content as markup.
""".
-include("arizona_stateful.hrl").
-export([mount/1]).
-export([render/1]).
-export([handle_event/3]).
-export([island/1]).
-export([lead/1]).
-export([lead_ref/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {#{id => ~"island", data => maps:get(data, Bindings, null)}, #{}}.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {'div', [{id, ?get(id)}], [
            island_script(?get(data)),
            {svg, [], [
                island_script(?get(data)),
                ?stateless(fun island/1, #{data => ?get(data)})
            ]}
        ]}
    ).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"set", Data, Bindings) ->
    {Bindings#{data => Data}, #{}, []}.

-spec island(az:bindings()) -> az:template().
island(Bindings) ->
    ?html(island_script(?get(data))).

%% The static text ends in the `<` the value may complete.
-spec lead(az:bindings()) -> az:template().
lead(Bindings) ->
    ?html({script, [{type, ~"application/json"}], [~"\"<", ?raw(?get(v)), ~"\""]}).

%% The static text ends in the `&` of a reference the value may complete.
-spec lead_ref(az:bindings()) -> az:template().
lead_ref(Bindings) ->
    ?html(
        {script, [{type, ~"application/json"}], [
            ~"{\"u\":\"a&", ?raw(?get(a)), ?raw(?get(v)), ~"\"}"
        ]}
    ).

island_script(Data) ->
    {script, [{type, ~"application/json"}], [?raw(json:encode(Data))]}.
