-module(arizona_explained_badge).
-moduledoc """
A component that takes its props apart in its head, as a component may: its page renders it
again with new ones.
""".
-include("arizona_stateless.hrl").
-export([render/1]).

-spec render(az:bindings()) -> az:template().
render(#{text := Text}) ->
    ?html({em, [], [Text]}).
